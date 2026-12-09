package io.forge.jam.node

import java.util.concurrent.{CompletableFuture, ConcurrentHashMap, ExecutorService, TimeUnit}

import com.typesafe.scalalogging.LazyLogging
import io.forge.jam.core.{Hashing, JamBytes, constants}
import io.forge.jam.core.primitives.{Ed25519PublicKey, Hash}
import io.forge.jam.core.codec.JamCodecs.encode
import io.forge.jam.core.types.block.Block
import io.forge.jam.core.types.workpackage.WorkReport
import io.forge.jam.crypto.{BandersnatchVrf, Ed25519, Ed25519ZebraWrapper}
import io.forge.jam.network.{PeerConnection, MessageStream, StreamKind}
import io.forge.jam.protocol.refine.{ComputeReport, DaShards, ImportResolver, WorkPackageBundle}
import io.forge.jam.vrfs.BandersnatchWrapper

import scala.collection.mutable

final class AuditorService(
    chain: ChainReader,
    distribution: DistributionService,
    shards: ShardService,
    pools: ExtrinsicPools,
    validatorKeys: Seq[ValidatorKeySet],
    egress: ExecutorService,
    /** Wall-clock millis at which tranche 0 of a block starts, from its slot and import time. */
    trancheOrigin: (Long, Long) => Long = (_, importedAt) => importedAt,
    clock: () => Long = () => System.currentTimeMillis(),
    tickMillis: Long = 500L,
    /** Where re-execution runs, shared with the guarantor; None: a pool of this service's own. */
    sharedRefinePool: Option[RefinePool] = None,
    store: RoleStore = RoleStore.none,
    inbound: InboundWork = InboundWork.direct,
    guarantorsFirst: (Hash, List[PeerConnection]) => List[PeerConnection] =
      GuarantorIndex.unordered,
    misbehaved: (Array[Byte], Offence) => Unit = (_, _) => (),
    /** Owner of this service's threads: the node's, or its own when made alone. */
    threads: NodeThreads = new NodeThreads,
    vrfSign: (Array[Byte], Array[Byte], Array[Byte]) => Array[Byte] = BandersnatchWrapper.thinVrfSign,
    audit: Option[WorkReport => Option[Boolean]] = None,
    finalityLagSlots: Long = AuditorService.FinalityLagSlots,
    maxResendsPerTick: Int = AuditorService.MaxResendsPerTick,
    telemetry: Option[Telemetry] = None,
    forwardTargets: Option[() => Iterable[PeerConnection]] = None,
    wireFormat: AuditWireFormat = AuditWireFormat.Current
) extends LazyLogging:

  import AuditSelection.*

  private val computeReport = new ComputeReport(chain.config)
  private val accounts = new StateHistoricalLookup(chain)
  private val verdicts = new ConcurrentHashMap[Hash, java.lang.Boolean]()

  /** A block being audited: its prior validator set κ, Y(H_v) and the reports q (eq:auditselection). */
  private final class Tracked(
      val hash: Hash,
      val slot: Long,
      val origin: Long,
      val vrfOutput: Array[Byte],
      val validators: IndexedSeq[Array[Byte]],
      val bandersnatch: IndexedSeq[Array[Byte]],
      val q: IndexedSeq[Option[WorkReport]],
      val reportHashes: IndexedSeq[Option[Hash]],
      val epoch: Long
  ):
    val announced = mutable.Map.empty[(Hash, Int), mutable.Map[Int, Long]]

    val reportSet: Set[Hash] = reportHashes.flatten.toSet

    val unaudited = mutable.Set.empty[Hash]

    var auditedAt: Long = Long.MinValue

    val accepted = mutable.Set.empty[(Int, Intent)]

    val attempts = mutable.Map.empty[(Int, Intent), Int]

    val verifyingInitial = mutable.Map.empty[Int, mutable.ListBuffer[() => Unit]]

    var lost: Boolean = false

    val initial = mutable.Map.empty[Int, (Set[Hash], Array[Byte])]

    val ownTranche = mutable.Map.empty[(Int, Hash), (Int, Array[Byte])]

    val maxTranches = mutable.Map.empty[Hash, Int]

    val responsible = mutable.Map.empty[Int, mutable.Set[Hash]]
    val announcedByUs = mutable.Map.empty[Int, mutable.Set[Hash]]

    val outgoing = mutable.LinkedHashMap.empty[(Int, Int), AuditorService.Outgoing]

    lazy val auditorKeys: Set[JamBytes] = validators.iterator.map(JamBytes(_)).toSet

    lazy val own: Seq[(Int, ValidatorKeySet)] = ownIndices(this)

    def available: Seq[(Int, WorkReport, Hash)] =
      q.indices.flatMap(c => q(c).zip(reportHashes(c)).map((w, h) => (c, w, h)))

  /** Every access to the tracking state below runs on this thread. */
  private val exec = threads.scheduled("jam-audit")
  /** Audits fetch their bundle here (network waits, several reports at once); re-execution itself runs on the refine
    * pool at audit priority, ahead of co-signing and new submissions.
    */
  private val workers = threads.fixed("jam-audit-fetch", AuditorService.FetchThreads)

  private val verifiers = threads.fixed("jam-audit-verify", AuditorService.verifyThreads, numbered = true)

  @volatile private[node] var verifyAside: Boolean = true

  private val asideInFlight = new java.util.concurrent.atomic.AtomicInteger
  private val refinePool = sharedRefinePool.getOrElse(new RefinePool("jam-audit-exec", owner = threads))

  /** Peers' announcements and judgments waiting for the audit thread are bounded; the thread's own ticks, import
    * callbacks and audit results are not counted and never dropped.
    */
  private val intake = new WorkGate("auditor intake", AuditorService.MaxQueuedMessages, AuditorService.MaxQueuedBytes)

  private val refusedAnnouncements = new AuditorService.RefusedBlocks(AuditorService.MaxRefusedBlocks)
  private val refusedJudgments = new java.util.concurrent.atomic.AtomicLong()

  private[node] val checks = new AuditorService.Checks

  /** Peer messages waiting for the audit thread. */
  private[node] def queuedMessages: Int = intake.queued + asideInFlight.get()

  private val auditsDoneCount = new java.util.concurrent.atomic.AtomicLong()

  def auditsDone: Long = auditsDoneCount.get
  private val tracked = mutable.LinkedHashMap.empty[Hash, Tracked]
  private val positive = mutable.Map.empty[Hash, mutable.Set[Int]]
  private val negative = mutable.Map.empty[Hash, mutable.Set[Int]]
  private val inFlight = mutable.Set.empty[Hash]

  /** Tracked blocks already disregarded: fork choice is told once, not at every tick. */
  private val disregarded = mutable.Set.empty[Hash]

  private val ownJudgments = mutable.LinkedHashMap.empty[(Hash, Int), AuditorService.Outgoing]

  private val receivedGuarantees = mutable.Map.empty[Hash, Guarantee]

  private val unsentNegatives = mutable.Map.empty[(Hash, Int), (Long, Array[Byte], Boolean)]

  private val untrackedAudits = mutable.LinkedHashMap.empty[Hash, Long]

  private val pendingAnnouncements =
    mutable.Map.empty[Ed25519PublicKey, mutable.LinkedHashMap[(Hash, Int, Intent), (Announcement, Long)]]

  /** Genuine judgments on reports no tracked block holds yet, per validator index and by (report, validity), oldest
    * first: at most [[AuditorService.PendingJudgmentsPerValidator]] per validator. `positive` and `negative` hold
    * tracked reports only, so they are bounded by validators × reports awaiting audit.
    */
  private val pendingJudgments = mutable.Map.empty[Int, mutable.LinkedHashMap[(Hash, Boolean), (Array[Byte], Long)]]

  /** Readable from any thread: the slot of each unfinalized block we have looked at and whether it is audited. A
    * block above finality we have not looked at yet is not audited (see [[isAudited]]).
    */
  private val auditedBlocks = new ConcurrentHashMap[Hash, AuditorService.Mark]()
  private val announcementCounts = new ConcurrentHashMap[Hash, java.util.Set[Integer]]()
  @volatile private var disregard: Hash => Unit = _ => ()

  exec.scheduleWithFixedDelay(new Periodic("audit tick")(tick()), tickMillis, tickMillis, TimeUnit.MILLISECONDS)

  def verdictFor(reportHash: Hash): Option[Boolean] =
    Option(verdicts.get(reportHash)).map(_.booleanValue)
  def announcementsFor(reportHash: Hash): Int =
    Option(announcementCounts.get(reportHash)).map(_.size).getOrElse(0)

  /** isAudited for block `hash`. A finalized block is. An unfinalized block we have not looked at (its import listener
    * has not run yet, or it was imported before auditing was enabled or before a restart) is not: it is tracked now,
    * and counts once its reports are audited, or at once when it made none available.
    */
  def isAudited(hash: Hash): Boolean =
    val mark = auditedBlocks.get(hash)
    if mark != null then mark.audited
    else
      chain.slotOf(hash) match
        case Some(slot) if slot <= chain.finalized.slot => true
        case Some(slot) =>
          if auditedBlocks.putIfAbsent(hash, AuditorService.Mark(slot, false)) == null then
            exec.execute(() => guarded(chain.block(hash).foreach(b => track(hash, slot, b))))
          false
        case None => false

  /** Called with a block whose report a third or more of the validators judged invalid. */
  def onDisregard(f: Hash => Unit): Unit = disregard = f

  def shutdown(): Unit =
    exec.shutdownNow()
    exec.awaitTermination(5, TimeUnit.SECONDS)
    workers.shutdownNow()
    if sharedRefinePool.isEmpty then refinePool.shutdownNow()

  private def guarded(f: => Unit): Unit =
    try f
    catch case e: Exception => logger.warn(s"auditor step failed: $e")

  private def ed25519ByPublic: Map[Ed25519PublicKey, ValidatorKeySet] =
    validatorKeys.map(k => k.ed25519Key -> k).toMap

  /** Import listener: track the reports that just became available in `block`. Runs on the import bus, so the
    * block's audited flag is set before any later listener (the GRANDPA voter) can ask for it.
    */
  def onImported(head: ChainHead, block: Block): Unit =
    if head.slot > chain.finalized.slot then
      auditedBlocks.putIfAbsent(head.hash, AuditorService.Mark(head.slot, false))
      track(head.hash, head.slot, block)

  /** Start auditing block `hash` (marked unaudited already): it is audited at once when it made no report available,
    * and otherwise tracked through the tranches. Idempotent.
    */
  private def track(hash: Hash, slot: Long, block: Block): Unit =
    chain.stateViewAt(block.header.parent) match
      case None =>
        logger.debug(s"no prior state for ${hash.toHex.take(18)}; it stays unaudited")
        auditedBlocks.put(hash, AuditorService.Mark(slot, false))
      case Some(prior) =>
        val kappa = prior.validators.current.toIndexedSeq
        val q = justBecameAvailable(block, prior.cores.reports.toIndexedSeq, kappa.size)
        val vrfOut = BandersnatchVrf.getVrfOutput(block.header.entropySource.toArray).getOrElse(Array.emptyByteArray)
        val t = new Tracked(
          hash,
          slot,
          trancheOrigin(slot, clock()),
          vrfOut,
          kappa.map(_.ed25519.bytes.toArray),
          kappa.map(_.bandersnatch.bytes.toArray),
          q,
          q.map(_.map(w => Hashing.blake2b256(w.encode.toArray))),
          prior.timeslot / chain.config.epochLength
        )
        if t.available.isEmpty then auditedBlocks.put(hash, AuditorService.Mark(slot, true))
        else
          exec.execute(() =>
            guarded {
              if !tracked.contains(t.hash) then
                tracked.put(t.hash, t)
                restore(t)
                takePendingAnnouncements(t.hash).foreach((p, a, at) => applyAnnouncement(p, a, at))
                takePendingJudgments(t.available.map(_._3).toSet).foreach((h, v, valid, sig, epoch) =>
                  recordJudgment(h, epoch, v, valid, sig, tally = epoch == t.epoch)
                )
                tick()
            }
          )

  private var recordsDroppedTo = -1L

  private def restore(t: Tracked): Unit =
    val own = t.own.toMap
    def rest(b: java.nio.ByteBuffer): Array[Byte] =
      val out = new Array[Byte](b.remaining)
      b.get(out)
      out
    store.scan(AuditorService.blockPrefix(t.slot, t.hash)).foreach { (_, bytes) =>
      val b = java.nio.ByteBuffer.wrap(bytes)
      val kind = b.get()
      val v = b.getInt
      if kind == AuditorService.AnnouncementRecord then
        val n = b.getInt
        val core = b.getInt
        val receivedAt = b.getLong
        val report = Hash(rest(b).take(32))
        t.accepted += ((v, if n == 0 then Intent.Initial else Intent.Later(core)))
        remember(t, report, n, v, receivedAt)
        if own.contains(v) then t.announcedByUs.getOrElseUpdate(v, mutable.Set.empty) += report
      else if kind == AuditorService.OutgoingRecord then
        val core = b.getInt
        own.get(v).foreach { keys =>
          decodeAnnouncements(rest(b)).toOption.flatMap(_.headOption).flatMap(announcementWire(t, keys, _)).foreach {
            messages => t.outgoing.put((v, core), new AuditorService.Outgoing(StreamKind.AuditAnnouncement, messages))
          }
        }
      else
        val valid = b.get() == 1
        val report = Hash(rest(b).take(32))
        (if valid then positive else negative).getOrElseUpdate(report, mutable.Set.empty) += v
        own.get(v).foreach { keys =>
          verdicts.putIfAbsent(report, java.lang.Boolean.valueOf(valid))
          if !ownJudgments.contains((report, v)) then
            val signature = signJudgment(report, keys, valid)
            judgmentPublication(report, t.epoch, v, signature, valid) match
              case Some(out) => ownJudgments.put((report, v), out)
              case None      => unsentNegatives.put((report, v), (t.epoch, signature, true))
        }
    }

  /** q of eq:auditselection: per core, the report in ρ that this block's assurances made available. */
  private def justBecameAvailable(
      block: Block,
      rho: IndexedSeq[Option[io.forge.jam.core.types.workpackage.AvailabilityAssignment]],
      validatorCount: Int
  ): IndexedSeq[Option[WorkReport]] =
    val assured = io.forge.jam.protocol.assurance.AssuranceTransition
      .assuredCores(block.extrinsic.assurances, rho.size, validatorCount)
    rho.indices.map(c => rho(c).filter(_ => assured(c)).map(_.report))

  // ---------------------------------------------------------------------------
  // tranches
  // ---------------------------------------------------------------------------

  private def tick(): Unit =
    val finalizedSlot = chain.finalized.slot
    val now = clock()
    forgetFinalized(finalizedSlot, now)
    tracked.values.foreach { t =>
      if refusedAnnouncements.take(t.hash) then t.lost = true
      t.own.foreach((v, keys) => step(t, v, keys, now))
      updateAudited(t, now)
    }
    publishUnsentNegatives()
    resend(finalizedSlot, now)

  /** Our keys in the block's prior validator set, by index. */
  private def ownIndices(t: Tracked): Seq[(Int, ValidatorKeySet)] =
    val byPublic = ed25519ByPublic
    t.validators.zipWithIndex.flatMap((k, i) => byPublic.get(Ed25519PublicKey(k)).map(i -> _))

  private def announcedAges(t: Tracked, h: Hash, now: Long): Int => Map[Int, Long] =
    n => t.announced.get((h, n)).fold(Map.empty[Int, Long])(_.view.mapValues(ageSeconds(now, _)).toMap)

  private def drawInitial(t: Tracked, keys: ValidatorKeySet): (Set[Hash], Array[Byte]) =
    val s0 = vrfSign(keys.bandersnatchSecret, initialInput(t.vrfOutput), Array.emptyByteArray)
    val cores = BandersnatchVrf.getVrfOutput(s0).map(initialCores(t.q, _)).getOrElse(Nil)
    (cores.flatMap(t.reportHashes(_)).toSet, s0)

  private def drawTranche(t: Tracked, v: Int, keys: ValidatorKeySet, h: Hash): (Int, Array[Byte]) =
    t.ownTranche.getOrElseUpdate(
      (v, h), {
        val s = vrfSign(keys.bandersnatchSecret, reportInput(t.vrfOutput, h), Array.emptyByteArray)
        val n = BandersnatchVrf.getVrfOutput(s).map(laterTranche(_, t.validators.size)).getOrElse(Int.MaxValue)
        (n, s)
      }
    )

  private def step(t: Tracked, v: Int, keys: ValidatorKeySet, now: Long): Unit =
    val (a0, s0) = t.initial.getOrElseUpdate(v, drawInitial(t, keys))
    val age0 = ageSeconds(now, t.origin)
    val mine = t.responsible.getOrElseUpdate(v, mutable.Set.empty)
    val sent = t.announcedByUs.getOrElseUpdate(v, mutable.Set.empty)
    t.available.foreach { (c, _, h) =>
      val (n, _) = lastTranche(age0, announcedAges(t, h, now), positive.getOrElse(h, AuditorService.NoOne), t.validators.size)
      val lMax = math.max(t.maxTranches.getOrElse(h, 0), n)
      t.maxTranches(h) = lMax
      val initialPick = a0.contains(h)
      val later = if initialPick || lMax < 1 then None else Some(drawTranche(t, v, keys, h))
      val cr = if initialPick then 0 else later.fold(Int.MaxValue)(_._1)
      val byTranche = age0 >= 0 && cr <= lMax
      val byNegative = negative.get(h).exists(_.nonEmpty)
      if (byTranche || byNegative) && mine.add(h) then
        val why = if byTranche then s"tranche $cr" else "a negative judgment"
        logger.info(s"auditing ${h.toHex.take(18)} (core $c) of ${t.hash.toHex.take(18)} as validator $v: $why")
        startAudit(t, h)
      if byTranche && !byNegative && !sent.contains(h) then
        if cr == 0 then
          sent ++= a0
          announce(t, v, keys, Announcement(t.hash, v, Intent.Initial, s0), a0.toSeq.map(_ -> 0), -1, now)
        else
          sent += h
          later.foreach((_, s) => announce(t, v, keys, Announcement(t.hash, v, Intent.Later(c), s), Seq(h -> cr), c, now))
    }

  private def announce(
      t: Tracked,
      v: Int,
      keys: ValidatorKeySet,
      a: Announcement,
      covered: Seq[(Hash, Int)],
      core: Int,
      now: Long
  ): Unit =
    t.accepted += ((v, a.intent))
    covered.foreach((h, n) => recordAnnouncement(t, h, n, v, core, now))
    val message = encodeAnnouncements(Seq(a))
    store.write(
      List(
        AuditorService.outgoingKey(t.slot, t.hash, core, v) ->
          java.nio.ByteBuffer
            .allocate(9 + message.length)
            .put(AuditorService.OutgoingRecord)
            .putInt(v)
            .putInt(core)
            .put(message)
            .array()
      )
    )
    announcementWire(t, keys, a) match
      case Some(messages) =>
        val out = new AuditorService.Outgoing(StreamKind.AuditAnnouncement, messages)
        t.outgoing.put((v, core), out)
        broadcast(out)
      case None =>
        logger.debug(s"announcement of validator $v (${a.intent}) for ${t.hash.toHex.take(18)} has no $wireFormat encoding: not sent")

  private def announcementWire(t: Tracked, keys: ValidatorKeySet, a: Announcement): Option[List[Array[Byte]]] =
    wireFormat match
      case AuditWireFormat.Current => Some(List(encodeAnnouncements(Seq(a))))
      case AuditWireFormat.Legacy =>
        val y = BandersnatchVrf.getVrfOutput(a.signature)
        val shape: Option[(Int, Seq[(Int, Hash)], Array[Byte])] = a.intent match
          case Intent.Initial =>
            y.map(out => (0, initialCores(t.q, out).flatMap(c => t.reportHashes(c).map(c -> _)), a.signature))
          case Intent.Later(core) =>
            for
              out <- y
              h <- t.reportHashes.lift(core).flatten
            yield (laterTranche(out, t.validators.size), Seq(core -> h), Legacy.encodeLaterEvidence(Seq(a.signature)))
        shape.filter((n, items, _) => n <= Legacy.MaxTranche && items.nonEmpty).map { (n, items, evidence) =>
          val signature = Ed25519ZebraWrapper.sign(keys.ed25519Secret, Legacy.announcementMessage(n, items, t.hash))
          List(Legacy.Head(t.hash, n, items, signature).encode, evidence)
        }

  private def recordAnnouncement(t: Tracked, h: Hash, n: Int, v: Int, core: Int, receivedAt: Long): Unit =
    if remember(t, h, n, v, receivedAt) then
      store.write(
        List(
          AuditorService.announcementKey(t.slot, t.hash, h, n, v) ->
            java.nio.ByteBuffer
              .allocate(53)
              .put(AuditorService.AnnouncementRecord)
              .putInt(v)
              .putInt(n)
              .putInt(core)
              .putLong(receivedAt)
              .put(h.bytes.toArray)
              .array()
        )
      )

  private def remember(t: Tracked, h: Hash, n: Int, v: Int, receivedAt: Long): Boolean =
    if n > 0 && t.announced.get((h, 0)).exists(_.contains(v)) then false
    else
      if n == 0 then t.announced.foreach { case ((rh, tr), byV) => if rh == h && tr > 0 then byV -= v }
      val byV = t.announced.getOrElseUpdate((h, n), mutable.Map.empty)
      val fresh = !byV.contains(v)
      if fresh then byV.put(v, receivedAt)
      announcementCounts.computeIfAbsent(h, _ => ConcurrentHashMap.newKeySet[Integer]()).add(v): Unit
      fresh

  /** Re-execute `reportHash` once, off the audit thread, then judge it. */
  private def startAudit(t: Tracked, reportHash: Hash): Unit =
    val report = t.available.collectFirst { case (_, w, h) if h == reportHash => w }
    report.foreach { w =>
      Option(verdicts.get(reportHash)) match
        case Some(valid) => judge(t, reportHash, valid.booleanValue)
        case None if inFlight.add(reportHash) =>
          workers.execute(() =>
            val outcome =
              try audit.fold(auditOutcome(w))(_(w))
              catch
                case e: Exception =>
                  // Our own failure says nothing about the report: no judgment, retried while still tracked.
                  logger.warn(s"audit of ${reportHash.toHex.take(18)} failed: $e"); None
            outcome match
              case Some(valid) =>
                auditsDoneCount.incrementAndGet()
                verdicts.put(reportHash, java.lang.Boolean.valueOf(valid))
                exec.execute(() =>
                  guarded {
                    inFlight -= reportHash
                    tracked.values.filter(_.reportSet(reportHash)).foreach(judge(_, reportHash, valid))
                  }
                )
              case None =>
                // Not enough shards reachable yet (e.g. we are cut off): no judgment, try again while still tracked.
                exec.schedule(
                  (() =>
                    guarded {
                      inFlight -= reportHash
                      tracked.values.find(_.reportSet(reportHash)).foreach(startAudit(_, reportHash))
                    }
                  ): Runnable,
                  AuditorService.AuditRetrySeconds,
                  TimeUnit.SECONDS
                )
          )
        case None => ()
    }

  private def forgetFinalized(finalizedSlot: Long, now: Long): Unit =
    if finalizedSlot > recordsDroppedTo then
      recordsDroppedTo = finalizedSlot
      val stale = store.scan(AuditorService.RecordPrefix, f"${finalizedSlot + 1}%016x").map(_._1)
      if stale.nonEmpty then store.write(Nil, stale)
    // Marks of finalized blocks that are not being tracked: isAudited answers for those from the finalized slot.
    auditedBlocks.entrySet.removeIf(e => e.getValue.slot <= finalizedSlot && !tracked.contains(e.getKey))
    val done = tracked.values
      .filter { t =>
        val age = ageSeconds(now, t.origin)
        t.slot <= finalizedSlot &&
        (isAudited(t.hash) || (age >= GiveUpSeconds && judgedOurs(t)) || age >= AuditorService.MaxFinalizedAuditSeconds)
      }
      .toList
    val expired = untrackedAudits.iterator
      .takeWhile((_, began) => now - began >= AuditorService.UntrackedAuditMillis)
      .map(_._1)
      .toList
    expired.foreach(untrackedAudits.remove)
    if done.nonEmpty || expired.nonEmpty then
      done.foreach(t => tracked.remove(t.hash))
      done.foreach(t => disregarded.remove(t.hash))
      val live = tracked.values.flatMap(_.available.map(_._3)).toSet ++ untrackedAudits.keySet
      done.foreach { t =>
        if !isAudited(t.hash) then logger.debug(s"block ${t.hash.toHex.take(18)} finalized before we saw it audited")
        auditedBlocks.remove(t.hash)
      }
      val gone = (done.flatMap(_.available.map(_._3)) ++ expired).distinct.filterNot(live.contains)
      gone.foreach { h =>
        positive.remove(h); negative.remove(h); verdicts.remove(h); announcementCounts.remove(h)
        receivedGuarantees.remove(h)
      }
      if gone.nonEmpty then
        val goneSet = gone.toSet
        ownJudgments.filterInPlace((k, _) => !goneSet(k._1))
        unsentNegatives.filterInPlace((k, _) => !goneSet(k._1))
      pools.removeJudgments(gone)

  private def judgedOurs(t: Tracked): Boolean =
    t.responsible.valuesIterator.forall(_.forall(verdicts.containsKey))

  /** Publish our judgment on `reportHash` for every key of ours that announced it in `t`. */
  private def judge(t: Tracked, reportHash: Hash, valid: Boolean): Unit =
    t.own.foreach { (v, keys) =>
      val responsible = t.responsible.get(v).exists(_.contains(reportHash))
      val judged = (if valid then positive else negative).get(reportHash).exists(_.contains(v))
      if responsible && !judged then publishJudgment(reportHash, t.epoch, v, keys, valid, tracked = true)
    }
    updateAudited(t, List(reportHash))

  private def reportAudited(t: Tracked, h: Hash, now: Long): Boolean =
    val pos = positive.getOrElse(h, AuditorService.NoOne)
    val v = t.validators.size
    AuditSelection.reportAudited(
      pos,
      negative.getOrElse(h, AuditorService.NoOne),
      v,
      !t.lost && lastTranche(ageSeconds(now, t.origin), announcedAges(t, h, now), pos, v)._2
    )

  private def updateAudited(t: Tracked, now: Long): Unit =
    t.auditedAt = now
    recheck(t, t.reportSet)

  private def updateAudited(t: Tracked, touched: Iterable[Hash]): Unit =
    if t.auditedAt == Long.MinValue then updateAudited(t, clock())
    else recheck(t, touched.filter(t.reportSet))

  private def recheck(t: Tracked, reports: Iterable[Hash]): Unit =
    val v = t.validators.size
    reports.foreach(h => if reportAudited(t, h, t.auditedAt) then t.unaudited -= h else t.unaudited += h)
    val ok = t.unaudited.isEmpty
    val was = isAudited(t.hash)
    auditedBlocks.put(t.hash, AuditorService.Mark(t.slot, ok))
    if ok && !was then logger.info(s"block ${t.hash.toHex.take(18)} slot=${t.slot} audited")
    if reports.exists(h => disregards(negative.getOrElse(h, AuditorService.NoOne), v)) && disregarded.add(t.hash) then
      logger.warn(s"block ${t.hash.toHex.take(18)} has a report judged invalid by a third of validators; disregarding")
      disregard(t.hash)

  /** Re-execute a report's in-core pipeline; true when the recomputed report
    * hash matches.
    */
  def auditReport(report: WorkReport): Boolean = auditOutcome(report).getOrElse(false)

  /** The audit evaluation of a report. Only a bundle we know is the guaranteed one can make the report invalid:
    *   - A bundle a peer sends on CE 147 is unauthenticated (its erasure-root commitment also covers the exported
    *     segments, which we do not hold). If it reproduces the report it is the right one, short of a hash collision;
    *     if not, the peer may have sent a wrong bundle, so it is rebuilt from erasure-coded shards instead.
    *   - Shards are checked against the erasure root as they arrive, so a rebuilt bundle is authentic; if it fails to
    *     decode or reproduce the report, the report is invalid.
    *   - None (no judgment yet, retried while tracked) when too few shards are reachable or re-execution threw: neither
    *     says anything about the report.
    */
  def auditOutcome(report: WorkReport): Option[Boolean] =
    val spec = report.packageSpec
    val direct = fetchBundleDirect(spec.erasureRoot, guarantorsFirst(spec.erasureRoot, distribution.peers))
      .filter(_.length.toLong == spec.length.toLong)
      .map(bytes => evaluate(report, bytes))
    direct match
      case Some(Right(true)) =>
        logger.debug(s"CE147: bundle fetched directly for ${spec.erasureRoot.toHex.take(18)} reproduces the report")
        Some(true)
      case other =>
        other.foreach(r =>
          logger.warn(
            s"CE147 bundle for ${spec.hash.toHex.take(18)} does not reproduce the report (${r.fold(identity, _ => "mismatch")}); rebuilding from shards"
          )
        )
        // Each validator holds one shard of the report, set by its index and the report's core: ask each peer for
        // its own first. The set may have rotated since the report was guaranteed, so both the current and the
        // previous one are tried.
        val validators = chain.stateView().validators
        val sets = List(validators.current, validators.previous)
        val core = report.coreIndex.toInt
        val rebuilt = shards.reconstructBundle(
          spec.erasureRoot,
          spec.length.toLong.toInt,
          distribution.peers,
          conn =>
            val key = conn.peerPublicKey
            sets.flatMap(_.zipWithIndex.collect { case (vk, v) if vk.ed25519 == key => v })
              .map(DaShards.shardIndexFor(core, _, chain.config))
        )
        rebuilt match
          case Left(err) if err.startsWith(ShardService.TooFewShards) =>
            logger.warn(s"audit of ${spec.hash.toHex.take(18)} postponed: $err")
            None
          case Left(err) =>
            // Authentic shards that do not rebuild a bundle of the committed length: the guarantor's spec is wrong.
            logger.warn(s"audit could not rebuild the bundle of ${spec.hash.toHex.take(18)}: $err")
            Some(false)
          case Right(bundleBytes) =>
            evaluate(report, bundleBytes) match
              case Right(matches) => Some(matches)
              case Left(err) =>
                // A guaranteed bundle that does not decode or is refused re-execution: the report is invalid.
                logger.warn(s"audit could not re-execute ${spec.hash.toHex.take(18)}: $err")
                Some(false)

  /** The lookup at the report's lookup anchor. Without that state re-execution could differ for reasons of ours, so
    * no judgment is given (the audit is retried).
    */
  private def anchoredLookup(root: Hash): StateHistoricalLookup =
    val lookup = accounts.forAnchor(root)
    if !lookup.anchorAvailable then throw new IllegalStateException(s"lookup anchor state ${root.toHex.take(18)} not held")
    lookup

  /** [[evaluate]] on the refine pool at audit priority; this thread waits for it. */
  private def evaluate(report: WorkReport, bundleBytes: Array[Byte]): Either[String, Boolean] =
    val running =
      CompletableFuture.supplyAsync(() => reExecute(report, bundleBytes), refinePool.at(RefinePool.Priority.Audit))
    try running.get(AuditorService.ReExecutionWaitMillis, TimeUnit.MILLISECONDS)
    catch
      case e: java.util.concurrent.ExecutionException => throw e.getCause
      case _: java.util.concurrent.TimeoutException =>
        // No judgment is given and the audit is retried, as when the lookup anchor is not held.
        running.cancel(false)
        throw new IllegalStateException(
          s"re-execution did not finish in ${AuditorService.ReExecutionWaitMillis / 1000} s (refine pool busy or stopped)"
        )

  /** Whether `bundleBytes` re-executes to `report`; Left when it does not decode or re-execution is refused. */
  private def reExecute(report: WorkReport, bundleBytes: Array[Byte]): Either[String, Boolean] =
    val spec = report.packageSpec
    val result =
      for
        bundle <- WorkPackageBundle.decode(bundleBytes)
        // The guarantor vouched for these imports: each must verify against its segments-root, those named by package
        // hash through the report's own lookup.
        _ <- ImportResolver.verifyBundle(
          bundle,
          report.segmentRootLookup.map(l => l.workPackageHash -> l.segmentTreeRoot).toMap
        )
        anchored = anchoredLookup(bundle.workPackage.context.lookupAnchorStateRoot)
        recomputed <- computeReport
          .compute(
            workPackage = bundle.workPackage,
            coreIndex = report.coreIndex.toInt,
            segmentRootLookup =
              report.segmentRootLookup.map(l => l.workPackageHash -> l.segmentTreeRoot).toMap,
            erasureShards = spec.erasureShards.toInt,
            importSegments = bundle.importSegments,
            extrinsicData = bundle.extrinsicData,
            justifications = bundle.justifications,
            accounts = anchored,
            deadlineMillis = Some(System.currentTimeMillis() + AuditorService.ReExecutionWaitMillis)
          )
          .left
          .map(e => s"re-execution refused: $e")
        _ = if anchored.anchorLost then
          throw new IllegalStateException(s"lookup anchor state ${bundle.workPackage.context.lookupAnchorStateRoot.toHex.take(18)} not held")
      yield Hashing.blake2b256(recomputed.report.encode.toArray) ==
        Hashing.blake2b256(report.encode.toArray)
    result.foreach(matches => if !matches then logger.warn(s"AUDIT MISMATCH for package ${spec.hash.toHex.take(18)}"))
    result

  // =========================================================================
  // CE 147 — bundle request (client side)
  // =========================================================================
  def fetchBundleDirect(
      erasureRoot: Hash,
      peers: Iterable[PeerConnection],
      totalBudgetMs: Long = 15000,
      maxPeers: Int = 3
  ): Option[Array[Byte]] =
    AuditorService.fetchBundleDirect(erasureRoot, peers, totalBudgetMs, maxPeers, telemetry)

  // =========================================================================
  // CE 144 — audit announcements
  // =========================================================================

  def auditAnnouncementHandler: io.forge.jam.network.PeerStreamHandler =
    (conn: PeerConnection, stream: MessageStream) =>
      // Reset: the audit thread has too much waiting to take it.
      wireFormat match
        case AuditWireFormat.Current =>
          var received = false
          stream.onMessage { msg =>
            if !received then
              received = true
              if receiveAnnouncements(conn.peerKey, msg, conn) then stream.finish() else stream.reset()
          }
        case AuditWireFormat.Legacy =>
          var head: Array[Byte] = null
          var received = false
          stream.onMessage { msg =>
            if !received then
              if head == null then head = msg
              else
                received = true
                if receiveLegacyAnnouncement(conn.peerKey, head, msg, conn) then stream.finish() else stream.reset()
          }

  private[node] def receiveAnnouncements(peer: Array[Byte], msg: Array[Byte], source: AnyRef = null): Boolean =
    decodeAnnouncements(msg) match
      case Left(err) =>
        malformed("CE144", peer, err)
        true
      case Right(as) if as.size > AuditorService.MaxAnnouncementsPerMessage =>
        logger.debug(s"CE144 from ${JamNode.hex(peer).take(16)}: ${as.size} announcements in one message, dropped")
        true
      case Right(as) => admitAnnouncements(peer, as, msg.length.toLong, source)

  private[node] def receiveLegacyAnnouncement(
      peer: Array[Byte],
      head: Array[Byte],
      evidence: Array[Byte],
      source: AnyRef = null
  ): Boolean =
    val parsed =
      for
        h <- Legacy.decodeHead(head)
        sigs <-
          if h.tranche == 0 then
            Either.cond(evidence.length == BandersnatchSignatureSize, Seq(evidence), s"tranche-0 evidence of ${evidence.length} bytes")
          else Legacy.decodeLaterEvidence(evidence, h.items.size)
      yield (h, sigs)
    parsed match
      case Left(err) =>
        malformed("CE144", peer, err)
        true
      case Right((h, _)) if !Ed25519.verify(peer, h.signed, h.signature) =>
        logger.warn(s"rejected CE144 from ${JamNode.hex(peer).take(16)} for ${h.header.toHex.take(18)}: bad Ed25519 signature")
        misbehaved(peer, Offence.BadSignature)
        true
      case Right((h, sigs)) =>
        val as =
          if h.tranche == 0 then Seq(Announcement(h.header, -1, Intent.Initial, sigs.head))
          else
            h.items.zip(sigs).map { case ((core, report), s) =>
              Announcement(h.header, -1, Intent.Later(core), s, h.tranche, Some(report))
            }
        admitAnnouncements(peer, as, (head.length + evidence.length).toLong, source)

  private def admitAnnouncements(peer: Array[Byte], as: Seq[Announcement], bytes: Long, source: AnyRef): Boolean =
    val receivedAt = clock()
    val admission = intake.submit(exec, bytes, source) {
      guarded {
        as.foreach { a =>
          if tracked.contains(a.header) then applyAnnouncement(peer, a, receivedAt)
          else keepAnnouncement(Ed25519PublicKey(peer), a, receivedAt)
        }
      }
    }
    if admission == WorkGate.Admission.Full then as.foreach(a => refusedAnnouncements.note(a.header))
    admission == WorkGate.Admission.Admitted

  /** Keep an announcement for a block we have not imported, which cannot be checked without the block. */
  private def keepAnnouncement(peer: Ed25519PublicKey, a: Announcement, receivedAt: Long): Unit =
    if isValidator(peer) then
      val mine = pendingAnnouncements.getOrElseUpdate(peer, mutable.LinkedHashMap.empty)
      val key = (a.header, a.validator, a.intent)
      if !mine.contains(key) then
        mine.put(key, (a, receivedAt))
        while mine.size > AuditorService.PendingAnnouncementsPerPeer do mine.remove(mine.head._1)

  /** In the validator sets a block near our head can be audited by: its prior set is the head's current or, across
    * an epoch change, its next or previous one.
    */
  private def isValidator(peer: Ed25519PublicKey): Boolean =
    val best = chain.best.hash
    if validatorsAt._1 != best then
      val v = chain.stateView().validators
      validatorsAt = (best, (v.current ++ v.nextEpoch ++ v.previous).map(_.ed25519).toSet)
    validatorsAt._2.contains(peer)

  /** The validator keys of [[isValidator]] at a best head, read once per head rather than per announcement. */
  private var validatorsAt: (Hash, Set[Ed25519PublicKey]) = (Hash.zero, Set.empty)

  private def takePendingAnnouncements(headerHash: Hash): Seq[(Array[Byte], Announcement, Long)] =
    val out = pendingAnnouncements.toSeq.flatMap { (peer, mine) =>
      mine.keys.filter(_._1 == headerHash).toList.flatMap(k => mine.remove(k)).map((a, at) => (peer.bytes.toArray, a, at))
    }
    pendingAnnouncements.filterInPlace((_, mine) => mine.nonEmpty)
    out

  private def takePendingJudgments(reports: Set[Hash]): Seq[(Hash, Int, Boolean, Array[Byte], Long)] =
    val out = pendingJudgments.toSeq.flatMap { (v, mine) =>
      mine.keys
        .filter(k => reports.contains(k._1))
        .toList
        .flatMap(k => mine.remove(k).map((sig, epoch) => (k._1, v, k._2, sig, epoch)))
    }
    pendingJudgments.filterInPlace((_, mine) => mine.nonEmpty)
    out

  private def resolved(t: Tracked, peer: Array[Byte], a: Announcement): Option[Announcement] =
    if a.validator >= 0 then Some(a)
    else
      val v = t.validators.indexWhere(java.util.Arrays.equals(_, peer))
      val listed = a.intent match
        case Intent.Later(core) => a.legacyReport.isEmpty || t.reportHashes.lift(core).flatten == a.legacyReport
        case Intent.Initial     => true
      if v < 0 then
        logger.debug(s"CE144 from ${JamNode.hex(peer).take(16)}, not in the validator set of ${t.hash.toHex.take(18)}: dropped")
        None
      else if !listed then
        logger.debug(s"CE144 from validator $v lists a report that is not on core ${a.intent}: dropped")
        None
      else Some(a.copy(validator = v))

  private def applyAnnouncement(peer: Array[Byte], received: Announcement, receivedAt: Long): Unit =
    tracked.get(received.header).foreach(t => resolved(t, peer, received).foreach(applyResolved(t, peer, _, receivedAt)))

  private def applyResolved(t: Tracked, peer: Array[Byte], a: Announcement, receivedAt: Long): Unit =
    val v = a.validator
    if v >= t.validators.size then logger.debug(s"CE144 from validator $v, outside the set: dropped")
    else if t.accepted((v, a.intent)) then ()
    else
      a.intent match
        case Intent.Initial if t.verifyingInitial.contains(v) =>
          t.verifyingInitial(v) += (() => applyAnnouncement(peer, a, receivedAt))
        case Intent.Later(core) if t.reportHashes.lift(core).flatten.isEmpty =>
          logger.debug(s"CE144 from validator $v for core $core, which has no report: dropped")
        case _ =>
          val attempt = t.attempts.getOrElse((v, a.intent), 0) + 1
          t.attempts.update((v, a.intent), attempt)
          if attempt > AuditorService.AttemptsPerAnnouncer then
            logger.debug(s"CE144 from validator $v (${a.intent}): attempt $attempt, not verified")
          else if a.intent == Intent.Initial && verifyAside then verifyInitialAside(t, peer, a, receivedAt)
          else concludeAnnouncement(t, peer, a, receivedAt, covers(t, a, onCaller = false))

  private def covers(t: Tracked, a: Announcement, onCaller: Boolean): Option[Seq[(Hash, Int)]] =
    val key = t.bandersnatch(a.validator)
    checks.vrfs.incrementAndGet()
    a.intent match
      case Intent.Initial =>
        BandersnatchVrf
          .thinVrfVerify(key, initialInput(t.vrfOutput), Array.emptyByteArray, a.signature, onCaller = onCaller)
          .map(y => initialCores(t.q, y).flatMap(t.reportHashes(_)).map(_ -> 0))
      case Intent.Later(core) =>
        t.reportHashes.lift(core).flatten.flatMap { h =>
          BandersnatchVrf
            .thinVrfVerify(key, reportInput(t.vrfOutput, h), Array.emptyByteArray, a.signature, onCaller = onCaller)
            .map(y => Seq(h -> laterTranche(y, t.validators.size)))
            .orElse {
              if a.legacyTranche <= 0 then None
              else
                checks.vrfs.incrementAndGet()
                BandersnatchVrf
                  .thinVrfVerify(key, Legacy.laterInput(t.vrfOutput, h, a.legacyTranche), Array.emptyByteArray, a.signature, onCaller = onCaller)
                  .map(_ => Seq(h -> a.legacyTranche))
            }
        }

  private def verifyInitialAside(t: Tracked, peer: Array[Byte], a: Announcement, receivedAt: Long): Unit =
    val v = a.validator
    t.verifyingInitial(v) = mutable.ListBuffer.empty
    asideInFlight.incrementAndGet()
    def conclude(covered: Option[Seq[(Hash, Int)]]): Unit =
      try
        guarded {
          val meanwhile = t.verifyingInitial.remove(v).fold(Nil)(_.toList)
          if tracked.get(t.hash).exists(_ eq t) then
            if !t.accepted((v, Intent.Initial)) then concludeAnnouncement(t, peer, a, receivedAt, covered)
            meanwhile.foreach(_())
        }
      finally asideInFlight.decrementAndGet(): Unit
    try
      verifiers.execute { () =>
        val covered =
          try covers(t, a, onCaller = true)
          catch
            case scala.util.control.NonFatal(e) =>
              logger.warn(s"CE144 from validator $v not verified: ${e.getMessage}")
              None
        try exec.execute(() => conclude(covered))
        catch case _: java.util.concurrent.RejectedExecutionException => asideInFlight.decrementAndGet(): Unit
      }
    catch
      case _: java.util.concurrent.RejectedExecutionException =>
        t.verifyingInitial.remove(v)
        asideInFlight.decrementAndGet(): Unit

  private def concludeAnnouncement(
      t: Tracked,
      peer: Array[Byte],
      a: Announcement,
      receivedAt: Long,
      covered: Option[Seq[(Hash, Int)]]
  ): Unit =
    val core = a.intent match
      case Intent.Initial     => -1
      case Intent.Later(core) => core
    covered match
      case Some(items) if items.nonEmpty =>
        t.accepted += ((a.validator, a.intent))
        items.foreach((h, n) => recordAnnouncement(t, h, n, a.validator, core, receivedAt))
        logger.debug(s"audit announcement from validator ${a.validator}: tranche(s) ${items.map(_._2).distinct.mkString(",")}")
        updateAudited(t, items.map(_._1))
      case Some(_) =>
        logger.debug(s"CE144 from validator ${a.validator} for ${t.hash.toHex.take(18)} covers no report: dropped")
      case None if a.legacyTranche > 0 =>
        logger.warn(s"CE144 from validator ${a.validator} for ${t.hash.toHex.take(18)} (tranche ${a.legacyTranche}, ${a.intent}): VRF signature not verified, dropped")
      case None =>
        logger.warn(s"rejected CE144 from validator ${a.validator} for ${t.hash.toHex.take(18)} (${a.intent}): bad VRF signature")
        misbehaved(peer, Offence.BadSignature)
        logger.debug(s"CE144 rejected: key=${JamNode.hex(peer)} announcement=${JamNode.hex(a.encode)}")

  // =========================================================================
  // CE 145 — judgment publication
  // =========================================================================

  private def publishJudgment(
      reportHash: Hash,
      epochIndex: Long,
      v: Int,
      keys: ValidatorKeySet,
      valid: Boolean,
      tracked: Boolean
  ): Unit =
    val signature = signJudgment(reportHash, keys, valid)
    recordJudgment(reportHash, epochIndex, v, valid, signature, tally = tracked)
    judgmentPublication(reportHash, epochIndex, v, signature, valid) match
      case Some(out) =>
        if tracked then ownJudgments.put((reportHash, v), out)
        broadcast(out)
        if valid then logger.info(s"published positive judgment for ${reportHash.toHex.take(18)} as validator $v")
        else logger.warn(s"published NEGATIVE judgment for ${reportHash.toHex.take(18)} as validator $v")
      case None =>
        unsentNegatives.put((reportHash, v), (epochIndex, signature, tracked))
        logger.warn(s"NEGATIVE judgment for ${reportHash.toHex.take(18)} as validator $v not sent yet: its guarantee is unknown")

  private def publishUnsentNegatives(): Unit =
    if unsentNegatives.nonEmpty then
      unsentNegatives.filterInPlace { case ((reportHash, v), (epochIndex, signature, tracked)) =>
        judgmentPublication(reportHash, epochIndex, v, signature, valid = false) match
          case Some(out) =>
            if tracked then ownJudgments.put((reportHash, v), out)
            broadcast(out)
            logger.warn(s"published NEGATIVE judgment for ${reportHash.toHex.take(18)} as validator $v, its guarantee now known")
            false
          case None => true
      }

  private def judgmentPublication(
      reportHash: Hash,
      epochIndex: Long,
      v: Int,
      signature: Array[Byte],
      valid: Boolean
  ): Option[AuditorService.Outgoing] =
    val guarantee = if valid then None else guaranteeFor(reportHash)
    Option.when(valid || guarantee.nonEmpty) {
      val judgment = Judgment(epochIndex, v, guarantee, reportHash, signature)
      new AuditorService.Outgoing(StreamKind.JudgmentPublication, judgmentWire(judgment))
    }

  private def judgmentWire(j: Judgment): List[Array[Byte]] = wireFormat match
    case AuditWireFormat.Current => List(encodeJudgments(Seq(j)))
    case AuditWireFormat.Legacy  => Legacy.encodeJudgment(j)

  private def guaranteeFor(reportHash: Hash): Option[Guarantee] =
    pools.guaranteeOf(reportHash).map((slot, signed) => Guarantee(slot, signed)).orElse(receivedGuarantees.get(reportHash))

  private def signJudgment(reportHash: Hash, keys: ValidatorKeySet, valid: Boolean): Array[Byte] =
    val context = if valid then constants.JAM_VALID_BYTES else constants.JAM_INVALID_BYTES
    Ed25519ZebraWrapper.sign(keys.ed25519Secret, context ++ reportHash.bytes)

  /** Pool a genuine judgment by validator `v` of the set of `epoch` as dispute evidence, and with `tally` (its
    * epoch is the tracked block's) count it among the positive or negative judgments.
    */
  private def recordJudgment(
      reportHash: Hash,
      epoch: Long,
      v: Int,
      valid: Boolean,
      signature: Array[Byte],
      tally: Boolean
  ): Unit =
    if tally && (if valid then positive else negative).getOrElseUpdate(reportHash, mutable.Set.empty).add(v) then
      val record = java.nio.ByteBuffer
        .allocate(38)
        .put(AuditorService.TallyRecord)
        .putInt(v)
        .put((if valid then 1 else 0).toByte)
        .put(reportHash.bytes.toArray)
        .array()
      store.write(
        tracked.values
          .filter(t => t.epoch == epoch && t.reportSet(reportHash))
          .map(t => AuditorService.tallyKey(t.slot, t.hash, reportHash, v) -> record)
          .toList
      )
    pools.addJudgment(reportHash, epoch, v, valid, signature)

  def judgmentHandler: io.forge.jam.network.PeerStreamHandler =
    (conn: PeerConnection, stream: MessageStream) =>
      def bad(msg: Array[Byte], err: String): Unit =
        malformed("CE145", conn.peerKey, s"$err (${msg.length} bytes)")
        misbehaved(conn.peerKey, Offence.Malformed)
        stream.reset()
      def take(js: Seq[Judgment]): Unit =
        val taken = js.forall(j => inbound.submit(conn, j.encode.length.toLong)(guarded(receiveJudgment(j, conn))))
        if taken then stream.finish() else stream.reset()
      var received = false
      wireFormat match
        case AuditWireFormat.Current =>
          stream.onMessage { msg =>
            if !received then
              received = true
              decodeJudgments(msg).fold(bad(msg, _), take)
          }
        case AuditWireFormat.Legacy =>
          var negative: Option[Legacy.JudgmentHead] = None
          stream.onMessage { msg =>
            if !received then
              negative match
                case None =>
                  Legacy.decodeJudgmentHead(msg) match
                    case Left(err) =>
                      received = true
                      bad(msg, err)
                    case Right(h) if h.valid =>
                      received = true
                      take(Seq(h.complete(None)))
                    case Right(h) => negative = Some(h)
                case Some(h) =>
                  received = true
                  Guarantee.decode(msg).fold(bad(msg, "bad guarantee"))(g => take(Seq(h.complete(Some(g)))))
          }

  private val judgmentKeys = new PerState[ChainHead, (Long, IndexedSeq[Array[Byte]], IndexedSeq[Array[Byte]])](head =>
    val view = chain.stateViewOf(head)
    (
      view.timeslot / chain.config.epochLength,
      view.validators.current.map(_.ed25519.bytes.toArray).toIndexedSeq,
      view.validators.previous.map(_.ed25519.bytes.toArray).toIndexedSeq
    )
  )

  private def auditorSet(epoch: Long): Option[IndexedSeq[Array[Byte]]] =
    val (bestEpoch, current, previous) = judgmentKeys(chain.best)
    if epoch == bestEpoch then Some(current)
    else if epoch == bestEpoch - 1 then Some(previous)
    else None

  private[node] def receiveJudgments(msg: Array[Byte]): Unit =
    decodeJudgments(msg).foreach(_.foreach(receiveJudgment(_, null)))

  private[node] def receiveJudgment(j: Judgment, source: AnyRef): Unit =
    // The index is into the validator set of the judgment's epoch: the current one, or the previous one.
    val set = auditorSet(j.epoch)
    val signer = set.flatMap(_.lift(j.validator))
    signer match
      case Some(key) if batchJudgments =>
        val judgment = new AuditorService.UnverifiedJudgment(j, key, source)
        unverifiedJudgments.add(judgment)
        asideInFlight.incrementAndGet()
        val taken = judgmentGate.tryExecute(judgmentVerifier, judgment.bytes.toLong, source)(guarded(verifyQueuedJudgments()))
        if !taken && unverifiedJudgments.remove(judgment) then
          asideInFlight.decrementAndGet()
          logger.debug(s"judgment from validator ${j.validator} not taken (${refusedJudgments.incrementAndGet()} so far)")
      case _ =>
        val context = if j.valid then constants.JAM_VALID_BYTES else constants.JAM_INVALID_BYTES
        val genuine = signer.exists(key => Ed25519.verify(key, context ++ j.reportHash.bytes, j.signature))
        if genuine then takeJudgment(j, source)
        else if set.isEmpty then
          logger.debug(s"judgment of epoch ${j.epoch} from validator ${j.validator} ignored: not the current epoch or the one before")
        else refuseJudgment(j.validator, source, signer.isDefined)

  private val unverifiedJudgments = new java.util.concurrent.ConcurrentLinkedQueue[AuditorService.UnverifiedJudgment]()
  private val judgmentVerifier = threads.single("jam-audit-judgments")
  private val judgmentGate =
    new WorkGate("judgment verification", AuditorService.MaxQueuedMessages, AuditorService.MaxQueuedBytes)

  @volatile private[node] var batchJudgments: Boolean = true

  private def verifyQueuedJudgments(): Unit =
    val batch = mutable.ArrayBuffer.empty[AuditorService.UnverifiedJudgment]
    var more = true
    while more && batch.size < AuditorService.JudgmentBatch do
      val judgment = unverifiedJudgments.poll()
      if judgment == null then more = false else batch += judgment
    if batch.nonEmpty then
      try
        val items = batch.iterator.map { u =>
          val context = if u.judgment.valid then constants.JAM_VALID_BYTES else constants.JAM_INVALID_BYTES
          (
            Ed25519PublicKey(u.key),
            context ++ u.judgment.reportHash.bytes,
            io.forge.jam.core.primitives.Ed25519Signature(u.judgment.signature)
          )
        }.toIndexedSeq
        val genuine =
          if items.size == 1 then Array(Ed25519.verify(items(0)._1, items(0)._2, items(0)._3)) else Ed25519.validity(items)
        batch.indices.foreach { i =>
          val u = batch(i)
          if genuine(i) then takeJudgment(u.judgment, u.source)
          else refuseJudgment(u.judgment.validator, u.source, signerKnown = true)
        }
      finally asideInFlight.addAndGet(-batch.size): Unit

  private def takeJudgment(j: Judgment, source: AnyRef): Unit =
    val h = j.reportHash
    val taken = intake.tryExecute(exec, j.encode.length.toLong, source) {
      guarded {
        val holders = tracked.values.filter(_.reportSet(h)).toList
        val fresh = !j.valid && !negative.get(h).exists(_.contains(j.validator)) &&
          !pendingJudgments.get(j.validator).exists(_.contains((h, false)))
        if holders.nonEmpty then
          recordJudgment(h, j.epoch, j.validator, j.valid, j.signature, tally = holders.exists(_.epoch == j.epoch))
          if !j.valid then
            val now = clock()
            holders.foreach(t => t.own.foreach((v, keys) => step(t, v, keys, now)))
          holders.foreach(t => updateAudited(t, List(h)))
        else keepJudgment(h, j.epoch, j.validator, j.valid, j.signature)
        if fresh then onNewNegative(j, source, holders.nonEmpty)
      }
    }
    if !taken then
      logger.debug(s"judgment from validator ${j.validator} not taken (${refusedJudgments.incrementAndGet()} so far)")
    logger.debug(s"${if j.valid then "positive" else "negative"} judgment from validator ${j.validator}")

  private def onNewNegative(j: Judgment, source: AnyRef, inTracked: Boolean): Unit =
    val h = j.reportHash
    if !j.guarantee.exists(guaranteeSigned(h, _)) then
      logger.debug(s"negative judgment on ${h.toHex.take(18)} with a guarantee we cannot verify: not forwarded")
    else
      if inTracked then j.guarantee.foreach(receivedGuarantees.getOrElseUpdate(h, _))
      val signers = auditorSet(j.epoch).getOrElse(IndexedSeq.empty)
      val byPublic = ed25519ByPublic
      val ours = signers.zipWithIndex.flatMap((k, i) => byPublic.get(Ed25519PublicKey(k)).map(i -> _))
      if ours.nonEmpty then
        val from = source match
          case c: PeerConnection => Some(JamBytes(c.peerKey))
          case _                 => None
        val auditors = signers.iterator.map(JamBytes(_)).toSet
        val out = new AuditorService.Outgoing(StreamKind.JudgmentPublication, judgmentWire(j))
        val now = clock()
        forwardTargets
          .fold(distribution.peers: Iterable[PeerConnection])(_())
          .filter(c => auditors.contains(JamBytes(c.peerKey)) && !from.contains(JamBytes(c.peerKey)))
          .foreach(send(out, _, now))
        if !inTracked && !untrackedAudits.contains(h) && untrackedAudits.size < AuditorService.MaxUntrackedAudits then
          untrackedAudits.put(h, now)
          j.guarantee.foreach(receivedGuarantees.getOrElseUpdate(h, _))
          auditUntracked(h, source, ours, j.epoch)

  private def guaranteeSigned(reportHash: Hash, g: Guarantee): Boolean =
    val (_, current, previous) = judgmentKeys(chain.best)
    val message = constants.JAM_GUARANTEE_BYTES ++ reportHash.bytes
    g.signatures.map(_._1).distinct.size == g.signatures.size && g.signatures.forall { (v, sig) =>
      Seq(current, previous).exists(_.lift(v).exists(Ed25519.verify(_, message, sig)))
    }

  private def auditUntracked(h: Hash, source: AnyRef, ours: Seq[(Int, ValidatorKeySet)], epoch: Long): Unit =
    workers.execute(() =>
      val first = source match
        case c: PeerConnection => List(c)
        case _                 => Nil
      val report = distribution.knownReport(h).orElse {
        (first ++ distribution.peers.filterNot(c => first.exists(_ eq c))).iterator
          .map(distribution.requestReport(_, h))
          .collectFirst { case Some(w) => w }
      }
      report match
        case None => logger.warn(s"cannot audit ${h.toHex.take(18)} after a negative judgment: report unavailable")
        case Some(w) =>
          val outcome =
            try audit.fold(auditOutcome(w))(_(w))
            catch
              case e: Exception =>
                logger.warn(s"audit of ${h.toHex.take(18)} failed: $e"); None
          outcome match
            case None => logger.warn(s"cannot audit ${h.toHex.take(18)} after a negative judgment")
            case Some(valid) =>
              auditsDoneCount.incrementAndGet()
              verdicts.put(h, java.lang.Boolean.valueOf(valid))
              exec.execute(() =>
                guarded(
                  if untrackedAudits.contains(h) then
                    ours.foreach((v, keys) => publishJudgment(h, epoch, v, keys, valid, tracked = false))
                )
              )
    )

  private def refuseJudgment(idx: Int, source: AnyRef, signerKnown: Boolean): Unit =
    logger.warn(s"rejected judgment with bad signature from claimed validator $idx")
    source match
      case conn: PeerConnection if signerKnown => misbehaved(conn.peerKey, Offence.BadSignature)
      case _                                   => ()

  /** Keep a genuine judgment whose report no tracked block holds: the block that makes the report available may
    * not be imported yet, and a judgment taken is not sent to us again (unless finality lags). Anyone can replay a
    */
  private def keepJudgment(reportHash: Hash, epoch: Long, v: Int, valid: Boolean, signature: Array[Byte]): Unit =
    val mine = pendingJudgments.getOrElseUpdate(v, mutable.LinkedHashMap.empty)
    if !mine.contains((reportHash, valid)) then
      mine.put((reportHash, valid), (signature, epoch))
      while mine.size > AuditorService.PendingJudgmentsPerValidator do mine.remove(mine.head._1)

  /** `f` on the audit thread, once no peer message is still on its way to that thread. */
  private def observed[A](f: => A): A =
    def ask(): (Int, A) =
      exec
        .submit { () =>
          // A message is queued on `intake` before it leaves `asideInFlight`, so that count is read first.
          val aside = asideInFlight.get()
          (aside + intake.queued, f)
        }
        .get(30, TimeUnit.SECONDS)
    var answer = ask()
    val deadline = System.nanoTime() + 30_000_000_000L
    while answer._1 > 0 && System.nanoTime() < deadline do
      Thread.sleep(1)
      answer = ask()
    answer._2

  /** Sizes of the peer-fed audit state: (reports with a recorded judgment, recorded judgments, judgments waiting
    * for a block, announcements waiting for a block).
    */
  private[node] def bufferSizes: (Int, Int, Int, Int) =
    observed(
      (
        (positive.keySet ++ negative.keySet).size,
        positive.valuesIterator.map(_.size).sum + negative.valuesIterator.map(_.size).sum,
        pendingJudgments.valuesIterator.map(_.size).sum,
        pendingAnnouncements.valuesIterator.map(_.size).sum
      )
    )

  private[node] def auditedStateConsistent: Boolean =
    observed(
      tracked.values.forall { t =>
        t.auditedAt == Long.MinValue || t.reportSet.forall(h => reportAudited(t, h, t.auditedAt) == !t.unaudited(h))
      }
    )

  private[node] def trackedSelection(hash: Hash): Option[(Array[Byte], IndexedSeq[Option[Hash]], Long)] =
    observed(tracked.get(hash).map(t => (t.vrfOutput, t.reportHashes, t.epoch)))

  /** A_n(w) of the blocks being audited: the validators recorded as announcing `reportHash` in `tranche`. */
  private[node] def announcersOf(reportHash: Hash, tranche: Int): Set[Int] =
    observed(tracked.valuesIterator.flatMap(_.announced.get((reportHash, tranche)).fold(Nil)(_.keys)).toSet)

  /** Validators recorded as judging `reportHash` valid and invalid. */
  private[node] def judgesOf(reportHash: Hash): (Set[Int], Set[Int]) =
    observed(
      (positive.getOrElse(reportHash, Set.empty).toSet, negative.getOrElse(reportHash, Set.empty).toSet)
    )

  private[node] def responsibilitiesOf(hash: Hash): Map[Int, Set[Hash]] =
    observed(tracked.get(hash).fold(Map.empty[Int, Set[Hash]])(_.responsible.view.mapValues(_.toSet).toMap))

  // =========================================================================
  // helpers
  // =========================================================================

  private val malformedWarned = new ConcurrentHashMap[String, java.lang.Long]()

  private def malformed(kind: String, peer: Array[Byte], err: String): Unit =
    val who = JamNode.hex(peer).take(16)
    val key = s"$kind $who"
    val now = clock()
    val last = malformedWarned.get(key)
    if last == null || now - last >= AuditorService.MalformedWarnMillis then
      if malformedWarned.size > 4096 then malformedWarned.clear()
      malformedWarned.put(key, now)
      logger.warn(s"$kind from $who does not decode as the $wireFormat format (--jamnp-audit-format): $err")
    else logger.debug(s"$kind from $who: $err")

  private val peerBackoff = new AuditorService.PeerBackoff

  private def broadcast(out: AuditorService.Outgoing): Unit =
    val now = clock()
    distribution.peers.foreach(send(out, _, now))

  private def send(out: AuditorService.Outgoing, conn: PeerConnection, now: Long): Unit =
    val key = JamBytes(conn.peerKey)
    val connection = conn.openedAtMillis
    out.begin(key, connection, now)
    OneShotSend.submit(
      egress,
      conn,
      () => conn.openStream(out.kind),
      out.messages,
      why => logger.debug(s"send on ${StreamKind.name(out.kind)} to ${key.toHex.take(16)} failed: $why"),
      () => logger.debug(s"egress rejected ${StreamKind.name(out.kind)} send (shutting down)"),
      settled = sent => out.settle(key, connection, sent, clock())
    )

  private def resend(finalizedSlot: Long, now: Long): Unit =
    if ownJudgments.nonEmpty || tracked.valuesIterator.exists(_.outgoing.nonEmpty) then
      val best = chain.best
      val bestEpoch = best.slot / chain.config.epochLength
      val live = tracked.valuesIterator.filter(t => t.slot > finalizedSlot && t.epoch + 1 >= bestEpoch).toList
      val conns = if live.isEmpty then Nil else distribution.openConnections
      if conns.nonEmpty then
        val lagging = best.slot - finalizedSlot > finalityLagSlots
        val targets = conns.flatMap { c =>
          val key = JamBytes(c.peerKey)
          Option.when(
            (live.exists(_.auditorKeys(key)) || isValidator(c.peerPublicKey)) && peerBackoff.allows(key, c.openedAtMillis, now)
          )((c, key))
        }
        val picked = new java.util.PriorityQueue[AuditorService.Resend](AuditorService.Resend.latestFirst)
        var order = 0L
        def offer(out: AuditorService.Outgoing): Unit =
          targets.foreach { (c, key) =>
            if out.due(key, c.openedAtMillis, now, lagging) then
              val last = out.sentAt(key)
              if picked.size < maxResendsPerTick then picked.add(AuditorService.Resend(last, order, out, c)): Unit
              else if last < picked.peek.sentAt then
                picked.poll()
                picked.add(AuditorService.Resend(last, order, out, c)): Unit
              order += 1
          }
        live.foreach(_.outgoing.valuesIterator.foreach(offer))
        if ownJudgments.nonEmpty then
          val liveReports = live.iterator.flatMap(_.reportSet).toSet
          ownJudgments.foreach((k, out) => if liveReports(k._1) then offer(out))
        val sent = picked.size
        picked.toArray(Array.empty[AuditorService.Resend]).sorted(AuditorService.Resend.earliestFirst).foreach { r =>
          send(r.out, r.conn, now)
        }
        if sent > 0 then
          logger.debug(s"resent $sent audit announcement(s) and judgment(s)${if lagging then " (finality lags)" else ""}")

object AuditorService extends LazyLogging:
  /** How long an audit waits for its re-execution on the refine pool, queueing included: several tranches. A pool
    * that has been stopped never runs it, and the wait must end.
    */
  val ReExecutionWaitMillis: Long = 120_000L

  val AuditRetrySeconds: Long = 8L

  /** Audits fetching their bundles at once. */
  val FetchThreads: Int = 4

  val JudgmentBatch: Int = 1024

  private final class UnverifiedJudgment(val judgment: AuditSelection.Judgment, val key: Array[Byte], val source: AnyRef):
    val bytes: Int = judgment.encode.length

  def verifyThreads: Int = math.max(2, Runtime.getRuntime.availableProcessors() / 2)

  val FinalityLagSlots: Long = 10L

  val ResendBaseMillis: Long = 2_000L
  val ResendMaxMillis: Long = 64_000L

  val LagResendMillis: Long = 4_000L

  val MaxResendsPerTick: Int = 256

  val ResendStableMillis: Long = 2 * ResendMaxMillis

  val MalformedWarnMillis: Long = 30_000L

  private[node] final class PeerBackoff:
    private final case class State(connection: Long, strikes: Int, changedAt: Long)
    private val peers = mutable.HashMap.empty[JamBytes, State]

    def allows(key: JamBytes, connection: Long, now: Long): Boolean =
      val s = peers.get(key) match
        case None                                  => State(connection, 0, now)
        case Some(s) if s.connection == connection => s
        case Some(s) =>
          val strikes = if now - s.changedAt >= ResendStableMillis then 1 else s.strikes + 1
          State(connection, strikes, now)
      if peers.size > 4096 && !peers.contains(key) then
        peers.filterInPlace((_, p) => now - p.changedAt < ResendStableMillis)
      peers.update(key, s)
      s.strikes == 0 || now - s.changedAt >= backoff(s.strikes)

    def strikes(key: JamBytes): Int = peers.get(key).fold(0)(_.strikes)

  private val RecordPrefix = "role:audit:"
  private val AnnouncementRecord: Byte = 0
  private val TallyRecord: Byte = 1

  private val OutgoingRecord: Byte = 3

  private def blockPrefix(slot: Long, block: Hash): String = f"$RecordPrefix$slot%016x:${block.toHex}:"

  private def announcementKey(slot: Long, block: Hash, report: Hash, tranche: Int, validator: Int): String =
    f"${blockPrefix(slot, block)}a:$tranche%04x:$validator%04x:${report.toHex}"

  private def outgoingKey(slot: Long, block: Hash, core: Int, validator: Int): String =
    f"${blockPrefix(slot, block)}o:${core + 1}%04x:$validator%04x"

  private[node] final class Outgoing(val kind: Byte, val messages: List[Array[Byte]]):
    private val peers = new ConcurrentHashMap[JamBytes, Outgoing.Peer]()

    def due(key: JamBytes, connection: Long, now: Long, lagging: Boolean): Boolean =
      val p = peers.get(key)
      if p == null then true
      else if p.sending then false
      else if lagging then now - p.sentAt >= LagResendMillis
      else if p.delivered then p.connection != connection
      else now >= p.retryAt

    def begin(key: JamBytes, connection: Long, now: Long): Unit =
      peers.compute(
        key,
        (_, p) => Option(p).getOrElse(Outgoing.Fresh).copy(sending = true, sentAt = now, connection = connection)
      ): Unit

    def settle(key: JamBytes, connection: Long, sent: Boolean, now: Long): Unit =
      peers.computeIfPresent(
        key,
        (_, p) =>
          if p.connection != connection then p.copy(sending = false)
          else if sent then p.copy(sending = false, delivered = true, failures = 0)
          else
            val failures = p.failures + 1
            p.copy(sending = false, delivered = false, failures = failures, retryAt = now + backoff(failures))
      ): Unit

    def sentAt(key: JamBytes): Long =
      val p = peers.get(key)
      if p == null then 0L else p.sentAt

  private final case class Resend(sentAt: Long, order: Long, out: Outgoing, conn: PeerConnection)
  private object Resend:
    val earliestFirst: Ordering[Resend] = Ordering.by(r => (r.sentAt, r.order))
    val latestFirst: Ordering[Resend] = earliestFirst.reverse

  private[node] object Outgoing:
    private[AuditorService] final case class Peer(
        connection: Long,
        sending: Boolean,
        delivered: Boolean,
        sentAt: Long,
        retryAt: Long,
        failures: Int
    )
    private val Fresh = Peer(0L, sending = false, delivered = false, sentAt = 0L, retryAt = 0L, failures = 0)

  private[node] def backoff(failures: Int): Long =
    math.min(ResendMaxMillis, ResendBaseMillis << math.min(math.max(failures - 1, 0), 16))

  private def tallyKey(slot: Long, block: Hash, report: Hash, validator: Int): String =
    f"${blockPrefix(slot, block)}j:${report.toHex}:$validator%04x"

  /** A block's slot and whether it is audited. */
  private[node] final case class Mark(slot: Long, audited: Boolean)

  /** CE 144 announcements and CE 145 judgments that may wait for the audit thread, and the bytes they may hold. */
  val MaxQueuedMessages: Int = 4096
  val MaxQueuedBytes: Long = 32L * 1024 * 1024

  val MaxAnnouncementsPerMessage: Int = 4096

  val PendingAnnouncementsPerPeer: Int = 16

  /** Judgments kept per validator for reports no tracked block holds yet. A validator draws at most
    * [[AuditSelection.InitialCores]] reports of a block in tranche 0; twice that leaves room for a second block
    * still being imported or for later-tranche picks.
    */
  val PendingJudgmentsPerValidator: Int = 2 * AuditSelection.InitialCores

  val MaxFinalizedAuditSeconds: Long = 600L

  val MaxUntrackedAudits: Int = 64
  val UntrackedAuditMillis: Long = 600_000L

  private[node] final class Checks:
    val vrfs = new java.util.concurrent.atomic.AtomicLong()

  val AttemptsPerAnnouncer: Int = 3

  val MaxRefusedBlocks: Int = 1024

  private[node] final class RefusedBlocks(capacity: Int):
    private val blocks = mutable.LinkedHashSet.empty[Hash]

    def note(block: Hash): Unit = synchronized {
      blocks += block
      while blocks.size > capacity do blocks.remove(blocks.head)
    }

    def take(block: Hash): Boolean = synchronized(blocks.remove(block))

  private val NoOne: scala.collection.Set[Int] = Set.empty[Int]

  /** CE 147 against up to `maxPeers` open peers in turn, within `totalBudgetMs` overall. Each peer gets its share of
    * the budget, so a silent one leaves time for the others.
    */
  private[node] def fetchBundleDirect(
      erasureRoot: Hash,
      peers: Iterable[PeerConnection],
      totalBudgetMs: Long = 15000,
      maxPeers: Int = 3,
      telemetry: Option[Telemetry] = None
  ): Option[Array[Byte]] =
    val deadline = System.currentTimeMillis() + totalBudgetMs
    val perPeer = totalBudgetMs / math.max(1, maxPeers)
    val candidates = peers.iterator.filter(_.isOpen).take(maxPeers)
    var result: Option[Array[Byte]] = None
    while result.isEmpty && candidates.hasNext && System.currentTimeMillis() < deadline do
      result = fetchBundleFrom(candidates.next(), erasureRoot, math.min(deadline, System.currentTimeMillis() + perPeer), telemetry)
    result

  /** One CE 147 request/response attempt against `conn`, bounded by the
    * shared absolute `deadline` (not a fixed per-call duration) so a peer
    * that stalls on `openStream` doesn't get a fresh full timeout budget for
    * the response wait too. Every exit without a bundle (the peer closed
    * with nothing, a timeout, an error) resets the stream, so neither side
    * keeps it; with a bundle in hand only the peer's FIN is outstanding.
    */
  private[node] def fetchBundleFrom(
      conn: PeerConnection,
      erasureRoot: Hash,
      deadline: Long,
      telemetry: Option[Telemetry] = None
  ): Option[Array[Byte]] =
    def left = deadline - System.currentTimeMillis()
    val sending = telemetry.flatMap(_.sendingBundleRequest(conn.peerKey))
    val got = StreamRequest
      .exchange(
        conn,
        StreamKind.BundleRequest,
        Seq(erasureRoot.bytes.toArray),
        left,
        () => left,
        StreamRequest.Until.FirstMessage,
        maxMessages = 1,
        onSent = () => telemetry.foreach(_.bundleRequestSent(sending))
      )
      .left
      .map(_.message)
      .flatMap(_.headOption.toRight("refused: no bundle")) // empty: the peer holds nothing, or declined
    telemetry.foreach(t => got.fold(why => t.bundleRequestFailed(sending, why), _ => t.bundleTransferred(sending)))
    got.toOption
