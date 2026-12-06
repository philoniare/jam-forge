package io.forge.jam.node

import com.typesafe.scalalogging.LazyLogging
import io.forge.jam.core.{Hashing, JamBytes}
import io.forge.jam.core.primitives.{BandersnatchPublicKey, Hash, Timeslot, ValidatorIndex}
import io.forge.jam.core.types.block.{Block, Extrinsic}
import io.forge.jam.core.primitives.Ed25519Signature
import io.forge.jam.protocol.dispute.DisputeBuilder
import io.forge.jam.protocol.state.TrieBackedJamStateBridges.DisputeBridge
import io.forge.jam.core.types.header.Header
import io.forge.jam.core.types.tickets.TicketEnvelope
import io.forge.jam.crypto.{BandersnatchVrf, SigningContext}
import io.forge.jam.protocol.pipeline.{BlockPipeline, ExtrinsicHashing, StageTimers}
import io.forge.jam.protocol.preimage.PreimageTransition
import io.forge.jam.protocol.safrole.SafroleTransition
import io.forge.jam.protocol.safrole.SafroleTypes.{SafroleInput, TicketsOrKeys}
import io.forge.jam.vrfs.BandersnatchWrapper
import spire.math.UInt

/** Authors blocks when one of this node's validator keys owns the sealing
  * slot. `guard` is asked before a block is made for a slot and once it is sealed: a node's guard
  * ([[EquivocationGuard]]) keeps it from sealing two blocks for one slot.
  */
final class BlockAuthor(
    chain: ChainReader,
    validators: Seq[ValidatorKeySet],
    pools: ExtrinsicPools = new ExtrinsicPools,
    /** Own tickets (id bytes → keys, attempt), populated by TicketService. */
    ownTickets: java.util.concurrent.ConcurrentHashMap[Hash, (ValidatorKeySet, spire.math.UByte)] =
      new java.util.concurrent.ConcurrentHashMap(),
    guard: AuthoringGuard = AuthoringGuard.none
) extends LazyLogging:

  private val ourBandersnatchKeys: Map[BandersnatchPublicKey, ValidatorKeySet] =
    validators.map(v => v.bandersnatchKey -> v).toMap

  /** Ticket ids our keys win with under one seal entropy, by id: (keys, attempt). A ticket's id is the VRF output
    * of its key over `jam_ticket_seal ++ entropy ++ attempt`, which is also what the seal for its slot outputs, so
    * the ids follow from the keys alone. Remembered for the last entropy (one epoch's sealing).
    */
  @volatile private var derivedTickets: (JamBytes, Map[Hash, (ValidatorKeySet, spire.math.UByte)]) = null

  private def derivedTicketIds(sealEntropy: Array[Byte]): Map[Hash, (ValidatorKeySet, spire.math.UByte)] =
    val key = JamBytes(sealEntropy)
    val cached = derivedTickets
    if cached != null && cached._1 == key then cached._2
    else
      val entries = SafroleTransition.maxTicketEntries(chain.stateView().validators.current.size, chain.config)
      val ids = (for
        ks <- validators
        attempt <- 0 until entries
        output <- BandersnatchVrf.getVrfOutput(
          BandersnatchWrapper.thinVrfSign(
            ks.bandersnatchSecret,
            SigningContext.safroleTicketInputData(sealEntropy, attempt.toByte),
            Array.emptyByteArray
          )
        )
      yield Hash(output) -> (ks, spire.math.UByte(attempt))).toMap
      derivedTickets = (key, ids)
      ids

  /** Our keys and attempt for ticket `id`: from the tickets this process generated, or else derived from our keys,
    * so a ticket made before a restart (or by another process holding the same keys) still seals its slot.
    */
  private[node] def ownTicket(id: Hash, sealEntropy: Array[Byte]): Option[(ValidatorKeySet, spire.math.UByte)] =
    Option(ownTickets.get(id)).orElse(derivedTicketIds(sealEntropy).get(id))

  /** Try to author a block for `slot` on top of the current best head.
    * Returns the block when one of our keys owns the slot and the guard lets it be sealed.
    */
  def tryAuthor(slot: Long, withDisputes: Boolean = true, started: Hash => Unit = _ => ()): Option[Block] =
    val best = chain.best
    if slot <= best.slot then return None
    if !guard.mayAuthor(slot) then return None

    val preView = chain.stateViewOf(best)
    if slot <= preView.timeslot then return None

    val slotIndex = (slot % chain.config.epochLength).toInt
    val inParentEpoch = slot / chain.config.epochLength == preView.timeslot / chain.config.epochLength
    val knownSealer =
      if inParentEpoch then sealerOf(preView.gamma.st, slotIndex, BlockAuthor.sealEntropy(preView.entropy.pool)) else None
    if inParentEpoch then
      if knownSealer.isEmpty then return None
      started(best.hash)

    var entropySignature: (ValidatorKeySet, Array[Byte], Array[Byte]) | Null = null
    def entropyVrfOf(keys: ValidatorKeySet, sealVrfInput: Array[Byte]): Array[Byte] =
      val made = entropySignature
      if made != null && (made._1 eq keys) && java.util.Arrays.equals(made._2, sealVrfInput) then made._3
      else
        val ownKey = JamBytes(keys.bandersnatchPublic)
        val signature = StageTimers.time("author/entropy-vrf")(Option(prepared.remove(slot))
          .filter(p => p.key == ownKey && java.util.Arrays.equals(p.sealInput, sealVrfInput))
          .fold(BlockAuthor.entropySignature(keys, sealVrfInput))(_.entropyVrf))
        entropySignature = (keys, sealVrfInput, signature)
        signature

    val open = if executeOnce then knownSealer.flatMap(_ => chain.executionStateOf(best)) else None
    val entropy: Option[Hash] =
      for
        _ <- open
        (keys, sealVrfInput) <- knownSealer
      yield io.forge.jam.protocol.pipeline.InputExtractor.entropyOutput(entropyVrfOf(keys, sealVrfInput))

    // Candidate tickets while the submission window is open: entered for
    // this slot's epoch, ascending id, not already accumulated, only those
    // the accumulator will retain, at most Cmaxblocktickets. A new epoch
    // starts with an empty accumulator and rotates η_1 into η_2
    val phase = (slot % chain.config.epochLength).toInt
    val epoch = slot / chain.config.epochLength
    val sameEpoch = inParentEpoch
    val accumulatedIds = if sameEpoch then preView.gamma.a.map(_.id).toSet else Set.empty
    val ticketEntropy = preView.entropy.pool.lift(if sameEpoch then 2 else 1).getOrElse(Hash.zero)
    val candidateTickets =
      if phase < chain.config.ticketCutoff then
        pools.takeTickets(
          epoch,
          ticketEntropy,
          accumulatedIds,
          chain.config.maxTicketsPerExtrinsic,
          chain.config.epochLength
        )
      else List.empty

    val disputes =
      StageTimers.time("author/disputes")(if withDisputes then BlockAuthor.disputes(pools, preView, chain) else DisputeBuilder.empty)

    // Run Safrole for the target slot (with the real ticket extrinsic) to
    // obtain the posterior sealer sequence and header markers. The view is a
    // throwaway (never committed). A rejected ticket set falls back to an
    // empty extrinsic rather than stalling authoring. Its offenders are ψ'_o, this block's disputes included, as
    // the import's (BlockPipeline.posteriorOffenders, GP eq:blacklistfilter).
    def runSafrole(
        tickets: List[(Hash, TicketEnvelope)],
        on: Option[io.forge.jam.protocol.importing.BlockImporter.OpenState] = None
    ) =
      val v = on.fold(chain.stateViewOf(best))(_.view)
      v.postOffenders = BlockPipeline.posteriorOffenders(v.psi.offenders, disputes.dispute)
      SafroleTransition
        .stfView(
          SafroleInput(
            slot = slot,
            entropy = on.flatMap(_ => entropy).getOrElse(Hash(new Array[Byte](32))),
            extrinsic = tickets.map(_._2)
          ),
          v
        )
        .map(out => (v, out, tickets))

    var builtOn = open.filter(_ => entropy.isDefined)
    val (view, markers, includedTickets) =
      StageTimers.time("author/safrole")(runSafrole(candidateTickets, builtOn)) match
        case Right(res) => res
        case Left(_) if builtOn.isDefined && candidateTickets.isEmpty =>
          builtOn = None
          runSafrole(Nil) match
            case Right(res) => res
            case Left(err) =>
              logger.debug(s"safrole rejected slot $slot: $err")
              return None
        case Left(err1) if candidateTickets.nonEmpty =>
          builtOn = None
          // Keep the tickets that pass on their own (ascending, so each kept
          // set stays ordered) and drop only the failures from the pool.
          val kept = candidateTickets.foldLeft(List.empty[(Hash, TicketEnvelope)]) {
            (acc, t) => if runSafrole(acc :+ t).isRight then acc :+ t else acc
          }
          val dropped = candidateTickets.filterNot(kept.contains)
          logger.warn(
            s"ticket extrinsic rejected ($err1); dropped ${dropped.size} of ${candidateTickets.size} ticket(s)"
          )
          pools.removeTickets(dropped.map(_._1))
          runSafrole(kept) match
            case Right(res) => res
            case Left(err) =>
              logger.debug(s"safrole rejected slot $slot: $err")
              return None
        case Left(err) =>
          logger.debug(s"safrole rejected slot $slot: $err")
          return None

    // Posterior sealer entry for the slot.
    val (keys, sealVrfInput) = sealerOf(view.gamma.st, slotIndex, BlockAuthor.sealEntropy(view.entropy.pool)) match
      case Some(sealer) => sealer
      case None         => return None
    if !inParentEpoch then started(best.hash)
    if !knownSealer.exists((k, in) => (k eq keys) && java.util.Arrays.equals(in, sealVrfInput)) then builtOn = None

    // authorIndex is the position of the sealing key in the active set.
    val authorIndex = view.validators.current.indexWhere(vk =>
      java.util.Arrays.equals(vk.bandersnatch.bytes.toArray, keys.bandersnatchPublic)
    )
    if authorIndex < 0 then
      logger.warn("sealing key not in the active validator set")
      return None

    // Guarantees that can no longer go in a block on `best` leave the pool, so they don't fail the import.
    val ancestors = StageTimers.time("author/ancestors")(chain.ancestorsOf(best.hash, best.stateRoot, slot))
    val recent = view.beta.history.map(_.headerHash).toSet + best.hash
    val stale = StageTimers.time("author/stale-guarantees")(
      pools.pendingGuarantees.filterNot(BlockAuthor.guaranteeUsable(_, slot, recent, ancestors, chain.config))
    )
    if stale.nonEmpty then
      logger.info(s"dropping ${stale.size} guarantee(s) no longer valid at slot $slot")
      pools.removeGuarantees(stale)

    // A preimage another block already provided would fail the import (PreimageUnneeded); one not requested yet waits.
    val preimageState = pools.pendingPreimages.map(p => p -> BlockAuthor.preimageRequest(p, preView)).toMap
    val provided = preimageState.collect { case (p, Some(false)) => p }
    if provided.nonEmpty then
      logger.info(s"dropping ${provided.size} preimage(s) already provided")
      pools.removePreimages(provided)

    if !disputes.isEmpty then
      logger.warn(
        s"authoring ${disputes.dispute.verdicts.size} verdict(s), ${disputes.dispute.culprits.size} culprit(s), " +
          s"${disputes.dispute.faults.size} fault(s)"
      )

    val plan = StageTimers.time("author/plan")(AuthoringPlan.plan(
      view,
      priorTau = preView.timeslot,
      priorKappa = preView.validators.current,
      priorLambda = preView.validators.previous,
      disputes = disputes.dispute,
      slot = slot,
      parent = best.hash,
      parentStateRoot = best.stateRoot,
      assurances = pools.takeAssurances(best.hash),
      guarantees = pools.guaranteesByArrival,
      ancestry = ancestors,
      config = chain.config,
      applyReports = builtOn.isDefined
    ))
    if plan.droppedGuarantees.nonEmpty || plan.droppedAssurances.nonEmpty then
      logger.warn(
        s"leaving out ${plan.droppedGuarantees.size} guarantee(s) and ${plan.droppedAssurances.size} assurance(s) " +
          s"that no longer pass at slot $slot"
      )
      pools.removeGuarantees(plan.droppedGuarantees)
      pools.removeAssurances(plan.droppedAssurances)

    // Fill from the pools.
    val extrinsic = Extrinsic(
      tickets = includedTickets.map(_._2),
      preimages = PreimageTransition.withinExtrinsicLimits(
        pools.takePreimages(p => preimageState.get(p).forall(_.contains(true)))
      ),
      guarantees = plan.guarantees,
      assurances = plan.assurances,
      disputes = disputes.dispute
    )
    val extrinsicHash = StageTimers.time("author/extrinsic-hash")(ExtrinsicHashing.computeExtrinsicHash(extrinsic, chain.config))

    val entropyVrf = entropyVrfOf(keys, sealVrfInput)

    val headerCodec =
      Header.headerCodec(chain.config.epochLength)
    val unsealed = Header(
      parent = best.hash,
      parentStateRoot = best.stateRoot,
      extrinsicHash = extrinsicHash,
      slot = Timeslot(UInt(slot.toInt)),
      epochMark = markers.epochMark,
      ticketsMark = markers.ticketsMark,
      offendersMark = disputes.offendersMark.map(k => Hash(k.bytes)),
      authorIndex = ValidatorIndex(authorIndex),
      entropySource = JamBytes(entropyVrf),
      seal = JamBytes.zeros(96)
    )

    // Seal over the serialized header sans seal.
    val unsignedHeaderBytes =
      headerCodec.encode(unsealed).dropRight(96)
    val seal =
      StageTimers.time("author/seal")(BandersnatchWrapper.thinVrfSign(keys.bandersnatchSecret, sealVrfInput, unsignedHeaderBytes))
    val block = Block(unsealed.copy(seal = JamBytes(seal)), extrinsic)
    if !guard.sealing(slot, Hashing.blake2b256(headerCodec.encode(block.header)), block) then
      logger.warn(s"block for slot $slot sealed but not released: this node may no longer author the slot")
      return None

    pools.removeTickets(includedTickets.map(_._1))
    lastExecuted = builtOn.filter(_ => plan.executed).map(state =>
      (block, io.forge.jam.protocol.importing.BlockImporter.Executed(state, preView.timeslot, markers, plan.availableReports))
    ).orNull
    logger.info(
      s"authored block for slot $slot (author index $authorIndex, " +
        s"${extrinsic.tickets.size} tickets, ${extrinsic.guarantees.size} guarantees, " +
        s"${extrinsic.assurances.size} assurances)"
    )
    Some(block)

  @volatile private[node] var executeOnce: Boolean = true

  @volatile private var lastExecuted: (Block, io.forge.jam.protocol.importing.BlockImporter.Executed) | Null = null

  def executedFor(block: Block): Option[io.forge.jam.protocol.importing.BlockImporter.Executed] =
    Option(lastExecuted).collect { case (built, executed) if built eq block => executed }

  private val prepared = new java.util.concurrent.ConcurrentHashMap[Long, BlockAuthor.Prepared]()

  def prepare(slot: Long): Boolean =
    val best = chain.best
    val view = chain.stateViewOf(best)
    val e = chain.config.epochLength
    if slot <= view.timeslot || slot / e != view.timeslot / e then false
    else
      sealerOf(view.gamma.st, (slot % e).toInt, BlockAuthor.sealEntropy(view.entropy.pool)) match
        case None => false
        case Some((keys, sealInput)) =>
          val entropyVrf = BlockAuthor.entropySignature(keys, sealInput)
          prepared.put(slot, BlockAuthor.Prepared(JamBytes(keys.bandersnatchPublic), sealInput, entropyVrf))
          prepared.keySet.removeIf(_ < slot - e)
          true

  private[node] def preparedFor(slot: Long): Boolean = prepared.containsKey(slot)

  private def sealerOf(st: TicketsOrKeys, slotIndex: Int, sealEntropy: Array[Byte])
      : Option[(ValidatorKeySet, Array[Byte])] =
    st match
      case TicketsOrKeys.Keys(sealerKeys) =>
        ourBandersnatchKeys.get(sealerKeys(slotIndex)).map(ks => (ks, SigningContext.fallbackSealInputData(sealEntropy)))
      case TicketsOrKeys.Tickets(marks) =>
        val mark = marks(slotIndex)
        ownTicket(Hash(mark.id.toArray), sealEntropy).collect {
          case (ks, attempt) if attempt == mark.attempt =>
            (ks, SigningContext.safroleTicketInputData(sealEntropy, attempt.toByte))
        }

object BlockAuthor:

  private[node] final case class Prepared(key: JamBytes, sealInput: Array[Byte], entropyVrf: Array[Byte])

  private[node] def entropySignature(keys: ValidatorKeySet, sealVrfInput: Array[Byte]): Array[Byte] =
    val preSeal = BandersnatchWrapper.thinVrfSign(keys.bandersnatchSecret, sealVrfInput, Array.empty)
    BandersnatchWrapper.thinVrfSign(
      keys.bandersnatchSecret,
      SigningContext.entropyInputData(BandersnatchWrapper.getThinVrfOutput(preSeal)),
      Array.empty
    )

  private[node] def sealEntropy(pool: Seq[Hash]): Array[Byte] =
    if pool.length > 3 then pool(3).bytes else new Array[Byte](32)

  /** The disputes extrinsic for a block on the state `prior`: verdicts built from the pooled judgments on reports
    * someone judged invalid, the guarantors of each (from the credentials of the block that included it, resolved
    * against that block's validator sets) as culprits. Evidence too old for a verdict is pruned first.
    */
  def disputes(pools: ExtrinsicPools, prior: io.forge.jam.protocol.state.TrieBackedJamState, chain: ChainReader)
      : DisputeBuilder.Built =
    val state = DisputeBridge.extract(prior)
    val epochLength = chain.config.epochLength
    pools.pruneDisputes(state.tau / epochLength, epochLength, (state.psi.good ++ state.psi.bad ++ state.psi.wonky).toSet)
    val disputed = pools.disputed
    if disputed.isEmpty then DisputeBuilder.empty
    else
      val evidence = disputed.map { d =>
        val guarantors = d.credentials.toList.flatMap { (parent, _, sigs) =>
          chain.stateViewAt(parent).toList.flatMap { pv =>
            // An index is into the current set, or the previous one for a report of the last rotation before an
            // epoch change; the builder keeps the key the signature verifies under.
            val sets = List(pv.validators.current, pv.validators.previous)
            sigs.flatMap((i, sig) =>
              sets.flatMap(_.lift(i)).map(vk => DisputeBuilder.Credential(vk.ed25519, Ed25519Signature(sig)))
            )
          }
        }
        DisputeBuilder.Evidence(
          d.reportHash,
          d.epoch,
          d.judgments.map((v, valid, sig) => DisputeBuilder.Judgment(v, valid, Ed25519Signature(sig))),
          guarantors
        )
      }
      DisputeBuilder.build(evidence, state, chain.config)


  /** The reporting checks that a guarantee fails just by ageing: its rotation is the current or the
    * previous one, its anchor is in recent history, and its lookup anchor is an ancestor at most L slots old.
    */
  def guaranteeUsable(
      g: io.forge.jam.core.types.extrinsic.GuaranteeExtrinsic,
      slot: Long,
      recent: Set[Hash],
      ancestors: List[io.forge.jam.protocol.report.ReportTypes.AncestorHeader],
      config: io.forge.jam.core.ChainConfig
  ): Boolean =
    val ctx = g.report.context
    val lookupSlot = ctx.lookupAnchorSlot.toLong
    io.forge.jam.protocol.report.GuarantorAssignment.rotationInWindow(g.slot.toLong, slot, config) &&
    g.slot.toLong <= slot &&
    recent.contains(ctx.anchor) &&
    slot - lookupSlot <= config.maxLookupAnchorAge &&
    ancestors.exists(a => a.headerHash == ctx.lookupAnchor && a.slot == lookupSlot)

  /** Some(true) when `p` is requested and not provided yet, Some(false) when already provided, None when not
    * requested (Y(a_l)).
    */
  def preimageRequest(
      p: io.forge.jam.core.types.extrinsic.Preimage,
      state: io.forge.jam.protocol.state.TrieBackedJamState
  ): Option[Boolean] =
    import io.forge.jam.protocol.state.StateKey
    val blob = p.blob.toArray
    val hash = JamBytes(Hashing.blake2b256(blob).bytes)
    val key = StateKey.computePreimageInfoStateKey(p.requester.toLong, blob.length, hash)
    state.storage.readTrie(key).map(StateKey.isUnprovidedRequest)
