package io.forge.jam.node

import java.util.concurrent.{CompletableFuture, ConcurrentLinkedQueue, CountDownLatch, ExecutorService, Executors, TimeUnit}
import java.util.concurrent.atomic.{AtomicInteger, AtomicLong}

import io.forge.jam.core.{ChainConfig, Hashing, JamBytes, constants}
import io.forge.jam.core.codec.JamCodecs.encode
import io.forge.jam.core.primitives.{CoreIndex, Ed25519Signature, Gas, Hash, Timeslot, ValidatorIndex}
import io.forge.jam.core.types.block.Block
import io.forge.jam.core.types.context.Context
import io.forge.jam.core.types.dispute.GuaranteeSignature
import io.forge.jam.core.types.extrinsic.{AssuranceExtrinsic, GuaranteeExtrinsic}
import io.forge.jam.core.types.work.PackageSpec
import io.forge.jam.core.types.workpackage.{AvailabilityAssignment, WorkReport}
import io.forge.jam.crypto.{BandersnatchVrf, Ed25519ZebraWrapper}
import io.forge.jam.network.{Loopback, MessageStream, PeerConnection, PeerStreamHandler, StreamKind}
import io.forge.jam.protocol.state.TrieBackedJamState
import io.forge.jam.vrfs.BandersnatchWrapper
import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import spire.math.{UInt, UShort}

import AuditSelection.*

class AuditorTranchesSpec extends AnyFunSuite with Matchers with NodeFixture:

  private val devKeys = (0 until 6).map(ValidatorKeySet.dev)
  private val TickMillis = 10L

  private final class FakeChain(real: ChainManager, block: Block, blockHash: Hash, report: WorkReport) extends ChainReader:
    @volatile var parentStateMissing = false

    @volatile var bestSlot: Option[Long] = None
    @volatile var finalizedSlot: Option[Long] = None
    def config: ChainConfig = real.config
    def best: ChainHead = bestSlot.fold(real.best)(s => real.best.copy(slot = s))
    def finalized: ChainHead = finalizedSlot.fold(real.finalized)(s => real.finalized.copy(slot = s))
    def nextBlockSlot: Long = real.nextBlockSlot
    def hasBlock(h: Hash): Boolean = h == blockHash || real.hasBlock(h)
    def block(h: Hash): Option[Block] = if h == blockHash then Some(block) else real.block(h)
    def slotOf(h: Hash): Option[Long] = if h == blockHash then Some(block.header.slot.toLong) else real.slotOf(h)
    def stateView(): TrieBackedJamState = real.stateView()
    def stateViewOf(head: ChainHead): TrieBackedJamState = real.stateViewOf(head)
    def stateViewAtRoot(root: Hash): TrieBackedJamState = real.stateViewAtRoot(root)
    def stateViewAt(h: Hash): Option[TrieBackedJamState] =
      if h != block.header.parent then real.stateViewAt(h)
      else if parentStateMissing then None
      else
        real.stateViewAt(h).map { v =>
          val guarantee = GuaranteeExtrinsic(report, Timeslot(UInt(0)), Nil)
          v.cores.reports = Some(AvailabilityAssignment(guarantee, 0L)) :: List.fill(config.coresCount - 1)(None)
          v
        }
    def stateAtRoot(root: Hash) = real.stateAtRoot(root)
    def readRawState(k: JamBytes): Option[JamBytes] = real.readRawState(k)
    private[node] def ancestorsOf(parent: Hash, parentPostRoot: Hash, slot: Long) = real.ancestorsOf(parent, parentPostRoot, slot)

  private final class Fixture(
      make: () => AuditorService,
      val chain: FakeChain,
      val store: InMemoryRoleStore,
      val block: Block,
      val blockHash: Hash,
      val report: Hash,
      val now: AtomicLong,
      ticks: AtomicInteger,
      hold: Hold,
      val distribution: DistributionService,
      val step: AtomicLong,
      val pools: ExtrinsicPools,
      val workReport: WorkReport
  ):
    @volatile var auditor: AuditorService = make()
    val guarantee: GuaranteeExtrinsic =
      GuaranteeExtrinsic(
        workReport,
        Timeslot(UInt(7)),
        List(2, 3).map(v => GuaranteeSignature(ValidatorIndex(v), Ed25519Signature(Array.fill[Byte](64)(v.toByte))))
      )
    val guaranteeWire: Guarantee = Guarantee(7L, List(2, 3).map(v => v -> Array.fill[Byte](64)(v.toByte)))

    def signedGuarantee(by: Seq[Int]): Guarantee =
      Guarantee(7L, by.map(v => v -> Ed25519ZebraWrapper.sign(devKeys(v).ed25519Secret, constants.JAM_GUARANTEE_BYTES ++ report.bytes)))

    def include(): Unit = pools.recordCredentials(block.header.parent, 9L, List(guarantee))

    def restart(): Unit =
      auditor.shutdown()
      auditor = make()

    def connect(keys: ValidatorKeySet, failFirst: Int = 0, perStream: Int = 1): Peer =
      val peer = new Peer(perStream)
      val (toPeer, _) = Loopback.pair(new Array[Byte](32), keys.ed25519Public, _ => None, peer.handlers)
      distribution.trackConnection(new Flaky(toPeer, new AtomicInteger(failFirst), peer.opens))
      peer
    val y: Array[Byte] = BandersnatchVrf.getVrfOutput(block.header.entropySource.toArray).get

    def at(seconds: Long): Unit = now.set(seconds * 1000L)

    def settle(): Unit =
      val c = ticks.get
      eventually("an audit tick")(ticks.get > c + 2)
      drain()

    def drain(): Unit = auditor.judgesOf(report): Unit

    def audited: Boolean = auditor.isAudited(blockHash)

    def whileHeld(body: => Unit): Unit =
      val entered = new CountDownLatch(1)
      val release = new CountDownLatch(1)
      hold.latches = Some((entered, release))
      try
        entered.await(20, TimeUnit.SECONDS) shouldBe true
        body
      finally
        hold.latches = None
        release.countDown()

    def track(): Unit = auditor.onImported(ChainHead(blockHash, block.header.slot.toLong, Hash.zero), block)

    def s0(v: Int): Array[Byte] =
      BandersnatchWrapper.thinVrfSign(devKeys(v).bandersnatchSecret, initialInput(y), Array.emptyByteArray)

    def sr(v: Int): Array[Byte] =
      BandersnatchWrapper.thinVrfSign(devKeys(v).bandersnatchSecret, reportInput(y, report), Array.emptyByteArray)

    def trancheOf(v: Int): Int = laterTranche(BandersnatchVrf.getVrfOutput(sr(v)).get, devKeys.size)

    def initial(v: Int): Announcement = Announcement(blockHash, v, Intent.Initial, s0(v))
    def later(v: Int): Announcement = Announcement(blockHash, v, Intent.Later(0), sr(v))

    def announce(v: Int, a: Announcement, source: AnyRef = null): Boolean =
      auditor.receiveAnnouncements(devKeys(v).ed25519Public, encodeAnnouncements(Seq(a)), source)

    def announce0(v: Int, source: AnyRef = null): Boolean = announce(v, initial(v), source)

    def judge(v: Int, valid: Boolean = true): Unit =
      auditor.receiveJudgments(AuditFlood.judgment(v, devKeys(v), report, valid))

    def judgment(v: Int, valid: Boolean, guarantee: Option[Guarantee] = None): Judgment =
      val context = if valid then constants.JAM_VALID_BYTES else constants.JAM_INVALID_BYTES
      Judgment(0L, v, guarantee, report, Ed25519ZebraWrapper.sign(devKeys(v).ed25519Secret, context ++ report.bytes))

    def negative(v: Int, guarantee: Guarantee = guaranteeWire): Array[Byte] =
      encodeJudgments(Seq(judgment(v, valid = false, Some(guarantee))))

    def publish(keys: ValidatorKeySet, messages: Array[Byte]*): Unit =
      val handler: PeerStreamHandler = auditor.judgmentHandler
      val (toAuditor, _) = Loopback.pair(
        keys.ed25519Public,
        new Array[Byte](32),
        _ => None,
        kind => Option.when(kind == StreamKind.JudgmentPublication)(handler)
      )
      val stream = toAuditor.openStream(StreamKind.JudgmentPublication).get(10, TimeUnit.SECONDS)
      messages.foreach(stream.send)
      stream.finish()

  private final class Peer(perStream: Int = 1):
    val announcements = new ConcurrentLinkedQueue[Array[Byte]]()
    val judgments = new ConcurrentLinkedQueue[Array[Byte]]()
    val opens = new AtomicInteger()
    def received: (Int, Int) = (announcements.size, judgments.size)
    val handlers: Byte => Option[PeerStreamHandler] = kind =>
      if kind == StreamKind.AuditAnnouncement then
        Some((_: PeerConnection, stream: MessageStream) =>
          var n = 0
          stream.onMessage { m =>
            announcements.add(m)
            n += 1
            if n == perStream then stream.finish()
          }
          ()
        )
      else if kind == StreamKind.JudgmentPublication then
        Some((_: PeerConnection, stream: MessageStream) =>
          stream.onMessage { m =>
            judgments.add(m)
            stream.finish()
          }
          ()
        )
      else None

  private final class Flaky(inner: PeerConnection, failures: AtomicInteger, opens: AtomicInteger) extends PeerConnection:
    export inner.{initiator, openedAtMillis, peerKey, peerPublicKey, negotiatedAlpn, holdInbound, releaseInbound}
    export inner.{heldInboundBytes, pendingOutboundBytes, droppedOutboundMessages, close, isOpen, openStreamCount}
    export inner.remoteAddress
    def openStream(kind: Byte): CompletableFuture[? <: MessageStream] =
      opens.incrementAndGet()
      if failures.getAndDecrement() > 0 then CompletableFuture.failedFuture(new java.io.IOException("stream refused"))
      else inner.openStream(kind)

  private final class Hold:
    @volatile var latches: Option[(CountDownLatch, CountDownLatch)] = None
    def apply(): Unit = latches.foreach { (entered, release) =>
      entered.countDown()
      release.await(20, TimeUnit.SECONDS): Unit
    }

  private def eventually(what: String, seconds: Int = 20)(cond: => Boolean): Unit =
    val deadline = System.currentTimeMillis() + seconds * 1000L
    while !cond && System.currentTimeMillis() < deadline do Thread.sleep(2)
    if !cond then fail(s"timed out waiting for: $what")

  private def withAuditor(body: Fixture => Unit): Unit = withAuditorKeys(Nil, BandersnatchWrapper.thinVrfSign)(body)

  private def withAuditorKeys(
      ownKeys: Seq[ValidatorKeySet],
      vrfSign: (Array[Byte], Array[Byte], Array[Byte]) => Array[Byte],
      audit: Option[WorkReport => Option[Boolean]] = None,
      egressOf: () => ExecutorService = () => Executors.newSingleThreadExecutor(),
      maxResendsPerTick: Int = AuditorService.MaxResendsPerTick,
      wireFormat: AuditWireFormat = AuditWireFormat.Current
  )(body: Fixture => Unit): Unit =
    val genesis = loadGenesis().getOrElse(cancel("dev genesis (jamtestvectors/traces/fuzzy/genesis.json) not available"))
    val spec = ChainSpec(
      id = "auditor-tranches",
      config = ChainConfig.TINY,
      genesisHeaderBytes = Some(genesis.header.encode.toArray),
      explicitGenesisHash = None,
      genesisState = genesis.state.keyvals,
      bootnodes = Nil
    )
    val dir = tempDir("jam-audit-tranches")
    var node: JamNode = null
    val threads = new NodeThreads
    val egress = egressOf()
    try
      node = new JamNode(spec, NodeConfig(dataDir = dir, slotTicking = false))
      node.chain.initializeOrRestore(spec)
      val validators = node.chain.stateView().validators.current
      devKeys.indices.foreach(i => validators(i).ed25519.bytes.toSeq shouldBe devKeys(i).ed25519Public.toSeq)
      val authored = new BlockAuthor(node.chain, devKeys).tryAuthor(1).getOrElse(fail("slot 1 not authored"))
      val assurances = (0 until 5).toList.map(i =>
        AssuranceExtrinsic(authored.header.parent, JamBytes(Array[Byte](1)), ValidatorIndex(i), Ed25519Signature(new Array[Byte](64)))
      )
      val block = authored.copy(extrinsic = authored.extrinsic.copy(assurances = assurances))
      val blockHash = Hashing.blake2b256("audited block".getBytes("UTF-8"))
      val report = WorkReport(
        packageSpec = PackageSpec(Hashing.blake2b256("package".getBytes("UTF-8")), UInt(0), Hash.zero, UShort(0), Hash.zero, UShort(0)),
        context = Context(Hash.zero, Timeslot(UInt(0)), Hash.zero, Hash.zero, Hash.zero, Timeslot(UInt(0)), Hash.zero, Nil),
        coreIndex = CoreIndex(0),
        authorizerHash = Hash.zero,
        authGasUsed = Gas(0),
        authOutput = JamBytes.empty,
        segmentRootLookup = Nil,
        results = Nil
      )
      val chain = new FakeChain(node.chain, block, blockHash, report)
      val now = new AtomicLong(1000L)
      val ticks = new AtomicInteger()
      val hold = new Hold
      val step = new AtomicLong(0L)
      val clock: () => Long = () =>
        if Thread.currentThread.getName.startsWith("jam-audit") then
          ticks.incrementAndGet()
          hold()
          now.addAndGet(step.get)
        else now.get
      val store = new InMemoryRoleStore
      val make = () =>
        new AuditorService(
          chain,
          node.distribution,
          node.shards,
          node.pools,
          ownKeys,
          egress,
          trancheOrigin = (_, _) => 0L,
          clock = clock,
          tickMillis = TickMillis,
          store = store,
          threads = threads,
          vrfSign = vrfSign,
          audit = audit,
          maxResendsPerTick = maxResendsPerTick,
          wireFormat = wireFormat
        )
      val f = Fixture(make, chain, store, block, blockHash, Hashing.blake2b256(report.encode.toArray), now, ticks, hold, node.distribution, step, node.pools, report)
      try body(f)
      finally f.auditor.shutdown()
    finally
      threads.close()
      egress.shutdownNow()
      if node != null then node.shutdownStorageOnly()
      cleanup(dir)

  test("U(r): a tranche whose announcers all judged positively counts once it is 2 s old") {
    withAuditor { f =>
      f.track()
      f.announce0(1) shouldBe true
      f.settle()
      f.auditor.announcersOf(f.report, 0) shouldBe Set(1)
      f.audited shouldBe false
      f.judge(1); f.drain()
      f.audited shouldBe false
      f.at(2); f.settle()
      f.audited shouldBe true
      f.auditor.auditedStateConsistent shouldBe true
      f.judge(4, valid = false); f.drain()
      f.audited shouldBe false
      f.auditor.auditedStateConsistent shouldBe true
    }
  }

  test("a no-show triggers the next tranche C_noshow-seconds after its announcement; a later announcer that judges fills it") {
    withAuditor { f =>
      f.track()
      f.announce0(2)
      f.at(2); f.settle()
      f.audited shouldBe false
      f.at(20); f.settle()
      f.audited shouldBe false
      f.at(21); f.settle()
      f.audited shouldBe false
      f.trancheOf(3) shouldBe 1
      f.announce(3, f.later(3)) shouldBe true
      f.drain()
      f.auditor.announcersOf(f.report, 1) shouldBe Set(3)
      f.judge(3); f.drain()
      f.audited shouldBe false
      f.at(23); f.settle()
      f.audited shouldBe true
      f.auditor.auditedStateConsistent shouldBe true
    }
  }

  test("a block nobody announces is never audited by tranche age alone; more than two-thirds judging positively audits it") {
    withAuditor { f =>
      f.track()
      f.at(60); f.settle()
      f.audited shouldBe false
      List(0, 2, 3, 4).foreach(v => f.judge(v))
      f.drain()
      f.audited shouldBe false
      f.judge(5); f.drain()
      f.audited shouldBe true
      f.auditor.auditedStateConsistent shouldBe true
    }
  }

  test("U(w): our own positive judgment alone does not audit a report another required auditor has not judged") {
    withOwnJudgment() { f =>
      f.announce0(2) shouldBe true
      f.at(5); f.settle()
      f.auditor.announcersOf(f.report, 0) shouldBe Set(1, 2)
      f.audited shouldBe false
      f.judge(2); f.drain()
      f.audited shouldBe true
      f.auditor.auditedStateConsistent shouldBe true
    }
  }

  test("U(w): our own positive judgment alone does not audit a report someone judged invalid") {
    withOwnJudgment() { f =>
      f.at(5); f.settle()
      f.audited shouldBe true
      f.judge(4, valid = false); f.drain()
      f.audited shouldBe false
      f.auditor.auditedStateConsistent shouldBe true
    }
  }

  test("a block whose parent state is missing is not audited") {
    withAuditor { f =>
      f.chain.parentStateMissing = true
      f.track()
      f.audited shouldBe false
      f.at(30); f.settle()
      f.audited shouldBe false
    }
  }

  private def floodMessage(): Array[Byte] =
    val header = new Array[Byte](32)
    scala.util.Random.nextBytes(header)
    encodeAnnouncements(Seq(Announcement(Hash(header), 0, Intent.Initial, new Array[Byte](96))))

  test("after an announcement was refused while the intake was full in all, only positive judgments count") {
    withAuditor { f =>
      f.track()
      f.settle()
      f.whileHeld {
        (0 until AuditorService.MaxQueuedMessages).foreach { i =>
          f.auditor.receiveAnnouncements(devKeys(5).ed25519Public, floodMessage(), s"flood $i") shouldBe true
        }
        f.announce0(1, source = "validator 1") shouldBe false
      }
      f.drain()
      f.auditor.announcersOf(f.report, 0) shouldBe Set.empty
      f.announce0(1) shouldBe true
      f.judge(1)
      f.at(5); f.settle()
      f.audited shouldBe false
      f.auditor.auditedStateConsistent shouldBe true
      List(0, 2, 3).foreach(v => f.judge(v))
      f.drain()
      f.audited shouldBe false
      f.judge(4)
      f.drain()
      f.audited shouldBe true
      f.auditor.auditedStateConsistent shouldBe true
    }
  }

  test("an announcement refused because its own source has too many waiting marks nothing lost") {
    withAuditor { f =>
      f.track()
      f.settle()
      val source = "validator 1"
      f.whileHeld {
        (1 to AuditorService.MaxQueuedMessages / 4).foreach { _ =>
          f.auditor.receiveAnnouncements(devKeys(1).ed25519Public, floodMessage(), source) shouldBe true
        }
        f.announce0(1, source) shouldBe false
      }
      f.drain()
      f.auditor.announcersOf(f.report, 0) shouldBe Set.empty
      f.announce0(1) shouldBe true
      f.judge(1)
      f.at(2); f.settle()
      f.audited shouldBe true
      f.auditor.auditedStateConsistent shouldBe true
    }
  }

  test("a replayed announcement is dropped with no second verification or store write") {
    withAuditor { f =>
      f.track(); f.settle()
      f.announce0(1) shouldBe true
      f.drain()
      f.auditor.announcersOf(f.report, 0) shouldBe Set(1)
      val stored = f.store.size
      f.auditor.checks.vrfs.get shouldBe 1L
      (1 to 5).foreach(_ => f.announce0(1) shouldBe true)
      f.drain()
      f.auditor.checks.vrfs.get shouldBe 1L
      f.store.size shouldBe stored
    }
  }

  test("an announcement with a bad VRF signature is refused, and a fourth attempt is not verified at all") {
    withAuditor { f =>
      f.track(); f.settle()
      f.announce(1, Announcement(f.blockHash, devKeys.size, Intent.Initial, f.s0(1)))
      f.announce(1, Announcement(f.blockHash, 1, Intent.Later(1), f.sr(1)))
      f.drain()
      f.auditor.checks.vrfs.get shouldBe 0L
      val forged = Announcement(f.blockHash, 2, Intent.Initial, f.s0(3))
      f.announce(2, forged) shouldBe true
      f.drain()
      f.auditor.checks.vrfs.get shouldBe 1L
      (1 to 3).foreach(_ => f.announce(2, forged))
      f.drain()
      f.auditor.checks.vrfs.get shouldBe 3L
      f.announce0(2) shouldBe true
      f.drain()
      f.auditor.checks.vrfs.get shouldBe 3L
      f.auditor.announcersOf(f.report, 0) shouldBe Set.empty
      f.announce0(3) shouldBe true
      f.drain()
      f.auditor.announcersOf(f.report, 0) shouldBe Set(3)
    }
  }

  test("a later announcement counts in its own tranche N(r); from a validator in A(r, 0) it is ignored, and an initial one replaces it") {
    withAuditor { f =>
      f.track(); f.settle()
      f.announce(4, f.later(4)) shouldBe true
      f.drain()
      f.auditor.announcersOf(f.report, f.trancheOf(4)) shouldBe Set(4)
      f.announce0(1)
      f.announce(1, f.later(1))
      f.drain()
      f.auditor.announcersOf(f.report, f.trancheOf(1)) should not contain 1
      f.announce0(4)
      f.drain()
      f.auditor.announcersOf(f.report, 0) shouldBe Set(1, 4)
      f.auditor.announcersOf(f.report, f.trancheOf(4)) should not contain 4
      f.auditor.auditedStateConsistent shouldBe true
    }
  }

  test("a negative judgment makes a report ours to audit without announcing it; S(r) is signed once a later tranche is triggered, once") {
    val later = new AtomicInteger()
    val signer: (Array[Byte], Array[Byte], Array[Byte]) => Array[Byte] = (secret, input, aux) =>
      if input.length == initialInput(new Array[Byte](32)).length then Array.emptyByteArray
      else
        later.incrementAndGet()
        BandersnatchWrapper.thinVrfSign(secret, input, aux)
    withAuditorKeys(Seq(devKeys(1)), signer, Some(_ => Some(true))) { f =>
      val peer = f.connect(devKeys(2))
      f.track()
      (0 until 10).foreach(_ => f.settle())
      later.get shouldBe 0
      f.auditor.responsibilitiesOf(f.blockHash).getOrElse(1, Set.empty) shouldBe Set.empty
      f.judge(3, valid = false)
      eventually("our judgment") { f.drain(); f.auditor.judgesOf(f.report)._1 == Set(1) }
      f.auditor.responsibilitiesOf(f.blockHash)(1) shouldBe Set(f.report)
      eventually("our judgment to reach the peer")(peer.judgments.size == 1)
      f.at(3)
      (0 until 20).foreach(_ => f.settle())
      later.get shouldBe 1
      peer.announcements.size shouldBe 0
    }
  }

  private def withOwnJudgment(
      audits: AtomicInteger = new AtomicInteger(),
      egressOf: () => ExecutorService = () => Executors.newSingleThreadExecutor(),
      maxResendsPerTick: Int = AuditorService.MaxResendsPerTick,
      wireFormat: AuditWireFormat = AuditWireFormat.Current
  )(body: Fixture => Unit): Unit =
    val audit: WorkReport => Option[Boolean] = _ => { audits.incrementAndGet(); Some(true) }
    withAuditorKeys(Seq(devKeys(1)), BandersnatchWrapper.thinVrfSign, Some(audit), egressOf, maxResendsPerTick, wireFormat) { f =>
      f.track()
      f.settle()
      eventually("our positive judgment") { f.drain(); f.auditor.judgesOf(f.report)._1 == Set(1) }
      f.auditor.announcersOf(f.report, 0) shouldBe Set(1)
      body(f)
    }

  private def checkOurs(f: Fixture, peer: Peer): Unit =
    val Right(Seq(a)) = decodeAnnouncements(peer.announcements.peek): @unchecked
    (a.header, a.validator, a.intent) shouldBe (f.blockHash, 1, Intent.Initial)
    BandersnatchVrf.thinVrfVerify(devKeys(1).bandersnatchPublic, initialInput(f.y), Array.emptyByteArray, a.signature)
      .isDefined shouldBe true
    peer.judgments.peek.toSeq shouldBe AuditFlood.judgment(1, devKeys(1), f.report, valid = true).toSeq

  test("our announcement and judgment reach a validator that connects after they were made, once while finality keeps up") {
    withOwnJudgment() { f =>
      val late = f.connect(devKeys(2))
      eventually("both to reach the validator that connected late")(late.received == (1, 1))
      checkOurs(f, late)
      (0 until 10).foreach(_ => f.settle())
      late.received shouldBe (1, 1)
      val other = f.connect(ValidatorKeySet.dev(9))
      (0 until 10).foreach(_ => f.settle())
      other.received shouldBe (0, 0)
    }
  }

  test("a send that failed is tried again after a back-off") {
    withOwnJudgment() { f =>
      val flaky = f.connect(devKeys(3), failFirst = 2)
      eventually("both sends to fail")(flaky.opens.get >= 2)
      (0 until 5).foreach(_ => f.settle())
      flaky.received shouldBe (0, 0)
      flaky.opens.get shouldBe 2 // not again before the back-off
      f.now.addAndGet(AuditorService.ResendBaseMillis)
      eventually("the retries to get through")(flaky.received == (1, 1))
      checkOurs(f, flaky)
    }
  }

  test("a send dropped from a full egress queue is tried again after a back-off") {
    val egress = WorkLimits.dropOldestExecutor("egress-spec", threads = 1, capacity = 1, r => {
      val t = new Thread(r, "egress-spec"); t.setDaemon(true); t
    })
    withOwnJudgment(egressOf = () => egress) { f =>
      val holding = new CountDownLatch(1)
      val release = new CountDownLatch(1)
      egress.execute(() => { holding.countDown(); release.await() })
      val peer =
        try
          holding.await(5, TimeUnit.SECONDS) shouldBe true
          val late = f.connect(devKeys(2))
          eventually("the queued announcement to be dropped")(egress.dropped == 1L)
          (0 until 5).foreach(_ => f.settle())
          egress.dropped shouldBe 1L // not again before the back-off
          late
        finally release.countDown()
      eventually("the judgment that was kept")(peer.received == (0, 1))
      f.now.addAndGet(AuditorService.ResendBaseMillis)
      eventually("the dropped announcement to be sent again")(peer.received == (1, 1))
      checkOurs(f, peer)
    }
  }

  test("while finality lags and the budget is short, what was sent longest ago goes first: judgments are not starved") {
    withOwnJudgment(maxResendsPerTick = 1) { f =>
      val peer = f.connect(devKeys(2))
      eventually("the first sends")(peer.received == (1, 1))
      f.chain.bestSlot = Some(f.block.header.slot.toLong + AuditorService.FinalityLagSlots + 1)
      f.step.set(AuditorService.LagResendMillis)
      eventually("both to be sent again and again") {
        val (announcements, judgments) = peer.received
        announcements >= 4 && judgments >= 4
      }
      f.step.set(0L)
    }
  }

  test("while finality lags they go to every connected validator again at a short interval; once finalized, to nobody") {
    withOwnJudgment() { f =>
      val peer = f.connect(devKeys(2))
      eventually("the first sends")(peer.received == (1, 1))
      f.now.addAndGet(AuditorService.LagResendMillis)
      (0 until 5).foreach(_ => f.settle())
      peer.received shouldBe (1, 1) // finality keeps up: delivered once is enough
      f.chain.bestSlot = Some(f.block.header.slot.toLong + AuditorService.FinalityLagSlots + 1)
      eventually("a resend while finality lags")(peer.received == (2, 2))
      (0 until 5).foreach(_ => f.settle())
      peer.received shouldBe (2, 2)
      f.now.addAndGet(AuditorService.LagResendMillis)
      eventually("another resend")(peer.received == (3, 3))
      f.chain.finalizedSlot = Some(f.block.header.slot.toLong)
      f.settle()
      val sent = peer.received
      val after = f.connect(devKeys(3))
      f.now.addAndGet(2 * AuditorService.LagResendMillis)
      (0 until 10).foreach(_ => f.settle())
      peer.received shouldBe sent
      after.received shouldBe (0, 0)
    }
  }

  private def withOwnNegativeJudgment(included: Boolean = true)(body: Fixture => Unit): Unit =
    withAuditorKeys(Seq(devKeys(1)), BandersnatchWrapper.thinVrfSign, Some(_ => Some(false))) { f =>
      if included then f.include()
      f.track()
      f.settle()
      eventually("our negative judgment") { f.drain(); f.auditor.judgesOf(f.report)._2 == Set(1) }
      body(f)
    }

  test("our negative judgment carries the guarantee of the report it judges") {
    withOwnNegativeJudgment() { f =>
      val peer = f.connect(devKeys(2))
      eventually("the judgment")(peer.judgments.size == 1)
      peer.judgments.peek.toSeq shouldBe f.negative(1).toSeq
    }
  }

  test("after a restart our negative judgment still carries the guarantee") {
    withOwnNegativeJudgment() { f =>
      f.restart()
      f.track()
      f.settle()
      val peer = f.connect(devKeys(2))
      eventually("the judgment after the restart")(peer.judgments.size >= 1)
      peer.judgments.peek.toSeq shouldBe f.negative(1).toSeq
    }
  }

  test("our negative judgment on a report whose guarantee we never saw is recorded but not sent") {
    withOwnNegativeJudgment(included = false) { f =>
      val peer = f.connect(devKeys(2))
      eventually("our announcement")(peer.announcements.size == 1)
      (0 until 10).foreach(_ => f.settle())
      peer.judgments.size shouldBe 0
      f.pools.judgmentsFor(f.report) shouldBe Map(1 -> false)
    }
  }

  test("our negative judgment held for want of the guarantee is published once a peer's judgment brings it") {
    withOwnNegativeJudgment(included = false) { f =>
      val peer = f.connect(devKeys(2))
      eventually("our announcement")(peer.announcements.size == 1)
      (0 until 5).foreach(_ => f.settle())
      peer.judgments.size shouldBe 0
      val guarantee = f.signedGuarantee(Seq(2, 5))
      f.publish(devKeys(3), f.negative(4, guarantee))
      val ours = f.negative(1, guarantee)
      eventually("our judgment with the guarantee it brought") {
        peer.judgments.toArray.exists(_.asInstanceOf[Array[Byte]].sameElements(ours))
      }
    }
  }

  test("our negative judgment held for want of the guarantee is published once the report's inclusion is recorded") {
    withOwnNegativeJudgment(included = false) { f =>
      val peer = f.connect(devKeys(2))
      eventually("our announcement")(peer.announcements.size == 1)
      (0 until 5).foreach(_ => f.settle())
      peer.judgments.size shouldBe 0
      f.include()
      eventually("our judgment")(peer.judgments.toArray.exists(_.asInstanceOf[Array[Byte]].sameElements(f.negative(1))))
    }
  }

  test("our positive judgment is the same 103 bytes whether or not we know the report's guarantee") {
    withOwnJudgment() { f =>
      f.include()
      val peer = f.connect(devKeys(2))
      eventually("the judgment")(peer.judgments.size == 1)
      peer.judgments.peek.length shouldBe 103
    }
  }

  test("a peer's judgments are all taken from one message, each negative one with its guarantee") {
    withAuditor { f =>
      f.track()
      f.publish(
        devKeys(3),
        AuditFlood.judgment(2, devKeys(2), f.report, valid = true) ++ f.negative(3) ++
          AuditFlood.judgment(4, devKeys(4), f.report, valid = true)
      )
      eventually("the three judgments") { f.drain(); f.auditor.judgesOf(f.report) == (Set(2, 4), Set(3)) }
    }
  }

  test("a new negative judgment is forwarded to the auditors among our peers but its sender, only with a signed guarantee") {
    withAuditorKeys(Seq(devKeys(1)), BandersnatchWrapper.thinVrfSign, Some(_ => Some(true))) { f =>
      val (auditor, sender, outsider) = (f.connect(devKeys(2)), f.connect(devKeys(3)), f.connect(ValidatorKeySet.dev(9)))
      f.track()
      f.settle()
      val forged = f.negative(5)
      val genuine = f.negative(4, f.signedGuarantee(Seq(2, 5)))
      f.publish(devKeys(3), forged)
      eventually("the forged one") { f.drain(); f.auditor.judgesOf(f.report)._2 == Set(5) }
      f.publish(devKeys(3), genuine)
      eventually("the genuine one to be forwarded")(auditor.judgments.toArray.exists(_.asInstanceOf[Array[Byte]].sameElements(genuine)))
      f.publish(devKeys(3), genuine)
      eventually("the replay") { f.drain(); f.auditor.judgesOf(f.report)._2 == Set(4, 5) }
      (0 until 10).foreach(_ => f.settle())
      def count(peer: Peer, message: Array[Byte]) = peer.judgments.toArray.count(_.asInstanceOf[Array[Byte]].sameElements(message))
      count(auditor, genuine) shouldBe 1
      count(auditor, forged) shouldBe 0
      count(sender, genuine) shouldBe 0
      count(outsider, genuine) shouldBe 0
    }
  }

  test("a negative judgment on a report no tracked block holds gets it audited and judged by us, once") {
    val audits = new AtomicInteger()
    val audit: WorkReport => Option[Boolean] = _ => { audits.incrementAndGet(); Some(false) }
    withAuditorKeys(Seq(devKeys(1)), BandersnatchWrapper.thinVrfSign, Some(audit)) { f =>
      val peer = f.connect(devKeys(2))
      f.distribution.recordReport(f.workReport)
      val guarantee = f.signedGuarantee(Seq(2, 5))
      f.publish(devKeys(3), f.negative(4, guarantee))
      eventually("our negative judgment") { f.pools.judgmentsFor(f.report).get(1).contains(false) }
      val ours = encodeJudgments(Seq(f.judgment(1, valid = false, Some(guarantee))))
      eventually("our negative judgment to reach the peer")(
        peer.judgments.toArray.exists(_.asInstanceOf[Array[Byte]].sameElements(ours))
      )
      f.publish(devKeys(3), f.negative(5, guarantee))
      (0 until 10).foreach(_ => f.settle())
      audits.get shouldBe 1
      f.auditor.judgesOf(f.report) shouldBe (Set.empty, Set.empty)
    }
  }

  test("a finalized block we do not see audited is kept until we judge what we announced, then dropped") {
    val release = new CountDownLatch(1)
    val audit: WorkReport => Option[Boolean] = _ => { release.await(60, TimeUnit.SECONDS); Some(true) }
    withAuditorKeys(Seq(devKeys(1)), BandersnatchWrapper.thinVrfSign, Some(audit)) { f =>
      val peer = f.connect(devKeys(2))
      f.track()
      eventually("our announcement")(peer.announcements.size == 1)
      f.chain.finalizedSlot = Some(f.block.header.slot.toLong)
      f.at(GiveUpSeconds + 10)
      (0 until 5).foreach(_ => f.settle())
      f.auditor.trackedSelection(f.blockHash) shouldBe defined
      release.countDown()
      eventually("our judgment")(peer.judgments.size == 1)
      checkOurs(f, peer)
      eventually("the block to be dropped") { f.settle(); f.auditor.trackedSelection(f.blockHash).isEmpty }
    }
  }

  test("after a restart our judgment of an unfinalized block is sent again, without auditing it again") {
    val audits = new AtomicInteger()
    withOwnJudgment(audits) { f =>
      f.restart()
      f.track()
      f.settle()
      val peer = f.connect(devKeys(2))
      eventually("our announcement and judgment after the restart")(peer.received._1 >= 1 && peer.received._2 >= 1)
      checkOurs(f, peer)
      audits.get shouldBe 1
      f.auditor.auditedStateConsistent shouldBe true
    }
  }

  private def legacyHead(f: Fixture, signer: Int, tranche: Int, items: Seq[(Int, Hash)] = Nil): Array[Byte] =
    val listed = if items.isEmpty then Seq(0 -> f.report) else items
    val sig = Ed25519ZebraWrapper.sign(ValidatorKeySet.dev(signer).ed25519Secret, Legacy.announcementMessage(tranche, listed, f.blockHash))
    Legacy.Head(f.blockHash, tranche, listed, sig).encode

  private def gp08Later(f: Fixture, v: Int, tranche: Int): Array[Byte] =
    BandersnatchWrapper.thinVrfSign(devKeys(v).bandersnatchSecret, Legacy.laterInput(f.y, f.report, tranche), Array.emptyByteArray)

  test("legacy format: our announcement goes out as head and evidence, signed with our Ed25519 key, our judgment as one message") {
    withOwnJudgment(wireFormat = AuditWireFormat.Legacy) { f =>
      val peer = f.connect(devKeys(2), perStream = 2)
      eventually("the announcement and judgment to reach the peer")(peer.received == (2, 1))
      val Array(head, evidence) = peer.announcements.toArray(Array.empty[Array[Byte]]): @unchecked
      val Right(h) = Legacy.decodeHead(head): @unchecked
      (h.header, h.tranche, h.items) shouldBe (f.blockHash, 0, Seq(0 -> f.report))
      io.forge.jam.crypto.Ed25519.verify(devKeys(1).ed25519Public, h.signed, h.signature) shouldBe true
      BandersnatchVrf.thinVrfVerify(devKeys(1).bandersnatchPublic, initialInput(f.y), Array.emptyByteArray, evidence)
        .isDefined shouldBe true
      val Right(j) = Legacy.decodeJudgmentHead(peer.judgments.peek): @unchecked
      (j.validator, j.valid, j.reportHash) shouldBe (1, true, f.report)
      peer.judgments.peek.toSeq shouldBe AuditFlood.judgment(1, devKeys(1), f.report, valid = true).toSeq
    }
  }

  test("legacy format: our announcements come back from the store after a restart, still in the legacy format") {
    withOwnJudgment(wireFormat = AuditWireFormat.Legacy) { f =>
      f.restart()
      f.track()
      val peer = f.connect(devKeys(2), perStream = 2)
      eventually("the restored announcement to reach the peer")(peer.announcements.size == 2)
      val Right(h) = Legacy.decodeHead(peer.announcements.peek): @unchecked
      (h.tranche, h.items) shouldBe (0, Seq(0 -> f.report))
    }
  }

  test("legacy format: a peer's announcement counts under the peer's index; a later tranche under its tranche") {
    withAuditorKeys(Nil, BandersnatchWrapper.thinVrfSign, wireFormat = AuditWireFormat.Legacy) { f =>
      def from(v: Int) = devKeys(v).ed25519Public
      f.auditor.receiveLegacyAnnouncement(from(2), legacyHead(f, 2, 0), f.s0(2)) shouldBe true
      f.track()
      f.settle()
      f.auditor.announcersOf(f.report, 0) shouldBe Set(2)
      f.auditor.receiveLegacyAnnouncement(from(4), legacyHead(f, 5, 0), f.s0(4)) shouldBe true
      f.auditor.receiveLegacyAnnouncement(ValidatorKeySet.dev(9).ed25519Public, legacyHead(f, 9, 0), f.s0(4))
      f.auditor.receiveLegacyAnnouncement(from(4), legacyHead(f, 4, 0), f.s0(4).dropRight(1)) shouldBe true
      f.drain()
      f.auditor.announcersOf(f.report, 0) shouldBe Set(2)
      val noShow = Array[Byte](2, 0) ++ io.forge.jam.core.codec.JamCodecs.encodeCompactInteger(1L) ++
        Array[Byte](0, 0) ++ f.report.bytes.toArray ++ new Array[Byte](64)
      val evidence = gp08Later(f, 3, 1) ++ io.forge.jam.core.codec.JamCodecs.encodeCompactInteger(1L) ++ noShow
      f.auditor.receiveLegacyAnnouncement(from(3), legacyHead(f, 3, 1), evidence) shouldBe true
      eventually("validator 3 in tranche 1") { f.drain(); f.auditor.announcersOf(f.report, 1) == Set(3) }
      val n = f.trancheOf(4)
      f.auditor.receiveLegacyAnnouncement(from(4), legacyHead(f, 4, n), Legacy.encodeLaterEvidence(Seq(f.sr(4)))) shouldBe true
      eventually("validator 4 in its tranche") { f.drain(); f.auditor.announcersOf(f.report, n).contains(4) }
      f.auditor.receiveLegacyAnnouncement(from(5), legacyHead(f, 5, 2), Legacy.encodeLaterEvidence(Seq(gp08Later(f, 5, 1))))
      f.drain()
      f.auditor.announcersOf(f.report, 2) should not contain 5
      f.auditor.auditedStateConsistent shouldBe true
    }
  }

  test("legacy format: a negative judgment's guarantee comes in a second message") {
    withAuditorKeys(Nil, BandersnatchWrapper.thinVrfSign, wireFormat = AuditWireFormat.Legacy) { f =>
      f.track()
      f.settle()
      f.publish(devKeys(4), Legacy.encodeJudgment(f.judgment(4, valid = false, Some(f.signedGuarantee(Seq(2, 3)))))*)
      f.publish(devKeys(5), Legacy.encodeJudgment(f.judgment(5, valid = true))*)
      eventually("both judgments") { f.drain(); f.auditor.judgesOf(f.report) == (Set(5), Set(4)) }
    }
  }

  test("resends to a peer whose connection keeps being replaced back off exponentially, and start over once it is stable") {
    val b = new AuditorService.PeerBackoff
    val key = JamBytes(devKeys(2).ed25519Public)
    b.allows(key, connection = 1L, now = 0L) shouldBe true
    b.allows(key, 1L, 10_000L) shouldBe true
    var now = 10_000L
    (1 to 8).foreach { n =>
      b.allows(key, n + 1L, now) shouldBe false
      b.strikes(key) shouldBe n
      val hold = AuditorService.backoff(n)
      hold shouldBe math.min(AuditorService.ResendMaxMillis, AuditorService.ResendBaseMillis << (n - 1))
      b.allows(key, n + 1L, now + hold - 1) shouldBe false
      b.allows(key, n + 1L, now + hold) shouldBe true
      now += hold
    }
    now += AuditorService.ResendStableMillis
    b.allows(key, 100L, now) shouldBe false
    b.strikes(key) shouldBe 1
    b.allows(key, 100L, now + AuditorService.ResendBaseMillis) shouldBe true
  }
