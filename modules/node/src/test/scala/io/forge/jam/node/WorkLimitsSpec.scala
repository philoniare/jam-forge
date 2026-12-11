package io.forge.jam.node

import java.net.InetSocketAddress
import java.nio.file.{Files, Path}
import java.util.concurrent.{
  CompletableFuture,
  ConcurrentLinkedQueue,
  CountDownLatch,
  Executors,
  RejectedExecutionException,
  TimeUnit
}
import java.util.concurrent.atomic.AtomicInteger

import io.circe.parser.decode
import io.forge.jam.core.{ChainConfig, Hashing}
import io.forge.jam.core.primitives.Hash
import io.forge.jam.core.types.block.Block
import io.forge.jam.network.{JamnpConfig, PeerConnection, JamnpNode, MessageStream, NodeIdentity, StreamKind}
import io.forge.jam.protocol.traces.TraceStep
import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

/** Queues a peer can fill stay bounded under a flood, and work that must not be lost still runs. */
class WorkLimitsSpec extends AnyFunSuite with Matchers with NodeFixture:

  private def daemon(name: String): java.util.concurrent.ThreadFactory = r =>
    val t = new Thread(r, name); t.setDaemon(true); t

  private def eventually(what: String, seconds: Int = 20)(cond: => Boolean): Unit =
    val deadline = System.currentTimeMillis() + seconds * 1000L
    while !cond && System.currentTimeMillis() < deadline do Thread.sleep(10)
    if !cond then fail(s"timed out waiting for: $what")

  test("WorkGate: a flood of peer work is capped by count and bytes; the executor's own work all runs") {
    val exec = Executors.newSingleThreadScheduledExecutor(daemon("gate-spec"))
    try
      val gate = new WorkGate("spec", maxQueued = 64, maxBytes = 1000)
      val busy = new CountDownLatch(1)
      val started = new CountDownLatch(1)
      exec.execute { () => started.countDown(); busy.await() }
      started.await(5, TimeUnit.SECONDS) shouldBe true

      val ranPeer = new AtomicInteger()
      val ranOwn = new AtomicInteger()
      var admitted = 0
      var maxQueued = 0
      var maxBytes = 0L
      for i <- 1 to 100000 do
        // Every tenth submission is the service's own (a timer tick, an import callback): not gated.
        if i % 10 == 0 then exec.execute(() => { ranOwn.incrementAndGet(); () })
        if gate.tryExecute(exec, bytes = 10)(ranPeer.incrementAndGet()) then admitted += 1
        maxQueued = math.max(maxQueued, gate.queued)
        maxBytes = math.max(maxBytes, gate.queuedBytes)

      maxQueued should be <= 64
      maxBytes should be <= 1000L
      admitted shouldBe 64
      gate.dropped shouldBe (100000 - 64)

      busy.countDown()
      eventually("own and admitted work to run")(ranOwn.get() == 10000 && ranPeer.get() == 64)
      gate.queued shouldBe 0
      gate.queuedBytes shouldBe 0L
      // Room again once the queue has drained.
      gate.tryExecute(exec, bytes = 10)(ranPeer.incrementAndGet()) shouldBe true
    finally exec.shutdownNow()
  }

  test("WorkGate: one submission larger than the byte limit is admitted when nothing waits") {
    val exec = Executors.newSingleThreadExecutor(daemon("gate-spec"))
    try
      val gate = new WorkGate("spec", maxQueued = 4, maxBytes = 100)
      val busy = new CountDownLatch(1)
      exec.execute(() => busy.await())
      val ran = new AtomicInteger()
      gate.tryExecute(exec, bytes = 5000)(ran.incrementAndGet()) shouldBe true
      gate.tryExecute(exec, bytes = 1)(ran.incrementAndGet()) shouldBe false
      busy.countDown()
      eventually("the large task to run")(ran.get() == 1)
    finally exec.shutdownNow()
  }

  test("WorkGate: one source cannot fill the queue; another source is still admitted") {
    val exec = Executors.newSingleThreadExecutor(daemon("gate-spec"))
    try
      val gate = new WorkGate("spec", maxQueued = 64)
      gate.maxPerSource shouldBe 16
      val busy = new CountDownLatch(1)
      exec.execute(() => busy.await())
      val ran = new AtomicInteger()
      val flooder = new Object
      val honest = new Object
      (1 to 1000).count(_ => gate.tryExecute(exec, source = flooder)(ran.incrementAndGet())) shouldBe 16
      (1 to 4).count(_ => gate.tryExecute(exec, source = honest)(ran.incrementAndGet())) shouldBe 4
      busy.countDown()
      eventually("admitted work to run")(ran.get() == 20)
      // The flooder's share is free again once its work has run.
      gate.tryExecute(exec, source = flooder)(ran.incrementAndGet()) shouldBe true
    finally exec.shutdownNow()
  }

  test("egress executor: a flood keeps the queue at its capacity, drops the oldest and runs the newest") {
    val capacity = 128
    val egress = WorkLimits.dropOldestExecutor("egress-spec", threads = 1, capacity, daemon("egress-spec"))
    try
      val dist = new DistributionService(new ExtrinsicPools, coresCount = 1, egress)
      val firstOpened = new CountDownLatch(1)
      val release = new CountDownLatch(1)
      val opened = new ConcurrentLinkedQueue[Integer]()
      val total = 50000
      var maxQueued = 0
      for i <- 1 to total do
        dist.submitSend(
          () =>
            opened.add(i)
            firstOpened.countDown()
            // The first send holds the egress thread (a send does not wait there for its stream, so the open
            // itself is made to block); the rest fail at once.
            if i == 1 then release.await()
            CompletableFuture.failedFuture[MessageStream](new RuntimeException("no peer")),
          StreamKind.AssuranceDistribution,
          Array[Byte](1)
        )
        if i == 1 then firstOpened.await(5, TimeUnit.SECONDS) shouldBe true
        maxQueued = math.max(maxQueued, egress.queued)

      maxQueued should be <= capacity
      egress.dropped shouldBe (total - 1 - capacity).toLong

      release.countDown()
      eventually("the kept sends to run")(opened.size == capacity + 1)
      // What ran: the send in flight and the newest `capacity` ones, in order.
      opened.toArray.toList shouldBe (1 +: ((total - capacity + 1) to total)).toList
    finally egress.shutdownNow()

    a[RejectedExecutionException] should be thrownBy egress.execute(() => ())
  }

  test("a broadcast whose sends a full egress queue drops is still reported distributed") {
    import io.forge.jam.core.JamBytes
    import io.forge.jam.core.primitives.{CoreIndex, Gas, Timeslot}
    import io.forge.jam.core.types.context.Context
    import io.forge.jam.core.types.extrinsic.GuaranteeExtrinsic
    import io.forge.jam.core.types.work.PackageSpec
    import io.forge.jam.core.types.workpackage.WorkReport
    import io.forge.jam.network.Loopback
    import spire.math.{UInt, UShort}
    val egress = WorkLimits.dropOldestExecutor("egress-spec", threads = 1, capacity = 1, daemon("egress-spec"))
    val dist = new DistributionService(new ExtrinsicPools, coresCount = 1, egress)
    val holding = new CountDownLatch(1)
    val release = new CountDownLatch(1)
    try
      egress.execute(() => { holding.countDown(); release.await() })
      holding.await(5, TimeUnit.SECONDS) shouldBe true
      for i <- 1 to 3 do
        val (toPeer, _) = Loopback.pair(new Array[Byte](32), Array.fill[Byte](32)(i.toByte), _ => None, _ => None)
        dist.trackConnection(toPeer)
      val report = WorkReport(
        packageSpec = PackageSpec(Hash.zero, UInt(0), Hash.zero, UShort(0), Hash.zero, UShort(0)),
        context = Context(Hash.zero, Timeslot(UInt(0)), Hash.zero, Hash.zero, Hash.zero, Timeslot(UInt(0)), Hash.zero, Nil),
        coreIndex = CoreIndex(0),
        authorizerHash = Hash.zero,
        authGasUsed = Gas(0),
        authOutput = JamBytes.empty,
        segmentRootLookup = Nil,
        results = Nil
      )
      val distributed = new CountDownLatch(1)
      dist.distributeGuaranteeToAll(
        GuaranteeExtrinsic(report, Timeslot(UInt(1)), Nil),
        distributed = () => distributed.countDown()
      )
      egress.dropped shouldBe 2L // three sends for a queue of one
      release.countDown()
      distributed.await(5, TimeUnit.SECONDS) shouldBe true
    finally
      release.countDown()
      dist.shutdown()
      egress.shutdownNow()
  }

  test("requests waiting on a silent peer do not hold up the egress thread, and their queue is bounded") {
    val egress = WorkLimits.dropOldestExecutor("egress-spec", threads = 1, 128, daemon("egress-spec"))
    val dist = new DistributionService(new ExtrinsicPools, coresCount = 1, egress)
    val release = new CountDownLatch(1)
    try
      // Far more requests than threads, each stuck as on a peer that never answers.
      val started = new AtomicInteger()
      for _ <- 1 to 1000 do dist.submitRequest(() => { started.incrementAndGet(); release.await() })
      eventually("the request threads to be busy")(started.get() == DistributionService.RequestThreads)
      dist.queuedRequests should be <= DistributionService.MaxQueuedRequests

      // A one-shot send still goes out at once.
      val sent = new CountDownLatch(1)
      dist.submitSend(
        () => { sent.countDown(); CompletableFuture.failedFuture[MessageStream](new RuntimeException("no peer")) },
        StreamKind.AssuranceDistribution,
        Array[Byte](1)
      )
      sent.await(2, TimeUnit.SECONDS) shouldBe true
    finally
      release.countDown()
      dist.shutdown()
      egress.shutdownNow()
  }

  // --- sync fetch queue, end to end ------------------------------------------------------------------------------

  private given io.circe.Decoder[TraceStep] = TraceStep.decoder(using summon[io.circe.Decoder[Block]])
  private val tracesDir = baseDir.resolve(s"jam-conformance/reports/${io.forge.jam.core.GpVersion.Name}/traces")

  private def anyStep(): Option[TraceStep] =
    if !Files.isDirectory(tracesDir) then None
    else
      val dirs = Files.list(tracesDir).sorted().toArray.map(_.asInstanceOf[Path]).filter(Files.isDirectory(_))
      dirs.iterator
        .flatMap(d => Files.list(d).sorted().toArray.map(_.asInstanceOf[Path]).iterator.filter(_.toString.endsWith(".json")).take(1))
        .take(10)
        .map(p => decode[TraceStep](Files.readString(p)))
        .collectFirst { case Right(step) => step }

  test("sync serving: a flood of CE 128 and CE 129 requests is answered or refused off the event loops, and the node still serves") {
    val step = anyStep().getOrElse(cancel("no fuzz trace available (jam-conformance corpus not present)"))
    val spec = ChainSpec(
      id = "serve-limits",
      config = ChainConfig.FUZZ,
      genesisHeaderBytes = None,
      explicitGenesisHash = Some(step.block.header.parent),
      genesisState = step.preState.keyvals,
      bootnodes = Nil
    )
    val dir = Files.createTempDirectory("jam-serve-limits")
    var node: JamNode = null
    val peer = new JamnpNode(NodeIdentity.generate(), JamnpConfig(genesisHashPrefix = spec.alpnPrefix))
    try
      node = new JamNode(spec, NodeConfig(dataDir = dir, slotTicking = false)).start()
      val conn = peer.connect(new InetSocketAddress("127.0.0.1", node.listenPort)).get(10, TimeUnit.SECONDS)
      val genesis = node.chain.finalized.hash
      val ended = new AtomicInteger()
      val answered = new AtomicInteger()
      def ask(kind: Byte, payload: Array[Byte]): Unit =
        val stream = conn.openStream(kind).get(10, TimeUnit.SECONDS)
        val expected = if kind == StreamKind.StateRequest then 2 else 1
        val got = new AtomicInteger()
        val over = new java.util.concurrent.atomic.AtomicBoolean()
        def end(): Unit = if over.compareAndSet(false, true) then ended.incrementAndGet(): Unit
        stream.onMessage { _ =>
          answered.incrementAndGet()
          if got.incrementAndGet() == expected then
            end()
            stream.reset()
        }
        stream.onClosed(() => end())
        stream.send(payload)
        stream.finish()
      val total = 400
      for i <- 1 to total do
        // QUIC allows a peer only so many streams open at once: keep well under it, still far more than may wait.
        eventually("earlier requests to finish")(i - 1 - ended.get() < 40)
        if i % 2 == 0 then ask(StreamKind.BlockRequest, SyncCodec.encodeBlockRequest(genesis, ascending = true, maxBlocks = 64))
        else
          ask(
            StreamKind.StateRequest,
            SyncCodec.encodeStateRequest(genesis, io.forge.jam.core.JamBytes(new Array[Byte](31)), io.forge.jam.core.JamBytes(Array.fill[Byte](31)(-1)), 1L << 20)
          )
      // Every stream ends: answered, or reset when too many waited (a peer may queue only a few).
      eventually("every request to be answered or refused", 60)(ended.get() == total)
      answered.get() should be > 0
      // Still serving afterwards.
      val before = answered.get()
      ask(
        StreamKind.StateRequest,
        SyncCodec.encodeStateRequest(genesis, io.forge.jam.core.JamBytes(new Array[Byte](31)), io.forge.jam.core.JamBytes(Array.fill[Byte](31)(-1)), 4096L)
      )
      eventually("a request after the flood to be answered")(answered.get() > before && ended.get() == total + 1)
    finally
      peer.shutdown()
      if node != null then node.shutdown()
      cleanup(dir)
  }

  test("sync: a peer announcing thousands of unknown blocks leaves a handful of fetches queued, the newest among them") {
    val step = anyStep().getOrElse(cancel("no fuzz trace available (jam-conformance corpus not present)"))
    val spec = ChainSpec(
      id = "work-limits",
      config = ChainConfig.FUZZ,
      genesisHeaderBytes = None,
      explicitGenesisHash = Some(step.block.header.parent),
      genesisState = step.preState.keyvals,
      bootnodes = Nil
    )
    val dir = Files.createTempDirectory("jam-work-limits")
    var node: JamNode = null
    val peer = new JamnpNode(NodeIdentity.generate(), JamnpConfig(genesisHashPrefix = spec.alpnPrefix))
    try
      node = new JamNode(spec, NodeConfig(dataDir = dir, slotTicking = false)).start()

      // The peer answers no block request until told to, so the node's import thread is held on the first fetch.
      val requested = new ConcurrentLinkedQueue[Hash]()
      val answer = new CountDownLatch(1)
      val held = new ConcurrentLinkedQueue[MessageStream]()
      peer.registerPeerHandler(
        StreamKind.BlockRequest,
        (_: PeerConnection, stream: MessageStream) =>
          stream.onMessage { msg =>
            requested.add(Hash(java.util.Arrays.copyOfRange(msg, 0, 32)))
            if answer.getCount == 0 then stream.reset() else held.add(stream)
            ()
          }
          ()
      )
      val conn = peer.connect(new InetSocketAddress("127.0.0.1", node.listenPort)).get(10, TimeUnit.SECONDS)
      val up = conn.openStream(StreamKind.BlockAnnouncement).get(10, TimeUnit.SECONDS)
      up.onMessage(_ => ())
      val genesis = SyncCodec.HashSlot(node.chain.finalized.hash, node.chain.finalized.slot)
      up.send(SyncCodec.encodeHandshake(genesis, Nil))

      val announcements = 5000
      def header(i: Int): Array[Byte] =
        val h = new Array[Byte](120)
        java.nio.ByteBuffer.wrap(h).putInt(i)
        h(96) = 1 // slot, little-endian
        h
      for i <- 1 to announcements do up.send(SyncCodec.encodeAnnouncement(header(i), genesis))

      eventually("the first fetch to reach the peer")(requested.size == 1)
      // All announcements are in once the last one's block is queued (they are handled in order).
      Thread.sleep(1500)
      node.sync.pendingFetchCount should be <= SyncService.MaxPendingFetchesPerPeer

      // Let every fetch fail fast; the queue drains and the node asked for only a handful of blocks.
      answer.countDown()
      held.forEach(_.reset())
      eventually("the fetch queue to drain", 60)(node.sync.pendingFetchCount == 0 && requested.size > 1)
      Thread.sleep(500)
      requested.size should be <= 1 + SyncService.MaxPendingFetchesPerPeer
      requested.toArray.toList.last shouldBe Hashing.blake2b256(header(announcements))
    finally
      peer.shutdown()
      if node != null then node.shutdown()
      cleanup(dir)
  }
