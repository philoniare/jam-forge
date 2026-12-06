package io.forge.jam.node

import java.net.InetSocketAddress
import java.nio.file.{Files, Path}
import java.util.concurrent.{Executors, ExecutorService, LinkedBlockingQueue, TimeUnit}

import io.forge.jam.core.{ChainConfig, Hashing, JamBytes}
import io.forge.jam.core.primitives.{CoreIndex, Gas, Hash, ServiceId, Timeslot}
import io.forge.jam.core.codec.JamCodecs.encode
import io.forge.jam.core.types.context.Context
import io.forge.jam.core.types.work.{ExecutionResult, PackageSpec}
import io.forge.jam.core.types.workpackage.WorkReport
import io.forge.jam.core.types.workresult.{RefineLoad, WorkResult}
import io.forge.jam.db.{BlockStore, RocksDbTrieBackend}
import io.forge.jam.network.{JamnpConfig, JamnpNode, NodeIdentity, StreamKind}
import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import io.forge.jam.core.codec.Codec
import spire.math.{UInt, UShort}

class BundleServingSpec extends AnyFunSuite with Matchers with NodeFixture:

  private val config = JamnpConfig(genesisHashPrefix = "deadbeef")

  private def await[A](q: LinkedBlockingQueue[A], seconds: Int = 10): A =
    val v = q.poll(seconds.toLong, TimeUnit.SECONDS)
    if v == null then fail("timed out waiting for message")
    v

  private def sampleReport(tag: Byte): WorkReport =
    WorkReport(
      packageSpec = PackageSpec(
        hash = Hashing.blake2b256(Array.fill[Byte](4)(tag)),
        length = UInt(0),
        erasureRoot = Hash.zero,
        erasureShards = UShort(0),
        exportsRoot = Hash.zero,
        exportsCount = UShort(0)
      ),
      context = Context(
        anchor = Hash.zero,
        anchorSlot = Timeslot(0),
        stateRoot = Hash.zero,
        beefyRoot = Hash.zero,
        lookupAnchor = Hash.zero,
        lookupAnchorSlot = Timeslot(0),
        lookupAnchorStateRoot = Hash.zero,
        prerequisites = List.empty
      ),
      coreIndex = CoreIndex(0),
      authorizerHash = Hash.zero,
      authGasUsed = Gas(0),
      authOutput = JamBytes.empty,
      segmentRootLookup = List.empty,
      results = List(
        WorkResult(
          serviceId = ServiceId(0),
          codeHash = Hash.zero,
          payloadHash = Hash.zero,
          accumulateGas = Gas(0),
          result = ExecutionResult.Ok(JamBytes.empty),
          refineLoad = RefineLoad(Gas(0), UShort(0), UShort(0), UInt(0), UShort(0))
        )
      )
    )

  private def newEgress(): ExecutorService =
    Executors.newSingleThreadExecutor(r =>
      val t = new Thread(r, "jam-egress-test"); t.setDaemon(true); t
    )

  /** A `GuarantorService` backed by a scratch (no-genesis) `ChainManager`.
    * CE 147's held-bundle cache and handler (and CE 148's segment pool)
    * never touch chain state, so an un-imported chain is fine here —
    * mirrors how CE 136's rig above skips `JamNode`/genesis entirely.
    * Caller must delete `dir` when done. The `SegmentPool` is returned
    * alongside so CE 148 tests can `put` fixtures directly, mirroring how
    * `JamNode` constructs and injects it.
    */
  private def newGuarantor(
      maxSubmissionBytes: Long = GuarantorService.DefaultMaxSubmissionBytes
  ): (GuarantorService, SegmentPool, Path) =
    val dir = Files.createTempDirectory("jam-bundle-serving-spec")
    val trieBackend = RocksDbTrieBackend.open(dir.resolve("trie"), trackGarbage = false)
    val blockStore = BlockStore.open(dir.resolve("blocks"))
    val chain = new ChainManager(ChainConfig.TINY, trieBackend, blockStore)
    val distribution = new DistributionService(new ExtrinsicPools, coresCount = 1, newEgress())
    val segments = new SegmentPool()
    val guarantor = new GuarantorService(
      chain,
      distribution,
      new ExtrinsicPools,
      Seq.empty,
      segments = segments,
      maxSubmissionBytes = maxSubmissionBytes
    )
    (guarantor, segments, dir)

  // ===========================================================================
  // CE 136 — work-report request
  // ===========================================================================

  test("CE136: a recorded report is served back by its hash, decoding to the same value") {
    val egress = newEgress()
    val distribution = new DistributionService(new ExtrinsicPools, coresCount = 1, egress)
    val report = sampleReport(0x01)
    distribution.recordReport(report)
    val hash = Hashing.blake2b256(report.encode.toArray)

    val serverNode = new JamnpNode(NodeIdentity.generate(), config)
    val clientNode = new JamnpNode(NodeIdentity.generate(), config)
    serverNode.registerPeerHandler(StreamKind.WorkReportRequest, distribution.reportRequestHandler)

    try
      serverNode.start(new InetSocketAddress("127.0.0.1", 0))
      val conn = clientNode
        .connect(new InetSocketAddress("127.0.0.1", serverNode.boundPort))
        .get(10, TimeUnit.SECONDS)

      val responses = new LinkedBlockingQueue[Array[Byte]]()
      val closed = new LinkedBlockingQueue[Boolean]()
      val stream = conn.openStream(StreamKind.WorkReportRequest).get(10, TimeUnit.SECONDS)
      stream.onMessage(responses.offer(_))
      stream.onClosed(() => closed.offer(true))

      stream.send(hash.bytes)
      stream.finish()

      val respBytes = await(responses)
      val decoded = summon[Codec[WorkReport]].decodeUnsafe(respBytes)
      decoded shouldBe report
      await(closed) shouldBe true
    finally
      clientNode.shutdown()
      serverNode.shutdown()
      egress.shutdownNow()
  }

  test("CE136: an unknown hash is rejected with no response message") {
    val egress = newEgress()
    val distribution = new DistributionService(new ExtrinsicPools, coresCount = 1, egress)
    distribution.recordReport(sampleReport(0x02)) // populate the cache with something else

    val serverNode = new JamnpNode(NodeIdentity.generate(), config)
    val clientNode = new JamnpNode(NodeIdentity.generate(), config)
    serverNode.registerPeerHandler(StreamKind.WorkReportRequest, distribution.reportRequestHandler)

    try
      serverNode.start(new InetSocketAddress("127.0.0.1", 0))
      val conn = clientNode
        .connect(new InetSocketAddress("127.0.0.1", serverNode.boundPort))
        .get(10, TimeUnit.SECONDS)

      val responses = new LinkedBlockingQueue[Array[Byte]]()
      val closed = new LinkedBlockingQueue[Boolean]()
      val stream = conn.openStream(StreamKind.WorkReportRequest).get(10, TimeUnit.SECONDS)
      stream.onMessage(responses.offer(_))
      stream.onClosed(() => closed.offer(true))

      stream.send(Hash.zero.bytes) // never recorded
      stream.finish()

      await(closed) shouldBe true
      responses.poll(500, TimeUnit.MILLISECONDS) shouldBe null
    finally
      clientNode.shutdown()
      serverNode.shutdown()
      egress.shutdownNow()
  }

  test("CE136: a non-32-byte request does not crash the handler and is rejected") {
    val egress = newEgress()
    val distribution = new DistributionService(new ExtrinsicPools, coresCount = 1, egress)

    val serverNode = new JamnpNode(NodeIdentity.generate(), config)
    val clientNode = new JamnpNode(NodeIdentity.generate(), config)
    serverNode.registerPeerHandler(StreamKind.WorkReportRequest, distribution.reportRequestHandler)

    try
      serverNode.start(new InetSocketAddress("127.0.0.1", 0))
      val conn = clientNode
        .connect(new InetSocketAddress("127.0.0.1", serverNode.boundPort))
        .get(10, TimeUnit.SECONDS)

      val responses = new LinkedBlockingQueue[Array[Byte]]()
      val closed = new LinkedBlockingQueue[Boolean]()
      val stream = conn.openStream(StreamKind.WorkReportRequest).get(10, TimeUnit.SECONDS)
      stream.onMessage(responses.offer(_))
      stream.onClosed(() => closed.offer(true))

      stream.send(Array[Byte](1, 2, 3)) // malformed: not a 32-byte hash
      stream.finish()

      await(closed) shouldBe true
      responses.poll(500, TimeUnit.MILLISECONDS) shouldBe null
    finally
      clientNode.shutdown()
      serverNode.shutdown()
      egress.shutdownNow()
  }

  // ===========================================================================
  // CE 147 — bundle request
  // ===========================================================================

  test("CE147: a recorded bundle is served back by its erasure root, byte-identical") {
    val (guarantor, _, dir) = newGuarantor()
    val root = Hashing.blake2b256(Array.fill[Byte](4)(0x03))
    val bundleBytes = Array.tabulate[Byte](5000)(i => i.toByte) // larger than one shard
    guarantor.recordBundle(root, bundleBytes)

    val serverNode = new JamnpNode(NodeIdentity.generate(), config)
    val clientNode = new JamnpNode(NodeIdentity.generate(), config)
    serverNode.registerPeerHandler(StreamKind.BundleRequest, guarantor.bundleRequestHandler)

    try
      serverNode.start(new InetSocketAddress("127.0.0.1", 0))
      val conn = clientNode
        .connect(new InetSocketAddress("127.0.0.1", serverNode.boundPort))
        .get(10, TimeUnit.SECONDS)

      val responses = new LinkedBlockingQueue[Array[Byte]]()
      val closed = new LinkedBlockingQueue[Boolean]()
      val stream = conn.openStream(StreamKind.BundleRequest).get(10, TimeUnit.SECONDS)
      stream.onMessage(responses.offer(_))
      stream.onClosed(() => closed.offer(true))

      stream.send(root.bytes.toArray)
      stream.finish()

      val respBytes = await(responses)
      respBytes shouldBe bundleBytes
      await(closed) shouldBe true
    finally
      clientNode.shutdown()
      serverNode.shutdown()
      cleanup(dir)
  }

  test("CE147: an unknown erasure root is rejected with no response message") {
    val (guarantor, _, dir) = newGuarantor()
    guarantor.recordBundle(Hashing.blake2b256(Array.fill[Byte](4)(0x04)), Array[Byte](1, 2, 3))

    val serverNode = new JamnpNode(NodeIdentity.generate(), config)
    val clientNode = new JamnpNode(NodeIdentity.generate(), config)
    serverNode.registerPeerHandler(StreamKind.BundleRequest, guarantor.bundleRequestHandler)

    try
      serverNode.start(new InetSocketAddress("127.0.0.1", 0))
      val conn = clientNode
        .connect(new InetSocketAddress("127.0.0.1", serverNode.boundPort))
        .get(10, TimeUnit.SECONDS)

      val responses = new LinkedBlockingQueue[Array[Byte]]()
      val closed = new LinkedBlockingQueue[Boolean]()
      val stream = conn.openStream(StreamKind.BundleRequest).get(10, TimeUnit.SECONDS)
      stream.onMessage(responses.offer(_))
      stream.onClosed(() => closed.offer(true))

      stream.send(Hash.zero.bytes.toArray) // never recorded
      stream.finish()

      await(closed) shouldBe true
      responses.poll(500, TimeUnit.MILLISECONDS) shouldBe null
    finally
      clientNode.shutdown()
      serverNode.shutdown()
      cleanup(dir)
  }

  test("CE147: a non-32-byte request does not crash the handler and is rejected") {
    val (guarantor, _, dir) = newGuarantor()

    val serverNode = new JamnpNode(NodeIdentity.generate(), config)
    val clientNode = new JamnpNode(NodeIdentity.generate(), config)
    serverNode.registerPeerHandler(StreamKind.BundleRequest, guarantor.bundleRequestHandler)

    try
      serverNode.start(new InetSocketAddress("127.0.0.1", 0))
      val conn = clientNode
        .connect(new InetSocketAddress("127.0.0.1", serverNode.boundPort))
        .get(10, TimeUnit.SECONDS)

      val responses = new LinkedBlockingQueue[Array[Byte]]()
      val closed = new LinkedBlockingQueue[Boolean]()
      val stream = conn.openStream(StreamKind.BundleRequest).get(10, TimeUnit.SECONDS)
      stream.onMessage(responses.offer(_))
      stream.onClosed(() => closed.offer(true))

      stream.send(Array[Byte](1, 2, 3)) // malformed: not a 32-byte root
      stream.finish()

      await(closed) shouldBe true
      responses.poll(500, TimeUnit.MILLISECONDS) shouldBe null
    finally
      clientNode.shutdown()
      serverNode.shutdown()
      cleanup(dir)
  }

  // ===========================================================================
  // CE 147 — the requester releases its stream (a stream left open holds one
  // of the connection's 256 QUIC stream credits; once they are used up every
  // later stream fails with STREAM_LIMIT_ERROR)
  // ===========================================================================

  private def eventually(what: String, seconds: Int = 15)(cond: => Boolean): Unit =
    val deadline = System.currentTimeMillis() + seconds * 1000L
    while !cond && System.currentTimeMillis() < deadline do Thread.sleep(20)
    if !cond then fail(s"timed out waiting for: $what")

  /** Runs `fetches` CE 147 fetches of a bundle the server will not produce,
    * then checks the connection still serves a recorded bundle and that no
    * stream is left open on either side.
    */
  private def fetchesLeaveConnectionUsable(
      fetches: Int,
      budgetMs: Long,
      serverConfig: JamnpConfig,
      serve: (JamnpNode, GuarantorService) => Unit
  ): Unit =
    val (guarantor, _, dir) = newGuarantor()
    val held = Hashing.blake2b256(Array.fill[Byte](4)(0x07))
    val heldBytes = Array.tabulate[Byte](2048)(i => (i * 5).toByte)
    guarantor.recordBundle(held, heldBytes)

    val serverNode = new JamnpNode(NodeIdentity.generate(), serverConfig)
    val clientNode = new JamnpNode(NodeIdentity.generate(), config)
    val accepted = new LinkedBlockingQueue[io.forge.jam.network.PeerConnection]()
    serverNode.onConnectionChange((c, up) => if up then accepted.offer(c))
    // The same responder on a second kind the server always serves, to probe
    // the connection with afterwards.
    serverNode.registerPeerHandler(StreamKind.SegmentRequest, guarantor.bundleRequestHandler)
    serve(serverNode, guarantor)
    try
      serverNode.start(new InetSocketAddress("127.0.0.1", 0))
      val conn = clientNode
        .connect(new InetSocketAddress("127.0.0.1", serverNode.boundPort))
        .get(10, TimeUnit.SECONDS)
      val serverSide = await(accepted)
      def open = s"open streams: client ${conn.openStreamCount}, server ${serverSide.openStreamCount}"

      val missing = Hash.zero // never recorded
      for i <- 1 to fetches do
        withClue(s"fetch $i ($open): ") {
          AuditorService.fetchBundleDirect(missing, Seq(conn), totalBudgetMs = budgetMs) shouldBe None
        }

      // A normal request on the same connection still gets through.
      val responses = new LinkedBlockingQueue[Array[Byte]]()
      val probe =
        try conn.openStream(StreamKind.SegmentRequest).get(10, TimeUnit.SECONDS)
        catch case e: Exception => fail(s"connection unusable after $fetches fetches ($open): $e")
      probe.onMessage(responses.offer(_))
      probe.send(held.bytes.toArray)
      probe.finish()
      java.util.Arrays.equals(await(responses), heldBytes) shouldBe true

      eventually("client streams to close")(conn.openStreamCount == 0)
      eventually("server streams to close")(serverSide.openStreamCount == 0)
    finally
      clientNode.shutdown()
      serverNode.shutdown()
      cleanup(dir)

  test("CE147 client: 300 fetches a peer answers with nothing leave the connection usable") {
    fetchesLeaveConnectionUsable(
      fetches = 300,
      budgetMs = 10000,
      serverConfig = config,
      serve = (node, guarantor) =>
        node.registerPeerHandler(StreamKind.BundleRequest, guarantor.bundleRequestHandler)
        ()
    )
  }

  test("CE147 client: 300 fetches from a peer that does not serve CE 147 leave the connection usable") {
    fetchesLeaveConnectionUsable(fetches = 300, budgetMs = 10000, serverConfig = config, serve = (_, _) => ())
  }

  test("CE147 client: 300 fetches that time out leave the connection usable") {
    fetchesLeaveConnectionUsable(
      fetches = 300,
      budgetMs = 10,
      // The responder's side of a timed-out request goes on its idle timeout.
      serverConfig = config.copy(streamIdleTimeoutMillis = 500),
      serve = (node, _) =>
        // Accepts the request and never answers.
        node.registerPeerHandler(StreamKind.BundleRequest, (_, stream) => { stream.onMessage(_ => ()); () })
        ()
    )
  }

  // ===========================================================================
  // CE 148 — segment request
  // ===========================================================================

  /** One request-encoding group: `segmentsRoot(32) ++ compactLen ++ [u16 LE index]`. */
  private def encodeSegmentRequest(groups: (Hash, Seq[Int])*): Array[Byte] =
    val out = new java.io.ByteArrayOutputStream()
    groups.foreach { case (root, indices) =>
      out.write(root.bytes.toArray)
      out.write(io.forge.jam.core.codec.JamCodecs.encodeCompactInteger(indices.length.toLong))
      indices.foreach(i => out.write(io.forge.jam.core.LittleEndian.encode(i.toLong, 2)))
    }
    out.toByteArray

  /** `count` fake but distinguishable 4104-byte (`Csegmentsize`) segments. */
  private def fakeSegments(count: Int): IndexedSeq[Array[Byte]] =
    (0 until count).map(i => Array.fill[Byte](4104)(i.toByte)).toIndexedSeq

  test("import fetcher: CE 148 segments are used only when they verify; a lying peer is passed over") {
    val (honest, honestPool, dirA) = newGuarantor()
    val (liar, liarPool, dirB) = newGuarantor()
    val segs = fakeSegments(5)
    val root = io.forge.jam.protocol.refine.AvailabilitySpecifier.segmentsRoot(segs)
    honestPool.put(root, segs)
    liarPool.put(root, fakeSegments(6).drop(1)) // other segments under the same root: their proofs do not verify
    val nodes = Seq.fill(3)(new JamnpNode(NodeIdentity.generate(), config))
    val Seq(honestNode, liarNode, client) = nodes
    honestNode.registerPeerHandler(StreamKind.SegmentRequest, honest.segmentRequestHandler)
    liarNode.registerPeerHandler(StreamKind.SegmentRequest, liar.segmentRequestHandler)
    try
      honestNode.start(new InetSocketAddress("127.0.0.1", 0))
      liarNode.start(new InetSocketAddress("127.0.0.1", 0))
      val toLiar = client.connect(new InetSocketAddress("127.0.0.1", liarNode.boundPort)).get(10, TimeUnit.SECONDS)
      val toHonest = client.connect(new InetSocketAddress("127.0.0.1", honestNode.boundPort)).get(10, TimeUnit.SECONDS)
      import io.forge.jam.protocol.refine.ImportResolver.Import
      val wanted = IndexedSeq(IndexedSeq(Import(root, 3), Import(root, 0)), IndexedSeq(Import(root, 4)))

      val fetched = new ImportFetcher(new SegmentPool(), _ => Seq(toLiar, toHonest)).fetch(wanted)
      val Right((got, proofs)) = fetched: @unchecked
      got.map(_.map(_.toList)) shouldBe IndexedSeq(IndexedSeq(segs(3).toList, segs(0).toList), IndexedSeq(segs(4).toList))
      for (item, i) <- wanted.zipWithIndex; (imp, j) <- item.zipWithIndex do
        io.forge.jam.protocol.refine.ImportResolver.verify(root, imp.index, got(i)(j), proofs(i)(j)) shouldBe true

      new ImportFetcher(new SegmentPool(), _ => Seq(toLiar)).fetch(wanted).isLeft shouldBe true
      // Segments we exported ourselves need no peer.
      val local = new SegmentPool()
      local.put(root, segs)
      new ImportFetcher(local, _ => Nil).fetch(wanted).isRight shouldBe true
    finally
      nodes.foreach(_.shutdown())
      cleanup(dirA)
      cleanup(dirB)
  }

  test("CE148: requested segments are served concatenated, followed by their import proofs") {
    val (guarantor, pool, dir) = newGuarantor()
    val root = Hashing.blake2b256(Array.fill[Byte](4)(0x05))
    val segs = fakeSegments(3)
    pool.put(root, segs)

    val serverNode = new JamnpNode(NodeIdentity.generate(), config)
    val clientNode = new JamnpNode(NodeIdentity.generate(), config)
    serverNode.registerPeerHandler(StreamKind.SegmentRequest, guarantor.segmentRequestHandler)

    try
      serverNode.start(new InetSocketAddress("127.0.0.1", 0))
      val conn = clientNode
        .connect(new InetSocketAddress("127.0.0.1", serverNode.boundPort))
        .get(10, TimeUnit.SECONDS)

      val responses = new LinkedBlockingQueue[Array[Byte]]()
      val closed = new LinkedBlockingQueue[Boolean]()
      val stream = conn.openStream(StreamKind.SegmentRequest).get(10, TimeUnit.SECONDS)
      stream.onMessage(responses.offer(_))
      stream.onClosed(() => closed.offer(true))

      stream.send(encodeSegmentRequest(root -> Seq(0, 2)))
      stream.finish()

      val msg1 = await(responses)
      msg1 shouldBe (segs(0) ++ segs(2))
      msg1.length shouldBe 8208

      // One J_0 proof per segment: len++[Hash], T(C(s), i) over 3 segments is 2 deep.
      val proofs = io.forge.jam.core.merkle.BinaryMerkle.pagedJustifications(segs, 0).map(_._1)
      val msg2 = await(responses)
      msg2 shouldBe Seq(0, 2).flatMap { i =>
        io.forge.jam.core.codec.JamCodecs.encodeCompactInteger(proofs(i).size.toLong) ++ proofs(i).flatten
      }.toArray
      msg2.length shouldBe 2 * (1 + 2 * 32)

      await(closed) shouldBe true
    finally
      clientNode.shutdown()
      serverNode.shutdown()
      cleanup(dir)
  }

  test("CE147/148: once the caches have let a report go, its bundle and segments are rebuilt from our own shards") {
    val tiny = ChainConfig.TINY
    val exported = (0 until 5).map(i => Array.fill[Byte](io.forge.jam.core.constants.Csegmentsize.toInt)((i * 7 + 1).toByte))
    val bundle = Array.tabulate[Byte](5000)(i => (i * 13).toByte)
    val all = io.forge.jam.protocol.refine.DaShards.buildAll(bundle, exported, tiny.validatorCount).fold(e => fail(e), identity)
    val erasureRoot = Hash(io.forge.jam.core.merkle.BinaryMerkle.Tree(all.map(_.leaf)).root)
    val segmentsRoot = io.forge.jam.protocol.refine.AvailabilitySpecifier.segmentsRoot(exported)

    val dir = Files.createTempDirectory("jam-bundle-serving-rebuild")
    val trieBackend = RocksDbTrieBackend.open(dir.resolve("trie"), trackGarbage = false)
    val blockStore = BlockStore.open(dir.resolve("blocks"))
    val shardStore = io.forge.jam.db.ShardStore.open(dir.resolve("shards"))
    val chain = new ChainManager(tiny, trieBackend, blockStore)
    val shards = new ShardService(shardStore, tiny)
    // What a guarantor custodies for a report it guaranteed: every validator's shard set, and nothing in the caches.
    all.zipWithIndex.foreach((s, i) => shardStore.put(erasureRoot, i, s.encode))
    val exportIndex = new ExportIndex()
    val base = sampleReport(0x07)
    val report = base.copy(packageSpec =
      base.packageSpec.copy(
        length = UInt(bundle.length),
        erasureRoot = erasureRoot,
        exportsRoot = segmentsRoot,
        exportsCount = UShort(exported.size)
      )
    )
    exportIndex.record(Seq(io.forge.jam.core.types.extrinsic.GuaranteeExtrinsic(report, Timeslot(1), List.empty)))
    val guarantor = new GuarantorService(
      chain,
      new DistributionService(new ExtrinsicPools, coresCount = 1, newEgress()),
      new ExtrinsicPools,
      Seq.empty,
      shardStore = Some(shardStore),
      segmentRecovery = Some(new SegmentRecovery(chain, shards, exportIndex, () => Nil)),
      localBundle = root => exportIndex.bundleLength(root).flatMap(n => shards.reconstructBundle(root, n, Nil).toOption)
    )
    val serverNode = new JamnpNode(NodeIdentity.generate(), config)
    val clientNode = new JamnpNode(NodeIdentity.generate(), config)
    serverNode.registerPeerHandler(StreamKind.BundleRequest, guarantor.bundleRequestHandler)
    serverNode.registerPeerHandler(StreamKind.SegmentRequest, guarantor.segmentRequestHandler)
    def ask(kind: Byte, payload: Array[Byte], conn: io.forge.jam.network.PeerConnection): List[Array[Byte]] =
      val responses = new LinkedBlockingQueue[Array[Byte]]()
      val closed = new LinkedBlockingQueue[Boolean]()
      val stream = conn.openStream(kind).get(10, TimeUnit.SECONDS)
      stream.onMessage(responses.offer(_))
      stream.onClosed(() => closed.offer(true))
      stream.send(payload)
      stream.finish()
      await(closed)
      Iterator.continually(responses.poll()).takeWhile(_ != null).toList
    try
      serverNode.start(new InetSocketAddress("127.0.0.1", 0))
      val conn = clientNode.connect(new InetSocketAddress("127.0.0.1", serverNode.boundPort)).get(10, TimeUnit.SECONDS)

      ask(StreamKind.BundleRequest, erasureRoot.bytes.toArray, conn).map(_.toList) shouldBe List(bundle.toList)

      val segmentReply = ask(StreamKind.SegmentRequest, encodeSegmentRequest(segmentsRoot -> Seq(1, 4)), conn)
      segmentReply should have size 2
      segmentReply.head.toList shouldBe (exported(1) ++ exported(4)).toList
      val proofs = io.forge.jam.core.merkle.BinaryMerkle.pagedJustifications(exported, 0).map(_._1)
      segmentReply(1).toList shouldBe Seq(1, 4).flatMap { i =>
        io.forge.jam.core.codec.JamCodecs.encodeCompactInteger(proofs(i).size.toLong) ++ proofs(i).flatten
      }.toList

      // A root we hold no shards for is still refused.
      ask(StreamKind.BundleRequest, Hashing.blake2b256(Array[Byte](1)).bytes.toArray, conn) shouldBe Nil
    finally
      clientNode.shutdown()
      serverNode.shutdown()
      shards.shutdown()
      shardStore.close()
      blockStore.close()
      trieBackend.close()
      cleanup(dir)
  }

  test("CE148: an unknown segments-root is rejected with no response message") {
    val (guarantor, pool, dir) = newGuarantor()
    pool.put(Hashing.blake2b256(Array.fill[Byte](4)(0x06)), fakeSegments(1))

    val serverNode = new JamnpNode(NodeIdentity.generate(), config)
    val clientNode = new JamnpNode(NodeIdentity.generate(), config)
    serverNode.registerPeerHandler(StreamKind.SegmentRequest, guarantor.segmentRequestHandler)

    try
      serverNode.start(new InetSocketAddress("127.0.0.1", 0))
      val conn = clientNode
        .connect(new InetSocketAddress("127.0.0.1", serverNode.boundPort))
        .get(10, TimeUnit.SECONDS)

      val responses = new LinkedBlockingQueue[Array[Byte]]()
      val closed = new LinkedBlockingQueue[Boolean]()
      val stream = conn.openStream(StreamKind.SegmentRequest).get(10, TimeUnit.SECONDS)
      stream.onMessage(responses.offer(_))
      stream.onClosed(() => closed.offer(true))

      stream.send(encodeSegmentRequest(Hash.zero -> Seq(0))) // never recorded
      stream.finish()

      await(closed) shouldBe true
      responses.poll(500, TimeUnit.MILLISECONDS) shouldBe null
    finally
      clientNode.shutdown()
      serverNode.shutdown()
      cleanup(dir)
  }

  test("CE148: an out-of-range index is rejected with no response message") {
    val (guarantor, pool, dir) = newGuarantor()
    val root = Hashing.blake2b256(Array.fill[Byte](4)(0x07))
    pool.put(root, fakeSegments(3)) // valid indices are 0..2

    val serverNode = new JamnpNode(NodeIdentity.generate(), config)
    val clientNode = new JamnpNode(NodeIdentity.generate(), config)
    serverNode.registerPeerHandler(StreamKind.SegmentRequest, guarantor.segmentRequestHandler)

    try
      serverNode.start(new InetSocketAddress("127.0.0.1", 0))
      val conn = clientNode
        .connect(new InetSocketAddress("127.0.0.1", serverNode.boundPort))
        .get(10, TimeUnit.SECONDS)

      val responses = new LinkedBlockingQueue[Array[Byte]]()
      val closed = new LinkedBlockingQueue[Boolean]()
      val stream = conn.openStream(StreamKind.SegmentRequest).get(10, TimeUnit.SECONDS)
      stream.onMessage(responses.offer(_))
      stream.onClosed(() => closed.offer(true))

      stream.send(encodeSegmentRequest(root -> Seq(5)))
      stream.finish()

      await(closed) shouldBe true
      responses.poll(500, TimeUnit.MILLISECONDS) shouldBe null
    finally
      clientNode.shutdown()
      serverNode.shutdown()
      cleanup(dir)
  }

  test("CE148: a malformed request does not crash the handler and is rejected") {
    val (guarantor, _, dir) = newGuarantor()

    val serverNode = new JamnpNode(NodeIdentity.generate(), config)
    val clientNode = new JamnpNode(NodeIdentity.generate(), config)
    serverNode.registerPeerHandler(StreamKind.SegmentRequest, guarantor.segmentRequestHandler)

    try
      serverNode.start(new InetSocketAddress("127.0.0.1", 0))
      val conn = clientNode
        .connect(new InetSocketAddress("127.0.0.1", serverNode.boundPort))
        .get(10, TimeUnit.SECONDS)

      val responses = new LinkedBlockingQueue[Array[Byte]]()
      val closed = new LinkedBlockingQueue[Boolean]()
      val stream = conn.openStream(StreamKind.SegmentRequest).get(10, TimeUnit.SECONDS)
      stream.onMessage(responses.offer(_))
      stream.onClosed(() => closed.offer(true))

      stream.send(Array[Byte](1, 2, 3)) // too short for even one full group
      stream.finish()

      await(closed) shouldBe true
      responses.poll(500, TimeUnit.MILLISECONDS) shouldBe null
    finally
      clientNode.shutdown()
      serverNode.shutdown()
      cleanup(dir)
  }

  test("CE148: a two-group request concatenates segments from both roots in request order") {
    val (guarantor, pool, dir) = newGuarantor()
    val rootA = Hashing.blake2b256(Array.fill[Byte](4)(0x08))
    val rootB = Hashing.blake2b256(Array.fill[Byte](4)(0x09))
    val segsA = fakeSegments(3) // content bytes 0x00, 0x01, 0x02
    // Distinguish rootB's segments from rootA's so a wrong-order or wrong-root
    // concatenation would produce a different result than "A's picks then B's".
    val segsB = (0 until 2).map(i => Array.fill[Byte](4104)((0x10 + i).toByte)).toIndexedSeq
    pool.put(rootA, segsA)
    pool.put(rootB, segsB)

    val serverNode = new JamnpNode(NodeIdentity.generate(), config)
    val clientNode = new JamnpNode(NodeIdentity.generate(), config)
    serverNode.registerPeerHandler(StreamKind.SegmentRequest, guarantor.segmentRequestHandler)

    try
      serverNode.start(new InetSocketAddress("127.0.0.1", 0))
      val conn = clientNode
        .connect(new InetSocketAddress("127.0.0.1", serverNode.boundPort))
        .get(10, TimeUnit.SECONDS)

      val responses = new LinkedBlockingQueue[Array[Byte]]()
      val closed = new LinkedBlockingQueue[Boolean]()
      val stream = conn.openStream(StreamKind.SegmentRequest).get(10, TimeUnit.SECONDS)
      stream.onMessage(responses.offer(_))
      stream.onClosed(() => closed.offer(true))

      // Group 1: rootA indices (1, 2). Group 2: rootB index (0).
      stream.send(encodeSegmentRequest(rootA -> Seq(1, 2), rootB -> Seq(0)))
      stream.finish()

      val msg1 = await(responses)
      msg1 shouldBe (segsA(1) ++ segsA(2) ++ segsB(0))
      msg1.length shouldBe 3 * 4104

      def proofBytes(segs: IndexedSeq[Array[Byte]], i: Int): Array[Byte] =
        val proof = io.forge.jam.core.merkle.BinaryMerkle.pagedJustifications(segs, 0)(i)._1
        io.forge.jam.core.codec.JamCodecs.encodeCompactInteger(proof.size.toLong) ++ proof.flatten
      val msg2 = await(responses)
      msg2 shouldBe (proofBytes(segsA, 1) ++ proofBytes(segsA, 2) ++ proofBytes(segsB, 0))

      await(closed) shouldBe true
    finally
      clientNode.shutdown()
      serverNode.shutdown()
      cleanup(dir)
  }

  test("CE148: one unresolvable group among several aborts the whole request (no partial response)") {
    val (guarantor, pool, dir) = newGuarantor()
    val rootA = Hashing.blake2b256(Array.fill[Byte](4)(0x0a))
    val unknownRoot = Hashing.blake2b256(Array.fill[Byte](4)(0x0b)) // never pooled
    pool.put(rootA, fakeSegments(3))

    val serverNode = new JamnpNode(NodeIdentity.generate(), config)
    val clientNode = new JamnpNode(NodeIdentity.generate(), config)
    serverNode.registerPeerHandler(StreamKind.SegmentRequest, guarantor.segmentRequestHandler)

    try
      serverNode.start(new InetSocketAddress("127.0.0.1", 0))
      val conn = clientNode
        .connect(new InetSocketAddress("127.0.0.1", serverNode.boundPort))
        .get(10, TimeUnit.SECONDS)

      val responses = new LinkedBlockingQueue[Array[Byte]]()
      val closed = new LinkedBlockingQueue[Boolean]()
      val stream = conn.openStream(StreamKind.SegmentRequest).get(10, TimeUnit.SECONDS)
      stream.onMessage(responses.offer(_))
      stream.onClosed(() => closed.offer(true))

      stream.send(encodeSegmentRequest(rootA -> Seq(0), unknownRoot -> Seq(0)))
      stream.finish()

      await(closed) shouldBe true
      responses.poll(500, TimeUnit.MILLISECONDS) shouldBe null
    finally
      clientNode.shutdown()
      serverNode.shutdown()
      cleanup(dir)
  }

  // ===========================================================================
  // CE 146 — work-package bundle submission (accept from builders)
  // ===========================================================================
  private def closedBothWays(stream: io.forge.jam.network.JamnpStream): Boolean =
    val deadline = System.currentTimeMillis() + 5000
    while stream.isOpen && System.currentTimeMillis() < deadline do Thread.sleep(10)
    !stream.isOpen

  test("CE146: a malformed msg1 (bad compact-length prefix) does not crash the handler and is refused with a reset") {
    val (guarantor, _, dir) = newGuarantor()

    val serverNode = new JamnpNode(NodeIdentity.generate(), config)
    val clientNode = new JamnpNode(NodeIdentity.generate(), config)
    serverNode.registerPeerHandler(StreamKind.WorkPackageBundleSubmission, guarantor.bundleSubmissionHandler)

    try
      serverNode.start(new InetSocketAddress("127.0.0.1", 0))
      val conn = clientNode
        .connect(new InetSocketAddress("127.0.0.1", serverNode.boundPort))
        .get(10, TimeUnit.SECONDS)

      val responses = new LinkedBlockingQueue[Array[Byte]]()
      val closed = new LinkedBlockingQueue[Boolean]()
      val stream = conn.openStream(StreamKind.WorkPackageBundleSubmission).get(10, TimeUnit.SECONDS)
      stream.onMessage(responses.offer(_))
      stream.onClosed(() => closed.offer(true))

      // msg1: core index (2 bytes), then a compact-length prefix claiming
      // far more mapping entries than bytes actually follow.
      val badMsg1 = Array[Byte](0, 0, 0x7f.toByte) ++ Array.fill[Byte](5)(0) // len=0x7f, only 5 bytes follow
      stream.send(badMsg1)
      stream.send(Array.emptyByteArray) // msg2 (work package)
      stream.send(Array.emptyByteArray) // msg3 (extrinsics)
      stream.send(Array.emptyByteArray) // msg4 (segments)
      stream.send(Array.emptyByteArray) // msg5 (proofs)

      await(closed) shouldBe true
      closedBothWays(stream) shouldBe true
      responses.poll(500, TimeUnit.MILLISECONDS) shouldBe null
    finally
      clientNode.shutdown()
      serverNode.shutdown()
      cleanup(dir)
  }

  test("CE146: a msg4 whose length isn't a multiple of Csegmentsize does not crash the handler and is refused with a reset") {
    val (guarantor, _, dir) = newGuarantor()

    val serverNode = new JamnpNode(NodeIdentity.generate(), config)
    val clientNode = new JamnpNode(NodeIdentity.generate(), config)
    serverNode.registerPeerHandler(StreamKind.WorkPackageBundleSubmission, guarantor.bundleSubmissionHandler)

    try
      serverNode.start(new InetSocketAddress("127.0.0.1", 0))
      val conn = clientNode
        .connect(new InetSocketAddress("127.0.0.1", serverNode.boundPort))
        .get(10, TimeUnit.SECONDS)

      val responses = new LinkedBlockingQueue[Array[Byte]]()
      val closed = new LinkedBlockingQueue[Boolean]()
      val stream = conn.openStream(StreamKind.WorkPackageBundleSubmission).get(10, TimeUnit.SECONDS)
      stream.onMessage(responses.offer(_))
      stream.onClosed(() => closed.offer(true))

      stream.send(Array[Byte](0, 0, 0)) // msg1: core index 0, zero mappings
      stream.send(Array.emptyByteArray) // msg2 (work package)
      stream.send(Array.emptyByteArray) // msg3 (extrinsics)
      stream.send(Array.fill[Byte](100)(0)) // msg4: 100 bytes, not a multiple of 4104
      stream.send(Array.emptyByteArray) // msg5 (proofs)

      await(closed) shouldBe true
      closedBothWays(stream) shouldBe true
      responses.poll(500, TimeUnit.MILLISECONDS) shouldBe null
    finally
      clientNode.shutdown()
      serverNode.shutdown()
      cleanup(dir)
  }

  test("CE146: cumulative submission bytes exceeding the cap aborts without waiting for the remaining messages") {
    val (guarantor, _, dir) = newGuarantor(maxSubmissionBytes = 100L)

    val serverNode = new JamnpNode(NodeIdentity.generate(), config)
    val clientNode = new JamnpNode(NodeIdentity.generate(), config)
    serverNode.registerPeerHandler(StreamKind.WorkPackageBundleSubmission, guarantor.bundleSubmissionHandler)

    try
      serverNode.start(new InetSocketAddress("127.0.0.1", 0))
      val conn = clientNode
        .connect(new InetSocketAddress("127.0.0.1", serverNode.boundPort))
        .get(10, TimeUnit.SECONDS)

      val responses = new LinkedBlockingQueue[Array[Byte]]()
      val closed = new LinkedBlockingQueue[Boolean]()
      val stream = conn.openStream(StreamKind.WorkPackageBundleSubmission).get(10, TimeUnit.SECONDS)
      stream.onMessage(responses.offer(_))
      stream.onClosed(() => closed.offer(true))
      stream.send(Array.fill[Byte](200)(0))

      await(closed) shouldBe true
      closedBothWays(stream) shouldBe true
      responses.poll(500, TimeUnit.MILLISECONDS) shouldBe null
    finally
      clientNode.shutdown()
      serverNode.shutdown()
      cleanup(dir)
  }
