package io.forge.jam.node

import io.forge.jam.core.ChainConfig
import io.forge.jam.core.codec.JamCodecs.encode
import io.forge.jam.network.{Loopback, PeerStreamHandler, StreamKind}
import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

/** Block sync between two nodes joined in memory: CE 128 requests and UP 0 announcements with no QUIC endpoint. */
class SyncLoopbackSpec extends AnyFunSuite with Matchers with NodeFixture:

  private val devKeys = (0 until 6).map(ValidatorKeySet.dev)

  private def eventually(what: String, seconds: Int = 20)(cond: => Boolean): Unit =
    val deadline = System.currentTimeMillis() + seconds * 1000L
    while !cond && System.currentTimeMillis() < deadline do Thread.sleep(20)
    if !cond then fail(s"timed out waiting for: $what")

  private def handlers(node: JamNode): Byte => Option[PeerStreamHandler] =
    Map(
      StreamKind.BlockAnnouncement -> node.sync.blockAnnouncementHandler,
      StreamKind.BlockRequest -> node.sync.blockRequestHandler
    ).get

  /** Node A with `blocks` blocks and node B at genesis, B having dialed A. */
  private def withNodes(
      blocks: Int,
      timings: NodeTimings = NodeTimings(),
      served: (JamNode, Byte => Option[PeerStreamHandler]) => Byte => Option[PeerStreamHandler] = (_, h) => h
  )(body: (JamNode, JamNode, Loopback.Connection, Loopback.Connection) => Unit): Unit =
    val genesis = loadGenesis().getOrElse(cancel("dev genesis (jamtestvectors/traces/fuzzy/genesis.json) not available"))
    val spec = ChainSpec(
      id = "sync-loopback",
      config = ChainConfig.TINY,
      genesisHeaderBytes = Some(genesis.header.encode.toArray),
      explicitGenesisHash = None,
      genesisState = genesis.state.keyvals,
      bootnodes = Nil
    )
    val dirs = List(tempDir("jam-sync-loop-a"), tempDir("jam-sync-loop-b"))
    val nodes = dirs.map(d => new JamNode(spec, NodeConfig(dataDir = d, slotTicking = false, timings = timings)))
    try
      nodes.foreach(_.chain.initializeOrRestore(spec))
      val List(a, b) = nodes
      author(a, 1 to blocks)
      val (bToA, aToB) =
        Loopback.pair(b.identity.publicKeyBytes, a.identity.publicKeyBytes, handlers(b), served(a, handlers(a)))
      body(a, b, bToA, aToB)
    finally
      nodes.foreach { n =>
        n.sync.shutdown()
        n.shutdownStorageOnly()
      }
      dirs.foreach(cleanup)

  private def author(node: JamNode, slots: Range): Unit =
    val author = new BlockAuthor(node.chain, devKeys)
    slots.foreach { slot =>
      val block = author.tryAuthor(slot.toLong).getOrElse(fail(s"author block $slot"))
      node.chain.importBlock(node.chain.encodeBlock(block)).isRight shouldBe true
    }

  test("a block is fetched with the ancestors the asker lacks") {
    withNodes(blocks = 3) { (a, b, bToA, _) =>
      b.sync.fetchBlock(bToA, a.chain.best.hash)
      eventually("B reaches A's head")(b.chain.best.hash == a.chain.best.hash)
      b.chain.best.stateRoot shouldBe a.chain.best.stateRoot
    }
  }

  test("the UP 0 handshake brings a node to its peer's head, and an announcement to the next block") {
    withNodes(blocks = 2) { (a, b, bToA, aToB) =>
      b.sync.openAnnouncementStream(bToA)
      eventually("A has B's handshake")(a.sync.peerFinal(aToB).isDefined)
      eventually("B reaches A's head")(b.chain.best.hash == a.chain.best.hash)
      author(a, 3 to 3)
      a.sync.announce(a.chain.headerBytes(a.chain.best.hash).getOrElse(fail("header of A's head")))
      eventually("B imports the announced block")(b.chain.best.hash == a.chain.best.hash)
      b.chain.best.slot shouldBe 3L
    }
  }

  test("a node catching up commits once per answer, not once per block, and announces what it imported") {
    withNodes(blocks = 12) { (a, b, bToA, aToB) =>
      val syncsBefore = b.chain.timings.snapshot.walSync.count
      b.sync.openAnnouncementStream(bToA)
      eventually("B reaches A's head")(b.chain.best.hash == a.chain.best.hash)
      b.chain.best.stateRoot shouldBe a.chain.best.stateRoot
      eventually("B counts the blocks it synced")(b.sync.stats.blocks == 12L)
      val stats = b.sync.stats
      (b.chain.timings.snapshot.walSync.count - syncsBefore) should be <= stats.answers
      stats.answers should be < 12L
      eventually("A to hear of B's head")(a.sync.peerBestSlots.contains(12L))
    }
  }

  test("while an answer is imported the next ranges are fetched, two answers ahead at most") {
    withNodes(blocks = 200) { (a, b, bToA, _) =>
      val entered = new java.util.concurrent.CountDownLatch(1)
      val release = new java.util.concurrent.CountDownLatch(1)
      b.chain.faultAfterStateSave = () => { entered.countDown(); release.await() }
      try
        b.sync.openAnnouncementStream(bToA)
        entered.await(20, java.util.concurrent.TimeUnit.SECONDS) shouldBe true
        eventually("the next two ranges to be fetched during the import")(b.sync.stats.answers == 4L)
        Thread.sleep(500)
        b.sync.stats.answers shouldBe 4L
        b.chain.best.slot shouldBe 0L
      finally
        b.chain.faultAfterStateSave = () => ()
        release.countDown()
        val deadline = System.currentTimeMillis() + 60_000L
        while System.currentTimeMillis() < deadline &&
          !(b.chain.best.hash == a.chain.best.hash && a.sync.peerBestSlots.contains(200L))
        do Thread.sleep(20)
      eventually("B reaches A's head", seconds = 60)(b.chain.best.hash == a.chain.best.hash)
      b.chain.best.stateRoot shouldBe a.chain.best.stateRoot
      b.sync.stats.blocks shouldBe 200L
      eventually("A to hear of B's head")(a.sync.peerBestSlots.contains(200L))
    }
  }

  test("a catch-up whose request goes unanswered is tried again, though the peer announces nothing new") {
    val asked = new java.util.concurrent.atomic.AtomicInteger()
    def dropSecond(a: JamNode, h: Byte => Option[PeerStreamHandler]): Byte => Option[PeerStreamHandler] =
      kind =>
        if kind != StreamKind.BlockRequest then h(kind)
        else
          Some { (conn, stream) =>
            if asked.incrementAndGet() == 2 then stream.onMessage(_ => ())
            else a.sync.blockRequestHandler.onStream(conn, stream)
          }
    val timings = NodeTimings(maxBlocksPerRequest = 4, blockRequestTimeoutMillis = 300)
    withNodes(blocks = 12, timings, dropSecond) { (a, b, bToA, _) =>
      b.sync.openAnnouncementStream(bToA)
      eventually("B reaches A's head")(b.chain.best.hash == a.chain.best.hash)
      b.chain.best.stateRoot shouldBe a.chain.best.stateRoot
      asked.get should be > 2
    }
  }

  private final class FlakyConnection(inner: io.forge.jam.network.PeerConnection) extends io.forge.jam.network.PeerConnection:
    @volatile var failing = false
    override def hashCode: Int =
      if failing then throw new IllegalStateException("local failure (simulated)") else inner.hashCode
    override def equals(o: Any): Boolean = o.asInstanceOf[AnyRef] eq this
    def initiator = inner.initiator
    def openedAtMillis = inner.openedAtMillis
    def peerKey = inner.peerKey
    def peerPublicKey = inner.peerPublicKey
    def negotiatedAlpn = inner.negotiatedAlpn
    def holdInbound(bytes: Long) = inner.holdInbound(bytes)
    def releaseInbound(bytes: Long) = inner.releaseInbound(bytes)
    def heldInboundBytes = inner.heldInboundBytes
    def pendingOutboundBytes = inner.pendingOutboundBytes
    def droppedOutboundMessages = inner.droppedOutboundMessages
    def openStream(kind: Byte) = inner.openStream(kind)
    def close() = inner.close()
    def isOpen = inner.isOpen
    def openStreamCount = inner.openStreamCount
    def remoteAddress = inner.remoteAddress

  test("UP 0: a local failure handling a peer's announcement is not charged to it; an undecodable one is") {
    withNodes(blocks = 2) { (a, b, _, _) =>
      val charged = new java.util.concurrent.ConcurrentLinkedQueue[Offence]()
      val sync = new SyncService(b.chain, misbehaved = (_, o) => charged.add(o): Unit)
      var flaky: FlakyConnection = null
      val (aToB, _) = Loopback.pair(
        a.identity.publicKeyBytes,
        b.identity.publicKeyBytes,
        handlers(a),
        kind =>
          Option.when(kind == StreamKind.BlockAnnouncement)((conn, stream) =>
            flaky = new FlakyConnection(conn)
            sync.blockAnnouncementHandler.onStream(flaky, stream)
          )
      )
      try
        val stream = a.sync.openAnnouncementStream(aToB)
        eventually("B's service to take A's handshake")(flaky != null && sync.peerFinal(flaky).isDefined)
        flaky.failing = true
        a.sync.announce(a.chain.headerBytes(a.chain.best.hash).getOrElse(fail("header of A's head")))
        Thread.sleep(200)
        charged.isEmpty shouldBe true
        stream.isOpen shouldBe true
        flaky.failing = false
        stream.send(Array[Byte](1, 2, 3))
        eventually("the undecodable message to be charged")(charged.contains(Offence.Malformed))
      finally sync.shutdown()
    }
  }
