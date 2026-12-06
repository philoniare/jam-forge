package io.forge.jam.network

import java.net.InetSocketAddress
import java.util.concurrent.{LinkedBlockingQueue, TimeUnit}

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

class JamnpNodeSpec extends AnyFunSuite with Matchers:

  private val config = JamnpConfig(genesisHashPrefix = "deadbeef")

  private def await[A](q: LinkedBlockingQueue[A], seconds: Int = 10): A =
    val v = q.poll(seconds.toLong, TimeUnit.SECONDS)
    if v == null then fail("timed out waiting for message")
    v

  test("preferred initiator rule is symmetric and total") {
    val a = Array.fill[Byte](32)(0x01)
    val b = Array.fill[Byte](32)(0x02)
    val p1 = PreferredInitiator.of(a, b)
    val p2 = PreferredInitiator.of(b, a)
    p1 shouldBe p2
    (p1 eq a) || (p1 eq b) shouldBe true

    // Flipping the top bit of one key's last byte flips the choice.
    val bHigh = b.clone(); bHigh(31) = 0x80.toByte
    PreferredInitiator.of(a, bHigh) should not be theSameInstanceAs(
      PreferredInitiator.of(a, b) match
        case x if x eq a => a
        case _           => bHigh
    )
  }

  test("CE-style request/response: kind dispatch, framing, FIN semantics") {
    val serverNode = new JamnpNode(NodeIdentity.generate(), config)
    val clientNode = new JamnpNode(NodeIdentity.generate(), config)

    // CE 128-style responder: one request message → two response messages + FIN.
    serverNode.registerHandler(
      StreamKind.BlockRequest,
      (conn: JamnpConnection, stream: JamnpStream) =>
        stream.onMessage { request =>
          stream.send(("resp1:" + new String(request, "UTF-8")).getBytes("UTF-8"))
          stream.send("resp2".getBytes("UTF-8"))
          stream.finish()
        }
    )

    try
      serverNode.start(new InetSocketAddress("127.0.0.1", 0))
      val conn = clientNode
        .connect(new InetSocketAddress("127.0.0.1", serverNode.boundPort))
        .get(10, TimeUnit.SECONDS)

      conn.negotiatedAlpn shouldBe "jamnp-s/1/deadbeef"
      conn.peerKey shouldBe serverNode.identity.publicKeyBytes

      val responses = new LinkedBlockingQueue[Array[Byte]]()
      val closed = new LinkedBlockingQueue[Boolean]()
      val stream = conn.openStream(StreamKind.BlockRequest).get(10, TimeUnit.SECONDS)
      stream.onMessage(responses.offer(_))
      stream.onClosed(() => closed.offer(true))

      stream.send("blocks-please".getBytes("UTF-8"))
      stream.finish()

      new String(await(responses), "UTF-8") shouldBe "resp1:blocks-please"
      new String(await(responses), "UTF-8") shouldBe "resp2"
      await(closed) shouldBe true
    finally
      clientNode.shutdown()
      serverNode.shutdown()
  }

  test("UP-style persistent stream exchanges messages both ways") {
    val serverNode = new JamnpNode(NodeIdentity.generate(), config)
    val clientNode = new JamnpNode(NodeIdentity.generate(), config)

    val serverReceived = new LinkedBlockingQueue[String]()
    serverNode.registerHandler(
      StreamKind.BlockAnnouncement,
      (conn: JamnpConnection, stream: JamnpStream) =>
        stream.onMessage { msg =>
          serverReceived.offer(new String(msg, "UTF-8"))
          stream.send("server-handshake".getBytes("UTF-8"))
        }
    )

    try
      serverNode.start(new InetSocketAddress("127.0.0.1", 0))
      val conn = clientNode
        .connect(new InetSocketAddress("127.0.0.1", serverNode.boundPort))
        .get(10, TimeUnit.SECONDS)

      val fromServer = new LinkedBlockingQueue[String]()
      val stream = conn.openStream(StreamKind.BlockAnnouncement).get(10, TimeUnit.SECONDS)
      stream.onMessage(msg => fromServer.offer(new String(msg, "UTF-8")))

      stream.send("client-handshake".getBytes("UTF-8"))
      await(serverReceived) shouldBe "client-handshake"
      await(fromServer) shouldBe "server-handshake"

      // Stream stays open; further announcements flow.
      stream.send("announce-1".getBytes("UTF-8"))
      await(serverReceived) shouldBe "announce-1"
      stream.isOpen shouldBe true
    finally
      clientNode.shutdown()
      serverNode.shutdown()
  }

  test("messages that arrive before onMessage is registered are delivered in order") {
    val serverNode = new JamnpNode(NodeIdentity.generate(), config)
    val clientNode = new JamnpNode(NodeIdentity.generate(), config)

    // UP 0-style acceptor: sends its handshake as soon as the stream opens.
    serverNode.registerHandler(
      StreamKind.BlockAnnouncement,
      (conn: JamnpConnection, stream: JamnpStream) =>
        stream.onMessage(_ => ())
        stream.send("early-1".getBytes("UTF-8"))
        stream.send("early-2".getBytes("UTF-8"))
    )

    try
      serverNode.start(new InetSocketAddress("127.0.0.1", 0))
      val conn = clientNode
        .connect(new InetSocketAddress("127.0.0.1", serverNode.boundPort))
        .get(10, TimeUnit.SECONDS)

      val stream = conn.openStream(StreamKind.BlockAnnouncement).get(10, TimeUnit.SECONDS)
      // Let the server's frames land before a receiver exists.
      Thread.sleep(500)
      val fromServer = new LinkedBlockingQueue[String]()
      stream.onMessage(msg => fromServer.offer(new String(msg, "UTF-8")))

      await(fromServer) shouldBe "early-1"
      await(fromServer) shouldBe "early-2"
    finally
      clientNode.shutdown()
      serverNode.shutdown()
  }

  test("streams of unregistered kinds are rejected") {
    val serverNode = new JamnpNode(NodeIdentity.generate(), config)
    val clientNode = new JamnpNode(NodeIdentity.generate(), config)

    try
      serverNode.start(new InetSocketAddress("127.0.0.1", 0))
      val conn = clientNode
        .connect(new InetSocketAddress("127.0.0.1", serverNode.boundPort))
        .get(10, TimeUnit.SECONDS)

      val closed = new LinkedBlockingQueue[Boolean]()
      val stream = conn.openStream(StreamKind.JudgmentPublication).get(10, TimeUnit.SECONDS)
      stream.onClosed(() => closed.offer(true))
      stream.send("hello".getBytes("UTF-8"))

      await(closed) shouldBe true
    finally
      clientNode.shutdown()
      serverNode.shutdown()
  }

  test("a close that lands before onClosed is registered is still reported, once") {
    val serverNode = new JamnpNode(NodeIdentity.generate(), config)
    val clientNode = new JamnpNode(NodeIdentity.generate(), config)

    try
      serverNode.start(new InetSocketAddress("127.0.0.1", 0))
      val conn = clientNode
        .connect(new InetSocketAddress("127.0.0.1", serverNode.boundPort))
        .get(10, TimeUnit.SECONDS)

      // openStream already sent the kind byte, so the peer's rejection can
      // arrive before the caller gets to register; force that ordering.
      val stream = conn.openStream(StreamKind.JudgmentPublication).get(10, TimeUnit.SECONDS)
      val deadline = System.currentTimeMillis() + 10000
      while !stream.channel.isInputShutdown && System.currentTimeMillis() < deadline do
        Thread.sleep(10)
      stream.channel.isInputShutdown shouldBe true

      val closes = new java.util.concurrent.atomic.AtomicInteger(0)
      val closed = new LinkedBlockingQueue[Boolean]()
      stream.onClosed { () =>
        closes.incrementAndGet()
        closed.offer(true)
      }
      await(closed) shouldBe true

      // Tearing the stream down signals closure again; the listener must not rerun.
      stream.close()
      val inactiveDeadline = System.currentTimeMillis() + 10000
      while stream.isOpen && System.currentTimeMillis() < inactiveDeadline do Thread.sleep(10)
      stream.isOpen shouldBe false
      // Let the event loop run any close handlers still queued behind the close.
      stream.channel.eventLoop().submit(new Runnable { def run(): Unit = () }).get(10, TimeUnit.SECONDS)
      closes.get shouldBe 1
    finally
      clientNode.shutdown()
      serverNode.shutdown()
  }

  test("large frames round-trip (multi-megabyte messages)") {
    val serverNode = new JamnpNode(NodeIdentity.generate(), config)
    val clientNode = new JamnpNode(NodeIdentity.generate(), config)

    serverNode.registerHandler(
      StreamKind.WorkPackageSubmission,
      (conn: JamnpConnection, stream: JamnpStream) =>
        stream.onMessage { request =>
          stream.send(request) // echo
          stream.finish()
        }
    )

    try
      serverNode.start(new InetSocketAddress("127.0.0.1", 0))
      val conn = clientNode
        .connect(new InetSocketAddress("127.0.0.1", serverNode.boundPort))
        .get(10, TimeUnit.SECONDS)

      val payload = new Array[Byte](3 * 1024 * 1024)
      new java.util.Random(42).nextBytes(payload)

      val responses = new LinkedBlockingQueue[Array[Byte]]()
      val stream = conn.openStream(StreamKind.WorkPackageSubmission).get(10, TimeUnit.SECONDS)
      stream.onMessage(responses.offer(_))
      stream.send(payload)
      stream.finish()

      val echoed = await(responses, seconds = 30)
      echoed.length shouldBe payload.length
      java.util.Arrays.equals(echoed, payload) shouldBe true
    finally
      clientNode.shutdown()
      serverNode.shutdown()
  }

  // From the QUIC transport spike, whose handshake-and-echo test over raw netty this spec's real JamnpNode handshakes
  // replaced: the certificate's own form, which validateCertificate does not look at.
  test("an Ed25519 identity makes a self-signed certificate with the JAMNP alternative name") {
    val id = NodeIdentity.generate()
    id.publicKeyBytes.length shouldBe 32
    id.altName.length shouldBe 53
    id.altName.head shouldBe 'e'
    id.altName.tail.forall(c => "abcdefghijklmnopqrstuvwxyz234567".contains(c)) shouldBe true
    // Self-signature verifies with its own key.
    id.certificate.verify(id.keyPair.getPublic)
    // SAN carries the alt-name.
    val sans = id.certificate.getSubjectAlternativeNames
    sans should not be null
    sans.iterator().next().get(1) shouldBe id.altName
    // Raw key extraction round-trips through the certificate.
    NodeIdentity.peerPublicKey(id.certificate) shouldBe id.publicKeyBytes
  }

  test("JAMNP-S: certificates are checked for an Ed25519 key and a matching alternative name") {
    val id = NodeIdentity.generate()
    NodeIdentity.validateCertificate(id.certificate).map(_.toSeq) shouldBe Right(id.publicKeyBytes.toSeq)
    // Another identity's certificate validates to that identity's key only.
    val other = NodeIdentity.generate()
    NodeIdentity.validateCertificate(other.certificate).map(_.toSeq) should not be Right(id.publicKeyBytes.toSeq)
  }

  test("inbound: one address is capped, and a validator is admitted when ordinary peers hold every slot") {
    // Three slots for ordinary peers (5 less 2 for builders); at most two per address.
    val serverNode = new JamnpNode(
      NodeIdentity.generate(),
      config.copy(maxInboundConnections = 5, builderSlots = 2, maxInboundPerAddress = 2)
    )
    val validatorId = NodeIdentity.generate()
    serverNode.setPriorityPeers(k => java.util.Arrays.equals(k, validatorId.publicKeyBytes))
    val strangers = Seq.fill(3)(new JamnpNode(NodeIdentity.generate(), config))
    val validator = new JamnpNode(validatorId, config)
    def staysOpen(c: JamnpConnection): Boolean = allStayOpen(Seq(c))
    /** Whether every one of `cs` is still open after the same 1.5 s, watched together rather than in turn. */
    def allStayOpen(cs: Seq[JamnpConnection]): Boolean =
      val deadline = System.currentTimeMillis() + 1500
      while cs.forall(_.isOpen) && System.currentTimeMillis() < deadline do Thread.sleep(50)
      cs.forall(_.isOpen)
    try
      serverNode.start(new InetSocketAddress("127.0.0.1", 0))
      val address = new InetSocketAddress("127.0.0.1", serverNode.boundPort)
      val first = strangers.take(2).map(_.connect(address).get(10, TimeUnit.SECONDS))
      allStayOpen(first) shouldBe true
      // A third from the same address is over the per-address cap, though a slot is free.
      val third = strangers(2).connect(address).get(10, TimeUnit.SECONDS)
      staysOpen(third) shouldBe false

      // Validators are not counted against the address: two more take the last ordinary slot and then one of a
      // stranger's.
      val v1 = validator.connect(address).get(10, TimeUnit.SECONDS)
      staysOpen(v1) shouldBe true
      first.count(_.isOpen) shouldBe 2
      val secondValidatorId = NodeIdentity.generate()
      val secondValidator = new JamnpNode(secondValidatorId, config)
      try
        serverNode.setPriorityPeers(k =>
          java.util.Arrays.equals(k, validatorId.publicKeyBytes) || java.util.Arrays.equals(k, secondValidatorId.publicKeyBytes)
        )
        val v2 = secondValidator.connect(address).get(10, TimeUnit.SECONDS)
        staysOpen(v2) shouldBe true
        v1.isOpen shouldBe true
        val deadline = System.currentTimeMillis() + 5000
        while first.count(_.isOpen) > 1 && System.currentTimeMillis() < deadline do Thread.sleep(50)
        first.count(_.isOpen) shouldBe 1 // one stranger made room
      finally secondValidator.shutdown()
    finally
      validator.shutdown()
      strangers.foreach(_.shutdown())
      serverNode.shutdown()
  }

  test("JAMNP-S: inbound slots reserved for builders admit only /builder connections") {
    val serverNode =
      new JamnpNode(NodeIdentity.generate(), config.copy(maxInboundConnections = 1, builderSlots = 1))
    val plainNode = new JamnpNode(NodeIdentity.generate(), config)
    val builderNode = new JamnpNode(NodeIdentity.generate(), config.copy(builder = true))
    val accepted = new LinkedBlockingQueue[String]()
    serverNode.onConnectionChange((c, up) => if up then accepted.offer(c.negotiatedAlpn))
    try
      serverNode.start(new InetSocketAddress("127.0.0.1", 0))
      val address = new InetSocketAddress("127.0.0.1", serverNode.boundPort)

      val plain = scala.util.Try(plainNode.connect(address).get(10, TimeUnit.SECONDS))
      // The server closes a non-builder connection as soon as it is up.
      val deadline = System.currentTimeMillis() + 5000
      while plain.toOption.exists(_.isOpen) && System.currentTimeMillis() < deadline do Thread.sleep(50)
      plain.toOption.forall(!_.isOpen) shouldBe true

      val builder = builderNode.connect(address).get(10, TimeUnit.SECONDS)
      builder.negotiatedAlpn shouldBe "jamnp-s/1/deadbeef/builder"
      await(accepted) shouldBe "jamnp-s/1/deadbeef/builder"
      Thread.sleep(300)
      builder.isOpen shouldBe true
    finally
      builderNode.shutdown()
      plainNode.shutdown()
      serverNode.shutdown()
  }

  private def staysOpen(c: JamnpConnection): Boolean =
    val deadline = System.currentTimeMillis() + 1500
    while c.isOpen && System.currentTimeMillis() < deadline do Thread.sleep(50)
    c.isOpen

  test("builder connections count against the per-address cap and stay within the builder slots") {
    val builders = Seq.fill(3)(new JamnpNode(NodeIdentity.generate(), config.copy(builder = true)))
    val capped = new JamnpNode(NodeIdentity.generate(), config.copy(maxInboundConnections = 10, builderSlots = 5, maxInboundPerAddress = 1))
    val fewSlots = new JamnpNode(NodeIdentity.generate(), config.copy(maxInboundConnections = 10, builderSlots = 1))
    try
      capped.start(new InetSocketAddress("127.0.0.1", 0))
      fewSlots.start(new InetSocketAddress("127.0.0.1", 0))
      val toCapped = new InetSocketAddress("127.0.0.1", capped.boundPort)
      staysOpen(builders(0).connect(toCapped).get(10, TimeUnit.SECONDS)) shouldBe true
      staysOpen(builders(1).connect(toCapped).get(10, TimeUnit.SECONDS)) shouldBe false

      val toFewSlots = new InetSocketAddress("127.0.0.1", fewSlots.boundPort)
      staysOpen(builders(1).connect(toFewSlots).get(10, TimeUnit.SECONDS)) shouldBe true
      staysOpen(builders(2).connect(toFewSlots).get(10, TimeUnit.SECONDS)) shouldBe false
    finally
      builders.foreach(_.shutdown())
      capped.shutdown()
      fewSlots.shutdown()
  }

  test("JAMNP-S: a /builder connection is served every stream kind; the suffix only asks for a builder slot") {
    val serverNode = new JamnpNode(NodeIdentity.generate(), config)
    val builderNode = new JamnpNode(NodeIdentity.generate(), config.copy(builder = true))
    val plainNode = new JamnpNode(NodeIdentity.generate(), config)
    Seq(StreamKind.BlockRequest, StreamKind.WorkPackageSubmission, StreamKind.WorkPackageBundleSubmission).foreach { kind =>
      serverNode.registerHandler(
        kind,
        (_: JamnpConnection, stream: JamnpStream) =>
          stream.onMessage { msg =>
            stream.send(msg)
            stream.finish()
          }
      )
    }
    def ask(conn: JamnpConnection, kind: Byte): Option[String] =
      val answers = new LinkedBlockingQueue[Option[String]]()
      val stream = conn.openStream(kind).get(10, TimeUnit.SECONDS)
      stream.onMessage(m => answers.offer(Some(new String(m, "UTF-8"))))
      stream.onClosed(() => answers.offer(None))
      stream.send("hello".getBytes("UTF-8"))
      stream.finish()
      await(answers)
    try
      serverNode.start(new InetSocketAddress("127.0.0.1", 0))
      val address = new InetSocketAddress("127.0.0.1", serverNode.boundPort)
      val builder = builderNode.connect(address).get(10, TimeUnit.SECONDS)
      ask(builder, StreamKind.WorkPackageSubmission) shouldBe Some("hello")
      ask(builder, StreamKind.WorkPackageBundleSubmission) shouldBe Some("hello")
      ask(builder, StreamKind.BlockRequest) shouldBe Some("hello")
      ask(plainNode.connect(address).get(10, TimeUnit.SECONDS), StreamKind.BlockRequest) shouldBe Some("hello")
    finally
      builderNode.shutdown()
      plainNode.shutdown()
      serverNode.shutdown()
  }
