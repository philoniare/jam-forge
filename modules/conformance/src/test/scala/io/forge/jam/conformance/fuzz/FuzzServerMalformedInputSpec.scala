package io.forge.jam.conformance.fuzz

import io.forge.jam.conformance.*
import io.forge.jam.core.{ChainConfig, JamBytes}
import io.forge.jam.core.codec.CodecDecodingException
import io.forge.jam.protocol.traces.TraceStep
import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

import java.io.IOException
import java.nio.{ByteBuffer, ByteOrder}
import java.nio.file.{Files, Paths}
import java.util.concurrent.{Executors, TimeUnit, TimeoutException}
import scala.collection.mutable.ArrayBuffer
import scala.util.Using

class FuzzServerMalformedInputSpec extends AnyFunSuite with Matchers:

  private given config: ChainConfig = ChainConfig.TINY
  private val baseDir = sys.props.getOrElse("jam.base.dir", System.getProperty("user.dir"))
  private lazy val trace = FuzzClient.TraceDir.find(Paths.get(baseDir, "jamtestvectors", "traces", "fallback"))
  private lazy val genesis = trace.get.readGenesis(config)
  private lazy val steps: Vector[TraceStep] = trace.get.steps.take(3).map(trace.get.readStep(_, config))
  private val replyTimeoutMs = math.max(30_000L, ProtoFuzzParams.timeoutMs)

  private def requireTrace(): Unit = assume(trace.isDefined, "jamtestvectors/traces/fallback not found")

  info(s"server fuzz ${ProtoFuzzParams.describe}")

  private enum Outcome:
    case Reply(msg: ProtocolMessage)
    case Closed(reason: String)
    case Hung

  private val ioPool = Executors.newCachedThreadPool(ProtoHarness.daemon)

  private def exchange(client: FuzzClient, raw: Array[Byte]): Outcome =
    val f = ioPool.submit(() =>
      try
        client.sendRaw(raw)
        Outcome.Reply(client.readReply())
      catch case e: IOException => Outcome.Closed(e.getClass.getSimpleName)
    )
    try f.get(replyTimeoutMs, TimeUnit.MILLISECONDS)
    catch
      case _: TimeoutException =>
        f.cancel(true)
        Outcome.Hung
      case e: java.util.concurrent.ExecutionException => Outcome.Closed(e.getCause.toString)

  private def frame(body: Array[Byte]): Array[Byte] =
    ByteBuffer.allocate(4).order(ByteOrder.LITTLE_ENDIAN).putInt(body.length).array() ++ body

  private def lengthOnly(n: Int): Array[Byte] = ByteBuffer.allocate(4).order(ByteOrder.LITTLE_ENDIAN).putInt(n).array()

  private def msgBytes(m: ProtocolMessage): Array[Byte] = ProtocolMessage.encodeMessage(m, config).toArray

  private lazy val peerInfo = msgBytes(FuzzClient.fuzzerPeerInfo("malformed-input-spec"))
  private lazy val initialize = msgBytes(ProtocolMessage.InitializeMsg(Initialize(genesis.header, genesis.state.keyvals, Nil)))

  private def withServer(test: FuzzServer => Unit): Unit =
    val dir = Files.createTempDirectory("jam-fuzz-malformed")
    val server = FuzzServer.start(dir.resolve("fuzz.sock"), config, FileLogger.noop)
    try test(server)
    finally server.close()

  private lazy val headerLength =
    io.forge.jam.core.types.header.Header.headerCodec(config.epochLength).encode(genesis.header).length

  private def connect(server: FuzzServer): FuzzClient = FuzzClient.connect(server.socketPath, config, waitSecs = 5)

  private def session(server: FuzzServer, init: Boolean): FuzzClient =
    val c = connect(server)
    exchange(c, frame(peerInfo)) shouldBe a[Outcome.Reply]
    if init then
      exchange(c, frame(initialize)) shouldBe Outcome.Reply(ProtocolMessage.StateRootMsg(StateRoot(genesis.state.stateRoot)))
    c

  private def assertServing(server: FuzzServer): Unit =
    server.isRunning shouldBe true
    server.failed shouldBe None
    Using.resource(session(server, init = true)) { c =>
      exchange(c, frame(msgBytes(ProtocolMessage.ImportBlockMsg(ImportBlock(steps.head.block))))) shouldBe
        Outcome.Reply(ProtocolMessage.StateRootMsg(StateRoot(steps.head.postState.stateRoot)))
    }

  private enum Expect:
    case Decodes, InvalidBlock, Malformed

  private def classify(body: Array[Byte]): Expect =
    try
      val (_, used) = ProtocolMessage.decodeMessage(JamBytes.wrap(body), 0, config)
      if used == body.length then Expect.Decodes else Expect.Malformed
    catch
      case e: CodecDecodingException if e.nonCanonical && (body(0) & 0xff) == ImportBlock.DISCRIMINANT =>
        Expect.InvalidBlock
      case _: Throwable => Expect.Malformed

  test("malformed frames end only their own session; the server keeps accepting sessions") {
    requireTrace()
    val importFirst = msgBytes(ProtocolMessage.ImportBlockMsg(ImportBlock(steps.head.block)))
    val cases: Seq[(String, Array[Byte], Boolean, Boolean)] = Seq(
      ("zero length", lengthOnly(0), false, false),
      ("negative length", lengthOnly(-1), false, false),
      ("length over the 100 MB cap", lengthOnly(ProtocolHandler.MaxFrameBytes + 1), false, false),
      ("length longer than the bytes sent, then EOF", lengthOnly(64) ++ Array[Byte](0, 1, 2), false, true),
      ("length prefix cut short, then EOF", Array[Byte](5, 0), false, true),
      ("unknown discriminant", frame(Array[Byte](0x07, 1, 2, 3)), false, false),
      ("discriminant only, PeerInfo", frame(Array[Byte](0x00)), false, false),
      ("truncated PeerInfo", frame(peerInfo.dropRight(3)), false, false),
      ("PeerInfo with a 2^32 name length", frame(peerInfo.take(13) ++ ProtoMutations.oversizedCompacts(5)), false, false),
      ("truncated Initialize", frame(initialize.take(1000)), false, false),
      ("Initialize claiming 2^31 keyvals", frame(initialize.take(1 + headerLength) ++ ProtoMutations.oversizedCompacts(3)), false, false),
      ("truncated ImportBlock", frame(importFirst.take(importFirst.length / 2)), true, false),
      ("ImportBlock body of 5 bytes", frame(Array[Byte](0x03, 1, 2, 3, 4)), true, false),
      ("truncated GetState", frame(Array[Byte](0x04) ++ Array.fill[Byte](10)(7)), true, false),
      ("StateRoot sent by the fuzzer", frame(msgBytes(ProtocolMessage.StateRootMsg(StateRoot(genesis.state.stateRoot)))), true, false)
    )
    withServer { server =>
      for (name, raw, init, halfClose) <- cases do
        withClue(s"$name (${Hex.short(raw, 48)}): ") {
          Using.resource(session(server, init)) { c =>
            if halfClose then
              c.sendRaw(raw)
              c.close()
            else
              exchange(c, raw) match
                case Outcome.Closed(_) => ()
                case other             => fail(s"expected the server to close the session, got $other")
          }
          server.isRunning shouldBe true
          server.failed shouldBe None
          Using.resource(session(server, init = false))(_ => ())
        }
      assertServing(server)
    }
  }

  private final case class ServerFinding(seed: String, mutation: String, body: Array[Byte], detail: String):
    override def toString = s"[$seed] $mutation: $detail\n    body(${body.length}B)=${Hex.short(body)}"

  private def fuzzFrames(
      server: FuzzServer,
      seedName: String,
      seed: Array[Byte],
      init: Boolean,
      count: Int,
      okReply: ProtocolMessage => Boolean,
      malformedAfterDecode: Array[Byte] => Boolean = _ => false,
      freshSessionEach: Boolean = false
  ): Seq[ServerFinding] =
    val rnd = ProtoFuzzParams.random(s"server/$seedName")
    val findings = ArrayBuffer.empty[ServerFinding]
    var client: FuzzClient = null
    try
      for _ <- 0 until count if findings.size < 10 do
        val m = ProtoMutations.bodyOnly(seed, rnd)
        if m.bytes.nonEmpty then
          if client == null then client = session(server, init)
          val expect = if malformedAfterDecode(m.bytes) then Expect.Malformed else classify(m.bytes)
          val outcome = exchange(client, frame(m.bytes))
          def note(detail: String) = findings += ServerFinding(seedName, m.kind, m.bytes, s"$detail (codec: $expect)")
          outcome match
            case Outcome.Hung => note("no reply within the timeout"); client.close(); client = null
            case Outcome.Closed(_) =>
              client.close(); client = null
              if expect == Expect.Decodes then note("session ended on a frame that decodes (out-of-protocol failure)")
              else if expect == Expect.InvalidBlock then note("session ended instead of an Error reply")
            case Outcome.Reply(r) =>
              if expect == Expect.Malformed then note(s"replied $r to a malformed frame")
              else if expect == Expect.InvalidBlock && !r.isInstanceOf[ProtocolMessage.ErrorMsg] then note(s"replied $r")
              else if !okReply(r) then note(s"unexpected reply $r")
              if freshSessionEach then
                client.close(); client = null
          server.isRunning shouldBe true
          server.failed shouldBe None
    finally if client != null then client.close()
    findings.toList

  test("mutated PeerInfo frames get a PeerInfo reply or end the session") {
    requireTrace()
    withServer { server =>
      val findings = ArrayBuffer.empty[ServerFinding]
      val rnd = ProtoFuzzParams.random("server/peerinfo")
      for _ <- 0 until ProtoFuzzParams.serverIterations do
        val m = ProtoMutations.bodyOnly(peerInfo, rnd)
        val expect = classify(m.bytes)
        Using.resource(connect(server)) { c =>
          (exchange(c, frame(m.bytes)), expect) match
            case (Outcome.Reply(_: ProtocolMessage.PeerInfoMsg), Expect.Decodes) => ()
            case (Outcome.Closed(_), Expect.Malformed)                         => ()
            case (other, e) => findings += ServerFinding("peerInfo", m.kind, m.bytes, s"$other (codec: $e)")
        }
      withClue(findings.mkString("\n"))(findings shouldBe empty)
      assertServing(server)
    }
  }

  test("mutated ImportBlock frames get StateRoot or Error, or end the session only when malformed") {
    requireTrace()
    withServer { server =>
      val findings = steps.zipWithIndex.flatMap { (s, i) =>
        val seed = msgBytes(ProtocolMessage.ImportBlockMsg(ImportBlock(s.block)))
        fuzzFrames(server, s"importBlock$i", seed, init = true, ProtoFuzzParams.serverIterations / steps.size + 1, {
          case _: ProtocolMessage.StateRootMsg | _: ProtocolMessage.ErrorMsg => true
          case _                                                            => false
        })
      }
      withClue(s"${ProtoFuzzParams.describe}\n${findings.mkString("\n")}")(findings shouldBe empty)
      assertServing(server)
    }
  }

  test("mutated GetState and Initialize frames get their reply or end the session") {
    requireTrace()
    withServer { server =>
      val getState = msgBytes(ProtocolMessage.GetStateMsg(GetState(io.forge.jam.core.primitives.Hash.zero)))
      val f1 = fuzzFrames(server, "getState", getState, init = true, ProtoFuzzParams.serverIterations / 2, _ => true)
        .filterNot(_.detail.startsWith("session ended on a frame that decodes"))
      val f2 = fuzzFrames(server, "initialize", initialize, init = false, ProtoFuzzParams.serverIterations / 2, {
        case _: ProtocolMessage.StateRootMsg => true
        case _                               => false
      }, malformedAfterDecode = ServerFuzzFixtures.hasDuplicateKeys, freshSessionEach = true)
      val findings = f1 ++ f2
      withClue(s"${ProtoFuzzParams.describe}\n${findings.mkString("\n")}")(findings shouldBe empty)
      assertServing(server)
    }
  }

  test("a frame with bytes after a complete message is malformed and ends the session") {
    requireTrace()
    val importFirst = msgBytes(ProtocolMessage.ImportBlockMsg(ImportBlock(steps.head.block)))
    withServer { server =>
      Using.resource(connect(server)) { c =>
        exchange(c, frame(peerInfo ++ Array[Byte](0xde.toByte, 0xad.toByte))) shouldBe a[Outcome.Closed]
      }
      Using.resource(session(server, init = true)) { c =>
        exchange(c, frame(importFirst :+ 0.toByte)) shouldBe a[Outcome.Closed]
      }
      assertServing(server)
    }
  }

  test("an Initialize whose state repeats a key ends only its session; the server thread survives") {
    requireTrace()
    val dup = Hex.parse(ServerFuzzFixtures.duplicateKeyInitialize)
    ServerFuzzFixtures.hasDuplicateKeys(dup) shouldBe true
    withServer { server =>
      Using.resource(session(server, init = false)) { c =>
        exchange(c, frame(dup)) shouldBe a[Outcome.Closed]
      }
      server.failed shouldBe None
      server.isRunning shouldBe true
      assertServing(server)
    }
  }

  test("state merklization rejects a repeated key with an ordinary exception") {
    val kv = io.forge.jam.protocol.state.KeyValue(JamBytes.zeros(31), JamBytes.empty)
    val thrown =
      try { io.forge.jam.protocol.state.StateMerklization.stateMerklize(List(kv, kv)); None }
      catch case t: Throwable => Some(t)
    thrown.map(_.getClass) shouldBe Some(classOf[IllegalArgumentException])
    val many = List.tabulate(100)(i => io.forge.jam.protocol.state.KeyValue(JamBytes.wrap(Array.fill[Byte](31)(i.toByte)), JamBytes.empty))
    an[IllegalArgumentException] should be thrownBy io.forge.jam.protocol.state.StateMerklization.stateMerklize(many :+ many(42))
    noException should be thrownBy io.forge.jam.protocol.state.StateMerklization.stateMerklize(many)
  }

  test("a second Initialize in one session closes the connection") {
    requireTrace()
    withServer { server =>
      Using.resource(session(server, init = true)) { c =>
        exchange(c, frame(initialize)) shouldBe a[Outcome.Closed]
      }
      assertServing(server)
    }
  }
