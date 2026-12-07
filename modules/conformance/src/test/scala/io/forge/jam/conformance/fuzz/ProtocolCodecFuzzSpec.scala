package io.forge.jam.conformance.fuzz

import io.forge.jam.conformance.*
import io.forge.jam.core.{ChainConfig, JamBytes}
import io.forge.jam.core.codec.Codec
import io.forge.jam.core.primitives.{Hash, Timeslot}
import io.forge.jam.protocol.state.{KeyValue, RawState}
import io.forge.jam.protocol.traces.{Genesis, TraceStep}
import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import spire.math.{UByte, UInt}

import java.nio.ByteBuffer
import java.nio.ByteOrder
import java.nio.file.{Files, Path, Paths}
import scala.jdk.CollectionConverters.*
import scala.util.Using

class ProtocolCodecFuzzSpec extends AnyFunSuite with Matchers:

  private given config: ChainConfig = ChainConfig.TINY
  private val baseDir = sys.props.getOrElse("jam.base.dir", System.getProperty("user.dir"))
  private val harness = new ProtoHarness(ProtoHarness.cleanDecodeFailure)

  info(s"proto fuzz ${ProtoFuzzParams.describe}")

  private def decodeMsgIn(spec: ChainConfig)(bytes: Array[Byte]): (Array[Byte], Int) =
    val (msg, used) = ProtocolMessage.decodeMessage(JamBytes.wrap(bytes), 0, spec)
    (ProtocolMessage.encodeMessage(msg, spec).toArray, used)

  private def decodeMsg(bytes: Array[Byte]): (Array[Byte], Int) = decodeMsgIn(examplesConfig)(bytes)

  private lazy val examplesRoot: Option[Path] =
    val root = Paths.get(baseDir, "jam-conformance", "fuzz-proto", "examples")
    Option.when(Files.isDirectory(root))(Using.resource(Files.list(root))(_.iterator().asScala.toList))
      .flatMap(_.filter(Files.isDirectory(_)).sortBy(_.getFileName.toString).lastOption)

  private lazy val examplesConfig: ChainConfig =
    examplesRoot.map(r => TraceSpec.forVersion(r.getFileName.toString)).getOrElse(TraceSpec.current)

  private lazy val examples: List[Path] =
    examplesRoot.toList.flatMap { root =>
      List("no_forks", "forks").map(root.resolve).filter(Files.isDirectory(_)).flatMap { d =>
        Using.resource(Files.list(d))(_.iterator().asScala.filter(_.toString.endsWith(".bin")).toList)
      }
    }.sortBy(_.toString)

  private def requireExamples(): Unit = assume(examples.nonEmpty, "jam-conformance/fuzz-proto/examples not found")

  private lazy val decodable: List[Path] = examples.filter { p =>
    try { decodeMsg(Files.readAllBytes(p)); true }
    catch case _: io.forge.jam.core.codec.CodecDecodingException => false
  }

  test("every decodable fuzz-proto example decodes completely and re-encodes to its exact bytes") {
    requireExamples()
    val drift = examples.filterNot(decodable.contains)
    info(s"${examples.size} messages from ${examplesRoot.get}; ${drift.size} do not decode (example/GP version drift)")
    drift.take(5).foreach(p => info(s"  e.g. ${p.getParent.getFileName}/${p.getFileName}"))
    examples.filter(p => p.getFileName.toString.contains("peer_info") || p.getFileName.toString.contains("state_root"))
      .foreach(p => withClue(s"$p: ")(decodable should contain(p)))
    for p <- decodable do
      val bytes = Files.readAllBytes(p)
      withClue(s"$p: ") {
        val (re, used) = decodeMsg(bytes)
        used shouldBe bytes.length
        re shouldBe bytes
      }
  }

  test("encodeWithFrame prefixes exactly the message length as u32 LE") {
    requireExamples()
    for p <- decodable.take(40) do
      val bytes = Files.readAllBytes(p)
      val (msg, _) = ProtocolMessage.decodeMessage(JamBytes.wrap(bytes), 0, examplesConfig)
      val framed = ProtocolMessage.encodeWithFrame(msg, examplesConfig)
      ByteBuffer.wrap(framed, 0, 4).order(ByteOrder.LITTLE_ENDIAN).getInt shouldBe bytes.length
      framed.drop(4) shouldBe bytes
  }

  private lazy val mutationSeeds: List[Path] =
    val byType = decodable.groupBy(_.getFileName.toString.dropWhile(_ != '_'))
    byType.toList.sortBy(_._1).flatMap { (kind, ps) =>
      if kind.contains("import_block") then ps.sortBy(_.toString).grouped(math.max(1, ps.size / 6)).map(_.head).toList
      else ps.take(2)
    }

  test("mutated example messages fail cleanly or decode canonically") {
    requireExamples()
    val all = mutationSeeds.flatMap { p =>
      val bytes = Files.readAllBytes(p)
      val rnd = ProtoFuzzParams.random(s"proto/${p.getFileName}")
      val (f, n) = harness.run(p.getFileName.toString, decodeMsg, ProtoMutations.all(bytes, rnd,
        ProtoFuzzParams.iterations, ProtoFuzzParams.prefixLimit))
      info(s"${p.getParent.getFileName}/${p.getFileName}: $n cases")
      f
    }
    withClue(s"${ProtoFuzzParams.describe}\n${all.mkString("\n")}\n")(all shouldBe empty)
  }

  test("every discriminant byte in front of every example body fails cleanly or decodes canonically") {
    requireExamples()
    val bodies = mutationSeeds.map(Files.readAllBytes).map(_.drop(1)).distinctBy(_.toSeq.take(64))
    val mutants = for body <- bodies.iterator; d <- Iterator.range(0, 256) yield Mutant(f"disc=0x$d%02x", d.toByte +: body)
    val (findings, n) = harness.run("discriminants", decodeMsg, mutants)
    info(s"$n cases")
    withClue(findings.mkString("\n"))(findings shouldBe empty)
  }

  private def genKeyvals(rnd: scala.util.Random, n: Int): List[KeyValue] =
    List.fill(n) {
      val k = new Array[Byte](31); rnd.nextBytes(k)
      val v = new Array[Byte](rnd.nextInt(8) match { case 0 => 0; case 1 => 128; case _ => rnd.nextInt(300) })
      rnd.nextBytes(v)
      KeyValue(JamBytes.wrap(k), JamBytes.wrap(v))
    }

  private def genHash(rnd: scala.util.Random): Hash =
    val a = new Array[Byte](32); rnd.nextBytes(a); Hash.wrap(a)

  private def genString(rnd: scala.util.Random): String =
    val cps = "ajz09 -_ü中😀".codePoints().toArray
    val sb = new java.lang.StringBuilder
    for _ <- 0 until rnd.nextInt(80) do sb.appendCodePoint(cps(rnd.nextInt(cps.length)))
    sb.toString

  private lazy val fallbackTrace: Option[FuzzClient.TraceDir] =
    FuzzClient.TraceDir.find(Paths.get(baseDir, "jamtestvectors", "traces", "fallback"))

  private def genMessage(rnd: scala.util.Random): ProtocolMessage =
    def v() = Version(UByte(rnd.nextInt(256)), UByte(rnd.nextInt(256)), UByte(rnd.nextInt(256)))
    rnd.nextInt(6) match
      case 0 => ProtocolMessage.PeerInfoMsg(PeerInfo(UByte(rnd.nextInt(256)), UInt(rnd.nextInt()), v(), v(), genString(rnd)))
      case 1 => ProtocolMessage.StateRootMsg(StateRoot(genHash(rnd)))
      case 2 => ProtocolMessage.GetStateMsg(GetState(genHash(rnd)))
      case 3 => ProtocolMessage.StateMsg(State(genKeyvals(rnd, rnd.nextInt(6))))
      case 4 => ProtocolMessage.ErrorMsg(Error(genString(rnd)))
      case _ =>
        fallbackTrace match
          case Some(t) =>
            val header = t.readGenesis(config).header
            val ancestry = List.fill(rnd.nextInt(4))(AncestryItem(Timeslot(rnd.nextInt()), genHash(rnd)))
            ProtocolMessage.InitializeMsg(Initialize(header, genKeyvals(rnd, rnd.nextInt(6)), ancestry))
          case None => ProtocolMessage.ErrorMsg(Error(genString(rnd)))

  test("generated messages round-trip through encodeMessage/decodeMessage and survive mutation") {
    val rnd = ProtoFuzzParams.random("proto/generated")
    val seeds = Vector.newBuilder[Array[Byte]]
    for i <- 0 until math.max(60, ProtoFuzzParams.iterations) do
      val msg = genMessage(rnd)
      val bytes = ProtocolMessage.encodeMessage(msg, config).toArray
      withClue(s"sample $i ${Hex.short(bytes)}: ") {
        ProtocolMessage.decodeMessage(JamBytes.wrap(bytes), 0, config) shouldBe (msg, bytes.length)
      }
      if i < 30 then seeds += bytes
    val mutants = seeds.result().iterator.flatMap(b => ProtoMutations.all(b, rnd, 40, 1024))
    val (findings, _) = harness.run("generated", decodeMsgIn(config), mutants)
    withClue(findings.mkString("\n"))(findings shouldBe empty)
  }

  private def codecDecode[A](c: Codec[A])(bytes: Array[Byte]): (Array[Byte], Int) =
    c.decodeAt(bytes, 0) match
      case Right((v, used)) => (c.encode(v), used)
      case Left(err)        => throw new io.forge.jam.core.codec.CodecDecodingException(err)

  test("trace genesis and steps (header + full-state keyvals + block) decode and re-encode exactly") {
    val traces = Seq("fallback", "safrole", "storage", "preimages", "fuzzy")
      .flatMap(n => FuzzClient.TraceDir.find(Paths.get(baseDir, "jamtestvectors", "traces", n)).map(n -> _))
    assume(traces.nonEmpty, "jamtestvectors/traces not found")
    for (name, t) <- traces do
      val g = Files.readAllBytes(t.genesis)
      val (gre, gused) = codecDecode(Genesis.codec(config.epochLength))(g)
      gused shouldBe g.length
      gre shouldBe g
      for s <- t.steps.take(3) do
        val b = Files.readAllBytes(s)
        withClue(s"$name/${s.getFileName}: ") {
          val (re, used) = codecDecode(TraceStep.codec(config.epochLength, config.coresCount))(b)
          used shouldBe b.length
          re shouldBe b
        }
  }

  test("mutated keyvals, raw states, genesis and trace steps fail cleanly or decode canonically") {
    val t = fallbackTrace.getOrElse(cancel("jamtestvectors/traces/fallback not found"))
    val genesis = Files.readAllBytes(t.genesis)
    val step = Files.readAllBytes(t.steps.head)
    val stateBytes = summon[Codec[RawState]].encode(t.readGenesis(config).state)
    val kvs = t.readGenesis(config).state.keyvals
    val rnd = ProtoFuzzParams.random("proto/state")
    val iters = ProtoFuzzParams.iterations
    val runs = Seq(
      harness.run("keyvals", codecDecode(summon[Codec[KeyValue]]),
        kvs.iterator.take(30).flatMap(kv => ProtoMutations.all(summon[Codec[KeyValue]].encode(kv), rnd, 20, 256))),
      harness.run("rawState", codecDecode(summon[Codec[RawState]]), ProtoMutations.all(stateBytes, rnd, iters, ProtoFuzzParams.prefixLimit)),
      harness.run("genesis", codecDecode(Genesis.codec(config.epochLength)), ProtoMutations.all(genesis, rnd, iters, 1024)),
      harness.run("traceStep", codecDecode(TraceStep.codec(config.epochLength, config.coresCount)),
        ProtoMutations.all(step, rnd, iters, 1024))
    )
    val findings = runs.flatMap(_._1)
    info(s"${runs.map(_._2).sum} cases")
    withClue(findings.mkString("\n"))(findings shouldBe empty)
  }
