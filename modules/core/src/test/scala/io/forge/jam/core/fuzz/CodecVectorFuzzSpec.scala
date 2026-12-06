package io.forge.jam.core.fuzz

import io.forge.jam.core.ChainConfig
import io.forge.jam.core.codec.{Codec, JamCodecs}
import io.forge.jam.core.types.block.{Block, Extrinsic}
import io.forge.jam.core.types.context.Context
import io.forge.jam.core.types.extrinsic.{AssuranceExtrinsic, Dispute, GuaranteeExtrinsic, Preimage}
import io.forge.jam.core.types.header.Header
import io.forge.jam.core.types.tickets.TicketEnvelope
import io.forge.jam.core.types.workitem.WorkItem
import io.forge.jam.core.types.workpackage.{WorkPackage, WorkReport}
import io.forge.jam.core.types.workresult.WorkResult
import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

import java.nio.file.{Files, Path, Paths}

class CodecVectorFuzzSpec extends AnyFunSuite with Matchers:

  private val baseDir = sys.props.getOrElse("jam.base.dir", System.getProperty("user.dir"))
  private val codecDir = Paths.get(baseDir, "jamtestvectors", "codec")

  private case class Target(file: String, codec: ChainConfig => Codec[?])

  private val targets: List[Target] = List(
    Target("header_0", c => Header.headerCodec(c.epochLength)),
    Target("header_1", c => Header.headerCodec(c.epochLength)),
    Target("refine_context", _ => Codec[Context]),
    Target("work_item", _ => Codec[WorkItem]),
    Target("work_result_0", _ => Codec[WorkResult]),
    Target("work_result_1", _ => Codec[WorkResult]),
    Target("work_package", _ => Codec[WorkPackage]),
    Target("work_report", _ => Codec[WorkReport]),
    Target("extrinsic", c => Extrinsic.extrinsicCodec(c)),
    Target("block", c => Block.blockCodec(c)),
    Target("disputes_extrinsic", _ => Dispute.codec),
    Target("assurances_extrinsic", c => JamCodecs.compactPrefixedList(AssuranceExtrinsic.codec(c.coresCount))),
    Target("tickets_extrinsic", _ => JamCodecs.compactPrefixedList(Codec[TicketEnvelope])),
    Target("preimages_extrinsic", _ => JamCodecs.compactPrefixedList(Codec[Preimage])),
    Target("guarantees_extrinsic", _ => JamCodecs.compactPrefixedList(Codec[GuaranteeExtrinsic]))
  )

  private val harness = new DecodeHarness()

  info(s"codec fuzz ${FuzzParams.describe}")

  for
    (configName, config) <- List("tiny" -> ChainConfig.TINY, "full" -> ChainConfig.FULL)
    t <- targets
  do
    val path: Path = codecDir.resolve(configName).resolve(s"${t.file}.bin")

    test(s"$configName/${t.file}: decode then encode reproduces the vector bytes exactly") {
      assume(Files.isRegularFile(path), s"$path not found")
      val bytes = Files.readAllBytes(path)
      val codec = t.codec(config).asInstanceOf[Codec[Any]]
      val (value, used) = codec.decodeAt(bytes, 0).fold(e => fail(s"vector does not decode: $e"), identity)
      used shouldBe bytes.length
      codec.encode(value) shouldBe bytes
    }

    test(s"$configName/${t.file}: trailing bytes are left unread by decodeAt and rejected by decodeExact") {
      assume(Files.isRegularFile(path), s"$path not found")
      val bytes = Files.readAllBytes(path)
      val codec = t.codec(config).asInstanceOf[Codec[Any]]
      val rnd = FuzzParams.random(s"trailing/$configName/${t.file}")
      for n <- Seq(1, 2, 9, 1 + rnd.nextInt(64)) do
        val garbage = Array.fill(n)(rnd.nextInt(256).toByte)
        val withTail = bytes ++ garbage
        codec.decodeAt(withTail, 0).map(_._2) shouldBe Right(bytes.length)
        codec.decodeExact(withTail).isLeft shouldBe true
    }

    test(s"$configName/${t.file}: mutated encodings fail cleanly or decode canonically") {
      assume(Files.isRegularFile(path), s"$path not found")
      val bytes = Files.readAllBytes(path)
      val codec = t.codec(config).asInstanceOf[Codec[Any]]
      val rnd = FuzzParams.random(s"mutate/$configName/${t.file}")
      val mutants = Mutations.all(bytes, rnd, FuzzParams.iterations, FuzzParams.prefixLimit)
      val (findings, cases) = harness.run(s"$configName/${t.file}", codec, mutants)
      info(s"$cases cases")
      withClue(s"${FuzzParams.describe}\n${findings.mkString("\n")}\n") {
        findings shouldBe empty
      }
    }
