package io.forge.jam.core.fuzz

import io.forge.jam.core.{ChainConfig, JamBytes}
import io.forge.jam.core.codec.{Codec, CodecDecodingException, FullJamStateCodecs, JamCodecs, codecs}
import io.forge.jam.core.codec.Codec.*
import io.forge.jam.core.primitives.Hash
import io.forge.jam.core.types.block.{Block, Extrinsic}
import io.forge.jam.core.types.context.Context
import io.forge.jam.core.types.extrinsic.{AssuranceExtrinsic, Dispute, GuaranteeExtrinsic, Preimage, Verdict}
import io.forge.jam.core.types.header.Header
import io.forge.jam.core.types.service.ServiceInfo
import io.forge.jam.core.types.tickets.{TicketEnvelope, TicketMark}
import io.forge.jam.core.types.epoch.{EpochMark, ValidatorKey}
import io.forge.jam.core.types.work.{ExecutionResult, PackageSpec}
import io.forge.jam.core.types.workitem.WorkItem
import io.forge.jam.core.types.workpackage.{AvailabilityAssignment, WorkPackage, WorkReport}
import io.forge.jam.core.types.workresult.{RefineLoad, WorkResult}
import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

class CodecRoundTripSpec extends AnyFunSuite with Matchers:

  private val harness = new DecodeHarness()
  private val samples = math.max(50, FuzzParams.iterations)

  info(s"codec round-trip ${FuzzParams.describe}")

  private def roundTrip[A](name: String, codec: Codec[A], fuzzSeeds: Int = 3)(gen: Generators => A): Unit =
    test(s"$name: decode(encode(x)) == x, consuming exactly the encoding; mutations fail cleanly") {
      val g = new Generators(FuzzParams.random(s"roundtrip/$name"))
      val seeds = Vector.newBuilder[Array[Byte]]
      for i <- 0 until samples do
        val x = gen(g)
        val bytes = codec.encode(x)
        withClue(s"$name sample $i (${FuzzParams.describe}) bytes=${Hex.short(bytes)}: ") {
          codec.decodeAt(bytes, 0) shouldBe Right((x, bytes.length))
          codec.decodeExact(bytes) shouldBe Right(x)
          codec.decodeAt(bytes ++ Array[Byte](0x5a, 0x00), 0) shouldBe Right((x, bytes.length))
        }
        if i < fuzzSeeds then seeds += bytes
      val rnd = FuzzParams.random(s"roundtrip-mutate/$name")
      val all = seeds.result()
      val mutants = all.iterator.flatMap(b => Mutations.all(b, rnd, math.max(20, FuzzParams.iterations / 3), 1024))
      val (findings, _) = harness.run(name, codec, mutants)
      withClue(s"${FuzzParams.describe}\n${findings.mkString("\n")}\n")(findings shouldBe empty)
    }

  private def compactInClass(v: Long, l: Int): Array[Byte] =
    if l == 8 then 0xff.toByte +: Array.tabulate(8)(i => (v >>> (8 * i)).toByte)
    else
      val prefix = (256 - (1 << (8 - l))) + (v >>> (8 * l)).toInt
      prefix.toByte +: Array.tabulate(l)(i => (v >>> (8 * i)).toByte)

  private def minimalClass(v: Long): Int =
    if java.lang.Long.compareUnsigned(v, 1L << 56) >= 0 then 8
    else (0 to 7).find(l => v >>> (7 * (l + 1)) == 0).get

  private val compactBoundaries: Seq[Long] =
    (0 to 8).flatMap { l =>
      val lo = if l == 0 then 0L else 1L << (7 * l)
      Seq(lo - 1, lo, lo + 1).filter(_ >= 0)
    } ++ Seq((1L << 56) - 1, 1L << 56, (1L << 56) + 1, Long.MaxValue, Long.MinValue, -2L, -1L)

  test("compact: every class boundary round-trips at its minimal length") {
    for v <- compactBoundaries.distinct do
      val enc = codecs.compactLong.encode(v)
      withClue(s"v=${java.lang.Long.toUnsignedString(v)} enc=${Hex(enc)}: ") {
        enc.length shouldBe 1 + minimalClass(v)
        enc shouldBe compactInClass(v, minimalClass(v))
        codecs.compactLong.decodeAt(enc, 0) shouldBe Right((v, enc.length))
      }
  }

  test("compact: 2^64-1 is 0xff followed by eight 0xff bytes") {
    val enc = codecs.compactLong.encode(-1L)
    enc shouldBe Array.fill(9)(0xff.toByte)
    codecs.compactLong.decodeExact(enc) shouldBe Right(-1L)
  }

  test("compact: random naturals in every class round-trip") {
    val g = new Generators(FuzzParams.random("compact/random"))
    for _ <- 0 until samples * 20 do
      val v = g.compactNatural()
      val enc = codecs.compactLong.encode(v)
      codecs.compactLong.decodeAt(enc, 0) shouldBe Right((v, enc.length))
  }

  test("compact: every non-minimal encoding in a wider class is rejected") {
    val g = new Generators(FuzzParams.random("compact/noncanonical"))
    val values = compactBoundaries ++ Seq.fill(samples)(g.compactNatural())
    for
      v <- values.distinct
      l <- (minimalClass(v) + 1) to 8
    do
      val wide = compactInClass(v, l)
      withClue(s"v=${java.lang.Long.toUnsignedString(v)} class=$l enc=${Hex(wide)}: ") {
        codecs.compactLong.decode(wide).isLeft shouldBe true
        intercept[CodecDecodingException](codecs.compactLong.decodeUnsafe(wide))
      }
  }

  test("compact: every proper prefix of an encoding is rejected") {
    for
      v <- compactBoundaries.distinct
      enc = codecs.compactLong.encode(v)
      cut <- 0 until enc.length
    do codecs.compactLong.decode(enc.take(cut)).isLeft shouldBe true
  }

  test("compact: all 2-byte inputs either decode canonically or fail cleanly") {
    val all = Iterator.tabulate(65536)(i => Mutant(s"2byte=$i", Array((i >>> 8).toByte, i.toByte)))
    val (findings, n) = harness.run("compact/2byte", codecs.compactLong, all, 5)
    n shouldBe 65536
    findings shouldBe empty
  }

  test("compactInt: counts above Int.MaxValue are rejected, not wrapped") {
    for v <- Seq(1L << 31, 1L << 32, (1L << 56) - 1, Long.MaxValue, -1L) do
      codecs.compactInt.decode(codecs.compactLong.encode(v)).isLeft shouldBe true
    codecs.compactInt.decodeExact(codecs.compactLong.encode(Int.MaxValue.toLong)) shouldBe Right(Int.MaxValue)
  }

  test("length prefixes claiming more items than the input holds fail without allocating for them") {
    val claims = Mutations.oversizedCompacts
    val targets: Seq[(String, Codec[?])] = Seq(
      "compactBytes" -> codecs.compactBytes,
      "compactUtf8" -> codecs.compactUtf8,
      "list[u8]" -> codecs.compactPrefixedList(codecs.uint8),
      "list[hash]" -> codecs.compactPrefixedList(JamCodecs.hashCodec),
      "vector[validatorKey]" -> codecs.compactPrefixedVector(Codec[ValidatorKey]),
      "list[list[u8]]" -> codecs.compactPrefixedList(codecs.compactPrefixedList(codecs.uint8)),
      "variableSize" -> codecs.variableSize(codecs.compactInt, codecs.remainingBytes),
      "workReport" -> Codec[WorkReport]
    )
    for (name, c) <- targets do
      val mutants = claims.iterator.flatMap { len =>
        Iterator(Mutant(s"claim=${Hex(len)}", len), Mutant(s"claim=${Hex(len)}+1", len :+ 1.toByte),
          Mutant(s"claim=${Hex(len)}+64", len ++ Array.fill(64)(0.toByte)))
      }
      val (findings, _) = harness.run(name, c.asInstanceOf[Codec[Any]], mutants)
      withClue(findings.mkString("\n"))(findings shouldBe empty)
  }

  test("fixed-width integers encode little-endian at their exact width and round-trip") {
    val g = new Generators(FuzzParams.random("fixed"))
    def le(v: Long, n: Int): Array[Byte] = Array.tabulate(n)(i => (v >>> (8 * i)).toByte)
    for _ <- 0 until samples do
      val b = g.rnd.nextInt(256)
      val s = g.u16()
      val t = g.rnd.nextInt(1 << 24)
      val u = g.u32()
      val w = g.u64()
      codecs.uint8.encode(b) shouldBe le(b, 1)
      codecs.uint16L.encode(s) shouldBe le(s, 2)
      codecs.uint24L.encode(t) shouldBe le(t, 3)
      codecs.uint32L.encode(u) shouldBe le(u, 4)
      codecs.int64L.encode(w) shouldBe le(w, 8)
      codecs.uint8.decodeExact(le(b, 1)) shouldBe Right(b)
      codecs.uint16L.decodeExact(le(s, 2)) shouldBe Right(s)
      codecs.uint24L.decodeExact(le(t, 3)) shouldBe Right(t)
      codecs.uint32L.decodeExact(le(u, 4)) shouldBe Right(u)
      codecs.int64L.decodeExact(le(w, 8)) shouldBe Right(w)
      for (c, n) <- Seq(codecs.uint16L -> 2, codecs.uint24L -> 3, codecs.uint32L -> 4, codecs.int64L -> 8); cut <- 0 until n do
        c.decode(le(w, n).take(cut)).isLeft shouldBe true
  }

  test("bool and option discriminators accept only 0 and 1") {
    val opt = codecs.option(codecs.uint32L)
    for b <- 2 to 255 do
      codecs.bool.decode(Array(b.toByte)).isLeft shouldBe true
      opt.decode(Array[Byte](b.toByte, 0, 0, 0, 0)).isLeft shouldBe true
      codecs.result(codecs.uint8, codecs.uint8).decode(Array[Byte](b.toByte, 0)).isLeft shouldBe true
  }

  test("compactUtf8 rejects malformed UTF-8") {
    for bad <- Seq(Array(0xc3, 0x28), Array(0xff), Array(0xe2, 0x82), Array(0xed, 0xa0, 0x80), Array(0xc0, 0x80)) do
      val enc = codecs.compactLong.encode(bad.length.toLong) ++ bad.map(_.toByte)
      codecs.compactUtf8.decode(enc).isLeft shouldBe true
  }

  roundTrip("compactLong", codecs.compactLong)(_.compactNatural())
  roundTrip("compactBytes", codecs.compactBytes)(g => g.jamBytes(g.length(20000)))
  roundTrip("compactUtf8", codecs.compactUtf8) { g =>
    val alphabet = "aZ09 _-é中😀"
    val cps = alphabet.codePoints().toArray
    val sb = new java.lang.StringBuilder
    for _ <- 0 until g.length(40) do sb.appendCodePoint(cps(g.rnd.nextInt(cps.length)))
    sb.toString
  }
  roundTrip("option[u32]", codecs.option(codecs.uint32L))(g => Option.when(g.rnd.nextBoolean())(g.u32()))
  roundTrip("option[compactBytes]", codecs.option(codecs.compactBytes))(g =>
    Option.when(g.rnd.nextBoolean())(g.jamBytes(g.length(40)))
  )
  roundTrip("list[u16]", codecs.compactPrefixedList(codecs.uint16L))(g => List.fill(g.length(200))(g.u16()))
  roundTrip("vector[compact]", codecs.compactPrefixedVector(codecs.compactLong))(g =>
    Vector.fill(g.smallCount(20))(g.compactNatural())
  )
  roundTrip("fixedSizeList[hash,6]", codecs.fixedSizeList(JamCodecs.hashCodec, 6))(g => List.fill(6)(g.hash()))
  roundTrip("listOfN[u8 count]", codecs.listOfN(codecs.uint8, codecs.compactBytes))(g =>
    List.fill(g.smallCount(10))(g.jamBytes(g.length(10)))
  )
  roundTrip("set[hash]", codecs.compactPrefixedStrictlyAscending(JamCodecs.hashCodec, identity[Hash]))(g =>
    g.sortedDistinctHashes(g.smallCount(8))
  )
  roundTrip("result[u32,compactBytes]", codecs.result(codecs.uint32L, codecs.compactBytes))(g =>
    if g.rnd.nextBoolean() then Right(g.u32()) else Left(g.jamBytes(g.length(20)))
  )
  roundTrip("variableSize[list[u16]]", codecs.variableSize(codecs.compactInt, codecs.compactPrefixedList(codecs.uint16L)))(
    g => List.fill(g.smallCount(10))(g.u16())
  )
  roundTrip("tuple[u8,hash,compactBytes]", codecs.uint8 :: JamCodecs.hashCodec :: codecs.compactBytes)(g =>
    (g.rnd.nextInt(256), g.hash(), g.jamBytes(g.length(30)))
  )

  for (cfgName, cfg) <- Seq("tiny" -> ChainConfig.TINY, "full" -> ChainConfig.FULL) do
    roundTrip(s"$cfgName/header", Header.headerCodec(cfg.epochLength))(_.header(cfg.epochLength))
    roundTrip(s"$cfgName/assurance", AssuranceExtrinsic.codec(cfg.coresCount))(_.assurance(cfg.coresCount))
    roundTrip(s"$cfgName/extrinsic", Extrinsic.extrinsicCodec(cfg.coresCount), fuzzSeeds = 2)(_.extrinsic(cfg.coresCount))
    roundTrip(s"$cfgName/block", Block.blockCodec(cfg), fuzzSeeds = 2)(_.block(cfg.epochLength, cfg.coresCount))

  roundTrip("ticketEnvelope", Codec[TicketEnvelope], fuzzSeeds = 1)(_.ticketEnvelope())
  roundTrip("ticketMark", Codec[TicketMark])(_.ticketMark())
  roundTrip("preimage", Codec[Preimage])(_.preimage())
  roundTrip("verdict", Verdict.codec)(_.verdict())
  roundTrip("dispute", Dispute.codec)(_.dispute())
  roundTrip("epochMark", EpochMark.epochMarkCodec)(_.epochMark())
  roundTrip("context", Codec[Context])(_.context())
  roundTrip("executionResult", Codec[ExecutionResult])(_.executionResult())
  roundTrip("refineLoad", Codec[RefineLoad])(_.refineLoad())
  roundTrip("workResult", Codec[WorkResult])(_.workResult())
  roundTrip("packageSpec", Codec[PackageSpec])(_.packageSpec())
  roundTrip("workReport", Codec[WorkReport])(_.workReport())
  roundTrip("guarantee", Codec[GuaranteeExtrinsic])(_.guarantee())
  roundTrip("workItem", Codec[WorkItem])(_.workItem())
  roundTrip("workPackage", Codec[WorkPackage])(_.workPackage())

  roundTrip("serviceInfo", FullJamStateCodecs.serviceInfoCodec)(_.serviceInfo())
  roundTrip("validatorKey", Codec[ValidatorKey], fuzzSeeds = 1)(_.validatorKey())
  roundTrip("availabilityAssignment", Codec[AvailabilityAssignment])(_.availabilityAssignment())
  roundTrip("entropyPool", FullJamStateCodecs.entropyPoolCodec)(g => List.fill(4)(g.hash()))
  roundTrip("validatorList", FullJamStateCodecs.validatorListCodec, fuzzSeeds = 1)(g =>
    Vector.fill(g.smallCount(6))(g.validatorKey())
  )
  roundTrip("lastAccumulationOutputs", FullJamStateCodecs.lastAccumulationOutputsCodec)(g =>
    List.fill(g.smallCount(5))((g.u32(), g.jamBytes(32))).sortBy(_._1)
  )
  for (cfgName, cfg) <- Seq("tiny" -> ChainConfig.TINY, "full" -> ChainConfig.FULL) do
    roundTrip(s"$cfgName/authPools", FullJamStateCodecs.authPoolsCodec(cfg.coresCount), fuzzSeeds = 1)(g =>
      List.fill(cfg.coresCount)(List.fill(g.smallCount(8))(g.hash()))
    )
    roundTrip(s"$cfgName/accumulationHistory", FullJamStateCodecs.accumulationHistoryCodec(cfg.epochLength), fuzzSeeds = 1)(
      g => List.fill(cfg.epochLength)(List.fill(g.smallCount(2))(g.jamBytes(32)))
    )
    roundTrip(s"$cfgName/safroleGamma", FullJamStateCodecs.safroleGammaStateCodec(cfg.epochLength), fuzzSeeds = 1)(g =>
      (
        Vector.fill(g.smallCount(6))(g.validatorKey()),
        g.jamBytes(FullJamStateCodecs.BandersnatchRingCommitmentSize),
        g.ticketsOrKeys(cfg.epochLength),
        List.fill(g.smallCount(4))(g.ticketMark())
      )
    )
    roundTrip(s"$cfgName/reports", FullJamStateCodecs.reportsCodec[AvailabilityAssignment](cfg.coresCount), fuzzSeeds = 1)(
      g => List.fill(cfg.coresCount)(Option.when(g.rnd.nextInt(4) == 0)(g.availabilityAssignment()))
    )
  roundTrip("tiny/authQueues", FullJamStateCodecs.authQueuesCodec(ChainConfig.TINY.coresCount, 80), fuzzSeeds = 1)(g =>
    List.fill(ChainConfig.TINY.coresCount)(List.fill(80)(g.hash()))
  )
