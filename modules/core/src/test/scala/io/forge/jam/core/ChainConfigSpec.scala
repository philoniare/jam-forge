package io.forge.jam.core

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

/** The `fuzz` spec */
class ChainConfigSpec extends AnyFunSuite with Matchers:

  private val fuzz = ChainConfig.FUZZ
  private val full = ChainConfig.FULL

  test("fuzz spec: the nine parameters that differ from full") {
    fuzz.coresCount shouldBe 17 // C
    fuzz.epochLength shouldBe 30 // E
    fuzz.contestDuration shouldBe 25 // Y
    fuzz.ticketCutoff shouldBe 25 // Y
    fuzz.rotationPeriod shouldBe 5 // R
    fuzz.maxTicketsPerExtrinsic shouldBe 4 // K
    fuzz.maxBlockGas shouldBe 800_000_000L
    fuzz.maxRefineGas shouldBe 5_875_000_000L
    fuzz.preimageExpungePeriod shouldBe 32 // D
    fuzz.maxLookupAnchorAge shouldBe 24L // L
  }

  test("full gas limits are 10 ms, 50 ms, 5 s and 3.5 s on 4.7 GHz reference hardware") {
    full.reportAccGas shouldBe 47_000_000L
    full.packageAuthGas shouldBe 235_000_000L
    full.maxRefineGas shouldBe 23_500_000_000L
    full.maxBlockGas shouldBe 16_450_000_000L
  }

  test("G_T is no smaller than G_A * C, in full and in fuzz") {
    full.maxBlockGas should be >= full.reportAccGas * full.coresCount
    fuzz.maxBlockGas should be >= fuzz.reportAccGas * fuzz.coresCount
  }

  test("tiny gas limits are unchanged") {
    val tiny = ChainConfig.TINY
    (tiny.maxBlockGas, tiny.maxRefineGas, tiny.reportAccGas, tiny.packageAuthGas) shouldBe
      (20_000_000L, 1_000_000_000L, 10_000_000L, 50_000_000L)
  }

  test("fuzz spec: G_T is G_A * C rounded up to 800M and G_R stays a quarter of full") {
    fuzz.maxBlockGas - fuzz.reportAccGas * fuzz.coresCount shouldBe 1_000_000L
    fuzz.maxRefineGas * 4 shouldBe full.maxRefineGas
  }

  test("fuzz spec: every other parameter keeps its full value") {
    val sameAsFull = fuzz.copy(
      validatorCount = full.validatorCount,
      coresCount = full.coresCount,
      epochLength = full.epochLength,
      contestDuration = full.contestDuration,
      ticketCutoff = full.ticketCutoff,
      rotationPeriod = full.rotationPeriod,
      maxTicketsPerExtrinsic = full.maxTicketsPerExtrinsic,
      maxBlockGas = full.maxBlockGas,
      maxRefineGas = full.maxRefineGas,
      preimageExpungePeriod = full.preimageExpungePeriod,
      maxLookupAnchorAge = full.maxLookupAnchorAge,
      ecPieceSize = full.ecPieceSize,
      numEcPiecesPerSegment = full.numEcPiecesPerSegment
    )
    sameAsFull shouldBe full
  }

  test("GP: fuzz genesis has V = 3C = 51 validators") {
    fuzz.validatorCount shouldBe 3 * fuzz.coresCount
    fuzz.validatorCount shouldBe 51
  }

  test("GP: fuzz validator-set sizes are {6, 9, ..., 51}") {
    val allowed = (0 to 300).filter(fuzz.isValidValidatorCount)
    allowed shouldBe (6 to 51 by 3)
  }

  test("GP: fuzz erasure-coding piece size follows V = 51") {
    // Largest d < 51/3 + 2 with W_G = 4104 divisible by 2d is 18, so pieces are 36 octets, 114 per segment.
    fuzz.ecPieceSize shouldBe 36
    fuzz.numEcPiecesPerSegment shouldBe 114
    full.ecPieceSize shouldBe ChainConfig.ecPieceSizeFor(full.validatorCount)
  }

  test("spec names round-trip and parse case-insensitively") {
    ChainConfig.fromName("fuzz") shouldBe Right(fuzz)
    ChainConfig.fromName(" FUZZ ") shouldBe Right(fuzz)
    ChainConfig.fromName("tiny") shouldBe Right(ChainConfig.TINY)
    ChainConfig.fromName("full") shouldBe Right(full)
    ChainConfig.fromName("medium").isLeft shouldBe true
    for (name, config) <- ChainConfig.byName do ChainConfig.nameOf(config) shouldBe name
    ChainConfig.nameOf(full.copy(epochLength = 7)) shouldBe "custom"
  }
