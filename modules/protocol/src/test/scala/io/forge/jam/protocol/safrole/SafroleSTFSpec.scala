package io.forge.jam.protocol.safrole

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import io.forge.jam.core.ChainConfig
import io.forge.jam.core.JamBytes
import io.forge.jam.core.primitives.{Hash, BandersnatchPublicKey, Ed25519PublicKey, BlsPublicKey}
import io.forge.jam.core.types.epoch.ValidatorKey
import io.forge.jam.core.types.tickets.{TicketMark, TicketEnvelope}
import io.forge.jam.crypto.BandersnatchVrf
import io.forge.jam.protocol.safrole.SafroleTypes.*
import spire.math.UByte

/**
 * Safrole STF behaviour not exercised by the stf/safrole vectors (which SafroleTest
 * runs in full): slot strictly below tau, offender nullification on the epoch
 * transition, and a losing ticket against a saturated accumulator.
 */
class SafroleSTFSpec extends AnyFunSuite with Matchers:

  private def hexToBytes(hex: String): Array[Byte] =
    val cleanHex = hex.stripPrefix("0x")
    cleanHex.grouped(2).map(Integer.parseInt(_, 16).toByte).toArray

  private val tinyBanderKeys: List[BandersnatchPublicKey] = List(
    "0x4fc1cc2146c5463a023a66d1fc72829025ef654f1e1dd5c917c40346c2b3aa06",
    "0x4d5c855aebc996a88e818acd27d995f8e04c5dc49652c349f3f3204b39f1984a",
    "0x60a294af38653b7f0073767a0b9d10d8bf0efa6804782a9ecd17a9f5fd323b5b",
    "0x1e50be41fa601015847ae50ef0946ba5217027653d0ffd7a879c45ca21bab357",
    "0xb9b83ef77c1fda8f4b2909e531e6842bf26d4e6f69ed1405fc8d12d1350e6265",
    "0x7ef0acbb01d1ad5da7a1b576aef6ea9a91b979612ff339970c69fe0004d68e05"
  ).map(h => BandersnatchPublicKey(hexToBytes(h)))

  // Ring commitment (gamma_z) over the six keys above, in order.
  private val tinyFullRingRootHex =
    "b07448cf678ab70693c2d98a5859067d0f8cac5cb55095e40443cba0bebf090a13fae3bce396b32b484bde8efa788381853598d7531938d998ced21a4d8b406226261cfe5f0e666265c5935149301b618060b078a08249bca249abd14f94fe5492e630ae2b14e758ab0960e372172203f4c9a41777dadd529971d7ab9d23ab29fe0e9c85ec450505dde7f5ac038274cf"

  // A real ring-VRF ticket (attempt 2) and its verification inputs.
  private val ticketEntropyHex = "bb30a42c1e62f0afda5f0a4e8a562f7a13a24cea00ee81917b86b89e801314aa"
  private val ticketSignatureHex =
    "32cf17fc1a644ec4beddef894bb3eaa0de48aaeae7a46f6640c068e8afa65ba4fd4838c3604255e69af4667aa693b89798541a876ddae9d663c23694dafaca6546839ec1262170ffe7a8ec36bddf2c95acc9b06e37df5f7c1b1c0f7b2a3e053fb3c51977b040f8a7b43a9efa3b34338964ac96da94857b55a36ec3a94b73c58cf57404acf36e5ff9aa5807f3e301daf55f8bde2552a0f2c9f48f1d270f513412b48d5e7cef8c930e91c8c612f292560df3f4717622883cf58d40a1ffcda116198e9697c9c98759836886b306ecef13c13db8c1780766d3033019e38a0cc1f6ed48b80034dfc16051afabeb532dc9ad538d6db123d2815dbfa6cbe74866ed9855eecbbab8e2011f84f71a2e360caeac3bcd64c4b46b11ca167e238cf5f0ccfe7fa4672999c5e600dab3ce872923c156ed02ca479ce7e23fbe3aecfbeb064124b33efde1047ea4a3bb26dccad623a576a3811c151635d9d0cc5fa6c6718c70bad9c366b8590e0ee0ac16d2033b2512cf44ebfbf62bf140a4906b1e0d79b8481a168d4777d92820d978e956d0019a75d0afa19a27d08f105e6447e3abca3697273199c42970096952350793e5d700b46e35a28d9ce1b433795d7a20ac8d1258ea68e75eda361f79454040cca38351faa74ae722aff185ab1aabab93f23cd1a7cb1305aa0da4ecbc5d0b6e4e258a6e2162e1019e8268c64d0627d511c4910c427f3439caa1a05d235057cc94110e40f66d2c5b45a944395c5a5ec27789bb2d391502bca3fa7583610fb484eba21071b0bf8dff18c3d389576b647bb5b9bb49b5a4088db0e948737d74a5173d736ea8ed43609b968cc897dca45ed854e93fc182c12aa70ae8980653eea7c0cdfc97d576058b038726efe24f0e733e719d7fceec737673195ed0a1352723be03b44354b3df979cb4655a8f950485f836149b1d83ff5e435f32371a3d0497c2a37cf8fa497c41b6c23716fabfb98105686c90dd2e10b1f625bc197412f09de553f2ee6a4a2b46aacca69abfd73e1eb8d851d34b053d4c8b5570c2aa5bc844775f8148bb07c614e6014b73b65273227fe4647ed8a53d9b87daad403779251bb878508bdda1c343"

  /** Build a TINY validator key; `blsByte`/`edByte` let a test mark one key as an
    * offender with a non-zero BLS body so the zeroing is observable. */
  private def tinyValidator(bander: BandersnatchPublicKey, edByte: Int, blsByte: Int): ValidatorKey =
    ValidatorKey(
      bandersnatch = bander,
      ed25519 = Ed25519PublicKey(Array.fill(32)(edByte.toByte)),
      bls = BlsPublicKey(Array.fill(144)(blsByte.toByte)),
      metadata = JamBytes(Array.fill(ValidatorKey.MetadataSize)(edByte.toByte))
    )

  /** iota = six validators on the valid TINY ring; validator 0 is the offender,
    * with a non-zero (0xAB) BLS key. Returns (preStateAtEpochEnd, iota). */
  private def offenderEpochEndState(cfg: ChainConfig): (SafroleState, IndexedSeq[ValidatorKey]) =
    val iota = tinyBanderKeys.zipWithIndex.map { case (b, i) =>
      tinyValidator(b, edByte = i + 1, blsByte = if i == 0 then 0xAB else i + 1)
    }.toIndexedSeq
    val pre = SafroleState(
      tau = cfg.epochLength - 1,
      eta = List.fill(4)(Hash.zero),
      lambda = iota,
      kappa = iota,
      gammaK = iota,
      iota = iota,
      gammaA = List.empty,
      gammaS = TicketsOrKeys.Keys(List.fill(cfg.epochLength)(tinyBanderKeys.head)),
      gammaZ = JamBytes(hexToBytes(tinyFullRingRootHex)), // root over the full (un-nullified) ring
      postOffenders = List(iota.head.ed25519)
    )
    (pre, iota)

  test("a slot equal to or below tau returns BadSlot and leaves the state unchanged") {
    val cfg = ChainConfig.TINY
    val (pre, _) = offenderEpochEndState(cfg)

    for slot <- List(pre.tau, pre.tau - 1) do
      val input = SafroleInput(slot = slot, entropy = Hash.zero, extrinsic = List.empty)
      val (post, output) = SafroleTransition.stfInternal(input, pre, cfg)
      output shouldBe Left(SafroleErrorCode.BadSlot)
      post shouldBe pre
  }

  test("an offender's keys, including its full 144-byte BLS key, are nullified on the epoch transition and the ring root is regenerated") {
    assume(BandersnatchVrf.isAvailable, "Native library not available - skipping JNI test")
    val cfg = ChainConfig.TINY
    val (pre, iota) = offenderEpochEndState(cfg)

    // Pre-condition: the offender carries a non-zero, full-length BLS key.
    iota.head.bls.bytes.length shouldBe 144
    iota.head.bls.bytes.exists(_ != 0) shouldBe true

    // Crossing into the next epoch applies the Φ offender filter.
    val input = SafroleInput(slot = cfg.epochLength.toLong, entropy = Hash.zero, extrinsic = List.empty)
    val (post, output) = SafroleTransition.stfInternal(input, pre, cfg)

    output.isRight shouldBe true

    // Validator 0 (the offender) becomes the null key K_0 in the posterior γ_K.
    val nulled = post.gammaK.head
    nulled.bandersnatch.bytes.forall(_ == 0) shouldBe true
    nulled.ed25519.bytes.toSeq shouldBe (2.toByte +: Seq.fill(31)(0.toByte))
    nulled.metadata.toArray.forall(_ == 0) shouldBe true
    nulled.bls.bytes.length shouldBe 144
    nulled.bls.bytes.forall(_ == 0) shouldBe true

    // Non-offending validators are carried through unchanged.
    post.gammaK.tail.zip(iota.tail).foreach { case (p, original) =>
      p.bandersnatch.bytes shouldBe original.bandersnatch.bytes
      p.ed25519.bytes shouldBe original.ed25519.bytes
      p.bls.bytes shouldBe original.bls.bytes
    }

    post.gammaZ.length shouldBe SafroleTypes.BandersnatchRingCommitmentSize
    post.gammaZ.toArray.toSeq should not equal pre.gammaZ.toArray.toSeq
  }

  test("a losing ticket against a saturated accumulator rejects the block") {
    assume(BandersnatchVrf.isAvailable, "Native library not available - skipping JNI test")
    val cfg = ChainConfig.TINY

    val lowIds = (0 until cfg.epochLength).toList.map { i =>
      val b = new Array[Byte](32); b(31) = i.toByte
      TicketMark(JamBytes(b), UByte(0))
    }
    val validators = (0 until cfg.validatorCount).map(i => tinyValidator(tinyBanderKeys(i), i + 1, i + 1))

    val pre = SafroleState(
      tau = 0L,
      // eta(2) drives ticket verification and must match the vector's entropy.
      eta = List(Hash.zero, Hash.zero, Hash(hexToBytes(ticketEntropyHex)), Hash.zero),
      lambda = validators,
      kappa = validators,
      gammaK = validators,
      iota = validators,
      gammaA = lowIds,
      gammaS = TicketsOrKeys.Keys(List.fill(cfg.epochLength)(tinyBanderKeys.head)),
      gammaZ = JamBytes(hexToBytes(tinyFullRingRootHex)),
      postOffenders = List.empty
    )
    // slot 1 stays in epoch 0 (no rotation) and is before the ticket cutoff.
    val realTicket = TicketEnvelope(UByte(2), JamBytes(hexToBytes(ticketSignatureHex)))
    val input = SafroleInput(slot = 1L, entropy = Hash.zero, extrinsic = List(realTicket))

    val (post, output) = SafroleTransition.stfInternal(input, pre, cfg)

    output.isLeft shouldBe true
    output.left.toOption.get shouldBe SafroleErrorCode.UselessTicket
    post shouldBe pre
  }
