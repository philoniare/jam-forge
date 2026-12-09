package io.forge.jam.node

import io.forge.jam.core.Shuffle
import io.forge.jam.core.primitives.Hash
import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

import AuditSelection.*

class AuditSelectionSpec extends AnyFunSuite with Matchers:

  private def h(b: Int): Hash = Hash(Array.fill(32)(b.toByte))

  test("a_0 is the non-empty cores among the first ten of F(q, Y(s_0))") {
    val seed = Array.tabulate[Byte](32)(i => (i * 7 + 3).toByte)
    val q = IndexedSeq.tabulate(20)(c => Option.when(c % 3 != 0)(c))
    val order = Shuffle.jamComputeShuffle(20, Hash(seed))
    initialCores(q, seed) shouldBe order.take(10).filter(_ % 3 != 0)
    // With two cores (tiny) every available report is drawn.
    initialCores(IndexedSeq(Some(1), None), seed) shouldBe Seq(0)
  }

  test("S(r) signs $jam_audit ++ Y(H_v) ++ H(r), with no tranche byte") {
    val y = Array.fill[Byte](32)(4)
    reportInput(y, h(7)).toSeq shouldBe ("jam_audit".getBytes("UTF-8") ++ y ++ h(7).bytes.toArray).toSeq
  }

  test("N(r) = 1 + (E8^-1(Y(S(r))[0..8]) mod t), t = floor(100 (V - 30) / 225)") {
    laterTrancheCount(1023) shouldBe 441
    laterTrancheCount(300) shouldBe 120
    laterTrancheCount(31) shouldBe 1
    laterTrancheCount(6) shouldBe 1
    def out(r: Long) = Array.tabulate[Byte](8)(i => ((r >> (8 * i)) & 0xff).toByte) ++ Array.fill[Byte](24)(9)
    laterTranche(out(441), 1023) shouldBe 1
    laterTranche(out(440), 1023) shouldBe 441
    laterTranche(out(-1L), 1023) shouldBe 394
    laterTranche(out(-1L), 6) shouldBe 1
  }

  test("L(r), the last tranche required and whether it is settled") {
    def ann(m: Map[Int, Map[Int, Long]]): Int => Map[Int, Long] = n => m.getOrElse(n, Map.empty)
    val v = 1023
    lastTranche(10, ann(Map(0 -> Map(1 -> 5L, 2 -> 5L))), Set(1, 2), v) shouldBe (0, true)
    lastTranche(1, ann(Map(0 -> Map(1 -> 1L))), Set(1), v) shouldBe (0, false)
    lastTranche(10, ann(Map(0 -> Map(1 -> 5L))), Set.empty, v) shouldBe (0, false)
    lastTranche(10, ann(Map(0 -> Map(1 -> 25L))), Set.empty, v) shouldBe (3, false)
    lastTranche(10, ann(Map(0 -> Map(1 -> 25L))), Set.empty, v, ourTranche = 1) shouldBe (1, true)
    lastTranche(3, ann(Map(0 -> Map(1 -> 40L))), Set.empty, v) shouldBe (2, false)
    lastTranche(1, ann(Map.empty), Set.empty, v) shouldBe (0, false)
    lastTranche(2, ann(Map.empty), Set.empty, v) shouldBe (1, false)
    lastTranche(30, ann(Map(0 -> Map(1 -> 30L), 1 -> Map(4 -> 9L))), Set(4), v) shouldBe (1, true)
    lastTranche(30, ann(Map(0 -> Map(1 -> 30L, 2 -> 28L), 1 -> Map(4 -> 9L))), Set(4), v) shouldBe (6, false)
  }

  test("with positive judgments from more than two-thirds of the validators only tranche 0 is required, settled") {
    val noShows: Int => Map[Int, Long] = n => if n == 0 then Map(1 -> 60L, 2 -> 60L) else Map.empty
    lastTranche(60, noShows, Set(0, 3, 4, 5, 1), 6) shouldBe (0, true)
    lastTranche(60, noShows, Set(0, 3, 4, 5), 6) shouldBe (42, false)
    lastTranche(60, noShows, Set(3, 4), 6) shouldBe (42, false)
    lastTranche(0, _ => Map.empty, Set.tabulate(683)(identity), 1023) shouldBe (0, true)
    lastTranche(0, _ => Map.empty, Set.tabulate(682)(identity), 1023) shouldBe (0, false)
  }

  test("U(w): no negative judgment and A_n(w) in J_T, or more than two-thirds of the validators in J_T") {
    reportAudited(Set(1), Set.empty, 6, requiredJudgedValid = true) shouldBe true
    reportAudited(Set(1), Set(4), 6, requiredJudgedValid = true) shouldBe false
    reportAudited(Set(1, 2, 3), Set.empty, 6, requiredJudgedValid = false) shouldBe false
    reportAudited(Set(0, 1, 2, 3), Set.empty, 6, requiredJudgedValid = false) shouldBe false
    reportAudited(Set(0, 1, 2, 3, 5), Set.empty, 6, requiredJudgedValid = false) shouldBe true
    reportAudited(Set(0, 1, 2, 3, 5), Set(4), 6, requiredJudgedValid = false) shouldBe true
    reportAudited(Set(0, 1, 2, 3), Set(4), 6, requiredJudgedValid = true) shouldBe false
    reportAudited(Set.tabulate(682)(identity), Set.empty, 1023, requiredJudgedValid = false) shouldBe false
    reportAudited(Set.tabulate(683)(identity), Set(1000), 1023, requiredJudgedValid = false) shouldBe true
  }

  test("a third of the validators judging a report invalid disregards its block") {
    disregards(Set(1), 6) shouldBe false
    disregards(Set(1, 2), 6) shouldBe true
    disregards(Set.tabulate(341)(identity), 1023) shouldBe true
    disregards(Set.tabulate(340)(identity), 1023) shouldBe false
  }

  test("jam-np CE 144: [Header Hash ++ Validator Index ++ Intent ++ Bandersnatch Signature]") {
    val sig = Array.tabulate[Byte](96)(_.toByte)
    val initial = Announcement(h(5), 300, Intent.Initial, sig)
    val later = Announcement(h(6), 2, Intent.Later(258), sig)
    initial.encode.length shouldBe 32 + 2 + 1 + 96
    later.encode.length shouldBe 32 + 2 + 3 + 96
    initial.encode.slice(32, 35).toSeq shouldBe Seq[Byte](0x2c, 1, 0)
    later.encode.slice(32, 37).toSeq shouldBe Seq[Byte](2, 0, 1, 2, 1)
    val msg = encodeAnnouncements(Seq(initial, later))
    val Right(back) = decodeAnnouncements(msg): @unchecked
    back.map(a => (a.header, a.validator, a.intent)) shouldBe
      Seq((h(5), 300, Intent.Initial), (h(6), 2, Intent.Later(258)))
    back.forall(_.signature.toSeq == sig.toSeq) shouldBe true
    decodeAnnouncements(msg.dropRight(1)).isLeft shouldBe true
    decodeAnnouncements(Array.emptyByteArray).isLeft shouldBe true
    decodeAnnouncements(initial.encode.updated(34, 2.toByte)).isLeft shouldBe true
  }

  test("jam-np CE 145: [Epoch ++ Validator Index ++ Validity ++ Report Hash ++ Signature], guarantee inline") {
    val sig = Array.fill[Byte](64)(7)
    val positiveJ = Judgment.positive(epoch = 0x01020304L, validator = 5, h(1), sig)
    val pos = positiveJ.encode
    pos.length shouldBe 103
    pos.take(7).toSeq shouldBe Seq[Byte](4, 3, 2, 1, 5, 0, 1)
    val g = Guarantee(slot = 9, Seq(1 -> Array.fill[Byte](64)(1), 3 -> Array.fill[Byte](64)(3)))
    val negativeJ = Judgment(2, 4, Some(g), h(2), sig)
    val neg = negativeJ.encode
    neg.length shouldBe 4 + 2 + 1 + (4 + 1 + 2 * 66) + 32 + 64
    neg(6) shouldBe 0
    neg.slice(7, 12).toSeq shouldBe Seq[Byte](9, 0, 0, 0, 2)
    neg.slice(12 + 2 * 66, 12 + 2 * 66 + 32).toSeq shouldBe h(2).bytes.toArray.toSeq
    val Right(back) = decodeJudgments(pos ++ neg): @unchecked
    back.map(j => (j.epoch, j.validator, j.valid, j.reportHash)) shouldBe
      Seq((0x01020304L, 5, true, h(1)), (2L, 4, false, h(2)))
    back(1).guarantee.map(_.signatures.map(_._1)) shouldBe Some(Seq(1, 3))
    decodeJudgments(pos.dropRight(1)).isLeft shouldBe true
    val one = Judgment(2, 4, Some(g.copy(signatures = g.signatures.take(1))), h(2), sig).encode
    decodeJudgments(one).isLeft shouldBe true
  }

  test("historical lookup availability I(l, t)") {
    import StateHistoricalLookup.availableAt
    availableAt(Nil, 5) shouldBe false
    availableAt(List(5L), 4) shouldBe false
    availableAt(List(5L), 5) shouldBe true
    availableAt(List(5L, 9L), 8) shouldBe true
    availableAt(List(5L, 9L), 9) shouldBe false
    availableAt(List(5L, 9L, 12L), 10) shouldBe false
    availableAt(List(5L, 9L, 12L), 12) shouldBe true
    availableAt(List(5L, 9L, 12L), 6) shouldBe true
  }

  test("legacy CE 144: head and evidence round-trip; malformed ones are refused") {
    val header = Hash(Array.fill[Byte](32)(7))
    val items = Seq(1 -> Hash(Array.fill[Byte](32)(1)), 3 -> Hash(Array.fill[Byte](32)(3)))
    val head = Legacy.Head(header, 2, items, Array.fill[Byte](64)(9))
    val bytes = head.encode
    bytes.length shouldBe 32 + 1 + 1 + 2 * 34 + 64
    val Right(back) = Legacy.decodeHead(bytes): @unchecked
    (back.header, back.tranche, back.items, back.signature.toSeq) shouldBe (header, 2, items, head.signature.toSeq)
    back.signed.toSeq shouldBe ("jam_announce".getBytes.toSeq ++ Seq[Byte](2, 1, 0) ++ items(0)._2.bytes.toSeq ++
      Seq[Byte](3, 0) ++ items(1)._2.bytes.toSeq ++ header.bytes.toSeq)
    Legacy.decodeHead(bytes.dropRight(1)).isLeft shouldBe true
    Legacy.decodeHead(bytes :+ 0.toByte).isLeft shouldBe true
    Legacy.decodeHead(Legacy.Head(header, 0, Nil, head.signature).encode).isLeft shouldBe true

    val sigs = Seq(Array.fill[Byte](96)(1), Array.fill[Byte](96)(2))
    val evidence = Legacy.encodeLaterEvidence(sigs)
    evidence.length shouldBe 2 * 97
    Legacy.decodeLaterEvidence(evidence, 2).map(_.map(_.toSeq)) shouldBe Right(sigs.map(_.toSeq))
    Legacy.decodeLaterEvidence(evidence, 1).isLeft shouldBe true
    Legacy.decodeLaterEvidence(evidence, 3).isLeft shouldBe true
    val noShow = Array[Byte](5, 0, 1, 1, 0) ++ items(0)._2.bytes.toArray ++ new Array[Byte](64)
    val withNoShow = sigs(0) ++ Array[Byte](1) ++ noShow
    Legacy.decodeLaterEvidence(withNoShow, 1).map(_.map(_.toSeq)) shouldBe Right(Seq(sigs(0).toSeq))
    Legacy.decodeLaterEvidence(withNoShow.dropRight(1), 1).isLeft shouldBe true
  }

  test("legacy CE 145: a positive judgment is one message, as in the current format; a negative one has its guarantee after") {
    val hash = Hash(Array.fill[Byte](32)(4))
    val sig = Array.fill[Byte](64)(8)
    val guarantee = Guarantee(9L, Seq(1 -> Array.fill[Byte](64)(1), 2 -> Array.fill[Byte](64)(2)))
    val positive = Judgment.positive(3L, 5, hash, sig)
    Legacy.encodeJudgment(positive).map(_.toSeq) shouldBe List(encodeJudgments(Seq(positive)).toSeq)
    val negative = Judgment(3L, 5, Some(guarantee), hash, sig)
    val List(first, second) = Legacy.encodeJudgment(negative): @unchecked
    first.length shouldBe 4 + 2 + 1 + 32 + 64
    first(6) shouldBe 0
    second.toSeq shouldBe guarantee.encode.toSeq
    val Right(h) = Legacy.decodeJudgmentHead(first): @unchecked
    (h.epoch, h.validator, h.valid, h.reportHash, h.signature.toSeq) shouldBe (3L, 5, false, hash, sig.toSeq)
    h.complete(Guarantee.decode(second)).encode.toSeq shouldBe negative.encode.toSeq
    Legacy.decodeJudgmentHead(first.updated(6, 2.toByte)).isLeft shouldBe true
    Legacy.decodeJudgmentHead(first :+ 0.toByte).isLeft shouldBe true
  }

