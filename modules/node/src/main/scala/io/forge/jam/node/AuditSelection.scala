package io.forge.jam.node

import io.forge.jam.core.Shuffle
import io.forge.jam.core.codec.JamCodecs
import io.forge.jam.core.primitives.Hash

enum AuditWireFormat:
  case Legacy

  case Current

object AuditWireFormat:
  def parse(name: String): Option[AuditWireFormat] = name match
    case "legacy"  => Some(Legacy)
    case "current" => Some(Current)
    case _         => None

  val Names: List[String] = List("legacy", "current")

/** The deterministic parts of auditing. */
object AuditSelection:

  val NoShowSeconds: Long = 20

  val MinTrancheAgeSeconds: Long = 2

  val GiveUpSeconds: Long = 80

  /** Cores drawn by the tranche-0 VRF. */
  val InitialCores: Int = 10

  val AuditContext: Array[Byte] = "jam_audit".getBytes("UTF-8")

  def ageSeconds(nowMillis: Long, sinceMillis: Long): Long = Math.floorDiv(nowMillis - sinceMillis, 1000L)

  /** VRF input of s_0, eq:initialaudit: `$jam_audit ++ Y(H_v)`. */
  def initialInput(headerVrfOutput: Array[Byte]): Array[Byte] = AuditContext ++ headerVrfOutput

  def reportInput(headerVrfOutput: Array[Byte], reportHash: Hash): Array[Byte] =
    AuditContext ++ headerVrfOutput ++ reportHash.bytes.toArray

  /** a_0: the cores among the first ten of F(q, Y(s_0)) whose entry is not ∅. */
  def initialCores(q: IndexedSeq[Option[?]], seedOutput: Array[Byte]): Seq[Int] =
    Shuffle.jamComputeShuffle(q.size, Hash(seedOutput)).take(InitialCores).filter(c => q(c).isDefined)

  def laterTrancheCount(validatorCount: Int): Int =
    math.max(Math.floorDiv(100 * (validatorCount - 30), 225), 1)

  def laterTranche(seedOutput: Array[Byte], validatorCount: Int): Int =
    val r = (0 until 8).foldLeft(0L)((acc, i) => acc | ((seedOutput(i) & 0xffL) << (8 * i)))
    1 + java.lang.Long.remainderUnsigned(r, laterTrancheCount(validatorCount).toLong).toInt

  def lastTranche(
      a0: Long,
      announced: Int => scala.collection.Map[Int, Long],
      positive: scala.collection.Set[Int],
      validatorCount: Int,
      ourTranche: Int = Int.MaxValue
  ): (Int, Boolean) =
    if moreThanTwoThirds(positive, validatorCount) then (0, true)
    else
      var n = 0
      var a = a0
      var e = Vector.empty[Long]
      var result: Option[(Int, Boolean)] = None
      while result.isEmpty do
        val an = announced(n)
        val next =
          if n == ourTranche then Vector.empty
          else
            val added =
              if an.isEmpty then Vector(a - MinTrancheAgeSeconds)
              else an.iterator.collect { case (v, g) if !positive.contains(v) => math.min(g - NoShowSeconds, a) }.toVector
            (e ++ added).sorted(using Ordering[Long].reverse)
        if next.isEmpty then result = Some((n, a >= MinTrancheAgeSeconds))
        else if next.head < 0 then result = Some((n, false))
        else
          n += 1
          a = next.head
          e = next.tail
      result.get

  def reportAudited(
      positive: scala.collection.Set[Int],
      negative: scala.collection.Set[Int],
      validatorCount: Int,
      requiredJudgedValid: => Boolean
  ): Boolean =
    moreThanTwoThirds(positive, validatorCount) || (negative.isEmpty && requiredJudgedValid)

  private def moreThanTwoThirds(judges: scala.collection.Set[Int], validatorCount: Int): Boolean =
    3 * judges.size > 2 * validatorCount

  /** A block whose accumulated report at least a third of validators judge invalid is disregarded. */
  def disregards(negative: scala.collection.Set[Int], validatorCount: Int): Boolean = 3 * negative.size >= validatorCount

  // ---------------------------------------------------------------------------
  // ---------------------------------------------------------------------------

  enum Intent:
    case Initial
    case Later(core: Int)

  final case class Announcement(
      header: Hash,
      validator: Int,
      intent: Intent,
      signature: Array[Byte],
      legacyTranche: Int = -1,
      legacyReport: Option[Hash] = None
  ):
    def encode: Array[Byte] =
      val intentBytes = intent match
        case Intent.Initial     => Array[Byte](0)
        case Intent.Later(core) => Array[Byte](1) ++ u16(core)
      header.bytes.toArray ++ u16(validator) ++ intentBytes ++ signature

  def encodeAnnouncements(as: Seq[Announcement]): Array[Byte] = as.flatMap(_.encode).toArray

  def decodeAnnouncements(bytes: Array[Byte]): Either[String, Seq[Announcement]] =
    try
      val r = new Reader(bytes)
      val out = Seq.newBuilder[Announcement]
      while !r.done do
        val header = Hash(r.take(32))
        val validator = r.u16
        val intent = r.take(1)(0) match
          case 0 => Intent.Initial
          case 1 => Intent.Later(r.u16)
          case d => throw new IllegalArgumentException(s"bad intent $d")
        out += Announcement(header, validator, intent, r.take(BandersnatchSignatureSize))
      val as = out.result()
      if as.isEmpty then Left("empty announcement message") else Right(as)
    catch case e: Exception => Left(s"bad announcement: ${e.getMessage}")


  final case class Guarantee(slot: Long, signatures: Seq[(Int, Array[Byte])]):
    def encode: Array[Byte] =
      u32(slot) ++ JamCodecs.encodeCompactInteger(signatures.size.toLong) ++
        signatures.flatMap((v, sig) => u16(v) ++ sig)

  final case class Judgment(
      epoch: Long,
      validator: Int,
      guarantee: Option[Guarantee],
      reportHash: Hash,
      signature: Array[Byte]
  ):
    def valid: Boolean = guarantee.isEmpty
    def encode: Array[Byte] =
      val validity = guarantee.fold(Array[Byte](1))(g => Array[Byte](0) ++ g.encode)
      u32(epoch) ++ u16(validator) ++ validity ++ reportHash.bytes.toArray ++ signature

  object Judgment:
    def positive(epoch: Long, validator: Int, reportHash: Hash, signature: Array[Byte]): Judgment =
      Judgment(epoch, validator, None, reportHash, signature)

  object Guarantee:
    def decode(bytes: Array[Byte]): Option[Guarantee] =
      try
        val r = new Reader(bytes)
        val g = r.guarantee
        Option.when(r.done)(g)
      catch case _: Exception => None

  def encodeJudgments(js: Seq[Judgment]): Array[Byte] = js.flatMap(_.encode).toArray

  def decodeJudgments(bytes: Array[Byte]): Either[String, Seq[Judgment]] =
    try
      val r = new Reader(bytes)
      val out = Seq.newBuilder[Judgment]
      while !r.done do
        val epoch = r.u32
        val validator = r.u16
        val guarantee = r.take(1)(0) match
          case 1 => None
          case 0 => Some(r.guarantee)
          case d => throw new IllegalArgumentException(s"bad validity $d")
        out += Judgment(epoch, validator, guarantee, Hash(r.take(32)), r.take(64))
      val js = out.result()
      if js.isEmpty then Left("empty judgment message") else Right(js)
    catch case e: Exception => Left(s"bad judgment: ${e.getMessage}")

  val BandersnatchSignatureSize: Int = 96

  object Legacy:
    val AnnounceContext: Array[Byte] = "jam_announce".getBytes("UTF-8")

    val MaxTranche: Int = 255

    val MaxNoShows: Int = 1023

    final case class Head(header: Hash, tranche: Int, items: Seq[(Int, Hash)], signature: Array[Byte]):
      def encode: Array[Byte] =
        header.bytes.toArray ++ Array(tranche.toByte) ++ JamCodecs.encodeCompactInteger(items.size.toLong) ++
          items.flatMap((core, h) => u16(core) ++ h.bytes.toArray) ++ signature

      def signed: Array[Byte] = announcementMessage(tranche, items, header)

    def announcementMessage(tranche: Int, items: Seq[(Int, Hash)], header: Hash): Array[Byte] =
      (AnnounceContext :+ tranche.toByte) ++ items.flatMap((core, h) => u16(core) ++ h.bytes.toArray) ++ header.bytes.toArray

    def laterInput(headerVrfOutput: Array[Byte], reportHash: Hash, tranche: Int): Array[Byte] =
      AuditContext ++ headerVrfOutput ++ reportHash.bytes.toArray :+ tranche.toByte

    def decodeHead(bytes: Array[Byte]): Either[String, Head] =
      try
        val r = new Reader(bytes)
        val header = Hash(r.take(32))
        val tranche = r.take(1)(0) & 0xff
        val items = r.items
        val head = Head(header, tranche, items, r.take(64))
        if !r.done then Left("trailing bytes")
        else if items.isEmpty then Left("announces no report")
        else Right(head)
      catch case e: Exception => Left(s"bad announcement: ${e.getMessage}")

    def encodeLaterEvidence(signatures: Seq[Array[Byte]]): Array[Byte] =
      signatures.flatMap(_ ++ JamCodecs.encodeCompactInteger(0L)).toArray

    def decodeLaterEvidence(bytes: Array[Byte], reports: Int): Either[String, Seq[Array[Byte]]] =
      try
        val r = new Reader(bytes)
        val out = (0 until reports).map { _ =>
          val sig = r.take(BandersnatchSignatureSize)
          val n = r.compact
          if n < 0 || n > MaxNoShows then throw new IllegalArgumentException(s"bad no-show count $n")
          (0 until n.toInt).foreach { _ =>
            r.u16
            r.items
            r.take(64)
          }
          sig
        }
        if r.done then Right(out) else Left("trailing bytes")
      catch case e: Exception => Left(s"bad evidence: ${e.getMessage}")

    final case class JudgmentHead(epoch: Long, validator: Int, valid: Boolean, reportHash: Hash, signature: Array[Byte]):
      def complete(guarantee: Option[Guarantee]): Judgment = Judgment(epoch, validator, guarantee, reportHash, signature)

    def encodeJudgment(j: Judgment): List[Array[Byte]] =
      val head = u32(j.epoch) ++ u16(j.validator) ++ Array[Byte](if j.valid then 1 else 0) ++ j.reportHash.bytes.toArray ++
        j.signature
      head :: j.guarantee.map(_.encode).toList

    def decodeJudgmentHead(bytes: Array[Byte]): Either[String, JudgmentHead] =
      try
        val r = new Reader(bytes)
        val epoch = r.u32
        val validator = r.u16
        val valid = r.take(1)(0) match
          case 1 => true
          case 0 => false
          case d => throw new IllegalArgumentException(s"bad validity $d")
        val head = JudgmentHead(epoch, validator, valid, Hash(r.take(32)), r.take(64))
        if r.done then Right(head) else Left("trailing bytes")
      catch case e: Exception => Left(s"bad judgment: ${e.getMessage}")

  private def u16(v: Int): Array[Byte] = Array((v & 0xff).toByte, ((v >> 8) & 0xff).toByte)
  private def u32(v: Long): Array[Byte] = Array.tabulate(4)(i => ((v >> (8 * i)) & 0xff).toByte)

  private final class Reader(bytes: Array[Byte], var off: Int = 0):
    def take(n: Int): Array[Byte] =
      if off + n > bytes.length then throw new IllegalArgumentException("truncated")
      val out = java.util.Arrays.copyOfRange(bytes, off, off + n)
      off += n
      out
    def u16: Int =
      val b = take(2)
      (b(0) & 0xff) | ((b(1) & 0xff) << 8)
    def u32: Long =
      val b = take(4)
      (0 until 4).foldLeft(0L)((acc, i) => acc | ((b(i) & 0xffL) << (8 * i)))
    def compact: Long =
      if off >= bytes.length then throw new IllegalArgumentException("truncated")
      val (v, c) = JamCodecs.decodeCompactInteger(bytes, off)
      off += c
      v
    def done: Boolean = off == bytes.length
    def items: Seq[(Int, Hash)] =
      val n = compact
      if n < 0 || n > 1024 then throw new IllegalArgumentException(s"bad report count $n")
      (0 until n.toInt).map(_ => (u16, Hash(take(32))))
    def guarantee: Guarantee =
      val slot = u32
      val n = compact
      if n < 2 || n > 3 then throw new IllegalArgumentException(s"guarantee with $n signatures")
      Guarantee(slot, (0 until n.toInt).map(_ => (u16, take(64))))
