package io.forge.jam.core.fuzz

import io.forge.jam.core.codec.{ByteWriter, Codec}

import java.lang.management.ManagementFactory
import java.util.concurrent.{Callable, Executors, Future, ThreadFactory, TimeUnit, TimeoutException}
import java.util.concurrent.atomic.AtomicReference
import scala.collection.mutable.ArrayBuffer
import scala.util.Random

object FuzzParams:
  private def prop(name: String): Option[String] =
    sys.props.get(s"jam.fuzz.codec.$name").orElse(sys.props.get(s"jam.fuzz.$name")).map(_.trim).filter(_.nonEmpty)

  val seed: Long = prop("seed").map(s => java.lang.Long.decode(s).longValue).getOrElse(0x4a414d434f444543L)
  val iterations: Int = prop("iterations").map(_.toInt).getOrElse(150)
  val timeoutMs: Long = prop("timeoutMs").map(_.toLong).getOrElse(5000L)
  val prefixLimit: Int = prop("prefixLimit").map(_.toInt).getOrElse(4096)

  def describe: String = s"seed=0x${seed.toHexString} iterations=$iterations"

  def random(target: String): Random = new Random(seed ^ (target.hashCode.toLong * 0x9e3779b97f4a7c15L))

object Hex:
  def apply(bytes: Array[Byte]): String = bytes.map(b => f"${b & 0xff}%02x").mkString
  def short(bytes: Array[Byte], max: Int = 160): String =
    if bytes.length <= max then apply(bytes) else s"${apply(bytes.take(max))}...(${bytes.length} bytes)"
  def parse(s: String): Array[Byte] =
    val clean = s.trim.stripPrefix("0x")
    clean.grouped(2).map(Integer.parseInt(_, 16).toByte).toArray

final case class Mutant(kind: String, bytes: Array[Byte])

object Mutations:

  private def compact(v: Long): Array[Byte] =
    val w = new ByteWriter(9)
    w.compact(v)
    w.toArray

  val oversizedCompacts: Vector[Array[Byte]] = Vector(
    compact(1L << 14),
    compact(1L << 21),
    compact((1L << 28) - 1),
    compact(Int.MaxValue.toLong),
    compact(1L << 31),
    compact(1L << 32),
    compact(1L << 48),
    compact((1L << 56) - 1),
    compact(-1L)
  )

  val interestingBytes: Array[Byte] =
    Array(0x00, 0x01, 0x02, 0x7f, 0x80, 0x81, 0xbf, 0xc0, 0xdf, 0xe0, 0xef, 0xf0, 0xf7, 0xf8, 0xfb, 0xfc, 0xfd, 0xfe,
      0xff).map(_.toByte)

  def truncations(input: Array[Byte], rnd: Random, limit: Int): Iterator[Mutant] =
    val n = input.length
    val cuts: Iterator[Int] =
      if n <= limit then Iterator.range(0, n)
      else
        val half = limit / 2
        (Iterator.range(0, half) ++ Iterator.range(n - half, n) ++ Iterator.fill(limit / 4)(rnd.nextInt(n))).distinct
    cuts.map(c => Mutant(s"truncate@$c", java.util.Arrays.copyOf(input, c)))

  def bitFlips(input: Array[Byte], rnd: Random, count: Int): Iterator[Mutant] =
    if input.isEmpty then Iterator.empty
    else
      Iterator.fill(count) {
        val pos = rnd.nextInt(input.length)
        val bit = rnd.nextInt(8)
        val out = input.clone()
        out(pos) = (out(pos) ^ (1 << bit)).toByte
        Mutant(s"bitflip@$pos.$bit", out)
      }

  def byteSets(input: Array[Byte], rnd: Random, count: Int): Iterator[Mutant] =
    if input.isEmpty then Iterator.empty
    else
      Iterator.fill(count) {
        val pos = rnd.nextInt(input.length)
        val v = interestingBytes(rnd.nextInt(interestingBytes.length))
        val out = input.clone()
        out(pos) = v
        Mutant(f"set@$pos=0x${v & 0xff}%02x", out)
      }

  def insertions(input: Array[Byte], rnd: Random, count: Int): Iterator[Mutant] =
    Iterator.fill(count) {
      val pos = rnd.nextInt(input.length + 1)
      val len = 1 + rnd.nextInt(4)
      val ins = Array.fill(len)(if rnd.nextBoolean() then interestingBytes(rnd.nextInt(interestingBytes.length))
      else rnd.nextInt(256).toByte)
      Mutant(s"insert@$pos+${Hex(ins)}", input.take(pos) ++ ins ++ input.drop(pos))
    }

  def deletions(input: Array[Byte], rnd: Random, count: Int): Iterator[Mutant] =
    if input.isEmpty then Iterator.empty
    else
      Iterator.fill(count) {
        val pos = rnd.nextInt(input.length)
        val len = 1 + rnd.nextInt(math.min(8, input.length - pos))
        Mutant(s"delete@$pos-$len", input.take(pos) ++ input.drop(pos + len))
      }

  def oversizedLengths(input: Array[Byte], rnd: Random, count: Int): Iterator[Mutant] =
    Iterator.fill(count) {
      val c = oversizedCompacts(rnd.nextInt(oversizedCompacts.length))
      val pos = rnd.nextInt(input.length + 1)
      if rnd.nextBoolean() then Mutant(s"insertlen@$pos=${Hex(c)}", input.take(pos) ++ c ++ input.drop(pos))
      else Mutant(s"overwritelen@$pos=${Hex(c)}", input.take(pos) ++ c ++ input.drop(pos + c.length))
    }

  def nonCanonicalCompacts(input: Array[Byte], rnd: Random, count: Int): Iterator[Mutant] =
    if input.isEmpty then Iterator.empty
    else
      Iterator.fill(count) {
        val pos = rnd.nextInt(input.length)
        val b = input(pos) & 0x7f
        val wide: Array[Byte] = rnd.nextInt(4) match
          case 0 => Array(0x80.toByte, b.toByte)
          case 1 => Array(0xc0.toByte, b.toByte, 0)
          case 2 => Array(0xe0.toByte, b.toByte, 0, 0)
          case _ => Array(0xff.toByte, b.toByte, 0, 0, 0, 0, 0, 0, 0)
        Mutant(s"noncanonical@$pos=${Hex(wide)}", input.take(pos) ++ wide ++ input.drop(pos + 1))
      }

  def all(input: Array[Byte], rnd: Random, iterations: Int, prefixLimit: Int): Iterator[Mutant] =
    truncations(input, rnd, prefixLimit) ++
      bitFlips(input, rnd, iterations) ++
      byteSets(input, rnd, iterations) ++
      insertions(input, rnd, iterations / 2) ++
      deletions(input, rnd, iterations / 2) ++
      oversizedLengths(input, rnd, iterations) ++
      nonCanonicalCompacts(input, rnd, iterations / 2)

final case class Finding(target: String, kind: String, mutation: String, input: Array[Byte], detail: String):
  override def toString: String =
    s"[$target] $kind after $mutation: $detail\n    input(${input.length}B)=${Hex.short(input)}"

final class DecodeHarness(timeoutMs: Long = FuzzParams.timeoutMs):

  private val threadBean = ManagementFactory.getThreadMXBean.asInstanceOf[com.sun.management.ThreadMXBean]

  private def allocated(): Long = threadBean.getCurrentThreadAllocatedBytes

  def checkOne[A](target: String, codec: Codec[A], m: Mutant): Option[Finding] =
    val before = allocated()
    val result =
      try Right(codec.decodeAt(m.bytes, 0))
      catch case t: Throwable => Left(t)
    val used = allocated() - before
    val budget = 64L * m.bytes.length + (8L << 20)
    def finding(kind: String, detail: String) = Some(Finding(target, kind, m.kind, m.bytes, detail))
    result match
      case Left(t) =>
        finding("crash", s"${t.getClass.getName}: ${String.valueOf(t.getMessage).take(200)}")
      case Right(_) if used > budget =>
        finding("allocation", s"allocated $used bytes decoding ${m.bytes.length} input bytes (budget $budget)")
      case Right(Left(_)) => None
      case Right(Right((value, consumed))) =>
        val reencoded =
          try Right(codec.encode(value))
          catch case t: Throwable => Left(t)
        reencoded match
          case Left(t) =>
            finding("encode-crash", s"decoded value does not re-encode: ${t.getClass.getName}: ${t.getMessage}")
          case Right(bytes) if !java.util.Arrays.equals(bytes, 0, bytes.length, m.bytes, 0, consumed) =>
            finding(
              "non-canonical",
              s"accepted $consumed bytes that re-encode to ${bytes.length} different bytes: ${Hex.short(bytes)}"
            )
          case Right(_) => None

  def run[A](target: String, codec: Codec[A], mutants: Iterator[Mutant], maxFindings: Int = 20): (Seq[Finding], Int) =
    val current = new AtomicReference[(Mutant, Long)](null)
    val findings = ArrayBuffer.empty[Finding]
    val seen = scala.collection.mutable.HashSet.empty[(String, String)]
    var count = 0
    val task: Callable[Unit] = () =>
      while mutants.hasNext && findings.size < maxFindings do
        val m = mutants.next()
        current.set((m, System.nanoTime()))
        count += 1
        checkOne(target, codec, m).foreach { f =>
          val key = (f.kind, f.detail.takeWhile(_ != ':'))
          if seen.add(key) then findings.synchronized(findings += f)
        }
      current.set(null)
    val exec = Executors.newSingleThreadExecutor(DecodeHarness.factory)
    val fut: Future[Unit] = exec.submit(task)
    var done = false
    try while !done do
      try
        fut.get(100, TimeUnit.MILLISECONDS)
        done = true
      catch
        case _: TimeoutException =>
          val c = current.get()
          if c != null && (System.nanoTime() - c._2) / 1_000_000 > timeoutMs then
            fut.cancel(true)
            findings.synchronized(
              findings += Finding(target, "hang", c._1.kind, c._1.bytes, s"decode still running after $timeoutMs ms")
            )
            done = true
        case e: java.util.concurrent.ExecutionException =>
          findings.synchronized(findings += Finding(target, "harness", "-", Array.emptyByteArray, e.getCause.toString))
          done = true
    finally exec.shutdownNow()
    (findings.synchronized(findings.toList), count)

object DecodeHarness:
  val factory: ThreadFactory = r =>
    val t = new Thread(r, "codec-fuzz-worker")
    t.setDaemon(true)
    t

object Minimizer:
  def minimize(input: Array[Byte], stillFails: Array[Byte] => Boolean, budget: Int = 4000): Array[Byte] =
    var cur = input
    var tries = 0
    var chunk = math.max(1, cur.length / 2)
    while chunk >= 1 && tries < budget do
      var i = 0
      var progressed = false
      while i < cur.length && tries < budget do
        val cand = cur.take(i) ++ cur.drop(i + chunk)
        tries += 1
        if cand.length < cur.length && stillFails(cand) then
          cur = cand
          progressed = true
        else i += chunk
      if !progressed then chunk /= 2
    cur
