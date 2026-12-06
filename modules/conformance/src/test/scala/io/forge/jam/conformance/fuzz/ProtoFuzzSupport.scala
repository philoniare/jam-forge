package io.forge.jam.conformance.fuzz

import io.forge.jam.core.codec.CodecDecodingException

import java.lang.management.ManagementFactory
import java.util.concurrent.{Callable, Executors, ThreadFactory, TimeUnit, TimeoutException}
import java.util.concurrent.atomic.AtomicReference
import scala.collection.mutable.ArrayBuffer
import scala.util.Random

object ProtoFuzzParams:
  private def prop(name: String): Option[String] =
    sys.props.get(s"jam.fuzz.codec.$name").orElse(sys.props.get(s"jam.fuzz.$name")).map(_.trim).filter(_.nonEmpty)

  val seed: Long = prop("seed").map(s => java.lang.Long.decode(s).longValue).getOrElse(0x4a414d434f444543L)
  val iterations: Int = prop("iterations").map(_.toInt).getOrElse(150)
  val timeoutMs: Long = prop("timeoutMs").map(_.toLong).getOrElse(5000L)
  val prefixLimit: Int = prop("prefixLimit").map(_.toInt).getOrElse(4096)
  val serverIterations: Int = prop("serverIterations").map(_.toInt).getOrElse(60)

  def describe: String = s"seed=0x${seed.toHexString} iterations=$iterations serverIterations=$serverIterations"
  def random(target: String): Random = new Random(seed ^ (target.hashCode.toLong * 0x9e3779b97f4a7c15L))

object Hex:
  def apply(bytes: Array[Byte]): String = bytes.map(b => f"${b & 0xff}%02x").mkString
  def short(bytes: Array[Byte], max: Int = 160): String =
    if bytes.length <= max then apply(bytes) else s"${apply(bytes.take(max))}...(${bytes.length} bytes)"
  def parse(s: String): Array[Byte] = s.trim.stripPrefix("0x").grouped(2).map(Integer.parseInt(_, 16).toByte).toArray

final case class Mutant(kind: String, bytes: Array[Byte])

object ProtoMutations:
  private def compact(v: Long): Array[Byte] =
    val w = new io.forge.jam.core.codec.ByteWriter(9)
    w.compact(v)
    w.toArray

  val oversizedCompacts: Vector[Array[Byte]] =
    Vector(1L << 14, 1L << 21, (1L << 28) - 1, Int.MaxValue.toLong, 1L << 31, 1L << 32, (1L << 56) - 1, -1L).map(compact)

  val interestingBytes: Array[Byte] =
    Array(0x00, 0x01, 0x02, 0x03, 0x04, 0x05, 0x06, 0x7f, 0x80, 0xc0, 0xe0, 0xf0, 0xfe, 0xff).map(_.toByte)

  def truncations(in: Array[Byte], rnd: Random, limit: Int): Iterator[Mutant] =
    val n = in.length
    val cuts =
      if n <= limit then Iterator.range(1, n)
      else (Iterator.range(1, limit / 2) ++ Iterator.range(n - limit / 2, n) ++ Iterator.fill(limit / 4)(1 + rnd.nextInt(n - 1))).distinct
    cuts.map(c => Mutant(s"truncate@$c", java.util.Arrays.copyOf(in, c)))

  def one(in: Array[Byte], rnd: Random): Mutant =
    val pos = rnd.nextInt(in.length)
    rnd.nextInt(6) match
      case 0 =>
        val bit = rnd.nextInt(8)
        val out = in.clone(); out(pos) = (out(pos) ^ (1 << bit)).toByte
        Mutant(s"bitflip@$pos.$bit", out)
      case 1 =>
        val v = interestingBytes(rnd.nextInt(interestingBytes.length))
        val out = in.clone(); out(pos) = v
        Mutant(f"set@$pos=0x${v & 0xff}%02x", out)
      case 2 =>
        val ins = Array.fill(1 + rnd.nextInt(4))(rnd.nextInt(256).toByte)
        Mutant(s"insert@$pos+${Hex(ins)}", in.take(pos) ++ ins ++ in.drop(pos))
      case 3 =>
        val len = 1 + rnd.nextInt(math.min(8, in.length - pos))
        Mutant(s"delete@$pos-$len", in.take(pos) ++ in.drop(pos + len))
      case 4 =>
        val c = oversizedCompacts(rnd.nextInt(oversizedCompacts.length))
        Mutant(s"overwritelen@$pos=${Hex(c)}", in.take(pos) ++ c ++ in.drop(pos + c.length))
      case _ =>
        val wide = Array(0xc0.toByte, (in(pos) & 0x7f).toByte, 0.toByte)
        Mutant(s"noncanonical@$pos", in.take(pos) ++ wide ++ in.drop(pos + 1))

  def bodyOnly(in: Array[Byte], rnd: Random): Mutant =
    if in.length < 2 then one(in, rnd)
    else
      val m = one(in.drop(1), rnd)
      Mutant(m.kind.replaceFirst("@(\\d+)", "@body+$1"), in(0) +: m.bytes)

  def all(in: Array[Byte], rnd: Random, iterations: Int, prefixLimit: Int): Iterator[Mutant] =
    truncations(in, rnd, prefixLimit) ++ Iterator.fill(iterations)(one(in, rnd)) ++
      Iterator.fill(iterations)(bodyOnly(in, rnd))

final case class Finding(target: String, kind: String, mutation: String, input: Array[Byte], detail: String):
  override def toString: String =
    s"[$target] $kind after $mutation: $detail\n    input(${input.length}B)=${Hex.short(input)}"

final class ProtoHarness(clean: Throwable => Boolean, timeoutMs: Long = ProtoFuzzParams.timeoutMs):
  private val threadBean = ManagementFactory.getThreadMXBean.asInstanceOf[com.sun.management.ThreadMXBean]

  def checkOne(target: String, decode: Array[Byte] => (Array[Byte], Int), m: Mutant): Option[Finding] =
    val before = threadBean.getCurrentThreadAllocatedBytes
    val result =
      try Right(decode(m.bytes))
      catch case t: Throwable => Left(t)
    val used = threadBean.getCurrentThreadAllocatedBytes - before
    val budget = 64L * m.bytes.length + (8L << 20)
    def finding(kind: String, detail: String) = Some(Finding(target, kind, m.kind, m.bytes, detail))
    result match
      case Left(t) if !clean(t) => finding("crash", s"${t.getClass.getName}: ${String.valueOf(t.getMessage).take(200)}")
      case _ if used > budget   => finding("allocation", s"allocated $used bytes for ${m.bytes.length} input bytes")
      case Left(_)              => None
      case Right((re, consumed)) =>
        if java.util.Arrays.equals(re, 0, re.length, m.bytes, 0, consumed) then None
        else finding("non-canonical", s"accepted $consumed bytes that re-encode to ${Hex.short(re)}")

  def run(target: String, decode: Array[Byte] => (Array[Byte], Int), mutants: Iterator[Mutant]): (Seq[Finding], Int) =
    val current = new AtomicReference[(Mutant, Long)](null)
    val findings = ArrayBuffer.empty[Finding]
    val seen = scala.collection.mutable.HashSet.empty[(String, String)]
    var count = 0
    val task: Callable[Unit] = () =>
      while mutants.hasNext && findings.size < 20 do
        val m = mutants.next()
        if m.bytes.nonEmpty then
          current.set((m, System.nanoTime()))
          count += 1
          checkOne(target, decode, m).foreach { f =>
            if seen.add((f.kind, f.detail.takeWhile(_ != ':'))) then findings.synchronized(findings += f)
          }
      current.set(null)
    val exec = Executors.newSingleThreadExecutor(ProtoHarness.daemon)
    try
      val fut = exec.submit(task)
      var done = false
      while !done do
        try
          fut.get(100, TimeUnit.MILLISECONDS)
          done = true
        catch
          case _: TimeoutException =>
            val c = current.get()
            if c != null && (System.nanoTime() - c._2) / 1_000_000 > timeoutMs then
              fut.cancel(true)
              findings.synchronized(findings += Finding(target, "hang", c._1.kind, c._1.bytes, s"> $timeoutMs ms"))
              done = true
          case e: java.util.concurrent.ExecutionException =>
            findings.synchronized(findings += Finding(target, "harness", "-", Array.emptyByteArray, e.getCause.toString))
            done = true
    finally exec.shutdownNow()
    (findings.synchronized(findings.toList), count)

object ProtoHarness:
  val daemon: ThreadFactory = r =>
    val t = new Thread(r, "proto-fuzz-worker")
    t.setDaemon(true)
    t

  val cleanDecodeFailure: Throwable => Boolean =
    case _: CodecDecodingException => true
    case e: IllegalArgumentException => String.valueOf(e.getMessage).startsWith("Unknown message discriminant")
    case _ => false
