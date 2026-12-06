package io.forge.jam.pvm.fuzz

import io.forge.jam.pvm.{InterruptKind, PvmTestCase}
import io.forge.jam.pvm.engine.{InterpretedInstance, InterpretedModule}
import io.forge.jam.pvm.native_.PvmRecompiler
import io.forge.jam.pvm.program.{Deblob, ProgramBlob}
import io.forge.jam.pvm.types.ProgramCounter

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.io.File
import scala.collection.mutable.ArrayBuffer
import scala.util.Random

class PvmBlobRobustnessFuzzSpec extends AnyFlatSpec with Matchers:

  private lazy val vectorPrograms: Vector[Array[Byte]] =
    Option(getClass.getClassLoader.getResource("pvm")).toVector.flatMap { url =>
      new File(url.toURI).listFiles().filter(_.getName.endsWith(".json")).sortBy(_.getName).toVector.flatMap { f =>
        val src = scala.io.Source.fromFile(f)
        try io.circe.parser.decode[PvmTestCase](src.mkString).toOption.map(_.program)
        finally src.close()
      }
    }

  private def mutate(rng: Random, data0: Array[Byte]): Array[Byte] =
    val data = data0.clone()
    def at(): Int = if data.isEmpty then 0 else rng.nextInt(data.length)
    rng.nextInt(12) match
      case 0 | 1 =>
        if data.nonEmpty then (0 to rng.nextInt(4)).foreach { _ => val i = at(); data(i) = (data(i) ^ (1 << rng.nextInt(8))).toByte }
        data
      case 2 => if data.nonEmpty then data(at()) = rng.nextInt(256).toByte; data
      case 3 => data.take(at())
      case 4 => data ++ Array.fill(1 + rng.nextInt(8))(rng.nextInt(256).toByte)
      case 5 =>
        val from = at(); val len = rng.nextInt(16); val to = at()
        data.take(to) ++ data.slice(from, from + len) ++ data.drop(to)
      case 6 =>
        val count = Vector(0L, 1L, 3L, 1000L, 1L << 24, (1L << 24) + 1, 1L << 40, Long.MaxValue)(rng.nextInt(8))
        FuzzProgram.encodeNatural(count) ++ dropNatural(data, 0)
      case 7 =>
        val afterCount = naturalEnd(data, 0)
        if afterCount < data.length then data(afterCount) = Vector(0, 1, 2, 3, 4, 5, 8, 255)(rng.nextInt(8)).toByte
        data
      case 8 =>
        val afterCount = naturalEnd(data, 0)
        if afterCount + 1 >= data.length then data
        else
          val (codeLen, afterLen) = readNatural(data, afterCount + 1)
          val nl = Vector(codeLen + 1, codeLen - 1, 0L, codeLen + 8, 1L << 25, (1L << 25) + 1, 1L << 33)(rng.nextInt(7))
          data.take(afterCount + 1) ++ FuzzProgram.encodeNatural(math.max(0L, nl)) ++ data.drop(afterLen)
      case 9 =>
        val n = math.min(data.length, 1 + rng.nextInt(8))
        val v = if rng.nextBoolean() then 0xff.toByte else 0.toByte
        (data.length - n until data.length).foreach(i => data(i) = v)
        data
      case 10 =>
        val afterCount = naturalEnd(data, 0)
        val afterLen = if afterCount + 1 < data.length then naturalEnd(data, afterCount + 1) else data.length
        (afterLen until math.min(data.length, afterLen + 4)).foreach(i => data(i) = 0xff.toByte)
        data
      case _ => Array.fill(rng.nextInt(64))(rng.nextInt(256).toByte)

  private def readNatural(data: Array[Byte], off: Int): (Long, Int) =
    if off >= data.length then (0L, off)
    else
      val first = data(off) & 0xff
      val l = Integer.numberOfLeadingZeros(~(first << 24))
      val n = math.min(l, 8)
      var v = 0L
      (0 until n).foreach(i => if off + 1 + i < data.length then v |= (data(off + 1 + i).toLong & 0xff) << (8 * i))
      val top = if n >= 8 then 0L else (first & ((1 << (8 - n)) - 1)).toLong << (8 * n)
      (v + top, math.min(data.length, off + 1 + n))

  private def naturalEnd(data: Array[Byte], off: Int): Int = readNatural(data, off)._2
  private def dropNatural(data: Array[Byte], off: Int): Array[Byte] = data.drop(naturalEnd(data, off))

  "the blob robustness fuzzer" should "reject or run identically every mutated blob, without crashing" in {
    val rc = if FuzzOracle.nativeSupported then Some(new PvmRecompiler(FuzzOracle.libPath.get)) else None
    assume(rc.isDefined, "the native recompiler is not available on this platform")
    val oracle = new FuzzOracle(rc)
    try
      val seed = FuzzSettings.seed
      val iterations = FuzzSettings.blobIterations
      val failures = ArrayBuffer.empty[String]
      val known = ArrayBuffer.empty[String]
      var parsed, exact, ran = 0
      val t0 = System.nanoTime()
      var i = 0
      while i < iterations && failures.length < FuzzSettings.maxFailures do
        val rng = new Random(seed * 31 + i)
        val gen = new FuzzGen(rng)
        val base =
          if vectorPrograms.nonEmpty && rng.nextInt(3) == 0 then vectorPrograms(rng.nextInt(vectorPrograms.length))
          else { val c = gen.fuzzCase(); c.prog.jamBlob }
        val data = (0 to rng.nextInt(3)).foldLeft(base)((d, _) => mutate(rng, d))
        val layout = gen.layout()
        val entry = if rng.nextInt(4) == 0 then rng.nextInt(math.max(1, data.length)).toLong else 0L
        val started = System.nanoTime()
        try
          val isExact = Deblob.isExactEncoding(data)
          val deblobbed = Deblob.deblob(data, entry)
          if deblobbed.isDefined && !isExact then failures += s"case $i: deblob accepted a non-exact encoding"
          if isExact then exact += 1
          ProgramBlob.fromCodeAndJumpTable(data, layout.ro, layout.rw, layout.stackSize, true, layout.heapPages) match
            case None =>
              if deblobbed.isDefined then failures += s"case $i: deblob accepted what ProgramBlob rejects"
            case Some(blob) =>
              parsed += 1
              deblobbed.foreach { d =>
                if !java.util.Arrays.equals(d.code, blob.code) then failures += s"case $i: deblob and ProgramBlob disagree on the code"
              }
              val v = oracle.runBlob(blob, layout.args, gen.regs(), gen.gas() % 20000, entry.toInt)
              ran += 1
              if !v.agrees then
                FuzzRegressions.knownDivergence(blob, v) match
                  case Some(name) => known += name
                  case None =>
                    failures += s"case $i (data=${FuzzProgram.hex(data)}, layout=$layout, entry=$entry):\n  ${v.report}"
        catch
          case t: Throwable =>
            failures += s"case $i: ${t.getClass.getName}: ${t.getMessage} on data=${FuzzProgram.hex(data.take(256))}"
        val ms = (System.nanoTime() - started) / 1_000_000
        if ms > 5000 then failures += s"case $i took ${ms}ms (data=${FuzzProgram.hex(data.take(256))})"
        i += 1
      val secs = (System.nanoTime() - t0) / 1e9
      val summary = f"pvm blob fuzz: seed=$seed cases=$i in $secs%.1fs; exact encodings=$exact parsed=$parsed ran=$ran; " +
        s"vector seeds=${vectorPrograms.length}; native skipped: ${oracle.nativeSkips.toSeq.sortBy(_._1).mkString(", ")}; " +
        s"known divergences hit: ${known.groupBy(identity).map { case (k, v) => s"$k x${v.length}" }.mkString(", ")}"
      info(summary)
      println(summary)
      if failures.nonEmpty then
        val text = failures.mkString("\n\n")
        val path = FuzzShrinker.persist(s"blob-failures-$seed.txt", text)
        fail(s"$summary\n${failures.length} failure(s) (written to $path):\n${failures.take(5).mkString("\n\n")}")
    finally rc.foreach(_.close())
  }

  private val trapBlob = FProgram(Vector(FInstr(0)), Vector.empty, 1).jamBlob

  private def instanceFor(stack: Int, heapPages: Int, roLen: Int): Option[InterpretedInstance] =
    val blob = ProgramBlob.fromCodeAndJumpTable(trapBlob, new Array[Byte](roLen), Array.emptyByteArray, stack, true, heapPages).get
    InterpretedModule.create(blob).toOption.map(InterpretedInstance.fromModule(_))

  it should "build modules and instances for huge declared sizes without exceptions or long pauses" in {
    val sizes = for
      stack <- Seq(0, 4096, 100, 0xffffff, 1 << 26)
      heapPages <- Seq(0, 1, 65535)
      roLen <- Seq(0, 1 << 20)
    yield (stack, heapPages, roLen)
    sizes.foreach { case (stack, heapPages, roLen) =>
      val t0 = System.nanoTime()
      withClue(s"stack=$stack heapPages=$heapPages ro=$roLen: ") {
        noException should be thrownBy {
          instanceFor(stack, heapPages, roLen).foreach { inst =>
            inst.setGas(100)
            inst.setNextProgramCounter(ProgramCounter(0))
            inst.run() shouldBe Right(InterruptKind.Panic)
          }
        }
        (System.nanoTime() - t0) / 1_000_000 should be < 5000L
      }
    }
  }

  it should "reject, rather than throw on, a stack size of 2^31 - 1" in {
    instanceFor(Int.MaxValue, 0, 0) shouldBe None
    instanceFor(1 << 24, 0, 0) should not be empty
  }

  ignore should "not materialise declared-but-untouched heap pages (65535 pages = 256 MiB) per instance" in {
    val runtime = Runtime.getRuntime
    System.gc()
    val before = runtime.totalMemory() - runtime.freeMemory()
    val instances = (0 until 4).flatMap(_ => instanceFor(4096, 65535, 0))
    val grown = (runtime.totalMemory() - runtime.freeMemory()) - before
    instances should have length 4
    grown should be < (64L << 20)
  }
