package io.forge.jam.pvm.fuzz

import io.forge.jam.pvm.{Instruction, Opcode}
import io.forge.jam.pvm.native_.PvmRecompiler
import io.forge.jam.pvm.program.InstructionDecoder

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

class PvmDifferentialFuzzSpec extends AnyFlatSpec with Matchers:

  private def withOracle(body: FuzzOracle => Unit): Unit =
    assume(FuzzOracle.nativeSupported, "the native recompiler is not available on this platform")
    val rc = new PvmRecompiler(FuzzOracle.libPath.get)
    try body(new FuzzOracle(Some(rc)))
    finally rc.close()

  private def sample(op: Int): FInstr = Kind.of(op).get match
    case Kind.Argless          => FInstr(op)
    case Kind.Ecalli           => FInstr(op, x = 7, lx = 1)
    case Kind.LoadImm64        => FInstr(op, a = 3, x = 0x1122334455667788L, lx = 8)
    case Kind.StoreImm         => FInstr(op, x = 0x20000, lx = 3, y = -5, ly = 1)
    case Kind.Jump             => FInstr(op, target = Some(Tgt(0)))
    case Kind.RegImm           => FInstr(op, a = 4, x = 0x20010, lx = 3)
    case Kind.StoreImmIndirect => FInstr(op, a = 5, x = 12, lx = 1, y = 0x1234, ly = 2)
    case Kind.RegImmOffset     => FInstr(op, a = 6, x = -3, lx = 1, target = Some(Tgt(0)))
    case Kind.Regs2            => FInstr(op, a = 7, b = 8)
    case Kind.Regs2Imm         => FInstr(op, a = 9, b = 10, x = 33, lx = 1)
    case Kind.Regs2Offset      => FInstr(op, a = 11, b = 12, target = Some(Tgt(0)))
    case Kind.LoadImmJumpInd   => FInstr(op, a = 1, b = 2, x = 99, lx = 1, y = 4, ly = 1)
    case Kind.Regs3            => FInstr(op, a = 1, b = 2, c = 3)

  "the fuzz encoder" should "cover every opcode the decoder knows and round-trip it through the real decoder" in {
    Kind.allOpcodes.length shouldBe Opcode.values.length
    Kind.allOpcodes.foreach { op =>
      val prog = FProgram(Vector(FInstr(1), sample(op), FInstr(0)), Vector.empty, 4)
      val (code, bitmask, _) = prog.encode
      val offs = prog.offsets
      val (decoded, skip) = InstructionDecoder.decode(code, bitmask, offs(1))
      withClue(s"opcode $op decoded as $decoded: ") {
        decoded should not be Instruction.Invalid
        decoded.opcode.value shouldBe op
        skip shouldBe sample(op).size
      }
    }
  }

  it should "produce blobs every generated case decodes from (deblob accepts its own encoding)" in {
    (0 until 200).foreach { i =>
      val c = FuzzGen.caseFor(FuzzSettings.DefaultSeed + i)
      val blob = c.prog.jamBlob
      withClue(s"case ${FuzzSettings.DefaultSeed + i}: ") {
        io.forge.jam.pvm.program.Deblob.isExactEncoding(blob) shouldBe true
        io.forge.jam.pvm.program.Deblob.deblob(blob, 0L) shouldBe defined
      }
    }
  }

  it should "generate every opcode, every operand shape and every exit kind over the default run" in withOracle { oracle =>
    val seen = scala.collection.mutable.Set.empty[Int]
    (0 until 400).foreach { i =>
      val c = FuzzGen.caseFor(FuzzSettings.DefaultSeed + i)
      c.prog.instrs.foreach(in => seen += in.op)
      oracle.run(c)
    }
    val missing = Kind.allOpcodes.filterNot(seen.contains)
    withClue(s"opcodes never generated: ${missing.mkString(", ")}") { missing shouldBe empty }
    Seq("halt", "panic", "oog", "fault").foreach(e => oracle.exits(e) should be > 0)
  }

  private def gasSweep(rng: Random, c: FCase, v: Verdict): Seq[FCase] =
    val used = c.gas - v.reference.gas
    if v.reference.exit < 0 || v.reference.exit == PvmRecompiler.EXIT_OOG || used <= 0 then Seq.empty
    else
      Seq(used, used - 1, used + 1, (rng.nextLong() & Long.MaxValue) % used).distinct.filter(_ >= 0).map(g => c.copy(gas = g))

  "the differential fuzzer" should "find no divergence between the interpreters and the recompiler" in withOracle { oracle =>
    val seed = FuzzSettings.seed
    val iterations = FuzzSettings.iterations
    val failures = ArrayBuffer.empty[(Long, FCase, Verdict)]
    val known = ArrayBuffer.empty[(Long, String)]
    var runs = 0
    var i = 0
    val t0 = System.nanoTime()
    while i < iterations && failures.length < FuzzSettings.maxFailures do
      val caseSeed = seed + i
      val c = FuzzGen.caseFor(caseSeed)
      val v = oracle.run(c)
      runs += 1
      val sweep = gasSweep(new Random(caseSeed ^ 0x9e3779b9L), c, v)
      (Iterator((c, v)) ++ sweep.iterator.map(s => (s, oracle.run(s)))).foreach { case (cc, vv) =>
        if cc ne c then runs += 1
        if !vv.agrees then
          FuzzRegressions.knownDivergence(cc.blob, vv) match
            case Some(name) => known += caseSeed -> name
            case None =>
              if failures.length < FuzzSettings.maxFailures && !failures.exists(_._1 == caseSeed) then
                failures += ((caseSeed, cc, vv))
      }
      i += 1
    val secs = (System.nanoTime() - t0) / 1e9
    val skips = oracle.nativeSkips.toSeq.sortBy(_._1).map { case (k, n) => s"$k=$n" }.mkString(", ")
    val exits = oracle.exits.toSeq.sortBy(_._1).map { case (k, n) => s"$k=$n" }.mkString(", ")
    val summary = f"pvm differential fuzz: seed=$seed cases=$i runs=$runs in $secs%.1fs; exits: $exits; host calls: ${oracle.hostCallsSeen}; gas used: ${oracle.gasUsed}; native skipped: $skips; " +
      s"known divergences hit: ${known.groupBy(_._2).map { case (k, v) => s"$k x${v.length}" }.mkString(", ")}"
    info(summary)
    println(summary)

    if failures.nonEmpty then
      val reports = failures.take(3).map { case (s, c, _) =>
        val small = new FuzzShrinker(oracle).shrink(c)
        val text = FuzzShrinker.describe(small, oracle.run(small), Some(s))
        val path = FuzzShrinker.persist(s"divergence-$s.txt", text)
        s"--- case seed $s (written to $path)\n$text"
      }
      fail(s"$summary\n${failures.length} divergence(s); first ${reports.length} shrunk:\n${reports.mkString("\n")}")
  }
