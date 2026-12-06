package io.forge.jam.pvm.fuzz

import java.nio.file.{Files, Path, Paths}

final class FuzzShrinker(oracle: FuzzOracle, budget: Int = 20000):

  private var evaluations = 0

  private def stillFails(c: FCase, signature: Set[String]): Boolean =
    evaluations += 1
    try
      val v = oracle.run(c)
      !v.agrees && (v.signature == signature || v.signature.subsetOf(signature) && v.signature.nonEmpty)
    catch case _: Throwable => false

  private def without(p: FProgram, i: Int): FProgram =
    def re(t: Tgt): Tgt = if t.idx > i then t.copy(idx = t.idx - 1) else t
    FProgram(p.instrs.patch(i, Nil, 1).map(in => in.copy(target = in.target.map(re))), p.jumpTable.map(re), p.jtEntrySize)

  private def candidates(c: FCase): Iterator[FCase] =
    val p = c.prog
    val n = p.instrs.length
    def withProg(q: FProgram) = c.copy(prog = q, entry = if c.entry.idx >= q.instrs.length then Tgt(0) else c.entry)
    val chunkSizes = Iterator.iterate(math.max(1, (n - 1) / 2))(_ / 2).takeWhile(_ >= 1)
    val dropInstr = chunkSizes.flatMap { size =>
      (0 until n - 1 by size).reverseIterator.map { from =>
        val until = math.min(n - 1, from + size)
        withProg((from until until).reverse.foldLeft(p)(without))
      }
    }
    val dropJt = p.jumpTable.indices.iterator.map(i => withProg(p.copy(jumpTable = p.jumpTable.patch(i, Nil, 1))))
    val simplerImm = (0 until n).iterator.flatMap { i =>
      val in = p.instrs(i)
      Iterator(
        in.copy(x = 0L, lx = if in.kind == Kind.LoadImm64 then 8 else 0),
        in.copy(y = 0L, ly = 0),
        in.copy(a = math.min(in.a, 12), b = math.min(in.b, 12), c = math.min(in.c, 12))
      ).filter(_ != in).map(s => withProg(p.copy(instrs = p.instrs.updated(i, s))))
    }
    val toTrap = (0 until n).iterator.filter(i => p.instrs(i).op != 0).map { i =>
      withProg(p.copy(instrs = p.instrs.updated(i, FInstr(0))))
    }
    val zeroRegs = (0 until 13).iterator.filter(i => c.regs(i) != 0L).map(i => c.copy(regs = c.regs.updated(i, 0L)))
    val layout = c.layout
    val simplerLayout = Iterator(
      layout.copy(args = Array.emptyByteArray),
      layout.copy(ro = Array.emptyByteArray),
      layout.copy(rw = Array.emptyByteArray),
      layout.copy(heapPages = 0),
      layout.copy(ro = new Array[Byte](layout.ro.length)),
      layout.copy(rw = new Array[Byte](layout.rw.length))
    ).map(l => c.copy(layout = l))
    val lessGas = Iterator(c.gas / 2, c.gas - 1).filter(g => g >= 0 && g < c.gas).map(g => c.copy(gas = g))
    val entry0 = if c.entry != Tgt(0) then Iterator(c.copy(entry = Tgt(0))) else Iterator.empty
    dropInstr ++ dropJt ++ toTrap ++ zeroRegs ++ simplerImm ++ simplerLayout ++ entry0 ++ lessGas

  def shrink(c0: FCase): FCase =
    val signature = oracle.run(c0).signature
    var current = c0
    var progress = true
    while progress && evaluations < budget do
      progress = false
      val it = candidates(current)
      while !progress && it.hasNext && evaluations < budget do
        val next = it.next()
        if stillFails(next, signature) then
          current = next
          progress = true
    current

object FuzzShrinker:

  def describe(c: FCase, v: Verdict, seed: Option[Long]): String =
    val (code, bitmask, _) = c.prog.encode
    val blob = c.blob
    val sb = new StringBuilder
    seed.foreach(s => sb.append(s"case seed: $s (-Djam.fuzz.seed=$s -Djam.fuzz.iterations=1)\n"))
    sb.append(s"blob (JAM code+jump table): ${FuzzProgram.hex(c.prog.jamBlob)}\n")
    sb.append(s"layout: ${c.layout}\n")
    sb.append(s"  ro=${FuzzProgram.hex(c.layout.ro)}\n  rw=${FuzzProgram.hex(c.layout.rw)}\n  args=${FuzzProgram.hex(c.layout.args)}\n")
    sb.append(s"entry pc: ${c.entryPc}, gas: ${c.gas}\n")
    sb.append(s"regs: ${c.regs.map(r => s"0x${r.toHexString}L").mkString("Vector(", ", ", ")")}\n")
    sb.append("disassembly:\n").append(FuzzProgram.disassemble(code, bitmask, blob.jumpTable))
    sb.append("outcomes:\n  ").append(v.report).append("\n")
    sb.append("regression fixture:\n").append(fixture(c, "TODO-name", v.diffs.headOption.map(_._2.mkString("; ")).getOrElse("")))
    sb.toString

  def fixture(c: FCase, name: String, note: String): String =
    s"""  FuzzRegression(
       |    name = "$name",
       |    blobHex = "${FuzzProgram.hex(c.prog.jamBlob)}",
       |    roHex = "${FuzzProgram.hex(c.layout.ro)}",
       |    rwHex = "${FuzzProgram.hex(c.layout.rw)}",
       |    stackSize = ${c.layout.stackSize},
       |    heapPages = ${c.layout.heapPages},
       |    argsHex = "${FuzzProgram.hex(c.layout.args)}",
       |    entryPc = ${c.entryPc},
       |    gas = ${c.gas}L,
       |    regs = ${c.regs.map(r => s"0x${r.toHexString}L").mkString("Vector(", ", ", ")")},
       |    knownDivergence = Some(\"\"\"${note.replace("\"", "'")}\"\"\")
       |  ),
       |""".stripMargin

  def outDir: Path =
    Paths.get(Option(System.getProperty("jam.base.dir")).getOrElse("."), "target", "pvm-fuzz")

  def persist(name: String, text: String): Path =
    val dir = outDir
    Files.createDirectories(dir)
    val f = dir.resolve(name)
    Files.writeString(f, text)
    f
