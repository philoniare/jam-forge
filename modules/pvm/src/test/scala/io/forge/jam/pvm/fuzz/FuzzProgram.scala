package io.forge.jam.pvm.fuzz

import io.forge.jam.pvm.Opcode
import io.forge.jam.pvm.program.{InstructionDecoder, JumpTable, ProgramBlob}

enum Kind:
  case Argless, Ecalli, LoadImm64, StoreImm, Jump, RegImm, StoreImmIndirect, RegImmOffset, Regs2, Regs2Imm,
    Regs2Offset, LoadImmJumpInd, Regs3

object Kind:
  def of(op: Int): Option[Kind] =
    if Opcode.fromByte(op).isEmpty then None
    else
      Some(op match
        case 0 | 1 | 2                    => Argless
        case 10                           => Ecalli
        case 20                           => LoadImm64
        case x if x >= 30 && x <= 33      => StoreImm
        case 40                           => Jump
        case x if x >= 50 && x <= 62      => RegImm
        case x if x >= 70 && x <= 73      => StoreImmIndirect
        case x if x >= 80 && x <= 90      => RegImmOffset
        case x if x >= 100 && x <= 110    => Regs2
        case x if x >= 120 && x <= 161    => Regs2Imm
        case x if x >= 170 && x <= 175    => Regs2Offset
        case 180                          => LoadImmJumpInd
        case x if x >= 190 && x <= 230    => Regs3
        case other                        => throw new IllegalStateException(s"opcode $other has no fuzz kind"))

  val allOpcodes: Vector[Int] = Opcode.values.map(_.value).toVector.sorted

  def isTerminator(op: Int): Boolean = Opcode.fromByte(op).exists(_.startsNewBasicBlock)

final case class Tgt(idx: Int, delta: Long = 0L):
  def resolve(offsets: IndexedSeq[Int]): Long =
    if idx < 0 then delta
    else offsets(math.min(idx, offsets.length - 1)).toLong + delta

final case class FInstr(
    op: Int,
    a: Int = 0,
    b: Int = 0,
    c: Int = 0,
    x: Long = 0L,
    lx: Int = 0,
    y: Long = 0L,
    ly: Int = 0,
    target: Option[Tgt] = None
):
  def kind: Kind = Kind.of(op).getOrElse(throw new IllegalArgumentException(s"no opcode $op"))

  def size: Int = kind match
    case Kind.Argless          => 1
    case Kind.Ecalli           => 1 + lx
    case Kind.LoadImm64        => 10
    case Kind.StoreImm         => 2 + lx + ly
    case Kind.Jump             => 5
    case Kind.RegImm           => 2 + lx
    case Kind.StoreImmIndirect => 2 + lx + ly
    case Kind.RegImmOffset     => 2 + lx + 4
    case Kind.Regs2            => 2
    case Kind.Regs2Imm         => 2 + lx
    case Kind.Regs2Offset      => 6
    case Kind.LoadImmJumpInd   => 3 + lx + ly
    case Kind.Regs3            => 3

final case class FProgram(instrs: Vector[FInstr], jumpTable: Vector[Tgt], jtEntrySize: Int):

  def offsets: IndexedSeq[Int] =
    val sizes = instrs.map(_.size)
    sizes.scanLeft(0)(_ + _)

  def encode: (Array[Byte], Array[Byte], Array[Byte]) =
    val offs = offsets
    val code = new java.io.ByteArrayOutputStream()
    instrs.zipWithIndex.foreach { case (in, i) => code.write(FuzzProgram.encodeAt(in, offs(i), offs)) }
    val bytes = code.toByteArray
    val bitmask = new Array[Byte]((bytes.length + 7) / 8)
    instrs.indices.foreach { i =>
      val s = offs(i); bitmask(s >> 3) = (bitmask(s >> 3) | (1 << (s & 7))).toByte
    }
    val jt = jumpTable.flatMap(t => FuzzProgram.le(t.resolve(offs), jtEntrySize)).toArray
    (bytes, bitmask, jt)

  def jamBlob: Array[Byte] =
    val (code, bitmask, jt) = encode
    FuzzProgram.jamBlob(jumpTable.length.toLong, jtEntrySize, code, bitmask, jt)

  def programBlob(layout: FLayout): ProgramBlob =
    val (code, bitmask, jt) = encode
    layout.programBlob(code, bitmask, JumpTable.ofBlob(jt, jtEntrySize, jumpTable.length))

final case class FLayout(ro: Array[Byte], rw: Array[Byte], stackSize: Int, heapPages: Int, args: Array[Byte]):
  def programBlob(code: Array[Byte], bitmask: Array[Byte], jumpTable: JumpTable): ProgramBlob =
    ProgramBlob(
      code = code,
      bitmask = bitmask,
      jumpTable = jumpTable,
      is64Bit = true,
      roData = ro,
      rwData = rw,
      stackSize = stackSize,
      heapPages = heapPages
    )

  override def toString: String =
    s"FLayout(ro=${ro.length}B, rw=${rw.length}B, stack=$stackSize, heapPages=$heapPages, args=${args.length}B)"

object FLayout:
  val Empty: FLayout = FLayout(Array.emptyByteArray, Array.emptyByteArray, 4096, 0, Array.emptyByteArray)

final case class FCase(prog: FProgram, layout: FLayout, regs: Vector[Long], gas: Long, entry: Tgt):
  def entryPc: Int = entry.resolve(prog.offsets).toInt
  def blob: ProgramBlob = prog.programBlob(layout)

object FuzzProgram:

  def le(v: Long, n: Int): Array[Byte] = Array.tabulate(n)(i => ((v >>> (8 * i)) & 0xff).toByte)

  private def regByte(lo: Int, hi: Int): Byte = ((lo & 0xf) | ((hi & 0xf) << 4)).toByte

  def encodeAt(in: FInstr, off: Int, offs: IndexedSeq[Int]): Array[Byte] =
    def disp: Long = in.target.map(_.resolve(offs) - off).getOrElse(0L)
    val op = in.op.toByte
    in.kind match
      case Kind.Argless          => Array(op)
      case Kind.Ecalli           => Array(op) ++ le(in.x, in.lx)
      case Kind.LoadImm64        => Array(op, (in.a & 0xf).toByte) ++ le(in.x, 8)
      case Kind.StoreImm         => Array(op, (in.lx & 0x7).toByte) ++ le(in.x, in.lx) ++ le(in.y, in.ly)
      case Kind.Jump             => Array(op) ++ le(disp, 4)
      case Kind.RegImm           => Array(op, (in.a & 0xf).toByte) ++ le(in.x, in.lx)
      case Kind.StoreImmIndirect => Array(op, regByte(in.a, in.lx)) ++ le(in.x, in.lx) ++ le(in.y, in.ly)
      case Kind.RegImmOffset     => Array(op, regByte(in.a, in.lx)) ++ le(in.x, in.lx) ++ le(disp, 4)
      case Kind.Regs2            => Array(op, regByte(in.a, in.b))
      case Kind.Regs2Imm         => Array(op, regByte(in.a, in.b)) ++ le(in.x, in.lx)
      case Kind.Regs2Offset      => Array(op, regByte(in.a, in.b)) ++ le(disp, 4)
      case Kind.LoadImmJumpInd   => Array(op, regByte(in.a, in.b), (in.lx & 0x7).toByte) ++ le(in.x, in.lx) ++ le(in.y, in.ly)
      case Kind.Regs3            => Array(op, regByte(in.a, in.b), (in.c & 0xf).toByte)

  def encodeNatural(x: Long): Array[Byte] =
    if x >= 0 && x < (1L << 7) then Array(x.toByte)
    else
      (1 to 7).find(l => x >= 0 && x < (1L << (7 * (l + 1)))) match
        case Some(l) =>
          val prefix = (256 - (1 << (8 - l)) + (x >>> (8 * l))).toByte
          Array(prefix) ++ le(x, l)
        case None => Array(0xff.toByte) ++ le(x, 8)

  def jamBlob(jumpCount: Long, z: Int, code: Array[Byte], bitmask: Array[Byte], jt: Array[Byte]): Array[Byte] =
    encodeNatural(jumpCount) ++ Array(z.toByte) ++ encodeNatural(code.length.toLong) ++ jt ++ code ++ bitmask

  def hex(bytes: Array[Byte]): String = bytes.map(b => f"${b & 0xff}%02x").mkString

  def unhex(s: String): Array[Byte] =
    val t = s.filterNot(_.isWhitespace)
    Array.tabulate(t.length / 2)(i => Integer.parseInt(t.substring(2 * i, 2 * i + 2), 16).toByte)

  def disassemble(code: Array[Byte], bitmask: Array[Byte], jumpTable: JumpTable): String =
    val sb = new StringBuilder
    var off = 0
    while off < code.length do
      val (instr, skip) = InstructionDecoder.decode(code, bitmask, off)
      val step = math.max(1, skip)
      val raw = hex(code.slice(off, math.min(code.length, off + step)))
      sb.append(f"  $off%5d: $raw%-26s $instr%n")
      off += step
    if !jumpTable.isEmpty then sb.append(s"  jump table: ${jumpTable.iterator.mkString("[", ", ", "]")}\n")
    sb.toString
