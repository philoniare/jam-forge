package io.forge.jam.pvm.fuzz

import io.forge.jam.pvm.engine.{InterpretedInstance, InterpretedModule}
import io.forge.jam.pvm.recompiler.RecompilerMemory

import scala.util.Random

final class FuzzGen(rng: Random):

  private val edgeValues: Vector[Long] = Vector(
    0L, 1L, 2L, 3L, -1L, -2L, 0x7fL, 0x80L, 0xffL, 0x100L, 0x7fffL, 0x8000L, 0xffffL, 0x10000L,
    0x7fffffffL, 0x80000000L, 0xffffffffL, 0x100000000L, -0x80000000L, -0x80000001L,
    Long.MaxValue, Long.MinValue, Long.MinValue + 1, 0x8000000000000000L >>> 1,
    31L, 32L, 33L, 63L, 64L, 65L, 127L, 128L, -31L, -32L, -63L, -64L,
    0xff00ff00ff00ff00L, 0x0123456789abcdefL, 0x00000000ffff0000L, 0xffffffffffff0000L
  )

  private val shiftAmounts: Vector[Long] = Vector(0L, 1L, 7L, 8L, 15L, 16L, 31L, 32L, 33L, 47L, 63L, 64L, 65L, 95L, 127L, 128L, 255L, -1L)

  private var regions: Vector[(Long, Long)] = Vector.empty

  def nextLong(n: Long): Long = if n <= 0 then 0L else (rng.nextLong() & Long.MaxValue) % n

  def address(): Long =
    if regions.isEmpty || rng.nextInt(8) == 0 then
      Vector(0L, 0xfffL, 0x1000L, 0xffffL, 0x10000L - 8, 0x10000L - 1, 0xffffffffL, 0xfffffff8L, 0xfffffffcL,
        0x80000000L, 0x7ffffffcL, 0xfeff0000L, 0xfefe0000L, 0xffff0000L, nextLong(1L << 32))(rng.nextInt(15))
    else
      val (base, len) = regions(rng.nextInt(regions.length))
      val off = rng.nextInt(13) match
        case 0  => 0L
        case 1  => 1L
        case 2  => len - 1
        case 3  => len - 2
        case 4  => len - 4
        case 5  => len - 8
        case 6  => len
        case 7  => len + 1
        case 8  => 4096L - rng.nextInt(8)
        case 9  => -1L - rng.nextInt(8)
        case 10 => len + 4096L + rng.nextInt(64)
        case _  => nextLong(math.max(1L, len))
      (base + off) & 0xffffffffL

  def mappedAddress(): Long =
    val inner = regions.filter(_._2 >= 8)
    if inner.isEmpty then address()
    else
      val (base, len) = inner(rng.nextInt(inner.length))
      base + nextLong(len - 7)

  def value(): Long = rng.nextInt(10) match
    case 0 | 1 | 2 => edgeValues(rng.nextInt(edgeValues.length))
    case 3 | 4 | 5 => address()
    case 6         => rng.nextLong()
    case 7         => rng.nextInt().toLong
    case 8         => rng.nextInt(64).toLong - 8
    case _         => edgeValues(rng.nextInt(edgeValues.length)) + rng.nextInt(3) - 1

  def reg(): Int = if rng.nextInt(40) == 0 then 13 + rng.nextInt(3) else rng.nextInt(13)

  private def minLen(v: Long): Int =
    val i = v.toInt
    if i == 0 then 0
    else if i.toByte.toInt == i then 1
    else if i.toShort.toInt == i then 2
    else if ((i << 8) >> 8) == i then 3
    else 4

  def imm(v: Long): (Long, Int) =
    if rng.nextInt(6) == 0 then (v, rng.nextInt(5)) else (v, minLen(v))

  def immValue(): Long = rng.nextInt(4) match
    case 0 => shiftAmounts(rng.nextInt(shiftAmounts.length))
    case _ => value()

  def layout(): FLayout =
    def bytes(n: Int): Array[Byte] = { val a = new Array[Byte](n); rng.nextBytes(a); a }
    def size(choices: Int*): Int = choices(rng.nextInt(choices.length))
    FLayout(
      ro = bytes(size(0, 0, 1 + rng.nextInt(64), 4096, 4097, 8192)),
      rw = bytes(size(0, 1 + rng.nextInt(64), 4096, 5000)),
      stackSize = size(0, 4096, 4096, 8192, 100, 65536),
      heapPages = size(0, 0, 1, 2),
      args = bytes(size(0, 0, 10, 4096, 5000))
    )

  def useLayout(layout: FLayout): Unit =
    val probe = FProgram(Vector(FInstr(0)), Vector.empty, 4).programBlob(layout)
    regions = InterpretedModule.create(probe) match
      case Right(m) =>
        RecompilerMemory.describe(InterpretedInstance.fromModule(m, layout.args)).regions.toVector.map(r => (r.base, r.len))
      case Left(_) => Vector.empty

  private val nonTerminators: Map[Kind, Vector[Int]] =
    Kind.allOpcodes.filterNot(Kind.isTerminator).groupBy(op => Kind.of(op).get)

  private val bodyKinds: Vector[(Kind, Int)] = Vector(
    Kind.Regs3 -> 30, Kind.Regs2Imm -> 30, Kind.Regs2 -> 10, Kind.RegImm -> 14, Kind.LoadImm64 -> 5,
    Kind.StoreImm -> 4, Kind.StoreImmIndirect -> 4, Kind.Ecalli -> 3, Kind.Argless -> 1
  )
  private val bodyWeight = bodyKinds.map(_._2).sum

  private def pickKind(): Kind =
    var r = rng.nextInt(bodyWeight)
    bodyKinds.find { case (_, w) => r -= w; r < 0 }.get._1

  def someAddress(): Long = if rng.nextInt(5) < 3 then mappedAddress() else address()

  def bodyInstrs(): Vector[FInstr] =
    val in = bodyInstr()
    val baseReg = in.kind match
      case Kind.StoreImmIndirect                          => Some(in.a)
      case Kind.Regs2Imm if in.op >= 120 && in.op <= 130  => Some(in.b)
      case _                                              => None
    baseReg match
      case Some(r) if rng.nextInt(5) < 3 =>
        val target = mappedAddress() - in.x
        Vector(FInstr(51, a = r, x = target, lx = 4), in)
      case _ => Vector(in)

  def bodyInstr(): FInstr =
    val kind = pickKind()
    val ops = nonTerminators(kind)
    val op = ops(rng.nextInt(ops.length))
    kind match
      case Kind.Argless => FInstr(op)
      case Kind.Ecalli =>
        val (x, lx) = imm(rng.nextInt(6) match { case 0 => rng.nextInt(); case 1 => 12; case _ => rng.nextInt(40) })
        FInstr(op, x = x, lx = lx)
      case Kind.LoadImm64 => FInstr(op, a = reg(), x = value(), lx = 8)
      case Kind.StoreImm =>
        val (x, lx) = imm(someAddress()); val (y, ly) = imm(value())
        FInstr(op, x = x, lx = lx, y = y, ly = ly)
      case Kind.StoreImmIndirect =>
        val (x, lx) = imm(if rng.nextBoolean() then rng.nextInt(16).toLong - 8 else immValue())
        val (y, ly) = imm(value())
        FInstr(op, a = reg(), x = x, lx = lx, y = y, ly = ly)
      case Kind.RegImm =>
        val (x, lx) = imm(if op == 51 then value() else someAddress())
        FInstr(op, a = reg(), x = x, lx = lx)
      case Kind.Regs2 => FInstr(op, a = reg(), b = reg())
      case Kind.Regs2Imm =>
        val memOp = op >= 120 && op <= 130
        val (x, lx) = imm(if memOp && rng.nextBoolean() then rng.nextInt(16).toLong - 8 else immValue())
        FInstr(op, a = reg(), b = reg(), x = x, lx = lx)
      case Kind.Regs3 => FInstr(op, a = reg(), b = reg(), c = reg())
      case other => throw new IllegalStateException(s"no body instruction of kind $other")

  def program(maxBlocks: Int = 8, maxBody: Int = 8): FProgram =
    val nBlocks = 1 + rng.nextInt(maxBlocks)
    val nJt = rng.nextInt(7)
    val jtBlocks = Vector.fill(nJt)(rng.nextInt(nBlocks))
    val bodies = Vector.fill(nBlocks)(Vector.fill(rng.nextInt(maxBody + 1))(bodyInstrs()).flatten)
    def blockRef(b: Int): Tgt = Tgt(-(b + 1000))
    def branchTarget(): Tgt = rng.nextInt(14) match
      case 0 => Tgt(-2, 1)
      case 1 => Tgt(-3, 0)
      case 2 => Tgt(-1, rng.nextInt(3).toLong - 2)
      case 3 => Tgt(-4, 0)
      case _ => blockRef(rng.nextInt(nBlocks))
    def djumpAddress(): Long = rng.nextInt(10) match
      case 0 => 0xffff0000L
      case 1 => 0L
      case 2 => (rng.nextInt(nJt + 1) + 1) * 2L + 1
      case 3 => (nJt + 1 + rng.nextInt(3)) * 2L
      case 4 => address()
      case _ => if nJt == 0 then 2L else (rng.nextInt(nJt) + 1) * 2L
    def terminator(): Vector[FInstr] = rng.nextInt(20) match
      case 0 | 1 => Vector(FInstr(0))
      case 2 | 3 => Vector(FInstr(1))
      case 4 | 5 => Vector(FInstr(40, target = Some(branchTarget())))
      case 6 | 7 =>
        val r = rng.nextInt(13)
        val (x, lx) = imm(if rng.nextBoolean() then 0L else rng.nextInt(16).toLong - 8)
        val addr = djumpAddress()
        val (v, lv) = imm(addr - x)
        Vector(FInstr(51, a = r, x = v, lx = math.max(lv, minLen(addr - x))), FInstr(50, a = r, x = x, lx = lx))
      case 8 =>
        val (x, lx) = imm(value())
        Vector(FInstr(80, a = reg(), x = x, lx = lx, target = Some(branchTarget())))
      case 9 =>
        val rb = rng.nextInt(13)
        val (y, ly) = imm(if rng.nextBoolean() then 0L else rng.nextInt(16).toLong - 8)
        val addr = djumpAddress()
        val (v, lv) = imm(addr - y)
        val (x, lx) = imm(value())
        Vector(FInstr(51, a = rb, x = v, lx = math.max(lv, minLen(addr - y))),
          FInstr(180, a = reg(), b = if rng.nextInt(4) == 0 then reg() else rb, x = x, lx = lx, y = y, ly = ly))
      case 10 | 11 | 12 | 13 =>
        val op = 81 + rng.nextInt(10)
        val (x, lx) = imm(value())
        Vector(FInstr(op, a = reg(), x = x, lx = lx, target = Some(branchTarget())))
      case _ =>
        Vector(FInstr(170 + rng.nextInt(6), a = reg(), b = reg(), target = Some(branchTarget())))

    val blocks = bodies.zipWithIndex.map { case (body, i) =>
      if i == nBlocks - 1 && rng.nextInt(3) != 0 then body :+ FInstr(0) else body ++ terminator()
    }
    val leaders = blocks.map(_.length).scanLeft(0)(_ + _)
    val instrs = blocks.flatten
    val n = instrs.length
    val nonLeaders = (0 until n).filterNot(leaders.contains)
    def fix(t: Tgt): Tgt =
      if t.idx <= -1000 then Tgt(leaders(-t.idx - 1000))
      else if t.idx == -2 then Tgt(rng.nextInt(n), 1)
      else if t.idx == -3 then (if nonLeaders.isEmpty then Tgt(0) else Tgt(nonLeaders(rng.nextInt(nonLeaders.length))))
      else if t.idx == -4 then Tgt(n, rng.nextInt(3).toLong)
      else t
    val fixed = instrs.map(in => in.copy(target = in.target.map(fix)))
    val jt = jtBlocks.map { b =>
      rng.nextInt(8) match
        case 0 => fix(Tgt(-2, 1))
        case 1 => fix(Tgt(-3))
        case 2 => Tgt(n, 7)
        case _ => Tgt(leaders(b))
    }
    val z = Vector(0, 1, 2, 3, 4, 4, 4)(rng.nextInt(7))
    FProgram(fixed, jt, z)

  def regs(): Vector[Long] = Vector.fill(13)(value())

  def gas(): Long = rng.nextInt(5) match
    case 0 => nextLong(60)
    case 1 => nextLong(600)
    case 2 => nextLong(6000)
    case _ => 20000L + nextLong(80000)

  def entry(p: FProgram): Tgt = rng.nextInt(20) match
    case 0 => Tgt(rng.nextInt(p.instrs.length))
    case 1 => Tgt(rng.nextInt(p.instrs.length), 1)
    case _ => Tgt(0)

  def fuzzCase(): FCase =
    val l = layout()
    useLayout(l)
    val p = program()
    FCase(p, l, regs(), gas(), entry(p))

object FuzzGen:
  def caseFor(seed: Long): FCase = new FuzzGen(new Random(seed)).fuzzCase()
