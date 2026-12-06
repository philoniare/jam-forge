package io.forge.jam.pvm.fuzz

import io.forge.jam.pvm.{InterruptKind, MemoryResult}
import io.forge.jam.pvm.engine.{InterpretedInstance, InterpretedModule}
import io.forge.jam.pvm.native_.PvmRecompiler
import io.forge.jam.pvm.program.ProgramBlob
import io.forge.jam.pvm.recompiler.{RecompilerAbi, RecompilerMemory}
import io.forge.jam.pvm.types.ProgramCounter

import java.lang.foreign.ValueLayout
import java.nio.file.{Files, Path}
import scala.collection.mutable.ArrayBuffer
import spire.math.UInt

final case class HostEvent(id: Long, pc: Long, gas: Long, regs: Vector[Long]):
  override def toString: String =
    s"ecalli($id)@pc=$pc gas=$gas regs=${regs.map(r => "0x" + r.toHexString).mkString("[", ",", "]")}"

final case class Outcome(
    engine: String,
    exit: Int,
    pc: Long,
    faultPage: Long,
    gas: Long,
    regs: Vector[Long],
    memory: Vector[(Long, Array[Byte])],
    hostCalls: Vector[HostEvent],
    error: Option[String]
):
  def exitName: String = Outcome.exitName(exit)
  def summary: String =
    val fault = if exit == PvmRecompiler.EXIT_FAULT then f" faultPage=0x$faultPage%x" else ""
    s"$engine: exit=$exitName pc=$pc gas=$gas$fault hostCalls=${hostCalls.length}" +
      error.map(e => s" ERROR=$e").getOrElse("") +
      s"\n    regs=${regs.map(r => "0x" + r.toHexString).mkString("[", ", ", "]")}"

object Outcome:
  def exitName(e: Int): String = e match
    case PvmRecompiler.EXIT_HALT  => "halt"
    case PvmRecompiler.EXIT_PANIC => "panic"
    case PvmRecompiler.EXIT_OOG   => "oog"
    case PvmRecompiler.EXIT_FAULT => "fault"
    case _                        => "error"

  def failed(engine: String, msg: String): Outcome =
    Outcome(engine, -1, 0L, 0L, 0L, Vector.empty, Vector.empty, Vector.empty, Some(msg))

object HostModel:
  enum Action:
    case Continue, Panic, OutOfGas

  def cost(id: Long): Long = 5L + (id & 7L)

  def apply(id: Long, regs: Array[Long], gas: Long): (Action, Long) =
    val g = gas - cost(id)
    if g < 0 then (Action.OutOfGas, g)
    else if id % 13 == 12 then (Action.Panic, g)
    else
      regs(7) = java.lang.Long.rotateLeft(regs(7) ^ (id * 0x9e3779b97f4a7c15L), 17) + regs(8)
      regs(8) = regs(8) ^ (id << 3)
      (Action.Continue, g)

final case class Verdict(reference: Outcome, others: Vector[Outcome], nativeSkip: Option[String]):
  lazy val diffs: Vector[(String, List[String])] =
    others.map(o => o.engine -> FuzzOracle.diff(reference, o)).filter(_._2.nonEmpty)
  def agrees: Boolean = diffs.isEmpty && reference.error.isEmpty
  def signature: Set[String] =
    val ref = if reference.error.nonEmpty then Set("reference-error") else Set.empty[String]
    ref ++ diffs.flatMap { case (e, ls) => ls.map(l => e + ":" + l.takeWhile(c => c != ' ' && c != '[')) }.toSet
  def report: String =
    val lines = ArrayBuffer(reference.summary) ++ others.map(_.summary)
    nativeSkip.foreach(s => lines += s"native engines skipped: $s")
    diffs.foreach { case (e, ls) => lines += s"DIFF interp vs $e:\n      " + ls.mkString("\n      ") }
    if reference.error.nonEmpty then lines += s"reference interpreter failed: ${reference.error.get}"
    lines.mkString("\n  ")

final class FuzzOracle(rc: Option[PvmRecompiler]):
  private lazy val ctx: Option[PvmRecompiler#ExecContext] = rc.map(_.newContext())
  private val Mask32 = 0xffffffffL

  val nativeSkips: scala.collection.mutable.Map[String, Int] = scala.collection.mutable.Map.empty.withDefaultValue(0)
  val exits: scala.collection.mutable.Map[String, Int] = scala.collection.mutable.Map.empty.withDefaultValue(0)

  var hostCallsSeen: Long = 0L
  var gasUsed: Long = 0L

  def run(c: FCase): Verdict = runBlob(c.blob, c.layout.args, c.regs, c.gas, c.entryPc)

  def runBlob(blob: ProgramBlob, args: Array[Byte], regs: Vector[Long], gas: Long, entryPc: Int): Verdict =
    InterpretedModule.create(blob) match
      case Left(err) =>
        val o = Outcome.failed("interp", s"module rejected: $err").copy(error = None, exit = -2)
        nativeSkips("module-rejected") += 1
        Verdict(o, Vector.empty, Some("module rejected"))
      case Right(module) =>
        val regions =
          try Right(RecompilerMemory.describe(InterpretedInstance.fromModule(module, args)))
          catch case t: Throwable => Left(s"describe threw ${t.getClass.getSimpleName}: ${t.getMessage}")
        val readBack = regions.map(_.regions.map(r => (r.base, r.len.toInt)).toVector).getOrElse(Vector.empty)
        val reference = guard("interp")(runInterpreter("interp", module, args, regs, gas, entryPc, step = false, readBack))
        val step = guard("interp-step")(
          runInterpreter("interp-step", InterpretedModule.create(blob).toOption.get, args, regs, gas, entryPc, step = true, readBack)
        )
        exits(reference.exitName) += 1
        hostCallsSeen += reference.hostCalls.length
        if reference.exit >= 0 then gasUsed += math.max(0L, gas - reference.gas)
        regions match
          case Left(msg) => Verdict(reference, Vector(step, Outcome.failed("native", msg)), None)
          case Right(described) =>
            val (natives, skip) = runNative(module, described, regs, gas, entryPc)
            skip.foreach(s => nativeSkips(s) += 1)
            Verdict(reference, step +: natives, skip)

  private def guard(engine: String)(body: => Outcome): Outcome =
    try body
    catch case t: Throwable => Outcome.failed(engine, s"threw ${t.getClass.getName}: ${t.getMessage}")

  private def runInterpreter(
      name: String,
      module: InterpretedModule,
      args: Array[Byte],
      regs0: Vector[Long],
      gas: Long,
      entryPc: Int,
      step: Boolean,
      readBack: Vector[(Long, Int)]
  ): Outcome =
    val inst = InterpretedInstance.fromModule(module, args, forceStepTracing = step)
    inst.setGas(gas)
    inst.setNextProgramCounter(ProgramCounter(entryPc))
    regs0.zipWithIndex.foreach { case (v, i) => inst.setReg(i, v) }
    val hosts = ArrayBuffer.empty[HostEvent]
    var exit = -2
    var fault = 0L
    var error: Option[String] = None
    def pcNow: Long = inst.programCounter.map(_.toInt.toLong & Mask32).getOrElse(-1L)
    var overridePc = -1L
    var guardSteps = 0L
    while exit == -2 do
      guardSteps += 1
      if guardSteps > 50_000_000L then
        exit = -1; error = Some("interpreter did not terminate")
      else
        inst.run() match
          case Right(InterruptKind.Finished) => exit = PvmRecompiler.EXIT_HALT
          case Right(InterruptKind.Panic)    => exit = PvmRecompiler.EXIT_PANIC
          case Right(InterruptKind.OutOfGas) => exit = PvmRecompiler.EXIT_OOG
          case Right(InterruptKind.Segfault(info)) =>
            exit = PvmRecompiler.EXIT_FAULT
            fault = info.pageAddress.toLong & Mask32
          case Right(InterruptKind.Step) => ()
          case Right(InterruptKind.Ecalli(id)) =>
            val idL = id.toLong & Mask32
            val r = Array.tabulate(13)(inst.reg)
            hosts += HostEvent(idL, pcNow, inst.gas, r.toVector)
            val (act, g) = HostModel(idL, r, inst.gas)
            r.indices.foreach(i => inst.setReg(i, r(i)))
            inst.setGas(g)
            act match
              case HostModel.Action.Continue => ()
              case HostModel.Action.Panic    => exit = PvmRecompiler.EXIT_PANIC; overridePc = pcNow
              case HostModel.Action.OutOfGas => exit = PvmRecompiler.EXIT_OOG; overridePc = pcNow
          case Left(err) =>
            exit = -1; error = Some(s"PvmInternalError: $err")
    val memory = readBack.map { case (base, len) =>
      inst.basicMemory.getMemorySlice(UInt(base.toInt), len) match
        case MemoryResult.Success(bytes) => (base, bytes)
        case other                       => (base, Array.emptyByteArray)
    }
    Outcome(
      name, exit, if overridePc >= 0 then overridePc else pcNow, fault, inst.gas,
      Vector.tabulate(13)(inst.reg), memory, hosts.toVector, error
    )

  private def runNative(
      module: InterpretedModule,
      described: RecompilerMemory.Described,
      regs: Vector[Long],
      gas: Long,
      entryPc: Int
  ): (Vector[Outcome], Option[String]) =
    rc match
      case None => (Vector.empty, Some("no-recompiler"))
      case Some(recompiler) =>
        val blob = module.blob
        if !module.isBlobStructurallyValid then (Vector.empty, Some("invalid-blob"))
        else if RecompilerAbi.markedInstructions(blob.code, blob.bitmask) > RecompilerAbi.MaxNativeInstructions then
          (Vector.empty, Some("too-many-instructions"))
        else
          RecompilerAbi.prepareWithin(blob.code, blob.bitmask, blob.jumpTable, RecompilerAbi.MaxPreparedBlockGas) match
            case None => (Vector.empty, Some("too-costly"))
            case Some(p) =>
              p.byteOffsetToIndex.get(entryPc) match
                case None => (Vector.empty, Some("entry-not-an-instruction"))
                case Some(entryIndex) =>
                  val blk = recompiler.compile(p.opcodes, p.a, p.b, p.c, p.pc, p.imm, p.imm2, p.blockGas, p.jumpTable, p.codeLen)
                  try
                    if !blk.isValid then (Vector.empty, Some("compile-rejected"))
                    else
                      val flat = guard("native-flat")(runFlat(recompiler, blk, described, regs, gas, entryIndex))
                      val live = guard("native-live")(runLive(recompiler, blk, described, regs, gas, entryIndex))
                      (Vector(flat, live), None)
                  finally blk.close()

  private def nativeHandler(
      events: ArrayBuffer[HostEvent],
      live: () => PvmRecompiler#LiveExecution
  ): PvmRecompiler.HostCallHandler =
    (hostCallId: Long, pc: Int) =>
      val l = live()
      val rs = l.regsSegment()
      val gc = l.gasSegment()
      val r = Array.tabulate(13)(i => rs.getAtIndex(ValueLayout.JAVA_LONG, i.toLong))
      val gas = gc.get(ValueLayout.JAVA_LONG, 0L)
      val id = hostCallId & Mask32
      events += HostEvent(id, pc.toLong & Mask32, gas, r.toVector)
      val (act, g) = HostModel(id, r, gas)
      r.indices.foreach(i => rs.setAtIndex(ValueLayout.JAVA_LONG, i.toLong, r(i)))
      gc.set(ValueLayout.JAVA_LONG, 0L, g)
      act match
        case HostModel.Action.Continue => PvmRecompiler.HOST_CONTINUE
        case HostModel.Action.Panic    => PvmRecompiler.HOST_PANIC
        case HostModel.Action.OutOfGas => PvmRecompiler.HOST_OOG

  private def nativeOutcome(
      name: String,
      out: PvmRecompiler.ExecResult,
      regs: Array[Long],
      described: RecompilerMemory.Described,
      backing: Array[Byte],
      events: ArrayBuffer[HostEvent]
  ): Outcome =
    val memory = described.regions.toVector.map { r =>
      (r.base, java.util.Arrays.copyOfRange(backing, r.bufOffset.toInt, (r.bufOffset + r.len).toInt))
    }
    Outcome(name, out.exit, out.pc, out.faultPage, out.gasRemaining, regs.toVector, memory, events.toVector, None)

  private def runFlat(
      recompiler: PvmRecompiler,
      blk: PvmRecompiler#Block,
      described: RecompilerMemory.Described,
      regs0: Vector[Long],
      gas: Long,
      entryIndex: Int
  ): Outcome =
    val regs = regs0.toArray
    val backing = described.backing.clone()
    val regions = described.regions.map(r => new PvmRecompiler.Region(r.base, r.len, r.base, r.writable))
    val events = ArrayBuffer.empty[HostEvent]
    var liveRef: PvmRecompiler#LiveExecution = null
    val handler = nativeHandler(events, () => liveRef)
    val c = ctx.get
    val live0 = c.tryBegin(blk, regs, gas, regions, backing, described.pageShift, entryIndex, handler)
    val live = if live0 != null then live0 else recompiler.beginOnce(blk, regs, gas, regions, backing, described.pageShift, entryIndex, handler)
    liveRef = live
    val out =
      try live.run()
      finally live.close()
    nativeOutcome("native-flat", out, regs, described, backing, events)

  private def runLive(
      recompiler: PvmRecompiler,
      blk: PvmRecompiler#Block,
      described: RecompilerMemory.Described,
      regs0: Vector[Long],
      gas: Long,
      entryIndex: Int
  ): Outcome =
    val regs = regs0.toArray
    val backing = described.backing.clone()
    val regions = described.regions.map(r => new PvmRecompiler.Region(r.base, r.len, r.bufOffset, r.writable))
    val events = ArrayBuffer.empty[HostEvent]
    var liveRef: PvmRecompiler#LiveExecution = null
    val handler = nativeHandler(events, () => liveRef)
    val live = recompiler.executeLive(blk, regs, gas, regions, backing, described.pageShift, entryIndex, handler)
    liveRef = live
    val out =
      try live.run()
      finally live.close()
    nativeOutcome("native-live", out, regs, described, backing, events)

object FuzzOracle:
  def libPath: Option[Path] =
    Option(System.getProperty("jam.pvm.recompiler.lib")).map(Path.of(_)).filter(Files.exists(_))

  def nativeSupported: Boolean =
    val arch = System.getProperty("os.arch", "").toLowerCase
    (arch == "aarch64" || arch == "arm64" || arch == "amd64" || arch == "x86_64") && libPath.isDefined

  def diff(a: Outcome, b: Outcome): List[String] =
    val out = ArrayBuffer.empty[String]
    if b.error.nonEmpty then out += s"error ${b.error.get}"
    if a.exit != b.exit then out += s"exit ${a.exitName} vs ${b.exitName}"
    if a.pc != b.pc then out += s"pc ${a.pc} vs ${b.pc}"
    if a.exit == PvmRecompiler.EXIT_FAULT && b.exit == PvmRecompiler.EXIT_FAULT && a.faultPage != b.faultPage then
      out += f"faultPage 0x${a.faultPage}%x vs 0x${b.faultPage}%x"
    if a.gas != b.gas then out += s"gas ${a.gas} vs ${b.gas}"
    if b.error.isEmpty then
      a.regs.indices.foreach { i =>
        if i < b.regs.length && a.regs(i) != b.regs(i) then
          out += f"reg[$i] 0x${a.regs(i)}%x vs 0x${b.regs(i)}%x"
      }
      a.memory.zip(b.memory).foreach { case ((base, x), (_, y)) =>
        if !java.util.Arrays.equals(x, y) then
          val i = (0 until math.min(x.length, y.length)).find(k => x(k) != y(k)).getOrElse(math.min(x.length, y.length))
          val xv = if i < x.length then f"${x(i) & 0xff}%02x" else "--"
          val yv = if i < y.length then f"${y(i) & 0xff}%02x" else "--"
          out += f"mem[0x${base + i}%x] $xv vs $yv (region 0x$base%x, len ${x.length} vs ${y.length})"
      }
      if a.hostCalls.length != b.hostCalls.length then
        out += s"hostCalls count ${a.hostCalls.length} vs ${b.hostCalls.length}"
      a.hostCalls.zip(b.hostCalls).zipWithIndex.find { case ((x, y), _) => x != y }.foreach { case ((x, y), i) =>
        out += s"hostCall[$i] $x vs $y"
      }
    out.toList
