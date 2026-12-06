package io.forge.jam.pvm.fuzz

import io.forge.jam.pvm.program.ProgramBlob

final case class FuzzRegression(
    name: String,
    blobHex: String,
    roHex: String,
    rwHex: String,
    stackSize: Int,
    heapPages: Int,
    argsHex: String,
    entryPc: Int,
    gas: Long,
    regs: Vector[Long],
    knownDivergence: Option[String]
):
  def blob: Option[ProgramBlob] =
    ProgramBlob.fromCodeAndJumpTable(
      FuzzProgram.unhex(blobHex),
      roData = FuzzProgram.unhex(roHex),
      rwData = FuzzProgram.unhex(rwHex),
      stackSize = stackSize,
      is64Bit = true,
      heapPages = heapPages
    )

  def run(oracle: FuzzOracle): Verdict =
    oracle.runBlob(blob.getOrElse(throw new IllegalStateException(s"$name: blob does not parse")),
      FuzzProgram.unhex(argsHex), regs, gas, entryPc)

object FuzzRegressions:

  val cases: Vector[FuzzRegression] = Vector(
    FuzzRegression(
      name = "F1 fallthrough off the end of the code panics at the fallthrough",
      blobHex = "0003010101",
      roHex = "", rwHex = "", stackSize = 4096, heapPages = 0, argsHex = "",
      entryPc = 0, gas = 10L, regs = Vector.fill(13)(0L),
      knownDivergence = None
    ),
    FuzzRegression(
      name = "F2 load_imm_jump to a non-block-start still writes its register before panicking",
      blobHex = "00040c50391f00000b000000460700010a",
      roHex = "", rwHex = "", stackSize = 4096, heapPages = 0, argsHex = "",
      entryPc = 0, gas = 121L, regs = Vector.fill(13)(0L),
      knownDivergence = None
    ),
    FuzzRegression(
      name = "F3 non-canonical bitmask padding: gas charged for a block at the end of the code",
      blobHex = "00040933050164579578010129ff",
      roHex = "", rwHex = "", stackSize = 4096, heapPages = 0, argsHex = "",
      entryPc = 0, gas = 100L, regs = Vector.fill(13)(0L),
      knownDivergence = None
    )
  )

  def knownDivergence(blob: ProgramBlob, v: Verdict): Option[String] =
    Known.find(_._2(blob, v)).map(_._1)

  private val Known: Vector[(String, (ProgramBlob, Verdict) => Boolean)] = Vector.empty
