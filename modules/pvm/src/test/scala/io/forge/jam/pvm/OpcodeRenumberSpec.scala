package io.forge.jam.pvm

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import io.forge.jam.pvm.types.ProgramCounter

class OpcodeRenumberSpec extends AnyFlatSpec with Matchers:

  // ---- 1. byte -> Opcode mapping (Opcode.fromByte) --------------------------

  "Opcode.fromByte" should "map the no-arg family to trap/fallthrough/unlikely (0,1,2)" in {
    Opcode.fromByte(0) shouldBe Some(Opcode.Panic) // trap
    Opcode.fromByte(1) shouldBe Some(Opcode.Fallthrough)
    Opcode.fromByte(2) shouldBe Some(Opcode.Unlikely)
  }

  it should "map the full shifted two-register family 100-110" in {
    Opcode.fromByte(100) shouldBe Some(Opcode.MoveReg)
    Opcode.fromByte(101) shouldBe Some(Opcode.CountSetBits64)
    Opcode.fromByte(102) shouldBe Some(Opcode.CountSetBits32)
    Opcode.fromByte(103) shouldBe Some(Opcode.CountLeadingZeroBits64)
    Opcode.fromByte(104) shouldBe Some(Opcode.CountLeadingZeroBits32)
    Opcode.fromByte(105) shouldBe Some(Opcode.CountTrailingZeroBits64)
    Opcode.fromByte(106) shouldBe Some(Opcode.CountTrailingZeroBits32)
    Opcode.fromByte(107) shouldBe Some(Opcode.SignExtend8)
    Opcode.fromByte(108) shouldBe Some(Opcode.SignExtend16)
    Opcode.fromByte(109) shouldBe Some(Opcode.ZeroExtend16)
    Opcode.fromByte(110) shouldBe Some(Opcode.ReverseByte)
  }

  it should "leave byte 111 unmapped (the family now ends at 110)" in {
    Opcode.fromByte(111) shouldBe None
  }

  it should "have no opcode value 101 pointing at a removed Sbrk case" in {
    // There must be no `Opcode` case named Sbrk at all post-removal.
    Opcode.values.map(_.toString) should not contain "Sbrk"
  }

  // ---- 2. executor: Unlikely is a no-op that just advances -------------------

