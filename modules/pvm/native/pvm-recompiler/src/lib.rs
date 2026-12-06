// Both emitters build on every host; the one for another ISA is unused there (but for the shared block analysis).
#[cfg_attr(not(target_arch = "aarch64"), allow(dead_code))]
mod aarch64;
mod execmem;
#[cfg_attr(not(target_arch = "x86_64"), allow(dead_code))]
mod x86_64;

use execmem::ExecMem;

#[repr(C)]
#[derive(Clone, Copy, Debug)]
pub struct RawInstr {
    pub opcode: u32,
    pub a: u32,
    pub b: u32,
    pub c: u32,
    pub pc: u32,
    pub imm: i64,
    pub imm2: i64,
    pub block_gas: i64,
}

#[repr(C)]
#[derive(Clone, Copy, Debug)]
pub struct Region {
    pub base: u32,
    pub len: u32,
    pub buf_offset: u32,
    /// 1 = ReadWrite, 0 = ReadOnly. Loads succeed against either; stores
    /// require this to be 1 (matches `PageAccess.isWritable`, PageMap.scala).
    pub writable: u32,
}

#[repr(C)]
#[derive(Clone, Copy, Debug, Default)]
pub struct ExecOut {
    pub pc: u32,
    pub fault_page: u32,
}

pub const OP_PANIC: u32 = 0; // basic-block terminator -> PANIC exit
pub const OP_FALLTHROUGH: u32 = 1; // no-op block terminator; falls through to the next instruction
pub const OP_UNLIKELY: u32 = 2;
pub const OP_ECALLI: u32 = 10;
pub const OP_LOAD_IMM64: u32 = 20; // reg[a] = imm
pub const OP_JUMP: u32 = 40; // pc = imm (instruction index)
pub const OP_JUMP_INDIRECT: u32 = 50; // indirect: target = (reg[a]+imm) & 0xFFFFFFFF
pub const OP_LOAD_IMM: u32 = 51; // reg[a] = imm (32-bit imm, sign-extended)
pub const OP_LOAD_U64: u32 = 58; // reg[a] = load 8 bytes at absolute address imm & 0xFFFFFFFF
pub const OP_STORE_U64: u32 = 62; // store reg[a] (8 bytes) at absolute address imm & 0xFFFFFFFF
pub const OP_BRANCH_EQ_IMM: u32 = 81; // if reg[a] == imm then pc = imm2
pub const OP_BRANCH_NE_IMM: u32 = 82; // if reg[a] != imm then pc = imm2
pub const OP_BRANCH_LT_U_IMM: u32 = 83; // if reg[a] <u imm then pc = imm2
pub const OP_BRANCH_LE_U_IMM: u32 = 84; // if reg[a] <=u imm then pc = imm2
pub const OP_BRANCH_GE_U_IMM: u32 = 85; // if reg[a] >=u imm then pc = imm2
pub const OP_BRANCH_GT_U_IMM: u32 = 86; // if reg[a] >u imm then pc = imm2
pub const OP_BRANCH_LT_S_IMM: u32 = 87; // if reg[a] <s imm then pc = imm2
pub const OP_BRANCH_LE_S_IMM: u32 = 88; // if reg[a] <=s imm then pc = imm2
pub const OP_BRANCH_GE_S_IMM: u32 = 89; // if reg[a] >=s imm then pc = imm2
pub const OP_BRANCH_GT_S_IMM: u32 = 90; // if reg[a] >s imm then pc = imm2
pub const OP_MOVE_REG: u32 = 100; // reg[a] = reg[b]
pub const OP_STORE_INDIRECT_U8: u32 = 120;
pub const OP_STORE_INDIRECT_U16: u32 = 121;
pub const OP_STORE_INDIRECT_U32: u32 = 122;
pub const OP_STORE_INDIRECT_U64: u32 = 123;
pub const OP_LOAD_INDIRECT_U8: u32 = 124;
pub const OP_LOAD_INDIRECT_I8: u32 = 125;
pub const OP_LOAD_INDIRECT_U16: u32 = 126;
pub const OP_LOAD_INDIRECT_I16: u32 = 127;
pub const OP_LOAD_INDIRECT_U32: u32 = 128;
pub const OP_LOAD_INDIRECT_I32: u32 = 129;
pub const OP_LOAD_INDIRECT_U64: u32 = 130;
pub const OP_ADD_IMM32: u32 = 131; // reg[a] = sign_extend32(reg[b] as i32 + imm as i32)
pub const OP_AND_IMM: u32 = 132; // reg[a] = reg[b] & imm (full 64-bit, imm sign-extended)
pub const OP_XOR_IMM: u32 = 133; // reg[a] = reg[b] ^ imm (full 64-bit, imm sign-extended)
pub const OP_OR_IMM: u32 = 134; // reg[a] = reg[b] | imm (full 64-bit, imm sign-extended)
pub const OP_MUL_IMM32: u32 = 135; // reg[a] = sign_extend32((reg[b] as i32).wrapping_mul(imm as i32))
pub const OP_SET_LT_U_IMM: u32 = 136; // reg[a] = (reg[b] <u imm) ? 1 : 0
pub const OP_SET_LT_S_IMM: u32 = 137; // reg[a] = (reg[b] <s imm) ? 1 : 0
pub const OP_SHIFT_LOGICAL_LEFT_IMM32: u32 = 138; // reg[a] = sign_extend32((reg[b] as i32) << (imm & 31))
pub const OP_SHIFT_LOGICAL_RIGHT_IMM32: u32 = 139; // reg[a] = sign_extend32((reg[b] as u32) >> (imm & 31))
pub const OP_SHIFT_ARITH_RIGHT_IMM32: u32 = 140; // reg[a] = sign_extend32((reg[b] as i32) >> (imm & 31))
pub const OP_NEGATE_AND_ADD_IMM32: u32 = 141; // reg[a] = sign_extend32((imm as i32).wrapping_sub(reg[b] as i32)) -- imm MINUS reg
pub const OP_SET_GT_U_IMM: u32 = 142; // reg[a] = (reg[b] >u imm) ? 1 : 0
pub const OP_SET_GT_S_IMM: u32 = 143; // reg[a] = (reg[b] >s imm) ? 1 : 0
pub const OP_SHIFT_LOGICAL_LEFT_IMM_ALT32: u32 = 144; // reg[a] = sign_extend32((imm as i32) << (reg[b] & 31))
pub const OP_SHIFT_LOGICAL_RIGHT_IMM_ALT32: u32 = 145; // reg[a] = sign_extend32((imm as u32) >> (reg[b] & 31))
pub const OP_SHIFT_ARITH_RIGHT_IMM_ALT32: u32 = 146; // reg[a] = sign_extend32((imm as i32) >> (reg[b] & 31))
pub const OP_ADD_IMM64: u32 = 149; // reg[a] = reg[b] + imm      (wrapping)
pub const OP_MUL_IMM64: u32 = 150; // reg[a] = reg[b] * imm      (wrapping, full 64-bit)
pub const OP_SHIFT_LOGICAL_LEFT_IMM64: u32 = 151; // reg[a] = reg[b] << (imm & 63)
pub const OP_SHIFT_LOGICAL_RIGHT_IMM64: u32 = 152; // reg[a] = reg[b] >>u (imm & 63)
pub const OP_SHIFT_ARITH_RIGHT_IMM64: u32 = 153; // reg[a] = reg[b] >>s (imm & 63)
pub const OP_SHIFT_LOGICAL_LEFT_IMM_ALT64: u32 = 155; // reg[a] = imm << (reg[b] & 63)
pub const OP_SHIFT_LOGICAL_RIGHT_IMM_ALT64: u32 = 156; // reg[a] = imm >>u (reg[b] & 63)
pub const OP_SHIFT_ARITH_RIGHT_IMM_ALT64: u32 = 157; // reg[a] = imm >>s (reg[b] & 63)
pub const OP_ROTATE_RIGHT_IMM64: u32 = 158; // reg[a] = rotr64(reg[b], imm & 63)
pub const OP_ROTATE_RIGHT_IMM_ALT64: u32 = 159; // reg[a] = rotr64(imm, reg[b] & 63)
pub const OP_NEGATE_AND_ADD_IMM64: u32 = 154; // reg[a] = imm.wrapping_sub(reg[b]) -- imm MINUS reg, full 64-bit
pub const OP_ROTATE_RIGHT_IMM32: u32 = 160; // reg[a] = sign_extend32(rotr32(reg[b] as i32, imm & 31))
pub const OP_ROTATE_RIGHT_IMM_ALT32: u32 = 161; // reg[a] = sign_extend32(rotr32(imm as i32, reg[b] & 31))
pub const OP_BRANCH_EQ: u32 = 170; // if reg[a] == reg[b] then pc = imm
pub const OP_BRANCH_NE: u32 = 171; // if reg[a] != reg[b] then pc = imm
pub const OP_BRANCH_LT_U: u32 = 172; // if reg[a] <u reg[b] then pc = imm
pub const OP_BRANCH_LT_S: u32 = 173; // if reg[a] <s reg[b] then pc = imm
pub const OP_BRANCH_GE_U: u32 = 174; // if reg[a] >=u reg[b] then pc = imm
pub const OP_BRANCH_GE_S: u32 = 175; // if reg[a] >=s reg[b] then pc = imm
pub const OP_ADD32: u32 = 190; // reg[a] = sign_extend32(reg[b] as i32 + reg[c] as i32)
pub const OP_SUB32: u32 = 191; // reg[a] = sign_extend32(reg[b] as i32 - reg[c] as i32)
pub const OP_MUL32: u32 = 192; // reg[a] = sign_extend32(reg[b] as i32 * reg[c] as i32)
pub const OP_ADD64: u32 = 200; // reg[a] = reg[b] + reg[c]      (wrapping)
pub const OP_SUB64: u32 = 201; // reg[a] = reg[b] - reg[c]      (wrapping)
pub const OP_MUL64: u32 = 202; // reg[a] = reg[b] * reg[c]      (wrapping)
pub const OP_SHIFT_LOGICAL_LEFT32: u32 = 197; // reg[a] = sign_extend32((reg[b] as i32) << (reg[c] & 31))
pub const OP_SHIFT_LOGICAL_RIGHT32: u32 = 198; // reg[a] = sign_extend32((reg[b] as u32) >> (reg[c] & 31))
pub const OP_SHIFT_ARITH_RIGHT32: u32 = 199; // reg[a] = sign_extend32((reg[b] as i32) >> (reg[c] & 31))
pub const OP_SHIFT_LOGICAL_LEFT64: u32 = 207; // reg[a] = reg[b] << (reg[c] & 63)
pub const OP_SHIFT_LOGICAL_RIGHT64: u32 = 208; // reg[a] = reg[b] >>u (reg[c] & 63)
pub const OP_SHIFT_ARITH_RIGHT64: u32 = 209; // reg[a] = reg[b] >>s (reg[c] & 63)
pub const OP_AND: u32 = 210; // reg[a] = reg[b] & reg[c]
pub const OP_XOR: u32 = 211; // reg[a] = reg[b] ^ reg[c]
pub const OP_OR: u32 = 212; // reg[a] = reg[b] | reg[c]
pub const OP_SET_LT_U: u32 = 216; // reg[a] = (reg[b] <u reg[c]) ? 1 : 0
pub const OP_SET_LT_S: u32 = 217; // reg[a] = (reg[b] <s reg[c]) ? 1 : 0
pub const OP_CMOV_IF_NOT_ZERO: u32 = 219; // if reg[c] != 0 then reg[a] = reg[b]
pub const OP_ROTATE_LEFT64: u32 = 220; // reg[a] = rotl64(reg[b], reg[c] & 63)
pub const OP_ROTATE_LEFT32: u32 = 221; // reg[a] = sign_extend32(rotl32(reg[b] as i32, reg[c] & 31))
pub const OP_ROTATE_RIGHT64: u32 = 222; // reg[a] = rotr64(reg[b], reg[c] & 63)
pub const OP_ROTATE_RIGHT32: u32 = 223; // reg[a] = sign_extend32(rotr32(reg[b] as i32, reg[c] & 31))
pub const OP_CMOV_IF_ZERO_IMM: u32 = 147; // if reg[b] == 0 then reg[a] = imm  (else reg[a] unchanged)
pub const OP_CMOV_IF_NOT_ZERO_IMM: u32 = 148; // if reg[b] != 0 then reg[a] = imm  (else reg[a] unchanged)
pub const OP_CMOV_IF_ZERO: u32 = 218; // if reg[c] == 0 then reg[a] = reg[b]  (else reg[a] unchanged)
pub const OP_AND_INVERTED: u32 = 224; // reg[a] = reg[b] & !reg[c]
pub const OP_OR_INVERTED: u32 = 225; // reg[a] = reg[b] | !reg[c]
pub const OP_XNOR: u32 = 226; // reg[a] = !(reg[b] ^ reg[c])
pub const OP_MAXIMUM: u32 = 227; // reg[a] = max_signed(reg[b], reg[c])
pub const OP_MAXIMUM_UNSIGNED: u32 = 228; // reg[a] = max_unsigned(reg[b], reg[c])
pub const OP_MINIMUM: u32 = 229; // reg[a] = min_signed(reg[b], reg[c])
pub const OP_MINIMUM_UNSIGNED: u32 = 230; // reg[a] = min_unsigned(reg[b], reg[c])
pub const OP_DIV_U32: u32 = 193;
pub const OP_DIV_S32: u32 = 194;
pub const OP_REM_U32: u32 = 195;
pub const OP_REM_S32: u32 = 196;
pub const OP_DIV_U64: u32 = 203;
pub const OP_DIV_S64: u32 = 204;
pub const OP_REM_U64: u32 = 205;
pub const OP_REM_S64: u32 = 206;
pub const OP_MUL_UPPER_SS: u32 = 213;
pub const OP_MUL_UPPER_UU: u32 = 214;
pub const OP_MUL_UPPER_SU: u32 = 215;

// ---- Phase 2D (batch D): unary / bit ops (regs2: a=dst, b=src) ----
pub const OP_COUNT_SET_BITS64: u32 = 101; // reg[a] = popcount64(reg[b])
pub const OP_COUNT_SET_BITS32: u32 = 102; // reg[a] = sign_extend32(popcount32(reg[b] as i32))
pub const OP_COUNT_LEADING_ZERO_BITS64: u32 = 103; // reg[a] = clz64(reg[b])  (0 -> 64)
pub const OP_COUNT_LEADING_ZERO_BITS32: u32 = 104; // reg[a] = sign_extend32(clz32(reg[b] as i32))  (0 -> 32)
pub const OP_COUNT_TRAILING_ZERO_BITS64: u32 = 105; // reg[a] = ctz64(reg[b])  (0 -> 64)
pub const OP_COUNT_TRAILING_ZERO_BITS32: u32 = 106; // reg[a] = sign_extend32(ctz32(reg[b] as i32))  (0 -> 32)
pub const OP_SIGN_EXTEND8: u32 = 107; // reg[a] = sign_extend64(reg[b] as i8)
pub const OP_SIGN_EXTEND16: u32 = 108; // reg[a] = sign_extend64(reg[b] as i16)
pub const OP_ZERO_EXTEND16: u32 = 109; // reg[a] = reg[b] & 0xFFFF  (zero-extended, no sign extension)
pub const OP_REVERSE_BYTE: u32 = 110; // reg[a] = byte_swap64(reg[b])  (full 64-bit byte reversal, NOT bit-reversal)
pub const OP_LOAD_IMM_AND_JUMP: u32 = 80;
pub const OP_LOAD_IMM_AND_JUMP_INDIRECT: u32 = 180;
pub const OP_LOAD_U8: u32 = 52;
pub const OP_LOAD_I8: u32 = 53;
pub const OP_LOAD_U16: u32 = 54;
pub const OP_LOAD_I16: u32 = 55;
pub const OP_LOAD_U32: u32 = 56;
pub const OP_LOAD_I32: u32 = 57;
pub const OP_STORE_U8: u32 = 59;
pub const OP_STORE_U16: u32 = 60;
pub const OP_STORE_U32: u32 = 61;
pub const OP_STORE_IMM_U8: u32 = 30;
pub const OP_STORE_IMM_U16: u32 = 31;
pub const OP_STORE_IMM_U32: u32 = 32;
pub const OP_STORE_IMM_U64: u32 = 33;
pub const OP_STORE_IMM_INDIRECT_U8: u32 = 70;
pub const OP_STORE_IMM_INDIRECT_U16: u32 = 71;
pub const OP_STORE_IMM_INDIRECT_U32: u32 = 72;
pub const OP_STORE_IMM_INDIRECT_U64: u32 = 73;

/// Indirect-jump sentinel: `JumpIndirect reg, offset` where `reg[a]+offset`
/// equals this value halts the program cleanly (EXIT_HALT). Mirrors the PVM
/// whole-program return address (2^32 - 2^16).
pub const DJUMP_HALT: u64 = 0xFFFF_0000;

pub const INVALID_TARGET: u32 = u32::MAX;

// Exit codes returned by execute. Must match the Scala differential mapping.
pub const EXIT_HALT: u32 = 0; // clean exit (djump to the halt sentinel)
pub const EXIT_PANIC: u32 = 1; // trap, or djump to a non-jump-table target
pub const EXIT_OOG: u32 = 2;
pub const EXIT_FAULT: u32 = 3; // memory access out of the guest region
pub const HOST_CONTINUE: i64 = 0;
pub const HOST_PANIC: i64 = 1;
pub const HOST_OOG: i64 = 2;
pub const HOST_OOG_NEXT: i64 = 3;
pub struct CompiledBlock {
    mem: ExecMem,
    instruction_count: u32,
    #[allow(dead_code)] // kept alive for its address, never read from Rust after compile
    jump_table: Box<[u32]>,
    #[allow(dead_code)] // kept alive for its address, never read from Rust after compile
    entry_offsets: Box<[u32]>,
}

/// The abstract op the backend emitter consumes (decoupled from the FFI struct).
#[derive(Clone, Copy, Debug)]
pub enum Op {
    LoadImm64 { dst: u8, imm: u64 },
    AddImm64 { dst: u8, src: u8, imm: u64 },
    Add { dst: u8, src: u8, src2: u8 },
    Sub { dst: u8, src: u8, src2: u8 },
    Mul { dst: u8, src: u8, src2: u8 },
    /// reg[dst] = load `width` bytes at (reg[src]+imm)&0xFFFFFFFF, zero- or
    /// sign-extended per `signed`; fault if [addr, addr+width) is OOB.
    Load { dst: u8, src: u8, imm: u64, width: u8, signed: bool },
    /// store the low `width` bytes of reg[dst] at (reg[src]+imm)&0xFFFFFFFF;
    /// fault if OOB.
    Store { dst: u8, src: u8, imm: u64, width: u8 },
    /// Basic-block terminator: end execution with EXIT_PANIC.
    Trap,
    Ecalli { host_id: u64 },
    Unlikely,
    /// No-op basic-block terminator: falls through to the next instruction
    Fallthrough,
    /// Unconditional jump to instruction index `target`.
    Jump { target: u32 },
    /// if reg[src] == reg[src2] then jump to `target`, else fall through.
    BranchEq { src: u8, src2: u8, target: u32 },
    /// if reg[src] != reg[src2] then jump to `target`, else fall through.
    BranchNe { src: u8, src2: u8, target: u32 },
    /// if reg[src] == imm then jump to `target`, else fall through.
    BranchEqImm { src: u8, imm: u64, target: u32 },
    /// if reg[src] != imm then jump to `target`, else fall through.
    BranchNeImm { src: u8, imm: u64, target: u32 },
    Djump { src: u8, imm: u64 },
    LoadImm32 { dst: u8, imm: u32 },
    /// reg[dst] = load 8 bytes at ABSOLUTE address (imm & 0xFFFFFFFF)
    LoadAbs64 { dst: u8, imm: u64 },
    /// store the low 8 bytes of reg[src] at ABSOLUTE address
    StoreAbs64 { src: u8, imm: u64 },
    /// reg[dst] = reg[src] (raw 64-bit copy, Opcode.MoveReg).
    MoveReg { dst: u8, src: u8 },
    /// reg[dst] = sign_extend32((reg[src] as i32).wrapping_add(imm as i32))
    AddImm32 { dst: u8, src: u8, imm: u32 },
    /// reg[dst] = reg[src] << (imm & 63) (Opcode.ShiftLogicalLeftImm64).
    Shl64Imm { dst: u8, src: u8, imm: u64 },
    /// reg[dst] = reg[src] & reg[src2] (Opcode.And).
    And { dst: u8, src: u8, src2: u8 },
    /// reg[dst] = reg[src] | reg[src2] (Opcode.Or).
    Or { dst: u8, src: u8, src2: u8 },
    /// if reg[src2] != 0 then reg[dst] = reg[src]
    CmovIfNotZero { dst: u8, src: u8, src2: u8 },
    BranchCmpImm { src: u8, imm: u64, target: u32, cond: CmpCond },
    BranchCmp { src: u8, src2: u8, target: u32, cond: CmpCond },
    SetCmpImm { dst: u8, src: u8, imm: u64, cond: CmpCond },
    SetCmp { dst: u8, src: u8, src2: u8, cond: CmpCond },
    ShiftRotateImm { dst: u8, src: u8, imm: u64, kind: ShiftKind, width: Width },
    ShiftRotateImmAlt { dst: u8, src: u8, imm: u64, kind: ShiftKind, width: Width },
    ShiftRotateReg { dst: u8, src: u8, src2: u8, kind: ShiftKind, width: Width },
    AluReg { dst: u8, src: u8, src2: u8, kind: AluKind, width: Width },
    AluImm { dst: u8, src: u8, imm: u64, kind: AluKind, width: Width },
    NegateAndAddImm { dst: u8, src: u8, imm: u64, width: Width },
    CountSetBits { dst: u8, src: u8, width: Width },
    CountLeadingZeroBits { dst: u8, src: u8, width: Width },
    CountTrailingZeroBits { dst: u8, src: u8, width: Width },
    SignExtend8 { dst: u8, src: u8 },
    SignExtend16 { dst: u8, src: u8 },
    ZeroExtend16 { dst: u8, src: u8 },
    ReverseByte { dst: u8, src: u8 },
    InvertedLogical { dst: u8, src: u8, src2: u8, kind: InvLogicalKind },
    MinMax { dst: u8, src: u8, src2: u8, kind: MinMaxKind },
    CmovIfZero { dst: u8, src: u8, src2: u8 },
    CmovImm { dst: u8, src: u8, imm: u64, zero_taken: bool },
    Div { dst: u8, src: u8, src2: u8, width: Width, signed: bool },
    Rem { dst: u8, src: u8, src2: u8, width: Width, signed: bool },
    MulUpper { dst: u8, src: u8, src2: u8, kind: MulUpperKind },
    LoadImmAndJump { dst: u8, imm: u32, target: u32 },
    LoadImmAndJumpIndirect { dst: u8, base: u8, imm: u32, offset: u64 },
    LoadAbs { dst: u8, imm: u64, width: u8, signed: bool },
    StoreAbs { src: u8, imm: u64, width: u8 },
    StoreImmAbs { imm_addr: u64, value: u64, width: u8 },
    StoreImmIndirect { base: u8, offset: u64, value: u64, width: u8 },
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum MulUpperKind {
    SignedSigned,
    UnsignedUnsigned,
    SignedUnsigned,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum AluKind {
    Add,
    Sub,
    Mul,
    And,
    Or,
    Xor,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum InvLogicalKind {
    AndNot,
    OrNot,
    Xnor,
}


#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum MinMaxKind {
    MaxSigned,
    MaxUnsigned,
    MinSigned,
    MinUnsigned,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum CmpCond {
    LtU,
    LeU,
    GeU,
    GtU,
    LtS,
    LeS,
    GeS,
    GtS,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum ShiftKind {
    Shl,
    ShrLogical,
    ShrArith,
    RotateLeft,
    RotateRight,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Width {
    W32,
    W64,
}

impl Op {
    /// True if this op ends a basic block (control leaves sequentially here).
    pub fn is_terminator(&self) -> bool {
        matches!(
            self,
            Op::Trap
                | Op::Fallthrough
                | Op::Jump { .. }
                | Op::BranchEq { .. }
                | Op::BranchNe { .. }
                | Op::BranchEqImm { .. }
                | Op::BranchNeImm { .. }
                | Op::Djump { .. }
                | Op::BranchCmpImm { .. }
                | Op::BranchCmp { .. }
                | Op::LoadImmAndJump { .. }
                | Op::LoadImmAndJumpIndirect { .. }
        )
    }
    /// True if this op can end the run (fault, panic, halt, out of gas, a host call): the only ops for which the
    /// emitted code has to know its own pc.
    pub fn may_exit(&self) -> bool {
        matches!(
            self,
            Op::Load { .. }
                | Op::Store { .. }
                | Op::LoadAbs64 { .. }
                | Op::StoreAbs64 { .. }
                | Op::LoadAbs { .. }
                | Op::StoreAbs { .. }
                | Op::StoreImmAbs { .. }
                | Op::StoreImmIndirect { .. }
                | Op::Trap
                | Op::Ecalli { .. }
                | Op::Fallthrough
                | Op::Djump { .. }
                | Op::LoadImmAndJumpIndirect { .. }
                | Op::LoadImmAndJump { target: INVALID_TARGET, .. }
        )
    }
    /// The branch/jump target instruction index, if any.
    pub fn target(&self) -> Option<u32> {
        match self {
            Op::Jump { target }
            | Op::BranchEq { target, .. }
            | Op::BranchNe { target, .. }
            | Op::BranchEqImm { target, .. }
            | Op::BranchNeImm { target, .. }
            | Op::BranchCmpImm { target, .. }
            | Op::BranchCmp { target, .. } => Some(*target),
            Op::LoadImmAndJump { target, .. } if *target != INVALID_TARGET => Some(*target),
            _ => None,
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum EmitError {
    TooLarge { emitted: usize },
    Assembler,
}

/// A code-emitting backend for one host ISA. Registers are addressed as byte
/// offsets into the caller's `[u64; 13]` register file (skeleton ABI).
pub trait Backend {
    /// Emit machine code for a whole program: a sequence of ops decomposed into
    /// basic blocks, with per-block gas charged at each block's entry (returning
    /// `EXIT_OOG` when insufficient), static jumps/branches resolved to code
    /// offsets, `Trap` returning `EXIT_PANIC`, and memory faults `EXIT_FAULT`.
    /// The op index is the instruction "pc" that jumps/branches target.
    /// `jump_table` 
    fn emit_program(
        &self,
        ops: &[Op],
        pcs: &[u32],
        block_gas: &[i64],
        jump_table: &[u32],
        jump_table_ptr: *const u32,
        entry_offsets_ptr: *const u32,
        code_len: u32,
        max_code_bytes: usize,
    ) -> Result<(Vec<u8>, u32, Vec<u32>), EmitError>;
}

/// Decode the FFI instruction array 1:1 into ops (targets are instruction
/// indices). Returns None on an unsupported opcode (caller deopts).
fn decode(instrs: &[RawInstr]) -> Option<Vec<Op>> {
    let mut ops = Vec::with_capacity(instrs.len());
    for ins in instrs {
        match ins.opcode {
            OP_PANIC => ops.push(Op::Trap),
            OP_ECALLI => ops.push(Op::Ecalli { host_id: ins.imm as u64 }),
            OP_UNLIKELY => ops.push(Op::Unlikely),
            OP_LOAD_IMM64 => ops.push(Op::LoadImm64 { dst: ins.a as u8, imm: ins.imm as u64 }),
            OP_ADD_IMM64 => ops.push(Op::AddImm64 {
                dst: ins.a as u8,
                src: ins.b as u8,
                imm: ins.imm as u64,
            }),
            OP_ADD64 => ops.push(Op::Add { dst: ins.a as u8, src: ins.b as u8, src2: ins.c as u8 }),
            OP_SUB64 => ops.push(Op::Sub { dst: ins.a as u8, src: ins.b as u8, src2: ins.c as u8 }),
            OP_MUL64 => ops.push(Op::Mul { dst: ins.a as u8, src: ins.b as u8, src2: ins.c as u8 }),
            OP_LOAD_INDIRECT_U64 => ops.push(Op::Load { dst: ins.a as u8, src: ins.b as u8, imm: ins.imm as u64, width: 8, signed: false }),
            OP_LOAD_INDIRECT_U8 => ops.push(Op::Load { dst: ins.a as u8, src: ins.b as u8, imm: ins.imm as u64, width: 1, signed: false }),
            OP_LOAD_INDIRECT_U16 => ops.push(Op::Load { dst: ins.a as u8, src: ins.b as u8, imm: ins.imm as u64, width: 2, signed: false }),
            OP_LOAD_INDIRECT_U32 => ops.push(Op::Load { dst: ins.a as u8, src: ins.b as u8, imm: ins.imm as u64, width: 4, signed: false }),
            OP_LOAD_INDIRECT_I8 => ops.push(Op::Load { dst: ins.a as u8, src: ins.b as u8, imm: ins.imm as u64, width: 1, signed: true }),
            OP_LOAD_INDIRECT_I16 => ops.push(Op::Load { dst: ins.a as u8, src: ins.b as u8, imm: ins.imm as u64, width: 2, signed: true }),
            OP_LOAD_INDIRECT_I32 => ops.push(Op::Load { dst: ins.a as u8, src: ins.b as u8, imm: ins.imm as u64, width: 4, signed: true }),
            OP_STORE_INDIRECT_U64 => ops.push(Op::Store { dst: ins.a as u8, src: ins.b as u8, imm: ins.imm as u64, width: 8 }),
            OP_STORE_INDIRECT_U8 => ops.push(Op::Store { dst: ins.a as u8, src: ins.b as u8, imm: ins.imm as u64, width: 1 }),
            OP_STORE_INDIRECT_U16 => ops.push(Op::Store { dst: ins.a as u8, src: ins.b as u8, imm: ins.imm as u64, width: 2 }),
            OP_STORE_INDIRECT_U32 => ops.push(Op::Store { dst: ins.a as u8, src: ins.b as u8, imm: ins.imm as u64, width: 4 }),
            OP_JUMP => ops.push(Op::Jump { target: ins.imm as u32 }),
            OP_BRANCH_EQ => ops.push(Op::BranchEq { src: ins.a as u8, src2: ins.b as u8, target: ins.imm as u32 }),
            OP_BRANCH_NE => ops.push(Op::BranchNe { src: ins.a as u8, src2: ins.b as u8, target: ins.imm as u32 }),
            OP_BRANCH_EQ_IMM => ops.push(Op::BranchEqImm { src: ins.a as u8, imm: ins.imm as u64, target: ins.imm2 as u32 }),
            OP_BRANCH_NE_IMM => ops.push(Op::BranchNeImm { src: ins.a as u8, imm: ins.imm as u64, target: ins.imm2 as u32 }),
            OP_JUMP_INDIRECT => ops.push(Op::Djump { src: ins.a as u8, imm: ins.imm as u64 }),
            OP_FALLTHROUGH => ops.push(Op::Fallthrough),
            OP_LOAD_IMM => ops.push(Op::LoadImm32 { dst: ins.a as u8, imm: ins.imm as u32 }),
            OP_LOAD_U64 => ops.push(Op::LoadAbs64 { dst: ins.a as u8, imm: ins.imm as u64 }),
            OP_STORE_U64 => ops.push(Op::StoreAbs64 { src: ins.a as u8, imm: ins.imm as u64 }),
            OP_MOVE_REG => ops.push(Op::MoveReg { dst: ins.a as u8, src: ins.b as u8 }),
            OP_ADD_IMM32 => ops.push(Op::AddImm32 { dst: ins.a as u8, src: ins.b as u8, imm: ins.imm as u32 }),
            OP_SHIFT_LOGICAL_LEFT_IMM64 => ops.push(Op::Shl64Imm { dst: ins.a as u8, src: ins.b as u8, imm: ins.imm as u64 }),
            OP_AND => ops.push(Op::And { dst: ins.a as u8, src: ins.b as u8, src2: ins.c as u8 }),
            OP_OR => ops.push(Op::Or { dst: ins.a as u8, src: ins.b as u8, src2: ins.c as u8 }),
            OP_CMOV_IF_NOT_ZERO => ops.push(Op::CmovIfNotZero { dst: ins.a as u8, src: ins.b as u8, src2: ins.c as u8 }),

            // ---- Branch*Imm (a=reg, imm=compare-imm, imm2=target index) ----
            OP_BRANCH_LT_U_IMM => ops.push(Op::BranchCmpImm { src: ins.a as u8, imm: ins.imm as u64, target: ins.imm2 as u32, cond: CmpCond::LtU }),
            OP_BRANCH_LE_U_IMM => ops.push(Op::BranchCmpImm { src: ins.a as u8, imm: ins.imm as u64, target: ins.imm2 as u32, cond: CmpCond::LeU }),
            OP_BRANCH_GE_U_IMM => ops.push(Op::BranchCmpImm { src: ins.a as u8, imm: ins.imm as u64, target: ins.imm2 as u32, cond: CmpCond::GeU }),
            OP_BRANCH_GT_U_IMM => ops.push(Op::BranchCmpImm { src: ins.a as u8, imm: ins.imm as u64, target: ins.imm2 as u32, cond: CmpCond::GtU }),
            OP_BRANCH_LT_S_IMM => ops.push(Op::BranchCmpImm { src: ins.a as u8, imm: ins.imm as u64, target: ins.imm2 as u32, cond: CmpCond::LtS }),
            OP_BRANCH_LE_S_IMM => ops.push(Op::BranchCmpImm { src: ins.a as u8, imm: ins.imm as u64, target: ins.imm2 as u32, cond: CmpCond::LeS }),
            OP_BRANCH_GE_S_IMM => ops.push(Op::BranchCmpImm { src: ins.a as u8, imm: ins.imm as u64, target: ins.imm2 as u32, cond: CmpCond::GeS }),
            OP_BRANCH_GT_S_IMM => ops.push(Op::BranchCmpImm { src: ins.a as u8, imm: ins.imm as u64, target: ins.imm2 as u32, cond: CmpCond::GtS }),

            // ---- reg-reg branches (a=r1, b=r2, imm=target index) ----
            OP_BRANCH_LT_U => ops.push(Op::BranchCmp { src: ins.a as u8, src2: ins.b as u8, target: ins.imm as u32, cond: CmpCond::LtU }),
            OP_BRANCH_LT_S => ops.push(Op::BranchCmp { src: ins.a as u8, src2: ins.b as u8, target: ins.imm as u32, cond: CmpCond::LtS }),
            OP_BRANCH_GE_U => ops.push(Op::BranchCmp { src: ins.a as u8, src2: ins.b as u8, target: ins.imm as u32, cond: CmpCond::GeU }),
            OP_BRANCH_GE_S => ops.push(Op::BranchCmp { src: ins.a as u8, src2: ins.b as u8, target: ins.imm as u32, cond: CmpCond::GeS }),

            // ---- SetLessThan/GreaterThan *Imm (a=dst, b=src, imm=compare-imm) ----
            OP_SET_LT_U_IMM => ops.push(Op::SetCmpImm { dst: ins.a as u8, src: ins.b as u8, imm: ins.imm as u64, cond: CmpCond::LtU }),
            OP_SET_LT_S_IMM => ops.push(Op::SetCmpImm { dst: ins.a as u8, src: ins.b as u8, imm: ins.imm as u64, cond: CmpCond::LtS }),
            OP_SET_GT_U_IMM => ops.push(Op::SetCmpImm { dst: ins.a as u8, src: ins.b as u8, imm: ins.imm as u64, cond: CmpCond::GtU }),
            OP_SET_GT_S_IMM => ops.push(Op::SetCmpImm { dst: ins.a as u8, src: ins.b as u8, imm: ins.imm as u64, cond: CmpCond::GtS }),

            // ---- SetLessThanUnsigned/Signed (a=d, b=s1, c=s2) ----
            OP_SET_LT_U => ops.push(Op::SetCmp { dst: ins.a as u8, src: ins.b as u8, src2: ins.c as u8, cond: CmpCond::LtU }),
            OP_SET_LT_S => ops.push(Op::SetCmp { dst: ins.a as u8, src: ins.b as u8, src2: ins.c as u8, cond: CmpCond::LtS }),

            // ---- Shift/Rotate Imm32 (plain: a=dst, b=src, imm=amount) ----
            OP_SHIFT_LOGICAL_LEFT_IMM32 => ops.push(Op::ShiftRotateImm { dst: ins.a as u8, src: ins.b as u8, imm: ins.imm as u64, kind: ShiftKind::Shl, width: Width::W32 }),
            OP_SHIFT_LOGICAL_RIGHT_IMM32 => ops.push(Op::ShiftRotateImm { dst: ins.a as u8, src: ins.b as u8, imm: ins.imm as u64, kind: ShiftKind::ShrLogical, width: Width::W32 }),
            OP_SHIFT_ARITH_RIGHT_IMM32 => ops.push(Op::ShiftRotateImm { dst: ins.a as u8, src: ins.b as u8, imm: ins.imm as u64, kind: ShiftKind::ShrArith, width: Width::W32 }),
            OP_ROTATE_RIGHT_IMM32 => ops.push(Op::ShiftRotateImm { dst: ins.a as u8, src: ins.b as u8, imm: ins.imm as u64, kind: ShiftKind::RotateRight, width: Width::W32 }),

            // ---- Shift/Rotate ImmAlt32 (alt: operand roles swapped — a=dst, b=src supplies the RUNTIME shift amount, imm=the value being shifted) ----
            OP_SHIFT_LOGICAL_LEFT_IMM_ALT32 => ops.push(Op::ShiftRotateImmAlt { dst: ins.a as u8, src: ins.b as u8, imm: ins.imm as u64, kind: ShiftKind::Shl, width: Width::W32 }),
            OP_SHIFT_LOGICAL_RIGHT_IMM_ALT32 => ops.push(Op::ShiftRotateImmAlt { dst: ins.a as u8, src: ins.b as u8, imm: ins.imm as u64, kind: ShiftKind::ShrLogical, width: Width::W32 }),
            OP_SHIFT_ARITH_RIGHT_IMM_ALT32 => ops.push(Op::ShiftRotateImmAlt { dst: ins.a as u8, src: ins.b as u8, imm: ins.imm as u64, kind: ShiftKind::ShrArith, width: Width::W32 }),
            OP_ROTATE_RIGHT_IMM_ALT32 => ops.push(Op::ShiftRotateImmAlt { dst: ins.a as u8, src: ins.b as u8, imm: ins.imm as u64, kind: ShiftKind::RotateRight, width: Width::W32 }),

            // ---- Shift/Rotate Imm64 (plain) ----
            OP_SHIFT_LOGICAL_RIGHT_IMM64 => ops.push(Op::ShiftRotateImm { dst: ins.a as u8, src: ins.b as u8, imm: ins.imm as u64, kind: ShiftKind::ShrLogical, width: Width::W64 }),
            OP_SHIFT_ARITH_RIGHT_IMM64 => ops.push(Op::ShiftRotateImm { dst: ins.a as u8, src: ins.b as u8, imm: ins.imm as u64, kind: ShiftKind::ShrArith, width: Width::W64 }),
            OP_ROTATE_RIGHT_IMM64 => ops.push(Op::ShiftRotateImm { dst: ins.a as u8, src: ins.b as u8, imm: ins.imm as u64, kind: ShiftKind::RotateRight, width: Width::W64 }),

            // ---- Shift/Rotate ImmAlt64 (alt) ----
            OP_SHIFT_LOGICAL_LEFT_IMM_ALT64 => ops.push(Op::ShiftRotateImmAlt { dst: ins.a as u8, src: ins.b as u8, imm: ins.imm as u64, kind: ShiftKind::Shl, width: Width::W64 }),
            OP_SHIFT_LOGICAL_RIGHT_IMM_ALT64 => ops.push(Op::ShiftRotateImmAlt { dst: ins.a as u8, src: ins.b as u8, imm: ins.imm as u64, kind: ShiftKind::ShrLogical, width: Width::W64 }),
            OP_SHIFT_ARITH_RIGHT_IMM_ALT64 => ops.push(Op::ShiftRotateImmAlt { dst: ins.a as u8, src: ins.b as u8, imm: ins.imm as u64, kind: ShiftKind::ShrArith, width: Width::W64 }),
            OP_ROTATE_RIGHT_IMM_ALT64 => ops.push(Op::ShiftRotateImmAlt { dst: ins.a as u8, src: ins.b as u8, imm: ins.imm as u64, kind: ShiftKind::RotateRight, width: Width::W64 }),

            // ---- Shift/Rotate reg-reg (a=d, b=s1, c=s2) ----
            OP_SHIFT_LOGICAL_LEFT32 => ops.push(Op::ShiftRotateReg { dst: ins.a as u8, src: ins.b as u8, src2: ins.c as u8, kind: ShiftKind::Shl, width: Width::W32 }),
            OP_SHIFT_LOGICAL_RIGHT32 => ops.push(Op::ShiftRotateReg { dst: ins.a as u8, src: ins.b as u8, src2: ins.c as u8, kind: ShiftKind::ShrLogical, width: Width::W32 }),
            OP_SHIFT_ARITH_RIGHT32 => ops.push(Op::ShiftRotateReg { dst: ins.a as u8, src: ins.b as u8, src2: ins.c as u8, kind: ShiftKind::ShrArith, width: Width::W32 }),
            OP_SHIFT_LOGICAL_LEFT64 => ops.push(Op::ShiftRotateReg { dst: ins.a as u8, src: ins.b as u8, src2: ins.c as u8, kind: ShiftKind::Shl, width: Width::W64 }),
            OP_SHIFT_LOGICAL_RIGHT64 => ops.push(Op::ShiftRotateReg { dst: ins.a as u8, src: ins.b as u8, src2: ins.c as u8, kind: ShiftKind::ShrLogical, width: Width::W64 }),
            OP_SHIFT_ARITH_RIGHT64 => ops.push(Op::ShiftRotateReg { dst: ins.a as u8, src: ins.b as u8, src2: ins.c as u8, kind: ShiftKind::ShrArith, width: Width::W64 }),
            OP_ROTATE_LEFT32 => ops.push(Op::ShiftRotateReg { dst: ins.a as u8, src: ins.b as u8, src2: ins.c as u8, kind: ShiftKind::RotateLeft, width: Width::W32 }),
            OP_ROTATE_LEFT64 => ops.push(Op::ShiftRotateReg { dst: ins.a as u8, src: ins.b as u8, src2: ins.c as u8, kind: ShiftKind::RotateLeft, width: Width::W64 }),
            OP_ROTATE_RIGHT32 => ops.push(Op::ShiftRotateReg { dst: ins.a as u8, src: ins.b as u8, src2: ins.c as u8, kind: ShiftKind::RotateRight, width: Width::W32 }),
            OP_ROTATE_RIGHT64 => ops.push(Op::ShiftRotateReg { dst: ins.a as u8, src: ins.b as u8, src2: ins.c as u8, kind: ShiftKind::RotateRight, width: Width::W64 }),
            OP_ADD32 => ops.push(Op::AluReg { dst: ins.a as u8, src: ins.b as u8, src2: ins.c as u8, kind: AluKind::Add, width: Width::W32 }),
            OP_SUB32 => ops.push(Op::AluReg { dst: ins.a as u8, src: ins.b as u8, src2: ins.c as u8, kind: AluKind::Sub, width: Width::W32 }),
            OP_MUL32 => ops.push(Op::AluReg { dst: ins.a as u8, src: ins.b as u8, src2: ins.c as u8, kind: AluKind::Mul, width: Width::W32 }),
            OP_XOR => ops.push(Op::AluReg { dst: ins.a as u8, src: ins.b as u8, src2: ins.c as u8, kind: AluKind::Xor, width: Width::W64 }),
            OP_AND_IMM => ops.push(Op::AluImm { dst: ins.a as u8, src: ins.b as u8, imm: ins.imm as u64, kind: AluKind::And, width: Width::W64 }),
            OP_XOR_IMM => ops.push(Op::AluImm { dst: ins.a as u8, src: ins.b as u8, imm: ins.imm as u64, kind: AluKind::Xor, width: Width::W64 }),
            OP_OR_IMM => ops.push(Op::AluImm { dst: ins.a as u8, src: ins.b as u8, imm: ins.imm as u64, kind: AluKind::Or, width: Width::W64 }),
            OP_MUL_IMM32 => ops.push(Op::AluImm { dst: ins.a as u8, src: ins.b as u8, imm: ins.imm as u64, kind: AluKind::Mul, width: Width::W32 }),
            OP_MUL_IMM64 => ops.push(Op::AluImm { dst: ins.a as u8, src: ins.b as u8, imm: ins.imm as u64, kind: AluKind::Mul, width: Width::W64 }),
            OP_NEGATE_AND_ADD_IMM32 => ops.push(Op::NegateAndAddImm { dst: ins.a as u8, src: ins.b as u8, imm: ins.imm as u64, width: Width::W32 }),
            OP_NEGATE_AND_ADD_IMM64 => ops.push(Op::NegateAndAddImm { dst: ins.a as u8, src: ins.b as u8, imm: ins.imm as u64, width: Width::W64 }),
            OP_COUNT_SET_BITS64 => ops.push(Op::CountSetBits { dst: ins.a as u8, src: ins.b as u8, width: Width::W64 }),
            OP_COUNT_SET_BITS32 => ops.push(Op::CountSetBits { dst: ins.a as u8, src: ins.b as u8, width: Width::W32 }),
            OP_COUNT_LEADING_ZERO_BITS64 => ops.push(Op::CountLeadingZeroBits { dst: ins.a as u8, src: ins.b as u8, width: Width::W64 }),
            OP_COUNT_LEADING_ZERO_BITS32 => ops.push(Op::CountLeadingZeroBits { dst: ins.a as u8, src: ins.b as u8, width: Width::W32 }),
            OP_COUNT_TRAILING_ZERO_BITS64 => ops.push(Op::CountTrailingZeroBits { dst: ins.a as u8, src: ins.b as u8, width: Width::W64 }),
            OP_COUNT_TRAILING_ZERO_BITS32 => ops.push(Op::CountTrailingZeroBits { dst: ins.a as u8, src: ins.b as u8, width: Width::W32 }),
            OP_SIGN_EXTEND8 => ops.push(Op::SignExtend8 { dst: ins.a as u8, src: ins.b as u8 }),
            OP_SIGN_EXTEND16 => ops.push(Op::SignExtend16 { dst: ins.a as u8, src: ins.b as u8 }),
            OP_ZERO_EXTEND16 => ops.push(Op::ZeroExtend16 { dst: ins.a as u8, src: ins.b as u8 }),
            OP_REVERSE_BYTE => ops.push(Op::ReverseByte { dst: ins.a as u8, src: ins.b as u8 }),
            OP_AND_INVERTED => ops.push(Op::InvertedLogical { dst: ins.a as u8, src: ins.b as u8, src2: ins.c as u8, kind: InvLogicalKind::AndNot }),
            OP_OR_INVERTED => ops.push(Op::InvertedLogical { dst: ins.a as u8, src: ins.b as u8, src2: ins.c as u8, kind: InvLogicalKind::OrNot }),
            OP_XNOR => ops.push(Op::InvertedLogical { dst: ins.a as u8, src: ins.b as u8, src2: ins.c as u8, kind: InvLogicalKind::Xnor }),
            OP_MAXIMUM => ops.push(Op::MinMax { dst: ins.a as u8, src: ins.b as u8, src2: ins.c as u8, kind: MinMaxKind::MaxSigned }),
            OP_MAXIMUM_UNSIGNED => ops.push(Op::MinMax { dst: ins.a as u8, src: ins.b as u8, src2: ins.c as u8, kind: MinMaxKind::MaxUnsigned }),
            OP_MINIMUM => ops.push(Op::MinMax { dst: ins.a as u8, src: ins.b as u8, src2: ins.c as u8, kind: MinMaxKind::MinSigned }),
            OP_MINIMUM_UNSIGNED => ops.push(Op::MinMax { dst: ins.a as u8, src: ins.b as u8, src2: ins.c as u8, kind: MinMaxKind::MinUnsigned }),
            OP_CMOV_IF_ZERO => ops.push(Op::CmovIfZero { dst: ins.a as u8, src: ins.b as u8, src2: ins.c as u8 }),
            OP_CMOV_IF_ZERO_IMM => ops.push(Op::CmovImm { dst: ins.a as u8, src: ins.b as u8, imm: ins.imm as u64, zero_taken: true }),
            OP_CMOV_IF_NOT_ZERO_IMM => ops.push(Op::CmovImm { dst: ins.a as u8, src: ins.b as u8, imm: ins.imm as u64, zero_taken: false }),
            OP_DIV_U32 => ops.push(Op::Div { dst: ins.a as u8, src: ins.b as u8, src2: ins.c as u8, width: Width::W32, signed: false }),
            OP_DIV_S32 => ops.push(Op::Div { dst: ins.a as u8, src: ins.b as u8, src2: ins.c as u8, width: Width::W32, signed: true }),
            OP_REM_U32 => ops.push(Op::Rem { dst: ins.a as u8, src: ins.b as u8, src2: ins.c as u8, width: Width::W32, signed: false }),
            OP_REM_S32 => ops.push(Op::Rem { dst: ins.a as u8, src: ins.b as u8, src2: ins.c as u8, width: Width::W32, signed: true }),
            OP_DIV_U64 => ops.push(Op::Div { dst: ins.a as u8, src: ins.b as u8, src2: ins.c as u8, width: Width::W64, signed: false }),
            OP_DIV_S64 => ops.push(Op::Div { dst: ins.a as u8, src: ins.b as u8, src2: ins.c as u8, width: Width::W64, signed: true }),
            OP_REM_U64 => ops.push(Op::Rem { dst: ins.a as u8, src: ins.b as u8, src2: ins.c as u8, width: Width::W64, signed: false }),
            OP_REM_S64 => ops.push(Op::Rem { dst: ins.a as u8, src: ins.b as u8, src2: ins.c as u8, width: Width::W64, signed: true }),
            OP_MUL_UPPER_SS => ops.push(Op::MulUpper { dst: ins.a as u8, src: ins.b as u8, src2: ins.c as u8, kind: MulUpperKind::SignedSigned }),
            OP_MUL_UPPER_UU => ops.push(Op::MulUpper { dst: ins.a as u8, src: ins.b as u8, src2: ins.c as u8, kind: MulUpperKind::UnsignedUnsigned }),
            OP_MUL_UPPER_SU => ops.push(Op::MulUpper { dst: ins.a as u8, src: ins.b as u8, src2: ins.c as u8, kind: MulUpperKind::SignedUnsigned }),
            OP_LOAD_IMM_AND_JUMP => ops.push(Op::LoadImmAndJump { dst: ins.a as u8, imm: ins.imm as u32, target: ins.imm2 as u32 }),
            OP_LOAD_IMM_AND_JUMP_INDIRECT => ops.push(Op::LoadImmAndJumpIndirect { dst: ins.a as u8, base: ins.b as u8, imm: ins.imm as u32, offset: ins.imm2 as u64 }),
            OP_LOAD_U8 => ops.push(Op::LoadAbs { dst: ins.a as u8, imm: ins.imm as u64, width: 1, signed: false }),
            OP_LOAD_I8 => ops.push(Op::LoadAbs { dst: ins.a as u8, imm: ins.imm as u64, width: 1, signed: true }),
            OP_LOAD_U16 => ops.push(Op::LoadAbs { dst: ins.a as u8, imm: ins.imm as u64, width: 2, signed: false }),
            OP_LOAD_I16 => ops.push(Op::LoadAbs { dst: ins.a as u8, imm: ins.imm as u64, width: 2, signed: true }),
            OP_LOAD_U32 => ops.push(Op::LoadAbs { dst: ins.a as u8, imm: ins.imm as u64, width: 4, signed: false }),
            OP_LOAD_I32 => ops.push(Op::LoadAbs { dst: ins.a as u8, imm: ins.imm as u64, width: 4, signed: true }),
            OP_STORE_U8 => ops.push(Op::StoreAbs { src: ins.a as u8, imm: ins.imm as u64, width: 1 }),
            OP_STORE_U16 => ops.push(Op::StoreAbs { src: ins.a as u8, imm: ins.imm as u64, width: 2 }),
            OP_STORE_U32 => ops.push(Op::StoreAbs { src: ins.a as u8, imm: ins.imm as u64, width: 4 }),
            OP_STORE_IMM_U8 => ops.push(Op::StoreImmAbs { imm_addr: ins.imm as u64, value: ins.imm2 as u64, width: 1 }),
            OP_STORE_IMM_U16 => ops.push(Op::StoreImmAbs { imm_addr: ins.imm as u64, value: ins.imm2 as u64, width: 2 }),
            OP_STORE_IMM_U32 => ops.push(Op::StoreImmAbs { imm_addr: ins.imm as u64, value: ins.imm2 as u64, width: 4 }),
            OP_STORE_IMM_U64 => ops.push(Op::StoreImmAbs { imm_addr: ins.imm as u64, value: ins.imm2 as u64, width: 8 }),
            OP_STORE_IMM_INDIRECT_U8 => ops.push(Op::StoreImmIndirect { base: ins.a as u8, offset: ins.imm as u64, value: ins.imm2 as u64, width: 1 }),
            OP_STORE_IMM_INDIRECT_U16 => ops.push(Op::StoreImmIndirect { base: ins.a as u8, offset: ins.imm as u64, value: ins.imm2 as u64, width: 2 }),
            OP_STORE_IMM_INDIRECT_U32 => ops.push(Op::StoreImmIndirect { base: ins.a as u8, offset: ins.imm as u64, value: ins.imm2 as u64, width: 4 }),
            OP_STORE_IMM_INDIRECT_U64 => ops.push(Op::StoreImmIndirect { base: ins.a as u8, offset: ins.imm as u64, value: ins.imm2 as u64, width: 8 }),

            _ => return None, // unsupported opcode: signal deopt to the caller
        }
    }
    Some(ops)
}

/// Hosts we emit code for: AArch64, and x86-64 with the System V calling convention (so not Windows).
const NATIVE_BACKEND: bool = cfg!(all(
    any(target_arch = "aarch64", target_arch = "x86_64"),
    any(target_os = "macos", target_os = "linux")
));

pub const MAX_NATIVE_CODE_BYTES: usize = 64 << 20;

/// The emitter for the host this library was built for. Both emitters compile on every host (they only assemble
/// bytes); the other one is simply never run.
#[cfg(target_arch = "x86_64")]
fn native_backend() -> impl Backend {
    x86_64::X86_64Backend
}
#[cfg(not(target_arch = "x86_64"))]
fn native_backend() -> impl Backend {
    aarch64::Aarch64Backend
}

/// Compile a pre-decoded single-basic-block program. Returns a heap-owned
/// `CompiledBlock` pointer, or null if the program contains an unsupported
///
/// `jump_table`/`jt_n`
///
/// # Safety
/// `instrs` must point to `n` valid `RawInstr` values; `jump_table` to `jt_n`
/// u32 values (may be null when `jt_n == 0`).
#[no_mangle]
pub unsafe extern "C" fn pvm_compile(
    instrs: *const RawInstr,
    n: usize,
    jump_table: *const u32,
    jt_n: usize,
    code_len: u32,
) -> *mut CompiledBlock {
    if !NATIVE_BACKEND || instrs.is_null() {
        return std::ptr::null_mut();
    }
    let slice = std::slice::from_raw_parts(instrs, n);
    let jt: &[u32] = if jump_table.is_null() || jt_n == 0 { &[] } else { std::slice::from_raw_parts(jump_table, jt_n) };
    match compile_bounded(slice, jt, code_len, MAX_NATIVE_CODE_BYTES) {
        Some(block) => Box::into_raw(Box::new(block)),
        None => std::ptr::null_mut(),
    }
}

fn compile_bounded(slice: &[RawInstr], jump_table: &[u32], code_len: u32, max_code_bytes: usize) -> Option<CompiledBlock> {
    let ops = decode(slice)?;
    let pcs: Vec<u32> = slice.iter().map(|i| i.pc).collect();
    let block_gas: Vec<i64> = slice.iter().map(|i| i.block_gas).collect();
    let jt: Box<[u32]> = jump_table.to_vec().into_boxed_slice();
    let jt_ptr = jt.as_ptr();
    let backend = native_backend();
    let (_dry_code, _dry_count, entry_offsets_vec) =
        backend.emit_program(&ops, &pcs, &block_gas, &jt, jt_ptr, std::ptr::null(), code_len, max_code_bytes).ok()?;
    let entry_offsets: Box<[u32]> = entry_offsets_vec.into_boxed_slice();
    let entry_offsets_ptr = entry_offsets.as_ptr();
    let (code, instruction_count, _final_offsets) =
        backend.emit_program(&ops, &pcs, &block_gas, &jt, jt_ptr, entry_offsets_ptr, code_len, max_code_bytes).ok()?;
    let mem = ExecMem::from_code(&code)?;
    // Profiling aid: PVM_RECOMPILER_DUMP=<dir> writes each program's machine code to <dir>/<load address>.bin, so
    // sampled addresses (perf) can be matched to disassembly.
    if let Ok(dir) = std::env::var("PVM_RECOMPILER_DUMP") {
        let _ = std::fs::write(format!("{dir}/{:x}.bin", mem.as_ptr() as usize), &code);
    }
    Some(CompiledBlock { mem, instruction_count, jump_table: jt, entry_offsets })
}

#[no_mangle]
pub unsafe extern "C" fn pvm_block_bytes(block: *const CompiledBlock) -> u64 {
    match block.as_ref() {
        None => 0,
        Some(b) => (b.mem.len() + 4 * (b.jump_table.len() + b.entry_offsets.len())) as u64,
    }
}
pub type HostFn = extern "C" fn(ctx: *mut std::ffi::c_void, host_call_id: u64, pc: u32) -> i64;

/// Execute a compiled block over the caller's register file, gas cell, and
///
/// `regs` points to 13 little-endian u64 PVM registers (read and written in
/// place). `gas` points to a single i64 the block decrements by its cost.
/// `regions`/`n_regions` describe the guest memory map (see [`Region`]);
///
/// # Safety
/// `block` must be a live pointer from `pvm_compile`; `regs` must point to 13
/// u64s; `gas` to one i64; `regions` to `n_regions` valid `Region`s; `backing`
/// to `backing_len` bytes (every region's `[buf_offset, buf_offset+len)` must
/// lie within it); `out` to one `ExecOut`.
#[no_mangle]
pub unsafe extern "C" fn pvm_execute(
    block: *mut CompiledBlock,
    regs: *mut u64,
    gas: *mut i64,
    regions: *const Region,
    n_regions: u64,
    backing: *mut u8,
    page_shift: u32,
    entry_index: u32,
    out: *mut ExecOut,
    host_fn: Option<HostFn>,
    host_ctx: *mut std::ffi::c_void,
) -> u32 {
    pvm_execute_flat(
        block, regs, gas, regions, n_regions, backing, page_shift, entry_index, out, host_fn, host_ctx,
        std::ptr::null(),
    )
}

/// One permission byte per 4 KiB page of the 32-bit guest address space.
pub const PAGE_PERMS_LEN: usize = 1 << 20;
/// "No fast path anywhere": what a caller with a packed backing buffer gets.
static NO_PAGE_PERMS: [u8; PAGE_PERMS_LEN] = [0; PAGE_PERMS_LEN];

/// [`pvm_execute`] for a caller that lays guest memory out flat: every region's bytes are at
/// `backing + region.base` (so `buf_offset == base`), and `page_perms` has [`PAGE_PERMS_LEN`] bytes, one per
/// 4 KiB guest page: 1 where the whole page is in a readable region, 2 where it is in a writable one, 0
/// elsewhere. Accesses to marked pages skip the region scan. A null `page_perms` marks nothing.
///
/// # Safety
/// As [`pvm_execute`]; `page_perms`, when not null, must point to [`PAGE_PERMS_LEN`] bytes that keep the promise
/// above for the whole call (the host may change them during a host call).
#[no_mangle]
pub unsafe extern "C" fn pvm_execute_flat(
    block: *mut CompiledBlock,
    regs: *mut u64,
    gas: *mut i64,
    regions: *const Region,
    n_regions: u64,
    backing: *mut u8,
    page_shift: u32,
    entry_index: u32,
    out: *mut ExecOut,
    host_fn: Option<HostFn>,
    host_ctx: *mut std::ffi::c_void,
    page_perms: *const u8,
) -> u32 {
    if block.is_null() || regs.is_null() || gas.is_null() || out.is_null() {
        return EXIT_PANIC;
    }
    let block = &*block;
    if entry_index >= block.instruction_count {
        *out = ExecOut { pc: 0, fault_page: 0 };
        return EXIT_PANIC;
    }
    let page_perms = if page_perms.is_null() { NO_PAGE_PERMS.as_ptr() } else { page_perms };
    let base = block.mem.as_ptr();
    let f: extern "C" fn(
        *mut u64,
        *mut i64,
        *const Region,
        u64,
        *mut u8,
        u32,
        *mut ExecOut,
        u32,
        Option<HostFn>,
        *mut std::ffi::c_void,
        *const u8,
    ) -> u32 = std::mem::transmute(base);
    f(regs, gas, regions, n_regions, backing, page_shift, out, entry_index, host_fn, host_ctx, page_perms)
}

/// Free a compiled block (unmaps its executable memory).
///
/// # Safety
/// `block` must be a live pointer from `pvm_compile`, not used afterwards.
#[no_mangle]
pub unsafe extern "C" fn pvm_free(block: *mut CompiledBlock) {
    if !block.is_null() {
        drop(Box::from_raw(block));
    }
}

#[cfg(test)]
fn with_block_gas(instrs: &[RawInstr], jt: &[u32]) -> Vec<RawInstr> {
    let mut out = instrs.to_vec();
    let ops = match decode(instrs) {
        Some(o) => o,
        None => return out, // unsupported opcode: compile will reject anyway
    };
    let n = ops.len();
    let mut is_leader = vec![false; n];
    if n > 0 {
        is_leader[0] = true;
    }
    for &t in jt {
        if (t as usize) < n {
            is_leader[t as usize] = true;
        }
    }
    for (i, op) in ops.iter().enumerate() {
        if let Some(t) = op.target() {
            if (t as usize) < n {
                is_leader[t as usize] = true;
            }
        }
        if op.is_terminator() && i + 1 < n {
            is_leader[i + 1] = true;
        }
    }
    let mut i = 0usize;
    while i < n {
        let lo = i;
        i += 1;
        while i < n && !is_leader[i] {
            i += 1;
        }
        let cost = (i - lo) as i64;
        for slot in out.iter_mut().take(i).skip(lo) {
            slot.block_gas = cost;
        }
    }
    out
}

#[cfg(test)]
mod tests {
    use super::*;

    mod flat;

    mod resume;

    fn run(instrs: &[RawInstr], regs: &mut [u64; 13], gas: &mut i64) -> (u32, ExecOut) {
        run_full(instrs, regs, gas, &[], &mut [], &[], 0)
    }

    fn run_mem(
        instrs: &[RawInstr],
        regs: &mut [u64; 13],
        gas: &mut i64,
        regions: &[Region],
        backing: &mut [u8],
    ) -> (u32, ExecOut) {
        run_full(instrs, regs, gas, regions, backing, &[], 0)
    }

    fn run_full(
        instrs: &[RawInstr],
        regs: &mut [u64; 13],
        gas: &mut i64,
        regions: &[Region],
        backing: &mut [u8],
        jt: &[u32],
        entry_index: u32,
    ) -> (u32, ExecOut) {
        let code_len = (instrs.len() as u32) * 4;
        run_full_with_code_len(instrs, regs, gas, regions, backing, jt, entry_index, code_len)
    }

    fn run_full_with_code_len(
        instrs: &[RawInstr],
        regs: &mut [u64; 13],
        gas: &mut i64,
        regions: &[Region],
        backing: &mut [u8],
        jt: &[u32],
        entry_index: u32,
        code_len: u32,
    ) -> (u32, ExecOut) {
        run_full_with_host(instrs, regs, gas, regions, backing, jt, entry_index, code_len, None, std::ptr::null_mut())
    }

    #[allow(clippy::too_many_arguments)]
    fn run_full_with_host(
        instrs: &[RawInstr],
        regs: &mut [u64; 13],
        gas: &mut i64,
        regions: &[Region],
        backing: &mut [u8],
        jt: &[u32],
        entry_index: u32,
        code_len: u32,
        host_fn: Option<HostFn>,
        host_ctx: *mut std::ffi::c_void,
    ) -> (u32, ExecOut) {
        run_full_with_upcalls(instrs, regs, gas, regions, backing, jt, entry_index, code_len, 12, host_fn, host_ctx)
    }

    #[allow(clippy::too_many_arguments)]
    fn run_full_with_upcalls(
        instrs: &[RawInstr],
        regs: &mut [u64; 13],
        gas: &mut i64,
        regions: &[Region],
        backing: &mut [u8],
        jt: &[u32],
        entry_index: u32,
        code_len: u32,
        page_shift: u32,
        host_fn: Option<HostFn>,
        host_ctx: *mut std::ffi::c_void,
    ) -> (u32, ExecOut) {
        unsafe {
            let instrs = with_block_gas(instrs, jt);
            let blk = pvm_compile(instrs.as_ptr(), instrs.len(), jt.as_ptr(), jt.len(), code_len);
            assert!(!blk.is_null(), "compile returned null");
            let mut out = ExecOut::default();
            let ex = pvm_execute(
                blk,
                regs.as_mut_ptr(),
                gas as *mut i64,
                regions.as_ptr(),
                regions.len() as u64,
                backing.as_mut_ptr(),
                page_shift,
                entry_index,
                &mut out as *mut ExecOut,
                host_fn,
                host_ctx,
            );
            pvm_free(blk);
            (ex, out)
        }
    }

    fn ri(opcode: u32, a: u32, b: u32, c: u32, imm: i64) -> RawInstr {
        RawInstr { opcode, a, b, c, pc: 0, imm, imm2: 0, block_gas: 0 }
    }

    fn with_pcs(mut prog: Vec<RawInstr>) -> Vec<RawInstr> {
        for (i, ins) in prog.iter_mut().enumerate() {
            ins.pc = (i as u32) * 4;
        }
        prog
    }

    /// A single RW region covering `[0, len)` backed 1:1 by `backing`.
    fn rw_region(len: u32) -> Region {
        Region { base: 0, len, buf_offset: 0, writable: 1 }
    }

    #[test]
    fn arithmetic_block_halts_with_correct_regs_and_gas() {
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 7, 0, 0, 100),
            ri(OP_ADD_IMM64, 8, 7, 0, 5),
            ri(OP_ADD64, 9, 7, 8, 0),
            ri(OP_SUB64, 10, 9, 7, 0),
            ri(OP_MUL64, 11, 8, 7, 0),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 1000i64;
        let (exit, out) = run(&prog, &mut regs, &mut gas);
        assert_eq!(exit, EXIT_PANIC);
        assert_eq!(regs[7], 100);
        assert_eq!(regs[8], 105);
        assert_eq!(regs[9], 205);
        assert_eq!(regs[10], 105);
        assert_eq!(regs[11], 105 * 100);
        assert_eq!(gas, 1000 - 6);
        // Final pc = the panicking instruction's own pc (interpreter-semantics.md
        // "Panic: PC = the panicking instruction's own pc").
        assert_eq!(out.pc, 5 * 4);
    }

    #[test]
    fn wrapping_is_64bit() {
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 0, 0, 0, u64::MAX as i64),
            ri(OP_ADD_IMM64, 1, 0, 0, 3),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        run(&prog, &mut regs, &mut gas);
        assert_eq!(regs[1], 2);
    }

    #[test]
    fn load_store_roundtrip_within_bounds() {
        // r1 = 0xDEADBEEF; store r1 at mem[8]; load mem[8] into r2; trap
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 0xDEADBEEFu32 as i64),
            ri(OP_STORE_INDIRECT_U64, 1, 0, 0, 8), // mem[r0+8]=r1, r0=0
            ri(OP_LOAD_INDIRECT_U64, 2, 0, 0, 8),  // r2=mem[r0+8]
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        let mut mem = [0u8; 32];
        let regions = [rw_region(32)];
        let (exit, out) = run_mem(&prog, &mut regs, &mut gas, &regions, &mut mem);
        assert_eq!(exit, EXIT_PANIC);
        assert_eq!(out.pc, 3 * 4);
        assert_eq!(regs[2], 0xDEADBEEF);
        // little-endian bytes at mem[8..16]
        assert_eq!(&mem[8..12], &[0xEF, 0xBE, 0xAD, 0xDE]);
    }

    #[test]
    fn out_of_bounds_load_faults() {
        let prog = with_pcs(vec![
            ri(OP_LOAD_INDIRECT_U64, 1, 0, 0, 40),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        regs[0] = 0x10000;
        let mut gas = 100i64;
        let mut mem = [0u8; 32];
        let regions = [Region { base: 0x10000, len: 32, buf_offset: 0, writable: 1 }];
        let (exit, out) = run_mem(&prog, &mut regs, &mut gas, &regions, &mut mem);
        assert_eq!(exit, EXIT_FAULT);
        assert_eq!(out.pc, 0);
        assert_eq!(out.fault_page, 0x10000);
    }

    #[test]
    fn boundary_load_last_valid_qword_ok() {
        // 32-byte region: offset 24 loads bytes [24,32) — the last valid qword.
        let prog = with_pcs(vec![
            ri(OP_LOAD_INDIRECT_U64, 1, 0, 0, 24),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        regs[0] = 0x10000;
        let mut gas = 100i64;
        let mut mem = [0u8; 32];
        mem[24] = 0x7f;
        let regions = [Region { base: 0x10000, len: 32, buf_offset: 0, writable: 1 }];
        let (exit, out) = run_mem(&prog, &mut regs, &mut gas, &regions, &mut mem);
        assert_eq!(exit, EXIT_PANIC);
        assert_eq!(out.pc, 4);
        assert_eq!(regs[1], 0x7f);
    }

    #[test]
    fn countdown_loop_runs_to_trap() {
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 3), // 0  B0
            ri(OP_LOAD_IMM64, 2, 0, 0, 1), // 1  B0
            ri(OP_LOAD_IMM64, 3, 0, 0, 0), // 2  B0
            ri(OP_FALLTHROUGH, 0, 0, 0, 0),// 3  B0 terminator
            ri(OP_SUB64, 1, 1, 2, 0),      // 4  B1
            ri(OP_BRANCH_NE, 1, 3, 0, 4),  // 5  B1 -> 4
            ri(OP_PANIC, 0, 0, 0, 0),      // 6  B2
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        let (exit, out) = run(&prog, &mut regs, &mut gas);
        assert_eq!(exit, EXIT_PANIC);
        assert_eq!(regs[1], 0);
        // B0 cost 4, B1 cost 2 entered 3x, B2 cost 1 => 4 + 6 + 1 = 11
        assert_eq!(gas, 89);
        assert_eq!(out.pc, 6 * 4);
    }

    #[test]
    fn oog_mid_loop_freezes_state() {
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 3),  // 0 B0
            ri(OP_LOAD_IMM64, 2, 0, 0, 1),  // 1 B0
            ri(OP_LOAD_IMM64, 3, 0, 0, 0),  // 2 B0
            ri(OP_FALLTHROUGH, 0, 0, 0, 0), // 3 B0 terminator
            ri(OP_SUB64, 1, 1, 2, 0),       // 4 B1
            ri(OP_BRANCH_NE, 1, 3, 0, 4),   // 5 B1 -> 4
            ri(OP_PANIC, 0, 0, 0, 0),       // 6 B2
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 7i64;
        // B0 costs 4 (7 -> 3), B1 costs 2: iteration 1 (3 -> 1, r1=2, taken),
        // iteration 2 cannot be paid for (1 < 2) -> OOG at B1's leader.
        let (exit, out) = run(&prog, &mut regs, &mut gas);
        assert_eq!(exit, EXIT_OOG);
        assert_eq!(regs[1], 2); // one SUB applied; frozen at B1's leader
        assert_eq!(gas, 1); // unchanged by the block that could not be entered
        // OOG PC = the leader of the block that could not be afforded (index 4).
        assert_eq!(out.pc, 4 * 4);
    }

    #[test]
    fn unconditional_jump_skips() {
        // r1=5; jump over the overwrite; trap. r1 must stay 5.
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 5), // 0
            ri(OP_JUMP, 0, 0, 0, 3),       // 1 -> 3
            ri(OP_LOAD_IMM64, 1, 0, 0, 99),// 2 (skipped)
            ri(OP_PANIC, 0, 0, 0, 0),      // 3
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        let (exit, out) = run(&prog, &mut regs, &mut gas);
        assert_eq!(exit, EXIT_PANIC);
        assert_eq!(regs[1], 5);
        assert_eq!(out.pc, 3 * 4);
    }

    #[test]
    fn subword_load_store_widths() {
        // Store 0x1122334455667788 as u64; read back narrow (u8/u16/u32) and
        // signed (i8) — all little-endian.
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 0x1122334455667788u64 as i64),
            ri(OP_STORE_INDIRECT_U64, 1, 0, 0, 0),
            ri(OP_LOAD_INDIRECT_U8, 2, 0, 0, 0),  // 0x88
            ri(OP_LOAD_INDIRECT_U16, 3, 0, 0, 0), // 0x7788
            ri(OP_LOAD_INDIRECT_U32, 4, 0, 0, 0), // 0x55667788
            ri(OP_LOAD_INDIRECT_I8, 5, 0, 0, 0),  // (i8)0x88 = -120
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        let mut mem = [0u8; 8];
        let regions = [rw_region(8)];
        let (exit, _out) = run_mem(&prog, &mut regs, &mut gas, &regions, &mut mem);
        assert_eq!(exit, EXIT_PANIC);
        assert_eq!(regs[2], 0x88);
        assert_eq!(regs[3], 0x7788);
        assert_eq!(regs[4], 0x5566_7788);
        assert_eq!(regs[5], 0xFFFF_FFFF_FFFF_FF88); // sign-extended -120
    }

    #[test]
    fn narrow_store_truncates() {
        // store_u8 of a wide value writes only the low byte; rest of mem stays 0.
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 0xAABBCCDDu32 as i64),
            ri(OP_STORE_INDIRECT_U8, 1, 0, 0, 2),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        let mut mem = [0u8; 8];
        let regions = [rw_region(8)];
        let (exit, _out) = run_mem(&prog, &mut regs, &mut gas, &regions, &mut mem);
        assert_eq!(exit, EXIT_PANIC);
        assert_eq!(mem[2], 0xDD);
        assert_eq!(&mem[0..2], &[0, 0]);
        assert_eq!(&mem[3..8], &[0, 0, 0, 0, 0]);
    }

    #[test]
    fn subword_oob_faults() {
        // u32 load at offset 6 into an 8-byte region needs [6,10) -> fault.
        let prog = with_pcs(vec![
            ri(OP_LOAD_INDIRECT_U32, 1, 0, 0, 6),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        regs[0] = 0x10000;
        let mut gas = 100i64;
        let mut mem = [0u8; 8];
        let regions = [Region { base: 0x10000, len: 8, buf_offset: 0, writable: 1 }];
        let (exit, _out) = run_mem(&prog, &mut regs, &mut gas, &regions, &mut mem);
        assert_eq!(exit, EXIT_FAULT);
    }

    #[test]
    fn djump_to_valid_target_jumps() {
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 2),  // 0
            ri(OP_JUMP_INDIRECT, 1, 0, 0, 0), // 1 -> addr=2 -> idx=0 -> table[0]=3
            ri(OP_LOAD_IMM64, 2, 0, 0, 99), // 2 (skipped)
            ri(OP_LOAD_IMM64, 2, 0, 0, 7),  // 3 (target)
            ri(OP_PANIC, 0, 0, 0, 0),       // 4
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        let (exit, out) = run_full(&prog, &mut regs, &mut gas, &[], &mut [], &[3], 0);
        assert_eq!(exit, EXIT_PANIC); // ends at the trap
        assert_eq!(regs[2], 7);
        assert_eq!(out.pc, 4 * 4);
    }

    #[test]
    fn djump_with_nonzero_offset_jumps() {
        // r1 = 1; JumpIndirect r1+1 -> addr=2 (same target as above, reached
        // via a nonzero imm offset instead of baking the whole address into
        // the reg) -> idx=0 -> table[0]=3.
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 1),  // 0
            ri(OP_JUMP_INDIRECT, 1, 0, 0, 1), // 1 -> reg[1]+1 = addr 2 -> idx=0 -> table[0]=3
            ri(OP_LOAD_IMM64, 2, 0, 0, 99), // 2 (skipped)
            ri(OP_LOAD_IMM64, 2, 0, 0, 7),  // 3 (target)
            ri(OP_PANIC, 0, 0, 0, 0),       // 4
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        let (exit, out) = run_full(&prog, &mut regs, &mut gas, &[], &mut [], &[3], 0);
        assert_eq!(exit, EXIT_PANIC);
        assert_eq!(regs[2], 7);
        assert_eq!(out.pc, 4 * 4);
    }

    #[test]
    fn djump_second_table_slot_jumps_via_addr_four() {
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 4),  // 0
            ri(OP_JUMP_INDIRECT, 1, 0, 0, 0), // 1 -> addr=4 -> idx=1 -> table[1]=3
            ri(OP_LOAD_IMM64, 2, 0, 0, 99), // 2 (skipped)
            ri(OP_LOAD_IMM64, 2, 0, 0, 7),  // 3 (target)
            ri(OP_PANIC, 0, 0, 0, 0),       // 4
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        let (exit, out) = run_full(&prog, &mut regs, &mut gas, &[], &mut [], &[1, 3], 0);
        assert_eq!(exit, EXIT_PANIC);
        assert_eq!(regs[2], 7);
        assert_eq!(out.pc, 4 * 4);
    }

    #[test]
    fn djump_zero_address_panics() {
        // addr == 0 is always invalid, regardless of table contents.
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 0),
            ri(OP_JUMP_INDIRECT, 1, 0, 0, 0), // addr=0 -> panic
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        let (exit, out) = run_full(&prog, &mut regs, &mut gas, &[], &mut [], &[0], 0);
        assert_eq!(exit, EXIT_PANIC);
        assert_eq!(out.pc, 1 * 4); // the djump instruction's own pc
    }

    #[test]
    fn djump_misaligned_address_panics() {
        // addr must be even (addr % 2 == 0); an odd address is invalid
        // regardless of whether some nearby even address would resolve.
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 3), // odd addr
            ri(OP_JUMP_INDIRECT, 1, 0, 0, 0),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        let (exit, out) = run_full(&prog, &mut regs, &mut gas, &[], &mut [], &[0, 0], 0);
        assert_eq!(exit, EXIT_PANIC);
        assert_eq!(out.pc, 1 * 4);
    }

    #[test]
    fn djump_out_of_range_index_panics() {
        // Table has 1 slot (idx 0 only, addr=2). addr=4 -> idx=1, out of
        // range for a 1-slot table -> panic.
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 4),
            ri(OP_JUMP_INDIRECT, 1, 0, 0, 0),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        let (exit, out) = run_full(&prog, &mut regs, &mut gas, &[], &mut [], &[0], 0);
        assert_eq!(exit, EXIT_PANIC);
        assert_eq!(out.pc, 1 * 4);
    }

    #[test]
    fn djump_non_leader_table_entry_panics() {
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 2),
            ri(OP_JUMP_INDIRECT, 1, 0, 0, 0),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        let (exit, out) = run_full(&prog, &mut regs, &mut gas, &[], &mut [], &[u32::MAX], 0);
        assert_eq!(exit, EXIT_PANIC);
        assert_eq!(out.pc, 1 * 4);
    }

    #[test]
    fn djump_to_sentinel_halts() {
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, DJUMP_HALT as i64),
            ri(OP_JUMP_INDIRECT, 1, 0, 0, 0),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        let (exit, out) = run_full(&prog, &mut regs, &mut gas, &[], &mut [], &[], 0);
        assert_eq!(exit, EXIT_HALT); // clean exit, distinct from trap's PANIC
        // Halt PC = the pc of the djump instruction that hit the sentinel
        // (interpreter-semantics.md "Halt/Finished").
        assert_eq!(out.pc, 1 * 4);
    }

    #[test]
    fn djump_to_untabled_target_panics() {
        // Empty jump table: ANY valid (nonzero, even) address is out of
        // range (idx >= table.len() == 0 always) -> panic.
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 2),
            ri(OP_JUMP_INDIRECT, 1, 0, 0, 0),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        let (exit, out) = run_full(&prog, &mut regs, &mut gas, &[], &mut [], &[], 0);
        assert_eq!(exit, EXIT_PANIC);
        // Panic PC = the djump instruction's own pc, never a target.
        assert_eq!(out.pc, 1 * 4);
    }

    #[test]
    fn out_of_gas_before_first_instr_leaves_regs_untouched() {
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 5, 0, 0, 999),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [7u64; 13];
        let mut gas = 0i64; // 0 < the block's cost of 2
        let (exit, out) = run(&prog, &mut regs, &mut gas);
        assert_eq!(exit, EXIT_OOG);
        assert_eq!(regs[5], 7); // nothing executed
        assert_eq!(gas, 0); // gas unchanged at the faulting block
        assert_eq!(out.pc, 0);
    }

    #[test]
    fn unlikely_opcode_2_is_a_no_op_that_falls_through_without_ending_the_block() {
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 40),
            ri(OP_UNLIKELY, 0, 0, 0, 0),
            ri(OP_ADD_IMM64, 1, 1, 0, 2),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        let (exit, out) = run(&prog, &mut regs, &mut gas);
        assert_eq!(exit, EXIT_PANIC);
        assert_eq!(regs[1], 42, "execution must continue straight through `unlikely`");
        assert_eq!(out.pc, 3 * 4);
        assert_eq!(gas, 100 - 4, "one block of four instructions, charged once");
    }

    #[test]
    fn opcode_101_is_count_set_bits64_not_sbrk() {
        let prog = with_pcs(vec![
            ri(OP_COUNT_SET_BITS64, 2, 1, 0, 0),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        regs[1] = 0b1011_0001;
        let mut gas = 100i64;
        let (exit, _out) = run(&prog, &mut regs, &mut gas);
        assert_eq!(exit, EXIT_PANIC);
        assert_eq!(regs[2], 4);
        assert_eq!(OP_COUNT_SET_BITS64, 101);
        assert_eq!(OP_REVERSE_BYTE, 110, "the family now ends at 110");
    }

    #[test]
    fn mid_block_entry_charges_the_enclosing_blocks_full_cost_once() {
        // Entering at a non-leader goes through an out-of-line stub that charges
        // `block_gas[entry]` - the cost of the ENCLOSING block, matching
        // `InterpretedModule.blockGasCostAt` (which resolves the pc back to
        // `findStartOfBasicBlock` before costing). The stub must charge exactly
        // once: the block body it branches into carries no further charge.
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 1),
            ri(OP_LOAD_IMM64, 2, 0, 0, 2),
            ri(OP_LOAD_IMM64, 3, 0, 0, 3),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        let (exit, out) = run_full(&prog, &mut regs, &mut gas, &[], &mut [], &[], 2);
        assert_eq!(exit, EXIT_PANIC);
        assert_eq!(regs[1], 0);
        assert_eq!(regs[2], 0);
        assert_eq!(regs[3], 3);
        assert_eq!(out.pc, 3 * 4);
        assert_eq!(gas, 100 - 4);
    }

    #[test]
    fn mid_block_entry_with_too_little_gas_is_oog_at_the_entry_pc_with_gas_untouched() {
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 1),
            ri(OP_LOAD_IMM64, 2, 0, 0, 2),
            ri(OP_LOAD_IMM64, 3, 0, 0, 3),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [9u64; 13];
        let mut gas = 3i64; // block costs 4
        let (exit, out) = run_full(&prog, &mut regs, &mut gas, &[], &mut [], &[], 2);
        assert_eq!(exit, EXIT_OOG);
        assert_eq!(regs[3], 9, "nothing executed");
        assert_eq!(gas, 3, "gas unchanged at the block that could not be entered");
        assert_eq!(out.pc, 2 * 4, "OOG is reported at the entry pc, as the interpreter does");
    }

    #[test]
    fn out_of_gas_charges_the_whole_block_up_front_so_nothing_partially_executes() {
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 5, 0, 0, 999),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [7u64; 13];
        let mut gas = 1i64; // one block of 2 instructions costs 2: 1 < 2
        let (exit, out) = run(&prog, &mut regs, &mut gas);
        assert_eq!(exit, EXIT_OOG);
        assert_eq!(regs[5], 7); // no partial execution under the block model
        assert_eq!(gas, 1); // UNCHANGED - the failing block's cost is never deducted
        assert_eq!(out.pc, 0); // the block leader, where the charge was attempted
    }

    #[test]
    fn store_to_read_only_region_faults_not_panics() {
        // Region is RO; a store must fault (Segfault), never panic.
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 42),
            ri(OP_STORE_INDIRECT_U64, 1, 0, 0, 0),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        let mut mem = [0u8; 4096];
        let regions = [Region { base: 0x10000, len: 4096, buf_offset: 0, writable: 0 }];
        // r0 must point at the region base for the store's effective address
        // to land inside it: base = 0x10000.
        regs[0] = 0x10000;
        let (exit, out) = run_mem(&prog, &mut regs, &mut gas, &regions, &mut mem);
        assert_eq!(exit, EXIT_FAULT);
        assert_eq!(out.pc, 1 * 4); // the STORE instruction's own pc
        assert_eq!(out.fault_page, 0x10000); // page-aligned base of the RO page
        // Nothing was actually written (mem stays untouched at store's target).
        assert_eq!(&mem[0..8], &[0u8; 8]);
    }

    #[test]
    fn unmapped_gap_between_regions_faults_at_gap_page() {
        // Two regions with a gap: [0x10000,0x11000) and [0x20000,0x21000).
        // A load at 0x18000 (in the gap, page-aligned) must fault at 0x18000.
        let prog = with_pcs(vec![
            ri(OP_LOAD_INDIRECT_U64, 1, 0, 0, 0),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        regs[0] = 0x18000;
        let mut gas = 100i64;
        let mut mem = [0u8; 8192];
        let regions = [
            Region { base: 0x10000, len: 4096, buf_offset: 0, writable: 1 },
            Region { base: 0x20000, len: 4096, buf_offset: 4096, writable: 1 },
        ];
        let (exit, out) = run_mem(&prog, &mut regs, &mut gas, &regions, &mut mem);
        assert_eq!(exit, EXIT_FAULT);
        assert_eq!(out.pc, 0);
        assert_eq!(out.fault_page, 0x18000);
    }

    #[test]
    fn spanning_access_reports_first_failing_page_low_to_high() {
        let prog = with_pcs(vec![
            ri(OP_LOAD_INDIRECT_U64, 1, 0, 0, 0x0FFC),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        regs[0] = 0x10000;
        let mut gas = 100i64;
        let mut mem = [0u8; 4096];
        let regions = [Region { base: 0x10000, len: 4096, buf_offset: 0, writable: 1 }];
        let (exit, out) = run_mem(&prog, &mut regs, &mut gas, &regions, &mut mem);
        assert_eq!(exit, EXIT_FAULT);
        assert_eq!(out.fault_page, 0x11000);
    }

    #[test]
    fn fault_page_below_min_valid_address_escalates_to_panic() {
        let prog = with_pcs(vec![
            ri(OP_LOAD_INDIRECT_U64, 1, 0, 0, 0), // r0=0 -> access [0,8) unmapped, page 0
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        regs[0] = 0;
        let mut gas = 100i64;
        let mut mem = [0u8; 4096];
        // Only a region far above address 0 is mapped, so [0,8) is unmapped.
        let regions = [Region { base: 0x10000, len: 4096, buf_offset: 0, writable: 1 }];
        let (exit, out) = run_mem(&prog, &mut regs, &mut gas, &regions, &mut mem);
        assert_eq!(exit, EXIT_PANIC);
        assert_eq!(out.pc, 0); // the load instruction's own pc, per panic rule
    }

    #[test]
    fn entry_index_starts_mid_program() {
        // Program: [0]=LOAD r1=99 (skipped), [1]=LOAD r2=7 (entry), [2]=PANIC.
        // Entering at index 1 must never execute instruction 0.
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 99),
            ri(OP_LOAD_IMM64, 2, 0, 0, 7),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        let (exit, out) = run_full(&prog, &mut regs, &mut gas, &[], &mut [], &[], 1);
        assert_eq!(exit, EXIT_PANIC);
        assert_eq!(regs[1], 0); // instruction 0 never ran
        assert_eq!(regs[2], 7);
        assert_eq!(out.pc, 2 * 4);
        assert_eq!(gas, 100 - 3);
    }

    #[test]
    fn entry_index_out_of_range_panics_without_executing() {
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 5, 0, 0, 999),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [7u64; 13];
        let mut gas = 100i64;
        let (exit, out) = run_full(&prog, &mut regs, &mut gas, &[], &mut [], &[], 99);
        assert_eq!(exit, EXIT_PANIC);
        assert_eq!(regs[5], 7); // nothing executed
        assert_eq!(gas, 100); // no gas charged either
        assert_eq!(out.pc, 0);
    }

    #[test]
    fn falls_off_end_of_code_with_no_terminator_panics_at_code_len() {
        let prog = with_pcs(vec![ri(OP_ADD64, 9, 7, 8, 0)]);
        let mut regs = [0u64; 13];
        regs[7] = 1;
        regs[8] = 2;
        let mut gas = 10_000i64;
        let code_len = 3u32;
        let (exit, out) = run_full_with_code_len(&prog, &mut regs, &mut gas, &[], &mut [], &[], 0, code_len);
        assert_eq!(exit, EXIT_PANIC);
        assert_eq!(regs[9], 3); // the arithmetic itself still ran correctly
        assert_eq!(out.pc, code_len);
        assert_eq!(gas, 10_000 - 1); // one block, charged once
    }

    #[test]
    fn falls_off_end_of_code_does_not_charge_a_second_block() {
        // The trap synthesized past the end of the code belongs to the block that
        // was already running (`InterpreterCore.parseInstructionAt` returns
        // `Instruction.Panic` for an offset past `code`, inside the same
        // `compileBlock` run), so it must not trigger a fresh block charge -
        // exhausting the budget on the way out is not an out-of-gas exit.
        let prog = with_pcs(vec![ri(OP_ADD64, 9, 7, 8, 0)]);
        let mut regs = [0u64; 13];
        regs[7] = 1;
        regs[8] = 2;
        let mut gas = 1i64; // exactly the one-instruction block's cost
        let code_len = 3u32;
        let (exit, out) = run_full_with_code_len(&prog, &mut regs, &mut gas, &[], &mut [], &[], 0, code_len);
        assert_eq!(exit, EXIT_PANIC);
        assert_eq!(regs[9], 3);
        assert_eq!(out.pc, code_len);
        assert_eq!(gas, 0);
    }

    #[test]
    fn entry_index_mid_program_falls_off_end_of_code_panics_at_code_len() {
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 99),
            ri(OP_ADD64, 9, 7, 8, 0),
        ]);
        let mut regs = [0u64; 13];
        regs[7] = 10;
        regs[8] = 20;
        let mut gas = 100i64;
        // code_len independent of the pc=index*4 convention, as above.
        let code_len = 7u32;
        let (exit, out) =
            run_full_with_code_len(&prog, &mut regs, &mut gas, &[], &mut [], &[], 1, code_len);
        assert_eq!(exit, EXIT_PANIC);
        assert_eq!(regs[1], 0); // instruction 0 never ran
        assert_eq!(regs[9], 30); // Add64 (the entry instruction) did run
        assert_eq!(out.pc, code_len);
        // Gas charged only for the 2 dispatched "instructions": the real
        // Add64 at entry, plus the synthesized trailing Panic.
        assert_eq!(gas, 100 - 2);
    }

    #[test]
    fn fallthrough_is_a_noop_that_continues_to_the_next_instruction() {
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 5), // 0
            ri(OP_FALLTHROUGH, 0, 0, 0, 0), // 1 (block boundary, no-op)
            ri(OP_LOAD_IMM64, 2, 0, 0, 9), // 2
            ri(OP_PANIC, 0, 0, 0, 0),      // 3
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        let (exit, out) = run(&prog, &mut regs, &mut gas);
        assert_eq!(exit, EXIT_PANIC);
        assert_eq!(regs[1], 5);
        assert_eq!(regs[2], 9);
        assert_eq!(out.pc, 3 * 4);
        assert_eq!(gas, 100 - 4); // all 4 instructions charged, including Fallthrough
    }

    #[test]
    fn fallthrough_as_last_instruction_falls_into_end_of_code_panic() {
        let prog = with_pcs(vec![ri(OP_FALLTHROUGH, 0, 0, 0, 0)]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        let code_len = 1u32;
        let (exit, out) = run_full_with_code_len(&prog, &mut regs, &mut gas, &[], &mut [], &[], 0, code_len);
        assert_eq!(exit, EXIT_PANIC);
        assert_eq!(out.pc, code_len);
        assert_eq!(gas, 100 - 1); // one block ([Fallthrough]), charged once at entry
    }

    #[test]
    fn load_imm_sign_extends_negative_32bit_immediate() {
        // LoadImm materializes a 32-bit imm then sign-extends to 64 (setReg32Int).
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM, 1, 0, 0, -1i32 as i64), // reg[1] = sign_extend64(-1i32) = u64::MAX
            ri(OP_LOAD_IMM, 2, 0, 0, 0x7FFFFFFFi64), // positive edge: stays positive
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        let (exit, _out) = run(&prog, &mut regs, &mut gas);
        assert_eq!(exit, EXIT_PANIC);
        assert_eq!(regs[1], u64::MAX);
        assert_eq!(regs[2], 0x7FFFFFFFu64);
    }

    #[test]
    fn load_u64_and_store_u64_use_absolute_addressing_no_base_register() {
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 0, 0, 0, 0xDEAD_0000_0000_0000u64 as i64), // r0 poison (must be ignored)
            ri(OP_LOAD_IMM64, 1, 0, 0, 0x1122334455667788u64 as i64),
            ri(OP_STORE_U64, 1, 0, 0, 0x10008), // mem[0x10008] = r1 (absolute)
            ri(OP_LOAD_U64, 2, 0, 0, 0x10008),  // r2 = mem[0x10008] (absolute)
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        let mut mem = [0u8; 32];
        let regions = [Region { base: 0x10000, len: 32, buf_offset: 0, writable: 1 }];
        let (exit, out) = run_mem(&prog, &mut regs, &mut gas, &regions, &mut mem);
        assert_eq!(exit, EXIT_PANIC);
        assert_eq!(out.pc, 4 * 4);
        assert_eq!(regs[2], 0x1122334455667788u64);
        assert_eq!(&mem[8..16], &[0x88, 0x77, 0x66, 0x55, 0x44, 0x33, 0x22, 0x11]);
    }

    #[test]
    fn store_u64_out_of_region_faults() {
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 1),
            ri(OP_STORE_U64, 1, 0, 0, 0x20000), // far outside the mapped region
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        let mut mem = [0u8; 32];
        let regions = [Region { base: 0x10000, len: 32, buf_offset: 0, writable: 1 }];
        let (exit, _out) = run_mem(&prog, &mut regs, &mut gas, &regions, &mut mem);
        assert_eq!(exit, EXIT_FAULT);
    }

    #[test]
    fn branch_eq_imm_and_ne_imm_compare_against_a_negative_immediate() {
        // r1 = -5 (as u64 bit pattern); BranchEqImm r1, -5 -> taken.
        let mut prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, -5i64), // 0
            ri(OP_BRANCH_EQ_IMM, 1, 0, 0, -5i64), // 1 -> target index 3 (imm2 set below)
            ri(OP_LOAD_IMM64, 2, 0, 0, 99),    // 2 (skipped)
            ri(OP_LOAD_IMM64, 2, 0, 0, 7),     // 3 (target)
            ri(OP_PANIC, 0, 0, 0, 0),          // 4
        ]);
        prog[1].imm2 = 3; // BranchEqImm's target index (imm2), per the ABI convention
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        let (exit, out) = run(&prog, &mut regs, &mut gas);
        assert_eq!(exit, EXIT_PANIC);
        assert_eq!(regs[2], 7);
        assert_eq!(out.pc, 4 * 4);
    }

    #[test]
    fn branch_ne_imm_not_taken_falls_through() {
        // r1 = -5; BranchNotEqImm r1, -5 -> NOT taken (equal) -> falls through.
        let mut prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, -5i64), // 0
            ri(OP_BRANCH_NE_IMM, 1, 0, 0, -5i64), // 1 -> would target 3 if taken
            ri(OP_LOAD_IMM64, 2, 0, 0, 42),    // 2 (fallthrough path)
            ri(OP_PANIC, 0, 0, 0, 0),          // 3
        ]);
        prog[1].imm2 = 3;
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        let (exit, out) = run(&prog, &mut regs, &mut gas);
        assert_eq!(exit, EXIT_PANIC);
        assert_eq!(regs[2], 42);
        assert_eq!(out.pc, 3 * 4);
    }

    #[test]
    fn branch_ne_imm_taken_when_different() {
        let mut prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 10), // 0
            ri(OP_BRANCH_NE_IMM, 1, 0, 0, -5i64), // 1 -> 10 != -5 -> taken -> target 3
            ri(OP_LOAD_IMM64, 2, 0, 0, 99), // 2 (skipped)
            ri(OP_LOAD_IMM64, 2, 0, 0, 7),  // 3 (target)
            ri(OP_PANIC, 0, 0, 0, 0),       // 4
        ]);
        prog[1].imm2 = 3;
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        let (exit, out) = run(&prog, &mut regs, &mut gas);
        assert_eq!(exit, EXIT_PANIC);
        assert_eq!(regs[2], 7);
        assert_eq!(out.pc, 4 * 4);
    }

    #[test]
    fn move_reg_copies_raw_64_bits_no_sign_extension() {
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 0x8000000012345678u64 as i64),
            ri(OP_MOVE_REG, 2, 1, 0, 0),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        run(&prog, &mut regs, &mut gas);
        assert_eq!(regs[2], 0x8000000012345678u64);
    }

    #[test]
    fn add_imm32_sign_extends_result_crossing_0x7fffffff() {
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 0x7FFFFFFFi64),
            ri(OP_ADD_IMM32, 2, 1, 0, 1),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        run(&prog, &mut regs, &mut gas);
        assert_eq!(regs[2], 0xFFFFFFFF80000000u64);
    }

    #[test]
    fn add_imm32_wraps_within_32_bits_ignoring_high_bits_of_src() {
        // High 32 bits of the source register must be ignored (32-bit op).
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 0xFFFFFFFF00000010u64 as i64), // low32 = 0x10
            ri(OP_ADD_IMM32, 2, 1, 0, 5),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        run(&prog, &mut regs, &mut gas);
        assert_eq!(regs[2], 0x15u64); // 0x10 + 5, sign-extended (positive, so unchanged)
    }

    #[test]
    fn shift_logical_left_imm64_masks_shift_amount_to_63() {
        // imm=64 masked to 64&63=0 -> no shift at all (NOT undefined/full-clear).
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 0x1u64 as i64),
            ri(OP_SHIFT_LOGICAL_LEFT_IMM64, 2, 1, 0, 64), // 64 & 63 = 0
            ri(OP_LOAD_IMM64, 3, 0, 0, 0x1u64 as i64),
            ri(OP_SHIFT_LOGICAL_LEFT_IMM64, 4, 3, 0, 65), // 65 & 63 = 1
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        run(&prog, &mut regs, &mut gas);
        assert_eq!(regs[2], 1u64); // shift by 0
        assert_eq!(regs[4], 2u64); // shift by 1
    }

    #[test]
    fn shift_logical_left_imm64_shift_by_63_edge() {
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 1i64),
            ri(OP_SHIFT_LOGICAL_LEFT_IMM64, 2, 1, 0, 63),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        run(&prog, &mut regs, &mut gas);
        assert_eq!(regs[2], 1u64 << 63);
    }

    #[test]
    fn and_and_or_three_register_forms() {
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 0b1100i64),
            ri(OP_LOAD_IMM64, 2, 0, 0, 0b1010i64),
            ri(OP_AND, 3, 1, 2, 0),
            ri(OP_OR, 4, 1, 2, 0),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        run(&prog, &mut regs, &mut gas);
        assert_eq!(regs[3], 0b1000u64);
        assert_eq!(regs[4], 0b1110u64);
    }

    #[test]
    fn cmov_if_not_zero_moves_when_condition_nonzero() {
        // CmovIfNotZero(d, s1, s2): if reg[s2] != 0 then reg[d] = reg[s1].
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 42),  // s1 (the value)
            ri(OP_LOAD_IMM64, 2, 0, 0, 7),   // s2 (the condition, nonzero)
            ri(OP_LOAD_IMM64, 3, 0, 0, 999), // d, pre-existing value
            ri(OP_CMOV_IF_NOT_ZERO, 3, 1, 2, 0),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        run(&prog, &mut regs, &mut gas);
        assert_eq!(regs[3], 42);
    }

    #[test]
    fn cmov_if_not_zero_leaves_dst_unchanged_when_condition_zero() {
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 42),
            ri(OP_LOAD_IMM64, 2, 0, 0, 0), // condition zero
            ri(OP_LOAD_IMM64, 3, 0, 0, 999),
            ri(OP_CMOV_IF_NOT_ZERO, 3, 1, 2, 0),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        run(&prog, &mut regs, &mut gas);
        assert_eq!(regs[3], 999); // unchanged
    }

    #[test]
    fn branch_lt_u_imm_treats_negative_reg_as_large_unsigned() {
        // reg[1] = -1 (u64::MAX unsigned) is NOT < 5 unsigned -> not taken.
        let mut prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, -1i64), // 0
            ri(OP_BRANCH_LT_U_IMM, 1, 0, 0, 5), // 1 -> would target 3 if taken
            ri(OP_LOAD_IMM64, 2, 0, 0, 42),    // 2 (fallthrough expected)
            ri(OP_LOAD_IMM64, 2, 0, 0, 99),    // 3 (NOT taken)
            ri(OP_PANIC, 0, 0, 0, 0),          // 4
        ]);
        prog[1].imm2 = 3;
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        let (exit, _out) = run(&prog, &mut regs, &mut gas);
        assert_eq!(exit, EXIT_PANIC);
        assert_eq!(regs[2], 99); // fell through to instr 2, then ran into instr 3 too
    }

    #[test]
    fn branch_lt_s_imm_treats_negative_reg_as_small_signed() {
        // reg[1] = -1 (signed) IS < 5 signed -> taken.
        let mut prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, -1i64), // 0
            ri(OP_BRANCH_LT_S_IMM, 1, 0, 0, 5), // 1 -> target 3
            ri(OP_LOAD_IMM64, 2, 0, 0, 99),    // 2 (skipped)
            ri(OP_LOAD_IMM64, 2, 0, 0, 7),     // 3 (target)
            ri(OP_PANIC, 0, 0, 0, 0),          // 4
        ]);
        prog[1].imm2 = 3;
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        let (exit, out) = run(&prog, &mut regs, &mut gas);
        assert_eq!(exit, EXIT_PANIC);
        assert_eq!(regs[2], 7);
        assert_eq!(out.pc, 4 * 4);
    }

    #[test]
    fn branch_le_ge_gt_imm_variants_all_match_expected_directions() {
        let mut p1 = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 5),
            ri(OP_BRANCH_LE_U_IMM, 1, 0, 0, 5),
            ri(OP_LOAD_IMM64, 2, 0, 0, 99),
            ri(OP_LOAD_IMM64, 2, 0, 0, 7),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        p1[1].imm2 = 3;
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        run(&p1, &mut regs, &mut gas);
        assert_eq!(regs[2], 7, "LessOrEqualUnsignedImm: 5<=u5 must be taken");

        // BranchGreaterOrEqualUnsignedImm(5 >=u 5) -> taken.
        let mut p2 = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 5),
            ri(OP_BRANCH_GE_U_IMM, 1, 0, 0, 5),
            ri(OP_LOAD_IMM64, 2, 0, 0, 99),
            ri(OP_LOAD_IMM64, 2, 0, 0, 7),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        p2[1].imm2 = 3;
        let mut regs2 = [0u64; 13];
        let mut gas2 = 100i64;
        run(&p2, &mut regs2, &mut gas2);
        assert_eq!(regs2[2], 7, "GreaterOrEqualUnsignedImm: 5>=u5 must be taken");

        // BranchGreaterUnsignedImm(5 >u 5) -> NOT taken (strict).
        let mut p3 = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 5),
            ri(OP_BRANCH_GT_U_IMM, 1, 0, 0, 5),
            ri(OP_LOAD_IMM64, 2, 0, 0, 42),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        p3[1].imm2 = 3;
        let mut regs3 = [0u64; 13];
        let mut gas3 = 100i64;
        run(&p3, &mut regs3, &mut gas3);
        assert_eq!(regs3[2], 42, "GreaterUnsignedImm: 5>u5 must NOT be taken (strict)");

        // BranchLessOrEqualSignedImm(-1 <=s 5) -> taken.
        let mut p4 = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, -1i64),
            ri(OP_BRANCH_LE_S_IMM, 1, 0, 0, 5),
            ri(OP_LOAD_IMM64, 2, 0, 0, 99),
            ri(OP_LOAD_IMM64, 2, 0, 0, 7),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        p4[1].imm2 = 3;
        let mut regs4 = [0u64; 13];
        let mut gas4 = 100i64;
        run(&p4, &mut regs4, &mut gas4);
        assert_eq!(regs4[2], 7, "LessOrEqualSignedImm: -1<=s5 must be taken");

        // BranchGreaterOrEqualSignedImm(-1 >=s 5) -> NOT taken.
        let mut p5 = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, -1i64),
            ri(OP_BRANCH_GE_S_IMM, 1, 0, 0, 5),
            ri(OP_LOAD_IMM64, 2, 0, 0, 42),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        p5[1].imm2 = 3;
        let mut regs5 = [0u64; 13];
        let mut gas5 = 100i64;
        run(&p5, &mut regs5, &mut gas5);
        assert_eq!(regs5[2], 42, "GreaterOrEqualSignedImm: -1>=s5 must NOT be taken");

        // BranchGreaterSignedImm(-1 >s -5) -> taken.
        let mut p6 = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, -1i64),
            ri(OP_BRANCH_GT_S_IMM, 1, 0, 0, -5i64),
            ri(OP_LOAD_IMM64, 2, 0, 0, 99),
            ri(OP_LOAD_IMM64, 2, 0, 0, 7),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        p6[1].imm2 = 3;
        let mut regs6 = [0u64; 13];
        let mut gas6 = 100i64;
        run(&p6, &mut regs6, &mut gas6);
        assert_eq!(regs6[2], 7, "GreaterSignedImm: -1>s-5 must be taken");
    }

    #[test]
    fn branch_reg_reg_lt_u_vs_lt_s_diverge_on_negative_operand() {
        let prog_u = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, -1i64),
            ri(OP_LOAD_IMM64, 2, 0, 0, 1),
            ri(OP_BRANCH_LT_U, 1, 2, 0, 4), // -> target 4
            ri(OP_LOAD_IMM64, 3, 0, 0, 42), // NOT skipped (branch not taken)
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs_u = [0u64; 13];
        let mut gas_u = 100i64;
        run(&prog_u, &mut regs_u, &mut gas_u);
        assert_eq!(regs_u[3], 42, "BranchLessUnsigned: u64::MAX <u 1 must be false");

        // BranchLessSigned(reg1 <s reg2): -1 <s 1 -> true (taken, skips instr 3).
        let prog_s = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, -1i64),
            ri(OP_LOAD_IMM64, 2, 0, 0, 1),
            ri(OP_BRANCH_LT_S, 1, 2, 0, 4), // -> target 4
            ri(OP_LOAD_IMM64, 3, 0, 0, 42), // skipped (branch taken)
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs_s = [0u64; 13];
        let mut gas_s = 100i64;
        run(&prog_s, &mut regs_s, &mut gas_s);
        assert_eq!(regs_s[3], 0, "BranchLessSigned: -1 <s 1 must be true (instr 3 skipped)");
    }

    #[test]
    fn branch_reg_reg_ge_u_vs_ge_s_diverge_on_negative_operand() {
        // reg[1] = -1 (u64::MAX unsigned), reg[2] = 1.
        // BranchGreaterOrEqualUnsigned(reg1 >=u reg2): MAX >=u 1 -> true (taken).
        let prog_u = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, -1i64),
            ri(OP_LOAD_IMM64, 2, 0, 0, 1),
            ri(OP_BRANCH_GE_U, 1, 2, 0, 4),
            ri(OP_LOAD_IMM64, 3, 0, 0, 42), // skipped
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs_u = [0u64; 13];
        let mut gas_u = 100i64;
        run(&prog_u, &mut regs_u, &mut gas_u);
        assert_eq!(regs_u[3], 0, "BranchGreaterOrEqualUnsigned: MAX >=u 1 must be true");

        // BranchGreaterOrEqualSigned(reg1 >=s reg2): -1 >=s 1 -> false (not taken).
        let prog_s = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, -1i64),
            ri(OP_LOAD_IMM64, 2, 0, 0, 1),
            ri(OP_BRANCH_GE_S, 1, 2, 0, 4),
            ri(OP_LOAD_IMM64, 3, 0, 0, 42), // NOT skipped
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs_s = [0u64; 13];
        let mut gas_s = 100i64;
        run(&prog_s, &mut regs_s, &mut gas_s);
        assert_eq!(regs_s[3], 42, "BranchGreaterOrEqualSigned: -1 >=s 1 must be false");
    }

    #[test]
    fn set_less_than_unsigned_vs_signed_imm_diverge_on_negative_reg() {
        // reg[1] = -1 (u64::MAX unsigned). Compare against imm=5.
        // SetLessThanUnsignedImm: MAX <u 5 -> 0.
        let prog_u = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, -1i64),
            ri(OP_SET_LT_U_IMM, 2, 1, 0, 5),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs_u = [0u64; 13];
        let mut gas_u = 100i64;
        run(&prog_u, &mut regs_u, &mut gas_u);
        assert_eq!(regs_u[2], 0, "SetLessThanUnsignedImm: MAX <u 5 must be 0");

        // SetLessThanSignedImm: -1 <s 5 -> 1.
        let prog_s = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, -1i64),
            ri(OP_SET_LT_S_IMM, 2, 1, 0, 5),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs_s = [0u64; 13];
        let mut gas_s = 100i64;
        run(&prog_s, &mut regs_s, &mut gas_s);
        assert_eq!(regs_s[2], 1, "SetLessThanSignedImm: -1 <s 5 must be 1");
    }

    #[test]
    fn set_greater_than_unsigned_vs_signed_imm_diverge_on_negative_reg() {
        // reg[1] = -1 (u64::MAX unsigned). Compare against imm=5.
        // SetGreaterThanUnsignedImm: MAX >u 5 -> 1.
        let prog_u = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, -1i64),
            ri(OP_SET_GT_U_IMM, 2, 1, 0, 5),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs_u = [0u64; 13];
        let mut gas_u = 100i64;
        run(&prog_u, &mut regs_u, &mut gas_u);
        assert_eq!(regs_u[2], 1, "SetGreaterThanUnsignedImm: MAX >u 5 must be 1");

        // SetGreaterThanSignedImm: -1 >s 5 -> 0.
        let prog_s = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, -1i64),
            ri(OP_SET_GT_S_IMM, 2, 1, 0, 5),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs_s = [0u64; 13];
        let mut gas_s = 100i64;
        run(&prog_s, &mut regs_s, &mut gas_s);
        assert_eq!(regs_s[2], 0, "SetGreaterThanSignedImm: -1 >s 5 must be 0");
    }

    #[test]
    fn set_less_than_reg_reg_unsigned_vs_signed_diverge() {
        // reg[1] = -1 (u64::MAX unsigned), reg[2] = 1.
        let prog_u = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, -1i64),
            ri(OP_LOAD_IMM64, 2, 0, 0, 1),
            ri(OP_SET_LT_U, 3, 1, 2, 0),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs_u = [0u64; 13];
        let mut gas_u = 100i64;
        run(&prog_u, &mut regs_u, &mut gas_u);
        assert_eq!(regs_u[3], 0, "SetLessThanUnsigned: MAX <u 1 must be 0");

        let prog_s = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, -1i64),
            ri(OP_LOAD_IMM64, 2, 0, 0, 1),
            ri(OP_SET_LT_S, 3, 1, 2, 0),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs_s = [0u64; 13];
        let mut gas_s = 100i64;
        run(&prog_s, &mut regs_s, &mut gas_s);
        assert_eq!(regs_s[3], 1, "SetLessThanSigned: -1 <s 1 must be 1");
    }

    #[test]
    fn shift_logical_left_imm32_sign_extends_result_and_ignores_high_reg_bits() {
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 0xFFFFFFFF40000000u64 as i64),
            ri(OP_SHIFT_LOGICAL_LEFT_IMM32, 2, 1, 0, 1),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        run(&prog, &mut regs, &mut gas);
        assert_eq!(regs[2], 0xFFFFFFFF80000000u64);
    }

    #[test]
    fn shift_logical_right_imm32_is_unsigned_shr_not_arithmetic() {
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 0x80000000u32 as i64),
            ri(OP_SHIFT_LOGICAL_RIGHT_IMM32, 2, 1, 0, 1),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        run(&prog, &mut regs, &mut gas);
        assert_eq!(regs[2], 0x40000000u64);
    }

    #[test]
    fn shift_arith_right_imm32_sign_extends_through_the_shift() {
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 0x80000000u32 as i64),
            ri(OP_SHIFT_ARITH_RIGHT_IMM32, 2, 1, 0, 4),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        run(&prog, &mut regs, &mut gas);
        assert_eq!(regs[2], 0xFFFFFFFFF8000000u64);
    }

    #[test]
    fn shift_imm32_amount_masks_to_31_not_32() {
        // imm=32 masked to 32&31=0 -> no shift.
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 1),
            ri(OP_SHIFT_LOGICAL_LEFT_IMM32, 2, 1, 0, 32), // 32&31=0
            ri(OP_LOAD_IMM64, 3, 0, 0, 1),
            ri(OP_SHIFT_LOGICAL_LEFT_IMM32, 4, 3, 0, 33), // 33&31=1
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        run(&prog, &mut regs, &mut gas);
        assert_eq!(regs[2], 1u64);
        assert_eq!(regs[4], 2u64);
    }

    #[test]
    fn shift_logical_left_imm_alt32_swaps_operand_roles() {
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 3), // shift amount register
            ri(OP_SHIFT_LOGICAL_LEFT_IMM_ALT32, 2, 1, 0, 1), // reg[2] = 1 << (reg[1]&31) = 8
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        run(&prog, &mut regs, &mut gas);
        assert_eq!(regs[2], 8u64);
    }

    #[test]
    fn shift_logical_right_imm_alt64_swaps_operand_roles_and_masks_amount_from_register() {
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 65),
            ri(OP_SHIFT_LOGICAL_RIGHT_IMM_ALT64, 2, 1, 0, 0x8000000000000000u64 as i64),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        run(&prog, &mut regs, &mut gas);
        assert_eq!(regs[2], 0x4000000000000000u64);
    }

    #[test]
    fn shift_arith_right_imm_alt64_swaps_roles_and_sign_extends_the_immediate_value() {
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 4),
            ri(OP_SHIFT_ARITH_RIGHT_IMM_ALT64, 2, 1, 0, i64::MIN),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        run(&prog, &mut regs, &mut gas);
        assert_eq!(regs[2] as i64, i64::MIN >> 4);
    }

    #[test]
    fn rotate_right_imm64_masks_amount_to_63() {
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 1),
            ri(OP_ROTATE_RIGHT_IMM64, 2, 1, 0, 65), // 65&63=1 -> rotr(1,1) = 1<<63
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        run(&prog, &mut regs, &mut gas);
        assert_eq!(regs[2], 1u64 << 63);
    }

    #[test]
    fn rotate_right_imm_alt64_swaps_operand_roles() {
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 1),
            ri(OP_ROTATE_RIGHT_IMM_ALT64, 2, 1, 0, 1),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        run(&prog, &mut regs, &mut gas);
        assert_eq!(regs[2], 1u64 << 63);
    }

    #[test]
    fn rotate_right_imm32_sign_extends_result_after_masking_source_to_32_bits() {
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 0xDEAD000000000001u64 as i64),
            ri(OP_ROTATE_RIGHT_IMM32, 2, 1, 0, 1),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        run(&prog, &mut regs, &mut gas);
        assert_eq!(regs[2], 0xFFFFFFFF80000000u64);
    }

    #[test]
    fn rotate_right_imm_alt32_swaps_operand_roles_and_sign_extends() {
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 1),
            ri(OP_ROTATE_RIGHT_IMM_ALT32, 2, 1, 0, 1),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        run(&prog, &mut regs, &mut gas);
        assert_eq!(regs[2], 0xFFFFFFFF80000000u64);
    }

    #[test]
    fn shift_reg_reg_amount_masks_to_width_and_ignores_high_amount_bits() {
        // 32-bit: reg[src2] = 33 masked to 33&31=1.
        let prog32 = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 1),
            ri(OP_LOAD_IMM64, 2, 0, 0, 33),
            ri(OP_SHIFT_LOGICAL_LEFT32, 3, 1, 2, 0),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs32 = [0u64; 13];
        let mut gas32 = 100i64;
        run(&prog32, &mut regs32, &mut gas32);
        assert_eq!(regs32[3], 2u64);

        // 64-bit: reg[src2] = 65 masked to 65&63=1.
        let prog64 = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 1),
            ri(OP_LOAD_IMM64, 2, 0, 0, 65),
            ri(OP_SHIFT_LOGICAL_LEFT64, 3, 1, 2, 0),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs64 = [0u64; 13];
        let mut gas64 = 100i64;
        run(&prog64, &mut regs64, &mut gas64);
        assert_eq!(regs64[3], 2u64);
    }

    #[test]
    fn shift_logical_right32_reg_reg_is_unsigned_ignoring_high_source_bits() {
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 0xDEAD000080000000u64 as i64),
            ri(OP_LOAD_IMM64, 2, 0, 0, 1),
            ri(OP_SHIFT_LOGICAL_RIGHT32, 3, 1, 2, 0),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        run(&prog, &mut regs, &mut gas);
        assert_eq!(regs[3], 0x40000000u64);
    }

    #[test]
    fn shift_arith_right64_reg_reg_sign_extends_when_negative() {
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, i64::MIN),
            ri(OP_LOAD_IMM64, 2, 0, 0, 4),
            ri(OP_SHIFT_ARITH_RIGHT64, 3, 1, 2, 0),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        run(&prog, &mut regs, &mut gas);
        assert_eq!(regs[3] as i64, i64::MIN >> 4);
    }

    #[test]
    fn rotate_left_vs_rotate_right_reg_reg_are_inverse_directions() {
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 0x0000000000000001u64 as i64),
            ri(OP_LOAD_IMM64, 2, 0, 0, 1), // rotate amount
            ri(OP_ROTATE_LEFT64, 3, 1, 2, 0),  // rotl(1,1) = 2
            ri(OP_ROTATE_RIGHT64, 4, 3, 2, 0), // rotr(2,1) = 1 (restores original)
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        run(&prog, &mut regs, &mut gas);
        assert_eq!(regs[3], 2u64);
        assert_eq!(regs[4], 1u64);
    }

    #[test]
    fn rotate_left32_reg_reg_sign_extends_result() {
        // rotl32(1, 31) = 0x80000000i32 = i32::MIN -> sign-extends to 64.
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 1),
            ri(OP_LOAD_IMM64, 2, 0, 0, 31),
            ri(OP_ROTATE_LEFT32, 3, 1, 2, 0),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        run(&prog, &mut regs, &mut gas);
        assert_eq!(regs[3], 0xFFFFFFFF80000000u64);
    }

    #[test]
    fn rotate_right32_reg_reg_amount_masks_to_31() {
        // rotate amount 32 masks to 32&31=0 -> no rotation.
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 0x12345678),
            ri(OP_LOAD_IMM64, 2, 0, 0, 32),
            ri(OP_ROTATE_RIGHT32, 3, 1, 2, 0),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        run(&prog, &mut regs, &mut gas);
        assert_eq!(regs[3], 0x12345678u64);
    }

    #[test]
    fn add32_sign_extends_across_the_i32_overflow_edge() {
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 0x1122334400000001u64 as i64), // high garbage on r1
            ri(OP_LOAD_IMM64, 2, 0, 0, 0x7FFFFFFFu32 as i64),
            ri(OP_ADD32, 3, 2, 1, 0), // 0x7FFFFFFF + 1 = 0x80000000 -> sign-extend
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        run(&prog, &mut regs, &mut gas);
        assert_eq!(regs[3], 0xFFFFFFFF80000000u64);
    }

    #[test]
    fn sub32_underflow_sign_extends() {
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, i32::MIN as i64),
            ri(OP_LOAD_IMM64, 2, 0, 0, 1),
            ri(OP_SUB32, 3, 1, 2, 0),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        run(&prog, &mut regs, &mut gas);
        assert_eq!(regs[3], 0x7FFFFFFFu64);
    }

    #[test]
    fn mul32_negative_product_sign_extends_and_truncates_sources() {
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 0xDEADBEEFFFFFFFFFu64 as i64), // low32 = -1, high32 garbage
            ri(OP_LOAD_IMM64, 2, 0, 0, 5),
            ri(OP_MUL32, 3, 1, 2, 0),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        run(&prog, &mut regs, &mut gas);
        assert_eq!(regs[3] as i64, -5i64);
    }

    #[test]
    fn xor_is_full_64bit_no_truncation() {
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 0x00FF00FF00FF00FFu64 as i64),
            ri(OP_LOAD_IMM64, 2, 0, 0, 0xFF00FF00FF00FF00u64 as i64),
            ri(OP_XOR, 3, 1, 2, 0),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        run(&prog, &mut regs, &mut gas);
        assert_eq!(regs[3], 0xFFFFFFFFFFFFFFFFu64);
    }

    #[test]
    fn and_imm_or_imm_xor_imm_are_full_64bit_with_sign_extended_immediate() {
        let src = 0x0123456789ABCDEFu64;

        let prog_and = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, src as i64),
            ri(OP_AND_IMM, 2, 1, 0, -1i64),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        run(&prog_and, &mut regs, &mut gas);
        assert_eq!(regs[2], src, "AndImm with all-ones imm must be a no-op");

        let prog_or = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, src as i64),
            ri(OP_OR_IMM, 2, 1, 0, -1i64),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        run(&prog_or, &mut regs, &mut gas);
        assert_eq!(regs[2], u64::MAX, "OrImm with all-ones imm must set every bit");

        let prog_xor = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, src as i64),
            ri(OP_XOR_IMM, 2, 1, 0, -1i64),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        run(&prog_xor, &mut regs, &mut gas);
        assert_eq!(regs[2], !src, "XorImm with all-ones imm must invert every bit");
    }

    #[test]
    fn mul_imm32_truncates_source_and_imm_then_sign_extends() {
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 0x11111111FFFFFFFDu64 as i64), // low32 = -3
            ri(OP_MUL_IMM32, 2, 1, 0, -7i64),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        run(&prog, &mut regs, &mut gas);
        assert_eq!(regs[2] as i64, 21i64);
    }

    #[test]
    fn mul_imm32_overflow_wraps_in_32_bits_then_sign_extends() {
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 0x7FFFFFFFu32 as i64),
            ri(OP_MUL_IMM32, 2, 1, 0, 2),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        run(&prog, &mut regs, &mut gas);
        assert_eq!(regs[2] as i64, -2i64);
    }

    #[test]
    fn mul_imm64_is_full_64bit_no_truncation() {
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 0x100000001u64 as i64),
            ri(OP_MUL_IMM64, 2, 1, 0, 0x100000001u64 as i64),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        run(&prog, &mut regs, &mut gas);
        let expected = (0x100000001u64).wrapping_mul(0x100000001u64);
        assert_eq!(regs[2], expected);
    }

    #[test]
    fn negate_and_add_imm32_is_imm_minus_src_not_src_minus_imm() {
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 3),
            ri(OP_NEGATE_AND_ADD_IMM32, 2, 1, 0, 10),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        run(&prog, &mut regs, &mut gas);
        assert_eq!(regs[2] as i64, 7i64, "NegateAndAddImm32 must compute imm - src, not src - imm");
    }

    #[test]
    fn negate_and_add_imm32_underflow_sign_extends() {
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 1),
            ri(OP_NEGATE_AND_ADD_IMM32, 2, 1, 0, 0),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        run(&prog, &mut regs, &mut gas);
        assert_eq!(regs[2], u64::MAX);
    }

    #[test]
    fn negate_and_add_imm32_truncates_source_high_bits() {
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 0xAAAAAAAA00000003u64 as i64),
            ri(OP_NEGATE_AND_ADD_IMM32, 2, 1, 0, 10),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        run(&prog, &mut regs, &mut gas);
        assert_eq!(regs[2] as i64, 7i64);
    }

    #[test]
    fn negate_and_add_imm64_is_imm_minus_src_full_64bit() {
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 0x0000000100000000u64 as i64),
            ri(OP_NEGATE_AND_ADD_IMM64, 2, 1, 0, 0x0000000300000000u64 as i64),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        run(&prog, &mut regs, &mut gas);
        assert_eq!(regs[2], 0x0000000200000000u64);
    }

    #[test]
    fn negate_and_add_imm64_underflow_wraps() {
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 1),
            ri(OP_NEGATE_AND_ADD_IMM64, 2, 1, 0, 0),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        run(&prog, &mut regs, &mut gas);
        assert_eq!(regs[2], u64::MAX);
    }

    #[test]
    fn count_set_bits64_zero_all_ones_single_bit() {
        let cases: [(u64, u64); 4] =
            [(0, 0), (u64::MAX, 64), (1, 1), (1u64 << 63, 1)];
        for (input, expected) in cases {
            let prog = with_pcs(vec![
                ri(OP_LOAD_IMM64, 1, 0, 0, input as i64),
                ri(OP_COUNT_SET_BITS64, 2, 1, 0, 0),
                ri(OP_PANIC, 0, 0, 0, 0),
            ]);
            let mut regs = [0u64; 13];
            let mut gas = 100i64;
            run(&prog, &mut regs, &mut gas);
            assert_eq!(regs[2], expected, "popcount64({input:#x})");
        }
    }

    #[test]
    fn count_set_bits32_truncates_source_and_sign_extends_result() {
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 0xAAAAAAAAFFFFFFFFu64 as i64),
            ri(OP_COUNT_SET_BITS32, 2, 1, 0, 0),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        run(&prog, &mut regs, &mut gas);
        assert_eq!(regs[2] as i64, 32i64);

        // Zero low32 (nonzero high garbage) -> count 0.
        let prog0 = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 0xFFFFFFFF00000000u64 as i64),
            ri(OP_COUNT_SET_BITS32, 2, 1, 0, 0),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs0 = [0u64; 13];
        let mut gas0 = 100i64;
        run(&prog0, &mut regs0, &mut gas0);
        assert_eq!(regs0[2], 0);

        // Single bit in low32 -> count 1.
        let prog1 = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 0x0000000080000000u64 as i64),
            ri(OP_COUNT_SET_BITS32, 2, 1, 0, 0),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs1 = [0u64; 13];
        let mut gas1 = 100i64;
        run(&prog1, &mut regs1, &mut gas1);
        assert_eq!(regs1[2], 1);
    }

    #[test]
    fn count_leading_zero_bits64_zero_all_ones_single_bit() {
        let cases: [(u64, u64); 4] =
            [(0, 64), (u64::MAX, 0), (1, 63), (1u64 << 63, 0)];
        for (input, expected) in cases {
            let prog = with_pcs(vec![
                ri(OP_LOAD_IMM64, 1, 0, 0, input as i64),
                ri(OP_COUNT_LEADING_ZERO_BITS64, 2, 1, 0, 0),
                ri(OP_PANIC, 0, 0, 0, 0),
            ]);
            let mut regs = [0u64; 13];
            let mut gas = 100i64;
            run(&prog, &mut regs, &mut gas);
            assert_eq!(regs[2], expected, "clz64({input:#x})");
        }
    }

    #[test]
    fn count_leading_zero_bits32_zero_all_ones_single_bit_truncates_high_garbage() {
        let prog0 = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 0xFFFFFFFF00000000u64 as i64),
            ri(OP_COUNT_LEADING_ZERO_BITS32, 2, 1, 0, 0),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs0 = [0u64; 13];
        let mut gas0 = 100i64;
        run(&prog0, &mut regs0, &mut gas0);
        assert_eq!(regs0[2], 32);

        // low32 all-ones -> 0 leading zeros.
        let prog_ones = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 0x00000000FFFFFFFFu64 as i64),
            ri(OP_COUNT_LEADING_ZERO_BITS32, 2, 1, 0, 0),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs_ones = [0u64; 13];
        let mut gas_ones = 100i64;
        run(&prog_ones, &mut regs_ones, &mut gas_ones);
        assert_eq!(regs_ones[2], 0);

        // single bit at low32's bit 0 -> 31 leading zeros.
        let prog1 = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 0x0000000000000001u64 as i64),
            ri(OP_COUNT_LEADING_ZERO_BITS32, 2, 1, 0, 0),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs1 = [0u64; 13];
        let mut gas1 = 100i64;
        run(&prog1, &mut regs1, &mut gas1);
        assert_eq!(regs1[2] as i64, 31i64);
    }

    #[test]
    fn count_trailing_zero_bits64_zero_all_ones_single_bit() {
        let cases: [(u64, u64); 4] =
            [(0, 64), (u64::MAX, 0), (1, 0), (1u64 << 63, 63)];
        for (input, expected) in cases {
            let prog = with_pcs(vec![
                ri(OP_LOAD_IMM64, 1, 0, 0, input as i64),
                ri(OP_COUNT_TRAILING_ZERO_BITS64, 2, 1, 0, 0),
                ri(OP_PANIC, 0, 0, 0, 0),
            ]);
            let mut regs = [0u64; 13];
            let mut gas = 100i64;
            run(&prog, &mut regs, &mut gas);
            assert_eq!(regs[2], expected, "ctz64({input:#x})");
        }
    }

    #[test]
    fn count_trailing_zero_bits32_zero_all_ones_single_bit_truncates_high_garbage() {
        let prog0 = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 0x0000000100000000u64 as i64),
            ri(OP_COUNT_TRAILING_ZERO_BITS32, 2, 1, 0, 0),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs0 = [0u64; 13];
        let mut gas0 = 100i64;
        run(&prog0, &mut regs0, &mut gas0);
        assert_eq!(regs0[2], 32);

        // low32 all-ones -> 0 trailing zeros.
        let prog_ones = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 0xFFFFFFFFFFFFFFFFu64 as i64),
            ri(OP_COUNT_TRAILING_ZERO_BITS32, 2, 1, 0, 0),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs_ones = [0u64; 13];
        let mut gas_ones = 100i64;
        run(&prog_ones, &mut regs_ones, &mut gas_ones);
        assert_eq!(regs_ones[2], 0);

        // single bit at low32's bit 31 -> 31 trailing zeros.
        let prog1 = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 0x0000000080000000u64 as i64),
            ri(OP_COUNT_TRAILING_ZERO_BITS32, 2, 1, 0, 0),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs1 = [0u64; 13];
        let mut gas1 = 100i64;
        run(&prog1, &mut regs1, &mut gas1);
        assert_eq!(regs1[2] as i64, 31i64);
    }

    #[test]
    fn sign_extend8_boundary_values() {
        let prog_pos = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 0xAAAAAAAAAAAAAA7Fu64 as i64),
            ri(OP_SIGN_EXTEND8, 2, 1, 0, 0),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs_pos = [0u64; 13];
        let mut gas_pos = 100i64;
        run(&prog_pos, &mut regs_pos, &mut gas_pos);
        assert_eq!(regs_pos[2] as i64, 0x7Fi64);

        let prog_neg = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 0x0000000000000080u64 as i64),
            ri(OP_SIGN_EXTEND8, 2, 1, 0, 0),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs_neg = [0u64; 13];
        let mut gas_neg = 100i64;
        run(&prog_neg, &mut regs_neg, &mut gas_neg);
        assert_eq!(regs_neg[2] as i64, -128i64);

        // 0xFF -> -1.
        let prog_ff = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 0x00000000000000FFu64 as i64),
            ri(OP_SIGN_EXTEND8, 2, 1, 0, 0),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs_ff = [0u64; 13];
        let mut gas_ff = 100i64;
        run(&prog_ff, &mut regs_ff, &mut gas_ff);
        assert_eq!(regs_ff[2] as i64, -1i64);
    }

    #[test]
    fn sign_extend16_boundary_values() {
        let prog_pos = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 0xAAAAAAAAAAAA7FFFu64 as i64),
            ri(OP_SIGN_EXTEND16, 2, 1, 0, 0),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs_pos = [0u64; 13];
        let mut gas_pos = 100i64;
        run(&prog_pos, &mut regs_pos, &mut gas_pos);
        assert_eq!(regs_pos[2] as i64, 0x7FFFi64);

        let prog_neg = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 0x0000000000008000u64 as i64),
            ri(OP_SIGN_EXTEND16, 2, 1, 0, 0),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs_neg = [0u64; 13];
        let mut gas_neg = 100i64;
        run(&prog_neg, &mut regs_neg, &mut gas_neg);
        assert_eq!(regs_neg[2] as i64, -32768i64);

        // 0xFFFF -> -1.
        let prog_ffff = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 0x000000000000FFFFu64 as i64),
            ri(OP_SIGN_EXTEND16, 2, 1, 0, 0),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs_ffff = [0u64; 13];
        let mut gas_ffff = 100i64;
        run(&prog_ffff, &mut regs_ffff, &mut gas_ffff);
        assert_eq!(regs_ffff[2] as i64, -1i64);
    }

    #[test]
    fn zero_extend16_clears_upper_bits_no_sign_extension() {
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 0xFFFFFFFFFFFFFFFFu64 as i64),
            ri(OP_ZERO_EXTEND16, 2, 1, 0, 0),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        run(&prog, &mut regs, &mut gas);
        assert_eq!(regs[2], 0xFFFFu64);
        let prog2 = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 0xAAAAAAAAAAAA8000u64 as i64),
            ri(OP_ZERO_EXTEND16, 2, 1, 0, 0),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs2 = [0u64; 13];
        let mut gas2 = 100i64;
        run(&prog2, &mut regs2, &mut gas2);
        assert_eq!(regs2[2], 0x8000u64);
    }

    #[test]
    fn reverse_byte_is_full_64bit_byte_swap_not_bit_reversal() {
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 0x0102030405060708u64 as i64),
            ri(OP_REVERSE_BYTE, 2, 1, 0, 0),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        run(&prog, &mut regs, &mut gas);
        assert_eq!(regs[2], 0x0807060504030201u64);

        // Zero and all-ones are their own byte-reversal (sanity edges).
        let prog0 = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 0),
            ri(OP_REVERSE_BYTE, 2, 1, 0, 0),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs0 = [0u64; 13];
        let mut gas0 = 100i64;
        run(&prog0, &mut regs0, &mut gas0);
        assert_eq!(regs0[2], 0);

        let prog_ones = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 0xFFFFFFFFFFFFFFFFu64 as i64),
            ri(OP_REVERSE_BYTE, 2, 1, 0, 0),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs_ones = [0u64; 13];
        let mut gas_ones = 100i64;
        run(&prog_ones, &mut regs_ones, &mut gas_ones);
        assert_eq!(regs_ones[2], 0xFFFFFFFFFFFFFFFFu64);
    }

    #[test]
    fn and_inverted_inverts_the_second_operand() {
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 0b1100i64),
            ri(OP_LOAD_IMM64, 2, 0, 0, 0b1010i64),
            ri(OP_AND_INVERTED, 3, 1, 2, 0),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        run(&prog, &mut regs, &mut gas);
        assert_eq!(regs[3], 0b0100u64);

        let prog2 = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 0b1010i64),
            ri(OP_LOAD_IMM64, 2, 0, 0, 0b1100i64),
            ri(OP_AND_INVERTED, 3, 1, 2, 0),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs2 = [0u64; 13];
        let mut gas2 = 100i64;
        run(&prog2, &mut regs2, &mut gas2);
        assert_eq!(regs2[3], 0b0010u64);
    }

    #[test]
    fn or_inverted_inverts_the_second_operand() {
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 0),
            ri(OP_LOAD_IMM64, 2, 0, 0, 0),
            ri(OP_OR_INVERTED, 3, 1, 2, 0),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        run(&prog, &mut regs, &mut gas);
        assert_eq!(regs[3], u64::MAX);

        let prog2 = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 0),
            ri(OP_LOAD_IMM64, 2, 0, 0, 0xFFFFFFFFFFFFFFFFu64 as i64),
            ri(OP_OR_INVERTED, 3, 1, 2, 0),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs2 = [0u64; 13];
        let mut gas2 = 100i64;
        run(&prog2, &mut regs2, &mut gas2);
        assert_eq!(regs2[3], 0u64);
    }

    #[test]
    fn xnor_is_bitwise_not_of_xor_and_operand_order_symmetric() {
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 0b1100i64),
            ri(OP_LOAD_IMM64, 2, 0, 0, 0b1010i64),
            ri(OP_XNOR, 3, 1, 2, 0),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        run(&prog, &mut regs, &mut gas);
        // 0b1100 ^ 0b1010 = 0b0110; !0b0110 = ...1001 (64-bit).
        assert_eq!(regs[3], !0b0110u64);

        // Equal operands: a ^ a = 0, !0 = all-ones.
        let prog2 = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 0x1234_5678_9abc_def0u64 as i64),
            ri(OP_XNOR, 3, 1, 1, 0),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs2 = [0u64; 13];
        let mut gas2 = 100i64;
        run(&prog2, &mut regs2, &mut gas2);
        assert_eq!(regs2[3], u64::MAX);
    }

    #[test]
    fn maximum_signed_treats_negative_as_smaller() {
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, -1i64), // 0xFFFF...FFFF, signed -1
            ri(OP_LOAD_IMM64, 2, 0, 0, 5i64),
            ri(OP_MAXIMUM, 3, 1, 2, 0),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        run(&prog, &mut regs, &mut gas);
        assert_eq!(regs[3] as i64, 5i64, "signed max(-1, 5) must be 5");
    }

    #[test]
    fn maximum_unsigned_treats_negative_bit_pattern_as_huge() {
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, -1i64),
            ri(OP_LOAD_IMM64, 2, 0, 0, 5i64),
            ri(OP_MAXIMUM_UNSIGNED, 3, 1, 2, 0),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        run(&prog, &mut regs, &mut gas);
        assert_eq!(regs[3], u64::MAX, "unsigned max(u64::MAX, 5) must be u64::MAX");
    }

    #[test]
    fn minimum_signed_picks_the_negative_value() {
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, -1i64),
            ri(OP_LOAD_IMM64, 2, 0, 0, 5i64),
            ri(OP_MINIMUM, 3, 1, 2, 0),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        run(&prog, &mut regs, &mut gas);
        assert_eq!(regs[3] as i64, -1i64, "signed min(-1, 5) must be -1");
    }

    #[test]
    fn minimum_unsigned_picks_the_small_value_despite_negative_bit_pattern() {
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, -1i64),
            ri(OP_LOAD_IMM64, 2, 0, 0, 5i64),
            ri(OP_MINIMUM_UNSIGNED, 3, 1, 2, 0),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        run(&prog, &mut regs, &mut gas);
        assert_eq!(regs[3], 5u64, "unsigned min(u64::MAX, 5) must be 5");
    }

    #[test]
    fn minmax_equal_operands_returns_that_value_for_all_four_kinds() {
        for (op, expect) in [
            (OP_MAXIMUM, 42u64), (OP_MAXIMUM_UNSIGNED, 42u64),
            (OP_MINIMUM, 42u64), (OP_MINIMUM_UNSIGNED, 42u64),
        ] {
            let prog = with_pcs(vec![
                ri(OP_LOAD_IMM64, 1, 0, 0, 42),
                ri(OP_LOAD_IMM64, 2, 0, 0, 42),
                ri(op, 3, 1, 2, 0),
                ri(OP_PANIC, 0, 0, 0, 0),
            ]);
            let mut regs = [0u64; 13];
            let mut gas = 100i64;
            run(&prog, &mut regs, &mut gas);
            assert_eq!(regs[3], expect, "op={op} equal operands");
        }
    }

    #[test]
    fn cmov_if_zero_moves_when_condition_zero() {
        // CmovIfZero(d, s1, s2): if reg[s2] == 0 then reg[d] = reg[s1].
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 42),  // s1 (the value)
            ri(OP_LOAD_IMM64, 2, 0, 0, 0),   // s2 (the condition, zero -> taken)
            ri(OP_LOAD_IMM64, 3, 0, 0, 999), // d, pre-existing value
            ri(OP_CMOV_IF_ZERO, 3, 1, 2, 0),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        run(&prog, &mut regs, &mut gas);
        assert_eq!(regs[3], 42);
    }

    #[test]
    fn cmov_if_zero_leaves_dst_unchanged_when_condition_nonzero() {
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 42),
            ri(OP_LOAD_IMM64, 2, 0, 0, 7), // condition nonzero -> not taken
            ri(OP_LOAD_IMM64, 3, 0, 0, 999),
            ri(OP_CMOV_IF_ZERO, 3, 1, 2, 0),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        run(&prog, &mut regs, &mut gas);
        assert_eq!(regs[3], 999); // unchanged
    }

    #[test]
    fn cmov_if_zero_imm_writes_the_immediate_not_a_register_copy() {
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 0),   // src (condition, zero -> taken)
            ri(OP_LOAD_IMM64, 2, 0, 0, 999), // dst, pre-existing value
            ri(OP_CMOV_IF_ZERO_IMM, 2, 1, 0, 12345),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        run(&prog, &mut regs, &mut gas);
        assert_eq!(regs[2], 12345, "dst must become the IMMEDIATE, not reg[src]'s value (0)");
    }

    #[test]
    fn cmov_if_zero_imm_leaves_dst_unchanged_when_condition_nonzero() {
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 7), // src nonzero -> not taken
            ri(OP_LOAD_IMM64, 2, 0, 0, 999),
            ri(OP_CMOV_IF_ZERO_IMM, 2, 1, 0, 12345),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        run(&prog, &mut regs, &mut gas);
        assert_eq!(regs[2], 999); // unchanged
    }

    #[test]
    fn cmov_if_not_zero_imm_writes_the_immediate_when_condition_nonzero() {
        // CmovIfNotZeroImm(dst, src, imm): if reg[src] != 0 then reg[dst] = imm.
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 7), // src nonzero -> taken
            ri(OP_LOAD_IMM64, 2, 0, 0, 999),
            ri(OP_CMOV_IF_NOT_ZERO_IMM, 2, 1, 0, 54321),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        run(&prog, &mut regs, &mut gas);
        assert_eq!(regs[2], 54321);
    }

    #[test]
    fn cmov_if_not_zero_imm_leaves_dst_unchanged_when_condition_zero() {
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 0), // src zero -> not taken
            ri(OP_LOAD_IMM64, 2, 0, 0, 999),
            ri(OP_CMOV_IF_NOT_ZERO_IMM, 2, 1, 0, 54321),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        run(&prog, &mut regs, &mut gas);
        assert_eq!(regs[2], 999); // unchanged
    }

    #[test]
    fn cmov_if_zero_imm_negative_immediate_sign_extends() {
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 0),
            ri(OP_LOAD_IMM64, 2, 0, 0, 0),
            ri(OP_CMOV_IF_ZERO_IMM, 2, 1, 0, -1),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        run(&prog, &mut regs, &mut gas);
        assert_eq!(regs[2], u64::MAX);
    }

    /// r1 op r2 -> r3, single-instruction program, panics immediately after.
    fn run_alu3(op: u32, r1: i64, r2: i64) -> u64 {
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, r1),
            ri(OP_LOAD_IMM64, 2, 0, 0, r2),
            ri(op, 3, 1, 2, 0),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        run(&prog, &mut regs, &mut gas);
        regs[3]
    }

    #[test]
    fn div_unsigned32_by_zero_returns_all_ones_sign_extended() {
        let r = run_alu3(OP_DIV_U32, 42, 0);
        assert_eq!(r, u64::MAX);
    }

    #[test]
    fn div_signed32_by_zero_returns_all_ones_sign_extended() {
        let r = run_alu3(OP_DIV_S32, -42, 0);
        assert_eq!(r, u64::MAX);
        let r2 = run_alu3(OP_DIV_S32, 42, 0);
        assert_eq!(r2, u64::MAX);
    }

    #[test]
    fn div_unsigned64_by_zero_returns_all_ones() {
        let r = run_alu3(OP_DIV_U64, 42, 0);
        assert_eq!(r, u64::MAX);
    }

    #[test]
    fn div_signed64_by_zero_returns_all_ones() {
        let r = run_alu3(OP_DIV_S64, -42, 0);
        assert_eq!(r, u64::MAX);
    }

    #[test]
    fn rem_unsigned32_by_zero_returns_the_dividend_sign_extended() {
        let r = run_alu3(OP_REM_U32, -42, 0);
        assert_eq!(r as i64, -42i64, "zero-divisor rem32 must yield the sign-extended dividend");
        let r2 = run_alu3(OP_REM_U32, 42, 0);
        assert_eq!(r2, 42);
    }

    #[test]
    fn rem_signed32_by_zero_returns_the_dividend() {
        let r = run_alu3(OP_REM_S32, -42, 0);
        assert_eq!(r as i64, -42i64);
        let r2 = run_alu3(OP_REM_S32, 42, 0);
        assert_eq!(r2, 42);
    }

    #[test]
    fn rem_unsigned64_by_zero_returns_the_dividend() {
        let r = run_alu3(OP_REM_U64, -42, 0);
        assert_eq!(r as i64, -42i64);
    }

    #[test]
    fn rem_signed64_by_zero_returns_the_dividend() {
        let r = run_alu3(OP_REM_S64, -42, 0);
        assert_eq!(r as i64, -42i64);
        let r2 = run_alu3(OP_REM_S64, 42, 0);
        assert_eq!(r2, 42);
    }

    #[test]
    fn div_signed32_min_by_neg_one_returns_min_not_wrapped_garbage() {
        // handler: `if v1 == Int.MinValue && v2 == -1 then Int.MinValue`.
        let r = run_alu3(OP_DIV_S32, 0x8000_0000u32 as i32 as i64, -1);
        assert_eq!(r as i64, 0x8000_0000u32 as i32 as i64, "i32::MIN sign-extended");
        assert_eq!(r, 0xFFFF_FFFF_8000_0000u64);
    }

    #[test]
    fn rem_signed32_min_by_neg_one_returns_zero() {
        // handler: `if v1 == Int.MinValue && v2 == -1 then 0`.
        let r = run_alu3(OP_REM_S32, 0x8000_0000u32 as i32 as i64, -1);
        assert_eq!(r, 0);
    }

    #[test]
    fn div_signed64_min_by_neg_one_returns_min() {
        let r = run_alu3(OP_DIV_S64, i64::MIN, -1);
        assert_eq!(r as i64, i64::MIN);
    }

    #[test]
    fn rem_signed64_min_by_neg_one_returns_zero() {
        let r = run_alu3(OP_REM_S64, i64::MIN, -1);
        assert_eq!(r, 0);
    }

    #[test]
    fn div_unsigned32_truncates_operands_to_low_32_bits() {
        let r1: i64 = (0x1234_5678u64 << 32 | 100) as i64; // low32 = 100
        let r2: i64 = (0x9ABC_DEF0u64 << 32 | 5) as i64; // low32 = 5
        let r = run_alu3(OP_DIV_U32, r1, r2);
        assert_eq!(r, 20);
    }

    #[test]
    fn div_signed32_result_sign_extends_to_64() {
        let r = run_alu3(OP_DIV_S32, -100, 3);
        assert_eq!(r as i64, -33i64);
        assert_eq!(r, 0xFFFF_FFFF_FFFF_FFDFu64);
    }

    #[test]
    fn rem_signed32_result_follows_dividend_sign() {
        assert_eq!(run_alu3(OP_REM_S32, -7, 3) as i64, -1i64);
        assert_eq!(run_alu3(OP_REM_S32, 7, -3) as i64, 1i64);
    }

    #[test]
    fn rem_unsigned32_ordinary_case() {
        let r = run_alu3(OP_REM_U32, 17, 5);
        assert_eq!(r, 2);
    }

    #[test]
    fn div_unsigned64_ordinary_case_full_width() {
        let r = run_alu3(OP_DIV_U64, u64::MAX as i64, 2);
        // u64::MAX / 2 = 0x7FFFFFFFFFFFFFFF
        assert_eq!(r, u64::MAX / 2);
    }

    #[test]
    fn rem_signed64_ordinary_case() {
        assert_eq!(run_alu3(OP_REM_S64, -7, 3) as i64, -1i64);
    }

    #[test]
    fn mul_upper_unsigned_unsigned_matches_u128_high64() {
        let a: u64 = 0xFFFF_FFFF_FFFF_FFFF; // largest u64
        let b: u64 = 0xFFFF_FFFF_FFFF_FFFF;
        let expect = (((a as u128) * (b as u128)) >> 64) as u64;
        let r = run_alu3(OP_MUL_UPPER_UU, a as i64, b as i64);
        assert_eq!(r, expect);
    }

    #[test]
    fn mul_upper_signed_signed_negative_times_negative() {
        let a: i64 = -2;
        let b: i64 = -3;
        let expect = (((a as i128) * (b as i128)) >> 64) as u64;
        let r = run_alu3(OP_MUL_UPPER_SS, a, b);
        assert_eq!(r, expect, "smulh(-2,-3) high64 must match i128 math");
    }

    #[test]
    fn mul_upper_signed_signed_min_times_min() {
        let a = i64::MIN;
        let b = i64::MIN;
        let expect = (((a as i128) * (b as i128)) >> 64) as u64;
        let r = run_alu3(OP_MUL_UPPER_SS, a, b);
        assert_eq!(r, expect);
    }

    #[test]
    fn mul_upper_signed_signed_min_times_neg_one() {
        let a = i64::MIN;
        let b: i64 = -1;
        let expect = (((a as i128) * (b as i128)) >> 64) as u64;
        let r = run_alu3(OP_MUL_UPPER_SS, a, b);
        assert_eq!(r, expect);
    }

    #[test]
    fn mul_upper_signed_unsigned_negative_times_large_unsigned() {
        let a: i64 = -5; // signed operand (s1)
        let b_u: u64 = 0xFFFF_FFFF_FFFF_FFF0; // unsigned operand (s2), huge
        let a_bits = a as u64;
        let mulu = (((a_bits as u128) * (b_u as u128)) >> 64) as u64;
        let expect = mulu.wrapping_sub(b_u); // a<0 -> subtract b
        let r = run_alu3(OP_MUL_UPPER_SU, a, b_u as i64);
        assert_eq!(r, expect, "SU: s1 signed(-5), s2 unsigned(huge) must match UInt128.mulUpperSignedUnsigned");
    }

    #[test]
    fn mul_upper_signed_unsigned_positive_s1_no_correction() {
        let a: i64 = 12345;
        let b_u: u64 = 0xFFFF_FFFF_FFFF_FFF0;
        let expect = (((a as u128) * (b_u as u128)) >> 64) as u64;
        let r = run_alu3(OP_MUL_UPPER_SU, a, b_u as i64);
        assert_eq!(r, expect);
    }

    #[test]
    fn mul_upper_signed_unsigned_min_s1_max_unsigned_s2() {
        let a = i64::MIN;
        let b_u = u64::MAX;
        let a_bits = a as u64;
        let mulu = (((a_bits as u128) * (b_u as u128)) >> 64) as u64;
        let expect = mulu.wrapping_sub(b_u);
        let r = run_alu3(OP_MUL_UPPER_SU, a, b_u as i64);
        assert_eq!(r, expect);
    }

    fn xorshift64(state: &mut u64) -> u64 {
        let mut x = *state;
        x ^= x << 13;
        x ^= x >> 7;
        x ^= x << 17;
        *state = x;
        x
    }

    fn edge_biased_operand(state: &mut u64) -> i64 {
        match xorshift64(state) % 8 {
            0 => 0,
            1 => 1,
            2 => -1,
            3 => i64::MIN,
            4 => i64::MAX,
            5 => i32::MIN as i64,
            6 => i32::MAX as i64,
            _ => xorshift64(state) as i64,
        }
    }

    #[test]
    fn randomized_div_rem_cross_check_against_native_i128_model() {
        let mut state = 0x5EED_1234_u64;
        for _ in 0..20_000 {
            let a = edge_biased_operand(&mut state);
            let b = edge_biased_operand(&mut state);

            // ---- 32-bit ----
            let a32 = a as i32;
            let b32 = b as i32;
            let expect_div_u32 = if b32 == 0 { -1i32 } else { ((a32 as u32).wrapping_div(b32 as u32)) as i32 };
            let expect_div_s32 = if b32 == 0 {
                -1i32
            } else if a32 == i32::MIN && b32 == -1 {
                i32::MIN
            } else {
                a32 / b32
            };
            let expect_rem_u32 = if b32 == 0 { a32 } else { ((a32 as u32).wrapping_rem(b32 as u32)) as i32 };
            let expect_rem_s32 = if b32 == 0 {
                a32
            } else if a32 == i32::MIN && b32 == -1 {
                0
            } else {
                a32 % b32
            };
            assert_eq!(run_alu3(OP_DIV_U32, a, b) as i64, expect_div_u32 as i64, "DivU32 a={a32} b={b32}");
            assert_eq!(run_alu3(OP_DIV_S32, a, b) as i64, expect_div_s32 as i64, "DivS32 a={a32} b={b32}");
            assert_eq!(run_alu3(OP_REM_U32, a, b) as i64, expect_rem_u32 as i64, "RemU32 a={a32} b={b32}");
            assert_eq!(run_alu3(OP_REM_S32, a, b) as i64, expect_rem_s32 as i64, "RemS32 a={a32} b={b32}");

            // ---- 64-bit ----
            let expect_div_u64: u64 = if b == 0 { u64::MAX } else { (a as u64).wrapping_div(b as u64) };
            let expect_div_s64: i64 = if b == 0 {
                -1i64
            } else if a == i64::MIN && b == -1 {
                i64::MIN
            } else {
                a / b
            };
            let expect_rem_u64: u64 = if b == 0 { a as u64 } else { (a as u64).wrapping_rem(b as u64) };
            let expect_rem_s64: i64 = if b == 0 {
                a
            } else if a == i64::MIN && b == -1 {
                0
            } else {
                a % b
            };
            assert_eq!(run_alu3(OP_DIV_U64, a, b), expect_div_u64, "DivU64 a={a} b={b}");
            assert_eq!(run_alu3(OP_DIV_S64, a, b) as i64, expect_div_s64, "DivS64 a={a} b={b}");
            assert_eq!(run_alu3(OP_REM_U64, a, b), expect_rem_u64, "RemU64 a={a} b={b}");
            assert_eq!(run_alu3(OP_REM_S64, a, b) as i64, expect_rem_s64, "RemS64 a={a} b={b}");

            let expect_uu = (((a as u64 as u128) * (b as u64 as u128)) >> 64) as u64;
            let expect_ss = (((a as i128) * (b as i128)) >> 64) as u64;
            let a_u = a as u64;
            let b_u = b as u64;
            let mulu = ((a_u as u128) * (b_u as u128) >> 64) as u64;
            let expect_su = if a < 0 { mulu.wrapping_sub(b_u) } else { mulu };
            assert_eq!(run_alu3(OP_MUL_UPPER_UU, a, b), expect_uu, "MulUpperUU a={a} b={b}");
            assert_eq!(run_alu3(OP_MUL_UPPER_SS, a, b), expect_ss, "MulUpperSS a={a} b={b}");
            assert_eq!(run_alu3(OP_MUL_UPPER_SU, a, b), expect_su, "MulUpperSU a={a} b={b}");
        }
    }
    #[test]
    fn load_imm_and_jump_writes_register_then_jumps() {
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM_AND_JUMP, 1, 0, 0, 42), // 0 -> target index 3 (imm2 set below)
            ri(OP_LOAD_IMM64, 2, 0, 0, 99),        // 1 (skipped)
            ri(OP_LOAD_IMM64, 2, 0, 0, 100),       // 2 (skipped)
            ri(OP_LOAD_IMM64, 2, 0, 0, 7),         // 3 (target)
            ri(OP_PANIC, 0, 0, 0, 0),              // 4
        ]);
        let mut prog = prog;
        prog[0].imm2 = 3;
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        let (exit, out) = run(&prog, &mut regs, &mut gas);
        assert_eq!(exit, EXIT_PANIC);
        assert_eq!(regs[1], 42, "reg[dst] must be written to the load-immediate value");
        assert_eq!(regs[2], 7, "must have jumped to instruction 3, not fallen through");
        assert_eq!(out.pc, 4 * 4);
    }

    #[test]
    fn load_imm_and_jump_to_an_invalid_target_writes_the_register_then_panics_at_itself() {
        let mut prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 2, 0, 0, 5),
            ri(OP_LOAD_IMM_AND_JUMP, 1, 0, 0, 42),
            ri(OP_LOAD_IMM64, 2, 0, 0, 99),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        prog[1].imm2 = -1i64;
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        let (exit, out) = run(&prog, &mut regs, &mut gas);
        assert_eq!(exit, EXIT_PANIC);
        assert_eq!(regs[1], 42, "reg[dst] keeps the load-immediate value");
        assert_eq!(regs[2], 5, "nothing after the panic runs");
        assert_eq!(out.pc, 4, "pc is the load_imm_jump's own pc");
    }

    #[test]
    fn load_imm_and_jump_sign_extends_negative_32bit_immediate() {
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM_AND_JUMP, 1, 0, 0, -1i64), // 0 -> target 2
            ri(OP_LOAD_IMM64, 2, 0, 0, 99),           // 1 (skipped)
            ri(OP_PANIC, 0, 0, 0, 0),                 // 2 (target)
        ]);
        let mut prog = prog;
        prog[0].imm2 = 2;
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        let (exit, _out) = run(&prog, &mut regs, &mut gas);
        assert_eq!(exit, EXIT_PANIC);
        assert_eq!(regs[1] as i64, -1, "32-bit imm 0xFFFFFFFF must sign-extend to i64 -1");
    }

    #[test]
    fn load_imm_and_jump_backward_target_is_a_valid_leader() {
        let prog = with_pcs(vec![
            ri(OP_PANIC, 0, 0, 0, 0),                 // 0 (target, block leader after nothing precedes -> also leader by construction)
            ri(OP_LOAD_IMM_AND_JUMP, 1, 0, 0, 5),      // 1 -> target 0
        ]);
        let mut prog = prog;
        prog[1].imm2 = 0;
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        let (exit, out) = run_full(&prog, &mut regs, &mut gas, &[], &mut [], &[], 1);
        assert_eq!(exit, EXIT_PANIC);
        assert_eq!(regs[1], 5, "register write must persist even though the jump lands on a Panic instruction");
        assert_eq!(out.pc, 0, "pc must be the target Panic's own pc (0), not the LoadImmAndJump's pc");
    }

    #[test]
    fn load_imm_and_jump_indirect_writes_dst_then_djumps_via_table() {
        let mut prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 2, 0, 0, 2),               // 0: reg[2] = 2 (base)
            ri(OP_LOAD_IMM_AND_JUMP_INDIRECT, 1, 2, 0, 77), // 1: dst=reg1, base=reg2, imm=77, offset=0(imm2)
            ri(OP_LOAD_IMM64, 3, 0, 0, 99),              // 2 (skipped)
            ri(OP_LOAD_IMM64, 3, 0, 0, 7),                // 3 (target)
            ri(OP_PANIC, 0, 0, 0, 0),                     // 4
        ]);
        prog[1].imm2 = 0; // offset
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        let (exit, out) = run_full(&prog, &mut regs, &mut gas, &[], &mut [], &[3], 0);
        assert_eq!(exit, EXIT_PANIC);
        assert_eq!(regs[1], 77, "reg[dst] must be written to the load-immediate value");
        assert_eq!(regs[2], 2, "reg[base] must be unchanged (dst != base here)");
        assert_eq!(regs[3], 7, "must have djumped to instruction 3 via the table");
        assert_eq!(out.pc, 4 * 4);
    }

    #[test]
    fn load_imm_and_jump_indirect_dst_equals_base_reads_pre_write_value() {
        let mut prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 2),                  // 0: reg[1] = 2 (both dst and base)
            ri(OP_LOAD_IMM_AND_JUMP_INDIRECT, 1, 1, 0, 999), // 1: dst=reg1, base=reg1 (ALIASED), imm=999, offset=0
            ri(OP_LOAD_IMM64, 2, 0, 0, 88),                 // 2 (skipped)
            ri(OP_LOAD_IMM64, 2, 0, 0, 7),                   // 3 (target, reached only if addr used the PRE-write base=2)
            ri(OP_PANIC, 0, 0, 0, 0),                        // 4
        ]);
        prog[1].imm2 = 0; // offset
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        let (exit, out) = run_full(&prog, &mut regs, &mut gas, &[], &mut [], &[3], 0);
        assert_eq!(exit, EXIT_PANIC, "must reach the trap at instruction 4 via a VALID djump, not panic on a corrupted address");
        assert_eq!(regs[1], 999, "reg[dst]==reg[base] must end up holding the NEW immediate value");
        assert_eq!(regs[2], 7, "must have djumped to instruction 3 — proves addr was computed from base's PRE-write value (2), not the new imm (999)");
        assert_eq!(out.pc, 4 * 4);
    }

    #[test]
    fn load_imm_and_jump_indirect_dst_equals_base_with_nonzero_offset() {
        let mut prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 1),                  // 0: reg[1] = 1
            ri(OP_LOAD_IMM_AND_JUMP_INDIRECT, 1, 1, 0, 5),   // 1: dst=reg1, base=reg1, imm=5, offset=1(imm2)
            ri(OP_LOAD_IMM64, 2, 0, 0, 88),                 // 2 (skipped)
            ri(OP_LOAD_IMM64, 2, 0, 0, 7),                   // 3 (target)
            ri(OP_PANIC, 0, 0, 0, 0),                        // 4
        ]);
        prog[1].imm2 = 1; // offset
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        let (exit, out) = run_full(&prog, &mut regs, &mut gas, &[], &mut [], &[3], 0);
        assert_eq!(exit, EXIT_PANIC);
        assert_eq!(regs[1], 5, "reg[dst]==reg[base] must hold the new immediate");
        assert_eq!(regs[2], 7, "addr must have used base's pre-write value (1) + offset (1) = 2");
        assert_eq!(out.pc, 4 * 4);
    }

    #[test]
    fn load_imm_and_jump_indirect_halt_sentinel() {
        let mut prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 2, 0, 0, DJUMP_HALT as i64), // 0: reg[2] = 0xFFFF0000
            ri(OP_LOAD_IMM_AND_JUMP_INDIRECT, 1, 2, 0, 55), // 1: dst=reg1, base=reg2, imm=55, offset=0
        ]);
        prog[1].imm2 = 0;
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        let (exit, out) = run_full(&prog, &mut regs, &mut gas, &[], &mut [], &[], 0);
        assert_eq!(exit, EXIT_HALT);
        assert_eq!(regs[1], 55, "reg[dst] must be written even on the halt path");
        assert_eq!(out.pc, 1 * 4, "halt pc must be the djump instruction's own pc");
    }

    #[test]
    fn load_imm_and_jump_indirect_zero_address_panics_but_writes_dst() {
        let mut prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 2, 0, 0, 0),                  // 0: reg[2] = 0
            ri(OP_LOAD_IMM_AND_JUMP_INDIRECT, 1, 2, 0, 33),  // 1: addr=0 -> panic
            ri(OP_PANIC, 0, 0, 0, 0),                        // 2
        ]);
        prog[1].imm2 = 0;
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        let (exit, out) = run_full(&prog, &mut regs, &mut gas, &[], &mut [], &[], 0);
        assert_eq!(exit, EXIT_PANIC);
        assert_eq!(regs[1], 33, "register write happens even when the djump then panics on addr==0");
        assert_eq!(out.pc, 1 * 4, "panic pc must be the djump instruction's OWN pc, not a target pc");
    }

    #[test]
    fn load_imm_and_jump_indirect_misaligned_address_panics_but_writes_dst() {
        let mut prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 2, 0, 0, 3),                  // 0: reg[2] = 3 (odd -> misaligned)
            ri(OP_LOAD_IMM_AND_JUMP_INDIRECT, 1, 2, 0, 44),  // 1: addr=3 -> panic
            ri(OP_PANIC, 0, 0, 0, 0),                        // 2
        ]);
        prog[1].imm2 = 0;
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        let (exit, out) = run_full(&prog, &mut regs, &mut gas, &[], &mut [], &[], 0);
        assert_eq!(exit, EXIT_PANIC);
        assert_eq!(regs[1], 44, "register write happens even when the djump then panics on misalignment");
        assert_eq!(out.pc, 1 * 4);
    }

    // ---- Absolute loads (opcodes 52-57) -------------------------------------

    #[test]
    fn absolute_loads_all_widths_and_signedness() {
        // backing[0..8] = [0x80, 1, 2, 3, 4, 5, 6, 7] at region base 0x10000.
        let mut mem = [0x80u8, 1, 2, 3, 4, 5, 6, 7];
        let regions = [Region { base: 0x10000, len: 8, buf_offset: 0, writable: 1 }];

        // LoadU8: zero-extend byte 0 (0x80) -> 0x80 (unsigned, no sign bit set semantics for u8 widening)
        let prog = with_pcs(vec![ri(OP_LOAD_U8, 1, 0, 0, 0x10000), ri(OP_PANIC, 0, 0, 0, 0)]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        let (exit, _) = run_mem(&prog, &mut regs, &mut gas, &regions, &mut mem);
        assert_eq!(exit, EXIT_PANIC);
        assert_eq!(regs[1], 0x80, "LoadU8 must zero-extend");

        // LoadI8: sign-extend byte 0 (0x80 = -128 as i8) -> 0xFFFFFFFFFFFFFF80
        let prog = with_pcs(vec![ri(OP_LOAD_I8, 1, 0, 0, 0x10000), ri(OP_PANIC, 0, 0, 0, 0)]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        let (exit, _) = run_mem(&prog, &mut regs, &mut gas, &regions, &mut mem);
        assert_eq!(exit, EXIT_PANIC);
        assert_eq!(regs[1] as i64, -128, "LoadI8 must sign-extend");

        // LoadU16: bytes [0,1] = 0x80,0x01 LE -> 0x0180
        let prog = with_pcs(vec![ri(OP_LOAD_U16, 1, 0, 0, 0x10000), ri(OP_PANIC, 0, 0, 0, 0)]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        let (exit, _) = run_mem(&prog, &mut regs, &mut gas, &regions, &mut mem);
        assert_eq!(exit, EXIT_PANIC);
        assert_eq!(regs[1], 0x0180, "LoadU16 must zero-extend a positive halfword");

        // LoadI16: bytes [6,7] = 6,7 LE -> 0x0706 (positive, no sign effect) — use bytes [0,1] with high bit set instead.
        // bytes[0,1] = 0x80,0x01 -> 0x0180 (bit15 clear, positive) so use a value with bit15 set: patch mem.
        let mut mem2 = [0xFFu8, 0x80, 0, 0, 0, 0, 0, 0]; // halfword 0x80FF = negative as i16
        let prog = with_pcs(vec![ri(OP_LOAD_I16, 1, 0, 0, 0x10000), ri(OP_PANIC, 0, 0, 0, 0)]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        let (exit, _) = run_mem(&prog, &mut regs, &mut gas, &regions, &mut mem2);
        assert_eq!(exit, EXIT_PANIC);
        assert_eq!(regs[1] as i64, 0x80FFu16 as i16 as i64, "LoadI16 must sign-extend a negative halfword");

        // LoadU32: bytes[0..4] of mem2 = FF,80,0,0 LE -> 0x000080FF
        let prog = with_pcs(vec![ri(OP_LOAD_U32, 1, 0, 0, 0x10000), ri(OP_PANIC, 0, 0, 0, 0)]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        let (exit, _) = run_mem(&prog, &mut regs, &mut gas, &regions, &mut mem2);
        assert_eq!(exit, EXIT_PANIC);
        assert_eq!(regs[1], 0x000080FF, "LoadU32 must zero-extend");

        // LoadI32: use a word with the sign bit set: FF FF FF 80 LE -> 0x80FFFFFF (negative as i32)
        let mut mem3 = [0xFFu8, 0xFF, 0xFF, 0x80, 0, 0, 0, 0];
        let prog = with_pcs(vec![ri(OP_LOAD_I32, 1, 0, 0, 0x10000), ri(OP_PANIC, 0, 0, 0, 0)]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        let (exit, _) = run_mem(&prog, &mut regs, &mut gas, &regions, &mut mem3);
        assert_eq!(exit, EXIT_PANIC);
        assert_eq!(regs[1] as i64, 0x80FFFFFFu32 as i32 as i64, "LoadI32 must sign-extend");
    }

    #[test]
    fn absolute_load_out_of_region_faults() {
        let regions = [Region { base: 0x10000, len: 8, buf_offset: 0, writable: 1 }];
        let mut mem = [0u8; 8];
        let prog = with_pcs(vec![ri(OP_LOAD_U32, 1, 0, 0, 0x20000), ri(OP_PANIC, 0, 0, 0, 0)]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        let (exit, _out) = run_mem(&prog, &mut regs, &mut gas, &regions, &mut mem);
        assert_eq!(exit, EXIT_FAULT);
    }

    #[test]
    fn absolute_stores_all_widths_write_only_the_low_bytes() {
        let regions = [Region { base: 0x10000, len: 8, buf_offset: 0, writable: 1 }];

        // StoreU8: only the low byte of reg[1] is written.
        let mut mem = [0xAAu8; 8];
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 0x1122_3344_5566_7788u64 as i64),
            ri(OP_STORE_U8, 1, 0, 0, 0x10000),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        let (exit, _) = run_mem(&prog, &mut regs, &mut gas, &regions, &mut mem);
        assert_eq!(exit, EXIT_PANIC);
        assert_eq!(mem[0], 0x88, "StoreU8 must write only the low byte");
        assert_eq!(mem[1], 0xAA, "StoreU8 must not touch byte 1");

        // StoreU16: low 2 bytes.
        let mut mem = [0xAAu8; 8];
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 0x1122_3344_5566_7788u64 as i64),
            ri(OP_STORE_U16, 1, 0, 0, 0x10000),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        let (exit, _) = run_mem(&prog, &mut regs, &mut gas, &regions, &mut mem);
        assert_eq!(exit, EXIT_PANIC);
        assert_eq!(&mem[0..2], &[0x88, 0x77]);
        assert_eq!(mem[2], 0xAA);

        // StoreU32: low 4 bytes.
        let mut mem = [0xAAu8; 8];
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 0x1122_3344_5566_7788u64 as i64),
            ri(OP_STORE_U32, 1, 0, 0, 0x10000),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        let (exit, _) = run_mem(&prog, &mut regs, &mut gas, &regions, &mut mem);
        assert_eq!(exit, EXIT_PANIC);
        assert_eq!(&mem[0..4], &[0x88, 0x77, 0x66, 0x55]);
        assert_eq!(mem[4], 0xAA);
    }

    #[test]
    fn absolute_store_to_read_only_region_faults() {
        let regions = [Region { base: 0x10000, len: 8, buf_offset: 0, writable: 0 }];
        let mut mem = [0u8; 8];
        let prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 5),
            ri(OP_STORE_U8, 1, 0, 0, 0x10000),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        let (exit, _out) = run_mem(&prog, &mut regs, &mut gas, &regions, &mut mem);
        assert_eq!(exit, EXIT_FAULT);
    }

    #[test]
    fn store_imm_widths_truncate_the_immediate_value() {
        let regions = [Region { base: 0x10000, len: 8, buf_offset: 0, writable: 1 }];
        let big: i64 = 0x1122_3344_5566_7788u64 as i64;

        let mut mem = [0xAAu8; 8];
        let mut prog = with_pcs(vec![ri(OP_STORE_IMM_U8, 0, 0, 0, 0x10000), ri(OP_PANIC, 0, 0, 0, 0)]);
        prog[0].imm2 = big;
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        let (exit, _) = run_mem(&prog, &mut regs, &mut gas, &regions, &mut mem);
        assert_eq!(exit, EXIT_PANIC);
        assert_eq!(mem[0], 0x88, "StoreImmU8 must truncate the value to its low byte");
        assert_eq!(mem[1], 0xAA, "must not touch adjacent bytes");

        let mut mem = [0xAAu8; 8];
        let mut prog = with_pcs(vec![ri(OP_STORE_IMM_U16, 0, 0, 0, 0x10000), ri(OP_PANIC, 0, 0, 0, 0)]);
        prog[0].imm2 = big;
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        let (exit, _) = run_mem(&prog, &mut regs, &mut gas, &regions, &mut mem);
        assert_eq!(exit, EXIT_PANIC);
        assert_eq!(&mem[0..2], &[0x88, 0x77], "StoreImmU16 must truncate to the low 2 bytes");
        assert_eq!(mem[2], 0xAA);

        let mut mem = [0xAAu8; 8];
        let mut prog = with_pcs(vec![ri(OP_STORE_IMM_U32, 0, 0, 0, 0x10000), ri(OP_PANIC, 0, 0, 0, 0)]);
        prog[0].imm2 = big;
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        let (exit, _) = run_mem(&prog, &mut regs, &mut gas, &regions, &mut mem);
        assert_eq!(exit, EXIT_PANIC);
        assert_eq!(&mem[0..4], &[0x88, 0x77, 0x66, 0x55], "StoreImmU32 must truncate to the low 4 bytes");
        assert_eq!(mem[4], 0xAA);

        let mut mem = [0xAAu8; 8];
        let mut prog = with_pcs(vec![ri(OP_STORE_IMM_U64, 0, 0, 0, 0x10000), ri(OP_PANIC, 0, 0, 0, 0)]);
        prog[0].imm2 = big;
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        let (exit, _) = run_mem(&prog, &mut regs, &mut gas, &regions, &mut mem);
        assert_eq!(exit, EXIT_PANIC);
        assert_eq!(&mem[0..8], &[0x88, 0x77, 0x66, 0x55, 0x44, 0x33, 0x22, 0x11], "StoreImmU64 must write the full 8 bytes, no truncation");
    }

    #[test]
    fn store_imm_out_of_region_faults() {
        let regions = [Region { base: 0x10000, len: 8, buf_offset: 0, writable: 1 }];
        let mut mem = [0u8; 8];
        let mut prog = with_pcs(vec![ri(OP_STORE_IMM_U32, 0, 0, 0, 0x20000), ri(OP_PANIC, 0, 0, 0, 0)]);
        prog[0].imm2 = 42;
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        let (exit, _out) = run_mem(&prog, &mut regs, &mut gas, &regions, &mut mem);
        assert_eq!(exit, EXIT_FAULT);
    }

    #[test]
    fn store_imm_indirect_widths_truncate_and_use_base_plus_offset() {
        let regions = [Region { base: 0x10000, len: 16, buf_offset: 0, writable: 1 }];
        let big: i64 = 0x1122_3344_5566_7788u64 as i64;

        // addr = reg[1] (0x10004) + offset(4) = 0x10008
        let mut mem = [0xAAu8; 16];
        let mut prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 0x10004),
            ri(OP_STORE_IMM_INDIRECT_U32, 1, 0, 0, 4), // base=reg1, offset=4(imm)
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        prog[1].imm2 = big; // value
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        let (exit, _) = run_mem(&prog, &mut regs, &mut gas, &regions, &mut mem);
        assert_eq!(exit, EXIT_PANIC);
        assert_eq!(&mem[8..12], &[0x88, 0x77, 0x66, 0x55], "addr must be base(0x10004)+offset(4)=0x10008 -> backing index 8");
        assert_eq!(mem[12], 0xAA, "must not spill past width 4");

        // Narrower widths at the same addr, truncation check.
        let mut mem = [0xAAu8; 16];
        let mut prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 0x10000),
            ri(OP_STORE_IMM_INDIRECT_U8, 1, 0, 0, 0),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        prog[1].imm2 = big;
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        let (exit, _) = run_mem(&prog, &mut regs, &mut gas, &regions, &mut mem);
        assert_eq!(exit, EXIT_PANIC);
        assert_eq!(mem[0], 0x88);
        assert_eq!(mem[1], 0xAA);

        let mut mem = [0xAAu8; 16];
        let mut prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 0x10000),
            ri(OP_STORE_IMM_INDIRECT_U16, 1, 0, 0, 0),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        prog[1].imm2 = big;
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        let (exit, _) = run_mem(&prog, &mut regs, &mut gas, &regions, &mut mem);
        assert_eq!(exit, EXIT_PANIC);
        assert_eq!(&mem[0..2], &[0x88, 0x77]);
        assert_eq!(mem[2], 0xAA);

        let mut mem = [0xAAu8; 16];
        let mut prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 0x10000),
            ri(OP_STORE_IMM_INDIRECT_U64, 1, 0, 0, 0),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        prog[1].imm2 = big;
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        let (exit, _) = run_mem(&prog, &mut regs, &mut gas, &regions, &mut mem);
        assert_eq!(exit, EXIT_PANIC);
        assert_eq!(&mem[0..8], &[0x88, 0x77, 0x66, 0x55, 0x44, 0x33, 0x22, 0x11]);
    }

    #[test]
    fn store_imm_indirect_negative_offset() {
        // addr = reg[1](0x10008) + offset(-4) = 0x10004.
        let regions = [Region { base: 0x10000, len: 16, buf_offset: 0, writable: 1 }];
        let mut mem = [0xAAu8; 16];
        let mut prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 0x10008),
            ri(OP_STORE_IMM_INDIRECT_U8, 1, 0, 0, -4),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        prog[1].imm2 = 0x42;
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        let (exit, _) = run_mem(&prog, &mut regs, &mut gas, &regions, &mut mem);
        assert_eq!(exit, EXIT_PANIC);
        assert_eq!(mem[4], 0x42);
    }

    #[test]
    fn store_imm_indirect_out_of_region_faults() {
        let regions = [Region { base: 0x10000, len: 8, buf_offset: 0, writable: 1 }];
        let mut mem = [0u8; 8];
        let mut prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 0x20000),
            ri(OP_STORE_IMM_INDIRECT_U32, 1, 0, 0, 0),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        prog[1].imm2 = 7;
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        let (exit, _out) = run_mem(&prog, &mut regs, &mut gas, &regions, &mut mem);
        assert_eq!(exit, EXIT_FAULT);
    }

    #[test]
    fn store_imm_indirect_to_read_only_region_faults() {
        let regions = [Region { base: 0x10000, len: 8, buf_offset: 0, writable: 0 }];
        let mut mem = [0u8; 8];
        let mut prog = with_pcs(vec![
            ri(OP_LOAD_IMM64, 1, 0, 0, 0x10000),
            ri(OP_STORE_IMM_INDIRECT_U8, 1, 0, 0, 0),
            ri(OP_PANIC, 0, 0, 0, 0),
        ]);
        prog[1].imm2 = 7;
        let mut regs = [0u64; 13];
        let mut gas = 100i64;
        let (exit, _out) = run_mem(&prog, &mut regs, &mut gas, &regions, &mut mem);
        assert_eq!(exit, EXIT_FAULT);
    }
    mod ecalli_tests {
        use super::*;
        #[repr(C)]
        struct TestHostCtx {
            regs: *mut u64,
            gas: *mut i64,
            calls: *mut Vec<(u64, u32)>,
        }

        extern "C" fn test_host_fn(ctx: *mut std::ffi::c_void, host_call_id: u64, pc: u32) -> i64 {
            unsafe {
                let ctx = &*(ctx as *mut TestHostCtx);
                (*ctx.calls).push((host_call_id, pc));
                match host_call_id {
                    0 => {
                        let r7 = *ctx.regs.add(7);
                        *ctx.regs.add(7) = r7 + 1000;
                        let g = *ctx.gas;
                        *ctx.gas = g - 5; // handler-side extra gas charge, visible via the cell
                        HOST_CONTINUE
                    }
                    1 => HOST_CONTINUE,
                    2 => HOST_PANIC,
                    3 => {
                        *ctx.gas = -1;
                        HOST_OOG
                    }
                    4 => {
                        // Trash every caller-saved scratch register the emitted code uses: it must not rely on
                        // any of them across a host call.
                        #[cfg(target_arch = "aarch64")]
                        std::arch::asm!(
                            "mov x8, {p}", "mov x9, {p}", "mov x10, {p}",
                            "mov x13, {p}", "mov x14, {p}", "mov x15, {p}",
                            "mov x16, {p}", "mov x17, {p}",
                            p = in(reg) 0xDEADBEEFu64,
                            out("x8") _, out("x9") _, out("x10") _,
                            out("x13") _, out("x14") _, out("x15") _,
                            out("x16") _, out("x17") _,
                        );
                        #[cfg(target_arch = "x86_64")]
                        std::arch::asm!(
                            "mov rcx, {p}", "mov rdx, {p}", "mov rsi, {p}", "mov rdi, {p}",
                            "mov r8, {p}", "mov r9, {p}", "mov r10, {p}", "mov r11, {p}",
                            p = in(reg) 0xDEADBEEFu64,
                            out("rcx") _, out("rdx") _, out("rsi") _, out("rdi") _,
                            out("r8") _, out("r9") _, out("r10") _, out("r11") _,
                        );
                        HOST_CONTINUE
                    }
                    5 => 99, // unrecognized positive status (3 is now HOST_OOG_NEXT)
                    6 => -1, // unrecognized negative status
                    7 => {
                        *ctx.gas = 0;
                        HOST_OOG_NEXT
                    }
                    _ => HOST_PANIC,
                }
            }
        }

        #[test]
        fn forced_out_of_gas_status_reports_the_next_instructions_pc() {
            let prog = ecalli_then_trap(7);
            let mut regs = [5u64; 13];
            let mut gas = 100i64;
            let mut calls = Vec::new();
            let (exit, out) = run_with_ctx(&prog, &mut regs, &mut gas, Some(test_host_fn), &mut calls);
            assert_eq!(calls, vec![(7u64, 0u32)]);
            assert_eq!(exit, EXIT_OOG);
            assert_eq!(out.pc, 4, "the Panic at index 1, i.e. the resume point");
            assert_eq!(gas, 0, "the handler's drained value survives the exit");
        }

        #[test]
        fn plain_host_oog_status_still_reports_the_ecallis_own_pc() {
            let prog = ecalli_then_trap(3);
            let mut regs = [5u64; 13];
            let mut gas = 100i64;
            let mut calls = Vec::new();
            let (exit, out) = run_with_ctx(&prog, &mut regs, &mut gas, Some(test_host_fn), &mut calls);
            assert_eq!(exit, EXIT_OOG);
            assert_eq!(out.pc, 0, "the ecalli's own pc — the call never ran to completion");
            assert_eq!(gas, -1);
        }

        fn ecalli_then_trap(host_id: i64) -> Vec<RawInstr> {
            with_pcs(vec![ri(OP_ECALLI, 0, 0, 0, host_id), ri(OP_PANIC, 0, 0, 0, 0)])
        }

        fn run_with_ctx(
            prog: &[RawInstr],
            regs: &mut [u64; 13],
            gas: &mut i64,
            host_fn: Option<HostFn>,
            calls: &mut Vec<(u64, u32)>,
        ) -> (u32, ExecOut) {
            let mut ctx = TestHostCtx { regs: regs.as_mut_ptr(), gas: gas as *mut i64, calls: calls as *mut _ };
            run_full_with_host(
                prog,
                regs_unsafe_alias(regs),
                gas,
                &[],
                &mut [],
                &[],
                0,
                (prog.len() as u32) * 4,
                host_fn,
                &mut ctx as *mut TestHostCtx as *mut std::ffi::c_void,
            )
        }

        fn regs_unsafe_alias(regs: &mut [u64; 13]) -> &mut [u64; 13] {
            unsafe { &mut *(regs as *mut [u64; 13]) }
        }

        #[test]
        fn continue_status_falls_through_and_the_handlers_register_write_is_visible() {
            let prog = ecalli_then_trap(0);
            let mut regs = [0u64; 13];
            let mut gas = 100i64;
            let mut calls = Vec::new();
            let (exit, out) = run_with_ctx(&prog, &mut regs, &mut gas, Some(test_host_fn), &mut calls);
            assert_eq!(calls, vec![(0u64, 0u32)]); // called once, at the Ecalli's own pc
            assert_eq!(exit, EXIT_PANIC); // fell through into the Panic at instruction 1
            assert_eq!(out.pc, 4); // the SECOND instruction's pc, not the Ecalli's — proves fallthrough
            assert_eq!(regs[7], 1000); // the handler's register write survived the upcall
            assert_eq!(gas, 100 - 7);
        }

        #[test]
        fn panic_status_exits_panic_at_the_ecalli_instructions_own_pc() {
            let prog = ecalli_then_trap(2);
            let mut regs = [5u64; 13];
            let mut gas = 100i64;
            let mut calls = Vec::new();
            let (exit, out) = run_with_ctx(&prog, &mut regs, &mut gas, Some(test_host_fn), &mut calls);
            assert_eq!(calls, vec![(2u64, 0u32)]);
            assert_eq!(exit, EXIT_PANIC);
            assert_eq!(out.pc, 0);
            assert_eq!(gas, 100 - 2); // one block ([Ecalli, Panic]) charged once at entry
        }

        #[test]
        fn oog_status_exits_oog_with_the_handlers_gas_cell_write_preserved() {
            let prog = ecalli_then_trap(3);
            let mut regs = [5u64; 13];
            let mut gas = 100i64;
            let mut calls = Vec::new();
            let (exit, out) = run_with_ctx(&prog, &mut regs, &mut gas, Some(test_host_fn), &mut calls);
            assert_eq!(calls, vec![(3u64, 0u32)]);
            assert_eq!(exit, EXIT_OOG);
            assert_eq!(out.pc, 0); // same PC MODEL as the panic case
            assert_eq!(gas, -1);
        }

        #[test]
        fn unrecognized_positive_status_default_panics_carried_over_task_17_hardening() {
            let prog = ecalli_then_trap(5);
            let mut regs = [5u64; 13];
            let mut gas = 100i64;
            let mut calls = Vec::new();
            let (exit, out) = run_with_ctx(&prog, &mut regs, &mut gas, Some(test_host_fn), &mut calls);
            assert_eq!(calls, vec![(5u64, 0u32)]);
            assert_eq!(exit, EXIT_PANIC);
            assert_eq!(out.pc, 0); // the Ecalli's own pc, same PC MODEL as a real panic
            assert_eq!(gas, 100 - 2); // the [Ecalli, Panic] block's single entry charge — no stale/handler gas write on this path
        }

        #[test]
        fn unrecognized_negative_status_default_panics_carried_over_task_17_hardening() {
            let prog = ecalli_then_trap(6);
            let mut regs = [5u64; 13];
            let mut gas = 100i64;
            let mut calls = Vec::new();
            let (exit, out) = run_with_ctx(&prog, &mut regs, &mut gas, Some(test_host_fn), &mut calls);
            assert_eq!(calls, vec![(6u64, 0u32)]);
            assert_eq!(exit, EXIT_PANIC);
            assert_eq!(out.pc, 0);
            assert_eq!(gas, 100 - 2); // one block ([Ecalli, Panic]) charged once at entry
        }

        #[test]
        fn null_host_fn_would_be_a_bug_but_a_program_with_no_ecalli_is_unaffected() {
            let prog = with_pcs(vec![
                ri(OP_LOAD_IMM64, 3, 0, 0, 0x1122334455667788u64 as i64),
                ri(OP_PANIC, 0, 0, 0, 0),
            ]);
            let mut regs = [0u64; 13];
            let mut gas = 100i64;
            let (exit, out) = run_full_with_host(&prog, &mut regs, &mut gas, &[], &mut [], &[], 0, 8, None, std::ptr::null_mut());
            assert_eq!(exit, EXIT_PANIC);
            assert_eq!(out.pc, 4);
            assert_eq!(regs[3], 0x1122334455667788u64);
            assert_eq!(gas, 100 - 2);
        }

        #[test]
        fn gas_cell_integrity_handler_charge_is_visible_to_a_subsequent_ecalli_in_the_same_program() {
            let prog = with_pcs(vec![
                ri(OP_ECALLI, 0, 0, 0, 0),
                ri(OP_ECALLI, 0, 0, 0, 1),
                ri(OP_PANIC, 0, 0, 0, 0),
            ]);
            let mut regs = [0u64; 13];
            let mut gas = 100i64;
            let mut calls = Vec::new();
            let (exit, out) = run_with_ctx(&prog, &mut regs, &mut gas, Some(test_host_fn), &mut calls);
            assert_eq!(calls, vec![(0u64, 0u32), (1u64, 4u32)]);
            assert_eq!(exit, EXIT_PANIC);
            assert_eq!(out.pc, 8);
            // 1 (ecalli0) + 5 (handler charge) + 1 (ecalli1) + 1 (panic) = 8.
            assert_eq!(gas, 100 - 8);
        }

        #[test]
        fn register_file_integrity_all_regs_preserved_across_upcall_unless_the_handler_writes_them() {
            let prog = ecalli_then_trap(1); // host_id=1: CONTINUE, no-op — touches nothing
            let mut regs: [u64; 13] = std::array::from_fn(|i| 0x1000_0000_0000_0000u64 + i as u64);
            let expected = regs;
            let mut gas = 100i64;
            let mut calls = Vec::new();
            let (exit, _out) = run_with_ctx(&prog, &mut regs, &mut gas, Some(test_host_fn), &mut calls);
            assert_eq!(exit, EXIT_PANIC);
            assert_eq!(regs, expected, "a no-op handler must leave every one of the 13 registers untouched");
        }

        #[test]
        fn register_file_integrity_survives_a_handler_that_clobbers_every_scratch_register() {
            let prog = ecalli_then_trap(4); // host_id=4: CONTINUE, clobbers x8-x17 with poison
            let mut regs: [u64; 13] = std::array::from_fn(|i| 0x2000_0000_0000_0000u64 + i as u64 * 7);
            let expected = regs;
            let mut gas = 100i64;
            let mut calls = Vec::new();
            let (exit, out) = run_with_ctx(&prog, &mut regs, &mut gas, Some(test_host_fn), &mut calls);
            assert_eq!(exit, EXIT_PANIC);
            assert_eq!(out.pc, 4);
            assert_eq!(regs, expected, "a scratch-register-clobbering handler must not corrupt the PVM register file");
        }

        #[test]
        fn stack_alignment_smoke_many_ecallis_in_a_loop_do_not_crash_or_corrupt_state() {
            let prog = with_pcs(vec![
                ri(OP_ECALLI, 0, 0, 0, 1), // no-op CONTINUE, cheap
                ri(OP_JUMP, 0, 0, 0, 0),   // loop back to instruction 0
            ]);
            let mut regs = [0u64; 13];
            let mut gas = 10_000i64;
            let mut calls = Vec::new();
            let (exit, out) = run_with_ctx(&prog, &mut regs, &mut gas, Some(test_host_fn), &mut calls);
            assert_eq!(exit, EXIT_OOG);
            assert_eq!(calls.len(), 5000); // 10000 gas / 2 per iteration ([Ecalli, Jump] is one block)
            assert_eq!(gas, 0); // the 5001st entry cannot afford the block; gas is left as-is
            assert_eq!(out.pc, 0); // OOG attributes to the block leader (the Ecalli)
        }

        #[test]
        fn a_call_log_static_thread_local_style_context_round_trips_pc_across_many_distinct_sites() {
            let prog = with_pcs(vec![
                ri(OP_ECALLI, 0, 0, 0, 1),
                ri(OP_ECALLI, 0, 0, 0, 1),
                ri(OP_ECALLI, 0, 0, 0, 1),
                ri(OP_PANIC, 0, 0, 0, 0),
            ]);
            let mut regs = [0u64; 13];
            let mut gas = 100i64;
            let mut calls = Vec::new();
            let (exit, out) = run_with_ctx(&prog, &mut regs, &mut gas, Some(test_host_fn), &mut calls);
            assert_eq!(exit, EXIT_PANIC);
            assert_eq!(out.pc, 12);
            assert_eq!(calls, vec![(1u64, 0u32), (1u64, 4u32), (1u64, 8u32)]);
        }
    }
}

#[cfg(test)]
mod compile_reject_tests {
    use super::*;

    fn run(prog: &[RawInstr], regs: &mut [u64; 13], gas: &mut i64, jt: &[u32], entry_index: u32) -> (u32, ExecOut) {
        let code_len = prog.iter().map(|i| i.pc).max().map(|m| m + 4).unwrap_or(0);
        let prog = with_block_gas(prog, jt);
        let blk = unsafe {
            pvm_compile(
                prog.as_ptr(),
                prog.len(),
                if jt.is_empty() { std::ptr::null() } else { jt.as_ptr() },
                jt.len(),
                code_len,
            )
        };
        assert!(!blk.is_null(), "compile must succeed");
        let mut out = ExecOut::default();
        let exit = unsafe {
            pvm_execute(
                blk,
                regs.as_mut_ptr(),
                gas as *mut i64,
                std::ptr::null(),
                0,
                std::ptr::null_mut(),
                12,
                entry_index,
                &mut out as *mut ExecOut,
                None,
                std::ptr::null_mut(),
            )
        };
        unsafe { pvm_free(blk) };
        (exit, out)
    }

    fn build_add_chain(n: usize) -> Vec<RawInstr> {
        let mut prog: Vec<RawInstr> = (0..n - 1)
            .map(|i| RawInstr { opcode: OP_ADD_IMM64, a: 1, b: 1, c: 0, pc: (i * 3) as u32, imm: 1, imm2: 0, block_gas: 0 })
            .collect();
        prog.push(RawInstr { opcode: OP_PANIC, a: 0, b: 0, c: 0, pc: ((n - 1) * 3) as u32, imm: 0, imm2: 0, block_gas: 0 });
        prog
    }

    #[test]
    fn oversized_program_now_compiles_and_runs_correctly() {
        let n = 5000usize;
        let prog = build_add_chain(n);
        let mut regs = [0u64; 13];
        let mut gas = 1_000_000i64;
        let (exit, out) = run(&prog, &mut regs, &mut gas, &[], 0);
        assert_eq!(exit, EXIT_PANIC, "program ends in an explicit Panic terminator");
        assert_eq!(regs[1], (n - 1) as u64, "r1 must have been incremented once per AddImm64 (n-1 of them)");
        assert_eq!(out.pc, ((n - 1) * 3) as u32, "reported pc must be the trailing Panic's own pc");
        assert_eq!(gas, 1_000_000 - n as i64, "1 gas charged per instruction, n instructions total");
    }

    #[test]
    fn entry_index_deep_into_large_program_dispatches_correctly() {
        let n = 6000usize;
        let prog = build_add_chain(n);
        let entry: u32 = 5500; // deep past the old 4096 imm12 ceiling
        let mut regs = [0u64; 13];
        let mut gas = 1_000_000i64;
        let (exit, out) = run(&prog, &mut regs, &mut gas, &[], entry);
        assert_eq!(exit, EXIT_PANIC);
        let expected_increments = (n - 1 - entry as usize) as u64;
        assert_eq!(regs[1], expected_increments, "must execute only the suffix starting at entry_index, not the whole program");
        assert_eq!(out.pc, ((n - 1) * 3) as u32);
        assert_eq!(gas, 1_000_000 - n as i64);
    }

    #[test]
    fn entry_index_one_on_large_program_dispatches_correctly() {
        let n = 6000usize;
        let prog = build_add_chain(n);
        let mut regs = [0u64; 13];
        let mut gas = 1_000_000i64;
        let (exit, out) = run(&prog, &mut regs, &mut gas, &[], 1);
        assert_eq!(exit, EXIT_PANIC);
        let expected_increments = (n - 2) as u64; // instructions [1, n-1) execute
        assert_eq!(regs[1], expected_increments, "entry_index=1 must skip only instruction 0, running [1..n-1)");
        assert_eq!(out.pc, ((n - 1) * 3) as u32);
        assert_eq!(gas, 1_000_000 - n as i64); // whole-block charge, see above
    }

    #[test]
    fn djump_to_high_instruction_index_via_table() {
        let target: usize = 5000;
        let n = target + 2; // filler [2..target) skipped, target writes, target+1 = Panic
        let mut prog: Vec<RawInstr> = Vec::with_capacity(n);
        prog.push(RawInstr { opcode: OP_LOAD_IMM64, a: 1, b: 0, c: 0, pc: 0, imm: 2, imm2: 0, block_gas: 0 });
        prog.push(RawInstr { opcode: OP_JUMP_INDIRECT, a: 1, b: 0, c: 0, pc: 4, imm: 0, imm2: 0, block_gas: 0 });
        for i in 2..target {
            // filler: writes a sentinel this test asserts was NEVER executed
            prog.push(RawInstr { opcode: OP_LOAD_IMM64, a: 2, b: 0, c: 0, pc: (i * 4) as u32, imm: 999, imm2: 0, block_gas: 0 });
        }
        prog.push(RawInstr { opcode: OP_LOAD_IMM64, a: 2, b: 0, c: 0, pc: (target * 4) as u32, imm: 7, imm2: 0, block_gas: 0 }); // target
        prog.push(RawInstr { opcode: OP_PANIC, a: 0, b: 0, c: 0, pc: ((target + 1) * 4) as u32, imm: 0, imm2: 0, block_gas: 0 });
        let jt = vec![target as u32]; // table[0] = target
        let mut regs = [0u64; 13];
        let mut gas = 1_000_000i64;
        let (exit, out) = run(&prog, &mut regs, &mut gas, &jt, 0);
        assert_eq!(exit, EXIT_PANIC);
        assert_eq!(regs[2], 7, "djump must land on the high-index target, not fall through the filler (which would leave r2=999)");
        assert_eq!(out.pc, ((target + 1) * 4) as u32);
    }

    #[test]
    fn offsets_table_mixed_instruction_sizes_no_off_by_one() {
        let n = 11usize; // 10 body instructions + Panic
        let mut prog: Vec<RawInstr> = Vec::with_capacity(n);
        for i in 0..10usize {
            let reg = (i / 2 + 1) as u32; // pair p=i/2 writes reg[p+1]: regs 1,1,2,2,3,3,4,4,5,5
            if i % 2 == 0 {
                prog.push(RawInstr { opcode: OP_LOAD_IMM64, a: reg, b: 0, c: 0, pc: (i * 4) as u32, imm: (1000 + i) as i64, imm2: 0, block_gas: 0 });
            } else {
                prog.push(RawInstr { opcode: OP_ADD_IMM64, a: reg, b: reg, c: 0, pc: (i * 4) as u32, imm: (2000 + i) as i64, imm2: 0, block_gas: 0 });
            }
        }
        prog.push(RawInstr { opcode: OP_PANIC, a: 0, b: 0, c: 0, pc: (10 * 4) as u32, imm: 0, imm2: 0, block_gas: 0 });

        {
            let mut regs = [0u64; 13];
            let mut gas = 1_000_000i64;
            let (exit, _out) = run(&prog, &mut regs, &mut gas, &[], 0);
            assert_eq!(exit, EXIT_PANIC);
            assert_eq!(regs[1], 1000 + 2001, "index 0 (LoadImm64) then index 1 (AddImm64) on reg[1]");
            assert_eq!(regs[2], 1002 + 2003, "index 2 then index 3 on reg[2]");
            assert_eq!(regs[3], 1004 + 2005, "index 4 then index 5 on reg[3]");
            assert_eq!(regs[4], 1006 + 2007, "index 6 then index 7 on reg[4]");
            assert_eq!(regs[5], 1008 + 2009, "index 8 then index 9 on reg[5]");
        }

        {
            let mut regs = [0u64; 13];
            let mut gas = 1_000_000i64;
            let (exit, _out) = run(&prog, &mut regs, &mut gas, &[], 6);
            assert_eq!(exit, EXIT_PANIC);
            for r in 1..=3 {
                assert_eq!(regs[r], 0, "reg[{r}] is written only by skipped instructions [0..6) — entry_index=6 must not execute them");
            }
            assert_eq!(regs[4], 1006 + 2007, "reg[4]: index 6 (LoadImm64, entry point) then index 7 (AddImm64) — proves entry_offsets[6] points at instruction 6's OWN code, not a neighbor's");
            assert_eq!(regs[5], 1008 + 2009, "index 8 then 9 on reg[5], unaffected by entry point");
        }

        {
            let mut regs = [0u64; 13];
            let mut gas = 1_000_000i64;
            let (exit, _out) = run(&prog, &mut regs, &mut gas, &[], 7);
            assert_eq!(exit, EXIT_PANIC);
            assert_eq!(regs[4], 2007, "entry_index=7 must run ONLY AddImm64 (reg[4] = 0 + 2007), never index 6's LoadImm64 (which would make it 1006+2007)");
            assert_eq!(regs[1], 0);
            assert_eq!(regs[2], 0);
            assert_eq!(regs[3], 0);
            assert_eq!(regs[5], 1008 + 2009, "reg[5] (pair 4) is entirely after the entry point and must be unaffected");
        }
    }

    fn adds_then_panic(n: usize) -> (Vec<RawInstr>, u32) {
        let mut prog: Vec<RawInstr> = (0..n)
            .map(|i| RawInstr { opcode: OP_ADD_IMM64, a: 1, b: 1, c: 0, pc: (i * 4) as u32, imm: 1, imm2: 0, block_gas: 0 })
            .collect();
        prog.push(RawInstr { opcode: OP_PANIC, a: 0, b: 0, c: 0, pc: (n * 4) as u32, imm: 0, imm2: 0, block_gas: 0 });
        (with_block_gas(&prog, &[]), ((n + 1) * 4) as u32)
    }

    #[test]
    fn a_compiled_block_reports_the_native_memory_it_keeps() {
        let (prog, code_len) = adds_then_panic(2000);
        let blk = unsafe { pvm_compile(prog.as_ptr(), prog.len(), std::ptr::null(), 0, code_len) };
        assert!(!blk.is_null());
        let bytes = unsafe { pvm_block_bytes(blk) };
        assert!(bytes > 8 * 1024 + 4 * 2001, "reported {bytes}");
        assert_eq!(unsafe { pvm_block_bytes(std::ptr::null()) }, 0);
        unsafe { pvm_free(blk) };
    }

    #[test]
    fn a_program_whose_machine_code_would_pass_the_limit_is_not_compiled() {
        let (prog, code_len) = adds_then_panic(2000);
        let ops = decode(&prog).expect("decodes");
        let pcs: Vec<u32> = prog.iter().map(|i| i.pc).collect();
        let gas: Vec<i64> = prog.iter().map(|i| i.block_gas).collect();
        let code_bytes = native_backend()
            .emit_program(&ops, &pcs, &gas, &[], std::ptr::null(), std::ptr::null(), code_len, usize::MAX)
            .expect("compiles without a limit")
            .0
            .len();
        assert!(code_bytes > 8 * 1024);
        assert!(compile_bounded(&prog, &[], code_len, code_bytes).is_some(), "code of exactly the limit is kept");
        assert!(compile_bounded(&prog, &[], code_len, code_bytes - 1).is_none());
        assert!(compile_bounded(&prog, &[], code_len, 8 * 1024).is_none());
    }

    #[test]
    fn emission_stops_within_an_instruction_of_the_limit_even_inside_one_long_block() {
        let (prog, code_len) = adds_then_panic(50_000);
        let ops = decode(&prog).expect("decodes");
        let pcs: Vec<u32> = prog.iter().map(|i| i.pc).collect();
        let gas: Vec<i64> = prog.iter().map(|i| i.block_gas).collect();
        let whole = native_backend()
            .emit_program(&ops, &pcs, &gas, &[], std::ptr::null(), std::ptr::null(), code_len, usize::MAX)
            .expect("compiles without a limit")
            .0
            .len();
        for limit in [16 * 1024, whole * 3 / 4, whole - 64] {
            match native_backend().emit_program(&ops, &pcs, &gas, &[], std::ptr::null(), std::ptr::null(), code_len, limit) {
                Err(EmitError::TooLarge { emitted }) => {
                    assert!(emitted > limit && emitted <= limit + 1024, "limit {limit}: stopped at {emitted}")
                }
                other => panic!("limit {limit}: expected TooLarge, got {:?}", other.map(|x| x.0.len())),
            }
        }
    }

    #[test]
    fn large_program_with_ecallis_gas_accounting_is_exact() {
        #[repr(C)]
        struct Ctx {
            calls: u64,
        }
        extern "C" fn host_fn(ctx: *mut std::ffi::c_void, _host_call_id: u64, _pc: u32) -> i64 {
            unsafe {
                let ctx = &mut *(ctx as *mut Ctx);
                ctx.calls += 1;
            }
            HOST_CONTINUE
        }

        let n = 10000usize; // well past the old 4096 cap and past 1MiB of code
        let mut prog: Vec<RawInstr> = Vec::with_capacity(n + 1);
        let mut ecalli_count = 0u64;
        for i in 0..n {
            if i % 7 == 0 {
                prog.push(RawInstr { opcode: OP_ECALLI, a: 0, b: 0, c: 0, pc: (i * 4) as u32, imm: 1, imm2: 0, block_gas: 0 });
                ecalli_count += 1;
            } else {
                prog.push(RawInstr { opcode: OP_ADD_IMM64, a: 1, b: 1, c: 0, pc: (i * 4) as u32, imm: 1, imm2: 0, block_gas: 0 });
            }
        }
        prog.push(RawInstr { opcode: OP_PANIC, a: 0, b: 0, c: 0, pc: (n * 4) as u32, imm: 0, imm2: 0, block_gas: 0 });
        let code_len = ((n + 1) * 4) as u32;

        let prog = with_block_gas(&prog, &[]);
        let blk = unsafe { pvm_compile(prog.as_ptr(), prog.len(), std::ptr::null(), 0, code_len) };
        assert!(!blk.is_null(), "large Ecalli-mixed program must compile (trampolines must prevent ImpossibleRelocation)");

        let mut regs = [0u64; 13];
        let mut gas: i64 = 1_000_000;
        let mut out = ExecOut::default();
        let mut ctx = Ctx { calls: 0 };
        let exit = unsafe {
            pvm_execute(
                blk,
                regs.as_mut_ptr(),
                &mut gas as *mut i64,
                std::ptr::null(),
                0,
                std::ptr::null_mut(),
                12,
                0,
                &mut out as *mut ExecOut,
                Some(host_fn),
                &mut ctx as *mut Ctx as *mut std::ffi::c_void,
            )
        };
        unsafe { pvm_free(blk) };

        assert_eq!(exit, EXIT_PANIC, "program ends in an explicit Panic terminator");
        assert_eq!(ctx.calls, ecalli_count, "every Ecalli site must have invoked the host handler exactly once");
        // The whole program is one basic block of n+1 instructions, charged once
        // at entry: exactly n+1 gas, no more, no less - trampolines must not add
        // or skip a charge, and the Ecalli upcalls must not re-charge on resume.
        assert_eq!(gas, 1_000_000 - (n as i64) - 1);
        // AddImm64 count = n - ecalli_count (non-Ecalli slots).
        let add_count = (n as u64) - ecalli_count;
        assert_eq!(regs[1], add_count, "r1 must equal exactly the number of AddImm64 instructions executed");
    }

    #[test]
    fn large_program_many_djumps_through_large_jump_table_all_land_correctly() {
        let jt_len: u32 = 1200;
        let mut prog: Vec<RawInstr> = Vec::new();
        let mut pc = 0u32;
        let mut djump_site_of_slot: Vec<usize> = Vec::with_capacity(jt_len as usize);
        for s in 0..jt_len {
            for _ in 0..4 {
                prog.push(RawInstr { opcode: OP_ADD_IMM64, a: 3, b: 3, c: 0, pc, imm: 1, imm2: 0, block_gas: 0 });
                pc += 4;
            }
            prog.push(RawInstr { opcode: OP_LOAD_IMM64, a: 1, b: 0, c: 0, pc, imm: ((s as i64) + 1) * 2, imm2: 0, block_gas: 0 });
            pc += 4;
            djump_site_of_slot.push(prog.len()); // index of the JumpIndirect instruction about to be pushed
            prog.push(RawInstr { opcode: OP_JUMP_INDIRECT, a: 1, b: 0, c: 0, pc, imm: 0, imm2: 0, block_gas: 0 });
            pc += 4;
        }
        let tail_start = prog.len() as u32;
        let mut jt: Vec<u32> = Vec::with_capacity(jt_len as usize);
        for s in 0..jt_len {
            jt.push(tail_start + s * 2); // slot s -> its own LoadImm64;Panic pair
            prog.push(RawInstr { opcode: OP_LOAD_IMM64, a: 2, b: 0, c: 0, pc, imm: (10000 + s) as i64, imm2: 0, block_gas: 0 });
            pc += 4;
            prog.push(RawInstr { opcode: OP_PANIC, a: 0, b: 0, c: 0, pc, imm: 0, imm2: 0, block_gas: 0 });
            pc += 4;
        }

        let mut gas: i64 = 10_000_000;
        for (slot, &djump_idx) in djump_site_of_slot.iter().enumerate() {
            let entry = (djump_idx - 1) as u32;
            let mut r = [0u64; 13];
            let (exit, _out) = run(&prog, &mut r, &mut gas, &jt, entry);
            assert_eq!(exit, EXIT_PANIC, "slot {slot} (entry={entry}) must reach its tail Panic");
            let expected_tag = (10000 + slot) as u64;
            assert_eq!(
                r[2], expected_tag,
                "slot {slot} (entry={entry}) djumped to the WRONG tail — expected tag {expected_tag}, got {} (jump table has {} entries, code_len driven by pc={pc})",
                r[2], jt_len
            );
        }
    }
}
