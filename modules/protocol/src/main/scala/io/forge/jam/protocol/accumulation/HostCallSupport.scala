package io.forge.jam.protocol.accumulation


import io.forge.jam.protocol.pvmhost.PvmInstance
import io.forge.jam.protocol.state.StateKey
import io.forge.jam.core.ChainConfig
import io.forge.jam.core.JamBytes
import io.forge.jam.core.LittleEndian
import io.forge.jam.core.types.service.ServiceInfo
import spire.math.ULong

/** Shared low-level support for the accumulation host-call families:
  * register access and spec-argument decoding,
  * guest-memory read/write, little-endian codec helpers, and service
  * threshold-balance arithmetic. Mixed into [[AccumulationHostCalls]] via
  * [[StorageHostCalls]] / [[PrivilegedHostCalls]].
  */
private[accumulation] trait HostCallSupport:
  def context: AccumulationContext
  def operands: List[AccumulationOperand]
  def config: ChainConfig

  /** Get register value from PVM instance as ULong. Gray Paper register
    * mapping: r7=A0 (first arg/return), r8=A1, r9=A2, r10=A3, r11=A4, r12=A5
    */
  protected def getReg(instance: PvmInstance, reg: Int): ULong =
    ULong(instance.reg(reg))

  /** Set register value in PVM instance.
    */
  protected def setReg(instance: PvmInstance, reg: Int, value: ULong): Unit =
    instance.setReg(reg, value.signed)

  /** Read a register as an offset/length argument and clamp it to
    * `available` using unsigned-64-bit min(), i.e.
    * `f = min(f_0, len(v))` / `l = min(z, len(v) - f)`. `available`
    * is a non-negative buffer length (always <= Int.MaxValue), so the clamped
    * result fits in a non-negative Int. A normal small register value <=
    * `available` is returned unchanged; a huge value (e.g. 2^32) clamps to
    * `available` instead of truncating to a wrong/negative 32-bit number.
    */
  protected def argClampedLen(
      instance: PvmInstance,
      reg: Int,
      available: Long
  ): Int =
    val v = getReg(instance, reg)
    val cap = ULong(available)
    (if v < cap then v else cap).toLong.toInt

  /** Fresh copy of `value[offset ..+ length]`, without materialising the rest of
    * `value`. `offset` and `length` must already be clamped by [[argClampedLen]]
    * (`offset <= |value|`, `length <= |value| - offset`).
    */
  protected def requestedSlice(value: JamBytes, offset: Int, length: Int): Array[Byte] =
    val out = new Array[Byte](length)
    value.copyToArray(out, 0, offset, length)
    out

  /** Read a register as a full-width (unsigned 64-bit) service id. Does NOT mask
    * to 32 bits; the full register is compared against the `2^64 - 1`
    * sentinel and against the `Nbits(32)` bound, so masking would conflate
    * distinct destinations (e.g. `2^32 + d` vs `d`).
    */
  protected def argServiceId(instance: PvmInstance, reg: Int): ULong =
    getReg(instance, reg)

  protected def argServiceOrSelf(instance: PvmInstance, reg: Int): Long =
    val v = instance.reg(reg)
    if v == -1L then context.serviceIndex else v

  protected def effectiveSupervisor(d: Long): Long =
    ServiceAccount.effectiveSupervisor(context.x.accounts, d)

  protected def supervises(d: Long): Boolean =
    context.serviceIndex == effectiveSupervisor(d)

  protected def mayModify(d: Long): Boolean =
    context.serviceIndex == d || supervises(d)

  /** Read a register as a value constrained to `Nbits(32)`
    * (preimage lengths, counts, core/service indices used as array bounds).
    * Returns the value as a Long when it fits in 32 bits, or `None` when it is
    * `>= 2^32` so the caller can apply its out-of-range handling (panic
    * or WHO) instead of silently truncating. A healthy small value is returned
    * unchanged.
    */
  protected def argU32(instance: PvmInstance, reg: Int): Option[Long] =
    val v = getReg(instance, reg)
    if v > ULong(0xffffffffL) then None else Some(v.toLong)

  /** Read a register as a guest memory address, see [[io.forge.jam.protocol.pvmhost.PvmRunner.memAddr]]. */
  protected def argAddr(instance: PvmInstance, reg: Int): Int =
    io.forge.jam.protocol.pvmhost.PvmRunner.memAddr(instance.reg(reg))

  /** z ∈ N_P: query, solicit, forget, provide and new return HUH otherwise. */
  protected def inPreimageLen(z: ULong): Boolean =
    z < ULong(io.forge.jam.core.constants.PreimageLenBound)

  protected def panic(message: String): Nothing =
    throw new io.forge.jam.protocol.HostCallPanic(message)

  protected def decodePreimageInfoOrPanic(
      label: String,
      raw: JamBytes
  ): List[Long] =
    try StateKey.decodePreimageInfoValue(raw)
    catch
      case _: IllegalStateException | _: IndexOutOfBoundsException |
          _: io.forge.jam.core.codec.CodecDecodingException =>
        panic(s"$label PANIC: malformed preimage-info value at guest-chosen state key")

  protected def loadPreimageTimeslots(
      existing: Option[PreimageRequest],
      readRaw: => Option[JamBytes],
      label: String
  ): Option[List[Long]] =
    existing match
      case Some(req) => Some(req.requestedAt)
      case None      => readRaw.map(raw => decodePreimageInfoOrPanic(label, raw))

  protected def readGuestBytes(
      instance: PvmInstance,
      address: Int,
      lengthU: ULong,
      label: String
  ): Array[Byte] =
    if lengthU > ULong(Int.MaxValue.toLong) then
      panic(
        s"$label PANIC: Failed to read from memory at 0x${address.toHexString} len $lengthU"
      )
    val length = lengthU.toInt
    if !instance.isMemoryReadable(address, length) then
      panic(
        s"$label PANIC: Failed to read from memory at 0x${address.toHexString} len $length"
      )
    val buf = new Array[Byte](length)
    if !readMemory(instance, address, buf) then
      panic(
        s"$label PANIC: Failed to read from memory at 0x${address.toHexString} len $length"
      )
    buf

  /** Calculate threshold balance for a service account. Formula: max(0, base +
    * items*itemCost + bytes*byteCost - gratisStorage)
    */
  protected def calculateThreshold(
      items: Int,
      bytesUsed: Long,
      depositOffset: Long
  ): Long =
    // ULong throughout: signed-Long add can overflow before the wrap.
    val base = ULong(config.serviceMinBalance)
    val itemsU = ULong(items.toLong & 0xffffffffL)
    val bytesU = ULong(bytesUsed)
    val perItem = ULong(config.additionalMinBalancePerStateItem)
    val perByte = ULong(config.additionalMinBalancePerStateByte)
    val cost = base + perItem * itemsU + perByte * bytesU
    val gratis = ULong(depositOffset)
    if cost > gratis then (cost - gratis).toLong else 0L

  /** Calculate threshold balance from ServiceInfo.
    */
  protected def calculateThreshold(info: ServiceInfo): Long =
    calculateThreshold(info.items, info.bytesUsed, info.depositOffset)

  /** Check if balance meets threshold requirement.
    */
  protected def meetsThreshold(balance: Long, threshold: Long): Boolean =
    ULong(balance) >= ULong(threshold)

  /** GP #581: whether a footprint grown by `itemsDelta` items and `bytesDelta` octets leaves N_2^32 items or
    * N_2^64 octets. `items` and `bytesUsed` hold unsigned values; only growth can leave the range.
    */
  protected def footprintOverflows(info: ServiceInfo, itemsDelta: Int, bytesDelta: Long): Boolean =
    (itemsDelta > 0 && (info.items.toLong & 0xffffffffL) + itemsDelta > 0xffffffffL) ||
      (bytesDelta > 0 && java.lang.Long.compareUnsigned(info.bytesUsed + bytesDelta, info.bytesUsed) < 0)

  protected def meetsThreshold(info: ServiceInfo, threshold: Long): Boolean =
    val sum = ULong(info.balance) + ULong(info.supervisorBalance)
    sum < ULong(info.balance) || sum >= ULong(threshold)

  /** Encode a little-endian integer into a byte array. Forwarder to
    * [[io.forge.jam.core.LittleEndian]], kept on the trait for the handler call sites.
    */
  protected def putLE(buf: Array[Byte], offset: Int, value: Long, size: Int): Unit =
    LittleEndian.put(buf, offset, value, size)

  /** Decode a little-endian integer from a byte array. Forwarder to
    * [[io.forge.jam.core.LittleEndian]].
    */
  protected def decodeLE(bytes: Array[Byte], offset: Int, size: Int): Long =
    LittleEndian.get(bytes, offset, size)

  protected def isRangeReadable(
      instance: PvmInstance,
      startAddr: Int,
      totalLength: Long
  ): Boolean =
    var offset = 0L
    var allReadable = true
    while allReadable && offset < totalLength do
      val remaining = totalLength - offset
      val chunkLen = math.min(remaining, Int.MaxValue.toLong).toInt
      val chunkAddr = (startAddr.toLong + offset).toInt
      if !instance.isMemoryReadable(chunkAddr, chunkLen) then allReadable = false
      offset += chunkLen
    allReadable

  /** Check if memory is writable at the given address and length.
    *
    * Tests the page write-permission bit (PvmInstance.isMemoryWritable), not
    * mere accessibility/readability: writing an output buffer to a read-only
    * page must fail this check so the caller panics, per Omega_Y/Omega_L (ACC-005).
    */
  protected def isMemoryWritable(
      instance: PvmInstance,
      address: Int,
      length: Int
  ): Boolean =
    instance.isMemoryWritable(address, length)

  /** Read memory from PVM instance, returns true on success.
    */
  protected def readMemory(
      instance: PvmInstance,
      address: Int,
      buffer: Array[Byte]
  ): Boolean =
    instance.readInto(address, buffer, 0, buffer.length)

  /** Write memory to PVM instance, returns true on success.
    */
  protected def window(bytes: Array[Byte], offset: Int, length: Int): Array[Byte] =
    if offset == 0 && length == bytes.length then bytes else bytes.slice(offset, offset + length)

  protected def writeMemory(
      instance: PvmInstance,
      address: Int,
      data: Array[Byte]
  ): Boolean =
    if instance.isMemoryWritable(address, data.length) then
      instance.writeBytes(address, data)
    else
      var i = 0
      while i < data.length do
        if !instance.writeByte(address + i, data(i)) then return false
        i += 1
      true
