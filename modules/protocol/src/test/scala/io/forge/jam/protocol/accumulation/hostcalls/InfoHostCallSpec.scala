package io.forge.jam.protocol.accumulation.hostcalls

import io.forge.jam.core.LittleEndian
import io.forge.jam.core.primitives.Hash
import io.forge.jam.core.types.service.ServiceInfo
import io.forge.jam.protocol.accumulation._
import io.forge.jam.protocol.pvmhost.*
import io.forge.jam.protocol.state.*
import spire.math.ULong

/**
 * Tests for INFO (6) host call.
 * Gets service account info.
 */
class InfoHostCallSpec extends HostCallTestBase:

  private val InfoSize = 112

  test("INFO: returns NONE for non-existent service") {
    val context = createTestContext()
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)
    val instance = createMockInstance()

    instance.setReg(7, 999L) // non-existent service
    instance.setReg(8, 0x20000) // output address
    instance.setReg(9, 0) // offset
    instance.setReg(10, InfoSize) // length

    hostCalls.dispatch(HostCall.INFO, instance)

    ULong(instance.reg(7)) shouldBe HostCallResult.NONE
  }

  test("INFO: returns 112 bytes of service info for existing service") {
    val context = createTestContext()
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)
    val instance = createMockInstance()

    val outputAddr = 0x20000
    instance.setReg(7, -1L) // current service
    instance.setReg(8, outputAddr)
    instance.setReg(9, 0) // offset
    instance.setReg(10, InfoSize) // length

    hostCalls.dispatch(HostCall.INFO, instance)

    instance.reg(7) shouldBe 112L
  }

  test("INFO: length >= 2^31 writes the full 112 bytes, not an empty slice (ACC-002)") {
    val context = createTestContext()
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)
    val outputAddr = 0x20000

    val good = createMockInstance()
    good.setReg(7, -1L); good.setReg(8, outputAddr); good.setReg(9, 0); good.setReg(10, InfoSize)
    hostCalls.dispatch(HostCall.INFO, good)
    val baseline = good.readBytes(outputAddr, InfoSize)
    baseline shouldBe defined
    baseline.get.exists(_ != 0) shouldBe true

    val overflow = createMockInstance()
    overflow.setReg(7, -1L); overflow.setReg(8, outputAddr); overflow.setReg(9, 0); overflow.setReg(10, 0x80000000L)
    hostCalls.dispatch(HostCall.INFO, overflow)
    overflow.reg(7) shouldBe 112L
    overflow.readBytes(outputAddr, InfoSize).get shouldBe baseline.get
  }


  private val distinctInfo = ServiceInfo(
    version = 0,
    codeHash = Hash(Array.tabulate[Byte](32)(i => (0xa0 + i).toByte)),
    balance = 0x1111111111111111L,
    minItemGas = 0x2222222222222222L,
    minMemoGas = 0x3333333333333333L,
    bytesUsed = 0x0000000000004444L,
    depositOffset = 0x0000000000000555L,
    items = 0x66,
    creationSlot = 0x77777777L,
    lastAccumulationSlot = 0x78888888L,
    parentService = 0x79999999L,
    supervisor = 0x7aaaaaaaL,
    supervisorCreationSlot = 0x7bbbbbbbL,
    supervisorBalance = 0x0ccccccccccccccdL
  )

  private def contextOf(info: ServiceInfo): AccumulationContext =
    createTestContextWith(100L, Map(100L -> ServiceAccount.empty(info)))

  private def info(hostCalls: AccumulationHostCalls, service: Long, offset: Long, length: Long): (Long, Array[Byte]) =
    val instance = createMockInstance()
    val outputAddr = 0x20000
    instance.writeBytes(outputAddr, Array.fill[Byte](InfoSize + 16)(0x5a.toByte))
    instance.setReg(7, service)
    instance.setReg(8, outputAddr)
    instance.setReg(9, offset)
    instance.setReg(10, length)
    hostCalls.dispatch(HostCall.INFO, instance)
    (instance.reg(7), instance.readBytes(outputAddr, InfoSize + 16).get)

  test("INFO writes codeHash, supervisor, its creation slot, balance, supervisor balance, then the rest") {
    val context = contextOf(distinctInfo)
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)

    val (returned, out) = info(hostCalls, Self, 0L, InfoSize.toLong)
    returned shouldBe 112L

    val threshold = 100L + 10L * 0x66 + 0x4444L - 0x555L

    out.slice(0, 32) shouldBe distinctInfo.codeHash.bytes.toArray
    LittleEndian.get(out, 32, 4) shouldBe 0x7aaaaaaaL
    LittleEndian.get(out, 36, 4) shouldBe 0x7bbbbbbbL
    LittleEndian.get(out, 40, 8) shouldBe 0x1111111111111111L
    LittleEndian.get(out, 48, 8) shouldBe 0x0ccccccccccccccdL
    LittleEndian.get(out, 56, 8) shouldBe threshold
    LittleEndian.get(out, 64, 8) shouldBe 0x2222222222222222L
    LittleEndian.get(out, 72, 8) shouldBe 0x3333333333333333L
    LittleEndian.get(out, 80, 8) shouldBe 0x4444L
    LittleEndian.get(out, 88, 4) shouldBe 0x66L
    LittleEndian.get(out, 92, 8) shouldBe 0x555L
    LittleEndian.get(out, 100, 4) shouldBe 0x77777777L
    LittleEndian.get(out, 104, 4) shouldBe 0x78888888L
    LittleEndian.get(out, 108, 4) shouldBe 0x79999999L
    out.drop(InfoSize).forall(_ == 0x5a.toByte) shouldBe true
  }

  test("INFO reports the supervisor balance next to the balance and the threshold of the footprint alone") {
    val base = createTestServiceInfo(1000L)
    val expectedThreshold = 100L + 10L * base.items + base.bytesUsed

    for supervisorBalance <- Seq(0L, 12345L) do
      val hostCalls =
        new AccumulationHostCalls(contextOf(base.copy(supervisorBalance = supervisorBalance)), List.empty, testConfig)
      val (_, out) = info(hostCalls, Self, 0L, InfoSize.toLong)
      LittleEndian.get(out, 40, 8) shouldBe 1000L
      LittleEndian.get(out, 48, 8) shouldBe supervisorBalance
      LittleEndian.get(out, 56, 8) shouldBe expectedThreshold
  }

  test("INFO slices the 112 octets by offset and length and still returns 112") {
    val context = contextOf(distinctInfo)
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)
    val (_, full) = info(hostCalls, Self, 0L, InfoSize.toLong)

    val (returned, out) = info(hostCalls, Self, 32L, 24L)
    returned shouldBe 112L
    out.slice(0, 24) shouldBe full.slice(32, 56)
    out.drop(24).forall(_ == 0x5a.toByte) shouldBe true

    val (_, none) = info(hostCalls, Self, 112L, 8L)
    none.forall(_ == 0x5a.toByte) shouldBe true
    val (_, tail) = info(hostCalls, Self, 108L, 100L)
    tail.slice(0, 4) shouldBe full.slice(108, 112)
    tail.drop(4).forall(_ == 0x5a.toByte) shouldBe true
  }

  test("INFO of a junior reports its supervisor to any caller") {
    val context = createSupervisorContext(caller = 300L)
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)

    val (returned, out) = info(hostCalls, 200L, 0L, InfoSize.toLong)
    returned shouldBe 112L
    LittleEndian.get(out, 32, 4) shouldBe 100L
    LittleEndian.get(out, 36, 4) shouldBe 0L
  }
