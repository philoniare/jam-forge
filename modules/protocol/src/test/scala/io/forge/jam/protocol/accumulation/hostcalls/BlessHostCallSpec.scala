package io.forge.jam.protocol.accumulation.hostcalls

import io.forge.jam.protocol.accumulation._
import io.forge.jam.protocol.pvmhost.*
import io.forge.jam.protocol.state.*
import spire.math.ULong

/**
 * Tests for BLESS (14) host call.
 * Sets privileged services.
 */
class BlessHostCallSpec extends HostCallTestBase:

  test("BLESS: updates privileges successfully") {
    val context = createTestContext(serviceIndex = 0L)
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)
    val instance = createMockInstance()

    // Prepare assigners array (4 bytes per core)
    val assignersAddr = 0x10000
    val assignersBytes = new Array[Byte](4 * testConfig.coresCount)
    // Set each assigner to service ID 42
    for i <- 0 until testConfig.coresCount do
      val offset = i * 4
      assignersBytes(offset) = 42.toByte
    instance.writeBytes(assignersAddr, assignersBytes)

    // No always-acc pairs for simplicity
    val alwaysAccAddr = 0x20000

    instance.setReg(7, 1L) // new manager
    instance.setReg(8, assignersAddr)
    instance.setReg(9, 2L) // new delegator
    instance.setReg(10, 3L) // new registrar
    instance.setReg(11, alwaysAccAddr)
    instance.setReg(12, 0) // zero always-acc pairs

    hostCalls.dispatch(HostCall.BLESS, instance)

    ULong(instance.reg(7)) shouldBe HostCallResult.OK

    context.x.manager shouldBe 1L
    context.x.delegator shouldBe 2L
    context.x.registrar shouldBe 3L
  }

  test("BLESS: returns WHO when manager exceeds UInt32 max") {
    // Caller must be manager (0L) to get past the new HUH guard and reach WHO.
    val context = createTestContext(serviceIndex = 0L)
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)
    val instance = createMockInstance()

    val assignersAddr = 0x10000
    val assignersBytes = new Array[Byte](4 * testConfig.coresCount)
    instance.writeBytes(assignersAddr, assignersBytes)

    instance.setReg(7, 0xffffffffL + 1L) // Invalid manager (exceeds UInt32)
    instance.setReg(8, assignersAddr)
    instance.setReg(9, 0L) // delegator
    instance.setReg(10, 0L) // registrar
    instance.setReg(11, 0) // alwaysAccPtr
    instance.setReg(12, 0) // alwaysAccCount

    hostCalls.dispatch(HostCall.BLESS, instance)

    ULong(instance.reg(7)) shouldBe HostCallResult.WHO
  }

  test("BLESS: returns WHO when delegator exceeds UInt32 max") {
    // Caller must be manager (0L) to get past the new HUH guard and reach WHO.
    val context = createTestContext(serviceIndex = 0L)
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)
    val instance = createMockInstance()

    val assignersAddr = 0x10000
    val assignersBytes = new Array[Byte](4 * testConfig.coresCount)
    instance.writeBytes(assignersAddr, assignersBytes)

    instance.setReg(7, 0L) // manager
    instance.setReg(8, assignersAddr)
    instance.setReg(9, 0xffffffffL + 1L) // Invalid delegator (exceeds UInt32)
    instance.setReg(10, 0L) // registrar
    instance.setReg(11, 0) // alwaysAccPtr
    instance.setReg(12, 0) // alwaysAccCount

    hostCalls.dispatch(HostCall.BLESS, instance)

    ULong(instance.reg(7)) shouldBe HostCallResult.WHO
  }

  private val Keep: Long = -1L

  private def holderContext(delegator: Long = 0L, registrar: Long = 0L, assigners: List[Long] = Nil) =
    val context = createTestContext(serviceIndex = 100L)
    context.x.delegator = delegator
    context.x.registrar = registrar
    context.x.assigners.clear()
    context.x.assigners ++= (if assigners.isEmpty then List.fill(testConfig.coresCount)(0L) else assigners)
    context

  private def callBless(
      context: AccumulationContext,
      manager: Long = Keep,
      assigners: Option[List[Long]] = None,
      delegator: Long = Keep,
      registrar: Long = Keep,
      alwaysAcc: Option[List[(Long, Long)]] = None
  ): ULong =
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)
    val instance = createMockInstance()
    val assignersAddr = 0x10000
    val alwaysAccAddr = 0x20000
    assigners.foreach { as =>
      val bytes = new Array[Byte](4 * testConfig.coresCount)
      for (a, c) <- as.zipWithIndex; b <- 0 until 4 do bytes(c * 4 + b) = ((a >> (8 * b)) & 0xff).toByte
      instance.writeBytes(assignersAddr, bytes)
    }
    alwaysAcc.foreach { pairs =>
      val bytes = new Array[Byte](12 * pairs.size)
      for ((s, g), i) <- pairs.zipWithIndex do
        for b <- 0 until 4 do bytes(i * 12 + b) = ((s >> (8 * b)) & 0xff).toByte
        for b <- 0 until 8 do bytes(i * 12 + 4 + b) = ((g >> (8 * b)) & 0xff).toByte
      instance.writeBytes(alwaysAccAddr, bytes)
    }
    instance.setReg(7, manager)
    instance.setReg(8, if assigners.isDefined then assignersAddr.toLong else Keep)
    instance.setReg(9, delegator)
    instance.setReg(10, registrar)
    instance.setReg(11, if alwaysAcc.isDefined then alwaysAccAddr.toLong else Keep)
    instance.setReg(12, alwaysAcc.map(_.size.toLong).getOrElse(0L))
    hostCalls.dispatch(HostCall.BLESS, instance)
    ULong(instance.reg(7))

  test("a non-manager caller that changes a role it does not hold gets HUH and nothing changes") {
    val context = holderContext()
    callBless(context, manager = 1L, delegator = 2L, registrar = 3L) shouldBe HostCallResult.HUH
    context.x.manager shouldBe 0L
    context.x.delegator shouldBe 0L
    context.x.registrar shouldBe 0L
  }

  test("the delegator hands its role over, the other fields kept by 2^64-1") {
    val context = holderContext(delegator = 100L, registrar = 7L)
    callBless(context, delegator = 5L) shouldBe HostCallResult.OK
    context.x.delegator shouldBe 5L
    context.x.manager shouldBe 0L
    context.x.registrar shouldBe 7L
  }

  test("a holder may pass the current values of fields it does not hold") {
    val context = holderContext(registrar = 100L, delegator = 7L)
    callBless(context, manager = 0L, delegator = 7L, registrar = 9L, alwaysAcc = Some(Nil)) shouldBe
      HostCallResult.OK
    context.x.registrar shouldBe 9L
    context.x.delegator shouldBe 7L
  }

  test("the delegator cannot add an always-accumulate entry") {
    val context = holderContext(delegator = 100L)
    callBless(context, delegator = 5L, alwaysAcc = Some(List(100L -> 1000L))) shouldBe HostCallResult.HUH
    context.x.delegator shouldBe 100L
    context.x.alwaysAccers shouldBe empty
  }

  test("an assigner hands over its own core; 2^32-1 keeps the others") {
    val cores = testConfig.coresCount
    val initial = 100L :: List.fill(cores - 1)(8L)
    val context = holderContext(assigners = initial)
    val handover = 6L :: List.fill(cores - 1)(0xffffffffL)
    callBless(context, assigners = Some(handover)) shouldBe HostCallResult.OK
    context.x.assigners.toList shouldBe 6L :: List.fill(cores - 1)(8L)
  }

  test("an assigner cannot change a core it does not hold") {
    val cores = testConfig.coresCount
    val initial = 100L :: List.fill(cores - 1)(8L)
    val context = holderContext(assigners = initial)
    callBless(context, assigners = Some(List.fill(cores)(6L))) shouldBe HostCallResult.HUH
    context.x.assigners.toList shouldBe initial
  }

  test("BLESS: a repeated service in the always-accumulate list gets HUH, even from the manager") {
    val context = createTestContext(serviceIndex = 0L)
    callBless(context, alwaysAcc = Some(List(5L -> 10L, 5L -> 20L))) shouldBe HostCallResult.HUH
    context.x.alwaysAccers shouldBe empty
  }

  test("2^64-1 in every register keeps the privileges and returns OK") {
    val context = createTestContext(serviceIndex = 0L)
    context.x.alwaysAccers(3L) = 50L
    callBless(context) shouldBe HostCallResult.OK
    context.x.manager shouldBe 0L
    context.x.alwaysAccers.toMap shouldBe Map(3L -> 50L)
  }
