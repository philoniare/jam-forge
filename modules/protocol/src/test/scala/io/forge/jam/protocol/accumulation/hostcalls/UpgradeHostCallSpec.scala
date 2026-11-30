package io.forge.jam.protocol.accumulation.hostcalls

import io.forge.jam.protocol.accumulation._
import io.forge.jam.protocol.pvmhost.*
import io.forge.jam.protocol.state.*
import spire.math.ULong

/**
 * Tests for UPGRADE (21) host call.
 * Upgrades service code hash.
 */
class UpgradeHostCallSpec extends HostCallTestBase:

  private val newCodeHash = Array.fill[Byte](32)(0xcd.toByte)
  private val codeHashAddr = 0x10000

  private def upgrade(
      hostCalls: AccumulationHostCalls,
      instance: MockPvmInstance,
      target: Long,
      minAccumulateGas: Long = 200L,
      minMemoGas: Long = 100L
  ): ULong =
    instance.writeBytes(codeHashAddr, newCodeHash)
    instance.setReg(7, target)
    instance.setReg(8, codeHashAddr)
    instance.setReg(9, minAccumulateGas)
    instance.setReg(10, minMemoGas)
    hostCalls.dispatch(HostCall.UPGRADE, instance)
    ULong(instance.reg(7))

  test("UPGRADE: updates service code hash successfully") {
    val context = createTestContext()
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)

    upgrade(hostCalls, createMockInstance(), Self) shouldBe HostCallResult.OK

    val account = context.x.accounts(100L)
    account.info.codeHash.bytes.toArray shouldBe newCodeHash
    account.info.minItemGas shouldBe 200L
    account.info.minMemoGas shouldBe 100L
    context.modifiedAccounts shouldBe Set(100L)
  }

  test("UPGRADE: returns WHO when current service account not found") {
    // Create context where serviceIndex doesn't exist in accounts
    val context = createTestContextWith(100L, Map.empty)
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)

    upgrade(hostCalls, createMockInstance(), Self) shouldBe HostCallResult.WHO
  }


  test("UPGRADE by the supervisor changes the junior's code hash and gas limits and marks it modified") {
    val context = createSupervisorContext()
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)
    val juniorBefore = context.x.accounts(200L).info
    val supervisorBefore = context.x.accounts(100L)

    upgrade(hostCalls, createMockInstance(), 200L, minAccumulateGas = 777L, minMemoGas = 888L) shouldBe
      HostCallResult.OK

    context.x.accounts(200L).info shouldBe juniorBefore.copy(
      codeHash = io.forge.jam.core.primitives.Hash(newCodeHash),
      minItemGas = 777L,
      minMemoGas = 888L
    )
    context.x.accounts(100L) shouldBe supervisorBefore
    context.modifiedAccounts shouldBe Set(200L)
  }

  test("UPGRADE of a service the caller does not supervise is HUH") {
    val context = createSupervisorContext()
    val strangerBefore = context.x.accounts(300L)
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)
    upgrade(hostCalls, createMockInstance(), 300L) shouldBe HostCallResult.HUH
    context.x.accounts(300L) shouldBe strangerBefore
    context.modifiedAccounts shouldBe empty

    val asJunior = createSupervisorContext(caller = 200L)
    val supervisorBefore = asJunior.x.accounts(100L)
    val juniorCalls = new AccumulationHostCalls(asJunior, List.empty, testConfig)
    upgrade(juniorCalls, createMockInstance(), 100L) shouldBe HostCallResult.HUH
    asJunior.x.accounts(100L) shouldBe supervisorBefore
    asJunior.modifiedAccounts shouldBe empty
  }

  test("UPGRADE of a missing service is WHO") {
    val context = createSupervisorContext()
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)

    upgrade(hostCalls, createMockInstance(), 999L) shouldBe HostCallResult.WHO
    context.modifiedAccounts shouldBe empty
  }

  test("UPGRADE reads the code hash before it looks at the service (panic before WHO)") {
    val context = createSupervisorContext()
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)
    val instance = createMockInstance()

    instance.setReg(7, 999L)
    instance.setReg(8, UnmappedAddr)
    instance.setReg(9, 200L)
    instance.setReg(10, 100L)
    an[io.forge.jam.protocol.HostCallPanic] should be thrownBy hostCalls.dispatch(HostCall.UPGRADE, instance)
  }

  test("a junior still upgrades itself") {
    val context = createSupervisorContext(caller = 200L)
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)

    upgrade(hostCalls, createMockInstance(), Self) shouldBe HostCallResult.OK
    context.x.accounts(200L).info.codeHash.bytes.toArray shouldBe newCodeHash
    context.modifiedAccounts shouldBe Set(200L)
  }
