package io.forge.jam.protocol.accumulation.hostcalls

import io.forge.jam.protocol.accumulation._
import io.forge.jam.protocol.pvmhost.*
import io.forge.jam.protocol.state.*
import spire.math.ULong

class SupervisorHostCallSpec extends HostCallTestBase:

  private def account(
      supervisor: Long,
      supervisorCreationSlot: Long = 0L,
      creationSlot: Long = 0L
  ): ServiceAccount =
    ServiceAccount.empty(
      createTestServiceInfo(100000L).copy(
        supervisor = supervisor,
        supervisorCreationSlot = supervisorCreationSlot,
        creationSlot = creationSlot
      )
    )

  private def threeServices(caller: Long = 100L): AccumulationContext =
    createTestContextWith(
      caller,
      Map(
        100L -> account(supervisor = 100L),
        200L -> account(supervisor = 100L),
        300L -> account(supervisor = 300L, supervisorCreationSlot = 42L, creationSlot = 42L)
      )
    )

  private def designate(
      context: AccumulationContext,
      target: Long,
      supervisor: Long,
      instance: MockPvmInstance = createMockInstance()
  ): ULong =
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)
    instance.setReg(7, target)
    instance.setReg(8, supervisor)
    hostCalls.dispatch(HostCall.SUPERVISOR, instance)
    ULong(instance.reg(7))

  private def effectiveSupervisor(context: AccumulationContext, service: Long): Long =
    ServiceAccount.effectiveSupervisor(context.x.accounts, service)

  test("SUPERVISOR is host call 29 and costs M_V = 1000 gas") {
    HostCall.SUPERVISOR shouldBe 29
    HostCall.name(HostCall.SUPERVISOR) shouldBe "SUPERVISOR"
    HostCallGas.CgasV shouldBe 1000L

    val hostCalls = new AccumulationHostCalls(threeServices(), List.empty, testConfig)
    val instance = createMockInstance()
    hostCalls.getGasCost(HostCall.SUPERVISOR, instance) shouldBe 1000L
    instance.setReg(7, Long.MaxValue)
    instance.setReg(8, -1L)
    hostCalls.getGasCost(HostCall.SUPERVISOR, instance) shouldBe 1000L
  }

  test("SUPERVISOR sets the supervisor and its creation slot on the target and marks the target modified") {
    val context = threeServices()
    val juniorBefore = context.x.accounts(200L).info
    val callerBefore = context.x.accounts(100L)
    val newSupervisorBefore = context.x.accounts(300L)
    effectiveSupervisor(context, 200L) shouldBe 100L

    designate(context, target = 200L, supervisor = 300L) shouldBe HostCallResult.OK

    context.x.accounts(200L).info shouldBe juniorBefore.copy(supervisor = 300L, supervisorCreationSlot = 42L)
    effectiveSupervisor(context, 200L) shouldBe 300L
    context.x.accounts(100L) shouldBe callerBefore
    context.x.accounts(300L) shouldBe newSupervisorBefore
    context.modifiedAccounts shouldBe Set(200L)
  }

  test("SUPERVISOR lets a service which supervises itself hand itself to another") {
    val context = threeServices(caller = 300L)

    designate(context, target = Self, supervisor = 100L) shouldBe HostCallResult.OK

    val info = context.x.accounts(300L).info
    info.supervisor shouldBe 100L
    info.supervisorCreationSlot shouldBe 0L
    effectiveSupervisor(context, 300L) shouldBe 100L
    context.modifiedAccounts shouldBe Set(300L)
  }

  test("SUPERVISOR reads 2^64 - 1 as the caller in either register") {
    val context = threeServices()
    designate(context, target = 200L, supervisor = Self) shouldBe HostCallResult.OK
    context.x.accounts(200L).info.supervisor shouldBe 100L
    context.modifiedAccounts shouldBe Set(200L)

    val alone = createTestContextWith(500L, Map(500L -> account(supervisor = 0L, creationSlot = 9L)))
    effectiveSupervisor(alone, 500L) shouldBe 500L
    designate(alone, target = Self, supervisor = Self) shouldBe HostCallResult.OK
    alone.x.accounts(500L).info.supervisor shouldBe 500L
    alone.x.accounts(500L).info.supervisorCreationSlot shouldBe 9L
    effectiveSupervisor(alone, 500L) shouldBe 500L
    alone.modifiedAccounts shouldBe Set(500L)
  }

  test("SUPERVISOR is WHO when the target is missing") {
    val context = threeServices()

    designate(context, target = 999L, supervisor = 300L) shouldBe HostCallResult.WHO
    designate(context, target = (1L << 32) + 200L, supervisor = 300L) shouldBe HostCallResult.WHO
    context.modifiedAccounts shouldBe empty
  }

  test("SUPERVISOR is WHO when the new supervisor is missing") {
    val context = threeServices()
    val juniorBefore = context.x.accounts(200L)

    designate(context, target = 200L, supervisor = 999L) shouldBe HostCallResult.WHO
    designate(context, target = 200L, supervisor = (1L << 32) + 300L) shouldBe HostCallResult.WHO
    context.x.accounts(200L) shouldBe juniorBefore
    context.modifiedAccounts shouldBe empty
  }

  test("SUPERVISOR reports a missing service (WHO) before a missing permission (HUH)") {
    val context = threeServices()

    designate(context, target = 300L, supervisor = 999L) shouldBe HostCallResult.WHO
  }

  test("SUPERVISOR is HUH when the caller is not the effective supervisor of the target") {
    val context = threeServices()
    val strangerBefore = context.x.accounts(300L)
    designate(context, target = 300L, supervisor = Self) shouldBe HostCallResult.HUH
    designate(context, target = 300L, supervisor = 200L) shouldBe HostCallResult.HUH
    context.x.accounts(300L) shouldBe strangerBefore
    context.modifiedAccounts shouldBe empty

    val asJunior = threeServices(caller = 200L)
    val juniorBefore = asJunior.x.accounts(200L)
    designate(asJunior, target = Self, supervisor = Self) shouldBe HostCallResult.HUH
    designate(asJunior, target = 200L, supervisor = 300L) shouldBe HostCallResult.HUH
    designate(asJunior, target = 100L, supervisor = Self) shouldBe HostCallResult.HUH
    asJunior.x.accounts(200L) shouldBe juniorBefore
    asJunior.modifiedAccounts shouldBe empty
  }

  test("SUPERVISOR by the former supervisor is HUH once it has handed the junior over") {
    val context = threeServices()
    designate(context, target = 200L, supervisor = 300L) shouldBe HostCallResult.OK

    designate(context, target = 200L, supervisor = Self) shouldBe HostCallResult.HUH
    context.x.accounts(200L).info.supervisor shouldBe 300L
    context.x.accounts(200L).info.supervisorCreationSlot shouldBe 42L
  }

  test("a stale supervisor is not the effective supervisor, so the service supervises itself") {
    def stale(caller: Long): AccumulationContext =
      createTestContextWith(
        caller,
        Map(
          100L -> account(supervisor = 100L),
          200L -> account(supervisor = 100L, supervisorCreationSlot = 5L),
          300L -> account(supervisor = 300L, supervisorCreationSlot = 42L, creationSlot = 42L)
        )
      )

    val asNamed = stale(caller = 100L)
    effectiveSupervisor(asNamed, 200L) shouldBe 200L
    val before = asNamed.x.accounts(200L)
    designate(asNamed, target = 200L, supervisor = Self) shouldBe HostCallResult.HUH
    designate(asNamed, target = 200L, supervisor = 300L) shouldBe HostCallResult.HUH
    asNamed.x.accounts(200L) shouldBe before
    asNamed.modifiedAccounts shouldBe empty

    val asItself = stale(caller = 200L)
    designate(asItself, target = Self, supervisor = 300L) shouldBe HostCallResult.OK
    asItself.x.accounts(200L).info.supervisor shouldBe 300L
    asItself.x.accounts(200L).info.supervisorCreationSlot shouldBe 42L
    effectiveSupervisor(asItself, 200L) shouldBe 300L
    asItself.modifiedAccounts shouldBe Set(200L)

    val matching = createTestContextWith(
      100L,
      Map(
        100L -> account(supervisor = 100L, supervisorCreationSlot = 5L, creationSlot = 5L),
        200L -> account(supervisor = 100L, supervisorCreationSlot = 5L)
      )
    )
    effectiveSupervisor(matching, 200L) shouldBe 100L
  }

  test("SUPERVISOR reads no memory") {
    val context = threeServices()
    val instance = new MockPvmInstance(memorySize = 0, initialGas = 1000000L)

    noException should be thrownBy designate(context, target = 200L, supervisor = 300L, instance = instance)
    ULong(instance.reg(7)) shouldBe HostCallResult.OK
  }
