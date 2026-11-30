package io.forge.jam.protocol.accumulation.hostcalls

import io.forge.jam.core.JamBytes
import io.forge.jam.protocol.accumulation._
import io.forge.jam.protocol.pvmhost.*
import io.forge.jam.protocol.state.*
import spire.math.ULong

/**
 * Tests for EJECT (23) host call.
 * Removes service accounts.
 */
class EjectHostCallSpec extends HostCallTestBase:

  private val slot = 1000L

  private def emptyJunior(
      balance: Long = 5000L,
      supervisorBalance: Long = 0L,
      supervisor: Long = 100L,
      items: Int = 0,
      creationSlot: Long = 0L
  ): ServiceAccount =
    ServiceAccount.empty(
      createTestServiceInfo(balance).copy(
        supervisorBalance = supervisorBalance,
        supervisor = supervisor,
        items = items,
        bytesUsed = 0L,
        creationSlot = creationSlot
      )
    )

  private def contextWith(target: ServiceAccount, caller: Long = 100L): AccumulationContext =
    createTestContextWith(caller, Map(100L -> createTestAccount(10000000L), 200L -> target), timeslot = slot)

  private def eject(context: AccumulationContext, service: Long, instance: MockPvmInstance = createMockInstance()): ULong =
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)
    instance.setReg(7, service)
    hostCalls.dispatch(HostCall.EJECT, instance)
    ULong(instance.reg(7))

  test("EJECT: returns HUH when trying to eject self") {
    val context = createTestContext(serviceIndex = 100L)

    eject(context, 100L) shouldBe HostCallResult.HUH // Same as caller's service ID
    context.x.accounts.contains(100L) shouldBe true
    context.modifiedAccounts shouldBe empty
  }

  test("EJECT: returns WHO when target service does not exist") {
    val context = createTestContext()

    eject(context, 999L) shouldBe HostCallResult.WHO // Non-existent service
    context.modifiedAccounts shouldBe empty
  }

  test("EJECT: returns HUH when the caller is not the target's supervisor") {
    val context = contextWith(emptyJunior(supervisor = 0L))

    eject(context, 200L) shouldBe HostCallResult.HUH
    context.x.accounts.contains(200L) shouldBe true
    context.modifiedAccounts shouldBe empty
  }

  test("EJECT: returns HUH when target has items != 0") {
    for items <- Seq(1, 2, 5) do
      withClue(s"items = $items: ") {
        val context = contextWith(emptyJunior(items = items))

        eject(context, 200L) shouldBe HostCallResult.HUH
        context.x.accounts.contains(200L) shouldBe true
        context.x.accounts(100L).info.balance shouldBe 10000000L
        context.modifiedAccounts shouldBe empty
      }
  }

  test("EJECT: takes no hash argument and reads no memory") {
    for r8 <- Seq(0L, UnmappedAddr.toLong, -1L) do
      withClue(s"r8 = ${ULong(r8)}: ") {
        val context = contextWith(emptyJunior())
        val instance = new MockPvmInstance(memorySize = 0, initialGas = 1000000L)
        instance.setReg(8, r8)

        noException should be thrownBy eject(context, 200L, instance)
        ULong(instance.reg(7)) shouldBe HostCallResult.OK
        context.x.accounts.contains(200L) shouldBe false
      }
  }

  test("EJECT: returns HUH when the target was created in the current slot") {
    val context = contextWith(emptyJunior(creationSlot = slot))

    eject(context, 200L) shouldBe HostCallResult.HUH
    context.x.accounts.contains(200L) shouldBe true
    context.modifiedAccounts shouldBe empty

    eject(contextWith(emptyJunior(creationSlot = slot - 1)), 200L) shouldBe HostCallResult.OK
  }

  test("EJECT: returns OK on successful ejection") {
    val targetBalance = 5000L
    val context = contextWith(emptyJunior(balance = targetBalance))
    val callerBalanceBefore = context.x.accounts(100L).info.balance

    eject(context, 200L) shouldBe HostCallResult.OK

    // Verify target was removed
    context.x.accounts.contains(200L) shouldBe false

    // Verify balance was transferred to caller
    context.x.accounts(100L).info.balance shouldBe (callerBalanceBefore + targetBalance)
  }


  test("EJECT gives both balances of the junior to the caller's regular balance and marks both modified") {
    val context = contextWith(emptyJunior(balance = 5000L, supervisorBalance = 300L))
    val callerBefore = context.x.accounts(100L).info

    eject(context, 200L) shouldBe HostCallResult.OK

    context.x.accounts.contains(200L) shouldBe false
    context.x.accounts(100L).info shouldBe callerBefore.copy(balance = callerBefore.balance + 5000L + 300L)
    context.modifiedAccounts shouldBe Set(100L, 200L)
  }

  test("EJECT removes what is left under the ejected service's state keys, and only that") {
    val context = contextWith(emptyJunior())
    val juniorKey = StateKey.computeStorageStateKey(200L, JamBytes(Array[Byte](1, 2, 3)))
    val callerKey = StateKey.computeStorageStateKey(100L, JamBytes(Array[Byte](1, 2, 3)))
    context.writeRawData(juniorKey, JamBytes(Array[Byte](7)))
    context.writeRawData(callerKey, JamBytes(Array[Byte](8)))

    eject(context, 200L) shouldBe HostCallResult.OK

    context.readRawData(juniorKey) shouldBe None
    context.readRawData(callerKey) shouldBe Some(JamBytes(Array[Byte](8)))
  }

  test("EJECT by a sibling junior, or of a supervisor by its junior, is HUH") {
    val context = createTestContextWith(
      300L,
      Map(
        100L -> createTestAccount(10000000L),
        200L -> emptyJunior(),
        300L -> emptyJunior()
      ),
      timeslot = slot
    )

    eject(context, 200L) shouldBe HostCallResult.HUH
    context.x.accounts.contains(200L) shouldBe true

    val supervisorWithNothing =
      ServiceAccount.empty(createTestServiceInfo(5000L).copy(items = 0, bytesUsed = 0L))
    val asJunior = createTestContextWith(
      200L,
      Map(100L -> supervisorWithNothing, 200L -> emptyJunior()),
      timeslot = slot
    )
    eject(asJunior, 100L) shouldBe HostCallResult.HUH
    asJunior.x.accounts.contains(100L) shouldBe true
    asJunior.modifiedAccounts shouldBe empty
  }

  test("EJECT of a junior whose recorded supervisor is stale is HUH: the junior supervises itself") {
    val stale = emptyJunior()
    val context = contextWith(stale.copy(info = stale.info.copy(supervisorCreationSlot = 7L)))

    eject(context, 200L) shouldBe HostCallResult.HUH
    context.x.accounts.contains(200L) shouldBe true
  }

  test("EJECT has no self sentinel: 2^64 - 1 is a missing service, not the caller") {
    val context = contextWith(emptyJunior())

    eject(context, Self) shouldBe HostCallResult.WHO
    eject(context, (1L << 32) + 200L) shouldBe HostCallResult.WHO
    context.x.accounts.keySet shouldBe Set(100L, 200L)
  }

  test("EJECT reports a missing service (WHO) before any HUH") {
    val context = contextWith(emptyJunior(supervisor = 0L))

    eject(context, 999L) shouldBe HostCallResult.WHO
  }
