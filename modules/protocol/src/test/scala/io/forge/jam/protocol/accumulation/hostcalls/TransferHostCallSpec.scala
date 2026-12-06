package io.forge.jam.protocol.accumulation.hostcalls

import io.forge.jam.core.JamBytes
import io.forge.jam.protocol.HostCallPanic
import io.forge.jam.protocol.accumulation._
import io.forge.jam.protocol.pvmhost.*
import io.forge.jam.protocol.state.*
import spire.math.ULong

/**
 * Tests for TRANSFER (22) host call.
 * Queues deferred transfers between services.
 */
class TransferHostCallSpec extends HostCallTestBase:

  private val memoAddr = 0x10000
  private val memo = Array.tabulate[Byte](128)(i => (i + 1).toByte)

  private def transfer(
      hostCalls: AccumulationHostCalls,
      instance: MockPvmInstance,
      source: Long,
      dest: Long,
      mode: Long,
      amount: Long,
      gasLimit: Long = 100L,
      memoAt: Long = memoAddr.toLong
  ): ULong =
    instance.writeBytes(memoAddr, memo)
    instance.setReg(7, source)
    instance.setReg(8, dest)
    instance.setReg(9, mode)
    instance.setReg(10, amount)
    instance.setReg(11, gasLimit)
    instance.setReg(12, memoAt)
    hostCalls.dispatch(HostCall.TRANSFER, instance)
    ULong(instance.reg(7))

  private def account(
      balance: Long,
      supervisorBalance: Long = 0L,
      supervisor: Long = 0L,
      minMemoGas: Long = 20L
  ): ServiceAccount =
    ServiceAccount.empty(
      createTestServiceInfo(balance).copy(
        supervisorBalance = supervisorBalance,
        supervisor = supervisor,
        minMemoGas = minMemoGas
      )
    )

  private def threeServices(caller: Long = 100L): AccumulationContext =
    createTestContextWith(
      caller,
      Map(
        100L -> account(10000L, 5000L, supervisor = 100L),
        200L -> account(10000L, 5000L, supervisor = 100L),
        300L -> account(10000L, 5000L, supervisor = 300L)
      )
    )

  private def balances(context: AccumulationContext, service: Long): (Long, Long) =
    val info = context.x.accounts(service).info
    (info.balance, info.supervisorBalance)


  test("TRANSFER: returns OK and queues deferred transfer on success") {
    // Create context with source and destination accounts
    val sourceId = 100L
    val destId = 200L
    val context = createTestContextWith(
      sourceId,
      Map(sourceId -> createTestAccount(10000L), destId -> account(1000L, minMemoGas = 50L))
    )
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)
    val instance = createMockInstance(gas = 5000L)

    transfer(hostCalls, instance, Self, destId, mode = 0L, amount = 500L, gasLimit = 100L) shouldBe HostCallResult.OK

    context.deferredTransfers.toList shouldBe List(
      DeferredTransfer(sourceId, destId, 500L, JamBytes(memo), 100L, destSupervisor = false)
    )
    context.x.accounts(sourceId).info.balance shouldBe 9500L
    context.x.accounts(destId).info.balance shouldBe 1000L
    instance.gas shouldBe 4900L
    context.modifiedAccounts shouldBe Set(sourceId)
  }

  test("TRANSFER: returns CASH for insufficient balance") {
    val context = createTestContext(balance = 50L) // Low balance
    // Add destination
    context.x.accounts = context.x.accounts.updated(200L, account(1000L, minMemoGas = 10L))

    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)

    transfer(hostCalls, createMockInstance(), Self, 200L, mode = 0L, amount = 10000L) shouldBe HostCallResult.CASH
    context.deferredTransfers shouldBe empty
    context.x.accounts(100L).info.balance shouldBe 50L
    context.modifiedAccounts shouldBe empty
  }

  test("TRANSFER: returns LOW for gasLimit < minMemoGas") {
    val context = createTestContextWith(
      100L,
      Map(100L -> createTestAccount(10000L), 200L -> account(1000L, minMemoGas = 1000L)) // High minMemoGas
    )
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)

    transfer(hostCalls, createMockInstance(), Self, 200L, mode = 0L, amount = 100L, gasLimit = 500L) shouldBe
      HostCallResult.LOW
    context.deferredTransfers shouldBe empty
  }

  test("TRANSFER: returns WHO for non-existent destination") {
    val context = createTestContext()
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)

    transfer(hostCalls, createMockInstance(), Self, 999L, mode = 0L, amount = 100L, gasLimit = 50L) shouldBe
      HostCallResult.WHO
  }

  test("TRANSFER: gasLimit exceeding remaining gas forces OOG with FULL gas deducted (C1)") {
    val sourceId = 100L
    val destId = 200L
    val context = createTestContextWith(
      sourceId,
      Map(sourceId -> createTestAccount(10000L), destId -> account(1000L, minMemoGas = 50L))
    )
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)
    val initialGas = 1000L
    val instance = createMockInstance(gas = initialGas)

    transfer(hostCalls, instance, sourceId, destId, mode = 0L, amount = 500L, gasLimit = 2_000_000L)

    instance.isForcedOutOfGas shouldBe true
    // NOT overwritten with OK or any other result code.
    instance.reg(7) shouldBe sourceId
    // No deferred transfer queued and no balance change.
    context.deferredTransfers shouldBe empty
    context.x.accounts(sourceId).info.balance shouldBe 10000L
    context.modifiedAccounts shouldBe empty
    instance.gas shouldBe (initialGas - 2_000_000L)
  }

  test("TRANSFER: minMemoGas >= 2^63 no longer flips the LOW comparison (ACC-002)") {
    val context = createTestContextWith(
      100L,
      Map(100L -> createTestAccount(10000L), 200L -> account(1000L, minMemoGas = Long.MinValue))
    )
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)

    transfer(hostCalls, createMockInstance(), Self, 200L, mode = 0L, amount = 100L, gasLimit = 5000L) shouldBe
      HostCallResult.LOW
    context.deferredTransfers shouldBe empty
  }

  test("a deferred TRANSFER debits the balance x names and carries the destSupervisor flag") {
    for (mode, fromSupervisor, toSupervisor) <- Seq(
        (0L, false, false),
        (1L, true, false),
        (2L, false, true),
        (3L, true, true)
      )
    do
      withClue(s"x = $mode: ") {
        val context = threeServices()
        val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)

        transfer(hostCalls, createMockInstance(), Self, 300L, mode, amount = 700L) shouldBe HostCallResult.OK

        balances(context, 100L) shouldBe (if fromSupervisor then (10000L, 4300L) else (9300L, 5000L))
        balances(context, 300L) shouldBe ((10000L, 5000L))
        context.deferredTransfers.toList shouldBe List(
          DeferredTransfer(100L, 300L, 700L, JamBytes(memo), 100L, destSupervisor = toSupervisor)
        )
        context.modifiedAccounts shouldBe Set(100L)
      }
  }

  test("a supervisor defers a TRANSFER out of its junior's balances; the junior is the source") {
    for (mode, expected) <- Seq(0L -> (9300L, 5000L), 1L -> (10000L, 4300L)) do
      withClue(s"x = $mode: ") {
        val context = threeServices()
        val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)

        transfer(hostCalls, createMockInstance(), 200L, 300L, mode, amount = 700L) shouldBe HostCallResult.OK

        balances(context, 200L) shouldBe expected
        balances(context, 100L) shouldBe ((10000L, 5000L))
        context.deferredTransfers.toList shouldBe List(
          DeferredTransfer(200L, 300L, 700L, JamBytes(memo), 100L, destSupervisor = false)
        )
        context.modifiedAccounts shouldBe Set(200L)
      }
  }


  test("an immediate TRANSFER credits the destination at once and queues nothing") {
    val context = threeServices()
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)
    val instance = createMockInstance(gas = 5000L)

    transfer(hostCalls, instance, Self, 200L, mode = 0L, amount = 700L, gasLimit = 1_000_000L, memoAt = 0L) shouldBe
      HostCallResult.OK

    balances(context, 100L) shouldBe ((9300L, 5000L))
    balances(context, 200L) shouldBe ((10700L, 5000L))
    context.deferredTransfers shouldBe empty
    instance.gas shouldBe 5000L
    instance.isForcedOutOfGas shouldBe false
    context.modifiedAccounts shouldBe Set(100L, 200L)
  }

  test("an immediate TRANSFER moves between the balances x names") {
    val expected = Map(
      0L -> ((9300L, 5000L), (10700L, 5000L)),
      1L -> ((10000L, 4300L), (10700L, 5000L)),
      2L -> ((9300L, 5000L), (10000L, 5700L)),
      3L -> ((10000L, 4300L), (10000L, 5700L))
    )
    for (mode, (source, dest)) <- expected do
      withClue(s"x = $mode: ") {
        val context = threeServices()
        val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)

        transfer(hostCalls, createMockInstance(), Self, 200L, mode, amount = 700L, memoAt = 0L) shouldBe
          HostCallResult.OK

        balances(context, 100L) shouldBe source
        balances(context, 200L) shouldBe dest
        context.deferredTransfers shouldBe empty
      }
  }

  test("an immediate TRANSFER pulls from a junior into the caller") {
    val context = threeServices()
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)

    transfer(hostCalls, createMockInstance(), 200L, Self, mode = 1L, amount = 700L, memoAt = 0L) shouldBe
      HostCallResult.OK

    balances(context, 200L) shouldBe ((10000L, 4300L))
    balances(context, 100L) shouldBe ((10700L, 5000L))
    context.deferredTransfers shouldBe empty
    context.modifiedAccounts shouldBe Set(100L, 200L)
  }

  test("an immediate TRANSFER within one service moves between its two balances only (x = 1, 2)") {
    for (mode, expected) <- Seq(1L -> (10700L, 4300L), 2L -> (9300L, 5700L)) do
      withClue(s"x = $mode: ") {
        val context = threeServices()
        val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)
        transfer(hostCalls, createMockInstance(), 200L, 200L, mode, amount = 700L, memoAt = 0L) shouldBe
          HostCallResult.OK
        balances(context, 200L) shouldBe expected
        context.modifiedAccounts shouldBe Set(200L)
      }

    for mode <- Seq(0L, 3L) do
      withClue(s"x = $mode: ") {
        val context = threeServices()
        val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)
        transfer(hostCalls, createMockInstance(), 200L, 200L, mode, amount = 700L, memoAt = 0L) shouldBe
          HostCallResult.HUH
        balances(context, 200L) shouldBe ((10000L, 5000L))
        context.modifiedAccounts shouldBe empty
      }
  }

  test("an immediate TRANSFER to a service the caller neither is nor supervises is HUH") {
    val context = threeServices()
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)

    transfer(hostCalls, createMockInstance(), Self, 300L, mode = 0L, amount = 700L, memoAt = 0L) shouldBe
      HostCallResult.HUH
    balances(context, 100L) shouldBe ((10000L, 5000L))
    balances(context, 300L) shouldBe ((10000L, 5000L))
    context.modifiedAccounts shouldBe empty

    val asJunior = threeServices(caller = 200L)
    val juniorCalls = new AccumulationHostCalls(asJunior, List.empty, testConfig)
    transfer(juniorCalls, createMockInstance(), Self, 100L, mode = 0L, amount = 700L, memoAt = 0L) shouldBe
      HostCallResult.HUH
    balances(asJunior, 100L) shouldBe ((10000L, 5000L))
    balances(asJunior, 200L) shouldBe ((10000L, 5000L))
  }

  test("an immediate TRANSFER ignores the gas limit: no LOW below the destination's minimum") {
    val context = createTestContextWith(
      100L,
      Map(
        100L -> account(10000L, supervisor = 100L),
        200L -> account(1000L, supervisor = 100L, minMemoGas = 1000L)
      )
    )
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)

    transfer(hostCalls, createMockInstance(), Self, 200L, mode = 0L, amount = 100L, gasLimit = 0L, memoAt = 0L) shouldBe
      HostCallResult.OK
    context.x.accounts(200L).info.balance shouldBe 1100L

    transfer(hostCalls, createMockInstance(), Self, 200L, mode = 0L, amount = 100L, gasLimit = 0L) shouldBe
      HostCallResult.LOW
  }


  test("TRANSFER with x > 3 is HUH") {
    for
      mode <- Seq(4L, 5L, 1L << 32, (1L << 32) + 1L, Long.MinValue, -1L)
      memoAt <- Seq(memoAddr.toLong, 0L)
    do
      withClue(s"x = ${ULong(mode)}, memo at $memoAt: ") {
        val context = threeServices()
        val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)

        transfer(hostCalls, createMockInstance(), Self, 200L, mode, amount = 700L, memoAt = memoAt) shouldBe
          HostCallResult.HUH
        balances(context, 100L) shouldBe ((10000L, 5000L))
        balances(context, 200L) shouldBe ((10000L, 5000L))
        context.deferredTransfers shouldBe empty
        context.modifiedAccounts shouldBe empty
      }
  }

  test("TRANSFER out of a supervisor balance by a service which is not the supervisor is HUH") {
    for mode <- Seq(1L, 3L) do
      withClue(s"x = $mode: ") {
        val context = threeServices(caller = 200L)
        val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)

        transfer(hostCalls, createMockInstance(), Self, 300L, mode, amount = 700L) shouldBe HostCallResult.HUH
        balances(context, 200L) shouldBe ((10000L, 5000L))
        context.deferredTransfers shouldBe empty
        context.modifiedAccounts shouldBe empty
      }

    for (mode, toSupervisor) <- Seq(0L -> false, 2L -> true) do
      withClue(s"x = $mode: ") {
        val context = threeServices(caller = 200L)
        val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)

        transfer(hostCalls, createMockInstance(), Self, 300L, mode, amount = 700L) shouldBe HostCallResult.OK
        balances(context, 200L) shouldBe ((9300L, 5000L))
        context.deferredTransfers.map(_.destSupervisor).toList shouldBe List(toSupervisor)
      }
  }

  test("TRANSFER out of a service the caller neither is nor supervises is HUH") {
    for mode <- 0L to 3L do
      withClue(s"x = $mode: ") {
        val context = threeServices()
        val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)

        transfer(hostCalls, createMockInstance(), 300L, Self, mode, amount = 700L) shouldBe HostCallResult.HUH
        transfer(hostCalls, createMockInstance(), 300L, Self, mode, amount = 700L, memoAt = 0L) shouldBe
          HostCallResult.HUH
        balances(context, 300L) shouldBe ((10000L, 5000L))
        balances(context, 100L) shouldBe ((10000L, 5000L))
        context.deferredTransfers shouldBe empty
      }
  }

  test("TRANSFER is WHO when the source or the destination is missing, before any HUH") {
    val context = threeServices()
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)

    for memoAt <- Seq(memoAddr.toLong, 0L) do
      withClue(s"memo at $memoAt: ") {
        transfer(hostCalls, createMockInstance(), 999L, Self, mode = 0L, amount = 1L, memoAt = memoAt) shouldBe
          HostCallResult.WHO
        transfer(hostCalls, createMockInstance(), Self, 999L, mode = 0L, amount = 1L, memoAt = memoAt) shouldBe
          HostCallResult.WHO
        transfer(hostCalls, createMockInstance(), Self, 999L, mode = 9L, amount = 1L, memoAt = memoAt) shouldBe
          HostCallResult.WHO
        val aliased = (1L << 32) + 200L
        transfer(hostCalls, createMockInstance(), Self, aliased, mode = 0L, amount = 1L, memoAt = memoAt) shouldBe
          HostCallResult.WHO
      }
    context.modifiedAccounts shouldBe empty
  }

  test("a deferred TRANSFER reads its memo first: an unreadable memo panics before WHO") {
    val context = threeServices()
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)

    a[HostCallPanic] should be thrownBy
      transfer(hostCalls, createMockInstance(), Self, 999L, mode = 0L, amount = 1L, memoAt = UnmappedAddr.toLong)
  }

  test("TRANSFER checks permissions before the gas limit, and the gas limit before the balance") {
    val context = createTestContextWith(
      100L,
      Map(
        100L -> account(10000L, supervisor = 100L),
        300L -> account(10000L, supervisor = 300L, minMemoGas = 1000L)
      )
    )
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)

    transfer(hostCalls, createMockInstance(), Self, 300L, mode = 4L, amount = 1_000_000L, gasLimit = 1L) shouldBe
      HostCallResult.HUH
    transfer(hostCalls, createMockInstance(), Self, 300L, mode = 0L, amount = 1_000_000L, gasLimit = 1L) shouldBe
      HostCallResult.LOW
    val instance = createMockInstance(gas = 2000L)
    transfer(hostCalls, instance, Self, 300L, mode = 0L, amount = 1_000_000L, gasLimit = 5000L) shouldBe
      HostCallResult.CASH
    instance.isForcedOutOfGas shouldBe false
    instance.gas shouldBe 2000L
  }


  test("TRANSFER is CASH when the debited balance alone is short, whatever the other balance holds") {
    for (mode, amount) <- Seq(0L -> 10001L, 2L -> 10001L, 1L -> 5001L, 3L -> 5001L); memoAt <- Seq(memoAddr.toLong, 0L)
    do
      withClue(s"x = $mode, memo at $memoAt: ") {
        val context = threeServices()
        val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)

        transfer(hostCalls, createMockInstance(), Self, 200L, mode, amount, memoAt = memoAt) shouldBe
          HostCallResult.CASH
        balances(context, 100L) shouldBe ((10000L, 5000L))
        balances(context, 200L) shouldBe ((10000L, 5000L))
        context.deferredTransfers shouldBe empty
        context.modifiedAccounts shouldBe empty
      }
  }

  test("TRANSFER is CASH when the source's two balances together fall below its threshold") {
    def context(supervisorBalance: Long): AccumulationContext =
      createTestContextWith(
        100L,
        Map(
          100L -> account(1000L, supervisorBalance, supervisor = 100L),
          200L -> account(1000L, supervisor = 100L)
        )
      )

    for memoAt <- Seq(memoAddr.toLong, 0L) do
      withClue(s"memo at $memoAt: ") {
        val plain = context(supervisorBalance = 0L)
        val plainCalls = new AccumulationHostCalls(plain, List.empty, testConfig)
        transfer(plainCalls, createMockInstance(), Self, 200L, mode = 0L, amount = 751L, memoAt = memoAt) shouldBe
          HostCallResult.CASH
        balances(plain, 100L) shouldBe ((1000L, 0L))
        transfer(plainCalls, createMockInstance(), Self, 200L, mode = 0L, amount = 750L, memoAt = memoAt) shouldBe
          HostCallResult.OK
        balances(plain, 100L) shouldBe ((250L, 0L))

        val backed = context(supervisorBalance = 250L)
        val backedCalls = new AccumulationHostCalls(backed, List.empty, testConfig)
        transfer(backedCalls, createMockInstance(), Self, 200L, mode = 0L, amount = 1000L, memoAt = memoAt) shouldBe
          HostCallResult.OK
        balances(backed, 100L) shouldBe ((0L, 250L))
      }
  }

  test("an immediate TRANSFER between the two balances of one service never trips its threshold") {
    val context = createTestContextWith(100L, Map(100L -> account(250L, supervisor = 100L)))
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)

    transfer(hostCalls, createMockInstance(), Self, Self, mode = 2L, amount = 250L, memoAt = 0L) shouldBe
      HostCallResult.OK
    balances(context, 100L) shouldBe ((0L, 250L))
    transfer(hostCalls, createMockInstance(), Self, Self, mode = 1L, amount = 100L, memoAt = 0L) shouldBe
      HostCallResult.OK
    balances(context, 100L) shouldBe ((100L, 150L))
  }

  test("a deferred TRANSFER counts the gas above 2^63 - 1 (gasExcess) as remaining, and spends it first") {
    def run(excess: Long, gasLimit: Long): (AccumulationContext, MockPvmInstance, ULong) =
      val context = createTestContextWith(100L, Map(100L -> createTestAccount(10000L), 200L -> account(1000L)))
      context.gasExcess = excess
      val instance = createMockInstance(gas = 5000L)
      val r = transfer(new AccumulationHostCalls(context, List.empty, testConfig), instance, Self, 200L, 0L, 500L, gasLimit)
      (context, instance, r)

    val (c1, i1, r1) = run(excess = 1000L, gasLimit = 5500L)
    r1 shouldBe HostCallResult.OK
    c1.gasExcess shouldBe 0L
    i1.gas shouldBe 500L
    c1.deferredTransfers.map(_.gasLimit) shouldBe List(5500L)

    val (c2, i2, r2) = run(excess = Long.MinValue, gasLimit = Long.MinValue + 7L)
    r2 shouldBe HostCallResult.OK
    c2.gasExcess shouldBe 0L
    i2.gas shouldBe 4993L

    val (c3, i3, _) = run(excess = 100L, gasLimit = 6000L)
    i3.isForcedOutOfGas shouldBe true
    c3.gasExcess shouldBe 0L
    c3.deferredTransfers shouldBe empty
  }
