package io.forge.jam.protocol.accumulation.hostcalls

import io.forge.jam.core.LittleEndian
import io.forge.jam.core.primitives.Hash
import io.forge.jam.protocol.HostCallPanic
import io.forge.jam.protocol.accumulation._
import io.forge.jam.protocol.pvmhost.*
import io.forge.jam.protocol.state.*
import spire.math.ULong

/**
 * Tests for NEW (20) host call.
 * Creates new service accounts.
 */
class NewHostCallSpec extends HostCallTestBase:

  private val codeHash = Array.fill[Byte](32)(0xab.toByte)
  private val specAddr = 0x10000

  private def description(length: Long, minAccumulateGas: Long, minMemoGas: Long, gratis: Long): Array[Byte] =
    val out = new Array[Byte](60)
    System.arraycopy(codeHash, 0, out, 0, 32)
    LittleEndian.put(out, 32, length, 4)
    LittleEndian.put(out, 36, minAccumulateGas, 8)
    LittleEndian.put(out, 44, minMemoGas, 8)
    LittleEndian.put(out, 52, gratis, 8)
    out

  private def create(
      hostCalls: AccumulationHostCalls,
      source: Long = Self,
      requestedId: Long = 0L,
      mode: Long = 0L,
      length: Long = 1000L,
      minAccumulateGas: Long = 100L,
      minMemoGas: Long = 50L,
      gratis: Long = 0L
  ): ULong =
    val instance = createMockInstance()
    instance.writeBytes(specAddr, description(length, minAccumulateGas, minMemoGas, gratis))
    instance.setReg(7, source)
    instance.setReg(8, requestedId)
    instance.setReg(9, mode)
    instance.setReg(10, specAddr)
    hostCalls.dispatch(HostCall.NEW, instance)
    ULong(instance.reg(7))

  private def deposit(length: Long, gratis: Long = 0L): Long = 100L + 2 * 10L + 81L + length - gratis

  private def balances(context: AccumulationContext, service: Long): (Long, Long) =
    val info = context.x.accounts(service).info
    (info.balance, info.supervisorBalance)

  private def account(balance: Long, supervisorBalance: Long = 0L, supervisor: Long = 0L): ServiceAccount =
    ServiceAccount.empty(
      createTestServiceInfo(balance).copy(supervisorBalance = supervisorBalance, supervisor = supervisor)
    )

  private def threeServices(caller: Long = 100L): AccumulationContext =
    createTestContextWith(
      caller,
      Map(
        100L -> account(100000L, 50000L, supervisor = 100L),
        200L -> account(100000L, 50000L, supervisor = 100L),
        300L -> account(100000L, 50000L, supervisor = 300L)
      )
    )

  test("NEW: creates service account with correct parentService") {
    val context = createTestContext(balance = 10000000L)
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)

    val newServiceId = create(hostCalls).toLong
    newServiceId should be >= testConfig.minPublicServiceIndex

    val newAccount = context.x.accounts(newServiceId)
    newAccount.info.parentService shouldBe 100L // Creator's service ID
    newAccount.info.codeHash shouldBe Hash(codeHash)
    newAccount.info.minItemGas shouldBe 100L
    newAccount.info.minMemoGas shouldBe 50L
    newAccount.info.items shouldBe 2
    newAccount.info.bytesUsed shouldBe (81L + 1000L)
    newAccount.info.creationSlot shouldBe context.timeslot
    newAccount.preimageRequests shouldBe Map(PreimageKey(Hash(codeHash), 1000L) -> PreimageRequest(List.empty))
    newAccount.info.balance shouldBe deposit(1000L)
    context.x.accounts(100L).info.balance shouldBe (10000000L - deposit(1000L))
    context.modifiedAccounts shouldBe Set(100L)
  }

  test("NEW: returns CASH when balance insufficient") {
    val context = createTestContext(balance = 100L) // Low balance
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)

    create(hostCalls) shouldBe HostCallResult.CASH
    context.x.accounts.keySet shouldBe Set(100L)
    context.modifiedAccounts shouldBe empty
  }

  test("NEW: returns HUH when non-manager tries to set gratisStorage != 0") {
    val context = createTestContext(balance = 10000000L)
    context.x.manager = 999L // Caller (100L) is NOT the manager

    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)

    create(hostCalls, length = 100L, minAccumulateGas = 1000L, minMemoGas = 100L, gratis = 500L) shouldBe
      HostCallResult.HUH
    context.x.accounts.keySet shouldBe Set(100L)
  }

  test("NEW reads gratisStorage from the description; the manager may set it, which lowers the deposit") {
    val context = createTestContext(balance = 10000000L)
    context.x.manager = 100L

    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)

    val newServiceId = create(hostCalls, gratis = 500L).toLong
    val newAccount = context.x.accounts(newServiceId)
    newAccount.info.depositOffset shouldBe 500L
    newAccount.info.balance shouldBe deposit(1000L, gratis = 500L)
    context.x.accounts(100L).info.balance shouldBe (10000000L - deposit(1000L, gratis = 500L))
  }

  test("NEW: returns FULL when registrar requests existing service ID") {
    val context = createTestContext(balance = 10000000L)
    context.x.registrar = 100L // Caller IS the registrar
    // Add a service at ID 5 (below minPublicServiceIndex)
    context.x.accounts = context.x.accounts.updated(5L, createTestAccount(1000L))

    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)

    create(hostCalls, requestedId = 5L, length = 100L) shouldBe HostCallResult.FULL
    context.x.accounts(5L) shouldBe createTestAccount(1000L)
    context.x.accounts(100L).info.balance shouldBe 10000000L
    context.modifiedAccounts shouldBe empty
  }

  test("NEW takes the registrar's requested id from r8; any other caller's r8 is ignored") {
    val asRegistrar = createTestContext(balance = 10000000L)
    asRegistrar.x.registrar = 100L
    val nextBefore = asRegistrar.nextAccountIndex
    create(new AccumulationHostCalls(asRegistrar, List.empty, testConfig), requestedId = 7L) shouldBe ULong(7L)
    asRegistrar.x.accounts.contains(7L) shouldBe true
    asRegistrar.nextAccountIndex shouldBe nextBefore

    val notRegistrar = createTestContext(balance = 10000000L)
    notRegistrar.x.registrar = 999L
    val assigned = create(new AccumulationHostCalls(notRegistrar, List.empty, testConfig), requestedId = 7L).toLong
    assigned shouldBe nextBefore
    notRegistrar.x.accounts.contains(7L) shouldBe false
    notRegistrar.nextAccountIndex should not be nextBefore
  }


  test("NEW makes the caller the supervisor and parent of the new account") {
    val caller = account(10000000L)
    val context =
      createTestContextWith(100L, Map(100L -> caller.copy(info = caller.info.copy(creationSlot = 77L))))
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)

    val newServiceId = create(hostCalls).toLong

    val info = context.x.accounts(newServiceId).info
    info.supervisor shouldBe 100L
    info.supervisorCreationSlot shouldBe 77L
    info.parentService shouldBe 100L
    info.creationSlot shouldBe context.timeslot
    info.supervisorBalance shouldBe 0L
    ServiceAccount.effectiveSupervisor(context.x.accounts, newServiceId) shouldBe 100L
  }

  test("NEW takes the deposit from a junior named in r7; the caller still supervises the new account") {
    val context = threeServices()
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)

    val newServiceId = create(hostCalls, source = 200L).toLong
    newServiceId should be >= testConfig.minPublicServiceIndex

    balances(context, 200L) shouldBe ((100000L - deposit(1000L), 50000L))
    balances(context, 100L) shouldBe ((100000L, 50000L))
    balances(context, newServiceId) shouldBe ((deposit(1000L), 0L))
    val info = context.x.accounts(newServiceId).info
    info.supervisor shouldBe 100L
    info.parentService shouldBe 100L
    context.modifiedAccounts shouldBe Set(200L)
  }

  test("NEW moves the deposit between the balances x names") {
    val d = deposit(1000L)
    val expected = Map(
      0L -> ((100000L - d, 50000L), (d, 0L)),
      1L -> ((100000L, 50000L - d), (d, 0L)),
      2L -> ((100000L - d, 50000L), (0L, d)),
      3L -> ((100000L, 50000L - d), (0L, d))
    )
    for (mode, (source, created)) <- expected do
      withClue(s"x = $mode: ") {
        val context = threeServices()
        val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)

        val newServiceId = create(hostCalls, source = 200L, mode = mode).toLong

        context.x.accounts.contains(newServiceId) shouldBe true
        balances(context, 200L) shouldBe source
        balances(context, newServiceId) shouldBe created
        balances(context, 100L) shouldBe ((100000L, 50000L))
        context.modifiedAccounts shouldBe Set(200L)
      }
  }

  test("NEW with x > 3 is HUH") {
    for mode <- Seq(4L, 5L, 1L << 32, (1L << 32) + 1L, Long.MinValue, -1L) do
      withClue(s"x = ${ULong(mode)}: ") {
        val context = threeServices()
        val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)

        create(hostCalls, mode = mode) shouldBe HostCallResult.HUH
        context.x.accounts.keySet shouldBe Set(100L, 200L, 300L)
        context.modifiedAccounts shouldBe empty
      }
  }

  test("NEW out of a service the caller neither is nor supervises is HUH") {
    for mode <- 0L to 3L do
      withClue(s"x = $mode: ") {
        val context = threeServices()
        val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)

        create(hostCalls, source = 300L, mode = mode) shouldBe HostCallResult.HUH
        balances(context, 300L) shouldBe ((100000L, 50000L))
        context.x.accounts.keySet shouldBe Set(100L, 200L, 300L)
      }
  }

  test("NEW out of a supervisor balance by a service which is not the supervisor is HUH") {
    for mode <- Seq(1L, 3L) do
      withClue(s"x = $mode: ") {
        val context = threeServices(caller = 200L)
        val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)

        create(hostCalls, mode = mode) shouldBe HostCallResult.HUH
        balances(context, 200L) shouldBe ((100000L, 50000L))
        context.x.accounts.keySet shouldBe Set(100L, 200L, 300L)
      }

    for mode <- Seq(0L, 2L) do
      withClue(s"x = $mode: ") {
        val context = threeServices(caller = 200L)
        val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)

        val newServiceId = create(hostCalls, mode = mode).toLong
        balances(context, 200L) shouldBe ((100000L - deposit(1000L), 50000L))
        context.x.accounts(newServiceId).info.supervisor shouldBe 200L
      }
  }

  test("NEW is WHO when the paying service is missing") {
    val context = threeServices()
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)

    create(hostCalls, source = 999L) shouldBe HostCallResult.WHO
    create(hostCalls, source = 999L, mode = 9L) shouldBe HostCallResult.WHO
    context.x.accounts.keySet shouldBe Set(100L, 200L, 300L)
    context.modifiedAccounts shouldBe empty
  }

  test("NEW checks the description, then the length, then the service (panic, HUH, WHO)") {
    val context = threeServices()
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)

    val unreadable = createMockInstance()
    unreadable.setReg(7, 999L)
    unreadable.setReg(9, 9L)
    unreadable.setReg(10, UnmappedAddr)
    a[HostCallPanic] should be thrownBy hostCalls.dispatch(HostCall.NEW, unreadable)

    val truncated = createMockInstance()
    truncated.setReg(7, Self)
    truncated.setReg(10, 0x100000 - 59)
    a[HostCallPanic] should be thrownBy hostCalls.dispatch(HostCall.NEW, truncated)

    for length <- Seq(0xfffffffeL, 0xffffffffL) do
      create(hostCalls, source = 999L, length = length) shouldBe HostCallResult.HUH
    create(hostCalls, source = 999L, length = 0xfffffffdL) shouldBe HostCallResult.WHO
  }

  test("NEW is CASH when the debited balance alone is short, whatever the other balance holds") {
    val d = deposit(1000L)
    for (mode, regular, held) <- Seq(
        (0L, d - 1, 1000000L),
        (2L, d - 1, 1000000L),
        (1L, 1000000L, d - 1),
        (3L, 1000000L, d - 1)
      )
    do
      withClue(s"x = $mode: ") {
        val context = createTestContextWith(100L, Map(100L -> account(regular, held, supervisor = 100L)))
        val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)

        create(hostCalls, mode = mode) shouldBe HostCallResult.CASH
        balances(context, 100L) shouldBe ((regular, held))
        context.x.accounts.keySet shouldBe Set(100L)
        context.modifiedAccounts shouldBe empty
      }
  }

  test("NEW is CASH when the paying service's two balances together fall below its threshold") {
    val d = deposit(0L)

    def payFrom(regular: Long, held: Long): (ULong, AccumulationContext) =
      val context = createTestContextWith(100L, Map(100L -> account(regular, held, supervisor = 100L)))
      (create(new AccumulationHostCalls(context, List.empty, testConfig), length = 0L), context)

    payFrom(d + 249L, 0L)._1 shouldBe HostCallResult.CASH
    val (created, left) = payFrom(d + 250L, 0L)
    left.x.accounts.contains(created.toLong) shouldBe true
    balances(left, 100L) shouldBe ((250L, 0L))

    payFrom(d, 249L)._1 shouldBe HostCallResult.CASH
    val (backed, emptied) = payFrom(d, 250L)
    emptied.x.accounts.contains(backed.toLong) shouldBe true
    balances(emptied, 100L) shouldBe ((0L, 250L))
  }

  // Omega_N: l is any value in N_{2^32}; a.octets = 81 + l and
  // a.minbalance = B_S + 2*B_I + (81 + l)*B_L - gratis. With the test caller
  // (items = 5, octets = 100, gratis = 0) its own threshold is 100 + 50 + 100 = 250.
  private val callerThreshold = 250L
  private def newThreshold(l: Long): Long = 100L + 2L * 10L + (81L + l)

  private def runNew(balance: Long, length: Long): (AccumulationContext, MockPvmInstance, Array[Byte]) =
    val context = createTestContext(balance = balance)
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)
    val instance = createMockInstance()
    instance.writeBytes(specAddr, description(length, 100L, 50L, 0L))
    instance.setReg(7, Self)
    instance.setReg(8, 0L)
    instance.setReg(9, 0L)
    instance.setReg(10, specAddr)
    hostCalls.dispatch(HostCall.NEW, instance)
    (context, instance, codeHash)

  private def assertCreated(length: Long, balance: Long): Unit =
    val (context, instance, codeHash) = runNew(balance, length)
    val newServiceId = instance.reg(7)
    newServiceId should be >= testConfig.minPublicServiceIndex
    val created = context.x.accounts(newServiceId)
    created.info.bytesUsed shouldBe 81L + length
    created.info.items shouldBe 2
    created.info.balance shouldBe newThreshold(length)
    created.preimageRequests.keySet shouldBe Set(
      PreimageKey(io.forge.jam.core.primitives.Hash(codeHash), length)
    )
    context.x.accounts(100L).info.balance shouldBe balance - newThreshold(length)

  test("NEW: length 2^31 with sufficient balance returns OK with footprint 81 + 2^31") {
    val l = 1L << 31
    assertCreated(l, newThreshold(l) + callerThreshold)
  }

  test("NEW: length 2^32 - 3, the largest in N_P, with sufficient balance returns OK with footprint 81 + l") {
    val l = 0xfffffffdL
    assertCreated(l, newThreshold(l) + callerThreshold)
  }

  test("NEW: length 2^31 with balance one short returns CASH and creates nothing") {
    val l = 1L << 31
    val balance = newThreshold(l) + callerThreshold - 1L
    val (context, instance, _) = runNew(balance, l)
    ULong(instance.reg(7)) shouldBe HostCallResult.CASH
    context.x.accounts.keySet shouldBe Set(100L)
    context.x.accounts(100L).info.balance shouldBe balance
  }

  test("NEW: small length at the exact balance boundary is unchanged (OK, then CASH one below)") {
    val l = 1000L
    assertCreated(l, newThreshold(l) + callerThreshold)
    val (_, instance, _) = runNew(newThreshold(l) + callerThreshold - 1L, l)
    ULong(instance.reg(7)) shouldBe HostCallResult.CASH
  }
