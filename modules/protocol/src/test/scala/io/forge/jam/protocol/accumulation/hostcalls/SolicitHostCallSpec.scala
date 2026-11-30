package io.forge.jam.protocol.accumulation.hostcalls

import io.forge.jam.core.JamBytes
import io.forge.jam.core.primitives.Hash
import io.forge.jam.protocol.accumulation._
import io.forge.jam.protocol.pvmhost.*
import io.forge.jam.protocol.state.*
import spire.math.ULong

/**
 * Tests for SOLICIT (25) host call.
 * Requests a preimage.
 */
class SolicitHostCallSpec extends HostCallTestBase:

  private val hash = Array.fill[Byte](32)(0x42.toByte)
  private val hashAddr = 0x10000

  private def solicit(
      hostCalls: AccumulationHostCalls,
      instance: MockPvmInstance,
      target: Long,
      length: Long
  ): ULong =
    instance.writeBytes(hashAddr, hash)
    instance.setReg(7, target)
    instance.setReg(8, hashAddr)
    instance.setReg(9, length)
    hostCalls.dispatch(HostCall.SOLICIT, instance)
    ULong(instance.reg(7))

  private def withRequest(context: AccumulationContext, service: Long, key: PreimageKey, slots: List[Long]): Unit =
    val account = context.x.accounts(service)
    context.x.accounts = context.x.accounts.updated(
      service,
      account.copy(preimageRequests = account.preimageRequests.updated(key, PreimageRequest(slots)))
    )

  test("SOLICIT: creates preimage request and returns OK") {
    val context = createTestContext(balance = 10000000L)
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)

    solicit(hostCalls, createMockInstance(), Self, 100) shouldBe HostCallResult.OK

    // Verify request was created
    val key = PreimageKey(Hash(hash), 100)
    context.x.accounts(100L).preimageRequests.get(key) shouldBe Some(PreimageRequest(List.empty))
    context.modifiedAccounts shouldBe Set(100L)
  }

  /** An account whose deposit is waived (gratis = 2^64 - 1), so only the footprint bounds can refuse a request. */
  private def waivedContext(items: Int, bytesUsed: Long): AccumulationContext =
    val info = createTestServiceInfo(0L).copy(items = items, bytesUsed = bytesUsed, depositOffset = -1L)
    createTestContextWith(100L, Map(100L -> ServiceAccount.empty(info)))

  test("SOLICIT (GP #581): FULL when the new item count is not below 2^32") {
    for (items, expected) <- Seq((-3, HostCallResult.OK), (-2, HostCallResult.FULL), (-1, HostCallResult.FULL)) do
      val context = waivedContext(items, bytesUsed = 100L)
      val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)
      withClue(s"items = ${items.toLong & 0xffffffffL}: ") {
        solicit(hostCalls, createMockInstance(), Self, 100) shouldBe expected
        context.x.accounts(100L).preimageRequests.isEmpty shouldBe (expected == HostCallResult.FULL)
      }
  }

  test("SOLICIT (GP #581): FULL when the new octet count is not below 2^64") {
    // 81 + 100 more octets: 2^64 - 182 still fits, 2^64 - 181 does not.
    for (bytes, expected) <- Seq((-182L, HostCallResult.OK), (-181L, HostCallResult.FULL), (-1L, HostCallResult.FULL)) do
      val context = waivedContext(items = 5, bytesUsed = bytes)
      val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)
      withClue(s"octets = ${java.lang.Long.toUnsignedString(bytes)}: ") {
        solicit(hostCalls, createMockInstance(), Self, 100) shouldBe expected
        context.x.accounts(100L).info.bytesUsed shouldBe (if expected == HostCallResult.OK then bytes + 181L else bytes)
      }
  }

  test("SOLICIT: returns HUH when already in invalid state") {
    val context = createTestContext(balance = 10000000L)

    // Add existing request with count == 1 (available, can't re-solicit)
    val key = PreimageKey(Hash(hash), 100)
    withRequest(context, 100L, key, List(500L))

    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)

    solicit(hostCalls, createMockInstance(), Self, 100) shouldBe HostCallResult.HUH
    context.x.accounts(100L).preimageRequests.get(key) shouldBe Some(PreimageRequest(List(500L)))
    context.modifiedAccounts shouldBe empty
  }

  test("SOLICIT: returns FULL when balance threshold exceeded") {
    val context = createTestContext(balance = 100L) // Very low balance
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)

    solicit(hostCalls, createMockInstance(), Self, 100000) shouldBe HostCallResult.FULL
    context.x.accounts(100L).preimageRequests shouldBe empty
  }

  test("SOLICIT: returns OK for re-solicit when count == 2 (previously available)") {
    val context = createTestContext(balance = 10000000L)

    // Add existing request with count == 2 (previously available, can re-solicit)
    val key = PreimageKey(Hash(hash), 100)
    withRequest(context, 100L, key, List(500L, 600L))

    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)

    solicit(hostCalls, createMockInstance(), Self, 100) shouldBe HostCallResult.OK
    context.x.accounts(100L).preimageRequests.get(key) shouldBe
      Some(PreimageRequest(List(500L, 600L, context.timeslot)))
  }

  test("SOLICIT: returns WHO when current service account not found") {
    // Create context where serviceIndex doesn't exist in accounts
    val context = createTestContextWith(100L, Map.empty)
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)

    solicit(hostCalls, createMockInstance(), Self, 100) shouldBe HostCallResult.WHO
  }

  test("SOLICIT: returns HUH when z >= 2^32, even with an unreadable hash pointer") {
    val context = createTestContext(balance = 10000000L)
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)
    val instance = createMockInstance()

    // No hash written at hashAddr, and hashAddr is out of the mapped memory
    // range -- if the HUH-z guard did not run FIRST, this would panic.
    instance.setReg(7, Self)
    instance.setReg(8, 0x7fffffff)
    instance.setReg(9, 0x100000000L) // z = 2^32, not in bloblength

    noException should be thrownBy hostCalls.dispatch(HostCall.SOLICIT, instance)

    ULong(instance.reg(7)) shouldBe HostCallResult.HUH
    // No preimage request should have been created.
    context.x.accounts(100L).preimageRequests shouldBe empty
  }


  test("SOLICIT by the supervisor creates the request on the junior and marks the junior modified") {
    val context = createSupervisorContext()
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)
    val juniorBefore = context.x.accounts(200L).info
    val supervisorBefore = context.x.accounts(100L)

    solicit(hostCalls, createMockInstance(), 200L, 100) shouldBe HostCallResult.OK

    val key = PreimageKey(Hash(hash), 100)
    val junior = context.x.accounts(200L)
    junior.preimageRequests.get(key) shouldBe Some(PreimageRequest(List.empty))
    junior.info.items shouldBe (juniorBefore.items + 2)
    junior.info.bytesUsed shouldBe (juniorBefore.bytesUsed + 81 + 100)
    context.readRawData(StateKey.computePreimageInfoStateKey(200L, 100L, JamBytes(hash))) shouldBe
      Some(StateKey.encodePreimageInfoValue(List.empty))
    context.x.accounts(100L) shouldBe supervisorBefore
    context.modifiedAccounts shouldBe Set(200L)
  }

  test("SOLICIT for a service the caller does not supervise is HUH") {
    val context = createSupervisorContext()
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)
    solicit(hostCalls, createMockInstance(), 300L, 100) shouldBe HostCallResult.HUH
    context.x.accounts(300L).preimageRequests shouldBe empty
    context.modifiedAccounts shouldBe empty

    val asJunior = createSupervisorContext(caller = 200L)
    val juniorCalls = new AccumulationHostCalls(asJunior, List.empty, testConfig)
    solicit(juniorCalls, createMockInstance(), 100L, 100) shouldBe HostCallResult.HUH
    asJunior.x.accounts(100L).preimageRequests shouldBe empty
    asJunior.modifiedAccounts shouldBe empty
  }

  test("SOLICIT for a missing service is WHO") {
    val context = createSupervisorContext()
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)

    solicit(hostCalls, createMockInstance(), 999L, 100) shouldBe HostCallResult.WHO
    context.modifiedAccounts shouldBe empty
  }

  test("SOLICIT checks z, then the hash, then the service (HUH, panic, WHO)") {
    val context = createSupervisorContext()
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)

    val badZ = createMockInstance()
    badZ.setReg(7, 999L)
    badZ.setReg(8, 0x7fffffff)
    badZ.setReg(9, 0x100000000L)
    hostCalls.dispatch(HostCall.SOLICIT, badZ)
    ULong(badZ.reg(7)) shouldBe HostCallResult.HUH

    val badHash = createMockInstance()
    badHash.setReg(7, 999L)
    badHash.setReg(8, UnmappedAddr)
    badHash.setReg(9, 100)
    an[io.forge.jam.protocol.HostCallPanic] should be thrownBy hostCalls.dispatch(HostCall.SOLICIT, badHash)
  }

  test("SOLICIT is FULL only when balance plus supervisor balance is below the new threshold") {
    def contextWith(supervisorBalance: Long): AccumulationContext =
      val account = createTestAccount(100L)
      createTestContextWith(
        100L,
        Map(100L -> account.copy(info = account.info.copy(supervisorBalance = supervisorBalance)))
      )

    val short = contextWith(supervisorBalance = 1250L)
    solicit(new AccumulationHostCalls(short, List.empty, testConfig), createMockInstance(), Self, 1000) shouldBe
      HostCallResult.FULL

    val enough = contextWith(supervisorBalance = 1251L)
    solicit(new AccumulationHostCalls(enough, List.empty, testConfig), createMockInstance(), Self, 1000) shouldBe
      HostCallResult.OK
  }
