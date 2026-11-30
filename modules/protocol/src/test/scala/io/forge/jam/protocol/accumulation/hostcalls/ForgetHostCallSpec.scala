package io.forge.jam.protocol.accumulation.hostcalls

import io.forge.jam.core.JamBytes
import io.forge.jam.core.primitives.Hash
import io.forge.jam.protocol.accumulation._
import io.forge.jam.protocol.pvmhost.*
import io.forge.jam.protocol.state.*
import spire.math.ULong

/**
 * Tests for FORGET (26) host call.
 * Forgets preimage requests.
 */
class ForgetHostCallSpec extends HostCallTestBase:

  private val hash = Array.fill[Byte](32)(0x42.toByte)
  private val hashAddr = 0x10000
  private val requestKey = PreimageKey(Hash(hash), 100)

  private def forget(
      hostCalls: AccumulationHostCalls,
      instance: MockPvmInstance,
      target: Long,
      length: Long = 100L
  ): ULong =
    instance.writeBytes(hashAddr, hash)
    instance.setReg(7, target)
    instance.setReg(8, hashAddr)
    instance.setReg(9, length)
    hostCalls.dispatch(HostCall.FORGET, instance)
    ULong(instance.reg(7))

  private def withRequest(context: AccumulationContext, service: Long, slots: List[Long]): Unit =
    val account = context.x.accounts(service)
    context.x.accounts = context.x.accounts.updated(
      service,
      account.copy(preimageRequests = account.preimageRequests.updated(requestKey, PreimageRequest(slots)))
    )

  test("FORGET: removes preimage request with empty history") {
    val context = createTestContext(balance = 10000000L)

    // First solicit
    withRequest(context, 100L, List.empty)

    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)

    forget(hostCalls, createMockInstance(), Self) shouldBe HostCallResult.OK

    // Verify request was removed
    context.x.accounts(100L).preimageRequests.contains(requestKey) shouldBe false
    context.modifiedAccounts shouldBe Set(100L)
  }

  private def holdingPreimage(context: AccumulationContext, service: Long): Unit =
    val account = context.x.accounts(service)
    context.x.accounts =
      context.x.accounts.updated(service, account.copy(preimages = account.preimages.updated(Hash(hash), JamBytes(Array[Byte](1, 2, 3)))))

  test("FORGET (GP #545): a request never provided is dropped without the preimage held under the same hash") {
    val context = createTestContext(balance = 10000000L)
    holdingPreimage(context, 100L)
    withRequest(context, 100L, List.empty)
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)

    forget(hostCalls, createMockInstance(), Self) shouldBe HostCallResult.OK

    context.x.accounts(100L).preimageRequests.contains(requestKey) shouldBe false
    context.x.accounts(100L).preimages.keySet shouldBe Set(Hash(hash))
  }

  test("FORGET (GP #545): an expired [x, y] request takes its preimage with it") {
    val context = createTestContextWith(100L, Map(100L -> createTestAccount(10000000L)), timeslot = 100000L)
    holdingPreimage(context, 100L)
    withRequest(context, 100L, List(500L, 1000L))
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)

    forget(hostCalls, createMockInstance(), Self) shouldBe HostCallResult.OK

    context.x.accounts(100L).preimageRequests.contains(requestKey) shouldBe false
    context.x.accounts(100L).preimages shouldBe empty
  }

  test("FORGET: returns HUH when request not found") {
    val context = createTestContext()
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)

    forget(hostCalls, createMockInstance(), Self) shouldBe HostCallResult.HUH
    context.modifiedAccounts shouldBe empty
  }

  test("FORGET: returns HUH when can't forget (count == 3 but not expired)") {
    val context = createTestContext(balance = 10000000L)

    // Add request with count == 3 but recent timestamp (not expired)
    // timeslots[1] must be < (context.timeslot - expungePeriod) to be expired
    withRequest(context, 100L, List(500L, 999L, 600L)) // count == 3

    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)

    forget(hostCalls, createMockInstance(), Self) shouldBe HostCallResult.HUH
    context.x.accounts(100L).preimageRequests.get(requestKey) shouldBe Some(PreimageRequest(List(500L, 999L, 600L)))
  }

  test("FORGET: returns OK for available1 case (count == 1)") {
    val context = createTestContext(balance = 10000000L)

    // Add request with count == 1 (available)
    withRequest(context, 100L, List(500L)) // count == 1

    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)

    forget(hostCalls, createMockInstance(), Self) shouldBe HostCallResult.OK

    // Verify timeslot was appended
    val updatedRequest = context.x.accounts(100L).preimageRequests.get(requestKey)
    updatedRequest shouldBe defined
    updatedRequest.get.requestedAt.size shouldBe 2
    updatedRequest.get.requestedAt(1) shouldBe context.timeslot // Updated to now
  }

  test("FORGET: returns OK for expunge case (count == 2 and expired)") {
    // Create context with high timeslot so expunge period is satisfied
    val context = createTestContextWith(100L, Map(100L -> createTestAccount(10000000L)), timeslot = 100000L)

    // Add request with count == 2 and old timestamp (expired)
    withRequest(context, 100L, List(500L, 1000L)) // count == 2, expired

    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)

    forget(hostCalls, createMockInstance(), Self) shouldBe HostCallResult.OK

    // Verify request was removed (expunged)
    context.x.accounts(100L).preimageRequests.contains(requestKey) shouldBe false
  }

  test("FORGET: returns OK for available3 case (count == 3 and expired)") {
    // Create context with high timeslot for expiration
    val context = createTestContextWith(100L, Map(100L -> createTestAccount(10000000L)), timeslot = 100000L)

    // Add request with count == 3 and expired (timeslots(1) < minHoldSlot)
    withRequest(context, 100L, List(500L, 1000L, 2000L)) // count == 3, expired

    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)

    forget(hostCalls, createMockInstance(), Self) shouldBe HostCallResult.OK

    // Verify timeslots were updated to [t2, now] per GP available3 case
    val updatedRequest = context.x.accounts(100L).preimageRequests.get(requestKey)
    updatedRequest shouldBe defined
    updatedRequest.get.requestedAt.size shouldBe 2
    updatedRequest.get.requestedAt(0) shouldBe 2000L // Original t2
    updatedRequest.get.requestedAt(1) shouldBe context.timeslot // Updated to now
  }

  test("FORGET: returns WHO when current service account not found") {
    // Create context where serviceIndex doesn't exist in accounts
    val context = createTestContextWith(100L, Map.empty)
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)

    forget(hostCalls, createMockInstance(), Self) shouldBe HostCallResult.WHO
  }

  test("FORGET: returns HUH when z >= 2^32, even with an unreadable hash pointer") {
    val context = createTestContext()
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)
    val instance = createMockInstance()

    // No hash written at hashAddr, and hashAddr is out of the mapped memory
    // range -- if the HUH-z guard did not run FIRST, this would panic.
    instance.setReg(7, Self)
    instance.setReg(8, 0x7fffffff)
    instance.setReg(9, 0x100000000L) // z = 2^32, not in bloblength

    noException should be thrownBy hostCalls.dispatch(HostCall.FORGET, instance)

    // With minHoldSlot = 0 and timeslots[1] = 999 >= 0, isAvailable3 is false
    ULong(instance.reg(7)) shouldBe HostCallResult.HUH
    context.x.accounts(100L).preimageRequests shouldBe empty
  }


  test("FORGET by the supervisor expunges the junior's request and marks the junior modified") {
    val context = createSupervisorContext()
    val unsolicited = context.x.accounts(200L).info
    context.x.accounts = context.x.accounts.updated(
      200L,
      context.x.accounts(200L).copy(info =
        unsolicited.copy(items = unsolicited.items + 2, bytesUsed = unsolicited.bytesUsed + 81 + 100)
      )
    )
    withRequest(context, 200L, List.empty)
    val infoKey = StateKey.computePreimageInfoStateKey(200L, 100L, JamBytes(hash))
    context.writeRawData(infoKey, StateKey.encodePreimageInfoValue(List.empty))
    val supervisorBefore = context.x.accounts(100L)

    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)

    forget(hostCalls, createMockInstance(), 200L) shouldBe HostCallResult.OK

    val junior = context.x.accounts(200L)
    junior.preimageRequests.contains(requestKey) shouldBe false
    junior.info shouldBe unsolicited
    context.readRawData(infoKey) shouldBe None
    context.x.accounts(100L) shouldBe supervisorBefore
    context.modifiedAccounts shouldBe Set(200L)
  }

  test("FORGET by the supervisor marks an available request of the junior as unrequested") {
    val context = createSupervisorContext()
    withRequest(context, 200L, List(500L))
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)

    forget(hostCalls, createMockInstance(), 200L) shouldBe HostCallResult.OK

    context.x.accounts(200L).preimageRequests.get(requestKey) shouldBe Some(PreimageRequest(List(500L, context.timeslot)))
    context.modifiedAccounts shouldBe Set(200L)
  }

  test("FORGET of a service the caller does not supervise is HUH") {
    val context = createSupervisorContext()
    withRequest(context, 300L, List.empty)
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)
    forget(hostCalls, createMockInstance(), 300L) shouldBe HostCallResult.HUH
    context.x.accounts(300L).preimageRequests.contains(requestKey) shouldBe true
    context.modifiedAccounts shouldBe empty

    val asJunior = createSupervisorContext(caller = 200L)
    withRequest(asJunior, 100L, List.empty)
    val juniorCalls = new AccumulationHostCalls(asJunior, List.empty, testConfig)
    forget(juniorCalls, createMockInstance(), 100L) shouldBe HostCallResult.HUH
    asJunior.x.accounts(100L).preimageRequests.contains(requestKey) shouldBe true
    asJunior.modifiedAccounts shouldBe empty
  }

  test("FORGET of a missing service is WHO") {
    val context = createSupervisorContext()
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)

    forget(hostCalls, createMockInstance(), 999L) shouldBe HostCallResult.WHO
    context.modifiedAccounts shouldBe empty
  }

  test("FORGET checks z, then the hash, then the service (HUH, panic, WHO)") {
    val context = createSupervisorContext()
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)

    val badZ = createMockInstance()
    badZ.setReg(7, 999L)
    badZ.setReg(8, UnmappedAddr)
    badZ.setReg(9, 0x100000000L)
    hostCalls.dispatch(HostCall.FORGET, badZ)
    ULong(badZ.reg(7)) shouldBe HostCallResult.HUH

    val badHash = createMockInstance()
    badHash.setReg(7, 999L)
    badHash.setReg(8, UnmappedAddr)
    badHash.setReg(9, 100)
    an[io.forge.jam.protocol.HostCallPanic] should be thrownBy hostCalls.dispatch(HostCall.FORGET, badHash)
  }
