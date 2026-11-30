package io.forge.jam.protocol.accumulation.hostcalls

import io.forge.jam.core.JamBytes
import io.forge.jam.core.primitives.Hash
import io.forge.jam.protocol.accumulation._
import io.forge.jam.protocol.pvmhost.*
import io.forge.jam.protocol.state.*
import spire.math.ULong

/**
 * Tests for QUERY (24) host call.
 * Queries preimage request status.
 */
class QueryHostCallSpec extends HostCallTestBase:

  test("QUERY: returns NONE when preimage not requested") {
    val context = createTestContext()
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)
    val instance = createMockInstance()

    val hash = Array.fill[Byte](32)(0x42.toByte)
    val hashAddr = 0x10000
    instance.writeBytes(hashAddr, hash)

    instance.setReg(7, Self)
    instance.setReg(8, hashAddr)
    instance.setReg(9, 100)

    hostCalls.dispatch(HostCall.QUERY, instance)

    ULong(instance.reg(7)) shouldBe HostCallResult.NONE
  }

  test("QUERY: returns packed count and timeslots on success") {
    val context = createTestContext()

    // Add preimage request with timeslots
    val hash = Array.fill[Byte](32)(0x42.toByte)
    val key = PreimageKey(Hash(hash), 100)
    context.x.accounts = context.x.accounts.updated(
      100L,
      context.x.accounts(100L).copy(
        preimageRequests = context.x.accounts(100L).preimageRequests.updated(key, PreimageRequest(List(500L, 600L)))
      )
    )

    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)
    val instance = createMockInstance()

    val hashAddr = 0x10000
    instance.writeBytes(hashAddr, hash)

    instance.setReg(7, Self)
    instance.setReg(8, hashAddr)
    instance.setReg(9, 100)

    hostCalls.dispatch(HostCall.QUERY, instance)

    // [500, 600] packs as r7 = 2 + 500·2^32, r8 = 600
    ULong(instance.reg(7)) shouldBe (ULong(2) + (ULong(500) << 32))
    ULong(instance.reg(8)) shouldBe ULong(600)
  }

  test("QUERY: returns WHO when current service account not found") {
    // Create context where serviceIndex doesn't exist in accounts
    val context = createTestContextWith(100L, Map.empty) // No accounts!
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)
    val instance = createMockInstance()

    val hash = Array.fill[Byte](32)(0x42.toByte)
    val hashAddr = 0x10000
    instance.writeBytes(hashAddr, hash)

    instance.setReg(7, Self)
    instance.setReg(8, hashAddr)
    instance.setReg(9, 100)

    hostCalls.dispatch(HostCall.QUERY, instance)

    ULong(instance.reg(7)) shouldBe HostCallResult.WHO
  }

  test("QUERY: returns HUH when z >= 2^32, even with an unreadable hash pointer") {
    val context = createTestContext()
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)
    val instance = createMockInstance()

    // No hash written at hashAddr, and hashAddr itself is out of the mapped
    // memory range -- if the HUH-z guard did not run FIRST, this would panic.
    val hashAddr = 0x7fffffff
    instance.setReg(7, Self)
    instance.setReg(8, hashAddr)
    instance.setReg(9, 0x100000000L) // z = 2^32, not in bloblength

    noException should be thrownBy hostCalls.dispatch(HostCall.QUERY, instance)

    ULong(instance.reg(7)) shouldBe HostCallResult.HUH
  }

  test("StateKey: z = 0xFFFFFFFF aliases a preimage-info key onto a storage key") {
    val k = JamBytes(Array.tabulate[Byte](32)(i => (i + 1).toByte))
    val storageKey = StateKey.computeStorageStateKey(100L, k)
    val infoKey = StateKey.computePreimageInfoStateKey(100L, 0xffffffff.toInt, k)
    infoKey shouldBe storageKey
  }

  private def writeThenQueryWithAliasedZ(storedValue: Array[Byte]): Unit =
    val context = createTestContext(balance = 10000000L)
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)
    val instance = createMockInstance()

    val k = Array.tabulate[Byte](32)(i => (i + 1).toByte)
    val keyAddr = 0x10000
    val valueAddr = 0x10100
    instance.writeBytes(keyAddr, k)
    instance.writeBytes(valueAddr, storedValue)

    // 1. WRITE k -> storedValue
    instance.setReg(7, Self)
    instance.setReg(8, keyAddr)
    instance.setReg(9, k.length)
    instance.setReg(10, valueAddr)
    instance.setReg(11, storedValue.length)
    hostCalls.dispatch(HostCall.WRITE, instance)
    ULong(instance.reg(7)) shouldBe HostCallResult.NONE

    // 2. QUERY the same bytes with the aliasing z
    instance.setReg(7, Self)
    instance.setReg(8, keyAddr)
    instance.setReg(9, 0xffffffffL)

    // z = 2^32-1 is outside N_P, so QUERY is HUH and never decodes the guest-written value.
    noException should be thrownBy hostCalls.dispatch(HostCall.QUERY, instance)
    ULong(instance.reg(7)) shouldBe HostCallResult.HUH

  test("QUERY with the aliasing z = 2^32-1 is HUH, not a decode of a value with count > 3") {
    // 0x10 -> compact integer 16, which fails the `count > 3` well-formedness check.
    writeThenQueryWithAliasedZ(Array[Byte](0x10))
  }

  test("QUERY with the aliasing z = 2^32-1 is HUH, not a decode of a value whose length contradicts its count") {
    // count = 2 demands 1 + 8 bytes; only 2 are present.
    writeThenQueryWithAliasedZ(Array[Byte](0x02, 0x00))
  }

  test("QUERY with the aliasing z = 2^32-1 is HUH, not a decode of a truncated compact prefix") {
    // Multi-byte compact prefix with no continuation bytes: drives the decoder
    // off the end of the value rather than tripping either explicit check.
    writeThenQueryWithAliasedZ(Array[Byte](0x80.toByte))
  }


  private val queriedHash = Array.fill[Byte](32)(0x42.toByte)

  private def query(hostCalls: AccumulationHostCalls, service: Long): (ULong, ULong) =
    val instance = createMockInstance()
    instance.writeBytes(0x10000, queriedHash)
    instance.setReg(7, service)
    instance.setReg(8, 0x10000)
    instance.setReg(9, 100)
    hostCalls.dispatch(HostCall.QUERY, instance)
    (ULong(instance.reg(7)), ULong(instance.reg(8)))

  private def withRequest(context: AccumulationContext, service: Long, slots: List[Long]): Unit =
    val account = context.x.accounts(service)
    context.x.accounts = context.x.accounts.updated(
      service,
      account.copy(preimageRequests =
        account.preimageRequests.updated(PreimageKey(Hash(queriedHash), 100), PreimageRequest(slots))
      )
    )

  test("QUERY reads the request of the service in r7, supervised or not, and modifies nothing") {
    val context = createSupervisorContext()
    withRequest(context, 100L, List(11L))
    withRequest(context, 200L, List(21L, 22L))
    withRequest(context, 300L, List(31L, 32L, 33L))
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)

    query(hostCalls, Self) shouldBe ((ULong(1L + (11L << 32)), ULong(0L)))
    query(hostCalls, 100L) shouldBe ((ULong(1L + (11L << 32)), ULong(0L)))
    query(hostCalls, 200L) shouldBe ((ULong(2L + (21L << 32)), ULong(22L)))
    query(hostCalls, 300L) shouldBe ((ULong(3L + (31L << 32)), ULong(32L + (33L << 32))))
    context.modifiedAccounts shouldBe empty
  }

  test("QUERY falls back to the raw state of the queried service, not of the caller") {
    val context = createSupervisorContext()
    context.writeRawData(
      StateKey.computePreimageInfoStateKey(200L, 100L, JamBytes(queriedHash)),
      StateKey.encodePreimageInfoValue(List(7L))
    )
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)

    query(hostCalls, 200L) shouldBe ((ULong(1L + (7L << 32)), ULong(0L)))
    query(hostCalls, Self) shouldBe ((HostCallResult.NONE, ULong(0L)))
  }

  test("QUERY of a missing service is WHO") {
    val context = createSupervisorContext()
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)

    query(hostCalls, 999L)._1 shouldBe HostCallResult.WHO
  }

  test("QUERY checks z, then the hash, then the service (HUH, panic, WHO)") {
    val context = createSupervisorContext()
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)

    val badZ = createMockInstance()
    badZ.setReg(7, 999L)
    badZ.setReg(8, UnmappedAddr)
    badZ.setReg(9, 0x100000000L)
    hostCalls.dispatch(HostCall.QUERY, badZ)
    ULong(badZ.reg(7)) shouldBe HostCallResult.HUH

    val badHash = createMockInstance()
    badHash.setReg(7, 999L)
    badHash.setReg(8, UnmappedAddr)
    badHash.setReg(9, 100)
    an[io.forge.jam.protocol.HostCallPanic] should be thrownBy hostCalls.dispatch(HostCall.QUERY, badHash)
  }
