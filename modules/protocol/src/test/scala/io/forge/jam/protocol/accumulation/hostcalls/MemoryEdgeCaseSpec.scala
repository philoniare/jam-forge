package io.forge.jam.protocol.accumulation.hostcalls

import io.forge.jam.core.JamBytes
import io.forge.jam.core.primitives.Hash
import io.forge.jam.protocol.HostCallPanic
import io.forge.jam.protocol.accumulation._
import io.forge.jam.protocol.pvmhost.*
import io.forge.jam.protocol.state.*

import scala.collection.mutable

/**
 * Tests for memory edge cases (OOB and PANIC).
 *
 * These tests verify behavior when:
 * - OOB: Memory write operations fail (output address out of bounds)
 * - PANIC: Memory read operations fail (input address out of bounds)
 */
class MemoryEdgeCaseSpec extends HostCallTestBase:

  // Use a small memory size to make it easy to exceed bounds
  private def createSmallMemoryInstance(gas: Long = 1000000L): MockPvmInstance =
    new MockPvmInstance(memorySize = 0x1000, initialGas = gas) // Only 4KB

  // ===========================================================================
  // ===========================================================================

  test("FETCH: PANICs when output address is out of bounds") {
    val context = createTestContext()
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)
    val instance = createSmallMemoryInstance()

    // Set up FETCH for entropy (selector 1) which returns 32 bytes
    instance.setReg(10, 1) // selector = entropy
    instance.setReg(7, 0x10000) // output address WAY beyond 4KB memory
    instance.setReg(8, 0) // offset
    instance.setReg(9, 32) // length

    // Should throw PANIC (RuntimeException) for inaccessible memory
    val exception = intercept[HostCallPanic] {
      hostCalls.dispatch(HostCall.FETCH, instance)
    }
    exception.getMessage should include("PANIC")
  }

  test("FETCH: PANICs when output length exceeds memory bounds") {
    val context = createTestContext()
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)
    val instance = createSmallMemoryInstance()

    // Set up FETCH for entropy (selector 1) which returns 32 bytes
    // Put output address at 0xFF0 so 32 bytes won't fit in 4KB (0x1000) memory
    instance.setReg(10, 1) // selector = entropy (returns 32 bytes)
    instance.setReg(7, 0xFF0) // output address near end of memory
    instance.setReg(8, 0) // offset
    instance.setReg(9, 32) // request 32 bytes which extends past 0x1000

    // Should throw PANIC for memory not writable
    val exception = intercept[HostCallPanic] {
      hostCalls.dispatch(HostCall.FETCH, instance)
    }
    exception.getMessage should include("PANIC")
  }

  // ===========================================================================
  // ===========================================================================

  test("LOOKUP: throws PANIC when hash address is out of bounds") {
    val context = createTestContext()
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)
    val instance = createSmallMemoryInstance()

    // Set hash address out of bounds - can't read hash
    instance.setReg(7, -1L) // current service
    instance.setReg(8, 0x10000) // hash address WAY beyond memory
    instance.setReg(9, 0x100) // output address (valid)
    instance.setReg(10, 0) // offset
    instance.setReg(11, 100) // length

    val exception = intercept[HostCallPanic] {
      hostCalls.dispatch(HostCall.LOOKUP, instance)
    }
    exception.getMessage should include("PANIC")
  }

  test("LOOKUP: throws PANIC when output address is out of bounds") {
    val context = createTestContext()

    // Add a preimage so lookup succeeds but write fails
    val hash = Array.fill[Byte](32)(0x42.toByte)
    val preimage = Array.fill[Byte](100)(0xab.toByte)
    context.x.accounts = context.x.accounts.updated(
      100L,
      context.x.accounts(100L).copy(preimages = context.x.accounts(100L).preimages.updated(Hash(hash), JamBytes(preimage)))
    )

    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)
    val instance = createSmallMemoryInstance()

    // Write hash to valid memory location
    val hashAddr = 0x100
    instance.writeBytes(hashAddr, hash)

    instance.setReg(7, -1L) // current service
    instance.setReg(8, hashAddr) // valid hash address
    instance.setReg(9, 0x10000) // output address OUT OF BOUNDS
    instance.setReg(10, 0) // offset
    instance.setReg(11, 100) // length

    // Implementation throws PANIC when output memory is not writable
    val exception = intercept[HostCallPanic] {
      hostCalls.dispatch(HostCall.LOOKUP, instance)
    }
    exception.getMessage should include("PANIC")
  }

  // ===========================================================================
  // ===========================================================================

  test("READ: throws PANIC when key address is out of bounds") {
    val context = createTestContext()
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)
    val instance = createSmallMemoryInstance()

    instance.setReg(7, -1L) // current service
    instance.setReg(8, 0x10000) // key address OUT OF BOUNDS
    instance.setReg(9, 4) // key length
    instance.setReg(10, 0x100) // output address (valid)
    instance.setReg(11, 0) // offset
    instance.setReg(12, 100) // length

    val exception = intercept[HostCallPanic] {
      hostCalls.dispatch(HostCall.READ, instance)
    }
    exception.getMessage should include("PANIC")
  }

  // ===========================================================================
  // ===========================================================================

  test("WRITE: throws PANIC when key address is out of bounds") {
    val context = createTestContext(balance = 10000000L)
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)
    val instance = createSmallMemoryInstance()

    instance.setReg(7, -1L)
    instance.setReg(8, 0x10000) // key address OUT OF BOUNDS
    instance.setReg(9, 4) // key length
    instance.setReg(10, 0x100) // value address (valid)
    instance.setReg(11, 10) // value length

    val exception = intercept[HostCallPanic] {
      hostCalls.dispatch(HostCall.WRITE, instance)
    }
    exception.getMessage should include("PANIC")
  }

  test("WRITE: throws PANIC when value address is out of bounds") {
    val context = createTestContext(balance = 10000000L)
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)
    val instance = createSmallMemoryInstance()

    // Write key to valid memory
    val key = Array[Byte](1, 2, 3, 4)
    val keyAddr = 0x100
    instance.writeBytes(keyAddr, key)

    instance.setReg(7, -1L)
    instance.setReg(8, keyAddr) // valid key address
    instance.setReg(9, 4) // key length
    instance.setReg(10, 0x10000) // value address OUT OF BOUNDS
    instance.setReg(11, 10) // value length

    val exception = intercept[HostCallPanic] {
      hostCalls.dispatch(HostCall.WRITE, instance)
    }
    exception.getMessage should include("PANIC")
  }

  // ===========================================================================
  // ===========================================================================

  test("INFO: throws PANIC when output address is out of bounds") {
    val context = createTestContext()
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)
    val instance = createSmallMemoryInstance()

    instance.setReg(7, -1L) // current service
    instance.setReg(8, 0x10000) // output address OUT OF BOUNDS
    instance.setReg(9, 0) // offset
    instance.setReg(10, 112) // length

    val exception = intercept[HostCallPanic] {
      hostCalls.dispatch(HostCall.INFO, instance)
    }
    exception.getMessage should include("PANIC")
  }

  // ===========================================================================
  // ===========================================================================

  test("QUERY: throws PANIC when hash address is out of bounds") {
    val context = createTestContext()
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)
    val instance = createSmallMemoryInstance()

    instance.setReg(7, -1L)
    instance.setReg(8, 0x10000) // hash address OUT OF BOUNDS
    instance.setReg(9, 100) // length

    val exception = intercept[HostCallPanic] {
      hostCalls.dispatch(HostCall.QUERY, instance)
    }
    exception.getMessage should include("PANIC")
  }

  // ===========================================================================
  // ===========================================================================

  test("SOLICIT: throws PANIC when hash address is out of bounds") {
    val context = createTestContext(balance = 10000000L)
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)
    val instance = createSmallMemoryInstance()

    instance.setReg(7, -1L)
    instance.setReg(8, 0x10000) // hash address OUT OF BOUNDS
    instance.setReg(9, 100) // length

    val exception = intercept[HostCallPanic] {
      hostCalls.dispatch(HostCall.SOLICIT, instance)
    }
    exception.getMessage should include("PANIC")
  }

  // ===========================================================================
  // ===========================================================================

  test("FORGET: throws PANIC when hash address is out of bounds") {
    val context = createTestContext()
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)
    val instance = createSmallMemoryInstance()

    instance.setReg(7, -1L)
    instance.setReg(8, 0x10000) // hash address OUT OF BOUNDS
    instance.setReg(9, 100) // length

    val exception = intercept[HostCallPanic] {
      hostCalls.dispatch(HostCall.FORGET, instance)
    }
    exception.getMessage should include("PANIC")
  }

  // ===========================================================================
  // ===========================================================================

  test("YIELD: throws PANIC when hash address is out of bounds") {
    val context = createTestContext()
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)
    val instance = createSmallMemoryInstance()

    instance.setReg(7, 0x10000) // hash address OUT OF BOUNDS

    val exception = intercept[HostCallPanic] {
      hostCalls.dispatch(HostCall.YIELD, instance)
    }
    exception.getMessage should include("PANIC")
  }

  // ===========================================================================
  // ===========================================================================

  test("PROVIDE: throws PANIC when blob address is out of bounds") {
    val targetId = 200L
    val context = createTestContext()
    context.x.accounts = context.x.accounts.updated(targetId, createTestAccount(1000L))

    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)
    val instance = createSmallMemoryInstance()

    instance.setReg(7, targetId)
    instance.setReg(8, 0x10000) // blob address OUT OF BOUNDS
    instance.setReg(9, 50) // blob length

    val exception = intercept[HostCallPanic] {
      hostCalls.dispatch(HostCall.PROVIDE, instance)
    }
    exception.getMessage should include("PANIC")
  }

  // ===========================================================================
  // ===========================================================================

  test("BLESS: throws PANIC when assigners address is out of bounds") {
    val context = createTestContext()
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)
    val instance = createSmallMemoryInstance()

    instance.setReg(7, 1L) // manager
    instance.setReg(8, 0x10000) // assigners address OUT OF BOUNDS
    instance.setReg(9, 2L) // delegator
    instance.setReg(10, 3L) // registrar
    instance.setReg(11, 0) // alwaysAccPtr
    instance.setReg(12, 0) // alwaysAccCount

    val exception = intercept[HostCallPanic] {
      hostCalls.dispatch(HostCall.BLESS, instance)
    }
    exception.getMessage should include("PANIC")
  }

  // ===========================================================================
  // ===========================================================================

  test("ASSIGN: throws PANIC when auth queue address is out of bounds") {
    val context = createTestContext()
    context.x.assigners += context.serviceIndex // Make caller the assigner

    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)
    val instance = createSmallMemoryInstance()

    instance.setReg(7, 0) // core index
    instance.setReg(8, 0x10000) // auth queue address OUT OF BOUNDS
    instance.setReg(9, 42L) // new assigner

    val exception = intercept[HostCallPanic] {
      hostCalls.dispatch(HostCall.ASSIGN, instance)
    }
    exception.getMessage should include("PANIC")
  }

  // ===========================================================================
  // ===========================================================================

  test("DESIGNATE: throws PANIC when validator keys address is out of bounds") {
    val context = createTestContext()
    context.x.delegator = context.serviceIndex // Make caller the delegator

    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)
    val instance = createSmallMemoryInstance()

    instance.setReg(7, 0x10000) // validator keys address OUT OF BOUNDS
    instance.setReg(8, testConfig.validatorCount)

    val exception = intercept[HostCallPanic] {
      hostCalls.dispatch(HostCall.DESIGNATE, instance)
    }
    exception.getMessage should include("PANIC")
  }

  // ===========================================================================
  // ===========================================================================

  test("NEW: throws PANIC when the service description address is out of bounds") {
    val context = createTestContext(balance = 10000000L)
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)
    val instance = createSmallMemoryInstance()

    instance.setReg(7, -1L)
    instance.setReg(8, 0L) // requestedServiceId
    instance.setReg(9, 0L)
    instance.setReg(10, 0x10000)

    val exception = intercept[HostCallPanic] {
      hostCalls.dispatch(HostCall.NEW, instance)
    }
    exception.getMessage should include("PANIC")
  }

  // ===========================================================================
  // ===========================================================================

  test("UPGRADE: throws PANIC when code hash address is out of bounds") {
    val context = createTestContext()
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)
    val instance = createSmallMemoryInstance()

    instance.setReg(7, -1L)
    instance.setReg(8, 0x10000) // code hash address OUT OF BOUNDS
    instance.setReg(9, 200L) // minAccumulateGas
    instance.setReg(10, 100L) // minMemoGas

    val exception = intercept[HostCallPanic] {
      hostCalls.dispatch(HostCall.UPGRADE, instance)
    }
    exception.getMessage should include("PANIC")
  }

  // ===========================================================================
  // ===========================================================================

  test("TRANSFER: throws PANIC when memo address is out of bounds") {
    val sourceId = 100L
    val destId = 200L

    val sourceAccount = createTestAccount(10000L)
    val destAccount = ServiceAccount(
      info = createTestServiceInfo(1000L).copy(minMemoGas = 50L),
      storage = Map.empty,
      preimages = Map.empty,
      preimageRequests = Map.empty,
      lastAccumulated = 0L
    )

    val state = PartialState(
      accounts = Map(sourceId -> sourceAccount, destId -> destAccount),
      stagingSet = mutable.ListBuffer.empty,
      authQueue = Vector.empty,
      manager = 0L,
      assigners = mutable.ListBuffer.empty,
      delegator = 0L,
      registrar = 0L,
      alwaysAccers = mutable.Map.empty
    )
    val context = AccumulationContext(state, sourceId, 1000L, JamBytes.zeros(32))
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)
    val instance = createSmallMemoryInstance()

    instance.setReg(7, -1L)
    instance.setReg(8, destId)
    instance.setReg(9, 0L)
    instance.setReg(10, 500L) // amount
    instance.setReg(11, 100L) // gasLimit
    instance.setReg(12, 0x10000) // memo address OUT OF BOUNDS

    val exception = intercept[HostCallPanic] {
      hostCalls.dispatch(HostCall.TRANSFER, instance)
    }
    exception.getMessage should include("PANIC")
  }

  // ===========================================================================
  // ===========================================================================

  test("EJECT: takes no hash address, so an out-of-bounds r8 does not panic") {
    val context = createTestContext()
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)
    val instance = createSmallMemoryInstance()

    instance.setReg(7, 200L)
    instance.setReg(8, 0x10000)

    noException should be thrownBy hostCalls.dispatch(HostCall.EJECT, instance)
    spire.math.ULong(instance.reg(7)) shouldBe HostCallResult.WHO
  }


  test("TRANSFER with a zero memo address is immediate and reads no memo") {
    val context = createTestContextWith(
      100L,
      Map(100L -> createTestAccount(10000L), 200L -> createJuniorAccount(supervisor = 100L, balance = 1000L))
    )
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)
    val instance = new MockPvmInstance(memorySize = 0, initialGas = 1000000L)

    instance.setReg(7, -1L)
    instance.setReg(8, 200L)
    instance.setReg(9, 0L)
    instance.setReg(10, 500L)
    instance.setReg(11, 0L)
    instance.setReg(12, 0L)

    noException should be thrownBy hostCalls.dispatch(HostCall.TRANSFER, instance)
    spire.math.ULong(instance.reg(7)) shouldBe HostCallResult.OK
    context.x.accounts(200L).info.balance shouldBe 1500L
  }
