package io.forge.jam.protocol.accumulation.hostcalls

import io.forge.jam.core.JamBytes
import io.forge.jam.protocol.accumulation._
import io.forge.jam.protocol.pvmhost.*
import io.forge.jam.protocol.state.*
import spire.math.ULong

/**
 * Tests for WRITE (5) host call.
 * Writes to service storage.
 */
class WriteHostCallSpec extends HostCallTestBase:

  private val keyAddr = 0x10000
  private val valueAddr = 0x20000

  private def write(
      hostCalls: AccumulationHostCalls,
      instance: MockPvmInstance,
      target: Long,
      key: Array[Byte],
      value: Array[Byte]
  ): ULong =
    instance.writeBytes(keyAddr, key)
    instance.writeBytes(valueAddr, value)
    instance.setReg(7, target)
    instance.setReg(8, keyAddr)
    instance.setReg(9, key.length)
    instance.setReg(10, valueAddr)
    instance.setReg(11, value.length)
    hostCalls.dispatch(HostCall.WRITE, instance)
    ULong(instance.reg(7))

  test("WRITE: returns NONE for new key creation") {
    val context = createTestContext(balance = 10000000L)
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)
    val instance = createMockInstance()

    val key = Array[Byte](1, 2, 3, 4)
    val value = Array[Byte](10, 20, 30)

    write(hostCalls, instance, Self, key, value) shouldBe HostCallResult.NONE

    // Verify value was stored
    context.x.accounts(100L).storage.get(JamBytes(key)) shouldBe Some(JamBytes(value))
    context.modifiedAccounts shouldBe Set(100L)
  }

  test("WRITE (GP #581): FULL when the new footprint leaves 2^32 items or 2^64 octets") {
    val key = Array[Byte](1, 2, 3, 4)
    val value = Array[Byte](10, 20, 30)
    // A new key adds one item and 34 + 4 + 3 octets. The deposit is waived, so only the bounds can refuse.
    val cases = Seq(
      (-2, 100L, HostCallResult.NONE),
      (-1, 100L, HostCallResult.FULL),
      (5, -42L, HostCallResult.NONE),
      (5, -41L, HostCallResult.FULL)
    )
    for (items, bytes, expected) <- cases do
      val info = createTestServiceInfo(0L).copy(items = items, bytesUsed = bytes, depositOffset = -1L)
      val context = createTestContextWith(100L, Map(100L -> ServiceAccount.empty(info)))
      val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)
      withClue(s"items = ${items.toLong & 0xffffffffL}, octets = ${java.lang.Long.toUnsignedString(bytes)}: ") {
        write(hostCalls, createMockInstance(), Self, key, value) shouldBe expected
        context.x.accounts(100L).storage.isEmpty shouldBe (expected == HostCallResult.FULL)
      }
  }

  test("WRITE: returns FULL when balance threshold exceeded") {
    val context = createTestContext(balance = 10L) // Very low balance
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)
    val instance = createMockInstance()

    val key = Array.fill[Byte](100)(1)
    val value = Array.fill[Byte](1000)(2)

    write(hostCalls, instance, Self, key, value) shouldBe HostCallResult.FULL
    context.x.accounts(100L).storage shouldBe empty
    context.modifiedAccounts shouldBe empty
  }

  test("WRITE: updating existing key returns old value length") {
    val context = createTestContext(balance = 10000000L)
    // Store initial value
    val key = JamBytes(Array[Byte](1, 2, 3, 4))
    val oldValue = JamBytes(Array.fill[Byte](50)(0xaa.toByte))
    context.x.accounts = context.x.accounts.updated(
      100L,
      context.x.accounts(100L).copy(storage =
        context.x.accounts(100L).storage.updated(key, oldValue)
      )
    )

    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)
    val instance = createMockInstance()

    val newValue = Array.fill[Byte](30)(0xbb.toByte)

    // Should return old value length
    write(hostCalls, instance, Self, key.toArray, newValue) shouldBe ULong(50L)

    // New value should be stored
    context.x.accounts(100L).storage.get(key) shouldBe Some(JamBytes(newValue))
  }

  test("WRITE with value length 2^32 panics, not a delete of the key") {
    val context = createTestContext(balance = 10000000L)
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)
    val instance = createMockInstance()

    val key = Array[Byte](1, 2, 3, 4)
    write(hostCalls, instance, Self, key, Array[Byte](7))
    context.x.accounts(100L).storage.get(JamBytes(key)) shouldBe Some(JamBytes(Array[Byte](7)))

    instance.setReg(7, Self)
    instance.setReg(8, keyAddr)
    instance.setReg(9, key.length)
    instance.setReg(10, valueAddr)
    instance.setReg(11, 1L << 32)
    an[io.forge.jam.protocol.HostCallPanic] should be thrownBy hostCalls.dispatch(HostCall.WRITE, instance)
    context.x.accounts(100L).storage.get(JamBytes(key)) shouldBe Some(JamBytes(Array[Byte](7)))
  }

  test("WRITE with key length 2^32 or 2^32 + 4 panics instead of truncating") {
    val context = createTestContext(balance = 10000000L)
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)
    val instance = createMockInstance()
    instance.writeBytes(keyAddr, Array[Byte](1, 2, 3, 4))
    for keyLen <- Seq(1L << 32, (1L << 32) + 4L) do
      instance.setReg(7, Self)
      instance.setReg(8, keyAddr)
      instance.setReg(9, keyLen)
      instance.setReg(10, valueAddr)
      instance.setReg(11, 0)
      an[io.forge.jam.protocol.HostCallPanic] should be thrownBy hostCalls.dispatch(HostCall.WRITE, instance)
  }


  test("WRITE names the caller by its own id as well as by 2^64 - 1") {
    val context = createTestContext(balance = 10000000L)
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)
    val key = Array[Byte](1, 2, 3, 4)

    write(hostCalls, createMockInstance(), 100L, key, Array[Byte](9)) shouldBe HostCallResult.NONE
    context.x.accounts(100L).storage.get(JamBytes(key)) shouldBe Some(JamBytes(Array[Byte](9)))
  }

  test("WRITE by the supervisor changes the junior's storage and marks the junior modified") {
    val context = createSupervisorContext()
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)
    val key = Array[Byte](1, 2, 3, 4)
    val value = Array[Byte](10, 20, 30)
    val juniorBefore = context.x.accounts(200L).info
    val supervisorBefore = context.x.accounts(100L)

    write(hostCalls, createMockInstance(), 200L, key, value) shouldBe HostCallResult.NONE

    val junior = context.x.accounts(200L)
    junior.storage.get(JamBytes(key)) shouldBe Some(JamBytes(value))
    junior.info.items shouldBe (juniorBefore.items + 1)
    junior.info.bytesUsed shouldBe (juniorBefore.bytesUsed + key.length + value.length + 34)
    context.readRawData(StateKey.computeStorageStateKey(200L, JamBytes(key))) shouldBe Some(JamBytes(value))
    context.x.accounts(100L) shouldBe supervisorBefore
    context.modifiedAccounts shouldBe Set(200L)
  }

  test("WRITE to a service the caller does not supervise is HUH") {
    val key = Array[Byte](1, 2, 3, 4)

    val context = createSupervisorContext()
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)
    write(hostCalls, createMockInstance(), 300L, key, Array[Byte](1)) shouldBe HostCallResult.HUH
    context.x.accounts(300L).storage shouldBe empty
    context.modifiedAccounts shouldBe empty

    val asJunior = createSupervisorContext(caller = 200L)
    val juniorCalls = new AccumulationHostCalls(asJunior, List.empty, testConfig)
    write(juniorCalls, createMockInstance(), 100L, key, Array[Byte](1)) shouldBe HostCallResult.HUH
    asJunior.x.accounts(100L).storage shouldBe empty
    asJunior.modifiedAccounts shouldBe empty
  }

  test("WRITE to a missing service is WHO") {
    val context = createSupervisorContext()
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)

    write(hostCalls, createMockInstance(), 999L, Array[Byte](1, 2, 3, 4), Array[Byte](1)) shouldBe HostCallResult.WHO
    write(hostCalls, createMockInstance(), (1L << 32) + 200L, Array[Byte](1, 2, 3, 4), Array[Byte](1)) shouldBe
      HostCallResult.WHO
    context.modifiedAccounts shouldBe empty
  }

  test("WRITE reads the key and value before it looks at the service (panic before WHO)") {
    val context = createSupervisorContext()
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)
    val instance = createMockInstance()

    instance.setReg(7, 999L)
    instance.setReg(8, UnmappedAddr)
    instance.setReg(9, 4)
    instance.setReg(10, valueAddr)
    instance.setReg(11, 1)
    an[io.forge.jam.protocol.HostCallPanic] should be thrownBy hostCalls.dispatch(HostCall.WRITE, instance)
  }

  test("WRITE is FULL only when balance plus supervisor balance is below the new threshold") {
    val key = Array.fill[Byte](100)(1)
    val value = Array.fill[Byte](1000)(2)

    def contextWith(supervisorBalance: Long): AccumulationContext =
      val account = createTestAccount(10L)
      createTestContextWith(
        100L,
        Map(100L -> account.copy(info = account.info.copy(supervisorBalance = supervisorBalance)))
      )

    val short = contextWith(supervisorBalance = 1383L)
    write(new AccumulationHostCalls(short, List.empty, testConfig), createMockInstance(), Self, key, value) shouldBe
      HostCallResult.FULL

    val enough = contextWith(supervisorBalance = 1384L)
    write(new AccumulationHostCalls(enough, List.empty, testConfig), createMockInstance(), Self, key, value) shouldBe
      HostCallResult.NONE
    enough.x.accounts(100L).storage.get(JamBytes(key)) shouldBe Some(JamBytes(value))
  }
