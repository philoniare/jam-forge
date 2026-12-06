package io.forge.jam.protocol.accumulation.hostcalls

import io.forge.jam.core.JamBytes
import io.forge.jam.protocol.accumulation._
import io.forge.jam.protocol.pvmhost.*
import io.forge.jam.protocol.state.*
import spire.math.ULong

/**
 * Tests for READ (3) host call.
 * Reads from service storage.
 */
class ReadHostCallSpec extends HostCallTestBase:

  test("READ: returns NONE for non-existent key") {
    val context = createTestContext()
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)
    val instance = createMockInstance()

    val key = Array[Byte](1, 2, 3, 4)
    val keyAddr = 0x10000
    instance.writeBytes(keyAddr, key)

    instance.setReg(7, -1L) // current service
    instance.setReg(8, keyAddr)
    instance.setReg(9, key.length)
    instance.setReg(10, 0x20000)
    instance.setReg(11, 0)
    instance.setReg(12, 100)

    hostCalls.dispatch(HostCall.READ, instance)

    ULong(instance.reg(7)) shouldBe HostCallResult.NONE
  }

  test("READ: returns NONE for non-existent service") {
    val context = createTestContext()
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)
    val instance = createMockInstance()

    val key = Array[Byte](1, 2, 3, 4)
    val keyAddr = 0x10000
    instance.writeBytes(keyAddr, key)

    // Non-existent service returns NONE (key not found)
    instance.setReg(7, 999L) // non-existent service
    instance.setReg(8, keyAddr)
    instance.setReg(9, key.length)
    instance.setReg(10, 0x20000)
    instance.setReg(11, 0)
    instance.setReg(12, 100)

    hostCalls.dispatch(HostCall.READ, instance)

    ULong(instance.reg(7)) shouldBe HostCallResult.NONE
  }

  test("READ: partial read with offset/length returns correct slice") {
    val context = createTestContext()
    // Store a value first
    val key = JamBytes(Array[Byte](1, 2, 3, 4))
    val value = JamBytes(Array.tabulate[Byte](100)(i => i.toByte))
    context.x.accounts = context.x.accounts.updated(
      100L,
      context.x.accounts(100L).copy(storage = context.x.accounts(100L).storage.updated(key, value))
    )

    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)
    val instance = createMockInstance()

    val keyAddr = 0x10000
    val outputAddr = 0x20000
    instance.writeBytes(keyAddr, key.toArray)

    instance.setReg(7, -1L)
    instance.setReg(8, keyAddr)
    instance.setReg(9, key.length)
    instance.setReg(10, outputAddr)
    instance.setReg(11, 10) // offset
    instance.setReg(12, 20) // length

    hostCalls.dispatch(HostCall.READ, instance)

    // Should return full value length
    instance.reg(7) shouldBe 100L

    // Read what was written to memory
    val written = instance.readBytes(outputAddr, 20)
    written shouldBe defined
    written.get shouldBe value.toArray.slice(10, 30)
  }

  test("READ: length >= 2^31 is clamped to the value, not truncated to empty (ACC-002)") {
    val context = createTestContext()
    val key = JamBytes(Array[Byte](1, 2, 3, 4))
    val value = JamBytes(Array.tabulate[Byte](100)(i => i.toByte))
    context.x.accounts = context.x.accounts.updated(
      100L,
      context.x.accounts(100L).copy(storage = context.x.accounts(100L).storage.updated(key, value))
    )
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)
    val instance = createMockInstance()
    val keyAddr = 0x10000
    val outputAddr = 0x20000
    instance.writeBytes(keyAddr, key.toArray)

    instance.setReg(7, -1L)
    instance.setReg(8, keyAddr)
    instance.setReg(9, key.length)
    instance.setReg(10, outputAddr)
    instance.setReg(11, 0)
    instance.setReg(12, 0x80000000L) // 2^31: pre-fix .toInt -> negative -> empty write

    hostCalls.dispatch(HostCall.READ, instance)

    instance.reg(7) shouldBe 100L
    instance.readBytes(outputAddr, 100).get shouldBe value.toArray
  }

  test("READ: offset >= 2^31 clamps to end -> empty write, full length returned (ACC-002)") {
    val context = createTestContext()
    val key = JamBytes(Array[Byte](1, 2, 3, 4))
    val value = JamBytes(Array.tabulate[Byte](100)(i => i.toByte))
    context.x.accounts = context.x.accounts.updated(
      100L,
      context.x.accounts(100L).copy(storage = context.x.accounts(100L).storage.updated(key, value))
    )
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)
    val instance = createMockInstance()
    val keyAddr = 0x10000
    val outputAddr = 0x20000
    instance.writeBytes(keyAddr, key.toArray)
    instance.writeBytes(outputAddr, Array[Byte](0x7f)) // sentinel

    instance.setReg(7, -1L)
    instance.setReg(8, keyAddr)
    instance.setReg(9, key.length)
    instance.setReg(10, outputAddr)
    instance.setReg(11, 0x80000000L) // 2^31 offset -> clamps to dataSize (100)
    instance.setReg(12, 100)

    hostCalls.dispatch(HostCall.READ, instance)

    instance.reg(7) shouldBe 100L
    // Empty slice: the sentinel is untouched.
    instance.readBytes(outputAddr, 1).get shouldBe Array[Byte](0x7f)
  }

  test("READ with key length 2^32 or 2^32 + 4 panics instead of truncating") {
    val context = createTestContext()
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)
    val instance = createMockInstance()
    instance.writeBytes(0x10000, Array[Byte](1, 2, 3, 4))
    for keyLen <- Seq(1L << 32, (1L << 32) + 4L) do
      instance.setReg(7, -1L)
      instance.setReg(8, 0x10000)
      instance.setReg(9, keyLen)
      instance.setReg(10, 0x10100)
      instance.setReg(11, 0)
      instance.setReg(12, 0)
      an[io.forge.jam.protocol.HostCallPanic] should be thrownBy hostCalls.dispatch(HostCall.READ, instance)
  }

  test("READ: a service id of 2^32 + s names no account, even when s has the key in raw state (NONE)") {
    val context = createTestContext()
    val key = JamBytes(Array[Byte](1, 2, 3, 4))
    context.x.rawServiceDataByStateKey =
      Map(StateKey.computeStorageStateKey(100L, key) -> JamBytes(Array[Byte](9, 9, 9)))
    val hostCalls = new AccumulationHostCalls(context, List.empty, testConfig)
    val instance = createMockInstance()
    instance.writeBytes(0x10000, key.toArray)
    def read(id: Long): ULong =
      instance.setReg(7, id)
      instance.setReg(8, 0x10000)
      instance.setReg(9, key.length)
      instance.setReg(10, 0x20000)
      instance.setReg(11, 0)
      instance.setReg(12, 3)
      hostCalls.dispatch(HostCall.READ, instance)
      ULong(instance.reg(7))
    read(100L) shouldBe ULong(3)
    read((1L << 32) + 100L) shouldBe HostCallResult.NONE
  }
