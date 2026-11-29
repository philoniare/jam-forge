package io.forge.jam.protocol.accumulation

import io.forge.jam.core.{JamBytes, LittleEndian}
import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

class TransferOperandEncodingSpec extends AnyFunSuite with Matchers:

  private val memo = JamBytes(Array.tabulate[Byte](128)(i => (i + 1).toByte))

  private def transfer(destSupervisor: Boolean): DeferredTransfer =
    DeferredTransfer(
      source = 0x11223344L,
      destination = 0x55667788L,
      amount = 0x0102030405060708L,
      memo = memo,
      gasLimit = 0x1112131415161718L,
      destSupervisor = destSupervisor
    )

  private def encode(t: DeferredTransfer): Array[Byte] = AccumulationOperand.Transfer(t).encode()

  test("Transfer.encode() is variant, source, destination, destSupervisor, amount, memo, gas limit") {
    for (flag, octet) <- Seq(false -> 0, true -> 1) do
      withClue(s"destSupervisor = $flag: ") {
        val bytes = encode(transfer(flag))

        bytes.length shouldBe (1 + 4 + 4 + 1 + 8 + 128 + 8)
        bytes(0) shouldBe 1.toByte
        LittleEndian.get(bytes, 1, 4) shouldBe 0x11223344L
        LittleEndian.get(bytes, 5, 4) shouldBe 0x55667788L
        bytes(9) shouldBe octet.toByte
        LittleEndian.get(bytes, 10, 8) shouldBe 0x0102030405060708L
        bytes.slice(18, 146) shouldBe memo.toArray
        LittleEndian.get(bytes, 146, 8) shouldBe 0x1112131415161718L
      }
  }

  test("the destSupervisor octet is the only difference between the two encodings") {
    val regular = encode(transfer(destSupervisor = false))
    val supervisor = encode(transfer(destSupervisor = true))

    regular.length shouldBe supervisor.length
    regular.indices.filter(i => regular(i) != supervisor(i)) shouldBe Seq(9)
  }

  test("a transfer built without the flag encodes it as 0") {
    val plain = DeferredTransfer(source = 1L, destination = 2L, amount = 3L, memo = memo, gasLimit = 4L)

    plain.destSupervisor shouldBe false
    encode(plain)(9) shouldBe 0.toByte
    LittleEndian.get(encode(plain), 10, 8) shouldBe 3L
  }
