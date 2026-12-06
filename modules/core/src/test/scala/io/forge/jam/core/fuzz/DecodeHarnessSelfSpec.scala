package io.forge.jam.core.fuzz

import io.forge.jam.core.codec.{Codec, codecs}
import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

class DecodeHarnessSelfSpec extends AnyFunSuite with Matchers:

  private def kinds(codec: Codec[?], inputs: Array[Byte]*)(using h: DecodeHarness): Set[String] =
    val mutants = inputs.iterator.zipWithIndex.map((b, i) => Mutant(s"case$i", b))
    h.run("self-test", codec.asInstanceOf[Codec[Any]], mutants)._1.map(_.kind).toSet

  private given DecodeHarness = new DecodeHarness(timeoutMs = 300)

  test("an exception other than CodecDecodingException is a crash") {
    val indexing = Codec.of[Int]((w, v) => w.u8(v), r => Array(0, 1, 2)(r.u8()))
    kinds(indexing, Array[Byte](1), Array[Byte](9)) shouldBe Set("crash")
  }

  test("an allocation sized by an input length is caught") {
    val trusting = Codec.of[Int](
      (w, v) => w.compact(v.toLong),
      r =>
        val n = r.compactInt()
        new Array[Byte](n).length
    )
    val w = new io.forge.jam.core.codec.ByteWriter(9)
    w.compact(64L << 20)
    kinds(trusting, w.toArray) shouldBe Set("allocation")
    kinds(trusting, Mutations.oversizedCompacts(3)) shouldBe Set("crash")
  }

  test("accepting a non-canonical encoding is caught") {
    val lenientBool = Codec.of[Boolean]((w, v) => w.u8(if v then 1 else 0), r => r.u8() != 0)
    kinds(lenientBool, Array[Byte](0), Array[Byte](1)) shouldBe empty
    kinds(lenientBool, Array[Byte](2)) shouldBe Set("non-canonical")
  }

  test("a decode that does not finish is reported as a hang") {
    val slow = Codec.of[Int]((w, v) => w.u8(v), r => { Thread.sleep(10_000); r.u8() })
    kinds(slow, Array[Byte](1)) shouldBe Set("hang")
    kinds(codecs.uint8, Array[Byte](1)) shouldBe empty
  }

  test("the minimizer shrinks to the bytes that matter") {
    val input = Array.tabulate[Byte](200)(i => if i == 137 then 0x42 else 0)
    Minimizer.minimize(input, _.contains(0x42.toByte)) shouldBe Array[Byte](0x42)
  }
