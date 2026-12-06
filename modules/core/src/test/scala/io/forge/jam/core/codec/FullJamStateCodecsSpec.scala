package io.forge.jam.core.codec

import io.forge.jam.core.JamBytes
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class FullJamStateCodecsSpec extends AnyFlatSpec with Matchers:

  "FullJamStateCodecs state decoders" should "round-trip a well-formed value" in {
    val outputs = List(
      (1L, JamBytes.fill(32)(0xaa.toByte)),
      (2L, JamBytes.fill(32)(0xbb.toByte))
    )
    val encoded = FullJamStateCodecs.encodeLastAccumulationOutputs(outputs).toArray
    FullJamStateCodecs.decodeLastAccumulationOutputs(encoded) shouldBe outputs
  }

  it should "reject trailing bytes after a valid value (SER-13)" in {
    val encoded = FullJamStateCodecs.encodeLastAccumulationOutputs(List.empty).toArray
    // Sanity: the clean encoding decodes fine.
    FullJamStateCodecs.decodeLastAccumulationOutputs(encoded) shouldBe List.empty
    // A garbage tail must now be rejected as corruption, not silently dropped.
    val withTrailing = encoded :+ 0xab.toByte
    a[CodecDecodingException] should be thrownBy
      FullJamStateCodecs.decodeLastAccumulationOutputs(withTrailing)
  }

  "The service account codec" should "write a leading 0 octet and refuse any other" in {
    val info = io.forge.jam.core.types.service.ServiceInfo(
      version = 7,
      codeHash = io.forge.jam.core.primitives.Hash(Array.fill(32)(0x11.toByte)),
      balance = 1000L,
      minItemGas = 10L,
      minMemoGas = 20L,
      bytesUsed = 30L,
      items = 2
    )
    val codec = FullJamStateCodecs.serviceInfoCodec
    val encoded = codec.encode(info)
    encoded.length shouldBe io.forge.jam.core.types.service.ServiceInfo.Size
    encoded(0) shouldBe 0.toByte
    codec.decode(encoded) shouldBe Right(info.copy(version = 0))
    codec.decode(encoded.updated(0, 1.toByte)).isLeft shouldBe true
  }
