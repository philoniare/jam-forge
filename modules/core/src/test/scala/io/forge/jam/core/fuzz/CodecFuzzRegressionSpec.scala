package io.forge.jam.core.fuzz

import io.forge.jam.core.codec.codecs
import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

object CodecFuzzFixtures:

  val variableSizeSlack: String = "0200ff"

class CodecFuzzRegressionSpec extends AnyFunSuite with Matchers:

  private val varList = codecs.variableSize(codecs.compactInt, codecs.compactPrefixedList(codecs.uint16L))
  private val harness = new DecodeHarness()

  test("variableSize rejects bytes left over inside its size window") {
    val input = Hex.parse(CodecFuzzFixtures.variableSizeSlack)
    varList.decodeAt(input, 0).isLeft shouldBe true
    varList.decodeExact(Hex.parse("0100")) shouldBe Right(Nil)
  }

  test("variableSize: mutated encodings fail cleanly or decode canonically") {
    val rnd = FuzzParams.random("regression/variableSize")
    val seeds = Seq(List(1, 2, 3), Nil, List.fill(40)(0xbeef)).map(varList.encode)
    val (findings, _) = harness.run("variableSize", varList, seeds.iterator.flatMap(Mutations.all(_, rnd, 100, 1024)))
    withClue(findings.mkString("\n"))(findings shouldBe empty)
  }
