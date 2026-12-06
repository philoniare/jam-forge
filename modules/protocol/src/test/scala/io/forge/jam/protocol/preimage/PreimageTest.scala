package io.forge.jam.protocol.preimage

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import org.scalatest.AppendedClues.convertToClueful
import io.forge.jam.core.{ChainConfig, JamBytes, Hashing}
import io.forge.jam.core.primitives.{Hash, ServiceId}
import io.forge.jam.core.types.extrinsic.Preimage
import io.forge.jam.protocol.TestFileLoader
import io.forge.jam.protocol.preimage.PreimageTypes.*
import io.forge.jam.protocol.preimage.PreimageTransition
import spire.math.UInt

/**
 * Tests for the Preimages State Transition Function.
 */
class PreimageTest extends AnyFunSuite with Matchers:

  // Tiny config: 6 validators, 2 cores
  val TinyConfig = ChainConfig.TINY

  // Full config: 1023 validators, 341 cores
  val FullConfig = ChainConfig.FULL

  test("tiny config state transition") {
    val folderPath = "stf/preimages/tiny"
    val testCaseNamesResult = TestFileLoader.getTestFilenamesFromTestVectors(folderPath)
    testCaseNamesResult.isRight shouldBe true

    val testCaseNames = testCaseNamesResult.getOrElse(List.empty)
    testCaseNames should not be empty

    for testCaseName <- testCaseNames do
      val testDataResult = TestFileLoader.loadJsonFromTestVectors[PreimageCase](folderPath, testCaseName)
      testDataResult match
        case Left(error) =>
          fail(s"Failed to load test case $testCaseName: $error")
        case Right(testCase) =>
          // Test state transition
          val (postState, output) = PreimageTransition.stfInternal(
            testCase.input,
            testCase.preState
          )
          assertPreimageOutputEquals(testCase.output, output, testCaseName)
          assertPreimageStateEquals(testCase.postState, postState, testCaseName)
  }

  test("full config state transition") {
    val folderPath = "stf/preimages/full"
    val testCaseNamesResult = TestFileLoader.getTestFilenamesFromTestVectors(folderPath)
    testCaseNamesResult.isRight shouldBe true

    val testCaseNames = testCaseNamesResult.getOrElse(List.empty)
    testCaseNames should not be empty

    for testCaseName <- testCaseNames do
      val testDataResult = TestFileLoader.loadJsonFromTestVectors[PreimageCase](folderPath, testCaseName)
      testDataResult match
        case Left(error) =>
          fail(s"Failed to load test case $testCaseName: $error")
        case Right(testCase) =>
          // Test state transition
          val (postState, output) = PreimageTransition.stfInternal(
            testCase.input,
            testCase.preState
          )
          assertPreimageOutputEquals(testCase.output, output, testCaseName)
          assertPreimageStateEquals(testCase.postState, postState, testCaseName)
  }

  private val stateCodec = summon[io.forge.jam.core.codec.Codec[PreimageState]]

  private def loadVector(cfgName: String, name: String): PreimageCase =
    TestFileLoader.loadJsonFromTestVectors[PreimageCase](s"stf/preimages/$cfgName", name)
      .fold(error => fail(s"Failed to load $name: $error"), identity)

  private def withSolicited(c: PreimageCase, p: Preimage): PreimageCase =
    val request = PreimageHistory(PreimageHistoryKey(p.hash, p.blob.length.toLong), Nil)
    c.copy(preState = c.preState.copy(accounts = c.preState.accounts.map { acc =>
      if acc.id == p.requester.toLong then acc.copy(data = acc.data.copy(lookupMeta = acc.data.lookupMeta :+ request))
      else acc
    }))

  private def run(c: PreimageCase): (PreimageState, PreimageOutput) =
    PreimageTransition.stfInternal(c.input, c.preState)

  for cfgName <- List("tiny", "full") do
    test(s"$cfgName: more than 256 preimages in the extrinsic is TooManyPreimages, state unchanged") {
      val vector = loadVector(cfgName, "preimages_max_count-1")
      vector.input.preimages.size shouldBe 256
      val extra = Preimage(vector.input.preimages.last.requester, JamBytes(Array.fill(64)(0xff.toByte)))
      val solicited = withSolicited(vector, extra)
      val over = solicited.copy(input = vector.input.copy(preimages = vector.input.preimages :+ extra))

      val (postState, output) = run(over)
      output.left.toOption shouldBe Some(PreimageErrorCode.TooManyPreimages)
      stateCodec.encode(postState) shouldBe stateCodec.encode(over.preState)
      run(solicited)._2.left.toOption shouldBe None
    }

    test(s"$cfgName: more than 2^25 octets of preimage data is PreimagesTooBig, state unchanged") {
      val vector = loadVector(cfgName, "preimage_needed-1")
      val requester = ServiceId(vector.preState.accounts.head.id.toInt)
      val big = Preimage(requester, JamBytes(new Array[Byte]((1 << 25) + 1)))
      val over = withSolicited(vector, big).copy(input = vector.input.copy(preimages = List(big)))

      val (postState, output) = run(over)
      output.left.toOption shouldBe Some(PreimageErrorCode.PreimagesTooBig)
      stateCodec.encode(postState) shouldBe stateCodec.encode(over.preState)
      val atLimit = Preimage(requester, JamBytes(new Array[Byte](1 << 25)))
      val ok = withSolicited(vector, atLimit).copy(input = vector.input.copy(preimages = List(atLimit)))
      run(ok)._2.left.toOption shouldBe None
    }

  test("authoring: the preimage selection keeps within both extrinsic limits and its order") {
    val many = (0 until 300).toList.map(i => Preimage(ServiceId(1), JamBytes(Array[Byte]((i >> 8).toByte, i.toByte))))
    PreimageTransition.withinExtrinsicLimits(many) shouldBe many.take(256)
    val big = Preimage(ServiceId(1), JamBytes(new Array[Byte]((1 << 25) - 10)))
    val second = Preimage(ServiceId(2), JamBytes(new Array[Byte](20)))
    val small = Preimage(ServiceId(3), JamBytes(new Array[Byte](10)))
    PreimageTransition.withinExtrinsicLimits(List(big, second, small)) shouldBe List(big, small)
    PreimageTransition.extrinsicLimitError(List(big, small)) shouldBe None
  }

  // Helper method to compare PreimageOutput instances
  private def assertPreimageOutputEquals(
    expected: PreimageOutput,
    actual: PreimageOutput,
    testCaseName: String
  ): Unit =
    (expected, actual) match
      case (Left(expectedErr), Left(actualErr)) =>
        expectedErr shouldBe actualErr withClue s"Error code mismatch in test case: $testCaseName"
      case (Left(expectedErr), Right(_)) =>
        fail(s"Expected error $expectedErr but got success in test case: $testCaseName")
      case (Right(_), Left(actualErr)) =>
        fail(s"Expected success but got error $actualErr in test case: $testCaseName")
      case (Right(_), Right(_)) =>
        // Both are success - nothing to compare for Unit output
        ()

  // Helper method to compare PreimageState instances
  private def assertPreimageStateEquals(
    expected: PreimageState,
    actual: PreimageState,
    testCaseName: String
  ): Unit =
    expected.accounts.size shouldBe actual.accounts.size withClue
      s"Accounts size mismatch in test case: $testCaseName"

    expected.accounts.zip(actual.accounts).zipWithIndex.foreach { case ((exp, act), idx) =>
      exp.id shouldBe act.id withClue
        s"Account ID mismatch at index $idx in test case: $testCaseName"

      // Compare preimages
      exp.data.preimages.size shouldBe act.data.preimages.size withClue
        s"Preimages size mismatch for account ${exp.id} in test case: $testCaseName"

      exp.data.preimages.zip(act.data.preimages).zipWithIndex.foreach { case ((expP, actP), pIdx) =>
        expP.hash.bytes shouldBe actP.hash.bytes withClue
          s"Preimage hash mismatch at index $pIdx for account ${exp.id} in test case: $testCaseName"
        expP.blob.toArray shouldBe actP.blob.toArray withClue
          s"Preimage blob mismatch at index $pIdx for account ${exp.id} in test case: $testCaseName"
      }

      // Compare lookup metadata
      exp.data.lookupMeta.size shouldBe act.data.lookupMeta.size withClue
        s"LookupMeta size mismatch for account ${exp.id} in test case: $testCaseName"

      exp.data.lookupMeta.zip(act.data.lookupMeta).zipWithIndex.foreach { case ((expM, actM), mIdx) =>
        expM.key.hash.bytes shouldBe actM.key.hash.bytes withClue
          s"LookupMeta hash mismatch at index $mIdx for account ${exp.id} in test case: $testCaseName"
        expM.key.length shouldBe actM.key.length withClue
          s"LookupMeta length mismatch at index $mIdx for account ${exp.id} in test case: $testCaseName"
        expM.value shouldBe actM.value withClue
          s"LookupMeta value mismatch at index $mIdx for account ${exp.id} in test case: $testCaseName"
      }
    }

    expected.statistics.size shouldBe actual.statistics.size withClue
      s"Statistics size mismatch in test case: $testCaseName"

    expected.statistics.zip(actual.statistics).zipWithIndex.foreach { case ((expS, actS), sIdx) =>
      expS.id shouldBe actS.id withClue
        s"Statistics id mismatch at index $sIdx in test case: $testCaseName"
      expS.record shouldBe actS.record withClue
        s"Statistics record mismatch for service ${expS.id} at index $sIdx in test case: $testCaseName"
    }
