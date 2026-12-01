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
