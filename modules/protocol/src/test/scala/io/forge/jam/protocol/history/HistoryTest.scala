package io.forge.jam.protocol.history

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import org.scalatest.AppendedClues.convertToClueful
import io.forge.jam.core.JamBytes
import io.forge.jam.core.codec.JamCodecs.encode
import io.forge.jam.core.codec.Codec
import io.forge.jam.core.primitives.Hash
import io.forge.jam.protocol.TestFileLoader
import io.forge.jam.protocol.TestHelpers.hashFilled
import io.forge.jam.protocol.history.HistoryTypes.*
import io.forge.jam.protocol.history.HistoryTransition
import io.forge.jam.core.ChainConfig

/**
 * Tests for the History State Transition Function.
 */
class HistoryTest extends AnyFunSuite with Matchers:

  test("beefy root calculation") {
    // Test beefy root calculation with known values
    val singlePeakMmr = HistoricalMmr(List(Some(hashFilled(1))))
    val beefyRoot = HistoryTransition.calculateBeefyRoot(singlePeakMmr)

    // With a single peak, beefy root should equal that peak
    beefyRoot shouldBe hashFilled(1)

    // Empty MMR should return zero hash
    val emptyMmr = HistoricalMmr(List.empty)
    val emptyBeefyRoot = HistoryTransition.calculateBeefyRoot(emptyMmr)
    emptyBeefyRoot shouldBe Hash.zero
  }

  test("tiny config state transition") {
    val folderPath = "stf/history/tiny"
    val testCaseNamesResult = TestFileLoader.getTestFilenamesFromTestVectors(folderPath)
    testCaseNamesResult.isRight shouldBe true

    val testCaseNames = testCaseNamesResult.getOrElse(List.empty)
    testCaseNames should not be empty

    for testCaseName <- testCaseNames do
      val testDataResult = TestFileLoader.loadTestDataFromTestVectors[HistoricalCase](folderPath, testCaseName)
      testDataResult match
        case Left(error) =>
          fail(s"Failed to load test case $testCaseName: $error")
        case Right((testCase, expectedBinaryData)) =>
          // Test encoding
          given Codec[HistoricalCase] = HistoricalCase.given_Codec_HistoricalCase
          val encoded = testCase.encode
          encoded.toArray shouldBe expectedBinaryData withClue s"Encoding mismatch for $testCaseName"

          // Test state transition
          val postState = HistoryTransition.stfInternal(testCase.input, testCase.preState, ChainConfig.TINY)
          assertHistoryStateEquals(testCase.postState, postState, testCaseName)
  }

  test("full config state transition") {
    val folderPath = "stf/history/full"
    val testCaseNamesResult = TestFileLoader.getTestFilenamesFromTestVectors(folderPath)
    testCaseNamesResult.isRight shouldBe true

    val testCaseNames = testCaseNamesResult.getOrElse(List.empty)
    testCaseNames should not be empty

    for testCaseName <- testCaseNames do
      val testDataResult = TestFileLoader.loadTestDataFromTestVectors[HistoricalCase](folderPath, testCaseName)
      testDataResult match
        case Left(error) =>
          fail(s"Failed to load test case $testCaseName: $error")
        case Right((testCase, expectedBinaryData)) =>
          // Test encoding
          given Codec[HistoricalCase] = HistoricalCase.given_Codec_HistoricalCase
          val encoded = testCase.encode
          encoded.toArray shouldBe expectedBinaryData withClue s"Encoding mismatch for $testCaseName"

          // Test state transition
          val postState = HistoryTransition.stfInternal(testCase.input, testCase.preState, ChainConfig.FULL)
          assertHistoryStateEquals(testCase.postState, postState, testCaseName)
  }

  // Helper method to compare HistoricalState instances with detailed error messages
  private def assertHistoryStateEquals(
    expected: HistoricalState,
    actual: HistoricalState,
    testCaseName: String
  ): Unit =
    // Compare history list size
    expected.beta.history.size shouldBe actual.beta.history.size withClue
      s"$testCaseName: history list size mismatch"

    // Compare each history entry
    for (i <- expected.beta.history.indices) do
      assertHistoricalBetaEquals(
        expected.beta.history(i),
        actual.beta.history(i),
        s"$testCaseName: beta.history[$i]"
      )

    // Compare MMR
    assertMmrEquals(expected.beta.mmr, actual.beta.mmr, s"$testCaseName: beta.mmr")

  private def assertHistoricalBetaEquals(
    expected: HistoricalBeta,
    actual: HistoricalBeta,
    path: String
  ): Unit =
    expected.headerHash shouldBe actual.headerHash withClue s"$path: headerHash mismatch"
    expected.beefyRoot shouldBe actual.beefyRoot withClue s"$path: beefyRoot mismatch"
    expected.stateRoot shouldBe actual.stateRoot withClue s"$path: stateRoot mismatch"
    expected.reported.size shouldBe actual.reported.size withClue s"$path: reported size mismatch"

    for (i <- expected.reported.indices) do
      expected.reported(i).hash shouldBe actual.reported(i).hash withClue
        s"$path: reported[$i].hash mismatch"
      expected.reported(i).exportsRoot shouldBe actual.reported(i).exportsRoot withClue
        s"$path: reported[$i].exportsRoot mismatch"

  private def assertMmrEquals(
    expected: HistoricalMmr,
    actual: HistoricalMmr,
    path: String
  ): Unit =
    expected.peaks.size shouldBe actual.peaks.size withClue s"$path: peaks size mismatch"

    for (i <- expected.peaks.indices) do
      expected.peaks(i) shouldBe actual.peaks(i) withClue s"$path: peaks[$i] mismatch"
