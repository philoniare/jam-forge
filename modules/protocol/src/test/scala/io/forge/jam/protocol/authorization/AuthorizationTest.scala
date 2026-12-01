package io.forge.jam.protocol.authorization

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import org.scalatest.AppendedClues.convertToClueful
import io.forge.jam.core.ChainConfig
import io.forge.jam.core.codec.JamCodecs.encode
import io.forge.jam.core.primitives.{Hash, CoreIndex}
import io.forge.jam.protocol.TestFileLoader
import io.forge.jam.protocol.TestHelpers.hashFilled
import io.forge.jam.protocol.authorization.AuthorizationTypes.*
import io.forge.jam.protocol.authorization.AuthorizationTransition

/**
 * Tests for the Authorization State Transition Function.
 */
class AuthorizationTest extends AnyFunSuite with Matchers:

  test("pools follow the plain formula on random states, uniform pools and repeated queues included") {
    val rng = new scala.util.Random(5)
    def hash() = hashFilled(1 + rng.nextInt(3)) // few values, so pools are often of a single authorizer
    for round <- 1 to 300 do
      val cores = 1 + rng.nextInt(4)
      val pools = List.fill(cores)(List.fill(rng.nextInt(9))(if rng.nextBoolean() then hashFilled(1) else hash()))
      val queues = List.fill(cores)(if rng.nextBoolean() then List.fill(80)(hashFilled(1)) else List.fill(80)(hash()))
      var state = AuthState(pools, queues)
      for step <- 0 until 12 do
        val slot = rng.nextInt(1000).toLong
        val auths = (0 until cores).toList.flatMap(c =>
          if rng.nextInt(3) == 0 then List.fill(1 + rng.nextInt(2))(Auth(CoreIndex(c), hash())) else Nil
        )
        val expected = state.authPools.zipWithIndex.map { (pool, c) =>
          val left = auths.filter(_.core.toInt == c).foldLeft(pool) { (p, a) =>
            val i = p.indexOf(a.authHash)
            if i >= 0 then p.patch(i, Nil, 1) else p
          }
          (left :+ state.authQueues(c)((slot % 80).toInt)).takeRight(8)
        }
        val post = AuthorizationTransition.stfInternal(AuthInput(slot, auths), state)
        post.authPools shouldBe expected withClue s"round $round step $step"
        post.authQueues shouldBe state.authQueues
        state = post
  }

  test("a queue of the wrong length is refused") {
    val state = AuthState(List(Nil), List(List.fill(79)(hashFilled(1))))
    an[IllegalArgumentException] should be thrownBy AuthorizationTransition.stfInternal(AuthInput(1L, Nil), state)
  }

  test("tiny config (2 cores) state transition") {
    val folderPath = "stf/authorizations/tiny"
    val testCaseNamesResult = TestFileLoader.getTestFilenamesFromTestVectors(folderPath)
    testCaseNamesResult.isRight shouldBe true

    val testCaseNames = testCaseNamesResult.getOrElse(List.empty)
    testCaseNames should not be empty

    for testCaseName <- testCaseNames do
      val testDataResult = TestFileLoader.loadTestDataFromTestVectors[AuthCase](folderPath, testCaseName)
      testDataResult match
        case Left(error) =>
          fail(s"Failed to load test case $testCaseName: $error")
        case Right((testCase, expectedBinaryData)) =>
          // Test encoding
          given authCaseCodec: io.forge.jam.core.codec.Codec[AuthCase] = AuthCase.codec(ChainConfig.TINY)
          val encoded = testCase.encode
          encoded.toArray shouldBe expectedBinaryData withClue s"Encoding mismatch for $testCaseName"

          // Test state transition
          val postState = AuthorizationTransition.stfInternal(
            testCase.input,
            testCase.preState
          )
          assertAuthStateEquals(testCase.postState, postState, testCaseName)
  }

  test("full config (341 cores) state transition") {
    val folderPath = "stf/authorizations/full"
    val testCaseNamesResult = TestFileLoader.getTestFilenamesFromTestVectors(folderPath)
    testCaseNamesResult.isRight shouldBe true

    val testCaseNames = testCaseNamesResult.getOrElse(List.empty)
    testCaseNames should not be empty

    for testCaseName <- testCaseNames do
      val testDataResult = TestFileLoader.loadTestDataFromTestVectors[AuthCase](folderPath, testCaseName)
      testDataResult match
        case Left(error) =>
          fail(s"Failed to load test case $testCaseName: $error")
        case Right((testCase, expectedBinaryData)) =>
          // Test encoding
          given authCaseCodec: io.forge.jam.core.codec.Codec[AuthCase] = AuthCase.codec(ChainConfig.FULL)
          val encoded = testCase.encode
          encoded.toArray shouldBe expectedBinaryData withClue s"Encoding mismatch for $testCaseName"

          // Test state transition
          val postState = AuthorizationTransition.stfInternal(
            testCase.input,
            testCase.preState
          )
          assertAuthStateEquals(testCase.postState, postState, testCaseName)
  }

  // Helper method to compare AuthState instances with detailed error messages
  private def assertAuthStateEquals(
    expected: AuthState,
    actual: AuthState,
    testCaseName: String
  ): Unit =
    // Compare auth pools
    assertAuthPoolsEqual(expected.authPools, actual.authPools, testCaseName)
    // Compare auth queues
    assertAuthQueuesEqual(expected.authQueues, actual.authQueues, testCaseName)

  private def assertAuthPoolsEqual(
    expected: List[List[Hash]],
    actual: List[List[Hash]],
    testCaseName: String
  ): Unit =
    expected.size shouldBe actual.size withClue
      s"Auth pools size mismatch in test case: $testCaseName"

    expected.zip(actual).zipWithIndex.foreach {
      case ((expectedPool, actualPool), index) =>
        expectedPool.size shouldBe actualPool.size withClue
          s"Auth pool $index size mismatch in test case: $testCaseName"
        expectedPool.zip(actualPool).zipWithIndex.foreach {
          case ((exp, act), hashIdx) =>
            exp shouldBe act withClue
              s"Auth pool $index hash $hashIdx mismatch in test case: $testCaseName\nExpected: ${exp.toHex}\nActual: ${act.toHex}"
        }
    }

  private def assertAuthQueuesEqual(
    expected: List[List[Hash]],
    actual: List[List[Hash]],
    testCaseName: String
  ): Unit =
    expected.size shouldBe actual.size withClue
      s"Auth queues size mismatch in test case: $testCaseName"

    expected.zip(actual).zipWithIndex.foreach {
      case ((expectedQueue, actualQueue), index) =>
        expectedQueue.size shouldBe actualQueue.size withClue
          s"Auth queue $index size mismatch in test case: $testCaseName"
        expectedQueue.zip(actualQueue).zipWithIndex.foreach {
          case ((exp, act), hashIdx) =>
            exp shouldBe act withClue
              s"Auth queue $index hash $hashIdx mismatch in test case: $testCaseName"
        }
    }
