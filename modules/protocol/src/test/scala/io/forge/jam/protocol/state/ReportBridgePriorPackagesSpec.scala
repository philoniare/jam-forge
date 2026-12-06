package io.forge.jam.protocol.state

import io.circe.Decoder
import io.forge.jam.core.ChainConfig
import io.forge.jam.core.trie.{InMemoryTrieBackend, StateTrieStore}
import io.forge.jam.protocol.TestFileLoader
import io.forge.jam.protocol.generators.StfGenerators
import io.forge.jam.protocol.report.ReportTransition
import io.forge.jam.protocol.state.TrieBackedJamStateBridges.ReportBridge
import io.forge.jam.protocol.traces.TraceStep
import org.scalacheck.rng.Seed
import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

class ReportBridgePriorPackagesSpec extends AnyFunSuite with Matchers:

  private val config = ChainConfig.TINY
  private given Decoder[TraceStep] = TraceStep.decoder

  test("a report cleared from its core before Reports runs is still a pipelined package") {
    val name = TestFileLoader.getTraceStepFilenames("storage").fold(e => fail(e.toString), _.head)
    val step = TestFileLoader.loadJsonFromTestVectors[TraceStep]("traces/storage", name).fold(e => fail(e.toString), identity)
    val assignment = StfGenerators.genAvailabilityAssignment(config).pureApply(
      org.scalacheck.Gen.Parameters.default, Seed(7L))
    val packageHash = assignment.report.packageSpec.hash

    val store0 = new StateTrieStore(new InMemoryTrieBackend)
    val view0 = TrieBackedJamState.at(store0, store0.bootstrap(step.preState.keyvals.map(kv => (kv.key, kv.value))), config)
    view0.cores.reports = Some(assignment) :: List.fill(config.coresCount - 1)(None)
    val written = view0.commitUpdates().collect { case (k, Some(v)) => k -> v }.toMap
    val keyvals = step.preState.keyvals.map(kv => kv.key -> kv.value).toMap ++ written
    val store = new StateTrieStore(new InMemoryTrieBackend)
    val view = TrieBackedJamState.at(store, store.bootstrap(keyvals.toList), config)
    view.cores.reports.flatten.map(_.report.packageSpec.hash) shouldBe List(packageHash)

    view.cores.reports = List.fill(config.coresCount)(None)

    ReportTransition.pipelinedPackages(ReportBridge.extract(view).state) should contain(packageHash)
  }
