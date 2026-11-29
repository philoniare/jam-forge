package io.forge.jam.protocol.state

import io.circe.Decoder
import io.forge.jam.core.ChainConfig
import io.forge.jam.core.trie.{InMemoryTrieBackend, StateTrieStore}
import io.forge.jam.core.types.block.Block.given
import io.forge.jam.protocol.TestFileLoader
import io.forge.jam.protocol.state.TrieBackedJamStateBridges.*
import io.forge.jam.protocol.traces.TraceStep
import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

/** Writing back a component that did not change must not re-encode it at commit. */
class TrieBackedJamStateDirtySpec extends AnyFunSuite with Matchers:

  private val config = ChainConfig.TINY
  private given Decoder[TraceStep] = TraceStep.decoder

  private def freshView(): (TrieBackedJamState, StateTrieStore) =
    val name = TestFileLoader.getTraceStepFilenames("storage").fold(e => fail(e.toString), _.head)
    val step = TestFileLoader.loadJsonFromTestVectors[TraceStep]("traces/storage", name).fold(e => fail(e.toString), identity)
    val store = new StateTrieStore(new InMemoryTrieBackend)
    val root = store.bootstrap(step.preState.keyvals.map(kv => (kv.key, kv.value)))
    (TrieBackedJamState.at(store, root, config), store)

  test("bridges that hand back the pre-state mark nothing dirty") {
    val (view, _) = freshView()
    SafroleBridge.apply(view, SafroleBridge.extract(view))
    DisputeBridge.apply(view, DisputeBridge.extract(view))
    AssuranceBridge.apply(view, AssuranceBridge.extract(view))
    ReportBridge.apply(view, ReportBridge.extract(view).state)
    AuthorizationBridge.apply(view, AuthorizationBridge.extract(view))
    HistoryBridge.apply(view, HistoryBridge.extract(view))
    StatisticsBridge.apply(view, StatisticsBridge.extract(view))
    val acc = AccumulationBridge.extract(view)
    AccumulationBridge.apply(view, acc.state, Set.empty, acc.initStagingSet, acc.initStagingSet, acc.initAuthQueues, acc.initAuthQueues)
    view.timeslot = view.timeslot
    view.dirtyComponents shouldBe 0
  }

  test("the staged validator keys are made once for a decoded queue, and again when the queue changes") {
    val (view, store) = freshView()
    val first = AccumulationBridge.extract(view).initStagingSet
    first shouldBe view.validators.queue.map(_.toJamBytes).toList
    val again = TrieBackedJamState.at(store, store.currentRoot, config)
    AccumulationBridge.extract(again).initStagingSet should be theSameInstanceAs first

    val changed = view.validators.queue.reverse
    changed should not be view.validators.queue
    view.validators.queue = changed
    val staged = AccumulationBridge.extract(view).initStagingSet
    staged shouldBe changed.map(_.toJamBytes).toList
    staged should not be first
    AccumulationBridge.extract(TrieBackedJamState.at(store, store.currentRoot, config)).initStagingSet shouldBe first
  }

  test("an equal but rebuilt value marks nothing dirty") {
    val (view, _) = freshView()
    view.psi = view.psi.copy()
    view.validators.current = view.validators.current.map(identity)
    view.accumulation.privileges = view.accumulation.privileges.copy()
    view.dirtyComponents shouldBe 0
  }

  test("a changed value is committed") {
    val (view, store) = freshView()
    val tau = view.timeslot + 1
    view.timeslot = tau
    view.dirtyComponents shouldBe 1
    val trie = store.at(store.currentRoot)
    view.commit(trie)
    new TrieBackedJamState(trie, config, new ServiceStorageView(trie)).timeslot shouldBe tau
  }

  test("a component set before it is read is always committed") {
    val (view, store) = freshView()
    val reread = TrieBackedJamState.at(store, store.currentRoot, config)
    reread.timeslot = view.timeslot // same value, but this view never loaded it
    reread.dirtyComponents shouldBe 1
  }

  test("auth queues: an unchanged encoded value reuses the decoded queues; a changed one is decoded afresh") {
    val (view, store) = freshView()
    val before = view.authQueues
    // A second view of the same root reads the same bytes and gets the same immutable lists.
    assert(TrieBackedJamState.at(store, store.currentRoot, config).authQueues eq before)

    val marker = io.forge.jam.core.primitives.Hash(Array.fill[Byte](32)(0x5a.toByte))
    val changed = before.updated(1, before(1).updated(3, marker))
    view.authQueues = changed
    view.dirtyComponents shouldBe 1
    val trie = store.at(store.currentRoot)
    view.commit(trie)

    val reread = new TrieBackedJamState(trie, config, new ServiceStorageView(trie)).authQueues
    reread shouldBe changed
    reread should not be before
    // The old root still decodes to the old queues, not to the ones read last.
    TrieBackedJamState.at(store, store.currentRoot, config).authQueues shouldBe before
  }

  test("validator sets and the Safrole state are decoded once per distinct value") {
    val (view, store) = freshView()
    val again = TrieBackedJamState.at(store, store.currentRoot, config)
    assert(again.validators.current eq view.validators.current)
    assert(again.validators.previous eq view.validators.previous)
    assert(again.validators.queue eq view.validators.queue)
    assert(again.validators.nextEpoch eq view.validators.nextEpoch)
    // A value short enough to sit inside its trie leaf (two empty cores here) is simply decoded again.
    again.cores.reports shouldBe view.cores.reports

    // A changed value is decoded afresh, and the old root still decodes to the old one.
    val before = view.validators.current
    val changed = before.updated(0, before(1))
    changed should not be before
    view.validators.current = changed
    val trie = store.at(store.currentRoot)
    view.commit(trie)
    new TrieBackedJamState(trie, config, new ServiceStorageView(trie)).validators.current shouldBe changed
    TrieBackedJamState.at(store, store.currentRoot, config).validators.current shouldBe before
  }
