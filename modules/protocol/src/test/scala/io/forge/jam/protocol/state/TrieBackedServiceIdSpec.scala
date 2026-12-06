package io.forge.jam.protocol.state

import io.circe.Decoder
import io.forge.jam.core.{ChainConfig, JamBytes}
import io.forge.jam.core.trie.{InMemoryTrieBackend, StateTrieStore}
import io.forge.jam.protocol.TestFileLoader
import io.forge.jam.protocol.accumulation.{AccumulationContext, LazyAccounts, PartialState}
import io.forge.jam.protocol.accumulation.hostcalls.HostCallTestBase
import io.forge.jam.protocol.state.TrieBackedJamStateBridges.AccumulationBridge
import io.forge.jam.protocol.traces.TraceStep

class TrieBackedServiceIdSpec extends HostCallTestBase:

  private given Decoder[TraceStep] = TraceStep.decoder

  private def trieContext(): (AccumulationContext, Long) =
    val config = ChainConfig.TINY
    val name = TestFileLoader.getTraceStepFilenames("storage").fold(e => fail(e.toString), _.head)
    val step = TestFileLoader.loadJsonFromTestVectors[TraceStep]("traces/storage", name).fold(e => fail(e.toString), identity)
    val store = new StateTrieStore(new InMemoryTrieBackend)
    val root = store.bootstrap(step.preState.keyvals.map(kv => (kv.key, kv.value)))
    val view = TrieBackedJamState.at(store, root, config)
    val pre = AccumulationBridge.extract(view)
    val id = view.accumulation.serviceIds.min
    val base = createTestContext(serviceIndex = id).x
    val state: PartialState = base.copy(accounts = LazyAccounts(pre.accounts))
    (AccumulationContext(initialState = state, serviceIndex = id, timeslot = 1000L, entropy = JamBytes.zeros(32)), id)

  test("trie-backed accounts: an id of 2^32 + s is not service s") {
    val (context, id) = trieContext()
    context.x.accounts.get(id) shouldBe defined
    context.x.accounts.get(id + (1L << 32)) shouldBe None
    context.x.accounts.get(-1L - (0xffffffffL - id)) shouldBe None
  }
