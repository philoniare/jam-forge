package io.forge.jam.conformance

import io.forge.jam.core.ChainConfig
import io.forge.jam.core.types.block.Block
import io.forge.jam.protocol.importing.{BlockImporter, ImportResult}
import io.forge.jam.core.primitives.Hash
import io.forge.jam.core.primitives.Timeslot
import io.forge.jam.protocol.report.ReportTypes.Ancestry
import io.forge.jam.protocol.state.RawState
import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

import java.nio.file.Paths

class ImportBlockStepSpec extends AnyFunSuite with Matchers:

  private given config: ChainConfig = ChainConfig.TINY
  private val baseDir = sys.props.getOrElse("jam.base.dir", System.getProperty("user.dir"))

  test("an import that fails on our side is thrown, not answered as a block the protocol rejects") {
    val trace = FuzzClient.TraceDir
      .find(Paths.get(baseDir, "jamtestvectors", "traces", "fallback"))
      .getOrElse(cancel("jamtestvectors/traces/fallback not found"))
    val step = trace.readStep(trace.steps.head, config)
    val store = new StateStore(config)
    store.initialize(step.block.header.parent, RawState(step.preState.stateRoot, step.preState.keyvals), Nil)
    val ours = new IllegalStateException("jump table entry size 5")
    val importer = new BlockImporter(config, skipAncestryValidation = true):
      override def importBlock(block: Block, preState: RawState, ancestry: Ancestry, extrinsicHashChecked: Boolean, onVerified: () => Unit): ImportResult =
        ImportResult.Failed(ours.getMessage, ours)

    val thrown = the[IllegalStateException] thrownBy ImportBlockStep(store, importer, step.block)
    thrown.getCause shouldBe ours
    thrown.getMessage should include("jump table entry size 5")
    store.size shouldBe 1 // nothing was stored for the block
  }

  test("the ancestry handed to the importer carries each ancestor's posterior state root (h'_r)") {
    val trace = FuzzClient.TraceDir
      .find(Paths.get(baseDir, "jamtestvectors", "traces", "fallback"))
      .getOrElse(cancel("jamtestvectors/traces/fallback not found"))
    val step = trace.readStep(trace.steps.head, config)
    def h(b: Int): Hash = Hash(Array.fill[Byte](32)(b.toByte))
    val (genesis, genesisParent, genesisParentRoot, root1, header1) = (h(1), h(2), h(3), h(4), h(5))
    val store = new StateStore(config)
    store.initialize(
      genesis,
      RawState(step.preState.stateRoot, step.preState.keyvals),
      List(AncestryItem(Timeslot(1), genesis), AncestryItem(Timeslot(0), genesisParent)),
      Some((genesisParent, Timeslot(1))),
      Some(genesisParentRoot)
    )
    var seen: Ancestry = Ancestry.none
    val importer = new BlockImporter(config, skipAncestryValidation = false):
      override def importBlock(block: Block, preState: RawState, ancestry: Ancestry, extrinsicHashChecked: Boolean, onVerified: () => Unit): ImportResult =
        seen = ancestry
        ImportResult.Success(root1, header1)()
      override def materializePostState(): RawState = RawState(root1, Nil)

    def child(parent: Hash, slot: Int) =
      step.block.copy(header = step.block.header.copy(parent = parent, slot = Timeslot(slot)))
    ImportBlockStep(store, importer, child(genesis, 2)) shouldBe Right(root1)
    seen.containsLookupAnchor(genesis, 1L, step.preState.stateRoot) shouldBe true
    seen.containsLookupAnchor(genesisParent, 0L, genesisParentRoot) shouldBe true
    seen.containsLookupAnchor(genesisParent, 0L, root1) shouldBe false
    ImportBlockStep(store, importer, child(header1, 3)) shouldBe Right(root1)
    seen.containsLookupAnchor(header1, 2L, root1) shouldBe true
  }
