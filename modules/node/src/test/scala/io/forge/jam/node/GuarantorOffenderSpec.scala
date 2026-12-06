package io.forge.jam.node

import io.forge.jam.core.ChainConfig
import io.forge.jam.core.codec.JamCodecs.encode
import io.forge.jam.core.primitives.Ed25519PublicKey
import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

class GuarantorOffenderSpec extends AnyFunSuite with Matchers with NodeFixture:

  test("an offender's key is nulled in the assignments a guarantee is signed under; the rest are unchanged") {
    val genesis = loadGenesis().getOrElse(cancel("dev genesis (jamtestvectors/traces/fuzzy/genesis.json) not available"))
    val spec = ChainSpec("guarantor-offender", ChainConfig.TINY, Some(genesis.header.encode.toArray), None, genesis.state.keyvals, Nil)
    val dir = tempDir("jam-guarantor-offender")
    var node: JamNode = null
    try
      node = new JamNode(spec, NodeConfig(dataDir = dir, slotTicking = false)).start()
      val view = node.chain.stateView()
      val (cores, active) = GuarantorService.assignments(view, 1L, spec.config)
      GuarantorService.signingAssignments(view, 1L, spec.config) shouldBe (cores, active)

      val offender = active(2).ed25519
      view.psi = view.psi.copy(offenders = List(offender))
      val (signingCores, signing) = GuarantorService.signingAssignments(view, 1L, spec.config)
      signingCores shouldBe cores
      signing(2).ed25519 shouldBe Ed25519PublicKey.zero
      signing(2).bandersnatch shouldBe active(2).bandersnatch
      signing.indices.filterNot(_ == 2).foreach(i => signing(i) shouldBe active(i))
    finally
      if node != null then node.shutdown()
      cleanup(dir)
  }
