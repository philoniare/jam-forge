package io.forge.jam.node

import java.net.InetSocketAddress
import java.util.concurrent.TimeUnit
import java.util.concurrent.atomic.AtomicInteger

import io.forge.jam.core.ChainConfig
import io.forge.jam.core.codec.JamCodecs.encode
import io.forge.jam.network.{JamnpConfig, JamnpConnection, JamnpNode, JamnpStream, NodeIdentity, StreamHandler, StreamKind}
import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

class UpZeroInitiatorSpec extends AnyFunSuite with Matchers with NodeFixture:

  test("a node never opens UP 0 on a connection it accepted, however long the initiator leaves it unopened") {
    val genesis = loadGenesis().getOrElse(cancel("dev genesis (jamtestvectors/traces/fuzzy/genesis.json) not available"))
    val spec = ChainSpec(
      id = "up0-initiator",
      config = ChainConfig.TINY,
      genesisHeaderBytes = Some(genesis.header.encode.toArray),
      explicitGenesisHash = None,
      genesisState = genesis.state.keyvals,
      bootnodes = Nil
    )
    val dir = tempDir("jam-up0-initiator")
    var node: JamNode = null
    val opened = new AtomicInteger
    val client = new JamnpNode(NodeIdentity.generate(), JamnpConfig(genesisHashPrefix = spec.alpnPrefix))
    client.registerHandler(
      StreamKind.BlockAnnouncement,
      new StreamHandler:
        def onStream(connection: JamnpConnection, stream: JamnpStream): Unit = opened.incrementAndGet(): Unit
    )
    try
      node = new JamNode(spec, NodeConfig(dataDir = dir, slotTicking = false)).start()
      val conn = client.connect(new InetSocketAddress("127.0.0.1", node.listenPort)).get(10, TimeUnit.SECONDS)
      Thread.sleep(5000)
      conn.isOpen shouldBe true
      opened.get shouldBe 0
    finally
      try client.shutdown()
      catch case _: Exception => ()
      if node != null then node.shutdown()
      cleanup(dir)
  }
