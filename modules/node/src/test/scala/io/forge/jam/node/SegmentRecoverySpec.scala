package io.forge.jam.node

import java.net.InetSocketAddress
import java.nio.file.{Files, Path}
import java.util.concurrent.TimeUnit

import io.forge.jam.core.ChainConfig
import io.forge.jam.core.constants.Csegmentsize
import io.forge.jam.db.ShardStore
import io.forge.jam.network.{JamnpConfig, JamnpNode, NodeIdentity, StreamKind}
import io.forge.jam.protocol.refine.{AvailabilitySpecifier, DaShards, ImportResolver}
import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

/** Imported segments rebuilt from the availability layer: peers each hold one validator's custody unit and serve its
  * segment shards on CE 140; a node holding none rebuilds the segment and its page's paged proof from R of them,
  * derives its justification and checks it against the segments-root.
  */
class SegmentRecoverySpec extends AnyFunSuite with Matchers with NodeFixture:

  private val config = ChainConfig.TINY
  private val netConfig = JamnpConfig(genesisHashPrefix = "deadbeef")

  test("segments and their justifications are rebuilt from CE 140 shards of R peers, and verify against the segments-root") {
    val exports = 70 // two pages of paged proofs
    val exported = (0 until exports).map(i => Array.fill[Byte](Csegmentsize.toInt)((i * 3 + 1).toByte))
    val bundle = Array.fill[Byte](1000)(9)
    val root = AvailabilitySpecifier.segmentsRoot(exported)
    val all = DaShards.buildAll(bundle, exported, config.validatorCount).fold(e => fail(e), identity)
    val erasureRoot = io.forge.jam.core.primitives.Hash(
      io.forge.jam.core.merkle.BinaryMerkle.Tree(all.map(_.leaf)).root
    )
    val holders = Seq(1, 3, 4) // more than R = 2
    val dirs = (holders :+ -1).map(i => Files.createTempDirectory(s"jam-seg-recovery-$i"))
    val stores = dirs.map(d => ShardStore.open(d))
    val services = stores.map(s => new ShardService(s, config))
    holders.zipWithIndex.foreach((v, k) => stores(k).put(erasureRoot, v, all(v).encode))
    val servers = holders.map(_ => new JamnpNode(NodeIdentity.generate(), netConfig))
    val client = new JamnpNode(NodeIdentity.generate(), netConfig)
    try
      servers.zipWithIndex.foreach { (n, k) =>
        n.registerPeerHandler(StreamKind.SegmentShardRequestVerified, services(k).segmentShardHandler(verified = true))
        n.start(new InetSocketAddress("127.0.0.1", 0))
      }
      val conns = servers.map(n => client.connect(new InetSocketAddress("127.0.0.1", n.boundPort)).get(10, TimeUnit.SECONDS))
      val holdsOf = conns.map(c => (c: io.forge.jam.network.PeerConnection)).zip(holders).toMap
      val total = exports + ImportResolver.pagedProofCount(exports)
      val wanted = List(2, 66)
      val pages = wanted.map(i => exports + i / ImportResolver.PageSize).distinct
      val rebuilt = services.last
        .reconstructSegments(erasureRoot, total, wanted ++ pages, conns, c => Seq(holdsOf(c)))
        .fold(e => fail(e), identity)
      val byIndex = (wanted ++ pages).zip(rebuilt).toMap
      for i <- wanted do
        byIndex(i).toList shouldBe exported(i).toList
        val j0 = ImportResolver
          .justificationFromPagedProof(byIndex(exports + i / ImportResolver.PageSize), i, exports)
          .getOrElse(fail(s"no justification for $i"))
        ImportResolver.verify(root, i, byIndex(i), j0) shouldBe true

      // With fewer than R holders reachable there is nothing to rebuild.
      services.last.reconstructSegments(erasureRoot, total, wanted, conns.take(1), c => Seq(holdsOf(c))).isLeft shouldBe true
    finally
      client.shutdown()
      servers.foreach(_.shutdown())
      services.foreach(_.shutdown())
      stores.foreach(_.close())
      dirs.foreach(cleanup)
  }

  test("shard holders are found in the validator set the report's shards went to, not in the best state's sets") {
    val exports = 5
    val exported = (0 until exports).map(i => Array.fill[Byte](Csegmentsize.toInt)((i * 5 + 2).toByte))
    val bundle = Array.fill[Byte](700)(3)
    val root = AvailabilitySpecifier.segmentsRoot(exported)
    val all = DaShards.buildAll(bundle, exported, config.validatorCount).fold(e => fail(e), identity)
    val erasureRoot = io.forge.jam.core.primitives.Hash(io.forge.jam.core.merkle.BinaryMerkle.Tree(all.map(_.leaf)).root)
    val holders = Seq(1, 3, 4)
    val dir = Files.createTempDirectory("jam-seg-recovery-holders")
    val stores = holders.indices.map(k => ShardStore.open(dir.resolve(s"holder-$k")))
    val services = stores.map(s => new ShardService(s, config))
    holders.zipWithIndex.foreach((v, k) => stores(k).put(erasureRoot, v, all(v).encode))
    val servers = holders.map(_ => new JamnpNode(NodeIdentity.generate(), netConfig))
    val client = new JamnpNode(NodeIdentity.generate(), netConfig)
    val clientStore = ShardStore.open(dir.resolve("client"))
    val clientShards = new ShardService(clientStore, config)
    val serverKeys = holders.zip(servers).toMap
    val set = (0 until config.validatorCount).map(v =>
      io.forge.jam.core.primitives.Ed25519PublicKey(
        serverKeys.get(v).fold(NodeIdentity.generate().publicKeyBytes)(_.identity.publicKeyBytes)
      )
    )
    val trieBackend = io.forge.jam.db.RocksDbTrieBackend.open(dir.resolve("trie"), trackGarbage = false)
    val blockStore = io.forge.jam.db.BlockStore.open(dir.resolve("blocks"))
    val chain = new ChainManager(config, trieBackend, blockStore)
    try
      servers.zipWithIndex.foreach { (n, k) =>
        n.registerPeerHandler(StreamKind.SegmentShardRequestVerified, services(k).segmentShardHandler(verified = true))
        n.start(new InetSocketAddress("127.0.0.1", 0))
      }
      val conns = servers.map(n => client.connect(new InetSocketAddress("127.0.0.1", n.boundPort)).get(10, TimeUnit.SECONDS))
      val index = new ExportIndex()
      val base = io.forge.jam.core.types.workpackage.WorkReport(
        packageSpec = io.forge.jam.core.types.work.PackageSpec(
          io.forge.jam.core.Hashing.blake2b256("pkg".getBytes("UTF-8")),
          spire.math.UInt(bundle.length),
          erasureRoot,
          spire.math.UShort(config.validatorCount),
          root,
          spire.math.UShort(exports)
        ),
        context = io.forge.jam.core.types.context.Context(
          io.forge.jam.core.primitives.Hash.zero, io.forge.jam.core.primitives.Timeslot(0),
          io.forge.jam.core.primitives.Hash.zero, io.forge.jam.core.primitives.Hash.zero,
          io.forge.jam.core.primitives.Hash.zero, io.forge.jam.core.primitives.Timeslot(0),
          io.forge.jam.core.primitives.Hash.zero, List.empty
        ),
        coreIndex = io.forge.jam.core.primitives.CoreIndex(0),
        authorizerHash = io.forge.jam.core.primitives.Hash.zero,
        authGasUsed = io.forge.jam.core.primitives.Gas(0),
        authOutput = io.forge.jam.core.JamBytes.empty,
        segmentRootLookup = List.empty,
        results = List.empty
      )
      index.record(
        List(io.forge.jam.core.types.extrinsic.GuaranteeExtrinsic(base, io.forge.jam.core.primitives.Timeslot(1), List.empty)),
        set
      )
      val recovery = new SegmentRecovery(chain, clientShards, index, () => conns)
      val rebuilt = recovery.recover(root, Seq(1, 4)).getOrElse(fail("segments not rebuilt from the report's holders"))
      rebuilt(1)._1.toList shouldBe exported(1).toList
      rebuilt(4)._1.toList shouldBe exported(4).toList
    finally
      client.shutdown()
      servers.foreach(_.shutdown())
      services.foreach(_.shutdown())
      clientShards.shutdown()
      stores.foreach(_.close())
      clientStore.close()
      blockStore.close()
      trieBackend.close()
      cleanup(dir)
  }
