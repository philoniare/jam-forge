package io.forge.jam.node

import java.util.concurrent.TimeUnit

import io.forge.jam.core.{ChainConfig, Hashing, JamBytes}
import io.forge.jam.core.primitives.{Gas, Hash, ServiceId, Timeslot}
import io.forge.jam.core.codec.JamCodecs.encode
import io.forge.jam.core.types.context.Context
import io.forge.jam.core.types.workitem.WorkItem
import io.forge.jam.core.types.workpackage.WorkPackage
import io.forge.jam.network.StreamKind
import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import spire.math.UShort

/** The auditor path over the network: once a report becomes available, both nodes draw it in
  * tranche 0 (two cores, so every report), reconstruct the audit bundle from DA custody, re-execute is-authorized +
  * refine in the PVM, and exchange CE 144 announcements and CE 145 positive judgments, after which the block reads as
  */
class DevnetAuditorSpec extends AnyFunSuite with Matchers with NodeFixture:

  private val devKeys = (0 until 6).map(ValidatorKeySet.dev)

  for format <- Seq(AuditWireFormat.Legacy, AuditWireFormat.Current) do
    test(s"available report is audited by both nodes and its block becomes audited; tampering is detected ($format)") {
      val genesis = loadGenesis().getOrElse(
        cancel("dev genesis (jamtestvectors/traces/fuzzy/genesis.json) not available")
      )
      val nullAuthPreimage = genesis.state.keyvals
        .map(_.value.toArray)
        .find(_.length == 50)
        .getOrElse(fail("NULL Authorizer preimage not found in genesis"))
      val authCodeHash = Hashing.blake2b256(nullAuthPreimage)

      val spec = ChainSpec(
        id = "auditor-devnet",
        config = ChainConfig.TINY,
        genesisHeaderBytes = Some(genesis.header.encode.toArray),
        explicitGenesisHash = None,
        genesisState = genesis.state.keyvals,
        bootnodes = Nil
      )

      val dirA = tempDir("jam-audit-a")
      val dirB = tempDir("jam-audit-b")
      var nodeA: JamNode = null
      var nodeB: JamNode = null
      try
        nodeA = new JamNode(spec, NodeConfig(dirA, slotTicking = false, ed25519Seed = Some(devKeys(0).ed25519Secret), auditWireFormat = format))
          .start()
        nodeB = new JamNode(spec, NodeConfig(dirB, slotTicking = false, ed25519Seed = Some(devKeys(1).ed25519Secret), auditWireFormat = format))
          .start()
        // A: author + assurer + auditor (audits via CE 138 pulls from B's
        // custody); B: guarantor + auditor (audits from local custody).
        nodeA.enableAuthoring(devKeys)
        nodeA.enableAssuring(devKeys)
        val auditorA = nodeA.enableAuditing(devKeys.take(1)) // validator 0 announces
        nodeB.enableGuaranteeing(devKeys)
        val auditorB = nodeB.enableAuditing(devKeys.drop(1).take(1)) // validator 1 announces
        // The verdict waits below rely on an unaudited report reading as None.
        auditorA.verdictFor(Hash.zero) shouldBe None

        // Before anything is audited, A is flooded with CE 144/145 messages for blocks and reports it does not hold:
        // none may pile up, and the honest announcements and judgments below must still get through.
        AuditFlood.run(auditorA, nodeA.pools, devKeys)

        nodeA.connectPeer(new java.net.InetSocketAddress("127.0.0.1", nodeB.listenPort))

        nodeA.authorSlot(1).isDefined shouldBe true
        nodeA.authorSlot(2).isDefined shouldBe true
        awaitSync(nodeA, nodeB)

        val view = nodeB.chain.stateView()
        val anchor = view.beta.history(view.beta.history.size - 2)
        val serviceCodeHash = view.accumulation.serviceAccounts
          .find(_.id == 0).map(_.data.service.codeHash).getOrElse(fail("no service 0"))
        val wp = WorkPackage(
          authCodeHost = ServiceId(0),
          authCodeHash = authCodeHash,
          context = Context(
            anchor = anchor.headerHash,
            anchorSlot = Timeslot(anchor.slot.toInt),
            stateRoot = anchor.stateRoot,
            beefyRoot = anchor.beefyRoot,
            lookupAnchor = anchor.headerHash,
            lookupAnchorSlot = Timeslot(anchor.slot.toInt),
            lookupAnchorStateRoot = anchor.stateRoot,
            prerequisites = List.empty
          ),
          authorization = JamBytes.empty,
          authorizerConfig = JamBytes.empty,
          items = List(
            WorkItem(
              service = ServiceId(0),
              codeHash = serviceCodeHash,
              payload = JamBytes("audit me".getBytes("UTF-8")),
              refineGasLimit = Gas(100_000_000L),
              accumulateGasLimit = Gas(10_000_000L),
              importSegments = List.empty,
              extrinsic = List.empty,
              exportCount = UShort(0)
            )
          )
        )
        val b64 = (bytes: Array[Byte]) => java.util.Base64.getEncoder.encodeToString(bytes)
        val packageHash = Hashing.blake2b256(wp.encode.toArray)
        def rpc(node: JamNode, method: String, params: String*): io.circe.Json =
          val request = s"""{"jsonrpc":"2.0","id":1,"method":"$method","params":[${params.mkString(",")}]}"""
          node.rpcApi.handle(request, new RpcSession(_ => ())).getOrElse(fail(s"$method: no response"))
        def quoted(bytes: Array[Byte]) = "\"" + b64(bytes) + "\""
        def status(node: JamNode, at: Hash) =
          rpc(node, "workPackageStatus", quoted(at.bytes.toArray), quoted(packageHash.bytes.toArray), quoted(anchor.headerHash.bytes.toArray))
            .hcursor.downField("result")
        status(nodeA, nodeA.chain.best.hash).downField("Reportable").get[Int]("remaining_blocks") shouldBe Right(7)
        rpc(nodeB, "submitWorkPackage", "9", quoted(wp.encode.toArray), "[]").hcursor.downField("error").get[Int]("code") shouldBe Right(0)
        rpc(nodeB, "submitWorkPackage", "0", quoted(Array[Byte](1, 2, 3)), "[]").hcursor.downField("error").get[Int]("code") shouldBe Right(0)
        rpc(nodeB, "submitWorkPackageBundle", "0", quoted(Array[Byte](1, 2, 3))).hcursor.downField("error").get[Int]("code") shouldBe Right(0)
        val none = wp.items.map(_ => IndexedSeq.empty).toIndexedSeq
        val bundle = io.forge.jam.protocol.refine.WorkPackageBundle(wp, none, none, none)
        val lookup = Map(Hash(Array.fill[Byte](32)(4)) -> Hash(Array.fill[Byte](32)(5)), Hash(Array.fill[Byte](32)(1)) -> Hash(Array.fill[Byte](32)(2)))
        val messages = GuarantorService.bundleSubmissionMessages(1, lookup, bundle)
        messages.size shouldBe 5
        Array.concat(messages.drop(1)*).toSeq shouldBe bundle.encode.toSeq
        val Right((core, backLookup, backPackage, _, _, _)) =
          nodeB.guarantorService.get.decodeBundleSubmission(messages.toIndexedSeq): @unchecked
        (core, backLookup) shouldBe (1, lookup)
        Hashing.blake2b256(backPackage.encode.toArray) shouldBe packageHash
        rpc(nodeB, "submitWorkPackage", "0", quoted(wp.encode.toArray), "[]").hcursor.downField("result").focus shouldBe Some(io.circe.Json.Null)

        val poolDeadline = System.currentTimeMillis() + 30000
        while nodeA.pools.guaranteeCount == 0 && System.currentTimeMillis() < poolDeadline do
          Thread.sleep(50)
        nodeA.pools.guaranteeCount shouldBe 1

        // Slot 3 includes the guarantee; A assures it, and slot 4 makes it available, which starts the audit.
        nodeA.authorSlot(3).isDefined shouldBe true
        val block =
          nodeA.chain.decodeBlock(nodeA.chain.blockStore.getBlock(nodeA.chain.best.hash).get).toOption.get
        block.extrinsic.guarantees.size shouldBe 1
        val report = block.extrinsic.guarantees.head.report
        report.packageSpec.hash shouldBe Hashing.blake2b256(wp.encode.toArray)
        report.coreIndex.toInt shouldBe 0
        // The availability commitments were computed by the guarantor.
        report.packageSpec.erasureRoot.bytes.toArray should not be new Array[Byte](32)
        // The report is pending on core 0 (awaiting assurances).
        nodeA.chain.stateView().cores.reports(0).isDefined shouldBe true
        val reportHash = Hashing.blake2b256(report.encode.toArray)
        val reportedIn = nodeA.chain.best.hash
        val reported = status(nodeA, reportedIn).downField("Reported")
        reported.downField("reported_in").get[String]("header_hash") shouldBe Right(b64(reportedIn.bytes.toArray))
        reported.downField("reported_in").get[Long]("slot") shouldBe Right(3L)
        reported.get[Int]("core") shouldBe Right(0)
        reported.get[String]("report_hash") shouldBe Right(b64(reportHash.bytes.toArray))
        rpc(nodeA, "workReport", quoted(reportHash.bytes.toArray)).hcursor.get[String]("result") shouldBe Right(b64(report.encode.toArray))
        rpc(nodeA, "workReport", quoted(new Array[Byte](32))).hcursor.downField("error").get[Int]("code") shouldBe Right(2)
        auditorA.verdictFor(reportHash) shouldBe None // included, not yet available
        // B now serves a wrong bundle of the right length on CE 147: A must not judge on it, but rebuild the bundle
        // from erasure-coded shards and judge that.
        nodeB.guarantorService.getOrElse(fail("no guarantor")).recordBundle(
          report.packageSpec.erasureRoot,
          Array.fill[Byte](report.packageSpec.length.toLong.toInt)(7)
        )
        // A judgment that outruns the block making its report available is kept for that block.
        auditorA.receiveJudgments(AuditFlood.judgment(3, devKeys(3), reportHash, valid = true))

        val assuranceDeadline = System.currentTimeMillis() + 30000
        while nodeA.pools.assuranceCount < 5 && System.currentTimeMillis() < assuranceDeadline do Thread.sleep(50)
        nodeA.pools.assuranceCount should be >= 5 // A's assurer reacted to the inclusion on its own
        val available = nodeA.authorSlot(4).getOrElse(fail("slot 4 not authored"))
        // Slot 4: assurances on-chain -> report available -> accumulated, and the core is free again.
        val block4 =
          nodeA.chain.decodeBlock(nodeA.chain.blockStore.getBlock(available.hash).get).toOption.get
        block4.extrinsic.assurances.size should be >= 5
        val ready = status(nodeA, available.hash).downField("Ready")
        ready.downField("ready_in").get[String]("header_hash") shouldBe Right(b64(available.hash.bytes.toArray))
        ready.downField("reported_in").get[String]("header_hash") shouldBe Right(b64(reportedIn.bytes.toArray))
        status(nodeA, reportedIn).downField("Reported").succeeded shouldBe true
        nodeA.chain.stateView().cores.reports(0).isDefined shouldBe false
        awaitSync(nodeA, nodeB)
        nodeB.chain.best.stateRoot shouldBe nodeA.chain.best.stateRoot

        val verdictDeadlineA = System.currentTimeMillis() + 30000
        while auditorA.verdictFor(reportHash).isEmpty && System.currentTimeMillis() < verdictDeadlineA do
          Thread.sleep(50)
        auditorA.verdictFor(reportHash) shouldBe Some(true)

        val deadline = System.currentTimeMillis() + 30000
        while auditorB.verdictFor(reportHash).isEmpty && System.currentTimeMillis() < deadline do
          Thread.sleep(100)
        auditorB.verdictFor(reportHash) shouldBe Some(true)

        while (auditorA.announcementsFor(reportHash) < 2 || auditorB.announcementsFor(reportHash) < 2) &&
          System.currentTimeMillis() < deadline
        do Thread.sleep(100)
        auditorA.announcementsFor(reportHash) shouldBe 2 // its own and B's
        auditorB.announcementsFor(reportHash) shouldBe 2

        // Both announced auditors judged positively: the block is audited on both nodes.
        while !(auditorA.isAudited(available.hash) && auditorB.isAudited(available.hash)) &&
          System.currentTimeMillis() < deadline
        do Thread.sleep(100)
        auditorA.isAudited(available.hash) shouldBe true
        auditorA.auditedStateConsistent shouldBe true
        auditorB.isAudited(available.hash) shouldBe true
        auditorB.auditedStateConsistent shouldBe true
        auditorA.judgesOf(reportHash)._1 should contain allOf (0, 1, 3)
        auditorA.bufferSizes._1 shouldBe 1 // judgments are recorded for the one report being audited

        val header = nodeA.chain.header(available.hash).getOrElse(fail("no header"))
        val y = io.forge.jam.crypto.BandersnatchVrf.getVrfOutput(header.entropySource.toArray).get
        def vrf(v: Int, input: Array[Byte]) = io.forge.jam.vrfs.BandersnatchWrapper
          .thinVrfSign(devKeys(v).bandersnatchSecret, input, Array.emptyByteArray)
        import AuditSelection.{Announcement, Intent}
        def initial(v: Int) = Announcement(available.hash, v, Intent.Initial, vrf(v, AuditSelection.initialInput(y)))
        val reportCore = report.coreIndex.toInt
        val dirC = tempDir("jam-audit-c")
        val nodeC = new JamNode(
          spec,
          NodeConfig(dirC, slotTicking = false, ed25519Seed = Some(devKeys(2).ed25519Secret), auditWireFormat = format)
        ).start()
        try
          val connCtoA = nodeC.connectPeer(new java.net.InetSocketAddress("127.0.0.1", nodeA.listenPort))
          val stream = connCtoA.openStream(StreamKind.AuditAnnouncement).get(10, TimeUnit.SECONDS)
          format match
            case AuditWireFormat.Current => stream.send(AuditSelection.encodeAnnouncements(Seq(initial(2))))
            case AuditWireFormat.Legacy =>
              val items = Seq(reportCore -> reportHash)
              val signed = AuditSelection.Legacy.announcementMessage(0, items, available.hash)
              val sig = io.forge.jam.crypto.Ed25519ZebraWrapper.sign(devKeys(2).ed25519Secret, signed)
              stream.send(AuditSelection.Legacy.Head(available.hash, 0, items, sig).encode)
              stream.send(initial(2).signature)
          stream.finish()
          while auditorA.announcementsFor(reportHash) < 3 && System.currentTimeMillis() < deadline + 15000 do
            Thread.sleep(100)
          auditorA.announcementsFor(reportHash) shouldBe 3
          auditorA.isAudited(available.hash) shouldBe false
          auditorA.auditedStateConsistent shouldBe true
        finally
          nodeC.shutdown()
          cleanup(dirC)

        auditorA.receiveAnnouncements(devKeys(4).ed25519Public, AuditSelection.encodeAnnouncements(Seq(initial(4), initial(5))))
        while auditorA.announcersOf(reportHash, 0) != Set(0, 1, 2, 4, 5) && System.currentTimeMillis() < deadline + 15000 do
          Thread.sleep(50)
        auditorA.announcersOf(reportHash, 0) shouldBe Set(0, 1, 2, 4, 5)
        def later(v: Int, signer: Int = -1) =
          val s = vrf(if signer < 0 then v else signer, AuditSelection.reportInput(y, reportHash))
          Announcement(available.hash, v, Intent.Later(reportCore), s)
        val s3 = later(3).signature
        val tranche3 = AuditSelection.laterTranche(io.forge.jam.crypto.BandersnatchVrf.getVrfOutput(s3).get, devKeys.size)
        val tranche2 =
          AuditSelection.laterTranche(io.forge.jam.crypto.BandersnatchVrf.getVrfOutput(later(2).signature).get, devKeys.size)
        auditorA.receiveAnnouncements(devKeys(3).ed25519Public, AuditSelection.encodeAnnouncements(Seq(later(3, signer = 4))))
        auditorA.receiveAnnouncements(devKeys(2).ed25519Public, AuditSelection.encodeAnnouncements(Seq(later(2))))
        auditorA.judgesOf(reportHash)
        auditorA.announcersOf(reportHash, tranche3) shouldBe Set.empty
        auditorA.announcersOf(reportHash, tranche2) should not contain 2
        auditorA.receiveAnnouncements(devKeys(3).ed25519Public, AuditSelection.encodeAnnouncements(Seq(later(3))))
        while auditorA.announcersOf(reportHash, tranche3).isEmpty && System.currentTimeMillis() < deadline + 15000 do
          Thread.sleep(50)
        auditorA.announcersOf(reportHash, tranche3) shouldBe Set(3)
        auditorA.auditedStateConsistent shouldBe true

        // No adverse judgments for a valid report.
        nodeA.pools.negativeJudgmentCount shouldBe 0
        nodeB.pools.negativeJudgmentCount shouldBe 0

        // Validators 2 and 4 judge the report valid and 5 invalid: five of six valid, so A authors a good verdict with
        auditorA.receiveJudgments(AuditFlood.judgment(2, devKeys(2), reportHash, valid = true))
        auditorA.receiveJudgments(AuditFlood.judgment(4, devKeys(4), reportHash, valid = true))
        val g = block.extrinsic.guarantees.head
        val guarantee = AuditSelection.Guarantee(g.slot.toLong, g.signatures.map(s => (s.validatorIndex.toInt, s.signature.bytes)))
        val invalid = io.forge.jam.crypto.Ed25519ZebraWrapper
          .sign(devKeys(5).ed25519Secret, io.forge.jam.core.constants.JAM_INVALID_BYTES ++ reportHash.bytes)
        auditorA.receiveJudgments(
          AuditSelection.encodeJudgments(Seq(AuditSelection.Judgment(0L, 5, Some(guarantee), reportHash, invalid)))
        )
        val judgedDeadline = System.currentTimeMillis() + 10000
        while (nodeA.pools.negativeJudgmentCount < 1 || nodeB.pools.negativeJudgmentCount < 1) &&
          System.currentTimeMillis() < judgedDeadline
        do Thread.sleep(20)
        nodeA.pools.negativeJudgmentCount shouldBe 1
        nodeB.pools.negativeJudgmentCount shouldBe 1
        auditorA.isAudited(available.hash) shouldBe true
        val disputeBlock = nodeA.authorSlot(5).getOrElse(fail("slot 5 not authored"))
        val b5 = nodeA.chain.block(disputeBlock.hash).getOrElse(fail("no block"))
        b5.extrinsic.disputes.verdicts.map(_.target) shouldBe List(reportHash)
        b5.extrinsic.disputes.verdicts.head.votes.count(_.vote) shouldBe 5
        b5.extrinsic.disputes.faults.map(_.key) shouldBe List(devKeys(5).ed25519Key)
        b5.header.offendersMark shouldBe List(Hash(devKeys(5).ed25519Public))
        val psi = nodeA.chain.stateView().psi
        psi.good shouldBe List(reportHash)
        psi.offenders shouldBe List(devKeys(5).ed25519Key)
        awaitSync(nodeA, nodeB)
        nodeB.chain.best.stateRoot shouldBe nodeA.chain.best.stateRoot
        // Judged now: the next block carries no dispute.
        val after = nodeA.authorSlot(6).getOrElse(fail("slot 6 not authored"))
        nodeA.chain.block(after.hash).get.extrinsic.disputes.verdicts shouldBe Nil

        // Tampering with the report is caught by re-execution.
        val tampered = report.copy(authGasUsed = Gas(report.authGasUsed.toLong + 1))
        auditorA.auditReport(tampered) shouldBe false
        auditorB.auditReport(tampered) shouldBe false

        // A restarts. Announcements and judgments A had taken are not sent to it again, so what it had recorded for the
        // unfinalized block must come back with it, and so must its dispute evidence and what it knows of included
        // reports.
        nodeA.pools.addJudgment(reportHash, 0L, 5, false, new Array[Byte](64))
        val announcedBefore = auditorA.announcementsFor(reportHash)
        val judgesBefore = auditorA.judgesOf(reportHash)
        announcedBefore shouldBe 6 // every validator has announced it by now
        judgesBefore shouldBe (Set(0, 1, 2, 3, 4), Set(5))
        auditorA.isAudited(available.hash) shouldBe true
        auditorA.auditedStateConsistent shouldBe true
        val stopped = nodeA
        nodeA.shutdown()
        // An assurer and auditor that had work: every pool of the node ended before its stores closed.
        stopped.poolsLeftRunning shouldBe Nil
        nodeA = new JamNode(spec, NodeConfig(dirA, slotTicking = false, ed25519Seed = Some(devKeys(0).ed25519Secret), auditWireFormat = format))
          .start()
        nodeA.exportIndex.bundleLength(report.packageSpec.erasureRoot) shouldBe Some(report.packageSpec.length.toLong.toInt)
        val evidence = nodeA.pools.disputed.find(_.reportHash == reportHash).getOrElse(fail("dispute evidence lost"))
        evidence.judgments.map(j => j._1 -> j._2) should contain(5 -> false)
        evidence.credentials.map(_._2) shouldBe Some(3L)

        val restarted = nodeA.enableAuditing(devKeys.take(1))
        val _ = restarted.isAudited(available.hash) // not looked at since the restart: this starts tracking it
        val restoreDeadline = System.currentTimeMillis() + 10000
        while restarted.announcementsFor(reportHash) < announcedBefore && System.currentTimeMillis() < restoreDeadline do
          Thread.sleep(20)
        restarted.announcementsFor(reportHash) shouldBe announcedBefore
        restarted.verdictFor(reportHash) shouldBe Some(true) // its own judgment stands: no second re-execution
        restarted.judgesOf(reportHash) shouldBe judgesBefore
        restarted.isAudited(available.hash) shouldBe true
        restarted.auditedStateConsistent shouldBe true

        // Once the block is finalized nothing of its audit is kept on disk.
        nodeA.chain.blockStore.scanMeta("role:audit:") should not be empty
        nodeA.chain.finalize(nodeA.chain.best.hash).isRight shouldBe true
        val dropDeadline = System.currentTimeMillis() + 10000
        while nodeA.chain.blockStore.scanMeta("role:audit:").nonEmpty && System.currentTimeMillis() < dropDeadline do
          Thread.sleep(50)
        nodeA.chain.blockStore.scanMeta("role:audit:") shouldBe Nil
      finally
        if nodeA != null then nodeA.shutdown()
        if nodeB != null then nodeB.shutdown()
        cleanup(dirA)
        cleanup(dirB)
    }

  test("a block above finality the auditor has not looked at is not audited until it has been tracked") {
    val genesis = loadGenesis().getOrElse(cancel("dev genesis (jamtestvectors/traces/fuzzy/genesis.json) not available"))
    val spec = ChainSpec(
      id = "auditor-untracked",
      config = ChainConfig.TINY,
      genesisHeaderBytes = Some(genesis.header.encode.toArray),
      explicitGenesisHash = None,
      genesisState = genesis.state.keyvals,
      bootnodes = Nil
    )
    val dir = tempDir("jam-audit-untracked")
    var node: JamNode = null
    try
      node = new JamNode(spec, NodeConfig(dir, slotTicking = false)).start()
      node.enableAuthoring(devKeys)
      // Imported before the auditor exists, so its import listener never saw it (as across a restart).
      val early = node.authorSlot(1).getOrElse(fail("slot 1 not authored"))
      val auditor = node.enableAuditing(devKeys.take(1))
      auditor.isAudited(node.chain.finalized.hash) shouldBe true
      auditor.auditedStateConsistent shouldBe true
      auditor.isAudited(Hash.zero) shouldBe false
      auditor.auditedStateConsistent shouldBe true
      auditor.isAudited(early.hash) shouldBe false
      auditor.auditedStateConsistent shouldBe true
      // It made no report available, so it is audited once looked at.
      val deadline = System.currentTimeMillis() + 10000
      while !auditor.isAudited(early.hash) && System.currentTimeMillis() < deadline do Thread.sleep(20)
      auditor.isAudited(early.hash) shouldBe true
      auditor.auditedStateConsistent shouldBe true
    finally
      if node != null then node.shutdown()
      cleanup(dir)
  }

  test("a reported package's status is told however far behind the head its report is") {
    val genesis = loadGenesis().getOrElse(cancel("dev genesis (jamtestvectors/traces/fuzzy/genesis.json) not available"))
    val nullAuthPreimage = genesis.state.keyvals.map(_.value.toArray).find(_.length == 50)
      .getOrElse(fail("NULL Authorizer preimage not found in genesis"))
    val spec = ChainSpec(
      id = "status-far-back",
      config = ChainConfig.TINY,
      genesisHeaderBytes = Some(genesis.header.encode.toArray),
      explicitGenesisHash = None,
      genesisState = genesis.state.keyvals,
      bootnodes = Nil
    )
    val dirA = tempDir("jam-status-a")
    val dirB = tempDir("jam-status-b")
    var nodeA: JamNode = null
    var nodeB: JamNode = null
    try
      // A's RPC walks back 4 blocks rather than 64, so that a head a few blocks on is already out of its reach.
      val walk = 4
      nodeA = new JamNode(
        spec,
        NodeConfig(
          dirA, slotTicking = false, ed25519Seed = Some(devKeys(0).ed25519Secret), pruneOldState = false,
          timings = NodeTimings(maxStatusWalk = walk)
        )
      ).start()
      nodeB = new JamNode(spec, NodeConfig(dirB, slotTicking = false, ed25519Seed = Some(devKeys(1).ed25519Secret)))
        .start()
      nodeA.enableAuthoring(devKeys)
      nodeA.enableAssuring(devKeys)
      nodeB.enableGuaranteeing(devKeys)
      nodeA.connectPeer(new java.net.InetSocketAddress("127.0.0.1", nodeB.listenPort))
      nodeA.authorSlot(1).isDefined shouldBe true
      nodeA.authorSlot(2).isDefined shouldBe true
      awaitSync(nodeA, nodeB)

      val view = nodeB.chain.stateView()
      val anchor = view.beta.history(view.beta.history.size - 2)
      val serviceCodeHash = view.accumulation.serviceAccounts
        .find(_.id == 0).map(_.data.service.codeHash).getOrElse(fail("no service 0"))
      val context = Context(
        anchor = anchor.headerHash,
        anchorSlot = Timeslot(anchor.slot.toInt),
        stateRoot = anchor.stateRoot,
        beefyRoot = anchor.beefyRoot,
        lookupAnchor = anchor.headerHash,
        lookupAnchorSlot = Timeslot(anchor.slot.toInt),
        lookupAnchorStateRoot = anchor.stateRoot,
        prerequisites = List.empty
      )
      val item = WorkItem(
        service = ServiceId(0),
        codeHash = serviceCodeHash,
        payload = JamBytes("far back".getBytes("UTF-8")),
        refineGasLimit = Gas(100_000_000L),
        accumulateGasLimit = Gas(10_000_000L),
        importSegments = List.empty,
        extrinsic = List.empty,
        exportCount = UShort(0)
      )
      val wp = WorkPackage(
        authCodeHost = ServiceId(0),
        authCodeHash = Hashing.blake2b256(nullAuthPreimage),
        context = context,
        authorization = JamBytes.empty,
        authorizerConfig = JamBytes.empty,
        items = List(item)
      )
      val b64 = (bytes: Array[Byte]) => java.util.Base64.getEncoder.encodeToString(bytes)
      def quoted(bytes: Array[Byte]) = "\"" + b64(bytes) + "\""
      def rpc(node: JamNode, method: String, params: String*): io.circe.Json =
        val request = s"""{"jsonrpc":"2.0","id":1,"method":"$method","params":[${params.mkString(",")}]}"""
        node.rpcApi.handle(request, new RpcSession(_ => ())).getOrElse(fail(s"$method: no response"))
      def status(at: Hash) =
        rpc(nodeA, "workPackageStatus", quoted(at.bytes.toArray), quoted(Hashing.blake2b256(wp.encode.toArray).bytes.toArray), quoted(anchor.headerHash.bytes.toArray))
          .hcursor.downField("result")

      rpc(nodeB, "submitWorkPackage", "0", quoted(wp.encode.toArray), "[]").hcursor.downField("result").focus shouldBe Some(io.circe.Json.Null)
      val deadline = System.currentTimeMillis() + 30000
      while nodeA.pools.guaranteeCount == 0 && System.currentTimeMillis() < deadline do Thread.sleep(50)
      val reportedIn = nodeA.authorSlot(3).getOrElse(fail("slot 3 not authored")).hash
      while nodeA.pools.assuranceCount < 5 && System.currentTimeMillis() < deadline do Thread.sleep(50)
      val readyIn = nodeA.authorSlot(4).getOrElse(fail("slot 4 not authored")).hash
      status(readyIn).downField("Ready").downField("ready_in").get[String]("header_hash") shouldBe Right(b64(readyIn.bytes.toArray))

      (5 to 6 + walk).foreach(slot => nodeA.authorSlot(slot.toLong).isDefined shouldBe true)
      val far = status(nodeA.chain.best.hash).downField("Ready")
      far.downField("reported_in").get[String]("header_hash") shouldBe Right(b64(reportedIn.bytes.toArray))
      far.downField("ready_in").get[String]("header_hash") shouldBe Right(b64(readyIn.bytes.toArray))
      status(reportedIn).downField("Reported").succeeded shouldBe true
    finally
      if nodeA != null then nodeA.shutdown()
      if nodeB != null then nodeB.shutdown()
      cleanup(dirA)
      cleanup(dirB)
  }

  private def awaitSync(a: JamNode, b: JamNode): Unit =
    val deadline = System.currentTimeMillis() + 30000
    while b.chain.best.hash != a.chain.best.hash && System.currentTimeMillis() < deadline do
      Thread.sleep(100)
    b.chain.best.hash shouldBe a.chain.best.hash
