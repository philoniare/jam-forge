package io.forge.jam.protocol.refine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import io.forge.jam.core.{ChainConfig, JamBytes}
import io.forge.jam.core.constants.Csegmentsize
import io.forge.jam.core.merkle.BinaryMerkle
import io.forge.jam.core.primitives.{Gas, Hash, ServiceId, Timeslot}
import io.forge.jam.core.types.context.Context
import io.forge.jam.core.types.work.ExecutionResult
import io.forge.jam.core.types.workitem.{WorkItem, WorkItemExtrinsic, WorkItemImportSegment}
import io.forge.jam.core.types.workpackage.WorkPackage
import io.forge.jam.crypto.ErasureCoding
import spire.math.{UInt, UShort}

class ComputeReportSpec extends AnyFunSuite with Matchers:

  private val config = ChainConfig.TINY
  private val serviceCodeHash = Hash(Array.fill[Byte](32)(0x42))
  private val authCodeHash = Hash(Array.fill[Byte](32)(0x21))

  private def deblob(code: Array[Byte], bitmask: Array[Byte]): Array[Byte] =
    Array[Byte](0, 0, code.length.toByte) ++ code ++ bitmask

  private def jamBlob(pvmBlob: Array[Byte]): Array[Byte] =
    val n = pvmBlob.length
    new Array[Byte](11) ++ Array[Byte](n.toByte, (n >> 8).toByte, (n >> 16).toByte, (n >> 24).toByte) ++ pvmBlob

  private def preimageOf(code: Array[Byte], bitmask: Array[Byte]): Array[Byte] =
    Array[Byte](0) ++ jamBlob(deblob(code, bitmask))

  // JumpIndirect r0 + 0 → halt with the args echoed as output.
  private val haltEcho = preimageOf(Array[Byte](50, 0), Array[Byte](1))
  // ecalli 8 (EXPORT of the args buffer), then halt.
  private val exportThenHalt =
    preimageOf(Array[Byte](10, 8, 50, 0), Array[Byte](5))

  private class TwoServiceLookup(
      services: Map[Long, Map[Hash, Array[Byte]]]
  ) extends HistoricalLookupService:
    def serviceExists(id: Long): Boolean = services.contains(id)
    def historicalLookup(id: Long, t: Long, h: Hash): Option[Array[Byte]] =
      services.get(id).flatMap(_.get(h))

  private def accountsWith(serviceCode: Array[Byte]): HistoricalLookupService =
    new TwoServiceLookup(
      Map(
        5L -> Map(authCodeHash -> haltEcho),
        42L -> Map(serviceCodeHash -> serviceCode)
      )
    )

  private def workPackageWith(
      exportCount: Int,
      serviceCode: Array[Byte] = haltEcho
  ): WorkPackage =
    WorkPackage(
      authCodeHost = ServiceId(5),
      authCodeHash = authCodeHash,
      context = Context(
        anchor = Hash(Array.fill[Byte](32)(1)),
        anchorSlot = Timeslot(0),
        stateRoot = Hash(Array.fill[Byte](32)(2)),
        beefyRoot = Hash(Array.fill[Byte](32)(3)),
        lookupAnchor = Hash(Array.fill[Byte](32)(4)),
        lookupAnchorSlot = Timeslot(100),
        lookupAnchorStateRoot = Hash.zero,
        prerequisites = List.empty
      ),
      authorization = JamBytes(Array[Byte](0x0a)),
      authorizerConfig = JamBytes(Array[Byte](0x0d)),
      items = List(
        WorkItem(
          service = ServiceId(42),
          codeHash = serviceCodeHash,
          payload = JamBytes(Array[Byte](0x11, 0x22)),
          refineGasLimit = Gas(1_000_000L),
          accumulateGasLimit = Gas(10_000L),
          importSegments = List.empty,
          extrinsic = List.empty,
          exportCount = UShort(exportCount)
        )
      )
    )

  private def compute(
      wp: WorkPackage,
      accounts: HistoricalLookupService,
      lookup: Map[Hash, Hash] = Map.empty,
      erasureShards: Int = config.validatorCount
  ): Either[ComputeReportError, ComputedReport] =
    new ComputeReport(config).compute(
      workPackage = wp,
      coreIndex = 1,
      segmentRootLookup = lookup,
      erasureShards = erasureShards,
      importSegments = IndexedSeq(IndexedSeq.empty),
      extrinsicData = IndexedSeq(IndexedSeq.empty),
      justifications = IndexedSeq(IndexedSeq.empty),
      accounts = accounts
    )

  test("computes a full report for a successful single-item package") {
    assume(ErasureCoding.isAvailable)
    val wp = workPackageWith(exportCount = 0)
    val result = compute(wp, accountsWith(haltEcho))

    val computed = result.toOption.getOrElse(fail(s"compute failed: $result"))
    val report = computed.report

    // Authorization: the halt-echo authorizer echoes encode[2](core) = [1, 0].
    report.authOutput.toArray shouldBe Array[Byte](1, 0)
    report.authGasUsed.toLong should be > 0L
    report.authorizerHash shouldBe io.forge.jam.core.Hashing.blake2b256(
      authCodeHash.bytes.toArray ++ Array[Byte](0x0d)
    )

    // Package spec commitments.
    report.packageSpec.hash shouldBe RefineFetch.workPackageHash(wp)
    report.packageSpec.length.toLong shouldBe computed.bundleBytes.length.toLong
    report.packageSpec.exportsCount.toInt shouldBe 0
    // No exports: segments-root is the zero hash.
    report.packageSpec.exportsRoot.bytes.toArray shouldBe BinaryMerkle.ZeroHash
    report.packageSpec.erasureRoot.bytes.toArray should not be BinaryMerkle.ZeroHash

    // Digest for the item: Ok result with the refine args echoed.
    report.results.size shouldBe 1
    val digest = report.results.head
    digest.serviceId shouldBe ServiceId(42)
    digest.codeHash shouldBe serviceCodeHash
    digest.result match
      case ExecutionResult.Ok(out) => out.length should be > 0
      case other                   => fail(s"expected Ok, got $other")
    digest.refineLoad.gasUsed.toLong should be > 0L

    // Context and core carried through.
    report.context shouldBe wp.context
    report.coreIndex.toInt shouldBe 1
  }

  test("bundle round-trips through encode/decode") {
    assume(ErasureCoding.isAvailable)
    val wp = workPackageWith(exportCount = 0)
    val computed = compute(wp, accountsWith(haltEcho)).toOption.get

    val decoded = WorkPackageBundle.decode(computed.bundleBytes)
    decoded.isRight shouldBe true
    val bundle = decoded.toOption.get
    RefineFetch.workPackageHash(bundle.workPackage) shouldBe
      RefineFetch.workPackageHash(wp)
    bundle.extrinsicData.map(_.size) shouldBe IndexedSeq(0)
    bundle.importSegments.map(_.size) shouldBe IndexedSeq(0)
  }

  test("a declared-but-not-produced export count yields BadExports with zero segments") {
    assume(ErasureCoding.isAvailable)
    // Service halts without exporting, but the item declares 2 exports.
    val wp = workPackageWith(exportCount = 2)
    val computed = compute(wp, accountsWith(haltEcho)).toOption.get

    computed.report.results.head.result shouldBe ExecutionResult.BadExports
    // Zero segments substituted and committed.
    computed.exportedSegments.size shouldBe 2
    computed.exportedSegments.foreach { seg =>
      seg.length shouldBe Csegmentsize.toInt
      seg.forall(_ == 0) shouldBe true
    }
    computed.report.packageSpec.exportsCount.toInt shouldBe 2
    computed.report.packageSpec.exportsRoot.bytes.toArray should not be
      BinaryMerkle.ZeroHash
  }

  // trap (opcode 0): the item panics without exporting.
  private val trapAtOnce = preimageOf(Array[Byte](0), Array[Byte](1))

  test("a Refine error is reported as itself, ahead of the export-count check") {
    assume(ErasureCoding.isAvailable)
    val accounts = accountsWith(trapAtOnce)
    val declared = compute(workPackageWith(exportCount = 1, serviceCode = trapAtOnce), accounts).toOption.get
    declared.report.results.head.result shouldBe ExecutionResult.Panic
    declared.exportedSegments.size shouldBe 1
    declared.exportedSegments.head.forall(_ == 0) shouldBe true
    val none = workPackageWith(exportCount = 0, serviceCode = trapAtOnce)
    compute(none, accounts).toOption.get.report.results.head.result shouldBe ExecutionResult.Panic
  }

  test("a service that exports its declared segment count reports Ok with real exports") {
    assume(ErasureCoding.isAvailable)
    val wp = workPackageWith(exportCount = 1, serviceCode = exportThenHalt)
    val accounts = new TwoServiceLookup(
      Map(
        5L -> Map(authCodeHash -> haltEcho),
        42L -> Map(serviceCodeHash -> exportThenHalt)
      )
    )
    val computed = compute(wp, accounts).toOption.get

    computed.report.results.head.result match
      case ExecutionResult.Ok(_) => ()
      case other                 => fail(s"expected Ok, got $other")
    computed.exportedSegments.size shouldBe 1
    // The export is the zero-padded refine argument buffer — not all zeros.
    computed.exportedSegments.head.exists(_ != 0) shouldBe true
    computed.pagedProofs.size shouldBe 1
    computed.pagedProofs.head.length shouldBe Csegmentsize.toInt
  }

  test("GP Ξ: a segment-root lookup naming a package the items do not import by hash (⊞) is an error") {
    val extra = Map(Hash(Array.fill[Byte](32)(7)) -> Hash(Array.fill[Byte](32)(8)))
    compute(workPackageWith(exportCount = 0), accountsWith(haltEcho), lookup = extra).left.toOption.get shouldBe
      a[ComputeReportError.SegmentRootLookupMismatch]
  }

  test("GP Ξ: a package importing by hash (⊞) needs that package in the segment-root lookup") {
    val imported = Hash(Array.fill[Byte](32)(9))
    val base = workPackageWith(exportCount = 0)
    val wp = base.copy(items = base.items.map(_.copy(importSegments = List(WorkItemImportSegment(imported, UShort(0x8000))))))
    compute(wp, accountsWith(haltEcho)).left.toOption.get shouldBe a[ComputeReportError.SegmentRootLookupMismatch]
  }

  test("is-authorized runs on its own, and a report computed from its result does not run it again") {
    val wp = workPackageWith(exportCount = 0)
    val cr = new ComputeReport(config)
    val auth = cr.authorize(wp, 1, accountsWith(haltEcho)).toOption.get
    val serviceOnly = new TwoServiceLookup(Map(42L -> Map(serviceCodeHash -> haltEcho)))
    cr.authorize(wp, 1, serviceOnly).left.toOption.get shouldBe a[ComputeReportError.AuthorizationFailed]
    val computed = cr.compute(
      wp, 1, Map.empty, config.validatorCount, IndexedSeq(IndexedSeq.empty), IndexedSeq(IndexedSeq.empty), IndexedSeq(IndexedSeq.empty),
      serviceOnly, authorized = Some(auth)
    )
    computed.toOption.get.report.authGasUsed.toLong shouldBe auth.gasUsed
  }

  test("is-authorized and refine reserve from the in-core memory budget, never the one block import uses") {
    import io.forge.jam.pvm.memory.InstanceMemoryBudget
    InstanceMemoryBudget.global.resetPeak()
    InstanceMemoryBudget.inCore.resetPeak()
    compute(workPackageWith(exportCount = 0), accountsWith(haltEcho)).isRight shouldBe true
    InstanceMemoryBudget.inCore.peakBytes should be > 0L
    InstanceMemoryBudget.global.peakBytes shouldBe 0L
  }

  private val hostCallLoop = preimageOf(Array[Byte](10, 0, 40, 0xfe.toByte), Array[Byte](5))

  test("a refine past its wall-clock deadline is abandoned at its next host call, not reported") {
    val wp = workPackageWith(exportCount = 0)
    compute(wp, accountsWith(hostCallLoop)).toOption.get.report.results.head.result shouldBe ExecutionResult.OOG
    intercept[ComputeReport.DeadlinePassed] {
      new ComputeReport(config).compute(
        wp, 1, Map.empty, config.validatorCount, IndexedSeq(IndexedSeq.empty), IndexedSeq(IndexedSeq.empty), IndexedSeq(IndexedSeq.empty),
        accountsWith(hostCallLoop), deadlineMillis = Some(0L)
      )
    }
  }

  test("fails with AuthorizationFailed when the auth code is unavailable") {
    val wp = workPackageWith(exportCount = 0)
    val noAuth = new TwoServiceLookup(
      Map(42L -> Map(serviceCodeHash -> haltEcho))
    )
    compute(wp, noAuth) match
      case Left(ComputeReportError.AuthorizationFailed(ExecutionResult.BadCode)) => ()
      case other => fail(s"expected AuthorizationFailed(BadCode), got $other")
  }

  test("erasure root changes when the bundle changes") {
    assume(ErasureCoding.isAvailable)
    val wp1 = workPackageWith(exportCount = 0)
    val r1 = compute(wp1, accountsWith(haltEcho)).toOption.get

    val wp2 = wp1.copy(authorization = JamBytes(Array[Byte](0x0b)))
    val r2 = compute(wp2, accountsWith(haltEcho)).toOption.get

    r1.report.packageSpec.erasureRoot should not be r2.report.packageSpec.erasureRoot
  }

  test("the availability specifier codes for the erasure-shard count given, not the configured validator count") {
    assume(ErasureCoding.isAvailable)
    val wp = workPackageWith(exportCount = 1, serviceCode = exportThenHalt)
    val accounts = new TwoServiceLookup(
      Map(
        5L -> Map(authCodeHash -> haltEcho),
        42L -> Map(serviceCodeHash -> exportThenHalt)
      )
    )
    val computed = compute(wp, accounts, erasureShards = 9).toOption.get
    val spec = computed.report.packageSpec
    spec.erasureShards.toInt shouldBe 9
    spec.erasureRoot shouldBe
      AvailabilitySpecifier.build(spec.hash, computed.bundleBytes, computed.exportedSegments, 9).toOption.get.erasureRoot
    spec.erasureRoot should not be compute(wp, accounts).toOption.get.report.packageSpec.erasureRoot
  }
