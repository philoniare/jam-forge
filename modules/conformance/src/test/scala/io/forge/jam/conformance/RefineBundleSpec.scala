package io.forge.jam.conformance

import io.forge.jam.core.{ChainConfig, Hashing, JamBytes}
import io.forge.jam.core.codec.JamCodecs
import io.forge.jam.core.constants.Csegmentsize
import io.forge.jam.core.merkle.BinaryMerkle
import io.forge.jam.core.primitives.{Gas, Hash, ServiceId, Timeslot}
import io.forge.jam.core.types.context.Context
import io.forge.jam.core.types.work.ExecutionResult
import io.forge.jam.core.types.workitem.{WorkItem, WorkItemExtrinsic, WorkItemImportSegment}
import io.forge.jam.core.types.workpackage.{SegmentRootLookup, WorkPackage, WorkReport}
import io.forge.jam.crypto.ErasureCoding
import io.forge.jam.protocol.state.StateKey
import io.forge.jam.protocol.refine.{AvailabilitySpecifier, ComputeReport, RawStateHistoricalLookup, RefineFetch}
import io.forge.jam.protocol.state.{KeyValue, RawState}
import io.forge.jam.conformance.ConformanceCodecs.encode
import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import spire.math.{UByte, UInt, UShort}

class RefineBundleSpec extends AnyFunSuite with Matchers:

  private val config = ChainConfig.TINY

  private def deblob(code: Array[Byte], bitmask: Array[Byte]): Array[Byte] =
    Array[Byte](0, 0, code.length.toByte) ++ code ++ bitmask

  private def jamBlob(pvmBlob: Array[Byte]): Array[Byte] =
    val n = pvmBlob.length
    new Array[Byte](11) ++ Array[Byte](n.toByte, (n >> 8).toByte, (n >> 16).toByte, (n >> 24).toByte) ++ pvmBlob

  private def preimageOf(code: Array[Byte], bitmask: Array[Byte]): Array[Byte] =
    Array[Byte](0) ++ jamBlob(deblob(code, bitmask))

  private val haltEcho = preimageOf(Array[Byte](50, 0), Array[Byte](1))
  private val trap = preimageOf(Array[Byte](0), Array[Byte](1))

  private val authService = 5L
  private val workService = 42L
  private val lookupAnchorSlot = 100L

  private def stateWith(codes: Map[Long, Array[Byte]], availableFrom: Long = 0L): RawState =
    val keyvals = codes.toList.flatMap { (service, code) =>
      val h = JamBytes(Hashing.blake2b256(code).bytes.toArray)
      val info = JamCodecs.encodeCompactInteger(1L) ++ JamCodecs.encodeU32LE(UInt(availableFrom.toInt))
      List(
        KeyValue(StateKey.computeServiceAccountKey(service), JamBytes(new Array[Byte](89))),
        KeyValue(StateKey.computeServiceDataStateKey(service, 0xfffffffeL, h), JamBytes(code)),
        KeyValue(StateKey.computePreimageInfoStateKey(service, code.length.toLong, h), JamBytes(info))
      )
    }
    RawState(Hash.zero, keyvals)

  private def defaultState = stateWith(Map(authService -> haltEcho, workService -> haltEcho))

  private def workPackage(
      serviceCode: Array[Byte] = haltEcho,
      extrinsics: List[Array[Byte]] = Nil,
      imports: List[WorkItemImportSegment] = Nil
  ): WorkPackage =
    WorkPackage(
      authCodeHost = ServiceId(authService.toInt),
      authCodeHash = Hashing.blake2b256(haltEcho),
      context = Context(
        anchor = Hash(Array.fill[Byte](32)(1)),
        anchorSlot = Timeslot(0),
        stateRoot = Hash(Array.fill[Byte](32)(2)),
        beefyRoot = Hash(Array.fill[Byte](32)(3)),
        lookupAnchor = Hash(Array.fill[Byte](32)(4)),
        lookupAnchorSlot = Timeslot(lookupAnchorSlot.toInt),
        lookupAnchorStateRoot = Hash.zero,
        prerequisites = List.empty
      ),
      authorization = JamBytes(Array[Byte](0x0a)),
      authorizerConfig = JamBytes(Array[Byte](0x0d)),
      items = List(
        WorkItem(
          service = ServiceId(workService.toInt),
          codeHash = Hashing.blake2b256(serviceCode),
          payload = JamBytes(Array[Byte](0x11, 0x22)),
          refineGasLimit = Gas(1_000_000L),
          accumulateGasLimit = Gas(10_000L),
          importSegments = imports,
          extrinsic = extrinsics.map(x => WorkItemExtrinsic(Hashing.blake2b256(x), UInt(x.length))),
          exportCount = UShort(0)
        )
      )
    )

  private def request(
      wp: WorkPackage,
      extrinsics: List[Array[Byte]] = Nil,
      segments: List[Array[Byte]] = Nil,
      paths: List[List[Hash]] = Nil,
      lookup: List[SegmentRootLookup] = Nil,
      erasureShards: Int = config.validatorCount
  ): RefineBundle =
    RefineBundle(
      coreIndex = 1,
      segmentRootLookup = lookup,
      erasureShards = erasureShards,
      bundle = BundleParts(wp, extrinsics.map(JamBytes(_)), segments.map(JamBytes(_)), paths)
    )

  private def segment(i: Int): Array[Byte] = Array.fill[Byte](Csegmentsize.toInt)(i.toByte)

  private val exported = (0 until 3).map(segment)
  private val exportedRoot = AvailabilitySpecifier.segmentsRoot(exported)
  private def pathTo(n: Int): List[Hash] = BinaryMerkle.justifySubPath(exported, 0, n).map(Hash(_))

  private def session(state: RawState = defaultState, features: Int = Features.ALL_M1 | Features.REFINE) =
    val store = new StateStore(config)
    val handler = new ProtocolHandler(store, FileLogger.noop, config, features)
    handler.handleMessage(
      ProtocolMessage.PeerInfoMsg(
        PeerInfo(UByte(1), UInt(Features.ALL_M1 | Features.REFINE), Version.JAM_VERSION, Version.JAM_VERSION, "fuzzer")
      ),
      0
    )
    store.initialize(Hash(Array.fill[Byte](32)(9)), state, Nil)
    handler

  private def refine(r: RefineBundle, state: RawState = defaultState): ProtocolMessage =
    session(state).handleMessage(ProtocolMessage.RefineBundleMsg(r), 0)

  private def reportOf(msg: ProtocolMessage): WorkReport = msg match
    case ProtocolMessage.WorkReportMsg(report) => report
    case other                                 => fail(s"expected a WorkReport, got $other")

  private def roundTrip(msg: ProtocolMessage): (Array[Byte], ProtocolMessage) =
    val bytes = ProtocolMessage.encodeMessage(msg, config)
    val (decoded, used) = ProtocolMessage.decodeMessage(bytes, 0, config)
    used shouldBe bytes.length
    (bytes.toArray, decoded)

  test("RefineBundle encodes in fuzz-v1.asn field order with tag 6") {
    val wp = workPackage(extrinsics = List(Array[Byte](7, 7, 7)))
    val lookup = List(SegmentRootLookup(Hash(Array.fill[Byte](32)(0x33)), exportedRoot))
    val r = request(wp, List(Array[Byte](7, 7, 7)), List(exported(1)), List(pathTo(1)), lookup, erasureShards = 9)
    val (bytes, decoded) = roundTrip(ProtocolMessage.RefineBundleMsg(r))

    val wpBytes = summon[io.forge.jam.core.codec.Codec[WorkPackage]].encodeJam(wp).toArray
    val expected =
      Array[Byte](6) ++
        Array[Byte](1, 0) ++
        Array[Byte](1) ++ lookup.head.workPackageHash.bytes.toArray ++ exportedRoot.bytes.toArray ++
        Array[Byte](9, 0) ++
        wpBytes ++
        Array[Byte](1, 3, 7, 7, 7) ++
        Array[Byte](1) ++ exported(1) ++
        Array[Byte](1, pathTo(1).length.toByte) ++ pathTo(1).flatMap(_.bytes.toArray)
    bytes shouldBe expected
    decoded match
      case ProtocolMessage.RefineBundleMsg(d) =>
        d.coreIndex shouldBe 1
        d.erasureShards shouldBe 9
        d.segmentRootLookup shouldBe lookup
        d.bundle.importSegments.map(_.toArray.toSeq) shouldBe List(exported(1).toSeq)
        d.bundle.justifications shouldBe List(pathTo(1))
      case other => fail(s"decoded $other")
  }

  test("WorkReport reply is tag 7 followed by the GP work-report encoding") {
    assume(ErasureCoding.isAvailable)
    val report = reportOf(refine(request(workPackage())))
    val (bytes, decoded) = roundTrip(ProtocolMessage.WorkReportMsg(report))
    bytes.head shouldBe 7.toByte
    bytes.tail shouldBe report.encode.toArray
    reportOf(decoded) shouldBe report
  }

  test("refine is negotiated only when both sides list feature-refine") {
    val store = new StateStore(config)
    val handler = new ProtocolHandler(store, FileLogger.noop, config)
    val reply = handler.handleMessage(
      ProtocolMessage.PeerInfoMsg(
        PeerInfo(UByte(1), UInt(Features.ALL_M1 | Features.REFINE), Version.JAM_VERSION, Version.JAM_VERSION, "f")
      ),
      0
    )
    reply match
      case ProtocolMessage.PeerInfoMsg(info) => (info.fuzzFeatures.signed & Features.REFINE) shouldBe 0
      case other                             => fail(s"got $other")
    store.initialize(Hash.zero, defaultState, Nil)
    an[IllegalArgumentException] should be thrownBy
      handler.handleMessage(ProtocolMessage.RefineBundleMsg(request(workPackage())), 0)
    Features.advertised(_ => None) shouldBe Features.ALL_M1
    Features.advertised(Map("JAM_FUZZ_REFINE" -> "1").get) shouldBe (Features.ALL_M1 | Features.REFINE)
  }

  test("GP: the target's report equals Xi(p, c, l, v) on the latest state") {
    assume(ErasureCoding.isAvailable)
    val x = Array[Byte](1, 2, 3, 4)
    val wp = workPackage(extrinsics = List(x))
    val report = reportOf(refine(request(wp, extrinsics = List(x))))

    val direct = new ComputeReport(config)
      .compute(
        workPackage = wp,
        coreIndex = 1,
        segmentRootLookup = Map.empty,
        erasureShards = config.validatorCount,
        importSegments = IndexedSeq(IndexedSeq.empty),
        extrinsicData = IndexedSeq(IndexedSeq(x)),
        justifications = IndexedSeq(IndexedSeq.empty),
        accounts = RawStateHistoricalLookup.of(defaultState.keyvals)
      )
      .toOption
      .get
      .report
    report shouldBe direct
    report.packageSpec.hash shouldBe RefineFetch.workPackageHash(wp)
    report.coreIndex.toInt shouldBe 1
    report.authOutput.toArray shouldBe Array[Byte](1, 0)
    report.results.head.result shouldBe a[ExecutionResult.Ok]
  }

  test("GP: the assurer set size v sets the erasure shards and the erasure-root") {
    assume(ErasureCoding.isAvailable)
    val wp = workPackage()
    val six = reportOf(refine(request(wp, erasureShards = 6)))
    val nine = reportOf(refine(request(wp, erasureShards = 9)))
    six.packageSpec.erasureShards.toInt shouldBe 6
    nine.packageSpec.erasureShards.toInt shouldBe 9
    six.packageSpec.erasureRoot should not be nine.packageSpec.erasureRoot
    six.packageSpec.length shouldBe nine.packageSpec.length
  }

  test("GP: a work-item that panics in refine is part of the report, not an error") {
    assume(ErasureCoding.isAvailable)
    val state = stateWith(Map(authService -> haltEcho, workService -> trap))
    val report = reportOf(refine(request(workPackage(serviceCode = trap)), state))
    report.results.head.result shouldBe ExecutionResult.Panic
  }

  test("GP: no report when Is-Authorized fails (authorizer code not available at the lookup anchor)") {
    val state = stateWith(Map(authService -> haltEcho, workService -> haltEcho), availableFrom = lookupAnchorSlot + 1)
    refine(request(workPackage()), state) shouldBe a[ProtocolMessage.ErrorMsg]
  }

  test("GP: extrinsic data must match the work-item references") {
    val wp = workPackage(extrinsics = List(Array[Byte](1, 2, 3)))
    refine(request(wp, extrinsics = List(Array[Byte](1, 2, 4)))) shouldBe a[ProtocolMessage.ErrorMsg]
    refine(request(wp)) shouldBe a[ProtocolMessage.ErrorMsg]
  }

  test("GP: import segments are checked against their justification and segments-root") {
    assume(ErasureCoding.isAvailable)
    val direct = WorkItemImportSegment(exportedRoot, UShort(2))
    val wp = workPackage(imports = List(direct))
    reportOf(refine(request(wp, segments = List(exported(2)), paths = List(pathTo(2)))))
    refine(request(wp, segments = List(exported(1)), paths = List(pathTo(2)))) shouldBe a[ProtocolMessage.ErrorMsg]
    refine(request(wp, segments = List(exported(2)), paths = List(pathTo(1)))) shouldBe a[ProtocolMessage.ErrorMsg]
  }

  test("GP: an h-boxplus import resolves through l, whose keys must be exactly the imported package hashes") {
    assume(ErasureCoding.isAvailable)
    val packageHash = Hash(Array.fill[Byte](32)(0x44))
    val byPackage = WorkItemImportSegment(packageHash, UShort(0 | (1 << 15)))
    val wp = workPackage(imports = List(byPackage))
    val l = List(SegmentRootLookup(packageHash, exportedRoot))
    val report = reportOf(refine(request(wp, segments = List(exported(0)), paths = List(pathTo(0)), lookup = l)))
    report.segmentRootLookup shouldBe l

    refine(request(wp, segments = List(exported(0)), paths = List(pathTo(0)))) shouldBe a[ProtocolMessage.ErrorMsg]
    val extra = l :+ SegmentRootLookup(Hash(Array.fill[Byte](32)(0x55)), exportedRoot)
    refine(request(wp, segments = List(exported(0)), paths = List(pathTo(0)), lookup = extra)) shouldBe
      a[ProtocolMessage.ErrorMsg]
    val wrong = List(SegmentRootLookup(packageHash, Hash(Array.fill[Byte](32)(0x66))))
    refine(request(wp, segments = List(exported(0)), paths = List(pathTo(0)), lookup = wrong)) shouldBe
      a[ProtocolMessage.ErrorMsg]
  }

  test("refine reads the posterior state of the last imported block") {
    assume(ErasureCoding.isAvailable)
    val store = new StateStore(config)
    val handler = new ProtocolHandler(store, FileLogger.noop, config, Features.ALL_M1 | Features.REFINE)
    handler.handleMessage(
      ProtocolMessage.PeerInfoMsg(
        PeerInfo(UByte(1), UInt(Features.REFINE), Version.JAM_VERSION, Version.JAM_VERSION, "f")
      ),
      0
    )
    store.initialize(Hash.zero, RawState(Hash.zero, Nil), Nil)
    handler.handleMessage(ProtocolMessage.RefineBundleMsg(request(workPackage())), 0) shouldBe
      a[ProtocolMessage.ErrorMsg]
    store.store(Hash(Array.fill[Byte](32)(1)), defaultState, parent = Some((Hash.zero, Timeslot(1))))
    reportOf(handler.handleMessage(ProtocolMessage.RefineBundleMsg(request(workPackage())), 0))
  }
