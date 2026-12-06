package io.forge.jam.protocol.accumulation

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import io.forge.jam.core.{ChainConfig, JamBytes, constants}
import io.forge.jam.core.primitives.{Hash, ServiceId, Timeslot, Gas, CoreIndex}
import io.forge.jam.core.types.workpackage.WorkReport
import io.forge.jam.core.types.work.{ExecutionResult, PackageSpec}
import io.forge.jam.core.types.workresult.{WorkResult, RefineLoad}
import io.forge.jam.core.types.context.Context
import io.forge.jam.pvm.ExecutionMode
import io.forge.jam.protocol.state.ServiceStorageView
import spire.math.{UInt, UShort}

import scala.collection.mutable

class AccumulationGasAccountingSpec extends AnyFunSuite with Matchers:

  private val config: ChainConfig = ChainConfig.TINY

  private def hashOf(b: Int): Hash = Hash(Array.fill(32)(b.toByte))

  private def memo: JamBytes = JamBytes(new Array[Byte](constants.Cmemosize))

  private def buildWorkReport(
      serviceId: Long,
      accumulateGas: Long,
      packageTag: Int
  ): WorkReport =
    WorkReport(
      packageSpec = PackageSpec(
        hash = hashOf(packageTag),
        length = UInt(1000),
        erasureRoot = hashOf(0x02),
        erasureShards = UShort(0),
        exportsRoot = hashOf(0x03),
        exportsCount = UShort(1)
      ),
      context = Context(
        anchor = hashOf(0x04),
        anchorSlot = Timeslot(0),
        stateRoot = hashOf(0x05),
        beefyRoot = hashOf(0x06),
        lookupAnchor = hashOf(0x07),
        lookupAnchorSlot = Timeslot(1),
        lookupAnchorStateRoot = Hash.zero,
        prerequisites = List.empty
      ),
      coreIndex = CoreIndex(0),
      authorizerHash = hashOf(0x08),
      authGasUsed = Gas(0),
      authOutput = JamBytes(Array.emptyByteArray),
      segmentRootLookup = List.empty,
      results = List(
        WorkResult(
          serviceId = ServiceId(serviceId.toInt),
          codeHash = hashOf(0x09),
          payloadHash = hashOf(0x0a),
          accumulateGas = Gas(accumulateGas),
          result = ExecutionResult.Ok(JamBytes(Array.emptyByteArray)),
          refineLoad = RefineLoad(Gas(100), UShort(0), UShort(0), UInt(0), UShort(0))
        )
      )
    )

  private def emptyPartialState(
      accounts: Map[Long, ServiceAccount] = Map.empty
  ): PartialState =
    PartialState(
      accounts = accounts,
      stagingSet = mutable.ListBuffer.empty,
      authQueue = Vector.empty,
      manager = 0L,
      assigners = mutable.ListBuffer.empty,
      delegator = 0L,
      registrar = 0L,
      alwaysAccers = mutable.Map.empty
    )

  test("reserved transfer gas excludes a report that would otherwise fit") {
    val destService = 300L
    val reportServiceId = 400L

    val report = buildWorkReport(serviceId = reportServiceId, accumulateGas = 1000L, packageTag = 0x11)
    val transfer = DeferredTransfer(
      source = destService,
      destination = destService,
      amount = 0L,
      memo = memo,
      gasLimit = 500L
    )

    val executor = new AccumulationExecutor(config):
      override def executeService(
          partialState: PartialState,
          timeslot: Long,
          serviceId: Long,
          gasLimit: Long,
          entropy: JamBytes,
          operands: List[AccumulationOperand],
          executionMode: ExecutionMode,
          storageView: Option[ServiceStorageView]
      ): AccumulationOneResult =
        if serviceId == destService then
          AccumulationOneResult(partialState, List.empty, None, 500L, Set.empty)
        else AccumulationOneResult(partialState, List.empty, None, 0L, Set.empty)

    def run(gasLimit: Long): AccumulationTransition.OuterAccumulationResult =
      AccumulationTransition.outerAccumulate(
        partialState = emptyPartialState(),
        transfers = List(transfer),
        workReports = List(report),
        alwaysAccers = Map.empty,
        gasLimit = gasLimit,
        timeslot = 1000L,
        entropy = JamBytes.zeros(32),
        executor = executor,
        config = config
      )

    run(gasLimit = 1499L).reportsAccumulated shouldBe 0
    run(gasLimit = 1500L).reportsAccumulated shouldBe 1
  }

  test("recursion: next gasLimit sums accpar's OUTPUT transfers, not the caller's input transfers") {
    val sx = 10L
    val sy = 20L

    val report1 = buildWorkReport(serviceId = sx, accumulateGas = 100L, packageTag = 0x21)
    val markerReport = buildWorkReport(serviceId = sy, accumulateGas = 1500L, packageTag = 0x22)

    val inputTransfer = DeferredTransfer(
      source = 1L,
      destination = sx,
      amount = 0L,
      memo = memo,
      gasLimit = 1000L
    )
    val outputTransfer = DeferredTransfer(
      source = sx,
      destination = sy,
      amount = 0L,
      memo = memo,
      gasLimit = 50L
    )

    val executor = new AccumulationExecutor(config):
      override def executeService(
          partialState: PartialState,
          timeslot: Long,
          serviceId: Long,
          gasLimit: Long,
          entropy: JamBytes,
          operands: List[AccumulationOperand],
          executionMode: ExecutionMode,
          storageView: Option[ServiceStorageView]
      ): AccumulationOneResult =
        if serviceId == sx then
          AccumulationOneResult(partialState, List(outputTransfer), None, 80L, Set.empty)
        else AccumulationOneResult(partialState, List.empty, None, 0L, Set.empty)

    val result = AccumulationTransition.outerAccumulate(
      partialState = emptyPartialState(),
      transfers = List(inputTransfer),
      workReports = List(report1, markerReport),
      alwaysAccers = Map.empty,
      gasLimit = 1150L,
      timeslot = 1000L,
      entropy = JamBytes.zeros(32),
      executor = executor,
      config = config
    )

    result.reportsAccumulated shouldBe 1
  }

  private def runWithAllowances(allowances: Map[Long, Long], gasLimit: BigInt): (Int, Map[Long, Long]) =
    val budgets = mutable.Map.empty[Long, Long]
    val executor = new AccumulationExecutor(config):
      override def executeService(
          partialState: PartialState,
          timeslot: Long,
          serviceId: Long,
          gasLimit: Long,
          entropy: JamBytes,
          operands: List[AccumulationOperand],
          executionMode: ExecutionMode,
          storageView: Option[ServiceStorageView]
      ): AccumulationOneResult =
        budgets(serviceId) = gasLimit
        val spent = if allowances.contains(serviceId) then gasLimit else 0L
        AccumulationOneResult(partialState, List.empty, None, spent, Set.empty)
    val result = AccumulationTransition.outerAccumulate(
      partialState = emptyPartialState(),
      transfers = List.empty,
      workReports = List(buildWorkReport(serviceId = 400L, accumulateGas = 1000L, packageTag = 0x31)),
      alwaysAccers = allowances,
      gasLimit = gasLimit,
      timeslot = 1000L,
      entropy = JamBytes.zeros(32),
      executor = executor,
      config = config
    )
    (result.reportsAccumulated, budgets.toMap)

  test("an always-accumulate allowance of 2^63 or more counts as the unsigned amount it is") {
    val allowance = BigInt(2).pow(64) - 1
    val asLong = -1L // the same 64 bits

    val (taken, budgets) = runWithAllowances(Map(7L -> asLong), allowance + 1000)
    taken shouldBe 1
    budgets(7L) shouldBe asLong
    budgets(400L) shouldBe 1000L
  }

  test("allowances that sum past 2^63 do not wrap") {
    val each = 3L << 61 // 0.75 * 2^63, so two of them pass 2^63
    val both = BigInt(each) * 2

    runWithAllowances(Map(7L -> each, 8L -> each), both + 999)._1 shouldBe 0
    val (taken, budgets) = runWithAllowances(Map(7L -> each, 8L -> each), both + 1000)
    taken shouldBe 1
    budgets(7L) shouldBe each
    budgets(8L) shouldBe each
  }

  test("a service without code is credited a transfer of 2^63 or more") {
    val dest = 300L
    val info = io.forge.jam.core.types.service.ServiceInfo(
      version = 0,
      codeHash = hashOf(0x55),
      balance = 5L,
      minItemGas = 0L,
      minMemoGas = 0L,
      bytesUsed = 0L,
      depositOffset = 0L,
      items = 0,
      creationSlot = 0L,
      lastAccumulationSlot = 0L,
      parentService = 0L
    )
    val account = ServiceAccount(info, Map.empty, Map.empty, Map.empty, 0L)
    def credit(amounts: Long*): Long =
      val operands = amounts.toList.map(a => AccumulationOperand.Transfer(DeferredTransfer(1L, dest, a, memo, 0L)))
      new AccumulationExecutor(config)
        .executeService(emptyPartialState(Map(dest -> account)), 1000L, dest, 0L, JamBytes.zeros(32), operands)
        .postState
        .accounts(dest)
        .info
        .balance

    credit(Long.MinValue) shouldBe (5L + Long.MinValue)
    credit(1L << 62, 1L << 62) shouldBe (5L + Long.MinValue)
    credit(7L) shouldBe 12L
  }

  test("gas reports the remaining gas as the unsigned amount it is when the budget is 2^63 or more") {
    def le(v: Int, n: Int): Array[Byte] = Array.tabulate(n)(i => (v >>> (8 * i)).toByte)
    val code = Array.fill[Byte](5)(0) ++ Array[Byte](
      0x0a, 0x00,
      0x7b, 0x17, 0xe0.toByte,
      0x95.toByte, 0x17, 0xe0.toByte,
      0x33, 0x08, 0x20,
      0x32, 0x00
    )
    val bitmask = Array[Byte](0xbf.toByte, 0x24, 0x01)
    val pvm = Array[Byte](0, 0, code.length.toByte) ++ code ++ bitmask
    val preimage = JamBytes(Array[Byte](0) ++ le(0, 3) ++ le(0, 3) ++ le(0, 2) ++ le(4096, 3) ++ le(pvm.length, 4) ++ pvm)
    val codeHash = io.forge.jam.core.Hashing.blake2b256(preimage.toArray)
    val info = io.forge.jam.core.types.service.ServiceInfo(
      version = 0,
      codeHash = codeHash,
      balance = 1000L,
      minItemGas = 0L,
      minMemoGas = 0L,
      bytesUsed = 0L,
      depositOffset = 0L,
      items = 0,
      creationSlot = 0L,
      lastAccumulationSlot = 0L,
      parentService = 0L
    )
    val s = 300L
    val account = ServiceAccount(info, Map.empty, Map(codeHash -> preimage), Map.empty, 0L)
    def gasSeen(budget: Long): BigInt =
      val out = new AccumulationExecutor(config)
        .executeService(emptyPartialState(Map(s -> account)), 1000L, s, budget, JamBytes.zeros(32), Nil)
        .yieldHash
        .getOrElse(fail("no output"))
        .toArray
      BigInt(1, out.take(8).reverse)

    val small = gasSeen(1_000_000L)
    small should (be > BigInt(0) and be < BigInt(1_000_000L))
    gasSeen(Long.MinValue + 1_000_000L) shouldBe (BigInt(1) << 63) + small
    gasSeen(-1L) shouldBe (BigInt(1) << 64) - 1 - (1_000_000L - small)
  }
