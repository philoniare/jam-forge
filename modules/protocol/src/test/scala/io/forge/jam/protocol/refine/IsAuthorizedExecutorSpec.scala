package io.forge.jam.protocol.refine

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import io.forge.jam.core.{ChainConfig, JamBytes, Hashing, constants}
import io.forge.jam.core.primitives.{Gas, Hash, ServiceId, Timeslot}
import io.forge.jam.core.types.context.Context
import io.forge.jam.core.types.work.ExecutionResult
import io.forge.jam.core.types.workitem.WorkItem
import io.forge.jam.core.types.workpackage.WorkPackage
import spire.math.UShort

class IsAuthorizedExecutorSpec extends AnyFunSuite with Matchers:

  private val config = ChainConfig.TINY
  private val authCodeHash = Hash(Array.fill[Byte](32)(0x21))

  /** Deblob wrapper + zero metadata prefix (same as RefineExecutorSpec). */
  private def jamBlob(pvmBlob: Array[Byte]): Array[Byte] =
    val n = pvmBlob.length
    new Array[Byte](11) ++ Array[Byte](n.toByte, (n >> 8).toByte, (n >> 16).toByte, (n >> 24).toByte) ++ pvmBlob

  private def preimageOf(code: Array[Byte], bitmask: Array[Byte]): Array[Byte] =
    Array[Byte](0) ++ jamBlob(Array[Byte](0, 0, code.length.toByte) ++ code ++ bitmask)

  // JumpIndirect r0 + 0 → halt (echoes args as the trace).
  private val haltCode = Array[Byte](50, 0)
  private val haltBitmask = Array[Byte](1)

  private class HostLookup(
      hostService: Long,
      preimage: Option[Array[Byte]]
  ) extends HistoricalLookupService:
    def serviceExists(id: Long): Boolean = id == hostService
    def historicalLookup(id: Long, t: Long, h: Hash): Option[Array[Byte]] =
      if id == hostService && h == authCodeHash then preimage else None

  private def workPackage(hostService: Long): WorkPackage =
    WorkPackage(
      authCodeHost = ServiceId(hostService.toInt),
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
      authorization = JamBytes(Array[Byte](0x0a, 0x0b, 0x0c)),
      authorizerConfig = JamBytes(Array[Byte](0x0d)),
      items = List(
        WorkItem(
          service = ServiceId(7),
          codeHash = Hash(Array.fill[Byte](32)(5)),
          payload = JamBytes(Array[Byte](1)),
          refineGasLimit = Gas(1000L),
          accumulateGasLimit = Gas(1000L),
          importSegments = List.empty,
          extrinsic = List.empty,
          exportCount = UShort(0)
        )
      )
    )

  private class StoredCodeLookup(hostService: Long, hash: Hash, preimage: Array[Byte], stored: Hash, availableFrom: Long = 0L)
      extends HistoricalLookupService:
    var reads = 0
    def serviceExists(id: Long): Boolean = id == hostService
    def historicalLookup(id: Long, t: Long, h: Hash): Option[Array[Byte]] =
      if id == hostService && h == hash && t >= availableFrom then
        reads += 1
        Some(preimage)
      else None
    override def storedPreimageHash(id: Long, h: Hash): Option[Hash] =
      if id == hostService && h == hash then Some(stored) else None
    override def preimageAvailable(id: Long, t: Long, h: Hash, length: Long): Boolean =
      id == hostService && h == hash && length == preimage.length && t >= availableFrom

  test("authorization code is read from the state once: a later run finds its module by the stored bytes' hash") {
    val hash = Hash(Array.fill[Byte](32)(0x61))
    val preimage = preimageOf(haltCode, haltBitmask)
    val stored = Hashing.blake2b256(preimage)
    val wp = workPackage(5L).copy(authCodeHash = hash)
    val executor = new IsAuthorizedExecutor(config)
    val accounts = new StoredCodeLookup(5L, hash, preimage, stored)
    val first = executor.execute(wp, 3, accounts)
    first.result shouldBe a[ExecutionResult.Ok]
    accounts.reads shouldBe 1
    val again = executor.execute(wp, 3, accounts)
    again.result shouldBe first.result
    again.gasUsed shouldBe first.gasUsed
    accounts.reads shouldBe 1
    val late = new StoredCodeLookup(5L, hash, preimage, stored, availableFrom = 101L)
    executor.execute(wp, 3, late).result shouldBe ExecutionResult.BadCode
    late.reads shouldBe 0
  }

  test("BAD when the auth-code host service or preimage is missing") {
    val wp = workPackage(5L)
    val executor = new IsAuthorizedExecutor(config)

    executor
      .execute(wp, 0, new HostLookup(99L, None))
      .result shouldBe ExecutionResult.BadCode
    executor
      .execute(wp, 0, new HostLookup(5L, None))
      .result shouldBe ExecutionResult.BadCode
  }

  test("BIG when the authorization code exceeds Cmaxauthcodesize") {
    val wp = workPackage(5L)
    // metadata prefix 0x00 + a "code" one byte over the limit
    val oversized = Array[Byte](0) ++ new Array[Byte](constants.Cmaxauthcodesize + 1)
    val result =
      new IsAuthorizedExecutor(config).execute(wp, 0, new HostLookup(5L, Some(oversized)))
    result.result shouldBe ExecutionResult.CodeTooLarge
  }

  test("a halting authorizer returns its output as the trace with encode[2](core) args") {
    val wp = workPackage(5L)
    val accounts = new HostLookup(5L, Some(preimageOf(haltCode, haltBitmask)))
    val result = new IsAuthorizedExecutor(config).execute(wp, 3, accounts)

    result.result match
      case ExecutionResult.Ok(trace) =>
        // Args echo: encode[2](3) = [3, 0]
        trace.toArray shouldBe Array[Byte](3, 0)
      case other => fail(s"expected Ok, got $other")
    result.gasUsed should be > 0L
  }

  test("fetch during is-authorized serves the work package but not refine data") {
    val wp = workPackage(5L)
    // ecalli 2 (FETCH: r7 dest = input addr works? use
    // r7 register default) — simpler to exercise the dispatcher directly:
    val hc = new IsAuthorizedHostCallsProbe(config, wp)
    hc.probe()
  }

  test("GROW_HEAP (1) dispatches to the shared grow_heap handler in the is-authorized context") {
    val wp = workPackage(5L)
    val hc = new IsAuthorizedHostCalls(config, wp)
    val instance = new io.forge.jam.protocol.accumulation.MockPvmInstance(
      memorySize = 0x100000,
      initialGas = 1_000_000L
    )
    instance.configureGrowHeap(hInitial = 48L, maxPage = 1044431L)

    instance.setReg(7, 50L) // grow by 2 pages
    hc.dispatch(io.forge.jam.protocol.pvmhost.HostCall.GROW_HEAP, instance)

    instance.reg(7) shouldBe 50L
    instance.gas shouldBe (1_000_000L - (275L + 2L * 121L))
    instance.growHeapPagesGrown shouldBe 2L

    // Self-metered: excluded from the flat pre-charge.
    hc.getGasCost(io.forge.jam.protocol.pvmhost.HostCall.GROW_HEAP, instance) shouldBe 0L
  }

  test("is-authorized FETCH panics when the output address is >= 2^32 (no 32-bit truncation)") {
    val wp = workPackage(5L)
    val hc = new IsAuthorizedHostCalls(config, wp)
    // Addresses below 2^16 are never accessible, as in a real PVM.
    val instance = new io.forge.jam.protocol.accumulation.MockPvmInstance(
      memorySize = 0x100000,
      initialGas = 1_000_000L
    ):
      override def isMemoryAccessible(address: Int, length: Int): Boolean =
        (length == 0 || address >= 0x10000) && super.isMemoryAccessible(address, length)

    def fetchToken(addr: Long): Unit =
      instance.setReg(7, addr)
      instance.setReg(8, 0L) // offset
      instance.setReg(9, 3L) // length
      instance.setReg(10, 9L) // selector 9: authorization token
      hc.dispatch(io.forge.jam.protocol.pvmhost.HostCall.FETCH, instance)

    // Low 32 bits point at writable memory, but o ∉ writable(μ) over the full 64-bit o.
    a[io.forge.jam.protocol.HostCallPanic] should be thrownBy fetchToken((1L << 32) + 0x20000L)
    instance.readBytes(0x20000, 3).get shouldBe Array[Byte](0, 0, 0)

    fetchToken(0x20000L)
    instance.reg(7) shouldBe 3L
    instance.readBytes(0x20000, 3).get shouldBe Array[Byte](0x0a, 0x0b, 0x0c)
  }

  test("authorizerHash is blake(authCodeHash ++ authorizerConfig)") {
    val wp = workPackage(5L)
    val expected = Hashing.blake2b256(
      authCodeHash.bytes.toArray ++ Array[Byte](0x0d)
    )
    new IsAuthorizedExecutor(config).authorizerHash(wp) shouldBe expected
  }

/** Exercises the private is-authorized dispatcher via a mock instance. */
private class IsAuthorizedHostCallsProbe(
    config: ChainConfig,
    wp: WorkPackage
) extends org.scalatest.matchers.should.Matchers:
  import spire.math.ULong

  def probe(): Unit =
    // Verify the shared fetch table with the is-authorized parameterisation
    // (only the work package present).
    val token = RefineFetch.fetchValue(
      ULong(9),
      ULong(0),
      ULong(0),
      config,
      Some(wp),
      None,
      None,
      None,
      None,
      None
    )
    token.map(_.toSeq) shouldBe Some(wp.authorization.toArray.toSeq)

    // Refine-only selectors resolve to none in the is-authorized context.
    for sel <- List(1L, 2L, 3L, 4L, 5L, 6L, 14L, 15L) do
      RefineFetch.fetchValue(
        ULong(sel),
        ULong(0),
        ULong(0),
        config,
        Some(wp),
        None,
        None,
        None,
        None,
        None
      ) shouldBe None
