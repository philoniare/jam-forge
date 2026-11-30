package io.forge.jam.protocol.accumulation.hostcalls

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import org.scalatestplus.scalacheck.ScalaCheckPropertyChecks
import io.forge.jam.core.{ChainConfig, JamBytes}
import io.forge.jam.core.primitives.Hash
import io.forge.jam.core.types.service.ServiceInfo
import io.forge.jam.protocol.accumulation._
import io.forge.jam.protocol.pvmhost.*
import io.forge.jam.protocol.state.*

import scala.collection.mutable

/**
 * Base trait for all host call tests providing common fixtures and utilities.
 */
trait HostCallTestBase extends AnyFunSuite with Matchers with ScalaCheckPropertyChecks:

  protected val testConfig: ChainConfig = ChainConfig.TINY

  // Override default ScalaCheck configuration for faster tests
  implicit override val generatorDrivenConfig: PropertyCheckConfiguration =
    PropertyCheckConfiguration(minSuccessful = 30)

  // ===========================================================================
  // Test Fixtures
  // ===========================================================================

  protected def createTestServiceInfo(balance: Long): ServiceInfo =
    ServiceInfo(
      version = 0,
      codeHash = Hash(JamBytes.zeros(32).toArray),
      balance = balance,
      minItemGas = 10L,
      minMemoGas = 20L,
      bytesUsed = 100L,
      depositOffset = 0L,
      items = 5,
      creationSlot = 0L,
      lastAccumulationSlot = 0L,
      parentService = 0L
    )

  protected def createTestAccount(balance: Long): ServiceAccount =
    ServiceAccount(
      info = createTestServiceInfo(balance),
      storage = Map.empty,
      preimages = Map.empty,
      preimageRequests = Map.empty,
      lastAccumulated = 0L
    )

  protected def createTestContext(serviceIndex: Long = 100L, balance: Long = 100000L): AccumulationContext =
    val account = createTestAccount(balance)
    val state = PartialState(
      accounts = Map(serviceIndex -> account),
      stagingSet = mutable.ListBuffer.empty,
      authQueue = Vector.empty,
      manager = 0L,
      assigners = mutable.ListBuffer.empty,
      delegator = 0L,
      registrar = 0L,
      alwaysAccers = mutable.Map.empty
    )

    AccumulationContext(
      initialState = state,
      serviceIndex = serviceIndex,
      timeslot = 1000L,
      entropy = JamBytes.zeros(32)
    )

  protected def createMockInstance(gas: Long = 1000000L): MockPvmInstance =
    new MockPvmInstance(memorySize = 0x100000, initialGas = gas)


  protected val Self: Long = -1L

  protected val UnmappedAddr: Int = 0x200000

  protected def createTestContextWith(
      serviceIndex: Long,
      accounts: Map[Long, ServiceAccount],
      timeslot: Long = 1000L
  ): AccumulationContext =
    val state = PartialState(
      accounts = accounts,
      stagingSet = mutable.ListBuffer.empty,
      authQueue = Vector.empty,
      manager = 0L,
      assigners = mutable.ListBuffer.empty,
      delegator = 0L,
      registrar = 0L,
      alwaysAccers = mutable.Map.empty
    )
    AccumulationContext(
      initialState = state,
      serviceIndex = serviceIndex,
      timeslot = timeslot,
      entropy = JamBytes.zeros(32)
    )

  protected def createJuniorAccount(
      supervisor: Long,
      balance: Long = 100000L,
      supervisorCreationSlot: Long = 0L
  ): ServiceAccount =
    val account = createTestAccount(balance)
    account.copy(info =
      account.info.copy(supervisor = supervisor, supervisorCreationSlot = supervisorCreationSlot)
    )

  protected def createSupervisorContext(
      caller: Long = 100L,
      balance: Long = 100000L,
      timeslot: Long = 1000L
  ): AccumulationContext =
    createTestContextWith(
      caller,
      Map(
        100L -> createTestAccount(balance),
        200L -> createJuniorAccount(supervisor = 100L, balance = balance),
        300L -> createJuniorAccount(supervisor = 300L, balance = balance)
      ),
      timeslot
    )
