package io.forge.jam.protocol.accumulation


import io.forge.jam.protocol.state.StateKey
import io.forge.jam.core.{ChainConfig, JamBytes, Hashing, Parallel, StfResult}
import io.forge.jam.core.primitives.{Gas, Hash, ServiceId}
import io.forge.jam.core.types.workpackage.WorkReport
import io.forge.jam.protocol.state.{ServiceStorageView, TrieBackedJamState}
import io.forge.jam.protocol.state.TrieBackedJamStateBridges.AccumulationBridge
import io.forge.jam.protocol.pvmhost.AccumulateCost

import scala.collection.mutable


final case class AccumulationStfResult(
    state: AccumulationState,
    stagingSet: List[JamBytes],
    authQueues: List[List[Hash]],
    output: AccumulationOutput
)(val removedAccounts: Set[Long])

/** Accumulation State Transition Function.
  */
object AccumulationTransition:

  def stfView(
      input: AccumulationInput,
      view: TrieBackedJamState,
      prevSlot: Long,
      sharedExecutor: Option[AccumulationExecutor] = None,
      storageView: Option[ServiceStorageView] = None
  ): AccumulationOutput =
    idle(input, view, prevSlot).getOrElse(accumulate(input, view, prevSlot, sharedExecutor, storageView))

  /**
   * A block with nothing to accumulate: no new or ready reports and no always-accumulate services
   */
  private[accumulation] def idle(
      input: AccumulationInput,
      view: TrieBackedJamState,
      prevSlot: Long
  ): Option[AccumulationOutput] =
    if input.reports.nonEmpty || view.accumulation.privileges.alwaysAcc.nonEmpty then None
    else
      val config = view.config
      val m = (input.slot % config.epochLength).toInt
      val accumulated = view.accumulation.accumulated
      val partition = partitionAndQueueReports(Nil, view.accumulation.readyQueue, accumulated, m, config)
      if partition.readyToAccumulate.nonEmpty then None
      else
        view.accumulation.readyQueue = rebuildReadyQueue(
          workingReadyQueue = partition.workingReadyQueue,
          editedNewRecords = partition.editedNewRecords,
          actuallyAccumulated = Set.empty,
          m = m,
          deltaT = Math.max(input.slot - prevSlot, 1L),
          config = config
        )
        view.accumulation.accumulated = rotateAccumulated(accumulated, Set.empty, config)
        Some(StfResult.success(AccumulationOutputData(KeccakCommitmentMerkle.computeCommitmentRoot(Set.empty))()))

  private[accumulation] def accumulate(
      input: AccumulationInput,
      view: TrieBackedJamState,
      prevSlot: Long,
      sharedExecutor: Option[AccumulationExecutor],
      storageView: Option[ServiceStorageView] = None
  ): AccumulationOutput =
    import io.forge.jam.protocol.pipeline.StageTimers
    val pre = StageTimers.time("acc/extract")(AccumulationBridge.extract(view))

    val result = StageTimers.time("acc/stf")(
      stfInternal(
        input,
        pre.state,
        pre.initStagingSet,
        pre.initAuthQueues,
        view.config,
        prevSlot,
        sharedExecutor,
        storageView,
        Some(pre.accounts)
      )
    )

    StageTimers.time("acc/apply")(
      AccumulationBridge.apply(
        view,
        result.state,
        result.removedAccounts,
        result.stagingSet,
        pre.initStagingSet,
        result.authQueues,
        pre.initAuthQueues
      )
    )
    result.output

  def stfInternal(
      input: AccumulationInput,
      preState: AccumulationState,
      initStagingSet: List[JamBytes],
      initAuthQueues: List[List[Hash]],
      config: ChainConfig,
      prevSlot: Long,
      sharedExecutor: Option[AccumulationExecutor] = None,
      storageView: Option[ServiceStorageView] = None,
      accountSource: Option[AccountSource] = None
  ): AccumulationStfResult =
    val m = (input.slot % config.epochLength).toInt
    val deltaT = Math.max(input.slot - prevSlot, 1L)
    val partition = io.forge.jam.protocol.pipeline.StageTimers.time("acc/partition") {
      partitionAndQueueReports(input.reports, preState.readyQueue, preState.accumulated, m, config)
    }

    // 8. Execute PVM for accumulated reports (respecting gas budget)
    val run = io.forge.jam.protocol.pipeline.StageTimers.time("acc/outer") {
      runOuterAccumulation(
        immediateReports = partition.immediateReports,
        readyToAccumulate = partition.readyToAccumulate,
        preState = preState,
        initStagingSet = initStagingSet,
        initAuthQueues = initAuthQueues,
        slot = input.slot,
        config = config,
        sharedExecutor = sharedExecutor,
        storageView = storageView,
        accountSource = accountSource
      )
    }

    val outerResult = run.outerResult
    val commitments = outerResult.commitments

    // 9. Rebuild the ready queue, then rotate the accumulated sliding window —
    //    both edited with the gas-bounded actually-accumulated set (ACC-003).
    val finalReadyQueue = io.forge.jam.protocol.pipeline.StageTimers.time("acc/ready-queue") {
      rebuildReadyQueue(
        workingReadyQueue = partition.workingReadyQueue,
        editedNewRecords = partition.editedNewRecords,
        actuallyAccumulated = run.actuallyAccumulated,
        m = m,
        deltaT = deltaT,
        config = config
      )
    }

    val newAccumulatedArray = io.forge.jam.protocol.pipeline.StageTimers.time("acc/rotate") {
      rotateAccumulated(preState.accumulated, run.actuallyAccumulated, config)
    }

    // 10-13. Statistics, lastAccumulationSlot, posterior privileges, post state.
    val assembled = io.forge.jam.protocol.pipeline.StageTimers.time("acc/assemble") {
      assemblePostState(
        outerResult = outerResult,
        reportsToAccumulate = run.reportsToAccumulate,
        finalReadyQueue = finalReadyQueue,
        newAccumulatedArray = newAccumulatedArray,
        preState = preState,
        slot = input.slot
      )
    }

    // 14. Compute commitment root from yields
    val outputHash = io.forge.jam.protocol.pipeline.StageTimers.time("acc/commit-root") {
      KeccakCommitmentMerkle.computeCommitmentRoot(commitments)
    }

    // 15. Convert commitments to list format for state storage (key 0x10)
    val commitmentsList =
      commitments.toList.sortBy(c => (c.serviceIndex, c.hash)).map { c =>
        (c.serviceIndex, c.hash)
      }

    // 16. Extract post staging set and auth queues from posterior state
    val postStagingSet = outerResult.postState.stagingSet.toList

    // Auth queues: use the posterior state's auth queues
    val postAuthQueues = outerResult.postState.authQueue.toList

    AccumulationStfResult(
      assembled.state,
      postStagingSet,
      postAuthQueues,
      StfResult.success(
        AccumulationOutputData(
          outputHash,
          assembled.accumulationStats,
          commitmentsList,
          assembled.accumulationTransferCounts
        )(assembled.costs)
      )
    )(assembled.removedAccounts)

  private final case class QueuedReportPartition(
      immediateReports: List[WorkReport],
      readyToAccumulate: List[WorkReport],
      workingReadyQueue: Vector[List[AccumulationReadyRecord]],
      editedNewRecords: List[AccumulationReadyRecord]
  )

  private def partitionAndQueueReports(
      reports: List[WorkReport],
      readyQueue: List[List[AccumulationReadyRecord]],
      accumulated: List[List[JamBytes]],
      m: Int,
      config: ChainConfig
  ): QueuedReportPartition =
    // 1. Collect all historically accumulated hashes (for dependency checking)
    val historicallyAccumulated = mutable.Set.from(accumulated.flatten)

    // 2. Partition new reports into immediate vs queued
    val (immediateReports, queuedReports) = reports.partition { report =>
      report.context.prerequisites.isEmpty && report.segmentRootLookup.isEmpty
    }

    // 3. Track newly accumulated package hashes this block
    val newAccumulated = mutable.Set.empty[JamBytes]

    // Add immediate reports to accumulated set
    immediateReports.foreach { report =>
      val hash = JamBytes(report.packageSpec.hash.bytes.toArray)
      newAccumulated += hash
      historicallyAccumulated += hash
    }

    val accumulatedSnapshot: Set[JamBytes] = historicallyAccumulated.toSet

    // 4. Build working copy of ready queue with edited dependencies.
    val workingReadyQueue: Vector[List[AccumulationReadyRecord]] =
      readyQueue.iterator.map(editReadyQueueRecords(_, accumulatedSnapshot)).toVector

    // Build new queued records
    val newRecords = queuedReports.map { report =>
      val prereqs = report.context.prerequisites
      val segmentDeps = report.segmentRootLookup.map(_.workPackageHash)
      // D(r) is a set union, so a package that is both a prerequisite and a lookup key counts once, and sets
      // serialize in sorted order.
      val allDeps = (prereqs ++ segmentDeps).distinct.sorted.filter(h =>
        !accumulatedSnapshot.contains(JamBytes(h.bytes))
      )
      AccumulationReadyRecord(report, allDeps)
    }

    // Edit new records to remove already-accumulated dependencies
    val editedNewRecords =
      editReadyQueueRecords(newRecords, accumulatedSnapshot)

    // 5. Extract accumulatable reports from ready queue
    val epochLen = config.epochLength
    val reorderedSlots = (m until epochLen) ++ (0 until m)
    val existingQueuedWithSlots = reorderedSlots.flatMap { slotIdx =>
      workingReadyQueue(slotIdx).map(record => (slotIdx, record))
    }.toList
    // Add new records at the end
    val allQueuedWithSlots =
      existingQueuedWithSlots ++ editedNewRecords.map(r => (m, r))

    val (readyToAccumulate, _) =
      extractAccumulatableWithSlots(
        allQueuedWithSlots,
        accumulatedSnapshot
      )

    // 6. Add ready-to-accumulate reports to accumulated set
    readyToAccumulate.foreach { report =>
      val hash = JamBytes(report.packageSpec.hash.bytes.toArray)
      newAccumulated += hash
      historicallyAccumulated += hash
    }

    QueuedReportPartition(
      immediateReports = immediateReports,
      readyToAccumulate = readyToAccumulate,
      workingReadyQueue = workingReadyQueue,
      editedNewRecords = editedNewRecords
    )

  /** What step 8 produces: the raw outer-accumulation result plus the two
    * gas-BOUNDED views of it every later step is computed against.
    */
  private final case class AccumulationRun(
      outerResult: OuterAccumulationResult,
      reportsToAccumulate: List[WorkReport],
      actuallyAccumulated: Set[JamBytes]
  )

  private def runOuterAccumulation(
      immediateReports: List[WorkReport],
      readyToAccumulate: List[WorkReport],
      preState: AccumulationState,
      initStagingSet: List[JamBytes],
      initAuthQueues: List[List[Hash]],
      slot: Long,
      config: ChainConfig,
      sharedExecutor: Option[AccumulationExecutor],
      storageView: Option[ServiceStorageView],
      accountSource: Option[AccountSource]
  ): AccumulationRun =
    val allToAccumulate = immediateReports ++ readyToAccumulate
    val partialState = preState.toPartialState(initStagingSet, initAuthQueues)
    accountSource.foreach(source => partialState.accounts = LazyAccounts(source))

    // Calculate total gas budget
    val sumPrivilegedGas = u64Sum(partialState.alwaysAccers.values)
    val minTotalGas = BigInt(config.reportAccGas) * config.coresCount + sumPrivilegedGas
    val totalGasLimit = minTotalGas.max(BigInt(config.maxBlockGas))

    // Use shared executor if provided (for module cache reuse), otherwise create new
    val executor = sharedExecutor.getOrElse(new AccumulationExecutor(config))

    // Execute outer accumulation with recursive deferred transfer processing
    val outerResult = outerAccumulate(
      partialState = partialState,
      transfers = List.empty,
      workReports = allToAccumulate,
      alwaysAccers = partialState.alwaysAccers.toMap,
      gasLimit = totalGasLimit,
      timeslot = slot,
      entropy = preState.entropy,
      executor = executor,
      config = config,
      storageView = storageView
    )

    // Determine which reports were actually accumulated (based on reportsAccumulated count)
    val reportsToAccumulate =
      allToAccumulate.take(outerResult.reportsAccumulated)

    // Rebuild actuallyAccumulated to only include reports that will actually be accumulated
    val actuallyAccumulated: Set[JamBytes] =
      reportsToAccumulate.iterator
        .map(report => JamBytes(report.packageSpec.hash.bytes.toArray))
        .toSet

    AccumulationRun(
      outerResult = outerResult,
      reportsToAccumulate = reportsToAccumulate,
      actuallyAccumulated = actuallyAccumulated
    )

  private def rebuildReadyQueue(
      workingReadyQueue: Vector[List[AccumulationReadyRecord]],
      editedNewRecords: List[AccumulationReadyRecord],
      actuallyAccumulated: Set[JamBytes],
      m: Int,
      deltaT: Long,
      config: ChainConfig
  ): List[List[AccumulationReadyRecord]] =
    // Rebuild ready queue
    val finalReadyQueue = (0 until config.epochLength).map { idx =>
      val i =
        ((m - idx) % config.epochLength + config.epochLength) % config.epochLength
      if i == 0 then
        editReadyQueueRecords(editedNewRecords, actuallyAccumulated)
      else if i >= 1 && i < deltaT then
        // Slots that wrapped around - clear them
        List.empty[AccumulationReadyRecord]
      else
        editReadyQueueRecords(workingReadyQueue(idx), actuallyAccumulated)
    }.toList

    require(
      finalReadyQueue.forall { slotRecords =>
        slotRecords.forall { record =>
          val recordHash =
            JamBytes(record.report.packageSpec.hash.bytes.toArray)
          !actuallyAccumulated.contains(recordHash) &&
          record.dependencies.forall(h =>
            !actuallyAccumulated.contains(JamBytes(h.bytes))
          )
        }
      },
      "Ready-queue post-condition violated: an accumulated hash leaked into the final queue"
    )

    finalReadyQueue

  private def rotateAccumulated(
      priorAccumulated: List[List[JamBytes]],
      actuallyAccumulated: Set[JamBytes],
      config: ChainConfig
  ): List[List[JamBytes]] =
    val newAccumulatedList = actuallyAccumulated.toList.sorted
    val epochLength = config.epochLength
    if epochLength <= 0 then List.empty
    else
      // Shift left by 1 (padding a short history with empty slots), new items at the last position
      (priorAccumulated.iterator
        .drop(1)
        .take(epochLength - 1)
        .padTo(epochLength - 1, List.empty[JamBytes]) ++ Iterator.single(newAccumulatedList)).toList

  /** The posterior state plus the per-service accumulation stats the STF output
    * also reports.
    */
  private final case class AssembledPostState(
      state: AccumulationState,
      accumulationStats: Map[ServiceId, ServiceAccumulation],
      accumulationTransferCounts: Map[ServiceId, Int],
      removedAccounts: Set[Long],
      costs: Map[Long, AccumulateCost]
  )

  private def assemblePostState(
      outerResult: OuterAccumulationResult,
      reportsToAccumulate: List[WorkReport],
      finalReadyQueue: List[List[AccumulationReadyRecord]],
      newAccumulatedArray: List[List[JamBytes]],
      preState: AccumulationState,
      slot: Long
  ): AssembledPostState =
    val newPartialState = outerResult.postState
    val gasUsedPerService = outerResult.gasUsedMap

    // 10. Update statistics
    val workItemsPerService = countWorkItemsPerService(reportsToAccumulate)
    val transferCountsPerService = outerResult.transferCountMap
    val newStatistics = updateStatistics(
      gasUsedPerService,
      workItemsPerService,
      transferCountsPerService
    )

    // 11. Build accumulation stats for fresh service statistics computation.
    val statsServiceIds =
      gasUsedPerService.keySet ++ workItemsPerService.keySet ++
        transferCountsPerService.keySet
    val accumulationStats: Map[ServiceId, ServiceAccumulation] = statsServiceIds.iterator
      .map { serviceId =>
        ServiceId.fromLong(serviceId) -> ServiceAccumulation(
          Gas(gasUsedPerService.getOrElse(serviceId, 0L)),
          workItemsPerService.getOrElse(serviceId, 0)
        )
      }
      .filter { case (sid, done) =>
        done.gasUsed.toLong > 0 || done.workItems > 0 || transferCountsPerService.getOrElse(sid.toLong, 0) > 0
      }
      .toMap
    val accumulationTransferCounts: Map[ServiceId, Int] =
      accumulationStats.keysIterator
        .map(sid => sid -> transferCountsPerService.getOrElse(sid.toLong, 0))
        .filter(_._2 > 0)
        .toMap

    // 12. Update lastAccumulationSlot for all services in accumulationStats
    for (sid, _) <- accumulationStats do
      val serviceId = sid.toLong
      newPartialState.accounts.get(serviceId).foreach { account =>
        newPartialState.accounts = newPartialState.accounts.updated(
          serviceId,
          account.copy(
            info = account.info.copy(lastAccumulationSlot = slot)
          )
        )
      }

    // 13. Use privileges from the posterior state after all batches
    val finalManager = outerResult.postState.manager
    val finalDelegator = outerResult.postState.delegator
    val finalRegistrar = outerResult.postState.registrar
    val finalAssigners = outerResult.postState.assigners.toList
    val finalAlwaysAccers = outerResult.postState.alwaysAccers.toMap

    val finalState = AccumulationState(
      slot = slot,
      entropy = JamBytes(preState.entropy.toArray),
      readyQueue = finalReadyQueue,
      accumulated = newAccumulatedArray,
      privileges = Privileges(
        bless = finalManager,
        assign = finalAssigners,
        designate = finalDelegator,
        register = finalRegistrar,
        alwaysAcc =
          finalAlwaysAccers.toList.sortBy(_._1).map { case (id, gas) =>
            AlwaysAccItem(id, gas)
          }
      ),
      statistics = newStatistics,
      accounts = newPartialState.toAccumulationServiceItems(),
      rawServiceDataByStateKey = newPartialState.rawServiceDataByStateKey,
      rawServiceAccountsByStateKey =
        newPartialState.rawServiceAccountsByStateKey
    )

    val removedAccounts = newPartialState.accounts match
      case changed: LazyAccounts => changed.removedIds.toSet
      case _                     => Set.empty[Long]
    val costs = outerResult.costs.map { (serviceId, cost) =>
      serviceId -> cost.copy(
        transfers = transferCountsPerService.getOrElse(serviceId, 0),
        items = workItemsPerService.getOrElse(serviceId, 0)
      )
    }
    AssembledPostState(
      state = finalState,
      accumulationStats = accumulationStats,
      accumulationTransferCounts = accumulationTransferCounts,
      removedAccounts = removedAccounts,
      costs = costs
    )

  /** Edit ready queue records by removing accumulated reports and pruning
    * dependencies.
    */
  private def editReadyQueueRecords(
      records: List[AccumulationReadyRecord],
      accumulatedHashes: Set[JamBytes]
  ): List[AccumulationReadyRecord] =
    records
      .filter { record =>
        val reportHash = JamBytes(record.report.packageSpec.hash.bytes.toArray)
        !accumulatedHashes.contains(reportHash)
      }
      .map { record =>
        AccumulationReadyRecord(
          report = record.report,
          dependencies = record.dependencies
            .filter(h => !accumulatedHashes.contains(JamBytes(h.bytes)))
        )
      }

  /** Extract accumulatable reports while preserving slot information.
    */
  private def extractAccumulatableWithSlots(
      queueWithSlots: List[(Int, AccumulationReadyRecord)],
      initiallyAccumulated: Set[JamBytes]
  ): (List[WorkReport], List[(Int, AccumulationReadyRecord)]) =
    val accumulated = mutable.Set.from(initiallyAccumulated)
    val result = mutable.ListBuffer.empty[WorkReport]
    var remaining = queueWithSlots

    var continue = true
    while continue do
      val (ready, notReady) = remaining.partition { case (_, record) =>
        record.dependencies.forall(h => accumulated.contains(JamBytes(h.bytes)))
      }
      if ready.isEmpty then continue = false
      else
        ready.foreach { case (_, record) =>
          result += record.report
          accumulated += JamBytes(record.report.packageSpec.hash.bytes.toArray)
        }
        remaining = notReady

    (result.toList, remaining)

  /** Result of outer accumulation.
    */
  case class OuterAccumulationResult(
      reportsAccumulated: Int,
      postState: PartialState,
      gasUsedMap: Map[Long, Long],
      commitments: Set[Commitment],
      privilegeSnapshots: Map[Long, PrivilegeSnapshot] = Map.empty,
      transferCountMap: Map[Long, Int] = Map.empty,
      costs: Map[Long, AccumulateCost] = Map.empty
  )

  /** Snapshot of privilege state values at a point in time. Also includes
    * staging set and auth queues for final state computation.
    */
  case class PrivilegeSnapshot(
      manager: Long,
      delegator: Long,
      registrar: Long,
      assigners: List[Long],
      alwaysAccers: Map[Long, Long],
      stagingSet: List[JamBytes] = List.empty,
      authQueues: Vector[List[Hash]] = Vector.empty
  )

  private val TwoTo64 = BigInt(1) << 64

  private def u64(x: Long): BigInt = if x >= 0 then BigInt(x) else BigInt(x) + TwoTo64

  private def u64Sum(xs: IterableOnce[Long]): BigInt = xs.iterator.foldLeft(BigInt(0))(_ + u64(_))

  private def pvmGas(gas: BigInt): Long = if gas > Long.MaxValue then Long.MaxValue else gas.toLong

  private def mergeBy[K, V](a: Map[K, V], b: Map[K, V])(
      combine: (V, V) => V
  ): Map[K, V] =
    b.foldLeft(a) { case (acc, (k, v)) =>
      acc.updated(k, acc.get(k).map(combine(_, v)).getOrElse(v))
    }

  /** Outer accumulation function. Recursively processes work reports and
    * deferred transfers.
    */
  private[accumulation] def outerAccumulate(
      partialState: PartialState,
      transfers: List[DeferredTransfer],
      workReports: List[WorkReport],
      alwaysAccers: Map[Long, Long],
      gasLimit: BigInt,
      timeslot: Long,
      entropy: JamBytes,
      executor: AccumulationExecutor,
      config: ChainConfig,
      storageView: Option[ServiceStorageView] = None
  ): OuterAccumulationResult =
    // Count how many reports can fit in gas budget
    var i = 0
    var sumGasRequired = u64Sum(transfers.iterator.map(_.gasLimit)) + u64Sum(alwaysAccers.values)

    val reportIterator = workReports.iterator
    var continue = true
    while reportIterator.hasNext && continue do
      val report = reportIterator.next()
      var canAccumulate = true
      for result <- report.results if canAccumulate do
        val gas = u64(result.accumulateGas.toLong)
        if gas + sumGasRequired > gasLimit then canAccumulate = false
        else sumGasRequired += gas
      if canAccumulate then i += 1
      else continue = false

    val batchReports = workReports.take(i)
    val accumulating: Set[Long] =
      batchReports.iterator.flatMap(_.results.iterator.map(_.serviceId.toLong)).toSet ++ alwaysAccers.keySet
    val (readyTransfers, queuedTransfers) =
      partitionTransfers(transfers, accumulating, partialState.accounts)

    val n = i + readyTransfers.size + alwaysAccers.size

    if n == 0 then
      return OuterAccumulationResult(
        reportsAccumulated = 0,
        postState = partialState,
        gasUsedMap = Map.empty,
        commitments = Set.empty,
        privilegeSnapshots = Map.empty
      )

    // Execute parallel accumulation for this batch
    val parallelResult = executeAccumulation(
      partialState = partialState,
      reports = batchReports,
      deferredTransfers = readyTransfers,
      alwaysAccers = alwaysAccers,
      timeslot = timeslot,
      entropy = entropy,
      executor = executor,
      storageView = storageView
    )

    val parallelGasUsed = u64Sum(parallelResult.gasUsedMap.values)
    val transfersGas = u64Sum(parallelResult.deferredTransfers.iterator.map(_.gasLimit))

    // Recursively process remaining reports with new deferred transfers
    val remainingReports = workReports.drop(i)
    val newTransfers = queuedTransfers ++ parallelResult.deferredTransfers
    val stateForRecursion = parallelResult.postState

    // Recursive call if there are new transfers or remaining reports
    val outerResult = outerAccumulate(
      partialState = stateForRecursion,
      transfers = newTransfers,
      workReports = remainingReports,
      alwaysAccers =
        Map.empty, // Always-accumulate services only processed in first iteration
      gasLimit = gasLimit + transfersGas - parallelGasUsed,
      timeslot = timeslot,
      entropy = entropy,
      executor = executor,
      config = config,
      storageView = storageView
    )

    // Merge results
    val mergedGasUsed =
      mergeBy(parallelResult.gasUsedMap, outerResult.gasUsedMap)(_ + _)

    val thisRoundTransferCounts: Map[Long, Int] =
      readyTransfers.groupBy(_.destination).view.mapValues(_.size).toMap
    val mergedTransferCounts =
      mergeBy(thisRoundTransferCounts, outerResult.transferCountMap)(_ + _)

    // Merge privilege snapshots:
    // - For privilege fields (manager, delegator, registrar, assigners, alwaysAccers):
    //   FIRST batch takes precedence
    // - For stagingSet and authQueues: LAST update wins
    val mergedSnapshots =
      mergeBy(parallelResult.privilegeSnapshots, outerResult.privilegeSnapshots) {
        (p, o) =>
          // Both batches have this service - merge field by field
          // For privileges, use first batch (parallel); for stagingSet/authQueues, use last update (outer if non-empty)
          val mergedStagingSet =
            if o.stagingSet.nonEmpty then o.stagingSet else p.stagingSet
          val mergedAuthQueues =
            if o.authQueues.nonEmpty && o.authQueues.exists(_.nonEmpty) then
              o.authQueues
            else p.authQueues
          PrivilegeSnapshot(
            manager = p.manager,
            delegator = p.delegator,
            registrar = p.registrar,
            assigners = p.assigners,
            alwaysAccers = p.alwaysAccers,
            stagingSet = mergedStagingSet,
            authQueues = mergedAuthQueues
          )
      }

    OuterAccumulationResult(
      reportsAccumulated = i + outerResult.reportsAccumulated,
      postState = outerResult.postState,
      gasUsedMap = mergedGasUsed,
      commitments = parallelResult.commitments ++ outerResult.commitments,
      privilegeSnapshots = mergedSnapshots,
      transferCountMap = mergedTransferCounts,
      costs = mergeBy(parallelResult.costs, outerResult.costs)(_ + _)
    )

  private[accumulation] def partitionTransfers(
      transfers: List[DeferredTransfer],
      accumulating: Set[Long],
      accounts: Map[Long, ServiceAccount]
  ): (List[DeferredTransfer], List[DeferredTransfer]) =
    val ready = mutable.ListBuffer.empty[DeferredTransfer]
    val queued = mutable.ListBuffer.empty[DeferredTransfer]
    var included = Set.empty[Long]
    for t <- transfers do
      val dest = t.destination
      val exists = accounts.contains(dest)
      val supervisorAccumulates = exists && {
        val e = ServiceAccount.effectiveSupervisor(accounts, dest)
        e != dest && (accumulating.contains(e) || included.contains(e))
      }
      val supervisesIncluded =
        included.exists(j => j != dest && ServiceAccount.effectiveSupervisor(accounts, j) == dest)
      if supervisorAccumulates || supervisesIncluded then queued += t
      else
        ready += t
        if exists then included += dest
    (ready.toList, queued.toList)

  /** Result of parallel accumulation execution.
    */
  case class AccumulationExecResult(
      postState: PartialState,
      gasUsedMap: Map[Long, Long],
      commitments: Set[Commitment],
      deferredTransfers: List[DeferredTransfer] = List.empty,
      privilegeSnapshots: Map[Long, PrivilegeSnapshot] = Map.empty,
      costs: Map[Long, AccumulateCost] = Map.empty
  )

  private def executeAccumulation(
      partialState: PartialState,
      reports: List[WorkReport],
      deferredTransfers: List[DeferredTransfer],
      alwaysAccers: Map[Long, Long],
      timeslot: Long,
      entropy: JamBytes,
      executor: AccumulationExecutor,
      storageView: Option[ServiceStorageView]
  ): AccumulationExecResult =
    val initialState = partialState.deepCopy()

    val serviceOperands = groupOperandsByService(reports, deferredTransfers)

    // Collect all services to accumulate (work items + always-accers + transfer destinations)
    val servicesToAccumulate = mutable.Set.empty[Long]
    servicesToAccumulate ++= serviceOperands.keys
    servicesToAccumulate ++= alwaysAccers.keys

    if servicesToAccumulate.isEmpty && deferredTransfers.isEmpty then
      return AccumulationExecResult(
        partialState,
        Map.empty, // Always-accumulate services only processed in first iteration
        Set.empty,
        List.empty
      )

    // Execute services sequentially (for now - can be parallelized later)
    val sortedServices = servicesToAccumulate.toList.sorted
    val run = runServices(
      sortedServices = sortedServices,
      serviceOperands = serviceOperands,
      alwaysAccers = alwaysAccers,
      initialState = initialState,
      timeslot = timeslot,
      entropy = entropy,
      executor = executor,
      blockStorage = storageView
    )

    val finalState = initialState

    val privileges = reconcilePrivileges(partialState, run.privilegeSnapshots)
    finalState.manager = privileges.manager
    finalState.delegator = privileges.delegator
    finalState.registrar = privileges.registrar
    finalState.assigners.clear()
    finalState.assigners ++= privileges.assigners
    finalState.alwaysAccers.clear()
    finalState.alwaysAccers ++= privileges.alwaysAccers
    // Update stagingSet from delegator's post-state (only when it changed)
    privileges.stagingSet.foreach { ss =>
      finalState.stagingSet.clear()
      finalState.stagingSet ++= ss
    }
    finalState.authQueue = privileges.authQueues

    // Process preimage integrations on the final merged state
    val stateAfterPreimages =
      if run.provisions.nonEmpty then
        preimageIntegration(
          run.provisions,
          finalState,
          timeslot,
          storageView
        )
      else finalState
    AccumulationExecResult(
      stateAfterPreimages,
      run.gasUsedMap,
      run.commitments,
      run.deferredTransfers,
      run.privilegeSnapshots,
      run.costs
    )

  private def groupOperandsByService(
      reports: List[WorkReport],
      deferredTransfers: List[DeferredTransfer]
  ): mutable.Map[Long, mutable.ListBuffer[AccumulationOperand]] =
    val serviceOperands =
      mutable.Map.empty[Long, mutable.ListBuffer[AccumulationOperand]]

    // Add deferred transfers as operands (v0.7.1 - transfers processed in accumulate)
    for transfer <- deferredTransfers do
      serviceOperands.getOrElseUpdate(
        transfer.destination,
        mutable.ListBuffer.empty
      ) +=
        AccumulationOperand.Transfer(transfer)

    for report <- reports do
      for result <- report.results do
        val operand = OperandTuple(
          packageHash = JamBytes(report.packageSpec.hash.bytes.toArray),
          segmentRoot = JamBytes(report.packageSpec.exportsRoot.bytes.toArray),
          authorizerHash = JamBytes(report.authorizerHash.bytes.toArray),
          payloadHash = JamBytes(result.payloadHash.bytes.toArray),
          gasLimit = result.accumulateGas.toLong,
          authTrace = report.authOutput,
          result = result.result
        )
        serviceOperands.getOrElseUpdate(
          result.serviceId.toLong,
          mutable.ListBuffer.empty
        ) +=
          AccumulationOperand.WorkItem(operand)

    serviceOperands

  /**
   * Runs ∆1 for every service of one batch. Each runs against the same initial partial state,
   * so each service gets its own fork of the storage view, and their writes are applied in service order afterwards.
   * With [[AccumulationExecutor.parallelServices]] the services run concurrently, including services sharing a code
   * blob: an interpreted module is safe to share between concurrent runs, and each run has its own instance and
   * memory. Results are collected in service order, so nothing depends on which thread ran which service.
   */
  private def accumulateAll(
      sortedServices: List[Long],
      executor: AccumulationExecutor,
      storageView: Option[ServiceStorageView]
  )(accumulateOne: (Long, Option[ServiceStorageView]) => AccumulationOneResult)
      : (List[AccumulationOneResult], Map[Long, Option[ServiceStorageView]]) =
    val parallel = sortedServices.lengthCompare(1) > 0 && executor.parallelServices
    val forks = sortedServices.map(s => s -> storageView.map(_.fork(shareReadCache = !parallel))).toMap
    val results =
      if !parallel then sortedServices.map(s => accumulateOne(s, forks(s)))
      else Parallel.map(sortedServices)(s => accumulateOne(s, forks(s)))
    (results, forks)

  private def applySupervision(
      sortedServices: List[Long],
      results: List[AccumulationOneResult],
      initialState: PartialState
  ): List[AccumulationOneResult] =
    val raw = sortedServices.zip(results).toMap
    val accounts = initialState.accounts
    results.zip(sortedServices).map { (o, s) =>
      val discarded = o.modifiedAccounts.contains(s) && accounts.contains(s) && {
        val e = ServiceAccount.effectiveSupervisor(accounts, s)
        e != s && raw.get(e).exists(_.modifiedAccounts.contains(s))
      }
      if discarded then
        o.copy(
          postState = initialState,
          modifiedAccounts = Set.empty,
          deferredTransfers = List.empty,
          yieldHash = None
        )
      else o
    }

  private def decides(s: Long, id: Long, initialState: PartialState, result: AccumulationOneResult): Boolean =
    result.modifiedAccounts.contains(id) &&
      (id == s || ServiceAccount.effectiveSupervisor(initialState.accounts, id) == s)

  private def keepsWrite(s: Long, initialState: PartialState, result: AccumulationOneResult)(key: JamBytes): Boolean =
    StateKey.serviceIdOf(key).forall { id =>
      if initialState.accounts.contains(id) then decides(s, id, initialState, result)
      else result.postState.accounts.contains(id)
    }

  /** Everything the per-service execution loop accumulates across one batch.
    */
  private final case class ServiceRunResults(
      gasUsedMap: Map[Long, Long],
      privilegeSnapshots: Map[Long, PrivilegeSnapshot],
      commitments: Set[Commitment],
      deferredTransfers: List[DeferredTransfer],
      provisions: Set[(Long, JamBytes)],
      costs: Map[Long, AccumulateCost]
  )

  private def runServices(
      sortedServices: List[Long],
      serviceOperands: mutable.Map[Long, mutable.ListBuffer[AccumulationOperand]],
      alwaysAccers: Map[Long, Long],
      initialState: PartialState,
      timeslot: Long,
      entropy: JamBytes,
      executor: AccumulationExecutor,
      blockStorage: Option[ServiceStorageView]
  ): ServiceRunResults =
    val gasUsedMap = mutable.Map.empty[Long, Long]
    val costs = mutable.Map.empty[Long, AccumulateCost]
    val commitments = mutable.Set.empty[Commitment]
    val newDeferredTransfers = mutable.ListBuffer.empty[DeferredTransfer]
    val allProvisions = mutable.Set.empty[(Long, JamBytes)]

    // Track privilege snapshots
    val privilegeSnapshots = mutable.Map.empty[Long, PrivilegeSnapshot]

    // Collect account changes from all services for merging
    val allAccountChanges = new AccountChanges()

    def accumulateOne(serviceId: Long, storageView: Option[ServiceStorageView]): AccumulationOneResult =
      val operands =
        serviceOperands.getOrElse(serviceId, mutable.ListBuffer.empty).toList
      val alwaysAccGas = alwaysAccers.getOrElse(serviceId, 0L)
      var operandGas = BigInt(0)
      operands.foreach {
        case AccumulationOperand.WorkItem(op) => operandGas += u64(op.gasLimit)
        case AccumulationOperand.Transfer(t)  => operandGas += u64(t.gasLimit)
      }
      val totalGasLimit = pvmGas(operandGas + u64(alwaysAccGas))

      executor.executeService(
        partialState = initialState,
        timeslot = timeslot,
        serviceId = serviceId,
        gasLimit = totalGasLimit,
        entropy = entropy,
        operands = operands,
        storageView = storageView
      )

    val (rawResults, forks) = accumulateAll(sortedServices, executor, blockStorage)(accumulateOne)
    val results = applySupervision(sortedServices, rawResults, initialState)

    for
      (s, result) <- sortedServices.zip(results)
      parent      <- blockStorage
      child       <- forks(s)
    do parent.absorb(child, keepsWrite(s, initialState, result))

    for (serviceId, execResult) <- sortedServices.zip(results) do
      // Compute changes this service made
      val serviceChanges =
        computeServiceChanges(serviceId, initialState, execResult)

      // Merge changes
      allAccountChanges.checkAndMerge(serviceChanges)

      val prevGas = gasUsedMap.getOrElse(serviceId, 0L)
      val newGas = prevGas + execResult.gasUsed
      gasUsedMap(serviceId) = newGas
      costs(serviceId) = costs.get(serviceId).fold(execResult.cost)(_ + execResult.cost)

      // Capture privilege snapshot including staging set and auth queues
      privilegeSnapshots(serviceId) = PrivilegeSnapshot(
        manager = execResult.postState.manager,
        delegator = execResult.postState.delegator,
        registrar = execResult.postState.registrar,
        assigners = execResult.postState.assigners.toList,
        alwaysAccers = execResult.postState.alwaysAccers.toMap,
        stagingSet = execResult.postState.stagingSet.toList,
        authQueues = execResult.postState.authQueue
      )

      // Collect yield/commitment if present
      execResult.yieldHash.foreach(hash =>
        commitments += Commitment(serviceId, hash)
      )

      // Collect new deferred transfers
      newDeferredTransfers ++= execResult.deferredTransfers

      // Collect provisions
      allProvisions ++= execResult.provisions

    // Apply all merged account changes to the initial state
    allAccountChanges.applyTo(initialState)

    ServiceRunResults(
      gasUsedMap = gasUsedMap.toMap,
      privilegeSnapshots = privilegeSnapshots.toMap,
      commitments = commitments.toSet,
      deferredTransfers = newDeferredTransfers.toList,
      provisions = allProvisions.toSet,
      costs = costs.toMap
    )

  private[accumulation] final case class PrivilegeResolution(
      manager: Long,
      delegator: Long,
      registrar: Long,
      assigners: List[Long],
      alwaysAccers: Map[Long, Long],
      stagingSet: Option[List[JamBytes]],
      authQueues: Vector[List[Hash]]
  )

  private[accumulation] def reconcilePrivileges(
      prior: PartialState,
      snapshots: Map[Long, PrivilegeSnapshot]
  ): PrivilegeResolution =
    // R(o, a, b) = b if a == o else a — `o` the pre-state value, `a` the
    // manager's post value, `b` the owning service's post value.
    def r(orig: Long, managerPost: Long, ownerPost: Long): Long =
      if managerPost == orig then ownerPost else managerPost

    val origManager = prior.manager
    val origDelegator = prior.delegator
    val origRegistrar = prior.registrar
    val origAssigners = prior.assigners.toList

    val managerSnapshot = snapshots.get(origManager)
    val managerPostManager =
      managerSnapshot.map(_.manager).getOrElse(origManager)
    val managerPostDelegator =
      managerSnapshot.map(_.delegator).getOrElse(origDelegator)
    val managerPostRegistrar =
      managerSnapshot.map(_.registrar).getOrElse(origRegistrar)
    val managerPostAssigners =
      managerSnapshot.map(_.assigners).getOrElse(origAssigners)
    val managerPostAlwaysAccers = managerSnapshot
      .map(_.alwaysAccers)
      .getOrElse(prior.alwaysAccers.toMap)

    val delegatorSnapshot = snapshots.get(origDelegator)
    val delegatorPostDelegator =
      delegatorSnapshot.map(_.delegator).getOrElse(origDelegator)

    val registrarSnapshot = snapshots.get(origRegistrar)
    val registrarPostRegistrar =
      registrarSnapshot.map(_.registrar).getOrElse(origRegistrar)

    // Indexed copies, built once: `lift(c)` on a List inside the per-core loop is O(cores^2).
    val managerPostAssignersIndexed = managerPostAssigners.toVector
    val snapshotAssignersIndexed = scala.collection.mutable.HashMap.empty[Long, Option[Vector[Long]]]
    val newAssigners = origAssigners.zipWithIndex.map {
      case (origAssigner, c) =>
        val managerPostAssigner =
          managerPostAssignersIndexed.lift(c).getOrElse(origAssigner)
        val assignerPostAssigner = snapshotAssignersIndexed
          .getOrElseUpdate(origAssigner, snapshots.get(origAssigner).map(_.assigners.toVector))
          .flatMap(_.lift(c))
          .getOrElse(origAssigner)
        r(origAssigner, managerPostAssigner, assignerPostAssigner)
    }

    // Update auth queues: for each core c, the new auth queue comes from the original assigner's post-state
    // Starts from the prior queues (one entry per core) and replaces only the cores whose queue the assigner's
    // post-state changed, so an untouched block keeps the very same vector.
    val coreCount = origAssigners.length
    val priorAuthQueues =
      if prior.authQueue.length == coreCount then prior.authQueue
      else prior.authQueue.take(coreCount).padTo(coreCount, List.empty[Hash])
    val snapshotAuthQueues = scala.collection.mutable.HashMap.empty[Long, Option[Vector[List[Hash]]]]
    var newAuthQueues = priorAuthQueues
    var coreIndex = 0
    origAssigners.foreach { origAssigner =>
      val priorQueue = priorAuthQueues(coreIndex)
      // Get the auth queue for this specific core from the assigner's post-state; if none, keep the original
      val queue = snapshotAuthQueues
        .getOrElseUpdate(origAssigner, snapshots.get(origAssigner).map(_.authQueues))
        .flatMap(_.lift(coreIndex))
        .getOrElse(priorQueue)
      if queue ne priorQueue then newAuthQueues = newAuthQueues.updated(coreIndex, queue)
      coreIndex += 1
    }

    PrivilegeResolution(
      manager = managerPostManager,
      delegator = r(origDelegator, managerPostDelegator, delegatorPostDelegator),
      registrar = r(origRegistrar, managerPostRegistrar, registrarPostRegistrar),
      assigners = newAssigners,
      alwaysAccers = managerPostAlwaysAccers,
      stagingSet = delegatorSnapshot.map(_.stagingSet).filter(_.nonEmpty),
      authQueues = newAuthQueues
    )

  /** Compute changes a service made to state.
    */
  private def computeServiceChanges(
      serviceId: Long,
      initialState: PartialState,
      result: AccumulationOneResult
  ): AccountChanges =
    val changes = new AccountChanges()
    val postState = result.postState

    def accountChanged(init: Option[ServiceAccount], post: ServiceAccount): Boolean =
      init.isEmpty || (!(init.get eq post) && init.get != post)

    for id <- result.modifiedAccounts
        if initialState.accounts.contains(id) && decides(serviceId, id, initialState, result) do
      postState.accounts.get(id) match
        case Some(postAccount) =>
          if accountChanged(initialState.accounts.get(id), postAccount) then
            changes.accountUpdates(id) = postAccount
        case None => changes.removedAccounts += id

    val written: Iterator[(Long, ServiceAccount)] = postState.accounts match
      case changed: LazyAccounts => changed.written
      case all                   => all.iterator
    for (id, postAccount) <- written if !initialState.accounts.contains(id) do
      changes.createdIds += id
      changes.accountUpdates(id) = postAccount

    val keep = keepsWrite(serviceId, initialState, result)
    for (key, value) <- postState.rawServiceDataByStateKey if keep(key) do
      val initValue = initialState.rawServiceDataByStateKey.get(key)
      if initValue.isEmpty || initValue.get != value then
        changes.rawServiceDataUpdates(key) = value

    // Check for removed rawServiceData keys
    for (key, _) <- initialState.rawServiceDataByStateKey if keep(key) do
      if !postState.rawServiceDataByStateKey.contains(key) then
        changes.rawServiceDataRemovals += key

    changes

  /** Preimage integration function.
    */
  private def preimageIntegration(
      provisions: Set[(Long, JamBytes)],
      state: PartialState,
      timeslot: Long,
      view: Option[ServiceStorageView]
  ): PartialState =
    for (serviceId, preimage) <- provisions do
      state.accounts.get(serviceId).foreach { account =>
        // Hash the preimage
        val preimageHash = Hashing.blake2b256(preimage.toArray)
        val preimageHashAsHash = Hash(preimageHash.bytes.toArray)
        val preimageHashBytes = JamBytes(preimageHash.bytes.toArray)
        val length = preimage.length

        // Look up the preimage info entry
        val preimageKey = PreimageKey(preimageHashAsHash, length)
        val infoStateKey = StateKey.computePreimageInfoStateKey(
          serviceId,
          length,
          preimageHashBytes
        )
        val request: Option[PreimageRequest] =
          account.preimageRequests.get(preimageKey).orElse {
            // I checks the request with Y in the batch's merged accounts
            // so a solicit or forget made earlier in this block counts.
            val rawInfoData = view match
              case Some(v) => v.getByStateKey(infoStateKey)
              case None    => state.rawServiceDataByStateKey.get(infoStateKey)
            rawInfoData.map { raw =>
              PreimageRequest(StateKey.decodePreimageInfoValue(raw))
            }
          }
        request.foreach { info =>
          if info.requestedAt.isEmpty then
            // Update preimage info with current timeslot
            state.accounts = state.accounts.updated(
              serviceId,
              account.copy(
                preimageRequests = account.preimageRequests
                  .updated(preimageKey, PreimageRequest(List(timeslot))),
                preimages =
                  account.preimages.updated(preimageHashAsHash, preimage)
              )
            )

            val infoValue =
              StateKey.encodePreimageInfoValue(List(timeslot))
            val blobStateKey = StateKey.computeServiceDataStateKey(
              serviceId,
              0xfffffffeL,
              preimageHashBytes
            )
            view match
              case Some(v) =>
                v.putByStateKey(infoStateKey, infoValue)
                v.putByStateKey(blobStateKey, preimage)
              case None =>
                state.rawServiceDataByStateKey = state.rawServiceDataByStateKey
                  .updated(infoStateKey, infoValue)
                  .updated(blobStateKey, preimage)
        }
      }
    state

  private def updateStatistics(
      gasUsedPerService: Map[Long, Long],
      workItemsPerService: Map[Long, Int],
      transferCountsPerService: Map[Long, Int]
  ): List[ServiceStatisticsEntry] =
    // Build fresh statistics from only this slot's activity
    val statsMap = mutable.Map.empty[Long, ServiceStatisticsEntry]

    // Collect all services that had accumulation activity
    val allServiceIds = gasUsedPerService.keySet ++ workItemsPerService.keySet ++
      transferCountsPerService.keySet

    for serviceId <- allServiceIds do
      val accGasUsed = gasUsedPerService.getOrElse(serviceId, 0L)
      val workItems = workItemsPerService.getOrElse(serviceId, 0)
      val transferCount = transferCountsPerService.getOrElse(serviceId, 0)

      // Only include services that actually did something
      if accGasUsed > 0 || workItems > 0 || transferCount > 0 then
        statsMap(serviceId) = ServiceStatisticsEntry(
          id = serviceId,
          record = ServiceActivityRecord(
            accumulateCount = workItems,
            accumulateTransferCount = transferCount,
            accumulateGasUsed = accGasUsed
          )
        )

    statsMap.values.toList.sortBy(_.id)

  /** Count work items per service from accumulated reports.
    */
  private def countWorkItemsPerService(
      reports: List[WorkReport]
  ): Map[Long, Int] =
    reports
      .flatMap(_.results.map(_.serviceId.toLong))
      .groupBy(identity)
      .view
      .mapValues(_.size)
      .toMap
