package io.forge.jam.protocol.accumulation


import io.forge.jam.protocol.pvmhost.{HostCallResult, PvmInstance}
import io.forge.jam.protocol.state.StateKey
import io.forge.jam.core.{JamBytes, constants}
import io.forge.jam.core.primitives.Hash
import io.forge.jam.core.types.service.ServiceInfo
import spire.math.ULong

import scala.collection.mutable

/** Privileged / service-lifecycle host calls:
  * plus their service-index helpers. Dispatch lives in
  * [[AccumulationHostCalls]].
  */
private[accumulation] trait PrivilegedHostCalls extends HostCallSupport:

  /** bless (14): Set privileged services. reg7 = manager, reg8 = assigners ptr,
    * reg9 = delegator, reg10 = registrar, reg11 = always-acc pairs ptr, reg12 =
    * always-acc pairs count
    */
  protected def handleBless(instance: PvmInstance): Unit =
    val keep = ULong.MaxValue
    val keep32 = 0xffffffffL
    val x = context.x
    val caller = context.serviceIndex

    def orCurrent(reg: Int, current: Long): Long =
      val v = getReg(instance, reg)
      if v == keep then current else v.toLong

    val newManager = orCurrent(7, x.manager)
    val newDelegator = orCurrent(9, x.delegator)
    val newRegistrar = orCurrent(10, x.registrar)

    val coresCount = config.coresCount
    def currentAssigner(c: Int): Long = x.assigners.lift(c).getOrElse(0L)
    val newAssigners: Vector[Long] =
      if getReg(instance, 8) == keep then Vector.tabulate(coresCount)(currentAssigner)
      else
        // Read assigners array (4 bytes per core)
        val assignersBytes = new Array[Byte](4 * coresCount)
        if !readMemory(instance, argAddr(instance, 8), assignersBytes) then
          panic("Bless PANIC: Failed to read assigners from memory")
        Vector.tabulate(coresCount) { c =>
          val a = decodeLE(assignersBytes, c * 4, 4)
          if a == keep32 then currentAssigner(c) else a
        }

    val alwaysAccKept = getReg(instance, 11) == keep
    var alwaysAccDuplicate = false
    val newAlwaysAcc: Map[Long, Long] =
      if alwaysAccKept then x.alwaysAccers.toMap
      else
        val alwaysAccPtr = argAddr(instance, 11)
        val alwaysAccCount: Long = argU32(instance, 12)
          .getOrElse(panic("Bless PANIC: always-acc count out of 32-bit range"))
        // Read always-acc pairs (12 bytes each: 4 service + 8 gas)
        val pairs = mutable.Map.empty[Long, Long]
        if alwaysAccCount > 0L then
          val alwaysAccTotal = 12L * alwaysAccCount
          if alwaysAccTotal > Int.MaxValue.toLong ||
            !isRangeReadable(instance, alwaysAccPtr, alwaysAccTotal)
          then panic("Bless PANIC: Failed to read always-acc from memory")
          val alwaysAccBytes = new Array[Byte](alwaysAccTotal.toInt)
          if !readMemory(instance, alwaysAccPtr, alwaysAccBytes) then
            panic("Bless PANIC: Failed to read always-acc from memory")
          var j = 0L
          while j < alwaysAccCount do
            val off = (j * 12L).toInt
            pairs(decodeLE(alwaysAccBytes, off, 4)) = decodeLE(alwaysAccBytes, off + 4, 8)
            j += 1
        alwaysAccDuplicate = pairs.size.toLong != alwaysAccCount
        pairs.toMap

    val permitted = caller == x.manager || (
      newManager == x.manager &&
        (0 until coresCount).forall(c => newAssigners(c) == currentAssigner(c) || caller == currentAssigner(c)) &&
        (newDelegator == x.delegator || caller == x.delegator) &&
        (newRegistrar == x.registrar || caller == x.registrar) &&
        newAlwaysAcc == x.alwaysAccers.toMap
    )
    if !permitted || alwaysAccDuplicate then
      setReg(instance, 7, HostCallResult.HUH)
      return

    // Validate service indices
    def isServiceId(v: Long): Boolean = v >= 0 && v <= keep32
    if !isServiceId(newManager) || !isServiceId(newDelegator) || !isServiceId(newRegistrar) then
      setReg(instance, 7, HostCallResult.WHO)
      return

    // Apply all changes
    x.manager = newManager
    x.delegator = newDelegator
    x.registrar = newRegistrar
    x.assigners.clear()
    x.assigners ++= newAssigners
    x.alwaysAccers.clear()
    x.alwaysAccers ++= newAlwaysAcc

    setReg(instance, 7, HostCallResult.OK)

  /** assign (15): Set core assigner and authorization queue (privileged). reg7 =
    * targetCoreIndex, reg8 = authorizationQueue address, reg9 = new assigner
    */
  protected def handleAssign(instance: PvmInstance): Unit =
    val targetCoreIndexU = getReg(instance, 7)
    val startAddr = argAddr(instance, 8)
    val newAssigner = getReg(instance, 9).toLong

    // Read authorization queue from memory (32 bytes * AUTH_QUEUE_SIZE)
    val queueLength = 32 * config.authQueueSize
    val queueBuffer = new Array[Byte](queueLength)
    if !readMemory(instance, startAddr, queueBuffer) then
      // PANIC if memory is not readable
      panic(
        s"Assign PANIC: Failed to read authorization queue from memory at $startAddr"
      )

    // Check core index bounds (unsigned 64-bit)
    if targetCoreIndexU >= ULong(config.coresCount.toLong) then
      setReg(instance, 7, HostCallResult.CORE)
      return

    val targetCoreIndex = targetCoreIndexU.toInt

    // Check if caller is current assigner for this core
    if targetCoreIndex >= context.x.assigners.size ||
      context.x.assigners(targetCoreIndex) != context.serviceIndex
    then
      setReg(instance, 7, HostCallResult.HUH)
      return

    // Check assigner is valid service index (fits in UInt32)
    val maxUInt = 0xffffffffL
    if ULong(newAssigner) > ULong(maxUInt) then
      setReg(instance, 7, HostCallResult.WHO)
      return

    // Parse authorization queue (list of 32-byte hashes)
    val authQueueList = List.newBuilder[Hash]
    var i = 0
    while i < config.authQueueSize do
      authQueueList += Hash.wrapUnchecked(queueBuffer.slice(i * 32, (i + 1) * 32))
      i += 1

    // Update authorization queue for this core. The queues are immutable and shared with the checkpoint and with
    // other services' states, so this replaces the vector (sharing every other core's queue), never edits in place.
    context.x.authQueue = context.x.authQueue
      .padTo(targetCoreIndex + 1, List.empty[Hash])
      .updated(targetCoreIndex, authQueueList.result())

    // Update assigner for this core
    while context.x.assigners.size <= targetCoreIndex do
      context.x.assigners += 0L
    context.x.assigners(targetCoreIndex) = newAssigner

    setReg(instance, 7, HostCallResult.OK)

  /** designate (16): Set validator queue (privileged).
    */
  protected def handleDesignate(instance: PvmInstance): Unit =
    val startAddr = argAddr(instance, 7)
    val validatorKeySize = 336L
    val zFull = getReg(instance, 8)

    val maxWindowZ = ULong(0xffffffffL) / ULong(validatorKeySize)
    if zFull > maxWindowZ then
      panic(
        s"Designate PANIC: z=$zFull makes 336z >= 2^32 (unreadable in any 32-bit address space)"
      )

    val totalLength = validatorKeySize * zFull.toLong

    if !isRangeReadable(instance, startAddr, totalLength) then
      panic(
        s"Designate PANIC: Memory not readable at 0x${startAddr.toHexString} len $totalLength"
      )

    val z = zFull.toInt // safe: zFull <= maxWindowZ (~12.78M), well within Int range

    if !config.isValidValidatorCount(z) || context.serviceIndex != context.x.delegator then
      setReg(instance, 7, HostCallResult.HUH)
      return

    // Read validator keys from memory and update stagingSet
    val newStagingSet = mutable.ListBuffer[JamBytes]()
    for i <- 0 until z do
      val offset = i * validatorKeySize.toInt
      val keyBuffer = new Array[Byte](validatorKeySize.toInt)
      if !readMemory(instance, startAddr + offset, keyBuffer) then
        panic(
          s"Designate PANIC: Failed to read validator key $i from memory"
        )
      newStagingSet += JamBytes(keyBuffer)

    // Update the staging set in context
    context.x.stagingSet.clear()
    context.x.stagingSet ++= newStagingSet

    setReg(instance, 7, HostCallResult.OK)

  /** checkpoint (17): Save current state x to checkpoint y.
    */
  protected def handleCheckpoint(instance: PvmInstance): Unit =
    context.checkpoint()
    setReg(instance, 7, ULong(instance.gas) + ULong(context.gasExcess))

  /** upgrade (21): Upgrade service code hash.
    */
  protected def handleUpgrade(instance: PvmInstance): Unit =
    val target = argServiceOrSelf(instance, 7)
    val codeHashAddr = argAddr(instance, 8)
    val newMinAccumulateGas = getReg(instance, 9).toLong
    val newMinMemoGas = getReg(instance, 10).toLong

    // Read new code hash from memory
    val codeHashBuffer = new Array[Byte](Hash.Size)
    if !readMemory(instance, codeHashAddr, codeHashBuffer) then
      panic(
        s"Upgrade PANIC: Failed to read code hash from memory at address $codeHashAddr (0x${codeHashAddr.toHexString})"
      )

    val account = context.x.accounts.get(target) match
      case Some(a) => a
      case None    =>
        setReg(instance, 7, HostCallResult.WHO)
        return

    if !mayModify(target) then
      setReg(instance, 7, HostCallResult.HUH)
      return

    val updatedInfo = account.info.copy(
      codeHash = Hash(codeHashBuffer),
      minItemGas = newMinAccumulateGas,
      minMemoGas = newMinMemoGas
    )
    context.x.accounts = context.x.accounts.updated(
      target,
      account.copy(info = updatedInfo)
    )
    context.markModified(target)

    setReg(instance, 7, HostCallResult.OK)

  protected def handleSupervisor(instance: PvmInstance): Unit =
    val target = argServiceOrSelf(instance, 7)
    val newSupervisor = argServiceOrSelf(instance, 8)

    val accounts = context.x.accounts
    val (targetAccount, supervisorAccount) = (accounts.get(target), accounts.get(newSupervisor)) match
      case (Some(d), Some(u)) => (d, u)
      case _                  =>
        setReg(instance, 7, HostCallResult.WHO)
        return

    if !supervises(target) then
      setReg(instance, 7, HostCallResult.HUH)
      return

    context.x.accounts = accounts.updated(
      target,
      targetAccount.copy(info =
        targetAccount.info.copy(
          supervisor = newSupervisor,
          supervisorCreationSlot = supervisorAccount.info.creationSlot
        )
      )
    )
    context.markModified(target)

    setReg(instance, 7, HostCallResult.OK)

  /** new (20): Create new service account.
    */
  protected def handleNew(instance: PvmInstance): Unit =
    val source = argServiceOrSelf(instance, 7)
    val requestedServiceId = getReg(instance, 8).toLong
    val mode = getReg(instance, 9)
    val specAddr = argAddr(instance, 10)

    val spec = new Array[Byte](NewSpecSize)
    if !readMemory(instance, specAddr, spec) then
      panic(
        s"New PANIC: Failed to read the service description from memory at $specAddr"
      )

    val codeHashBuffer = java.util.Arrays.copyOfRange(spec, 0, Hash.Size)
    val codeHash = Hash(codeHashBuffer)
    val codeHashLength = decodeLE(spec, 32, 4) & 0xffffffffL
    val minAccumulateGas = decodeLE(spec, 36, 8)
    val minMemoGas = decodeLE(spec, 44, 8)
    val gratisStorage = decodeLE(spec, 52, 8)

    // l ∉ N_P: HUH after the memory check
    if !inPreimageLen(ULong(codeHashLength)) then
      setReg(instance, 7, HostCallResult.HUH)
      return

    val accounts = context.x.accounts
    val sourceAccount = accounts.get(source) match
      case Some(a) => a
      case None    =>
        setReg(instance, 7, HostCallResult.WHO)
        return

    val fromRegular = mode == ULong(0L) || mode == ULong(2L)
    val toRegular = mode == ULong(0L) || mode == ULong(1L)
    val permitted =
      mode <= ULong(3L) && (if fromRegular then mayModify(source) else supervises(source))
    if !permitted || (gratisStorage != 0L && context.serviceIndex != context.x.manager) then
      setReg(instance, 7, HostCallResult.HUH)
      return

    // Calculate threshold balance for new account
    // New account starts with: items = 2, bytes = 81 + codeHashLength
    val newAccountItems = 2
    val newAccountBytes = 81L + codeHashLength
    val thresholdBalance =
      calculateThreshold(newAccountItems, newAccountBytes, gratisStorage)

    // Determine new service ID
    val minPublicServiceIndex = context.minPublicServiceIndex
    // outside the protected range S_S.
    val usedRegistrarPrivilege =
      context.serviceIndex == context.x.registrar &&
        java.lang.Long.compareUnsigned(requestedServiceId, minPublicServiceIndex) < 0
    val newServiceId: Long =
      if usedRegistrarPrivilege then requestedServiceId else context.nextAccountIndex

    // Create new account with calculated threshold balance
    val newAccount = ServiceAccount(
      info = ServiceInfo(
        version = 0,
        codeHash = codeHash,
        balance = if toRegular then thresholdBalance else 0L,
        minItemGas = minAccumulateGas,
        minMemoGas = minMemoGas,
        bytesUsed = newAccountBytes,
        items = newAccountItems,
        depositOffset = gratisStorage,
        creationSlot = context.timeslot,
        lastAccumulationSlot = 0L,
        parentService = context.serviceIndex,
        supervisor = context.serviceIndex,
        supervisorCreationSlot = accounts(context.serviceIndex).info.creationSlot,
        supervisorBalance = if toRegular then 0L else thresholdBalance
      ),
      storage = Map.empty,
      preimages = Map.empty,
      preimageRequests = Map(
        // Initialize preimage info for code hash with empty requestedAt list
        PreimageKey(Hash(codeHashBuffer), codeHashLength) -> PreimageRequest(
          List.empty
        )
      )
    )

    val staged = accounts.updated(newServiceId, newAccount)
    val stagedSourceInfo = staged(source).info
    val debitable =
      if fromRegular then sourceAccount.info.balance else sourceAccount.info.supervisorBalance
    val debitedInfo =
      if fromRegular then stagedSourceInfo.copy(balance = debitable - thresholdBalance)
      else stagedSourceInfo.copy(supervisorBalance = debitable - thresholdBalance)

    if ULong(thresholdBalance) > ULong(debitable) ||
      !meetsThreshold(debitedInfo, calculateThreshold(debitedInfo))
    then
      setReg(instance, 7, HostCallResult.CASH)
      return

    if usedRegistrarPrivilege && accounts.contains(requestedServiceId) then
      setReg(instance, 7, HostCallResult.FULL)
      return

    context.x.accounts = staged.updated(source, staged(source).copy(info = debitedInfo))
    context.markModified(source)

    val preimageInfoStateKey =
      StateKey.computePreimageInfoStateKey(
        newServiceId,
        codeHashLength,
        JamBytes(codeHashBuffer)
      )
    val newEncoded = StateKey.encodePreimageInfoValue(List.empty)
    context.writeRawData(preimageInfoStateKey, newEncoded)

    // Update nextAccountIndex for next NEW call (ONLY if not using registrar privilege)
    if !usedRegistrarPrivilege then
      val s = minPublicServiceIndex
      val left = (context.nextAccountIndex - s + 42) & 0xffffffffL
      val modValue = 0xffffffffL - s - 255 // 2^32 - Cminpublicindex - 2^8
      val nextCandidate = s + (left % modValue)
      val newNextAccountIndex = findAvailableServiceIndex(nextCandidate, s)
      context.nextAccountIndex = newNextAccountIndex

    setReg(instance, 7, ULong(newServiceId))

  /** eject (23): Remove another service account.
    */
  protected def handleEject(instance: PvmInstance): Unit =
    val ejectServiceId = getReg(instance, 7).toLong

    val acc = context.x.accounts.get(ejectServiceId) match
      case Some(a) => a
      case None    =>
        setReg(instance, 7, HostCallResult.WHO)
        return

    if ejectServiceId == context.serviceIndex || !supervises(ejectServiceId) ||
      acc.info.creationSlot == context.timeslot || acc.info.items != 0
    then
      setReg(instance, 7, HostCallResult.HUH)
      return

    // 7. SUCCESS: Transfer balance to caller and remove ejected service
    val callerAccount = context.x.accounts(context.serviceIndex)
    val updatedCallerInfo = callerAccount.info.copy(
      balance = callerAccount.info.balance + acc.info.balance + acc.info.supervisorBalance
    )
    context.x.accounts = context.x.accounts
      .updated(context.serviceIndex, callerAccount.copy(info = updatedCallerInfo))
      .removed(ejectServiceId)
    context.markModified(ejectServiceId, context.serviceIndex)

    val serviceIdBytes =
      java.nio.ByteBuffer
        .allocate(4)
        .order(java.nio.ByteOrder.LITTLE_ENDIAN)
        .putInt(ejectServiceId.toInt)
        .array()
    val matchesEjectedService = (key: JamBytes) =>
      val arr = key.toArray
      arr.length >= 8 &&
        arr(0) == serviceIdBytes(0) &&
        arr(2) == serviceIdBytes(1) &&
        arr(4) == serviceIdBytes(2) &&
        arr(6) == serviceIdBytes(3) &&
        !StateKey.isChapterKey(arr) &&
        !StateKey.isAccountRecordKey(arr)
    val byteOnePrefix = JamBytes(Array(serviceIdBytes(0)))
    val keysToRemove: List[JamBytes] = context.storageView match
      case Some(v) =>
        v.enumerate(byteOnePrefix, 8)
          .map(_._1)
          .filter(matchesEjectedService)
          .toList
      case None =>
        context.x.rawServiceDataByStateKey.keys
          .filter(matchesEjectedService)
          .toList
    keysToRemove.foreach(context.deleteRawData)

    // Also remove the service account key from rawServiceAccountsByStateKey
    val serviceAccountKey = StateKey.computeServiceAccountKey(ejectServiceId)
    context.x.rawServiceAccountsByStateKey =
      context.x.rawServiceAccountsByStateKey.removed(serviceAccountKey)

    setReg(instance, 7, HostCallResult.OK)

  /** transfer (22): Queue a deferred transfer.
    */
  protected def handleTransfer(instance: PvmInstance): Unit =
    val source = argServiceOrSelf(instance, 7)
    val destination = argServiceOrSelf(instance, 8)
    val mode = getReg(instance, 9)
    val amount = getReg(instance, 10).toLong
    val gasLimitU = getReg(instance, 11)
    val immediate = instance.reg(12) == 0L
    val memoAddr = argAddr(instance, 12)

    // 1. Read memo from memory (128 bytes) - PANIC if fails
    val memoBuffer = new Array[Byte](constants.Cmemosize)
    if !immediate && !readMemory(instance, memoAddr, memoBuffer) then
      panic(
        s"Transfer PANIC: Failed to read memo from memory at $memoAddr"
      )

    // materialized in the in-memory accounts map on the live path
    val accounts = context.x.accounts
    val (sourceAccount, destAccount) = (accounts.get(source), accounts.get(destination)) match
      case (Some(s), Some(d)) => (s, d)
      case _                  =>
        setReg(instance, 7, HostCallResult.WHO)
        return

    val debitRegular = mode == ULong(0L) || mode == ULong(2L)
    val creditSupervisor = mode == ULong(2L) || mode == ULong(3L)
    val sourcePermitted =
      if debitRegular then mayModify(source) else supervises(source)
    val destPermitted =
      !immediate ||
        (mayModify(destination) && (mode == ULong(1L) || mode == ULong(2L) || source != destination))
    if mode > ULong(3L) || !sourcePermitted || !destPermitted then
      setReg(instance, 7, HostCallResult.HUH)
      return

    if !immediate && gasLimitU < ULong(destAccount.info.minMemoGas) then
      setReg(instance, 7, HostCallResult.LOW)
      return

    val debitable =
      if debitRegular then sourceAccount.info.balance else sourceAccount.info.supervisorBalance
    if ULong(amount) > ULong(debitable) then
      setReg(instance, 7, HostCallResult.CASH)
      return

    val debitedInfo =
      if debitRegular then sourceAccount.info.copy(balance = debitable - amount)
      else sourceAccount.info.copy(supervisorBalance = debitable - amount)
    var staged = accounts.updated(source, sourceAccount.copy(info = debitedInfo))
    if immediate then
      val dest = staged(destination)
      val creditedInfo =
        if creditSupervisor then dest.info.copy(supervisorBalance = dest.info.supervisorBalance + amount)
        else dest.info.copy(balance = dest.info.balance + amount)
      staged = staged.updated(destination, dest.copy(info = creditedInfo))

    val sourceAfter = staged(source).info
    if !meetsThreshold(sourceAfter, calculateThreshold(sourceAfter)) then
      setReg(instance, 7, HostCallResult.CASH)
      return

    if immediate then
      context.x.accounts = staged
      context.markModified(source, destination)
      setReg(instance, 7, HostCallResult.OK)
      return

    val excess = ULong(context.gasExcess)
    if ULong(instance.gas) + excess < gasLimitU then
      context.gasExcess = 0L
      val newGas =
        if gasLimitU > ULong(Long.MaxValue) then Long.MinValue
        else instance.gas - gasLimitU.toLong
      instance.setGas(newGas)
      instance.forceOutOfGas()
      return

    val gasLimit = gasLimitU.toLong
    val fromExcess = if excess < gasLimitU then excess else gasLimitU
    context.gasExcess = (excess - fromExcess).toLong
    instance.setGas(instance.gas - (gasLimitU - fromExcess).toLong)

    context.x.accounts = staged
    context.markModified(source)

    context.deferredTransfers += DeferredTransfer(
      source = source,
      destination = destination,
      amount = amount,
      memo = JamBytes(memoBuffer),
      gasLimit = gasLimit,
      destSupervisor = creditSupervisor
    )

    setReg(instance, 7, HostCallResult.OK)

  private val NewSpecSize = 60

  /** Find the first available service index starting from a candidate.
    */
  private def findAvailableServiceIndex(
      candidate: Long,
      minPublicServiceIndex: Long
  ): Long =
    var i = candidate
    val s = minPublicServiceIndex
    val right = (0xffffffffL - s - 255).toLong

    // Loop until we find an unused service index
    while context.x.accounts.contains(i) do
      val left = i - s + 1
      i = s + (left % right)
    i
