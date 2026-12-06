package io.forge.jam.core.fuzz

import io.forge.jam.core.JamBytes
import io.forge.jam.core.codec.FullJamStateCodecs.TicketsOrKeysData
import io.forge.jam.core.primitives.*
import io.forge.jam.core.types.block.{Block, Extrinsic}
import io.forge.jam.core.types.context.Context
import io.forge.jam.core.types.dispute.{Culprit, Fault, GuaranteeSignature}
import io.forge.jam.core.types.epoch.{EpochMark, EpochValidatorKey, ValidatorKey}
import io.forge.jam.core.types.extrinsic.{AssuranceExtrinsic, Dispute, GuaranteeExtrinsic, Preimage, Verdict}
import io.forge.jam.core.types.header.{Header, EntropySourceSize, SealSize}
import io.forge.jam.core.types.service.ServiceInfo
import io.forge.jam.core.types.tickets.{RingVrfSignatureSize, TicketEnvelope, TicketMark}
import io.forge.jam.core.types.work.{ExecutionResult, PackageSpec, Vote}
import io.forge.jam.core.types.workitem.{WorkItem, WorkItemExtrinsic, WorkItemImportSegment}
import io.forge.jam.core.types.workpackage.{AvailabilityAssignment, SegmentRootLookup, WorkPackage, WorkReport}
import io.forge.jam.core.types.workresult.{RefineLoad, WorkResult}
import spire.math.{UByte, UInt, UShort}

import scala.util.Random

final class Generators(val rnd: Random):

  def bytes(n: Int): Array[Byte] =
    val a = new Array[Byte](n)
    rnd.nextBytes(a)
    a

  def jamBytes(n: Int): JamBytes = JamBytes.wrap(bytes(n))

  def length(max: Int = 300): Int = rnd.nextInt(8) match
    case 0 => 0
    case 1 => math.min(max, 127)
    case 2 => math.min(max, 128)
    case _ => rnd.nextInt(max + 1)

  def smallCount(max: Int = 4): Int = rnd.nextInt(max + 1)

  def u32(): Long = rnd.nextInt(6) match
    case 0 => 0L
    case 1 => 0xffffffffL
    case _ => rnd.nextLong() & 0xffffffffL

  def u64(): Long = rnd.nextInt(6) match
    case 0 => 0L
    case 1 => -1L
    case 2 => Long.MinValue
    case _ => rnd.nextLong()

  def u16(): Int = rnd.nextInt(0x10000)

  def compactNatural(): Long =
    val bits = rnd.nextInt(65)
    if bits == 0 then 0L else if bits == 64 then rnd.nextLong() else rnd.nextLong() >>> (64 - bits)

  def hash(): Hash = Hash.wrap(bytes(32))

  def sortedDistinctHashes(n: Int): List[Hash] = List.fill(n)(hash()).distinct.sorted

  def ed25519Key(): Ed25519PublicKey = Ed25519PublicKey.wrap(bytes(32))
  def ed25519Sig(): Ed25519Signature = Ed25519Signature(bytes(64))
  def bandersnatchKey(): BandersnatchPublicKey = BandersnatchPublicKey.wrap(bytes(32))

  def ticketMark(): TicketMark = TicketMark(jamBytes(32), UByte(rnd.nextInt(256)))
  def ticketEnvelope(): TicketEnvelope = TicketEnvelope(UByte(rnd.nextInt(256)), jamBytes(RingVrfSignatureSize))
  def preimage(): Preimage = Preimage(ServiceId(rnd.nextInt()), jamBytes(length(200)))
  def vote(): Vote = Vote(rnd.nextBoolean(), ValidatorIndex(u16()), ed25519Sig())
  def verdict(): Verdict = Verdict(hash(), Timeslot(rnd.nextInt()), List.fill(smallCount(3))(vote()))
  def culprit(): Culprit = Culprit(hash(), ed25519Key(), ed25519Sig())
  def fault(): Fault = Fault(hash(), rnd.nextBoolean(), ed25519Key(), ed25519Sig())
  def dispute(): Dispute =
    Dispute(List.fill(smallCount(2))(verdict()), List.fill(smallCount(2))(culprit()), List.fill(smallCount(2))(fault()))
  def guaranteeSignature(): GuaranteeSignature = GuaranteeSignature(ValidatorIndex(u16()), ed25519Sig())

  def assurance(coresCount: Int): AssuranceExtrinsic =
    AssuranceExtrinsic(Hash.zero, jamBytes((coresCount + 7) / 8), ValidatorIndex(u16()), ed25519Sig())

  def context(): Context =
    Context(hash(), Timeslot(rnd.nextInt()), hash(), hash(), hash(), Timeslot(rnd.nextInt()), hash(),
      sortedDistinctHashes(smallCount(3)))

  def executionResult(): ExecutionResult = rnd.nextInt(7) match
    case 0 => ExecutionResult.Ok(jamBytes(length(200)))
    case 1 => ExecutionResult.OOG
    case 2 => ExecutionResult.Panic
    case 3 => ExecutionResult.BadExports
    case 4 => ExecutionResult.Oversize
    case 5 => ExecutionResult.BadCode
    case _ => ExecutionResult.CodeTooLarge

  def refineLoad(): RefineLoad =
    RefineLoad(Gas(u64()), UShort(u16()), UShort(u16()), UInt(u32().toInt), UShort(u16()))

  def workResult(): WorkResult =
    WorkResult(ServiceId(rnd.nextInt()), hash(), hash(), Gas(u64()), executionResult(), refineLoad())

  def packageSpec(): PackageSpec =
    PackageSpec(hash(), UInt(rnd.nextInt()), hash(), UShort(u16()), hash(), UShort(u16()))

  def workReport(): WorkReport =
    val lookupKeys = sortedDistinctHashes(smallCount(3))
    WorkReport(
      packageSpec(),
      context(),
      CoreIndex(u16()),
      hash(),
      Gas(u64()),
      jamBytes(length(100)),
      lookupKeys.map(k => SegmentRootLookup(k, hash())),
      List.fill(1 + smallCount(2))(workResult())
    )

  def guarantee(): GuaranteeExtrinsic =
    GuaranteeExtrinsic(workReport(), Timeslot(rnd.nextInt()), List.fill(smallCount(3))(guaranteeSignature()))

  def workItem(): WorkItem =
    WorkItem(
      ServiceId(rnd.nextInt()),
      hash(),
      jamBytes(length(100)),
      Gas(u64()),
      Gas(u64()),
      List.fill(smallCount(3))(WorkItemImportSegment(hash(), UShort(u16()))),
      List.fill(smallCount(3))(WorkItemExtrinsic(hash(), UInt(rnd.nextInt()))),
      UShort(u16())
    )

  def workPackage(): WorkPackage =
    WorkPackage(ServiceId(rnd.nextInt()), hash(), context(), jamBytes(length(64)), jamBytes(length(64)),
      List.fill(1 + smallCount(2))(workItem()))

  def epochMark(): EpochMark =
    EpochMark(hash(), hash(), List.fill(smallCount(6))(EpochValidatorKey(bandersnatchKey(), ed25519Key())))

  def header(epochLength: Int): Header =
    Header(
      parent = hash(),
      parentStateRoot = hash(),
      extrinsicHash = hash(),
      slot = Timeslot(rnd.nextInt()),
      epochMark = Option.when(rnd.nextBoolean())(epochMark()),
      ticketsMark = Option.when(rnd.nextBoolean())(List.fill(epochLength)(ticketMark())),
      authorIndex = ValidatorIndex(u16()),
      entropySource = jamBytes(EntropySourceSize),
      offendersMark = List.fill(smallCount(3))(hash()),
      seal = jamBytes(SealSize)
    )

  def extrinsic(coresCount: Int): Extrinsic =
    Extrinsic(
      tickets = List.fill(smallCount(2))(ticketEnvelope()),
      preimages = List.fill(smallCount(3))(preimage()),
      guarantees = List.fill(smallCount(2))(guarantee()),
      assurances = List.fill(smallCount(3))(assurance(coresCount)),
      disputes = dispute()
    )

  def block(epochLength: Int, coresCount: Int): Block = Block(header(epochLength), extrinsic(coresCount))

  def validatorKey(): ValidatorKey =
    ValidatorKey(bandersnatchKey(), ed25519Key(), BlsPublicKey.wrap(bytes(144)), jamBytes(128))

  def serviceInfo(): ServiceInfo =
    ServiceInfo(
      version = rnd.nextInt(256),
      codeHash = hash(),
      balance = u64(),
      minItemGas = u64(),
      minMemoGas = u64(),
      bytesUsed = u64(),
      depositOffset = u64(),
      items = rnd.nextInt(),
      creationSlot = u32(),
      lastAccumulationSlot = u32(),
      parentService = u32(),
      supervisor = u32(),
      supervisorCreationSlot = u32(),
      supervisorBalance = u64()
    )

  def availabilityAssignment(): AvailabilityAssignment = AvailabilityAssignment(guarantee(), u32())

  def ticketsOrKeys(epochLength: Int): TicketsOrKeysData =
    if rnd.nextBoolean() then TicketsOrKeysData.Tickets(List.fill(epochLength)(ticketMark()))
    else TicketsOrKeysData.Keys(List.fill(epochLength)(bandersnatchKey()))
