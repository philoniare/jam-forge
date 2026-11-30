package io.forge.jam.protocol.accumulation

import io.forge.jam.core.JamBytes
import io.forge.jam.core.primitives.Hash
import io.forge.jam.core.types.service.ServiceInfo
import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

class PartitionTransfersSpec extends AnyFunSuite with Matchers:

  private val S = 10L
  private val J = 20L
  private val K = 21L
  private val G = 30L
  private val U = 40L
  private val V = 41L
  private val Missing = 999L

  private def account(supervisor: Long, supervisorCreationSlot: Long = 0L, creationSlot: Long = 0L): ServiceAccount =
    ServiceAccount.empty(
      ServiceInfo(
        version = 0,
        codeHash = Hash(new Array[Byte](32)),
        balance = 1000L,
        minItemGas = 0L,
        minMemoGas = 0L,
        bytesUsed = 0L,
        depositOffset = 0L,
        items = 0,
        creationSlot = creationSlot,
        supervisor = supervisor,
        supervisorCreationSlot = supervisorCreationSlot
      )
    )

  private val accounts: Map[Long, ServiceAccount] = Map(
    S -> account(supervisor = S),
    J -> account(supervisor = S),
    K -> account(supervisor = S),
    G -> account(supervisor = J),
    U -> account(supervisor = U),
    V -> account(supervisor = V)
  )

  private def to(dest: Long, tag: Long = 0L): DeferredTransfer =
    DeferredTransfer(source = U, destination = dest, amount = tag, memo = JamBytes.zeros(128), gasLimit = 10L)

  private def partition(
      transfers: List[DeferredTransfer],
      accumulating: Set[Long] = Set.empty,
      accounts: Map[Long, ServiceAccount] = accounts
  ): (List[DeferredTransfer], List[DeferredTransfer]) =
    AccumulationTransition.partitionTransfers(transfers, accumulating, accounts)

  test("the fixture's effective supervisors") {
    ServiceAccount.effectiveSupervisor(accounts, S) shouldBe S
    ServiceAccount.effectiveSupervisor(accounts, J) shouldBe S
    ServiceAccount.effectiveSupervisor(accounts, K) shouldBe S
    ServiceAccount.effectiveSupervisor(accounts, G) shouldBe J
    ServiceAccount.effectiveSupervisor(accounts, U) shouldBe U
  }

  test("no transfers, nothing ready and nothing waiting") {
    partition(Nil) shouldBe ((Nil, Nil))
    partition(Nil, accumulating = Set(S, J)) shouldBe ((Nil, Nil))
  }

  test("a transfer to a junior waits when its supervisor has work this round") {
    partition(List(to(J)), accumulating = Set(S)) shouldBe ((Nil, List(to(J))))
    partition(List(to(J, 1), to(K), to(J, 2)), accumulating = Set(S)) shouldBe
      ((Nil, List(to(J, 1), to(K), to(J, 2))))
  }

  test("a transfer to a junior is ready when its supervisor does not accumulate") {
    partition(List(to(J))) shouldBe ((List(to(J)), Nil))
    partition(List(to(J)), accumulating = Set(J, K, U)) shouldBe ((List(to(J)), Nil))
  }

  test("a transfer to a junior waits when an earlier accepted transfer goes to its supervisor") {
    partition(List(to(S), to(J))) shouldBe ((List(to(S)), List(to(J))))
    partition(List(to(S), to(J), to(K))) shouldBe ((List(to(S)), List(to(J), to(K))))
  }

  test("a transfer to a supervisor waits when an earlier accepted transfer goes to its junior") {
    partition(List(to(J), to(S))) shouldBe ((List(to(J)), List(to(S))))
    partition(List(to(J), to(S, 1), to(K), to(S, 2))) shouldBe
      ((List(to(J), to(K)), List(to(S, 1), to(S, 2))))
  }

  test("a supervisor's own work does not delay a transfer to the supervisor itself") {
    partition(List(to(S)), accumulating = Set(S)) shouldBe ((List(to(S)), Nil))
    partition(List(to(S)), accumulating = Set(J)) shouldBe ((List(to(S)), Nil))
  }

  test("a waiting transfer brings no service into the round") {
    partition(List(to(J), to(S)), accumulating = Set(S)) shouldBe ((List(to(S)), List(to(J))))
    partition(List(to(J, 1), to(S), to(J, 2))) shouldBe ((List(to(J, 1), to(J, 2)), List(to(S))))
  }

  test("unrelated transfers are ready") {
    partition(List(to(U), to(V), to(U, 1))) shouldBe ((List(to(U), to(V), to(U, 1)), Nil))
    partition(List(to(U), to(V)), accumulating = Set(S, J, U, V)) shouldBe ((List(to(U), to(V)), Nil))
    partition(List(to(J, 1), to(J, 2), to(J, 3))) shouldBe ((List(to(J, 1), to(J, 2), to(J, 3)), Nil))
  }

  test("transfers to non-existent services are ready and hold nothing back") {
    partition(List(to(Missing))) shouldBe ((List(to(Missing)), Nil))
    partition(List(to(Missing)), accumulating = Set(S, Missing)) shouldBe ((List(to(Missing)), Nil))
    partition(List(to(Missing), to(J), to(Missing, 1), to(U))) shouldBe
      ((List(to(Missing), to(J), to(Missing, 1), to(U)), Nil))
    partition(List(to(J), to(S)), accounts = Map.empty) shouldBe ((List(to(J), to(S)), Nil))
  }

  test("both lists keep the order of the transfers") {
    val transfers = List(to(U, 1), to(J, 2), to(S, 3), to(V, 4), to(K, 5), to(S, 6), to(U, 7), to(Missing, 8))
    val (ready, queued) = partition(transfers)
    ready shouldBe List(to(U, 1), to(J, 2), to(V, 4), to(K, 5), to(U, 7), to(Missing, 8))
    queued shouldBe List(to(S, 3), to(S, 6))
    (ready ++ queued).sortBy(_.amount) shouldBe transfers

    val (readyWithWork, queuedWithWork) = partition(transfers, accumulating = Set(S))
    readyWithWork shouldBe List(to(U, 1), to(S, 3), to(V, 4), to(S, 6), to(U, 7), to(Missing, 8))
    queuedWithWork shouldBe List(to(J, 2), to(K, 5))
  }

  test("only the direct supervisor counts, not the supervisor's supervisor") {
    partition(List(to(G)), accumulating = Set(S)) shouldBe ((List(to(G)), Nil))
    partition(List(to(G)), accumulating = Set(J)) shouldBe ((Nil, List(to(G))))
    partition(List(to(S), to(G))) shouldBe ((List(to(S), to(G)), Nil))
    partition(List(to(G), to(J), to(S))) shouldBe ((List(to(G), to(S)), List(to(J))))
  }

  test("a stale supervisor is not the effective supervisor, so its junior's transfer does not wait") {
    val stale = accounts.updated(J, account(supervisor = S, supervisorCreationSlot = 5L))
    ServiceAccount.effectiveSupervisor(stale, J) shouldBe J

    partition(List(to(J)), accumulating = Set(S), accounts = stale) shouldBe ((List(to(J)), Nil))
    partition(List(to(S), to(J)), accounts = stale) shouldBe ((List(to(S), to(J)), Nil))
    partition(List(to(J), to(S)), accounts = stale) shouldBe ((List(to(J), to(S)), Nil))

    val orphaned = accounts.removed(S)
    ServiceAccount.effectiveSupervisor(orphaned, J) shouldBe J
    partition(List(to(J)), accumulating = Set(S), accounts = orphaned) shouldBe ((List(to(J)), Nil))
  }

  test("the destSupervisor flag does not change which round a transfer goes in") {
    val flagged = to(J).copy(destSupervisor = true)
    partition(List(flagged)) shouldBe ((List(flagged), Nil))
    partition(List(flagged), accumulating = Set(S)) shouldBe ((Nil, List(flagged)))
  }
