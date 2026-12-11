package io.forge.jam.protocol.refine

import io.forge.jam.core.{Hashing, JamBytes}
import io.forge.jam.core.constants.Csegmentsize
import io.forge.jam.core.merkle.BinaryMerkle
import io.forge.jam.core.primitives.{Gas, Hash, ServiceId, Timeslot}
import io.forge.jam.core.types.context.Context
import io.forge.jam.core.types.workitem.{WorkItem, WorkItemExtrinsic, WorkItemImportSegment}
import io.forge.jam.core.types.workpackage.WorkPackage
import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import spire.math.{UInt, UShort}

class WorkPackageBundleSpec extends AnyFunSuite with Matchers:

  private def h(s: String): Hash = Hashing.blake2b256(s.getBytes("UTF-8"))
  private val data = "extrinsic".getBytes("UTF-8")

  private val wp = WorkPackage(
    authCodeHost = ServiceId(0),
    authCodeHash = h("auth"),
    context = Context(h("a"), Timeslot(1), h("s"), h("b"), h("a"), Timeslot(1), h("s"), Nil),
    authorization = JamBytes.empty,
    authorizerConfig = JamBytes.empty,
    items = List(
      WorkItem(
        ServiceId(0), h("code"), JamBytes.empty, Gas(1L), Gas(1L), Nil,
        List(WorkItemExtrinsic(Hashing.blake2b256(data), UInt(data.length))), UShort(0)
      )
    )
  )
  private val none = IndexedSeq(IndexedSeq.empty[Array[Byte]])

  test("a bundle's extrinsic data decodes when it matches the hashes its work items name") {
    val bundle = WorkPackageBundle(wp, IndexedSeq(IndexedSeq(data)), none, IndexedSeq(IndexedSeq.empty))
    WorkPackageBundle.decode(bundle.encode).map(_.extrinsicData.head.head.toSeq) shouldBe Right(data.toSeq)
  }

  test("a bundle whose extrinsic data does not match its work item's hash is refused") {
    val other = data.clone()
    other(0) = (other(0) ^ 1).toByte // same length, other bytes
    val bundle = WorkPackageBundle(wp, IndexedSeq(IndexedSeq(other)), none, IndexedSeq(IndexedSeq.empty))
    WorkPackageBundle.decode(bundle.encode).left.toOption.getOrElse(fail("decoded")) should include("hash")
  }

  private def segment(i: Int): Array[Byte] = Array.fill[Byte](Csegmentsize.toInt)(i.toByte)
  private val exported = (0 until 5).map(segment)
  private val root = Hash(BinaryMerkle.merklizeCD(exported))
  private def path(n: Int) = BinaryMerkle.justifySubPath(exported, 0, n)

  private def item(extrinsics: List[Array[Byte]], imports: List[WorkItemImportSegment]): WorkItem =
    WorkItem(
      service = ServiceId(1),
      codeHash = Hash.zero,
      payload = JamBytes(Array.emptyByteArray),
      refineGasLimit = Gas(1L),
      accumulateGasLimit = Gas(1L),
      importSegments = imports,
      extrinsic = extrinsics.map(x => WorkItemExtrinsic(Hashing.blake2b256(x), UInt(x.length))),
      exportCount = UShort(0)
    )

  private def pkg(items: WorkItem*): WorkPackage =
    WorkPackage(
      ServiceId(1),
      Hash.zero,
      Context(Hash.zero, Timeslot(0), Hash.zero, Hash.zero, Hash.zero, Timeslot(0), Hash.zero, Nil),
      JamBytes(Array.emptyByteArray),
      JamBytes(Array.emptyByteArray),
      items.toList
    )

  private val x1 = Array[Byte](1)
  private val x2 = Array[Byte](2, 2)
  private val x3 = Array[Byte](3, 3, 3)
  private val packageHash = Hash(Array.fill[Byte](32)(7))
  private val twoItems = pkg(
    item(List(x1, x2), List(WorkItemImportSegment(root, UShort(4)))),
    item(List(x3), List(WorkItemImportSegment(packageHash, UShort(1 | (1 << 15)))))
  )

  test("fromParts splits the flat sequences by the work-items' declared counts") {
    val bundle = WorkPackageBundle
      .fromParts(twoItems, IndexedSeq(x1, x2, x3), IndexedSeq(exported(4), exported(1)), IndexedSeq(path(4), path(1)))
      .toOption
      .get
    bundle.extrinsicData.map(_.size) shouldBe IndexedSeq(2, 1)
    bundle.importSegments.map(_.map(_.head)) shouldBe IndexedSeq(IndexedSeq(4.toByte), IndexedSeq(1.toByte))
    bundle.verify(Map(packageHash -> root)) shouldBe Right(())
    WorkPackageBundle.decode(bundle.encode).map(_.extrinsicData.map(_.size)) shouldBe Right(IndexedSeq(2, 1))
  }

  test("fromParts rejects counts that differ from the work package") {
    WorkPackageBundle.fromParts(twoItems, IndexedSeq(x1, x2), IndexedSeq.empty, IndexedSeq.empty).isLeft shouldBe true
    WorkPackageBundle
      .fromParts(twoItems, IndexedSeq(x1, x2, x3), IndexedSeq(exported(4)), IndexedSeq(path(4)))
      .isLeft shouldBe true
  }

  test("GP: L_l resolves h-boxplus references through l and keeps segments-roots") {
    WorkPackageBundle.lookupKeys(twoItems) shouldBe Set(packageHash)
    val boxplus = WorkItemImportSegment(packageHash, UShort(3 | (1 << 15)))
    WorkPackageBundle.importIndex(boxplus) shouldBe 3
    WorkPackageBundle.segmentRoot(boxplus, Map(packageHash -> root)) shouldBe Some(root)
    WorkPackageBundle.segmentRoot(boxplus, Map.empty) shouldBe None
    WorkPackageBundle.segmentRoot(WorkItemImportSegment(root, UShort(3)), Map.empty) shouldBe Some(root)
  }

  test("GP: verifySegment checks J_0 paths of the constant-depth tree") {
    exported.indices.foreach { n =>
      WorkPackageBundle.verifySegment(root, exported(n), n, path(n)) shouldBe true
      WorkPackageBundle.verifySegment(root, exported(n), (n + 1) % exported.size, path(n)) shouldBe false
    }
    val single = IndexedSeq(segment(9))
    WorkPackageBundle.verifySegment(Hash(BinaryMerkle.merklizeCD(single)), single.head, 0, Nil) shouldBe true
  }
