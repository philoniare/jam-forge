package io.forge.jam.protocol.refine

import io.forge.jam.core.Hashing
import io.forge.jam.core.constants.Csegmentsize
import io.forge.jam.core.codec.JamCodecs
import io.forge.jam.core.merkle.BinaryMerkle
import io.forge.jam.core.primitives.Hash
import io.forge.jam.core.types.workitem.WorkItemImportSegment
import io.forge.jam.core.types.workpackage.WorkPackage
import io.forge.jam.core.codec.Codec

import scala.util.boundary, boundary.break

/** The auditable work-package bundle: the encoded work package followed by each
  * work item's extrinsic data, imported segments, and import justifications.
  *
  * Per the spec, only the justification Merkle paths carry a length prefix —
  * every other sequence length is determined by the work package itself.
  *
  * @param extrinsicData per work item, the extrinsic blobs in declaration
  *   order (lengths must match the item's (hash, len) references)
  * @param importSegments per work item, the imported segments (Csegmentsize
  *   octets each) in declaration order
  * @param justifications per work item, per imported segment, the Merkle path
  *   (32-byte hashes) justifying the segment against its segments-root
  */
final case class WorkPackageBundle(
    workPackage: WorkPackage,
    extrinsicData: IndexedSeq[IndexedSeq[Array[Byte]]],
    importSegments: IndexedSeq[IndexedSeq[Array[Byte]]],
    justifications: IndexedSeq[IndexedSeq[List[Array[Byte]]]]
):
  /** Serialize the bundle */
  def encode: Array[Byte] =
    val estimatedSize =
      64 +
        extrinsicData.iterator.flatten.map(_.length).sum +
        importSegments.iterator.flatten.map(_.length).sum +
        justifications.iterator.flatten.map(path => 4 + path.length * 32).sum
    val out = new java.io.ByteArrayOutputStream(estimatedSize)
    out.write(RefineFetch.encodeWorkPackage(workPackage))
    extrinsicData.foreach(_.foreach(out.write))
    importSegments.foreach(_.foreach(out.write))
    justifications.foreach(_.foreach { path =>
      out.write(JamCodecs.encodeCompactInteger(path.length.toLong))
      path.foreach(out.write)
    })
    out.toByteArray

  def verify(lookup: Map[Hash, Hash]): Either[String, Unit] =
    val items = workPackage.items.toIndexedSeq
    boundary:
      if extrinsicData.size != items.size || importSegments.size != items.size || justifications.size != items.size then
        break(Left("bundle does not have one entry per work-item"))
      items.indices.foreach { j =>
        val item = items(j)
        if extrinsicData(j).size != item.extrinsic.size then break(Left(s"work-item $j: extrinsic count mismatch"))
        item.extrinsic.zip(extrinsicData(j)).zipWithIndex.foreach { case ((ref, data), k) =>
          if data.length.toLong != ref.len.toLong || Hashing.blake2b256(data) != ref.hash then
            break(Left(s"work-item $j: extrinsic $k does not match its reference"))
        }
        if importSegments(j).size != item.importSegments.size || justifications(j).size != item.importSegments.size
        then break(Left(s"work-item $j: import count mismatch"))
        item.importSegments.zipWithIndex.foreach { case (ref, k) =>
          val segment = importSegments(j)(k)
          if segment.length != Csegmentsize.toInt then break(Left(s"work-item $j: import $k is not a segment"))
          val root = WorkPackageBundle.segmentRoot(ref, lookup)
            .getOrElse(break(Left(s"work-item $j: import $k has no segment-root in the lookup")))
          val n = WorkPackageBundle.importIndex(ref)
          if !WorkPackageBundle.verifySegment(root, segment, n, justifications(j)(k)) then
            break(Left(s"work-item $j: import $k does not match its justification"))
        }
      }
      Right(())

object WorkPackageBundle:

  private val BoxplusFlag = 1 << 15

  def isPackageHashRef(ref: WorkItemImportSegment): Boolean = (ref.index.toInt & BoxplusFlag) != 0

  def importIndex(ref: WorkItemImportSegment): Int = ref.index.toInt & (BoxplusFlag - 1)

  def lookupKeys(wp: WorkPackage): Set[Hash] =
    wp.items.iterator.flatMap(_.importSegments).filter(isPackageHashRef).map(_.treeRoot).toSet

  def segmentRoot(ref: WorkItemImportSegment, lookup: Map[Hash, Hash]): Option[Hash] =
    if isPackageHashRef(ref) then lookup.get(ref.treeRoot) else Some(ref.treeRoot)

  def verifySegment(root: Hash, segment: Array[Byte], index: Int, path: List[Array[Byte]]): Boolean =
    val leaf = BinaryMerkle.constancyPreprocess(IndexedSeq(segment)).head
    val depth = path.length
    if depth >= 31 || path.exists(_.length != 32) || index >= (1 << depth) then false
    else if depth == 0 then java.util.Arrays.equals(leaf, root.toArrayUnsafe)
    else BinaryMerkle.verifyTrace(root.toArrayUnsafe, leaf, index, 1 << depth, path)

  def fromParts(
      wp: WorkPackage,
      extrinsics: IndexedSeq[Array[Byte]],
      segments: IndexedSeq[Array[Byte]],
      paths: IndexedSeq[List[Array[Byte]]]
  ): Either[String, WorkPackageBundle] =
    val extrinsicCounts = wp.items.map(_.extrinsic.size)
    val importCounts = wp.items.map(_.importSegments.size)
    if extrinsics.size != extrinsicCounts.sum then
      Left(s"expected ${extrinsicCounts.sum} extrinsics, got ${extrinsics.size}")
    else if segments.size != importCounts.sum then
      Left(s"expected ${importCounts.sum} import segments, got ${segments.size}")
    else if paths.size != importCounts.sum then Left(s"expected ${importCounts.sum} justifications, got ${paths.size}")
    else
      def split[A](all: IndexedSeq[A], counts: List[Int]): IndexedSeq[IndexedSeq[A]] =
        counts.scanLeft(0)(_ + _).zip(counts).map((start, n) => all.slice(start, start + n)).toIndexedSeq
      Right(
        WorkPackageBundle(wp, split(extrinsics, extrinsicCounts), split(segments, importCounts), split(paths, importCounts))
      )

  /** Decode a bundle blob back into its parts, driven by the embedded work
    * package's declared extrinsic lengths and import counts (used by auditors
    * reconstructing a bundle from erasure-coded shards).
    */
  def decode(bytes: Array[Byte]): Either[String, WorkPackageBundle] =
    summon[Codec[WorkPackage]].decodeAt(bytes, 0) match
      case Left(err) => Left(s"work package: $err")
      case Right((wp, used)) =>
        var offset = used
        def take(n: Int): Either[String, Array[Byte]] =
          if offset + n > bytes.length then Left("bundle truncated")
          else
            val out = java.util.Arrays.copyOfRange(bytes, offset, offset + n)
            offset += n
            Right(out)

        try
          val extrinsics = wp.items.zipWithIndex.map { (item, i) =>
            item.extrinsic.zipWithIndex.map { (ref, j) =>
              val blob = take(ref.len.toInt).fold(e => throw new RuntimeException(e), identity)
              if io.forge.jam.core.Hashing.blake2b256(blob) != ref.hash then
                throw new RuntimeException(s"extrinsic $j of item $i does not match its hash")
              blob
            }.toIndexedSeq
          }.toIndexedSeq

          val imports = wp.items.map { item =>
            item.importSegments.map { _ =>
              take(Csegmentsize.toInt).fold(e => throw new RuntimeException(e), identity)
            }.toIndexedSeq
          }.toIndexedSeq

          val justifications = wp.items.map { item =>
            item.importSegments.map { _ =>
              if offset >= bytes.length then
                throw new RuntimeException("bad justification length")
              val (count, consumed) = JamCodecs.decodeCompactInteger(bytes, offset)
              offset += consumed
              (0L until count).map { _ =>
                take(32).fold(e => throw new RuntimeException(e), identity)
              }.toList
            }.toIndexedSeq
          }.toIndexedSeq

          if offset != bytes.length then Left("trailing bytes in bundle")
          else Right(WorkPackageBundle(wp, extrinsics, imports, justifications))
        catch case e: RuntimeException => Left(e.getMessage)
