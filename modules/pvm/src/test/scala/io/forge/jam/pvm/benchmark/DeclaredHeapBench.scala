package io.forge.jam.pvm.benchmark

import io.forge.jam.pvm.MemoryMap
import io.forge.jam.pvm.memory.BasicMemory
import spire.math.UInt

object DeclaredHeapBench:
  private val PageSize = 4096
  private val Runs = 7

  private def memory(heapPages: Int): BasicMemory =
    val rwSize = PageSize + heapPages * PageSize
    val map = MemoryMap.builder(UInt(PageSize)).withRoDataSize(UInt(PageSize)).withRwDataSize(UInt(rwSize))
      .withStackSize(UInt(65536)).withAuxDataSize(UInt(PageSize)).build().fold(e => sys.error(e), identity)
    BasicMemory.create(map, new Array[Byte](PageSize), Array.fill[Byte](PageSize)(7), UInt(rwSize))

  private def median(xs: Seq[Double]): Double = xs.sorted.apply(xs.length / 2)

  private def create(heapPages: Int): Double =
    val t0 = System.nanoTime()
    memory(heapPages).release()
    (System.nanoTime() - t0) / 1e6

  private def seq(mem: BasicMemory, base: Int, bytes: Int): Double =
    val n = bytes / 8
    val t0 = System.nanoTime()
    var i = 0
    while i < n do
      if mem.storeFast(base + i * 8, i.toLong, 8) != BasicMemory.FastOk then sys.error(s"store failed at $i")
      i += 1
    var sum = 0L
    i = 0
    while i < n do
      if mem.loadUnsignedFast(base + i * 8, 8) != BasicMemory.FastOk then sys.error(s"load failed at $i")
      sum += mem.fastValue
      i += 1
    if sum != n.toLong * (n - 1) / 2 then sys.error("bad sum")
    (System.nanoTime() - t0).toDouble / (2L * n)

  private def rand(mem: BasicMemory, base: Int, bytes: Int, ops: Int): Double =
    val slots = bytes / 8
    var x = 0x9e3779b97f4a7c15L
    var sink = 0L
    val t0 = System.nanoTime()
    var i = 0
    while i < ops do
      x ^= x << 13; x ^= x >>> 7; x ^= x << 17
      val a = base + ((x >>> 1) % slots).toInt * 8
      if (i & 1) == 0 then mem.storeFast(a, x, 8)
      else
        mem.loadUnsignedFast(a, 8)
        sink += mem.fastValue
      i += 1
    if sink == 42 then println("")
    (System.nanoTime() - t0).toDouble / ops

  def main(args: Array[String]): Unit =
    println(s"DeclaredHeapBench maxMemory=${Runtime.getRuntime.maxMemory >> 20} MiB")
    val heapBase = 0x30000
    for pages <- Seq(16, 1024, 65535) do
      for _ <- 1 to 3 do create(pages)
      println(f"RESULT create_$pages ${median(Seq.fill(Runs)(create(pages)))}%.3f ms")
    for (pages, mib) <- Seq((1024, 1), (65535, 1), (65535, 32), (65535, 200)) do
      val bytes = mib << 20
      val s = median(Seq.fill(Runs) { val m = memory(pages); try seq(m, heapBase, bytes) finally m.release() })
      println(f"RESULT seq_${pages}_$mib $s%.2f ns/op")
      val r = median(Seq.fill(Runs) { val m = memory(pages); try rand(m, heapBase, bytes, 4_000_000) finally m.release() })
      println(f"RESULT rand_${pages}_$mib $r%.2f ns/op")
