package io.forge.jam.pvm.fuzz

object FuzzSettings:
  private def long(name: String, default: Long): Long =
    Option(System.getProperty(name)).flatMap(_.trim.toLongOption).getOrElse(default)

  val DefaultSeed: Long = 0x5eed_2026L

  def seed: Long = long("jam.fuzz.seed", DefaultSeed)
  def iterations: Int = long("jam.fuzz.iterations", 20000L).toInt
  def blobIterations: Int = long("jam.fuzz.blobIterations", 20000L).toInt
  def maxFailures: Int = long("jam.fuzz.maxFailures", 5L).toInt
