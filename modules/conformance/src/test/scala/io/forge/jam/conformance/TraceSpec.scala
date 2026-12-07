package io.forge.jam.conformance

import io.forge.jam.core.{ChainConfig, GpVersion}

object TraceSpec:

  def forVersion(name: String): ChainConfig =
    name.split('.').toList.map(_.toIntOption) match
      case List(Some(major), Some(minor), Some(patch)) =>
        if Ordering[(Int, Int, Int)].gteq((major, minor, patch), (0, 8, 1)) then ChainConfig.FUZZ
        else ChainConfig.TINY
      case _ => throw new IllegalArgumentException(s"not a GP version: '$name'")

  val current: ChainConfig = forVersion(GpVersion.Name)

  val currentName: String = ChainConfig.nameOf(current)
