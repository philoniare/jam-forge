package io.forge.jam.protocol.refine

import io.forge.jam.core.JamBytes
import io.forge.jam.core.primitives.Hash
import io.forge.jam.protocol.state.StateKey
import io.forge.jam.protocol.state.KeyValue

class RawStateHistoricalLookup(read: JamBytes => Option[JamBytes]) extends HistoricalLookupService:

  def serviceExists(serviceId: Long): Boolean =
    read(StateKey.computeServiceAccountKey(serviceId)).isDefined

  def historicalLookup(serviceId: Long, lookupAnchorTimeslot: Long, hash: Hash): Option[Array[Byte]] =
    val h = JamBytes(hash.bytes.toArray)
    read(StateKey.computeServiceDataStateKey(serviceId, 0xfffffffeL, h)).flatMap { blob =>
      val history = read(StateKey.computePreimageInfoStateKey(serviceId, blob.length.toLong, h))
        .flatMap(v => scala.util.Try(StateKey.decodePreimageInfoValue(v)).toOption)
      if history.exists(RawStateHistoricalLookup.availableAt(_, lookupAnchorTimeslot)) then Some(blob.toArray)
      else None
    }

object RawStateHistoricalLookup:

  def of(keyvals: List[KeyValue]): RawStateHistoricalLookup =
    val byKey = keyvals.iterator.map(kv => kv.key -> kv.value).toMap
    new RawStateHistoricalLookup(byKey.get)

  def availableAt(l: List[Long], t: Long): Boolean =
    l match
      case List(x)       => x <= t
      case List(x, y)    => x <= t && t < y
      case List(x, y, z) => (x <= t && t < y) || z <= t
      case _             => false
