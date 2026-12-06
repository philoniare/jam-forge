package io.forge.jam.conformance.fuzz

import io.forge.jam.conformance.{Initialize, ProtocolMessage}
import io.forge.jam.core.{ChainConfig, JamBytes}

object ServerFuzzFixtures:

  val duplicateKeyInitialize: String =
    "01" + "00" * 297 + "02" + ("00" * 31 + "00") * 2 + "00"

  def hasDuplicateKeys(body: Array[Byte]): Boolean =
    try
      ProtocolMessage.decodeMessage(JamBytes.wrap(body), 0, ChainConfig.TINY)._1 match
        case ProtocolMessage.InitializeMsg(Initialize(_, kvs, _)) => kvs.map(_.key).distinct.size != kvs.size
        case _                                                     => false
    catch case _: Exception => false
