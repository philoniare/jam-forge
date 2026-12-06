package io.forge.jam.conformance

import io.forge.jam.core.{ChainConfig, Parallel}
import io.forge.jam.core.primitives.Hash
import io.forge.jam.core.types.block.Block
import io.forge.jam.protocol.report.ReportTypes.AncestorHeader
import io.forge.jam.protocol.importing.{BlockImporter, ImportResult}

/** The single ImportBlock state transition shared by the fuzz socket server
  * ([[ProtocolHandler]]) and the in-process vector runner
  * (ConformanceTestRunner): per-chain ancestry derivation via
  * `StateStore.ancestryFor` (BP-9 — a shared global ancestry list is polluted
  * by fork mutations), import, post-state materialization, and parentage
  * recording so descendants can derive their own ancestry.
  */
object ImportBlockStep:

  def apply(
      stateStore: StateStore,
      blockImporter: BlockImporter,
      block: Block
  )(using ChainConfig): Either[String, Hash] =
    val parentHash = block.header.parent
    stateStore.get(parentHash) match
      case None =>
        Left(s"Parent state not found: ${parentHash.toHex.take(16)}...")
      case Some(parentState) =>
        stateStore.awaitPending()
        // Derive this block's ancestry per-chain by walking parent links
        // from its parent, so fork mutations do not pollute a shared
        // global ancestry list (header.tex eq:ancestors).
        val ancestry = stateStore.ancestryFor(parentHash).map(a =>
          AncestorHeader(a.slot.toLong & 0xffffffffL, a.headerHash, stateStore.postStateRootOf(a.headerHash))
        )
        blockImporter.importBlock(block, parentState, ancestry) match
          case ImportResult.Success(postStateRoot, headerHash) =>
            val postState = Parallel.async(blockImporter.materializePostState())
            val isOriginal = stateStore.isOriginalBlock(parentHash)
            // Record parentage for every imported block so any future
            // block can derive its own per-chain ancestry.
            stateStore.storeDeferred(
              headerHash,
              postState,
              isOriginal,
              Some((parentHash, block.header.slot)),
              Some(postStateRoot)
            )
            Right(postStateRoot)

          case invalid: ImportResult.Invalid =>
            Left(ImportErrorText(block, parentState.stateRoot, invalid))
          case ImportResult.Failed(message, cause) =>
            throw new IllegalStateException(s"block import failed on our side: $message", cause)
