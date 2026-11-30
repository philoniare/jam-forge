package io.forge.jam.core

/**
 * JAM protocol constants.
 */
object constants:
  
  // ══════════════════════════════════════════════════════════════════════════
  // Time Constants
  // ══════════════════════════════════════════════════════════════════════════
  
  /** H = 8: Recent history length in blocks */
  val H: Int = 8

  // ══════════════════════════════════════════════════════════════════════════
  // Authorization Constants
  // ══════════════════════════════════════════════════════════════════════════

  /** O = 8: Maximum number of items in the authorizations pool */
  val O: Int = 8

  /** Q = 80: Number of items in the authorizations queue */
  val Q: Int = 80

  // ══════════════════════════════════════════════════════════════════════════
  // Work Package Constants
  // ══════════════════════════════════════════════════════════════════════════
  
  /** Csegmentsize = 4104: erasure-coded segment size in bytes */
  val Csegmentsize: Long = 4104L

  /** Number of erasure pieces a sequence of `n` original segments expands to */
  def erasureExpandedPieces(n: Long): Long = (n * 65 + 63) / 64

  // ══════════════════════════════════════════════════════════════════════════
  // Crypto Constants
  // ══════════════════════════════════════════════════════════════════════════
  
  /** Hash size in bytes (Blake2b-256) */
  val HashSize: Int = 32

  // ══════════════════════════════════════════════════════════════════════════
  // Signature Prefixes (for Ed25519 message signing)
  // ══════════════════════════════════════════════════════════════════════════

  /** Prefix for guarantee signatures (work report guarantees) */
  val JAM_GUARANTEE: String = "jam_guarantee"
  val JAM_GUARANTEE_BYTES: Array[Byte] = JAM_GUARANTEE.getBytes("UTF-8")

  /** Prefix for availability assurance signatures */
  val JAM_AVAILABLE: String = "jam_available"
  val JAM_AVAILABLE_BYTES: Array[Byte] = JAM_AVAILABLE.getBytes("UTF-8")

  /** Prefix for valid vote signatures (disputes) */
  val JAM_VALID: String = "jam_valid"
  val JAM_VALID_BYTES: Array[Byte] = JAM_VALID.getBytes("UTF-8")

  /** Prefix for invalid vote signatures (disputes) */
  val JAM_INVALID: String = "jam_invalid"
  val JAM_INVALID_BYTES: Array[Byte] = JAM_INVALID.getBytes("UTF-8")

  /** Cmaxextrinsicverdicts = 16: maximum number of verdicts in a disputes extrinsic. */
  val Cmaxextrinsicverdicts: Int = 16

  /** Cmaxextrinsicoffenses = 16: maximum number each of culprits or faults in a disputes extrinsic. */
  val Cmaxextrinsicoffenses: Int = 16

  /** Cmaxservicecodesize: maximum size in bytes of a service's code blob. */
  val Cmaxservicecodesize: Int = 4_000_000

  /** Cmaxpackageimports: maximum imported segments per work package. */
  val Cmaxpackageimports: Int = 3072

  /** N_P = N_{2^32-2}: lengths under which a preimage may be solicited.
    * Exclusive bound, so 2^32-2 itself is rejected.
    */
  val PreimageLenBound: Long = (1L << 32) - 2

  /** Cmaxpackageexports: maximum exported segments per work package. */
  val Cmaxpackageexports: Int = 3072

  /** Cmaxpackagexts = T: maximum extrinsics per work package. */
  val Cmaxpackagexts: Int = 128

  /** Csegmentfootprint = W_F: Audits DA footprint of one imported segment. */
  val Csegmentfootprint: Long = 4488L

  /** Cmaxinputsize = W_I: maximum work-package input data size. */
  val Cmaxinputsize: Long = 13_791_360L

  /** Cmaxbundlesize = W_B: maximum encoded work-package bundle length. */
  val Cmaxbundlesize: Long = 13_904_950L

  /**
   * Cmaxreportvarsize: bound on the variable-size portion of a work report —
   * the authorizer trace and the cumulative work-item output sizes.
   */
  val Cmaxreportvarsize: Int = 48 * 1024

  /** Cmaxauthcodesize: maximum size in bytes of an authorizer code blob, 192 KiB (GP #557). */
  val Cmaxauthcodesize: Int = 196_608

  /** Cmemosize: fixed size in bytes of a deferred-transfer memo. */
  val Cmemosize: Int = 128

  /**
   * Cminpublicindex: lowest service index available to publicly-created
   * services — indices below it are reserved.
   */
  val Cminpublicindex: Long = 65536L
