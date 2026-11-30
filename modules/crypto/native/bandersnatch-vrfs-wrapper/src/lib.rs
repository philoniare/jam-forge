use ark_ec_vrfs::reexports::ark_ec::AffineRepr;
use ark_ec_vrfs::reexports::ark_serialize;
use ark_ec_vrfs::ring::RingSetup;
use ark_ec_vrfs::suites::bandersnatch::BandersnatchSha512Ell2;
use ark_ec_vrfs::{Input, Output, Public, Secret, VrfIo};
use ark_serialize::{CanonicalDeserialize, CanonicalSerialize};

// Bandersnatch signatures are Thin VRF proofs (VRF spec draft 35), no longer IETF VRF.
type ThinProof = ark_ec_vrfs::thin::Proof<BandersnatchSha512Ell2>;

// Type aliases for Bandersnatch suite
type RingProof = ark_ec_vrfs::ring::Proof<BandersnatchSha512Ell2>;
type PcsParams = ark_ec_vrfs::ring::PcsParams<BandersnatchSha512Ell2>;
type RingParams = RingSetup<BandersnatchSha512Ell2>;
use jni::objects::{JByteArray, JClass};
use jni::sys::{jbyte, jbyteArray, jint};
use jni::JNIEnv;
use std::collections::HashMap;
use std::sync::OnceLock;
use std::sync::{Arc, Mutex, MutexGuard};

// Shared, not cloned per use: a context holds the whole SRS-derived setup.
static RING_CONTEXTS: OnceLock<Mutex<HashMap<usize, Arc<RingParams>>>> = OnceLock::new();

/// Locks `m`, recovering it if a panic poisoned it: every value guarded here is replaced whole or read, never left
/// half-updated, so a panicking caller cannot leave it inconsistent. Without this one panic turns every later lock
/// into another panic, and every ring check into a silent failure until restart.
fn lock<T>(m: &Mutex<T>) -> MutexGuard<'_, T> {
    m.lock().unwrap_or_else(|poisoned| poisoned.into_inner())
}
const ERROR_RESULT: [u8; 32] = [0; 32];

macro_rules! jni_guard {
    ($env:expr, $default:expr, $body:block) => {
        match std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| $body)) {
            Ok(v) => v,
            Err(_) => {
                // The unwinding panic already printed its message via the default hook.
                let _ = $env.throw_new(
                    "java/lang/RuntimeException",
                    "native panic (see stderr); converted to exception",
                );
                $default
            }
        }
    };
}

type RingCommitment = ark_ec_vrfs::ring::RingCommitment<BandersnatchSha512Ell2>;
type RingVerifier = ark_ec_vrfs::ring::RingVerifier<BandersnatchSha512Ell2>;

/// The ring verifier for the most recently used commitment. Building one from a commitment costs about 1 to 2 ms;
/// the commitment (gamma_z) changes once per epoch, so every ticket of an epoch reuses the same verifier.
static LAST_VERIFIER: Mutex<Option<(Vec<u8>, usize, Arc<RingVerifier>)>> = Mutex::new(None);

fn ring_verifier(commitment: &[u8], ring_size: jint) -> Result<Arc<RingVerifier>, VrfError> {
    let size = ring_size as usize;
    if let Some((c, n, v)) = lock(&LAST_VERIFIER).as_ref() {
        if *n == size && c.as_slice() == commitment {
            return Ok(v.clone());
        }
    }
    let parsed = RingCommitment::deserialize_compressed(commitment)
        .map_err(|_| VrfError::DeserializationError("invalid commitment format"))?;
    let ring_ctx = ring_context(ring_size)?;
    let verifier = Arc::new(ring_ctx.ring_context().ring_verifier(ring_ctx.verifier_key_from_commitment(parsed)));
    *lock(&LAST_VERIFIER) = Some((commitment.to_vec(), size, verifier.clone()));
    Ok(verifier)
}
type BanderInput = Input<BandersnatchSha512Ell2>;
type BanderOutput = Output<BandersnatchSha512Ell2>;
type BanderPublic = Public<BandersnatchSha512Ell2>;
type BanderSecret = Secret<BandersnatchSha512Ell2>;

/// Public keys already decoded with the subgroup check, by their encoding. Block seals and entropy
/// sources are signed by the current validators, so the same few keys come back every block.
static PUBLIC_KEYS: OnceLock<Mutex<HashMap<[u8; 32], BanderPublic>>> = OnceLock::new();
const PUBLIC_KEYS_MAX: usize = 4096;

fn checked_public(bytes: &[u8]) -> Option<BanderPublic> {
    let key: [u8; 32] = bytes.try_into().ok()?;
    let cache = PUBLIC_KEYS.get_or_init(|| Mutex::new(HashMap::new()));
    if let Some(p) = lock(cache).get(&key) {
        return Some(p.clone());
    }
    let public = BanderPublic::deserialize_compressed(bytes).ok()?;
    let mut map = lock(cache);
    if map.len() >= PUBLIC_KEYS_MAX {
        map.clear();
    }
    map.insert(key, public.clone());
    Some(public)
}

#[derive(Debug)]
enum VrfError {
    DeserializationError(&'static str),
    VerificationError,
    RingContextMissing(usize),
}

impl std::fmt::Display for VrfError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            VrfError::DeserializationError(msg) => write!(f, "Deserialization error: {}", msg),
            VrfError::VerificationError => write!(f, "VRF verification failed"),
            VrfError::RingContextMissing(n) => write!(f, "Ring context for ring size {} is not initialized", n),
        }
    }
}

#[derive(CanonicalSerialize, CanonicalDeserialize)]
struct RingVrfSignature {
    output: BanderOutput,
    // This contains both the Pedersen proof and actual ring proof.
    proof: RingProof,
}

fn vrf_input_point(vrf_input_data: &[u8]) -> BanderInput {
    BanderInput::new(vrf_input_data).unwrap()
}

fn initialize_ring_context(srs_data: &[u8], ring_size: jint) -> Result<(), String> {
    let ring_size = ring_size as usize;
    let contexts = RING_CONTEXTS.get_or_init(|| Mutex::new(HashMap::new()));
    let mut contexts = lock(contexts);

    if !contexts.contains_key(&ring_size) {
        let pcs_params = PcsParams::deserialize_uncompressed_unchecked(&mut &srs_data[..])
            .map_err(|e| format!("Failed to deserialize PCS params: {}", e))?;

        let ring_ctx = RingParams::from_pcs_params(ring_size, pcs_params)
            .map_err(|e| format!("Failed to create ring context: {:?}", e))?;

        contexts.insert(ring_size, Arc::new(ring_ctx));
    }

    Ok(())
}

/// The ring context for `ring_size`, or an error if `initializeContext` has not set it up. Never panics, so the lock
/// is never poisoned here.
fn ring_context(ring_size: jint) -> Result<Arc<RingParams>, VrfError> {
    let size = ring_size as usize;
    RING_CONTEXTS
        .get()
        .and_then(|contexts| lock(contexts).get(&size).cloned())
        .ok_or(VrfError::RingContextMissing(size))
}

#[no_mangle]
pub extern "system" fn Java_io_forge_jam_vrfs_BandersnatchWrapper_initializeContext(
    mut env: JNIEnv,
    _class: JClass,
    srs_data: JByteArray,
    ring_size: jint,
) -> jbyteArray {
    jni_guard!(env, std::ptr::null_mut(), {
        let srs_bytes = match env.convert_byte_array(srs_data) {
            Ok(data) => data,
            Err(e) => return throw_exception(&mut env, &format!("Failed to convert SRS data: {}", e)),
        };

        if let Err(e) = initialize_ring_context(&srs_bytes, ring_size) {
            return throw_exception(&mut env, &format!("Failed to initialize context: {}", e));
        }

        // Return empty array on success
        match env.byte_array_from_slice(&[]) {
            Ok(array) => array.into_raw(),
            Err(e) => throw_exception(&mut env, &format!("Failed to create return array: {}", e)),
        }
    })
}

type RingBuilder = ark_ec_vrfs::ring::VerifierKeyBuilder<BandersnatchSha512Ell2>;
type RingBuilderPcsParams = ark_ec_vrfs::ring::RingBuilderPcsParams<BandersnatchSha512Ell2>;

static RING_BUILDERS: Mutex<Vec<(usize, Arc<(RingBuilder, RingBuilderPcsParams)>)>> = Mutex::new(Vec::new());

fn ring_builder(ring_size: jint) -> Result<Arc<(RingBuilder, RingBuilderPcsParams)>, VrfError> {
    let size = ring_size as usize;
    let mut builders = lock(&RING_BUILDERS);
    if let Some((_, b)) = builders.iter().find(|(n, _)| *n == size) {
        return Ok(b.clone());
    }
    let built = Arc::new(ring_context(ring_size)?.verifier_key_builder());
    builders.push((size, built.clone()));
    Ok(built)
}

// Verifier actor.
struct Verifier {
    pub commitment: RingCommitment,
}

impl Verifier {
    fn new(ring: Vec<BanderPublic>, ring_size: jint) -> Result<Self, VrfError> {
        let builders = ring_builder(ring_size)?;
        let (empty, lagrange) = &*builders;
        let mut builder = empty.clone();
        builder
            .append(&ring, lagrange)
            .map_err(|_| VrfError::DeserializationError("ring larger than the ring context it was built for"))?;
        let commitment = builder.finalize().commitment();
        Ok(Self { commitment })
    }

    /// Anonymous VRF signature verification.
    ///
    /// Used for tickets verification.
    ///
    /// On success returns the VRF output hash.
    fn ring_vrf_verify(
        entropy: &[u8],
        attempt: u8,
        signature: &[u8],
        commitment: &[u8],
        ring_size: jint,
    ) -> Result<[u8; 32], VrfError> {
        let signature = RingVrfSignature::deserialize_compressed(signature)
            .map_err(|_| VrfError::DeserializationError("invalid signature format"))?;
        let input_data = [b"jam_ticket_seal", &entropy[..], &[attempt]].concat();

        let io = VrfIo { input: vrf_input_point(&input_data), output: signature.output };

        let verifier = ring_verifier(commitment, ring_size)?;
        if signature.proof.verify(io, [], &verifier).is_err() {
            return Err(VrfError::VerificationError);
        }
        Ok(output_hash(&signature.output))
    }

    /// Verifies the ring VRF signatures of a block's tickets together: `signatures` is one signature after
    /// another, each `signatures.len() / attempts.len()` bytes, the i-th made with `attempts[i]`. Proofs are
    /// decoded and prepared in parallel, then one pairing check decides all the ring proofs and one multi-scalar
    /// multiplication all the Pedersen proofs. On success returns the VRF output hashes in order; if any
    /// signature fails to decode or verify, an error and no outputs, without saying which.
    ///
    /// This is ark-vrf's `ring::BatchVerifier` with its two halves kept apart, so that they are verified at the
    /// same time.
    fn ring_vrf_verify_batch(
        entropy: &[u8],
        attempts: &[u8],
        signatures: &[u8],
        commitment: &[u8],
        ring_size: jint,
    ) -> Result<Vec<u8>, VrfError> {
        use ark_ec_vrfs::utils::te_sw_map::TEMapping;
        use ark_ec_vrfs::Suite;
        use rayon::prelude::*;
        use w3f_ring_proof::multi_ring_batch_verifier::BatchItem as RingItem;
        type PedersenBatch = ark_ec_vrfs::pedersen::BatchVerifier<BandersnatchSha512Ell2>;
        type PedersenItem = ark_ec_vrfs::pedersen::BatchItem<BandersnatchSha512Ell2>;
        type RingBatch = ark_ec_vrfs::ring::RingBatchVerifier<BandersnatchSha512Ell2>;

        if attempts.is_empty() || signatures.len() % attempts.len() != 0 {
            return Err(VrfError::DeserializationError("signatures are not one per attempt"));
        }
        let each = signatures.len() / attempts.len();
        let verifier = ring_verifier(commitment, ring_size)?;

        let prepared: Vec<Result<_, VrfError>> = signatures
            .par_chunks(each)
            .zip(attempts.par_iter())
            .map(|(signature, &attempt)| {
                let ticket = decode_ring_signature(signature)
                    .ok_or(VrfError::DeserializationError("invalid signature format"))?;
                let input_data = [b"jam_ticket_seal", entropy, &[attempt]].concat();
                let input = input_point(&input_data).ok_or(VrfError::VerificationError)?;
                let io = VrfIo { input, output: ticket.output };
                let key_commitment =
                    ticket.pedersen.key_commitment().into_te().ok_or(VrfError::VerificationError)?;
                let pedersen = PedersenItem::new(io, [], &ticket.pedersen);
                let ring = RingItem::new(&*verifier, ticket.ring, key_commitment);
                Ok((pedersen, ring, output_hash(&ticket.output)))
            })
            .collect();

        let mut pedersen_batch = PedersenBatch::new();
        let mut ring_batch = RingBatch::new(
            verifier.pcs_vk().clone(),
            w3f_ring_proof::ArkTranscript::new(<BandersnatchSha512Ell2 as Suite>::SUITE_ID),
        );
        let mut outputs = Vec::with_capacity(32 * attempts.len());
        for item in prepared {
            let (pedersen, ring, hash) = item?;
            pedersen_batch.push_prepared(pedersen);
            ring_batch.push_prepared(ring);
            outputs.extend_from_slice(&hash);
        }
        // The Pedersen half runs on a thread of its own (see `verify_pools`) while this thread does the pairing
        // check; sharing rayon's global pool, the two slow each other down.
        let (pedersen_ok, ring_ok) = with_verify_pool(|pool| match pool {
            Some(pool) => pool.in_place_scope(|scope| {
                let (sender, pedersen_ok) = std::sync::mpsc::sync_channel(1);
                let pedersen_batch = &pedersen_batch;
                scope.spawn(move |_| {
                    let _ = sender.send(pedersen_batch.verify().is_ok());
                });
                let ring_ok = ring_batch.verify();
                // A panic in the Pedersen job drops the sender: the batch is then refused.
                (pedersen_ok.recv().unwrap_or(false), ring_ok)
            }),
            None => (pedersen_batch.verify().is_ok(), ring_batch.verify()),
        });
        if pedersen_ok && ring_ok {
            Ok(outputs)
        } else {
            Err(VrfError::VerificationError)
        }
    }
}

type PedersenProof = ark_ec_vrfs::pedersen::Proof<BandersnatchSha512Ell2>;
type RingBareProof = ark_ec_vrfs::ring::RingBareProof<BandersnatchSha512Ell2>;

/// A ring VRF signature with the two parts of its proof apart, which ark-vrf's `ring::Proof` keeps private.
struct RingTicket {
    output: BanderOutput,
    pedersen: PedersenProof,
    ring: RingBareProof,
}

/// Decodes a ring VRF signature with the same accept/reject behaviour as
/// `RingVrfSignature::deserialize_compressed`: each part read in turn, the ring proof accepted only in the
/// encoding it serializes back to, and the validity checks of the parts run in parallel.
fn decode_ring_signature(bytes: &[u8]) -> Option<RingTicket> {
    use ark_serialize::{Compress, Valid, Validate};
    use rayon::prelude::*;
    let mut reader = bytes;
    let output = BanderOutput::deserialize_with_mode(&mut reader, Compress::Yes, Validate::No).ok()?;
    let pedersen = PedersenProof::deserialize_with_mode(&mut reader, Compress::Yes, Validate::No).ok()?;
    let rest = reader;
    let ring = RingBareProof::deserialize_with_mode(&mut reader, Compress::Yes, Validate::No).ok()?;
    let consumed = &rest[..rest.len() - reader.len()];
    let mut encoded = Vec::with_capacity(consumed.len());
    ring.serialize_compressed(&mut encoded).ok()?;
    if encoded != consumed {
        return None;
    }
    // Every field is named, so one added upstream fails to compile here rather than going unchecked.
    let RingBareProof {
        column_commitments,
        columns_at_zeta,
        quotient_commitment,
        lin_at_zeta_omega,
        agg_at_zeta_proof,
        lin_at_zeta_omega_proof,
    } = &ring;
    let checks: [&(dyn Fn() -> bool + Sync); 8] = [
        &|| output.check().is_ok(),
        &|| pedersen.check().is_ok(),
        &|| column_commitments.check().is_ok(),
        &|| columns_at_zeta.check().is_ok(),
        &|| quotient_commitment.check().is_ok(),
        &|| lin_at_zeta_omega.check().is_ok(),
        &|| agg_at_zeta_proof.check().is_ok(),
        &|| lin_at_zeta_omega_proof.check().is_ok(),
    ];
    checks.par_iter().all(|check| check()).then_some(RingTicket { output, pedersen, ring })
}

#[no_mangle]
pub extern "system" fn Java_io_forge_jam_vrfs_BandersnatchWrapper_getVerifierCommitment(
    mut env: JNIEnv,
    _class: JClass,
    ring_size: jint,
    keys: JByteArray,
) -> jbyteArray {
    jni_guard!(env, std::ptr::null_mut(), {
    // Helper function to throw exception and return null
    fn throw_and_return_null(env: &mut JNIEnv, message: &str) -> jbyteArray {
        let _ = env.throw_new("java/lang/RuntimeException", message);
        std::ptr::null_mut()
    }

    // Step 1: Convert the JByteArray to a Rust Vec<u8>
    let key_bytes = match env.convert_byte_array(keys) {
        Ok(bytes) => bytes,
        Err(e) => {
            return throw_and_return_null(
                &mut env,
                &format!("Failed to convert byte array: {:?}", e),
            );
        }
    };

    // Step 2: Determine the size of each public key
    const PUBLIC_KEY_SIZE: usize = 32;

    // Step 3: Validate the total length of the byte array
    let expected_length = (ring_size as usize) * PUBLIC_KEY_SIZE;
    if key_bytes.len() != expected_length {
        return throw_and_return_null(
            &mut env,
            &format!(
                "Invalid key bytes length: expected {}, got {}",
                expected_length,
                key_bytes.len()
            ),
        );
    }

    // Step 4: Split the byte array into individual keys
    let mut pub_keys = Vec::with_capacity(ring_size as usize);
    for i in 0..ring_size as usize {
        let start = i * PUBLIC_KEY_SIZE;
        let end = start + PUBLIC_KEY_SIZE;
        let key_slice = &key_bytes[start..end];
        pub_keys.push(key_slice.to_vec());
    }

    // Step 5: Deserialize each public key using unchecked deserialization
    let mut ring = Vec::with_capacity(ring_size as usize);
    for key in pub_keys.iter() {
        match BanderPublic::deserialize_compressed_unchecked(&mut &key[..]) {
            Ok(public_key) => ring.push(public_key),
            Err(_e) => {
                // Use a padding point as key
                ring.push(BanderPublic::padding());
            }
        }
    }

    // Step 6: Create the Verifier
    let verifier = match Verifier::new(ring, ring_size) {
        Ok(v) => v,
        Err(e) => return throw_and_return_null(&mut env, &e.to_string()),
    };

    // Step 7: Serialize the commitment
    let mut buf = Vec::new();
    if verifier.commitment.serialize_compressed(&mut buf).is_err() {
        return throw_and_return_null(&mut env, "Failed to serialize commitment");
    }

    // Step 8: Convert to JByteArray
    match env.byte_array_from_slice(&buf) {
        Ok(array) => array.into_raw(),
        Err(e) => throw_and_return_null(&mut env, &format!("Failed to create output array: {}", e)),
    }
    })
}

fn throw_exception(env: &mut JNIEnv, message: &str) -> jbyteArray {
    let _ = env.throw_new("java/lang/RuntimeException", message);
    std::ptr::null_mut()
}

/// Ring VRF sign: create an anonymous Safrole ticket proof for
/// `jam_ticket_seal ++ entropy ++ attempt`
#[no_mangle]
pub extern "system" fn Java_io_forge_jam_vrfs_BandersnatchWrapper_ringVrfSign(
    mut env: JNIEnv,
    _class: JClass,
    secret_bytes: JByteArray,
    ring_keys: JByteArray,
    prover_index: jint,
    ring_size: jint,
    entropy: JByteArray,
    attempt: jbyte,
) -> jbyteArray {
    jni_guard!(env, std::ptr::null_mut(), {
    let return_error_local = |env: &mut JNIEnv, error_msg: &str| -> jbyteArray {
        let _ = env.throw_new("java/lang/RuntimeException", error_msg);
        std::ptr::null_mut()
    };

    let secret_data = match env.convert_byte_array(&secret_bytes) {
        Ok(data) => data,
        Err(_) => return return_error_local(&mut env, "Failed to convert secret data"),
    };
    let key_bytes = match env.convert_byte_array(&ring_keys) {
        Ok(data) => data,
        Err(_) => return return_error_local(&mut env, "Failed to convert ring keys"),
    };
    let entropy_data = match env.convert_byte_array(&entropy) {
        Ok(data) => data,
        Err(_) => return return_error_local(&mut env, "Failed to convert entropy"),
    };

    const PUBLIC_KEY_SIZE: usize = 32;
    let expected_length = (ring_size as usize) * PUBLIC_KEY_SIZE;
    if key_bytes.len() != expected_length {
        return return_error_local(
            &mut env,
            &format!(
                "Invalid ring keys length: expected {}, got {}",
                expected_length,
                key_bytes.len()
            ),
        );
    }
    if prover_index < 0 || prover_index >= ring_size {
        return return_error_local(&mut env, "Prover index out of range");
    }

    let secret = match BanderSecret::deserialize_compressed(&secret_data[..]) {
        Ok(s) => s,
        Err(_) => return return_error_local(&mut env, "Failed to deserialize secret key"),
    };

    // Parse the ring exactly like the verifier-commitment path (padding
    // point for undecodable keys).
    let mut ring = Vec::with_capacity(ring_size as usize);
    for i in 0..ring_size as usize {
        let key_slice = &key_bytes[i * PUBLIC_KEY_SIZE..(i + 1) * PUBLIC_KEY_SIZE];
        match BanderPublic::deserialize_compressed_unchecked(&mut &key_slice[..]) {
            Ok(public_key) => ring.push(public_key),
            Err(_e) => ring.push(BanderPublic::padding()),
        }
    }

    let input_data = [b"jam_ticket_seal", &entropy_data[..], &[attempt as u8]].concat();
    let io = secret.vrf_io(vrf_input_point(&input_data));

    let ring_ctx = match ring_context(ring_size) {
        Ok(ctx) => ctx,
        Err(e) => return return_error_local(&mut env, &e.to_string()),
    };
    let prover_key = match ring_ctx.prover_key(&ring) {
        Ok(k) => k,
        Err(e) => return return_error_local(&mut env, &format!("Failed to build prover key: {:?}", e)),
    };
    let prover = ring_ctx.ring_context().ring_prover(prover_key, prover_index as usize);

    let proof = match std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
        secret.prove_ring(io, [], &prover)
    })) {
        Ok(p) => p,
        Err(_) => return return_error_local(&mut env, "Panic during ring proof generation"),
    };

    let signature = RingVrfSignature { output: io.output, proof };
    let mut buf = Vec::new();
    if signature.serialize_compressed(&mut buf).is_err() {
        return return_error_local(&mut env, "Failed to serialize ring signature");
    }

    match env.byte_array_from_slice(&buf) {
        Ok(array) => array.into_raw(),
        Err(_) => return_error_local(&mut env, "Failed to create output array"),
    }
    })
}

#[no_mangle]
pub extern "system" fn Java_io_forge_jam_vrfs_BandersnatchWrapper_verifierRingVrfVerify(
    mut env: JNIEnv,
    _class: JClass,
    entropy: JByteArray,
    attempt: jbyte,
    signature: JByteArray,
    commitment: JByteArray,
    ring_size: jint,
) -> jbyteArray {
    jni_guard!(env, std::ptr::null_mut(), {
    let return_error = |env: &mut JNIEnv, error_msg: &str| -> jbyteArray {
        let _ = env.throw_new("java/lang/RuntimeException", error_msg);
        match env.byte_array_from_slice(&ERROR_RESULT) {
            Ok(array) => array.into_raw(),
            Err(_) => std::ptr::null_mut(),
        }
    };

    // Convert input parameters
    let entropy_data = match env.convert_byte_array(entropy) {
        Ok(data) => data,
        Err(_) => return return_error(&mut env, "Failed to convert entropy data"),
    };

    let signature_data = match env.convert_byte_array(signature) {
        Ok(data) => data,
        Err(_) => return return_error(&mut env, "Failed to convert signature data"),
    };

    let commitment_data = match env.convert_byte_array(commitment) {
        Ok(data) => data,
        Err(_) => return return_error(&mut env, "Failed to convert commitment data"),
    };

    let attempt_value = attempt as u8;

    // Perform verification
    match Verifier::ring_vrf_verify(
        &entropy_data,
        attempt_value,
        &signature_data,
        &commitment_data,
        ring_size,
    ) {
        Ok(output_hash) => match env.byte_array_from_slice(&output_hash) {
            Ok(array) => array.into_raw(),
            Err(_) => return_error(&mut env, "Failed to create output array"),
        },
        Err(e) => return_error(&mut env, &e.to_string()),
    }
    })
}

/// Verifies a block's ticket signatures together (see `Verifier::ring_vrf_verify_batch`). `attempts` has one byte
/// per ticket and `signatures` the signatures one after another. Returns the 32-byte VRF outputs in order, or
/// throws if any ticket fails.
#[no_mangle]
pub extern "system" fn Java_io_forge_jam_vrfs_BandersnatchWrapper_verifierRingVrfVerifyBatch(
    mut env: JNIEnv,
    _class: JClass,
    entropy: JByteArray,
    attempts: JByteArray,
    signatures: JByteArray,
    commitment: JByteArray,
    ring_size: jint,
) -> jbyteArray {
    jni_guard!(env, std::ptr::null_mut(), {
    let return_error = |env: &mut JNIEnv, error_msg: &str| -> jbyteArray {
        let _ = env.throw_new("java/lang/RuntimeException", error_msg);
        std::ptr::null_mut()
    };
    let inputs = [entropy, attempts, signatures, commitment].map(|array| env.convert_byte_array(array).ok());
    let [Some(entropy), Some(attempts), Some(signatures), Some(commitment)] = inputs else {
        return return_error(&mut env, "Failed to convert input data");
    };
    match Verifier::ring_vrf_verify_batch(&entropy, &attempts, &signatures, &commitment, ring_size) {
        Ok(outputs) => match env.byte_array_from_slice(&outputs) {
            Ok(array) => array.into_raw(),
            Err(_) => return_error(&mut env, "Failed to create output array"),
        },
        Err(e) => return_error(&mut env, &e.to_string()),
    }
    })
}

/// Bandersnatch signature (Thin VRF): 32 output + 32 R + 32 s = 96 bytes.
#[derive(CanonicalSerialize, CanonicalDeserialize)]
struct ThinVrfSignature {
    output: BanderOutput,
    proof: ThinProof,
}

type BanderAffine = ark_ec_vrfs::AffinePoint<BandersnatchSha512Ell2>;
type BanderBase = <BanderAffine as AffineRepr>::BaseField;

/// Montgomery `u`-coordinate of a point of order 2 at infinity: `(2*sqrt(a*d) - a - d) / (a - d)`.
fn two_torsion_u() -> &'static BanderBase {
    use ark_ec_vrfs::reexports::ark_ec::twisted_edwards::TECurveConfig;
    use ark_ec_vrfs::reexports::ark_ff::{AdditiveGroup, Field};
    type Config = <BanderAffine as AffineRepr>::Config;
    static E: OnceLock<BanderBase> = OnceLock::new();
    E.get_or_init(|| {
        let (a, d) = (<Config as TECurveConfig>::COEFF_A, <Config as TECurveConfig>::COEFF_D);
        let root = (a * d).sqrt().expect("a*d is a square on Bandersnatch");
        (root.double() - a - d) / (a - d)
    })
}

/// Whether `p` is in the prime-order subgroup: the same answer as arkworks' group-order check, for the cost of
/// two Legendre symbols. The subgroup is exactly the doubles, and a point is a double when its 2-descent
/// characters match the identity's. Where a symbol is zero the group-order check decides.
fn in_prime_subgroup(p: &BanderAffine) -> bool {
    use ark_ec_vrfs::reexports::ark_ec::twisted_edwards::TECurveConfig;
    use ark_ec_vrfs::reexports::ark_ff::{Field, LegendreSymbol, One};
    type Config = <BanderAffine as AffineRepr>::Config;
    let one = BanderBase::one();
    let first = (one - <Config as TECurveConfig>::COEFF_A * p.x.square()).legendre();
    if first == LegendreSymbol::QuadraticNonResidue {
        return false;
    }
    let second = ((one - p.y) * ((one + p.y) - *two_torsion_u() * (one - p.y))).legendre();
    match (first, second) {
        (LegendreSymbol::QuadraticResidue, LegendreSymbol::QuadraticNonResidue) => true,
        (LegendreSymbol::QuadraticResidue, LegendreSymbol::QuadraticResidue) => false,
        _ => p.is_in_correct_subgroup_assuming_on_curve(),
    }
}

/// Decodes a Thin VRF signature with the same accept/reject behaviour as
/// `ThinVrfSignature::deserialize_compressed`, using [`in_prime_subgroup`] for both points. ark-vrf's verifier
/// does not re-check subgroup membership, so every check of the checked decoder is made here.
fn decode_thin_signature(bytes: &[u8]) -> Option<ThinVrfSignature> {
    // The output point must not be the identity.
    let output = BanderOutput::deserialize_compressed_unchecked(bytes.get(..32)?).ok()?;
    let point = output.point();
    if point.is_zero() || !point.is_on_curve() || !in_prime_subgroup(&point) {
        return None;
    }
    // `R` must be canonically encoded; the identity is a legal `R`.
    let r_bytes = bytes.get(32..64)?;
    let r = BanderAffine::deserialize_compressed_unchecked(r_bytes).ok()?;
    let mut canonical = [0u8; 32];
    r.serialize_compressed(&mut canonical[..]).ok()?;
    if canonical != r_bytes || !r.is_on_curve() || !in_prime_subgroup(&r) {
        return None;
    }
    // Rebuild the proof from `R` uncompressed, which avoids a second square root.
    let mut proof = [0u8; 96];
    if r.uncompressed_size() != 64 {
        return None;
    }
    r.serialize_uncompressed(&mut proof[..64]).ok()?;
    proof[64..].copy_from_slice(bytes.get(64..96)?);
    let proof = ThinProof::deserialize_uncompressed_unchecked(&proof[..]).ok()?;
    Some(ThinVrfSignature { output, proof })
}

/// Seal and entropy source of one block, with room for a second block.
const VERIFY_POOLS: usize = 4;

/// One-thread rayon pools for [`thin_verify_signature`]. Called outside a pool, arkworks' `parallel` feature
/// spreads the verifier's batch normalisation over the global pool, which doubles its cost. Empty if no thread
/// could be started.
fn verify_pools() -> &'static [Mutex<rayon::ThreadPool>] {
    static POOLS: OnceLock<Vec<Mutex<rayon::ThreadPool>>> = OnceLock::new();
    POOLS.get_or_init(|| {
        (0..VERIFY_POOLS)
            .filter_map(|i| {
                rayon::ThreadPoolBuilder::new()
                    .num_threads(1)
                    .thread_name(move |_| format!("bandersnatch-verify-{i}"))
                    .build()
                    .ok()
            })
            .map(Mutex::new)
            .collect()
    })
}

/// Runs `job` with a free pool, waiting for one in turn if all are taken, or with none if there are no pools.
fn with_verify_pool<T>(job: impl FnOnce(Option<&rayon::ThreadPool>) -> T) -> T {
    use std::sync::atomic::{AtomicUsize, Ordering};
    use std::sync::TryLockError;
    static NEXT: AtomicUsize = AtomicUsize::new(0);
    let pools = verify_pools();
    if pools.is_empty() {
        return job(None);
    }
    for pool in pools {
        match pool.try_lock() {
            Ok(free) => return job(Some(&free)),
            // A panicked job leaves the pool usable.
            Err(TryLockError::Poisoned(free)) => return job(Some(&free.into_inner())),
            Err(TryLockError::WouldBlock) => {},
        }
    }
    let turn = NEXT.fetch_add(1, Ordering::Relaxed) % pools.len();
    job(Some(&lock(&pools[turn])))
}

/// Error messages of the JNI entry.
const BAD_SIGNATURE: &str = "Failed to deserialize signature";
const BAD_INPUT: &str = "Failed to hash the VRF input to the curve";
const BAD_PROOF: &str = "Bandersnatch signature verification failed";

/// Verifies the Thin VRF signature `sig` by `public` and returns the output point. With `on_caller` the calling
/// thread decodes and hashes to the curve; otherwise a pool thread decodes while the caller hashes. The
/// verification equation runs on a pool thread either way.
fn thin_verify_signature(
    public: &BanderPublic,
    input_data: &[u8],
    aux: &[u8],
    sig: &[u8],
    on_caller: bool,
) -> Result<BanderOutput, &'static str> {
    let verify = |sig: &ThinVrfSignature, input: BanderInput| {
        let io = VrfIo { input, output: sig.output };
        public.verify_thin(io, aux, &sig.proof).map_err(|_| BAD_PROOF)
    };
    if on_caller {
        let sig = decode_thin_signature(sig).ok_or(BAD_SIGNATURE)?;
        let input = input_point(input_data).ok_or(BAD_INPUT)?;
        with_verify_pool(|pool| match pool {
            Some(pool) => pool.install(|| verify(&sig, input)),
            None => verify(&sig, input),
        })?;
        return Ok(sig.output);
    }
    with_verify_pool(|pool| {
        let Some(pool) = pool else {
            let sig = decode_thin_signature(sig).ok_or(BAD_SIGNATURE)?;
            let input = input_point(input_data).ok_or(BAD_INPUT)?;
            return verify(&sig, input).map(|_| sig.output);
        };
        // The scope waits for the decoding job, so the borrowed signature bytes outlive it.
        let (input, decoded) = pool.in_place_scope(|scope| {
            let (sender, decoded) = std::sync::mpsc::sync_channel(1);
            scope.spawn(move |_| {
                let _ = sender.send(std::panic::catch_unwind(|| decode_thin_signature(sig)));
            });
            let input = input_point(input_data);
            (input, decoded.recv())
        });
        let sig = match decoded {
            Ok(Ok(sig)) => sig.ok_or(BAD_SIGNATURE)?,
            Ok(Err(panic)) => std::panic::resume_unwind(panic),
            Err(_) => panic!("the signature decoding job was dropped"),
        };
        let input = input.ok_or(BAD_INPUT)?;
        pool.install(|| verify(&sig, input))?;
        Ok(sig.output)
    })
}

/// Y(o): the first 32 bytes of the output hash.
fn output_hash(output: &BanderOutput) -> [u8; 32] {
    output.hash::<32>()
}

/// Input points of VRF inputs that come back, by their data. A fallback seal's input is the same for a whole
/// epoch and a ticket seal's one of a few, while an entropy source's is new with every block. Hashing to the curve
/// is a quarter of a verification, so an input is kept from the second time it is seen: the repeating ones are
/// then found here, and the ones seen once never fill the table.
struct InputPoints {
    points: HashMap<Vec<u8>, BanderInput>,
    /// Fingerprints of inputs seen once, the oldest overwritten first.
    seen_once: [u64; 16],
    next: usize,
}
const INPUT_POINTS_MAX: usize = 64;

fn input_point(data: &[u8]) -> Option<BanderInput> {
    use std::hash::{BuildHasher, Hasher};
    static INPUTS: OnceLock<(Mutex<InputPoints>, std::collections::hash_map::RandomState)> = OnceLock::new();
    let (inputs, hasher) = INPUTS.get_or_init(|| {
        let empty = InputPoints { points: HashMap::new(), seen_once: [0; 16], next: 0 };
        (Mutex::new(empty), std::collections::hash_map::RandomState::new())
    });
    if let Some(point) = lock(inputs).points.get(data) {
        return Some(*point);
    }
    let point = BanderInput::new(data).ok()?;
    let mut h = hasher.build_hasher();
    h.write(data);
    let fingerprint = h.finish();
    let mut inputs = lock(inputs);
    if inputs.seen_once.contains(&fingerprint) {
        if inputs.points.len() >= INPUT_POINTS_MAX {
            inputs.points.clear();
        }
        inputs.points.insert(data.to_vec(), point);
    } else {
        let at = inputs.next;
        inputs.seen_once[at] = fingerprint;
        inputs.next = (at + 1) % inputs.seen_once.len();
    }
    Some(point)
}

/// Create a secret key from a 32-byte seed
#[no_mangle]
pub extern "system" fn Java_io_forge_jam_vrfs_BandersnatchWrapper_secretFromSeed(
    mut env: JNIEnv,
    _class: JClass,
    seed: JByteArray,
) -> jbyteArray {
    jni_guard!(env, std::ptr::null_mut(), {
    let return_error_local = |env: &mut JNIEnv, error_msg: &str| -> jbyteArray {
        let _ = env.throw_new("java/lang/RuntimeException", error_msg);
        std::ptr::null_mut()
    };

    let seed_data = match env.convert_byte_array(&seed) {
        Ok(data) => data,
        Err(_) => return return_error_local(&mut env, "Failed to convert seed data"),
    };

    if seed_data.len() != 32 {
        return return_error_local(&mut env, "Seed must be exactly 32 bytes");
    }

    let seed: [u8; 32] = match seed_data[..].try_into() {
        Ok(s) => s,
        Err(_) => return return_error_local(&mut env, "Seed must be exactly 32 bytes"),
    };
    let secret = BanderSecret::from_seed(seed);

    // Serialize the secret key (scalar)
    let mut buf = Vec::new();
    if secret.serialize_compressed(&mut buf).is_err() {
        return return_error_local(&mut env, "Failed to serialize secret key");
    }

    match env.byte_array_from_slice(&buf) {
        Ok(array) => array.into_raw(),
        Err(_) => return_error_local(&mut env, "Failed to create output array"),
    }
    })
}

/// Get the public key from a secret key (serialized)
#[no_mangle]
pub extern "system" fn Java_io_forge_jam_vrfs_BandersnatchWrapper_publicFromSecret(
    mut env: JNIEnv,
    _class: JClass,
    secret_bytes: JByteArray,
) -> jbyteArray {
    jni_guard!(env, std::ptr::null_mut(), {
    let return_error_local = |env: &mut JNIEnv, error_msg: &str| -> jbyteArray {
        let _ = env.throw_new("java/lang/RuntimeException", error_msg);
        std::ptr::null_mut()
    };

    let secret_data = match env.convert_byte_array(&secret_bytes) {
        Ok(data) => data,
        Err(_) => return return_error_local(&mut env, "Failed to convert secret data"),
    };

    let secret = match BanderSecret::deserialize_compressed(&secret_data[..]) {
        Ok(s) => s,
        Err(_) => return return_error_local(&mut env, "Failed to deserialize secret key"),
    };

    let public = secret.public();

    let mut buf = Vec::new();
    if public.serialize_compressed(&mut buf).is_err() {
        return return_error_local(&mut env, "Failed to serialize public key");
    }

    match env.byte_array_from_slice(&buf) {
        Ok(array) => array.into_raw(),
        Err(_) => return_error_local(&mut env, "Failed to create output array"),
    }
    })
}

/// Bandersnatch signature (Thin VRF) - creates a 96-byte signature
#[no_mangle]
pub extern "system" fn Java_io_forge_jam_vrfs_BandersnatchWrapper_thinVrfSign(
    mut env: JNIEnv,
    _class: JClass,
    secret_bytes: JByteArray,
    vrf_input: JByteArray,
    aux_data: JByteArray,
) -> jbyteArray {
    jni_guard!(env, std::ptr::null_mut(), {
    let return_error_local = |env: &mut JNIEnv, error_msg: &str| -> jbyteArray {
        let _ = env.throw_new("java/lang/RuntimeException", error_msg);
        std::ptr::null_mut()
    };

    let secret_data = match env.convert_byte_array(&secret_bytes) {
        Ok(data) => data,
        Err(_) => return return_error_local(&mut env, "Failed to convert secret data"),
    };

    let vrf_input_data = match env.convert_byte_array(&vrf_input) {
        Ok(data) => data,
        Err(_) => return return_error_local(&mut env, "Failed to convert VRF input data"),
    };

    let aux = match env.convert_byte_array(&aux_data) {
        Ok(data) => data,
        Err(_) => return return_error_local(&mut env, "Failed to convert aux data"),
    };

    let secret = match BanderSecret::deserialize_compressed(&secret_data[..]) {
        Ok(s) => s,
        Err(_) => return return_error_local(&mut env, "Failed to deserialize secret key"),
    };

    let io = secret.vrf_io(vrf_input_point(&vrf_input_data));
    let proof = secret.prove_thin(io, &aux);

    let signature = ThinVrfSignature { output: io.output, proof };
    let mut buf = Vec::new();
    if signature.serialize_compressed(&mut buf).is_err() {
        return return_error_local(&mut env, "Failed to serialize signature");
    }

    match env.byte_array_from_slice(&buf) {
        Ok(array) => array.into_raw(),
        Err(_) => return_error_local(&mut env, "Failed to create output array"),
    }
    })
}

/// Bandersnatch signature (Thin VRF) verify - verifies signature and returns 32-byte output hash
#[no_mangle]
pub extern "system" fn Java_io_forge_jam_vrfs_BandersnatchWrapper_thinVrfVerify(
    env: JNIEnv,
    _class: JClass,
    public_bytes: JByteArray,
    vrf_input: JByteArray,
    aux_data: JByteArray,
    signature: JByteArray,
) -> jbyteArray {
    thin_vrf_verify_entry(env, public_bytes, vrf_input, aux_data, signature, false)
}

/// As `thinVrfVerify`, decoding and hashing on the calling thread. Used by block import.
#[no_mangle]
pub extern "system" fn Java_io_forge_jam_vrfs_BandersnatchWrapper_thinVrfVerifyOnCaller(
    env: JNIEnv,
    _class: JClass,
    public_bytes: JByteArray,
    vrf_input: JByteArray,
    aux_data: JByteArray,
    signature: JByteArray,
) -> jbyteArray {
    thin_vrf_verify_entry(env, public_bytes, vrf_input, aux_data, signature, true)
}

fn thin_vrf_verify_entry(
    mut env: JNIEnv,
    public_bytes: JByteArray,
    vrf_input: JByteArray,
    aux_data: JByteArray,
    signature: JByteArray,
    on_caller: bool,
) -> jbyteArray {
    jni_guard!(env, std::ptr::null_mut(), {
    let return_error_local = |env: &mut JNIEnv, error_msg: &str| -> jbyteArray {
        let _ = env.throw_new("java/lang/RuntimeException", error_msg);
        match env.byte_array_from_slice(&ERROR_RESULT) {
            Ok(array) => array.into_raw(),
            Err(_) => std::ptr::null_mut(),
        }
    };

    let public_data = match env.convert_byte_array(&public_bytes) {
        Ok(data) => data,
        Err(_) => return return_error_local(&mut env, "Failed to convert public key data"),
    };

    let vrf_input_data = match env.convert_byte_array(&vrf_input) {
        Ok(data) => data,
        Err(_) => return return_error_local(&mut env, "Failed to convert VRF input data"),
    };

    let aux = match env.convert_byte_array(&aux_data) {
        Ok(data) => data,
        Err(_) => return return_error_local(&mut env, "Failed to convert aux data"),
    };

    let sig_data = match env.convert_byte_array(&signature) {
        Ok(data) => data,
        Err(_) => return return_error_local(&mut env, "Failed to convert signature data"),
    };

    let public = match checked_public(&public_data[..]) {
        Some(p) => p,
        None => return return_error_local(&mut env, "Failed to deserialize public key"),
    };

    let output = match thin_verify_signature(&public, &vrf_input_data, &aux, &sig_data, on_caller) {
        Ok(o) => o,
        Err(why) => return return_error_local(&mut env, why),
    };

    match env.byte_array_from_slice(&output_hash(&output)) {
        Ok(array) => array.into_raw(),
        Err(_) => return_error_local(&mut env, "Failed to create output array"),
    }
    })
}

/// Get VRF output directly from secret key and input (without creating signature)
#[no_mangle]
pub extern "system" fn Java_io_forge_jam_vrfs_BandersnatchWrapper_getVrfOutput(
    mut env: JNIEnv,
    _class: JClass,
    secret_bytes: JByteArray,
    vrf_input: JByteArray,
) -> jbyteArray {
    jni_guard!(env, std::ptr::null_mut(), {
    let return_error_local = |env: &mut JNIEnv, error_msg: &str| -> jbyteArray {
        let _ = env.throw_new("java/lang/RuntimeException", error_msg);
        match env.byte_array_from_slice(&ERROR_RESULT) {
            Ok(array) => array.into_raw(),
            Err(_) => std::ptr::null_mut(),
        }
    };

    let secret_data = match env.convert_byte_array(&secret_bytes) {
        Ok(data) => data,
        Err(_) => return return_error_local(&mut env, "Failed to convert secret data"),
    };

    let vrf_input_data = match env.convert_byte_array(&vrf_input) {
        Ok(data) => data,
        Err(_) => return return_error_local(&mut env, "Failed to convert VRF input data"),
    };

    let secret = match BanderSecret::deserialize_compressed(&secret_data[..]) {
        Ok(s) => s,
        Err(_) => return return_error_local(&mut env, "Failed to deserialize secret key"),
    };

    let output = secret.output(vrf_input_point(&vrf_input_data));

    match env.byte_array_from_slice(&output_hash(&output)) {
        Ok(array) => array.into_raw(),
        Err(_) => return_error_local(&mut env, "Failed to create output array"),
    }
    })
}

/// Extract the VRF output from a Bandersnatch (Thin VRF) signature.
/// The signature is 96 bytes and the output is 32 bytes.
#[no_mangle]
pub extern "system" fn Java_io_forge_jam_vrfs_BandersnatchWrapper_getThinVrfOutput(
    mut env: JNIEnv,
    _class: JClass,
    signature: JByteArray,
) -> jbyteArray {
    jni_guard!(env, std::ptr::null_mut(), {
    let return_error_local = |env: &mut JNIEnv, error_msg: &str| -> jbyteArray {
        let _ = env.throw_new("java/lang/RuntimeException", error_msg);
        match env.byte_array_from_slice(&ERROR_RESULT) {
            Ok(array) => array.into_raw(),
            Err(_) => std::ptr::null_mut(),
        }
    };

    // Get signature bytes
    let signature_data: Vec<u8> = match env.convert_byte_array(&signature) {
        Ok(data) => data,
        Err(_) => return return_error_local(&mut env, "Failed to convert signature data"),
    };

    if signature_data.len() < 96 {
        return return_error_local(&mut env, "Signature must be at least 96 bytes");
    }

    let signature = match ThinVrfSignature::deserialize_compressed_unchecked(&signature_data[..]) {
        Ok(sig) => sig,
        Err(_) => return return_error_local(&mut env, "Failed to deserialize Bandersnatch signature"),
    };

    match env.byte_array_from_slice(&output_hash(&signature.output)) {
        Ok(array) => array.into_raw(),
        Err(_) => return_error_local(&mut env, "Failed to create output array"),
    }
    })
}

#[no_mangle]
pub extern "system" fn Java_io_forge_jam_vrfs_BandersnatchWrapper_getRingVrfOutput(
    mut env: JNIEnv,
    _class: JClass,
    signature: JByteArray,
) -> jbyteArray {
    jni_guard!(env, std::ptr::null_mut(), {
    let sig = match env.convert_byte_array(&signature) {
        Ok(data) => data,
        Err(_) => return throw_exception(&mut env, "Failed to convert signature data"),
    };
    if sig.len() < 32 {
        return throw_exception(&mut env, "Ring VRF signature too short");
    }
    let output = match BanderOutput::deserialize_compressed(&sig[..32]) {
        Ok(o) => o,
        Err(_) => return throw_exception(&mut env, "Invalid ring VRF output point"),
    };
    match env.byte_array_from_slice(&output_hash(&output)) {
        Ok(array) => array.into_raw(),
        Err(_) => throw_exception(&mut env, "Failed to create output array"),
    }
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use ark_ec_vrfs::reexports::ark_ff::Zero;
    use ark_serialize::{CanonicalDeserialize, CanonicalSerialize};

    #[test]
    fn test_zeros_key_becomes_padding_point() {
        // All zeros should fail to deserialize and be replaced with padding point
        let zeros = [0u8; 32];

        let result = BanderPublic::deserialize_compressed(&zeros[..]);

        match &result {
            Ok(_) => println!("WARNING: Zeros deserializes OK - may need explicit check"),
            Err(e) => println!("GOOD: Zeros fails to deserialize: {:?}", e),
        }

        // Check what we'd actually use in ring construction
        let point_for_ring = match BanderPublic::deserialize_compressed(&zeros[..]) {
            Ok(pk) => pk,
            Err(_) => BanderPublic::padding(),
        };

        // Serialize the padding point
        let padding = BanderPublic::padding();
        let mut padding_buf = Vec::new();
        padding.serialize_compressed(&mut padding_buf).unwrap();

        // Serialize what we got
        let mut actual_buf = Vec::new();
        point_for_ring
            .serialize_compressed(&mut actual_buf)
            .unwrap();

        println!("Padding point:     {}", hex::encode(&padding_buf));
        println!("Actual used point: {}", hex::encode(&actual_buf));

        // Bandersnatch VRF spec draft 35 section 5: y = 3087..5354 little-endian, x sign bit set.
        let expected = "da5ca18e76fbd5467319795e26fd80f0b9cf7fc888d995348b7ff299197a42c4";
        println!("Expected padding:  {}", expected);

        assert_eq!(
            hex::encode(&padding_buf),
            expected,
            "Padding point should match spec"
        );
    }

    #[test]
    fn input_point_is_the_hashed_point_whether_kept_or_not() {
        // Each input several times over, so every one is computed, noted, kept and then found; and more distinct
        // inputs than the table holds, so it is emptied and refilled on the way.
        for round in 0..4 {
            for i in 0..200u32 {
                let data = [b"jam_fallback_seal".as_slice(), &i.to_le_bytes()].concat();
                assert_eq!(input_point(&data), BanderInput::new(&data).ok(), "input {i}, round {round}");
            }
        }
        assert_eq!(input_point(b""), BanderInput::new(b"").ok());
    }

    #[test]
    fn checked_public_caches_valid_keys_and_rejects_bad_ones() {
        let secret = BanderSecret::from_seed([7u8; 32]);
        let mut bytes = Vec::new();
        secret.public().serialize_compressed(&mut bytes).unwrap();
        let first = checked_public(&bytes).expect("valid key");
        let again = checked_public(&bytes).expect("cached key");
        assert_eq!(first, again);
        assert_eq!(first, secret.public());

        // Not a point on the curve, and the wrong length: rejected every time, never cached.
        let bad = [0xffu8; 32];
        assert!(checked_public(&bad).is_none());
        assert!(checked_public(&bad).is_none());
        assert!(checked_public(&bytes[..31]).is_none());
    }

    #[test]
    fn in_prime_subgroup_agrees_with_the_group_order_check() {
        use ark_ec_vrfs::reexports::ark_ec::CurveGroup;
        use ark_ec_vrfs::reexports::ark_ff::One;
        use rand_chacha::rand_core::{RngCore, SeedableRng};
        let mut rng = rand_chacha::ChaCha20Rng::from_seed([1u8; 32]);
        let (mut inside, mut outside) = (0, 0);
        while inside + outside < 20_000 {
            let mut bytes = [0u8; 32];
            rng.fill_bytes(&mut bytes);
            let Ok(p) = BanderAffine::deserialize_compressed_unchecked(&bytes[..]) else { continue };
            assert!(p.is_on_curve());
            let expected = p.is_in_correct_subgroup_assuming_on_curve();
            assert_eq!(in_prime_subgroup(&p), expected, "point {}", hex::encode(bytes));
            if expected { inside += 1 } else { outside += 1 }
        }
        assert!(inside > 4000 && outside > 13000, "{inside} inside, {outside} outside");

        // The identity, the point of order 2, and subgroup points moved by it.
        let identity = BanderAffine::zero();
        let order_two = BanderAffine::new_unchecked(BanderBase::zero(), -BanderBase::one());
        assert!(order_two.is_on_curve() && !order_two.is_in_correct_subgroup_assuming_on_curve());
        assert!(in_prime_subgroup(&identity));
        assert!(!in_prime_subgroup(&order_two));
        for i in 0..200u8 {
            let p = BanderSecret::from_seed([i; 32]).public().point();
            assert!(in_prime_subgroup(&p));
            assert!(!in_prime_subgroup(&(p + order_two).into_affine()));
        }
    }

    /// The reference: ark-vrf's checked decoder and verifier.
    fn library_verify(public: &BanderPublic, input_data: &[u8], aux: &[u8], sig: &[u8]) -> Option<BanderOutput> {
        let sig = ThinVrfSignature::deserialize_compressed(sig).ok()?;
        let io = VrfIo { input: BanderInput::new(input_data).ok()?, output: sig.output };
        public.verify_thin(io, aux, &sig.proof).ok().map(|_| sig.output)
    }

    fn point_bytes(p: &BanderAffine) -> Vec<u8> {
        let mut bytes = Vec::new();
        p.serialize_compressed(&mut bytes).unwrap();
        bytes
    }

    #[test]
    fn thin_verify_signature_agrees_with_ark_vrf_on_signature_bytes() {
        use ark_ec_vrfs::reexports::ark_ec::CurveGroup;
        use ark_ec_vrfs::reexports::ark_ff::One;
        use rand_chacha::rand_core::{RngCore, SeedableRng};
        let mut rng = rand_chacha::ChaCha20Rng::from_seed([11u8; 32]);
        let identity = point_bytes(&BanderAffine::zero());
        let order_two = BanderAffine::new_unchecked(BanderBase::zero(), -BanderBase::one());
        let (mut accepted, mut rejected, mut decoded) = (0, 0, 0);
        for i in 0..24u8 {
            let secret = BanderSecret::from_seed([i; 32]);
            let other = BanderSecret::from_seed([i.wrapping_add(50); 32]);
            let data = [b"jam_fallback_seal".as_slice(), &[i; 32]].concat();
            let other_data = [b"jam_entropy".as_slice(), &[i; 32]].concat();
            let aux = vec![i; i as usize * 5];
            let io = secret.vrf_io(vrf_input_point(&data));
            let mut good = Vec::new();
            ThinVrfSignature { output: io.output, proof: secret.prove_thin(io, &aux) }.serialize_compressed(&mut good).unwrap();
            assert_eq!(good.len(), 96);

            let mut candidates = vec![good.clone(), good[..95].to_vec(), good[..64].to_vec(), good[..32].to_vec(), Vec::new()];
            // Trailing bytes are ignored.
            candidates.push([good.as_slice(), &[1, 2, 3]].concat());
            // Another signer's output with this proof, and the reverse.
            let foreign = other.vrf_io(vrf_input_point(&data));
            let mut foreign_sig = Vec::new();
            ThinVrfSignature { output: foreign.output, proof: other.prove_thin(foreign, &aux) }
                .serialize_compressed(&mut foreign_sig)
                .unwrap();
            candidates.push([&foreign_sig[..32], &good[32..]].concat());
            candidates.push([&good[..32], &foreign_sig[32..]].concat());
            // Each point as the identity, a non-canonical identity, the point of order 2, itself moved out of the
            // subgroup, with its sign flipped, and as an out-of-range `y`.
            let good_output = io.output.point();
            let good_r = BanderAffine::deserialize_compressed(&good[32..64]).unwrap();
            for (at, point) in [(0, good_output), (32, good_r)] {
                let mut signed_identity = identity.clone();
                signed_identity[31] |= 0x80;
                let moved = point_bytes(&(point + order_two).into_affine());
                let mut flipped_sign = good[at..at + 32].to_vec();
                flipped_sign[31] ^= 0x80;
                for bytes in [&identity, &signed_identity, &point_bytes(&order_two), &moved, &flipped_sign, &vec![0xff; 32]] {
                    let mut bad = good.clone();
                    bad[at..at + 32].copy_from_slice(bytes);
                    candidates.push(bad);
                }
            }
            // Response scalars at and over the group order's width.
            for top in [0x1c, 0x1d, 0x7f, 0xff] {
                let mut bad = good.clone();
                bad[95] = top;
                if bad != good {
                    candidates.push(bad);
                }
            }
            // Every byte flipped once.
            for at in 0..96 {
                let mut bad = good.clone();
                bad[at] ^= 1 << (rng.next_u32() % 8);
                candidates.push(bad);
            }
            for _ in 0..40 {
                let mut random = vec![0u8; 96];
                rng.fill_bytes(&mut random);
                candidates.push(random);
            }
            // Random output points and random `R`.
            for at in [0, 32] {
                for _ in 0..40 {
                    let mut bad = good.clone();
                    rng.fill_bytes(&mut bad[at..at + 32]);
                    candidates.push(bad);
                }
            }

            for sig in &candidates {
                let checked = ThinVrfSignature::deserialize_compressed(&sig[..]).ok();
                let fast = decode_thin_signature(sig);
                assert_eq!(fast.is_some(), checked.is_some(), "decoding {}", hex::encode(sig));
                if let (Some(fast), Some(checked)) = (fast, checked) {
                    let (mut a, mut b) = (Vec::new(), Vec::new());
                    fast.serialize_compressed(&mut a).unwrap();
                    checked.serialize_compressed(&mut b).unwrap();
                    assert_eq!(a, b);
                    assert_eq!(a[..], sig[..96]);
                    decoded += 1;
                }
                for public in [secret.public(), other.public()] {
                    for (d, ad) in [(&data, &aux), (&other_data, &aux), (&data, &other_data)] {
                        let expected = library_verify(&public, d, ad, sig);
                        let got = thin_verify_signature(&public, d, ad, sig, false).ok();
                        assert_eq!(got, expected, "signature {}", hex::encode(sig));
                        let on_caller = thin_verify_signature(&public, d, ad, sig, true).ok();
                        assert_eq!(on_caller, expected, "on caller, signature {}", hex::encode(sig));
                        if expected.is_some() { accepted += 1 } else { rejected += 1 }
                    }
                }
            }
        }
        // Per signer: the good signature and the one with trailing bytes.
        assert_eq!(accepted, 24 * 2);
        assert!(rejected > 24 * 1400);
        assert!(decoded > 24 * 40, "{decoded} decoded");
    }

    #[test]
    fn thin_verify_signature_is_safe_from_many_threads() {
        let cases: Vec<_> = (0..16u8)
            .map(|i| {
                let secret = BanderSecret::from_seed([i.wrapping_add(100); 32]);
                let data = [b"jam_entropy".as_slice(), &[i; 32]].concat();
                let io = secret.vrf_io(vrf_input_point(&data));
                let mut sig = Vec::new();
                ThinVrfSignature { output: io.output, proof: secret.prove_thin(io, [i]) }.serialize_compressed(&mut sig).unwrap();
                (secret.public(), data, sig, io.output)
            })
            .collect();
        std::thread::scope(|scope| {
            for t in 0..8usize {
                let cases = &cases;
                scope.spawn(move || {
                    for round in 0..50 {
                        let i = (t + round) % cases.len();
                        let (public, data, sig, output) = &cases[i];
                        let on_caller = (t + round) % 3 == 0;
                        assert_eq!(thin_verify_signature(public, data, &[i as u8], sig, on_caller).ok(), Some(*output));
                        let mut bad = sig.clone();
                        bad[(t * 7 + round) % 96] ^= 2;
                        assert!(thin_verify_signature(public, data, &[i as u8], &bad, on_caller).is_err());
                    }
                });
            }
        });
    }

    #[test]
    #[ignore]
    fn bench_thin_verify() {
        use std::time::Instant;
        let n = 64usize;
        let cases: Vec<_> = (0..n)
            .map(|i| {
                let secret = BanderSecret::from_seed([i as u8; 32]);
                let data = [b"jam_fallback_seal".as_slice(), &[i as u8; 32]].concat();
                let aux = vec![i as u8; 600];
                let io = secret.vrf_io(vrf_input_point(&data));
                let mut sig = Vec::new();
                ThinVrfSignature { output: io.output, proof: secret.prove_thin(io, &aux) }.serialize_compressed(&mut sig).unwrap();
                (secret.public(), data, aux, sig)
            })
            .collect();
        let time = |name: &str, f: &dyn Fn(&(BanderPublic, Vec<u8>, Vec<u8>, Vec<u8>))| {
            for c in &cases { f(c) }
            let rounds = 20;
            let start = Instant::now();
            for _ in 0..rounds {
                for c in &cases { f(c) }
            }
            println!("{name}: {:.1} us", start.elapsed().as_secs_f64() * 1e6 / (rounds * n) as f64);
        };
        time("library decode + verify", &|(p, d, a, s)| assert!(library_verify(p, d, a, s).is_some()));
        time("thin_verify_signature", &|(p, d, a, s)| assert!(thin_verify_signature(p, d, a, s, false).is_ok()));
        time("thin_verify_signature on caller", &|(p, d, a, s)| assert!(thin_verify_signature(p, d, a, s, true).is_ok()));
        time("checked decode", &|(_, _, _, s)| assert!(ThinVrfSignature::deserialize_compressed(&s[..]).is_ok()));
        time("fast decode", &|(_, _, _, s)| assert!(decode_thin_signature(s).is_some()));
        time("unchecked decode", &|(_, _, _, s)| assert!(ThinVrfSignature::deserialize_compressed_unchecked(&s[..]).is_ok()));
        time("one point decode", &|(_, _, _, s)| assert!(BanderAffine::deserialize_compressed_unchecked(&s[..32]).is_ok()));
        time("hash to curve", &|(_, d, _, _)| assert!(BanderInput::new(d).is_ok()));
        let decoded: Vec<_> = cases
            .iter()
            .map(|(p, d, a, s)| {
                let sig = ThinVrfSignature::deserialize_compressed(&s[..]).unwrap();
                (*p, VrfIo { input: BanderInput::new(d).unwrap(), output: sig.output }, a.clone(), sig.proof)
            })
            .collect();
        let rounds = 20;
        let start = Instant::now();
        for _ in 0..rounds {
            for (p, io, a, proof) in &decoded {
                assert!(p.verify_thin(*io, a, proof).is_ok());
            }
        }
        println!("verify_thin on decoded values: {:.1} us", start.elapsed().as_secs_f64() * 1e6 / (rounds * n) as f64);
        let pool = rayon::ThreadPoolBuilder::new().num_threads(1).build().unwrap();
        let start = Instant::now();
        for _ in 0..rounds {
            for (p, io, a, proof) in &decoded {
                assert!(pool.install(|| p.verify_thin(*io, a, proof).is_ok()));
            }
        }
        println!("verify_thin in a pool of one thread: {:.1} us", start.elapsed().as_secs_f64() * 1e6 / (rounds * n) as f64);
    }

    /// A ring of `size` keys set up from the SRS the node ships, its commitment, and a signer for each member.
    fn test_ring(size: usize) -> (Vec<u8>, Vec<BanderSecret>, Vec<BanderPublic>) {
        let srs = std::fs::read("../../src/main/resources/zcash-srs-2-11-uncompressed.bin").expect("SRS file");
        initialize_ring_context(&srs, size as jint).unwrap();
        let secrets: Vec<_> = (0..size)
            .map(|i| {
                let mut seed = [9u8; 32];
                seed[0] = i as u8;
                seed[1] = (i >> 8) as u8;
                BanderSecret::from_seed(seed)
            })
            .collect();
        let ring: Vec<_> = secrets.iter().map(|s| s.public()).collect();
        let mut commitment = Vec::new();
        Verifier::new(ring.clone(), size as jint).unwrap().commitment.serialize_compressed(&mut commitment).unwrap();
        (commitment, secrets, ring)
    }

    fn ticket_signature(size: usize, secrets: &[BanderSecret], ring: &[BanderPublic], who: usize, entropy: &[u8], attempt: u8) -> Vec<u8> {
        let ctx = ring_context(size as jint).unwrap();
        let prover = ctx.ring_context().ring_prover(ctx.prover_key(ring).unwrap(), who);
        let io = secrets[who].vrf_io(vrf_input_point(&[b"jam_ticket_seal", entropy, &[attempt]].concat()));
        let proof = secrets[who].prove_ring(io, [], &prover);
        let mut bytes = Vec::new();
        RingVrfSignature { output: io.output, proof }.serialize_compressed(&mut bytes).unwrap();
        bytes
    }

    #[test]
    #[ignore]
    fn bench_ring_batch_phases() {
        use ark_ec_vrfs::utils::te_sw_map::TEMapping;
        use ark_ec_vrfs::Suite;
        use rayon::prelude::*;
        use std::time::Instant;
        for (size, tickets) in [(6usize, 3usize), (1023, 16)] {
            let (commitment, secrets, ring) = test_ring(size);
            let entropy = [7u8; 32];
            let sigs: Vec<Vec<u8>> =
                (0..tickets).map(|i| ticket_signature(size, &secrets, &ring, (i * 61) % size, &entropy, 0)).collect();
            let verifier = ring_verifier(&commitment, size as jint).unwrap();
            let input = vrf_input_point(&[b"jam_ticket_seal".as_slice(), &entropy, &[0]].concat());
            let build = || {
                let mut pb = ark_ec_vrfs::pedersen::BatchVerifier::<BandersnatchSha512Ell2>::new();
                let mut rb = ark_ec_vrfs::ring::RingBatchVerifier::<BandersnatchSha512Ell2>::new(
                    verifier.pcs_vk().clone(),
                    w3f_ring_proof::ArkTranscript::new(<BandersnatchSha512Ell2 as Suite>::SUITE_ID),
                );
                let t0 = Instant::now();
                let decoded: Vec<_> = sigs.par_iter().map(|s| decode_ring_signature(s).unwrap()).collect();
                let decode = t0.elapsed();
                let items: Vec<_> = decoded
                    .into_par_iter()
                    .map(|t| {
                        let kc = t.pedersen.key_commitment().into_te().unwrap();
                        let io = VrfIo { input, output: t.output };
                        (
                            ark_ec_vrfs::pedersen::BatchItem::<BandersnatchSha512Ell2>::new(io, [], &t.pedersen),
                            w3f_ring_proof::multi_ring_batch_verifier::BatchItem::new(&*verifier, t.ring, kc),
                        )
                    })
                    .collect();
                for (p, r) in items {
                    pb.push_prepared(p);
                    rb.push_prepared(r);
                }
                (pb, rb, decode, t0.elapsed())
            };
            let med = |mut v: Vec<f64>| { v.sort_by(|a, b| a.partial_cmp(b).unwrap()); v[v.len() / 2] };
            let ms = |d: std::time::Duration| d.as_secs_f64() * 1e3;
            let (mut dec, mut prep, mut seq_p, mut seq_r, mut joined, mut whole) = (vec![], vec![], vec![], vec![], vec![], vec![]);
            for _ in 0..25 {
                let (pb, rb, d, p) = build();
                dec.push(ms(d)); prep.push(ms(p));
                let t = Instant::now(); assert!(pb.verify().is_ok()); seq_p.push(ms(t.elapsed()));
                let t = Instant::now(); assert!(rb.verify()); seq_r.push(ms(t.elapsed()));
                let (pb, rb, _, _) = build();
                let t = Instant::now();
                let (a, b) = rayon::join(|| pb.verify().is_ok(), || rb.verify());
                assert!(a && b); joined.push(ms(t.elapsed()));
                let t = Instant::now();
                Verifier::ring_vrf_verify_batch(&entropy, &vec![0u8; tickets], &sigs.concat(), &commitment, size as jint).unwrap();
                whole.push(ms(t.elapsed()));
            }
            println!(
                "RESULT ring={size} tickets={tickets}: decode {:.2} decode+prepare {:.2} pedersen {:.2} ring {:.2} joined {:.2} whole {:.2} ms (medians)",
                med(dec), med(prep), med(seq_p), med(seq_r), med(joined), med(whole)
            );
        }
    }

    #[test]
    fn decode_ring_signature_agrees_with_the_checked_decoder() {
        use rand_chacha::rand_core::{RngCore, SeedableRng};
        let size = 6;
        let (_, secrets, ring) = test_ring(size);
        let good = ticket_signature(size, &secrets, &ring, 2, &[3u8; 32], 1);
        let reencode = |output: &BanderOutput, write: &dyn Fn(&mut Vec<u8>)| {
            let mut out = Vec::new();
            output.serialize_compressed(&mut out).unwrap();
            write(&mut out);
            out
        };
        let same = |bytes: &[u8]| {
            let expected = RingVrfSignature::deserialize_compressed(bytes)
                .ok()
                .map(|sig| reencode(&sig.output, &|out| sig.proof.serialize_compressed(out).unwrap()));
            let got = decode_ring_signature(bytes).map(|t| {
                reencode(&t.output, &|out| {
                    t.pedersen.serialize_compressed(&mut *out).unwrap();
                    t.ring.serialize_compressed(&mut *out).unwrap();
                })
            });
            assert_eq!(got, expected, "signature {}", hex::encode(bytes));
            expected.is_some()
        };
        assert!(same(&good));
        assert!(same(&[good.as_slice(), &[1, 2, 3]].concat()));
        assert!(!same(&good[..good.len() - 1]));
        assert!(!same(&good[..100]));
        assert!(!same(&[]));
        let mut rng = rand_chacha::ChaCha20Rng::from_seed([2u8; 32]);
        let (mut accepted, mut rejected) = (0, 0);
        // Every bit of every byte, and each 32-byte window as the identity, all ones and random bytes.
        for at in 0..good.len() {
            for bit in 0..8 {
                let mut bad = good.clone();
                bad[at] ^= 1 << bit;
                if same(&bad) { accepted += 1 } else { rejected += 1 }
            }
        }
        for at in (0..good.len() - 32).step_by(16) {
            let mut identity = vec![0u8; 32];
            identity[0] = 1;
            let mut random = vec![0u8; 32];
            rng.fill_bytes(&mut random);
            for window in [identity, vec![0xff; 32], vec![0u8; 32], random] {
                let mut bad = good.clone();
                bad[at..at + 32].copy_from_slice(&window);
                if same(&bad) { accepted += 1 } else { rejected += 1 }
            }
        }
        // The identity of the pairing curve at every offset, canonical and with stray bits.
        for at in 32..=good.len() - 48 {
            for (first, last) in [(0xc0u8, 0u8), (0xc0, 1), (0xe0, 0), (0xc1, 0)] {
                let mut bad = good.clone();
                bad[at..at + 48].fill(0);
                bad[at] = first;
                bad[at + 47] = last;
                if same(&bad) { accepted += 1 } else { rejected += 1 }
            }
        }
        assert!(accepted > 100 && rejected > 100, "{accepted} decoded, {rejected} did not");
    }

    #[test]
    fn ring_batch_agrees_with_one_by_one_verification() {
        let size = 6;
        let (commitment, secrets, points) = test_ring(size);
        let entropy = [42u8; 32];
        let attempts: Vec<u8> = vec![0, 1, 2, 0, 1];
        let signatures: Vec<Vec<u8>> =
            attempts.iter().enumerate().map(|(i, &a)| ticket_signature(size, &secrets, &points, i, &entropy, a)).collect();
        let each = signatures[0].len();
        let single = |sig: &[u8], attempt: u8| Verifier::ring_vrf_verify(&entropy, attempt, sig, &commitment, size as jint).ok();
        let batch = |sigs: &[Vec<u8>], attempts: &[u8]| {
            Verifier::ring_vrf_verify_batch(&entropy, attempts, &sigs.concat(), &commitment, size as jint).ok()
        };

        for n in 1..=attempts.len() {
            let expected: Vec<u8> = (0..n).flat_map(|i| single(&signatures[i], attempts[i]).expect("valid")).collect();
            assert_eq!(batch(&signatures[..n], &attempts[..n]), Some(expected), "{n} tickets");
        }

        // One bad ticket anywhere fails the batch, as it fails that ticket alone.
        for bad in 0..attempts.len() {
            // A wrong attempt, a flipped proof byte, a flipped output byte, a signature from another position.
            let mut wrong_attempt = attempts.clone();
            wrong_attempt[bad] ^= 1;
            assert!(single(&signatures[bad], wrong_attempt[bad]).is_none());
            assert_eq!(batch(&signatures, &wrong_attempt), None, "attempt of ticket {bad}");
            for at in [0, 31, 40, each / 2, each - 1] {
                let mut tampered = signatures.clone();
                tampered[bad][at] ^= 4;
                assert!(single(&tampered[bad], attempts[bad]).is_none(), "byte {at} of ticket {bad} alone");
                assert_eq!(batch(&tampered, &attempts), None, "byte {at} of ticket {bad}");
            }
        }
        // Another entropy, a truncated buffer, no tickets.
        assert!(Verifier::ring_vrf_verify_batch(&[1u8; 32], &attempts, &signatures.concat(), &commitment, size as jint).is_err());
        let all = signatures.concat();
        assert!(Verifier::ring_vrf_verify_batch(&entropy, &attempts, &all[..all.len() - 1], &commitment, size as jint).is_err());
        assert!(Verifier::ring_vrf_verify_batch(&entropy, &[], &[], &commitment, size as jint).is_err());
    }
}
