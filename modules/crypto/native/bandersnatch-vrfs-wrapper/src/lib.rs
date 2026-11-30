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
    /// another, each `signatures.len() / attempts.len()` bytes, the i-th made with `attempts[i]`. Every proof is
    /// decoded and prepared on its own, in parallel, then one pairing check decides all the ring proofs and one
    /// multi-scalar multiplication all the Pedersen proofs, where verifying one by one pays both per proof. On
    /// success returns the VRF output hashes in order; if any signature fails to decode or verify, an error and
    /// no outputs, without saying which.
    fn ring_vrf_verify_batch(
        entropy: &[u8],
        attempts: &[u8],
        signatures: &[u8],
        commitment: &[u8],
        ring_size: jint,
    ) -> Result<Vec<u8>, VrfError> {
        use rayon::prelude::*;
        type RingBatch = ark_ec_vrfs::ring::BatchVerifier<BandersnatchSha512Ell2>;
        type RingBatchItem = ark_ec_vrfs::ring::BatchItem<BandersnatchSha512Ell2>;

        if attempts.is_empty() || signatures.len() % attempts.len() != 0 {
            return Err(VrfError::DeserializationError("signatures are not one per attempt"));
        }
        let each = signatures.len() / attempts.len();
        let verifier = ring_verifier(commitment, ring_size)?;

        let prepared: Vec<Result<(RingBatchItem, [u8; 32]), VrfError>> = signatures
            .par_chunks(each)
            .zip(attempts.par_iter())
            .map(|(signature, &attempt)| {
                let signature = RingVrfSignature::deserialize_compressed(signature)
                    .map_err(|_| VrfError::DeserializationError("invalid signature format"))?;
                let input_data = [b"jam_ticket_seal", entropy, &[attempt]].concat();
                let input = input_point(&input_data).ok_or(VrfError::VerificationError)?;
                let io = VrfIo { input, output: signature.output };
                let item = RingBatchItem::new(io, [], &signature.proof, &verifier)
                    .map_err(|_| VrfError::VerificationError)?;
                Ok((item, output_hash(&signature.output)))
            })
            .collect();

        let mut batch = RingBatch::new(&verifier);
        let mut outputs = Vec::with_capacity(32 * attempts.len());
        for item in prepared {
            let (item, hash) = item?;
            batch.push_prepared(item);
            outputs.extend_from_slice(&hash);
        }
        batch.verify().map(|_| outputs).map_err(|_| VrfError::VerificationError)
    }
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
    thin_vrf_verify_entry(env, public_bytes, vrf_input, aux_data, signature)
}

/// The same verification under the name block import calls. ark-vrf's Thin VRF verification runs wholly on the
/// calling thread, so the two entries do the same work.
#[no_mangle]
pub extern "system" fn Java_io_forge_jam_vrfs_BandersnatchWrapper_thinVrfVerifyOnCaller(
    env: JNIEnv,
    _class: JClass,
    public_bytes: JByteArray,
    vrf_input: JByteArray,
    aux_data: JByteArray,
    signature: JByteArray,
) -> jbyteArray {
    thin_vrf_verify_entry(env, public_bytes, vrf_input, aux_data, signature)
}

fn thin_vrf_verify_entry(
    mut env: JNIEnv,
    public_bytes: JByteArray,
    vrf_input: JByteArray,
    aux_data: JByteArray,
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

    let sig = match ThinVrfSignature::deserialize_compressed(&sig_data[..]) {
        Ok(s) => s,
        Err(_) => return return_error_local(&mut env, "Failed to deserialize signature"),
    };

    let input = match input_point(&vrf_input_data) {
        Some(i) => i,
        None => return return_error_local(&mut env, "Failed to hash the VRF input to the curve"),
    };
    let io = VrfIo { input, output: sig.output };

    if public.verify_thin(io, &aux, &sig.proof).is_err() {
        return return_error_local(&mut env, "Bandersnatch signature verification failed");
    }

    match env.byte_array_from_slice(&output_hash(&sig.output)) {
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
