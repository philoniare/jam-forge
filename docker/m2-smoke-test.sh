#!/bin/bash
# Smoke test of the M2 image (Dockerfile target `m2`) under paritytech/jam-m2-conformance's launch contract.
#
#   docker/m2-smoke-test.sh <image> [work dir]
#
# Runs the image the way the harness's docker preset does (crates/m2-runner/src/launch.rs, preset_docker): host
# network, the session directory mounted at its own path, JAM_M2_* in the environment, no --user and no stdin, and
# teardown by `docker rm -f`. The chain is the dev genesis rewritten as spec-m2.json, and the node is dev validator 5
# with the secrets the harness would hand it. Checks that
#   - a JAM_M2_PEER_ID that is not the Ed25519 key's is refused at startup;
#   - with the right one the node starts as validator 5 with its on-chain keys and that peer ID, and logs to stderr;
#   - what it writes in the session directory belongs to the directory's owner;
#   - `docker rm -f` takes it down.
# Needs docker, jq, python3 and openssl on the host, and UDP port 40005 free.
set -euo pipefail

image="${1:?usage: $0 <image> [work dir]}"
dir="${2:-$(mktemp -d)}"
mkdir -p "$dir"
dir=$(cd "$dir" && pwd)
name="m2-smoke-$$"
trap 'docker rm -f "$name" >/dev/null 2>&1 || true' EXIT

fail() {
    echo "::error::$*"
    for f in "$dir"/nut*.log; do
        [ -s "$f" ] && { echo "--- $f"; cat "$f"; }
    done
    exit 1
}

# Without JAM_M2 the arguments reach jam-node unchanged: dump the dev genesis with it.
docker run --rm --user "$(id -u):$(id -g)" -v "$dir:$dir" "$image" --chain dev dump-spec "$dir/dev.json"

# Rewrite it in the harness's spec-m2.json shape: named parameters, 0x hex, no protocol_parameters.
jq '{
    id: "m2-smoke",
    parameters: {validators: 6, cores: 2, epoch_length: 12, ticket_submission_end: 10, tickets_per_validator: 4,
                 rotation_period: 4, max_lookup_anchor_age: 24, min_turnaround_period: 32, slot_period_sec: 6},
    genesis_header: ("0x" + (.genesis_header | ltrimstr("0x"))),
    genesis_state: (.genesis_state | with_entries(.key |= "0x" + ltrimstr("0x") | .value |= "0x" + ltrimstr("0x"))),
    bootnodes: []
}' "$dir/dev.json" >"$dir/spec-m2.json"

# Dev validator 5's secrets, as the harness hands them over: the Ed25519 secret derived from the JIP-5 trivial seed,
# the seed itself in place of the Bandersnatch secret, and the peer ID: "e" + 52 base-32 digits of the public key read
# as a little-endian integer, least significant first.
seed="$(printf '05000000%.0s' 1 2 3 4 5 6 7 8)"
ed25519="$(python3 -I -c 'import hashlib, sys; print(hashlib.blake2b(b"jam_val_key_ed25519" + bytes.fromhex(sys.argv[1]), digest_size=32).hexdigest())' "$seed")"
peer_id="$(python3 -I - "$ed25519" <<'EOF'
import subprocess, sys
der = bytes.fromhex("302e020100300506032b657004220420" + sys.argv[1])
pub = subprocess.run(["openssl", "pkey", "-inform", "DER", "-pubout", "-outform", "DER"],
                     input=der, capture_output=True, check=True).stdout[-32:]
n = int.from_bytes(pub, "little")
alphabet = "abcdefghijklmnopqrstuvwxyz234567"
print("e" + "".join(alphabet[(n >> (5 * i)) & 31] for i in range(52)))
EOF
)"
# The dev genesis puts validator i at ::ffff:127.0.0.1:4000i, as the harness does.
port=40005

nut() {
    docker run --rm --name "$name" --network host -v "$dir:$dir" \
        -e JAM_M2=1 \
        -e JAM_M2_SPEC="$dir/spec-m2.json" \
        -e JAM_M2_ED25519_SECRET="$ed25519" \
        -e JAM_M2_BANDERSNATCH_SECRET="$seed" \
        -e JAM_M2_LISTEN="[::]:$port" \
        -e JAM_M2_PUBLIC_ADDR="::ffff:127.0.0.1:$port" \
        -e JAM_M2_DATA_PATH="$dir" \
        -e JAM_M2_LOG_LEVEL=info \
        -e JAM_M2_PEER_ID="$1" \
        "$image" </dev/null >"$dir/nut$2.stdout.log" 2>"$dir/nut$2.stderr.log"
}

# A well-formed peer ID that is not the key's.
other="escwcf65sw3wjyfdjy6xsngu6bg5qzdnincbu4ddzbdwara66tmib"
[ "$other" != "$peer_id" ] || fail "the wrong peer ID is validator 5's"
if nut "$other" -wrong-peer-id; then
    fail "the node started under a JAM_M2_PEER_ID that is not its key's"
fi
grep -q "is not this validator's peer ID" "$dir/nut-wrong-peer-id.stderr.log" ||
    fail "the node did not refuse the wrong JAM_M2_PEER_ID for the reason expected"
echo "refused a JAM_M2_PEER_ID that is not the key's"

nut "$peer_id" "" &
client=$!
up=""
for _ in $(seq 1 90); do
    if grep -q 'Validator keys: .*(as on chain)' "$dir/nut.stderr.log" &&
        grep -q "This node is $peer_id@" "$dir/nut.stderr.log"; then
        up=1
        break
    fi
    kill -0 "$client" 2>/dev/null || break
    sleep 1
done
[ -n "$up" ] || fail "the node did not start as validator 5 with its on-chain keys and peer ID $peer_id"
echo "started as validator 5, peer ID $peer_id"

[ ! -s "$dir/nut.stdout.log" ] || fail "the node wrote to stdout; the contract asks for its log on stderr"

owner="$(id -u)"
foreign="$(find "$dir/jam-forge" ! -user "$owner" | head -5)"
[ -z "$foreign" ] || fail "files in the session directory not owned by uid $owner: $foreign"
echo "session files belong to uid $owner"

# The harness's teardown: remove the container by name.
docker rm -f "$name" >/dev/null
for _ in $(seq 1 30); do
    if ! docker container inspect "$name" >/dev/null 2>&1; then
        wait "$client" || true
        echo "container gone after docker rm -f"
        exit 0
    fi
    sleep 1
done
fail "the container is still there after docker rm -f"
