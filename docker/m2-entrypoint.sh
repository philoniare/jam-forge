#!/bin/bash
# Entrypoint of the jam-forge M2 conformance image (Dockerfile target `m2`).
#
# With JAM_M2=1 it maps the paritytech/jam-m2-conformance environment contract (M2-status.md §5.3) onto jam-node's
# command line and runs the node as a validator:
#
#   JAM_M2_SPEC                 spec-m2.json: named `parameters`, genesis_header, genesis_state, bootnodes
#   JAM_M2_ED25519_SECRET       hex, 32 bytes
#   JAM_M2_BANDERSNATCH_SECRET  hex, 32 bytes (a Bandersnatch secret, its seed, or the validator's JIP-5 seed)
#   JAM_M2_LISTEN               [::]:<port>
#   JAM_M2_PUBLIC_ADDR          <ipv6>:<port>, as carried in the genesis validator metadata
#   JAM_M2_DATA_PATH            writable state directory
#   JAM_M2_LOG_LEVEL            error|warn|info|debug|trace
#
# Without JAM_M2=1 the arguments go to jam-node unchanged, as in the `node` image.
#
# Arguments given after the image name are appended to jam-node's `run` command line in M2 mode.
#
# The harness spawns `docker run` without a shell and kills only the docker client at teardown, which leaves the
# container running and holding its port. Run with `-i -e JAM_M2_WATCH_STDIN=1` and the node is stopped when the
# client's stdin closes, which is what killing the client does.
set -euo pipefail

JAVA=(java --enable-native-access=ALL-UNNAMED -Djam.pvm.recompiler.lib=/app/lib/libpvm_recompiler.so)
if [ -n "${JAVA_OPTS:-}" ]; then
    read -r -a extra <<<"$JAVA_OPTS"
    JAVA+=("${extra[@]}")
fi
JAVA+=(-jar /app/jam-node.jar)

if [ "${JAM_M2:-}" != "1" ]; then
    exec "${JAVA[@]}" "$@"
fi

die() {
    echo "m2-entrypoint: $*" >&2
    exit 1
}

for var in JAM_M2_SPEC JAM_M2_ED25519_SECRET JAM_M2_BANDERSNATCH_SECRET JAM_M2_LISTEN JAM_M2_PUBLIC_ADDR JAM_M2_DATA_PATH; do
    [ -n "${!var:-}" ] || die "$var is not set"
done
[ -f "$JAM_M2_SPEC" ] || die "JAM_M2_SPEC: $JAM_M2_SPEC: no such file (is its directory mounted into the container?)"

# `[::]:40005`, `::ffff:127.0.0.1:40005` or `127.0.0.1:40005`: the port is after the last colon.
host_of() {
    local h="${1%:*}"
    h="${h#[}"
    echo "${h%]}"
}
port_of() { echo "${1##*:}"; }

listen_host=$(host_of "$JAM_M2_LISTEN")
listen_port=$(port_of "$JAM_M2_LISTEN")
public_host=$(host_of "$JAM_M2_PUBLIC_ADDR")
public_port=$(port_of "$JAM_M2_PUBLIC_ADDR")
[[ "$listen_port" =~ ^[0-9]+$ ]] || die "JAM_M2_LISTEN: no port in '$JAM_M2_LISTEN'"
[[ "$public_port" =~ ^[0-9]+$ ]] || die "JAM_M2_PUBLIC_ADDR: no port in '$JAM_M2_PUBLIC_ADDR'"
[ "$listen_port" = "$public_port" ] ||
    echo "m2-entrypoint: warning: listening on port $listen_port, but the public address names $public_port" >&2

hex32() {
    local name="$1" value="${2#0x}"
    [[ "$value" =~ ^[0-9a-fA-F]{64}$ ]] || die "$name: expected 32 bytes of hex"
    echo "$value"
}
ed25519_hex=$(hex32 JAM_M2_ED25519_SECRET "$JAM_M2_ED25519_SECRET")
bandersnatch_hex=$(hex32 JAM_M2_BANDERSNATCH_SECRET "$JAM_M2_BANDERSNATCH_SECRET")

state="$JAM_M2_DATA_PATH/jam-forge"
keys="$state/keys"
mkdir -p "$keys" || die "JAM_M2_DATA_PATH: cannot create $state (is it writable by uid $(id -u)?)"
chmod 700 "$state" "$keys"

# jam-node takes the keys from files, which keeps them out of the process list. The seed file only gives `run` a
# validator to start from: --ed25519-key replaces its Ed25519 key, and --bandersnatch-key is matched against the
# validator's on-chain Bandersnatch key, whichever of a secret, its seed or a JIP-5 seed it turns out to be.
umask 077
echo "$ed25519_hex" >"$keys/ed25519.hex"
echo "$bandersnatch_hex" >"$keys/bandersnatch.hex"
printf '%b' "$(sed 's/../\\x&/g' <<<"$bandersnatch_hex")" >"$keys/validator.seed"

# spec-m2.json names its protocol parameters rather than encoding them; jam-node picks a config by name.
spec="$state/spec.json"
jq -e '
    if has("config") or has("protocol_parameters") then .
    else
        (.parameters // error("no parameters, config or protocol_parameters")) as $p
        | if $p.validators == 6 and $p.cores == 2 and $p.epoch_length == 12 then . + {config: "tiny"}
          elif $p.validators == 1023 and $p.cores == 341 and $p.epoch_length == 600 then . + {config: "full"}
          else error("no jam-forge config has \($p.validators) validators, \($p.cores) cores and epoch length \($p.epoch_length)")
          end
    end' "$JAM_M2_SPEC" >"$spec.tmp" || die "JAM_M2_SPEC: cannot read $JAM_M2_SPEC as a chain spec"
mv "$spec.tmp" "$spec"

LOG_LEVEL=$(tr '[:lower:]' '[:upper:]' <<<"${JAM_M2_LOG_LEVEL:-info}")
export LOG_LEVEL

ARGS=(
    --chain "$spec" run
    --mode validator
    --data-path "$state/db"
    --listen-ip "$listen_host"
    --port "$listen_port"
    --external-ip "$public_host"
    --key-seed-file "$keys/validator.seed"
    --ed25519-key "$keys/ed25519.hex"
    --bandersnatch-key "$keys/bandersnatch.hex"
    "$@"
)

if [ "${JAM_M2_WATCH_STDIN:-}" != "1" ]; then
    exec "${JAVA[@]}" "${ARGS[@]}"
fi

# A background job's stdin is /dev/null unless it is redirected, so the watcher reads the client's stdin from fd 3.
exec 3<&0
"${JAVA[@]}" "${ARGS[@]}" </dev/null &
node=$!
trap 'kill -TERM "$node" 2>/dev/null || true' TERM INT
(cat <&3 >/dev/null; kill -TERM "$node" 2>/dev/null || true) &
watcher=$!
# `wait` returns early when a trapped signal arrives; keep waiting until the node has shut down.
status=0
while kill -0 "$node" 2>/dev/null; do
    wait "$node" || status=$?
done
kill "$watcher" 2>/dev/null || true
exit "$status"
