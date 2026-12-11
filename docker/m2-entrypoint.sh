#!/bin/bash
# Entrypoint of the jam-forge M2 conformance image (Dockerfile target `m2`).
#
# With JAM_M2=1 it maps the launch contract of paritytech/jam-m2-conformance (IMPLEMENTORS.md §1) onto jam-node's
# command line and runs the node as a validator:
#
#   JAM_M2_SPEC                 spec-m2.json: named `parameters`, genesis_header, genesis_state, bootnodes
#   JAM_M2_ED25519_SECRET       hex, 32 bytes
#   JAM_M2_BANDERSNATCH_SECRET  hex, 32 bytes (a Bandersnatch secret, its seed, or the validator's JIP-5 seed)
#   JAM_M2_LISTEN               [::]:<port>
#   JAM_M2_PUBLIC_ADDR          <ipv6>:<port>, as carried in the genesis validator metadata
#   JAM_M2_DATA_PATH            the session directory; the node keeps its state in jam-forge/ under it
#   JAM_M2_LOG_LEVEL            error|warn|info|debug|trace
#   JAM_M2_PEER_ID              optional: "e" + base32 of the Ed25519 public key; the node refuses to start if its
#                               key gives another
#
# The harness runs the image as
#   docker run --rm --name <name> --network host -v <session>:<session> -e JAM_M2=1 -e JAM_M2_... <image>
# with no --user, so the image starts as root and this script drops to the owner of the session directory before it
# does anything else: the node's state and the harness's files then belong to the same host user. With --user, it
# runs as that user. Everything the node logs goes to stderr, which the harness keeps as the node's log.
#
# Without JAM_M2=1 the arguments go to jam-node unchanged, as in the `node` image, run as uid 10001.
#
# Arguments given after the image name are appended to jam-node's `run` command line in M2 mode.
#
# The harness stops the container by name (docker rm -f). A launcher that can only kill its `docker run` client can
# run with `-i -e JAM_M2_WATCH_STDIN=1` instead: the node is then stopped when the client's stdin closes.
set -euo pipefail

NODE_USER=10001:10001

die() {
    echo "m2-entrypoint: $*" >&2
    exit 1
}

if [ "$(id -u)" = 0 ]; then
    run_as="$NODE_USER"
    if [ "${JAM_M2:-}" = "1" ]; then
        # The session directory exists before the node starts: it holds the spec and the harness's own files.
        session="${JAM_M2_DATA_PATH:-}"
        [ -d "$session" ] || session=$(dirname "${JAM_M2_SPEC:-/}")
        [ -d "$session" ] || die "JAM_M2_DATA_PATH: ${JAM_M2_DATA_PATH:-<unset>}: no such directory (is it mounted into the container?)"
        run_as=$(stat -c %u:%g "$session")
    fi
    if [ "${run_as%%:*}" != 0 ]; then
        exec setpriv --reuid "${run_as%%:*}" --regid "${run_as##*:}" --clear-groups -- "$0" "$@"
    fi
fi

JAVA=(java --enable-native-access=ALL-UNNAMED -Djam.pvm.recompiler.lib=/app/lib/libpvm_recompiler.so)
if [ -n "${JAVA_OPTS:-}" ]; then
    read -r -a extra <<<"$JAVA_OPTS"
    JAVA+=("${extra[@]}")
fi
JAVA+=(-jar /app/jam-node.jar)

if [ "${JAM_M2:-}" != "1" ]; then
    exec "${JAVA[@]}" "$@"
fi

# The contract asks for the log on stderr; jam-node logs to stdout.
exec 1>&2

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
# Keep jam-node's own config and data directories in the session too, not in the image's /data.
export XDG_CONFIG_HOME="$state" XDG_DATA_HOME="$state"

# jam-node takes the keys from files, which keeps them out of the process list. The seed file only gives `run` a
# validator to start from: --ed25519-key replaces its Ed25519 key, and --bandersnatch-key is matched against the
# validator's on-chain Bandersnatch key, whichever of a secret, its seed or a JIP-5 seed it turns out to be.
umask 077
echo "$ed25519_hex" >"$keys/ed25519.hex"
echo "$bandersnatch_hex" >"$keys/bandersnatch.hex"
printf '%b' "$(sed 's/../\\x&/g' <<<"$bandersnatch_hex")" >"$keys/validator.seed"

# spec-m2.json names its protocol parameters; jam-node picks a config by name. Every parameter the spec names must be
# the named config's, so a run is refused rather than graded under parameters the node does not use.
# `tickets_per_validator` is ceil(2 * epoch_length / validators), as jam-node derives it.
spec="$state/spec.json"
jq -e '
    def configs: {
        tiny: {validators: 6, cores: 2, epoch_length: 12, ticket_submission_end: 10, tickets_per_validator: 4,
               rotation_period: 4, max_lookup_anchor_age: 24, min_turnaround_period: 32, slot_period_sec: 6},
        full: {validators: 1023, cores: 341, epoch_length: 600, ticket_submission_end: 500, tickets_per_validator: 2,
               rotation_period: 10, max_lookup_anchor_age: 14400, min_turnaround_period: 19200, slot_period_sec: 6}
    };
    if has("config") or has("protocol_parameters") then .
    else
        (.parameters // error("no parameters, config or protocol_parameters")) as $p
        | ([configs | to_entries[] | select(.value as $c | $p | to_entries | all(.value == $c[.key]))] | first) as $match
        | if $match then . + {config: $match.key}
          else error("no jam-forge config has these parameters: \($p | tojson)")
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
)
if [ -n "${JAM_M2_PEER_ID:-}" ]; then
    ARGS+=(--peer-id "$JAM_M2_PEER_ID")
fi
ARGS+=("$@")

echo "m2-entrypoint: uid $(id -u), jam-node ${ARGS[*]}" >&2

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
