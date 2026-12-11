# Stage 1: Build native Rust libraries.
FROM rust:1.97.0-bookworm AS rust-builder

WORKDIR /build

COPY modules/crypto/native/ark-vrf ./ark-vrf
COPY modules/crypto/native/ring-proof ./ring-proof
COPY modules/crypto/native/bandersnatch-vrfs-wrapper ./bandersnatch-vrfs-wrapper
COPY modules/crypto/native/ed25519-zebra-wrapper ./ed25519-zebra-wrapper
COPY modules/crypto/native/erasure-coding-wrapper ./erasure-coding-wrapper
COPY modules/pvm/native/pvm-recompiler ./pvm-recompiler

WORKDIR /build/bandersnatch-vrfs-wrapper
RUN cargo build --release --locked

WORKDIR /build/ed25519-zebra-wrapper
RUN cargo build --release --locked

WORKDIR /build/erasure-coding-wrapper
RUN cargo build --release --locked

# The PVM recompiler: emits AArch64 or x86-64 code, whichever this image is built for.
WORKDIR /build/pvm-recompiler
RUN cargo build --release --locked

FROM sbtscala/scala-sbt:eclipse-temurin-24.0.1_9_1.12.11_3.3.7 AS scala-builder

WORKDIR /build

ENV JAM_NATIVE_PREBUILT=1

RUN mkdir -p /build/modules/crypto/native/build/linux
COPY --from=rust-builder /build/bandersnatch-vrfs-wrapper/target/release/libbandersnatch_vrfs_wrapper.so /build/modules/crypto/native/build/linux/
COPY --from=rust-builder /build/ed25519-zebra-wrapper/target/release/libed25519_zebra_wrapper.so /build/modules/crypto/native/build/linux/
COPY --from=rust-builder /build/erasure-coding-wrapper/target/release/liberasure_coding_wrapper.so /build/modules/crypto/native/build/linux/

COPY build.sbt .
COPY project/build.properties project/
COPY project/plugins.sbt project/
COPY project/*.scala project/

# Maven Central rate-limits busy CI runners (HTTP 429), so retry with a backoff before failing the build.
RUN for attempt in 1 2 3 4; do \
        sbt update && exit 0; \
        [ "$attempt" -lt 4 ] && echo "sbt update failed (attempt $attempt), retrying in $((attempt * 30))s" && sleep $((attempt * 30)); \
    done; \
    exit 1

COPY modules/core ./modules/core
COPY modules/crypto ./modules/crypto
COPY modules/pvm ./modules/pvm
COPY modules/protocol ./modules/protocol
COPY modules/conformance ./modules/conformance

COPY --from=rust-builder /build/pvm-recompiler/target/release/libpvm_recompiler.so modules/pvm/native/build/linux/

ARG GIT_SHA=unknown
ARG BUILD_TIME=unknown
ENV JAM_BUILD_GIT_SHA=${GIT_SHA}
ENV JAM_BUILD_TIME=${BUILD_TIME}

RUN echo "Building for git=${GIT_SHA} at ${BUILD_TIME}" && \
    sbt clean "conformance/assembly"

# Devnet node image (jam-node), built only on request: docker build --target node -t jam-node .
FROM scala-builder AS node-builder

COPY modules/network ./modules/network
COPY modules/db ./modules/db
COPY modules/node ./modules/node

RUN sbt "node/assembly"

FROM azul/zulu-openjdk:24.0.2-24.32-jdk-crac AS node

WORKDIR /app

COPY --from=rust-builder /build/bandersnatch-vrfs-wrapper/target/release/libbandersnatch_vrfs_wrapper.so /app/lib/
COPY --from=rust-builder /build/ed25519-zebra-wrapper/target/release/libed25519_zebra_wrapper.so /app/lib/
COPY --from=rust-builder /build/erasure-coding-wrapper/target/release/liberasure_coding_wrapper.so /app/lib/
COPY --from=rust-builder /build/pvm-recompiler/target/release/libpvm_recompiler.so /app/lib/
COPY --from=node-builder /build/modules/node/target/scala-3*/jam-node.jar /app/

ENV LD_LIBRARY_PATH=/app/lib
# The node runs as an unprivileged user, uid and gid 10001, which owns /data. A host directory mounted there must be
# writable by it (chown -R 10001:10001 <dir>, or run with --user set to the directory's owner); so must a volume made
# by an earlier image that ran as root.
RUN groupadd --system --gid 10001 jam \
    && useradd --system --uid 10001 --gid jam --home-dir /data --no-create-home --shell /usr/sbin/nologin jam \
    && mkdir -p /data \
    && chown jam:jam /data
ENV XDG_DATA_HOME=/data XDG_CONFIG_HOME=/data
VOLUME ["/data"]
# JAMNP-S (QUIC); publish with -p 40000:40000/udp or run with --network host.
EXPOSE 40000/udp
# Numeric, so a runtime that requires a non-root user (Kubernetes runAsNonRoot) can tell it is one.
USER 10001:10001
# Usage: <image> --chain toaster run [options]
ENTRYPOINT ["java", "--enable-native-access=ALL-UNNAMED", "-Djam.pvm.recompiler.lib=/app/lib/libpvm_recompiler.so", "-jar", "/app/jam-node.jar"]

# M2 conformance image, built only on request: docker build --target m2 -t jam-forge-m2 .
# The node image behind an entrypoint that reads paritytech/jam-m2-conformance's JAM_M2_* environment; see
# docker/m2-entrypoint.sh. The harness's docker preset runs it as it is (JAM_M2_IMAGE=<image>): it mounts the session
# directory at its host path and passes no --user, so the image starts as root and the entrypoint runs the node as the
# owner of that directory (as uid 10001 without JAM_M2=1).
FROM node AS m2

USER root
RUN apt-get update && apt-get install -y --no-install-recommends jq util-linux && rm -rf /var/lib/apt/lists/*
COPY --chmod=755 docker/m2-entrypoint.sh /app/m2-entrypoint.sh
ENTRYPOINT ["/app/m2-entrypoint.sh"]

# Stage 3: Runtime image (default target: the conformance fuzz target)
FROM azul/zulu-openjdk:24.0.2-24.32-jdk-crac

WORKDIR /app

RUN apt-get update && apt-get install -y --no-install-recommends \
    libssl-dev \
    && rm -rf /var/lib/apt/lists/*

COPY --from=rust-builder /build/bandersnatch-vrfs-wrapper/target/release/libbandersnatch_vrfs_wrapper.so /app/lib/
COPY --from=rust-builder /build/ed25519-zebra-wrapper/target/release/libed25519_zebra_wrapper.so /app/lib/
COPY --from=rust-builder /build/erasure-coding-wrapper/target/release/liberasure_coding_wrapper.so /app/lib/
COPY --from=rust-builder /build/pvm-recompiler/target/release/libpvm_recompiler.so /app/lib/

COPY --from=scala-builder /build/modules/conformance/target/scala-3*/jam-conformance.jar /app/
COPY --from=scala-builder /build/modules/conformance/src/main/resources/logback-prod.xml /app/logback.xml
COPY jamtestvectors/traces/preimages/*.bin /app/warmup-traces/preimages/
COPY jamtestvectors/traces/preimages_light/*.bin /app/warmup-traces/preimages_light/
COPY warmup-traces/ /app/warmup-traces/
ENV JAM_TRACES_DIR=/app/warmup-traces

ENV LD_LIBRARY_PATH=/app/lib
ENV LOG_LEVEL=ERROR
ENV JAVA_OPTS="-XX:+UseZGC -Xms4g -Xmx4g -XX:+AlwaysPreTouch -XX:+UseStringDeduplication -XX:+ExitOnOutOfMemoryError -XX:+HeapDumpOnOutOfMemoryError -XX:HeapDumpPath=/tmp/jam_oom.hprof --enable-native-access=ALL-UNNAMED --sun-misc-unsafe-memory-access=allow -Dlogback.configurationFile=/app/logback.xml -Djam.pvm.recompiler.lib=/app/lib/libpvm_recompiler.so"

ARG GIT_SHA=unknown
ARG BUILD_TIME=unknown
ENV JAM_BUILD_GIT_SHA=${GIT_SHA}
ENV JAM_BUILD_TIME=${BUILD_TIME}
LABEL org.opencontainers.image.revision=${GIT_SHA}
LABEL org.opencontainers.image.created=${BUILD_TIME}

ENTRYPOINT ["/bin/sh", "-c", "exec java $JAVA_OPTS -jar /app/jam-conformance.jar \"$@\"", "--"]
CMD ["--socket-path", "/tmp/jam_target.sock"]
