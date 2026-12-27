# syntax=docker/dockerfile:1.7

# -----------------------------------------------------------------------------
# Native ocamlopt 5.5.2 release binary builder
# -----------------------------------------------------------------------------
FROM ocaml/opam:debian-13-ocaml-5.5 AS ocaml-builder

ARG DUNE_WORKSPACE=dune-workspace

USER root
RUN test "$(/usr/bin/opam-2.6 --version)" = 2.6.1 \
    && ln -s /usr/bin/opam-2.6 /usr/local/bin/opam \
    && apt-get update && apt-get install -y --no-install-recommends \
      binutils \
      file \
      libargon2-dev \
      libffi-dev \
      libgmp-dev \
      libpq-dev \
      libsqlite3-dev \
      m4 \
      pkg-config \
    && rm -rf /var/lib/apt/lists/*

USER opam
WORKDIR /home/opam/src

# Migrate the image's opam 2.1 root inside the isolated build container.
RUN env -u DUNE_WORKSPACE opam init --reinit --disable-sandboxing --no-setup -y

COPY --chown=opam:opam *.opam camavel.opam.locked ./
RUN env -u DUNE_WORKSPACE opam update \
    && env -u DUNE_WORKSPACE opam install . --deps-only --locked --jobs=2 -y

COPY --chown=opam:opam dune-project dune dune-workspace dune-workspace.s3 dune-workspace.drivers dune-workspace.tls ./
COPY --chown=opam:opam .ocamlformat LICENSE Caddyfile compose.prod.yaml .env.production.example ./
COPY --chown=opam:opam packages ./packages
COPY --chown=opam:opam drivers ./drivers
COPY --chown=opam:opam starter ./starter
COPY --chown=opam:opam starter-melange ./starter-melange
COPY --chown=opam:opam starter-minimal ./starter-minimal
COPY --chown=opam:opam starter-react ./starter-react

RUN opam exec -- ocamlopt -version | grep -Fx "5.5.2" \
    && opam exec -- dune build --workspace="${DUNE_WORKSPACE}" --profile=release -j 2 \
         starter/bin/main.exe \
         packages/camavel_cli/bin/main.exe \
    && mkdir -p /tmp/out \
    && install -m 0755 _build/default/starter/bin/main.exe /tmp/out/camavel-web \
    && install -m 0755 _build/default/packages/camavel_cli/bin/main.exe /tmp/out/camavel \
    && strip --strip-unneeded /tmp/out/camavel-web /tmp/out/camavel \
    && file /tmp/out/camavel-web | grep -F "ELF" \
    && file /tmp/out/camavel | grep -F "ELF"

# -----------------------------------------------------------------------------
# Node 22 Vite production asset and manifest builder
# -----------------------------------------------------------------------------
FROM node:22-trixie-slim AS asset-builder

WORKDIR /build/starter
COPY starter/package.json starter/package-lock.json ./
RUN npm ci --no-audit --no-fund

COPY starter/tsconfig.json starter/vite.config.ts ./
COPY starter/resources ./resources
COPY starter/public/assets ./public/assets
RUN npm run typecheck \
    && npm run build \
    && test -s public/build/.vite/manifest.json

# -----------------------------------------------------------------------------
# Minimal non-root Debian Trixie runtime (UID 10001)
# -----------------------------------------------------------------------------
FROM debian:trixie-slim AS runtime

RUN apt-get update && apt-get install -y --no-install-recommends \
      ca-certificates \
      libargon2-1 \
      libffi8 \
      libgmp10 \
      libpq5 \
      libsqlite3-0 \
    && rm -rf /var/lib/apt/lists/* /var/cache/apt/archives/* \
    && groupadd --gid 10001 --system camavel \
    && useradd --uid 10001 --gid 10001 --system \
         --home-dir /nonexistent --no-create-home --shell /usr/sbin/nologin camavel \
    && install -d -m 0755 -o root -g root \
         /srv/camavel \
         /srv/camavel/public \
         /srv/camavel/database/migrations \
    && install -d -m 0755 -o 10001 -g 10001 \
         /var/www/public \
    && install -d -m 0750 -o 10001 -g 10001 \
         /srv/camavel/storage \
         /srv/camavel/storage/app \
         /srv/camavel/storage/app/.tmp \
         /srv/camavel/storage/mail-capture

COPY --from=ocaml-builder --chown=root:root /tmp/out/camavel-web /usr/local/bin/camavel-web
COPY --from=ocaml-builder --chown=root:root /tmp/out/camavel /usr/local/bin/camavel
COPY --from=asset-builder --chown=root:root /build/starter/public/build /srv/camavel/public/build
COPY --from=asset-builder --chown=root:root /build/starter/public/assets /srv/camavel/public/assets
COPY --chown=root:root starter/database/migrations /srv/camavel/database/migrations

WORKDIR /srv/camavel
USER 10001:10001

RUN set -eu; \
    for binary in camavel-web camavel; do \
      dependencies="$(ldd "/usr/local/bin/$binary")"; \
      printf '%s\n' "$dependencies"; \
      ! printf '%s\n' "$dependencies" | grep -F 'not found' || exit 1; \
    done; \
    ldd /usr/local/bin/camavel-web | grep -F 'libargon2.so.1'

ENV APP_ENV=production \
    HOST=0.0.0.0 \
    PORT=8000 \
    APP_HOST=0.0.0.0 \
    APP_PORT=8000 \
    PUBLIC_DIR=/srv/camavel/public \
    STORAGE_LOCAL_ROOT=/srv/camavel/storage/app \
    MAIL_CAPTURE_DIR=/srv/camavel/storage/mail-capture \
    CAMAVEL_APP_BIN=/usr/local/bin/camavel-web \
    SHUTDOWN_READINESS_GRACE_SECONDS=1.5 \
    CAMAVEL_READINESS_DRAIN_SECONDS=1.5 \
    SHUTDOWN_DRAIN_SECONDS=15

EXPOSE 8000

HEALTHCHECK --interval=10s --timeout=2s --start-period=5s --retries=3 \
  CMD ["/usr/local/bin/camavel", "healthcheck", "--probe", "liveness"]

ENTRYPOINT ["/usr/local/bin/camavel-web"]
