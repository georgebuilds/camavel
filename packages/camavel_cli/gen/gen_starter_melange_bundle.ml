(* Build-time generator packing tracked starter/ backend + shared sources merged
   with starter-melange/ Melange + reason-react frontend sources into a
   deterministic, lexicographically sorted OCaml manifest. *)

let excluded_dirs =
  [ "node_modules"; "dist"; "_build"; ".git"; "storage"; "build" ]

let excluded_files = [ ".DS_Store"; ".env"; ".merlin" ]

let is_excluded_file name =
  List.mem name excluded_files
  || Filename.check_suffix name ".sqlite"
  || Filename.check_suffix name ".sqlite3"
  || Filename.check_suffix name ".sqlite-wal"
  || Filename.check_suffix name ".sqlite-shm"
  || Filename.check_suffix name ".db-wal"
  || Filename.check_suffix name ".db-shm"

let read_file path =
  let ic = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in_noerr ic)
    (fun () ->
      let len = in_channel_length ic in
      really_input_string ic len)

let standalone_melange_dockerfile =
  {|# syntax=docker/dockerfile:1.7

# -----------------------------------------------------------------------------
# Native ocamlopt 5.5.2 + Melange release builder
# -----------------------------------------------------------------------------
FROM ocaml/opam:debian-13-ocaml-5.5 AS ocaml-builder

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
RUN opam init --reinit --disable-sandboxing --no-setup -y

COPY --chown=opam:opam dune-project dune *.opam ./
RUN opam update && opam install . camavel_cli --deps-only -y \
    && opam install camavel_cli -y

COPY --chown=opam:opam .ocamlformat LICENSE ./
COPY --chown=opam:opam app ./app
COPY --chown=opam:opam bin ./bin
COPY --chown=opam:opam shared ./shared
COPY --chown=opam:opam frontend ./frontend
COPY --chown=opam:opam database ./database
COPY --chown=opam:opam public ./public

RUN opam exec -- ocamlopt -version | grep -Fx "5.5.2" \
    && opam exec -- dune build --profile=release bin/main.exe @frontend/melange \
    && mkdir -p /tmp/out \
    && install -m 0755 _build/default/bin/main.exe /tmp/out/camavel-web \
    && install -m 0755 "$(opam var bin)/camavel" /tmp/out/camavel \
    && strip --strip-unneeded /tmp/out/camavel-web /tmp/out/camavel \
    && file /tmp/out/camavel-web | grep -F "ELF" \
    && file /tmp/out/camavel | grep -F "ELF"

# -----------------------------------------------------------------------------
# Node 22 Vite React production asset and manifest builder
# -----------------------------------------------------------------------------
FROM node:22-trixie-slim AS asset-builder

WORKDIR /build
COPY package.json package-lock.json ./
RUN npm ci --no-audit --no-fund

COPY vite.config.js ./
COPY resources ./resources
COPY public/assets ./public/assets
COPY --from=ocaml-builder /home/opam/src/_build/default/frontend/output ./_build/default/frontend/output
RUN npm run build \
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
COPY --from=asset-builder --chown=root:root /build/public/build /srv/camavel/public/build
COPY --from=asset-builder --chown=root:root /build/public/assets /srv/camavel/public/assets
COPY --chown=root:root database/migrations /srv/camavel/database/migrations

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
|}

let standalone_dockerignore =
  {|.git
.github
_build
_opam
node_modules
public/build
vendor
*.sqlite
*.sqlite-shm
*.sqlite-wal
.env
.env.*
!.env.example
!.env.production.example
|}

let is_vue_only_starter_rel rel =
  String.equal rel "package.json"
  || String.equal rel "package-lock.json"
  || String.equal rel "tsconfig.json"
  || String.equal rel "vite.config.ts"
  || String.equal rel "resources/js"
  || String.starts_with ~prefix:"resources/js/" rel
  || String.equal rel "bin/main.ml"
  || String.equal rel "bin/conformance_server.ml"

let rec walk_starter ~root ~rel acc =
  let full = if rel = "" then root else Filename.concat root rel in
  let entries = Sys.readdir full in
  Array.sort String.compare entries;
  Array.fold_left
    (fun acc name ->
      let child_rel = if rel = "" then name else rel ^ "/" ^ name in
      let child_full = Filename.concat full name in
      let st = Unix.stat child_full in
      match st.st_kind with
      | Unix.S_DIR ->
          if List.mem name excluded_dirs then acc
          else if
            String.equal child_rel "public/build"
            || String.equal child_rel "test/cli"
            || is_vue_only_starter_rel child_rel
          then acc
          else walk_starter ~root ~rel:child_rel acc
      | Unix.S_REG ->
          if
            is_excluded_file name
            || String.equal child_rel "dune"
            || is_vue_only_starter_rel child_rel
          then acc
          else (child_rel, read_file child_full) :: acc
      | _ -> acc)
    acc entries

let rec walk_melange_subtree ~root ~rel acc =
  let full = if rel = "" then root else Filename.concat root rel in
  if not (Sys.file_exists full) then acc
  else
    let st = Unix.stat full in
    match st.st_kind with
    | Unix.S_REG ->
        if is_excluded_file (Filename.basename full) then acc
        else (rel, read_file full) :: acc
    | Unix.S_DIR ->
        let entries = Sys.readdir full in
        Array.sort String.compare entries;
        Array.fold_left
          (fun acc name ->
            if List.mem name excluded_dirs then acc
            else
              let child_rel = if rel = "" then name else rel ^ "/" ^ name in
              walk_melange_subtree ~root ~rel:child_rel acc)
          acc entries
    | _ -> acc

let () =
  if Array.length Sys.argv <> 9 then (
    prerr_endline
      "usage: gen_starter_melange_bundle <starter_dir> <starter_melange_dir> \
       <ocamlformat_file> <license_file> <caddyfile> <compose_prod_yaml> \
       <env_prod_example> <output_ml>";
    exit 2);
  let starter_dir = Sys.argv.(1) in
  let starter_melange_dir = Sys.argv.(2) in
  let ocamlformat_file = Sys.argv.(3) in
  let license_file = Sys.argv.(4) in
  let caddyfile = Sys.argv.(5) in
  let compose_prod_yaml = Sys.argv.(6) in
  let env_prod_example = Sys.argv.(7) in
  let output_ml = Sys.argv.(8) in
  let melange_rel_paths =
    [
      "frontend";
      "resources/js/app.js";
      "package.json";
      "package-lock.json";
      "vite.config.js";
      "bin/main.ml";
      "bin/conformance_server.ml";
    ]
  in
  let melange_entries =
    List.fold_left
      (fun acc rel -> walk_melange_subtree ~root:starter_melange_dir ~rel acc)
      [] melange_rel_paths
  in
  let entries =
    walk_starter ~root:starter_dir ~rel:"" [] @ melange_entries
    |> List.cons (".ocamlformat", read_file ocamlformat_file)
    |> List.cons ("LICENSE", read_file license_file)
    |> List.cons ("Dockerfile", standalone_melange_dockerfile)
    |> List.cons (".dockerignore", standalone_dockerignore)
    |> List.cons ("Caddyfile", read_file caddyfile)
    |> List.cons ("compose.prod.yaml", read_file compose_prod_yaml)
    |> List.cons (".env.production.example", read_file env_prod_example)
    |> List.sort (fun (a, _) (b, _) -> String.compare a b)
  in
  let oc = open_out_bin output_ml in
  Fun.protect
    ~finally:(fun () -> close_out_noerr oc)
    (fun () ->
      output_string oc
        "type file_entry = { rel_path : string; contents : string }\n\n";
      output_string oc "let files : file_entry list =\n  [\n";
      List.iter
        (fun (rel_path, contents) ->
          Printf.fprintf oc "    { rel_path = %S; contents = %S };\n" rel_path
            contents)
        entries;
      output_string oc "  ]\n")
