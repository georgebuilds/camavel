import { existsSync, readdirSync, readFileSync, writeFileSync } from 'node:fs'
import { dirname, join, resolve } from 'node:path'
import { fileURLToPath } from 'node:url'

const SCRIPTS_DIR = dirname(fileURLToPath(import.meta.url))
const DOCS_DIR = resolve(SCRIPTS_DIR, '..')
const REPO_ROOT = resolve(DOCS_DIR, '..')

const SECTIONS = [
  {
    title: 'Quickstart',
    pages: [
      {
        rel: 'guide/getting-started.md',
        title: 'Getting started',
        description:
          'Install the pinned OCaml 5 and Dune toolchain, scaffold a zero-Docker SQLite or PostgreSQL 16 app with camavel new, run migrations, start camavel dev, and run tests.',
      },
    ],
  },
  {
    title: 'Tutorial',
    pages: [
      {
        rel: 'tutorial/index.md',
        title: 'Team Publishing Tutorial overview',
        description:
          'Prerequisites and seven-chapter roadmap for building a full-stack team publishing application with Camavel.',
      },
      {
        rel: 'tutorial/01-setup-and-migrations.md',
        title: 'Chapter 1: Setup and migrations',
        description:
          'Scaffold with camavel new, apply SQL migrations 0001 through 0007 (PostgreSQL 16 and SQLite 3 companions), check drift, and explore dev and tinker.',
      },
      {
        rel: 'tutorial/02-accounts-and-auth.md',
        title: 'Chapter 2: Accounts and session auth',
        description:
          'Apply migration 0005, hash passwords with Argon2id on Eio.Executor_pool.t, configure database-backed Session_store with fixation rotation, and enforce persistent auth throttling.',
      },
      {
        rel: 'tutorial/03-validation-and-patch.md',
        title: 'Chapter 3: Validation, smart types, and Patch',
        description:
          'Build single-pass applicative Camavel.Validation, opaque .mli smart types, savepoint unique-constraint mapping, 3-state Patch.t over Patch_sql and usePatchForm, and 409 optimistic locking.',
      },
      {
        rel: 'tutorial/04-policies-and-security.md',
        title: 'Chapter 4: Policies and browser security',
        description:
          'Enforce access-indexed GADT route guards, pure Camavel.Gate policies (Post_policy and Attachment_policy), inside-transaction Publishing_service rechecks, Trusted_proxy CIDRs, CSRF/CSP, and Error_boundary scrubbing.',
      },
      {
        rel: 'tutorial/05-uploads-and-storage.md',
        title: 'Chapter 5: File uploads and local storage',
        description:
          'Apply migration 0006, stream multipart_form-eio uploads with early 413 caps and 512-byte Mime_sniff, promote Storage.Key.t blobs atomically with compensating cleanup, and serve RFC 5987 downloads.',
      },
      {
        rel: 'tutorial/06-typed-mail-and-capture.md',
        title: 'Chapter 6: Typed mail and dev capture',
        description:
          'Apply migration 0007, build dual-body Camavel.Mail.Mailable values, inspect deliveries in storage/mail-capture and /_dev/mail, enqueue atomically via Mail.queue tx, and test with Mail_assertions.',
      },
      {
        rel: 'tutorial/07-testing-and-verification.md',
        title: 'Chapter 7: Testing and verification',
        description:
          'Unite offline Alcotest/QCheck2 suites, dual-dialect Db_harness suites, Test_client and Auth_harness feature tests, Query_counter N+1 budgets, compile-fail cram proofs, and the 11-command QA pass.',
      },
    ],
  },
  {
    title: 'Core Concepts',
    pages: [
      {
        rel: 'concepts/index.md',
        title: 'Core concepts overview',
        description:
          'Recommended reading order for Camavel direct-style OCaml 5, Eio, GADT routes, and single-source contract invariants.',
      },
      {
        rel: 'concepts/eio-env-and-tx.md',
        title: 'Direct-style Eio, Env.t, and Tx.t',
        description:
          'Direct-style OCaml 5 Eio handlers, explicit Camavel.Env.t capability records, and opaque single-connection Camavel_db.Tx.t transactions.',
      },
      {
        rel: 'concepts/architecture.md',
        title: 'Architecture and package layers',
        description:
          'Nine core package dependency graph, optional official add-ons, dual-mode camavel_shared, starter layout, and pg_bytecode_shim / argon2_preload shims.',
      },
      {
        rel: 'concepts/ecosystem.md',
        title: 'Camavel ecosystem',
        description:
          'Four-tier Camavel ecosystem: nine core packages, four official add-ons, five isolated production drivers, separately released wei companion libraries, naming rules, install lines, and package counts.',
      },
      {
        rel: 'concepts/routing-and-contracts.md',
        title: 'Routing and dual-mode contracts',
        description:
          'Access-indexed GADT routes in shared/, compile-time Router enforcement, and cross-stack refactor propagation across OCaml, Melange, and Vue 3.',
      },
      {
        rel: 'concepts/type-safe-contracts.md',
        title: 'Type-safe contracts and Patch',
        description:
          'Reified Camavel_shared.Contract.t schemas, width-safe scalar types, 3-state Patch.t semantics, tagged variants, and deterministic Contract_ts generation.',
      },
      {
        rel: 'concepts/models-and-queries.md',
        title: 'Models, queries, and db:check',
        description:
          'Bounded-context model modules, Query.Scope filters, explicit Batch_loader N+1 elimination, and PPX-free PostgreSQL 16 verification via Query_registry.',
      },
      {
        rel: 'concepts/frontend-paths.md',
        title: 'Inertia v3 and Camavel_html parity',
        description:
          'Shared domain, CSRF, validation bags, and 3-state Patch semantics across Vue 3 + Inertia v3 and zero-PPX Camavel_html + HTMX.',
      },
      {
        rel: 'concepts/packages-and-drivers.md',
        title: 'Package isolation and licensing',
        description:
          'MIT default workspace free of cloud SDKs, Dream, Lwt, and OpenSSL, five isolated production driver overlays, and runtime, overlay, and dev/build license audits.',
      },
      {
        rel: 'concepts/reload-and-module-boundaries.md',
        title: 'Reloads and module boundaries',
        description:
          'How explicit .mli cutoffs, Dune RPC v1, dynamic bytecode linking over ocamlrun, and proxy-unix-fd handoff keep camavel dev fast and zero-drop.',
      },
      {
        rel: 'concepts/from-laravel-to-ocaml.md',
        title: 'Laravel to Camavel field guide',
        description:
          'Prose comparison mapping Laravel PHP idioms onto OCaml 5 modules, records, option, result, Patch.t, and explicit capabilities.',
      },
    ],
  },
  {
    title: 'Guides',
    pages: [
      {
        rel: 'guide/database-backends.md',
        title: 'Database backends (SQLite and PostgreSQL)',
        description:
          'Zero-Docker SQLite 3 WAL starter profile, mandatory pragmas, production fail-closed guard, and zero-code .env switching to PostgreSQL 16.',
      },
      {
        rel: 'guide/packages-and-extensions.md',
        title: 'Packages and extensions',
        description:
          'Install and compose thirteen official packages, five isolated production drivers, separately released companion libraries, closure-record composition on Camavel.Env.t, and scripts/audit-licenses.py.',
      },
      {
        rel: 'guide/configuration-and-lifecycle.md',
        title: 'Configuration and lifecycle',
        description:
          'Applicative Camavel.Config startup decoding, redacted Secret.t and Database_url.t, LIFO Application.with_resource cleanup, deadlines, and SIGTERM drain.',
      },
      {
        rel: 'guide/routing-and-contracts.md',
        title: 'Routing and contracts',
        description:
          'Bidirectional GADT routes, Router.public/authenticated/verified enforcement, reified Contract.t schemas, route:list, and contract:generate.',
      },
      {
        rel: 'guide/data-and-testing.md',
        title: 'Data layer and testing',
        description:
          'Framework-owned Pool, cancellation-safe Tx.t, savepoint_on_unique, scopes, pagination, Batch_loader, Query_registry, Jobs.enqueue, and Db_harness.',
      },
      {
        rel: 'guide/migrations.md',
        title: 'Migrations and schema drift',
        description:
          'Plain reviewed SQL migrations 0001 through 0007 with .sqlite.sql companions, SHA-256 ledger, advisory locking, failed_nontx recovery, and migrate:check-drift.',
      },
      {
        rel: 'guide/frontend-and-views.md',
        title: 'Frontend, Inertia, and views',
        description:
          'Camavel_inertia v3 wire protocol, Vite 8 manifest/dev resolver, Vue 3 SFCs, and zero-PPX Camavel_html + Hx.* HTMX companion views.',
      },
      {
        rel: 'guide/cli-and-dev-workflow.md',
        title: 'CLI and dev workflow',
        description:
          'Daily workflow with camavel new, doctor, dev supervisor, tinker REPL, make:* generators, and skills:check.',
      },
      {
        rel: 'guide/architecture-walkthrough.md',
        title: 'Architecture walkthrough',
        description:
          'End-to-end tour tracing a post update request, compile-error hot reload, contract regeneration, db:check, and cancellation-safe rollback.',
        excludeFromFull: true,
      },
      {
        rel: 'guide/authentication-and-sessions.md',
        title: 'Authentication and sessions',
        description:
          'Argon2id Executor_pool password hashing, HKDF-HMAC signed email verification with throttled resend and idempotent session principal refresh, database-backed Session_store with fixation rotation, SHA-256 Reset_token links, persistent auth throttling, and Auth_harness.',
      },
      {
        rel: 'guide/validation-and-patches.md',
        title: 'Validation, smart constructors, and Patch',
        description:
          'Single-pass applicative Validation, UTF-8 scalar bounds, .mli smart constructors, Form_request negotiation, savepoint_on_unique_field, 3-state Patch.t + Patch_sql, and 409 optimistic locking.',
      },
      {
        rel: 'guide/policies-and-security.md',
        title: 'Policies and security',
        description:
          'Access-indexed GADT route guards, pure Camavel.Gate policies (Post_policy and Attachment_policy), Trusted_proxy CIDRs, CSRF/CSP/HSTS defaults, Stripe-style timestamped webhook signature verification, body caps, and Error_boundary scrubbing.',
      },
      {
        rel: 'guide/uploads-and-storage.md',
        title: 'Uploads and local storage',
        description:
          'Streaming multipart_form-eio uploads, 512-byte magic-byte Mime_sniff, traversal-proof Storage.Key and atomic Storage.Local, HKDF-HMAC temporary local-disk URLs, compensating cleanup, RFC 5987 downloads, and Storage.Fake.',
      },
      {
        rel: 'guide/mail-and-capture.md',
        title: 'Typed mail and local capture',
        description:
          'Dual-body Camavel.Mail.Mailable records, CRLF header-injection guards, atomic storage/mail-capture, dev-only /_dev/mail inspector, transactional Mail.queue + mail_outbox_audit, and Mail_assertions.',
      },
      {
        rel: 'guide/redis-and-valkey.md',
        title: 'Redis and Valkey driver',
        description:
          'Isolated camavel_driver_redis MIT overlay: pure-OCaml Eio RESP3 client pool, Cache.Driver, Session_store.Driver, atomic Lua EVALSHA sliding-window Rate_limit.Driver, Realtime.Broker, and Worker wakeup hook.',
      },
      {
        rel: 'guide/oauth-social-login.md',
        title: 'OAuth 2.0 and OIDC social login',
        description:
          'Optional camavel_socialite opam package (OAuth 2.0 + S256 PKCE, session-bound CSRF state, Google OIDC, GitHub, and custom providers over Camavel_http.Client with Client.Fake testability) plus isolated camavel_driver_oauth MIT overlay for pure-OCaml JWKS RS256/PS256/ES256/ES384/EdDSA verification and oauth_identities linking.',
      },
      {
        rel: 'guide/sanctum-tokens.md',
        title: 'Personal access tokens (camavel_sanctum)',
        description:
          'Optional camavel_sanctum opam package for Sanctum-style personal access tokens: hashed 256-bit bearer secrets, strict Authorization parsing, registered fail-closed abilities, required expiry, dual-dialect storage, and an audit trail.',
      },
      {
        rel: 'guide/facture.md',
        title: 'Stripe billing (camavel_facture)',
        description:
          'Optional camavel_facture opam package for first-party Stripe billing: hosted Checkout reservations, multi-item subscriptions, Billing Portal redirects, on-demand hosted invoices, Stripe Tax and Tax IDs, Billing Meters, dunning hooks and mailables, GDPR privacy unlinking, retention pruning, Config_check preflight, incremental adoption hooks, compile-time billing_scope entitlement gates, and the standalone camavel-facture CLI.',
      },
      {
        rel: 'guide/realtime-channels.md',
        title: 'Realtime channels (SSE and WebSockets)',
        description:
          'Zero-extra-dependency Camavel_http.Realtime channels: chunk-flushed SSE with Last-Event-ID replay, RFC 6455 WebSockets with strict Origin CSWSH protection, Gate.authorize_channel, bounded backpressure, and graceful SIGTERM drain.',
      },
      {
        rel: 'guide/workflows.md',
        title: 'Durable step workflows',
        description:
          'Transactional Camavel.Workflow orchestration with typed Step.run memoization across crashes, slot-free Step.sleep and Step.wait_event parking, crash-safe reverse-order saga compensation, and camavel workflow:* operator CLI.',
      },
      {
        rel: 'guide/deployment-and-operations.md',
        title: 'Deployment and operations',
        description:
          'Three-phase OCaml release image on Debian 13, camavel config:check and healthcheck, graceful draining behind Caddy, and a PostgreSQL 16 to 19 rehearsal.',
      },
      {
        rel: 'guide/post-quantum-tls.md',
        title: 'Post-quantum TLS',
        description:
          "put Camavel behind a proxy that supports X25519MLKEM768. Camavel's own TLS driver does not support it yet.",
      },
      {
        rel: 'guide/upgrading.md',
        title: 'Upgrading and dependency pins',
        description:
          'Application upgrade checklists, six-way .opam.locked parity refresh, lockstep OCaml and Melange compiler upgrades, migration/contract verification, and annotated release tag cutting.',
      },
      {
        rel: 'guide/correct-social-accounts.md',
        title: 'Correct social sign-in accounts',
        description:
          'For upgrades to 0.4.0 only: move, disable, or correct stored social sign-in accounts after a shared provider name or a shortened user ID, with PostgreSQL and SQLite scripts.',
      },
    ],
  },
  {
    title: 'Cookbook',
    pages: [
      {
        rel: 'cookbook/typed-endpoint.md',
        title: 'Add a typed API endpoint',
        description:
          'Recipe adding a dual-mode GADT route, reified Contract.t DTO, Router.authenticated handler, and generated TypeScript contract.',
      },
      {
        rel: 'cookbook/n-plus-one-free-queries.md',
        title: 'N+1-free list queries',
        description:
          'Combine Query.Scope, pagination, explicit Batch_loader projections, and Query_counter.with_max_queries ceilings.',
      },
      {
        rel: 'cookbook/testing-strategies.md',
        title: 'Choose a testing strategy',
        description:
          'Choose between pure Alcotest/QCheck2 unit tests, Env_mock fakes, in-process Test_client feature tests, and dual-dialect Db_harness suites.',
      },
      {
        rel: 'cookbook/reusable-extension.md',
        title: 'Package a reusable extension',
        description:
          'Compose applicative config decoders, LIFO Application resources, closure-record drivers, and isolated Dune workspaces.',
      },
      {
        rel: 'cookbook/production-caddy-docker.md',
        title: 'Production Caddy and Docker stack',
        description:
          'Deploy Camavel with Caddy 2.11 TLS, immutable hashed Vite asset caching, blocked manifest paths, read-only non-root containers, and PostgreSQL 16.',
      },
    ],
  },
  {
    title: 'Reference',
    pages: [
      {
        rel: 'reference/from-laravel-to-ocaml.md',
        title: 'Laravel to Camavel glossary',
        description:
          'Side-by-side mapping of all 13 core Laravel primitives onto exact Camavel OCaml 5 modules, types, and CLI commands.',
      },
      {
        rel: 'reference/glossary.md',
        title: 'A-to-Z framework glossary',
        description:
          'Definitions and cross-links for core Camavel types, modules, database helpers, shims, and CLI commands.',
      },
      {
        rel: 'reference/packages.md',
        title: 'Package map',
        description:
          'Live inventory of nine core packages, four official add-ons, five isolated production drivers, locked opam count, and public .mli interfaces.',
      },
      {
        rel: 'reference/inertia-compatibility.md',
        title: 'Inertia v3 compatibility',
        description:
          'Audited 19-capability Inertia v3 wire compatibility matrix across Camavel_inertia, Vue 3, and Melange + React backed by golden PV3-* fixtures.',
      },
      {
        rel: 'reference/compatibility.md',
        title: 'Compatibility and upgrade policy',
        description:
          'Tested OCaml, Dune, Melange, Eio, Caqti, PostgreSQL, SQLite, Node, and OS matrix, native C library requirements, lockstep compiler policy, and pre-1.0 SemVer .mli guarantees.',
      },
      {
        rel: 'reference/configuration.md',
        title: 'Environment variables',
        description:
          'Complete reference of Camavel core and starter environment keys, defaults, validation rules, and production fail-closed guards.',
      },
      {
        rel: 'reference/cli.md',
        title: 'camavel CLI',
        description:
          'All 32 camavel subcommands, flags, deterministic schemaVersion 1 JSON envelopes, and exit codes 0 through 5.',
      },
      {
        rel: 'reference/error-handling.md',
        title: 'Errors and status codes',
        description:
          'Mapping from HTTP, CSRF 419, Inertia 303/409, validation 422, database unique constraints, and Config boot errors to responses.',
      },
      {
        rel: 'reference/runtime-benchmarks.md',
        title: 'Runtime benchmarks',
        description:
          'Empirical macOS Apple M4 and Ubuntu 24.04 measurements for builds, warm reloads, Camavel_html compiles, cohttp-eio streaming, and pool cancellations.',
        excludeFromFull: true,
      },
      {
        rel: 'reference/troubleshooting.md',
        title: 'Troubleshooting',
        description:
          'Fixes for macOS Homebrew LIBRARY_PATH, Ubuntu ld --as-needed, PostgreSQL bytecode C-stubs, sun_path limits, ports, db:check casts, and migration checksums.',
      },
      {
        rel: 'reference/roadmap.md',
        title: 'Roadmap and status',
        description:
          'Current pre-1.0 alpha capabilities shipping on main, upcoming alpha subsystems, and operational/public-beta milestones.',
        excludeFromFull: true,
      },
    ],
  },
]

function extractOrThrow(content, pattern, label) {
  const match = content.match(pattern)?.[1]
  if (!match) {
    throw new Error(`generate-llms: expected ${label} in repository files`)
  }
  return match
}

function extractOpamPin(lockedText, pkg) {
  const escaped = pkg.replace(/[.*+?^${}()|[\]\\]/g, '\\$&')
  return extractOrThrow(
    lockedText,
    new RegExp(`"${escaped}"\\s*\\{\\s*=\\s*"([^"]+)"`),
    `opam package ${pkg}`,
  )
}

function toModuleName(filename) {
  const base = filename.replace(/\.mli$/, '')
  return base.charAt(0).toUpperCase() + base.slice(1)
}

function discoverMliModules(dir) {
  const full = join(REPO_ROOT, dir)
  if (!existsSync(full)) return []
  const out = []

  const scan = (current, prefix) => {
    for (const entry of readdirSync(current, { withFileTypes: true })) {
      if (entry.name === 'test' || entry.name === 'testing' || entry.name === 'bin' || entry.name === 'gen' || entry.name === '_build') {
        continue
      }
      const next = join(current, entry.name)
      if (entry.isDirectory()) {
        const subPrefix =
          entry.name === 'lib'
            ? prefix
            : prefix
              ? `${prefix}.${toModuleName(entry.name)}`
              : toModuleName(entry.name)
        scan(next, subPrefix)
      } else if (entry.isFile() && entry.name.endsWith('.mli')) {
        const mod = toModuleName(entry.name)
        out.push(prefix ? `${prefix}.${mod}` : mod)
      }
    }
  }

  scan(full, '')
  return out.sort()
}

function parseDuneProjectPackages(projectText, defaultPlan, workspaceLabel, pathForPkg) {
  const duneLang = extractOrThrow(projectText, /\(lang\s+dune\s+([0-9.]+)\)/, 'lang dune')
  const version = extractOrThrow(projectText, /\(version\s+([^\s)]+)\)/, 'version')
  const license = extractOrThrow(projectText, /\(license\s+([^\s)]+)\)/, 'license')
  const packages = []
  const pkgRe = /\(package\s+\(name\s+([a-z0-9_]+)\)\s+\(synopsis\s+"([^"]+)"\)/g
  for (const match of projectText.matchAll(pkgRe)) {
    const name = match[1]
    const synopsis = match[2]
    const pkgPath = pathForPkg(name)
    const isOfficialAddon =
      name === 'camavel_socialite' ||
      name === 'camavel_sanctum' ||
      name === 'camavel_facture' ||
      name === 'camavel_inertia_melange'
    packages.push({
      name,
      path: pkgPath,
      version,
      license,
      synopsis,
      defaultPlan: isOfficialAddon ? false : defaultPlan,
      workspaceLabel: isOfficialAddon
        ? 'Official add-on (root workspace)'
        : defaultPlan
          ? 'Core (default workspace)'
          : workspaceLabel,
      modules: discoverMliModules(pkgPath),
      executables: name === 'camavel_cli' ? ['camavel'] : [],
    })
  }
  return { duneLang, version, license, packages }
}

function readRepoContext() {
  const lockedText = readFileSync(join(REPO_ROOT, 'camavel.opam.locked'), 'utf8').replace(/\r\n/g, '\n')
  const s3LockedText = readFileSync(
    join(REPO_ROOT, 'drivers/s3/camavel_driver_s3.opam.locked'),
    'utf8',
  ).replace(/\r\n/g, '\n')
  const smtpLockedText = readFileSync(
    join(REPO_ROOT, 'drivers/smtp/camavel_driver_smtp.opam.locked'),
    'utf8',
  ).replace(/\r\n/g, '\n')
  const redisLockedText = readFileSync(
    join(REPO_ROOT, 'drivers/redis/camavel_driver_redis.opam.locked'),
    'utf8',
  ).replace(/\r\n/g, '\n')
  const oauthLockedText = readFileSync(
    join(REPO_ROOT, 'drivers/oauth/camavel_driver_oauth.opam.locked'),
    'utf8',
  ).replace(/\r\n/g, '\n')
  const tlsLockedText = readFileSync(
    join(REPO_ROOT, 'drivers/tls/camavel_driver_tls.opam.locked'),
    'utf8',
  ).replace(/\r\n/g, '\n')
  const rootDuneText = readFileSync(join(REPO_ROOT, 'dune-project'), 'utf8').replace(/\r\n/g, '\n')
  const s3DunePath = join(REPO_ROOT, 'drivers/s3/dune-project')
  const smtpDunePath = join(REPO_ROOT, 'drivers/smtp/dune-project')
  const redisDunePath = join(REPO_ROOT, 'drivers/redis/dune-project')
  const oauthDunePath = join(REPO_ROOT, 'drivers/oauth/dune-project')
  const tlsDunePath = join(REPO_ROOT, 'drivers/tls/dune-project')
  const fmtText = readFileSync(join(REPO_ROOT, '.ocamlformat'), 'utf8').replace(/\r\n/g, '\n')
  const starterPkg = JSON.parse(readFileSync(join(REPO_ROOT, 'starter/package.json'), 'utf8'))
  const ciText = readFileSync(join(REPO_ROOT, '.github/workflows/ci.yml'), 'utf8').replace(/\r\n/g, '\n')
  const composeText = readFileSync(join(REPO_ROOT, 'compose.prod.yaml'), 'utf8')

  const ocaml = extractOpamPin(lockedText, 'ocaml-base-compiler')
  const dune = extractOpamPin(lockedText, 'dune')
  const eioFull = extractOpamPin(lockedText, 'eio')
  const eioParts = eioFull.split('.')
  const eio = eioParts.length >= 2 ? `${eioParts[0]}.${eioParts[1]}` : eioFull
  const caqti = extractOpamPin(lockedText, 'caqti')
  const cohttpEio = extractOpamPin(lockedText, 'cohttp-eio')
  const melange = extractOpamPin(lockedText, 'melange')
  const sqliteLocked = extractOpamPin(lockedText, 'sqlite3')
  const sqliteEngineMin = '3.35.0'
  const reasonReact = extractOpamPin(lockedText, 'reason-react')
  const ocamlLsp = extractOpamPin(lockedText, 'ocaml-lsp-server')
  const utop = extractOpamPin(lockedText, 'utop')
  const ocamlformat = extractOrThrow(fmtText, /^version\s*=\s*([^\s]+)/m, 'ocamlformat version')
  const postgres = extractOrThrow(composeText, /image:[ \t]*postgres:(\d+)(?=[-\s])/m, 'production postgres image major')
  const node = extractOrThrow(ciText, /node-version:[ \t]*["']?([^"'\s]+)["']?/m, 'node-version')
  const inertiaVue = String(starterPkg?.dependencies?.['@inertiajs/vue3'] ?? '').replace(/^[\^~]/, '')
  const inertia = `v${inertiaVue.split('.')[0]}`

  const lockedPackageCount = (lockedText.match(/^\s*"[^"]+"\s*\{=/gm) ?? []).length
  const s3LockedCount = (s3LockedText.match(/^\s*"[^"]+"\s*\{=/gm) ?? []).length
  const smtpLockedCount = (smtpLockedText.match(/^\s*"[^"]+"\s*\{=/gm) ?? []).length
  const redisLockedCount = (redisLockedText.match(/^\s*"[^"]+"\s*\{=/gm) ?? []).length
  const oauthLockedCount = (oauthLockedText.match(/^\s*"[^"]+"\s*\{=/gm) ?? []).length
  const tlsLockedCount = (tlsLockedText.match(/^\s*"[^"]+"\s*\{=/gm) ?? []).length
  const rootParsed = parseDuneProjectPackages(
    rootDuneText,
    true,
    'Default MIT',
    (name) => `packages/${name}`,
  )
  const packages = [...rootParsed.packages]
  if (existsSync(s3DunePath)) {
    const s3Parsed = parseDuneProjectPackages(
      readFileSync(s3DunePath, 'utf8').replace(/\r\n/g, '\n'),
      false,
      'S3 overlay (dune-workspace.s3 / dune-workspace.drivers)',
      () => 'drivers/s3',
    )
    packages.push(...s3Parsed.packages)
  }
  if (existsSync(smtpDunePath)) {
    const smtpParsed = parseDuneProjectPackages(
      readFileSync(smtpDunePath, 'utf8').replace(/\r\n/g, '\n'),
      false,
      'SMTP/HTTP mail overlay (dune-workspace.drivers)',
      () => 'drivers/smtp',
    )
    packages.push(...smtpParsed.packages)
  }
  if (existsSync(redisDunePath)) {
    const redisParsed = parseDuneProjectPackages(
      readFileSync(redisDunePath, 'utf8').replace(/\r\n/g, '\n'),
      false,
      'Redis/Valkey overlay (dune-workspace.drivers)',
      () => 'drivers/redis',
    )
    packages.push(...redisParsed.packages)
  }
  if (existsSync(oauthDunePath)) {
    const oauthParsed = parseDuneProjectPackages(
      readFileSync(oauthDunePath, 'utf8').replace(/\r\n/g, '\n'),
      false,
      'OAuth/OIDC overlay (dune-workspace.drivers)',
      () => 'drivers/oauth',
    )
    packages.push(...oauthParsed.packages)
  }
  if (existsSync(tlsDunePath)) {
    const tlsParsed = parseDuneProjectPackages(
      readFileSync(tlsDunePath, 'utf8').replace(/\r\n/g, '\n'),
      false,
      'Pure-OCaml TLS overlay (dune-workspace.tls / dune-workspace.drivers)',
      () => 'drivers/tls',
    )
    packages.push(...tlsParsed.packages)
  }

  return {
    pins: {
      ocaml,
      dune,
      duneLang: rootParsed.duneLang,
      eio,
      caqti,
      cohttpEio,
      ocamlformat,
      melange,
      postgres,
      node,
      inertia,
      inertiaVue,
      releaseVersion: rootParsed.version,
      releaseTag: `v${rootParsed.version}`,
      sqliteLocked,
      sqliteEngineMin,
      reasonReact,
      ocamlLsp,
      utop,
      defaultLockedCount: lockedPackageCount,
      s3LockedCount,
      smtpLockedCount,
      redisLockedCount,
      oauthLockedCount,
      tlsLockedCount,
    },
    workspace: {
      version: rootParsed.version,
      license: rootParsed.license,
      duneLang: rootParsed.duneLang,
      lockedPackageCount,
      packages,
    },
  }
}

function relToCanonicalUrl(rel, siteUrl) {
  const htmlPath = rel.replace(/(^|\/)index\.md$/, '$1').replace(/\.md$/, '.html')
  return new URL(htmlPath, siteUrl).href
}

function renderPackagesTableMarkdown(workspace) {
  const rows = workspace.packages.map((pkg) => {
    const comps = []
    if (pkg.modules.length > 0) comps.push(`library (${pkg.modules.length} .mli)`)
    for (const exe of pkg.executables) comps.push(`\`exe:${exe}\``)
    return `| \`${pkg.name}\` | \`${pkg.path}\` | \`${pkg.version}\` | ${pkg.license} | ${pkg.workspaceLabel} | ${comps.join(', ')} |`
  })

  const moduleSections = workspace.packages
    .map((pkg) => {
      const items = pkg.modules.map((m) => `- \`${m}\``).join('\n')
      return `### \`${pkg.name}\`\n\n${pkg.synopsis}\n\n${items}`
    })
    .join('\n\n')

  return [
    '| Package | Path | Version | License | Workspace | Components |',
    '| --- | --- | --- | --- | --- | --- |',
    ...rows,
    '',
    `The default workspace targets Dune language \`${workspace.duneLang}\` under the \`${workspace.license}\` license (\`v${workspace.version}\`), and \`camavel.opam.locked\` pins **${workspace.lockedPackageCount}** exact opam packages.`,
    '',
    '## Public `.mli` interfaces by package',
    '',
    moduleSections,
  ].join('\n')
}

function cleanMarkdownForLlmsFull(rel, raw, ctx, siteUrl) {
  let content = raw.replace(/\r\n/g, '\n')

  // Strip YAML frontmatter
  content = content.replace(/^---\n[\s\S]*?\n---\n+/, '')

  // Strip Vue <script setup> blocks
  content = content.replace(/<script\b[^>]*>[\s\S]*?<\/script>\n*/g, '')

  // Replace dynamic Vue table/list in reference/packages.md with clean Markdown
  if (rel === 'reference/packages.md') {
    content = content.replace(
      /<table>[\s\S]*?<\/div>/m,
      `${renderPackagesTableMarkdown(ctx.workspace)}`,
    )
  }

  // Convert VitePress ::: info ... ::: containers into clean blockquotes
  content = content.replace(
    /^::: (?:info|tip|warning|danger)(?: ([^\n]+))?\n([\s\S]*?)\n:::/gm,
    (_m, heading, body) => {
      const titleLine = heading ? `> **${heading.trim()}**` : '> **Note**'
      const bodyLines = body
        .trim()
        .split('\n')
        .map((l) => (l.trim() ? `> ${l}` : '>'))
      return [titleLine, '>', ...bodyLines].join('\n')
    },
  )

  // Interpolate build-time toolchain and workspace placeholders
  const replacements = new Map([
    ['{{ pins.ocaml }}', ctx.pins.ocaml],
    ['{{ pins.dune }}', ctx.pins.dune],
    ['{{ pins.duneLang }}', ctx.pins.duneLang],
    ['{{ pins.eio }}', ctx.pins.eio],
    ['{{ pins.caqti }}', ctx.pins.caqti],
    ['{{ pins.cohttpEio }}', ctx.pins.cohttpEio],
    ['{{ pins.ocamlformat }}', ctx.pins.ocamlformat],
    ['{{ pins.melange }}', ctx.pins.melange],
    ['{{ pins.postgres }}', ctx.pins.postgres],
    ['{{ pins.node }}', ctx.pins.node],
    ['{{ pins.inertia }}', ctx.pins.inertia],
    ['{{ pins.inertiaVue }}', ctx.pins.inertiaVue],
    ['{{ pins.releaseVersion }}', ctx.pins.releaseVersion],
    ['{{ pins.releaseTag }}', ctx.pins.releaseTag],
    ['{{ pins.sqliteLocked }}', ctx.pins.sqliteLocked],
    ['{{ pins.sqliteEngineMin }}', ctx.pins.sqliteEngineMin],
    ['{{ pins.reasonReact }}', ctx.pins.reasonReact],
    ['{{ pins.ocamlLsp }}', ctx.pins.ocamlLsp],
    ['{{ pins.utop }}', ctx.pins.utop],
    ['{{ pins.defaultLockedCount }}', String(ctx.pins.defaultLockedCount)],
    ['{{ pins.s3LockedCount }}', String(ctx.pins.s3LockedCount)],
    ['{{ pins.smtpLockedCount }}', String(ctx.pins.smtpLockedCount)],
    ['{{ pins.redisLockedCount }}', String(ctx.pins.redisLockedCount)],
    ['{{ pins.oauthLockedCount }}', String(ctx.pins.oauthLockedCount)],
    ['{{ pins.tlsLockedCount }}', String(ctx.pins.tlsLockedCount)],
    ['{{ workspace.version }}', ctx.workspace.version],
    ['{{ workspace.license }}', ctx.workspace.license],
    ['{{ workspace.duneLang }}', ctx.workspace.duneLang],
    ['{{ workspace.lockedPackageCount }}', String(ctx.workspace.lockedPackageCount)],
    ['{{ workspace.packages.length }}', String(ctx.workspace.packages.length)],
  ])
  for (const [token, value] of replacements) {
    content = content.replaceAll(token, value)
  }

  // Replace simple inline HTML code/strong/kbd wrappers
  content = content
    .replace(/<code>([^<]+)<\/code>/g, '`$1`')
    .replace(/<strong>([^<]+)<\/strong>/g, '**$1**')
    .replace(/<kbd>([^<]+)<\/kbd>/g, '`$1`')

  // Rewrite checked fenced snippet headers for clean LLM reading
  content = content
    .replace(/^```ocaml (?:check|melange-check)(?: compile-fail)?$/gm, '```ocaml')
    .replace(/^```(?:ts|typescript) check(?: compile-fail)?$/gm, '```ts')
    .replace(/^```vue check(?: compile-fail)?$/gm, '```vue')
    .replace(/^```mlx check(?: compile-fail)?$/gm, '```tsx')

  // Rewrite root-relative Markdown links (/guide/...) to canonical full URLs
  content = content.replace(/\]\(\/([^)#\s]+)(#[^)\s]*)?\)/g, (_m, pathPart, hashPart = '') => {
    const normalized = pathPart.endsWith('/')
      ? pathPart
      : pathPart.endsWith('.html')
        ? pathPart
        : `${pathPart}.html`
    return `](${new URL(normalized, siteUrl).href}${hashPart})`
  })

  return content.trim()
}

export function generateLlmsFiles({ outDir, siteUrl }) {
  const ctx = readRepoContext()
  const llmsFullUrl = new URL('llms-full.txt', siteUrl).href

  const indexLines = [
    '# Camavel',
    '',
    `> An MIT-licensed, Laravel-inspired full-stack web framework for OCaml (pre-1.0 beta; pinned OCaml ${ctx.pins.ocaml}, Dune ${ctx.pins.dune}, Eio ${ctx.pins.eio}, Caqti ${ctx.pins.caqti}, Melange ${ctx.pins.melange}, PostgreSQL ${ctx.pins.postgres}, Node ${ctx.pins.node}, Inertia ${ctx.pins.inertia}). Features zero-Docker SQLite 3 WAL dev with PostgreSQL ${ctx.pins.postgres} parity, direct-style Eio handlers over explicit Camavel.Env.t capabilities, access-indexed GADT routes, dual-mode camavel_shared contracts for Yojson, TypeScript, and Melange, cancellation-safe single-connection Camavel_db.Tx.t transactions, SQL-first migrations with drift checks, Inertia v3 + Vue 3 alongside Melange + reason-react and zero-PPX Camavel_html + HTMX, and a port-holding camavel dev hot-reload supervisor. The Camavel ecosystem has nine core packages, four official add-ons, five isolated production drivers, and separately released companion libraries. Camavel is an independent open-source project and is not affiliated with or endorsed by Laravel.`,
    '',
    `For the complete concatenated documentation in reading order, read [llms-full.txt](${llmsFullUrl}).`,
    '',
  ]

  const fullParts = [
    '# Camavel Documentation (Full)',
    '',
    `> Complete pre-1.0 beta documentation for Camavel (OCaml ${ctx.pins.ocaml}, Dune ${ctx.pins.dune}, Eio ${ctx.pins.eio}, Melange ${ctx.pins.melange}, PostgreSQL ${ctx.pins.postgres}, Node ${ctx.pins.node}, MIT License). An MIT-licensed, Laravel-inspired full-stack web framework for OCaml.`,
    `> Canonical index: ${new URL('llms.txt', siteUrl).href}`,
    '',
  ]

  for (const section of SECTIONS) {
    indexLines.push(`## ${section.title}`)
    indexLines.push('')
    for (const page of section.pages) {
      const canonicalUrl = relToCanonicalUrl(page.rel, siteUrl)
      indexLines.push(`- [${page.title}](${canonicalUrl}): ${page.description}`)

      if (!page.excludeFromFull) {
        const mdPath = join(DOCS_DIR, page.rel)
        const raw = readFileSync(mdPath, 'utf8')
        const cleaned = cleanMarkdownForLlmsFull(page.rel, raw, ctx, siteUrl)
        fullParts.push('---')
        fullParts.push('')
        fullParts.push(`Source: ${canonicalUrl}`)
        fullParts.push('')
        fullParts.push(cleaned)
        fullParts.push('')
      }
    }
    if (section.title === 'Reference') {
      const apiUrl = new URL('api/', siteUrl).href
      indexLines.push(
        `- [Unified OCaml API Reference (odoc)](${apiUrl}): Complete hyperlinked .mli signatures and package overviews across all core MIT packages and isolated S3, SMTP, Redis, OAuth, and TLS production drivers.`,
      )
    }
    indexLines.push('')
  }

  writeFileSync(join(outDir, 'llms.txt'), `${indexLines.join('\n').trimEnd()}\n`, 'utf8')
  writeFileSync(join(outDir, 'llms-full.txt'), `${fullParts.join('\n').trimEnd()}\n`, 'utf8')
}

if (process.argv[1] && resolve(process.argv[1]) === fileURLToPath(import.meta.url)) {
  const base = process.env.DOCS_BASE ?? '/camavel/'
  const siteUrl = new URL(base, process.env.DOCS_ORIGIN ?? 'https://georgebuilds.github.io')
  const outDir = resolve(DOCS_DIR, process.env.DOCS_OUT_DIR ?? '.vitepress/dist')
  generateLlmsFiles({ outDir, siteUrl })
  console.log(`Generated llms.txt and llms-full.txt in ${outDir}`)
}
