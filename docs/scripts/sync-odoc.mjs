import { spawnSync } from 'node:child_process'
import {
  chmodSync,
  copyFileSync,
  existsSync,
  mkdirSync,
  readdirSync,
  readFileSync,
  rmSync,
  statSync,
  writeFileSync,
} from 'node:fs'
import { dirname, join, relative, resolve } from 'node:path'
import { fileURLToPath } from 'node:url'

const SCRIPTS_DIR = dirname(fileURLToPath(import.meta.url))
const DOCS_DIR = resolve(SCRIPTS_DIR, '..')
const REPO_ROOT = resolve(DOCS_DIR, '..')
const PASSERBY_PATH = join(DOCS_DIR, '.vitepress', 'passerby.json')
const TRADEMARK_DISCLAIMER =
  'Released under the MIT License. Laravel is a registered trademark of Laravel Holdings Inc. Camavel is an independent open-source project and is not affiliated with or endorsed by Laravel.'

const LAYER_GROUPS = [
  {
    id: 'shared',
    title: 'Dual-mode Shared Layer',
    subtitle: 'Stdlib-only contract, patch, ID, and GADT route primitives compiled for native OCaml 5 and Melange.',
    packages: ['camavel_shared'],
  },
  {
    id: 'database',
    title: 'Database and Migrations',
    subtitle: 'Cancellation-safe Eio pools, single-connection transactions, durable queues, and SQL-first migrations.',
    packages: ['camavel_db', 'camavel_migrations'],
  },
  {
    id: 'web',
    title: 'HTTP, HTML, and Inertia v3',
    subtitle: 'Cohttp-eio HTTP/1.1 engine, GADT router, browser security, zero-PPX HTML5/HTMX, and Inertia v3.',
    packages: ['camavel_http', 'camavel_html', 'camavel_inertia'],
  },
  {
    id: 'melange',
    title: 'Melange and React Frontend',
    subtitle: 'Direct Js.Json contract codecs and typed @inertiajs/react v3 bindings compiled by Melange.',
    packages: ['camavel_inertia_melange'],
  },
  {
    id: 'application',
    title: 'Application Facade, Testing, and CLI',
    subtitle: 'Full-stack Env.t capabilities, authentication, validation, storage, mail, test harnesses, and CLI.',
    packages: ['camavel', 'camavel_test', 'camavel_cli'],
  },
  {
    id: 'optional',
    title: 'Official Add-on Packages',
    subtitle: 'Opt-in MIT opam packages for OAuth 2.0 / OIDC social login, Sanctum-style personal access tokens, and Camavel Facture Stripe billing without bloating default applications.',
    packages: ['camavel_socialite', 'camavel_sanctum', 'camavel_facture'],
  },
  {
    id: 'drivers',
    title: 'Isolated Production Drivers',
    subtitle:
      'Optional overlay packages for AWS SigV4 S3/R2/MinIO storage, RFC 5321/5322 SMTP/HTTPS mail, Redis/Valkey RESP3 backends, OAuth 2.0 / OIDC login, and pure-OCaml OCaml-TLS HTTPS.',
    packages: [
      'camavel_driver_s3',
      'camavel_driver_smtp',
      'camavel_driver_redis',
      'camavel_driver_oauth',
      'camavel_driver_tls',
    ],
  },
]

const LAYER_BY_PKG = new Map()
for (const g of LAYER_GROUPS) {
  for (const pkg of g.packages) LAYER_BY_PKG.set(pkg, g.id)
}

function parseArgs(argv) {
  const opts = {
    buildIfMissing: false,
    skipDrivers: false,
    outDir: resolve(DOCS_DIR, 'public', 'api'),
    base: process.env.DOCS_BASE ?? '/camavel/',
    origin: process.env.DOCS_ORIGIN ?? 'https://georgebuilds.github.io',
    json: false,
  }
  for (let i = 0; i < argv.length; i += 1) {
    const a = argv[i]
    if (a === '--build-if-missing' || a === '--require-existing-or-build') {
      opts.buildIfMissing = true
    } else if (a === '--skip-drivers') {
      opts.skipDrivers = true
    } else if (a === '--out-dir' && argv[i + 1]) {
      opts.outDir = resolve(REPO_ROOT, argv[i + 1])
      i += 1
    } else if (a === '--base' && argv[i + 1]) {
      opts.base = argv[i + 1]
      i += 1
    } else if (a === '--origin' && argv[i + 1]) {
      opts.origin = argv[i + 1]
      i += 1
    } else if (a === '--json') {
      opts.json = true
    }
  }
  if (!opts.base.startsWith('/')) opts.base = `/${opts.base}`
  if (!opts.base.endsWith('/')) opts.base = `${opts.base}/`
  opts.origin = opts.origin.replace(/\/+$/, '')
  return opts
}

function readText(file) {
  return readFileSync(file, 'utf8').replace(/\r\n/g, '\n')
}

function escapeHtml(str) {
  return String(str)
    .replaceAll('&', '&amp;')
    .replaceAll('<', '&lt;')
    .replaceAll('>', '&gt;')
    .replaceAll('"', '&quot;')
}

function extractOpamPin(lockedText, pkg) {
  const escaped = pkg.replace(/[.*+?^${}()|[\]\\]/g, '\\$&')
  const match = lockedText.match(new RegExp(`"${escaped}"\\s*\\{\\s*=\\s*"([^"]+)"`))
  return match ? match[1] : ''
}

function readBannerPins() {
  const locked = readText(join(REPO_ROOT, 'camavel.opam.locked'))
  const ocaml = extractOpamPin(locked, 'ocaml-base-compiler') || '5.5.2'
  const dune = extractOpamPin(locked, 'dune') || '3.25.0'
  const eioRaw = extractOpamPin(locked, 'eio') || '1.6'
  const eioParts = eioRaw.split('.')
  const eio = eioParts.length >= 2 ? `${eioParts[0]}.${eioParts[1]}` : eioRaw
  const melange = extractOpamPin(locked, 'melange') || '7.0.1-55'
  return { ocaml, dune, eio, melange }
}

function parseDuneProjectMetadata() {
  const meta = new Map()
  const files = [
    join(REPO_ROOT, 'dune-project'),
    join(REPO_ROOT, 'drivers', 's3', 'dune-project'),
    join(REPO_ROOT, 'drivers', 'smtp', 'dune-project'),
    join(REPO_ROOT, 'drivers', 'redis', 'dune-project'),
    join(REPO_ROOT, 'drivers', 'oauth', 'dune-project'),
    join(REPO_ROOT, 'drivers', 'tls', 'dune-project'),
  ]
  for (const file of files) {
    if (!existsSync(file)) continue
    const text = readText(file)
    const version = text.match(/\(version\s+([^\s)]+)\)/)?.[1] ?? '0.1.0'
    const pkgRe = /\(package\s+\(name\s+([a-z0-9_]+)\)\s+\(synopsis\s+"([^"]+)"\)/g
    for (const m of text.matchAll(pkgRe)) {
      meta.set(m[1], { name: m[1], version, synopsis: m[2] })
    }
  }
  return meta
}

function readPasserbySnippet() {
  const cfg = existsSync(PASSERBY_PATH)
    ? JSON.parse(readFileSync(PASSERBY_PATH, 'utf8'))
    : { beaconUrl: 'https://analytics.georgebuilds.com/b.js', siteId: 'xs3zgx' }
  const siteId =
    process.env.CAMAVEL_PASSERBY_SITE_ID?.trim() ||
    (cfg.siteId !== null && cfg.siteId !== undefined ? String(cfg.siteId).trim() : '')
  if (!siteId) return ''
  const beaconUrl = String(cfg.beaconUrl || 'https://analytics.georgebuilds.com/b.js').trim()
  return `<script defer src="${escapeHtml(beaconUrl)}" data-site="${escapeHtml(siteId)}"></script>`
}

function runDuneDocBuild(args, extraEnv = {}) {
  const env = { ...process.env, ODOC_WARN_ERROR: 'true', OCAML_COLOR: 'never', ...extraEnv }
  let res = spawnSync('dune', args, { cwd: REPO_ROOT, encoding: 'utf8', env })
  if (res.error && res.error.code === 'ENOENT') {
    res = spawnSync('opam', ['exec', '--', 'dune', ...args], {
      cwd: REPO_ROOT,
      encoding: 'utf8',
      env,
    })
  }
  if (res.status !== 0) {
    throw new Error(
      `Failed running dune ${args.join(' ')} (exit ${res.status}):\n${(res.stderr || res.stdout || '').trim()}`,
    )
  }
}

function findDriverHtmlRoots() {
  const candidates = [
    join(REPO_ROOT, 'drivers', '_build', 'drivers_overlay', '_doc', '_html'),
    join(REPO_ROOT, 'drivers', 's3', '_build', 's3_overlay', '_doc', '_html'),
    join(REPO_ROOT, 'drivers', 'smtp', '_build', 'drivers_overlay', '_doc', '_html'),
    join(REPO_ROOT, 'drivers', 'redis', '_build', 'drivers_overlay', '_doc', '_html'),
    join(REPO_ROOT, 'drivers', 'oauth', '_build', 'drivers_overlay', '_doc', '_html'),
    join(REPO_ROOT, 'drivers', 'tls', '_build', 'tls_overlay', '_doc', '_html'),
    join(REPO_ROOT, 'drivers', 'tls', '_build', 'drivers_overlay', '_doc', '_html'),
  ]
  return candidates.filter((dir) => existsSync(dir))
}

function ensureOdocBuilt(opts) {
  const coreRoot = join(REPO_ROOT, '_build', 'default', '_doc', '_html')
  if (!existsSync(coreRoot)) {
    if (!opts.buildIfMissing) {
      throw new Error(
        `Missing odoc HTML output at ${coreRoot}. Run "ODOC_WARN_ERROR=true dune build @doc" first or pass --build-if-missing.`,
      )
    }
    runDuneDocBuild(['build', '@doc'])
  }
  if (!opts.skipDrivers && findDriverHtmlRoots().length === 0 && opts.buildIfMissing) {
    const installLib = join(REPO_ROOT, '_build', 'install', 'default', 'lib')
    if (!existsSync(installLib)) {
      runDuneDocBuild(['build', '@install'])
    }
    const driversWs = join(REPO_ROOT, 'dune-workspace.drivers')
    const s3Ws = join(REPO_ROOT, 'dune-workspace.s3')
    if (existsSync(driversWs)) {
      runDuneDocBuild(['build', '--workspace', driversWs, '--root', 'drivers', '@doc'], {
        OCAMLPATH: installLib,
      })
    } else if (existsSync(s3Ws)) {
      runDuneDocBuild(['build', '--workspace', s3Ws, '--root', 'drivers/s3', '@doc'], {
        OCAMLPATH: installLib,
      })
    }
  }
  return { coreRoot, driverRoots: opts.skipDrivers ? [] : findDriverHtmlRoots() }
}

function copyDirFiltered(src, dest) {
  mkdirSync(dest, { recursive: true })
  const entries = readdirSync(src, { withFileTypes: true }).sort((a, b) =>
    a.name.localeCompare(b.name),
  )
  for (const entry of entries) {
    if (entry.name.endsWith('.html.json')) continue
    const from = join(src, entry.name)
    const to = join(dest, entry.name)
    if (entry.isDirectory()) {
      copyDirFiltered(from, to)
    } else if (entry.isFile()) {
      copyFileSync(from, to)
      chmodSync(to, 0o644)
    }
  }
}

function walkFilesSorted(dir, predicate, out = []) {
  if (!existsSync(dir)) return out
  const entries = readdirSync(dir, { withFileTypes: true }).sort((a, b) =>
    a.name.localeCompare(b.name),
  )
  for (const entry of entries) {
    const full = join(dir, entry.name)
    if (entry.isDirectory()) walkFilesSorted(full, predicate, out)
    else if (entry.isFile() && predicate(entry.name, full)) out.push(full)
  }
  return out
}

function buildApiThemeCss() {
  return `:root {
  --fw-accent: #f53003;
  --fw-action: #c42602;
  --fw-action-hover: #a62209;
  --fw-action-text: #ffffff;
  --fw-lang: #b34700;
  --fw-lang-soft: #fdf0e6;
  --fw-example-top: #fff1ea;
  --fw-example-bg: #fff8f4;
  --fw-example-border: #ebcec2;
  --vp-c-bg: #fffcfa;
  --vp-c-bg-alt: #f7f2f0;
  --vp-c-bg-elv: #ffffff;
  --vp-c-bg-soft: #f7f2f0;
  --vp-c-border: #d9cbc8;
  --vp-c-divider: #e7dcd8;
  --vp-c-text-1: #251d20;
  --vp-c-text-2: #5e5055;
  --vp-c-text-3: #75666a;
  --vp-c-brand-1: #ac2c13;
  --vp-c-brand-soft: #fbe5dc;
  --fw-sans: ui-sans-serif, system-ui, -apple-system, BlinkMacSystemFont, "Segoe UI", sans-serif;
  --fw-mono: ui-monospace, SFMono-Regular, Menlo, Monaco, Consolas, monospace;
}

@media (prefers-color-scheme: dark) {
  :root:not([data-theme="light"]) {
    --fw-accent: #ff6847;
    --fw-action: #ff795d;
    --fw-action-hover: #ff937d;
    --fw-action-text: #211611;
    --fw-lang: #ffb37b;
    --fw-lang-soft: #3d2817;
    --fw-example-top: #38241f;
    --fw-example-bg: #262020;
    --fw-example-border: #5a3931;
    --vp-c-bg: #1c181a;
    --vp-c-bg-alt: #211c1e;
    --vp-c-bg-elv: #292124;
    --vp-c-bg-soft: #292124;
    --vp-c-border: #544449;
    --vp-c-divider: #44373b;
    --vp-c-text-1: #f7efed;
    --vp-c-text-2: #cfbfc1;
    --vp-c-text-3: #ae9da0;
    --vp-c-brand-1: #ff947d;
    --vp-c-brand-soft: #432923;
  }
}

.dark {
  --fw-accent: #ff6847;
  --fw-action: #ff795d;
  --fw-action-hover: #ff937d;
  --fw-action-text: #211611;
  --fw-lang: #ffb37b;
  --fw-lang-soft: #3d2817;
  --fw-example-top: #38241f;
  --fw-example-bg: #262020;
  --fw-example-border: #5a3931;
  --vp-c-bg: #1c181a;
  --vp-c-bg-alt: #211c1e;
  --vp-c-bg-elv: #292124;
  --vp-c-bg-soft: #292124;
  --vp-c-border: #544449;
  --vp-c-divider: #44373b;
  --vp-c-text-1: #f7efed;
  --vp-c-text-2: #cfbfc1;
  --vp-c-text-3: #ae9da0;
  --vp-c-brand-1: #ff947d;
  --vp-c-brand-soft: #432923;
}

* {
  box-sizing: border-box;
}

body.odoc,
body.fw-api-home {
  margin: 0;
  padding: 0;
  background: var(--vp-c-bg);
  color: var(--vp-c-text-1);
  font-family: var(--fw-sans);
  line-height: 1.65;
}

body.odoc a,
body.fw-api-home a {
  color: var(--vp-c-brand-1);
}

body.odoc a:hover,
body.fw-api-home a:hover {
  color: var(--fw-action-hover);
}

.fw-alpha-banner {
  position: relative;
  min-height: 2.5rem;
  display: flex;
  align-items: center;
  justify-content: center;
  padding: 0.35rem 1rem;
  border-bottom: 1px solid var(--vp-c-divider);
  background: var(--fw-lang-soft);
  color: var(--vp-c-text-1);
  font-size: 0.8125rem;
  line-height: 1.35;
}

.fw-alpha-banner-inner {
  display: flex;
  flex-wrap: wrap;
  align-items: center;
  justify-content: center;
  gap: 0.45rem 0.75rem;
  max-width: 82rem;
  text-align: center;
}

.fw-alpha-pill {
  display: inline-flex;
  align-items: center;
  padding: 0.1rem 0.55rem;
  border-radius: 999px;
  background: var(--fw-lang);
  color: var(--fw-action-text);
  font-weight: 650;
  font-size: 0.75rem;
  letter-spacing: 0.01em;
}

.fw-api-topbar {
  display: flex;
  flex-wrap: wrap;
  align-items: center;
  justify-content: space-between;
  gap: 0.75rem 1.25rem;
  padding: 0.75rem 1.5rem;
  border-bottom: 1px solid var(--vp-c-divider);
  background: var(--vp-c-bg-alt);
  font-size: 0.875rem;
}

.fw-api-brand {
  display: inline-flex;
  align-items: center;
  gap: 0.5rem;
  font-weight: 700;
  color: var(--vp-c-text-1);
  text-decoration: none;
}

.fw-api-logo {
  display: block;
  flex: none;
  height: 26px;
  width: auto;
}

.fw-api-nav {
  display: flex;
  flex-wrap: wrap;
  align-items: center;
  gap: 0.85rem 1.15rem;
}

.fw-api-nav a {
  color: var(--vp-c-text-1);
  text-decoration: none;
  font-weight: 550;
}

.fw-api-nav a:hover {
  color: var(--vp-c-brand-1);
  text-decoration: underline;
  text-underline-offset: 0.2em;
}

.fw-api-nav a.is-current {
  color: var(--vp-c-brand-1);
  font-weight: 700;
}

body.odoc > nav.odoc-nav,
body.odoc > header.odoc-preamble,
body.odoc > div.odoc-tocs,
body.odoc > div.odoc-content {
  max-width: 72rem;
  margin-left: auto;
  margin-right: auto;
  padding-left: 1.5rem;
  padding-right: 1.5rem;
}

body.odoc > nav.odoc-nav {
  margin-top: 1.25rem;
  padding-top: 0.65rem;
  padding-bottom: 0.65rem;
  border: 1px solid var(--vp-c-divider);
  border-radius: 0.5rem;
  background: var(--vp-c-bg-alt);
  color: var(--vp-c-text-2);
  font-size: 0.875rem;
}

body.odoc > header.odoc-preamble {
  margin-top: 1.25rem;
  border-bottom: 1px solid var(--vp-c-divider);
  padding-bottom: 1rem;
}

body.odoc h1,
body.odoc h2,
body.odoc h3,
body.fw-api-home h1,
body.fw-api-home h2,
body.fw-api-home h3 {
  color: var(--vp-c-text-1);
}

body.odoc code,
body.odoc pre,
body.fw-api-home code {
  font-family: var(--fw-mono);
}

body.odoc .odoc-spec {
  margin: 0.9rem 0;
  padding: 0.75rem 1rem;
  border: 1px solid var(--fw-example-border);
  border-left: 3px solid var(--fw-lang);
  border-radius: 0.5rem;
  background: var(--fw-example-bg);
}

body.odoc .odoc-spec .spec {
  background: transparent;
  border: 0;
  color: var(--vp-c-text-1);
}

body.odoc .odoc-spec .spec-doc {
  margin-top: 0.5rem;
  color: var(--vp-c-text-2);
}

body.odoc .odoc-spec .keyword {
  color: var(--fw-lang);
  font-weight: 600;
}

body.odoc .odoc-tocs {
  margin-top: 1rem;
  margin-bottom: 1rem;
}

body.odoc .odoc-local-toc {
  position: static;
  width: auto;
  max-height: none;
  padding: 0.75rem 1rem;
  border: 1px solid var(--vp-c-divider);
  border-radius: 0.5rem;
  background: var(--vp-c-bg-soft);
}

.fw-api-main {
  max-width: 76rem;
  margin: 0 auto;
  padding: 2rem 1.5rem 3rem;
}

.fw-api-hero {
  padding-bottom: 1.5rem;
  border-bottom: 1px solid var(--vp-c-divider);
  margin-bottom: 2rem;
}

.fw-stage {
  display: inline-flex;
  align-items: center;
  gap: 0.45rem;
  padding: 0.2rem 0.7rem;
  border-radius: 1rem;
  background: var(--fw-lang-soft);
  color: var(--fw-lang);
  font-size: 0.8rem;
  font-weight: 650;
  margin: 0 0 0.75rem;
}

.fw-api-hero h1 {
  margin: 0 0 0.65rem;
  font-size: clamp(1.85rem, 3.6vw, 2.6rem);
  letter-spacing: -0.025em;
  line-height: 1.15;
}

.fw-api-hero p {
  margin: 0;
  max-width: 52rem;
  color: var(--vp-c-text-2);
  font-size: 1rem;
}

.fw-layer {
  margin-bottom: 2.25rem;
}

.fw-layer-head {
  margin-bottom: 0.9rem;
}

.fw-layer-head h2 {
  margin: 0 0 0.25rem;
  font-size: 1.25rem;
  letter-spacing: -0.015em;
}

.fw-layer-head p {
  margin: 0;
  color: var(--vp-c-text-2);
  font-size: 0.92rem;
}

.fw-pkg-grid {
  display: grid;
  grid-template-columns: repeat(auto-fill, minmax(20rem, 1fr));
  gap: 1rem;
}

.fw-pkg-card {
  display: flex;
  flex-direction: column;
  gap: 0.55rem;
  padding: 1rem 1.1rem;
  border: 1px solid var(--vp-c-border);
  border-radius: 0.6rem;
  background: var(--vp-c-bg-elv);
}

.fw-pkg-head {
  display: flex;
  align-items: baseline;
  justify-content: space-between;
  gap: 0.5rem;
}

.fw-pkg-head a {
  font-family: var(--fw-mono);
  font-size: 0.96rem;
  font-weight: 700;
  color: var(--vp-c-brand-1);
  text-decoration: none;
}

.fw-pkg-head a:hover {
  text-decoration: underline;
  text-underline-offset: 0.2em;
}

.fw-pkg-ver {
  font-family: var(--fw-mono);
  font-size: 0.76rem;
  color: var(--vp-c-text-3);
}

.fw-pkg-desc {
  margin: 0;
  color: var(--vp-c-text-2);
  font-size: 0.875rem;
  line-height: 1.5;
}

.fw-mod-pills {
  display: flex;
  flex-wrap: wrap;
  gap: 0.35rem;
  margin-top: 0.25rem;
}

.fw-mod-pill {
  display: inline-block;
  padding: 0.12rem 0.5rem;
  border-radius: 0.3rem;
  border: 1px solid var(--fw-example-border);
  background: var(--fw-example-bg);
  color: var(--fw-lang);
  font-family: var(--fw-mono);
  font-size: 0.76rem;
  text-decoration: none;
}

.fw-mod-pill:hover {
  border-color: var(--fw-lang);
  background: var(--fw-lang-soft);
}

.fw-api-footer {
  margin-top: 3rem;
  padding: 1.25rem 1.5rem;
  border-top: 1px solid var(--vp-c-divider);
  background: var(--vp-c-bg-alt);
  color: var(--vp-c-text-2);
  font-size: 0.8125rem;
  line-height: 1.6;
  text-align: center;
}
`
}

function buildBrandHeadTags(base) {
  return [
    `<link rel="icon" href="${base}favicon.ico" sizes="48x48"/>`,
    `<link rel="icon" type="image/svg+xml" href="${base}favicon.svg"/>`,
    `<link rel="icon" type="image/png" sizes="32x32" href="${base}favicon-32x32.png"/>`,
    `<link rel="icon" type="image/png" sizes="16x16" href="${base}favicon-16x16.png"/>`,
    `<link rel="apple-touch-icon" sizes="180x180" href="${base}apple-touch-icon.png"/>`,
    `<link rel="manifest" href="${base}site.webmanifest"/>`,
    `<meta name="theme-color" media="(prefers-color-scheme: light)" content="#fffcfa"/>`,
    `<meta name="theme-color" media="(prefers-color-scheme: dark)" content="#1c181a"/>`,
    `<meta name="msapplication-TileColor" content="#1c181a"/>`,
    `<meta name="msapplication-config" content="${base}browserconfig.xml"/>`,
  ].join('')
}

function buildChromeHeader({ base, pins, isHome }) {
  const banner = `<aside class="fw-alpha-banner" role="note" aria-label="Public beta status"><div class="fw-alpha-banner-inner"><span class="fw-alpha-pill">Pre-1.0 Beta</span><span class="fw-alpha-copy">OCaml ${escapeHtml(pins.ocaml)} &#183; Dune ${escapeHtml(pins.dune)} &#183; Eio ${escapeHtml(pins.eio)} &#183; Melange ${escapeHtml(pins.melange)} &#183; MIT License &#183; An independent project inspired by Laravel.</span></div></aside>`
  const nav = `<header class="fw-api-topbar"><a class="fw-api-brand" href="${base}"><img class="fw-api-logo" src="${base}logo.svg" alt="" aria-hidden="true" width="23" height="26"/><span>Camavel API Reference</span></a><nav class="fw-api-nav" aria-label="Documentation links"><a href="${base}">Documentation Manual</a><a href="${base}api/index.html"${isHome ? ' class="is-current"' : ''}>API Directory</a><a href="${base}reference/packages.html">Package Map</a><a href="https://georgebuilds.github.io/haskavel/">Haskavel</a><a href="https://georgebuilds.github.io/">georgebuilds.github.io</a></nav></header>`
  return `${banner}\n${nav}`
}

function buildChromeFooter() {
  return `<footer class="fw-api-footer">${TRADEMARK_DISCLAIMER}</footer>`
}

function normalizeDashes(html) {
  return html
    .replaceAll('&mdash;', '&ndash;')
    .replaceAll('&#8212;', '&ndash;')
    .replaceAll('&#x2014;', '&ndash;')
    .replaceAll('\u2014', '\u2013')
    .replaceAll('\u2015', '\u2013')
}

function wrapOdocHtmlFile(filePath, outDir, opts, pins, passerbySnippet) {
  const relPath = relative(outDir, filePath).replace(/\\/g, '/')
  const depth = relPath.split('/').length - 1
  const relRoot = depth === 0 ? './' : '../'.repeat(depth)
  const canonicalHref = `${opts.origin}${opts.base}api/${relPath}`
  const headerHtml = buildChromeHeader({ base: opts.base, pins, isHome: false })
  const footerHtml = buildChromeFooter()
  const headInject = [
    buildBrandHeadTags(opts.base),
    `<link rel="stylesheet" href="${relRoot}api-theme.css"/>`,
    `<link rel="canonical" href="${escapeHtml(canonicalHref)}"/>`,
    passerbySnippet,
  ]
    .filter(Boolean)
    .join('')

  let html = readFileSync(filePath, 'utf8')
  // Strip any keywords meta tag if ever emitted.
  html = html.replace(/<meta\b[^>]*name=["']keywords["'][^>]*\/?>/gi, '')
  html = normalizeDashes(html)

  if (html.includes('</head>')) {
    html = html.replace('</head>', `${headInject}</head>`)
  }
  if (/<body\b[^>]*>/.test(html)) {
    html = html.replace(/<body\b[^>]*>/, (match) => `${match}\n${headerHtml}\n`)
  }
  if (html.includes('</body>')) {
    html = html.replace('</body>', `\n${footerHtml}\n</body>`)
  }
  writeFileSync(filePath, html, 'utf8')
}

function capitalize(name) {
  return name.charAt(0).toUpperCase() + name.slice(1)
}

function discoverPackageModules(outDir, pkgName, base) {
  const pkgDir = join(outDir, pkgName)
  const entryMod = capitalize(pkgName)
  const entryIndex = join(pkgDir, entryMod, 'index.html')
  const modules = []
  const moduleHrefs = {}

  if (existsSync(entryIndex)) {
    modules.push(entryMod)
    moduleHrefs[entryMod] = `${base}api/${pkgName}/${entryMod}/index.html`
    const subDir = join(pkgDir, entryMod)
    const entries = readdirSync(subDir, { withFileTypes: true }).sort((a, b) =>
      a.name.localeCompare(b.name),
    )
    for (const e of entries) {
      if (!e.isDirectory()) continue
      if (e.name.startsWith('module-type-')) continue
      const subIndex = join(subDir, e.name, 'index.html')
      if (existsSync(subIndex)) {
        modules.push(e.name)
        moduleHrefs[e.name] = `${base}api/${pkgName}/${entryMod}/${e.name}/index.html`
      }
    }
  }

  // Include secondary libraries inside the package (for example Camavel_argon2_preload,
  // Camavel_db_pg_bytecode_shim, Camavel_dot_shared) when present.
  const topEntries = readdirSync(pkgDir, { withFileTypes: true }).sort((a, b) =>
    a.name.localeCompare(b.name),
  )
  for (const e of topEntries) {
    if (!e.isDirectory() || e.name === entryMod) continue
    const idx = join(pkgDir, e.name, 'index.html')
    if (existsSync(idx)) {
      modules.push(e.name)
      moduleHrefs[e.name] = `${base}api/${pkgName}/${e.name}/index.html`
    }
  }

  return {
    entryMod,
    entryModuleHref: existsSync(entryIndex)
      ? `${base}api/${pkgName}/${entryMod}/index.html`
      : `${base}api/${pkgName}/index.html`,
    modules,
    moduleHrefs,
  }
}

function renderDirectoryHtml({ packagesByName, opts, pins, passerbySnippet, htmlFileCount }) {
  const canonicalHref = `${opts.origin}${opts.base}api/index.html`
  const headerHtml = buildChromeHeader({ base: opts.base, pins, isHome: true })
  const footerHtml = buildChromeFooter()

  const sectionHtml = LAYER_GROUPS.map((group) => {
    const cards = group.packages
      .filter((pkgName) => packagesByName.has(pkgName))
      .map((pkgName) => {
        const info = packagesByName.get(pkgName)
        const relPkgHref = `${pkgName}/index.html`
        const pills = info.modules
          .map((mod) => {
            const fullHref = info.moduleHrefs[mod]
            const relModHref = fullHref.startsWith(`${opts.base}api/`)
              ? fullHref.slice(`${opts.base}api/`.length)
              : fullHref
            return `<a class="fw-mod-pill" href="${escapeHtml(relModHref)}">${escapeHtml(mod)}</a>`
          })
          .join('')
        return `<article class="fw-pkg-card"><div class="fw-pkg-head"><a href="${escapeHtml(relPkgHref)}">${escapeHtml(pkgName)}</a><span class="fw-pkg-ver">v${escapeHtml(info.version)}</span></div><p class="fw-pkg-desc">${escapeHtml(info.synopsis)}</p><div class="fw-mod-pills">${pills}</div></article>`
      })
      .join('\n')
    if (!cards) return ''
    return `<section class="fw-layer" id="layer-${escapeHtml(group.id)}"><div class="fw-layer-head"><h2>${escapeHtml(group.title)}</h2><p>${escapeHtml(group.subtitle)}</p></div><div class="fw-pkg-grid">${cards}</div></section>`
  })
    .filter(Boolean)
    .join('\n')

  return `<!DOCTYPE html>
<html lang="en">
<head>
<meta charset="utf-8"/>
<meta name="viewport" content="width=device-width,initial-scale=1.0"/>
<title>Camavel API Reference (odoc)</title>
<meta name="description" content="Unified OCaml 5 and Melange odoc API reference across all Camavel core packages and isolated production drivers."/>
${buildBrandHeadTags(opts.base)}
<link rel="stylesheet" href="./odoc.support/odoc.css"/>
<link rel="stylesheet" href="./api-theme.css"/>
<link rel="canonical" href="${escapeHtml(canonicalHref)}"/>
${passerbySnippet}
</head>
<body class="fw-api-home">
${headerHtml}
<main class="fw-api-main">
  <section class="fw-api-hero">
    <p class="fw-stage">Unified odoc API Reference &#183; ${packagesByName.size} packages &#183; ${htmlFileCount} HTML pages</p>
    <h1>Camavel OCaml and Melange API Reference</h1>
    <p>Complete hyperlinked module signatures generated directly from public <code>.mli</code> interfaces and package <code>index.mld</code> pages across all core MIT packages and isolated S3, SMTP, Redis, OAuth, and TLS production drivers.</p>
  </section>
  ${sectionHtml}
</main>
${footerHtml}
</body>
</html>
`
}

function main() {
  const opts = parseArgs(process.argv.slice(2))
  const { coreRoot, driverRoots } = ensureOdocBuilt(opts)
  const duneMeta = parseDuneProjectMetadata()
  const pins = readBannerPins()
  const passerbySnippet = readPasserbySnippet()

  rmSync(opts.outDir, { recursive: true, force: true })
  mkdirSync(opts.outDir, { recursive: true })

  // 1. Copy shared odoc.support assets
  const supportSrc = join(coreRoot, 'odoc.support')
  if (!existsSync(supportSrc)) {
    throw new Error(`Missing odoc.support directory at ${supportSrc}`)
  }
  copyDirFiltered(supportSrc, join(opts.outDir, 'odoc.support'))

  // 2. Copy core camavel* packages + merge optional drivers
  const copiedPackages = new Set()
  const copyPackagesFrom = (rootDir) => {
    const entries = readdirSync(rootDir, { withFileTypes: true }).sort((a, b) =>
      a.name.localeCompare(b.name),
    )
    for (const entry of entries) {
      if (!entry.isDirectory()) continue
      if (!entry.name.startsWith('camavel')) continue
      if (copiedPackages.has(entry.name)) continue
      copyDirFiltered(join(rootDir, entry.name), join(opts.outDir, entry.name))
      copiedPackages.add(entry.name)
    }
  }
  copyPackagesFrom(coreRoot)
  for (const drvRoot of driverRoots) {
    copyPackagesFrom(drvRoot)
  }

  if (copiedPackages.size === 0) {
    throw new Error(`No camavel* odoc package directories found under ${coreRoot}`)
  }

  // 3. Write api-theme.css
  writeFileSync(join(opts.outDir, 'api-theme.css'), buildApiThemeCss(), 'utf8')

  // 4. Wrap every copied odoc HTML file deterministically
  const copiedHtmlFiles = walkFilesSorted(opts.outDir, (name) => name.endsWith('.html'))
  for (const htmlFile of copiedHtmlFiles) {
    wrapOdocHtmlFile(htmlFile, opts.outDir, opts, pins, passerbySnippet)
  }

  // 5. Build package metadata and manifest
  const orderedPkgNames = [
    ...LAYER_GROUPS.flatMap((g) => g.packages).filter((p) => copiedPackages.has(p)),
    ...[...copiedPackages].filter((p) => !LAYER_BY_PKG.has(p)).sort(),
  ]
  const packagesList = []
  const packagesByName = new Map()

  for (const pkgName of orderedPkgNames) {
    const meta = duneMeta.get(pkgName) ?? {
      name: pkgName,
      version: '0.1.0',
      synopsis: `Camavel package ${pkgName}`,
    }
    const mods = discoverPackageModules(opts.outDir, pkgName, opts.base)
    const entry = {
      name: pkgName,
      version: meta.version,
      layer: LAYER_BY_PKG.get(pkgName) ?? 'other',
      synopsis: meta.synopsis,
      indexHref: `${opts.base}api/${pkgName}/index.html`,
      entryModuleHref: mods.entryModuleHref,
      modules: mods.modules,
      moduleHrefs: mods.moduleHrefs,
    }
    packagesList.push(entry)
    packagesByName.set(pkgName, entry)
  }

  const totalHtmlCount = copiedHtmlFiles.length + 1
  const directoryHtml = renderDirectoryHtml({
    packagesByName,
    opts,
    pins,
    passerbySnippet,
    htmlFileCount: totalHtmlCount,
  })
  writeFileSync(join(opts.outDir, 'index.html'), directoryHtml, 'utf8')

  const envelope = {
    schemaVersion: 1,
    command: 'sync-odoc',
    ok: true,
    data: {
      baseUrl: `${opts.base}api/`,
      packageCount: packagesList.length,
      htmlFileCount: totalHtmlCount,
      packages: packagesList,
    },
  }
  writeFileSync(join(opts.outDir, 'manifest.json'), `${JSON.stringify(envelope, null, 2)}\n`, 'utf8')

  // Sanity check output size
  if (statSync(join(opts.outDir, 'index.html')).size === 0) {
    throw new Error('Generated docs/public/api/index.html is empty')
  }

  if (opts.json) {
    console.log(JSON.stringify(envelope, null, 2))
  } else {
    console.log(
      `sync-odoc: synced ${packagesList.length} packages (${totalHtmlCount} HTML files) into ${relative(REPO_ROOT, opts.outDir)}`,
    )
  }
}

main()
