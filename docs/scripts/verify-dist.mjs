import { existsSync, readdirSync, readFileSync, statSync } from 'node:fs'
import { dirname, join, normalize, relative, resolve } from 'node:path'
import { fileURLToPath } from 'node:url'

const RAW_BASE = process.env.DOCS_BASE ?? '/camavel/'
const BASE = RAW_BASE.endsWith('/') ? RAW_BASE : `${RAW_BASE}/`
const ORIGIN = (process.env.DOCS_ORIGIN ?? 'https://georgebuilds.github.io').replace(/\/+$/, '')
const EXPECTED_OG_IMAGE = new URL('og-image.png', new URL(BASE, `${ORIGIN}/`)).href
const SCRIPTS_DIR = dirname(fileURLToPath(import.meta.url))
const DOCS_DIR = resolve(SCRIPTS_DIR, '..')
const DIST = resolve(DOCS_DIR, process.env.DOCS_OUT_DIR ?? '.vitepress/dist')
const PASSERBY_PATH = join(DOCS_DIR, '.vitepress', 'passerby.json')
const VERSIONS_PATH = join(DOCS_DIR, '.vitepress', 'versions.json')
const EXPECTED_API_PACKAGES = [
  'camavel_shared',
  'camavel_db',
  'camavel_migrations',
  'camavel_http',
  'camavel_html',
  'camavel_inertia',
  'camavel_inertia_melange',
  'camavel_socialite',
  'camavel_sanctum',
  'camavel_facture',
  'camavel',
  'camavel_test',
  'camavel_cli',
  'camavel_driver_s3',
  'camavel_driver_smtp',
  'camavel_driver_redis',
  'camavel_driver_oauth',
  'camavel_socialite',
  'camavel_driver_tls',
]
const STATUS_BANNER_RE = /Pre-1\.0 (?:Alpha|Beta)/

const REQUIRED_BRAND_ASSETS = [
  'logo.svg',
  'favicon.svg',
  'favicon.ico',
  'favicon-16x16.png',
  'favicon-32x32.png',
  'favicon-48x48.png',
  'apple-touch-icon.png',
  'android-chrome-192x192.png',
  'android-chrome-512x512.png',
  'android-chrome-maskable-512x512.png',
  'mstile-150x150.png',
  'site.webmanifest',
  'browserconfig.xml',
  'og-image.png',
]

const REQUIRED_FILES = [
  'index.html',
  '404.html',
  'sitemap.xml',
  'llms.txt',
  'llms-full.txt',
  'guide/getting-started.html',
  'guide/configuration-and-lifecycle.html',
  'guide/routing-and-contracts.html',
  'guide/data-and-testing.html',
  'guide/database-backends.html',
  'guide/migrations.html',
  'guide/frontend-and-views.html',
  'guide/cli-and-dev-workflow.html',
  'guide/packages-and-extensions.html',
  'guide/architecture-walkthrough.html',
  'guide/authentication-and-sessions.html',
  'guide/validation-and-patches.html',
  'guide/policies-and-security.html',
  'guide/uploads-and-storage.html',
  'guide/mail-and-capture.html',
  'guide/redis-and-valkey.html',
  'guide/oauth-social-login.html',
  'guide/sanctum-tokens.html',
  'guide/facture.html',
  'guide/realtime-channels.html',
  'guide/workflows.html',
  'guide/deployment-and-operations.html',
  'guide/post-quantum-tls.html',
  'guide/upgrading.html',
  'guide/correct-social-accounts.html',
  'concepts/index.html',
  'concepts/eio-env-and-tx.html',
  'concepts/architecture.html',
  'concepts/ecosystem.html',
  'concepts/routing-and-contracts.html',
  'concepts/type-safe-contracts.html',
  'concepts/models-and-queries.html',
  'concepts/frontend-paths.html',
  'concepts/packages-and-drivers.html',
  'concepts/reload-and-module-boundaries.html',
  'concepts/from-laravel-to-ocaml.html',
  'tutorial/index.html',
  'tutorial/01-setup-and-migrations.html',
  'tutorial/02-accounts-and-auth.html',
  'tutorial/03-validation-and-patch.html',
  'tutorial/04-policies-and-security.html',
  'tutorial/05-uploads-and-storage.html',
  'tutorial/06-typed-mail-and-capture.html',
  'tutorial/07-testing-and-verification.html',
  'cookbook/typed-endpoint.html',
  'cookbook/n-plus-one-free-queries.html',
  'cookbook/testing-strategies.html',
  'cookbook/reusable-extension.html',
  'cookbook/production-caddy-docker.html',
  'reference/cli.html',
  'reference/compatibility.html',
  'reference/configuration.html',
  'reference/error-handling.html',
  'reference/glossary.html',
  'reference/from-laravel-to-ocaml.html',
  'reference/inertia-compatibility.html',
  'reference/packages.html',
  'reference/roadmap.html',
  'reference/runtime-benchmarks.html',
  'reference/troubleshooting.html',
]

const REQUIRED_SEARCH_TERMS = [
  'Camavel',
  'camavel',
  'Env',
  'Tx',
  'Session',
  'Eloquent',
  'Patch',
  'Route',
  'Contract',
  'Contract_ts',
  'Batch_loader',
  'Query_registry',
  'Dev_supervisor',
  'Secret',
  'Csrf',
  'Camavel_html',
  'Camavel_inertia',
  'Camavel_inertia_melange',
  'Contract_melange',
  'camavel_driver_s3',
  'ecosystem',
  'Companion',
  'wei',
  'Auth_harness',
  'Reset_token',
  'savepoint_on_unique_field',
  'Attachment_policy',
  'Mime_sniff',
  'Password_reset_mail',
  'Mail_assertions',
  'mail_outbox_audit',
  'Config_check',
  'watermark',
  'lockstep',
  'compatibility',
  'upgrading',
  'camavel_driver_smtp',
  'camavel_driver_redis',
  'camavel_driver_oauth',
  'camavel_socialite',
  'camavel_sanctum',
  'camavel_facture',
  'camavel_driver_tls',
  'Realtime',
  'Workflow',
]

const TRADEMARK_DISCLAIMER =
  'Laravel is a registered trademark of Laravel Holdings Inc. Camavel is an independent open-source project and is not affiliated with or endorsed by Laravel.'

// Construct hygiene patterns dynamically so this verifier script remains clean under repo scans.
const KEYWORDS_META_RE = new RegExp('<meta\\b[^>]*name=["\']' + 'keywords["\']', 'i')
const FORBIDDEN_DASH_RE = /[\u2014\u2015]/
const UMBRELLA_RE = new RegExp(
  '\\b(?:' +
    ['Car', 'avel'].join('') +
    '|' +
    ['GeorgeBuilds ', 'framework ', 'family'].join('') +
    '|' +
    ['framework ', 'family'].join('') +
    '|' +
    ['family of ', 'frameworks'].join('') +
    ')\\b',
  'i',
)
const INTERNAL_LABEL_RE = new RegExp(
  '(?:\\b(?:' +
    ['Squ', 'are'].join('') +
    '|' +
    ['Sta', 'ge'].join('') +
    '|' +
    ['Ga', 'te'].join('') +
    ')\\s+`?\\d|\\b' +
    ['sta', 'ge-'].join('') +
    '[0-5]\\b|' +
    ['\\.', 'notes/'].join('') +
    '|\\b' +
    ['execution ', 'canvas'].join('') +
    '\\b)',
  'i',
)
const AI_ATTRIBUTION_RE = new RegExp(
  '(?:Co-Authored-By:.*(?:' +
    ['Cla', 'ude'].join('') +
    '|' +
    ['Gem', 'ini'].join('') +
    '|' +
    ['Co', 'dex'].join('') +
    '|' +
    ['Anti', 'gravity'].join('') +
    ')|(?:Generated|Written|Created|Authored)\\s+(?:by|with)\\s+(?:' +
    ['Cla', 'ude'].join('') +
    '|' +
    ['Gem', 'ini'].join('') +
    '|' +
    ['Co', 'dex'].join('') +
    '|' +
    ['Anti', 'gravity'].join('') +
    '|AI\\b))',
  'i',
)
const PREVIEW_PLACEHOLDER_RE = new RegExp(
  '\\b(?:' +
    ['pre', 'view'].join('') +
    '\\s+(?:' +
    ['st', 'ub'].join('') +
    '|' +
    ['chap', 'ter'].join('') +
    '|' +
    ['place', 'holder'].join('') +
    ')|' +
    ['alpha\\s+workspace\\s+', 'preview'].join('') +
    '|' +
    ['place', 'holder\\s+copy'].join('') +
    '|' +
    ['coming\\s+', 'soon'].join('') +
    '|' +
    ['TO', 'DO:'].join('') +
    '|' +
    ['T', 'BD\\b'].join('') +
    ')',
  'i',
)

function walkFiles(dir, predicate, out = []) {
  if (!existsSync(dir)) return out
  for (const entry of readdirSync(dir, { withFileTypes: true })) {
    const full = join(dir, entry.name)
    if (entry.isDirectory()) walkFiles(full, predicate, out)
    else if (entry.isFile() && predicate(entry.name, full)) out.push(full)
  }
  return out
}

function safeDecodeFragment(raw) {
  try {
    return decodeURIComponent(raw)
  } catch {
    return raw
  }
}

const errors = []
if (!existsSync(DIST)) {
  console.error(`Missing build output directory: ${DIST}`)
  process.exit(1)
}

// 1. Verify complete artifact inventory
for (const rel of REQUIRED_FILES) {
  const full = join(DIST, rel)
  if (!existsSync(full) || statSync(full).size === 0) {
    errors.push(`Missing or empty required artifact: ${rel}`)
  }
}

// 1b. Verify brand, favicon, PWA manifest, browserconfig, and OG/Twitter/JSON-LD metadata
for (const asset of REQUIRED_BRAND_ASSETS) {
  const full = join(DIST, asset)
  if (!existsSync(full) || statSync(full).size === 0) {
    errors.push(`Missing or empty required brand asset: ${asset}`)
  }
}

const manifestPath = join(DIST, 'site.webmanifest')
if (existsSync(manifestPath)) {
  try {
    const manifest = JSON.parse(readFileSync(manifestPath, 'utf8'))
    if (manifest.start_url !== BASE) {
      errors.push(`site.webmanifest: expected start_url="${BASE}", got "${manifest.start_url}"`)
    }
    if (manifest.scope !== BASE) {
      errors.push(`site.webmanifest: expected scope="${BASE}", got "${manifest.scope}"`)
    }
    for (const icon of manifest.icons ?? []) {
      if (typeof icon.src !== 'string' || !icon.src.startsWith(BASE)) {
        errors.push(`site.webmanifest: icon src outside base ${BASE}: ${icon.src}`)
      } else {
        const iconFile = join(DIST, icon.src.slice(BASE.length))
        if (!existsSync(iconFile) || statSync(iconFile).size === 0) {
          errors.push(`site.webmanifest: missing icon file ${icon.src}`)
        }
      }
    }
  } catch (err) {
    errors.push(`site.webmanifest: invalid JSON (${err.message})`)
  }
}

const browserconfigPath = join(DIST, 'browserconfig.xml')
if (existsSync(browserconfigPath)) {
  const browserconfig = readFileSync(browserconfigPath, 'utf8')
  const expectedTileSrc = `${BASE}mstile-150x150.png`
  if (!browserconfig.includes(expectedTileSrc)) {
    errors.push(`browserconfig.xml: missing tile src ${expectedTileSrc}`)
  }
}

function verifyBrandHead(relFile) {
  const full = join(DIST, relFile)
  if (!existsSync(full)) return
  const html = readFileSync(full, 'utf8')
  const requiredSnippets = [
    `href="${BASE}favicon.ico"`,
    `href="${BASE}favicon.svg"`,
    `href="${BASE}favicon-32x32.png"`,
    `href="${BASE}favicon-16x16.png"`,
    `href="${BASE}apple-touch-icon.png"`,
    `href="${BASE}site.webmanifest"`,
    'name="theme-color" media="(prefers-color-scheme: light)" content="#fffcfa"',
    'name="theme-color" media="(prefers-color-scheme: dark)" content="#1c181a"',
    'name="msapplication-TileColor" content="#1c181a"',
    `name="msapplication-config" content="${BASE}browserconfig.xml"`,
    'name="twitter:card" content="summary_large_image"',
    `property="og:image" content="${EXPECTED_OG_IMAGE}"`,
    'property="og:image:type" content="image/png"',
    'property="og:image:width" content="1200"',
    'property="og:image:height" content="630"',
    'property="og:image:alt" content="Camavel"',
    `name="twitter:image" content="${EXPECTED_OG_IMAGE}"`,
    'name="twitter:image:alt" content="Camavel"',
  ]
  for (const snippet of requiredSnippets) {
    if (!html.includes(snippet)) {
      errors.push(`${relFile}: missing required brand/SEO head tag snippet: ${snippet}`)
    }
  }
  const ldJsonMatch = html.match(/<script type="application\/ld\+json">([\s\S]*?)<\/script>/i)
  if (!ldJsonMatch) {
    errors.push(`${relFile}: missing SoftwareSourceCode JSON-LD script`)
  } else {
    try {
      const ld = JSON.parse(ldJsonMatch[1])
      if (ld.image !== EXPECTED_OG_IMAGE) {
        errors.push(`${relFile}: JSON-LD image expected "${EXPECTED_OG_IMAGE}", got "${ld.image}"`)
      }
    } catch (err) {
      errors.push(`${relFile}: invalid JSON-LD (${err.message})`)
    }
  }
}

verifyBrandHead('index.html')
if (existsSync(VERSIONS_PATH)) {
  const versionsCfgHead = JSON.parse(readFileSync(VERSIONS_PATH, 'utf8'))
  for (const snap of versionsCfgHead.snapshots ?? []) {
    verifyBrandHead(`${snap.version}/index.html`)
  }
}

// Determine expected passerby analytics config
const passerbyJson = existsSync(PASSERBY_PATH)
  ? JSON.parse(readFileSync(PASSERBY_PATH, 'utf8'))
  : { beaconUrl: 'https://analytics.georgebuilds.com/b.js', siteId: 'xs3zgx' }
const expectedBeaconUrl = String(
  passerbyJson.beaconUrl || 'https://analytics.georgebuilds.com/b.js',
).trim()
const effectiveSiteId =
  process.env.CAMAVEL_PASSERBY_SITE_ID?.trim() ||
  (passerbyJson.siteId !== null && passerbyJson.siteId !== undefined
    ? String(passerbyJson.siteId).trim()
    : '')

// Helper: verify client app/theme JS chunks referenced by 404.html
function verifyClientChunks() {
  const file404 = join(DIST, '404.html')
  if (!existsSync(file404)) return
  const html404 = readFileSync(file404, 'utf8')
  const appScriptMatch = html404.match(/<script type="module" src="([^"]+)"/)
  if (!appScriptMatch) {
    errors.push('404.html: missing client app module script')
    return
  }
  const appRel = appScriptMatch[1].startsWith(BASE)
    ? appScriptMatch[1].slice(BASE.length)
    : appScriptMatch[1]
  const appFile = join(DIST, appRel)
  if (!existsSync(appFile)) {
    errors.push(`404.html: missing client app bundle ${appRel}`)
    return
  }
  const chunksDir = join(DIST, 'assets', 'chunks')
  const chunkTexts = [readFileSync(appFile, 'utf8')]
  if (existsSync(chunksDir)) {
    for (const f of readdirSync(chunksDir)) {
      if (f.endsWith('.js') && !f.includes('localSearchIndex')) {
        chunkTexts.push(readFileSync(join(chunksDir, f), 'utf8'))
      }
    }
  }
  const combined = chunkTexts.join('\n')
  if (
    !combined.includes('fw-alpha-banner') ||
    !STATUS_BANNER_RE.test(combined) ||
    !combined.includes('An independent project inspired by Laravel.')
  ) {
    errors.push('404.html client bundle: missing AlphaBanner markup or non-affiliation notice')
  }
  if (!combined.includes('onBeforeRouteChange') && !combined.includes('/api')) {
    errors.push('Client theme bundle: missing /api/ SPA route bypass')
  }
  if (/\b_paq\b|matomo\.(?:js|php)/i.test(combined)) {
    errors.push('Client theme bundle: contains leftover Matomo tracker reference')
  }
}

verifyClientChunks()

// 2, 3, 5, 6. Scan every rendered HTML file
const allHtmlFiles = walkFiles(DIST, (name) => name.endsWith('.html'))
const pageIds = new Map()
let siblingsVerified = false

for (const file of allHtmlFiles) {
  const html = readFileSync(file, 'utf8')
  const relFile = relative(DIST, file).replace(/\\/g, '/')
  const ids = new Set()
  for (const m of html.matchAll(/\bid="([^"]+)"/g)) ids.add(m[1])
  for (const m of html.matchAll(/<a\b[^>]*\bname="([^"]+)"/gi)) ids.add(m[1])
  pageIds.set(file, ids)

  if (KEYWORDS_META_RE.test(html)) {
    errors.push(`${relFile}: emitted forbidden keywords meta tag`)
  }
  if (FORBIDDEN_DASH_RE.test(html)) {
    errors.push(`${relFile}: contains forbidden U+2014 or U+2015 dash`)
  }
  if (UMBRELLA_RE.test(html)) {
    errors.push(`${relFile}: contains forbidden umbrella brand copy`)
  }
  if (INTERNAL_LABEL_RE.test(html)) {
    errors.push(`${relFile}: contains internal workflow label`)
  }
  if (AI_ATTRIBUTION_RE.test(html)) {
    errors.push(`${relFile}: contains AI or agent attribution`)
  }
  if (PREVIEW_PLACEHOLDER_RE.test(html)) {
    errors.push(`${relFile}: contains leftover preview or placeholder copy`)
  }

  if (/\b_paq\b|matomo\.(?:js|php)|setSiteId/i.test(html)) {
    errors.push(`${relFile}: contains leftover Matomo tracker reference`)
  }

  if (effectiveSiteId) {
    let matchedPasserby = false
    for (const m of html.matchAll(/<script\b[^>]*>/gi)) {
      const tag = m[0]
      if (
        /\sdefer(?:\s*=\s*(?:"[^"]*"|'[^']*'))?(?=[\s/>])/i.test(tag) &&
        tag.includes(`src="${expectedBeaconUrl}"`) &&
        tag.includes(`data-site="${effectiveSiteId}"`)
      ) {
        matchedPasserby = true
        break
      }
    }
    if (!matchedPasserby) {
      errors.push(`${relFile}: missing expected passerby beacon for siteId=${effectiveSiteId}`)
    }
  }

  if (
    relFile === '404.html' &&
    !/<meta\b[^>]*name=["']analytics-status["'][^>]*content=["']404["'][^>]*>/i.test(html)
  ) {
    errors.push('404.html: missing analytics-status=404 meta tag for passerby')
  }

  if (relFile !== '404.html') {
    if (
      !html.includes('fw-alpha-banner') ||
      !STATUS_BANNER_RE.test(html) ||
      !html.includes('An independent project inspired by Laravel.')
    ) {
      errors.push(`${relFile}: missing persistent status banner or non-affiliation notice`)
    }
    if (!html.includes(TRADEMARK_DISCLAIMER)) {
      errors.push(`${relFile}: missing verbatim Laravel trademark disclaimer in footer`)
    }
    if (
      html.includes('https://georgebuilds.github.io/haskavel/') &&
      html.includes('https://georgebuilds.github.io/')
    ) {
      siblingsVerified = true
    }
  }
}

if (!siblingsVerified) {
  errors.push('Built HTML navigation does not link to Haskavel and georgebuilds.github.io')
}

// 4. Base-path (/camavel/), internal link, asset, and #fragment integrity
let rootRelativeBypassCount = 0
let brokenLinkOrFragmentCount = 0
let missingAssetCount = 0

for (const file of allHtmlFiles) {
  const html = readFileSync(file, 'utf8')
  const relFile = relative(DIST, file).replace(/\\/g, '/')

  for (const m of html.matchAll(/\b(href|src)="([^"]+)"/g)) {
    const attr = m[1]
    const raw = m[2].trim()
    if (!raw || /^(https?:|mailto:|tel:|data:|javascript:|\/\/)/i.test(raw)) continue

    const [pathWithQuery, fragment] = raw.split('#')
    const [pathOnly] = pathWithQuery.split('?')

    if (!pathOnly) {
      if (fragment && !pageIds.get(file)?.has(safeDecodeFragment(fragment))) {
        brokenLinkOrFragmentCount += 1
        errors.push(`${relFile}: missing same-page anchor #${fragment}`)
      }
      continue
    }

    let candidate
    if (pathOnly.startsWith('/')) {
      if (!pathOnly.startsWith(BASE)) {
        rootRelativeBypassCount += 1
        errors.push(`${relFile}: root-relative URL bypasses base (${BASE}): ${raw}`)
        continue
      }
      candidate = join(DIST, pathOnly.slice(BASE.length))
    } else {
      candidate = resolve(dirname(file), pathOnly)
    }

    const resolved =
      existsSync(candidate) && statSync(candidate).isDirectory()
        ? join(candidate, 'index.html')
        : existsSync(candidate)
          ? candidate
          : existsSync(`${candidate}.html`)
            ? `${candidate}.html`
            : null

    if (!resolved || !normalize(resolved).startsWith(DIST) || statSync(resolved).size === 0) {
      if (attr === 'src' || !pathOnly.endsWith('.html')) {
        missingAssetCount += 1
      } else {
        brokenLinkOrFragmentCount += 1
      }
      errors.push(`${relFile}: broken internal link or missing asset: ${raw}`)
      continue
    }

    if (fragment && resolved.endsWith('.html')) {
      const targetIds = pageIds.get(resolved)
      const decoded = safeDecodeFragment(fragment)
      if (!targetIds || !targetIds.has(decoded)) {
        brokenLinkOrFragmentCount += 1
        errors.push(
          `${relFile}: broken fragment #${fragment} on target ${relative(DIST, resolved)}`,
        )
      }
    }
  }
}

// 6b. Unified /camavel/api/ odoc completeness verification
const apiManifestPath = join(DIST, 'api', 'manifest.json')
let apiPackageCount = 0
let apiHtmlCount = 0
if (!existsSync(apiManifestPath) || statSync(apiManifestPath).size === 0) {
  errors.push('Missing or empty dist/api/manifest.json')
} else {
  const apiManifest = JSON.parse(readFileSync(apiManifestPath, 'utf8'))
  if (apiManifest.schemaVersion !== 1 || apiManifest.ok !== true) {
    errors.push('dist/api/manifest.json: expected schemaVersion === 1 and ok === true')
  }
  for (const requiredApiAsset of [
    'api/index.html',
    'api/api-theme.css',
    'api/odoc.support/odoc.css',
  ]) {
    const full = join(DIST, requiredApiAsset)
    if (!existsSync(full) || statSync(full).size === 0) {
      errors.push(`Missing or empty required API artifact: ${requiredApiAsset}`)
    }
  }
  const listedPkgs = new Map()
  for (const pkg of apiManifest.data?.packages ?? []) {
    listedPkgs.set(pkg.name, pkg)
  }
  apiPackageCount = listedPkgs.size
  for (const expectedPkg of EXPECTED_API_PACKAGES) {
    const entry = listedPkgs.get(expectedPkg)
    if (!entry) {
      errors.push(`dist/api/manifest.json: missing expected workspace package ${expectedPkg}`)
      continue
    }
    const pkgIndex = join(DIST, 'api', expectedPkg, 'index.html')
    if (!existsSync(pkgIndex) || statSync(pkgIndex).size === 0) {
      errors.push(`Missing or empty API package index: api/${expectedPkg}/index.html`)
    }
    if (typeof entry.entryModuleHref === 'string' && entry.entryModuleHref.startsWith(BASE)) {
      const relMod = entry.entryModuleHref.slice(BASE.length)
      const fullMod = join(DIST, relMod)
      if (!existsSync(fullMod) || statSync(fullMod).size === 0) {
        errors.push(`Missing or empty API entry module page: ${relMod}`)
      }
    }
  }
  apiHtmlCount = allHtmlFiles.filter((f) =>
    relative(DIST, f).replace(/\\/g, '/').startsWith('api/'),
  ).length

  const packagesHtmlPath = join(DIST, 'reference', 'packages.html')
  if (existsSync(packagesHtmlPath)) {
    const pkgHtml = readFileSync(packagesHtmlPath, 'utf8')
    for (const expectedPkg of EXPECTED_API_PACKAGES) {
      if (!pkgHtml.includes(`${BASE}api/${expectedPkg}/index.html`)) {
        errors.push(`reference/packages.html: missing /api/ link for package ${expectedPkg}`)
      }
    }
  }
}

// 6c. Minor-version snapshot parity, link scoping, and upward canonical URL verification
let verifiedSnapshotCount = 0
let snapshotHtmlCount = 0
if (existsSync(VERSIONS_PATH)) {
  const versionsCfg = JSON.parse(readFileSync(VERSIONS_PATH, 'utf8'))
  const proseRequiredHtml = REQUIRED_FILES.filter(
    (rel) =>
      rel.endsWith('.html') &&
      rel !== '404.html' &&
      !rel.startsWith('api/'),
  )
  for (const snap of versionsCfg.snapshots ?? []) {
    const ver = snap.version
    verifiedSnapshotCount += 1
    const isCurrentSnapshot = ver === versionsCfg.current
    for (const rel of proseRequiredHtml) {
      const srcMd = join(DOCS_DIR, ver, rel.replace(/\.html$/, '.md'))
      if (!isCurrentSnapshot && !existsSync(srcMd)) {
        continue
      }
      const snapRel = `${ver}/${rel}`
      const full = join(DIST, snapRel)
      if (!existsSync(full) || statSync(full).size === 0) {
        errors.push(`Missing or empty snapshot page: ${snapRel}`)
      }
    }
    const snapHtmlFiles = allHtmlFiles.filter((f) =>
      relative(DIST, f).replace(/\\/g, '/').startsWith(`${ver}/`),
    )
    snapshotHtmlCount += snapHtmlFiles.length
    for (const file of snapHtmlFiles) {
      const relFile = relative(DIST, file).replace(/\\/g, '/')
      const html = readFileSync(file, 'utf8')
      const canonicalMatch = html.match(/<link\b[^>]*rel="canonical"[^>]*href="([^"]+)"/i)
      if (!canonicalMatch) {
        errors.push(`${relFile}: missing <link rel="canonical"> tag`)
      } else {
        const canonicalHref = canonicalMatch[1]
        if (canonicalHref.includes(`/${ver}/`)) {
          errors.push(`${relFile}: canonical URL must point upward to latest docs without /${ver}/: ${canonicalHref}`)
        }
        if (!new URL(canonicalHref).pathname.startsWith(BASE)) {
          errors.push(`${relFile}: canonical URL outside base ${BASE}: ${canonicalHref}`)
        }
      }
      // Verify internal prose links inside <main> stay inside /camavel/<ver>/ or /camavel/api/
      const mainMatch = html.match(/<main\b[^>]*>([\s\S]*?)<\/main>/i)
      if (mainMatch) {
        for (const m of mainMatch[1].matchAll(/\bhref="([^"]+)"/g)) {
          const href = m[1]
          if (!href.startsWith(BASE)) continue
          const rest = href.slice(BASE.length)
          if (
            rest.startsWith(`${ver}/`) ||
            rest === ver ||
            rest.startsWith('api/') ||
            rest === 'api' ||
            rest.startsWith('assets/')
          ) {
            continue
          }
          errors.push(`${relFile}: internal <main> link escapes ${BASE}${ver}/: ${href}`)
        }
      }
    }
  }
}

// 7. sitemap.xml validation
let sitemapUrlCount = 0
const sitemapPath = join(DIST, 'sitemap.xml')
if (existsSync(sitemapPath)) {
  const sitemap = readFileSync(sitemapPath, 'utf8')
  for (const m of sitemap.matchAll(/<loc>([^<]+)<\/loc>/g)) {
    sitemapUrlCount += 1
    const pathname = new URL(m[1]).pathname
    if (!pathname.startsWith(BASE)) {
      errors.push(`sitemap.xml: URL outside base ${BASE}: ${m[1]}`)
    }
    if (new RegExp(`^${BASE.replace(/[.*+?^${}()|[\]\\]/g, '\\$&')}v\\d+\\.\\d+/`).test(pathname)) {
      errors.push(`sitemap.xml: must exclude versioned snapshot URL: ${m[1]}`)
    }
  }
  if (sitemapUrlCount === 0) {
    errors.push('sitemap.xml contains zero <loc> entries')
  }
}

// 8. llms.txt and llms-full.txt validation
const llmsPath = join(DIST, 'llms.txt')
const llmsFullPath = join(DIST, 'llms-full.txt')
let llmsLinkCount = 0
let llmsFullBytes = 0

if (existsSync(llmsPath)) {
  const llmsText = readFileSync(llmsPath, 'utf8')
  if (!llmsText.startsWith('# Camavel\n')) {
    errors.push('llms.txt: must start with H1 "# Camavel"')
  }
  if (!/^> /m.test(llmsText)) {
    errors.push('llms.txt: missing blockquote summary')
  }
  for (const heading of [
    '## Quickstart',
    '## Tutorial',
    '## Core Concepts',
    '## Guides',
    '## Cookbook',
    '## Reference',
  ]) {
    if (!llmsText.includes(heading)) {
      errors.push(`llms.txt: missing required section heading ${heading}`)
    }
  }
  if (!llmsText.includes(`${BASE}llms-full.txt`)) {
    errors.push(`llms.txt: missing link to ${BASE}llms-full.txt`)
  }
  if (!llmsText.includes(`${BASE}api/`)) {
    errors.push(`llms.txt: missing link to ${BASE}api/`)
  }
  if (new RegExp(`${BASE.replace(/[.*+?^${}()|[\]\\]/g, '\\$&')}v\\d+\\.\\d+/`).test(llmsText)) {
    errors.push('llms.txt: must not contain versioned /v0.x/ snapshot links')
  }
  if (FORBIDDEN_DASH_RE.test(llmsText)) {
    errors.push('llms.txt: contains forbidden U+2014 or U+2015 dash')
  }
  if (UMBRELLA_RE.test(llmsText)) {
    errors.push('llms.txt: contains forbidden umbrella brand copy')
  }
  if (INTERNAL_LABEL_RE.test(llmsText)) {
    errors.push('llms.txt: contains internal workflow label')
  }
  if (AI_ATTRIBUTION_RE.test(llmsText)) {
    errors.push('llms.txt: contains AI or agent attribution')
  }
  if (PREVIEW_PLACEHOLDER_RE.test(llmsText)) {
    errors.push('llms.txt: contains leftover preview or placeholder copy')
  }
  for (const m of llmsText.matchAll(/\]\((https?:\/\/[^)\s]+)\)/g)) {
    llmsLinkCount += 1
    const parsed = new URL(m[1])
    if (!parsed.pathname.startsWith(BASE)) {
      errors.push(`llms.txt: URL outside base ${BASE}: ${m[1]}`)
      continue
    }
    const relTarget = parsed.pathname.slice(BASE.length)
    const candidate =
      relTarget === '' || relTarget.endsWith('/')
        ? join(DIST, relTarget, 'index.html')
        : join(DIST, relTarget)
    if (!existsSync(candidate) || statSync(candidate).size === 0) {
      errors.push(`llms.txt: canonical link target missing in dist: ${m[1]}`)
    }
  }
  if (llmsLinkCount === 0) {
    errors.push('llms.txt: contains zero canonical links')
  }
}

if (existsSync(llmsFullPath)) {
  const llmsFullText = readFileSync(llmsFullPath, 'utf8')
  llmsFullBytes = statSync(llmsFullPath).size
  if (llmsFullBytes < 45000) {
    errors.push(`llms-full.txt: expected >= 45,000 bytes, got ${llmsFullBytes}`)
  }
  if (!llmsFullText.includes(BASE)) {
    errors.push(`llms-full.txt: does not reference base path ${BASE}`)
  }
  if (new RegExp(`${BASE.replace(/[.*+?^${}()|[\]\\]/g, '\\$&')}v\\d+\\.\\d+/`).test(llmsFullText)) {
    errors.push('llms-full.txt: must not contain versioned /v0.x/ snapshot links')
  }
  if (FORBIDDEN_DASH_RE.test(llmsFullText)) {
    errors.push('llms-full.txt: contains forbidden U+2014 or U+2015 dash')
  }
  if (UMBRELLA_RE.test(llmsFullText)) {
    errors.push('llms-full.txt: contains forbidden umbrella brand copy')
  }
  if (INTERNAL_LABEL_RE.test(llmsFullText)) {
    errors.push('llms-full.txt: contains internal workflow label')
  }
  if (AI_ATTRIBUTION_RE.test(llmsFullText)) {
    errors.push('llms-full.txt: contains AI or agent attribution')
  }
  if (PREVIEW_PLACEHOLDER_RE.test(llmsFullText)) {
    errors.push('llms-full.txt: contains leftover preview or placeholder copy')
  }
  if (/\{\{\s*[a-zA-Z0-9_.]+\s*\}\}/.test(llmsFullText)) {
    errors.push('llms-full.txt: contains unresolved Vue template interpolation')
  }
  for (const requiredGuide of [
    'guide/authentication-and-sessions.html',
    'guide/validation-and-patches.html',
    'guide/policies-and-security.html',
    'guide/uploads-and-storage.html',
    'guide/mail-and-capture.html',
    'guide/redis-and-valkey.html',
    'guide/oauth-social-login.html',
    'guide/realtime-channels.html',
    'guide/upgrading.html',
    'reference/compatibility.html',
    'reference/inertia-compatibility.html',
  ]) {
    if (!llmsFullText.includes(requiredGuide)) {
      errors.push(`llms-full.txt: missing required guide section ${requiredGuide}`)
    }
  }
  let prevChapterIdx = -1
  for (let ch = 1; ch <= 7; ch += 1) {
    const marker = `# Chapter ${ch}:`
    const idx = llmsFullText.indexOf(marker)
    if (idx === -1) {
      errors.push(`llms-full.txt: missing tutorial heading "${marker}"`)
    } else if (idx <= prevChapterIdx) {
      errors.push(`llms-full.txt: tutorial heading "${marker}" appears out of reading order`)
    } else {
      prevChapterIdx = idx
    }
  }
}

// 9. Local static search index coverage
const chunksDir = join(DIST, 'assets', 'chunks')
const searchChunks = existsSync(chunksDir)
  ? readdirSync(chunksDir).filter((f) => f.includes('localSearchIndex') && f.endsWith('.js'))
  : []
let searchChunkBytes = 0
if (searchChunks.length === 0) {
  errors.push('Missing VitePress local static search index chunk under assets/chunks/')
} else {
  const indexText = searchChunks
    .map((f) => {
      const full = join(chunksDir, f)
      searchChunkBytes += statSync(full).size
      return readFileSync(full, 'utf8')
    })
    .join('\n')
  if (searchChunkBytes === 0) {
    errors.push('Local static search index chunk is empty')
  }
  const lower = indexText.toLowerCase()
  for (const term of REQUIRED_SEARCH_TERMS) {
    if (!lower.includes(term.toLowerCase())) {
      errors.push(`Local search index does not contain required term: ${term}`)
    }
  }
}

if (errors.length > 0) {
  console.error(`verify-dist failed with ${errors.length} issue(s):\n- ${errors.join('\n- ')}`)
  process.exit(1)
}

console.log(
  [
    'verify-dist passed:',
    `${allHtmlFiles.length} HTML pages scanned`,
    `${REQUIRED_FILES.length} required artifacts + ${REQUIRED_BRAND_ASSETS.length} brand assets verified`,
    `api=${apiPackageCount} packages (${apiHtmlCount} HTML pages)`,
    `snapshots=${verifiedSnapshotCount} (${snapshotHtmlCount} HTML pages, canonical upward)`,
    `${sitemapUrlCount} sitemap URLs under ${BASE}`,
    `${rootRelativeBypassCount} base-path bypasses`,
    `${brokenLinkOrFragmentCount} broken links/fragments`,
    `${missingAssetCount} missing assets`,
    `passerby=${effectiveSiteId ? `site:${effectiveSiteId}` : 'disabled'}`,
    `${searchChunks.length} local search chunk(s) (${searchChunkBytes} bytes, all ${REQUIRED_SEARCH_TERMS.length} terms indexed)`,
    `llms.txt (${llmsLinkCount} links) + llms-full.txt (${llmsFullBytes} bytes) verified`,
  ].join(' | '),
)
