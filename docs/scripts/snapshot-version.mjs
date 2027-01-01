import { createHash } from 'node:crypto'
import {
  existsSync,
  mkdirSync,
  readdirSync,
  readFileSync,
  rmSync,
  writeFileSync,
} from 'node:fs'
import { dirname, join, relative, resolve } from 'node:path'
import { fileURLToPath } from 'node:url'

const SCRIPTS_DIR = dirname(fileURLToPath(import.meta.url))
const DOCS_DIR = resolve(SCRIPTS_DIR, '..')
const REPO_ROOT = resolve(DOCS_DIR, '..')
const VERSIONS_PATH = join(DOCS_DIR, '.vitepress', 'versions.json')

const PROSE_DIRS = ['guide', 'tutorial', 'concepts', 'cookbook', 'reference']
const VERSION_RE = /^v\d+\.\d+$/

const MODULE_API_OVERRIDES = {
  camavel_db: {
    'Shim.Pg_bytecode_shim': '/api/camavel_db/Camavel_db_pg_bytecode_shim/Pg_bytecode_shim/index.html',
  },
  camavel_http: {
    Realtime_broker: '/api/camavel_http/Camavel_http/Realtime/Broker/index.html',
    Realtime_channel: '/api/camavel_http/Camavel_http/Realtime/Channel/index.html',
    Realtime_hub: '/api/camavel_http/Camavel_http/Realtime/Hub/index.html',
    Realtime_sse: '/api/camavel_http/Camavel_http/Realtime/Sse/index.html',
    Realtime_ws: '/api/camavel_http/Camavel_http/Realtime/Ws/index.html',
    Rng_init: '/api/camavel_http/Camavel_http/index.html',
    Signed_url: '/api/camavel_http/Camavel_http/index.html',
  },
  camavel_html: {
    Html: '/api/camavel_html/Camavel_html/index.html',
  },
  camavel_inertia_melange: {
    Inertia_app: '/api/camavel_inertia_melange/Camavel_inertia_melange/App/index.html',
    Inertia_components: '/api/camavel_inertia_melange/Camavel_inertia_melange/Link/index.html',
    Inertia_form: '/api/camavel_inertia_melange/Camavel_inertia_melange/Form/index.html',
    Inertia_page: '/api/camavel_inertia_melange/Camavel_inertia_melange/Page/index.html',
    Inertia_router: '/api/camavel_inertia_melange/Camavel_inertia_melange/Router/index.html',
  },
  camavel: {
    'Argon2_preload.Argon2_preload': '/api/camavel/Camavel_argon2_preload/Argon2_preload/index.html',
    'Argon2_preload.Gen_argon2_flags': '/api/camavel/Camavel_argon2_preload/index.html',
    Auth_email_verification: '/api/camavel/Camavel/Auth/index.html',
    Auth_password: '/api/camavel/Camavel/Auth/Password/index.html',
    Auth_reset_token: '/api/camavel/Camavel/Auth/Reset_token/index.html',
    Auth_throttle: '/api/camavel/Camavel/Auth/Throttle/index.html',
    Auth_totp: '/api/camavel/Camavel/Auth/Totp/index.html',
    Crypto_field_aead: '/api/camavel/Camavel/Crypto/Field_aead/index.html',
    Mail_address: '/api/camavel/Camavel/Mail/Address/index.html',
    Mail_capture: '/api/camavel/Camavel/Mail/Capture_driver/index.html',
    Mail_dev_inspector: '/api/camavel/Camavel/Mail/Dev_inspector/index.html',
    Mail_header: '/api/camavel/Camavel/Mail/Header/index.html',
    Mail_mailable: '/api/camavel/Camavel/Mail/Mailable/index.html',
    Mail_outbox: '/api/camavel/Camavel/Mail/index.html',
    Rng_init: '/api/camavel/Camavel/index.html',
  },
  camavel_cli: {
    Cmd_config_check: '/api/camavel_cli/Camavel_cli/index.html',
    Cmd_healthcheck: '/api/camavel_cli/Camavel_cli/index.html',
    Starter_melange_bundle: '/api/camavel_cli/Camavel_cli/index.html',
    Starter_minimal_bundle: '/api/camavel_cli/Camavel_cli/index.html',
    Starter_react_bundle: '/api/camavel_cli/Camavel_cli/index.html',
  },
  camavel_driver_oauth: {
    Provider_names: '/api/camavel_driver_oauth/Camavel_driver_oauth/index.html',
    Trusted_audiences: '/api/camavel_driver_oauth/Camavel_driver_oauth/index.html',
  },
  camavel_socialite: {
    Provider_names: '/api/camavel_socialite/Camavel_socialite/index.html',
    User_id: '/api/camavel_socialite/Camavel_socialite/index.html',
  },
}

function parseArgs(argv) {
  let version = ''
  let check = false
  let json = false
  let docsDir = DOCS_DIR
  for (let i = 0; i < argv.length; i += 1) {
    const arg = argv[i]
    if (arg === '--version' && argv[i + 1]) {
      version = argv[i + 1].trim()
      i += 1
    } else if (arg === '--check') {
      check = true
    } else if (arg === '--json') {
      json = true
    } else if (arg === '--docs-dir' && argv[i + 1]) {
      docsDir = resolve(argv[i + 1])
      i += 1
    }
  }
  return { version, check, json, docsDir }
}

function sha256(text) {
  return createHash('sha256').update(text, 'utf8').digest('hex')
}

function readText(file) {
  return readFileSync(file, 'utf8').replace(/\r\n/g, '\n')
}

function extractOrThrow(content, pattern, label) {
  const match = content.match(pattern)?.[1]
  if (!match) {
    throw new Error(`snapshot-version: expected ${label} in repository files`)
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

function resolveModuleApiHref(pkgName, modName) {
  const override = MODULE_API_OVERRIDES[pkgName]?.[modName]
  if (override) return override
  const entry = toModuleName(pkgName)
  if (modName === entry) return `/api/${pkgName}/${entry}/index.html`
  return `/api/${pkgName}/${entry}/${modName}/index.html`
}

function discoverMliModules(dir) {
  const full = join(REPO_ROOT, dir)
  if (!existsSync(full)) return []
  const out = []

  const scan = (current, prefix) => {
    const entries = readdirSync(current, { withFileTypes: true }).sort((a, b) =>
      a.name.localeCompare(b.name),
    )
    for (const entry of entries) {
      if (
        entry.name === 'test' ||
        entry.name === 'testing' ||
        entry.name === 'bin' ||
        entry.name === 'gen' ||
        entry.name === '_build'
      ) {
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

function parseDuneProjectPackages(projectText, defaultPlan, workspaceKind, workspaceLabel, pathForPkg) {
  const duneLang = extractOrThrow(projectText, /\(lang\s+dune\s+([0-9.]+)\)/, 'lang dune')
  const version = extractOrThrow(projectText, /\(version\s+([^\s)]+)\)/, 'version')
  const license = extractOrThrow(projectText, /\(license\s+([^\s)]+)\)/, 'license')
  const packages = []
  const pkgRe = /\(package\s+\(name\s+([a-z0-9_]+)\)\s+\(synopsis\s+"([^"]+)"\)/g
  for (const match of projectText.matchAll(pkgRe)) {
    const name = match[1]
    const synopsis = match[2]
    const pkgPath = pathForPkg(name)
    const modules = discoverMliModules(pkgPath)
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
      workspaceKind,
      workspaceLabel: isOfficialAddon
        ? 'Official add-on (root workspace)'
        : defaultPlan
          ? 'Core (default workspace)'
          : workspaceLabel,
      apiHref: `/api/${name}/index.html`,
      modules,
      moduleLinks: modules.map((mod) => ({
        name: mod,
        apiHref: resolveModuleApiHref(name, mod),
      })),
      executables: name === 'camavel_cli' ? ['camavel'] : [],
    })
  }
  return { duneLang, version, license, packages }
}

function buildSnapshotData(version) {
  const lockedText = readText(join(REPO_ROOT, 'camavel.opam.locked'))
  const s3LockedText = readText(join(REPO_ROOT, 'drivers/s3/camavel_driver_s3.opam.locked'))
  const smtpLockedText = readText(join(REPO_ROOT, 'drivers/smtp/camavel_driver_smtp.opam.locked'))
  const redisLockedText = readText(join(REPO_ROOT, 'drivers/redis/camavel_driver_redis.opam.locked'))
  const oauthLockedText = readText(join(REPO_ROOT, 'drivers/oauth/camavel_driver_oauth.opam.locked'))
  const tlsLockedText = readText(join(REPO_ROOT, 'drivers/tls/camavel_driver_tls.opam.locked'))
  const rootDuneText = readText(join(REPO_ROOT, 'dune-project'))
  const s3DunePath = join(REPO_ROOT, 'drivers/s3/dune-project')
  const smtpDunePath = join(REPO_ROOT, 'drivers/smtp/dune-project')
  const redisDunePath = join(REPO_ROOT, 'drivers/redis/dune-project')
  const oauthDunePath = join(REPO_ROOT, 'drivers/oauth/dune-project')
  const tlsDunePath = join(REPO_ROOT, 'drivers/tls/dune-project')
  const fmtText = readText(join(REPO_ROOT, '.ocamlformat'))
  const starterPkg = JSON.parse(readFileSync(join(REPO_ROOT, 'starter/package.json'), 'utf8'))
  const ciText = readText(join(REPO_ROOT, '.github/workflows/ci.yml'))
  const composeText = readText(join(REPO_ROOT, 'compose.prod.yaml'))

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

  const defaultLockedCount = (lockedText.match(/^\s*"[^"]+"\s*\{\s*=\s*"/gm) ?? []).length
  const s3LockedCount = (s3LockedText.match(/^\s*"[^"]+"\s*\{\s*=\s*"/gm) ?? []).length
  const smtpLockedCount = (smtpLockedText.match(/^\s*"[^"]+"\s*\{\s*=\s*"/gm) ?? []).length
  const redisLockedCount = (redisLockedText.match(/^\s*"[^"]+"\s*\{\s*=\s*"/gm) ?? []).length
  const oauthLockedCount = (oauthLockedText.match(/^\s*"[^"]+"\s*\{\s*=\s*"/gm) ?? []).length
  const tlsLockedCount = (tlsLockedText.match(/^\s*"[^"]+"\s*\{\s*=\s*"/gm) ?? []).length

  const rootParsed = parseDuneProjectPackages(
    rootDuneText,
    true,
    'default',
    'Default MIT',
    (name) => `packages/${name}`,
  )
  const packages = [...rootParsed.packages]
  if (existsSync(s3DunePath)) {
    packages.push(
      ...parseDuneProjectPackages(
        readText(s3DunePath),
        false,
        's3-overlay',
        'S3 overlay (dune-workspace.s3 / dune-workspace.drivers)',
        () => 'drivers/s3',
      ).packages,
    )
  }
  if (existsSync(smtpDunePath)) {
    packages.push(
      ...parseDuneProjectPackages(
        readText(smtpDunePath),
        false,
        'drivers-overlay',
        'SMTP/HTTP mail overlay (dune-workspace.drivers)',
        () => 'drivers/smtp',
      ).packages,
    )
  }
  if (existsSync(redisDunePath)) {
    packages.push(
      ...parseDuneProjectPackages(
        readText(redisDunePath),
        false,
        'redis-overlay',
        'Redis/Valkey overlay (dune-workspace.drivers)',
        () => 'drivers/redis',
      ).packages,
    )
  }
  if (existsSync(oauthDunePath)) {
    packages.push(
      ...parseDuneProjectPackages(
        readText(oauthDunePath),
        false,
        'oauth-overlay',
        'OAuth/OIDC overlay (dune-workspace.drivers)',
        () => 'drivers/oauth',
      ).packages,
    )
  }
  if (existsSync(tlsDunePath)) {
    packages.push(
      ...parseDuneProjectPackages(
        readText(tlsDunePath),
        false,
        'tls-overlay',
        'Pure-OCaml TLS overlay (dune-workspace.tls / dune-workspace.drivers)',
        () => 'drivers/tls',
      ).packages,
    )
  }

  return {
    schemaVersion: 1,
    version,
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
      defaultLockedCount,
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
      lockedPackageCount: defaultLockedCount,
      packages,
    },
  }
}

function collectProseSources(docsDir) {
  const relFiles = []
  if (existsSync(join(docsDir, 'index.md'))) {
    relFiles.push('index.md')
  }
  const walk = (dir) => {
    if (!existsSync(dir)) return
    const entries = readdirSync(dir, { withFileTypes: true }).sort((a, b) =>
      a.name.localeCompare(b.name),
    )
    for (const entry of entries) {
      const full = join(dir, entry.name)
      if (entry.isDirectory()) walk(full)
      else if (entry.isFile() && entry.name.endsWith('.md')) {
        relFiles.push(relative(docsDir, full).replace(/\\/g, '/'))
      }
    }
  }
  for (const sub of PROSE_DIRS) {
    walk(join(docsDir, sub))
  }
  return relFiles.sort()
}

function rewriteProsePath(pathPart, version) {
  const prefix = `/${version}`
  if (pathPart === '/') return `${prefix}/`
  if (pathPart.startsWith('/api/') || pathPart === '/api') return pathPart
  if (pathPart.startsWith(`${prefix}/`) || pathPart === prefix) return pathPart
  for (const section of PROSE_DIRS) {
    if (pathPart === `/${section}` || pathPart.startsWith(`/${section}/`)) {
      return `${prefix}${pathPart}`
    }
  }
  return pathPart
}

function rewriteLineLinks(line, version) {
  // Rewrite Markdown link destinations: ](...)
  let out = line.replace(
    /\]\((\/[^)\s]*)\)/g,
    (_m, target) => `](${rewriteProsePath(target, version)})`,
  )
  // Rewrite Vue link('/...') and withBase('/...') calls
  out = out.replace(
    /\b(link|withBase)\((['"])(\/[^'"]*)\2\)/g,
    (_m, fn, quote, target) => `${fn}(${quote}${rewriteProsePath(target, version)}${quote})`,
  )
  return out
}

function transformSnapshotMarkdown(relPath, rawText, version) {
  const depth = relPath.split('/').length - 1
  const dataImportPath = depth === 0 ? './snapshot-data.json' : `${'../'.repeat(depth)}snapshot-data.json`

  let text = rawText.replace(/\r\n/g, '\n')

  // Rewrite toolchain.data / workspace.data imports to frozen snapshot-data.json
  const toolchainRe = /^import\s*\{\s*data\s+as\s+(\w+)\s*\}\s*from\s*['"][^'"]*\.vitepress\/toolchain\.data['"]\s*$/gm
  const workspaceRe = /^import\s*\{\s*data\s+as\s+(\w+)\s*\}\s*from\s*['"][^'"]*\.vitepress\/workspace\.data['"]\s*$/gm
  const hasToolchain = toolchainRe.test(text)
  const hasWorkspace = workspaceRe.test(text)
  toolchainRe.lastIndex = 0
  workspaceRe.lastIndex = 0

  if (hasToolchain || hasWorkspace) {
    let importedOnce = false
    const makeReplacement = (prop) => (_m, alias) => {
      if (!importedOnce) {
        importedOnce = true
        return `import snapshotData from '${dataImportPath}'\nconst ${alias} = snapshotData.${prop}`
      }
      return `const ${alias} = snapshotData.${prop}`
    }
    text = text.replace(toolchainRe, makeReplacement('pins'))
    text = text.replace(workspaceRe, makeReplacement('workspace'))
  }

  // Rewrite internal prose links outside fenced code blocks
  const lines = text.split('\n')
  let inFence = false
  const rewrittenLines = lines.map((line) => {
    const trimmed = line.trim()
    if (trimmed.startsWith('```')) {
      inFence = !inFence
      return line
    }
    if (inFence) return line
    return rewriteLineLinks(line, version)
  })

  return rewrittenLines.join('\n')
}

function buildVersionsRegistry(docsDir, version, pins) {
  const versionsFile = join(docsDir, '.vitepress', 'versions.json')
  let existing = null
  if (existsSync(versionsFile)) {
    try {
      existing = JSON.parse(readFileSync(versionsFile, 'utf8'))
    } catch {
      existing = null
    }
  }
  const snapshots = Array.isArray(existing?.snapshots) ? [...existing.snapshots] : []
  const newEntry = {
    version,
    label: version,
    pathPrefix: `/${version}/`,
    status: 'beta',
    ocaml: pins.ocaml,
    dune: pins.dune,
    melange: pins.melange,
  }
  const idx = snapshots.findIndex((s) => s.version === version)
  if (idx >= 0) snapshots[idx] = newEntry
  else snapshots.push(newEntry)

  snapshots.sort((a, b) => a.version.localeCompare(b.version))
  const current = existing?.current ?? version

  return {
    schemaVersion: 1,
    current,
    latestLabel: `${current} (latest)`,
    snapshots,
  }
}

function walkExistingFiles(dir, baseDir, out = []) {
  if (!existsSync(dir)) return out
  const entries = readdirSync(dir, { withFileTypes: true }).sort((a, b) =>
    a.name.localeCompare(b.name),
  )
  for (const entry of entries) {
    const full = join(dir, entry.name)
    if (entry.isDirectory()) walkExistingFiles(full, baseDir, out)
    else if (entry.isFile()) out.push(relative(baseDir, full).replace(/\\/g, '/'))
  }
  return out
}

function main() {
  const opts = parseArgs(process.argv.slice(2))
  if (!opts.version || !VERSION_RE.test(opts.version)) {
    const errMsg = `Invalid or missing --version "${opts.version}". Expected minor version matching /^v\\d+\\.\\d+$/ (for example v0.1).`
    if (opts.json) {
      console.log(
        JSON.stringify(
          {
            schemaVersion: 1,
            command: 'snapshot-version',
            ok: false,
            error: errMsg,
          },
          null,
          2,
        ),
      )
    } else {
      console.error(errMsg)
    }
    process.exit(2)
  }

  const snapshotDir = join(opts.docsDir, opts.version)
  const versionsPath = join(opts.docsDir, '.vitepress', 'versions.json')
  const snapshotData = buildSnapshotData(opts.version)
  const proseFiles = collectProseSources(opts.docsDir)
  const versionsRegistry = buildVersionsRegistry(opts.docsDir, opts.version, snapshotData.pins)

  // Build expected file map (relative to opts.docsDir)
  const expected = new Map()
  expected.set(
    `${opts.version}/snapshot-data.json`,
    `${JSON.stringify(snapshotData, null, 2)}\n`,
  )
  for (const rel of proseFiles) {
    const raw = readText(join(opts.docsDir, rel))
    const transformed = transformSnapshotMarkdown(rel, raw, opts.version)
    expected.set(`${opts.version}/${rel}`, transformed)
  }
  const versionsContent = `${JSON.stringify(versionsRegistry, null, 2)}\n`

  if (opts.check) {
    const drifted = []
    const expectedSnapshotKeys = new Set(expected.keys())

    for (const [relKey, content] of expected.entries()) {
      const fullPath = join(opts.docsDir, relKey)
      if (!existsSync(fullPath)) {
        drifted.push({ path: relKey, reason: 'missing' })
        continue
      }
      const actual = readFileSync(fullPath, 'utf8').replace(/\r\n/g, '\n')
      if (sha256(actual) !== sha256(content)) {
        drifted.push({ path: relKey, reason: 'modified' })
      }
    }

    if (existsSync(snapshotDir)) {
      const actualFiles = walkExistingFiles(snapshotDir, opts.docsDir)
      for (const relKey of actualFiles) {
        if (!expectedSnapshotKeys.has(relKey)) {
          drifted.push({ path: relKey, reason: 'unexpected_extra_file' })
        }
      }
    }

    if (!existsSync(versionsPath)) {
      drifted.push({ path: '.vitepress/versions.json', reason: 'missing' })
    } else {
      const actualVersions = readFileSync(versionsPath, 'utf8').replace(/\r\n/g, '\n')
      if (sha256(actualVersions) !== sha256(versionsContent)) {
        drifted.push({ path: '.vitepress/versions.json', reason: 'modified' })
      }
    }

    const ok = drifted.length === 0
    const envelope = {
      schemaVersion: 1,
      command: 'snapshot-version',
      ok,
      data: {
        mode: 'check',
        version: opts.version,
        fileCount: expected.size,
        driftedCount: drifted.length,
        driftedFiles: drifted,
      },
    }
    if (opts.json) {
      console.log(JSON.stringify(envelope, null, 2))
    } else if (ok) {
      console.log(
        `snapshot-version --check passed: ${opts.version} (${expected.size} files match deterministically)`,
      )
    } else {
      console.error(`snapshot-version --check failed for ${opts.version}:`)
      for (const item of drifted) {
        console.error(`- ${item.path} (${item.reason})`)
      }
    }
    process.exit(ok ? 0 : 1)
  }

  // Write mode: cleanly recreate snapshotDir and update versions.json
  rmSync(snapshotDir, { recursive: true, force: true })
  for (const [relKey, content] of expected.entries()) {
    const fullPath = join(opts.docsDir, relKey)
    mkdirSync(dirname(fullPath), { recursive: true })
    writeFileSync(fullPath, content, 'utf8')
  }
  mkdirSync(dirname(versionsPath), { recursive: true })
  writeFileSync(versionsPath, versionsContent, 'utf8')

  const envelope = {
    schemaVersion: 1,
    command: 'snapshot-version',
    ok: true,
    data: {
      mode: 'write',
      version: opts.version,
      snapshotDir: relative(REPO_ROOT, snapshotDir).replace(/\\/g, '/'),
      fileCount: expected.size,
      versionsRegistry: relative(REPO_ROOT, versionsPath).replace(/\\/g, '/'),
    },
  }
  if (opts.json) {
    console.log(JSON.stringify(envelope, null, 2))
  } else {
    console.log(
      `snapshot-version: wrote ${expected.size} files to ${envelope.data.snapshotDir} and updated ${envelope.data.versionsRegistry}`,
    )
  }
}

main()
