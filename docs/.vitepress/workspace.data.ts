import { existsSync, readdirSync, readFileSync } from 'node:fs'
import { join } from 'node:path'
import { fileURLToPath } from 'node:url'

const root = fileURLToPath(new URL('../../', import.meta.url))
const rootDuneProject = join(root, 'dune-project')
const s3DuneProject = join(root, 'drivers/s3/dune-project')
const smtpDuneProject = join(root, 'drivers/smtp/dune-project')
const redisDuneProject = join(root, 'drivers/redis/dune-project')
const oauthDuneProject = join(root, 'drivers/oauth/dune-project')
const tlsDuneProject = join(root, 'drivers/tls/dune-project')
const opamLocked = join(root, 'camavel.opam.locked')

export type WorkspaceKind =
  | 'default'
  | 's3-overlay'
  | 'drivers-overlay'
  | 'redis-overlay'
  | 'oauth-overlay'
  | 'tls-overlay'

export interface WorkspaceModuleLink {
  name: string
  apiHref: string
}

export interface WorkspacePackage {
  name: string
  path: string
  version: string
  license: string
  synopsis: string
  defaultPlan: boolean
  workspaceKind: WorkspaceKind
  workspaceLabel: string
  apiHref: string
  modules: string[]
  moduleLinks: WorkspaceModuleLink[]
  executables: string[]
}

export interface WorkspaceData {
  version: string
  license: string
  duneLang: string
  lockedPackageCount: number
  packages: WorkspacePackage[]
}

declare const data: WorkspaceData
export { data }

function read(file: string): string {
  return readFileSync(file, 'utf8').replace(/\r\n/g, '\n')
}

function toModuleName(filename: string): string {
  const base = filename.replace(/\.mli$/, '')
  return base.charAt(0).toUpperCase() + base.slice(1)
}

const MODULE_API_OVERRIDES: Record<string, Record<string, string>> = {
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

export function resolveModuleApiHref(pkgName: string, modName: string): string {
  const override = MODULE_API_OVERRIDES[pkgName]?.[modName]
  if (override) return override
  const entry = toModuleName(pkgName)
  if (modName === entry) {
    return `/api/${pkgName}/${entry}/index.html`
  }
  return `/api/${pkgName}/${entry}/${modName}/index.html`
}

function discoverMliModules(dir: string): string[] {
  const full = join(root, dir)
  if (!existsSync(full)) return []
  const out: string[] = []

  const scan = (current: string, prefix: string) => {
    for (const entry of readdirSync(current, { withFileTypes: true })) {
      if (entry.name === 'test' || entry.name === 'testing' || entry.name === 'bin' || entry.name === 'gen' || entry.name === '_build') {
        continue
      }
      const next = join(current, entry.name)
      if (entry.isDirectory()) {
        const subPrefix = entry.name === 'lib' ? prefix : prefix ? `${prefix}.${toModuleName(entry.name)}` : toModuleName(entry.name)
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

function parseDuneProjectPackages(
  projectText: string,
  defaultPlan: boolean,
  workspaceKind: WorkspaceKind,
  workspaceLabel: string,
  pathForPkg: (name: string) => string,
): { version: string; license: string; duneLang: string; packages: WorkspacePackage[] } {
  const duneLang = projectText.match(/\(lang\s+dune\s+([0-9.]+)\)/)?.[1]
  const version = projectText.match(/\(version\s+([^\s)]+)\)/)?.[1]
  const license = projectText.match(/\(license\s+([^\s)]+)\)/)?.[1]
  if (!duneLang || !version || !license) {
    throw new Error('Expected lang, version, and license stanzas in dune-project')
  }

  const packages: WorkspacePackage[] = []
  const pkgRe = /\(package\s+\(name\s+([a-z0-9_]+)\)\s+\(synopsis\s+"([^"]+)"\)/g
  for (const match of projectText.matchAll(pkgRe)) {
    const name = match[1]
    const synopsis = match[2]
    const pkgPath = pathForPkg(name)
    const executables = name === 'camavel_cli' ? ['camavel'] : []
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
      executables,
    })
  }
  return { version, license, duneLang, packages }
}

export function loadWorkspaceData(): WorkspaceData {
  const rootText = read(rootDuneProject)
  const lockedText = read(opamLocked)
  const lockedPackageCount = (lockedText.match(/^\s*"[^"]+"\s*\{=/gm) ?? []).length
  if (lockedPackageCount === 0) {
    throw new Error('Expected locked package entries in camavel.opam.locked')
  }

  const rootParsed = parseDuneProjectPackages(
    rootText,
    true,
    'default',
    'Default MIT',
    (name) => `packages/${name}`,
  )
  const packages = [...rootParsed.packages]

  if (existsSync(s3DuneProject)) {
    const s3Parsed = parseDuneProjectPackages(
      read(s3DuneProject),
      false,
      's3-overlay',
      'S3 overlay (dune-workspace.s3 / dune-workspace.drivers)',
      () => 'drivers/s3',
    )
    packages.push(...s3Parsed.packages)
  }

  if (existsSync(smtpDuneProject)) {
    const smtpParsed = parseDuneProjectPackages(
      read(smtpDuneProject),
      false,
      'drivers-overlay',
      'SMTP/HTTP mail overlay (dune-workspace.drivers)',
      () => 'drivers/smtp',
    )
    packages.push(...smtpParsed.packages)
  }

  if (existsSync(redisDuneProject)) {
    const redisParsed = parseDuneProjectPackages(
      read(redisDuneProject),
      false,
      'redis-overlay',
      'Redis/Valkey overlay (dune-workspace.drivers)',
      () => 'drivers/redis',
    )
    packages.push(...redisParsed.packages)
  }

  if (existsSync(oauthDuneProject)) {
    const oauthParsed = parseDuneProjectPackages(
      read(oauthDuneProject),
      false,
      'oauth-overlay',
      'OAuth/OIDC overlay (dune-workspace.drivers)',
      () => 'drivers/oauth',
    )
    packages.push(...oauthParsed.packages)
  }

  if (existsSync(tlsDuneProject)) {
    const tlsParsed = parseDuneProjectPackages(
      read(tlsDuneProject),
      false,
      'tls-overlay',
      'Pure-OCaml TLS overlay (dune-workspace.tls / dune-workspace.drivers)',
      () => 'drivers/tls',
    )
    packages.push(...tlsParsed.packages)
  }

  if (packages.length < 17) {
    throw new Error(
      `Expected 12 official packages + 5 production driver overlay packages, found ${packages.length}`,
    )
  }

  return {
    version: rootParsed.version,
    license: rootParsed.license,
    duneLang: rootParsed.duneLang,
    lockedPackageCount,
    packages,
  }
}

export default {
  watch: [
    rootDuneProject,
    s3DuneProject,
    smtpDuneProject,
    redisDuneProject,
    oauthDuneProject,
    tlsDuneProject,
    opamLocked,
  ],
  load(): WorkspaceData {
    return loadWorkspaceData()
  },
}
