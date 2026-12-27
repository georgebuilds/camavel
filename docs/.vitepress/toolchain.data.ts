import { readFileSync } from 'node:fs'
import { fileURLToPath } from 'node:url'

const opamLocked = fileURLToPath(new URL('../../camavel.opam.locked', import.meta.url))
const s3OpamLocked = fileURLToPath(
  new URL('../../drivers/s3/camavel_driver_s3.opam.locked', import.meta.url),
)
const smtpOpamLocked = fileURLToPath(
  new URL('../../drivers/smtp/camavel_driver_smtp.opam.locked', import.meta.url),
)
const redisOpamLocked = fileURLToPath(
  new URL('../../drivers/redis/camavel_driver_redis.opam.locked', import.meta.url),
)
const oauthOpamLocked = fileURLToPath(
  new URL('../../drivers/oauth/camavel_driver_oauth.opam.locked', import.meta.url),
)
const tlsOpamLocked = fileURLToPath(
  new URL('../../drivers/tls/camavel_driver_tls.opam.locked', import.meta.url),
)
const duneProject = fileURLToPath(new URL('../../dune-project', import.meta.url))
const ocamlformatFile = fileURLToPath(new URL('../../.ocamlformat', import.meta.url))
const starterPkgJson = fileURLToPath(new URL('../../starter/package.json', import.meta.url))
const ciWorkflow = fileURLToPath(new URL('../../.github/workflows/ci.yml', import.meta.url))
const productionCompose = fileURLToPath(new URL('../../compose.prod.yaml', import.meta.url))

export interface ToolchainPins {
  ocaml: string
  dune: string
  duneLang: string
  eio: string
  caqti: string
  cohttpEio: string
  ocamlformat: string
  melange: string
  postgres: string
  node: string
  inertia: string
  inertiaVue: string
  releaseVersion: string
  releaseTag: string
  sqliteLocked: string
  sqliteEngineMin: string
  reasonReact: string
  ocamlLsp: string
  utop: string
  defaultLockedCount: number
  s3LockedCount: number
  smtpLockedCount: number
  redisLockedCount: number
  oauthLockedCount: number
  tlsLockedCount: number
}

export interface ToolchainSources {
  opamLockedPath?: string
  s3OpamLockedPath?: string
  smtpOpamLockedPath?: string
  redisOpamLockedPath?: string
  oauthOpamLockedPath?: string
  tlsOpamLockedPath?: string
  duneProjectPath?: string
  ocamlformatPath?: string
  starterPkgJsonPath?: string
  ciWorkflowPath?: string
  productionComposePath?: string
}

declare const data: ToolchainPins
export { data }

function extractOrThrow(content: string, pattern: RegExp, label: string): string {
  const match = content.match(pattern)?.[1]
  if (!match) {
    throw new Error(`Expected ${label} pin in repository toolchain files`)
  }
  return match
}

function extractOpamPin(lockedText: string, pkg: string): string {
  const escaped = pkg.replace(/[.*+?^${}()|[\]\\]/g, '\\$&')
  return extractOrThrow(
    lockedText,
    new RegExp(`"${escaped}"\\s*\\{\\s*=\\s*"([^"]+)"`),
    `opam package ${pkg}`,
  )
}

function countLockedPackages(lockedText: string): number {
  const count = (lockedText.match(/^\s*"[^"]+"\s*\{\s*=\s*"/gm) ?? []).length
  if (count === 0) {
    throw new Error('Expected locked package entries in .opam.locked')
  }
  return count
}

export function loadToolchainPins(sources: ToolchainSources = {}): ToolchainPins {
  const lockedText = readFileSync(sources.opamLockedPath ?? opamLocked, 'utf8').replace(/\r\n/g, '\n')
  const s3LockedText = readFileSync(sources.s3OpamLockedPath ?? s3OpamLocked, 'utf8').replace(
    /\r\n/g,
    '\n',
  )
  const smtpLockedText = readFileSync(sources.smtpOpamLockedPath ?? smtpOpamLocked, 'utf8').replace(
    /\r\n/g,
    '\n',
  )
  const redisLockedText = readFileSync(sources.redisOpamLockedPath ?? redisOpamLocked, 'utf8').replace(
    /\r\n/g,
    '\n',
  )
  const oauthLockedText = readFileSync(sources.oauthOpamLockedPath ?? oauthOpamLocked, 'utf8').replace(
    /\r\n/g,
    '\n',
  )
  const tlsLockedText = readFileSync(sources.tlsOpamLockedPath ?? tlsOpamLocked, 'utf8').replace(
    /\r\n/g,
    '\n',
  )
  const duneText = readFileSync(sources.duneProjectPath ?? duneProject, 'utf8').replace(/\r\n/g, '\n')
  const fmtText = readFileSync(sources.ocamlformatPath ?? ocamlformatFile, 'utf8').replace(/\r\n/g, '\n')
  const starterPkg = JSON.parse(readFileSync(sources.starterPkgJsonPath ?? starterPkgJson, 'utf8'))
  const ciText = readFileSync(sources.ciWorkflowPath ?? ciWorkflow, 'utf8').replace(/\r\n/g, '\n')
  const composeText = readFileSync(sources.productionComposePath ?? productionCompose, 'utf8')

  const ocaml = extractOpamPin(lockedText, 'ocaml-base-compiler')
  const dune = extractOpamPin(lockedText, 'dune')
  const duneLang = extractOrThrow(duneText, /\(lang\s+dune\s+([0-9.]+)\)/, 'lang dune')
  const releaseVersion = extractOrThrow(duneText, /\(version\s+([^\s)]+)\)/, 'release version')
  const releaseTag = `v${releaseVersion}`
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

  const defaultLockedCount = countLockedPackages(lockedText)
  const s3LockedCount = countLockedPackages(s3LockedText)
  const smtpLockedCount = countLockedPackages(smtpLockedText)
  const redisLockedCount = countLockedPackages(redisLockedText)
  const oauthLockedCount = countLockedPackages(oauthLockedText)
  const tlsLockedCount = countLockedPackages(tlsLockedText)

  const inertiaRaw: unknown = starterPkg?.dependencies?.['@inertiajs/vue3']
  if (typeof inertiaRaw !== 'string' || !inertiaRaw.trim()) {
    throw new Error('Expected @inertiajs/vue3 dependency in starter/package.json')
  }
  const inertiaVue = inertiaRaw.replace(/^[\^~]/, '').trim()
  const majorMatch = inertiaVue.match(/^(\d+)\./)
  if (!majorMatch) {
    throw new Error(`Expected semver for @inertiajs/vue3 in starter/package.json, got ${inertiaVue}`)
  }
  const inertia = `v${majorMatch[1]}`

  return {
    ocaml,
    dune,
    duneLang,
    eio,
    caqti,
    cohttpEio,
    ocamlformat,
    melange,
    postgres,
    node,
    inertia,
    inertiaVue,
    releaseVersion,
    releaseTag,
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
  }
}

export default {
  watch: [
    opamLocked,
    s3OpamLocked,
    smtpOpamLocked,
    redisOpamLocked,
    oauthOpamLocked,
    tlsOpamLocked,
    duneProject,
    ocamlformatFile,
    starterPkgJson,
    ciWorkflow,
    productionCompose,
  ],
  load(): ToolchainPins {
    return loadToolchainPins()
  },
}
