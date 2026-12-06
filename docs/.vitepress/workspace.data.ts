import { existsSync, readdirSync, readFileSync } from 'node:fs'
import { join } from 'node:path'
import { fileURLToPath } from 'node:url'

const root = fileURLToPath(new URL('../../', import.meta.url))
const rootDuneProject = join(root, 'dune-project')
const s3DuneProject = join(root, 'drivers/s3/dune-project')
const smtpDuneProject = join(root, 'drivers/smtp/dune-project')
const opamLocked = join(root, 'camavel.opam.locked')

export type WorkspaceKind = 'default' | 's3-overlay' | 'drivers-overlay'

export interface WorkspacePackage {
  name: string
  path: string
  version: string
  license: string
  synopsis: string
  defaultPlan: boolean
  workspaceKind: WorkspaceKind
  workspaceLabel: string
  modules: string[]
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

function discoverMliModules(dir: string): string[] {
  const full = join(root, dir)
  if (!existsSync(full)) return []
  const out: string[] = []

  const scan = (current: string, prefix: string) => {
    for (const entry of readdirSync(current, { withFileTypes: true })) {
      if (entry.name === 'test' || entry.name === 'bin' || entry.name === 'gen' || entry.name === '_build') {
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
    packages.push({
      name,
      path: pkgPath,
      version,
      license,
      synopsis,
      defaultPlan,
      workspaceKind,
      workspaceLabel,
      modules: discoverMliModules(pkgPath),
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

  if (packages.length < 12) {
    throw new Error(
      `Expected 10 default packages + 2 optional driver overlay packages, found ${packages.length}`,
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
  watch: [rootDuneProject, s3DuneProject, smtpDuneProject, opamLocked],
  load(): WorkspaceData {
    return loadWorkspaceData()
  },
}
