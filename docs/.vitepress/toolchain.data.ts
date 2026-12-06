import { readFileSync } from 'node:fs'
import { fileURLToPath } from 'node:url'

const opamLocked = fileURLToPath(new URL('../../camavel.opam.locked', import.meta.url))
const duneProject = fileURLToPath(new URL('../../dune-project', import.meta.url))
const ocamlformatFile = fileURLToPath(new URL('../../.ocamlformat', import.meta.url))
const starterPkgJson = fileURLToPath(new URL('../../starter/package.json', import.meta.url))
const ciWorkflow = fileURLToPath(new URL('../../.github/workflows/ci.yml', import.meta.url))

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
}

export interface ToolchainSources {
  opamLockedPath?: string
  duneProjectPath?: string
  ocamlformatPath?: string
  starterPkgJsonPath?: string
  ciWorkflowPath?: string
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

export function loadToolchainPins(sources: ToolchainSources = {}): ToolchainPins {
  const lockedText = readFileSync(sources.opamLockedPath ?? opamLocked, 'utf8').replace(/\r\n/g, '\n')
  const duneText = readFileSync(sources.duneProjectPath ?? duneProject, 'utf8').replace(/\r\n/g, '\n')
  const fmtText = readFileSync(sources.ocamlformatPath ?? ocamlformatFile, 'utf8').replace(/\r\n/g, '\n')
  const starterPkg = JSON.parse(readFileSync(sources.starterPkgJsonPath ?? starterPkgJson, 'utf8'))
  const ciText = readFileSync(sources.ciWorkflowPath ?? ciWorkflow, 'utf8').replace(/\r\n/g, '\n')

  const ocaml = extractOpamPin(lockedText, 'ocaml-base-compiler')
  const dune = extractOpamPin(lockedText, 'dune')
  const duneLang = extractOrThrow(duneText, /\(lang\s+dune\s+([0-9.]+)\)/, 'lang dune')
  const eioFull = extractOpamPin(lockedText, 'eio')
  const eioParts = eioFull.split('.')
  const eio = eioParts.length >= 2 ? `${eioParts[0]}.${eioParts[1]}` : eioFull
  const caqti = extractOpamPin(lockedText, 'caqti')
  const cohttpEio = extractOpamPin(lockedText, 'cohttp-eio')
  const melange = extractOpamPin(lockedText, 'melange')
  const ocamlformat = extractOrThrow(fmtText, /^version\s*=\s*([^\s]+)/m, 'ocamlformat version')
  const postgres = extractOrThrow(ciText, /image:[ \t]*postgres:([^\s]+)/m, 'postgres image')
  const node = extractOrThrow(ciText, /node-version:[ \t]*["']?([^"'\s]+)["']?/m, 'node-version')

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
  }
}

export default {
  watch: [opamLocked, duneProject, ocamlformatFile, starterPkgJson, ciWorkflow],
  load(): ToolchainPins {
    return loadToolchainPins()
  },
}
