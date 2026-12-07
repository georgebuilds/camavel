import { spawnSync } from 'node:child_process'
import {
  existsSync,
  mkdirSync,
  readdirSync,
  readFileSync,
  rmSync,
  symlinkSync,
  writeFileSync,
} from 'node:fs'
import { tmpdir } from 'node:os'
import { dirname, join, relative, resolve } from 'node:path'
import { fileURLToPath } from 'node:url'

const SCRIPTS_DIR = dirname(fileURLToPath(import.meta.url))
const DOCS_DIR = resolve(SCRIPTS_DIR, '..')
const REPO_ROOT = resolve(DOCS_DIR, '..')
const BUILD_DEFAULT = join(REPO_ROOT, '_build', 'default')
const BUILD_DRIVERS = join(REPO_ROOT, 'drivers', '_build', 'drivers_overlay')
const STARTER_DIR = join(REPO_ROOT, 'starter')
const STARTER_RESOURCES_JS = join(STARTER_DIR, 'resources', 'js')
const VUE_TSC_BIN = join(STARTER_DIR, 'node_modules', '.bin', 'vue-tsc')
const STARTER_REACT_DIR = join(REPO_ROOT, 'starter-react')
const STARTER_REACT_RESOURCES_JS = join(STARTER_REACT_DIR, 'resources', 'js')
const REACT_TSC_BIN = join(STARTER_REACT_DIR, 'node_modules', '.bin', 'tsc')

const MIN_OCAML_POSITIVE = 24
const MIN_OCAML_COMPILE_FAIL = 4
const MIN_TS_VUE_TOTAL = 8
const MIN_TSX_TOTAL = 4
const MIN_TSX_POSITIVE = 3
const MIN_TSX_COMPILE_FAIL = 1
const MIN_MELANGE_POSITIVE = 6

const VALID_SURFACES = new Set(['all', 'ocaml', 'ts-vue', 'tsx', 'melange'])
const VERSION_DIR_RE = /^v\d+\.\d+$/

function parseCliArgs(argv) {
  const files = []
  let surface = 'all'
  let includeSnapshots = false
  let allowPreMelangeStarter = false
  let json = false
  let skipMinCount = false

  for (let i = 0; i < argv.length; i += 1) {
    const arg = argv[i]
    if (arg === '--file' && argv[i + 1]) {
      files.push(resolve(argv[i + 1]))
      skipMinCount = true
      i += 1
    } else if (arg === '--surface' && argv[i + 1]) {
      surface = argv[i + 1].trim()
      i += 1
    } else if (arg === '--include-snapshots') {
      includeSnapshots = true
    } else if (arg === '--allow-pre-melange-starter') {
      allowPreMelangeStarter = true
    } else if (arg === '--json') {
      json = true
    } else if (arg === '--direct') {
      // Retained for backward compatibility; all surfaces run directly in $TMPDIR.
    }
  }

  if (!VALID_SURFACES.has(surface)) {
    throw new Error(
      `Invalid --surface "${surface}". Expected one of: all, ocaml, ts-vue, tsx, melange.`,
    )
  }

  return { files, surface, includeSnapshots, allowPreMelangeStarter, json, skipMinCount }
}

function collapseWhitespace(str) {
  return str.replace(/\s+/g, ' ').trim()
}

function cleanCompilerEnv() {
  const env = { ...process.env, OCAML_COLOR: 'never' }
  delete env.CLICOLOR_FORCE
  return env
}

function extractExpectError(lines) {
  for (const line of lines) {
    const trimmed = line.trim()
    if (trimmed.startsWith('(* expect-error:') && trimmed.endsWith('*)')) {
      const inner = trimmed.slice('(* expect-error:'.length, -2).trim()
      if (inner.length > 0) return inner
    }
    if (trimmed.startsWith('// expect-error:')) {
      const inner = trimmed.slice('// expect-error:'.length).trim()
      if (inner.length > 0) return inner
    }
  }
  return null
}

function collectMarkdownFiles(dir, { includeSnapshots }, out = []) {
  const entries = readdirSync(dir, { withFileTypes: true }).sort((a, b) =>
    a.name.localeCompare(b.name),
  )
  for (const entry of entries) {
    if (
      entry.name === 'node_modules' ||
      entry.name === '.vitepress' ||
      entry.name === 'scripts' ||
      entry.name === 'public'
    ) {
      continue
    }
    if (!includeSnapshots && entry.isDirectory() && VERSION_DIR_RE.test(entry.name)) {
      continue
    }
    const full = join(dir, entry.name)
    if (entry.isDirectory()) collectMarkdownFiles(full, { includeSnapshots }, out)
    else if (entry.isFile() && entry.name.endsWith('.md')) out.push(full)
  }
  return out
}

function classifyFence(tokens) {
  if (tokens.length < 2) return null
  const head = tokens[0]
  const rest = tokens.slice(1)
  const expectCompileFail = rest.includes('compile-fail')

  if (head === 'ocaml' && rest.includes('melange-check')) {
    return { surface: 'melange', kind: 'melange-ml', expectCompileFail }
  }
  if (head === 'ocaml' && rest.includes('check')) {
    return { surface: 'ocaml', kind: 'ocaml', expectCompileFail }
  }
  if (head === 'mlx' && rest.includes('check')) {
    return { surface: 'melange', kind: 'mlx', expectCompileFail }
  }
  if ((head === 'ts' || head === 'typescript') && rest.includes('check')) {
    return { surface: 'ts-vue', kind: 'ts', expectCompileFail }
  }
  if (head === 'vue' && rest.includes('check')) {
    return { surface: 'ts-vue', kind: 'vue', expectCompileFail }
  }
  if (head === 'tsx' && rest.includes('check')) {
    return { surface: 'tsx', kind: 'tsx', expectCompileFail }
  }
  return null
}

function displayPath(mdPath) {
  const rel = relative(REPO_ROOT, mdPath).replace(/\\/g, '/')
  return rel.startsWith('..') ? mdPath : rel
}

function extractCheckedSnippets(mdPath) {
  const raw = readFileSync(mdPath, 'utf8').replace(/\r\n/g, '\n')
  const lines = raw.split('\n')
  const snippets = []
  let active = null

  for (let idx = 0; idx < lines.length; idx += 1) {
    const lineNo = idx + 1
    const line = lines[idx]
    const trimmed = line.trim()

    if (!active) {
      if (trimmed.startsWith('```')) {
        const info = trimmed.slice(3).trim()
        const tokens = info.split(/\s+/).filter(Boolean)
        const classified = classifyFence(tokens)
        if (classified) {
          active = {
            ...classified,
            startLine: lineNo + 1,
            lines: [],
          }
        } else {
          active = { skip: true }
        }
      }
    } else if (trimmed === '```') {
      if (!active.skip) {
        snippets.push({
          surface: active.surface,
          kind: active.kind,
          file: mdPath,
          displayFile: displayPath(mdPath),
          startLine: active.startLine,
          expectCompileFail: active.expectCompileFail,
          expectError: extractExpectError(active.lines),
          code: active.lines.join('\n'),
        })
      }
      active = null
    } else if (!active.skip) {
      active.lines.push(line)
    }
  }

  return snippets
}

function collectObjsModeDirs(root, modeDir, out = []) {
  if (!existsSync(root)) return out
  for (const entry of readdirSync(root, { withFileTypes: true })) {
    const full = join(root, entry.name)
    if (entry.isDirectory()) {
      if (entry.name.endsWith('.objs')) {
        const target = join(full, modeDir)
        if (existsSync(target)) out.push(target)
      } else if (
        entry.name !== 'test' &&
        entry.name !== 'camavel_cli' &&
        entry.name !== 'bin' &&
        entry.name !== 'node_modules' &&
        entry.name !== '.ppx'
      ) {
        collectObjsModeDirs(full, modeDir, out)
      }
    }
  }
  return out
}

function resolveOpamBinary(binName) {
  const opamBin = spawnSync('opam', ['var', 'bin'], { encoding: 'utf8' })
  if (opamBin.status === 0) {
    const candidate = join(opamBin.stdout.trim(), binName)
    if (existsSync(candidate)) return candidate
  }
  return binName
}

function queryOcamlfindPkgs(pkgs) {
  if (pkgs.length === 0) return []
  const res = spawnSync('ocamlfind', ['query', '-r', '-i-format', ...pkgs], { encoding: 'utf8' })
  if (res.status !== 0) return null
  return res.stdout
    .split(/\s+/)
    .map((t) => t.trim())
    .filter((t) => t && t !== '-I')
}

function queryOcamlfindSingleDir(pkg) {
  const res = spawnSync('ocamlfind', ['query', pkg], { encoding: 'utf8' })
  if (res.status !== 0) return null
  const dir = res.stdout.trim()
  return dir || null
}

function resolveOcamlIncludeArgs() {
  const localRoots = [
    join(BUILD_DEFAULT, 'packages'),
    join(BUILD_DEFAULT, 'starter', 'shared'),
    join(BUILD_DEFAULT, 'starter', 'app'),
    join(BUILD_DRIVERS, 's3', 'lib'),
    join(BUILD_DRIVERS, 'smtp', 'lib'),
    join(BUILD_DRIVERS, 'redis', 'lib'),
    join(BUILD_DRIVERS, 'oauth', 'lib'),
    join(BUILD_DRIVERS, 'tls', 'lib'),
  ]
  const localDirs = []
  for (const r of localRoots) {
    collectObjsModeDirs(r, 'byte', localDirs)
  }
  if (localDirs.length === 0) {
    throw new Error(
      `No compiled .objs/byte directories found under ${BUILD_DEFAULT}. Run "dune build @all" first.`,
    )
  }
  const basePkgs = [
    'eio',
    'eio_main',
    'eio.mock',
    'caqti',
    'caqti.classic',
    'caqti-eio',
    'yojson',
    'ptime',
    'uri',
    'alcotest',
  ]
  const optionalPkgs = [
    'ipaddr',
    'digestif',
    'eqaf',
    'multipart_form',
    'multipart_form-eio',
    'mirage-crypto',
    'mirage-crypto-pk',
    'mirage-crypto-ec',
    'zarith',
    'cohttp-eio',
    'http',
    'base64',
    'qcheck-core',
    'logs',
    'tls',
    'tls-eio',
    'x509',
    'ca-certs',
    'domain-name',
  ]
  const baseDirs = queryOcamlfindPkgs(basePkgs)
  if (baseDirs === null) {
    throw new Error(`ocamlfind query failed for core packages: ${basePkgs.join(', ')}`)
  }
  const optDirs = optionalPkgs.flatMap((pkg) => queryOcamlfindPkgs([pkg]) ?? [])
  const unique = [...new Set([...localDirs, ...baseDirs, ...optDirs])]
  return unique.flatMap((dir) => ['-I', dir])
}

function resolveMelangeEnv() {
  const localRoots = [
    join(BUILD_DEFAULT, 'packages'),
    join(BUILD_DEFAULT, 'starter', 'shared'),
    join(BUILD_DEFAULT, 'starter-melange', 'frontend'),
  ]
  const localDirs = []
  for (const r of localRoots) {
    collectObjsModeDirs(r, 'melange', localDirs)
  }
  if (localDirs.length === 0) {
    throw new Error(
      `No compiled .objs/melange directories found under ${BUILD_DEFAULT}. Run "dune build @melange" first.`,
    )
  }
  const melPkgs = ['melange.js', 'melange.dom', 'melange.belt', 'reason-react']
  const pkgDirs = []
  for (const pkg of melPkgs) {
    const dir = queryOcamlfindSingleDir(pkg)
    if (!dir) continue
    const melSub = join(dir, 'melange')
    pkgDirs.push(existsSync(melSub) ? melSub : dir)
  }
  const includeArgs = [...new Set([...localDirs, ...pkgDirs])].flatMap((d) => ['-I', d])
  const ppxArgs = []
  for (const ppxPkg of ['melange.ppx', 'reason-react-ppx']) {
    const dir = queryOcamlfindSingleDir(ppxPkg)
    if (dir) {
      const exe = join(dir, 'ppx.exe')
      if (existsSync(exe)) {
        ppxArgs.push('-ppx', `${exe} --as-ppx`)
      }
    }
  }
  const hasInertiaMelange = localDirs.some((d) => d.includes('camavel_inertia_melange'))
  return { includeArgs, ppxArgs, hasInertiaMelange }
}

function stripAnsi(str) {
  return str.replace(/\x1b\[[0-9;]*m/g, '')
}

function parseOcamlLocation(diag, expectedFile, fallbackLine) {
  const clean = stripAnsi(diag)
  const escaped = expectedFile.replace(/[.*+?^${}()|[\]\\]/g, '\\$&')
  const match =
    clean.match(new RegExp(`File "${escaped}", line (\\d+), characters (\\d+)-(\\d+)`)) ||
    clean.match(/File "[^"]+", line (\d+), characters (\d+)-(\d+)/) ||
    clean.match(/File "[^"]+", line (\d+)/)
  if (!match) {
    return { line: fallbackLine, column: 1 }
  }
  const line = Number.parseInt(match[1], 10)
  const col = match[2] !== undefined ? Number.parseInt(match[2], 10) + 1 : 1
  return {
    line: Number.isFinite(line) ? line : fallbackLine,
    column: Number.isFinite(col) ? col : 1,
  }
}

function runOcamlSurface(snippets, workDir) {
  const stats = { positive: 0, compileFail: 0, failed: 0 }
  const failures = []
  if (snippets.length === 0) return { stats, failures }

  const ocamlc = resolveOpamBinary('ocamlc.opt')
  const includeArgs = resolveOcamlIncludeArgs()
  const ocamlDir = join(workDir, 'ocaml')
  mkdirSync(ocamlDir, { recursive: true })
  const env = cleanCompilerEnv()

  for (let i = 0; i < snippets.length; i += 1) {
    const snip = snippets[i]
    if (snip.expectCompileFail) stats.compileFail += 1
    else stats.positive += 1

    const mlPath = join(ocamlDir, `snippet_${i + 1}.ml`)
    const source = [
      `module Doc_snippet_${i + 1} = struct`,
      `# ${snip.startLine} "${snip.displayFile}"`,
      snip.code,
      'end',
      '',
    ].join('\n')
    writeFileSync(mlPath, source, 'utf8')

    const res = spawnSync(
      ocamlc,
      [
        '-c',
        '-stop-after',
        'typing',
        '-w',
        '+a-4-27-32-34-37-40-41-42-44-45-48-70',
        ...includeArgs,
        mlPath,
      ],
      { encoding: 'utf8', env },
    )
    const diag = (res.stderr || res.stdout || '').trim()

    if (!snip.expectCompileFail) {
      if (res.status !== 0) {
        stats.failed += 1
        const loc = parseOcamlLocation(diag, snip.displayFile, snip.startLine)
        failures.push({
          surface: 'ocaml',
          file: snip.displayFile,
          line: loc.line,
          column: loc.column,
          expectCompileFail: false,
          diagnostic: diag || 'Unknown ocamlc typing error',
        })
      }
    } else if (res.status === 0) {
      stats.failed += 1
      failures.push({
        surface: 'ocaml',
        file: snip.displayFile,
        line: snip.startLine,
        column: 1,
        expectCompileFail: true,
        diagnostic: 'Snippet marked "ocaml check compile-fail" unexpectedly typechecked without error.',
      })
    } else {
      const normalized = collapseWhitespace(diag)
      if (snip.expectError) {
        const expectedNorm = collapseWhitespace(snip.expectError)
        if (!normalized.includes(expectedNorm)) {
          stats.failed += 1
          failures.push({
            surface: 'ocaml',
            file: snip.displayFile,
            line: snip.startLine,
            column: 1,
            expectCompileFail: true,
            diagnostic: `Expected error containing ${JSON.stringify(snip.expectError)}, got:\n${diag}`,
          })
        }
      } else if (normalized.includes('Unbound module')) {
        stats.failed += 1
        failures.push({
          surface: 'ocaml',
          file: snip.displayFile,
          line: snip.startLine,
          column: 1,
          expectCompileFail: true,
          diagnostic: `compile-fail snippet failed with Unbound module instead of an API boundary error:\n${diag}`,
        })
      }
    }
  }

  return { stats, failures }
}

function runTsVueSurface(snippets, workDir) {
  const stats = { positive: 0, compileFail: 0, failed: 0 }
  const failures = []
  if (snippets.length === 0) return { stats, failures }

  if (!existsSync(VUE_TSC_BIN)) {
    throw new Error(
      `Missing vue-tsc binary at ${VUE_TSC_BIN}. Run "npm --prefix starter ci" first.`,
    )
  }

  const tsDir = join(workDir, 'ts-vue')
  const snippetsDir = join(tsDir, 'snippets')
  mkdirSync(snippetsDir, { recursive: true })
  symlinkSync(join(STARTER_DIR, 'node_modules'), join(tsDir, 'node_modules'), 'dir')

  const fileMap = new Map()
  for (let i = 0; i < snippets.length; i += 1) {
    const snip = snippets[i]
    if (snip.expectCompileFail) stats.compileFail += 1
    else stats.positive += 1

    const ext = snip.kind === 'vue' ? 'vue' : 'ts'
    const baseName = `${snip.kind}_snippet_${i + 1}.${ext}`
    const fullPath = join(snippetsDir, baseName)

    let contents = snip.code
    if (snip.kind === 'vue' && !/<template\b/i.test(contents)) {
      contents = `${contents}\n<template><div /></template>\n`
    } else if (!contents.endsWith('\n')) {
      contents = `${contents}\n`
    }
    writeFileSync(fullPath, contents, 'utf8')
    fileMap.set(`snippets/${baseName}`, { snip, fullPath, baseName })
  }

  const tsconfig = {
    compilerOptions: {
      target: 'ES2022',
      useDefineForClassFields: true,
      module: 'ESNext',
      lib: ['ES2022', 'DOM', 'DOM.Iterable'],
      skipLibCheck: true,
      moduleResolution: 'bundler',
      allowImportingTsExtensions: true,
      isolatedModules: true,
      moduleDetection: 'force',
      noEmit: true,
      strict: true,
      noUnusedLocals: false,
      noUnusedParameters: false,
      noFallthroughCasesInSwitch: true,
      baseUrl: '.',
      paths: {
        '@/generated/*': [`${STARTER_RESOURCES_JS}/generated/*`],
        '@/*': [`${STARTER_RESOURCES_JS}/*`],
        './generated/*': [`${STARTER_RESOURCES_JS}/generated/*`],
      },
      types: ['vite/client'],
    },
    include: [
      'snippets/**/*.ts',
      'snippets/**/*.vue',
      join(STARTER_RESOURCES_JS, 'env.d.ts'),
    ],
  }
  const tsconfigPath = join(tsDir, 'tsconfig.json')
  writeFileSync(tsconfigPath, `${JSON.stringify(tsconfig, null, 2)}\n`, 'utf8')

  const res = spawnSync(
    VUE_TSC_BIN,
    ['--project', tsconfigPath, '--noEmit', '--pretty', 'false'],
    { cwd: tsDir, encoding: 'utf8', env: cleanCompilerEnv() },
  )

  const combinedOut = `${res.stdout || ''}\n${res.stderr || ''}`.trim()
  const diagnosticsByKey = new Map()
  const unmatchedLines = []

  const diagRe = /^([^\s(]+)\((\d+),(\d+)\):\s*error\s+(TS\d+):\s*(.+)$/
  let lastKey = null
  for (const rawLine of combinedOut.split('\n')) {
    const line = rawLine.replace(/\r$/, '')
    if (!line.trim()) continue
    const m = line.match(diagRe)
    if (m) {
      const rawFile = m[1].replace(/\\/g, '/')
      const normalizedKey = rawFile.includes('snippets/')
        ? rawFile.slice(rawFile.indexOf('snippets/'))
        : rawFile
      const relLine = Number.parseInt(m[2], 10)
      const col = Number.parseInt(m[3], 10)
      const code = m[4]
      const msg = m[5]
      if (fileMap.has(normalizedKey)) {
        if (!diagnosticsByKey.has(normalizedKey)) diagnosticsByKey.set(normalizedKey, [])
        diagnosticsByKey.get(normalizedKey).push({ relLine, col, code, msg })
        lastKey = normalizedKey
      } else {
        unmatchedLines.push(line)
        lastKey = null
      }
    } else if (lastKey && /^\s+/.test(line)) {
      const list = diagnosticsByKey.get(lastKey)
      if (list && list.length > 0) {
        list[list.length - 1].msg += `\n${line}`
      }
    } else if (res.status !== 0) {
      unmatchedLines.push(line)
    }
  }

  for (const [key, { snip }] of fileMap.entries()) {
    const errs = diagnosticsByKey.get(key) ?? []
    if (!snip.expectCompileFail) {
      if (errs.length > 0) {
        stats.failed += 1
        for (const err of errs) {
          failures.push({
            surface: 'ts-vue',
            file: snip.displayFile,
            line: snip.startLine + err.relLine - 1,
            column: err.col,
            expectCompileFail: false,
            diagnostic: `error ${err.code}: ${err.msg}`,
          })
        }
      }
    } else if (errs.length === 0) {
      stats.failed += 1
      failures.push({
        surface: 'ts-vue',
        file: snip.displayFile,
        line: snip.startLine,
        column: 1,
        expectCompileFail: true,
        diagnostic: `Snippet marked "${snip.kind} check compile-fail" unexpectedly typechecked without error.`,
      })
    } else if (snip.expectError) {
      const joined = collapseWhitespace(errs.map((e) => `${e.code}: ${e.msg}`).join(' '))
      if (!joined.includes(collapseWhitespace(snip.expectError))) {
        stats.failed += 1
        failures.push({
          surface: 'ts-vue',
          file: snip.displayFile,
          line: snip.startLine,
          column: 1,
          expectCompileFail: true,
          diagnostic: `Expected error containing ${JSON.stringify(snip.expectError)}, got:\n${joined}`,
        })
      }
    }
  }

  if (res.status !== 0 && failures.length === 0 && unmatchedLines.length > 0) {
    stats.failed += 1
    failures.push({
      surface: 'ts-vue',
      file: snippets[0].displayFile,
      line: snippets[0].startLine,
      column: 1,
      expectCompileFail: false,
      diagnostic: unmatchedLines.join('\n'),
    })
  }

  return { stats, failures }
}

function runTsxSurface(snippets, workDir) {
  const stats = { positive: 0, compileFail: 0, failed: 0 }
  const failures = []
  if (snippets.length === 0) return { stats, failures }

  if (!existsSync(REACT_TSC_BIN)) {
    throw new Error(
      `Missing tsc binary at ${REACT_TSC_BIN}. Run "npm --prefix starter-react ci" first.`,
    )
  }

  const tsxDir = join(workDir, 'tsx')
  const snippetsDir = join(tsxDir, 'snippets')
  mkdirSync(snippetsDir, { recursive: true })
  symlinkSync(join(STARTER_REACT_DIR, 'node_modules'), join(tsxDir, 'node_modules'), 'dir')

  const fileMap = new Map()
  for (let i = 0; i < snippets.length; i += 1) {
    const snip = snippets[i]
    if (snip.expectCompileFail) stats.compileFail += 1
    else stats.positive += 1

    const baseName = `tsx_snippet_${i + 1}.tsx`
    const fullPath = join(snippetsDir, baseName)
    const contents = snip.code.endsWith('\n') ? snip.code : `${snip.code}\n`
    writeFileSync(fullPath, contents, 'utf8')
    fileMap.set(`snippets/${baseName}`, { snip, fullPath, baseName })
  }

  const tsconfig = {
    compilerOptions: {
      target: 'ES2022',
      useDefineForClassFields: true,
      module: 'ESNext',
      lib: ['ES2022', 'DOM', 'DOM.Iterable'],
      jsx: 'react-jsx',
      skipLibCheck: true,
      moduleResolution: 'bundler',
      allowImportingTsExtensions: true,
      isolatedModules: true,
      moduleDetection: 'force',
      noEmit: true,
      strict: true,
      noUnusedLocals: false,
      noUnusedParameters: false,
      noFallthroughCasesInSwitch: true,
      baseUrl: '.',
      paths: {
        '@/generated/*': [`${STARTER_REACT_RESOURCES_JS}/generated/*`],
        '@/*': [`${STARTER_REACT_RESOURCES_JS}/*`],
        './generated/*': [`${STARTER_REACT_RESOURCES_JS}/generated/*`],
      },
      types: ['vite/client'],
    },
    include: [
      'snippets/**/*.tsx',
      join(STARTER_REACT_RESOURCES_JS, 'env.d.ts'),
    ],
  }
  const tsconfigPath = join(tsxDir, 'tsconfig.json')
  writeFileSync(tsconfigPath, `${JSON.stringify(tsconfig, null, 2)}\n`, 'utf8')

  const res = spawnSync(
    REACT_TSC_BIN,
    ['--project', tsconfigPath, '--noEmit', '--pretty', 'false'],
    { cwd: tsxDir, encoding: 'utf8', env: cleanCompilerEnv() },
  )

  const combinedOut = `${res.stdout || ''}\n${res.stderr || ''}`.trim()
  const diagnosticsByKey = new Map()
  const unmatchedLines = []

  const diagRe = /^([^\s(]+)\((\d+),(\d+)\):\s*error\s+(TS\d+):\s*(.+)$/
  let lastKey = null
  for (const rawLine of combinedOut.split('\n')) {
    const line = rawLine.replace(/\r$/, '')
    if (!line.trim()) continue
    const m = line.match(diagRe)
    if (m) {
      const rawFile = m[1].replace(/\\/g, '/')
      const normalizedKey = rawFile.includes('snippets/')
        ? rawFile.slice(rawFile.indexOf('snippets/'))
        : rawFile
      const relLine = Number.parseInt(m[2], 10)
      const col = Number.parseInt(m[3], 10)
      const code = m[4]
      const msg = m[5]
      if (fileMap.has(normalizedKey)) {
        if (!diagnosticsByKey.has(normalizedKey)) diagnosticsByKey.set(normalizedKey, [])
        diagnosticsByKey.get(normalizedKey).push({ relLine, col, code, msg })
        lastKey = normalizedKey
      } else {
        unmatchedLines.push(line)
        lastKey = null
      }
    } else if (lastKey && /^\s+/.test(line)) {
      const list = diagnosticsByKey.get(lastKey)
      if (list && list.length > 0) {
        list[list.length - 1].msg += `\n${line}`
      }
    } else if (res.status !== 0) {
      unmatchedLines.push(line)
    }
  }

  for (const [key, { snip }] of fileMap.entries()) {
    const errs = diagnosticsByKey.get(key) ?? []
    if (!snip.expectCompileFail) {
      if (errs.length > 0) {
        stats.failed += 1
        for (const err of errs) {
          failures.push({
            surface: 'tsx',
            file: snip.displayFile,
            line: snip.startLine + err.relLine - 1,
            column: err.col,
            expectCompileFail: false,
            diagnostic: `error ${err.code}: ${err.msg}`,
          })
        }
      }
    } else if (errs.length === 0) {
      stats.failed += 1
      failures.push({
        surface: 'tsx',
        file: snip.displayFile,
        line: snip.startLine,
        column: 1,
        expectCompileFail: true,
        diagnostic: 'Snippet marked "tsx check compile-fail" unexpectedly typechecked without error.',
      })
    } else if (snip.expectError) {
      const joined = collapseWhitespace(errs.map((e) => `${e.code}: ${e.msg}`).join(' '))
      if (!joined.includes(collapseWhitespace(snip.expectError))) {
        stats.failed += 1
        failures.push({
          surface: 'tsx',
          file: snip.displayFile,
          line: snip.startLine,
          column: 1,
          expectCompileFail: true,
          diagnostic: `Expected error containing ${JSON.stringify(snip.expectError)}, got:\n${joined}`,
        })
      }
    }
  }

  if (res.status !== 0 && failures.length === 0 && unmatchedLines.length > 0) {
    stats.failed += 1
    failures.push({
      surface: 'tsx',
      file: snippets[0].displayFile,
      line: snippets[0].startLine,
      column: 1,
      expectCompileFail: false,
      diagnostic: unmatchedLines.join('\n'),
    })
  }

  return { stats, failures }
}

function runMelangeSurface(snippets, workDir, { allowPreMelangeStarter }) {
  const stats = { positive: 0, compileFail: 0, failed: 0 }
  const failures = []
  if (snippets.length === 0) return { stats, failures }

  const melc = resolveOpamBinary('melc')
  const mlxPp = resolveOpamBinary('mlx-pp')
  const melEnv = resolveMelangeEnv()
  const melDir = join(workDir, 'melange')
  mkdirSync(melDir, { recursive: true })
  const env = cleanCompilerEnv()

  let skippedPreMelangeCount = 0

  for (let i = 0; i < snippets.length; i += 1) {
    const snip = snippets[i]
    if (
      allowPreMelangeStarter &&
      !melEnv.hasInertiaMelange &&
      (snip.kind === 'mlx' || snip.code.includes('Camavel_inertia_melange'))
    ) {
      skippedPreMelangeCount += 1
      continue
    }

    if (snip.expectCompileFail) stats.compileFail += 1
    else stats.positive += 1

    const cmjPath = join(melDir, `melange_snippet_${i + 1}.cmj`)
    let res
    let targetPath

    if (snip.kind === 'mlx') {
      targetPath = join(melDir, `mlx_snippet_${i + 1}.mlx`)
      const paddedSource = `${'\n'.repeat(Math.max(0, snip.startLine - 1))}${snip.code}\n`
      writeFileSync(targetPath, paddedSource, 'utf8')
      res = spawnSync(
        melc,
        [
          '--mel-stop-after-cmj',
          '-pp',
          mlxPp,
          '-w',
          '+a-4-27-32-34-37-40-41-42-44-45-48-70',
          ...melEnv.ppxArgs,
          ...melEnv.includeArgs,
          '-impl',
          targetPath,
          '-o',
          cmjPath,
        ],
        { encoding: 'utf8', env },
      )
    } else {
      targetPath = join(melDir, `melange_snippet_${i + 1}.ml`)
      const source = [
        `module Melange_snippet_${i + 1} = struct`,
        `# ${snip.startLine} "${snip.displayFile}"`,
        snip.code,
        'end',
        '',
      ].join('\n')
      writeFileSync(targetPath, source, 'utf8')
      res = spawnSync(
        melc,
        [
          '--mel-stop-after-cmj',
          '-w',
          '+a-4-27-32-34-37-40-41-42-44-45-48-70',
          ...melEnv.ppxArgs,
          ...melEnv.includeArgs,
          '-o',
          cmjPath,
          targetPath,
        ],
        { encoding: 'utf8', env },
      )
    }

    const rawDiag = stripAnsi((res.stderr || res.stdout || '').trim())
    const diag = rawDiag.replaceAll(targetPath, snip.displayFile)

    if (!snip.expectCompileFail) {
      if (res.status !== 0) {
        stats.failed += 1
        const loc = parseOcamlLocation(diag, snip.displayFile, snip.startLine)
        failures.push({
          surface: snip.kind === 'mlx' ? 'mlx' : 'melange',
          file: snip.displayFile,
          line: loc.line,
          column: loc.column,
          expectCompileFail: false,
          diagnostic: diag || 'Unknown melc typing error',
        })
      }
    } else if (res.status === 0) {
      stats.failed += 1
      failures.push({
        surface: snip.kind === 'mlx' ? 'mlx' : 'melange',
        file: snip.displayFile,
        line: snip.startLine,
        column: 1,
        expectCompileFail: true,
        diagnostic: `Snippet marked "${snip.kind === 'mlx' ? 'mlx check' : 'ocaml melange-check'} compile-fail" unexpectedly typechecked without error.`,
      })
    } else if (snip.expectError) {
      const normalized = collapseWhitespace(diag)
      if (!normalized.includes(collapseWhitespace(snip.expectError))) {
        stats.failed += 1
        failures.push({
          surface: snip.kind === 'mlx' ? 'mlx' : 'melange',
          file: snip.displayFile,
          line: snip.startLine,
          column: 1,
          expectCompileFail: true,
          diagnostic: `Expected error containing ${JSON.stringify(snip.expectError)}, got:\n${diag}`,
        })
      }
    }
  }

  if (allowPreMelangeStarter) {
    stats.skippedPreMelangeCount = skippedPreMelangeCount
  }
  return { stats, failures }
}

function main() {
  const opts = parseCliArgs(process.argv.slice(2))
  const markdownFiles =
    opts.files.length > 0
      ? opts.files
      : collectMarkdownFiles(DOCS_DIR, { includeSnapshots: opts.includeSnapshots })

  const allSnippets = markdownFiles.flatMap(extractCheckedSnippets)
  const wantOcaml = opts.surface === 'all' || opts.surface === 'ocaml'
  const wantTsVue = opts.surface === 'all' || opts.surface === 'ts-vue'
  const wantTsx = opts.surface === 'all' || opts.surface === 'tsx'
  const wantMelange = opts.surface === 'all' || opts.surface === 'melange'

  const ocamlSnips = wantOcaml ? allSnippets.filter((s) => s.surface === 'ocaml') : []
  const tsVueSnips = wantTsVue ? allSnippets.filter((s) => s.surface === 'ts-vue') : []
  const tsxSnips = wantTsx ? allSnippets.filter((s) => s.surface === 'tsx') : []
  const melangeSnips = wantMelange ? allSnippets.filter((s) => s.surface === 'melange') : []

  const workDir = join(
    tmpdir(),
    `camavel-doc-snippets-${process.pid}-${Math.random().toString(36).slice(2, 8)}`,
  )
  mkdirSync(workDir, { recursive: true })

  let ocamlRes = { stats: { positive: 0, compileFail: 0, failed: 0 }, failures: [] }
  let tsVueRes = { stats: { positive: 0, compileFail: 0, failed: 0 }, failures: [] }
  let tsxRes = { stats: { positive: 0, compileFail: 0, failed: 0 }, failures: [] }
  let melangeRes = { stats: { positive: 0, compileFail: 0, failed: 0 }, failures: [] }
  const floorErrors = []

  try {
    if (wantOcaml) ocamlRes = runOcamlSurface(ocamlSnips, workDir)
    if (wantTsVue) tsVueRes = runTsVueSurface(tsVueSnips, workDir)
    if (wantTsx) tsxRes = runTsxSurface(tsxSnips, workDir)
    if (wantMelange) {
      melangeRes = runMelangeSurface(melangeSnips, workDir, {
        allowPreMelangeStarter: opts.allowPreMelangeStarter,
      })
    }
  } finally {
    rmSync(workDir, { recursive: true, force: true })
  }

  if (!opts.skipMinCount) {
    if (wantOcaml && ocamlRes.stats.positive < MIN_OCAML_POSITIVE) {
      floorErrors.push({
        surface: 'ocaml',
        file: 'docs/',
        line: 1,
        column: 1,
        expectCompileFail: false,
        diagnostic: `Expected at least ${MIN_OCAML_POSITIVE} positive "ocaml check" snippets, found ${ocamlRes.stats.positive}.`,
      })
    }
    if (wantOcaml && ocamlRes.stats.compileFail < MIN_OCAML_COMPILE_FAIL) {
      floorErrors.push({
        surface: 'ocaml',
        file: 'docs/',
        line: 1,
        column: 1,
        expectCompileFail: false,
        diagnostic: `Expected at least ${MIN_OCAML_COMPILE_FAIL} negative "ocaml check compile-fail" snippets, found ${ocamlRes.stats.compileFail}.`,
      })
    }
    if (wantTsVue && tsVueRes.stats.positive + tsVueRes.stats.compileFail < MIN_TS_VUE_TOTAL) {
      floorErrors.push({
        surface: 'ts-vue',
        file: 'docs/',
        line: 1,
        column: 1,
        expectCompileFail: false,
        diagnostic: `Expected at least ${MIN_TS_VUE_TOTAL} checked "ts check"/"vue check" snippets, found ${tsVueRes.stats.positive + tsVueRes.stats.compileFail}.`,
      })
    }
    if (wantTsx && tsxRes.stats.positive + tsxRes.stats.compileFail < MIN_TSX_TOTAL) {
      floorErrors.push({
        surface: 'tsx',
        file: 'docs/',
        line: 1,
        column: 1,
        expectCompileFail: false,
        diagnostic: `Expected at least ${MIN_TSX_TOTAL} checked "tsx check" snippets, found ${tsxRes.stats.positive + tsxRes.stats.compileFail}.`,
      })
    }
    if (wantTsx && tsxRes.stats.positive < MIN_TSX_POSITIVE) {
      floorErrors.push({
        surface: 'tsx',
        file: 'docs/',
        line: 1,
        column: 1,
        expectCompileFail: false,
        diagnostic: `Expected at least ${MIN_TSX_POSITIVE} positive "tsx check" snippets, found ${tsxRes.stats.positive}.`,
      })
    }
    if (wantTsx && tsxRes.stats.compileFail < MIN_TSX_COMPILE_FAIL) {
      floorErrors.push({
        surface: 'tsx',
        file: 'docs/',
        line: 1,
        column: 1,
        expectCompileFail: false,
        diagnostic: `Expected at least ${MIN_TSX_COMPILE_FAIL} negative "tsx check compile-fail" snippets, found ${tsxRes.stats.compileFail}.`,
      })
    }
    if (
      wantMelange &&
      !opts.allowPreMelangeStarter &&
      melangeRes.stats.positive < MIN_MELANGE_POSITIVE
    ) {
      floorErrors.push({
        surface: 'melange',
        file: 'docs/',
        line: 1,
        column: 1,
        expectCompileFail: false,
        diagnostic: `Expected at least ${MIN_MELANGE_POSITIVE} positive "ocaml melange-check"/"mlx check" snippets, found ${melangeRes.stats.positive}.`,
      })
    }
  }

  const failures = [
    ...ocamlRes.failures,
    ...tsVueRes.failures,
    ...tsxRes.failures,
    ...melangeRes.failures,
    ...floorErrors,
  ].sort(
    (a, b) =>
      a.file.localeCompare(b.file) || a.line - b.line || a.column - b.column,
  )

  const totalSnippets =
    ocamlRes.stats.positive +
    ocamlRes.stats.compileFail +
    tsVueRes.stats.positive +
    tsVueRes.stats.compileFail +
    tsxRes.stats.positive +
    tsxRes.stats.compileFail +
    melangeRes.stats.positive +
    melangeRes.stats.compileFail

  const ok = failures.length === 0
  const envelope = {
    schemaVersion: 1,
    command: 'verify:snippets',
    ok,
    data: {
      surface: opts.surface,
      scannedFiles: markdownFiles.length,
      surfaces: {
        ocaml: ocamlRes.stats,
        tsVue: tsVueRes.stats,
        tsx: tsxRes.stats,
        melange: melangeRes.stats,
      },
      totalSnippets,
      failedCount: failures.length,
      failures,
    },
  }

  if (opts.json) {
    console.log(JSON.stringify(envelope, null, 2))
  } else if (ok) {
    console.log(
      `verify:snippets passed (${opts.surface}): ocaml=${ocamlRes.stats.positive}+${ocamlRes.stats.compileFail}cf | ts-vue=${tsVueRes.stats.positive}+${tsVueRes.stats.compileFail}cf | tsx=${tsxRes.stats.positive}+${tsxRes.stats.compileFail}cf | melange=${melangeRes.stats.positive}+${melangeRes.stats.compileFail}cf across ${markdownFiles.length} Markdown files`,
    )
  } else {
    console.error(`verify:snippets failed (${failures.length} failure(s)):`)
    for (const f of failures) {
      console.error(`\n[${f.file}:${f.line}:${f.column}] [${f.surface}]\n${f.diagnostic}`)
    }
  }

  process.exit(ok ? 0 : 1)
}

main()
