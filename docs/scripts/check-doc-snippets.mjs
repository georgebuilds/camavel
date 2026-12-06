import { spawnSync } from 'node:child_process'
import { existsSync, mkdirSync, readdirSync, readFileSync, rmSync, writeFileSync } from 'node:fs'
import { tmpdir } from 'node:os'
import { dirname, join, relative, resolve } from 'node:path'
import { fileURLToPath } from 'node:url'

const SCRIPTS_DIR = dirname(fileURLToPath(import.meta.url))
const DOCS_DIR = resolve(SCRIPTS_DIR, '..')
const REPO_ROOT = resolve(DOCS_DIR, '..')
const BUILD_DEFAULT = join(REPO_ROOT, '_build', 'default')
const MIN_CHECKED_SNIPPETS = 12

function parseCliArgs(argv) {
  const files = []
  let skipMinCount = false
  for (let i = 0; i < argv.length; i += 1) {
    if (argv[i] === '--file' && argv[i + 1]) {
      files.push(resolve(argv[i + 1]))
      skipMinCount = true
      i += 1
    }
  }
  return { files, skipMinCount }
}

function collectMarkdownFiles(dir, out = []) {
  for (const entry of readdirSync(dir, { withFileTypes: true })) {
    if (
      entry.name === 'node_modules' ||
      entry.name === '.vitepress' ||
      entry.name === 'scripts'
    ) {
      continue
    }
    const full = join(dir, entry.name)
    if (entry.isDirectory()) collectMarkdownFiles(full, out)
    else if (entry.isFile() && entry.name.endsWith('.md')) out.push(full)
  }
  return out.sort()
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
        if (tokens[0] === 'ocaml' && tokens.includes('check')) {
          active = { startLine: lineNo + 1, lines: [] }
        } else {
          active = { skip: true }
        }
      }
    } else if (trimmed === '```') {
      if (!active.skip) {
        snippets.push({
          file: mdPath,
          displayFile: relative(REPO_ROOT, mdPath).replace(/\\/g, '/'),
          startLine: active.startLine,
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

function collectObjsByteDirs(root, out = []) {
  if (!existsSync(root)) return out
  for (const entry of readdirSync(root, { withFileTypes: true })) {
    const full = join(root, entry.name)
    if (entry.isDirectory()) {
      if (entry.name.endsWith('.objs')) {
        const byteDir = join(full, 'byte')
        if (existsSync(byteDir)) out.push(byteDir)
      } else if (
        entry.name !== 'test' &&
        entry.name !== 'camavel_cli' &&
        entry.name !== 'bin' &&
        entry.name !== 'node_modules' &&
        entry.name !== '.ppx'
      ) {
        collectObjsByteDirs(full, out)
      }
    }
  }
  return out
}

function resolveOcamlc() {
  const opamBin = spawnSync('opam', ['var', 'bin'], { encoding: 'utf8' })
  if (opamBin.status === 0) {
    const candidate = join(opamBin.stdout.trim(), 'ocamlc.opt')
    if (existsSync(candidate)) return candidate
  }
  return 'ocamlc.opt'
}

function queryOcamlfindIncludes() {
  const pkgs = [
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
  const res = spawnSync('ocamlfind', ['query', '-r', '-i-format', ...pkgs], { encoding: 'utf8' })
  if (res.status !== 0) {
    throw new Error(`ocamlfind query failed: ${res.stderr.trim() || res.stdout.trim()}`)
  }
  return res.stdout
    .split(/\s+/)
    .map((t) => t.trim())
    .filter((t) => t && t !== '-I')
}

function resolveIncludeArgs() {
  const localRoots = [
    join(BUILD_DEFAULT, 'packages'),
    join(BUILD_DEFAULT, 'starter', 'shared'),
    join(BUILD_DEFAULT, 'starter', 'app'),
  ]
  const localDirs = []
  for (const r of localRoots) {
    collectObjsByteDirs(r, localDirs)
  }
  if (localDirs.length === 0) {
    throw new Error(
      `No compiled .objs/byte directories found under ${BUILD_DEFAULT}. Run "dune build @all" first.`,
    )
  }
  const extDirs = queryOcamlfindIncludes()
  const unique = [...new Set([...localDirs, ...extDirs])]
  return unique.flatMap((dir) => ['-I', dir])
}

const { files: explicitFiles, skipMinCount } = parseCliArgs(process.argv.slice(2))
const markdownFiles = explicitFiles.length > 0 ? explicitFiles : collectMarkdownFiles(DOCS_DIR)
const snippets = markdownFiles.flatMap(extractCheckedSnippets)

if (!skipMinCount && snippets.length < MIN_CHECKED_SNIPPETS) {
  console.error(
    `verify:snippets failed: expected at least ${MIN_CHECKED_SNIPPETS} "ocaml check" snippets, found ${snippets.length}`,
  )
  process.exit(1)
}

if (snippets.length === 0) {
  console.error('verify:snippets failed: zero "ocaml check" snippets found in target file(s)')
  process.exit(1)
}

const ocamlc = resolveOcamlc()
const includeArgs = resolveIncludeArgs()
const workDir = join(tmpdir(), `camavel-doc-snippets-${process.pid}`)
mkdirSync(workDir, { recursive: true })

const failures = []
try {
  for (let i = 0; i < snippets.length; i += 1) {
    const snip = snippets[i]
    const mlPath = join(workDir, `snippet_${i + 1}.ml`)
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
      { encoding: 'utf8' },
    )
    if (res.status !== 0) {
      failures.push({
        file: snip.displayFile,
        line: snip.startLine,
        diagnostic: (res.stderr || res.stdout || 'Unknown ocamlc typing error').trim(),
      })
    }
  }
} finally {
  rmSync(workDir, { recursive: true, force: true })
}

if (failures.length > 0) {
  console.error(`verify:snippets failed (${failures.length}/${snippets.length} snippet(s)):`)
  for (const f of failures) {
    console.error(`\n[${f.file}:${f.line}]\n${f.diagnostic}`)
  }
  process.exit(1)
}

const uniqueFiles = new Set(snippets.map((s) => s.displayFile)).size
console.log(
  `verify:snippets passed: ${snippets.length} ocaml check snippet(s) across ${uniqueFiles} file(s) typechecked via ${ocamlc}`,
)
