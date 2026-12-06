import { spawnSync } from 'node:child_process'
import { existsSync, mkdirSync, readdirSync, readFileSync, rmSync, writeFileSync } from 'node:fs'
import { tmpdir } from 'node:os'
import { dirname, join, relative, resolve } from 'node:path'
import { fileURLToPath } from 'node:url'

const SCRIPTS_DIR = dirname(fileURLToPath(import.meta.url))
const DOCS_DIR = resolve(SCRIPTS_DIR, '..')
const REPO_ROOT = resolve(DOCS_DIR, '..')
const BUILD_DEFAULT = join(REPO_ROOT, '_build', 'default')
const CLI_EXE = join(BUILD_DEFAULT, 'packages', 'camavel_cli', 'bin', 'main.exe')
const MIN_POSITIVE_SNIPPETS = 24
const MIN_COMPILE_FAIL_SNIPPETS = 4

function parseCliArgs(argv) {
  const files = []
  let skipMinCount = false
  let directOnly = false
  for (let i = 0; i < argv.length; i += 1) {
    if (argv[i] === '--file' && argv[i + 1]) {
      files.push(resolve(argv[i + 1]))
      skipMinCount = true
      i += 1
    } else if (argv[i] === '--direct') {
      directOnly = true
    }
  }
  return { files, skipMinCount, directOnly }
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
  }
  return null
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
          active = {
            startLine: lineNo + 1,
            expectCompileFail: tokens.includes('compile-fail'),
            lines: [],
          }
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

function queryOcamlfindPkgs(pkgs) {
  if (pkgs.length === 0) return []
  const res = spawnSync('ocamlfind', ['query', '-r', '-i-format', ...pkgs], { encoding: 'utf8' })
  if (res.status !== 0) return null
  return res.stdout
    .split(/\s+/)
    .map((t) => t.trim())
    .filter((t) => t && t !== '-I')
}

function queryOcamlfindIncludes() {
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
    'qcheck-core',
  ]
  const baseDirs = queryOcamlfindPkgs(basePkgs)
  if (baseDirs === null) {
    throw new Error(`ocamlfind query failed for core packages: ${basePkgs.join(', ')}`)
  }
  const optDirs = optionalPkgs.flatMap((pkg) => queryOcamlfindPkgs([pkg]) ?? [])
  return [...baseDirs, ...optDirs]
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

const { files: explicitFiles, skipMinCount, directOnly } = parseCliArgs(process.argv.slice(2))

if (!directOnly && explicitFiles.length === 0 && existsSync(CLI_EXE)) {
  const cliRes = spawnSync(
    CLI_EXE,
    [
      'skills:check',
      '--root',
      REPO_ROOT,
      '--include-docs',
      '--min-doc-snippets',
      String(MIN_POSITIVE_SNIPPETS),
      '--min-doc-compile-fail',
      String(MIN_COMPILE_FAIL_SNIPPETS),
      '--json',
    ],
    { encoding: 'utf8', env: cleanCompilerEnv() },
  )
  let parsed = null
  try {
    parsed = JSON.parse(cliRes.stdout)
  } catch {
    parsed = null
  }
  if (cliRes.status !== 0 || !parsed || parsed.ok !== true) {
    console.error('verify:snippets failed via camavel skills:check --include-docs --json:')
    if (parsed && Array.isArray(parsed.errors) && parsed.errors.length > 0) {
      for (const err of parsed.errors) {
        console.error(`- [${err.code}] ${err.message}`)
      }
    } else {
      console.error((cliRes.stderr || cliRes.stdout || 'Unknown CLI failure').trim())
    }
    process.exit(1)
  }
  const d = parsed.data
  console.log(
    `verify:snippets passed via camavel skills:check: ${d.compiledDocPositiveSnippets} positive + ${d.compiledDocCompileFailSnippets} compile-fail doc snippets across ${d.checkedDocFiles} doc files (+ ${d.compiledSkillSnippets} skill snippets across ${d.checkedSkills} skills)`,
  )
  process.exit(0)
}

const markdownFiles = explicitFiles.length > 0 ? explicitFiles : collectMarkdownFiles(DOCS_DIR)
const snippets = markdownFiles.flatMap(extractCheckedSnippets)
const positiveSnippets = snippets.filter((s) => !s.expectCompileFail)
const compileFailSnippets = snippets.filter((s) => s.expectCompileFail)

if (!skipMinCount && positiveSnippets.length < MIN_POSITIVE_SNIPPETS) {
  console.error(
    `verify:snippets failed: expected at least ${MIN_POSITIVE_SNIPPETS} positive "ocaml check" snippets, found ${positiveSnippets.length}`,
  )
  process.exit(1)
}

if (!skipMinCount && compileFailSnippets.length < MIN_COMPILE_FAIL_SNIPPETS) {
  console.error(
    `verify:snippets failed: expected at least ${MIN_COMPILE_FAIL_SNIPPETS} negative "ocaml check compile-fail" snippets, found ${compileFailSnippets.length}`,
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
      { encoding: 'utf8', env: cleanCompilerEnv() },
    )
    const diag = (res.stderr || res.stdout || '').trim()
    if (!snip.expectCompileFail) {
      if (res.status !== 0) {
        failures.push({
          file: snip.displayFile,
          line: snip.startLine,
          diagnostic: diag || 'Unknown ocamlc typing error',
        })
      }
    } else if (res.status === 0) {
      failures.push({
        file: snip.displayFile,
        line: snip.startLine,
        diagnostic: 'Snippet marked "ocaml check compile-fail" unexpectedly typechecked without error.',
      })
    } else {
      const normalized = collapseWhitespace(diag)
      if (snip.expectError) {
        const expectedNorm = collapseWhitespace(snip.expectError)
        if (!normalized.includes(expectedNorm)) {
          failures.push({
            file: snip.displayFile,
            line: snip.startLine,
            diagnostic: `Expected error containing ${JSON.stringify(snip.expectError)}, got:\n${diag}`,
          })
        }
      } else if (normalized.includes('Unbound module')) {
        failures.push({
          file: snip.displayFile,
          line: snip.startLine,
          diagnostic: `compile-fail snippet failed with Unbound module instead of an API boundary error:\n${diag}`,
        })
      }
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
  `verify:snippets passed: ${positiveSnippets.length} positive + ${compileFailSnippets.length} compile-fail ocaml check snippet(s) across ${uniqueFiles} file(s) typechecked via ${ocamlc}`,
)
