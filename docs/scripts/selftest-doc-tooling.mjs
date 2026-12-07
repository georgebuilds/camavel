import { spawnSync } from 'node:child_process'
import { mkdirSync, rmSync, writeFileSync } from 'node:fs'
import { tmpdir } from 'node:os'
import { dirname, join, resolve } from 'node:path'
import { fileURLToPath } from 'node:url'

const SCRIPTS_DIR = dirname(fileURLToPath(import.meta.url))
const CHECK_SNIPPETS = join(SCRIPTS_DIR, 'check-doc-snippets.mjs')
const SNAPSHOT_SCRIPT = join(SCRIPTS_DIR, 'snapshot-version.mjs')
const JSON_MODE = process.argv.includes('--json')

function runNode(scriptPath, args) {
  const res = spawnSync(process.execPath, [scriptPath, ...args], {
    encoding: 'utf8',
    env: { ...process.env, OCAML_COLOR: 'never' },
  })
  let parsed = null
  try {
    parsed = JSON.parse(res.stdout)
  } catch {
    parsed = null
  }
  return { status: res.status, stdout: res.stdout, stderr: res.stderr, parsed }
}

function assertSnippetFailureCase({ name, surface, fixturePath, markdown, expectedLine, expectCompileFail = false }) {
  writeFileSync(fixturePath, markdown, 'utf8')
  const res = runNode(CHECK_SNIPPETS, ['--surface', surface, '--file', fixturePath, '--json'])
  if (res.status !== 1 || !res.parsed || res.parsed.ok !== false) {
    return {
      name,
      ok: false,
      detail: `Expected exit 1 and ok=false, got exit ${res.status}: ${(res.stdout || res.stderr || '').trim()}`,
    }
  }
  const failures = res.parsed.data?.failures ?? []
  const matched = failures.find(
    (f) =>
      f.file === fixturePath &&
      f.line === expectedLine &&
      Boolean(f.expectCompileFail) === expectCompileFail,
  )
  if (!matched) {
    return {
      name,
      ok: false,
      detail: `Expected failure at ${fixturePath}:${expectedLine} (compileFail=${expectCompileFail}), got: ${JSON.stringify(failures)}`,
    }
  }
  return {
    name,
    ok: true,
    expectedLine,
    observedLine: matched.line,
    observedColumn: matched.column,
  }
}

function runSnapshotTamperCase(workDir) {
  const docsDir = join(workDir, 'mini-docs')
  mkdirSync(join(docsDir, 'guide'), { recursive: true })
  mkdirSync(join(docsDir, '.vitepress'), { recursive: true })
  writeFileSync(join(docsDir, 'index.md'), '# Home\n\nSee [Guide](/guide/getting-started).\n', 'utf8')
  writeFileSync(
    join(docsDir, 'guide', 'getting-started.md'),
    '# Getting started\n\nReturn to [Home](/).\n',
    'utf8',
  )

  const writeRes = runNode(SNAPSHOT_SCRIPT, [
    '--version',
    'v0.1',
    '--docs-dir',
    docsDir,
    '--json',
  ])
  if (writeRes.status !== 0 || !writeRes.parsed?.ok) {
    return {
      name: 'snapshot_tamper_detection',
      ok: false,
      detail: `Initial snapshot write failed (exit ${writeRes.status}): ${writeRes.stdout || writeRes.stderr}`,
    }
  }

  const cleanRes = runNode(SNAPSHOT_SCRIPT, [
    '--version',
    'v0.1',
    '--docs-dir',
    docsDir,
    '--check',
    '--json',
  ])
  if (cleanRes.status !== 0 || !cleanRes.parsed?.ok) {
    return {
      name: 'snapshot_tamper_detection',
      ok: false,
      detail: `Clean snapshot --check failed (exit ${cleanRes.status}): ${cleanRes.stdout || cleanRes.stderr}`,
    }
  }

  // Tamper with a frozen snapshot file
  const tamperedPath = join(docsDir, 'v0.1', 'guide', 'getting-started.md')
  writeFileSync(tamperedPath, '# Tampered snapshot\n', 'utf8')

  const tamperRes = runNode(SNAPSHOT_SCRIPT, [
    '--version',
    'v0.1',
    '--docs-dir',
    docsDir,
    '--check',
    '--json',
  ])
  const drifted = tamperRes.parsed?.data?.driftedFiles ?? []
  const sawTamper = drifted.some(
    (item) => item.path === 'v0.1/guide/getting-started.md' && item.reason === 'modified',
  )
  if (tamperRes.status !== 1 || tamperRes.parsed?.ok !== false || !sawTamper) {
    return {
      name: 'snapshot_tamper_detection',
      ok: false,
      detail: `Tampered snapshot --check did not flag modified file (exit ${tamperRes.status}): ${tamperRes.stdout || tamperRes.stderr}`,
    }
  }

  // Invalid patch version must exit 2
  const badVerRes = runNode(SNAPSHOT_SCRIPT, [
    '--version',
    'v0.1.0',
    '--docs-dir',
    docsDir,
    '--json',
  ])
  if (badVerRes.status !== 2) {
    return {
      name: 'snapshot_tamper_detection',
      ok: false,
      detail: `Expected exit 2 for patch version v0.1.0, got exit ${badVerRes.status}`,
    }
  }

  return {
    name: 'snapshot_tamper_detection',
    ok: true,
    tamperedFile: 'v0.1/guide/getting-started.md',
    rejectedInvalidVersionExit: badVerRes.status,
  }
}

function main() {
  const workDir = join(
    tmpdir(),
    `camavel-doc-selftest-${process.pid}-${Math.random().toString(36).slice(2, 8)}`,
  )
  mkdirSync(workDir, { recursive: true })

  const results = []
  try {
    // 1. ocaml check deliberate type error on line 6
    results.push(
      assertSnippetFailureCase({
        name: 'ocaml_check_exact_line',
        surface: 'ocaml',
        fixturePath: resolve(workDir, 'ocaml-err.md'),
        expectedLine: 6,
        markdown: [
          '# OCaml negative fixture',
          '',
          '```ocaml check',
          'let good : int = 1',
          'let also_good : string = "ok"',
          'let broken : int = "not-an-int"',
          '```',
          '',
        ].join('\n'),
      }),
    )

    // 2. ocaml check compile-fail unexpected pass on line 4
    results.push(
      assertSnippetFailureCase({
        name: 'ocaml_compile_fail_unexpected_pass',
        surface: 'ocaml',
        fixturePath: resolve(workDir, 'ocaml-cf-pass.md'),
        expectedLine: 4,
        expectCompileFail: true,
        markdown: [
          '# OCaml compile-fail unexpected pass',
          '',
          '```ocaml check compile-fail',
          'let valid_value : int = 42',
          '```',
          '',
        ].join('\n'),
      }),
    )

    // 3. ts check deliberate type error on line 7
    results.push(
      assertSnippetFailureCase({
        name: 'ts_check_exact_line',
        surface: 'ts-vue',
        fixturePath: resolve(workDir, 'ts-err.md'),
        expectedLine: 7,
        markdown: [
          '# TS negative fixture',
          '',
          '```ts check',
          "import type { Patch } from '@/generated/patch'",
          '',
          'const okPatch: Patch<string> = { kind: "keep" }',
          'const badPatch: Patch<string> = { kind: "replace", value: "nope" }',
          '```',
          '',
        ].join('\n'),
      }),
    )

    // 4. vue check deliberate type error on line 9
    results.push(
      assertSnippetFailureCase({
        name: 'vue_check_exact_line',
        surface: 'ts-vue',
        fixturePath: resolve(workDir, 'vue-err.md'),
        expectedLine: 9,
        markdown: [
          '# Vue negative fixture',
          '',
          '```vue check',
          '<script setup lang="ts">',
          "import { routes } from '@/generated/routes'",
          '',
          'const okUrl: string = routes.postsIndex()',
          '// Deliberate unbranded string passed to PostId parameter below:',
          'const brokenUrl: string = routes.postsEdit("not-a-branded-post-id")',
          '</script>',
          '```',
          '',
        ].join('\n'),
      }),
    )

    // 5. ocaml melange-check deliberate type error on line 7
    results.push(
      assertSnippetFailureCase({
        name: 'melange_ml_check_exact_line',
        surface: 'melange',
        fixturePath: resolve(workDir, 'melange-err.md'),
        expectedLine: 7,
        markdown: [
          '# Melange ML negative fixture',
          '',
          '```ocaml melange-check',
          'open Camavel_shared',
          '',
          'let ok_patch : string Patch.t = Patch.Keep',
          'let bad_url = Route.url Starter_shared.Web_paths.posts_edit 12345',
          '```',
          '',
        ].join('\n'),
      }),
    )

    // 6. mlx check deliberate type error on line 8
    results.push(
      assertSnippetFailureCase({
        name: 'mlx_check_exact_line',
        surface: 'melange',
        fixturePath: resolve(workDir, 'mlx-err.md'),
        expectedLine: 8,
        markdown: [
          '# MLX negative fixture',
          '',
          '```mlx check',
          'open Camavel_shared',
          'open Camavel_inertia_melange',
          '',
          'let bad_link () =',
          '  let href = Route.url Starter_shared.Web_paths.posts_edit 999 in',
          '  <Link href>(React.string "Edit")</Link>',
          '```',
          '',
        ].join('\n'),
      }),
    )

    // 7. tsx check deliberate type error on line 8
    results.push(
      assertSnippetFailureCase({
        name: 'tsx_check_exact_line',
        surface: 'tsx',
        fixturePath: resolve(workDir, 'tsx-err.md'),
        expectedLine: 8,
        markdown: [
          '# TSX negative fixture',
          '',
          '```tsx check',
          "import { Link } from '@inertiajs/react'",
          "import { routes } from '@/generated/routes'",
          '',
          'export function BadLink() {',
          '  return <Link href={routes.postsEdit("unbranded-id")}>Edit</Link>',
          '}',
          '```',
          '',
        ].join('\n'),
      }),
    )

    // 8. tsx check compile-fail unexpected pass on line 4
    results.push(
      assertSnippetFailureCase({
        name: 'tsx_compile_fail_unexpected_pass',
        surface: 'tsx',
        fixturePath: resolve(workDir, 'tsx-cf-pass.md'),
        expectedLine: 4,
        expectCompileFail: true,
        markdown: [
          '# TSX compile-fail unexpected pass',
          '',
          '```tsx check compile-fail',
          'export function ValidChip() { return <span>ok</span> }',
          '```',
          '',
        ].join('\n'),
      }),
    )

    // 9. snapshot-version.mjs --check tamper detection + exit code 2 on invalid version
    results.push(runSnapshotTamperCase(workDir))
  } finally {
    rmSync(workDir, { recursive: true, force: true })
  }

  const passedCount = results.filter((r) => r.ok).length
  const ok = passedCount === results.length
  const envelope = {
    schemaVersion: 1,
    command: 'selftest-doc-tooling',
    ok,
    data: {
      passedCount,
      totalCount: results.length,
      cases: results,
    },
  }

  if (JSON_MODE) {
    console.log(JSON.stringify(envelope, null, 2))
  } else if (ok) {
    console.log(`selftest-doc-tooling passed: ${passedCount}/${results.length} negative & tamper cases verified`)
  } else {
    console.error(`selftest-doc-tooling failed (${passedCount}/${results.length} passed):`)
    for (const r of results.filter((x) => !x.ok)) {
      console.error(`- ${r.name}: ${r.detail}`)
    }
  }

  process.exit(ok ? 0 : 1)
}

main()
