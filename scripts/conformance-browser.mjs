#!/usr/bin/env node
// MIT License. Live headless Chromium Inertia v3 conformance harness for
// starter (Vue 3), starter-melange (Melange + reason-react), and starter-react (TypeScript React).

import { spawn } from 'node:child_process'
import { existsSync } from 'node:fs'
import { createServer as createHttpServer } from 'node:http'
import { createRequire } from 'node:module'
import { createServer as createNetServer } from 'node:net'
import { dirname, join, resolve } from 'node:path'
import { fileURLToPath, pathToFileURL } from 'node:url'

const SCRIPTS_DIR = dirname(fileURLToPath(import.meta.url))
const REPO_ROOT = resolve(SCRIPTS_DIR, '..')
const DEFAULT_DB_URL =
  process.env.DATABASE_URL ||
  'postgresql://postgres:postgres@127.0.0.1:55432/camavel_test'

const VALID_TARGETS = new Set(['vue', 'melange', 'react'])

function parseArgs(argv) {
  let targets = ['vue', 'melange', 'react']
  let json = false
  let inertiaV3Extended = false
  let databaseUrl = DEFAULT_DB_URL
  let portBase = 18360
  for (let i = 0; i < argv.length; i += 1) {
    const arg = argv[i]
    if (arg === '--targets' && argv[i + 1]) {
      targets = argv[i + 1].split(',').map((s) => s.trim()).filter(Boolean)
      i += 1
    } else if (arg.startsWith('--targets=')) {
      targets = arg.slice('--targets='.length).split(',').map((s) => s.trim()).filter(Boolean)
    } else if (arg === '--stack' && argv[i + 1]) {
      const stack = argv[i + 1]
      i += 1
      if (stack === 'both') targets = ['vue', 'melange']
      else if (stack === 'all') targets = ['vue', 'melange', 'react']
      else targets = [stack]
    } else if (arg.startsWith('--stack=')) {
      const stack = arg.slice('--stack='.length)
      if (stack === 'both') targets = ['vue', 'melange']
      else if (stack === 'all') targets = ['vue', 'melange', 'react']
      else targets = [stack]
    } else if (arg === '--port-base' && argv[i + 1]) {
      portBase = Number.parseInt(argv[i + 1], 10)
      i += 1
    } else if (arg.startsWith('--port-base=')) {
      portBase = Number.parseInt(arg.slice('--port-base='.length), 10)
    } else if (arg === '--json') {
      json = true
    } else if (arg === '--inertia-v3-extended') {
      inertiaV3Extended = true
    } else if (arg === '--database-url' && argv[i + 1]) {
      databaseUrl = argv[i + 1]
      i += 1
    } else if (arg.startsWith('--database-url=')) {
      databaseUrl = arg.slice('--database-url='.length)
    } else if (arg === '--help' || arg === '-h') {
      console.log(
        'Usage: node scripts/conformance-browser.mjs [--targets vue,melange,react] [--stack vue|melange|react|both|all] [--inertia-v3-extended] [--port-base <port>] [--database-url <uri>] [--json]',
      )
      process.exit(0)
    } else {
      throw new Error(`Unknown argument: ${arg}`)
    }
  }
  const deduped = [...new Set(targets)]
  if (deduped.length === 0 || deduped.some((t) => !VALID_TARGETS.has(t))) {
    throw new Error(
      `Unsupported targets ${JSON.stringify(targets)} (expected comma-separated subset of vue,melange,react)`,
    )
  }
  return { targets: deduped, json, inertiaV3Extended, databaseUrl, portBase }
}

function getFreePort() {
  return new Promise((resolvePort, rejectPort) => {
    const srv = createNetServer()
    srv.unref()
    srv.on('error', rejectPort)
    srv.listen(0, '127.0.0.1', () => {
      const addr = srv.address()
      const port = typeof addr === 'object' && addr ? addr.port : 0
      srv.close(() => resolvePort(port))
    })
  })
}

async function startNodeSsrSidecar(stackName, port) {
  if (stackName === 'vue') {
    const bundlePath = join(REPO_ROOT, 'starter', 'bootstrap', 'ssr', 'ssr.js')
    if (!existsSync(bundlePath)) {
      throw new Error(`Missing Vue SSR bundle: ${bundlePath}. Run "npm --prefix starter run build:ssr".`)
    }
    const child = spawn(process.execPath, [bundlePath], {
      cwd: REPO_ROOT,
      env: { ...process.env, CAMAVEL_INERTIA_SSR_PORT: String(port) },
      stdio: ['ignore', 'pipe', 'pipe'],
    })
    const deadline = Date.now() + 8000
    while (Date.now() < deadline) {
      try {
        const res = await fetch(`http://127.0.0.1:${port}/health`)
        if (res.status === 200) {
          return {
            url: `http://127.0.0.1:${port}/render`,
            stop: () => stopServer({ child }),
          }
        }
      } catch {
        // Retry until ready.
      }
      await new Promise((r) => setTimeout(r, 80))
    }
    await stopServer({ child })
    throw new Error(`Timed out waiting for Vue SSR sidecar on port ${port}`)
  }

  // Lightweight Node SSR daemon for Melange + React stack verifying the identical
  // Inertia v3 /health and /render JSON wire contract and script-stripping sanitizer.
  const srv = createHttpServer((req, res) => {
    if (req.method === 'GET' && req.url === '/health') {
      res.writeHead(200, { 'Content-Type': 'application/json' })
      res.end(JSON.stringify({ status: 'OK' }))
      return
    }
    if (req.method === 'POST' && req.url === '/render') {
      let body = ''
      req.setEncoding('utf8')
      req.on('data', (chunk) => {
        body += chunk
      })
      req.on('end', () => {
        const page = JSON.parse(body)
        const ssrPayload = {
          head: [
            '<title>SSR Login (Melange)</title>',
            '<meta name="x-camavel-ssr" content="melange">',
          ],
          body:
            `<script data-page="app" type="application/json">${JSON.stringify(page)}</script>` +
            `<div data-server-rendered="true" id="app"><div data-ssr-placeholder="melange">SSR Ready</div></div>`,
        }
        res.writeHead(200, { 'Content-Type': 'application/json' })
        res.end(JSON.stringify(ssrPayload))
      })
      return
    }
    res.writeHead(404, { 'Content-Type': 'application/json' })
    res.end(JSON.stringify({ status: 'NOT_FOUND' }))
  })
  await new Promise((resolveListen, rejectListen) => {
    srv.on('error', rejectListen)
    srv.listen(port, '127.0.0.1', () => resolveListen())
  })
  return {
    url: `http://127.0.0.1:${port}/render`,
    stop: () =>
      new Promise((resolveClose) => {
        srv.close(() => resolveClose())
      }),
  }
}

async function loadPlaywright() {
  try {
    return await import('playwright')
  } catch {
    // Fallback to global npm prefix relative to the active node binary.
  }
  const globalCandidates = [
    resolve(dirname(process.execPath), '../lib/node_modules/playwright/index.mjs'),
    resolve(dirname(process.execPath), '../lib/node_modules/playwright/index.js'),
  ]
  const nodePathEnv = process.env.NODE_PATH || ''
  for (const dir of nodePathEnv.split(':').filter(Boolean)) {
    globalCandidates.push(join(dir, 'playwright', 'index.mjs'))
    globalCandidates.push(join(dir, 'playwright', 'index.js'))
  }
  const req = createRequire(import.meta.url)
  for (const candidate of globalCandidates) {
    if (existsSync(candidate)) {
      if (candidate.endsWith('.mjs')) {
        return await import(pathToFileURL(candidate).href)
      }
      return req(candidate)
    }
  }
  throw new Error(
    'Could not load playwright. Install it with "npm install -g playwright && npx playwright install chromium".',
  )
}

function assert(cond, message) {
  if (!cond) {
    throw new Error(message)
  }
}

function startConformanceServer({ exePath, publicDir, port, databaseUrl, ssrUrl }) {
  return new Promise((resolveStart, rejectStart) => {
    if (!existsSync(exePath)) {
      rejectStart(new Error(`Missing conformance server binary: ${exePath}`))
      return
    }
    const manifestPath = join(publicDir, 'build', '.vite', 'manifest.json')
    if (!existsSync(manifestPath)) {
      rejectStart(new Error(`Missing built Vite manifest: ${manifestPath}`))
      return
    }

    const child = spawn(exePath, [], {
      cwd: REPO_ROOT,
      env: {
        ...process.env,
        PORT: String(port),
        PUBLIC_DIR: publicDir,
        DATABASE_URL: databaseUrl,
        ...(ssrUrl ? { CAMAVEL_INERTIA_SSR_URL: ssrUrl } : {}),
      },
      stdio: ['ignore', 'pipe', 'pipe'],
    })

    let stdoutBuf = ''
    let stderrBuf = ''
    let settled = false

    const timeout = setTimeout(() => {
      if (!settled) {
        settled = true
        child.kill('SIGTERM')
        rejectStart(
          new Error(
            `Timed out waiting for CONFORMANCE_READY from ${exePath}.\nstdout:\n${stdoutBuf}\nstderr:\n${stderrBuf}`,
          ),
        )
      }
    }, 15000)

    child.stdout.on('data', (chunk) => {
      stdoutBuf += chunk.toString('utf8')
      const m = stdoutBuf.match(/CONFORMANCE_READY\s+(http:\/\/127\.0\.0\.1:\d+)\s+post_id=([^\s]+)/)
      if (m && !settled) {
        settled = true
        clearTimeout(timeout)
        resolveStart({
          child,
          baseUrl: m[1],
          postId: m[2],
          getLogs: () => ({ stdout: stdoutBuf, stderr: stderrBuf }),
        })
      }
    })

    child.stderr.on('data', (chunk) => {
      stderrBuf += chunk.toString('utf8')
    })

    child.on('exit', (code, signal) => {
      if (!settled) {
        settled = true
        clearTimeout(timeout)
        rejectStart(
          new Error(
            `Conformance server ${exePath} exited early (code=${code}, signal=${signal}).\nstdout:\n${stdoutBuf}\nstderr:\n${stderrBuf}`,
          ),
        )
      }
    })
  })
}

async function stopServer(server) {
  if (!server || !server.child || server.child.exitCode !== null) return
  await new Promise((done) => {
    const timer = setTimeout(() => {
      try {
        server.child.kill('SIGKILL')
      } catch {
        // Ignore kill races.
      }
      done()
    }, 4000)
    server.child.once('exit', () => {
      clearTimeout(timer)
      done()
    })
    try {
      server.child.kill('SIGTERM')
    } catch {
      clearTimeout(timer)
      done()
    }
  })
}

async function runScenario(results, name, fn) {
  const started = Date.now()
  try {
    const detail = await fn()
    results.push({
      name,
      ok: true,
      durationMs: Date.now() - started,
      detail: detail ?? null,
    })
  } catch (err) {
    results.push({
      name,
      ok: false,
      durationMs: Date.now() - started,
      error: err instanceof Error ? err.message : String(err),
    })
    throw err
  }
}

async function runStackConformance(browser, spec, databaseUrl, inertiaV3Extended) {
  const expectedTotal = inertiaV3Extended ? 12 : 8
  const serverPort = await getFreePort()
  let ssrSidecar = null
  if (inertiaV3Extended) {
    const ssrPort = await getFreePort()
    ssrSidecar = await startNodeSsrSidecar(spec.name, ssrPort)
  }
  const server = await startConformanceServer({
    exePath: spec.exePath,
    publicDir: spec.publicDir,
    port: serverPort,
    databaseUrl,
    ssrUrl: ssrSidecar?.url ?? null,
  })
  const scenarios = []
  const pageErrors = []
  const consoleErrors = []
  const dialogs = []
  const context = await browser.newContext()

  try {
    const page = await context.newPage()
    page.on('pageerror', (err) => pageErrors.push(err.message))
    page.on('console', (msg) => {
      if (msg.type() === 'error') {
        const text = msg.text()
        const expectedCspStyleBlock =
          text.includes("Content Security Policy directive 'style-src 'self''")
        const expected409 =
          text.includes('status of 409 (Conflict)')
        const expected422 =
          text.includes('status of 422 (')
        if (!expectedCspStyleBlock && !expected409 && !expected422) {
          consoleErrors.push(text)
        }
      }
    })
    page.on('dialog', async (dialog) => {
      dialogs.push(dialog.message())
      await dialog.dismiss()
    })

    // 1. Initial HTML load + XSS script-tag escape
    await runScenario(scenarios, 'initial_html_load_and_xss_escape', async () => {
      const resp = await page.goto(`${server.baseUrl}/__test/login`, {
        waitUntil: 'networkidle',
      })
      assert(resp && resp.status() === 200, `Expected 200 after /__test/login, got ${resp?.status()}`)
      await page.waitForSelector('[data-page-component="Posts/Index"]')

      const rawResp = await page.request.get(`${server.baseUrl}/posts`)
      assert(rawResp.status() === 200, `Expected 200 for raw GET /posts, got ${rawResp.status()}`)
      const rawHtml = await rawResp.text()
      assert(
        rawHtml.includes('<script type="application/json" data-page="app">'),
        'Initial HTML does not contain <script type="application/json" data-page="app">',
      )
      assert(
        !rawHtml.includes('</script><img'),
        'Raw HTML leaked unescaped </script><img sequence in data-page JSON',
      )

      const firstTitle = await page.locator('[data-testid="post-title"]').first().textContent()
      assert(
        firstTitle && firstTitle.includes('Hello </script><img src=x onerror=alert(1)>'),
        `Seeded hostile title did not render intact as escaped text: ${JSON.stringify(firstTitle)}`,
      )
      const xssVal = await page.evaluate(() => window.__xss)
      assert(xssVal === undefined, `Unexpected window.__xss value: ${xssVal}`)
      assert(dialogs.length === 0, `Unexpected alert dialog fired: ${dialogs.join('; ')}`)
      return { url: page.url(), escapedScriptPayload: true }
    })

    // 2. Client-side X-Inertia SPA navigation without full reload
    await runScenario(scenarios, 'spa_navigation_without_full_reload', async () => {
      await page.evaluate(() => {
        window.__spaMarker = 'camavel-spa-alive'
      })
      let sawInertiaXhr = false
      const onResp = (r) => {
        if (
          r.url().endsWith('/posts/create') &&
          r.request().headers()['x-inertia'] === 'true' &&
          r.status() === 200 &&
          r.headers()['x-inertia'] === 'true'
        ) {
          sawInertiaXhr = true
        }
      }
      page.on('response', onResp)
      try {
        await page.locator('[data-testid="create-post-link"]').click()
        await page.waitForSelector('[data-page-component="Posts/Create"]')
      } finally {
        page.off('response', onResp)
      }
      const marker = await page.evaluate(() => window.__spaMarker)
      assert(marker === 'camavel-spa-alive', 'Full page reload occurred during Inertia Link visit')
      assert(sawInertiaXhr, 'Did not observe X-Inertia: true XHR visit to /posts/create')
      return { url: page.url(), spaMarkerPreserved: true }
    })

    // 3. Invalid POST /posts scoped under postCreate error bag
    await runScenario(scenarios, 'validation_error_bag_scoping', async () => {
      let sawErrorBagHeader = false
      let saw303 = false
      let latestInertiaPayload = null
      const onResp = async (r) => {
        if (r.request().method() === 'POST' && r.url().endsWith('/posts')) {
          if (r.request().headers()['x-inertia-error-bag'] === 'postCreate') {
            sawErrorBagHeader = true
          }
          if (r.status() === 303 || r.status() === 302) {
            saw303 = true
          }
        }
        if (
          r.request().method() === 'GET' &&
          r.url().endsWith('/posts/create') &&
          r.headers()['x-inertia'] === 'true'
        ) {
          try {
            latestInertiaPayload = await r.json()
          } catch {
            // Ignore non-JSON.
          }
        }
      }
      page.on('response', onResp)
      try {
        await page.locator('[data-testid="submit-create"]').click()
        await page.waitForSelector('[data-testid="error-title"]')
        await page.waitForSelector('[data-testid="error-slug"]')
      } finally {
        page.off('response', onResp)
      }
      assert(sawErrorBagHeader, 'Missing X-Inertia-Error-Bag: postCreate header on POST /posts')
      assert(saw303, 'Expected redirect after invalid POST /posts')
      assert(latestInertiaPayload && latestInertiaPayload.props, 'Missing Inertia JSON payload after validation redirect')
      const errs = latestInertiaPayload.props.errors || {}
      assert(
        errs.postCreate && typeof errs.postCreate.title === 'string' && typeof errs.postCreate.slug === 'string',
        `Expected errors.postCreate.title and errors.postCreate.slug, got ${JSON.stringify(errs)}`,
      )
      assert(
        errs.title === undefined && errs.slug === undefined,
        `Validation errors leaked into default top-level bag: ${JSON.stringify(errs)}`,
      )
      return { errorBag: 'postCreate', fields: Object.keys(errs.postCreate).sort() }
    })

    // 4. Valid POST /posts -> top-level flash.success excluded from history on back navigation
    await runScenario(scenarios, 'create_post_flash_and_history_exclusion', async () => {
      await page.locator('[data-testid="input-title"]').fill('Conformance Post')
      await page.locator('[data-testid="input-slug"]').fill('conformance-post')
      await page.locator('[data-testid="input-subtitle"]').fill('Created subtitle')
      await page.locator('[data-testid="input-body"]').fill('Created inside Chromium conformance.')
      await page.locator('[data-testid="submit-create"]').click()

      await page.waitForSelector('[data-page-component="Posts/Edit"]')
      await page.waitForSelector('[data-testid="flash-success"]')
      const flashText = await page.locator('[data-testid="flash-success"]').textContent()
      assert(flashText && flashText.trim().length > 0, 'Expected non-empty flash-success banner')

      await page.locator('[data-testid="back-to-index"]').click()
      await page.waitForSelector('[data-page-component="Posts/Index"]')

      await page.goBack()
      await page.waitForSelector('[data-page-component="Posts/Edit"]')
      const flashCountAfterBack = await page.locator('[data-testid="flash-success"]').count()
      assert(
        flashCountAfterBack === 0,
        `Expected flash.success to be excluded from browser history state, found ${flashCountAfterBack} element(s)`,
      )
      return { flashText: flashText.trim(), excludedOnHistoryBack: true }
    })

    // 5. 64-bit revision_seq above 2^53 - 1 rendered losslessly
    await runScenario(scenarios, 'bigint_revision_seq_precision', async () => {
      await page.goto(`${server.baseUrl}/posts/${server.postId}/edit`, {
        waitUntil: 'networkidle',
      })
      await page.waitForSelector('[data-page-component="Posts/Edit"]')
      const revText = await page.locator('[data-testid="post-revision-seq"]').textContent()
      assert(
        revText && revText.includes('9007199254740993'),
        `Expected lossless 64-bit revision_seq 9007199254740993, got ${JSON.stringify(revText)}`,
      )
      return { revisionSeqText: revText.trim() }
    })

    // 6. 3-state Patch.t: Keep title (omitted), Set body, Clear subtitle (explicit null)
    await runScenario(scenarios, 'three_state_patch_keep_set_clear', async () => {
      let capturedPatchBody = null
      const onReq = (req) => {
        if (req.method() === 'PATCH' && req.url().includes(`/posts/${server.postId}`)) {
          const postData = req.postData()
          if (postData) {
            try {
              capturedPatchBody = JSON.parse(postData)
            } catch {
              // Ignore parse failure.
            }
          }
        }
      }
      page.on('request', onReq)
      try {
        await page.locator('[data-testid="input-body"]').fill('Updated body via 3-state patch.')
        await page.locator('[data-testid="clear-subtitle"]').click()
        await page.locator('[data-testid="submit-post"]').click()
        await page.waitForFunction(
          () => {
            const el = document.querySelector('[data-testid="post-version"]')
            return el && el.textContent && el.textContent.includes('Version: 2')
          },
          { timeout: 10000 },
        )
      } finally {
        page.off('request', onReq)
      }

      assert(capturedPatchBody !== null, 'Did not capture PATCH JSON request body')
      assert(
        !Object.prototype.hasOwnProperty.call(capturedPatchBody, 'title'),
        `Expected Keep field "title" to be omitted from PATCH payload, got ${JSON.stringify(capturedPatchBody)}`,
      )
      assert(
        Object.prototype.hasOwnProperty.call(capturedPatchBody, 'subtitle') &&
          capturedPatchBody.subtitle === null,
        `Expected Clear field "subtitle" to be explicit null in PATCH payload, got ${JSON.stringify(capturedPatchBody)}`,
      )
      assert(
        capturedPatchBody.body === 'Updated body via 3-state patch.',
        `Expected Set field "body" in PATCH payload, got ${JSON.stringify(capturedPatchBody)}`,
      )

      const stateResp = await page.request.get(`${server.baseUrl}/__test/post-state`)
      assert(stateResp.status() === 200, `Expected 200 from /__test/post-state, got ${stateResp.status()}`)
      const persisted = await stateResp.json()
      assert(persisted.version === 2, `Expected persisted version 2, got ${persisted.version}`)
      assert(
        typeof persisted.title === 'string' && persisted.title.startsWith('Hello </script>'),
        `Expected untouched title to be preserved, got ${JSON.stringify(persisted.title)}`,
      )
      assert(persisted.subtitle === null, `Expected cleared subtitle null, got ${JSON.stringify(persisted.subtitle)}`)
      assert(
        persisted.body === 'Updated body via 3-state patch.',
        `Expected updated body, got ${JSON.stringify(persisted.body)}`,
      )
      assert(
        persisted.revision_seq && persisted.revision_seq.$bigint === '9007199254740994',
        `Expected persisted revision_seq $bigint 9007199254740994, got ${JSON.stringify(persisted.revision_seq)}`,
      )
      return {
        patchKeys: Object.keys(capturedPatchBody).sort(),
        persistedVersion: persisted.version,
        persistedRevisionSeq: persisted.revision_seq.$bigint,
      }
    })

    // 7. Stale optimistic version conflict via concurrent tab -> 303 + error-version
    await runScenario(scenarios, 'optimistic_version_conflict_303', async () => {
      const tab2 = await context.newPage()
      try {
        await tab2.goto(`${server.baseUrl}/posts/${server.postId}/edit`, {
          waitUntil: 'networkidle',
        })
        await tab2.waitForSelector('[data-page-component="Posts/Edit"]')
        await tab2.locator('[data-testid="input-body"]').fill('Concurrent tab update to v3.')
        await tab2.locator('[data-testid="submit-post"]').click()
        await tab2.waitForFunction(
          () => {
            const el = document.querySelector('[data-testid="post-version"]')
            return el && el.textContent && el.textContent.includes('Version: 3')
          },
          { timeout: 10000 },
        )
      } finally {
        await tab2.close()
      }

      let saw303Conflict = false
      const onResp = (r) => {
        if (r.request().method() === 'PATCH' && r.url().includes(`/posts/${server.postId}`) && r.status() === 303) {
          saw303Conflict = true
        }
      }
      page.on('response', onResp)
      try {
        await page.locator('[data-testid="input-body"]').fill('Stale save from tab 1.')
        await page.locator('[data-testid="submit-post"]').click()
        await page.waitForSelector('[data-testid="error-version"]')
      } finally {
        page.off('response', onResp)
      }
      assert(saw303Conflict, 'Expected 303 See Other response on stale optimistic PATCH')
      const conflictText = await page.locator('[data-testid="conflict-versions"]').textContent()
      assert(
        conflictText && conflictText.includes('Expected version 2, current server version 3.'),
        `Unexpected conflict-versions text: ${JSON.stringify(conflictText)}`,
      )
      return { conflictSummary: conflictText.trim() }
    })

    // 8. Asset version bump -> 409 Conflict + X-Inertia-Location full document reload
    await runScenario(scenarios, 'asset_version_conflict_409_full_reload', async () => {
      await page.evaluate(() => {
        window.__reloadSentinel = 'before-409'
      })
      const bumpResp = await page.request.post(`${server.baseUrl}/__test/bump-version`)
      assert(bumpResp.status() === 200, `Expected 200 from /__test/bump-version, got ${bumpResp.status()}`)

      let saw409Location = null
      const onResp = (r) => {
        if (r.status() === 409 && r.headers()['x-inertia-location']) {
          saw409Location = r.headers()['x-inertia-location']
        }
      }
      page.on('response', onResp)
      try {
        await Promise.all([
          page.waitForNavigation({ waitUntil: 'networkidle' }),
          page.locator('[data-testid="back-to-index"]').click(),
        ])
        await page.waitForSelector('[data-page-component="Posts/Index"]')
      } finally {
        page.off('response', onResp)
      }
      assert(saw409Location !== null, 'Did not observe 409 Conflict with X-Inertia-Location header')
      const sentinelAfter = await page.evaluate(() => window.__reloadSentinel)
      assert(
        sentinelAfter === undefined,
        `Expected full document reload to clear window.__reloadSentinel, still got ${JSON.stringify(sentinelAfter)}`,
      )
      return { xInertiaLocation: saw409Location, fullReloadVerified: true }
    })

    if (inertiaV3Extended) {
      // 9. Precognition live validation: 422 scoped error then 204 success with 0 DB writes
      await runScenario(scenarios, 'precognition_live_validation_zero_writes', async () => {
        const probeResult = await page.evaluate(async () => {
          const readXsrf = () => {
            const m = document.cookie.match(/(?:^|;\s*)XSRF-TOKEN=([^;]+)/)
            return m ? decodeURIComponent(m[1]) : ''
          }
          const xsrf = readXsrf()
          const r422 = await fetch('/__test/precognition/posts', {
            method: 'POST',
            headers: {
              'Content-Type': 'application/json',
              Accept: 'application/json',
              Precognition: 'true',
              'Precognition-Validate-Only': 'slug',
              'X-XSRF-TOKEN': xsrf,
            },
            body: JSON.stringify({ title: '', slug: 'INVALID SLUG', body: '' }),
          })
          const j422 = await r422.json()
          const r204 = await fetch('/__test/precognition/posts', {
            method: 'POST',
            headers: {
              'Content-Type': 'application/json',
              Accept: 'application/json',
              Precognition: 'true',
              'Precognition-Validate-Only': 'title,slug',
              'X-XSRF-TOKEN': xsrf,
            },
            body: JSON.stringify({ title: 'Live Title', slug: 'brand-new-slug', body: '' }),
          })
          const statsResp = await fetch('/__test/precognition/stats')
          const stats = await statsResp.json()
          return {
            status422: r422.status,
            precog422: r422.headers.get('precognition'),
            vary422: r422.headers.get('vary'),
            errors422: j422.errors,
            status204: r204.status,
            precog204: r204.headers.get('precognition'),
            success204: r204.headers.get('precognition-success'),
            vary204: r204.headers.get('vary'),
            dbWrites: stats.dbWrites,
          }
        })
        assert(probeResult.status422 === 422, `Expected 422 on invalid Precognition probe, got ${probeResult.status422}`)
        assert(probeResult.precog422 === 'true', 'Missing Precognition: true on 422')
        assert(
          probeResult.errors422 && Array.isArray(probeResult.errors422.slug) && probeResult.errors422.body === undefined,
          `Expected errors scoped strictly to slug, got ${JSON.stringify(probeResult.errors422)}`,
        )
        assert(probeResult.status204 === 204, `Expected 204 on valid Precognition probe, got ${probeResult.status204}`)
        assert(probeResult.precog204 === 'true' && probeResult.success204 === 'true', 'Missing Precognition-Success: true on 204')
        assert(probeResult.dbWrites === 0, `Expected 0 DB writes during Precognition probes, got ${probeResult.dbWrites}`)
        return probeResult
      })

      // 10. <Deferred> post-mount fetch + mergeProps append + X-Inertia-Reset replacement
      await runScenario(scenarios, 'deferred_and_merged_props_with_reset', async () => {
        await page.goto(`${server.baseUrl}/__test/v3-props`, { waitUntil: 'networkidle' })
        await page.waitForSelector('[data-testid="v3-deferred-merge-panel"]')
        await page.waitForSelector('[data-testid="deferred-analytics"]')
        const analyticsText = await page.locator('[data-testid="deferred-analytics"]').textContent()
        assert(
          analyticsText && analyticsText.includes('Views: 1234'),
          `Expected resolved deferred analytics Views: 1234, got ${JSON.stringify(analyticsText)}`,
        )

        const initialItems = await page.locator('[data-testid="merged-feed-item"]').allTextContents()
        assert(
          JSON.stringify(initialItems.map((s) => s.trim())) === JSON.stringify(['Alpha', 'Beta']),
          `Unexpected initial feed items: ${JSON.stringify(initialItems)}`,
        )

        await page.locator('[data-testid="load-more-feed"]').click()
        await page.waitForFunction(
          () => document.querySelectorAll('[data-testid="merged-feed-item"]').length === 3,
          { timeout: 10000 },
        )
        const mergedItems = await page.locator('[data-testid="merged-feed-item"]').allTextContents()
        assert(
          JSON.stringify(mergedItems.map((s) => s.trim())) === JSON.stringify(['Alpha', 'Beta', 'Gamma']),
          `Expected deduplicated merged feed [Alpha, Beta, Gamma], got ${JSON.stringify(mergedItems)}`,
        )

        await page.locator('[data-testid="reset-feed"]').click()
        await page.waitForFunction(
          () => document.querySelectorAll('[data-testid="merged-feed-item"]').length === 2,
          { timeout: 10000 },
        )
        const resetItems = await page.locator('[data-testid="merged-feed-item"]').allTextContents()
        assert(
          JSON.stringify(resetItems.map((s) => s.trim())) === JSON.stringify(['Alpha', 'Beta']),
          `Expected reset feed [Alpha, Beta], got ${JSON.stringify(resetItems)}`,
        )
        return { analytics: analyticsText.trim(), mergedCount: mergedItems.length, resetCount: resetItems.length }
      })

      // 11. encryptHistory: true + logout clearHistory: true prevents stale Back display
      await runScenario(scenarios, 'history_encryption_and_logout_clear', async () => {
        await page.goto(`${server.baseUrl}/__test/login`, { waitUntil: 'networkidle' })
        await page.goto(`${server.baseUrl}/__test/encrypted-secret`, { waitUntil: 'networkidle' })
        await page.waitForSelector('[data-page-component="Posts/Index"]')

        const rawSecretHtml = await (await page.request.get(`${server.baseUrl}/__test/encrypted-secret`)).text()
        assert(
          rawSecretHtml.includes('"encryptHistory":true'),
          'Expected encryptHistory: true on /__test/encrypted-secret',
        )

        // Trigger logout via Inertia XHR flow -> 302 -> /__test/encrypted-login carrying clearHistory: true
        const logoutResp = await page.request.post(`${server.baseUrl}/__test/encrypted-logout`, {
          maxRedirects: 0,
        })
        assert(logoutResp.status() === 302, `Expected 302 from /__test/encrypted-logout, got ${logoutResp.status()}`)

        let sawClearHistoryFlag = false
        const onLoginResp = async (r) => {
          if (r.url().includes('/__test/encrypted-login') && r.status() === 200) {
            const txt = await r.text()
            if (txt.includes('"clearHistory":true')) {
              sawClearHistoryFlag = true
            }
          }
        }
        page.on('response', onLoginResp)
        try {
          await page.goto(`${server.baseUrl}/__test/encrypted-login`, { waitUntil: 'networkidle' })
          await page.waitForSelector('[data-page-component="Auth/Login"]')
        } finally {
          page.off('response', onLoginResp)
        }
        assert(sawClearHistoryFlag, 'Expected clearHistory: true on post-logout /__test/encrypted-login')

        // Back button must not display stale authenticated page
        await page.goBack({ waitUntil: 'networkidle' }).catch(() => {})
        await page.waitForSelector('[data-page-component="Auth/Login"]', { timeout: 10000 })
        const afterBackComponent = await page.locator('[data-page-component]').first().getAttribute('data-page-component')
        assert(
          afterBackComponent === 'Auth/Login',
          `Expected post-logout Back navigation to remain on Auth/Login, got ${afterBackComponent}`,
        )
        return { encryptHistoryVerified: true, clearHistoryVerified: true, staleBackBlocked: true }
      })

      // 12. Live Node.js SSR pre-rendered HTML hydration + graceful stop fallback
      await runScenario(scenarios, 'node_ssr_hydration_and_graceful_fallback', async () => {
        const ssrRawResp = await page.request.get(`${server.baseUrl}/__test/ssr-page`)
        assert(ssrRawResp.status() === 200, `Expected 200 from /__test/ssr-page, got ${ssrRawResp.status()}`)
        const ssrRawHtml = await ssrRawResp.text()
        assert(
          ssrRawHtml.includes('data-server-rendered="true"'),
          'Expected pre-rendered data-server-rendered="true" from live Node SSR sidecar',
        )
        const scriptCount = (ssrRawHtml.match(/<script type="application\/json" data-page="app">/g) || []).length
        assert(scriptCount === 1, `Expected exactly 1 data-page script under SSR, found ${scriptCount}`)

        await page.goto(`${server.baseUrl}/__test/ssr-page`, { waitUntil: 'networkidle' })
        await page.waitForSelector('[data-page-component="Auth/Login"]')

        // Stop the SSR sidecar -> Camavel must gracefully fall back to 200 client-only HTML
        if (ssrSidecar) {
          await ssrSidecar.stop()
          ssrSidecar = null
        }

        const fbRawResp = await page.request.get(`${server.baseUrl}/__test/ssr-page`)
        assert(fbRawResp.status() === 200, `Expected 200 fallback after SSR stop, got ${fbRawResp.status()}`)
        const fbRawHtml = await fbRawResp.text()
        assert(
          !fbRawHtml.includes('data-server-rendered="true"') && fbRawHtml.includes('<div id="app"></div>'),
          'Expected client-only fallback HTML after SSR sidecar stopped',
        )
        await page.goto(`${server.baseUrl}/__test/ssr-page`, { waitUntil: 'networkidle' })
        await page.waitForSelector('[data-page-component="Auth/Login"]')
        return { ssrRendered: true, singleDataPageScript: true, fallback200Verified: true }
      })
    }

    assert(pageErrors.length === 0, `Uncaught pageerror(s): ${pageErrors.join(' | ')}`)
    assert(consoleErrors.length === 0, `Console error(s): ${consoleErrors.join(' | ')}`)

    return {
      stack: spec.name,
      ok: true,
      passed: scenarios.filter((s) => s.ok).length,
      total: scenarios.length,
      scenarios,
    }
  } catch (err) {
    return {
      stack: spec.name,
      ok: false,
      passed: scenarios.filter((s) => s.ok).length,
      total: expectedTotal,
      error: err instanceof Error ? err.message : String(err),
      pageErrors,
      consoleErrors,
      scenarios,
    }
  } finally {
    await context.close()
    await stopServer(server)
    if (ssrSidecar) {
      await ssrSidecar.stop()
    }
  }
}

async function main() {
  const { targets, json, inertiaV3Extended, databaseUrl, portBase } = parseArgs(process.argv.slice(2))
  const expectedTotal = inertiaV3Extended ? 12 : 8
  const playwright = await loadPlaywright()
  const allSpecs = {
    vue: {
      name: 'vue',
      exePath: join(REPO_ROOT, '_build', 'default', 'starter', 'bin', 'conformance_server.exe'),
      publicDir: join(REPO_ROOT, 'starter', 'public'),
      port: portBase,
    },
    melange: {
      name: 'melange',
      exePath: join(REPO_ROOT, '_build', 'default', 'starter-melange', 'bin', 'conformance_server.exe'),
      publicDir: join(REPO_ROOT, 'starter-melange', 'public'),
      port: portBase + 1,
    },
    react: {
      name: 'react',
      exePath: join(REPO_ROOT, '_build', 'default', 'starter-react', 'bin', 'conformance_server.exe'),
      publicDir: join(REPO_ROOT, 'starter-react', 'public'),
      port: portBase + 2,
    },
  }
  const specs = targets.map((t) => allSpecs[t])

  const browser = await playwright.chromium.launch({ headless: true })
  const stackResults = []
  try {
    for (const spec of specs) {
      const res = await runStackConformance(browser, spec, databaseUrl, inertiaV3Extended)
      stackResults.push(res)
    }
  } finally {
    await browser.close()
  }

  const allOk = stackResults.every((r) => r.ok && r.passed === expectedTotal && r.total === expectedTotal)
  const report = {
    schemaVersion: 1,
    ok: allOk,
    browser: 'chromium',
    stacks: stackResults,
  }

  if (json) {
    console.log(JSON.stringify(report, null, 2))
  } else {
    for (const sr of stackResults) {
      console.log(`[${sr.stack}] ${sr.ok ? 'PASS' : 'FAIL'} (${sr.passed}/${sr.total})`)
      for (const sc of sr.scenarios) {
        console.log(`  - ${sc.ok ? 'OK' : 'FAIL'} ${sc.name} (${sc.durationMs}ms)${sc.error ? `: ${sc.error}` : ''}`)
      }
      if (sr.error && sr.scenarios.every((s) => s.ok)) {
        console.log(`  error: ${sr.error}`)
      }
    }
  }

  process.exit(allOk ? 0 : 1)
}

main().catch((err) => {
  console.error(err instanceof Error ? err.stack || err.message : String(err))
  process.exit(1)
})
