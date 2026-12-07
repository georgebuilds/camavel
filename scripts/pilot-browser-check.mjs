#!/usr/bin/env node
// MIT License. Headless Chromium verification for external Camavel pilots
// (helpdesk Vue 3 + TypeScript and changelog Melange + reason-react).

import { execFileSync, spawn } from 'node:child_process'
import { cpSync, existsSync, mkdtempSync, rmSync } from 'node:fs'
import { createRequire } from 'node:module'
import { createServer } from 'node:net'
import { tmpdir } from 'node:os'
import { dirname, join, resolve } from 'node:path'
import { fileURLToPath, pathToFileURL } from 'node:url'

const SCRIPTS_DIR = dirname(fileURLToPath(import.meta.url))
const REPO_ROOT = resolve(SCRIPTS_DIR, '..')

function parseArgs(argv) {
  let pilot = ''
  let appDir = null
  let port = 0
  let json = false
  for (let i = 0; i < argv.length; i += 1) {
    const arg = argv[i]
    if (arg === '--pilot' && argv[i + 1]) {
      pilot = argv[i + 1]
      i += 1
    } else if (arg.startsWith('--pilot=')) {
      pilot = arg.slice('--pilot='.length)
    } else if (arg === '--app-dir' && argv[i + 1]) {
      appDir = resolve(argv[i + 1])
      i += 1
    } else if (arg.startsWith('--app-dir=')) {
      appDir = resolve(arg.slice('--app-dir='.length))
    } else if (arg === '--port' && argv[i + 1]) {
      port = Number.parseInt(argv[i + 1], 10)
      i += 1
    } else if (arg.startsWith('--port=')) {
      port = Number.parseInt(arg.slice('--port='.length), 10)
    } else if (arg === '--json') {
      json = true
    } else if (arg === '--help' || arg === '-h') {
      console.log(
        'Usage: node scripts/pilot-browser-check.mjs --pilot helpdesk|changelog [--app-dir <dir>] [--port <n>] [--json]',
      )
      process.exit(0)
    } else {
      throw new Error(`Unknown argument: ${arg}`)
    }
  }
  if (pilot !== 'helpdesk' && pilot !== 'changelog') {
    throw new Error(
      `Missing or unsupported --pilot value ${JSON.stringify(pilot)} (expected helpdesk or changelog)`,
    )
  }
  return { pilot, appDir, port, json }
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

function findFreePort() {
  return new Promise((resolvePort, rejectPort) => {
    const srv = createServer()
    srv.unref()
    srv.on('error', rejectPort)
    srv.listen(0, '127.0.0.1', () => {
      const addr = srv.address()
      const chosen = typeof addr === 'object' && addr ? addr.port : 0
      srv.close((err) => {
        if (err) {
          rejectPort(err)
        } else {
          resolvePort(chosen)
        }
      })
    })
  })
}

function runSync(cmd, args, cwd, extraEnv = {}) {
  return execFileSync(cmd, args, {
    cwd,
    env: { ...process.env, OCAML_COLOR: 'never', ...extraEnv },
    encoding: 'utf8',
    stdio: ['ignore', 'pipe', 'pipe'],
  })
}

function findCamavelExe() {
  const built = join(REPO_ROOT, '_build/default/packages/camavel_cli/bin/main.exe')
  if (existsSync(built)) {
    return built
  }
  runSync('dune', ['build', 'packages/camavel_cli/bin/main.exe'], REPO_ROOT)
  assert(existsSync(built), `Expected camavel CLI binary at ${built}`)
  return built
}

function materializePilotApp(pilot) {
  const camavelExe = findCamavelExe()
  const tempRoot = mkdtempSync(join(tmpdir(), `camavel-browser-${pilot}-`))
  const appDir = join(tempRoot, pilot)
  const newArgs = ['new', appDir, '--db', 'sqlite', '--framework-path', REPO_ROOT, '--json']
  if (pilot === 'changelog') {
    newArgs.splice(2, 0, '--melange')
  }
  runSync(camavelExe, newArgs, REPO_ROOT)
  const overlayDir = join(
    REPO_ROOT,
    'pilots',
    pilot === 'helpdesk' ? 'helpdesk-vue' : 'changelog-melange',
    'overlay',
  )
  cpSync(overlayDir, appDir, { recursive: true, force: true })
  runSync('dune', ['build', '@all', '@melange'], appDir)
  if (pilot === 'helpdesk') {
    runSync(camavelExe, ['contract:generate', '--json'], appDir)
  }
  runSync(camavelExe, ['migrate', '--json'], appDir)
  runSync('npm', ['ci', '--no-audit', '--no-fund'], appDir)
  if (pilot === 'helpdesk') {
    runSync('npm', ['run', 'typecheck'], appDir)
  }
  runSync('npm', ['run', 'build'], appDir)
  return { tempRoot, appDir }
}

function seedPilotDatabase(appDir) {
  const exePath = join(appDir, '_build/default/bin/main.exe')
  assert(existsSync(exePath), `Missing pilot executable: ${exePath}`)
  const out = runSync(exePath, ['--pilot-seed'], appDir)
  const lines = out
    .split('\n')
    .map((line) => line.trim())
    .filter(Boolean)
  const last = lines[lines.length - 1]
  return JSON.parse(last)
}

async function waitForHealthz(baseUrl, timeoutMs, getLogs) {
  const deadline = Date.now() + timeoutMs
  let lastErr = null
  while (Date.now() < deadline) {
    try {
      const res = await fetch(`${baseUrl}/healthz`)
      if (res.status === 200) {
        return
      }
      lastErr = `HTTP ${res.status}`
    } catch (err) {
      lastErr = String(err)
    }
    await new Promise((r) => setTimeout(r, 100))
  }
  throw new Error(`Timed out waiting for ${baseUrl}/healthz (${lastErr}).\n${getLogs()}`)
}

async function startPilotServer(appDir, port, extraEnv = {}) {
  const exePath = join(appDir, '_build/default/bin/main.exe')
  assert(existsSync(exePath), `Missing pilot executable: ${exePath}`)
  const manifestPath = join(appDir, 'public/build/.vite/manifest.json')
  assert(existsSync(manifestPath), `Missing built Vite manifest: ${manifestPath}`)

  const baseUrl = `http://127.0.0.1:${port}`
  let stdoutBuf = ''
  let stderrBuf = ''
  const child = spawn(exePath, [], {
    cwd: appDir,
    env: {
      ...process.env,
      APP_ENV: 'development',
      HOST: '127.0.0.1',
      PORT: String(port),
      APP_URL: baseUrl,
      PUBLIC_DIR: join(appDir, 'public'),
      ...extraEnv,
    },
    stdio: ['ignore', 'pipe', 'pipe'],
  })

  child.stdout.on('data', (chunk) => {
    stdoutBuf += chunk.toString()
  })
  child.stderr.on('data', (chunk) => {
    stderrBuf += chunk.toString()
  })

  const getLogs = () => `stdout:\n${stdoutBuf}\nstderr:\n${stderrBuf}`

  try {
    await waitForHealthz(baseUrl, 15000, getLogs)
  } catch (err) {
    child.kill('SIGTERM')
    throw err
  }

  return { child, baseUrl, getLogs }
}

async function stopServer(child) {
  if (!child || child.killed || child.exitCode !== null) {
    return
  }
  await new Promise((resolveStop) => {
    const timer = setTimeout(() => {
      try {
        child.kill('SIGKILL')
      } catch {
        // Ignore already-exited child.
      }
      resolveStop()
    }, 5000)
    child.once('exit', () => {
      clearTimeout(timer)
      resolveStop()
    })
    child.kill('SIGTERM')
  })
}

async function runScenario(scenarios, name, fn) {
  const t0 = performance.now()
  await fn()
  const durationMs = Math.round((performance.now() - t0) * 100) / 100
  scenarios.push({ name, ok: true, durationMs })
}

// Valid 1x1 transparent PNG bytes.
const SAMPLE_PNG_BYTES = Buffer.from(
  '89504e470d0a1a0a0000000d49484452000000010000000108060000001f15c4890000000d49444154789c6360000000020001e221bc330000000049454e44ae426082',
  'hex',
)

async function runHelpdeskScenarios(browser, baseUrl, seed) {
  const scenarios = []
  const consoleErrors = []
  const pageErrors = []
  const context = await browser.newContext()
  const page = await context.newPage()
  page.on('console', (msg) => {
    if (msg.type() === 'error') {
      const text = msg.text()
      if (
        !text.includes("Content Security Policy directive 'style-src 'self''") &&
        !text.includes('status of 409 (Conflict)')
      ) {
        consoleErrors.push(text)
      }
    }
  })
  page.on('pageerror', (err) => {
    pageErrors.push(String(err))
  })

  try {
    await runScenario(scenarios, 'login_and_index_bigint', async () => {
      const res = await page.goto(`${baseUrl}/tickets`, { waitUntil: 'networkidle' })
      assert(res && res.status() === 200, `Expected 200 on login redirect, got ${res?.status()}`)
      await page.waitForSelector('[data-page-component="Auth/Login"]')
      await page.fill('[data-testid="input-email"]', seed.leadEmail)
      await page.fill('[data-testid="input-password"]', seed.leadPassword)
      await page.click('[data-testid="submit-login"]')
      await page.waitForSelector('[data-page-component="Tickets/Index"]')
      const teamText = await page.textContent('[data-testid="team-name"]')
      assert(teamText && teamText.includes('Team Alpha'), `Unexpected team name: ${teamText}`)
      const bodyText = await page.textContent('[data-testid="tickets-list"]')
      assert(
        bodyText && bodyText.includes('TLS handshake timeout on EU edge'),
        'Expected seeded ticket in Tickets/Index',
      )
      const seqText = await page.textContent('[data-testid="ticket-escalation-seq"]')
      assert(
        seqText && seqText.trim() === '9007199254740993',
        `Expected lossless 64-bit escalation_seq 9007199254740993, got ${seqText}`,
      )
    })

    await runScenario(scenarios, 'spa_navigation_create', async () => {
      await page.evaluate(() => {
        window.__spaMarker = 'helpdesk-spa-v1'
      })
      let sawInertiaReq = false
      const onReq = (req) => {
        if (req.url().endsWith('/tickets/create') && req.headers()['x-inertia'] === 'true') {
          sawInertiaReq = true
        }
      }
      page.on('request', onReq)
      await page.click('[data-testid="create-ticket-link"]')
      await page.waitForSelector('[data-page-component="Tickets/Create"]')
      page.off('request', onReq)
      assert(sawInertiaReq, 'Expected X-Inertia: true request to /tickets/create')
      const marker = await page.evaluate(() => window.__spaMarker)
      assert(marker === 'helpdesk-spa-v1', `Expected SPA marker preserved, got ${marker}`)
    })

    const createdSubject = 'Webhook signature verification timeout'
    await runScenario(scenarios, 'validation_and_create', async () => {
      await page.click('[data-testid="submit-ticket"]')
      await page.waitForSelector('[data-testid="error-subject"]')
      await page.waitForSelector('[data-testid="error-description"]')
      await page.fill('[data-testid="input-subject"]', createdSubject)
      await page.fill(
        '[data-testid="input-description"]',
        'Customer webhook retries hit timeout under burst load.',
      )
      await page.selectOption('[data-testid="input-priority"]', 'urgent')
      await page.fill('[data-testid="input-sla-due-at"]', '2026-12-31T23:59:59Z')
      await page.click('[data-testid="submit-ticket"]')
      await page.waitForSelector('[data-page-component="Tickets/Show"]')
      const heading = await page.textContent('[data-testid="ticket-subject"]')
      assert(heading && heading.trim() === createdSubject, `Unexpected ticket subject: ${heading}`)
      const verText = await page.textContent('[data-testid="ticket-version"]')
      assert(verText && verText.includes('1'), `Expected initial version 1, got ${verText}`)
      const marker = await page.evaluate(() => window.__spaMarker)
      assert(marker === 'helpdesk-spa-v1', 'Expected SPA marker preserved after create')
    })

    await runScenario(scenarios, 'patch_three_state_triage', async () => {
      const capturedBodies = []
      const onReq = (req) => {
        if (req.method() === 'PATCH' && req.url().includes('/tickets/')) {
          capturedBodies.push(JSON.parse(req.postData() || '{}'))
        }
      }
      page.on('request', onReq)

      // Step 1: Set status=triaged and assign agent; leave priority & resolution_summary untouched.
      await page.selectOption('[data-testid="select-status"]', 'triaged')
      await page.selectOption('[data-testid="select-assignee"]', seed.agentId)
      await page.click('[data-testid="submit-triage"]')
      await page.waitForFunction(() => {
        const el = document.querySelector('[data-testid="ticket-version"]')
        return Boolean(el && el.textContent && el.textContent.includes('2'))
      })
      assert(capturedBodies.length === 1, `Expected 1 PATCH request, got ${capturedBodies.length}`)
      assert(capturedBodies[0].status === 'triaged', 'Expected status=triaged in PATCH')
      assert(capturedBodies[0].assignee_id === seed.agentId, 'Expected assignee_id in PATCH')
      assert(!('priority' in capturedBodies[0]), 'Expected untouched priority omitted from PATCH')
      assert(
        !('resolution_summary' in capturedBodies[0]),
        'Expected untouched resolution_summary omitted from PATCH',
      )
      const assignedText = await page.textContent('[data-testid="ticket-assignee"]')
      assert(
        assignedText && assignedText.includes(seed.agentEmail),
        `Expected assignee ${seed.agentEmail}, got ${assignedText}`,
      )

      // Step 2: Clear assignee using 3-state Patch.Clear (explicit null, other fields omitted).
      await page.click('[data-testid="clear-assignee"]')
      await page.click('[data-testid="submit-triage"]')
      await page.waitForFunction(() => {
        const el = document.querySelector('[data-testid="ticket-version"]')
        return Boolean(el && el.textContent && el.textContent.includes('3'))
      })
      page.off('request', onReq)

      assert(capturedBodies.length === 2, `Expected 2 PATCH requests, got ${capturedBodies.length}`)
      assert(
        capturedBodies[1].assignee_id === null,
        `Expected explicit assignee_id: null in clear PATCH, got ${JSON.stringify(capturedBodies[1])}`,
      )
      assert(!('status' in capturedBodies[1]), 'Expected untouched status omitted from clear PATCH')
      assert(
        !('priority' in capturedBodies[1]),
        'Expected untouched priority omitted from clear PATCH',
      )
      const clearedText = await page.textContent('[data-testid="ticket-assignee"]')
      assert(
        clearedText && clearedText.includes('Unassigned'),
        `Expected Unassigned after Patch.Clear, got ${clearedText}`,
      )
    })

    await runScenario(scenarios, 'streaming_attachment_upload', async () => {
      await page.setInputFiles('[data-testid="input-evidence-file"]', {
        name: 'evidence.png',
        mimeType: 'image/png',
        buffer: SAMPLE_PNG_BYTES,
      })
      await page.click('[data-testid="submit-evidence"]')
      await page.waitForSelector('[data-testid="attachments-list"]')
      const fileText = await page.textContent('[data-testid="attachment-filename"]')
      assert(fileText && fileText.trim() === 'evidence.png', `Unexpected filename: ${fileText}`)
      const downloadHref = await page.getAttribute('[data-testid="attachment-download"]', 'href')
      assert(downloadHref && downloadHref.length > 0, 'Missing attachment download href')
      const downloadUrl = downloadHref.startsWith('http')
        ? downloadHref
        : `${baseUrl}${downloadHref}`
      const dlRes = await page.request.get(downloadUrl)
      assert(dlRes.status() === 200, `Expected 200 on attachment download, got ${dlRes.status()}`)
      const nosniff = dlRes.headers()['x-content-type-options']
      assert(nosniff === 'nosniff', `Expected X-Content-Type-Options: nosniff, got ${nosniff}`)
      const contentType = dlRes.headers()['content-type'] || ''
      assert(contentType.startsWith('image/png'), `Expected image/png MIME, got ${contentType}`)
      const bodyBuf = await dlRes.body()
      assert(bodyBuf.equals(SAMPLE_PNG_BYTES), 'Downloaded attachment bytes do not match uploaded PNG')
    })

    await runScenario(scenarios, 'inertia_return_and_zero_errors', async () => {
      await page.click('[data-testid="back-to-tickets"]')
      await page.waitForSelector('[data-page-component="Tickets/Index"]')
      const listText = await page.textContent('[data-testid="tickets-list"]')
      assert(
        listText && listText.includes(createdSubject),
        'Expected newly created ticket listed on Tickets/Index',
      )
      const marker = await page.evaluate(() => window.__spaMarker)
      assert(marker === 'helpdesk-spa-v1', 'Expected SPA marker preserved on return to index')
      assert(
        consoleErrors.length === 0,
        `Unexpected browser console errors: ${consoleErrors.join('; ')}`,
      )
      assert(pageErrors.length === 0, `Unexpected browser page errors: ${pageErrors.join('; ')}`)
    })
  } finally {
    await context.close()
  }

  return scenarios
}

async function runChangelogScenarios(browser, baseUrl, seed) {
  const scenarios = []
  const consoleErrors = []
  const pageErrors = []
  const context = await browser.newContext()
  const page = await context.newPage()
  page.on('console', (msg) => {
    if (msg.type() === 'error') {
      const text = msg.text()
      if (
        !text.includes("Content Security Policy directive 'style-src 'self''") &&
        !text.includes('status of 409 (Conflict)')
      ) {
        consoleErrors.push(text)
      }
    }
  })
  page.on('pageerror', (err) => {
    pageErrors.push(String(err))
  })

  try {
    await runScenario(scenarios, 'initial_html_and_login', async () => {
      const res = await page.goto(`${baseUrl}/releases`, { waitUntil: 'networkidle' })
      assert(res && res.status() === 200, `Expected 200 on /login redirect, got ${res?.status()}`)
      const html = await res.text()
      assert(
        html.includes('data-page="app"'),
        'Expected Inertia v3 <script type="application/json" data-page="app"> boot payload',
      )
      await page.waitForSelector('[data-page-component="Auth/Login"]')
      await page.fill('[data-testid="input-email"]', seed.email)
      await page.fill('[data-testid="input-password"]', seed.password)
      await page.click('[data-testid="submit-login"]')
      await page.waitForSelector('[data-page-component="Releases/Index"]')
      const listText = await page.textContent('[data-testid="releases-list"]')
      assert(
        listText && listText.includes('v0.2.0-beta.1'),
        'Expected seeded release v0.2.0-beta.1 in Releases/Index',
      )
      assert(
        listText.includes('9007199254740995'),
        'Expected lossless 64-bit view_count 9007199254740995 on Releases/Index',
      )
    })

    await runScenario(scenarios, 'spa_transitions_and_create', async () => {
      await page.evaluate(() => {
        window.__spaMarker = 'changelog-spa-v1'
      })
      let sawInertiaReq = false
      const onReq = (req) => {
        if (req.url().endsWith('/releases/create') && req.headers()['x-inertia'] === 'true') {
          sawInertiaReq = true
        }
      }
      page.on('request', onReq)
      await page.click('[data-testid="create-release-link"]')
      await page.waitForSelector('[data-page-component="Releases/Create"]')
      page.off('request', onReq)
      assert(sawInertiaReq, 'Expected X-Inertia: true request to /releases/create')
      const marker1 = await page.evaluate(() => window.__spaMarker)
      assert(marker1 === 'changelog-spa-v1', 'Expected SPA marker preserved on Releases/Create')

      // Empty submit verifies scoped releaseCreate error bag.
      await page.click('[data-testid="submit-create-release"]')
      await page.waitForSelector('[data-testid="error-semver"]')

      await page.fill('[data-testid="input-semver"]', 'v0.3.0')
      await page.fill('[data-testid="input-title"]', 'Direct Melange Contracts Release')
      await page.fill('[data-testid="input-highlights"]', '- Added dual-dialect pilot verification')
      await page.fill('[data-testid="input-breaking-notes"]', 'Deprecate old webhook format.')
      await page.click('[data-testid="submit-create-release"]')
      await page.waitForSelector('[data-page-component="Releases/Edit"]')
      const marker2 = await page.evaluate(() => window.__spaMarker)
      assert(marker2 === 'changelog-spa-v1', 'Expected SPA marker preserved after create')
    })

    const seededEditUrl = `${baseUrl}/releases/${seed.releaseId}/edit`
    await runScenario(scenarios, 'lossless_int64_view_count', async () => {
      await page.click('[data-testid="back-to-releases"]')
      await page.waitForSelector('[data-page-component="Releases/Index"]')
      await page.click(`[data-release-id="${seed.releaseId}"] [data-testid="edit-release-link"]`)
      await page.waitForSelector('[data-page-component="Releases/Edit"]')
      const viewText = await page.textContent('[data-testid="release-view-count"]')
      const dataTypeof = await page.getAttribute('[data-testid="release-view-count"]', 'data-typeof')
      assert(
        viewText && viewText.includes('9007199254740995'),
        `Expected lossless int64 view_count 9007199254740995, got ${viewText}`,
      )
      assert(dataTypeof === 'int64', `Expected data-typeof="int64", got ${dataTypeof}`)
    })

    await runScenario(scenarios, 'patch_clear_breaking_notes', async () => {
      const capturedBodies = []
      const onReq = (req) => {
        if (req.method() === 'PATCH' && req.url().includes(`/releases/${seed.releaseId}`)) {
          capturedBodies.push(JSON.parse(req.postData() || '{}'))
        }
      }
      page.on('request', onReq)
      await page.click('[data-testid="clear-breaking-notes"]')
      await page.click('[data-testid="submit-release"]')
      await page.waitForFunction(() => {
        const el = document.querySelector('[data-testid="release-version"]')
        return Boolean(el && el.textContent && el.textContent.includes('2'))
      })
      page.off('request', onReq)

      assert(capturedBodies.length === 1, `Expected 1 PATCH request, got ${capturedBodies.length}`)
      assert(
        capturedBodies[0].breaking_notes === null,
        `Expected explicit breaking_notes: null, got ${JSON.stringify(capturedBodies[0])}`,
      )
      assert(!('title' in capturedBodies[0]), 'Expected untouched title omitted from PATCH')
      assert(
        !('highlights_md' in capturedBodies[0]),
        'Expected untouched highlights_md omitted from PATCH',
      )
      assert(!('state' in capturedBodies[0]), 'Expected untouched state omitted from PATCH')
      const bnText = await page.textContent('[data-testid="current-breaking-notes"]')
      assert(bnText && bnText.includes('<null>'), `Expected <null> breaking_notes, got ${bnText}`)
    })

    await runScenario(scenarios, 'optimistic_version_conflict_recovery', async () => {
      // Open a second tab at the same edit page while tab 1 holds version 2.
      const tab2 = await context.newPage()
      try {
        await tab2.goto(seededEditUrl, { waitUntil: 'networkidle' })
        await tab2.waitForSelector('[data-page-component="Releases/Edit"]')
        await tab2.fill('[data-testid="input-title"]', 'Concurrent Tab 2 Title')
        await tab2.click('[data-testid="submit-release"]')
        await tab2.waitForFunction(() => {
          const el = document.querySelector('[data-testid="release-version"]')
          return Boolean(el && el.textContent && el.textContent.includes('3'))
        })
      } finally {
        await tab2.close()
      }

      // Now tab 1 submits stale version 2 with its own draft title.
      await page.fill('[data-testid="input-title"]', 'Tab 1 Recovered Title')
      await page.click('[data-testid="submit-release"]')
      await page.waitForSelector('[data-testid="error-version"]')
      await page.waitForSelector('[data-testid="conflict-latest-banner"]')
      const bannerText = await page.textContent('[data-testid="conflict-latest-banner"]')
      assert(
        bannerText && bannerText.includes('v3') && bannerText.includes('Concurrent Tab 2 Title'),
        `Unexpected conflict banner text: ${bannerText}`,
      )
      const draftValue = await page.inputValue('[data-testid="input-title"]')
      assert(
        draftValue === 'Tab 1 Recovered Title',
        `Expected draft title preserved across conflict, got ${draftValue}`,
      )

      // Click adopt-latest-and-submit to resolve cleanly without losing draft text.
      await page.click('[data-testid="adopt-latest-and-submit"]')
      await page.waitForFunction(() => {
        const el = document.querySelector('[data-testid="release-version"]')
        return Boolean(el && el.textContent && el.textContent.includes('4'))
      })
      const h1Text = await page.textContent('h1')
      assert(
        h1Text && h1Text.includes('Tab 1 Recovered Title'),
        `Expected recovered title after conflict resolution, got ${h1Text}`,
      )
    })

    await runScenario(scenarios, 'asset_version_409_reload', async () => {
      await page.evaluate(() => {
        window.__reloadSentinel = 'before-asset-bump'
      })
      const bumpRes = await page.request.post(`${baseUrl}/__pilot/bump-version`)
      assert(bumpRes.status() === 200, `Expected 200 on /__pilot/bump-version, got ${bumpRes.status()}`)

      let saw409Location = false
      const onRes = (res) => {
        if (res.status() === 409 && res.headers()['x-inertia-location']) {
          saw409Location = true
        }
      }
      page.on('response', onRes)
      await Promise.all([
        page.waitForNavigation({ waitUntil: 'networkidle' }),
        page.click('[data-testid="back-to-releases"]'),
      ])
      page.off('response', onRes)

      await page.waitForSelector('[data-page-component="Releases/Index"]')
      assert(saw409Location, 'Expected 409 response with X-Inertia-Location header after version bump')
      const sentinel = await page.evaluate(() => window.__reloadSentinel)
      assert(
        sentinel === undefined,
        `Expected full document reload clearing window.__reloadSentinel, got ${sentinel}`,
      )
      assert(
        consoleErrors.length === 0,
        `Unexpected browser console errors: ${consoleErrors.join('; ')}`,
      )
      assert(pageErrors.length === 0, `Unexpected browser page errors: ${pageErrors.join('; ')}`)
    })
  } finally {
    await context.close()
  }

  return scenarios
}

async function main() {
  const opts = parseArgs(process.argv.slice(2))
  let tempRoot = null
  let appDir = opts.appDir
  let server = null
  let browser = null

  try {
    if (!appDir) {
      const mat = materializePilotApp(opts.pilot)
      tempRoot = mat.tempRoot
      appDir = mat.appDir
    }
    const seed = seedPilotDatabase(appDir)
    const port = opts.port > 0 ? opts.port : await findFreePort()
    const extraEnv =
      opts.pilot === 'changelog' ? { CAMAVEL_PILOT_TEST_HOOKS: 'true' } : {}
    server = await startPilotServer(appDir, port, extraEnv)
    const playwright = await loadPlaywright()
    browser = await playwright.chromium.launch({ headless: true })

    const scenarios =
      opts.pilot === 'helpdesk'
        ? await runHelpdeskScenarios(browser, server.baseUrl, seed)
        : await runChangelogScenarios(browser, server.baseUrl, seed)

    const report = {
      schemaVersion: 1,
      command: 'pilot-browser-check',
      pilot: opts.pilot,
      ok: true,
      browserEngine: 'chromium-headless',
      scenariosPassed: scenarios.length,
      scenarios,
    }
    if (opts.json) {
      console.log(JSON.stringify(report))
    } else {
      console.log(`Pilot ${opts.pilot}: ${scenarios.length}/${scenarios.length} browser scenarios passed.`)
    }
  } finally {
    if (browser) {
      await browser.close()
    }
    if (server) {
      await stopServer(server.child)
    }
    if (tempRoot) {
      rmSync(tempRoot, { recursive: true, force: true })
    }
  }
}

main().catch((err) => {
  const payload = {
    schemaVersion: 1,
    command: 'pilot-browser-check',
    ok: false,
    error: String(err && err.stack ? err.stack : err),
  }
  if (process.argv.includes('--json')) {
    console.log(JSON.stringify(payload))
  } else {
    console.error(payload.error)
  }
  process.exit(1)
})
