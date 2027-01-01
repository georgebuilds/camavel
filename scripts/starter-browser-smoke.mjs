import assert from 'node:assert/strict'
import { execFileSync, spawn } from 'node:child_process'
import { randomUUID } from 'node:crypto'
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs'
import { createRequire } from 'node:module'
import { createServer } from 'node:net'
import { tmpdir } from 'node:os'
import { join, resolve } from 'node:path'
import { setTimeout as delay } from 'node:timers/promises'
import { fileURLToPath } from 'node:url'
import { parseArgs } from 'node:util'

const repo = fileURLToPath(new URL('..', import.meta.url))
const cli = resolve(process.env.CAMAVEL_BIN ?? join(repo, '_build/default/packages/camavel_cli/bin/main.exe'))
const targets = {
  vue: { flag: [], login: 'resources/js/pages/Auth/Login.vue' },
  react: { flag: ['--react'], login: 'resources/js/pages/Auth/Login.tsx' },
  melange: { flag: ['--melange'], login: 'frontend/pages/Auth/Login.mlx' },
}
const { values: { target, url } } = parseArgs({
  options: { target: { type: 'string' }, url: { type: 'string' } },
})
assert(!target || Object.hasOwn(targets, target), 'Unknown starter target')
assert(!target || !url, 'Choose a starter target or an existing URL')
if (url) {
  assert(['localhost', '127.0.0.1', '[::1]'].includes(new URL(url).hostname), 'Image smoke requires a loopback URL')
}
const { chromium } = createRequire(import.meta.url)('playwright')

async function freePort() {
  const listener = createServer()
  await new Promise((ok, fail) => listener.once('error', fail).listen(0, '127.0.0.1', ok))
  const { port } = listener.address()
  await new Promise((ok, fail) => listener.close((error) => error ? fail(error) : ok()))
  return port
}

async function withServer(command, args, cwd, port, check) {
  const origin = `http://127.0.0.1:${port}`
  const child = spawn(command, args, {
    cwd,
    env: { ...process.env, APP_URL: origin, HOST: '127.0.0.1', PORT: String(port) },
    detached: true,
    stdio: ['ignore', 'pipe', 'pipe'],
  })
  let logs = ''
  let spawnError
  child.once('error', (error) => { spawnError = error })
  for (const stream of [child.stdout, child.stderr]) {
    stream.on('data', (chunk) => { logs = (logs + chunk).slice(-16000) })
  }
  try {
    const deadline = Date.now() + 90000
    while (true) {
      if (spawnError) throw spawnError
      assert(child.exitCode === null && child.signalCode === null, 'Camavel stopped before readiness')
      try {
        const response = await fetch(`${origin}/readyz`, { signal: AbortSignal.timeout(1000) })
        if (response.ok) break
      } catch (error) {
        if (!(error instanceof TypeError) && error.name !== 'TimeoutError') throw error
      }
      assert(Date.now() < deadline, 'Camavel readiness timed out')
      await delay(300)
    }
    await check(origin)
  } catch (error) {
    console.error(logs)
    throw error
  } finally {
    if (child.pid) {
      try { process.kill(-child.pid, 'SIGTERM') } catch (error) { if (error.code !== 'ESRCH') throw error }
      await Promise.race([new Promise((ok) => child.once('exit', ok)), delay(5000)])
      try { process.kill(-child.pid, 'SIGKILL') } catch (error) { if (error.code !== 'ESRCH') throw error }
    }
  }
}

async function withPage(browser, origin, check) {
  const context = await browser.newContext({ baseURL: origin, ignoreHTTPSErrors: true })
  const page = await context.newPage()
  const errors = []
  const consoleErrors = []
  page.on('pageerror', (error) => errors.push(error.message))
  page.on('console', (message) => {
    const detail = message.text()
    if (message.type() === 'error') consoleErrors.push(`${detail} ${message.location().url}`)
    if (message.type() === 'error' && /Content Security Policy.*\bscript-src\b/.test(detail)) errors.push(detail)
  })
  page.on('requestfailed', (request) => {
    console.error(`Browser request failed: ${request.failure()?.errorText} ${request.method()} ${request.url()}`)
  })
  page.on('response', (response) => {
    if (response.status() >= 400 && ['script', 'stylesheet'].includes(response.request().resourceType())) {
      errors.push(`${response.status()} ${response.url()}`)
    }
  })
  try {
    await check(page)
    assert.deepEqual(errors, [], 'Frontend errors')
  } catch (error) {
    if (errors.length) console.error(errors.join('\n'))
    if (consoleErrors.length) console.error(`Browser console errors:\n${consoleErrors.join('\n')}`)
    throw error
  } finally {
    await context.close()
  }
}

async function checkAuth(browser, origin, entry) {
  const email = `camavel-smoke-${randomUUID()}@example.test`
  const password = 'Disposable-browser-fixture-32!'
  const login = '[data-page-component="Auth/Login"]'
  const posts = '[data-page-component="Posts/Index"]'

  await withPage(browser, origin, async (page) => {
    assert((await page.goto('/posts')).ok())
    await page.locator(login).waitFor()
    if (entry) {
      const script = await page.locator('script[type="module"][src]').getAttribute('src')
      assert.equal(script, `/build/${entry.file}`)
      for (const css of entry.css) {
        assert.equal(await page.locator(`link[rel="stylesheet"][href="/build/${css}"]`).count(), 1)
      }
    }
    await page.getByRole('link', { name: 'Create account' }).first().click()
    const register = page.locator('[data-page-component="Auth/Register"]')
    await register.waitFor()
    await register.getByTestId('input-email').fill(email)
    await register.getByTestId('input-password').fill(password)
    await register.getByTestId('input-password-confirmation').fill(password)
    await register.getByTestId('submit-register').click()
    await page.locator(posts).waitFor()
  })

  await withPage(browser, origin, async (page) => {
    await page.goto('/posts')
    await page.locator(login).waitFor()
    await page.getByTestId('input-email').fill(email)
    await page.getByTestId('input-password').fill('Incorrect-browser-fixture-32!')
    await page.getByTestId('submit-login').click()
    const error = page.getByTestId('error-email')
    await error.waitFor()
    assert.match(await error.textContent(), /credentials are incorrect/)
    assert.equal(await page.getByTestId('input-email').inputValue(), email)
    await page.waitForFunction(() => document.querySelector('[data-testid="input-password"]')?.value === '')
    await page.getByTestId('input-password').fill(password)
    await page.getByTestId('submit-login').click()
    await page.locator(posts).waitFor()
    await page.reload()
    await page.locator(posts).waitFor()
  })
}

function run(command, args, cwd) {
  execFileSync(command, args, { cwd, stdio: 'inherit' })
}

async function checkStarter(browser, name) {
  const { flag, login } = targets[name]
  const temporary = mkdtempSync(join(tmpdir(), 'camavel-starter-browser-'))
  const app = join(temporary, 'browser-starter')
  try {
    run(cli, ['new', app, ...flag, '--db', 'sqlite', '--framework-path', repo], repo)
    run('npm', ['ci', '--prefer-offline', '--strict-peer-deps', '--no-audit', '--no-fund'], app)
    run(cli, ['migrate'], app)
    run('dune', ['build', '-j', '4', 'bin/main.exe', 'bin/main.bc', ...(name === 'melange' ? ['@melange'] : [])], app)
    run('npm', ['run', 'build'], app)

    const manifest = JSON.parse(readFileSync(join(app, 'public/build/.vite/manifest.json'), 'utf8'))
    const entry = Object.values(manifest).find((chunk) => chunk.isEntry)
    assert(entry?.file && entry.css?.length, 'Vite manifest must include the entry script and stylesheet')
    await withServer(join(app, '_build/default/bin/main.exe'), [], app, await freePort(),
      (origin) => checkAuth(browser, origin, entry))

    const port = await freePort()
    const vitePort = await freePort()
    await withServer(cli, ['dev', '--host', '127.0.0.1', '--port', String(port), '--vite-port', String(vitePort)], app, port,
      (origin) => withPage(browser, origin, async (page) => {
        await Promise.all([
          page.waitForResponse((response) =>
            new URL(response.url()).pathname.endsWith('/@vite/client') && response.ok()),
          page.waitForEvent('console', (message) => message.text() === '[vite] connected.'),
          ...(name === 'vue' ? [] : [page.waitForResponse((response) =>
            new URL(response.url()).pathname === '/@react-refresh' && response.ok())]),
          page.goto('/login'),
        ])
        await page.getByRole('heading', { name: 'Sign in', exact: true }).waitFor()

        // All three Vite clients must apply CSS HMR without reloading the document.
        const cssPath = join(app, 'resources/css/app.css')
        const css = readFileSync(cssPath, 'utf8')
        await page.getByTestId('input-email').fill('hmr@example.test')
        writeFileSync(cssPath, `${css}\n:root { --camavel-smoke: updated; }\n`)
        await page.waitForFunction(() =>
          getComputedStyle(document.documentElement).getPropertyValue('--camavel-smoke').trim() === 'updated')
        assert.equal(await page.getByTestId('input-email').inputValue(), 'hmr@example.test')

        const loginPath = join(app, login)
        const source = readFileSync(loginPath, 'utf8')
        const heading = name === 'melange' ? '<h1>(React.string "Sign in")' : '<h1>Sign in'
        assert(source.includes(heading), `Missing sign-in heading in ${login}`)
        writeFileSync(loginPath, source.replace(heading, heading.replace('Sign in', 'Sign in after reload')))
        await page.getByRole('heading', { name: 'Sign in after reload', exact: true }).waitFor()
        if (name !== 'melange') {
          assert.equal(await page.getByTestId('input-email').inputValue(), 'hmr@example.test')
        }
      }))
    console.log(`${name} starter passed Vite manifest, browser authentication, and live updates.`)
  } finally {
    rmSync(temporary, { recursive: true, force: true })
  }
}

const browser = await chromium.launch({ channel: 'chromium' })
try {
  if (url) {
    await checkAuth(browser, url)
    console.log('Image browser authentication passed.')
  } else {
    for (const name of target ? [target] : Object.keys(targets)) await checkStarter(browser, name)
  }
} finally {
  await browser.close()
}
