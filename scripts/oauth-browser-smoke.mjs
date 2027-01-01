// Signs in through a real browser with ES384 and PS256 ID tokens. The application runs on
// localhost and the provider on 127.0.0.1, so the session cookie must survive a
// cross-site redirect.
import assert from 'node:assert/strict'
import { spawn } from 'node:child_process'
import { once } from 'node:events'
import { createRequire } from 'node:module'
import { createInterface } from 'node:readline'
import { fileURLToPath } from 'node:url'

const app = process.env.OAUTH_BROWSER_APP ?? fileURLToPath(
  new URL('../drivers/_build/drivers_overlay/oauth/test/oauth_browser_app.exe', import.meta.url))
const { chromium } = createRequire(import.meta.url)('playwright')

const child = spawn(app, [], { stdio: ['pipe', 'pipe', 'inherit'] })
const exited = once(child, 'exit')
const heading = (page, name) => page.getByRole('heading', { name, exact: true }).waitFor()

async function withPage(browser, check) {
  const context = await browser.newContext()
  context.setDefaultTimeout(15000)
  try {
    await check(await context.newPage(), context)
  } finally {
    await context.close()
  }
}

async function reachProvider(page, origin, link = 'Sign in') {
  await page.goto(origin)
  await heading(page, 'Signed out')
  await page.getByRole('link', { name: link, exact: true }).click()
  await heading(page, 'Test provider')
  assert.equal(new URL(page.url()).hostname, '127.0.0.1')
}

let browser
let passed = false
try {
  const origin = await Promise.race([
    (async () => {
      for await (const line of createInterface({ input: child.stdout })) {
        if (line.startsWith('ready ')) return line.slice(6)
      }
      throw new Error('The application stopped before it was ready')
    })(),
    new Promise((_, fail) => setTimeout(() => fail(new Error('The application did not start')), 30000).unref()),
  ])
  browser = await chromium.launch({ channel: 'chromium' })

  await withPage(browser, async (page, context) => {
    await reachProvider(page, origin)
    const before = await context.cookies(origin)
    await page.getByRole('link', { name: 'Approve', exact: true }).click()
    await heading(page, 'Signed in')
    assert.equal(page.url(), `${origin}/`)
    assert.equal(await page.getByTestId('email').textContent(), 'browser@camavel.test')
    await page.reload()
    await heading(page, 'Signed in')

    const session = (cookies) => cookies.find((cookie) => cookie.httpOnly)
    const after = await context.cookies(origin)
    assert(session(before) && session(after), 'The session cookie must be HttpOnly')
    assert.notEqual(session(after).value, session(before).value, 'Sign-in must rotate the session')
  })

  // PS256 needs a policy that lists it.
  await withPage(browser, async (page) => {
    await reachProvider(page, origin, 'Sign in with PS256')
    await page.getByRole('link', { name: 'Approve with PS256', exact: true }).click()
    await heading(page, 'Signed in')
    assert.equal(page.url(), `${origin}/`)
    assert.equal(await page.getByTestId('email').textContent(), 'browser-ps256@camavel.test')
    await page.reload()
    await heading(page, 'Signed in')
  })

  await withPage(browser, async (page) => {
    await reachProvider(page, origin)
    await page.getByRole('link', { name: 'Approve with PS256', exact: true }).click()
    await heading(page, 'Sign-in failed')
    assert.match(await page.getByTestId('error').textContent(), /Forbidden JWT algorithm "PS256"/)
    await page.goto(origin)
    await heading(page, 'Signed out')
  })

  await withPage(browser, async (page) => {
    await reachProvider(page, origin)
    await page.getByRole('link', { name: 'Approve with a forged token' }).click()
    await heading(page, 'Sign-in failed')
    assert.match(await page.getByTestId('error').textContent(), /Invalid JWT signature/)
    await page.goto(origin)
    await heading(page, 'Signed out')
  })

  // The token names this application and one more audience. Only the client that
  // trusts the other audience accepts it.
  await withPage(browser, async (page) => {
    await reachProvider(page, origin)
    await page.getByRole('link', { name: 'Approve for a second audience', exact: true }).click()
    await heading(page, 'Sign-in failed')
    const error = await page.getByTestId('error').textContent()
    assert.match(error, /untrusted audience.*trusted_audiences/)
    assert.doesNotMatch(error, /reports-api/)
    await page.goto(origin)
    await heading(page, 'Signed out')

    await page.getByRole('link', { name: 'Sign in with a trusted audience', exact: true }).click()
    await page.getByRole('link', { name: 'Approve for a second audience', exact: true }).click()
    await heading(page, 'Signed in')
    assert.equal(page.url(), `${origin}/`)
    assert.equal(await page.getByTestId('email').textContent(), 'browser-audiences@camavel.test')
  })

  // The provider signs with ES384, which this client's policy does not allow.
  await withPage(browser, async (page) => {
    await reachProvider(page, origin, 'Sign in with RS256 only')
    await page.getByRole('link', { name: 'Approve', exact: true }).click()
    await heading(page, 'Sign-in failed')
    assert.equal(new URL(page.url()).pathname, '/auth/rs256-only/callback')
    assert.match(await page.getByTestId('error').textContent(), /Forbidden JWT algorithm "ES384"/)
    await page.goto(origin)
    await heading(page, 'Signed out')
  })
  passed = true
} finally {
  await browser?.close()
  child.stdin.end()
  const stopped = await Promise.race([exited, new Promise((ok) => setTimeout(ok, 5000).unref())])
  if (!stopped) child.kill('SIGKILL')
  // An earlier failure is more useful than the exit status it may have caused.
  if (passed) {
    assert(stopped, 'The application did not stop within 5 seconds')
    const [code, signal] = stopped
    assert.equal(code, 0, `The application stopped with ${signal ?? `exit code ${code}`}`)
  }
}
console.log('ES384, PS256, and trusted-audience browser sign-in passed; a forged token, disallowed algorithms, and an untrusted audience were refused.')
