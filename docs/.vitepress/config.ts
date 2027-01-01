import { existsSync, readFileSync } from 'node:fs'
import { join } from 'node:path'
import { fileURLToPath } from 'node:url'
import { defineConfig, type DefaultTheme, type HeadConfig } from 'vitepress'
import { generateLlmsFiles } from '../scripts/generate-llms.mjs'

interface PasserbyConfig {
  beaconUrl: string
  siteId: string
}

interface SnapshotEntry {
  version: string
  label: string
  pathPrefix: string
  status: string
  ocaml: string
  dune: string
  melange: string
}

interface VersionsRegistry {
  schemaVersion: number
  current: string
  latestLabel: string
  snapshots: SnapshotEntry[]
}

const docsRoot = fileURLToPath(new URL('../', import.meta.url))
const passerbyPath = fileURLToPath(new URL('./passerby.json', import.meta.url))
const versionsPath = fileURLToPath(new URL('./versions.json', import.meta.url))
const passerbyConfig = JSON.parse(readFileSync(passerbyPath, 'utf8')) as PasserbyConfig
const versionsConfig: VersionsRegistry = existsSync(versionsPath)
  ? (JSON.parse(readFileSync(versionsPath, 'utf8')) as VersionsRegistry)
  : {
      schemaVersion: 1,
      current: 'v0.4',
      latestLabel: 'v0.4 (latest)',
      snapshots: [],
    }
const passerbyBeaconUrl = passerbyConfig.beaconUrl.trim()
const resolvedPasserbySiteId =
  process.env.CAMAVEL_PASSERBY_SITE_ID?.trim() || passerbyConfig.siteId.trim()

const rawBase = process.env.DOCS_BASE ?? '/camavel/'
const base = rawBase.endsWith('/') ? rawBase : `${rawBase}/`
const outDir = process.env.DOCS_OUT_DIR ?? '.vitepress/dist'
const docsOrigin = process.env.DOCS_ORIGIN ?? 'https://georgebuilds.github.io'
const siteUrl = new URL(base, docsOrigin)
const ogImageUrl = new URL('og-image.png', siteUrl).href

const quickstart: DefaultTheme.SidebarItem = {
  text: 'Quickstart',
  collapsed: false,
  items: [{ text: 'Getting started', link: '/guide/getting-started' }],
}

const tutorial: DefaultTheme.SidebarItem = {
  text: 'Tutorial: Team Publishing App',
  collapsed: false,
  items: [
    { text: 'Overview', link: '/tutorial/' },
    { text: '1. Setup and migrations', link: '/tutorial/01-setup-and-migrations' },
    { text: '2. Accounts and session auth', link: '/tutorial/02-accounts-and-auth' },
    { text: '3. Validation, smart types, and Patch', link: '/tutorial/03-validation-and-patch' },
    { text: '4. Policies and browser security', link: '/tutorial/04-policies-and-security' },
    { text: '5. File uploads and local storage', link: '/tutorial/05-uploads-and-storage' },
    { text: '6. Typed mail and dev capture', link: '/tutorial/06-typed-mail-and-capture' },
    { text: '7. Testing and verification', link: '/tutorial/07-testing-and-verification' },
  ],
}

const concepts: DefaultTheme.SidebarItem = {
  text: 'Core Concepts',
  collapsed: false,
  items: [
    { text: 'Overview', link: '/concepts/' },
    { text: 'Direct-style Eio, Env.t, and Tx.t', link: '/concepts/eio-env-and-tx' },
    { text: 'Architecture and package layers', link: '/concepts/architecture' },
    { text: 'Camavel ecosystem', link: '/concepts/ecosystem' },
    { text: 'Package isolation and licensing', link: '/concepts/packages-and-drivers' },
    { text: 'Routing and dual-mode contracts', link: '/concepts/routing-and-contracts' },
    { text: 'Type-safe contracts and Patch', link: '/concepts/type-safe-contracts' },
    { text: 'Models, queries, and db:check', link: '/concepts/models-and-queries' },
    { text: 'Inertia v3 and Camavel_html parity', link: '/concepts/frontend-paths' },
    { text: 'Reloads and module boundaries', link: '/concepts/reload-and-module-boundaries' },
    { text: 'Laravel to Camavel field guide', link: '/concepts/from-laravel-to-ocaml' },
  ],
}

const guides: DefaultTheme.SidebarItem = {
  text: 'Guides',
  collapsed: false,
  items: [
    { text: 'Database backends (SQLite & PostgreSQL)', link: '/guide/database-backends' },
    { text: 'Packages and extensions', link: '/guide/packages-and-extensions' },
    { text: 'Configuration and lifecycle', link: '/guide/configuration-and-lifecycle' },
    { text: 'Routing and contracts', link: '/guide/routing-and-contracts' },
    { text: 'Data layer and testing', link: '/guide/data-and-testing' },
    { text: 'Migrations and schema drift', link: '/guide/migrations' },
    { text: 'Frontend, Inertia, and views', link: '/guide/frontend-and-views' },
    { text: 'CLI and dev workflow', link: '/guide/cli-and-dev-workflow' },
    { text: 'Architecture walkthrough', link: '/guide/architecture-walkthrough' },
    { text: 'Authentication and sessions', link: '/guide/authentication-and-sessions' },
    { text: 'Validation, smart constructors, and Patch', link: '/guide/validation-and-patches' },
    { text: 'Policies and security', link: '/guide/policies-and-security' },
    { text: 'Uploads and local storage', link: '/guide/uploads-and-storage' },
    { text: 'Typed mail and local capture', link: '/guide/mail-and-capture' },
    { text: 'Redis and Valkey driver', link: '/guide/redis-and-valkey' },
    { text: 'OAuth 2.0 and OIDC social login', link: '/guide/oauth-social-login' },
    { text: 'Personal access tokens', link: '/guide/sanctum-tokens' },
    { text: 'Stripe billing (Facture)', link: '/guide/facture' },
    { text: 'Realtime channels (SSE and WebSockets)', link: '/guide/realtime-channels' },
    { text: 'Durable step workflows', link: '/guide/workflows' },
    { text: 'Deployment and operations', link: '/guide/deployment-and-operations' },
    { text: 'Post-quantum TLS', link: '/guide/post-quantum-tls' },
    { text: 'Upgrading and dependency pins', link: '/guide/upgrading' },
    { text: 'Correct social sign-in accounts', link: '/guide/correct-social-accounts' },
  ],
}

const cookbook: DefaultTheme.SidebarItem = {
  text: 'Cookbook',
  collapsed: true,
  items: [
    { text: 'Add a typed API endpoint', link: '/cookbook/typed-endpoint' },
    { text: 'N+1-free list queries', link: '/cookbook/n-plus-one-free-queries' },
    { text: 'Choose a testing strategy', link: '/cookbook/testing-strategies' },
    { text: 'Package a reusable extension', link: '/cookbook/reusable-extension' },
    { text: 'Production Caddy and Docker stack', link: '/cookbook/production-caddy-docker' },
  ],
}

const reference: DefaultTheme.SidebarItem = {
  text: 'Reference & Glossary',
  collapsed: false,
  items: [
    { text: 'Laravel to Camavel glossary', link: '/reference/from-laravel-to-ocaml' },
    { text: 'A-to-Z framework glossary', link: '/reference/glossary' },
    { text: 'Package map', link: '/reference/packages' },
    { text: 'Inertia v3 compatibility', link: '/reference/inertia-compatibility' },
    { text: 'API Reference', link: '/api/', target: '_self' },
    { text: 'Compatibility and upgrade policy', link: '/reference/compatibility' },
    { text: 'Environment variables', link: '/reference/configuration' },
    { text: 'camavel CLI', link: '/reference/cli' },
    { text: 'Errors and status codes', link: '/reference/error-handling' },
    { text: 'Runtime benchmarks', link: '/reference/runtime-benchmarks' },
    { text: 'Troubleshooting', link: '/reference/troubleshooting' },
    { text: 'Roadmap and status', link: '/reference/roadmap' },
  ],
}

const mainSidebar: DefaultTheme.SidebarItem[] = [
  quickstart,
  tutorial,
  concepts,
  guides,
  cookbook,
  reference,
]

function snapshotHasLink(versionPrefix: string, link: string): boolean {
  if (!link.startsWith('/') || link.startsWith('/api/')) return true
  const rel = link.replace(/^\/+/, '')
  const snapDir = versionPrefix.replace(/^\/+/, '')
  if (rel === '' || rel.endsWith('/')) {
    return existsSync(join(docsRoot, snapDir, rel, 'index.md'))
  }
  return (
    existsSync(join(docsRoot, snapDir, `${rel}.md`)) ||
    existsSync(join(docsRoot, snapDir, rel, 'index.md'))
  )
}

function prefixSidebarItems(
  items: DefaultTheme.SidebarItem[],
  versionPrefix: string,
): DefaultTheme.SidebarItem[] {
  const out: DefaultTheme.SidebarItem[] = []
  for (const item of items) {
    if (
      typeof item.link === 'string' &&
      !snapshotHasLink(versionPrefix, item.link)
    ) {
      continue
    }
    const next: DefaultTheme.SidebarItem = { ...item }
    if (
      typeof next.link === 'string' &&
      next.link.startsWith('/') &&
      !next.link.startsWith('/api/')
    ) {
      next.link = `${versionPrefix}${next.link}`
    }
    if (Array.isArray(next.items)) {
      next.items = prefixSidebarItems(next.items, versionPrefix)
    }
    out.push(next)
  }
  return out
}

const sidebarConfig: DefaultTheme.SidebarMulti = {
  '/guide/': mainSidebar,
  '/tutorial/': mainSidebar,
  '/concepts/': mainSidebar,
  '/cookbook/': mainSidebar,
  '/reference/': mainSidebar,
}

for (const snap of versionsConfig.snapshots) {
  const versionPrefix = `/${snap.version}`
  const versionSidebar = prefixSidebarItems(mainSidebar, versionPrefix)
  sidebarConfig[`${versionPrefix}/guide/`] = versionSidebar
  sidebarConfig[`${versionPrefix}/tutorial/`] = versionSidebar
  sidebarConfig[`${versionPrefix}/concepts/`] = versionSidebar
  sidebarConfig[`${versionPrefix}/cookbook/`] = versionSidebar
  sidebarConfig[`${versionPrefix}/reference/`] = versionSidebar
}

const versionNavItems: DefaultTheme.NavItemWithLink[] = [
  { text: versionsConfig.latestLabel, link: '/' },
  ...versionsConfig.snapshots.map((snap) => ({
    text: `${snap.label} (snapshot)`,
    link: snap.pathPrefix,
  })),
]

const head: HeadConfig[] = [
  ['link', { rel: 'icon', href: `${base}favicon.ico`, sizes: '48x48' }],
  ['link', { rel: 'icon', type: 'image/svg+xml', href: `${base}favicon.svg` }],
  ['link', { rel: 'icon', type: 'image/png', sizes: '32x32', href: `${base}favicon-32x32.png` }],
  ['link', { rel: 'icon', type: 'image/png', sizes: '16x16', href: `${base}favicon-16x16.png` }],
  ['link', { rel: 'apple-touch-icon', sizes: '180x180', href: `${base}apple-touch-icon.png` }],
  ['link', { rel: 'manifest', href: `${base}site.webmanifest` }],
  ['meta', { name: 'theme-color', media: '(prefers-color-scheme: light)', content: '#fffcfa' }],
  ['meta', { name: 'theme-color', media: '(prefers-color-scheme: dark)', content: '#1c181a' }],
  ['meta', { name: 'msapplication-TileColor', content: '#1c181a' }],
  ['meta', { name: 'msapplication-config', content: `${base}browserconfig.xml` }],
  ['meta', { property: 'og:site_name', content: 'Camavel' }],
  ['meta', { property: 'og:type', content: 'website' }],
  ['meta', { property: 'og:image', content: ogImageUrl }],
  ['meta', { property: 'og:image:type', content: 'image/png' }],
  ['meta', { property: 'og:image:width', content: '1200' }],
  ['meta', { property: 'og:image:height', content: '630' }],
  ['meta', { property: 'og:image:alt', content: 'Camavel' }],
  ['meta', { name: 'twitter:card', content: 'summary_large_image' }],
  ['meta', { name: 'twitter:image', content: ogImageUrl }],
  ['meta', { name: 'twitter:image:alt', content: 'Camavel' }],
  [
    'script',
    { type: 'application/ld+json' },
    JSON.stringify({
      '@context': 'https://schema.org',
      '@type': 'SoftwareSourceCode',
      name: 'Camavel',
      description:
        'An MIT-licensed, Laravel-inspired full-stack web framework for OCaml with direct-style Eio concurrency, access-indexed GADT routes, dual-mode Melange contracts, Inertia v3 + Vue 3 and zero-PPX Camavel_html views, cancellation-safe SQL transactions, SQL-first migrations with drift checks, and a hot-reloading camavel dev supervisor.',
      url: siteUrl.href,
      image: ogImageUrl,
      codeRepository: 'https://github.com/georgebuilds/camavel',
      programmingLanguage: ['OCaml', 'TypeScript', 'SQL'],
      license: 'https://opensource.org/licenses/MIT',
      author: {
        '@type': 'Person',
        name: 'georgebuilds',
        url: 'https://georgebuilds.github.io/',
      },
    }),
  ],
]

if (resolvedPasserbySiteId) {
  head.push([
    'script',
    {
      defer: '',
      src: passerbyBeaconUrl,
      'data-site': resolvedPasserbySiteId,
    },
  ])
}

export default defineConfig({
  title: 'Camavel',
  description:
    'An MIT-licensed, Laravel-inspired full-stack web framework for OCaml: direct-style Eio handlers, access-indexed GADT routes, dual-mode Melange and TypeScript contracts, cancellation-safe SQLite 3 and PostgreSQL 16 transactions, SQL-first migrations with drift checks, Inertia v3 + Vue 3 and zero-PPX Camavel_html views, and a port-holding camavel dev supervisor.',
  lang: 'en-US',
  base,
  outDir,
  ignoreDeadLinks: false,
  vite: {
    resolve: {
      alias: [
        {
          find: /^.*\/VPNavBarTitle\.vue$/,
          replacement: fileURLToPath(
            new URL('./theme/VPNavBarTitle.vue', import.meta.url),
          ),
        },
      ],
    },
  },
  markdown: {
    theme: { light: 'github-light-high-contrast', dark: 'github-dark' },
    languageAlias: { mlx: 'ocaml' },
  },
  sitemap: {
    hostname: siteUrl.href,
    transformItems: (items) =>
      items.filter((item) => !/^v\d+\.\d+\//.test(item.url.replace(/^\/?camavel\//, ''))),
  },
  buildEnd(siteConfig) {
    generateLlmsFiles({ outDir: siteConfig.outDir, siteUrl })
  },
  head,
  transformHead({ pageData, title, description }) {
    if (pageData.isNotFound) {
      return [
        ['meta', { name: 'robots', content: 'noindex' }],
        ['meta', { name: 'analytics-status', content: '404' }],
      ]
    }

    const snapMatch = pageData.relativePath.match(/^(v\d+\.\d+)\/(.*)$/)
    const snapshotVersion = snapMatch ? snapMatch[1] : null
    const unversionedRelMd = snapMatch ? snapMatch[2] : pageData.relativePath
    const canonicalPath = existsSync(join(docsRoot, unversionedRelMd))
      ? unversionedRelMd.replace(/(^|\/)index\.md$/, '$1').replace(/\.md$/, '.html')
      : ''
    const canonicalUrl = new URL(canonicalPath, siteUrl).href

    const extraHead: HeadConfig[] = [
      ['link', { rel: 'canonical', href: canonicalUrl }],
      ['meta', { property: 'og:url', content: canonicalUrl }],
      ['meta', { property: 'og:title', content: title }],
      ['meta', { property: 'og:description', content: description }],
    ]
    if (snapshotVersion && snapshotVersion !== versionsConfig.current) {
      extraHead.push(['meta', { name: 'robots', content: 'noindex,follow' }])
    }
    return extraHead
  },
  themeConfig: {
    nav: [
      { text: 'Quickstart', link: '/guide/getting-started', activeMatch: '^/guide/' },
      { text: 'Tutorial', link: '/tutorial/', activeMatch: '^/tutorial/' },
      { text: 'Core Concepts', link: '/concepts/', activeMatch: '^/concepts/' },
      { text: 'API Reference', link: '/api/', target: '_self' },
      {
        text: 'More',
        items: [
          { text: 'Laravel to Camavel glossary', link: '/reference/from-laravel-to-ocaml' },
          { text: 'Cookbook', link: '/cookbook/typed-endpoint' },
          { text: 'Package map', link: '/reference/packages' },
          { text: 'Inertia v3 compatibility', link: '/reference/inertia-compatibility' },
          { text: 'Compatibility and upgrade policy', link: '/reference/compatibility' },
          { text: 'Environment variables', link: '/reference/configuration' },
          { text: 'camavel CLI', link: '/reference/cli' },
          { text: 'Runtime benchmarks', link: '/reference/runtime-benchmarks' },
          { text: 'Roadmap and status', link: '/reference/roadmap' },
        ],
      },
      {
        text: versionsConfig.latestLabel,
        items: versionNavItems,
      },
      {
        text: 'Siblings',
        items: [
          { text: 'Haskavel (Haskell)', link: 'https://georgebuilds.github.io/haskavel/' },
          { text: 'Camavel (OCaml)', link: 'https://georgebuilds.github.io/camavel/' },
          { text: 'georgebuilds.github.io', link: 'https://georgebuilds.github.io/' },
        ],
      },
    ],
    sidebar: sidebarConfig,
    outline: { level: [2, 3], label: 'On this page' },
    docFooter: { prev: 'Previous page', next: 'Next page' },
    search: { provider: 'local' },
    socialLinks: [{ icon: 'github', link: 'https://github.com/georgebuilds/camavel' }],
    footer: {
      message:
        'Released under the MIT License. Laravel is a registered trademark of Laravel Holdings Inc. Camavel is an independent open-source project and is not affiliated with or endorsed by Laravel.',
      copyright: 'Pre-1.0 Beta · Independent OCaml web framework by georgebuilds.',
    },
  },
})
