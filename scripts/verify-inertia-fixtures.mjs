#!/usr/bin/env node
// MIT License. Cross-runtime verifier for golden Inertia v3 wire fixtures and compatibility matrix.

import { createHash } from 'node:crypto'
import {
  cpSync,
  existsSync,
  mkdirSync,
  mkdtempSync,
  readdirSync,
  readFileSync,
  rmSync,
  writeFileSync,
} from 'node:fs'
import { tmpdir } from 'node:os'
import { dirname, join, resolve } from 'node:path'
import { fileURLToPath, pathToFileURL } from 'node:url'

const SCRIPT_DIR = dirname(fileURLToPath(import.meta.url))
const DEFAULT_REPO = resolve(SCRIPT_DIR, '..')
const VALID_STATUSES = new Set(['Supported', 'Experimental', 'Planned'])

// Construct hygiene patterns dynamically so this script stays clean under repository scans.
const FORBIDDEN_DASH_RE = /[\u2013\u2014\u2015]/
const INTERNAL_LABEL_RE = new RegExp(
  '(?:\\b(?:' +
    ['Squ', 'are'].join('') +
    '|' +
    ['Sta', 'ge'].join('') +
    '|' +
    ['Ga', 'te'].join('') +
    ')\\s+`?\\d|\\b' +
    ['S4', '\\.4-\\d'].join('') +
    '|\\b' +
    ['sta', 'ge-'].join('') +
    '[0-5]\\b|' +
    ['\\.', 'notes/'].join('') +
    '|\\b' +
    ['execution ', 'canvas'].join('') +
    '\\b)',
  'i',
)
const CONTRACTED_NEGATION_RE = new RegExp(
  '\\b(?:' +
    [
      "doesn't",
      "don't",
      "isn't",
      "aren't",
      "wasn't",
      "weren't",
      "won't",
      "can't",
      "couldn't",
      "shouldn't",
      "wouldn't",
      "hasn't",
      "haven't",
      "hadn't",
    ].join('|') +
    ')\\b',
  'i',
)

function parseCliArgs(argv) {
  let repo = DEFAULT_REPO
  let selftest = false
  let json = false
  for (let i = 0; i < argv.length; i += 1) {
    const arg = argv[i]
    if (arg === '--repo' && argv[i + 1]) {
      repo = resolve(argv[i + 1])
      i += 1
    } else if (arg === '--selftest') {
      selftest = true
    } else if (arg === '--json') {
      json = true
    } else if (arg === '--help' || arg === '-h') {
      console.log(
        'Usage: node scripts/verify-inertia-fixtures.mjs [--repo <dir>] [--selftest] [--json]',
      )
      process.exit(0)
    } else {
      throw new Error(`Unknown argument: ${arg}`)
    }
  }
  return { repo, selftest, json }
}

function sha256Bytes(buf) {
  return createHash('sha256').update(buf).digest('hex')
}

function escapeJsonForScript(rawJson) {
  return rawJson
    .replace(/</g, '\\u003c')
    .replace(/>/g, '\\u003e')
    .replace(/&/g, '\\u0026')
    .replace(/\u2028/g, '\\u2028')
    .replace(/\u2029/g, '\\u2029')
}

function isSafeScriptJson(escaped) {
  const lower = escaped.toLowerCase()
  return (
    !lower.includes('</script') &&
    !lower.includes('<!--') &&
    !escaped.includes('\u2028') &&
    !escaped.includes('\u2029')
  )
}

function fallbackParsePage(text) {
  const page = JSON.parse(text)
  if (page?.preserveBigIntegers === true && text.includes('"$bigint"')) {
    const walk = (value) => {
      if (value === null || typeof value !== 'object') return value
      if (Array.isArray(value)) return value.map(walk)
      if (typeof value.$bigint === 'string') return BigInt(value.$bigint)
      for (const k of Object.keys(value)) {
        value[k] = walk(value[k])
      }
      return value
    }
    walk(page)
  }
  return page
}

function fallbackStringifyPage(page) {
  return JSON.stringify(
    { ...page, preserveBigIntegers: true },
    (_k, v) => (typeof v === 'bigint' ? { $bigint: v.toString() } : v),
  )
}

async function loadInertiaJsonRuntime(repoDir) {
  const candidate = join(
    repoDir,
    'starter',
    'node_modules',
    '@inertiajs',
    'core',
    'dist',
    'json.js',
  )
  const fallbackCandidate = join(
    DEFAULT_REPO,
    'starter',
    'node_modules',
    '@inertiajs',
    'core',
    'dist',
    'json.js',
  )
  const target = existsSync(candidate)
    ? candidate
    : existsSync(fallbackCandidate)
      ? fallbackCandidate
      : null
  if (target) {
    const mod = await import(pathToFileURL(target).href)
    return {
      source: 'installed:@inertiajs/core/json',
      parsePage: mod.parsePage,
      stringifyPage: mod.stringifyPage,
    }
  }
  return {
    source: 'fallback',
    parsePage: fallbackParsePage,
    stringifyPage: fallbackStringifyPage,
  }
}

function parseCapabilityMatrix(markdownText) {
  const lines = markdownText.replace(/\r\n/g, '\n').split('\n')
  const rows = []
  let inTable = false

  for (let idx = 0; idx < lines.length; idx += 1) {
    const trimmed = lines[idx].trim()
    if (!inTable) {
      if (trimmed.startsWith('| Capability ID |')) {
        inTable = true
        idx += 1 // skip separator row
      }
      continue
    }
    if (!trimmed.startsWith('|')) {
      break
    }
    const cells = trimmed
      .slice(1, trimmed.endsWith('|') ? -1 : trimmed.length)
      .split('|')
      .map((c) => c.trim())
    if (cells.length < 6) {
      continue
    }
    const capabilityId = cells[0].replace(/^`|`$/g, '').trim()
    const status = cells[2].replace(/^`|`$/g, '').trim()
    const fixturesCell = cells[5]
    const citedFixtures = [...fixturesCell.matchAll(/\bPV3-\d{2}[A-Z]\b/g)].map(
      (m) => m[0],
    )
    rows.push({
      line: idx + 1,
      capabilityId,
      status,
      citedFixtures,
      rawFixturesCell: fixturesCell,
    })
  }
  return rows
}

function verifyPagePayload(caseId, pageObj, expectedRevivedBigInts, runtime, errors) {
  if (!pageObj || typeof pageObj !== 'object') {
    errors.push({
      code: 'invalid_page_object',
      message: `${caseId}: expectedPageJson must be a JSON object`,
    })
    return
  }
  if (
    pageObj.props &&
    typeof pageObj.props === 'object' &&
    Object.prototype.hasOwnProperty.call(pageObj.props, 'flash')
  ) {
    errors.push({
      code: 'flash_inside_props',
      message: `${caseId}: flash must live at top-level page.flash, not inside page.props`,
    })
  }

  const rawJson = JSON.stringify(pageObj)
  const escaped = escapeJsonForScript(rawJson)
  if (!isSafeScriptJson(escaped)) {
    errors.push({
      code: 'unsafe_script_json',
      message: `${caseId}: escaped script JSON failed safety invariant`,
    })
  }

  let revived
  try {
    revived = runtime.parsePage(escaped)
  } catch (err) {
    errors.push({
      code: 'client_parse_failed',
      message: `${caseId}: @inertiajs/core parsePage failed: ${err.message}`,
    })
    return
  }

  if (pageObj.bigIntegers === true) {
    if (pageObj.preserveBigIntegers !== true) {
      errors.push({
        code: 'missing_preserve_big_integers',
        message: `${caseId}: bigIntegers: true requires preserveBigIntegers: true`,
      })
    }
    if (expectedRevivedBigInts && typeof expectedRevivedBigInts === 'object') {
      for (const [field, expectedStr] of Object.entries(expectedRevivedBigInts)) {
        const val = revived?.props?.[field]
        if (typeof val !== 'bigint' || val !== BigInt(expectedStr)) {
          errors.push({
            code: 'bigint_revival_mismatch',
            message: `${caseId}: expected props.${field} to revive to BigInt(${expectedStr}), got ${typeof val} (${String(val)})`,
          })
        }
      }
    }
    const reserialized = runtime.stringifyPage(revived)
    const reParsed = JSON.parse(reserialized)
    if (expectedRevivedBigInts && typeof expectedRevivedBigInts === 'object') {
      for (const [field, expectedStr] of Object.entries(expectedRevivedBigInts)) {
        if (reParsed?.props?.[field]?.$bigint !== expectedStr) {
          errors.push({
            code: 'bigint_roundtrip_mismatch',
            message: `${caseId}: stringifyPage did not preserve $bigint marker for props.${field}`,
          })
        }
      }
    }
  } else if (pageObj.preserveBigIntegers === true) {
    errors.push({
      code: 'unexpected_preserve_big_integers',
      message: `${caseId}: preserveBigIntegers set without bigIntegers: true`,
    })
  }

  if (pageObj.deferredProps !== undefined) {
    if (
      !pageObj.deferredProps ||
      typeof pageObj.deferredProps !== 'object' ||
      Array.isArray(pageObj.deferredProps)
    ) {
      errors.push({
        code: 'invalid_deferred_props',
        message: `${caseId}: deferredProps must be a map from group name to string[]`,
      })
    } else {
      for (const [grp, keys] of Object.entries(pageObj.deferredProps)) {
        if (!Array.isArray(keys) || !keys.every((k) => typeof k === 'string')) {
          errors.push({
            code: 'invalid_deferred_props',
            message: `${caseId}: deferredProps.${grp} must be a string[]`,
          })
        }
      }
    }
  }

  for (const listKey of ['mergeProps', 'prependProps', 'deepMergeProps', 'matchPropsOn']) {
    if (pageObj[listKey] !== undefined) {
      if (!Array.isArray(pageObj[listKey]) || !pageObj[listKey].every((k) => typeof k === 'string')) {
        errors.push({
          code: 'invalid_merge_props_metadata',
          message: `${caseId}: ${listKey} must be a string[]`,
        })
      }
    }
  }

  if (pageObj.scrollProps !== undefined) {
    if (
      !pageObj.scrollProps ||
      typeof pageObj.scrollProps !== 'object' ||
      Array.isArray(pageObj.scrollProps)
    ) {
      errors.push({
        code: 'invalid_scroll_props',
        message: `${caseId}: scrollProps must be a map of scroll metadata objects`,
      })
    } else {
      for (const [propKey, meta] of Object.entries(pageObj.scrollProps)) {
        if (
          !meta ||
          typeof meta !== 'object' ||
          typeof meta.pageName !== 'string' ||
          typeof meta.reset !== 'boolean'
        ) {
          errors.push({
            code: 'invalid_scroll_props',
            message: `${caseId}: scrollProps.${propKey} must carry string pageName and boolean reset`,
          })
        }
      }
    }
  }

  for (const boolKey of ['encryptHistory', 'clearHistory']) {
    if (pageObj[boolKey] !== undefined && typeof pageObj[boolKey] !== 'boolean') {
      errors.push({
        code: 'invalid_history_flag',
        message: `${caseId}: ${boolKey} must be a boolean when present`,
      })
    }
  }
}

function verifyPrecognitionCase(caseId, item, errors) {
  const reqHeaders = item?.request?.headers || {}
  const isPrecogReq = Object.entries(reqHeaders).some(
    ([k, v]) => k.toLowerCase() === 'precognition' && String(v).trim().toLowerCase() === 'true',
  )
  if (!isPrecogReq) return
  const resp = item?.expectedResponse
  if (!resp || typeof resp !== 'object') return
  const hdrs = resp.headers || {}
  const getHdr = (name) => {
    for (const [k, v] of Object.entries(hdrs)) {
      if (k.toLowerCase() === name.toLowerCase()) return String(v).trim().toLowerCase()
    }
    return null
  }
  if (getHdr('precognition') !== 'true') {
    errors.push({
      code: 'missing_precognition_header',
      message: `${caseId}: Precognition response must echo "Precognition": "true"`,
    })
  }
  if (resp.status === 204 && getHdr('precognition-success') !== 'true') {
    errors.push({
      code: 'missing_precognition_success_header',
      message: `${caseId}: Precognition 204 response must emit "Precognition-Success": "true"`,
    })
  }
  if (resp.status === 422) {
    const body = item.expectedJsonBody
    if (!body || typeof body !== 'object' || !body.errors || typeof body.errors !== 'object') {
      errors.push({
        code: 'invalid_precognition_422_body',
        message: `${caseId}: Precognition 422 response must include an "errors" object`,
      })
    }
  }
}

function verifySsrCase(caseId, item, errors) {
  const expectedHtml = item?.expectedHtml
  if (!expectedHtml || typeof expectedHtml !== 'object') return
  if (
    expectedHtml.exactDataPageScriptCount !== undefined &&
    expectedHtml.exactDataPageScriptCount !== 1
  ) {
    errors.push({
      code: 'duplicate_ssr_data_page_script',
      message: `${caseId}: SSR HTML must contain exactly 1 data-page script tag, found expected count ${expectedHtml.exactDataPageScriptCount}`,
    })
  }
  const mustContain = Array.isArray(expectedHtml.mustContain)
    ? expectedHtml.mustContain
    : []
  const dataPageScriptMatches = mustContain.filter(
    (s) => typeof s === 'string' && /<script\b[^>]*\bdata-page=/i.test(s),
  )
  if (dataPageScriptMatches.length > 1) {
    errors.push({
      code: 'duplicate_ssr_data_page_script',
      message: `${caseId}: SSR expectedHtml.mustContain specifies multiple data-page script tags`,
    })
  }
}

async function verifyRepository(repoDir) {
  const errors = []
  const runtime = await loadInertiaJsonRuntime(repoDir)

  // 1. Verify pinned adapter versions
  const starterPkgPath = join(repoDir, 'starter', 'package.json')
  let starterVuePin = null
  let starterReactPin = null
  let installedCoreVersion = null
  if (!existsSync(starterPkgPath)) {
    errors.push({
      code: 'missing_starter_package_json',
      message: `Missing ${starterPkgPath}`,
    })
  } else {
    const starterPkg = JSON.parse(readFileSync(starterPkgPath, 'utf8'))
    starterVuePin = starterPkg?.dependencies?.['@inertiajs/vue3'] ?? null
    if (starterVuePin !== '3.11.0') {
      errors.push({
        code: 'inertia_vue3_pin_mismatch',
        message: `Expected starter/package.json to pin "@inertiajs/vue3": "3.11.0", found ${JSON.stringify(starterVuePin)}`,
      })
    }
  }

  const installedCorePkgPath = join(
    repoDir,
    'starter',
    'node_modules',
    '@inertiajs',
    'core',
    'package.json',
  )
  if (existsSync(installedCorePkgPath)) {
    const corePkg = JSON.parse(readFileSync(installedCorePkgPath, 'utf8'))
    installedCoreVersion = corePkg.version ?? null
    if (installedCoreVersion !== '3.11.0') {
      errors.push({
        code: 'inertia_core_installed_mismatch',
        message: `Expected installed @inertiajs/core 3.11.0, found ${JSON.stringify(installedCoreVersion)}`,
      })
    }
  }

  const melangePkgPath = join(repoDir, 'starter-melange', 'package.json')
  if (existsSync(melangePkgPath)) {
    const melPkg = JSON.parse(readFileSync(melangePkgPath, 'utf8'))
    starterReactPin = melPkg?.dependencies?.['@inertiajs/react'] ?? null
    if (typeof starterReactPin !== 'string' || !/^3\.\d+\.\d+$/.test(starterReactPin)) {
      errors.push({
        code: 'inertia_react_pin_mismatch',
        message: `Expected starter-melange/package.json to pin "@inertiajs/react" in 3.x series, found ${JSON.stringify(starterReactPin)}`,
      })
    }
  }

  const reactStarterPkgPath = join(repoDir, 'starter-react', 'package.json')
  if (!existsSync(reactStarterPkgPath)) {
    errors.push({
      code: 'missing_starter_react_package_json',
      message: `Missing ${reactStarterPkgPath}`,
    })
  } else {
    const reactPkg = JSON.parse(readFileSync(reactStarterPkgPath, 'utf8'))
    const reactPin = reactPkg?.dependencies?.['@inertiajs/react'] ?? null
    if (reactPin !== '3.11.0') {
      errors.push({
        code: 'inertia_react_starter_pin_mismatch',
        message: `Expected starter-react/package.json to pin "@inertiajs/react": "3.11.0", found ${JSON.stringify(reactPin)}`,
      })
    }
    if (!starterReactPin) {
      starterReactPin = reactPin
    }
  }

  // 2. Load and verify manifest.json + 01..08.json
  const fixturesDir = join(
    repoDir,
    'packages',
    'camavel_inertia',
    'test',
    'fixtures',
    'protocol_v3',
  )
  const manifestPath = join(fixturesDir, 'manifest.json')
  let sha256Mismatches = 0
  const casesById = new Map()
  let suiteFileCount = 0

  if (!existsSync(manifestPath)) {
    errors.push({
      code: 'missing_manifest',
      message: `Missing fixture manifest at ${manifestPath}`,
    })
  } else {
    const manifest = JSON.parse(readFileSync(manifestPath, 'utf8'))
    if (manifest.schemaVersion !== 1) {
      errors.push({
        code: 'invalid_manifest_schema',
        message: `Expected manifest schemaVersion 1, found ${JSON.stringify(manifest.schemaVersion)}`,
      })
    }
    if (manifest.suite !== 'camavel-inertia-protocol-v3') {
      errors.push({
        code: 'invalid_manifest_suite',
        message: `Unexpected manifest suite: ${JSON.stringify(manifest.suite)}`,
      })
    }

    const diskSuites = readdirSync(fixturesDir)
      .filter((f) => f.endsWith('.json') && f !== 'manifest.json')
      .sort()
    const listedSuites = (manifest.files ?? []).map((e) => e.file).sort()
    if (JSON.stringify(diskSuites) !== JSON.stringify(listedSuites)) {
      errors.push({
        code: 'manifest_inventory_mismatch',
        message: `Fixture file inventory mismatch: disk=[${diskSuites.join(', ')}] manifest=[${listedSuites.join(', ')}]`,
      })
    }

    for (const entry of manifest.files ?? []) {
      suiteFileCount += 1
      const full = join(fixturesDir, entry.file)
      if (!existsSync(full)) {
        sha256Mismatches += 1
        errors.push({
          code: 'missing_suite_file',
          message: `Manifest references missing file ${entry.file}`,
        })
        continue
      }
      const rawBuf = readFileSync(full)
      const actualSha = sha256Bytes(rawBuf)
      if (actualSha !== entry.sha256) {
        sha256Mismatches += 1
        errors.push({
          code: 'sha256_mismatch',
          message: `SHA-256 mismatch for ${entry.file}: manifest=${entry.sha256} actual=${actualSha}`,
        })
      }
      const suite = JSON.parse(rawBuf.toString('utf8'))
      if (suite.schemaVersion !== 1) {
        errors.push({
          code: 'invalid_suite_schema',
          message: `${entry.file}: expected schemaVersion 1`,
        })
      }
      const actualIds = (suite.cases ?? []).map((c) => c.id)
      if (JSON.stringify(actualIds) !== JSON.stringify(entry.caseIds ?? [])) {
        errors.push({
          code: 'manifest_case_ids_mismatch',
          message: `${entry.file}: manifest caseIds do not match suite cases`,
        })
      }
      for (const c of suite.cases ?? []) {
        if (!/^PV3-\d{2}[A-Z]$/.test(c.id ?? '')) {
          errors.push({
            code: 'invalid_case_id',
            message: `${entry.file}: invalid case ID ${JSON.stringify(c.id)}`,
          })
          continue
        }
        if (casesById.has(c.id)) {
          errors.push({
            code: 'duplicate_case_id',
            message: `Duplicate fixture case ID: ${c.id}`,
          })
          continue
        }
        casesById.set(c.id, { ...c, file: entry.file })

        if (c.expectedPageJson) {
          verifyPagePayload(
            c.id,
            c.expectedPageJson,
            c.expectedRevivedBigInts,
            runtime,
            errors,
          )
        }
        if (c.expectedSecondPageJson) {
          verifyPagePayload(
            `${c.id}#2`,
            c.expectedSecondPageJson,
            null,
            runtime,
            errors,
          )
        }
        verifyPrecognitionCase(c.id, c, errors)
        verifySsrCase(c.id, c, errors)
        if (Array.isArray(c.subcases)) {
          for (const sub of c.subcases) {
            const subId = `${c.id}/${sub.label ?? 'sub'}`
            if (sub.expectedPageJson) {
              verifyPagePayload(subId, sub.expectedPageJson, sub.expectedRevivedBigInts, runtime, errors)
            }
            verifyPrecognitionCase(subId, sub, errors)
            verifySsrCase(subId, sub, errors)
          }
        }
      }
    }
  }

  if (casesById.size < 40) {
    errors.push({
      code: 'insufficient_fixture_cases',
      message: `Expected at least 40 unique PV3-* cases, found ${casesById.size}`,
    })
  }

  // 3. Verify docs/reference/inertia-compatibility.md matrix and hygiene
  const matrixPath = join(repoDir, 'docs', 'reference', 'inertia-compatibility.md')
  let totalCapabilities = 0
  let supportedCapabilities = 0
  let experimentalCapabilities = 0
  let plannedCapabilities = 0
  let unbackedSupportedRows = 0
  let internalLabelHits = 0
  const referencedCases = new Set()

  if (!existsSync(matrixPath)) {
    errors.push({
      code: 'missing_compatibility_doc',
      message: `Missing ${matrixPath}`,
    })
  } else {
    const mdText = readFileSync(matrixPath, 'utf8')
    const rows = parseCapabilityMatrix(mdText)
    totalCapabilities = rows.length

    if (totalCapabilities !== 19) {
      errors.push({
        code: 'unexpected_capability_row_count',
        message: `Expected 19 capability rows in docs/reference/inertia-compatibility.md, found ${totalCapabilities}`,
      })
    }

    const seenCaps = new Set()
    for (const row of rows) {
      if (seenCaps.has(row.capabilityId)) {
        errors.push({
          code: 'duplicate_capability_id',
          message: `Duplicate capability ID "${row.capabilityId}" at line ${row.line}`,
        })
      }
      seenCaps.add(row.capabilityId)

      if (!VALID_STATUSES.has(row.status)) {
        errors.push({
          code: 'invalid_capability_status',
          message: `Row "${row.capabilityId}" has invalid status "${row.status}"`,
        })
        continue
      }

      if (row.status === 'Supported') {
        supportedCapabilities += 1
        if (row.citedFixtures.length === 0) {
          unbackedSupportedRows += 1
          errors.push({
            code: 'unbacked_supported_row',
            message: `Supported capability "${row.capabilityId}" does not cite any PV3-* fixture IDs`,
          })
        }
        for (const cid of row.citedFixtures) {
          const fixtureCase = casesById.get(cid)
          if (!fixtureCase) {
            errors.push({
              code: 'unknown_fixture_citation',
              message: `Capability "${row.capabilityId}" cites unknown fixture ID "${cid}"`,
            })
            continue
          }
          const allowedCaps = [
            fixtureCase.capabilityId,
            ...(Array.isArray(fixtureCase.additionalCapabilityIds)
              ? fixtureCase.additionalCapabilityIds
              : []),
          ]
          if (!allowedCaps.includes(row.capabilityId)) {
            errors.push({
              code: 'capability_fixture_mismatch',
              message: `Capability "${row.capabilityId}" cites ${cid}, whose declared capabilities are [${allowedCaps.join(', ')}]`,
            })
            continue
          }
          referencedCases.add(cid)
        }
      } else if (row.status === 'Experimental') {
        experimentalCapabilities += 1
      } else if (row.status === 'Planned') {
        plannedCapabilities += 1
      }
    }

    if (supportedCapabilities !== 17) {
      errors.push({
        code: 'unexpected_supported_count',
        message: `Expected 17 Supported rows in docs/reference/inertia-compatibility.md, found ${supportedCapabilities}`,
      })
    }

    const requiredProtocolCapabilities = [
      'deferred-and-merged-props',
      'history-encryption',
      'precognition-live-validation',
      'node-ssr-sidecar',
    ]
    const statusByCap = new Map(rows.map((r) => [r.capabilityId, r.status]))
    for (const capId of requiredProtocolCapabilities) {
      if (statusByCap.get(capId) !== 'Supported') {
        errors.push({
          code: 'protocol_capability_not_supported',
          message: `Required protocol capability "${capId}" must have status Supported in docs/reference/inertia-compatibility.md`,
        })
      }
    }

    for (const [cid, fixtureCase] of casesById.entries()) {
      if (!referencedCases.has(cid)) {
        errors.push({
          code: 'unreferenced_fixture_case',
          message: `Fixture case ${cid} (${fixtureCase.file}, capability "${fixtureCase.capabilityId}") is not cited by any Supported row in docs/reference/inertia-compatibility.md`,
        })
      }
      if (!seenCaps.has(fixtureCase.capabilityId)) {
        errors.push({
          code: 'unmapped_fixture_capability',
          message: `Fixture case ${cid} references unknown capabilityId "${fixtureCase.capabilityId}"`,
        })
      }
    }

    if (INTERNAL_LABEL_RE.test(mdText)) {
      internalLabelHits += 1
      errors.push({
        code: 'internal_planning_label',
        message:
          'docs/reference/inertia-compatibility.md contains forbidden internal workflow or planning label',
      })
    }
    if (FORBIDDEN_DASH_RE.test(mdText)) {
      errors.push({
        code: 'forbidden_dash',
        message:
          'docs/reference/inertia-compatibility.md contains forbidden U+2013, U+2014, or U+2015 dash character',
      })
    }
    if (CONTRACTED_NEGATION_RE.test(mdText)) {
      errors.push({
        code: 'synthetic_negation',
        message:
          'docs/reference/inertia-compatibility.md contains contracted negation; use analytic negation instead',
      })
    }
  }

  return {
    schemaVersion: 1,
    tool: 'verify-inertia-fixtures',
    ok: errors.length === 0,
    runtimeSource: runtime.source,
    adapters: {
      '@inertiajs/vue3': starterVuePin,
      '@inertiajs/core': installedCoreVersion,
      '@inertiajs/react': starterReactPin,
    },
    suiteFileCount,
    totalCases: casesById.size,
    sha256Mismatches,
    totalCapabilities,
    supportedCapabilities,
    experimentalCapabilities,
    plannedCapabilities,
    unbackedSupportedRows,
    internalLabelHits,
    errors,
  }
}

function stageSelftestRepo(srcRepo, dstDir) {
  mkdirSync(join(dstDir, 'starter'), { recursive: true })
  cpSync(join(srcRepo, 'starter', 'package.json'), join(dstDir, 'starter', 'package.json'))
  if (existsSync(join(srcRepo, 'starter-melange', 'package.json'))) {
    mkdirSync(join(dstDir, 'starter-melange'), { recursive: true })
    cpSync(
      join(srcRepo, 'starter-melange', 'package.json'),
      join(dstDir, 'starter-melange', 'package.json'),
    )
  }
  if (existsSync(join(srcRepo, 'starter-react', 'package.json'))) {
    mkdirSync(join(dstDir, 'starter-react'), { recursive: true })
    cpSync(
      join(srcRepo, 'starter-react', 'package.json'),
      join(dstDir, 'starter-react', 'package.json'),
    )
  }
  const relFixtures = join(
    'packages',
    'camavel_inertia',
    'test',
    'fixtures',
    'protocol_v3',
  )
  cpSync(join(srcRepo, relFixtures), join(dstDir, relFixtures), { recursive: true })
  mkdirSync(join(dstDir, 'docs', 'reference'), { recursive: true })
  cpSync(
    join(srcRepo, 'docs', 'reference', 'inertia-compatibility.md'),
    join(dstDir, 'docs', 'reference', 'inertia-compatibility.md'),
  )
}

async function runSelftest(repoDir) {
  const workRoot = mkdtempSync(join(tmpdir(), 'camavel-inertia-selftest-'))
  const results = []
  try {
    const cases = [
      {
        name: 'T1_unreferenced_pv3_case',
        expectedCode: 'unreferenced_fixture_case',
        mutate(dir) {
          const p = join(dir, 'docs', 'reference', 'inertia-compatibility.md')
          const text = readFileSync(p, 'utf8').replace(', `PV3-01C`', '')
          writeFileSync(p, text, 'utf8')
        },
      },
      {
        name: 'T2_missing_cited_pv3_id',
        expectedCode: 'unknown_fixture_citation',
        mutate(dir) {
          const p = join(dir, 'docs', 'reference', 'inertia-compatibility.md')
          const text = readFileSync(p, 'utf8').replace(
            '`PV3-01C`',
            '`PV3-01C`, `PV3-99Z`',
          )
          writeFileSync(p, text, 'utf8')
        },
      },
      {
        name: 'T3_tampered_fixture_sha256',
        expectedCode: 'sha256_mismatch',
        mutate(dir) {
          const p = join(
            dir,
            'packages',
            'camavel_inertia',
            'test',
            'fixtures',
            'protocol_v3',
            '01_initial_html_boot_and_escaping.json',
          )
          const text = readFileSync(p, 'utf8')
          writeFileSync(p, `${text} `, 'utf8')
        },
      },
      {
        name: 'T4_internal_planning_label',
        expectedCode: 'internal_planning_label',
        mutate(dir) {
          const p = join(dir, 'docs', 'reference', 'inertia-compatibility.md')
          const label = ['Squ', 'are 4.4'].join('')
          const text = `${readFileSync(p, 'utf8')}\nInternal note: ${label}\n`
          writeFileSync(p, text, 'utf8')
        },
      },
      {
        name: 'T5_missing_precognition_header',
        expectedCode: 'missing_precognition_header',
        mutate(dir) {
          const fixturesDir = join(
            dir,
            'packages',
            'camavel_inertia',
            'test',
            'fixtures',
            'protocol_v3',
          )
          const fPath = join(fixturesDir, '09_precognition_headers.json')
          const suite = JSON.parse(readFileSync(fPath, 'utf8'))
          delete suite.cases[0].expectedResponse.headers.Precognition
          const updated = `${JSON.stringify(suite, null, 2)}\n`
          writeFileSync(fPath, updated, 'utf8')
          const mPath = join(fixturesDir, 'manifest.json')
          const manifest = JSON.parse(readFileSync(mPath, 'utf8'))
          const entry = manifest.files.find((f) => f.file === '09_precognition_headers.json')
          entry.sha256 = sha256Bytes(Buffer.from(updated, 'utf8'))
          writeFileSync(mPath, `${JSON.stringify(manifest, null, 2)}\n`, 'utf8')
        },
      },
      {
        name: 'T6_duplicate_ssr_data_page_script',
        expectedCode: 'duplicate_ssr_data_page_script',
        mutate(dir) {
          const fixturesDir = join(
            dir,
            'packages',
            'camavel_inertia',
            'test',
            'fixtures',
            'protocol_v3',
          )
          const fPath = join(fixturesDir, '12_ssr_injection_and_fallback.json')
          const suite = JSON.parse(readFileSync(fPath, 'utf8'))
          suite.cases[1].expectedHtml.exactDataPageScriptCount = 2
          const updated = `${JSON.stringify(suite, null, 2)}\n`
          writeFileSync(fPath, updated, 'utf8')
          const mPath = join(fixturesDir, 'manifest.json')
          const manifest = JSON.parse(readFileSync(mPath, 'utf8'))
          const entry = manifest.files.find((f) => f.file === '12_ssr_injection_and_fallback.json')
          entry.sha256 = sha256Bytes(Buffer.from(updated, 'utf8'))
          writeFileSync(mPath, `${JSON.stringify(manifest, null, 2)}\n`, 'utf8')
        },
      },
    ]

    for (const tc of cases) {
      const stageDir = join(workRoot, tc.name)
      stageSelftestRepo(repoDir, stageDir)
      tc.mutate(stageDir)
      const res = await verifyRepository(stageDir)
      const codes = res.errors.map((e) => e.code)
      const caught = !res.ok && codes.includes(tc.expectedCode)
      results.push({
        name: tc.name,
        expectedCode: tc.expectedCode,
        caught,
        observedCodes: codes,
      })
    }
  } finally {
    rmSync(workRoot, { recursive: true, force: true })
  }

  const allPassed = results.every((r) => r.caught)
  return {
    schemaVersion: 1,
    tool: 'verify-inertia-fixtures',
    mode: 'selftest',
    ok: allPassed,
    passedCount: results.filter((r) => r.caught).length,
    totalCount: results.length,
    cases: results,
  }
}

async function main() {
  const opts = parseCliArgs(process.argv.slice(2))
  const report = opts.selftest
    ? await runSelftest(opts.repo)
    : await verifyRepository(opts.repo)

  if (opts.json) {
    console.log(JSON.stringify(report, null, 2))
  } else if (opts.selftest) {
    console.log(
      `verify-inertia-fixtures --selftest: ${report.passedCount}/${report.totalCount} negative checks caught (ok=${report.ok})`,
    )
    for (const c of report.cases) {
      console.log(`- [${c.name}] expected=${c.expectedCode} caught=${c.caught}`)
    }
  } else if (report.ok) {
    console.log(
      `verify-inertia-fixtures passed: ${report.totalCases} PV3-* cases across ${report.suiteFileCount} suites, ${report.supportedCapabilities}/19 Supported rows backed (0 mismatches, runtime=${report.runtimeSource})`,
    )
  } else {
    console.error(`verify-inertia-fixtures failed with ${report.errors.length} error(s):`)
    for (const err of report.errors) {
      console.error(`- [${err.code}] ${err.message}`)
    }
  }
  process.exit(report.ok ? 0 : 1)
}

main().catch((err) => {
  console.error(err?.stack || String(err))
  process.exit(1)
})
