#!/usr/bin/env node
// Bambik smoke harness: serves the repo over HTTP, drives pages in headless
// Chrome via CDP, and runs the assertions in tests/*.mjs. Only what the laws
// cannot reach lives here: the leaf-law bench (every published component
// alone, including real input), the every-demo mount check, and the
// laws only `PUI Web` can show (`focusArray`'s item identity
// following the key in the DOM). The value-level laws live in test/ (`spago test`); an app's
// wiring is implied by them and its own code, so no demo is walked.
//
//   npm run smoke              # all tests (bundle the demos first:
//                              #   npm run bundle-demos)
//   npm run smoke -- leaf-laws # only test files whose name matches
//   SMOKE_JOBS=1 npm run smoke # one browser at a time (default 6)
//
// Chrome is discovered from $BAMBIK_CHROME, google-chrome, chromium, or
// chromium-browser, and always launched headless on an ephemeral debug port
// with an isolated throwaway profile — never the user's own browser.
import { createServer } from 'node:http'
import { existsSync, mkdtempSync, readFileSync, readdirSync, rmSync } from 'node:fs'
import { tmpdir } from 'node:os'
import path from 'node:path'
import { fileURLToPath, pathToFileURL } from 'node:url'
import { openSession } from './cdp.mjs'
import { launchChrome } from './chrome.mjs'
import { byName } from '../demos.mjs'

const here = path.dirname(fileURLToPath(import.meta.url))
const root = path.resolve(here, '../..')
const filter = process.argv[2]

const contentTypes = {
  '.html': 'text/html', '.js': 'text/javascript', '.css': 'text/css',
  '.json': 'application/json', '.svg': 'image/svg+xml', '.purs': 'text/plain',
}

const serve = () => new Promise(resolve => {
  const server = createServer((req, res) => {
    let file = path.join(root, decodeURIComponent(new URL(req.url, 'http://x').pathname))
    if (file.endsWith(path.sep) || (existsSync(file) && readdirSyncSafe(file))) file = path.join(file, 'index.html')
    try {
      const body = readFileSync(file)
      res.writeHead(200, { 'content-type': contentTypes[path.extname(file)] || 'application/octet-stream' })
      res.end(body)
    } catch {
      res.writeHead(404); res.end('not found')
    }
  })
  server.listen(0, '127.0.0.1', () => resolve(server))
})

const readdirSyncSafe = dir => {
  try { return readdirSync(dir).length >= 0 } catch { return false }
}

const main = async () => {
  const testsDir = path.join(here, 'tests')
  const testFiles = readdirSync(testsDir).filter(f => f.endsWith('.mjs'))
    .filter(f => !filter || f.includes(filter)).sort()
  if (testFiles.length === 0) {
    console.error(filter ? `no test matches "${filter}"` : 'no tests found')
    process.exit(1)
  }

  // every demo a selected test needs (by registry name) must be bundled
  const missing = new Set()
  const mods = []
  for (const f of testFiles) {
    const mod = await import(pathToFileURL(path.join(testsDir, f)))
    mods.push({ name: f.replace(/\.mjs$/, ''), mod })
    for (const name of mod.demos) {
      const { bundle } = byName(name)
      if (!existsSync(path.join(root, bundle))) missing.add(bundle)
    }
  }
  if (missing.size) {
    console.error('missing bundles:\n' + [...missing].map(b => `  ${b}`).join('\n'))
    console.error('bundle first: npm run bundle-demos')
    process.exit(1)
  }

  const server = await serve()
  const base = `http://127.0.0.1:${server.address().port}`

  // every page of every test is one unit; units run `jobs` at a time, each
  // worker with a Chrome of its own (a background tab is hidden, its timers
  // and frames throttled, so tabs of one browser cannot run side by side),
  // and report in order
  const jobs = Number(process.env.SMOKE_JOBS ?? 6)
  const units = mods.flatMap(({ name, mod }) =>
    (mod.pages ?? [{ url: mod.url }]).map(page => ({ name, mod, page })))
  const reports = units.map(() => null)
  let printed = 0
  const flush = () => {
    while (printed < units.length && reports[printed]) console.log(reports[printed++].join('\n'))
  }

  let failures = 0
  const runUnit = async (cdpBase, { name, mod, page }) => {
    const out = [`\n▶ ${name} (${page.url})`]
    const session = await openSession(cdpBase, base + page.url)
    await new Promise(r => setTimeout(r, 1200)) // page + MDC init
    const assertEq = (actual, expected, label) => {
      // `ev()` yields undefined when the page expression produced no value —
      // a selector that missed, a page that never mounted. JSON.stringify
      // maps undefined to undefined on BOTH sides, so a naive compare would
      // read that as a pass: an assertion that checks nothing. Reject it.
      if (actual === undefined || expected === undefined) {
        const which = actual === undefined && expected === undefined ? 'both sides are'
          : actual === undefined ? 'the actual value is' : 'the expected value is'
        out.push(`  FAIL ${label} — ${which} undefined (no value came back from the page; the assertion proves nothing)`)
        failures++
        return
      }
      const ok = JSON.stringify(actual) === JSON.stringify(expected)
      out.push(`  ${ok ? 'PASS' : 'FAIL'} ${label}${ok ? '' : ` — expected ${JSON.stringify(expected)}, got ${JSON.stringify(actual)}`}`)
      if (!ok) failures++
    }
    const sleep = ms => new Promise(r => setTimeout(r, ms))
    try {
      const open = url => openSession(cdpBase, base + url)
      await mod.run({ ev: session.ev, session, assertEq, sleep, open, page: page.label ?? page.url, log: line => out.push(line) })
    } catch (e) {
      out.push(`  FAIL ${name} crashed: ${e.message}`)
      failures++
    }
    await session.close()
    return out
  }

  const browsers = []
  try {
    let next = 0
    await Promise.all(Array.from({ length: Math.min(jobs, units.length) }, async () => {
      const profileDir = mkdtempSync(path.join(tmpdir(), 'bambik-smoke-'))
      const browser = { profileDir, ...(await launchChrome(profileDir)) }
      browsers.push(browser)
      while (next < units.length) {
        const i = next++
        reports[i] = await runUnit(browser.cdpBase, units[i])
        flush()
      }
    }))
  } finally {
    await Promise.all(browsers.map(async ({ proc, profileDir }) => {
      const gone = new Promise(r => proc.once('exit', r))
      proc.kill()
      await Promise.race([gone, new Promise(r => setTimeout(r, 3000))])
      // a browser that outlives the wait may still be writing its profile:
      // a throwaway directory left in the temp folder fails no run
      try { rmSync(profileDir, { recursive: true, force: true, maxRetries: 5, retryDelay: 200 }) } catch {}
    }))
    server.close()
  }

  console.log(failures ? `\n✖ ${failures} failure(s)` : '\n✓ all smoke tests passed')
  process.exit(failures ? 1 : 0)
}

main()
