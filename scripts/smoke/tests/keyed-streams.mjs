// The collections fed one item at a time (`Dispatching`, `Accumulating`:
// `Data.Profunctor.Keyed`, *The forms*), on the real DOM. What only the
// host can show: an item is one run of nodes per key, re-fed in place
// and never rebuilt or removed, items stand in the order their keys
// first appeared, and what the collection emits reaches the line after
// it — the case passed on (`dispatchedOn`: departures' last update, the
// incident report's modal) or the whole array as a field
// (`accumulatedOn`: the scoreboard's summary).
import { byName } from '../../demos.mjs'

export const demos = ['departures-mdc3', 'scoreboard-mdc3', 'incident-report-mdc3']
export const pages = demos.map(name => ({ url: `/${byName(name).page}`, label: name.replace('-mdc3', '') }))

const column = `document.querySelector('#demo-column')`
const items = `[...${column}.querySelectorAll('md-list-item')]`
const texts = `${items}.map(e => e.textContent.trim())`
const tagFirst = `(() => { const first = ${items}[0]; first.__smokeTag = true; return first.textContent.trim() })()`
const tagged = `${items}.findIndex(e => e.__smokeTag === true)`
const line = start => `[...${column}.querySelectorAll('p')].map(e => e.textContent.trim()).find(t => t.startsWith('${start}')) ?? ''`

const until = async (ev, sleep, condition, tries = 40) => {
  for (let i = 0; i < tries && !(await ev(condition)); i++) await sleep(200)
}

const departures = async ({ ev, assertEq, sleep, page }) => {
  await until(ev, sleep, `${items}.length >= 2`)
  const early = await ev(texts)
  const code = (await ev(tagFirst)).split(' — ')[0]
  // five flights, one announced each second: every key comes round again
  await sleep(5600)
  const seen = await ev(`({ rows: ${texts}, at: ${tagged}, update: ${line('Last update')} })`)
  const codes = seen.rows.map(t => t.split(' — ')[0])
  assertEq(new Set(codes).size, codes.length, `[${page}] one item per key, however often the key comes round`)
  assertEq(codes.slice(0, early.length), early.map(t => t.split(' — ')[0]), `[${page}] items stand in the order their keys first appeared, none removed`)
  assertEq(seen.at, 0, `[${page}] a key that comes again re-feeds the same node`)
  assertEq(codes[0], code, `[${page}] which still shows its key`)
  const [, updated, status] = seen.update.match(/^Last update: (.+) → (.+)$/) ?? []
  assertEq(seen.rows.includes(`${updated} — ${status}`), true, `[${page}] the case passes on: the line after reads the item the board just showed`)
}

const scoreboard = async ({ ev, assertEq, sleep, page }) => {
  await until(ev, sleep, `${items}.length >= 3`)
  const first = await ev(tagFirst)
  await sleep(3600)
  const seen = await ev(`({ rows: ${texts}, at: ${tagged}, summary: ${line('3 teams')} })`)
  const points = text => Number(text.split(': ')[1])
  assertEq(seen.rows.length, 3, `[${page}] one item per key`)
  assertEq(seen.at, 0, `[${page}] a key that comes again re-feeds the same node`)
  assertEq(seen.rows[0].split(': ')[0], first.split(': ')[0], `[${page}] which still shows its key`)
  assertEq(points(seen.rows[0]) > points(first), true, `[${page}] and what it was last fed`)
  const [, leader, most] = seen.summary.match(/leading: (.+) \((\d+)\)$/) ?? []
  assertEq(seen.rows.includes(`${leader}: ${most}`), true, `[${page}] the whole array reaches the line after it: the leader it names is on the board`)
  assertEq(Math.max(...seen.rows.map(points)), Number(most), `[${page}] and is the highest of every item's latest`)
}

const incidentReport = async ({ ev, assertEq, sleep, page }) => {
  const file = `[...${column}.querySelectorAll('md-filled-button')].find(b => b.textContent.trim() === 'File the report')`
  const dialog = `${column}.querySelector('md-dialog')`
  await until(ev, sleep, `!!${file}`)
  await sleep(800)
  assertEq(await ev(texts), [], `[${page}] nothing listed before a report is filed`)

  await ev(`${file}.click()`)
  await until(ev, sleep, `${items}.length === 1`)
  await sleep(400)
  const first = await ev(tagFirst)
  assertEq(first.startsWith('IR-'), true, `[${page}] a report filed is listed by its reference`)
  assertEq(await ev(`${dialog}.open && ${dialog}.textContent.includes('${first.split(',')[0]}')`), true, `[${page}] the case passes on: the modal after the list tells the same report`)

  await ev(`${dialog}.querySelector('md-text-button').click()`)
  await sleep(1300)
  await ev(`${file}.click()`)
  await until(ev, sleep, `${items}.length === 2`)
  await sleep(400)
  const seen = await ev(`({ rows: ${texts}, at: ${tagged} })`)
  assertEq(seen.rows.length, 2, `[${page}] a second report is a second item`)
  assertEq(seen.rows[0], first, `[${page}] the first stands where it was`)
  assertEq(seen.at, 0, `[${page}] the same node, not rebuilt`)
  assertEq(await ev(`${dialog}.open && ${dialog}.textContent.includes('${(seen.rows[1] ?? '').split(',')[0]}')`), true, `[${page}] and the modal tells the second`)
}

export const run = async context =>
  ({ departures, scoreboard, 'incident-report': incidentReport })[context.page](context)
