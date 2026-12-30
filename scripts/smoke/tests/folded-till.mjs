// One field folded from one case (`fold`, alone under `folded`): the
// fold's initial value is the first row, and each case done moves it.
import { byName } from '../../demos.mjs'

export const demos = ['cashbox-mdc3', 'cashbox-mdc2']
export const pages = demos.map(d => ({ url: `/${byName(d).page}`, label: d }))

const line = `[...document.querySelectorAll('#demo-column *')].map(e => e.textContent.trim()).find(t => /^Till balance: €\\d+$/.test(t))`
const deposit = `[...document.querySelectorAll('#demo-column *')].find(e => /button/i.test(e.tagName) && (e.getAttribute('aria-label') === 'Take a deposit' || e.textContent.trim().endsWith('Take a deposit')))`

export const run = async ({ ev, assertEq, sleep, page }) => {
  for (let i = 0; i < 25 && !(await ev(`!!${deposit}`)); i++) await sleep(200)
  await sleep(300)
  assertEq(await ev(line), 'Till balance: €200', `[${page}] the fold's initial value is the first row`)
  await ev(`${deposit}.click()`)
  await sleep(800)
  assertEq(await ev(line), 'Till balance: €250', `[${page}] a case done moves the fold's field`)
  await ev(`${deposit}.click()`)
  await sleep(800)
  assertEq(await ev(line), 'Till balance: €300', `[${page}] and again, from what the field was`)
}
