// A row held whole (`held`, alone under `folded`) with a status
// acknowledged in the line: an edit lands on the row through its case,
// the status tells its case and changes nothing, and is built once.
import { byName } from '../../demos.mjs'

export const demos = ['espresso-bar-mdc3']
export const pages = demos.map(d => ({ url: `/${byName(d).page}`, label: d }))

const summary = `document.querySelector('#demo-column p.md-typescale-body-medium')?.textContent ?? ''`
const snackbars = `[...document.querySelectorAll('.md3-snackbar')]`
const press = label => `[...document.querySelectorAll('#demo-column md-filled-button, #demo-column md-outlined-button, #demo-column md-text-button, #demo-column md-primary-tab')].find(b => b.textContent.includes('${label}')).click()`

export const run = async ({ ev, assertEq, sleep, page }) => {
  for (let i = 0; i < 25 && !(await ev(`!!${summary}`)); i++) await sleep(200)
  await sleep(500)
  assertEq((await ev(summary)).includes('Medium Cappuccino'), true, `[${page}] the held row's initial value is the first row`)
  assertEq(await ev(`${snackbars}.length`), 1, `[${page}] one status is built`)
  await ev(press('Latte'))
  await sleep(600)
  assertEq((await ev(summary)).includes('Medium Latte'), true, `[${page}] an edit lands on the held row`)
  await ev(press('Place order'))
  await sleep(1500)
  assertEq(await ev(`${snackbars}.filter(s => s.classList.contains('md3-snackbar--open')).map(s => s.textContent.trim())`), ['Order placed'], `[${page}] the status tells its case`)
  assertEq((await ev(summary)).includes('Medium Latte'), true, `[${page}] and changes nothing: the row stands`)
}
