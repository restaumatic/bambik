// EXPERIMENT (experiment/assigning): one snackbar owning two outcomes of
// two actions tells each in one slot.
import { byName } from '../../demos.mjs'

export const demos = ['order-form-mdc3']
export const pages = demos.map(d => ({ url: `/${byName(d).page}`, label: d }))

const button = label => `[...document.querySelectorAll('#demo-column *')].find(b => b.getAttribute && b.getAttribute('aria-label') === ${JSON.stringify(label)} || (b.tagName && b.tagName.endsWith('BUTTON') && b.textContent.trim().endsWith(${JSON.stringify(label)})))`
const open = `[...document.querySelectorAll('.md3-snackbar')].filter(d => getComputedStyle(d).visibility === 'visible').map(d => d.textContent)`

export const run = async ({ ev, assertEq, sleep }) => {
  await sleep(5500)
  assertEq(await ev(`document.querySelectorAll('.md3-snackbar').length`), 2, 'two snackbar slots: the load\'s and the shared one')
  await ev(`${button('Receipt')}.click()`)
  await sleep(2400)
  assertEq(JSON.stringify(await ev(open)), JSON.stringify(['Receipt printed']), 'the receipt is told')
  await ev(`${button('Submit order')}.click()`)
  await sleep(1400)
  assertEq(JSON.stringify(await ev(open)), JSON.stringify(['Order submitted']), 'the submission is told in the same slot')
  assertEq(await ev(`document.querySelectorAll('.md3-snackbar').length`), 2, 'still two slots')
}
