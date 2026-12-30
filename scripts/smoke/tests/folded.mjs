// A line concluded by folds (`folded`, over the `]{` merge): the folds'
// initial values are the first row told, each case done changes its own
// fold's field alone, and the other's is kept.
import { byName } from '../../demos.mjs'

export const demos = ['door-tally-html']
export const pages = demos.map(d => ({ url: `/${byName(d).page}`, label: d }))

const line = `document.querySelector('#demo-column h4')?.textContent.trim()`
const button = (label) => `[...document.querySelectorAll('#demo-column button')].find(b => b.textContent.trim() === '${label}')`

export const run = async ({ ev, assertEq, sleep, page }) => {
  for (let i = 0; i < 25 && !(await ev(`!!${button('Adult in')}`)); i++) await sleep(200)
  await sleep(300)
  assertEq(await ev(line), '0 adults and 0 children inside', `[${page}] the folds' initial values are the first row`)
  const press = async (label) => { await ev(`${button(label)}.click()`); await sleep(700) }
  await press('Adult in')
  assertEq(await ev(line), '1 adults and 0 children inside', `[${page}] a case done changes its fold's field`)
  await press('Child in')
  await press('Child in')
  assertEq(await ev(line), '1 adults and 2 children inside', `[${page}] the other fold's field is kept`)
  await press('Adult out')
  await press('Adult out')
  assertEq(await ev(line), '0 adults and 2 children inside', `[${page}] the fold function decides what is next`)
}
