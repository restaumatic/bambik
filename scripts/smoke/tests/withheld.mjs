// A clicked emitter is withheld while the run its click started is out,
// across a collection: a list row whose pick feeds an action after the
// list stays unavailable until the action's outcome has landed.
import { byName } from '../../demos.mjs'

export const demos = ['weather-mdc3', 'weather-mdc2']
export const pages = demos.map(d => ({ url: `/${byName(d).page}`, label: d }))

const row = n => `document.querySelectorAll('#demo-column md-list-item, #demo-column .mdc-deprecated-list-item')[${n}]`

export const run = async ({ ev, assertEq, sleep }) => {
  await sleep(900)
  await ev(`${row(1)}.click()`)
  await sleep(450)
  assertEq(await ev(`${row(1)}.hasAttribute('disabled')`), true, 'past the 300 ms, the picked row is still withheld: its forecast is being fetched')
  assertEq(await ev(`${row(2)}.hasAttribute('disabled')`), false, 'and no other row is')
  await sleep(900)
  assertEq(await ev(`${row(1)}.hasAttribute('disabled')`), false, 'let go when the forecast has landed')
}
