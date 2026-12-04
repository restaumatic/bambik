// Applications mounted unfed under a pulse at their head (`PUI Web [] {}`:
// pageReady, windowFocused, sentinel), on the real DOM: a beat re-feeds a
// chain with no model, re-runs a load, lands a load on a knot again, and a
// sentinel beats where it stands.
import { byName } from '../../demos.mjs'

const names = ['at-a-glance', 'fresh-on-return', 'back-to-saved', 'back-to-top']
export const demos = names.map(n => `${n}-html`)
export const pages = names.map(n => ({ url: `/${byName(`${n}-html`).page}`, label: n }))

const q = sel => `document.querySelector('#demo-column ${sel}').innerText`
const focus = `window.dispatchEvent(new Event('focus'))`
const click = caption => `[...document.querySelectorAll('#demo-column button')].find(b => b.innerText === '${caption}').click()`

export const run = async ({ ev, session, assertEq, sleep, page }) => {
  await sleep(900)
  if (page === 'at-a-glance') {
    const first = await ev(q('.figure'))
    assertEq(/^\d\d:\d\d:\d\d$/.test(first), true, `[${page}] page ready draws the time`)
    await sleep(2200)
    assertEq(await ev(q('.figure')), first, `[${page}] nothing ticks between beats`)
    await ev(focus)
    assertEq(await ev(q('.figure')) !== first, true, `[${page}] a window focus reads the time again`)
  }
  if (page === 'fresh-on-return') {
    assertEq(await ev(`document.querySelectorAll('#demo-column tr').length`), 4, `[${page}] page ready runs the load: four rates`)
    assertEq((await ev(q('.caption'))).startsWith('Fetched once'), true, `[${page}] fetched once`)
    await ev(focus)
    await sleep(900)
    assertEq((await ev(q('.caption'))).startsWith('Fetched 2 times'), true, `[${page}] a window focus runs it again`)
    assertEq(await ev(`document.querySelectorAll('#demo-column tr').length`), 4, `[${page}] the rows are re-fed in place`)
  }
  if (page === 'back-to-saved') {
    assertEq(await ev(q('.figure')), 'A table for 2', `[${page}] the load lands the server's booking on the knot`)
    await ev(click('One more'))
    assertEq(await ev(q('.figure')), 'A table for 3', `[${page}] the knot runs`)
    assertEq((await ev(q('.caption'))).startsWith('Not saved'), true, `[${page}] and says the change is not saved`)
    await ev(focus)
    await sleep(700)
    assertEq(await ev(q('.figure')), 'A table for 2', `[${page}] a window focus lands the load again: the unsaved change is gone`)
    await ev(click('One more'))
    await ev(click('One more'))
    await ev(click('Save'))
    await sleep(700)
    assertEq(await ev(q('.caption')), 'Saved.', `[${page}] saved`)
    await ev(focus)
    await sleep(700)
    assertEq(await ev(q('.figure')), 'A table for 4', `[${page}] and a saved change survives the next beat`)
  }
  if (page === 'back-to-top') {
    assertEq(await ev(`document.querySelectorAll('#demo-column li').length`), 30, `[${page}] in view at the start, the sentinel gives one beat: thirty orders`)
    const first = await ev(q('li'))
    await ev(`document.querySelector('#demo-column li:last-child').scrollIntoView()`)
    await sleep(700)
    assertEq(await ev(q('li')), first, `[${page}] scrolling down fetches nothing`)
    await ev(`document.querySelector('#page-header').scrollIntoView()`)
    await sleep(900)
    assertEq(await ev(q('li')) !== first, true, `[${page}] back at the top it beats: newer orders`)
    assertEq(await ev(`document.querySelectorAll('#demo-column li').length`), 30, `[${page}] still the latest thirty`)
  }
}
