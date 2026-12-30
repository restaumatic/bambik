// Applications mounted unfed under a cue at their head (`PUI Web [] [ l :: {} ]`:
// pageReady, pageShown, windowFocused, sentinel), on the real DOM: a cue re-feeds a
// chain with no state, re-runs a load, lands a load on `looped` again, and a
// sentinel cues where it stands.
import { byName } from '../../demos.mjs'

const names = ['at-a-glance', 'fresh-on-return', 'back-to-saved', 'back-to-top']
export const demos = names.map(n => `${n}-html`)
export const pages = names.map(n => ({ url: `/${byName(`${n}-html`).page}`, label: n }))

const q = sel => `document.querySelector('#demo-column ${sel}').innerText`
const focus = `window.dispatchEvent(new Event('focus'))`
const visibility = state => `Object.defineProperty(document, 'visibilityState', { value: '${state}', configurable: true }); document.dispatchEvent(new Event('visibilitychange'))`
const shown = visibility('visible')
const disabled = caption => `[...document.querySelectorAll('#demo-column button')].find(b => b.innerText === '${caption}').disabled`
const click = caption => `[...document.querySelectorAll('#demo-column button')].find(b => b.innerText === '${caption}').click()`

export const run = async ({ ev, session, assertEq, sleep, page }) => {
  await sleep(900)
  if (page === 'at-a-glance') {
    const first = await ev(q('strong'))
    assertEq(/^\d\d:\d\d:\d\d$/.test(first), true, `[${page}] page ready draws the time`)
    await sleep(2200)
    assertEq(await ev(q('strong')), first, `[${page}] nothing ticks between cues`)
    await ev(focus)
    assertEq(await ev(q('strong')) !== first, true, `[${page}] a window focus reads the time again`)
  }
  if (page === 'fresh-on-return') {
    assertEq(await ev(`document.querySelectorAll('#demo-column tr').length`), 4, `[${page}] page ready runs the load: four rates`)
    const first = await ev(q('tbody'))
    await ev(visibility('hidden'))
    await sleep(900)
    assertEq(await ev(q('tbody')), first, `[${page}] the page hidden cues nothing`)
    await ev(shown)
    await sleep(900)
    assertEq(await ev(q('tbody')) !== first, true, `[${page}] the page shown again runs it again: the rates have moved`)
    assertEq(await ev(`document.querySelectorAll('#demo-column tr').length`), 4, `[${page}] the rows are re-fed in place`)
  }
  if (page === 'back-to-saved') {
    assertEq(await ev(q('strong')), 'A table for 2', `[${page}] the load lands the server's booking on \`looped\``)
    await ev(click('One more'))
    assertEq(await ev(q('strong')), 'A table for 3', `[${page}] \`looped\` runs`)
    assertEq((await ev(q('p:nth-of-type(2)'))).startsWith('Not saved'), true, `[${page}] and says the change is not saved`)
    await ev(focus)
    await sleep(700)
    assertEq(await ev(q('strong')), 'A table for 3', `[${page}] a window focus is not a return: the change stands`)
    await ev(shown)
    await sleep(700)
    assertEq(await ev(q('strong')), 'A table for 2', `[${page}] the page shown again lands the load again: the unsaved change is gone`)
    await ev(click('One more'))
    await ev(click('One more'))
    assertEq(await ev(q('strong')), 'A table for 3', `[${page}] the second click of a double click emits no case`)
    await sleep(400)
    await ev(click('One more'))
    await sleep(400)
    await ev(click('Save'))
    assertEq(await ev(disabled('Save')), true, `[${page}] the button whose click is being run is unavailable`)
    assertEq(await ev(disabled('One more')), false, `[${page}] and no other is`)
    await sleep(700)
    assertEq(await ev(disabled('Save')), false, `[${page}] available again when the run is over`)
    assertEq(await ev(q('p:nth-of-type(2)')), 'Saved.', `[${page}] saved`)
    await ev(shown)
    await sleep(700)
    assertEq(await ev(q('strong')), 'A table for 4', `[${page}] and a saved change survives the next cue`)
  }
  if (page === 'back-to-top') {
    assertEq(await ev(`document.querySelectorAll('#demo-column li').length`), 30, `[${page}] in view at the start, the sentinel gives one cue: thirty orders`)
    const first = await ev(q('li'))
    await ev(`document.querySelector('#demo-column li:last-child').scrollIntoView()`)
    await sleep(700)
    assertEq(await ev(q('li')), first, `[${page}] scrolling down fetches nothing`)
    await ev(`document.querySelector('#page-header').scrollIntoView()`)
    await sleep(900)
    assertEq(await ev(q('li')) !== first, true, `[${page}] back at the top it cues again: newer orders`)
    assertEq(await ev(`document.querySelectorAll('#demo-column li').length`), 30, `[${page}] still the latest thirty`)
  }
}
