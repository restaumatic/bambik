// Chains mounted unfed under a pulse at their head
// (`PUI Web [] {}`: pageReady, windowFocused, sentinel). Each assertion is
// one of the experiment's questions, stated as the answer it found.
import { byName } from '../../demos.mjs'

const names = ['focus-now', 'focus-or-ready', 'focus-counter', 'focus-load', 'focus-load-knot', 'focus-form', 'sentinel-load']
export const demos = names.map(n => `${n}-html`)
export const pages = names.map(n => ({ url: `/${byName(`${n}-html`).page}`, label: n }))

const demo = `[...document.querySelector('#demo-column').children].filter(n => n.id !== 'demo-note')`
const text = `${demo}.map(n => n.innerText).join('\\n').trim()`
const focus = `window.dispatchEvent(new Event('focus'))`

export const run = async ({ ev, session, assertEq, sleep, page }) => {
  await sleep(600)
  if (page === 'focus-now') {
    assertEq(await ev(text), '', `[${page}] under windowFocused alone nothing is drawn: no beat yet`)
    await ev(focus)
    const first = await ev(text)
    assertEq(/^It is \d\d:\d\d:\d\d in /.test(first), true, `[${page}] the first focus feeds the modelless chain`)
    await sleep(2200)
    assertEq(await ev(text), first, `[${page}] between beats the line stands (its own period is an hour)`)
    await ev(focus)
    assertEq(await ev(text) !== first, true, `[${page}] the next focus re-feeds it: the time is read again`)
  }
  if (page === 'focus-or-ready') {
    const first = await ev(text)
    assertEq(/^It is \d\d:\d\d:\d\d in /.test(first), true, `[${page}] two pulses merged by the +→× copairing: page ready draws the line`)
    await sleep(1200)
    await ev(focus)
    assertEq(await ev(text) !== first, true, `[${page}] and a focus re-feeds it`)
  }
  if (page === 'focus-counter') {
    assertEq(await ev(`document.querySelector('h2').innerText`), '0', `[${page}] a seeded knot draws with no beat at all: the point speaks at registration`)
    await ev(`document.querySelector('button').click()`)
    await ev(`document.querySelector('button').click()`)
    assertEq(await ev(`document.querySelector('h2').innerText`), '2', `[${page}] and runs`)
    await ev(`(() => { window.__writes = 0; new MutationObserver(m => { window.__writes += m.length }).observe(document.querySelector('#demo-column'), { subtree: true, childList: true, characterData: true, attributes: true }) })()`)
    await ev(focus)
    await sleep(200)
    assertEq(await ev(`document.querySelector('h2').innerText`), '2', `[${page}] a beat does not reach it: the count stands`)
    assertEq(await ev(`window.__writes`), 0, `[${page}] and nothing in the DOM is written`)
  }
  if (page === 'focus-load') {
    assertEq((await ev(text)).includes('Visit 1'), true, `[${page}] page ready runs the {}-fed load`)
    await ev(focus)
    await sleep(400)
    assertEq((await ev(text)).includes('Visit 2'), true, `[${page}] a focus runs it again: refetch on focus, no model`)
  }
  if (page === 'focus-load-knot') {
    const visitNo = async () => parseInt((await ev(text)).match(/Visit (\d+)/)[1])
    assertEq(await visitNo(), 1, `[${page}] the load lands and primes the knot`)
    // focusing the field focuses the window too: a beat of its own
    await ev(`document.querySelector('input').focus()`)
    await session.send('Input.insertText', { text: 'kept?' })
    await sleep(400)
    assertEq(await ev(`document.querySelector('input').value`), 'kept?', `[${page}] the knot holds an edit`)
    const before = await visitNo()
    await ev(focus)
    await sleep(400)
    assertEq(await visitNo(), before + 1, `[${page}] a focus re-runs the load, which lands on the knot again`)
    assertEq(await ev(`document.querySelector('input').value`), 'kept?', `[${page}] a field the user is in holds what is typed`)
    await ev(`document.querySelector('input').blur()`)
    await ev(focus)
    await sleep(400)
    assertEq(await visitNo(), before + 2, `[${page}] and again`)
    assertEq(await ev(`document.querySelector('input').value`), '', `[${page}] the knot's model is replaced whole: the edit is gone`)
  }
  if (page === 'focus-form') {
    await ev(`document.querySelector('input').focus()`)
    await session.send('Input.insertText', { text: 'Ann' })
    await sleep(200)
    assertEq(await ev(`document.querySelector('p').innerText`), 'Hello, Ann', `[${page}] a knotless form introduces its field and shows it`)
    await ev(`document.querySelector('input').blur()`)
    await ev(focus)
    await sleep(200)
    assertEq(await ev(`document.querySelector('input').value`), 'Ann', `[${page}] a beat re-feeds {} and the introduced field keeps what was typed: the seed is not replayed`)
    assertEq(await ev(`document.querySelector('p').innerText`), 'Hello, Ann', `[${page}] and the line below still reads it`)
  }
  if (page === 'sentinel-load') {
    assertEq(await ev(`${demo}[0].tagName + ':' + ${demo}[0].childNodes.length`), 'DIV:0', `[${page}] the sentinel stands where the word stands: first in the page`)
    assertEq(await ev(`document.querySelector('h2').innerText`), 'Page 1', `[${page}] in view at the start, it gives one beat: the first page`)
    assertEq(await ev(`document.querySelectorAll('li').length`), 40, `[${page}] forty rows`)
    await ev(`document.querySelector('li:last-child').scrollIntoView()`)
    await sleep(600)
    assertEq(await ev(`document.querySelector('h2').innerText`), 'Page 1', `[${page}] the end of the list scrolled into view gives no beat: the sentinel is not there`)
    await ev(`document.querySelector('#page-header').scrollIntoView()`)
    await sleep(600)
    assertEq(await ev(`document.querySelector('h2').innerText`), 'Page 2', `[${page}] back at the top it beats again`)
    assertEq(await ev(`document.querySelectorAll('li').length`), 40, `[${page}] and the page is replaced, not appended to: no model holds the rows`)
    assertEq(await ev(`document.querySelector('li').innerText`), 'Row 41', `[${page}] the server's cursor moved, the application's did not exist`)
  }
}
