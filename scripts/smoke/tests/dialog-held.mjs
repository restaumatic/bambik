// The interaction that opens a dialog is withheld for the whole of the dialog:
// while it is open, and let go once it is dismissed by the platform
// (Escape) or cancelled — the dismissal is the vocabulary's to report.
import { byName } from '../../demos.mjs'

export const demos = ['cashbox-mdc3', 'cashbox-mdc2']
export const pages = demos.map(d => ({ url: `/${byName(d).page}`, label: d }))

const opener = `[...document.querySelectorAll('#demo-column *')].find(e => /button/i.test(e.tagName) && !e.closest('md-dialog, .mdc-dialog') && (e.getAttribute('aria-label') === 'Refund a customer' || e.textContent.trim().endsWith('Refund a customer')))`
const withheld = `${opener}.hasAttribute('disabled')`
const open = `!!document.querySelector('#demo-column md-dialog[open], #demo-column .mdc-dialog--open')`
const cancel = `[...document.querySelectorAll('#demo-column md-dialog[open] [slot=actions] *, #demo-column .mdc-dialog--open .mdc-dialog__button')].find(b => b.textContent.trim().toLowerCase() === 'cancel')`

export const run = async ({ ev, session, assertEq, sleep, page }) => {
  for (let i = 0; i < 25 && !(await ev(`!!${opener}`)); i++) await sleep(200)
  await sleep(300)
  await ev(`${opener}.click()`)
  await sleep(600)
  assertEq(await ev(open), true, `[${page}] the dialog is open`)
  assertEq(await ev(withheld), true, `[${page}] past the 300 ms, the button that opened it is still withheld`)
  await session.send('Input.dispatchKeyEvent', { type: 'keyDown', key: 'Escape', code: 'Escape', windowsVirtualKeyCode: 27 })
  await session.send('Input.dispatchKeyEvent', { type: 'keyUp', key: 'Escape', code: 'Escape', windowsVirtualKeyCode: 27 })
  await sleep(800)
  assertEq(await ev(open), false, `[${page}] Escape closes it`)
  assertEq(await ev(withheld), false, `[${page}] and the button is let go`)
  await ev(`${opener}.click()`)
  await sleep(600)
  assertEq(await ev(withheld), true, `[${page}] opened again, withheld again`)
  await ev(`${cancel}.click()`)
  await sleep(800)
  assertEq(await ev(withheld), false, `[${page}] its Cancel lets the button go`)
}
