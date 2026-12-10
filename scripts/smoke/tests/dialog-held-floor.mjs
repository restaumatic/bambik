// `dialog-held` for the vocabularies whose dialog reports its dismissal by
// another event (the native `close`, Shoelace's `sl-after-hide`, Fluent's
// `toggle`): flight-booker's Book is withheld while its notice is open and
// let go once Escape or the notice's OK has closed it.
import { byName } from '../../demos.mjs'

export const demos = ['flight-booker-html', 'flight-booker-shoelace', 'flight-booker-fluent']
export const pages = demos.map(d => ({ url: `/${byName(d).page}`, label: d }))

const book = `[...document.querySelectorAll('#demo-column button, #demo-column sl-button, #demo-column fluent-button')].find(e => !e.closest('dialog, sl-dialog, fluent-dialog') && e.textContent.trim() === 'Book')`
const withheld = `${book}.hasAttribute('disabled')`
const ok = `[...document.querySelectorAll('#demo-column dialog button, #demo-column sl-dialog sl-button, #demo-column fluent-dialog fluent-button')].find(e => e.textContent.trim() === 'OK')`

export const run = async ({ ev, session, assertEq, sleep, page }) => {
  for (let i = 0; i < 25 && !(await ev(`!!${book}`)); i++) await sleep(200)
  await sleep(500)
  await ev(`${book}.click()`)
  await sleep(700)
  assertEq(await ev(withheld), true, `[${page}] past the 300 ms, Book is still withheld: its notice is open`)
  await session.send('Input.dispatchKeyEvent', { type: 'keyDown', key: 'Escape', code: 'Escape', windowsVirtualKeyCode: 27 })
  await session.send('Input.dispatchKeyEvent', { type: 'keyUp', key: 'Escape', code: 'Escape', windowsVirtualKeyCode: 27 })
  await sleep(1000)
  assertEq(await ev(withheld), false, `[${page}] Escape lets it go`)
  await ev(`${book}.click()`)
  await sleep(700)
  assertEq(await ev(withheld), true, `[${page}] opened again, withheld again`)
  await ev(`${ok}.click()`)
  await sleep(1000)
  assertEq(await ev(withheld), false, `[${page}] the notice's OK lets it go`)
}
