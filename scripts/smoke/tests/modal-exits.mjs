// What becomes of a modal's case, on the real DOM: under `acknowledged`
// (flight-booker) the case ends with the dialog; under `continued`
// (weather) the dialog's "OK" lets the case go on as the one its exit
// names — the storm warning, once read, is concluded as the forecast — and a
// dialog closed any other way lets nothing go on. Both words also stand
// over a merge of modals (weather: two warnings continued, two station
// notices acknowledged).
import { byName } from '../../demos.mjs'

export const demos = ['flight-booker-mdc3', 'weather-mdc3']
export const pages = [
  { url: `/${byName('flight-booker-mdc3').page}`, label: 'flight-booker' },
  { url: `/${byName('weather-mdc3').page}`, label: 'weather' },
]

const column = `document.querySelector('#demo-column')`
const dialogs = `[...${column}.querySelectorAll('md-dialog')]`
const openTitled = `${dialogs}.filter(d => d.open).map(d => d.getAttribute('aria-label'))`
const ok = `(() => {
  const d = ${dialogs}.find(d => d.open)
  const b = d && [...d.querySelectorAll('[slot=actions] > *')].pop()
  if (!b) return false
  b.click()
  return true
})()`
const city = name => `(() => {
  const i = [...${column}.querySelectorAll('md-list-item')].find(i => i.textContent.trim() === ${JSON.stringify(name)})
  if (!i) return false
  i.click()
  return true
})()`
const book = `(() => {
  const b = [...${column}.querySelectorAll('md-filled-button')].find(b => b.textContent.includes('Book'))
  if (!b) return false
  b.click()
  return true
})()`
const text = `${column}.innerText`

export const run = async ({ ev, session, assertEq, sleep, page }) => {
  await sleep(600)
  if (page === 'flight-booker') {
    for (let i = 0; i < 25 && !(await ev(`!!${column}?.querySelector('md-filled-button')`)); i++) await sleep(200)
    assertEq(await ev(book), true, `[${page}] the Book button is on screen`)
    await sleep(400)
    assertEq(await ev(openTitled), ['Book'], `[${page}] acknowledged: its case opens the modal it titles`)
    assertEq(await ev(ok), true, `[${page}] acknowledged: the modal has its OK`)
    await sleep(400)
    assertEq(await ev(openTitled), [], `[${page}] acknowledged: the OK closes it`)
    return
  }
  for (let i = 0; i < 25 && !(await ev(`!!${column}?.querySelector('md-list-item')`)); i++) await sleep(200)
  const has = async s => (await ev(text)).includes(s)

  assertEq(await ev(city('Lisbon')), true, `[${page}] Lisbon is listed`)
  await sleep(1300)
  assertEq(await ev(openTitled), [], `[${page}] a plain forecast opens no modal`)
  assertEq(await has('in Lisbon'), true, `[${page}] a plain forecast is concluded as it arrives`)
  assertEq(await has('2 reports served'), true, `[${page}] and counted`)

  assertEq(await ev(city('Singapore')), true, `[${page}] Singapore is listed`)
  await sleep(1300)
  assertEq(await ev(openTitled), ['Weather warning'], `[${page}] continued: the warning opens the modal it titles`)
  assertEq(await has('Thunderstorm over Singapore'), true, `[${page}] continued: the modal shows the warning's payload`)
  assertEq(await has('in Lisbon'), true, `[${page}] continued: nothing is concluded while the modal is open`)
  await session.send('Input.dispatchKeyEvent', { type: 'keyDown', key: 'Escape', code: 'Escape', windowsVirtualKeyCode: 27 })
  await session.send('Input.dispatchKeyEvent', { type: 'keyUp', key: 'Escape', code: 'Escape', windowsVirtualKeyCode: 27 })
  await sleep(500)
  assertEq(await ev(openTitled), [], `[${page}] continued: Escape closes the modal`)
  assertEq(await has('in Lisbon') && await has('2 reports served'), true, `[${page}] continued: a modal closed without its OK lets nothing go on`)

  assertEq(await ev(city('Singapore')), true, `[${page}] Singapore is still listed`)
  await sleep(1300)
  assertEq(await ev(openTitled), ['Weather warning'], `[${page}] continued: the next warning opens the modal again`)
  assertEq(await ev(ok), true, `[${page}] continued: the modal has its OK`)
  await sleep(500)
  assertEq(await ev(openTitled), [], `[${page}] continued: the OK closes it`)
  assertEq(await has('Thunderstorm in Singapore'), true, `[${page}] continued: the warning goes on as the forecast its exit names`)
  assertEq(await has('3 reports served'), true, `[${page}] continued: and is concluded once`)

  // the same two words over a merge of modals: `continued` over the storm
  // and the heat warning, one exit for either; `acknowledged` over the two
  // station notices, each ending with its dialog
  assertEq(await ev(city('Cairo')), true, `[${page}] Cairo is listed`)
  await sleep(1300)
  assertEq(await ev(openTitled), ['Heat warning'], `[${page}] continued over a merge: the heat warning opens its own modal`)
  assertEq(await has('in Cairo. Drink water'), true, `[${page}] continued over a merge: the modal shows its payload`)
  assertEq(await ev(ok), true, `[${page}] continued over a merge: the modal has its OK`)
  await sleep(500)
  assertEq(await ev(openTitled), [], `[${page}] continued over a merge: the OK closes it`)
  assertEq(await has('Clear sky in Cairo') && await has('4 reports served'), true, `[${page}] continued over a merge: the heat warning goes on as the forecast`)

  for (const [name, title, line] of [['Nuuk', 'Station offline', 'Nuuk is not reporting'], ['Ushuaia', 'Station under maintenance', 'Ushuaia is under maintenance']]) {
    assertEq(await ev(city(name)), true, `[${page}] ${name} is listed`)
    await sleep(1300)
    assertEq(await ev(openTitled), [title], `[${page}] acknowledged over a merge: ${name}'s notice opens its own modal`)
    assertEq(await has(line), true, `[${page}] acknowledged over a merge: the modal shows its payload`)
    assertEq(await ev(ok), true, `[${page}] acknowledged over a merge: the modal has its OK`)
    await sleep(500)
    assertEq(await ev(openTitled), [], `[${page}] acknowledged over a merge: the OK closes it`)
    assertEq(await has('Clear sky in Cairo') && await has('4 reports served'), true, `[${page}] acknowledged over a merge: the case ends there, nothing concluded`)
  }
}
