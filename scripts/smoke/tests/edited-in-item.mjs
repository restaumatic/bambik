// An editor in an item of a collection over a projection that joins its
// rows (`# edits @l` under `gatheredOf`), on the real DOM (shopping-cart:
// a line's quantity). What only the host can show: the edit leaves as a
// case, its transaction writes it back by key and the row is re-fed in
// place — the same row and the same field, which keeps the focus and
// what was typed — while the lines that read the row follow; a feed
// reaches a field that is not being edited; and a line whose key leaves
// the projection leaves the page.
import { byName } from '../../demos.mjs'

export const demos = ['shopping-cart-mdc3']
export const url = `/${byName('shopping-cart-mdc3').page}`

const column = `document.querySelector('#demo-column')`
const shelf = `[...${column}.querySelectorAll('md-list-item')]`
const onShelf = name => `${shelf}.map(e => e.textContent.trim()).find(t => t.startsWith('${name}')) ?? 'off the shelf'`
const row = `${column}.querySelector('tbody tr')`
const field = `${column}.querySelector('tbody tr md-filled-text-field')`
const cells = `[...${column}.querySelectorAll('tbody tr')].map(r => [...r.querySelectorAll('td')].map(d => d.textContent.trim()))`
const total = `${column}.querySelector('p').textContent.trim()`

export const run = async ({ ev, session, assertEq, sleep }) => {
  for (let i = 0; i < 40 && !(await ev(`${shelf}.length === 6`)); i++) await sleep(200)
  await sleep(500)
  const type = async text => {
    await ev(`(${field}.focus(), ${field}.select())`)
    await session.send('Input.insertText', { text })
    await sleep(400)
  }
  const seen = () => ev(`({ cells: ${cells}, total: ${total}, croissant: ${onShelf('Croissant')}, value: ${field}?.value ?? null, sameRow: ${row}?.__smokeTag === true, sameField: ${field}?.__smokeTag === true, focused: !!${field} && document.activeElement === ${field} })`)

  await ev(`${shelf}.find(e => e.textContent.trim().startsWith('Croissant')).click()`)
  await sleep(400)
  assertEq((await seen()).cells.map(line => [line[0], line[2]]), [['Croissant', '$3.20']], 'a unit added is a line of the cart')
  assertEq(await ev(`${field}.value`), '1', 'its quantity told in the field')
  await ev(`(${row}.__smokeTag = true, ${field}.__smokeTag = true)`)

  await type('2')
  let now = await seen()
  assertEq(now.cells[0][2], '$6.40', 'an edit of the quantity reaches the line that reads the row')
  assertEq(now.total, 'Total: $6.40', 'and is written back by key: the lines outside the collection follow')
  assertEq(now.croissant.endsWith('1 in stock'), true, 'the shelf with them')
  assertEq(now.sameRow && now.sameField, true, 'the row is re-fed in place: the same row and the same field')
  assertEq(now.focused, true, 'which keeps the focus')
  assertEq(now.value, '2', 'and what was typed')

  await type('7')
  now = await seen()
  assertEq(now.cells[0][2], '$22.40 · 4 more than in stock', 'a pane in the item follows the row: more than the shelf had')
  assertEq(now.croissant, 'off the shelf', 'the product leaves the shelf')

  await type('x')
  now = await seen()
  assertEq(now.cells[0][2], 'not a quantity', 'what cannot be read is kept as written and told')
  assertEq(now.value, 'x', 'the field still shows it')
  assertEq(now.total, 'Total: $0.00', 'counting no units')
  assertEq(now.croissant.endsWith('3 in stock'), true, 'all of them back on the shelf')

  await type('3')
  await ev(`${field}.blur()`)
  await ev(`${row}.querySelector('md-icon-button').click()`)
  await sleep(400)
  now = await seen()
  assertEq(now.total, 'Total: $6.40', 'the other interaction of the item still asks: a unit removed')
  assertEq(now.value, '2', 'and a feed reaches a field that is not being edited')
  assertEq(now.sameRow && now.sameField, true, 'the same row and field still')

  await type('0')
  now = await seen()
  assertEq(now.cells, [], 'a line whose key leaves the projection leaves the page')
  assertEq(now.total, 'Total: $0.00', 'the total with it')
  assertEq(now.croissant.endsWith('3 in stock'), true, 'its units back on the shelf')
}
