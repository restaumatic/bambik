// The floor plan as it starts: a drag is a confirmation, so nothing of the
// hall changes while a table is carried and everything is decided when it
// is let go (`dragged`, then `action @"Table grabbed" dropTable`).
const table = n => `[...document.querySelectorAll('.hall .table')].find(t => t.textContent === '${n}')`
const stands = n => `${table(n)}.getAttribute('transform')`
const ghost = `(document.querySelector('.hall .ghost')?.getAttribute('transform') ?? null)`
const blocked = `!!document.querySelector('.hall .ghost.blocked')`
// a pointer event on table `n`, `dx` and `dy` of the plan's units from its centre
const point = (type, n, dx = 0, dy = 0) => `(() => {
  const target = ${table(n)}
  const box = target.querySelector('circle').getBoundingClientRect()
  const unit = document.querySelector('.hall').getBoundingClientRect().width / 600
  const init = { bubbles: true, cancelable: true, button: 0, clientX: box.left + box.width / 2 + ${dx} * unit, clientY: box.top + box.height / 2 + ${dy} * unit }
  ;(${JSON.stringify(type)} === 'pointerdown' ? target : window).dispatchEvent(new PointerEvent(${JSON.stringify(type)}, init))
})()`
const escape = `window.dispatchEvent(new KeyboardEvent('keydown', { key: 'Escape', bubbles: true }))`

export const tests = [
  { name: 'a table carried stands, on the grid, where it was let go', run: async ({ ev, text, sleep, assert }) => {
    await ev(point('pointerdown', 5))
    assert.equal(await ev(ghost), 'translate(140.0 260.0)', 'the outline appears where the table stands')
    await ev(point('pointermove', 5, 163, -57))
    assert.equal(await ev(ghost), 'translate(300.0 200.0)', 'the outline follows the pointer, on the grid')
    assert.equal(await ev(stands(5)), 'translate(140.0 260.0)', 'the table has not moved yet')
    assert.includes(await text(), 'Drag a table to move it', 'and nothing is picked yet')
    await ev(point('pointerup', 5, 163, -57)); await sleep(100)
    assert.equal(await ev(ghost), null, 'the outline is gone')
    assert.equal(await ev(stands(5)), 'translate(300.0 200.0)', 'the table stands where it was let go')
    assert.includes(await text(), 'Table 5 seats 4 and is free.', 'and is the picked one')
  } },
  { name: 'a table cannot be put down on another, nor outside the hall', run: async ({ ev, sleep, assert }) => {
    await ev(point('pointerdown', 1))
    await ev(point('pointermove', 1, 120, 0))
    assert.equal(await ev(blocked), true, 'the outline says the spot is taken')
    await ev(point('pointerup', 1, 120, 0)); await sleep(100)
    assert.equal(await ev(stands(1)), 'translate(80.0 80.0)', 'the table stays where it was')
    await ev(point('pointerdown', 1))
    await ev(point('pointermove', 1, -200, 100))
    assert.equal(await ev(blocked), true, 'outside the hall the outline says no')
    await ev(point('pointerup', 1, -200, 100)); await sleep(100)
    assert.equal(await ev(stands(1)), 'translate(80.0 80.0)', 'and the table stays')
  } },
  { name: 'Escape leaves the table where it was, picking nothing', run: async ({ ev, text, sleep, assert }) => {
    await ev(point('pointerdown', 3))
    await ev(point('pointermove', 3, 60, 120))
    await ev(escape); await sleep(100)
    assert.equal(await ev(ghost), null, 'the outline is gone')
    await ev(point('pointerup', 3, 60, 120)); await sleep(100)
    assert.equal(await ev(stands(3)), 'translate(340.0 100.0)', 'the table has not moved')
    assert.includes(await text(), 'Drag a table to move it', 'and nothing is picked')
  } },
  { name: 'a press picks a table, and guests are seated at the picked one', run: async ({ click, ev, text, sleep, assert }) => {
    await ev(point('pointerdown', 3))
    await ev(point('pointerup', 3)); await sleep(100)
    assert.equal(await ev(stands(3)), 'translate(340.0 100.0)', 'a press let go at once moves nothing')
    assert.includes(await text(), 'Table 3 seats 4 and is free.', 'the table is picked')
    assert.includes(await text(), '8 of 26 seats taken', 'two parties are in')
    await click('Seat guests')
    assert.equal(await ev(`${table(3)}.classList.contains('seated')`), true, 'the table has a party')
    assert.includes(await text(), '12 of 26 seats taken', 'its seats count as taken')
    await click('Clear table')
    assert.includes(await text(), '8 of 26 seats taken', 'and are free again')
  } },
]
