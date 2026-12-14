// Experiment model-folds: the diameter slider's edit is a request (`edits @l`),
// folded once in the application's one event block.
const point = (type, x, y, Ctor = 'PointerEvent') => `(() => { const s = document.querySelector('svg'); const r = s.getBoundingClientRect(); s.dispatchEvent(new ${Ctor}('${type}', { bubbles: true, cancelable: true, button: 0, clientX: r.left + ${x} * r.width / 500, clientY: r.top + ${y} * r.height / 300 })) })()`
const radius = `Number(document.querySelector('svg circle')?.getAttribute('r'))`
const slide = d => `(() => { const r = document.querySelector('input[type=range]'); r.value = '${d}'; r.dispatchEvent(new Event('input', { bubbles: true })); r.dispatchEvent(new Event('change', { bubbles: true })) })()`
export const tests = [
  { name: 'a diameter changed resizes the circle, and the adjustment is one undo step', run: async ({ click, ev, sleep, assert }) => {
    await ev(point('pointerdown', 100, 100)); await sleep(400)
    const drawn = await ev(radius)
    assert.equal(drawn, 20, 'a circle is drawn')
    await ev(point('pointermove', 100, 100)); await sleep(400)
    await ev(point('contextmenu', 100, 100, 'MouseEvent')); await sleep(400)
    await click('Adjust diameter..')
    await ev(slide(80)); await sleep(400)
    assert.equal(await ev(radius), 40, 'the circle follows the slider')
    await ev(slide(120)); await sleep(400)
    assert.equal(await ev(radius), 60, 'and follows it again')
    await click('Close')
    await click('Undo')
    assert.equal(await ev(radius), drawn, 'one undo takes the whole adjustment back')
    await click('Redo')
    assert.equal(await ev(radius), 60, 'and one redo brings it back')
  } },
]
