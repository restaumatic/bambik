// Experiment model-folds: the load primes the knot with no landing; an
// estimate returns the up-to-date model, which overwrites an edit made
// while the estimate is out.
const typeRemark = text => `(() => { const f = [...document.querySelectorAll('md-filled-text-field')].find(e => e.label === 'Remarks'); f.value = ${JSON.stringify(text)}; f.dispatchEvent(new Event('input', { bubbles: true })); return f.value })()`
const remark = `[...document.querySelectorAll('md-filled-text-field')].find(e => e.label === 'Remarks').value`
const loaded = async ({ ev, sleep }) => {
  for (let i = 0; i < 40 && !(await ev(`[...document.querySelectorAll('md-filled-text-field')].length > 0`)); i++) await sleep(100)
  await sleep(1500)
}
export const tests = [
  { name: 'an edit during the estimate is overwritten', run: async ui => {
    const { click, text, sleep, ev, assert } = ui
    await loaded(ui)
    await click('Delivery'); await sleep(300)
    await click('Estimate distance')
    await ev(typeRemark('extra napkins'))
    assert.excludes(await text(), 'km', 'the estimate is still out')
    await sleep(1500)
    assert.includes(await text(), 'km', 'the distance landed')
    assert.equal(await ev(remark), 'Very spicy, please!', 'the remark was overwritten')
  } },
  { name: 'an address edited after its estimate forgets the estimate', run: async ui => {
    const { click, fill, text, sleep, assert } = ui
    await loaded(ui)
    await click('Delivery'); await sleep(300)
    await click('Estimate distance'); await sleep(1500)
    assert.includes(await text(), 'km', 'the distance landed')
    await fill('Address', 'Elsewhere 1')
    assert.excludes(await text(), 'km', 'the estimate is gone with its address')
  } },
  { name: 'submit tells the order submitted', run: async ui => {
    const { click, text, sleep, assert } = ui
    await loaded(ui)
    await click('Submit order'); await sleep(1600)
    assert.includes(await text(), 'Order submitted', 'told')
  } },
]
