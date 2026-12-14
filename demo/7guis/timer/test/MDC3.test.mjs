// Experiment model-folds: Reset folds the stamped payload (model + time).
const elapsed = t => Number(t.match(/([\d.]+)s \/ 10\.0s/)[1])
export const tests = [
  { name: 'reset starts the run over', run: async ({ click, text, sleep, assert }) => {
    await sleep(2000)
    const before = elapsed(await text())
    assert.equal(before >= 1.5, true, `time ran (${before})`)
    await click('Reset'); await sleep(100)
    const after = elapsed(await text())
    assert.equal(after <= 0.5, true, `back near zero (${after})`)
  } },
]
