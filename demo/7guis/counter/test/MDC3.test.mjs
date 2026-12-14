// Experiment model-folds: the button's payload is the model, folded by increment.
export const tests = [
  { name: 'each click counts once', run: async ({ click, text, sleep, assert }) => {
    await click('Count'); await sleep(400); await click('Count'); await sleep(400)
    assert.includes(await text(), '2', 'two clicks, two')
  } },
]
