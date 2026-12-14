// Experiment model-folds: a pick and a confirmed deletion, each joined with the model.
export const tests = [
  { name: 'open, delete, confirm', run: async ({ click, text, sleep, assert }) => {
    await click('Lunch on Thursday?'); await sleep(300)
    assert.includes(await text(), 'ramen place', 'the message opened')
    await click('Delete message'); await sleep(400)
    assert.includes(await text(), 'will be gone for good', 'the dialog asks')
    await click('Delete message', 'will be gone for good'); await sleep(600)
    assert.excludes(await text(), 'Lunch on Thursday?', 'the message is gone')
  } },
]
