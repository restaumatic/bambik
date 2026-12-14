// Experiment model-folds: the action's outcome is the model, the status folds it by identity.
export const tests = [
  { name: 'a charge is approved on the third attempt', run: async ({ click, text, sleep, assert }) => {
    await click('Charge card'); await sleep(2800)
    assert.includes(await text(), 'charged on attempt 3', 'approved')
  } },
]
