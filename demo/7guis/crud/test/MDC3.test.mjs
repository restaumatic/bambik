// Experiment model-folds: a list pick is joined with the model it lands on.
export const tests = [
  { name: 'a pick then a delete removes the picked person', run: async ({ click, text, sleep, assert }) => {
    await click('Mustermann, Max'); await sleep(200)
    await click('Delete'); await sleep(400)
    const t = await text()
    assert.excludes(t, 'Mustermann, Max', 'Max is gone')
    assert.includes(t, 'Emil, Hans', 'Hans stays')
  } },
  { name: 'a filter that hides the picked person lets go of the pick', run: async ({ click, fill, text, sleep, assert }) => {
    await click('Mustermann, Max'); await sleep(200)
    assert.includes(await text(), 'Delete', 'a pick offers Delete')
    await fill('Surname prefix', 'T')
    const t = await text()
    assert.excludes(t, 'Mustermann, Max', 'Max is filtered out')
    assert.excludes(t, 'Delete', 'nothing is picked')
  } },
  { name: 'an update that moves the picked person out of the filter lets go of the pick', run: async ({ click, fill, text, sleep, assert }) => {
    await fill('Surname prefix', 'M')
    await click('Mustermann, Max'); await sleep(200)
    await fill('Name', 'Roman')
    await click('Update'); await sleep(300)
    assert.includes(await text(), 'Mustermann, Roman', 'the update shows')
    await fill('Surname', 'Tisch')
    await click('Update'); await sleep(300)
    const t = await text()
    assert.excludes(t, 'Roman', 'the updated person left the filtered list')
    assert.excludes(t, 'Delete', 'nothing is picked')
  } },
]
