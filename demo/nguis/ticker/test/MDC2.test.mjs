// Experiment model-folds: the action returns the up-to-date model and it
// overwrites whatever changed meanwhile — the ticks counted during the fetch
// are gone when the quote lands.
const ticks = t => Number(t.match(/(\d+) ticks? while watching/)[1])
export const tests = [
  { name: 'the quote overwrites the ticks counted during the fetch', run: async ({ click, text, sleep, assert }) => {
    await click('Watch'); await sleep(1000)
    await click('Fetch quote')
    const seen = []
    for (let k = 0; k < 16; k++) {
      const t = await text()
      seen.push({ ticks: ticks(t), quoted: t.includes('1 quote received') })
      await sleep(100)
    }
    const landed = seen.findIndex(s => s.quoted)
    assert.equal(landed > 0, true, 'the quote landed')
    assert.equal(seen[landed].ticks < seen[landed - 1].ticks, true, `the count fell back when it landed (${seen.map(s => s.ticks + (s.quoted ? 'q' : '')).join(' ')})`)
  } },
]
