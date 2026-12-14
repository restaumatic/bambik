// Experiment model-folds: the bid slider's edit is a request (`edits @l`).
const bid = n => `(() => { const s = document.querySelector('md-slider'); s.value = ${n}; s.dispatchEvent(new Event('input', { bubbles: true })); s.dispatchEvent(new Event('change', { bubbles: true })) })()`
export const tests = [
  { name: 'the top follows a bid raised and stays when the bid is lowered', run: async ({ ev, text, sleep, assert }) => {
    await ev(bid(300)); await sleep(400)
    assert.includes(await text(), 'Highest bid so far: $300', 'the top is raised')
    await ev(bid(100)); await sleep(400)
    const t = await text()
    assert.includes(t, 'Your current bid: $100', 'the bid is lowered')
    assert.includes(t, 'Highest bid so far: $300', 'the top stays')
  } },
]
