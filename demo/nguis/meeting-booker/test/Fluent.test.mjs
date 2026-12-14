// Experiment model-folds: the room dropdown's edit is a request (`edits @l`).
const seats = `(() => { const s = document.querySelector('fluent-slider'); return s ? [Number(s.max), Number(s.value)] : null })()`
export const tests = [
  { name: 'a room chosen sets the seats to its capacity', run: async ({ pick, ev, sleep, assert }) => {
    assert.equal(await ev(seats), null, 'no seats before a room')
    await pick('Room', 'Auditorium'); await sleep(400)
    const [max] = await ev(seats)
    assert.equal(max, 40, 'the auditorium seats 40')
    await pick('Room', 'Focus pod'); await sleep(400)
    const [podMax, podSeats] = await ev(seats)
    assert.equal(podMax, 4, 'the pod seats 4')
    assert.equal(podSeats <= 4, true, `no more attendees than seats (${podSeats})`)
  } },
]
