// Experiment model-folds: an edit is a request (`edits @l`), folded once.
const value = i => `document.querySelectorAll('md-filled-text-field')[${i}].value`
export const tests = [
  { name: 'an edit of one field writes the other and leaves what was typed', run: async ({ fill, ev, assert }) => {
    await fill('Celsius', '100')
    assert.equal(await ev(value(1)), '212.0', 'Fahrenheit follows Celsius')
    assert.equal(await ev(value(0)), '100', 'Celsius stays as typed')
    await fill('Fahrenheit', '50')
    assert.equal(await ev(value(0)), '10.0', 'Celsius follows Fahrenheit')
    assert.equal(await ev(value(1)), '50', 'Fahrenheit stays as typed')
  } },
  { name: 'text that is no number changes nothing else', run: async ({ fill, ev, assert }) => {
    await fill('Celsius', '100')
    await fill('Celsius', 'warm')
    assert.equal(await ev(value(1)), '212.0', 'Fahrenheit keeps the last reading')
    assert.equal(await ev(value(0)), 'warm', 'Celsius stays as typed')
  } },
]
