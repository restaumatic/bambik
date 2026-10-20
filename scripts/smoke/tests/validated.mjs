// The validated datum (`filledTextFieldValidated @"Email"`, the field's
// verdict riding its value, kept true by `# settled checked`): on the
// registration twins, a blank form is not at fault at mount; pressing
// Register puts every required field at fault with its message in the
// catalogue's own error affordance; sound input clears it; the desk's
// refusal of a repeated address lands under the email field and leaves when
// the address is edited. Checked on the real DOM, since the laws say
// nothing about how a vocabulary draws a fault.
import { byName } from '../../demos.mjs'
export const demos = ['registration-mdc2', 'registration-mdc3']
export const pages = demos.map(d => ({ url: `/${byName(d).page}`, label: d }))

const press = name => `(() => {
  const b = [...document.querySelectorAll('#demo-column button, #demo-column md-filled-button')]
    .find(b => b.getAttribute('aria-label') === ${JSON.stringify(name)} || b.textContent.includes(${JSON.stringify(name)}))
  if (!b) return false
  b.click()
  return true
})()`
// the messages a user can read: MD3's error text on a field in error, or a
// visible alert beside the field
const messages = `(() => {
  const md3 = [...document.querySelectorAll('#demo-column md-filled-text-field[error]')].map(e => e.getAttribute('error-text'))
  const alerts = [...document.querySelectorAll('#demo-column [role=alert]')]
    .filter(e => e.offsetParent !== null && e.textContent.trim()).map(e => e.textContent.trim())
  return [...md3, ...alerts].sort()
})()`
const faulted = `[...document.querySelectorAll('#demo-column [name]')]
  .filter(h => h.hasAttribute('error') || h.getAttribute('aria-invalid') === 'true' || h.querySelector('[aria-invalid="true"]'))
  .map(h => h.getAttribute('name')).sort()`
const focus = field => `(() => {
  const h = document.querySelector('#demo-column [name=${JSON.stringify(field)}]')
  const f = h.matches('input, md-filled-text-field') ? h : h.querySelector('input')
  f.focus()
  return document.activeElement === f || document.activeElement === h
})()`
const valueOf = field => `(() => {
  const h = document.querySelector('#demo-column [name=${JSON.stringify(field)}]')
  return (h.matches('input, md-filled-text-field') ? h : h.querySelector('input')).value
})()`

export const run = async ({ ev, session, assertEq, sleep, page }) => {
  for (let i = 0; i < 25 && !(await ev(`!!document.querySelector('#demo-column [name="Email"]')`)); i++) await sleep(200)
  await sleep(400)
  const type = async (field, text) => {
    assertEq(await ev(focus(field)), true, `[${page}] ${field} takes the focus`)
    const selectAll = { key: 'a', code: 'KeyA', modifiers: 2, windowsVirtualKeyCode: 65 }
    await session.send('Input.dispatchKeyEvent', { type: 'rawKeyDown', ...selectAll })
    await session.send('Input.dispatchKeyEvent', { type: 'keyUp', ...selectAll })
    await session.send('Input.insertText', { text })
    await sleep(150)
  }

  assertEq(await ev(messages), [], `[${page}] a blank form shows no message at mount`)
  assertEq(await ev(faulted), [], `[${page}] no field is at fault at mount`)

  assertEq(await ev(press('Register')), true, `[${page}] Register is on screen`)
  await sleep(400)
  assertEq(await ev(messages), ['Enter the number of tickets', 'Enter your email', 'Enter your full name', 'Repeat your email'],
    `[${page}] pressing Register on a blank form tells every required field`)
  assertEq(await ev(faulted), ['Confirm email', 'Email', 'Full name', 'Tickets'], `[${page}] every required field is at fault`)

  await type('Full name', 'Ada Lovelace')
  await type('Email', 'ada@example')
  await type('Confirm email', 'ada@example.org')
  await type('Tickets', 'two')
  await sleep(200)
  assertEq(await ev(messages), ['Enter a valid email address', 'Enter a whole number', 'The two addresses differ'],
    `[${page}] a malformed address, a mismatch and a non-number each tell their own case`)

  await type('Email', 'ada@example.org')
  await type('Tickets', '2')
  await sleep(200)
  assertEq(await ev(messages), [], `[${page}] sound input clears every message`)
  assertEq(await ev(faulted), [], `[${page}] no field is at fault once the form is sound`)

  await ev(press('Register'))
  await sleep(1400)
  assertEq(await ev(valueOf('Full name')), '', `[${page}] a registration resets the form`)

  await type('Full name', 'Ada Lovelace')
  await type('Email', 'Ada@Example.org')
  await type('Confirm email', 'ada@example.org')
  await type('Tickets', '1')
  await ev(press('Register'))
  await sleep(1400)
  assertEq(await ev(messages), ['This address is already registered'], `[${page}] the desk's refusal lands under the email field`)
  assertEq(await ev(faulted), ['Email'], `[${page}] only the email is at fault after the refusal`)

  await type('Email', 'ada2@example.org')
  await sleep(200)
  assertEq(await ev(messages), ['The two addresses differ'], `[${page}] editing the address lets the refusal go`)
  assertEq(session.events.filter(e => e.kind !== 'warning' || !/starv/i.test(e.text)), [], `[${page}] the page ran clean`)
}
