// The voice channel (`PUI.Chat.Voice`) against its own page in a real
// browser, the browser's speech taken over by stand-ins the test drives:
// what the channel answers a `say` with when the words are read through and
// when the person cuts in, what it hears, what it takes for an echo, and the
// person's leaving. No sound is made and no LLM is asked; the turn's laws
// over a channel are test/Turn.purs's.
import path from 'node:path'
import { fileURLToPath, pathToFileURL } from 'node:url'

export const demos = []
export const url = '/demo/index.html'

// stand-ins for speech: the reading under way is `__reading`, a recognizer
// started is `__recognizer`, and the test fires their events itself
const standIns = `
  window.SpeechSynthesisUtterance = class { constructor(text) { this.text = text } }
  Object.defineProperty(window, 'speechSynthesis', { configurable: true, value: {
    speak(utterance) { window.__reading = utterance; utterance.onstart?.() },
    cancel() { const utterance = window.__reading; window.__reading = null; if (utterance) setTimeout(() => utterance.onend?.(), 0) },
  } })
  window.SpeechRecognition = class { start() { window.__recognizer = this } stop() { this.onend?.() } }
`
const transcript = (text, final) =>
  `window.__recognizer.onresult({ resultIndex: 0, results: [Object.assign([{ transcript: ${JSON.stringify(text)} }], { isFinal: ${final} })] })`

export const run = async ({ ev, session, assertEq, sleep }) => {
  process.env.PUI_VOICE_PORT = '0'
  // the channel's own lines (the address, the transcript) are kept out of the report
  const log = console.log
  console.log = (...lines) => { if (!/^\x1b\[2m|The call is at/.test(String(lines[0]))) log(...lines) }
  const channel = await import(pathToFileURL(path.resolve(path.dirname(fileURLToPath(import.meta.url)), '../../../output/PUI.Chat.Voice/foreign.js')))
  const call = channel.served()
  const heard = []
  let left = 0
  channel.heard(call)(text => () => heard.push(text))(() => left++)()
  const say = words => new Promise(resolve => channel.uttered(call)(words)(answer => () => resolve(answer))())
  try {
    const address = await call.listening
    await session.send('Page.enable')
    await session.send('Page.addScriptToEvaluateOnNewDocument', { source: standIns })
    await session.send('Page.navigate', { url: address })
    await sleep(400)

    const early = say('Welcome to the line.')
    await sleep(200)
    assertEq(await ev('window.__reading == null'), true, 'nothing is read before Start')
    await ev(`document.getElementById('start').click()`)
    await sleep(300)
    assertEq(await ev('window.__reading.text'), 'Welcome to the line.', 'words said before Start are read once it is pressed')
    await ev('window.__reading.onend()')
    assertEq(await early, 'Welcome to the line.', 'read through: `say` answers with all its words')

    const cut = say('Shall I book the table for four at eight?')
    await sleep(200)
    await ev('window.__reading.onboundary({ charIndex: 8 })')
    await ev('window.__reading.onboundary({ charIndex: 13 })')
    await ev(transcript('no wait', false))
    assertEq(await cut, 'Shall I book', 'cut in on: `say` answers with the words read before the one under way')
    assertEq(await ev('window.__reading == null'), true, 'cut in on: the reading stops')
    assertEq(heard, [], 'a transcript still under way is not yet heard')
    await ev(transcript('no wait make it six', true))
    await sleep(200)
    assertEq(heard, ['no wait make it six'], 'a final transcript is heard')

    const echoed = say('Your table is booked for six.')
    await sleep(200)
    await ev(transcript('table is booked', true))
    await sleep(200)
    assertEq(heard, ['no wait make it six'], 'its own words are taken for an echo, and not heard')
    assertEq(await ev('window.__reading.text'), 'Your table is booked for six.', 'an echo does not cut in')
    await ev('window.__reading.onboundary({ charIndex: 0 })')
    await ev(`document.getElementById('headphones').checked = true`)
    await ev(transcript('booked', true))
    assertEq(await echoed, '', 'with headphones the same words cut in: in the first word, nothing was heard')
    await sleep(200)
    assertEq(heard, ['no wait make it six', 'booked'], 'with headphones the same words are heard')

    const unbounded = say('One two three four five six seven eight nine ten eleven twelve.')
    await sleep(1000)
    await ev(`document.getElementById('words').value = 'stop'; document.getElementById('typed').requestSubmit()`)
    const reckoned = await unbounded
    assertEq(reckoned !== '' && 'One two three four five six seven eight nine ten eleven twelve.'.startsWith(reckoned) && reckoned.length < 40, true,
      `a voice with no word boundaries: the words heard are reckoned from the time, to a word's end (${JSON.stringify(reckoned)})`)
    await sleep(200)
    assertEq(heard.at(-1), 'stop', 'typed words are heard, and cut in')

    const pending = say('Anything else?')
    await sleep(200)
    await ev(`document.getElementById('hang').click()`)
    assertEq(await pending !== 'Anything else?', true, 'hanging up cuts the words under way off')
    await sleep(200)
    assertEq(left, 1, 'hanging up is the person leaving, once')
    assertEq(await say('Hello?'), '', 'a `say` after they left answers with no words')
  } finally {
    console.log = log
    call.server.close()
    call.server.closeAllConnections()
  }
}
