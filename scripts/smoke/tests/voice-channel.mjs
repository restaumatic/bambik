// The voice channel (`PUI.Chat.Voice`) against its own page in a real
// browser, the browser's speech taken over by stand-ins the test drives:
// what the channel answers a `say` with when the words are read through,
// when the person cuts in and when the reading fails; what it hears, that
// the person has begun to speak and what it takes for an echo; that a page
// loaded again keeps the call and hanging up ends it; and that only its own
// page is served. No sound is made and no LLM is asked; the turn's laws over
// a channel are test/Turn.purs's.
import http from 'node:http'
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

// a request as another site's page, or a program, would make it
const requested = (address, path, method, headers) => new Promise(resolve => {
  const { hostname, port } = new URL(address)
  const request = http.request({ host: hostname, port, path, method, headers }, response => {
    response.destroy()
    resolve(response.statusCode)
  })
  request.on('error', () => resolve('no answer'))
  request.end(method === 'POST' ? '{"text":"book it"}' : undefined)
})

export const run = async ({ ev, session, assertEq, sleep }) => {
  process.env.PUI_VOICE_PORT = '0'
  // the channel's own lines (the address, the transcript) are kept out of the report
  const log = console.log
  console.log = (...lines) => { if (!/^\x1b\[2m|The call is at/.test(String(lines[0]))) log(...lines) }
  const channel = await import(pathToFileURL(path.resolve(path.dirname(fileURLToPath(import.meta.url)), '../../../output/PUI.Chat.Voice/foreign.js')))
  const call = channel.served()
  const heard = []
  let stirred = 0
  let left = 0
  channel.heard(call)(text => () => heard.push(text))(() => stirred++)(() => left++)()
  const say = words => new Promise(resolve => channel.uttered(call)(words)(answer => () => resolve(answer))())
  const start = `document.getElementById('start').click()`
  try {
    const address = await call.listening
    const host = new URL(address).host
    await session.send('Page.enable')
    await session.send('Page.addScriptToEvaluateOnNewDocument', { source: standIns })
    await session.send('Page.navigate', { url: address })
    await sleep(400)

    const early = say('Welcome to the line.')
    await sleep(200)
    assertEq(await ev('window.__reading == null'), true, 'nothing is read before Start')
    await ev(start)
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
    await sleep(100)
    assertEq(stirred, 1, 'but the person is heard to have begun to speak')
    await ev(transcript('no wait make', false))
    await ev(transcript('no wait make it six', true))
    await sleep(200)
    assertEq(heard, ['no wait make it six'], 'a final transcript is heard')
    assertEq(stirred, 1, 'they begin to speak once for each thing they say')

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

    const failing = say('The fare is thirty-two zloty.')
    await sleep(200)
    await ev('window.__reading.onboundary({ charIndex: 4 })')
    await ev('window.__reading.onerror({ error: "network" })')
    assertEq(await failing, 'The', 'a reading that fails counts as cut off where the failure came, not as heard')

    assertEq(await requested(address, '/heard', 'POST', { origin: 'null', 'content-type': 'application/json' }), 403, 'a page of no origin is turned away, and the call goes on')
    assertEq(await requested(address, '/heard', 'POST', { origin: 'http://attacker.example', 'content-type': 'application/json' }), 403, "another site's page cannot speak for the person")
    assertEq(await requested(address, '/heard', 'POST', { host: `attacker.example:${new URL(address).port}`, 'content-type': 'application/json' }), 403, 'nor one that reaches this address under a name of its own')
    assertEq(await requested(address, '/events', 'GET', { 'sec-fetch-site': 'cross-site' }), 403, "nor take the words to say")
    assertEq(await requested(address, '/events', 'GET', { host }), 409, 'a second page is turned away while the first is open')
    await sleep(200)
    assertEq(heard.at(-1), 'stop', 'none of them was heard')

    const reloaded = say('One moment please.')
    await sleep(200)
    await session.send('Page.reload')
    assertEq(await reloaded, '', 'the page loaded again: the words under way are cut off with none heard')
    await sleep(2200)
    assertEq(left, 0, 'the page loaded again is not the person leaving')
    const again = say('Are you still there?')
    await sleep(300)
    assertEq(await ev('window.__reading == null'), true, 'the page loaded again reads nothing before Start')
    await ev(start)
    await sleep(300)
    await ev('window.__reading.onend()')
    assertEq(await again, 'Are you still there?', 'and goes on with the call once it is pressed')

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
