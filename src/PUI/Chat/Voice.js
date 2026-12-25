import http from 'node:http'

// The page of a call. It keeps nothing of the conversation but a log to
// read: every word heard is posted to the process, and every word to say
// comes from it (`/events`).
const page = `<!doctype html>
<html lang="en">
<meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Call</title>
<style>
  body { font: 16px/1.5 system-ui, sans-serif; max-width: 40rem; margin: 2rem auto; padding: 0 1rem; }
  ol { list-style: none; padding: 0; }
  li { margin: .4rem 0; }
  li b { display: inline-block; min-width: 3rem; }
  li.cut span::after { content: ' —'; }
  form { display: flex; gap: .5rem; }
  input[type=text] { flex: 1; font: inherit; padding: .3rem; }
  button { font: inherit; padding: .3rem .8rem; }
  #status { color: #555; }
</style>
<h1>Call</h1>
<p id="status">Press Start, allow the microphone, and speak. You can cut in while you are being spoken to.</p>
<p>
  <button id="start">Start</button>
  <button id="hang" hidden>Hang up</button>
  <label><input type="checkbox" id="headphones"> Headphones</label>
</p>
<ol id="log" aria-live="polite"></ol>
<form id="typed" hidden>
  <input type="text" id="words" placeholder="or type what you would say" autocomplete="off">
  <button>Say</button>
</form>
<script>
const at = id => document.getElementById(id)
const post = (path, body) => fetch(path, { method: 'POST', headers: { 'content-type': 'application/json' }, body: JSON.stringify(body ?? {}) })
const status = text => { at('status').textContent = text }
const logged = (who, text, cut) => {
  const line = at('log').appendChild(document.createElement('li'))
  line.className = cut ? 'cut' : ''
  line.appendChild(document.createElement('b')).textContent = who
  line.appendChild(document.createElement('span')).textContent = text
  line.scrollIntoView()
}
const wordsOf = text => text.toLowerCase().match(/[\\p{L}\\p{N}']+/gu) ?? []

let over = false
let listening = false
let reading = null      // the words being read out
let justRead = { words: [], until: 0 }
const waiting = []      // words to read out after them

// how far the reading got: the start of the word under way where the voice
// says so, else a reckoning from the time spent, back to a word's end
const reached = spoken => {
  if (spoken.bounded) return spoken.reached
  const guess = Math.min(spoken.text.length, Math.floor((performance.now() - spoken.started) / 1000 * 14))
  return guess === spoken.text.length ? guess : Math.max(0, spoken.text.lastIndexOf(' ', guess))
}

const finished = spoken => {
  if (spoken.done) return
  spoken.done = true
  if (reading === spoken) reading = null
  justRead = { words: wordsOf(spoken.text), until: performance.now() + 800 }
  const heard = spoken.cut ? spoken.text.slice(0, reached(spoken)).trim() : spoken.text
  if (heard !== '') logged('App', heard, spoken.cut)
  post('/spoken', { id: spoken.id, heard })
  read()
}

const read = () => {
  if (over || reading || waiting.length === 0) return
  const { id, text } = waiting.shift()
  const utterance = new SpeechSynthesisUtterance(text)
  const spoken = { id, text, reached: 0, bounded: false, started: performance.now(), cut: false, done: false }
  reading = spoken
  utterance.onstart = () => { spoken.started = performance.now() }
  utterance.onboundary = e => { spoken.bounded = true; spoken.reached = e.charIndex }
  utterance.onend = () => finished(spoken)
  utterance.onerror = () => finished(spoken)
  speechSynthesis.speak(utterance)
}

// the person speaks or types while words are read out: the reading stops there
const cutIn = () => {
  const spoken = reading
  if (!spoken || spoken.cut) return
  spoken.cut = true
  spoken.reached = reached(spoken)
  spoken.bounded = true
  speechSynthesis.cancel()
  setTimeout(() => finished(spoken), 250) // a voice that ends no cancelled reading
}

const echo = text => {
  if (at('headphones').checked) return false
  const own = reading ? wordsOf(reading.text) : performance.now() < justRead.until ? justRead.words : null
  return own !== null && wordsOf(text).every(word => own.includes(word))
}

const said = text => {
  logged('You', text, false)
  post('/heard', { text })
}

const Recognition = window.SpeechRecognition || window.webkitSpeechRecognition
const listen = () => {
  if (!Recognition) return status('This browser recognizes no speech: type what you would say.')
  const recognition = new Recognition()
  recognition.continuous = true
  recognition.interimResults = true
  recognition.lang = navigator.language
  recognition.onresult = e => {
    for (let nth = e.resultIndex; nth < e.results.length; nth++) {
      const text = e.results[nth][0].transcript.trim()
      if (text === '' || echo(text)) continue
      cutIn()
      if (e.results[nth].isFinal) said(text)
    }
  }
  recognition.onerror = e => {
    if (e.error === 'not-allowed' || e.error === 'service-not-allowed') {
      listening = false
      status('The microphone is not allowed: type what you would say.')
    }
  }
  // a browser ends recognition after a silence: it is started again for as long as the call lasts
  recognition.onend = () => { if (!over && listening) recognition.start() }
  listening = true
  recognition.start()
  at('hang').addEventListener('click', () => recognition.stop())
}

const left = () => {
  if (over) return
  cutIn()
  over = true
  navigator.sendBeacon('/left')
  status('The call is over.')
  at('hang').hidden = at('typed').hidden = true
}

at('start').addEventListener('click', () => {
  at('start').hidden = true
  at('hang').hidden = at('typed').hidden = false
  status('On the call.')
  speechSynthesis.cancel()
  const events = new EventSource('/events')
  events.onmessage = e => { waiting.push(JSON.parse(e.data)); read() }
  // the process has ended the call
  events.onerror = () => {
    events.close()
    if (over) return
    over = true
    speechSynthesis.cancel()
    status('The call is over.')
    at('hang').hidden = at('typed').hidden = true
  }
  listen()
  post('/ready')
})
at('hang').addEventListener('click', left)
addEventListener('pagehide', left)
at('typed').addEventListener('submit', e => {
  e.preventDefault()
  const text = at('words').value.trim()
  at('words').value = ''
  if (text === '') return
  cutIn()
  said(text)
})
</script>
`

const dim = text => console.log(`\x1b[2m${text}\x1b[0m`)

export const served = () => {
  const call = { stream: null, ready: false, unsent: [], saying: new Map(), count: 0, gone: false, said: () => {}, left: () => {} }
  const flush = () => {
    if (call.ready && call.stream) for (const words of call.unsent.splice(0)) call.stream.write(`data: ${JSON.stringify(words)}\n\n`)
  }
  call.flush = flush
  const leave = () => {
    if (call.gone) return
    call.gone = true
    for (const done of call.saying.values()) done('')
    call.saying.clear()
    call.left()
  }
  const posted = { '/ready': () => { call.ready = true; flush() }
                 , '/heard': ({ text }) => { if (typeof text === 'string' && !call.gone) { dim(`User: ${text}`); call.said(text) } }
                 , '/spoken': ({ id, heard }) => { const done = call.saying.get(id); call.saying.delete(id); if (done) done(String(heard ?? '')) }
                 , '/left': leave
                 }
  const server = http.createServer((request, response) => {
    const { pathname } = new URL(request.url, 'http://call')
    // only the page itself may post: a page of another origin is turned away
    const foreign = request.headers.origin !== undefined && new URL(request.headers.origin).host !== request.headers.host
    if (request.method === 'GET' && pathname === '/') {
      response.writeHead(200, { 'content-type': 'text/html; charset=utf-8', 'cache-control': 'no-store' }).end(page)
    } else if (request.method === 'GET' && pathname === '/events') {
      response.writeHead(200, { 'content-type': 'text/event-stream', 'cache-control': 'no-store', connection: 'keep-alive' })
      response.write('\n')
      call.stream = response
      // the page closed with no word of leaving: gone, unless it comes back at once (a reload)
      response.on('close', () => {
        if (call.stream !== response) return
        call.stream = null
        call.ready = false
        setTimeout(() => { if (!call.stream) leave() }, 1500)
      })
      flush()
    } else if (request.method === 'POST' && posted[pathname] && !foreign) {
      let body = ''
      request.on('data', chunk => { body += chunk })
      request.on('end', () => {
        let sent = {}
        try { sent = JSON.parse(body || '{}') } catch { /* a beacon carries nothing */ }
        response.writeHead(204).end()
        posted[pathname](sent)
      })
    } else response.writeHead(404).end()
  })
  const wanted = Number(process.env.PUI_VOICE_PORT ?? 8765)
  call.listening = new Promise(resolve => {
    server.once('error', () => server.listen(0, '127.0.0.1'))
    server.on('listening', () => resolve(`http://127.0.0.1:${server.address().port}/`))
    server.listen(wanted, '127.0.0.1')
  })
  call.listening.then(address => console.log(`\nThe call is at ${address} — open it in a browser and press Start.\n`))
  call.server = server
  return call
}

export const heard = call => said => left => () => {
  call.said = text => said(text)()
  call.left = () => left()
}

export const uttered = call => words => done => () => {
  if (call.gone) return done('')()
  const id = ++call.count
  call.saying.set(id, heard => {
    dim(heard === words ? `App: ${words}` : `App (cut off): ${heard}`)
    done(heard)()
  })
  call.unsent.push({ id, text: words })
  call.flush()
}
