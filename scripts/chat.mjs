#!/usr/bin/env node
// A conversation with a chat application in the terminal: the driver
// `PUI.Chat` leaves out, and one that keeps no transcript. `looped` feeds the
// whole state at every turn, so the document a session presents is complete,
// and a request to Claude carries no earlier document, call or result: nothing
// that may have stopped being so. It carries three things.
//
// - The outline of the application, in the system prompt: what the session
//   built before anything was fed, the same for every request, and so cached.
//   From it Claude answers what the application is for and what it can and
//   cannot do.
// - The conversation: the last remarks of the person and of Claude, and what
//   Claude has done since the person last spoke, which this driver keeps.
//   They are what was said and done, not state, and the application holds
//   none of it.
// - The document as it stands.
//
// Claude answers a request with one thing it does (the tool `perform`, at most
// one call), with words for the person, or with both. A call that changed the
// document ends that context, and the next request starts from the new
// document. A call that left the document as it was, a refused one above all,
// is answered in the same context, which is still current. Words alone end
// the turn. The first turn is Claude's: before the person has said anything
// it opens the session with a summary of what the outline says can happen.
//
//   npm run chat -- pizza-order          (after `spago build`; no argument lists the applications)
//   npm run chat -- pizza-order --show   (also prints the outline, each request as Claude is sent it,
//                                         and the tokens and price of each answer and of the session)
//
// A chat application is a directory of demo/chat/: its business module
// `<App>.purs` and its view `Chat.purs`, module `<App>.Chat`, entered at the
// application's name. Credentials are the SDK's own: `ant auth login`, or
// ANTHROPIC_API_KEY.
import { existsSync, readdirSync } from 'node:fs'
import path from 'node:path'
import readline from 'node:readline/promises'
import { fileURLToPath, pathToFileURL } from 'node:url'

const root = path.resolve(path.dirname(fileURLToPath(import.meta.url)), '..')
const MODEL = 'claude-sonnet-5-6'
const STEPS = 24
const TRIES = 3
const REMARKS = 12
// dollars per million tokens; a cache write costs 1.25 times the input price
const PRICES = {
  'claude-sonnet-5-6': { input: 2, output: 10, cached: 0.1 },
  'claude-opus-5-6': { input: 4, output: 20, cached: 0.2 },
}
const pascal = app => app.split('-').map(w => w[0].toUpperCase() + w.slice(1)).join('')
const camel = app => pascal(app).replace(/^./, c => c.toLowerCase())

const applications = () =>
  readdirSync(path.join(root, 'demo/chat')).filter(app => existsSync(path.join(root, 'demo/chat', app, 'Chat.purs')))

export const briefing = outline => `You operate an application for a user and speak with them about it. The user cannot see the application; they read only what you write to them.

You have no memory between requests. Every request shows you two things, and they are all there is. The conversation is what the user and you have said to each other most recently, your own remarks marked "You", and in parentheses each thing you have done since the user last spoke. The document is the application as it stands at that moment, complete and current. Earlier documents, your earlier calls and your earlier thinking are not kept. If the last remark of the conversation is the user's, they are waiting for you.

If the conversation is empty, the session is only starting and the user has not spoken yet. Open it yourself, without a call: tell them in a few sentences what this application is for, what they can do with it and what it will lead to, as the outline below and the document show it, and where things stand now.

Answer each request in one of three ways:
- Call perform, once, to do one of the things the document offers. You are then shown the document that call left, as a new request, with no memory of this one.
- Write to the user, without a call. Your words are said to them and join the conversation, and your turn ends: you are next shown the document when they have replied.
- Do both. Words written alongside a call are said and join the conversation too, and you go on.

The conversation is your only memory, so use it to keep your place. Before each call, read what you have already done since the user last spoke and what the document shows, and do only what is still missing. When nothing is missing, tell the user briefly what is done, without a call.

Reading the document:
- A line starting with a ref in square brackets, like [e3], is an offer: something you can do now by passing that ref to perform. A button is pressed, a checkbox is turned over, a textbox takes the text you give as value, a radiogroup takes one of its listed options as value.
- A line marked (unavailable) cannot be done now.
- Lines starting with ">" are a question the application is waiting on, and until it is answered only the buttons inside it can be pressed. Unless the user has already given their decision, put the question to them in your own words, without a call, and wait for their reply.
- Lines in parentheses at the top say what the application has just done. They are shown once and are not kept.

The application's outline is below. Unlike the document it never changes: it lists everything the application can ever show or offer, whatever state it is in. Use it to answer questions about the application itself: what it is for, what can be done with it, what can happen, and whether something the user asks for is possible at all. In the outline "…" stands for a line that follows the state, "at times:" introduces what is there only in some states, "each:" introduces one item of a list, "question:" introduces a question the application asks before it goes on, and a "status" line is something the application says once it has done it. What can be done right now is for the document to say, not the outline. If what the user asks for is not something the application offers, say so.

<outline>
${outline}
</outline>`

const tools = [{
  name: 'perform',
  description: 'Do one of the things the document offers, named by its ref. Call it at most once in an answer.',
  strict: true,
  input_schema: {
    type: 'object',
    properties: {
      ref: { type: 'string', description: 'The ref in square brackets at the start of the line, for example e3.' },
      value: { type: 'string', description: 'The new text for a textbox, or the option for a radiogroup. Empty for a button or a checkbox.' },
    },
    required: ['ref', 'value'],
    additionalProperties: false,
  },
}]

const document = session => {
  const { narration, statuses } = session.present()
  return [...statuses.map(status => `(${status})`), narration].join('\n')
}

// What one answer used: `usage` is that of the attempt that produced it, priced at the model
// that did. An answer from a model with no price listed counts its tokens only.
const used = ({ model, usage, stop_reason }) => {
  const written = usage.cache_creation_input_tokens ?? 0
  const cached = usage.cache_read_input_tokens ?? 0
  const price = PRICES[Object.keys(PRICES).find(name => model.startsWith(name))]
  return {
    model,
    stopped: stop_reason,
    input: usage.input_tokens + written + cached,
    cached,
    output: usage.output_tokens,
    dollars: price ? (usage.input_tokens * price.input + written * price.input * 1.25 + cached * price.cached + usage.output_tokens * price.output) / 1e6 : undefined,
  }
}

const settled = act => new Promise(resolve => act(outcome => () => resolve(outcome))())

const opening = (remarks, text) => [{
  role: 'user',
  content: `<conversation>\n${remarks.map(({ speaker, words, did }) => did ? `(You did: ${did})` : `${speaker}: ${words}`).join('\n')}\n</conversation>\n\n<document>\n${text}\n</document>`,
}]

// An offer as the document showed it when it was taken up, and what it was given
const taken = (text, { ref, value }) => {
  const line = text.split('\n').find(line => line.includes(`[${ref}] `)) ?? ref
  return `${line.replace(`[${ref}] `, '')}${value ? `, giving ${JSON.stringify(value)}` : ''}`
}

const request = (client, system, messages) => client.beta.messages.create({
  model: MODEL,
  max_tokens: 16000,
  betas: ['server-side-fallback-2026-07-01'],
  fallbacks: 'default',
  output_config: { effort: 'medium' },
  system: [{ type: 'text', text: system, cache_control: { type: 'ephemeral' } }],
  tools,
  tool_choice: { type: 'auto', disable_parallel_tool_use: true },
  messages,
})

// One turn: the person's words join `remarks` (the opening turn has none),
// then Claude is asked, each time with the remarks and the document alone,
// until it answers in words only. `context` is that one message and what was
// tried on its document in vain; it is dropped as soon as the document
// changes. A call that changed the document joins the remarks as something
// done, and so do the words beside it; what was done in earlier turns is
// dropped when the person speaks again, and the remarks are cut to the last
// few then.
export const turn = async ({ client, session, remarks, words, say, show = () => {}, meter = () => {} }) => {
  const system = briefing(session.outline)
  if (words !== undefined) {
    remarks.splice(0, remarks.length, ...remarks.filter(remark => !remark.did), { speaker: 'User', words })
    remarks.splice(0, remarks.length - REMARKS)
  }
  let current = document(session)
  let context = opening(remarks, current)
  for (let steps = 0, tries = 0, mismatches = 0; steps < STEPS; steps++) {
    if (context.length === 1) show(context[0].content)
    const response = await request(client, system, context)
    meter(used(response))
    if (response.stop_reason === 'schema_enforcement_failed' && mismatches++ < 2) continue
    const calls = response.stop_reason === 'tool_use' ? response.content.filter(block => block.type === 'tool_use') : []
    const spoken = response.content.filter(block => block.type === 'text').map(block => block.text).join('\n').trim()
    const asked = calls.length > 0 && { ref: String(calls[0].input.ref), value: String(calls[0].input.value ?? '') }
    const done = asked && await settled(session.perform(asked))
    const next = done ? document(session) : current
    if (spoken && (!done || next !== current)) {
      say(spoken)
      remarks.push({ speaker: 'You', words: spoken })
    }
    if (done && next !== current) remarks.push({ did: taken(current, asked) })
    if (!done) {
      if (response.stop_reason !== 'end_turn') say(`(stopped: ${response.stop_reason})`)
      else if (!spoken) say('(no reply)')
      return
    }
    if (next !== current) {
      current = next
      context = opening(remarks, current)
      tries = 0
      continue
    }
    const refused = done.type === 'refused'
    if (++tries === TRIES) return say(`(stopped: ${refused ? done.value : 'the document does not change'})`)
    context.push({ role: 'assistant', content: response.content }, {
      role: 'user',
      content: calls.map((call, nth) => ({
        type: 'tool_result',
        tool_use_id: call.id,
        is_error: nth > 0 || refused,
        content: nth > 0 ? 'Not done: one call in an answer.' : refused ? done.value : 'Done, and the document is as it was.',
      })),
    })
  }
  say(`(stopped: ${STEPS} requests without a reply)`)
}

const main = async () => {
  const [app, ...flags] = process.argv.slice(2)
  if (!app || !applications().includes(app)) {
    console.error(`usage: npm run chat -- <app> [--show]\nchat applications: ${applications().join(', ')}`)
    process.exit(2)
  }
  const { default: Anthropic } = await import('@anthropic-ai/sdk')
  const mount = (await import(pathToFileURL(path.join(root, 'output', `${pascal(app)}.Chat`, 'index.js'))))[camel(app)]
  const session = mount()
  const client = new Anthropic()
  const dim = text => console.log(`\x1b[2m${text}\x1b[0m\n`)
  const show = flags.includes('--show') ? dim : undefined
  if (show) show(`<outline>\n${session.outline}\n</outline>`)
  const remarks = []
  const total = { requests: 0, input: 0, output: 0, dollars: 0, unpriced: 0 }
  const count = tokens => tokens.toLocaleString('en-US')
  const priced = dollars => dollars === undefined ? 'no price listed' : `$${dollars.toFixed(4)}`
  const meter = show && (answer => {
    total.requests += 1
    total.input += answer.input
    total.output += answer.output
    total.dollars += answer.dollars ?? 0
    total.unpriced += answer.dollars === undefined ? 1 : 0
    const session = `${total.requests} requests, ${count(total.input)} in, ${count(total.output)} out, ${priced(total.dollars)}${total.unpriced ? ` and ${total.unpriced} unpriced` : ''}`
    process.stdout.write(`\x1b[2m${answer.model} (${answer.stopped}): ${count(answer.input)} tokens in, ${count(answer.cached)} of them cached, ${count(answer.output)} out, ${priced(answer.dollars)} · session: ${session}\x1b[0m\n`)
  })
  const terminal = readline.createInterface({ input: process.stdin, output: process.stdout, prompt: '> ' })
  let open = true
  terminal.once('close', () => { open = false })
  const lines = terminal[Symbol.asyncIterator]()
  const say = text => console.log(`\n${text}\n`)
  try {
    await turn({ client, session, remarks, show, meter, say })
    for (;;) {
      if (open) terminal.prompt()
      const { value: words, done } = await lines.next()
      if (done || !words.trim()) break
      await turn({ client, session, remarks, words, show, meter, say })
    }
  } catch (error) {
    if (!(error instanceof Anthropic.AnthropicError)) throw error
    console.error(error instanceof Anthropic.CredentialsError ? 'No Claude credentials found: run `ant auth login`, or set ANTHROPIC_API_KEY.' : `The request failed: ${error.message}`)
    process.exitCode = 1
  } finally {
    terminal.close()
  }
}

if (process.argv[1] === fileURLToPath(import.meta.url)) await main()
