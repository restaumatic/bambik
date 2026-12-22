#!/usr/bin/env node
// A conversation with a chat application in the terminal: the driver
// `PUI.Chat` leaves out, and one that keeps no transcript. `looped` feeds the
// whole state at every turn, so the document a session presents is complete,
// and each request to Claude carries that document and nothing else: no
// earlier document, no earlier answer, nothing that may have stopped being so.
// What Claude is to know from one request to the next is the application's
// state, the conversation included: the session hears each line typed (`hear`)
// and is told what Claude writes (`say`), and the application narrates both.
//
// Claude answers a request with one thing it does (the tool `perform`, at most
// one call), with words for the person, or with both. A call that changed the
// document ends that context, and the next request starts from the new
// document. A call that left the document as it was, a refused one above all,
// is answered in the same context, which is still current. Words alone end
// the turn.
//
//   npm run chat -- pizza-order          (after `spago build`; no argument lists the applications)
//   npm run chat -- pizza-order --show   (also prints each document as Claude is sent it)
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
const MODEL = 'claude-opus-5-6'
const STEPS = 24
const TRIES = 3
const pascal = app => app.split('-').map(w => w[0].toUpperCase() + w.slice(1)).join('')
const camel = app => pascal(app).replace(/^./, c => c.toLowerCase())

const applications = () =>
  readdirSync(path.join(root, 'demo/chat')).filter(app => existsSync(path.join(root, 'demo/chat', app, 'Chat.purs')))

const system = `You operate an application for a user and speak with them about it. The user cannot see the application; they read only what you write to them.

You have no memory between requests. Every request shows you one thing: the application's document as it stands at that moment. It is complete and current, and it is all there is. Earlier documents, your earlier answers and your earlier thinking are not kept. What has been said so far is in the document only because the application records it, under its conversation, where your own remarks are marked "You". If the last remark there is the user's, they are waiting for you.

Answer each request in one of three ways:
- Call perform, once, to do one of the things the document offers. You are then shown the document that call left, as a new request, with no memory of this one.
- Write to the user, without a call. Your words are said to them and recorded in the conversation, and your turn ends: you are next shown the document when they have replied.
- Do both. Words written alongside a call are said and recorded too, and you go on.

The conversation is your only memory, so use it to keep your place. When what the user asks will take more than one call, say what you are doing alongside the first call, and name the result rather than the change ("Setting it to 23°C", not "Raising it by three degrees"), so that at the next request you can tell from the document how far you have got. When the document shows the work is done, tell the user briefly, without a call.

Reading the document:
- A line starting with a ref in square brackets, like [e3], is an offer: something you can do now by passing that ref to perform. A button is pressed, a checkbox is turned over, a textbox takes the text you give as value, a radiogroup takes one of its listed options as value.
- A line marked (unavailable) cannot be done now.
- Lines starting with ">" are a question the application is waiting on, and until it is answered only the buttons inside it can be pressed. Unless the user has already given their decision, put the question to them in your own words, without a call, and wait for their reply.
- Lines in parentheses at the top say what the application has just done. They are shown once and are not kept.

If what the user asks for is not something the document offers, say so.`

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

const settled = act => new Promise(resolve => act(outcome => () => resolve(outcome))())

const request = (client, messages) => client.beta.messages.create({
  model: MODEL,
  max_tokens: 16000,
  betas: ['server-side-fallback-2026-07-01'],
  fallbacks: 'default',
  output_config: { effort: 'medium' },
  system,
  tools,
  tool_choice: { type: 'auto', disable_parallel_tool_use: true },
  messages,
})

// One turn of the person: their words are heard, then Claude is asked, each
// time with the document alone, until it answers in words only. `context` is
// the current document and what was tried on it in vain; it is dropped as soon
// as the document changes.
export const turn = async ({ client, session, words, say, show = () => {} }) => {
  const heard = await settled(session.hear(words))
  if (heard.type === 'refused') return say(`(${heard.value})`)
  let context = [{ role: 'user', content: document(session) }]
  for (let steps = 0, tries = 0, mismatches = 0; steps < STEPS; steps++) {
    if (context.length === 1) show(context[0].content)
    const response = await request(client, context)
    if (response.stop_reason === 'schema_enforcement_failed' && mismatches++ < 2) continue
    const calls = response.stop_reason === 'tool_use' ? response.content.filter(block => block.type === 'tool_use') : []
    const spoken = response.content.filter(block => block.type === 'text').map(block => block.text).join('\n').trim()
    const done = calls.length > 0 && await settled(session.perform({ ref: String(calls[0].input.ref), value: String(calls[0].input.value ?? '') }))
    const refused = done && done.type === 'refused'
    if (spoken && !refused) {
      say(spoken)
      await settled(session.say(spoken))
    }
    if (!done) {
      if (response.stop_reason !== 'end_turn') say(`(stopped: ${response.stop_reason})`)
      else if (!spoken) say('(no reply)')
      return
    }
    const next = document(session)
    if (next !== context[0].content) {
      context = [{ role: 'user', content: next }]
      tries = 0
      continue
    }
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
  const show = flags.includes('--show') ? text => console.log(`\x1b[2m${text}\x1b[0m\n`) : undefined
  const terminal = readline.createInterface({ input: process.stdin, output: process.stdout })
  try {
    for (;;) {
      const words = await terminal.question('> ')
      if (!words.trim()) break
      await turn({ client, session, words, show, say: text => console.log(`\n${text}\n`) })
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
