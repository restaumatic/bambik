#!/usr/bin/env node
// A conversation with a chat application in the terminal: the driver
// `PUI.Chat` leaves out. It mounts the application's session and, for each
// line typed, sends the line to Claude with the document as it stands. Claude
// answers in words or takes up offers through its one tool, `perform`; each
// call is answered with the document the call left, so the tool list never
// changes and the transcript only grows.
//
//   npm run chat -- pizza-order   (after `spago build`; no argument lists the applications)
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
const pascal = app => app.split('-').map(w => w[0].toUpperCase() + w.slice(1)).join('')
const camel = app => pascal(app).replace(/^./, c => c.toLowerCase())

const applications = () =>
  readdirSync(path.join(root, 'demo/chat')).filter(app => existsSync(path.join(root, 'demo/chat', app, 'Chat.purs')))

const system = `You operate an application on the user's behalf. The user cannot see it: they only see what you write.

Each user message, and each result of the perform tool, carries the application's document as it stands at that moment. A line starting with a ref in square brackets, like [e3], is something you can do now, and perform does it: a button is pressed, a checkbox is turned over, a textbox takes the new text you give as value, a radiogroup takes one of its listed options as value. A line marked (unavailable) cannot be done now. Refs change, so always take them from the latest document.

Lines starting with ">" are a question the application is waiting on: only the buttons inside it can be pressed until it is answered. Put the question to the user in your own words and wait for their reply, unless they have already told you their decision.

Lines in parentheses above a document say what the application has just done.

Do what the user asks with as few steps as it takes, then tell them briefly what the application now shows. If what they ask for is not something the document offers, say so.`

const tools = [{
  name: 'perform',
  description: 'Do one of the things the latest document lists, named by its ref. Returns the document as it stands afterwards.',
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

const perform = (session, interaction) =>
  new Promise(resolve => session.perform(interaction)(outcome => () => resolve(outcome))())

// One turn of the user: their words, then requests until Claude stops calling
// the tool. `messages` is appended to and never edited.
export const turn = async ({ client, session, messages, words, say }) => {
  messages.push({ role: 'user', content: `${words}\n\n<document>\n${document(session)}\n</document>` })
  for (let mismatches = 0; ;) {
    const response = await client.beta.messages.create({
      model: MODEL,
      max_tokens: 16000,
      betas: ['server-side-fallback-2026-07-01'],
      fallbacks: 'default',
      output_config: { effort: 'medium' },
      system,
      tools,
      messages,
    })
    if (response.stop_reason === 'schema_enforcement_failed' && mismatches++ < 2) continue
    messages.push({ role: 'assistant', content: response.content })
    for (const block of response.content) if (block.type === 'text') say(block.text)
    if (response.stop_reason !== 'tool_use') {
      if (response.stop_reason !== 'end_turn') say(`(stopped: ${response.stop_reason})`)
      return
    }
    const results = []
    for (const call of response.content.filter(block => block.type === 'tool_use')) {
      const outcome = await perform(session, { ref: String(call.input.ref), value: String(call.input.value ?? '') })
      const refused = outcome.type === 'refused'
      results.push({
        type: 'tool_result',
        tool_use_id: call.id,
        is_error: refused,
        content: refused ? `${outcome.value}\n\n${document(session)}` : document(session),
      })
    }
    messages.push({ role: 'user', content: results })
  }
}

const main = async () => {
  const app = process.argv[2]
  if (!app || !applications().includes(app)) {
    console.error(`usage: npm run chat -- <app>\nchat applications: ${applications().join(', ')}`)
    process.exit(2)
  }
  const { default: Anthropic } = await import('@anthropic-ai/sdk')
  const mount = (await import(pathToFileURL(path.join(root, 'output', `${pascal(app)}.Chat`, 'index.js'))))[camel(app)]
  const session = mount()
  const client = new Anthropic()
  const messages = []
  const terminal = readline.createInterface({ input: process.stdin, output: process.stdout })
  console.log(`${document(session)}\n`)
  for (;;) {
    const words = await terminal.question('> ')
    if (!words.trim()) break
    await turn({ client, session, messages, words, say: text => console.log(`\n${text}\n`) })
  }
  terminal.close()
}

if (process.argv[1] === fileURLToPath(import.meta.url)) await main()
