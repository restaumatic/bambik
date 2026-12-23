const MODEL = 'claude-haiku-5-5'
const STEPS = 24
const TRIES = 3
// dollars per million tokens; a cache write costs 1.25 times the input price
const PRICES = {
  'claude-haiku-5-5': { input: 0.1, output: 0.5, cached: 0.01 },
  'claude-sonnet-5-6': { input: 2, output: 10, cached: 0.1 },
  'claude-opus-5-6': { input: 4, output: 20, cached: 0.2 },
}
const briefing = outline => `You operate an application for a user and speak with them about it. The user cannot see the application; they read only what you write to them.

You have no memory between requests. Every request shows you two things, and they are all there is. The conversation is everything the user and you have said to each other, in order, your own remarks marked "App", since to the user you are the application, and in parentheses, where you made it, each move you have made. Those moves are done and their effect is already in the document. A move listed after the user's last remark is one you have already made for that remark: never make it again unless the user asked for it more than once. Moves listed before it answered earlier remarks, and the application may have changed since. The document is the application as it stands at that moment, complete and current. Earlier documents, your earlier calls and your earlier thinking are not kept. If the last remark of the conversation is the user's, they are waiting for you.

If the conversation is empty, the session is only starting and the user has not spoken yet. Open it yourself, without a call: tell them in a few sentences what this application is for, what they can do with it and what it will lead to, as the outline below and the document show it, and where things stand now. That opening is said to the user but is not kept in the conversation: once they have spoken, take it that they have heard it, and do not repeat it.

Answer each request in one of three ways:
- Call perform, to make moves the document lists. Make in one answer every move you can already see is needed, one call each: they are made in the order you give them, and if one is refused the ones after it are not tried. You are then shown the document they left, as a new request, with no memory of this one.
- Write to the user, without a call. Your words are said to them and join the conversation, and your turn ends: you are next shown the document when they have replied.
- Do both. Words written alongside calls are said and join the conversation too, and you go on.

The conversation is your only memory, so use it to keep your place. Before you call, read what you have already done since the user last spoke and what the document shows, and do only what is still missing. When nothing is missing, tell the user briefly what is done, without a call.

Reading the document:
- A line starting with a ref in square brackets, like [e3], is a move: something you can do now by passing that ref to perform. A line that reads offers "…" is something the application can do, and you ask for it by its ref alone. A line that reads asks "…": is something the application wants to know, followed by the answer it holds now. Give a new answer as value: one of the listed options when it says (one of …), any text otherwise.
- A line marked (unavailable) cannot be done now.
- Lines starting with ">" are a confirmation the application is waiting on, and until it is decided only the moves inside it can be made. The decision is the user's, not yours: asking you for the thing is not yet agreeing to what the confirmation says. Put it to them in your own words, without a call, and wait for their reply. Decide it yourself only when the last thing the user said answers this very confirmation.
- Lines in parentheses at the top say what the application has just done. They are shown once and are not kept.

The application's outline is below. Unlike the document it never changes: it lists everything the application can ever show or offer, whatever state it is in. Use it to answer questions about the application itself: what it is for, what can be done with it, what can happen, and whether something the user asks for is possible at all. In the outline "…" stands for a line that follows the state, "at times:" introduces what is there only in some states, "each:" introduces one item of a list, "confirms:" introduces what the application has confirmed before it goes on, and a "reports" line is something the application says once it has done it. What can be done right now is for the document to say, not the outline. If what the user asks for is not something the application offers, say so.

<outline>
${outline}
</outline>`

const tools = [{
  name: 'perform',
  description: 'Make one of the moves the document lists, named by its ref. Call it once for each move; several calls in one answer are made in order.',
  strict: true,
  input_schema: {
    type: 'object',
    properties: {
      ref: { type: 'string', description: 'The ref in square brackets at the start of the line, for example e3.' },
      value: { type: 'string', description: 'The answer for a move that asks: one of its listed options, or any text when it lists none. Empty for a move that offers.' },
    },
    required: ['ref', 'value'],
    additionalProperties: false,
  },
}]

// A reading: reports are said once, so only the narration tells whether a later reading differs
const text = (reports, narration) => [...reports.map(report => `(${report})`), narration].join('\n')
const reading = session => {
  const { narration, reports } = session.present()
  return { narration, reports, text: text(reports, narration) }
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

const remark = ({ speaker, words, did, refused }) => did ? `(App made this move, and it is done: ${did})` : refused ? `(Refused: ${refused})` : `${speaker}: ${words}`

// One block a remark, so that the conversation, which only grows, is a cached
// prefix of the next request; the document, which is replaced, comes after it
const opening = (remarks, text) => [{
  role: 'user',
  content: [
    { type: 'text', text: '<conversation>\n' },
    ...remarks.map((said, nth) => ({ type: 'text', text: `${remark(said)}\n`, ...(nth === remarks.length - 1 && { cache_control: { type: 'ephemeral' } }) })),
    { type: 'text', text: `</conversation>\n\n<document>\n${text}\n</document>` },
  ],
}]

// A move as the document showed it when it was made, and what it was given
const taken = (text, { ref, value }) => {
  const line = text.split('\n').find(line => line.includes(`[${ref}] `)) ?? ref
  return `${line.replace(`[${ref}] `, '')}${value ? `, giving ${JSON.stringify(value)}` : ''}`
}

const body = (system, messages) => ({
  model: MODEL,
  max_tokens: 16000,
  betas: ['server-side-fallback-2026-07-01'],
  fallbacks: 'default',
  output_config: { effort: 'medium' },
  system: [{ type: 'text', text: system, cache_control: { type: 'ephemeral' } }],
  tools,
  messages,
})

// One turn: the person's words join `remarks` (the opening turn has none, and
// what Claude says in it, a summary of the outline, is said and not kept),
// then Claude is asked, each time with the remarks and the document alone,
// until it answers in words only. `context` is that one message and what was
// tried on its document in vain; it is dropped as soon as the document
// changes. An answer's calls are made in order until one is refused. A call
// that changed the document joins the remarks as something done, and so do
// the words beside it and a refusal among them. The remarks are never cut or
// rewritten.
const turn = async ({ client, session, remarks, words, say, show = () => {}, meter = () => {} }) => {
  const system = briefing(session.outline)
  if (words !== undefined) remarks.push({ speaker: 'User', words })
  let current = reading(session)
  let context = opening(remarks, current.text)
  for (let steps = 0, tries = 0, mismatches = 0; steps < STEPS; steps++) {
    const sent = body(system, context)
    show(`request\n${JSON.stringify(sent, null, 2)}`)
    const response = await client.beta.messages.create(sent)
    show(`response\n${JSON.stringify(response, null, 2)}`)
    meter(used(response))
    if (response.stop_reason === 'schema_enforcement_failed' && mismatches++ < 2) continue
    const calls = response.stop_reason === 'tool_use' ? response.content.filter(block => block.type === 'tool_use') : []
    const spoken = response.content.filter(block => block.type === 'text').map(block => block.text).join('\n').trim()
    // the calls in order, until one is refused: each as { asked, shown, outcome, changed }
    const made = []
    let latest = current
    let reports = []
    for (const call of calls) {
      if (made.some(move => move.refused)) break
      const asked = { ref: String(call.input.ref), value: String(call.input.value ?? '') }
      const outcome = await settled(session.perform(asked))
      const refused = outcome.type === 'refused' && outcome.value
      const next = refused ? latest : reading(session)
      const changed = next !== latest && (next.reports.length > 0 || next.narration !== latest.narration)
      const before = latest.narration.split('\n').filter(line => !next.narration.split('\n').includes(line))
      made.push({ asked, shown: latest.text, refused, changed, replaced: before.length > 0 && before.length < 4 && before.join(' / ') })
      reports = reports.concat(next === latest ? [] : next.reports)
      latest = next
    }
    const changed = made.some(move => move.changed)
    if (spoken && (calls.length === 0 || changed)) {
      say(spoken)
      if (words !== undefined) remarks.push({ speaker: 'App', words: spoken })
    }
    if (calls.length === 0) {
      if (response.stop_reason !== 'end_turn') say(`(stopped: ${response.stop_reason})`)
      else if (!spoken) say('(no reply)')
      return
    }
    const failed = made.find(move => move.refused)
    if (changed) {
      for (const move of made) {
        if (move.changed) remarks.push({ did: `${taken(move.shown, move.asked)}${move.replaced ? `. Before it the document read: ${move.replaced}` : ''}` })
        if (move.refused) remarks.push({ refused: `${taken(move.shown, move.asked)}. ${move.refused}` })
      }
      current = { ...latest, reports, text: text(reports, latest.narration) }
      context = opening(remarks, current.text)
      tries = 0
      continue
    }
    if (++tries === TRIES) return say(`(stopped: ${failed ? failed.refused : 'the document does not change'})`)
    context.push({ role: 'assistant', content: response.content }, {
      role: 'user',
      content: calls.map((call, nth) => ({
        type: 'tool_result',
        tool_use_id: call.id,
        is_error: nth >= made.length || Boolean(made[nth].refused),
        content: nth >= made.length ? 'Not tried: an earlier move was refused.' : made[nth].refused || 'Done, and the document is as it was.',
      })),
    })
  }
  say(`(stopped: ${STEPS} requests without a reply)`)
}

const conversation = async session => {
  const { default: Anthropic } = await import('@anthropic-ai/sdk')
  const { default: readline } = await import('node:readline/promises')
  const client = new Anthropic()
  const dim = text => console.log(`\x1b[2m${text}\x1b[0m\n`)
  const show = process.argv.includes('--show') ? dim : undefined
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
  // an application may still be keeping time
  process.exit()
}

export const conversing = session => () => { conversation(session) }
