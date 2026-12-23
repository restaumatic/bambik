import readline from 'node:readline'

let client

export const create = body => failed => answered => () => {
  (async () => {
    const { default: Anthropic } = await import('@anthropic-ai/sdk')
    try {
      client ??= new Anthropic()
      const response = await client.beta.messages.create(body)
      return {
        model: response.model,
        stopped: response.stop_reason ?? '',
        words: response.content.filter(block => block.type === 'text').map(block => block.text).join('\n'),
        calls: response.content.filter(block => block.type === 'tool_use').map(block => ({ id: block.id, ref: String(block.input.ref), value: String(block.input.value ?? '') })),
        content: response.content,
        usage: {
          fresh: response.usage.input_tokens,
          written: response.usage.cache_creation_input_tokens ?? 0,
          cached: response.usage.cache_read_input_tokens ?? 0,
          output: response.usage.output_tokens,
        },
        json: JSON.stringify(response, null, 2),
      }
    } catch (error) {
      if (!(error instanceof Anthropic.AnthropicError)) throw error
      throw new Error(error instanceof Anthropic.CredentialsError ? 'No Claude credentials found: run `ant auth login`, or set ANTHROPIC_API_KEY.' : `The request failed: ${error.message}`)
    }
  })().then(reply => answered(reply)(), error => failed(error)())
}

export const json = value => JSON.stringify(value, null, 2)

export const showing = () => process.argv.includes('--show')

export const dim = text => () => console.log(`\x1b[2m${text}\x1b[0m`)

export const grouped = count => count.toLocaleString('en-US')

export const terminal = () => {
  const reader = readline.createInterface({ input: process.stdin, output: process.stdout, prompt: '> ' })
  const state = { reader, open: true, lines: reader[Symbol.asyncIterator]() }
  reader.once('close', () => { state.open = false })
  return state
}

export const heard = state => said => ended => () => {
  if (state.open) state.reader.prompt()
  state.lines.next().then(({ value, done }) => (done ? ended : said(value))())
}

export const closed = state => () => state.reader.close()

export const lamented = message => () => {
  console.error(message)
  process.exitCode = 1
}

export const exit = () => process.exit()
