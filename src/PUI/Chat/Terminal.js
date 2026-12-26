import readline from 'node:readline'

export const opened = () => ({ reader: readline.createInterface({ input: process.stdin, output: process.stdout, prompt: '> ' }), open: true })

// an empty line closes the reader, and so does the end of the input: either way the person has left, once
export const heard = lines => said => left => () => {
  lines.reader.on('line', line => {
    if (!lines.open) return
    if (line.trim() === '') lines.reader.close()
    else said(line)()
  })
  lines.reader.once('close', () => {
    lines.open = false
    left()
  })
}

export const said = lines => words => () => {
  console.log(`\n${words}\n`)
  if (lines.open) lines.reader.prompt()
}
