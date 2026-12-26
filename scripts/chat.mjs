#!/usr/bin/env node
// Runs a chat application: a directory of demo/chat/ and one of its scripts,
// each written for its channel: `Chat.purs` (module `<App>.Chat`) for the
// terminal, `Call.purs` (module `<App>.Call`) for a voice call. Both stand
// beside the business module `<App>.purs` and are entered at the
// application's name. A script names its own mount (`claudeChat`,
// `claudeCall`: `PUI.Chat.Claude`, whose header is the driver's manual); this
// only finds the entry and runs it.
//
//   npm run chat -- pizza-order          (after `spago build`; no argument lists the applications)
//   npm run chat -- pizza-order --show   (the driver's flag: each API request and response as JSON, tokens and price)
//   npm run call -- taxi-line            (a voice call, in a page it serves: `PUI.Chat.Voice`'s header)
import { existsSync, readdirSync } from 'node:fs'
import path from 'node:path'
import { fileURLToPath, pathToFileURL } from 'node:url'

const root = path.resolve(path.dirname(fileURLToPath(import.meta.url)), '..')
const pascal = app => app.split('-').map(w => w[0].toUpperCase() + w.slice(1)).join('')
const camel = app => pascal(app).replace(/^./, c => c.toLowerCase())
const script = process.argv.includes('--call') ? 'Call' : 'Chat'
const applications = readdirSync(path.join(root, 'demo/chat')).filter(app => existsSync(path.join(root, 'demo/chat', app, `${script}.purs`)))

const app = process.argv.slice(2).find(argument => !argument.startsWith('--'))
if (!applications.includes(app)) {
  console.error(`usage: npm run ${script.toLowerCase()} -- <app> [--show]\n${script.toLowerCase()} applications: ${applications.join(', ')}`)
  process.exit(2)
}
const entry = (await import(pathToFileURL(path.join(root, 'output', `${pascal(app)}.${script}`, 'index.js'))))[camel(app)]
entry()
