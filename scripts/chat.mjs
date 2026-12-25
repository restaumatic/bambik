#!/usr/bin/env node
// Runs a chat application: a directory of demo/chat/, its business module
// `<App>.purs` and its script `Chat.purs`, module `<App>.Chat`, entered at the
// application's name. The application names its own driver (`claudeChat`,
// `PUI.Chat.Claude`, whose header is the driver's manual); this only finds
// the entry and runs it.
//
//   npm run chat -- pizza-order          (after `spago build`; no argument lists the applications)
//   npm run chat -- pizza-order --show   (the driver's flag: each API request and response as JSON, tokens and price)
//   npm run chat -- taxi-line --voice    (the driver's flag: a voice call, in a page it serves; `PUI.Chat.Voice`'s header)
import { existsSync, readdirSync } from 'node:fs'
import path from 'node:path'
import { fileURLToPath, pathToFileURL } from 'node:url'

const root = path.resolve(path.dirname(fileURLToPath(import.meta.url)), '..')
const pascal = app => app.split('-').map(w => w[0].toUpperCase() + w.slice(1)).join('')
const camel = app => pascal(app).replace(/^./, c => c.toLowerCase())
const applications = readdirSync(path.join(root, 'demo/chat')).filter(app => existsSync(path.join(root, 'demo/chat', app, 'Chat.purs')))

const app = process.argv[2]
if (!applications.includes(app)) {
  console.error(`usage: npm run chat -- <app> [--show] [--voice]\nchat applications: ${applications.join(', ')}`)
  process.exit(2)
}
const entry = (await import(pathToFileURL(path.join(root, 'output', `${pascal(app)}.Chat`, 'index.js'))))[camel(app)]
entry()
