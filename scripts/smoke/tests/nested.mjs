// A structure nested in itself, on the real DOM (folder-tree: a component
// that names itself under `defer`, the item of `ulNested`, each level
// closed by its own `stepped` line). What only the host can show: the lists
// nest as deep as the data, each level built where its folder stands; an
// edit four levels in is answered level by level up to the state at the
// root, and re-fed in place, the same field keeping its focus; a folder's
// own line changes that folder alone, the folders already there kept; a
// folder is removed by the folder holding it, everything inside it going
// with it; and the root, held by nothing, cannot be asked to leave.
import { byName } from '../../demos.mjs'

export const demos = ['folder-tree-html']
export const url = `/${byName('folder-tree-html').page}`

const column = `document.querySelector('#demo-column')`
const outline = `(() => {
  const read = li => [li.querySelector(':scope > input').value, ...[...li.querySelectorAll(':scope > ul > li')].map(read)]
  return read(${column}.querySelector('section:not([id])'))
})()`
const named = name => `[...${column}.querySelectorAll('section:not([id]), li')].find(li => li.querySelector(':scope > input').value === ${JSON.stringify(name)})`
const fieldOf = name => `${named(name)}.querySelector(':scope > input')`
const press = (name, label) => `[...${named(name)}.querySelectorAll(':scope > button')].find(b => b.textContent.trim() === ${JSON.stringify(label)}).click()`
const line = `${column}.querySelector('p').textContent.trim()`
const tagged = `[...${column}.querySelectorAll('section:not([id]), li')].filter(li => li.__smokeTag).map(li => li.querySelector(':scope > input').value)`

export const run = async ({ ev, session, assertEq, sleep }) => {
  for (let i = 0; i < 40 && !(await ev(`${column}.querySelectorAll('section:not([id]), li').length === 6`)); i++) await sleep(200)
  assertEq(await ev(outline), ['home', ['docs', ['taxes', ['2026']], ['letters']], ['music']], 'build: the lists nest as the folders do, four levels deep')
  assertEq(await ev(line), '6 folders, 4 deep', 'the line above reads the whole tree')

  await ev(`(${column}.querySelectorAll('section:not([id]), li').forEach(li => { li.__smokeTag = true }), ${fieldOf('2026')}.__smokeField = true)`)
  await ev(`(${fieldOf('2026')}.focus(), ${fieldOf('2026')}.select())`)
  await session.send('Input.insertText', { text: '2027' })
  await sleep(400)
  assertEq(await ev(outline), ['home', ['docs', ['taxes', ['2027']], ['letters']], ['music']], 'an edit four levels in is kept by the state at the root')
  assertEq(await ev(`${fieldOf('2027')}.__smokeField === true && document.activeElement === ${fieldOf('2027')}`), true, 'and re-fed in place: the same field, still focused')

  await ev(press('music', 'New folder inside'))
  await sleep(400)
  assertEq(await ev(outline), ['home', ['docs', ['taxes', ['2027']], ['letters']], ['music', ['folder 1']]], "a folder's own line adds inside that folder")
  assertEq(await ev(line), '7 folders, 4 deep', 'and the root follows')
  assertEq(await ev(tagged), ['home', 'docs', 'taxes', '2027', 'letters', 'music'], 'every folder that was there is the node it was')

  assertEq(await ev(`[...${named('home')}.querySelectorAll(':scope > button')].map(b => b.textContent.trim())`), ['New folder inside'], 'the root, held by nothing, has no Remove')
  await ev(press('taxes', 'Remove'))
  await sleep(400)
  assertEq(await ev(outline), ['home', ['docs', ['letters']], ['music', ['folder 1']]], 'a folder removed leaves with every level inside it')
  assertEq(await ev(line), '5 folders, 3 deep', 'and leaves the state')
  assertEq(await ev(tagged), ['home', 'docs', 'letters', 'music'], 'the folders beside it are the nodes they were')
  await ev(press('letters', 'Remove'))
  await sleep(400)

  await ev(press('docs', 'New folder inside'))
  await sleep(400)
  await ev(press('music', 'New folder inside'))
  await sleep(400)
  assertEq(await ev(outline), ['home', ['docs', ['folder 1']], ['music', ['folder 1'], ['folder 2']]], 'keys tell the folders of one folder apart, and no others')
}
