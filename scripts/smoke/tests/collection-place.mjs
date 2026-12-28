// A collection stands where it is written (`Hosting`'s *placed* law on the
// web; L10: code order is the host's order), and so does a part rebuilt
// whole (`PUI.dynamic`, the same law at `later`). On the HTML law bench
// two rows hold a collection with no element of its own: one between two
// sibling lines, one as the whole content of a pane between the same two;
// a third holds a rebuilt part between the same two lines.
// Its items are built at each feed, long after the lines around it, and
// must stand between them all the same — in the order last fed, an item
// that stays keeping its node, and all of them going and coming back with
// the pane. Before, an item was appended to the end of the enclosing
// element: after its later siblings, and for a pane's content into the
// fragment the pane had been built in.
export const demos = ['html']
export const pages = [{ url: '/demo/laws/html/', label: 'html' }]

const section = name => `document.querySelector('section[data-bench=' + JSON.stringify(${JSON.stringify(name)}) + ']')`
// the lines of a bench row in page order, without the row's heading
const lines = name => `[...${section(name)}.querySelectorAll(':scope > div')].map(d => d.textContent)`
const feed = (name, k) => `(() => { window.__laws[${JSON.stringify(name)}].feed(${k}); return true })()`
const tag = (name, text) => `(() => {
  const d = [...${section(name)}.querySelectorAll(':scope > div')].find(d => d.textContent === ${JSON.stringify(text)})
  d.__smokeTag = true
  return true
})()`
const tagged = name => `[...${section(name)}.querySelectorAll(':scope > div')].filter(d => d.__smokeTag).map(d => d.textContent)`

export const run = async ({ ev, assertEq, sleep, page }) => {
  for (let i = 0; i < 25 && !(await ev(`!!window.__laws`)); i++) await sleep(200)
  await sleep(300)

  // samples: 0 = on, [a, b]; 1 = off, [c, a, b]; 2 = on, [b, c]
  const among = 'actedAt among siblings'
  await ev(feed(among, 0))
  assertEq(await ev(lines(among)), ['before', 'a', 'b', 'after'], `[${page}] ${among}: the items stand where the collection is written, between its siblings`)
  await ev(tag(among, 'a'))
  await ev(feed(among, 1))
  assertEq(await ev(lines(among)), ['before', 'c', 'a', 'b', 'after'], `[${page}] ${among}: an entrant and a new order, still between the siblings`)
  assertEq(await ev(tagged(among)), ['a'], `[${page}] ${among}: the item that stayed kept its node`)
  await ev(feed(among, 2))
  assertEq(await ev(lines(among)), ['before', 'b', 'c', 'after'], `[${page}] ${among}: a leaver gone, the rest in the order fed`)

  const pane = 'actedAt in a pane'
  await ev(feed(pane, 0))
  assertEq(await ev(lines(pane)), ['before', 'a', 'b', 'after'], `[${page}] ${pane}: a pane's collection stands where the pane is written`)
  await ev(feed(pane, 1))
  assertEq(await ev(lines(pane)), ['before', 'after'], `[${page}] ${pane}: detached, its items go with it`)
  await ev(feed(pane, 2))
  assertEq(await ev(lines(pane)), ['before', 'b', 'c', 'after'], `[${page}] ${pane}: attached again, the items as last fed, in their place`)

  const rebuilt = 'dynamic among siblings'
  await ev(feed(rebuilt, 0))
  assertEq(await ev(lines(rebuilt)), ['before', 'a', 'b', 'after'], `[${page}] ${rebuilt}: the part stands where it is written, between its siblings`)
  await ev(tag(rebuilt, 'a'))
  await ev(feed(rebuilt, 1))
  assertEq(await ev(lines(rebuilt)), ['before', 'c', 'a', 'b', 'after'], `[${page}] ${rebuilt}: the next row's part stands in its place`)
  assertEq(await ev(tagged(rebuilt)), [], `[${page}] ${rebuilt}: rebuilt whole — nothing of the build before is kept`)
  await ev(feed(rebuilt, 2))
  assertEq(await ev(lines(rebuilt)), ['before', 'b', 'c', 'after'], `[${page}] ${rebuilt}: and again, nothing left behind`)
}
