// The component laws of Data.Profunctor.Row ("The laws"), checked leaf by
// leaf against the real DOM: every component a vocabulary publishes is
// mounted alone on its bench page (demo/laws/<vocabulary>/, LawBench.purs)
// and fed from outside, so no merge, loop or gate stands between the feed
// and the leaf's answer.
//
//   1 Repetition  feed x ; feed x ≈ feed x
//   2 Answer      }{ — every feed answered within its step by exactly one
//                 row; }[ — a feed answers nothing, it arms the source
//
// Every editor then takes the platform's own input — typed text and arrow
// keys and mouse clicks through CDP, a pick for selects — and must store a changed
// row that keeps the rest of its fields; every status must show the case
// label of the case it was fed, its whole copy.
// Optional selectors are then cleared by their element's own gesture and must
// store the none case (the bench's first sample) exactly once.
// Variant-input shapes (]{, ][) owe nothing; their entries are checked
// to register and accept a feed, a list for its rows (one per key fed), and the ][ dialogs for the modal
// protocol: a feed opens the dialog and fires nothing, then its deciding
// button is clicked once — `confirmed` re-emits the fed case carrying the
// row its content showed, as `modal`'s dismiss does, and the modal
// `acknowledged` emits nothing (the case consumed);
// `confirmed`'s cancel, clicked first, closes it emitting nothing, and the
// next feed opens it again.
// Interactions are then clicked once to
// check the replay half of the }[ protocol: the click leaves as the leaf's
// case carrying the row last fed.
// The drawing's shapes (PUI.Web.SVG) are displays, checked like the rest,
// and then for what they draw: each stands in the SVG namespace — under a
// pane too, whose content is built parked — with the geometry of the row
// last fed. `dragged` is the ][ protocol over the pointer held down, driven
// by a real mouse: a feed attaches its content at rest and fires nothing, a
// move feeds the content how far the pointer went and fires nothing, the
// release re-emits the case once with that distance and detaches the
// content, a release without a move is a drag by nothing, and Escape or the
// pointer taken away (pointercancel) detaches it firing nothing.
const vocabularies = ['mdc2', 'mdc3', 'shoelace', 'fluent', 'bootstrap', 'html']
export const demos = vocabularies // the laws set's registry names
export const pages = vocabularies.map((v) => ({ url: `/demo/laws/${v}/`, label: v }))

// A leaf that answers late is not answering "within its step": wait long
// enough for any timer- or rAF-deferred answer to land after the feed returns.
const settle = 250

const clickable = [
  'md-filled-button', 'md-outlined-button', 'md-text-button', 'md-elevated-button',
  'md-filled-tonal-button', 'md-fab', 'md-icon-button', 'md-menu-item', 'md-list-item',
  'sl-button', 'fluent-button', 'button', '.mdc-deprecated-list-item', 'li',
].join(', ')

// The clearing gesture of each optional selector face, on its bench section:
// press the checked radio again, click the selected segment, or pick the
// empty option (Shoelace: its clear button).
const clear = `(section) => {
  const radio = [...section.querySelectorAll('input[type=radio], md-radio, fluent-radio')].find(r => r.checked)
  if (radio) {
    ;(radio.closest('.mdc-form-field, label, fluent-field') ?? radio).dispatchEvent(new PointerEvent('pointerdown', { bubbles: true }))
    radio.click()
    return 'radio'
  }
  const segment = section.querySelector('.mdc-segmented-button__segment--selected, .md3-segmented-button__segment--selected')
  if (segment) { segment.click(); return 'segment' }
  const native = section.querySelector('select')
  if (native) { native.value = ''; native.dispatchEvent(new Event('change')); return 'select' }
  const shoelace = section.querySelector('sl-select')
  if (shoelace) { shoelace.shadowRoot.querySelector('[part~="clear-button"]').click(); return 'sl-select' }
  const fluent = section.querySelector('fluent-dropdown')
  if (fluent) { fluent.value = ''; fluent.dispatchEvent(new Event('change')); return 'fluent-dropdown' }
  const md3 = section.querySelector('md-filled-select')
  if (md3) { md3.selectedIndex = 0; md3.dispatchEvent(new Event('change')); return 'md-filled-select' }
  const mdc2 = section.querySelector('.mdc-select .mdc-deprecated-list-item[data-value=""]')
  if (mdc2) { mdc2.click(); return 'mdc-select' }
  return null
}`

const drive = (name) => `(async () => {
  const clear = ${clear}
  const e = window.__laws[${JSON.stringify(name)}]
  const wait = () => new Promise(r => setTimeout(r, ${settle}))
  await wait()
  const registration = e.log.filter(x => x.phase === 'registration').map(x => x.value)
  const steps = []
  for (let k = 0; k < e.samples.length; k++) {
    const first = e.feed(k)
    const second = e.feed(k)
    const at = e.log.length
    await wait()
    steps.push({ k, first, second, late: e.since(at).map(x => x.value) })
  }
  let click = null
  if (e.shape === '}[') {
    const section = document.querySelector('section[data-bench=' + JSON.stringify(${JSON.stringify(name)}) + ']')
    const host = section.querySelector(${JSON.stringify(clickable)}) ?? section.lastElementChild
    const at = e.log.length
    host.click()
    await wait()
    click = { host: host.tagName.toLowerCase(), emitted: e.since(at).map(x => x.value) }
  }
  let decided = null
  if (e.shape === '][' && !['dragged', 'listItemCase'].includes(${JSON.stringify(name)})) {
    const section = document.querySelector('section[data-bench=' + JSON.stringify(${JSON.stringify(name)}) + ']')
    const isOpen = () => {
      const d = section.querySelector('md-dialog, .mdc-dialog, dialog, sl-dialog, fluent-dialog')
      if (!d) return null
      if (d.classList.contains('mdc-dialog')) return d.classList.contains('mdc-dialog--open') || d.classList.contains('mdc-dialog--opening')
      if (d.localName === 'fluent-dialog') return !!d.shadowRoot?.querySelector('dialog')?.open
      return !!d.open
    }
    const openAfterFeed = isOpen()
    const buttons = [...section.querySelectorAll('md-dialog [slot=actions] > *, .mdc-dialog__actions > button, dialog > button, sl-dialog sl-button[slot=footer], fluent-dialog fluent-button[slot=action]')]
    const host = buttons[buttons.length - 1]
    let cancelled = null
    if (buttons.length > 1) {
      const atCancel = e.log.length
      buttons[0].click()
      await wait()
      cancelled = { emitted: e.since(atCancel).map(x => x.value), openAfterCancel: isOpen() }
      e.feed(e.samples.length - 1)
      await wait()
      cancelled.reopened = isOpen()
    }
    const at = e.log.length
    host?.click()
    await wait()
    decided = { host: host?.tagName.toLowerCase() ?? null, emitted: e.since(at).map(x => x.value), openAfterFeed, openAfterDecision: isOpen(), cancelled }
  }
  let cleared = null
  if (${JSON.stringify(name)}.endsWith('Optional')) {
    const section = document.querySelector('section[data-bench=' + JSON.stringify(${JSON.stringify(name)}) + ']')
    const at = e.log.length
    const gesture = clear(section)
    await wait()
    const checked = [...section.querySelectorAll('input[type=radio], md-radio, fluent-radio')].filter(r => r.checked).length
      + section.querySelectorAll('.mdc-segmented-button__segment--selected, .md3-segmented-button__segment--selected').length
    cleared = { gesture, emitted: e.since(at).map(x => x.value), checked }
  }
  return { shape: e.shape, samples: e.samples, registration, steps, click, cleared, decided }
})()`

const same = (a, b) => JSON.stringify(a) === JSON.stringify(b)

// }{ components with no input of their own: displays and panes
const displays = new Set(['progress', 'linearProgress', 'progressBar', 'ratingDisplay', 'imagePane',
  'text', 'textAt', 'inCase', 'inCaseAt', 'inCase display', 'inCaseAt display',
  'filePicked', 'circle', 'rect', 'polyline', 'staticCircle', 'staticRect', 'translated', 'translatedAt',
  'inCaseAt drawing', 'focusArrayField among siblings', 'focusArrayField in a pane',
  'ul', 'ulAt', 'ol', 'olAt', 'dl', 'dlAt', 'tbody', 'tbodyAt', 'list', 'listAt', 'listWithin', 'listArray', 'imageList', 'listGroup', 'listGroupAt'])

// How many rows each form of Material's list shows once the bench's samples
// were fed: an array fed whole is reconciled to its last, and items fed one
// at a time stay, one per key.
const listRows = { list: 1, listAt: 1, listWithin: 1, listArray: 1, listItemCase: 2, listArrayCase: 2 }

// What each of the drawing's words leaves on its element once the bench's
// last sample was fed ({ at: { x: 60, y: 40 }, size: 15 }; a fixed shape
// draws its own value): the element and its attributes, as written.
const svgNS = 'http://www.w3.org/2000/svg'
const drawings = {
  circle: ['circle', { cx: '60.0', cy: '40.0', r: '15.0' }],
  rect: ['rect', { x: '60.0', y: '40.0', width: '30.0', height: '15.0' }],
  polyline: ['polyline', { points: '0.0,0.0 60.0,40.0 75.0,0.0' }],
  staticCircle: ['circle', { cx: '30.0', cy: '20.0', r: '10.0' }],
  staticRect: ['rect', { x: '5.0', y: '6.0', width: '70.0', height: '8.0' }],
  translated: ['g', { transform: 'translate(60.0 40.0)' }],
  translatedAt: ['g', { transform: 'translate(60.0 40.0)' }],
}
const drawingOf = (name, selector, attrs) => `(() => {
  const el = document.querySelector('section[data-bench=' + JSON.stringify(${JSON.stringify(name)}) + '] svg ' + ${JSON.stringify(selector)})
  if (!el) return null
  return { ns: el.namespaceURI, attrs: Object.fromEntries(${JSON.stringify(attrs)}.map(a => [a, el.getAttribute(a)])) }
})()`

// Readies the platform's own input on an editor's bench section: focuses a
// text field ('type') or a range ('key') for the harness to drive through
// CDP, returns where to click an unchecked radio, segment, tab or toggle
// (clicked for real through CDP), or picks another option of a select
// itself ('pick').
const prepare = (name) => `(() => {
  const section = document.querySelector('section[data-bench=' + JSON.stringify(${JSON.stringify(name)}) + ']')
  const e = window.__laws[${JSON.stringify(name)}]
  e.inputAt = e.log.length
  const q = sel => section.querySelector(sel)
  const text = q('textarea, input[type=text], input:not([type]), md-filled-text-field, md-outlined-text-field, sl-input, sl-textarea, fluent-text-input')
  if (text) { text.focus(); return 'type' }
  const range = q('input[type=range], md-slider, sl-range, fluent-slider, sl-rating')
  if (range) { range.focus(); return 'key' }
  const other = (values, current) => values.find(v => v !== '' && v !== current)
  const native = q('select')
  if (native) {
    native.value = other([...native.options].map(o => o.value), native.value)
    native.dispatchEvent(new Event('change'))
    return 'pick'
  }
  const shoelace = q('sl-select')
  if (shoelace) {
    shoelace.value = other([...shoelace.querySelectorAll('sl-option')].map(o => o.value), shoelace.value)
    shoelace.dispatchEvent(new Event('sl-change'))
    return 'pick'
  }
  const fluent = q('fluent-dropdown')
  if (fluent) {
    fluent.value = other([...fluent.querySelectorAll('fluent-option')].map(o => o.value), fluent.value)
    fluent.dispatchEvent(new Event('change'))
    return 'pick'
  }
  const md3 = q('md-filled-select')
  if (md3) {
    const options = [...md3.querySelectorAll('md-select-option')]
    md3.selectedIndex = options.findIndex(o => o.value !== '' && !o.selected)
    md3.dispatchEvent(new Event('change'))
    return 'pick'
  }
  const mdc2 = q('.mdc-select .mdc-deprecated-list-item:not([data-value=""]):not(.mdc-deprecated-list-item--selected)')
  if (mdc2) { mdc2.click(); return 'pick' }
  const clickable = [...section.querySelectorAll('input[type=radio], md-radio, fluent-radio')].find(r => !r.checked)
    ?? q('.mdc-segmented-button__segment:not(.mdc-segmented-button__segment--selected), .md3-segmented-button__segment:not(.md3-segmented-button__segment--selected)')
    ?? q('.mdc-tab:not(.mdc-tab--active), md-primary-tab:not([active])')
    ?? q('input[type=checkbox], .mdc-switch, md-checkbox, md-switch, md-filter-chip, md-icon-button, sl-switch, fluent-switch, .mdc-evolution-chip__action, .mdc-chip, .mdc-icon-button')
  if (clickable) {
    clickable.scrollIntoView({ block: 'center' })
    const box = clickable.getBoundingClientRect()
    return { x: box.left + box.width / 2, y: box.top + box.height / 2 }
  }
  return null
})()`

const typed = async (session) => {
  await session.send('Input.insertText', { text: 'X' })
}
const clicked = async (session, { x, y }) => {
  for (const type of ['mousePressed', 'mouseReleased']) {
    await session.send('Input.dispatchMouseEvent', { type, x, y, button: 'left', clickCount: 1 })
  }
}
const keyed = async (session) => {
  const key = { key: 'ArrowRight', code: 'ArrowRight', windowsVirtualKeyCode: 39, nativeVirtualKeyCode: 39 }
  await session.send('Input.dispatchKeyEvent', { type: 'rawKeyDown', ...key })
  await session.send('Input.dispatchKeyEvent', { type: 'keyUp', ...key })
}
const escaped = async (session) => {
  const key = { key: 'Escape', code: 'Escape', windowsVirtualKeyCode: 27, nativeVirtualKeyCode: 27 }
  await session.send('Input.dispatchKeyEvent', { type: 'rawKeyDown', ...key })
  await session.send('Input.dispatchKeyEvent', { type: 'keyUp', ...key })
}
const moused = (session, type, { x, y }) =>
  session.send('Input.dispatchMouseEvent', { type, x, y, button: type === 'mouseMoved' ? 'none' : 'left', buttons: type === 'mouseReleased' ? 0 : 1, clickCount: type === 'mouseMoved' ? 0 : 1 })

export const run = async ({ ev, session, assertEq, sleep, page, log }) => {
  for (let i = 0; i < 25 && !(await ev(`!!window.__laws`)); i++) await sleep(200)
  await sleep(600) // custom-element upgrade + FAST's deferred bind
  const names = await ev(`Object.keys(window.__laws)`)
  assertEq(names.length > 0, true, `[${page}] the bench registered its components`)

  for (const name of names) {
    const r = await ev(drive(name))
    const at = `[${page}] ${name} (${r.shape})`
    if (process.env.LAWS_DUMP) log(`  DUMP ${at} ${JSON.stringify(r)}`)

    if (r.shape === '}{') {
      for (const s of r.steps) {
        assertEq(s.first.length, 1, `${at} Answer: feed ${s.k} answered by exactly one row (got ${JSON.stringify(s.first)})`)
        assertEq(same(s.second, s.first), true, `${at} Repetition: feeding sample ${s.k} again answers the same (${JSON.stringify(s.first)} then ${JSON.stringify(s.second)})`)
        assertEq(s.late.length, 0, `${at} Answer within the step: nothing arrives after feed ${s.k} returns (late ${JSON.stringify(s.late)})`)
      }
    }
    if (r.cleared) {
      assertEq(same(r.cleared.emitted, [r.samples[0]]), true, `${at} clearing (${r.cleared.gesture}) stores the none case once (got ${JSON.stringify(r.cleared.emitted)})`)
      assertEq(r.cleared.checked, 0, `${at} clearing (${r.cleared.gesture}) leaves nothing checked`)
    }
    if (r.shape === '}{' && !displays.has(name)) {
      const gesture = await ev(prepare(name))
      if (gesture === 'type') await typed(session)
      if (gesture === 'key') await keyed(session)
      if (gesture?.x !== undefined) await clicked(session, gesture)
      await sleep(700) // past a debounced field's quiet window
      const emitted = await ev(`window.__laws[${JSON.stringify(name)}].since(window.__laws[${JSON.stringify(name)}].inputAt).map(x => x.value)`)
      const fed = r.samples[r.samples.length - 1]
      const stored = emitted[emitted.length - 1]
      assertEq(gesture !== null, true, `${at} Input: the bench knows how to edit it`)
      assertEq(emitted.length >= 1 && !same(stored, fed), true, `${at} Input (${gesture?.x !== undefined ? 'click' : gesture}): the user's edit stores a changed row (got ${JSON.stringify(emitted)} after ${JSON.stringify(fed)})`)
      if (stored && 'other' in fed) assertEq(stored.other, fed.other, `${at} Input: the edit keeps the rest of the row`)
    }
    if (r.shape === ']{' && r.samples.every(x => x.type === 'event')) {
      const label = r.samples[r.samples.length - 1].type
      const shown = await ev(`document.querySelector('section[data-bench=' + JSON.stringify(${JSON.stringify(name)}) + '] h3 ~ *').textContent.includes(${JSON.stringify(label)})`)
      assertEq(shown, true, `${at} Status: the fed case's label is shown (${JSON.stringify(label)})`)
    }
    if (r.shape === '}[') {
      for (const s of r.steps) {
        assertEq(s.first.length + s.second.length + s.late.length, 0, `${at} Answer: feeding sample ${s.k} fires nothing (got ${JSON.stringify([...s.first, ...s.second, ...s.late])})`)
      }
      assertEq(r.registration.length, 0, `${at} nothing fires at registration`)
    }
    if (name in listRows) {
      const shown = await ev(`document.querySelectorAll('section[data-bench=' + JSON.stringify(${JSON.stringify(name)}) + '] :is(md-list-item, li)').length`)
      assertEq(shown, listRows[name], `${at} Collection: one row per key fed`)
    }
    if (drawings[name]) {
      const [selector, attrs] = drawings[name]
      const drawn = await ev(drawingOf(name, selector, Object.keys(attrs)))
      assertEq(drawn?.ns ?? null, svgNS, `${at} Drawing: its element stands in the SVG namespace`)
      assertEq(drawn?.attrs ?? null, attrs, `${at} Drawing: the element carries the geometry last fed`)
    }
    if (name === 'inCaseAt drawing') {
      await ev(`window.__laws[${JSON.stringify(name)}].feed(0)`)
      const drawn = await ev(drawingOf(name, 'circle', ['r']))
      assertEq(drawn?.ns ?? null, svgNS, `${at} Drawing: a pane's content, built parked, stands in the SVG namespace`)
    }
    if (name === 'dragged') {
      const law = `window.__laws[${JSON.stringify(name)}]`
      const ghost = `(document.querySelector('section[data-bench="dragged"] g.ghost')?.getAttribute('transform') ?? null)`
      const since = async mark => ev(`${law}.since(${mark}).map(x => x.value)`)
      const mark = async () => ev(`${law}.log.length`)
      for (const s of r.steps) {
        assertEq(s.first.length + s.second.length + s.late.length, 0, `${at} Drag: feeding sample ${s.k} opens and fires nothing (got ${JSON.stringify([...s.first, ...s.second, ...s.late])})`)
      }
      assertEq(r.registration.length, 0, `${at} nothing fires at registration`)
      assertEq(await ev(ghost), 'translate(0.0 0.0)', `${at} Drag: a feed attaches the content, at rest`)
      let from = await mark()
      await escaped(session)
      await sleep(settle)
      assertEq(await ev(ghost), null, `${at} Drag: Escape detaches the content`)
      assertEq(await since(from), [], `${at} Drag: Escape emits nothing, the case consumed`)

      const press = await ev(`(() => {
        const svg = document.querySelector('section[data-bench="dragged"] svg')
        svg.scrollIntoView({ block: 'center' })
        const box = svg.getBoundingClientRect()
        return { x: Math.round(box.left) + 20, y: Math.round(box.top) + 20 }
      })()`)
      const carried = { x: press.x + 30, y: press.y + 12 }
      await moused(session, 'mouseMoved', press)
      await moused(session, 'mousePressed', press)
      from = await mark()
      await ev(`${law}.feed(1)`)
      assertEq(await ev(ghost), 'translate(0.0 0.0)', `${at} Drag: opened under a pressed pointer, the content is at rest`)
      await moused(session, 'mouseMoved', carried)
      await sleep(settle)
      assertEq(await ev(ghost), 'translate(30.0 12.0)', `${at} Drag: a move feeds the content how far the pointer went`)
      assertEq(await since(from), [], `${at} Drag: a move emits nothing`)
      await moused(session, 'mouseReleased', carried)
      await sleep(settle)
      const let_go = await since(from)
      assertEq(let_go.length, 1, `${at} Drag: the release emits once (got ${JSON.stringify(let_go)})`)
      assertEq([let_go[0]?.type, let_go[0]?.value?.n, let_go[0]?.value?.by], ['grabbed', 2, { x: 30, y: 12 }], `${at} Drag: the release re-emits the case with its row and how far it was carried`)
      assertEq(await ev(ghost), null, `${at} Drag: the release detaches the content`)

      await moused(session, 'mousePressed', press)
      from = await mark()
      await ev(`${law}.feed(0)`)
      await moused(session, 'mouseReleased', press)
      await sleep(settle)
      const still = await since(from)
      assertEq([still.length, still[0]?.value?.n, still[0]?.value?.by], [1, 1, { x: 0, y: 0 }], `${at} Drag: a press let go where it was made is a drag by nothing`)

      await moused(session, 'mousePressed', press)
      from = await mark()
      await ev(`${law}.feed(0)`)
      await ev(`window.dispatchEvent(new PointerEvent('pointercancel', { bubbles: true }))`)
      await sleep(settle)
      assertEq(await ev(ghost), null, `${at} Drag: the pointer taken away detaches the content`)
      assertEq(await since(from), [], `${at} Drag: the pointer taken away emits nothing`)
      await moused(session, 'mouseReleased', press)
      await sleep(settle)
      assertEq(await since(from), [], `${at} Drag: a release after the drag closed emits nothing`)
    }
    if (r.shape === '][' && r.decided) {
      for (const s of r.steps) {
        assertEq(s.first.length + s.second.length + s.late.length, 0, `${at} Modal: feeding sample ${s.k} opens and fires nothing (got ${JSON.stringify([...s.first, ...s.second, ...s.late])})`)
      }
      assertEq(r.registration.length, 0, `${at} nothing fires at registration`)
      assertEq(r.decided.host !== null, true, `${at} Modal: the dialog has its deciding button`)
      assertEq(r.decided.openAfterFeed, true, `${at} Modal: a feed opens the dialog`)
      assertEq(r.decided.openAfterDecision, false, `${at} Modal: the decision closes it`)
      const fed = r.samples[r.samples.length - 1]
      if (name === 'confirmed') {
        assertEq(r.decided.cancelled !== null, true, `${at} Modal: the dialog has a cancel button before its deciding one`)
        assertEq(r.decided.cancelled?.emitted, [], `${at} Modal: the cancel emits nothing, the case consumed`)
        assertEq(r.decided.cancelled?.openAfterCancel, false, `${at} Modal: the cancel closes it`)
        assertEq(r.decided.cancelled?.reopened, true, `${at} Modal: the next feed opens it again`)
        assertEq(r.decided.emitted, [fed], `${at} Modal: the confirm re-emits the fed case with the row shown`)
      }
      if (name === 'acknowledged' || name === 'modal') assertEq(r.decided.cancelled, null, `${at} Modal: the dismiss is its only button`)
      if (name === 'modal') assertEq(r.decided.emitted, [fed], `${at} Modal: the dismiss emits the fed case with the row shown`)
      if (name === 'acknowledged') assertEq(r.decided.emitted, [], `${at} Modal: the dismiss emits nothing, the case consumed`)
    }
  }
}
