// Every demo runs (guardrail L15): each page in the registry loads its bundle,
// mounts into the demo column, throws nothing, and logs no warning or error
// for longer than the knowledge gates' starvation watchdog takes to speak —
// so an unprimed gate, a failed custom-element bind or a crashing leaf on any
// page fails here by name. What an app does with its wiring is its own code's
// business, checked by the compiler and the laws; this checks that the
// `PUI Web` actually runs it in a browser. A vocabulary's `body` also dresses
// the page at mount where the dressing leaves a DOM footprint (guardrails L11).
// And a page at rest is still where it is not seen: every transaction has a
// progress indicator, and one that animated between runs would be paid for
// in every frame.
import { all } from '../../demos.mjs'

const pages = all.filter(d => d.set !== 'laws')
export const demos = pages.map(d => d.name)
export const url = '/demo/'

// past the 3s starvation watchdog
const watch = 3500
const batch = 10

const dressed = {
  mdc2: `document.body.classList.contains('mdc-typography')`,
  mdc3: `[...document.adoptedStyleSheets].some(s => [...s.cssRules].some(r => r.cssText.includes('md-typescale')))`,
  fluent: `getComputedStyle(document.documentElement).getPropertyValue('--colorNeutralBackground1').trim() !== ''`,
}

// a demo mounts into the demo column, an application's plain page into its body
const mounted = `(() => {
  const host = document.getElementById('demo-column') ?? (document.getElementById('page-header') ? null : document.body)
  return !!host && [...host.childNodes].some(n => n.id !== 'demo-note' && !['SCRIPT', 'STYLE', 'TEMPLATE'].includes(n.nodeName) && (n.nodeType === 1 || (n.nodeType === 3 && n.textContent.trim() !== '')))
})()`

// animations with no end running on an element that is out of sight
const animatingUnseen = `(() => {
  const roots = [document]
  const walk = r => { for (const el of r.querySelectorAll('*')) if (el.shadowRoot) { roots.push(el.shadowRoot); walk(el.shadowRoot) } }
  walk(document)
  const unseen = []
  for (const r of roots) for (const a of r.getAnimations()) {
    if (a.playState !== 'running' || a.effect?.getComputedTiming().iterations !== Infinity) continue
    let host = a.effect.target
    while (host && host.getRootNode() !== document) host = host.getRootNode().host
    if (host && !host.checkVisibility({ opacityProperty: true, visibilityProperty: true }))
      unseen.push((a.animationName ?? 'animation') + ' on ' + host.tagName.toLowerCase() + [...host.attributes].map(t => '[' + t.name + (t.value ? '="' + t.value + '"' : '') + ']').join(''))
  }
  return unseen
})()`

export const run = async ({ open, assertEq, sleep }) => {
  for (let i = 0; i < pages.length; i += batch) {
    const chunk = pages.slice(i, i + batch)
    const sessions = await Promise.all(chunk.map(d => open(`/${d.page}`)))
    await sleep(watch)
    for (const [k, d] of chunk.entries()) {
      const s = sessions[k]
      const at = d.page
      assertEq(await s.ev(mounted), true, `${at} mounts`)
      assertEq(s.events, [], `${at} runs clean: no exception, warning or error`)
      // a tab in the background does not render, and goes on listing the
      // animations of an indicator that has since been put away: the page
      // is asked while it is the one in front
      await s.send('Page.bringToFront')
      await sleep(150)
      assertEq(await s.ev(animatingUnseen), [], `${at} is still where it is not seen: no hidden indicator animates`)
      if (dressed[d.variant]) assertEq(await s.ev(dressed[d.variant]), true, `${at} is dressed by its vocabulary's body`)
      await s.close()
    }
  }
}
