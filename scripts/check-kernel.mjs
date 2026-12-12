// The kernel, made mechanical (guardrails L16). Only the definitions named
// below hold the `PUI` or `Slot` constructor; each names the test that
// proves it. Every other word, in the library, the vocabularies and the
// demos, is built from these, so a law proven of the kernel is kept by
// construction everywhere else. The check fails on a constructor use outside
// the list, and on a listed definition that no longer uses one (the list
// shrinks with the kernel, never lags behind it).
//
// `node scripts/check-kernel.mjs` checks; `--list` prints every site found.
import { readFileSync, readdirSync, statSync } from "node:fs";
import { join } from "node:path";

const kernel = {
  "src/PUI.purs": {
    // the carrier and its instances: test/Main.purs (value-level laws) and
    // test/Exhaustive.purs (the merges and the keyed square, every script to a bound)
    "newtype PUI": "the carrier",
    "instance Profunctor": "test/Main.purs",
    "instance Semigroupoid": "test/Main.purs, test/Exhaustive.purs",
    "instance Category": "test/Main.purs, test/Exhaustive.purs",
    "instance Costrong": "test/Main.purs",
    "instance Cochoice": "test/Main.purs",
    "instance Resolving": "test/Main.purs",
    "instance Coresolving": "test/Main.purs",
    "instance Retaining": "test/Main.purs",
    "instance Coretaining": "test/Main.purs",
    "instance RecordToRecord": "test/Exhaustive.purs",
    "instance RecordToVariant": "test/Exhaustive.purs",
    "instance VariantToVariant": "test/Exhaustive.purs",
    "instance VariantToRecord": "test/Exhaustive.purs",
    "instance Acting": "test/Exhaustive.purs",
    "instance Gathering": "test/Main.purs",
    "instance Dispatching": "test/Main.purs",
    "instance Accumulating": "test/Main.purs",
    "instance Hosting": "test/Main.purs (the Effect host)",
    // the slots and the lifted leaf protocols: test/Main.purs ("slot: …")
    // and test/Leaves.purs (each protocol against its specification)
    "newtype Slot": "test/Main.purs",
    inPlace: "test/Main.purs",
    placed: "test/Main.purs",
    beforeFeed: "test/Main.purs",
    afterFeed: "test/Main.purs",
    afterEmission: "test/Main.purs",
    emitsOn: "test/Main.purs",
    unheard: "test/Main.purs",
    besideUnheard: "test/Main.purs",
    editorOver: "test/Leaves.purs",
    optionOver: "test/Leaves.purs",
    dialogOver: "test/Leaves.purs",
    indicatorOver: "test/Main.purs",
    // the carrier's primitives: what no merge, strength or slot expresses —
    // a loop, time, a source, a feed decided or withheld, a run
    looped: "test/Main.purs",
    resolveFor: "test/Main.purs",
    keepingEdits: "test/Main.purs",
    unanswering: "test/Main.purs",
    ticks: "test/Main.purs",
    source: "test/Main.purs",
    reading: "test/Main.purs",
    stamping: "test/Main.purs",
    stampingEdits: "test/Main.purs",
    running: "test/Main.purs (action, load)",
    inCase: "test/Main.purs",
    provided: "test/Main.purs",
  },
  "src/PUI/Web.purs": {
    "instance Hosting": "scripts/smoke (the mount check)",
    fedChrome: "scripts/smoke (the readouts)",
    mountIn: "scripts/smoke (the mount check)",
    foreachWith: "scripts/smoke (the container action in the DOM)",
  },
  // the leaf-law bench builds raw leaves on purpose: it is what the laws are measured on
  "demo/laws/LawBench.purs": "*",
  // the probes read and write the carrier to observe it
  "test/Observing.purs": "*",
  "test/Main.purs": "*",
};

const walk = (dir) => readdirSync(dir).flatMap((n) => {
  const p = join(dir, n);
  return statSync(p).isDirectory() ? walk(p) : p.endsWith(".purs") ? [p] : [];
});

const use = /(?<![\w.])(PUI|Slot)(?=\s*(\$|do\b|\\|\((?!\.\.)|<\$>|<<<|[a-z_]\w*\)))|\bun (PUI|Slot)\b|\((PUI|Slot) [a-z_]\w*\)/;
const isType = (code) =>
  /::/.test(code) || /^\s*(->|=>|\.|forall)/.test(code) || /^\s*(import|newtype|data|type|class|derive)\b/.test(code);

const sites = [];
for (const file of [...walk("src"), ...walk("demo"), ...walk("test"), ...walk("extras")]) {
  let owner = null;
  readFileSync(file, "utf8").split("\n").forEach((line, i) => {
    const code = line.replace(/--.*$/, "");
    const top = code.match(/^newtype\s+(\w+)|^(?:else )?instance\s+(?:[^=]*=>\s*)?(\w+)|^([a-z_][\w']*)\b/);
    if (top) owner = top[1] ? `newtype ${top[1]}` : top[2] ? `instance ${top[2]}` : top[3];
    if (/^newtype (PUI|Slot)\b/.test(code)) { sites.push({ file, line: i + 1, owner: `newtype ${code.split(/\s+/)[1]}` }); return; }
    if (!isType(code) && use.test(code)) sites.push({ file, line: i + 1, owner });
  });
}

const allowed = (s) => kernel[s.file] === "*" || (kernel[s.file] && s.owner in kernel[s.file]);

if (process.argv.includes("--list")) {
  for (const s of sites) console.log(`${s.file}:${s.line}: ${s.owner}${allowed(s) ? "" : "  <- outside the kernel"}`);
  process.exit(0);
}

const outside = sites.filter((s) => !allowed(s));
const stale = Object.entries(kernel).flatMap(([file, names]) =>
  names === "*" ? [] : Object.keys(names).filter((n) => !sites.some((s) => s.file === file && s.owner === n)).map((n) => `${file}: ${n}`));

if (outside.length || stale.length) {
  if (outside.length) {
    console.error("constructor uses outside the kernel (guardrails L16) — derive the word over the kernel, or admit it with a test:");
    for (const s of outside) console.error(`  ${s.file}:${s.line}: ${s.owner}`);
  }
  if (stale.length) {
    console.error("kernel entries that no longer hold a constructor — take them off the list:");
    for (const s of stale) console.error(`  ${s}`);
  }
  process.exit(1);
}
const count = Object.values(kernel).reduce((n, v) => n + (v === "*" ? 0 : Object.keys(v).length), 0);
console.log(`✓ the kernel is ${count} definitions; no constructor elsewhere`);
