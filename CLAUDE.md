# Bambik

A prototype PureScript library implementing **Profunctor User Interfaces**. A UI component is a profunctor, so the lens that focuses a field is the value that mounts that field's editor into the form. There is no virtual DOM, no global store and no message plumbing.

This file is a map. Each topic is stated once, in the document named below; read it there and do not restate it here. This file holds only what no other document states: how to work in this repo, deploy, and release.

## Where things are stated

| Topic | Document |
| --- | --- |
| The idea | README.md (the entry); `Data.Profunctor.Row`'s header (the algebra in brief); the demos in `README.md`'s *Start here* order (the idea in practice). An older talk — `doc/presentation-20min.md` — is kept for archival reasons only; it predates the current carrier and vocabulary. |
| Library rules (MUST / MUST NOT) and the admission gates for any new combinator, class, component or demo idiom | doc/guardrails.md. A change that breaks a rule is wrong even if it works. **L15** (the demos are the compatibility contract) and **L16** (the import tower) apply to every change. |
| How application code is written, demos included: terms, the four shapes and their names in the app's cycle, the pipeline, app shape, code style | doc/writing.md. Read it before writing or reviewing a demo. Its deployed copies are the `#code-style`/`#tracing` notes in demo/index.html and demo/workflow.html; update them when writing.md changes. The authoring skill at `.claude/skills/developing-bambik-apps/` links to it at a raw GitHub URL. |
| What each word does, its signature and its laws | the module headers (`npm run api-docs` renders them into `generated-docs/md/`) |
| The algebra: shapes, merges, units, strengths, laws | `Data.Profunctor.Row`'s header; extras/*/README.md for each package |
| The carrier contract | `PUI`'s header, src/PUI.purs |
| A design-system vocabulary: its basis, page setup, exclusives and gaps | its module header, src/PUI/Web/*.purs; interchangeability is guardrail L20 |
| The forked compiler — what it adds and why | doc/variant-sugar.md (the reference for the three sugar forms and their desugarings) |
| The pins and how an application consumes the library | doc/bootstrap.md (*Pins*, *Troubleshooting*) — the single source of truth for the fork and variant-library versions. The skill links to it at a raw GitHub URL. |
| Tracing and the starvation watchdog | doc/writing.md, *When it does not propagate* |
| Each tool's usage | the header comment of its script (see *Verification*) |
| The demo registry and naming conventions (one app per directory, twins, module names) | the header of scripts/demos.mjs |
| Demo page chrome | the header of demo/page.js |
| The reading order through the demos | README.md, *Start here* |
| 7GUIs | doc/7guis-comparison.md |
| Diner and the benchmark | doc/benchmark-plan.md; `Diner.Service`'s header |
| History | the git log, and up to 2026-11-19 `git show 14be75ce:CHANGELOG.md`. Notes on removed features go only in commit messages. |

## Source map

- **src/PUI.purs**: the carrier `PUI`, the knot `looped`, the host-neutral vocabulary, and the plumbing the vocabularies build on (its export list keeps them apart).
- **src/PUI/Web.purs** (+ .js): the DOM carrier and the element-neutral web vocabulary.
- **src/PUI/Web/HTML.purs**, **SVG.purs**: the plain-HTML floor and SVG.
- **src/PUI/Web/{MDC2,MDC3,Shoelace,Fluent,Bootstrap}.purs** (+ .js): the design-system vocabularies.
- **extras/**: the algebra under the carrier, in five packages (row-profunctor, keyed-profunctor, profunctor, variant, record), each but variant with a README.md.
- **test/**: Main.purs (the laws), Exhaustive.purs (bounded exhaustive check of the merges), Observing.purs (probe handles).
- **demo/7guis/**, **demo/nguis/**: the demo suites. **demo/laws/**: the leaf-law benches. **demo/diner/**: the Diner application.
- **scripts/**: the demo registry, bundler, dev server, checks, smoke tests, part tests and benchmark.

## Working in this repo

- Setup: `npm install`, `export PATH=$PWD/node_modules/.bin:$PATH`, `spago build`. `purs --version` must report `0.15.16 [development build ...]`.
- Keep `spago build -w` running in the background and read its output after each edit. It covers the library, the tests and the demos. It exits when stdin closes, so never redirect from `/dev/null`.
- Run only one watcher per `output/`. Parallel agents use `flock <lockfile> spago build` or git worktrees.
- `npm run dev [name|app|set …]` serves the demos at `http://127.0.0.1:1234/`.

## Verification

Before anything merges, all four L15 commands must pass in full: `spago build`, `spago test`, `npm run bundle-demos`, `npm run smoke`. Each tool's manual is its header:

| Command | Manual |
| --- | --- |
| `spago test` | test/Main.purs, test/Exhaustive.purs |
| `npm run smoke` | scripts/smoke/run.mjs (bundle the demos first) |
| `npm run part -- <app> [Part]` | scripts/part-test.mjs |
| `npm run check-view-model` | scripts/check-view-model.mjs |
| `npm run check-determined` | scripts/check-determined.mjs (guardrail L18) |
| `npm run bench` | scripts/bench/run.mjs, doc/benchmark-plan.md (about 30 min; not part of L15) |

## Deploying demos

1. `npm run bundle-demos` (scripts/bundle.mjs).
2. `npm run deploy-demos` copies the demo tree to host `xyz` (root@erykciepiela.xyz, see `~/.ssh/config`) at `/var/www/html/bambik/demo/`. It deletes nothing, so a removed or renamed directory stays on the host until you remove it by hand. `npm run deploy-diner` publishes Diner on its own at `/var/www/html/diner/`.
3. Check that `http://erykciepiela.xyz/bambik/demo/<d>/` (or `/diner/`) returns 200 over plain HTTP.

## Cutting a release

1. Before tagging, update the tag in the dependency table of `doc/bootstrap.md`, so the tagged tree names its own tag. The same file names the variant fork's tag twice (the table and the `packages.dhall` template); both must equal the one in this repo's `packages.dhall`. Nothing else in the scaffold carries a version.
2. Run the full L15 check, tag the verified commit (`git tag -a vX.Y.Z`), and push the tag and the branch.
3. Build the skill archive from the tagged tree, so it matches the tag exactly, and create the release with it attached. `bootstrap.md` and `writing.md` live in `doc/`, outside the skill folder, and the skill's `SKILL.md` and `building.md` link to them at `raw.githubusercontent.com/.../main/...` for in-repo browsing; the archive step rewrites `main` to `vX.Y.Z` so the shipped skill names its own tag. `gh` is logged in through `gh auth login`, its token in the system keyring; `GITHUB_TOKEN` must not be set, since `gh` prefers it to the keyring. By decision, the body contains only the skill-usage prompt with this tag's asset URL, in `body.md`:

```sh
mkdir -p /tmp/skillpack && cd /tmp/skillpack
git -C <repo> archive vX.Y.Z .claude/skills/developing-bambik-apps | tar x --strip-components=2
# Rewrite the two raw-URL refs in SKILL.md and building.md so the shipped
# skill points at the tagged doc/writing.md and doc/bootstrap.md.
sed -i "s#/restaumatic/bambik/main/doc/#/restaumatic/bambik/vX.Y.Z/doc/#g" \
  developing-bambik-apps/SKILL.md developing-bambik-apps/building.md
tar czf developing-bambik-apps-vX.Y.Z.tar.gz developing-bambik-apps
gh release create vX.Y.Z developing-bambik-apps-vX.Y.Z.tar.gz --repo restaumatic/bambik \
  --verify-tag --title "bambik vX.Y.Z" --notes-file body.md
```

4. To verify, `gh release view vX.Y.Z --repo restaumatic/bambik --json isDraft,assets` must show the asset's `state` as `uploaded` and `isDraft` false. Then run README's install one-liner, with the new tag, into a throwaway directory. Finally, update the tag in README's install command and release link.
