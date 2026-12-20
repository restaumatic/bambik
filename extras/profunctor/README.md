# extras/profunctor — complements of `purescript-profunctor`

Modules here claim names in **`Data.Profunctor.*`**, the namespace of
[`purescript-profunctor`](https://pursuit.purescript.org/packages/purescript-profunctor),
because they belong in that library's family — beside `Strong`, `Choice`,
`Costrong` and `Cochoice` — and follow its layout: **one class per module**,
with duals split into separate files exactly as `Strong` and `Costrong` are.

Nothing here imports `PUI` or a row module. Each class is stated
**positionally** (`Tuple`/`Either`) like the ecosystem's own, so the four
strength classes could be lifted upstream unchanged. Their signatures,
laws and intuitions are in the module headers under
[`Data/Profunctor/`](Data/Profunctor/).

At the mixed shapes the carried `c` *crosses* the tensors (`Tuple` to
`Either`, or back), which is not a Tambara action — hence the coinage, and
hence `PUI m` instances but no `(->)`: `resolve` needs a merge passing both
sides' emissions (a function answers once), `retain` needs the carried `c`
kept between inputs.

No optic is built over these classes, and none of them has a row form in
[`extras/row-profunctor`](../row-profunctor/README.md): a component is typed
at one row, and what a loop carries is a field of its row, so the row layer
reaches only `Lens` and `Prism` at one label, written over its merges
(`focusField`, `focusCase`). `resolve` is the `}[` merge beside `identity`
at one label; `retain` is no merge's and has a body of its own. The
classes' laws are tested on `PUI` in the repo's `test/Main.purs`.

## Building

Covered by the single glob `extras/**/*.purs` in the repo's `spago.dhall`.
An application consuming bambik as a spago git package adds
`.spago/bambik/<tag>/extras/*/Data/**/*.purs` to its own `sources` — spago
globs a git dependency as `.spago/<pkg>/<ver>/src/**/*.purs`, hardcoded, so
modules outside `src/` are otherwise never compiled. See
[the skill's `bootstrap.md`](../../.claude/skills/developing-bambik-apps/bootstrap.md).

## Upstreaming

A single-PR plan for landing the four class modules in
[`purescript/purescript-profunctor`](https://github.com/purescript/purescript-profunctor)
— governance process, the case to make, code changes required, PR
mechanics — is in [`doc/profunctor-upstream-plan.md`](../../doc/profunctor-upstream-plan.md).
