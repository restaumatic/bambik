# Variant syntax sugar (a forked compiler)

bambik does **not** build with a stock PureScript compiler. It pins a **fork of
`purs`** — the `purescript` dependency in [`package.json`](../package.json),
version `0.15.16-variant.9` — which adds first-class syntactic sugar for
**Variants**, the exact dual of the record sugar (`{ … }`, `_.label`) that stock
PureScript already gives products.

Variants are how bambik types a component's cases, emitted or fed (sum types:
one case at a time), so they appear everywhere; the fork
makes writing them as ergonomic as records. Everything below is purely
**syntactic** — it desugars to the same `Prim.Variant.Variant` type and the same
runtime representation the [`purescript-variant`](https://github.com/natefaubion/purescript-variant)
library uses, so library functions (`inj`, `on`, `match`, `expand`, `contract`)
interoperate freely with the sugar.

The fork adds a new builtin `Prim.Variant.Variant :: Row Type -> Type` (the dual
of `Prim.Record`), implicitly in scope, plus three sugar forms.

## Status and installation

The fork is a pinned release, not a local build; `npm install` is the whole
toolchain step. For the pins and how to consume them in a new project, see
[the skill's `bootstrap.md`](../.claude/skills/developing-bambik-apps/bootstrap.md)
(*Pins*). Stock `purs` cannot build bambik: the library's own signatures use
the `[ … ]` sugar, and the first error a stock compiler reports is
`Module Prim.Variant was not found`.

## 1. Type sugar — `[ … ]`

`[ … ]` is sugar for `Variant ( … )`, mirroring `{ … }` for `Record ( … )`. No
import is needed, and it is **two-way**: variant types are pretty-printed back as
`[ … ]` in errors, docs, and the REPL.

| stock | sugar |
|---|---|
| `Variant ( a :: X, b :: Y )` | `[ a :: X, b :: Y ]` |
| `Variant ( a :: X \| r )` | `[ a :: X \| r ]` |
| `Variant ()` | `[]` |
| `Variant r` (tail only) | `[ \| r ]` |

```purescript
closed :: [ a :: Int, b :: String ] -> Int
open   :: forall r. [ a :: Int | r ] -> Int
empty  :: [] -> Int
```

Nesting works as expected: `[ foo :: [ bar :: String ] ]`.

## 2. Constructor sugar — `.label`

`.label x` builds an (open) variant carrying `x` in case `label`; bare `.label`
is the injector **function** — the value-level dual of the record accessor
section `_.label`.

| stock | sugar |
|---|---|
| `inj (Proxy :: _ "ok") 42` | `.ok 42` |
| `\x -> inj (Proxy :: _ "ok") x` | `.ok` |

```purescript
closed :: Variant ( ok :: Int, err :: String )
closed = .ok 42

mkOk :: forall r. Int -> Variant ( ok :: Int | r )
mkOk = .ok

mapped :: Array (Variant ( ok :: Int | () ))
mapped = map (.ok) [1, 2, 3]          -- injector section, first-class

nested = .foo.bar "abc"               -- dot-chain: .foo (.bar "abc")
```

## 3. Pattern sugar — `case _ of .label binder ->`

`.label binder` matches one case and binds its payload — the elimination dual of
the `.label` injector, and the variant analogue of pattern-matching a data
constructor. Dot-chains nest (`.foo.bar n`).

```purescript
describe :: Variant ( ok :: Int, err :: String ) -> String
describe v = case v of
  .ok n  -> "ok:" <> show n
  .err e -> "err:" <> e
  _      -> "?"                        -- catch-all REQUIRED (see below)

unwrapNested v = case v of
  .foo.bar n -> n
  _          -> 0
```

> **A `_` catch-all is required.** Exhaustiveness checking is not yet
> type-directed for variants — the checker runs before type-checking and cannot
> see the scrutinee's row — so even a "complete" match needs a `_`/`Partial`
> fallback to avoid a partiality warning.

## Scope

The constructor and pattern forms need a **literal** label, so they have no
site in the row-profunctor library itself — it constructs and eliminates
variants through `inj (Proxy @l)` / `on (Proxy @l)` with a type variable
`l`. They apply only to concrete code: the demos' business modules, the
tests, and downstream business code. Record sugar (`{ … }`, `{ | r }`, `{}`,
`_.label`) is stock PureScript — not part of the fork.

The fork is purely *syntactic*: `Data.Variant`'s runtime machinery (`inj`,
`on`, `case_`, `expand`, `contract`, `Contractable`, `RowLabels`) has no
sugar equivalent, so the library still imports it. Pattern sugar never
replaces an exhaustive `match { … }` — it *requires* a `_` catch-all (§3),
which would silently swallow a forgotten case.
