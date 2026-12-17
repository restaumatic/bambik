
# Profunctor User Interfaces

This is a prototype of the idea of *profunctor user interfaces* for Web/Material Design Component-based UIs written in [PureScript](https://www.purescript.org/).

[The algebra in brief — `Data.Profunctor.Row`'s header](/extras/row-profunctor/Data/Profunctor/Row.purs)

[Variant syntax sugar — the forked PureScript compiler this repo builds on](/doc/variant-sugar.md)

# Using it in your own application

bambik is consumed as a spago git package pinned to a release tag — no clone,
nothing vendored. The [v0.1.14 release](https://github.com/restaumatic/bambik/releases/tag/v0.1.14)
ships **`developing-bambik-apps`**, the authoring skill: how to bootstrap a
project, the vocabulary and its four row shapes, separation of concerns, the
definitive code-style contract, and the build/verify workflow — with a scaffold
that produces a working application, left running in dev mode.

Its `bootstrap.md` gives the `packages.dhall` entry and the two toolchain pins
the library requires (the variant-sugar compiler and the matching
`purescript-variant` fork; stock `purs` cannot build bambik).

```bash
mkdir -p .claude/skills
curl -sL https://github.com/restaumatic/bambik/releases/download/v0.1.14/developing-bambik-apps-v0.1.14.tar.gz | tar xz -C .claude/skills
```

Its source of truth is [.claude/skills/developing-bambik-apps/](/.claude/skills/developing-bambik-apps/);
[bootstrap.md](/.claude/skills/developing-bambik-apps/bootstrap.md) is readable on
its own if you would rather follow the procedure by hand.

# Start here

1. **Install.** The toolchain is one command: `npm install` fetches the forked
   compiler as a pinned GitHub release together with the matching variant
   library — nothing is built locally.

2. **Read the demos in order**, running each with `npm run dev <name>` (served
   at `http://127.0.0.1:1234/`): counter, temperature-converter, flight-booker,
   todo-list, checkout, order-form — each adding one idea to the last.

3. **Then read**
   [writing.md's *What the laws guarantee*](/.claude/skills/developing-bambik-apps/writing.md)
   for what the six shape laws buy you when composing. (`writing.md` ships
   inside the authoring skill at `.claude/skills/developing-bambik-apps/`, but
   it reads standalone.)

Two illustrative runs beyond the reading list:

- `npm run dev order-form` — [Material Design Component UI](demo/nguis/order-form/MDC2.purs).
- `npm run dev restaurant-menu` — [plain HTML UI](demo/nguis/restaurant-menu/RestaurantMenu.purs), a fancy static page with no Material components, part of the nGUIs set.
