# extras/profunctor — what a profunctor has before rows

Two small notions over `Profunctor` alone, with nothing of rows in them.
Each claims a `Data.Profunctor.*` name because it belongs in the
ecosystem's `profunctor` family, and could be lifted there unchanged.

- [`Data.Profunctor.Zero`](Data/Profunctor/Zero.purs): the **zero** of a
  profunctor, the component fed anything and emitting nothing at every
  pair of types, `none` — `ArrowZero`'s `zeroArrow` stated over
  `Profunctor`.
- [`Data.Profunctor.Ocular`](Data/Profunctor/Ocular.purs): an **ocular**,
  a wrapper of a profunctor's components at every type, `forall a b. p a
  b -> p a b`.

Nothing here imports `PUI`, `Effect` or the row package. What the row
algebra asks of the zero, every merge's unit operand, is stated in
[`extras/row-profunctor`](../row-profunctor/README.md)'s
`Data.Profunctor.Row`; an ocular's law over merges is in its own header.
