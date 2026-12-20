-- | The coined **product→sum** strength `Resolving` — the `}[` analogue of
-- | the ecosystem's `Data.Profunctor.Strong`, stated **positionally**
-- | (`Tuple`/`Either`) with no row in sight. Its co-strength is
-- | `Data.Profunctor.Coresolving`; the row layer on it is
-- | `Data.Profunctor.Row.RecordToVariant`. A complement of the ecosystem's `Data.Profunctor`
-- | family, importing no `PUI` or row module, liftable into
-- | `purescript-profunctor` unchanged — hence the `extras/profunctor` package.
module Data.Profunctor.Resolving
  ( class Resolving
  , resolve
  )
  where

import Data.Either (Either)
import Data.Profunctor (class Profunctor)
import Data.Tuple (Tuple)

-- | The **unary** product→sum strength for this shape: one **round of a
-- | loop**, where `Left` exits and `Right` continues. `resolve` runs a
-- | component `p a b` on an input `a` alongside the carried `c`:
-- |
-- | ```
-- | resolve :: p a b -> p (Tuple a c) (Either b c)
-- |                                      -- Left  b  exits
-- |                                      -- Right c  continues
-- | ```
-- |
-- | The carried `c` enters guaranteed (product input) and leaves
-- | optionally (a branch of the sum output), so the round may *halt*. It
-- | is the positional product→sum merge `p a b -> p c d -> p (Tuple a c)
-- | (Either b d)` with its second operand fixed to `identity`, from a
-- | product's component to a sum's case: the carried `c` loops as it is
-- | fed and `b` exits the loop as `p a b` emits it.
-- | No `(->)` instance: a function answers each input once, so it cannot
-- | pass both a loop and a decision, and could only give the trivial
-- | always-`Left` round.
-- |
-- | **Laws.** Naturality in `a`, `b` and dinaturality in `c` come free
-- | (parametricity); the Tambara coherences are **deliberately absent and
-- | provably unavailable**: at `c := 1` a lawful unit coherence would force
-- | `resolve g = rmap Left g`, erasing the loop, and two nested `resolve`s
-- | cannot fuse even in principle — the carried `c` and `d` compose as
-- | `c × d` on the input and as `c + d` on the output, and no single
-- | type carries both. So
-- | this is a **single-application mixed strength**, not a Tambara module,
-- | and the class alone is property-light: a `p` without a
-- | `Coresolving` half admits degenerate instances (a `resolve` that
-- | always takes `Left`). Its equational content is the retraction with
-- | its co-strength given an initial value,
-- | `coresolve (resolve g >>> x) ≈ g` for any
-- | `x :: p (Either b c) (Either b c)` that passes what it is fed and
-- | emits `Right c0` before any input
-- | (`Data.Profunctor.Coresolving`; test/Main.purs), and an optic over
-- | it would have sound existential constructors but no
-- | completeness (Pastro–Street does not apply). It has no row
-- | form — a component is typed at one row (`Data.Profunctor.Row`, *What is
-- | deliberately not here*).
class Profunctor p <= Resolving p where
  resolve :: forall a b c. p a b -> p (Tuple a c) (Either b c)
