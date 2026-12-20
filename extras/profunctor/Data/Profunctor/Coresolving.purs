-- | The **co-strength** of `Data.Profunctor.Resolving` — the `}[` analogue
-- | of the ecosystem's `Data.Profunctor.Costrong`, stated **positionally**
-- | (`Tuple`/`Either`). It has no row form (what a loop carries is a field
-- | of the row it re-feeds). Like its strength, a
-- | complement of the ecosystem's own, importing no `PUI` or row module —
-- | hence the `extras/profunctor` package.
module Data.Profunctor.Coresolving
  ( class Coresolving
  , coresolve
  )
  where

import Data.Either (Either)
import Data.Profunctor (class Profunctor)
import Data.Tuple (Tuple)

-- | The **co-strength** of `Resolving` — its retraction: where `resolve`
-- | *adds* the carried `c`, `coresolve` *ties* it. A `Right c` emission
-- | is kept as the carried `c` paired with subsequent inputs (one emitted
-- | between inputs re-feeds the last of them, one answered within an
-- | input's own step is only kept); a `Left b` exits.
-- | Semantically a **terminating fold**: inputs accumulate through `c` until
-- | the wrapped profunctor decides `b` — the fourth loop flavor in the trace
-- | quartet (`Costrong` = a carried value emitting each round, `Cochoice`
-- | = iteration emitting at exit, `Coresolving` = a carried value
-- | emitting at exit, `Coretaining` = iteration emitting each round).
-- |
-- | Retraction law — given an initial value, because on a `p` whose
-- | record outputs wait for every field (on `PUI`, the record gate,
-- | `PUI`'s header) the raw composite `coresolve (resolve g)` is dead
-- | without a starting value (each waits on the other; of the four
-- | traces only `Cochoice`'s `unleft (left g) = g` holds raw):
-- |
-- | ```
-- | coresolve (resolve g >>> x) ≈ g
-- | ```
-- |
-- | for any `x :: p (Either b c) (Either b c)` that passes what it is fed
-- | and emits `Right c0` before any input — the carried `c` must enter
-- | somewhere, and `x` is where. Tested in test/Main.purs.
-- |
-- | (No `(->)` instance: feedback needs the carried `c` kept between
-- | inputs.)
class Profunctor p <= Coresolving p where
  coresolve :: forall a b c. p (Tuple a c) (Either b c) -> p a b
