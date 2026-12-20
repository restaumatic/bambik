-- | The **co-strength** of `Data.Profunctor.Retaining` — the `]{` analogue
-- | of the ecosystem's `Data.Profunctor.Cochoice`, stated **positionally**
-- | (`Either`/`Tuple`). It has no row form (what an unfold carries is a
-- | field of the row a loop re-feeds). Like its strength, a complement of
-- | the ecosystem's own, importing no `PUI` or row module — hence the
-- | `extras/profunctor` package.
module Data.Profunctor.Coretaining
  ( class Coretaining
  , coretain
  )
  where

import Data.Either (Either)
import Data.Profunctor (class Profunctor)
import Data.Tuple (Tuple)

-- | The **co-strength** of `Retaining` — its retraction: where `retain`
-- | *adds* the carried `c`, resumable, `coretain` *ties* it. Every
-- | emission `Tuple b c` yields `b` and immediately re-enters the wrapped
-- | profunctor as a `Right c` resume — a **productive unfold**/generator:
-- | the carried `c` loops back while output flows on every emission (the
-- | dual corner to `Coresolving`'s terminating fold in the trace quartet).
-- |
-- | Retraction law — given an initial value, because on a `p` whose
-- | `retain` withholds until both halves of its pair are known (on `PUI`,
-- | `retain`'s own doc) the raw composite `coretain (retain g)` is dead
-- | without a starting value (`retain` waits on a resume only emissions
-- | can trigger): `coretain (x >>> retain g) ≈ g` for any
-- | `x :: p (Either a c) (Either a c)` that passes what it is fed and
-- | emits `Right c0` before any input — the carried `c` must enter
-- | somewhere, and `x` is where. Tested in test/Main.purs.
-- |
-- | (No `(->)` instance: feedback needs the carried `c` kept between
-- | inputs.)
class Profunctor p <= Coretaining p where
  coretain :: forall a b c. p (Either a c) (Tuple b c) -> p a b
