-- | The coined **sum→product** strength `Retaining` — the `]{` analogue of
-- | the ecosystem's `Data.Profunctor.Choice`, stated **positionally**
-- | (`Either`/`Tuple`) with no row in sight. Its co-strength is
-- | `Data.Profunctor.Coretaining`; its shape's row layer is
-- | `Data.Profunctor.Row.VariantToRecord`. A complement of the ecosystem's `Data.Profunctor`
-- | family, importing no `PUI` or row module, liftable into
-- | `purescript-profunctor` unchanged — hence the `extras/profunctor` package.
module Data.Profunctor.Retaining
  ( class Retaining
  , retain
  )
  where

import Data.Either (Either)
import Data.Profunctor (class Profunctor)
import Data.Tuple (Tuple)

-- | The **unary** sum→product strength for this shape: a **Mealy
-- | machine**, the dual of `RecordToVariant`'s `Resolving`. `retain`
-- | turns a component `p a b` into one that consumes either a fresh input
-- | `a` or the carried `c`, emitting an output `b` together with the next
-- | carried `c`:
-- |
-- | ```
-- | retain :: p a b -> p (Either a c) (Tuple b c)
-- |                        -- Left  a = fresh input
-- |                        -- Right c = resume from the carried c
-- | ```
-- |
-- | The carried `c` enters optionally (a branch of the sum input) and
-- | leaves guaranteed (product output), so every emission *always* holds
-- | an output and the next `c` — a productive stream. It has no binary
-- | form among the merges: the `]{` merge, `variantToRecord`, shares its
-- | output and remembers nothing, so an instance gives `retain` a body of
-- | its own. No `(->)` instance: a
-- | function keeps nothing, so it has no `c` to place in the product on
-- | a fresh `Left a`, and no `b` on a `Right c` resume.
-- |
-- | **Laws.** Naturality in `a`, `b` and dinaturality in `c` come free
-- | (parametricity); the Tambara coherences are absent for the same reason
-- | as `Resolving`'s — the mixed sides do not compose into one action —
-- | so the class alone is property-light: its equational content is the
-- | retraction with `Coretaining` given an initial value,
-- | `coretain (x >>> retain g) ≈ g` for any
-- | `x :: p (Either a c) (Either a c)` that passes what it is fed and
-- | emits `Right c0` before any input
-- | (test/Main.purs), and an optic over it would have
-- | sound existential constructors but no completeness. It has no row form: a component is typed at one row
-- | (`Data.Profunctor.Row`, *What is deliberately not here*).
class Profunctor p <= Retaining p where
  retain :: forall a b c. p a b -> p (Either a c) (Tuple b c)
