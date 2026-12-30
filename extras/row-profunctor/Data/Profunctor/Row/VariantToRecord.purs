-- | The qualified-`do` module of the `]{` merge, `Data.Profunctor.Row`'s
-- | `variantToRecord`, where the merge and its laws are stated. `bind` and
-- | `discard` merge a line with the lines after it, so a `do` block is
-- | the merge of its lines.
-- |
-- | One line is fed, the one whose cases hold the case fed, and what it
-- | gives leaves beside what the others gave last: the block's input
-- | and its output are each the disjoint union of its lines'
-- | (`DisjointUnion`), so a case or a field of two lines is a compile
-- | error naming it.
module Data.Profunctor.Row.VariantToRecord
  ( bind
  , discard
  )
  where

import Data.Profunctor.Row (class DisjointUnion, class VariantToRecord, variantToRecord)
import Data.Unit (Unit, unit)

bind
  :: forall p i1 i2 i o1 o2 o
   . VariantToRecord p
  => DisjointUnion i1 i2 i
  => DisjointUnion o1 o2 o
  => p [ | i1 ] { | o1 }
  -> (p [ | i1 ] { | o1 } -> p [ | i2 ] { | o2 })
  -> p [ | i ] { | o }
bind first cont = variantToRecord first (cont first)

discard
  :: forall p i1 i2 i o1 o2 o
   . VariantToRecord p
  => DisjointUnion i1 i2 i
  => DisjointUnion o1 o2 o
  => p [ | i1 ] { | o1 }
  -> (Unit -> p [ | i2 ] { | o2 })
  -> p [ | i ] { | o }
discard first cont = bind first (\_ -> cont unit)
