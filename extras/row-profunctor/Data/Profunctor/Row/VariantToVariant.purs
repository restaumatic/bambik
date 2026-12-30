-- | The qualified-`do` module of the `][` merge, `Data.Profunctor.Row`'s
-- | `variantToVariant`, where the merge and its laws are stated. `bind` and
-- | `discard` merge a line with the lines after it, so a `do` block is
-- | the merge of its lines.
-- |
-- | One line is fed, the one whose cases hold the case fed, and it
-- | answers into the one output row all lines share: the block's input
-- | is the disjoint union of its lines' (`DisjointUnion`), so a case
-- | taken by two lines is a compile error naming it.
module Data.Profunctor.Row.VariantToVariant
  ( bind
  , discard
  )
  where

import Data.Profunctor.Row (class DisjointUnion, class VariantToVariant, variantToVariant)
import Data.Unit (Unit, unit)

bind
  :: forall p i1 i2 i o
   . VariantToVariant p
  => DisjointUnion i1 i2 i
  => p [ | i1 ] [ | o ]
  -> (p [ | i1 ] [ | o ] -> p [ | i2 ] [ | o ])
  -> p [ | i ] [ | o ]
bind first cont = variantToVariant first (cont first)

discard
  :: forall p i1 i2 i o
   . VariantToVariant p
  => DisjointUnion i1 i2 i
  => p [ | i1 ] [ | o ]
  -> (Unit -> p [ | i2 ] [ | o ])
  -> p [ | i ] [ | o ]
discard first cont = bind first (\_ -> cont unit)
