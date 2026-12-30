-- | The qualified-`do` module of the `}[` merge, `Data.Profunctor.Row`'s
-- | `recordToVariant`, where the merge and its laws are stated. `bind` and
-- | `discard` merge a line with the lines after it, so a `do` block is
-- | the merge of its lines.
-- |
-- | Every line is fed the row and any one may emit, with its case. Both
-- | sides of this merge are shared, so each line is first widened to
-- | the cases of the whole block (`Union`): the block is the merge at
-- | the union of its lines' cases, and lists the cases that can be
-- | emitted.
module Data.Profunctor.Row.RecordToVariant
  ( bind
  , discard
  )
  where

import Data.Profunctor (rmap)
import Data.Profunctor.Row (class RecordToVariant, recordToVariant)
import Prim.Row (class Union)
import Data.Unit (Unit, unit)
import Unsafe.Coerce (unsafeCoerce)

bind
  :: forall p i o1 o2 o
   . RecordToVariant p
  => Union o1 o2 o
  => p { | i } [ | o1 ]
  -> (p { | i } [ | o1 ] -> p { | i } [ | o2 ])
  -> p { | i } [ | o ]
bind first cont = recordToVariant (rmap widened first) (rmap widened (cont first))
  where
  -- a case enters the merged row as it is: a variant carries its one
  -- tag
  widened :: forall part. [ | part ] -> [ | o ]
  widened = unsafeCoerce

discard
  :: forall p i o1 o2 o
   . RecordToVariant p
  => Union o1 o2 o
  => p { | i } [ | o1 ]
  -> (Unit -> p { | i } [ | o2 ])
  -> p { | i } [ | o ]
discard first cont = bind first (\_ -> cont unit)
