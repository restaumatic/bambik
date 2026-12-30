-- | The qualified-`do` module of the `}{` merge, `Data.Profunctor.Row`'s
-- | `recordToRecord`, where the merge and its laws are stated. `bind` and
-- | `discard` merge a line with the lines after it, so a `do` block is
-- | the merge of its lines.
-- |
-- | Every line is fed the row and all give their fields together: the
-- | block's output is the disjoint union of its lines' (`DisjointUnion`),
-- | so a field given by two lines is a compile error naming it.
module Data.Profunctor.Row.RecordToRecord
  ( bind
  , discard
  )
  where

import Data.Profunctor.Row (class DisjointUnion, class RecordToRecord, recordToRecord)
import Data.Unit (Unit, unit)

bind
  :: forall p i o1 o2 o
   . RecordToRecord p
  => DisjointUnion o1 o2 o
  => p { | i } { | o1 }
  -> (p { | i } { | o1 } -> p { | i } { | o2 })
  -> p { | i } { | o }
bind first cont = recordToRecord first (cont first)

discard
  :: forall p i o1 o2 o
   . RecordToRecord p
  => DisjointUnion o1 o2 o
  => p { | i } { | o1 }
  -> (Unit -> p { | i } { | o2 })
  -> p { | i } { | o }
discard first cont = bind first (\_ -> cont unit)
