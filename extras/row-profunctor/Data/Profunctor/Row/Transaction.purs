-- | The `+→+` merge as a block of **handlers**: each owns the cases it is
-- | asked and all answer into the one shared row, so two handlers may
-- | answer with the same case. It is `VariantToVariant.do` itself,
-- | imported under the name of its place on an application's event path:
-- |
-- | ```purescript
-- | import Data.Profunctor.Row.Transaction as Transaction
-- |
-- | Transaction.do
-- |   indeterminateLinearProgress # action @"Rotate" rotateSetlist
-- |   indeterminateLinearProgress # action @"Shuffle" shuffleSetlist
-- | ```
-- |
-- | A case handled twice is a compile error, and so is an answer that
-- | nothing after the block takes; the laws are `+→+`'s
-- | (`VariantToVariant`'s header).
module Data.Profunctor.Row.Transaction
  ( bind
  , discard
  )
  where

import Data.Profunctor.Row (class OwnedVariantInputs, class SharedVariantOutputs, class VariantToVariant, variantToVariant)
import Data.Unit (Unit, unit)

bind
  :: forall p i1 i2 i o1 o2 o i1l i2l
   . VariantToVariant p
  => OwnedVariantInputs i1 i2 i i1l i2l
  => SharedVariantOutputs o1 o2 o
  => p [ | i1 ] [ | o1 ]
  -> (p [ | i1 ] [ | o1 ] -> p [ | i2 ] [ | o2 ])
  -> p [ | i ] [ | o ]
bind first cont = variantToVariant first (cont first)

discard
  :: forall p i1 i2 i o1 o2 o i1l i2l
   . VariantToVariant p
  => OwnedVariantInputs i1 i2 i i1l i2l
  => SharedVariantOutputs o1 o2 o
  => p [ | i1 ] [ | o1 ]
  -> (Unit -> p [ | i2 ] [ | o2 ])
  -> p [ | i ] [ | o ]
discard first cont = bind first (\_ -> cont unit)
