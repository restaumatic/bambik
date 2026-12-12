-- | EXPERIMENT (experiment/assigning). The `+→+` merge with its **outputs
-- | owned**: each operand closed to the cases it emits and injected into
-- | their union — `ownedCases`'s mirror on the diagonal, for a block of
-- | actions whose outcome rows differ (`Outcomes.do`).
module Data.Profunctor.Row.Outcomes
  ( bind
  , discard
  , ownedOutcomes
  )
  where

import Data.Profunctor (rmap)
import Data.Profunctor.Row (class OwnedVariantInputs, class OwnedVariantOutputs, class VariantToVariant, variantToVariant)
import Data.Unit (Unit, unit)
import Data.Variant (Variant)
import Unsafe.Coerce (unsafeCoerce)

ownedOutcomes
  :: forall p i1 i2 i o1 o2 o i1l i2l o1l o2l
   . VariantToVariant p
  => OwnedVariantInputs i1 i2 i i1l i2l
  => OwnedVariantOutputs o1 o2 o o1l o2l
  => p (Variant i1) (Variant o1)
  -> p (Variant i2) (Variant o2)
  -> p (Variant i) (Variant o)
ownedOutcomes a b = variantToVariant (rmap widened a) (rmap widened b)
  where
  widened :: forall v1. Variant v1 -> Variant o
  widened = unsafeCoerce

bind
  :: forall p i1 i2 i o1 o2 o i1l i2l o1l o2l
   . VariantToVariant p
  => OwnedVariantInputs i1 i2 i i1l i2l
  => OwnedVariantOutputs o1 o2 o o1l o2l
  => p (Variant i1) (Variant o1)
  -> (p (Variant i1) (Variant o1) -> p (Variant i2) (Variant o2))
  -> p (Variant i) (Variant o)
bind first cont = ownedOutcomes first (cont first)

discard
  :: forall p i1 i2 i o1 o2 o i1l i2l o1l o2l
   . VariantToVariant p
  => OwnedVariantInputs i1 i2 i i1l i2l
  => OwnedVariantOutputs o1 o2 o o1l o2l
  => p (Variant i1) (Variant o1)
  -> (Unit -> p (Variant i2) (Variant o2))
  -> p (Variant i) (Variant o)
discard first cont = bind first (\_ -> cont unit)
