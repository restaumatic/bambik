-- | The **fanin** block: components fed their own cases and emitting one
-- | shared type, the whole of it each (`Data.Profunctor.Row.fanin`,
-- | which is the `][` merge and no merge of its own). An application
-- | writes it `EitherOf.do`: either case answers, each with the whole.
-- |
-- | It is not the `]{` merge, whose operands own their fields
-- | (`Data.Profunctor.Row.VariantToRecord`, `EachOf.do`): here nothing is
-- | kept between cases and nothing is put together, so a block of
-- | components each emitting the whole row is a fanin.
module Data.Profunctor.Row.Fanin
  ( bind
  , discard
  )
  where

import Data.Profunctor.Row (class Owned, class VariantToVariant, fanin)
import Data.Unit (Unit, unit)

bind
  :: forall p i1 i2 i o
   . VariantToVariant p
  => Owned i1 i2 i
  => p [ | i1 ] o
  -> (p [ | i1 ] o -> p [ | i2 ] o)
  -> p [ | i ] o
bind first cont = fanin first (cont first)

discard
  :: forall p i1 i2 i o
   . VariantToVariant p
  => Owned i1 i2 i
  => p [ | i1 ] o
  -> (Unit -> p [ | i2 ] o)
  -> p [ | i ] o
discard first cont = bind first (\_ -> cont unit)
