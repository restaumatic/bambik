module LawBench
  ( Bench
  , bench
  , benchStep
  , runBench
  ) where

import Prelude

import Data.Foldable (for_)
import Effect (Effect)
import Effect.Class (liftEffect)
import PUI (PUI, legs)
import PUI.Web (Node, Web, runDomInNode)
import Unsafe.Coerce (unsafeCoerce)

foreign import data Emitted :: Type

newtype Bench = Bench { name :: String, mount :: Node -> Effect Unit }

foreign import section :: String -> Effect Node
foreign import register :: String -> String -> Array Emitted -> Array (Effect Unit) -> Effect (Emitted -> Effect Unit)

bench :: forall i o. String -> String -> Array i -> PUI Web i o -> Bench
bench = benchWith identity

-- A `+→×` leaf releases a step; the bench lands it on the empty row.
benchStep :: forall i o. String -> String -> Array i -> PUI Web i ({} -> o) -> Bench
benchStep = benchWith (_ $ {})

benchWith :: forall i o a. (o -> a) -> String -> String -> Array i -> PUI Web i o -> Bench
benchWith landed name shape samples ui = Bench { name, mount }
  where
  mount node = runDomInNode node (wire :: Web Unit)
  wire = do
    { toUser, fromUser } <- legs ui
    liftEffect do
      emit <- register name shape (map unsafeCoerce samples) (map (void <<< toUser) samples)
      fromUser \o -> emit (unsafeCoerce (landed o)) $> pure unit

runBench :: Array Bench -> Effect Unit
runBench benches = for_ benches \(Bench { name, mount }) -> section name >>= mount
