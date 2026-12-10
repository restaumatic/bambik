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
import Data.Newtype (un)
import Effect.Ref as Ref
import PUI (PUI(..))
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
    reg <- un PUI ui
    liftEffect do
      legRef <- Ref.new \_ -> pure (pure unit)
      emit <- register name shape (map unsafeCoerce samples) (samples <#> \i -> void $ Ref.read legRef >>= (_ $ i))
      reg (\o -> emit (unsafeCoerce (landed o)) $> pure unit) >>= flip Ref.write legRef

runBench :: Array Bench -> Effect Unit
runBench benches = for_ benches \(Bench { name, mount }) -> section name >>= mount
