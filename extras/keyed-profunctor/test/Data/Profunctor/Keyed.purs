module Test.Data.Profunctor.Keyed (run) where

import Prelude

import Data.Profunctor.Keyed (keyRestored, keyed)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Exception (throw)

assertEqual :: forall a. Eq a => Show a => String -> a -> a -> Effect Unit
assertEqual msg expected actual =
  when (expected /= actual) $
    throw (msg <> ": expected " <> show expected <> " but got " <> show actual)

run :: Effect Unit
run = do
  -- Data.Profunctor.Keyed: the label forms' two halves — a row beside its
  -- identity field, and the key written back over whatever an element
  -- emitted there.
  assertEqual "keyed/pairs a row with its field" (Tuple 7 { id: 7, title: "a" }) (keyed @"id" { id: 7, title: "a" })
  assertEqual "keyed/keyRestored <<< keyed = identity" { id: 7, title: "a" } (keyRestored @"id" (keyed @"id" { id: 7, title: "a" }))
  assertEqual "keyed/a forged key is replaced" { id: 7, title: "b" } (keyRestored @"id" (Tuple 7 { id: 99, title: "b" }))
