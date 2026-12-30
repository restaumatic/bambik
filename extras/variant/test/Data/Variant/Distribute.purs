module Test.Data.Variant.Distribute (run) where

import Prelude

import Data.Variant.Distribute (distribute)
import Effect (Effect)
import Effect.Exception (throw)

assertEqual :: forall a. Eq a => Show a => String -> a -> a -> Effect Unit
assertEqual msg expected actual =
  when (expected /= actual) $
    throw (msg <> ": expected " <> show expected <> " but got " <> show actual)

type Told = [ picked :: { n :: Int, item :: String }, cleared :: { n :: Int, item :: {} } ]

run :: Effect Unit
run = do
  -- distribute (per case): the row is put into the case held, its
  -- payload under the field; the case keeps its label.
  assertEqual "distribute" (.picked { n: 1, item: "a" } :: Told) (distribute @"item" { n: 1 } (.picked "a" :: [ picked :: String, cleared :: {} ]))
  assertEqual "distribute/other case" (.cleared { n: 2, item: {} } :: Told) (distribute @"item" { n: 2 } (.cleared {} :: [ picked :: String, cleared :: {} ]))
