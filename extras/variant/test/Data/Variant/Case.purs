module Test.Data.Variant.Case (run) where

import Prelude

import Data.Variant.Case (caseText)
import Effect (Effect)
import Effect.Exception (throw)

assertEqual :: forall a. Eq a => Show a => String -> a -> a -> Effect Unit
assertEqual msg expected actual =
  when (expected /= actual) $
    throw (msg <> ": expected " <> show expected <> " but got " <> show actual)

run :: Effect Unit
run = do
  -- caseText (label-is-copy): caseText (inj @l a) = reflectSymbol (Proxy @l) —
  -- the case label of a variant value, verbatim, whichever case is inhabited.
  assertEqual "caseText" "Medium roast" (caseText (."Medium roast" {} :: [ "Light roast" :: {}, "Medium roast" :: {} ]))
  assertEqual "caseText/other case" "Light roast" (caseText (."Light roast" {} :: [ "Light roast" :: {}, "Medium roast" :: {} ]))
