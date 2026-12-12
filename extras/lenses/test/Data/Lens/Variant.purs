-- | `_case` on `(->)`: case `l` handed to the focus and re-emitted as
-- | `l`, every other case passing; and the ecosystem's `preview`/`review`
-- | reading it as their `Prism`.
module Test.Data.Lens.Variant (run) where

import Prelude

import Data.Lens (preview, review)
import Data.Lens.Variant (_case)
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Exception (throw)
import Type.Proxy (Proxy(..))

assertEqual :: forall a. Eq a => Show a => String -> a -> a -> Effect Unit
assertEqual msg expected actual =
  when (expected /= actual) $
    throw (msg <> ": expected " <> show expected <> " but got " <> show actual)

run :: Effect Unit
run = do
  assertEqual "_case/match"
    (.ok "5" :: [ ok :: String, err :: String ])
    (_case (Proxy @"ok") (show :: Int -> String) (.ok 5 :: [ ok :: Int, err :: String ]))
  assertEqual "_case/pass-through"
    (.err "e" :: [ ok :: String, err :: String ])
    (_case (Proxy @"ok") (show :: Int -> String) (.err "e" :: [ ok :: Int, err :: String ]))
  assertEqual "_case/preview" (Just 5)
    (preview (_case (Proxy @"ok")) (.ok 5 :: [ ok :: Int, err :: String ]))
  assertEqual "_case/preview, another case" Nothing
    (preview (_case (Proxy @"ok")) (.err "e" :: [ ok :: Int, err :: String ]))
  assertEqual "_case/review" (.ok 5 :: [ ok :: Int, err :: String ])
    (review (_case (Proxy @"ok")) 5)
