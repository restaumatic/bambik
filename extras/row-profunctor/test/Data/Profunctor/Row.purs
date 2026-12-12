-- | The pure shapes' words on `(->)`: the field lens and the case prism,
-- | the two halves of the closed-singleton iso. The diagonal introducers
-- | (`onFields`, `onCases`) are merges beside the
-- | wire, which `(->)` has no instance of, so their probes are in
-- | test/Main.purs.
module Test.Data.Profunctor.Row (run) where

import Prelude

import Data.Lens (over, set, view)
import Data.Profunctor.Row (atCase, atField, toCase, toField)
import Data.Lens.Record (prop)
import Data.Lens.Variant (_case)
import Type.Proxy (Proxy(..))
import Effect (Effect)
import Effect.Exception (throw)

assertEqual :: forall a. Eq a => Show a => String -> a -> a -> Effect Unit
assertEqual msg expected actual =
  when (expected /= actual) $
    throw (msg <> ": expected " <> show expected <> " but got " <> show actual)

run :: Effect Unit
run = do
  -- field = the value-level single-field lens — get / set / over.
  assertEqual "prop/view" 7 (view (prop (Proxy @"foo")) { foo: 7, bar: "x" })
  assertEqual "prop/set" { foo: 9, bar: "x" } (set (prop (Proxy @"foo")) 9 { foo: 7, bar: "x" })
  assertEqual "prop/over" { foo: 14, bar: "x" } (over (prop (Proxy @"foo")) (_ * 2) { foo: 7, bar: "x" })

  -- toCase: a bare output introduced as case l at the closed singleton row;
  -- over a record-reading component it is the ×→+ merge pinned at its unit.
  assertEqual "toCase over a record-reading component"
    (.total 8 :: [ total :: Int ])
    (toCase @"total" (\r -> r.a + r.b) { a: 3, b: 5 })
  assertEqual "toCase"
    (.picked 7 :: [ picked :: Int ])
    (toCase @"picked" _.key { key: 7, label: "x" })

  -- The pure shapes' single-label grid on (->): focus (above, and
  -- _case below) and the two halves of the closed-singleton iso
  -- (`at` on the input, `to` on the output), each word mirrored across
  -- records and variants.
  assertEqual "atField" 8 (atField @"n" (_ * 2) { n: 4 })
  assertEqual "atCase" 8 (atCase @"n" (_ * 2) (.n 4))
  assertEqual "toField" { n: 8 } (toField @"n" (_ * 2) 4)
  assertEqual "atField >>> toField = identity at the closed singleton" { n: 4 } ((atField @"n" >>> toField @"n") identity { n: 4 })
  assertEqual "atCase >>> toCase = identity at the closed singleton" (.n 4 :: [ n :: Int ]) ((atCase @"n" >>> toCase @"n") identity (.n 4))
  -- at the closed singleton a focus is its two halves: prop (Proxy @l) =
  -- toField @l <<< atField @l, _case (Proxy @l) = toCase @l <<< atCase @l
  assertEqual "prop at the closed singleton = toField <<< atField"
    (prop (Proxy @"n") (_ * 2) { n: 4 })
    ((toField @"n" <<< atField @"n") (_ * 2) { n: 4 })
  assertEqual "_case at the closed singleton = toCase <<< atCase"
    (_case (Proxy @"n") (_ * 2) (.n 4) :: [ n :: Int ])
    ((toCase @"n" <<< atCase @"n") (_ * 2) (.n 4))

  -- == _case (the value-level case prism) on (->): the Choice strength at ==
  -- == row granularity, checked like prop above. ==

  assertEqual "_case/match"
    (.ok "5" :: [ ok :: String, err :: String ])
    (_case (Proxy @"ok") (show :: Int -> String) (.ok 5 :: [ ok :: Int, err :: String ]))
  assertEqual "_case/pass-through"
    (.err "e" :: [ ok :: String, err :: String ])
    (_case (Proxy @"ok") (show :: Int -> String) (.err "e" :: [ ok :: Int, err :: String ]))
