module Test.Data.Profunctor.Keyed.Structural (run) where

import Prelude

import Data.Ordering (invert)
import Data.Profunctor.Keyed.Structural (withStructuralEq, withStructuralOrd)
import Effect (Effect)
import Effect.Exception (throw)
import Record as Record
import Type.Proxy (Proxy(..))

assertEqual :: forall a. Eq a => Show a => String -> a -> a -> Effect Unit
assertEqual msg expected actual =
  when (expected /= actual) $
    throw (msg <> ": expected " <> show expected <> " but got " <> show actual)

run :: Effect Unit
run = do
  -- Data.Profunctor.Keyed.Structural: equality and order by structure, no instance asked —
  -- agreement with the lawful instances, records whatever order built them,
  -- and an order consistent with the equality.
  do
    let
      x = { k: "a", tags: [ 1, 2 ], kind: (.picked { n: 1 } :: [ picked :: { n :: Int }, none :: {} ]) }
      y = x { tags = [ 1, 3 ] }
    assertEqual "structural/eq agrees: equal" true (withStructuralEq @{ k :: String, tags :: Array Int, kind :: [ picked :: { n :: Int }, none :: {} ] } (x == x { k = "a" }))
    assertEqual "structural/eq agrees: unequal" false (withStructuralEq @{ k :: String, tags :: Array Int, kind :: [ picked :: { n :: Int }, none :: {} ] } (x == y))
    assertEqual "structural/eq: a variant's case matters" false
      (withStructuralEq @[ picked :: { n :: Int }, none :: {} ] ((.picked { n: 1 } :: [ picked :: { n :: Int }, none :: {} ]) == .none {}))
    assertEqual "structural/eq: field order does not" true
      (withStructuralEq @{ a :: Int, b :: Int } ({ a: 1, b: 2 } == Record.insert (Proxy @"a") 1 { b: 2 }))
    assertEqual "structural/ord: reflexive" EQ (withStructuralOrd @{ k :: String, tags :: Array Int, kind :: [ picked :: { n :: Int }, none :: {} ] } (compare x x))
    assertEqual "structural/ord: EQ only where equal" true (withStructuralOrd @{ k :: String, tags :: Array Int, kind :: [ picked :: { n :: Int }, none :: {} ] } (compare x y) /= EQ)
    assertEqual "structural/ord: antisymmetric" (invert (withStructuralOrd @String (compare "a" "b"))) (withStructuralOrd @String (compare "b" "a"))
