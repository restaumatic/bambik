-- | The **value-level label read** the ecosystem's `Data.Variant` does not
-- | export: the case label of a variant value, verbatim. It is not a coined
-- | concept — the value, the machinery (`unvariant`) and the reflected symbol
-- | are all the ecosystem's, only this composition is missing — so it lives
-- | under `Data.Variant.*`, extending that family rather than shadowing it,
-- | in its own `extras/variant` source root. Liftable into
-- | `purescript-variant` unchanged.
-- |
-- | Law (label-is-copy):
-- |
-- |   caseText (inj @l a) = reflectSymbol (Proxy @l)
-- |
-- | Under the label-indexed vocabulary a case label *is* the copy it draws
-- | (a selector's `choice @l` states its copy once, at its case), so a
-- | business `match` whose branches merely restate their labels — verbatim
-- | or re-cased — is this function in disguise: write the label as the exact
-- | copy the line needs and read it back with `caseText`.
module Data.Variant.Case
  ( caseText
  , is
  )
  where

import Prelude ((<<<))

import Data.Maybe (isJust)
import Data.Symbol (class IsSymbol, reflectSymbol)
import Data.Variant (Unvariant(..), Variant, prj, unvariant)
import Prim.Row (class Cons)
import Type.Proxy (Proxy(..))

-- | The case label of a variant value, verbatim — `Unvariant`'s eliminator
-- | applied to symbol reflection alone, the payload dropped.
caseText :: forall r. Variant r -> String
caseText v = case unvariant v of Unvariant f -> f \l _ -> reflectSymbol l

-- | Is the variant at case `l`? The value-level case test, `prj`'s Boolean
-- | — `is @"highlighted" <<< _.emphasis` is a view's predicate over a
-- | stored variant, naming the case it tests and typing the field with it
-- | (`Cons l a r v`), where a predicate function would type nothing.
is :: forall @l a r v. IsSymbol l => Cons l a r v => Variant v -> Boolean
is = isJust <<< prj (Proxy :: Proxy l)
