-- | The **value-level label read** the ecosystem's `Data.Variant` does not
-- | export: the case label of a variant value, verbatim. Not a coined
-- | concept — `unvariant` and the reflected symbol are the ecosystem's,
-- | only this composition is missing — so it lives under `Data.Variant.*`
-- | in its own `extras/variant` package, liftable into `purescript-variant`
-- | unchanged.
-- |
-- | Law (label-is-copy):
-- |
-- |   caseText (inj @l a) = reflectSymbol (Proxy @l)
-- |
-- | Where a case label *is* the string wanted (the web vocabularies take a
-- | label as its own copy, guardrail L3), a `match` whose branches merely
-- | restate their labels — verbatim or re-cased — is this function in
-- | disguise: write the label as the exact string needed and read it back
-- | with `caseText`.
module Data.Variant.Case
  ( caseText
  )
  where

import Data.Symbol (reflectSymbol)
import Data.Variant (Unvariant(..), Variant, unvariant)

-- | The case label of a variant value, verbatim — `Unvariant`'s eliminator
-- | applied to symbol reflection alone, the payload dropped.
caseText :: forall r. Variant r -> String
caseText v = case unvariant v of Unvariant f -> f \l _ -> reflectSymbol l
