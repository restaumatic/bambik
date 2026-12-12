-- | The variant counterpart of `Data.Lens.Record`: where `prop` focuses
-- | one field of a record, `_case` focuses one case of a `Variant`, every
-- | other case passing through. Not a new optic — a `Prism` built from the
-- | variant's own `inj` and `on` — but the module `profunctor-lenses`
-- | would hold had it a `Variant` dependency, written in stock syntax and
-- | liftable unchanged; hence the `extras/lenses` root.
module Data.Lens.Variant
  ( _case
  )
  where

import Control.Semigroupoid ((<<<))
import Data.Either (Either(..))
import Data.Lens.Prism (Prism, prism)
import Data.Symbol (class IsSymbol)
import Data.Variant (Variant, inj, on)
import Prim.Row as Row
import Type.Proxy (Proxy)
import Unsafe.Coerce (unsafeCoerce)

-- | A prism onto case `l`: matching hands its payload to the focus, whose
-- | result leaves as case `l` again; any other case is the background,
-- | carried over unchanged. Laws: the prism laws, and `_case l identity`
-- | is `identity`.
-- |
-- | ```purescript
-- | preview (_case (Proxy @"ok")) (inj (Proxy @"ok") 5 :: Variant (ok :: Int, err :: String)) == Just 5
-- | ```
_case
  :: forall l r1 r2 r a b
   . IsSymbol l
  => Row.Cons l a r r1
  => Row.Cons l b r r2
  => Proxy l
  -> Prism (Variant r1) (Variant r2) a b
_case l = prism (inj l) (on l Right (Left <<< background))
  where
  -- a background value is one of `r2`'s cases other than `l`, which
  -- `Cons l b r r2` states; `expand` would say the same under a
  -- `Union r _ r2` the two `Cons` already imply
  background :: Variant r -> Variant r2
  background = unsafeCoerce
