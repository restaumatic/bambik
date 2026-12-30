-- | The **distributive law** of a record over a variant, `r × Σ aᵢ → Σ (r
-- | × aᵢ)`: a row put into every case of a variant, the case's payload
-- | under a field of it. It is a law of the data and asks nothing of what
-- | carries it, so it lives under `Data.Variant.*` beside `caseText`.
-- |
-- | Law (**per case**):
-- |
-- |   distribute @l r (inj @c a) = inj @c (Record.insert @l a r)
module Data.Variant.Distribute
  ( class Distributed
  , distribute
  )
  where

import Data.Symbol (class IsSymbol, reflectSymbol)
import Data.Variant (Variant)
import Data.Variant.Internal (VariantRep(..))
import Prim.Row (class Cons)
import Prim.RowList (class RowToList, RowList)
import Prim.RowList (Cons, Nil) as RL
import Record.Unsafe (unsafeSet)
import Type.Proxy (Proxy(..))
import Unsafe.Coerce (unsafeCoerce)

-- | `Distributed l r vl w`: the row `r` distributed over the cases of
-- | the row list `vl`. `w` holds each case, its payload `a` become the
-- | row `r` with `a` under field `l`. Decided by the cases alone.
class Distributed :: Symbol -> Row Type -> RowList Type -> Row Type -> Constraint
class Distributed l r vl w | l r vl -> w

instance Distributed l r RL.Nil ()

instance
  ( Distributed l r tl w0
  , Cons l a r lr
  , Cons c { | lr } w0 w
  ) =>
  Distributed l r (RL.Cons c a tl) w

-- | The row put into the case the variant holds, the case's payload
-- | under field `l`.
distribute
  :: forall @l r v vl w
   . IsSymbol l
  => RowToList v vl
  => Distributed l r vl w
  => { | r }
  -> Variant v
  -> Variant w
distribute r v = case (unsafeCoerce v :: VariantRep _) of
  VariantRep rep -> unsafeCoerce (VariantRep { type: rep.type, value: unsafeSet (reflectSymbol (Proxy @l)) rep.value r })
