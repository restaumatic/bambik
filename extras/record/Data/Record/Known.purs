-- | What is **known** of what was told: a handler is asked with the row
-- | its emitter was told — what is known, and whatever the view added
-- | on the way (the picked element, the time of the click, the point
-- | under the pointer) — and answers with what is known next, so its
-- | last step is to let the added fields go. `known` is that step, typed
-- | by its result: `pressKey asked@{ pressed: { key } } = pure $ ."Key
-- | pressed" $ press key (known asked)`, `pressKey :: Pressed -> Aff [
-- | "Key pressed" :: Tally ]` (calculator).
module Data.Record.Known
  ( class Known
  , class KnownFields
  , knownLabels
  , known
  ) where

import Prelude ((<>))

import Data.Array (foldl)
import Data.Symbol (class IsSymbol, reflectSymbol)
import Prim.Row (class Cons)
import Prim.RowList (class RowToList)
import Prim.RowList as RL
import Record.Unsafe (unsafeGet, unsafeSet)
import Type.Proxy (Proxy(..))
import Unsafe.Coerce (unsafeCoerce)

-- | `Known o p`: every field of `o` is a field of `p`, at the same type.
class Known :: Row Type -> Row Type -> Constraint
class Known o p where
  -- | The fields of `o`, out of a record that has them and more.
  known :: { | p } -> { | o }

instance (RowToList o ol, KnownFields ol p) => Known o p where
  known p = foldl (\row l -> unsafeSet l (unsafeGet l p) row) (unsafeCoerce {}) (knownLabels (Proxy @ol) (Proxy @p))

class KnownFields :: RL.RowList Type -> Row Type -> Constraint
class KnownFields ol p where
  knownLabels :: Proxy ol -> Proxy p -> Array String

instance KnownFields RL.Nil p where
  knownLabels _ _ = []

instance (IsSymbol l, Cons l a b p, KnownFields tl p) => KnownFields (RL.Cons l a tl) p where
  knownLabels _ p = [ reflectSymbol (Proxy @l) ] <> knownLabels (Proxy @tl) p
