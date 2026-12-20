-- | A record's **known** fields, its fields at a narrower row: the
-- | fields of `o` out of a record `{ | p }` that has them and more, the
-- | others let go. Which fields is decided by the result type alone:
-- | at `{ a :: Int, b :: String, c :: Boolean } -> { a :: Int, c :: Boolean }`,
-- | `known` keeps `a` and `c`.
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
