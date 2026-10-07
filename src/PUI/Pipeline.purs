module PUI.Pipeline (class Stage, class StageRows, bind, discard) where

import Prelude (Unit, unit, (>>>))

import PUI (PUI)
import PUI.Web (Web)
import Prim.RowList (class RowToList, RowList, Nil)
import Prim.TypeError (class Fail, Text)
import Unsafe.Coerce (unsafeCoerce)

class Stage :: Type -> Type -> Type -> Constraint
class Stage a b c | a b -> c

instance Stage a a a
else instance (RowToList o rl, StageRows rl a (Record o) c) => Stage a (Record o) c
else instance Stage a b b

class StageRows :: RowList Type -> Type -> Type -> Type -> Constraint
class StageRows rl a b c | rl a b -> c

instance Fail (Text "A display outputs nothing, so the line after it gets no model. Make it a stage: add # shown (or # shownWhen, # shownEach).") => StageRows Nil (Record r) b c
else instance StageRows rl a b b

discard :: forall a b c d. Stage a b c => PUI Web a b -> (Unit -> PUI Web c d) -> PUI Web a d
discard s k = unsafeCoerce s >>> k unit

bind :: forall a b c d. Stage a b c => PUI Web a b -> (Unit -> PUI Web c d) -> PUI Web a d
bind = discard
