-- | Bounded exhaustive checking of the merge laws — every script up to a
-- | stated length, with a fresh token per feed or `fire` — at the four
-- | merges on `PUI Effect`, and at the container action on `PUI Bare`,
-- | the tests' host that places nothing (`Test.Observing`).
-- | Why a bound and not a sample: what a merge keeps between feeds and
-- | `fire`s is finite (which owned labels, or fed keys, have spoken) and it
-- | never inspects a payload, so two terms that differ at all differ on a
-- | short script, and a fresh token per feed or `fire` is the most
-- | distinguishing environment there is. The lengths are set from the
-- | plain two- and three-operand merges (below, at `two` and `three`).
-- |
-- | A **script** is a sequence of feeds and `fire`s at the boundary of a
-- | term: `Feed` (a fresh token fed), `FeedAgain` (the last feed
-- | repeated, token and shape), `FireK` (operand or element K emits a
-- | fresh token), and for the collection the two other feed shapes —
-- | `FeedOnly1` (an array holding element 1 alone) and `FeedNone` (the
-- | empty array), which change its keys. A **rig** is a term wired to
-- | collect its boundary output stream as text; a **law** names two rigs,
-- | the script's alphabet and length to enumerate, and the relation the
-- | two output streams must stand in at every prefix. Beside the paired
-- | laws, three single-rig checks: repetition (deleting a repeated feed
-- | changes nothing up to stutter), answer (one emission per feed, untorn
-- | — `[]` for the empty array) and projection's input half at every shape
-- | (each operand is fed exactly its projection of the boundary feeds) —
-- | the laws of Data.Profunctor.Row ("The laws") the merge must preserve
-- | or provide.
module Test.Exhaustive (run) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl, for_)
import Data.Map as Map
import Data.Maybe (Maybe(..), maybe)
import Data.Profunctor (dimap, rmap)
import Data.Profunctor.Zero (zeroArrow)
import Data.Profunctor.Row.RecordToVariant as RecordToVariant
import Prim.Row (class Union)
import Data.Profunctor.Row (distributed, recordToRecord, recordToVariant, fanin, variantToRecord, variantToVariant)
import Data.Tuple (Tuple(..))
import Data.Variant (Variant, match)
import Effect (Effect, foreachE)
import Effect.Class (class MonadEffect, liftEffect)
import Effect.Class.Console (log)
import Effect.Exception (throw)
import Effect.Ref as Ref
import PUI (PUI, focusArray)
import Test.Observing (Bare, bare, fromHandles, handles)
import Unsafe.Coerce (unsafeCoerce)

data Event = Feed | FeedAgain | FeedOnly1 | FeedNone | Fire1 | Fire2 | Fire3

derive instance Eq Event

instance Show Event where
  show = case _ of
    Feed -> "Feed"
    FeedAgain -> "FeedAgain"
    FeedOnly1 -> "FeedOnly1"
    FeedNone -> "FeedNone"
    Fire1 -> "Fire1"
    Fire2 -> "Fire2"
    Fire3 -> "Fire3"

isFeed :: Event -> Boolean
isFeed = case _ of
  Feed -> true
  FeedAgain -> true
  FeedOnly1 -> true
  FeedNone -> true
  _ -> false

-- | The shape of a feed: the whole value, or — for a collection, whose fed
-- | array is the set of elements it enrols — element 1 alone, or nothing. A merge
-- | rig ignores the shape.
data Shape = Whole | Only1 | None

-- | A term at its boundary: feed it a token in a shape, fire operand K with
-- | a token, read what it emitted so far.
type Rig =
  { feed :: Shape -> Int -> Effect Unit
  , fires :: Array (Int -> Effect Unit)
  , outs :: Ref.Ref (Array String)
  }

-- | How the left stream must relate to the right one, at every prefix.
data Rel = Equal | Refines

type Law =
  { name :: String
  , alphabet :: Array Event
  , len :: Int
  , left :: Effect Rig
  , right :: Effect Rig
  , rel :: Rel
  }

-- An operand: a component plus a hand trigger emitting `f` of a token.
type Op i o = { p :: PUI Effect i o, fire :: Int -> Effect Unit }

emitter :: forall o. Effect { emit :: o -> Effect Unit, register :: (o -> Effect Unit) -> Effect Unit }
emitter = do
  propRef <- Ref.new Nothing
  pure
    { emit: \v -> Ref.read propRef >>= \mp -> for_ mp \prop -> prop v
    , register: \prop -> Ref.write (Just prop) propRef
    }

-- }{ citizen: echoes `f` of every feed, and can be fired.
echoOp :: forall o. (Int -> { | o }) -> Effect (Op { s :: Int } { | o })
echoOp f = do
  e <- emitter
  pure { p: fromHandles (pure { toUser: \r -> e.emit (f r.s), fromUser: e.register }), fire: e.emit <<< f }

-- }[ interaction, the leaf protocol: a feed arms and never emits; a fire
-- emits `f` of the token.
armedOp :: forall o. (Int -> Variant o) -> Effect (Op { s :: Int } (Variant o))
armedOp f = do
  e <- emitter
  pure { p: fromHandles (pure { toUser: \_ -> pure unit, fromUser: e.register }), fire: e.emit <<< f }

-- ][ citizen: forwards each case through `g`, and can be fired.
forwardOp :: forall i o. (Variant i -> Variant o) -> (Int -> Variant o) -> Effect (Op (Variant i) (Variant o))
forwardOp g f = do
  e <- emitter
  pure { p: fromHandles (pure { toUser: e.emit <<< g, fromUser: e.register }), fire: e.emit <<< f }

-- ]{ citizen: folds each case through `g` into a whole row, and can
-- be fired.
foldOp :: forall i o. (Variant i -> { | o }) -> (Int -> { | o }) -> Effect (Op (Variant i) { | o })
foldOp g f = do
  e <- emitter
  pure { p: fromHandles (pure { toUser: e.emit <<< g, fromUser: e.register }), fire: e.emit <<< f }

-- The refinement witness: the operand minus its first emission.
quieter :: forall i o. Op i o -> Effect (Op i o)
quieter op = pure { p: quieterP op.p, fire: op.fire }

-- The same on a bare component, per instance — so a collection element
-- lifted with it drops the first emission of each of its instances.
quieterP :: forall m i o. MonadEffect m => PUI m i o -> PUI m i o
quieterP w = fromHandles do
  inner <- handles w
  spoken <- liftEffect $ Ref.new false
  pure
    { toUser: inner.toUser
    , fromUser: \prop -> inner.fromUser \o -> do
        already <- Ref.read spoken
        if already then prop o else Ref.write true spoken
    }

-- An operand that records the tokens it is fed: projection's witness.
type Traced i o = { p :: PUI Effect i o, fire :: Int -> Effect Unit, ins :: Ref.Ref (Array Int) }

traced :: forall i o. (i -> Int) -> Op i o -> Effect (Traced i o)
traced token op = do
  ins <- Ref.new []
  let
    p = fromHandles do
      inner <- handles op.p
      pure { toUser: \i -> Ref.modify_ (_ <> [ token i ]) ins *> inner.toUser i, fromUser: inner.fromUser }
  pure { p, fire: op.fire, ins }

-- The exactness adversary: every emission carries a stale runtime copy of
-- the sibling's field, typed at the operand's own narrow row — what an echo
-- `identity` over the widening coercion hands the merge.
fatA :: Int -> { a :: Int }
fatA n = unsafeCoerce { a: n, b: 999 }

rig :: forall i o. Show o => (Int -> i) -> PUI Effect i o -> Array (Int -> Effect Unit) -> Effect Rig
rig mkFeed m fires = do
  m' <- handles m
  outs <- Ref.new []
  m'.fromUser \o -> Ref.modify_ (_ <> [ show o ]) outs
  pure { feed: \_ n -> m'.toUser (mkFeed n), fires, outs }

runScript :: Effect Rig -> Array Event -> Effect (Array (Array String))
runScript mk script = do
  r <- mk
  counter <- Ref.new 0
  lastFed <- Ref.new (Tuple Whole 0)
  snaps <- Ref.new []
  let
    fresh = Ref.modify (_ + 1) counter
    fireAt k n = for_ (Array.index r.fires k) \f -> f n
    feedIn shape = do
      n <- fresh
      Ref.write (Tuple shape n) lastFed
      r.feed shape n
  for_ script \ev -> do
    case ev of
      Feed -> feedIn Whole
      FeedOnly1 -> feedIn Only1
      FeedNone -> feedIn None
      FeedAgain -> Ref.read lastFed >>= \(Tuple shape n) -> r.feed shape n
      Fire1 -> fresh >>= fireAt 0
      Fire2 -> fresh >>= fireAt 1
      Fire3 -> fresh >>= fireAt 2
    Ref.read r.outs >>= \o -> Ref.modify_ (_ <> [ o ]) snaps
  Ref.read snaps

scriptsOf :: Array Event -> Int -> Array (Array Event)
scriptsOf _ 0 = [ [] ]
scriptsOf alphabet n = do
  s <- scriptsOf alphabet (n - 1)
  k <- alphabet
  pure (Array.snoc s k)

isSubsequence :: forall a. Eq a => Array a -> Array a -> Boolean
isSubsequence xs ys = case Array.uncons xs, Array.uncons ys of
  Nothing, _ -> true
  Just _, Nothing -> false
  Just x, Just y -> isSubsequence (if x.head == y.head then x.tail else xs) y.tail

dedupConsecutive :: forall a. Eq a => Array a -> Array a
dedupConsecutive = foldl (\acc x -> if Array.last acc == Just x then acc else acc <> [ x ]) []

holds :: Rel -> Array String -> Array String -> Boolean
holds Equal l r = l == r
holds Refines l r = isSubsequence l r

-- | Called only in the failing branch of an `if`: `throw` builds its
-- | `Error` (and this message) as soon as it is applied, so an argument to
-- | `unless` would pay for both on every passing script.
failing :: forall a. Show a => String -> Array Event -> a -> a -> Effect Unit
failing name script l r =
  throw (name <> " fails on " <> show script <> ": left " <> show l <> ", right " <> show r)

checkLaw :: Law -> Effect Int
checkLaw law = do
  log ("Exhaustive: " <> law.name)
  let scripts = scriptsOf law.alphabet law.len
  -- `foreachE`, not `for_`: a `for_` over sixteen thousand scripts in
  -- `Effect` nests one frame per script and overflows the stack
  foreachE scripts \script -> do
    ls <- runScript law.left script
    rs <- runScript law.right script
    for_ (Array.zip ls rs) \(Tuple l r) ->
      if holds law.rel l r then pure unit else failing law.name script l r
  pure (Array.length scripts)

-- Feed-idempotence of a term: a `FeedAgain` directly after a feed may be
-- deleted without changing the stream up to stutter.
checkRepetition :: String -> Array Event -> Int -> Effect Rig -> Effect Int
checkRepetition name alphabet len mk = do
  log ("Exhaustive: " <> name)
  let scripts = scriptsOf alphabet len
  foreachE scripts \script ->
    for_ (Array.range 1 (Array.length script - 1)) \i ->
      when (Array.index script i == Just FeedAgain && maybe false isFeed (Array.index script (i - 1))) do
        full <- runScript mk script
        for_ (Array.deleteAt i script) \shorter -> do
          less <- runScript mk shorter
          let
            l = dedupConsecutive (fromMaybeEmpty [] (Array.last full))
            r = dedupConsecutive (fromMaybeEmpty [] (Array.last less))
          if l == r then pure unit else failing name script l r
  pure (Array.length scripts)

fromMaybeEmpty :: Array String -> Maybe (Array String) -> Array String
fromMaybeEmpty dflt = case _ of
  Just xs -> xs
  Nothing -> dflt

-- Preservation of the answer law at `}{` and at the collection: with
-- operands (elements) answering every feed, every feed of the term is
-- answered by exactly one emission — which is at least one, and none torn.
-- Answer at `}{`: every feed is answered within its step by exactly one
-- emission.
checkAnswer :: String -> Array Event -> Int -> Effect Rig -> Effect Int
checkAnswer = checkAnsweredBy 1

-- Arming at `}[`, the interactions' leaf protocol (the shape's answer law owes
-- nothing there): over operands that arm, no feed of the merge is answered
-- within its step. Stated per step, not as "a script with its feeds removed
-- emits the same": a feed arms a replaying interaction, so it shapes what a
-- later click carries.
checkArming :: String -> Array Event -> Int -> Effect Rig -> Effect Int
checkArming = checkAnsweredBy 0

checkAnsweredBy :: Int -> String -> Array Event -> Int -> Effect Rig -> Effect Int
checkAnsweredBy n name alphabet len mk = do
  log ("Exhaustive: " <> name)
  let scripts = scriptsOf alphabet len
  foreachE scripts \script -> do
    snaps <- runScript mk script
    for_ (Array.range 0 (Array.length script - 1)) \i ->
      when (maybe false isFeed (Array.index script i)) do
        let
          before = if i == 0 then [] else fromMaybeEmpty [] (Array.index snaps (i - 1))
          answer = Array.drop (Array.length before) (fromMaybeEmpty [] (Array.index snaps i))
        if Array.length answer == n then pure unit else failing name script answer before
  pure (Array.length scripts)

-- Projection's input half: under every script, each operand's inner feed
-- stream is exactly its projection of the boundary feed stream — the whole
-- stream at a record input, the tokens of its own cases at a variant one.
type Projection =
  { name :: String
  , alphabet :: Array Event
  , len :: Int
  , build :: Effect { rig :: Rig, ins :: Array (Ref.Ref (Array Int)), owns :: Array (Int -> Boolean) }
  }

checkProjection :: Projection -> Effect Int
checkProjection law = do
  log ("Exhaustive: " <> law.name)
  let scripts = scriptsOf law.alphabet law.len
  foreachE scripts \script -> do
    fed <- Ref.new []
    built <- law.build
    let
      r0 = built.rig
      mk = pure (r0 { feed = \shape n -> Ref.modify_ (_ <> [ n ]) fed *> r0.feed shape n })
    _ <- runScript mk script
    feeds <- Ref.read fed
    for_ (Array.zip built.ins built.owns) \(Tuple insRef owns) -> do
      ins <- Ref.read insRef
      let expected = Array.filter owns feeds
      if ins == expected then pure unit else failing law.name script ins expected
  pure (Array.length scripts)

--------------------------------------------------------------------------------
-- The rigs
--------------------------------------------------------------------------------

recordFeed :: Int -> { s :: Int }
recordFeed n = { s: n }

-- dispatch feeds by token parity (two operands) or residue (three)
case2 :: Int -> Variant (x :: Int, y :: Int)
case2 n = if n `mod` 2 == 0 then .x n else .y n

case3 :: Int -> Variant (x :: Int, y :: Int, z :: Int)
case3 n = case n `mod` 3 of
  0 -> .x n
  1 -> .y n
  _ -> .z n

-- }{
rrA :: Effect (Op { s :: Int } { a :: Int })
rrA = echoOp \n -> { a: n }

rrB :: Effect (Op { s :: Int } { b :: Int })
rrB = echoOp \n -> { b: n }

rrC :: Effect (Op { s :: Int } { c :: Int })
rrC = echoOp \n -> { c: n }

rrTwo :: (PUI Effect { s :: Int } { a :: Int } -> PUI Effect { s :: Int } { b :: Int } -> PUI Effect { s :: Int } { a :: Int, b :: Int }) -> Effect Rig
rrTwo merge = do
  a <- rrA
  b <- rrB
  rig recordFeed (merge a.p b.p) [ a.fire, b.fire ]

rrThree :: (PUI Effect { s :: Int } { a :: Int } -> PUI Effect { s :: Int } { b :: Int } -> PUI Effect { s :: Int } { c :: Int } -> PUI Effect { s :: Int } { a :: Int, b :: Int, c :: Int }) -> Effect Rig
rrThree merge = do
  a <- rrA
  b <- rrB
  c <- rrC
  rig recordFeed (merge a.p b.p c.p) [ a.fire, b.fire, c.fire ]

-- ]{
-- every operand owns its field of the merged row
vrA :: Effect (Op (Variant (x :: Int)) { a :: Int })
vrA = foldOp (match { x: \n -> { a: n } }) \n -> { a: n }

vrB :: Effect (Op (Variant (y :: Int)) { b :: Int })
vrB = foldOp (match { y: \n -> { b: n + 100 } }) \n -> { b: n + 100 }

vrC :: Effect (Op (Variant (z :: Int)) { c :: Int })
vrC = foldOp (match { z: \n -> { c: n + 200 } }) \n -> { c: n + 200 }

vrTwo :: (PUI Effect (Variant (x :: Int)) { a :: Int } -> PUI Effect (Variant (y :: Int)) { b :: Int } -> PUI Effect (Variant (x :: Int, y :: Int)) { a :: Int, b :: Int }) -> Effect Rig
vrTwo merge = do
  a <- vrA
  b <- vrB
  rig case2 (merge a.p b.p) [ a.fire, b.fire ]

vrThree :: (PUI Effect (Variant (x :: Int)) { a :: Int } -> PUI Effect (Variant (y :: Int)) { b :: Int } -> PUI Effect (Variant (z :: Int)) { c :: Int } -> PUI Effect (Variant (x :: Int, y :: Int, z :: Int)) { a :: Int, b :: Int, c :: Int }) -> Effect Rig
vrThree merge = do
  a <- vrA
  b <- vrB
  c <- vrC
  rig case3 (merge a.p b.p c.p) [ a.fire, b.fire, c.fire ]

-- the fanin: every operand emits the one shared row
fnA :: Effect (Op (Variant (x :: Int)) { v :: Int })
fnA = foldOp (match { x: \n -> { v: n } }) \n -> { v: n }

fnB :: Effect (Op (Variant (y :: Int)) { v :: Int })
fnB = foldOp (match { y: \n -> { v: n + 100 } }) \n -> { v: n + 100 }

fnC :: Effect (Op (Variant (z :: Int)) { v :: Int })
fnC = foldOp (match { z: \n -> { v: n + 200 } }) \n -> { v: n + 200 }

fnTwo :: (PUI Effect (Variant (x :: Int)) { v :: Int } -> PUI Effect (Variant (y :: Int)) { v :: Int } -> PUI Effect (Variant (x :: Int, y :: Int)) { v :: Int }) -> Effect Rig
fnTwo merge = do
  a <- fnA
  b <- fnB
  rig case2 (merge a.p b.p) [ a.fire, b.fire ]

fnThree :: (PUI Effect (Variant (x :: Int)) { v :: Int } -> PUI Effect (Variant (y :: Int)) { v :: Int } -> PUI Effect (Variant (z :: Int)) { v :: Int } -> PUI Effect (Variant (x :: Int, y :: Int, z :: Int)) { v :: Int }) -> Effect Rig
fnThree merge = do
  a <- fnA
  b <- fnB
  c <- fnC
  rig case3 (merge a.p b.p c.p) [ a.fire, b.fire, c.fire ]

-- }[
rvA :: Effect (Op { s :: Int } (Variant (x :: Int)))
rvA = armedOp \n -> .x n

rvB :: Effect (Op { s :: Int } (Variant (y :: Int)))
rvB = armedOp \n -> .y n

rvC :: Effect (Op { s :: Int } (Variant (z :: Int)))
rvC = armedOp \n -> .z n

anyOf :: forall i o1 o2 o. Union o1 o2 o => PUI Effect { | i } [ | o1 ] -> PUI Effect { | i } [ | o2 ] -> PUI Effect { | i } [ | o ]
anyOf a b = RecordToVariant.bind a \_ -> b

rvTwo :: (PUI Effect { s :: Int } (Variant (x :: Int)) -> PUI Effect { s :: Int } (Variant (y :: Int)) -> PUI Effect { s :: Int } (Variant (x :: Int, y :: Int))) -> Effect Rig
rvTwo merge = do
  a <- rvA
  b <- rvB
  rig recordFeed (merge a.p b.p) [ a.fire, b.fire ]

-- The real interaction: `distributed` around a click, the record merge
-- every vocabulary interaction is (`PUI.eventLeafOf`). A click before any feed is
-- withheld; a feed arms it; a click replays the row last fed.
type Carried = { payload :: Int, s :: Int }

rjA :: Effect (Op { s :: Int } (Variant (x :: Carried)))
rjA = rvA <#> \a -> { p: distributed @"payload" a.p, fire: a.fire }

rjB :: Effect (Op { s :: Int } (Variant (y :: Carried)))
rjB = rvB <#> \b -> { p: distributed @"payload" b.p, fire: b.fire }

rjTwo :: Effect Rig
rjTwo = do
  a <- rjA
  b <- rjB
  rig recordFeed (anyOf a.p b.p) [ a.fire, b.fire ]

rvThree :: (PUI Effect { s :: Int } (Variant (x :: Int)) -> PUI Effect { s :: Int } (Variant (y :: Int)) -> PUI Effect { s :: Int } (Variant (z :: Int)) -> PUI Effect { s :: Int } (Variant (x :: Int, y :: Int, z :: Int))) -> Effect Rig
rvThree merge = do
  a <- rvA
  b <- rvB
  c <- rvC
  rig recordFeed (merge a.p b.p c.p) [ a.fire, b.fire, c.fire ]

-- the `}[` merge at one shared row: both operands typed at the whole
-- variant
type XY = Variant (x :: Int, y :: Int)

altA :: Effect (Op { s :: Int } XY)
altA = armedOp \n -> .x n

altB :: Effect (Op { s :: Int } XY)
altB = armedOp \n -> .y n

altC :: Effect (Op { s :: Int } XY)
altC = armedOp \n -> .x (n + 100)

altTwo :: (PUI Effect { s :: Int } XY -> PUI Effect { s :: Int } XY -> PUI Effect { s :: Int } XY) -> Effect Rig
altTwo merge = do
  a <- altA
  b <- altB
  rig recordFeed (merge a.p b.p) [ a.fire, b.fire ]

altThree :: (PUI Effect { s :: Int } XY -> PUI Effect { s :: Int } XY -> PUI Effect { s :: Int } XY -> PUI Effect { s :: Int } XY) -> Effect Rig
altThree merge = do
  a <- altA
  b <- altB
  c <- altC
  rig recordFeed (merge a.p b.p c.p) [ a.fire, b.fire, c.fire ]

swapped :: XY -> XY
swapped = match { x: \n -> .y n, y: \n -> .x n }

-- ][
vvA :: Effect (Op (Variant (x :: Int)) (Variant (ok :: Int, err :: Int)))
vvA = forwardOp (match { x: \n -> .ok n }) \n -> .ok n

vvB :: Effect (Op (Variant (y :: Int)) (Variant (ok :: Int, err :: Int)))
vvB = forwardOp (match { y: \n -> .err n }) \n -> .err n

vvC :: Effect (Op (Variant (z :: Int)) (Variant (ok :: Int, err :: Int)))
vvC = forwardOp (match { z: \n -> .ok n }) \n -> .ok n

vvTwo :: (PUI Effect (Variant (x :: Int)) (Variant (ok :: Int, err :: Int)) -> PUI Effect (Variant (y :: Int)) (Variant (ok :: Int, err :: Int)) -> PUI Effect (Variant (x :: Int, y :: Int)) (Variant (ok :: Int, err :: Int))) -> Effect Rig
vvTwo merge = do
  a <- vvA
  b <- vvB
  rig case2 (merge a.p b.p) [ a.fire, b.fire ]

vvThree :: (PUI Effect (Variant (x :: Int)) (Variant (ok :: Int, err :: Int)) -> PUI Effect (Variant (y :: Int)) (Variant (ok :: Int, err :: Int)) -> PUI Effect (Variant (z :: Int)) (Variant (ok :: Int, err :: Int)) -> PUI Effect (Variant (x :: Int, y :: Int, z :: Int)) (Variant (ok :: Int, err :: Int))) -> Effect Rig
vvThree merge = do
  a <- vvA
  b <- vvB
  c <- vvC
  rig case3 (merge a.p b.p c.p) [ a.fire, b.fire, c.fire ]

--------------------------------------------------------------------------------
-- The laws
--------------------------------------------------------------------------------

-- The container action: the record merge's knowledge at runtime keys. The fed array is
-- the set of elements enrolled — `Whole` enrols elements 1 and 2, `Only1` element 1,
-- `None` nobody — and each element echoes `{ v: s }` of its feed.
type Item = { k :: Int, s :: Int }

arrayOf :: Shape -> Int -> Array Item
arrayOf shape n = case shape of
  Whole -> [ { k: 1, s: n }, { k: 2, s: n } ]
  Only1 -> [ { k: 1, s: n } ]
  None -> []

-- An echo element, firable per key: each instance enrols its emit leg under
-- the key it is fed, so `fire k` reaches the instance currently holding `k`
-- (a leaver's stale instance still fires — and is enrolled no more).
type Elem = { p :: PUI Bare Item { v :: Int }, fire :: Int -> Int -> Effect Unit }

echoElem :: Effect Elem
echoElem = do
  registry <- Ref.new Map.empty
  let
    p = fromHandles do
      e <- liftEffect emitter
      pure
        { toUser: \r -> Ref.modify_ (Map.insert r.k e.emit) registry *> e.emit { v: r.s }
        , fromUser: e.register
        }
  pure { p, fire: \k n -> Ref.read registry >>= \m -> for_ (Map.lookup k m) \emit -> emit { v: n } }

-- `focusArray @"k"` over the element (wrapped by `wrap`: identity, or the
-- refinement witness), fed arrays by shape, firing elements 1 and 2.
actedRig :: (PUI Bare Item { v :: Int } -> PUI Bare Item { v :: Int }) -> Effect Rig
actedRig fromHandles = do
  el <- echoElem
  -- an item is typed at its whole row, key included, and the
  -- `PUI` sets the key on each emission; this element emits `{ v }` only
  m' <- bare $ handles (focusArray @"k" (unsafeCoerce (fromHandles el.p) :: PUI Bare Item { k :: Int, v :: Int }) :: PUI Bare (Array Item) (Array { k :: Int, v :: Int }))
  outs <- Ref.new []
  m'.fromUser \o -> Ref.modify_ (_ <> [ show o ]) outs
  pure { feed: \shape n -> m'.toUser (arrayOf shape n), fires: [ el.fire 1, el.fire 2 ], outs }

-- A term over the fed array itself, no elements to fire: the identity law's rig.
arrayRig :: forall o. Show o => PUI Bare (Array Item) o -> Effect Rig
arrayRig m = do
  m' <- bare $ handles m
  outs <- Ref.new []
  m'.fromUser \o -> Ref.modify_ (_ <> [ show o ]) outs
  pure { feed: \shape n -> m'.toUser (arrayOf shape n), fires: [], outs }

-- The lengths: a shortest script telling two merges apart is no longer
-- than the control states they can reach together, one per subset of
-- operands that has spoken — four for two operands, eight for three.
two :: Int
two = 6

three :: Int
three = 8

rrAlphabet :: Array Event
rrAlphabet = [ Feed, FeedAgain, Fire1, Fire2 ]

rrAlphabet3 :: Array Event
rrAlphabet3 = [ Feed, Fire1, Fire2, Fire3 ]

evAlphabet :: Array Event
evAlphabet = [ Feed, Fire1, Fire2 ]

evAlphabet3 :: Array Event
evAlphabet3 = [ Feed, Fire1, Fire2, Fire3 ]

-- the collection's alphabets: every feed shape, so every reachable key
-- set is fed
gatherAlphabet :: Array Event
gatherAlphabet = [ Feed, FeedOnly1, FeedNone, Fire1, Fire2 ]

gatherFeeds :: Array Event
gatherFeeds = [ Feed, FeedAgain, FeedOnly1, FeedNone ]

-- one operand beside a unit, which has nothing to fire
unitAlphabet :: Array Event
unitAlphabet = [ Feed, FeedAgain, Fire1 ]

-- the unit laws, `merge f unit ≈ f`: the merge's own `identity` at zero labels,
-- one per shape
unitRig :: forall i o. Show o => (Int -> i) -> Effect (Op i o) -> (PUI Effect i o -> PUI Effect i o) -> Effect Rig
unitRig mkFeed op beside = do
  a <- op
  rig mkFeed (beside a.p) [ a.fire ]

caseX :: Int -> Variant (x :: Int)
caseX n = .x n

laws :: Array Law
laws =
  -- }{
  [ { name: "}{ symmetry", alphabet: rrAlphabet, len: two, rel: Equal
    , left: rrTwo recordToRecord, right: rrTwo \a b -> recordToRecord b a }
  , { name: "}{ associativity", alphabet: rrAlphabet3, len: three, rel: Equal
    , left: rrThree \a b c -> recordToRecord (recordToRecord a b) c
    , right: rrThree \a b c -> recordToRecord a (recordToRecord b c) }
  , { name: "}{ exactness", alphabet: rrAlphabet, len: two, rel: Equal
    , left: do
        a <- echoOp fatA
        b <- rrB
        rig recordFeed (recordToRecord a.p b.p) [ a.fire, b.fire ]
    , right: rrTwo recordToRecord }
  , { name: "}{ monotonicity", alphabet: rrAlphabet, len: two, rel: Refines
    , left: do
        a <- rrA >>= quieter
        b <- rrB
        rig recordFeed (recordToRecord a.p b.p) [ a.fire, b.fire ]
    , right: rrTwo recordToRecord }
  -- ]{
  , { name: "]{ symmetry", alphabet: evAlphabet, len: two, rel: Equal
    , left: vrTwo variantToRecord, right: vrTwo \a b -> variantToRecord b a }
  , { name: "]{ associativity", alphabet: evAlphabet3, len: three, rel: Equal
    , left: vrThree \a b c -> variantToRecord (variantToRecord a b) c
    , right: vrThree \a b c -> variantToRecord a (variantToRecord b c) }
  , { name: "]{ exactness", alphabet: evAlphabet, len: two, rel: Equal
    , left: do
        a <- foldOp (match { x: fatA }) fatA
        b <- vrB
        rig case2 (variantToRecord a.p b.p) [ a.fire, b.fire ]
    , right: vrTwo variantToRecord }
  , { name: "]{ monotonicity", alphabet: evAlphabet, len: two, rel: Refines
    , left: do
        a <- vrA >>= quieter
        b <- vrB
        rig case2 (variantToRecord a.p b.p) [ a.fire, b.fire ]
    , right: vrTwo variantToRecord }
  -- the fanin, over the `][` merge
  , { name: "fanin symmetry", alphabet: evAlphabet, len: two, rel: Equal
    , left: fnTwo fanin, right: fnTwo \a b -> fanin b a }
  , { name: "fanin associativity", alphabet: evAlphabet3, len: three, rel: Equal
    , left: fnThree \a b c -> fanin (fanin a b) c
    , right: fnThree \a b c -> fanin a (fanin b c) }
  -- }[
  , { name: "}[ symmetry", alphabet: evAlphabet, len: two, rel: Equal
    , left: rvTwo anyOf, right: rvTwo \a b -> anyOf b a }
  , { name: "}[ associativity", alphabet: evAlphabet3, len: three, rel: Equal
    , left: rvThree \a b c -> anyOf (anyOf a b) c
    , right: rvThree \a b c -> anyOf a (anyOf b c) }
  , { name: "}[ monotonicity", alphabet: evAlphabet, len: two, rel: Refines
    , left: do
        a <- rvA >>= quieter
        b <- rvB
        rig recordFeed (anyOf a.p b.p) [ a.fire, b.fire ]
    , right: rvTwo anyOf }

  -- the `}[` merge itself, operands typed at one shared row and
  -- emitting cases in common
  , { name: "}[ associativity at one shared row", alphabet: evAlphabet3, len: three, rel: Equal
    , left: altThree \a b c -> recordToVariant (recordToVariant a b) c
    , right: altThree \a b c -> recordToVariant a (recordToVariant b c) }
  , { name: "}[ naturality in the output (rmap f (merge a b) ≈ merge (rmap f a) (rmap f b))", alphabet: evAlphabet, len: two, rel: Equal
    , left: altTwo \a b -> rmap swapped (recordToVariant a b)
    , right: altTwo \a b -> recordToVariant (rmap swapped a) (rmap swapped b) }
  -- ][
  , { name: "][ symmetry", alphabet: evAlphabet, len: two, rel: Equal
    , left: vvTwo variantToVariant, right: vvTwo \a b -> variantToVariant b a }
  , { name: "][ associativity", alphabet: evAlphabet3, len: three, rel: Equal
    , left: vvThree \a b c -> variantToVariant (variantToVariant a b) c
    , right: vvThree \a b c -> variantToVariant a (variantToVariant b c) }
  , { name: "][ monotonicity", alphabet: evAlphabet, len: two, rel: Refines
    , left: do
        a <- vvA >>= quieter
        b <- vvB
        rig case2 (variantToVariant a.p b.p) [ a.fire, b.fire ]
    , right: vvTwo variantToVariant }
  -- the zero
  , { name: "zero annihilation (dimap f g zeroArrow ≈ zeroArrow)", alphabet: [ Feed, FeedAgain ], len: two, rel: Equal
    , left: rig recordFeed (dimap _.s swapped (zeroArrow :: PUI Effect Int XY)) []
    , right: rig recordFeed (zeroArrow :: PUI Effect { s :: Int } XY) [] }
  -- the units
  , { name: "}{ unit (recordToRecord f zeroArrow ≈ f)", alphabet: unitAlphabet, len: two, rel: Equal
    , left: unitRig recordFeed rrA \f -> recordToRecord f zeroArrow, right: unitRig recordFeed rrA identity }
  , { name: "}{ left unit (recordToRecord zeroArrow f ≈ f)", alphabet: unitAlphabet, len: two, rel: Equal
    , left: unitRig recordFeed rrA \f -> recordToRecord zeroArrow f, right: unitRig recordFeed rrA identity }
  , { name: "}[ unit (recordToVariant f zeroArrow ≈ f)", alphabet: unitAlphabet, len: two, rel: Equal
    , left: unitRig recordFeed rvA \f -> recordToVariant f zeroArrow, right: unitRig recordFeed rvA identity }
  , { name: "}[ left unit (recordToVariant zeroArrow f ≈ f)", alphabet: unitAlphabet, len: two, rel: Equal
    , left: unitRig recordFeed rvA \f -> recordToVariant zeroArrow f, right: unitRig recordFeed rvA identity }
  , { name: "][ unit (variantToVariant f zeroArrow ≈ f)", alphabet: unitAlphabet, len: two, rel: Equal
    , left: unitRig caseX vvA \f -> variantToVariant f zeroArrow, right: unitRig caseX vvA identity }
  , { name: "][ left unit (variantToVariant zeroArrow f ≈ f)", alphabet: unitAlphabet, len: two, rel: Equal
    , left: unitRig caseX vvA \f -> variantToVariant zeroArrow f, right: unitRig caseX vvA identity }
  , { name: "]{ unit (variantToRecord f zeroArrow ≈ f)", alphabet: unitAlphabet, len: two, rel: Equal
    , left: unitRig caseX vrA \f -> variantToRecord f zeroArrow, right: unitRig caseX vrA identity }
  , { name: "]{ left unit (variantToRecord zeroArrow f ≈ f)", alphabet: unitAlphabet, len: two, rel: Equal
    , left: unitRig caseX vrA \f -> variantToRecord zeroArrow f, right: unitRig caseX vrA identity }
  -- the container action
  , { name: "focusArray monotonicity", alphabet: gatherAlphabet, len: two, rel: Refines
    , left: actedRig quieterP, right: actedRig identity }
  , { name: "focusArray identity (focusArray @l identity ≈ identity)", alphabet: gatherFeeds, len: two, rel: Equal
    , left: arrayRig (focusArray @"k" (identity :: PUI Bare Item Item)), right: arrayRig (identity :: PUI Bare (Array Item) (Array Item)) }
  ]

even :: Int -> Boolean
even n = n `mod` 2 == 0

projections :: Array Projection
projections =
  [ { name: "}{ projection (each operand fed every feed, whole)", alphabet: rrAlphabet, len: two
    , build: do
        a <- rrA >>= traced _.s
        b <- rrB >>= traced _.s
        r <- rig recordFeed (recordToRecord a.p b.p) [ a.fire, b.fire ]
        pure { rig: r, ins: [ a.ins, b.ins ], owns: [ const true, const true ] } }
  , { name: "}[ projection (each operand fed every feed, whole)", alphabet: evAlphabet, len: two
    , build: do
        a <- rvA >>= traced _.s
        b <- rvB >>= traced _.s
        r <- rig recordFeed (anyOf a.p b.p) [ a.fire, b.fire ]
        pure { rig: r, ins: [ a.ins, b.ins ], owns: [ const true, const true ] } }
  , { name: "][ projection (each operand fed its own cases only)", alphabet: evAlphabet, len: two
    , build: do
        a <- vvA >>= traced (match { x: identity })
        b <- vvB >>= traced (match { y: identity })
        r <- rig case2 (variantToVariant a.p b.p) [ a.fire, b.fire ]
        pure { rig: r, ins: [ a.ins, b.ins ], owns: [ even, not <<< even ] } }
  , { name: "]{ projection (each operand fed its own cases only)", alphabet: evAlphabet, len: two
    , build: do
        a <- vrA >>= traced (match { x: identity })
        b <- vrB >>= traced (match { y: identity })
        r <- rig case2 (variantToRecord a.p b.p) [ a.fire, b.fire ]
        pure { rig: r, ins: [ a.ins, b.ins ], owns: [ even, not <<< even ] } }
  ]

run :: Effect Unit
run = do
  total <- Ref.new 0
  let count n = Ref.modify_ (_ + n) total
  for_ laws \law -> checkLaw law >>= count
  checkRepetition "}{ repetition (feed-idempotence of the merge)" rrAlphabet two (rrTwo recordToRecord) >>= count
  checkAnswer "}{ answer (one untorn emission per feed)" rrAlphabet two (rrTwo recordToRecord) >>= count
  checkArming "}[ arming (no feed answered within its step)" evAlphabet two (rvTwo anyOf) >>= count
  checkArming "}[ arming over distributed interactions" evAlphabet two rjTwo >>= count
  checkRepetition "}[ repetition (leaf protocol kept by the merge, over distributed interactions)" rrAlphabet two rjTwo >>= count
  checkRepetition "focusArray repetition (feed-idempotence of the collection)" [ Feed, FeedAgain, FeedOnly1, Fire1, Fire2 ] two (actedRig identity) >>= count
  checkAnswer "focusArray answer (one untorn emission per feed, [] included)" gatherAlphabet two (actedRig identity) >>= count
  for_ projections \law -> checkProjection law >>= count
  n <- Ref.read total
  log ("Exhaustive: " <> show (Array.length laws + 7 + Array.length projections) <> " laws over " <> show n <> " scripts, no distinguishing script found")
