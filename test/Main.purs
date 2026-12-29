-- | Value-level tests of the laws on `PUI Bare`,
-- | without a DOM. The complement to `test/Exhaustive.purs`: that file
-- | runs the merge laws (passage, emission, repetition, projection's input
-- | half, the answer-per-feed law) against every script up to a bound;
-- | this file states and checks the laws case by case, and the leaf and
-- | class laws the exhaustive check cannot reach. Each `do` block above
-- | an `assertEqual` carries the law as a formula or one sentence; this
-- | header is the map, each law's text is its own.
-- |
-- | What `main` covers, in order:
-- |
-- | - **Pure-layer suites delegated**: `KeyedTest`, `StructuralTest`,
-- |   `CaseTest` under `extras/*`.
-- | - **`PUI.Chat`'s session laws delegated**: `ChatTest`
-- |   (test/Chat.purs), on `PUI Chat`.
-- | - **`PUI.Chat`'s turn laws delegated**: `TurnTest`
-- |   (test/Turn.purs), against scripted replies.
-- | - **`PUI.Chat`'s conversation laws delegated**: `ConversationTest`
-- |   (test/Conversation.purs), against scripted replies over a channel
-- |   the test speaks into.
-- | - **The four merges at a case each** (passage and emission): `}{`
-- |   beside `identity` = `first` under the diagonal; `][` beside `identity`
-- |   = `left` under the codiagonal; `]{` as the copairing (latest
-- |   contribution wins); `OneOf.do` as a transaction merge each owning the
-- |   case it was asked.
-- | - **The transaction protocol**: `action @l f`, `answering @l`,
-- |   `concluding @l`, `capture @l` — payload fields the view added read
-- |   and let go, the closed-singleton iso with `toCase @l identity`, the
-- |   indicator started and ended within the asking step when the `Aff`
-- |   is pure.
-- | - **`stepped`** — interactions, transactions and conclusions as one line:
-- |   every fed row answered once, the case emitted carries the row it
-- |   was computed from (last-writer-wins when a fresher feed came between).
-- | - **`looped`** — one `looped`: an edit above the path re-enters it,
-- |   `looped` emits each state once.
-- | - **The coined classes' retraction laws**, each seeded: `Resolving`
-- |   / `Coresolving`, `Retaining` / `Coretaining`, `Costrong` /
-- |   `Cochoice`. Why seeded: the raw composites are dead on their
-- |   inputs; the retraction is exact only once the loop has a starting
-- |   value.
-- | - **`focusCase @l ≈ toCase @l <<< atCase @l`**, the two-step
-- |   definition `PUI` honours.
-- | - **Collection vocabulary**: `select`, `actedAt`, `actedWithin`.
-- | - **Tensor and interchange**: `(f ⊗ g) >>> (h ⊗ k) ≈ (f >>> h) ⊗
-- |   (g >>> k)` on the merge beside `identity`, and its boundary form on
-- |   echo-total operands.
-- | - **Cues, ticks and scopes**: a cue at the head of a chain feeds it
-- |   once; a seeded `looped` under a cue starts over on each; tick sources
-- |   beat while their scope is active and skip while it is not; a scope
-- |   tells what follows it once per suspension and resumption, before
-- |   the change, and once when it is the one cancelled, before it ends;
-- |   an outcome that settles in a detached pane reaches no conclusion
-- |   inside it.
-- | - **A list given up front**: `each` lays out one component per
-- |   element, once, and passes its row.
-- | - **Time and reading**: `debounced` passes a leaf's answers at once
-- |   and the last edit of a burst after the quiet, answering once it
-- |   has, and drops an edit pending in a subtree put aside; `PUI.Web`'s
-- |   `numeral` and `integral` read a string strictly, whole or not at
-- |   all.
-- |
-- | Every case runs on `PUI Bare`, the tests' own host (`Test.Observing`),
-- | built under a root scope of its own.
-- |
-- | **Probes** (defined near the top): an operand that fires
-- | its user-output leg by hand (`probeIO`), a logging variant that
-- | records what its user-input leg received, a decoration that captures
-- | emissions (the counter-example to the ocular admission law, which
-- | observes what a gate drops), and an element probe for the container
-- | action (`acted` instantiates once per key). `handles` registers a
-- | component and returns the continuation and the leg as a pair.
module Test.Main where

import Prelude

import Data.Array (filter, last, length, nub, uncons, (!!))
import Data.String as String
import Data.Either (Either(..), either)
import Data.Foldable (foldMap, foldl, for_, traverse_)
import Data.Maybe (Maybe(..), isJust)
import Data.Profunctor.Cochoice (unleft, unright)
import Data.Profunctor.Costrong (unfirst)
import Data.Profunctor.Coresolving (coresolve)
import Data.Profunctor.Resolving (resolve)
import Data.Profunctor.Coretaining (coretain)
import Data.Tuple (Tuple(..))
import Data.Time.Duration (Milliseconds(..))
import Data.Profunctor (dimap, lcmap, rmap)
import Data.Profunctor.Row.VariantToVariant as OneOf
import Data.Profunctor.Row (atCase, atField, focusCase, focusField, joined, recordToRecord, recordToVariant, toCase, toField, variantToRecord, variantToVariant)
import Data.Profunctor.Keyed.Accumulating (accumulated, accumulatedOf, accumulatedOn)
import Data.Profunctor.Keyed.Dispatching (dispatched, dispatchedOf, dispatchedOn)
import Data.Profunctor.Keyed.Gathering (gathered, gathering)
import Type.Proxy (Proxy(..))
import Data.Symbol (class IsSymbol)
import Prim.Row (class Cons)
import Data.Profunctor.Retaining (retain)
import Data.Variant (Variant, case_, expand, inj, match, on)
import Effect (Effect)
import Effect.Aff (Aff, delay, joinFiber, launchAff, launchAff_)
import Effect.Class (liftEffect)
import Effect.Exception (throw)
import Effect.Ref as Ref
import Test.Observing (Bare, Handles, bare, fromHandles)
import Test.Observing as Observing
import PUI (PUI(..), Answer, recordToRecordLeaf, variantToVariantLeaf, action, gesturing, feeds, derivation, derived, acted, actedAt, actedOf, actedWithin, announce, edits, gatheredAt, gatheredOf, begun, capture, closed, cue, debounced, concluding, each, looped, onCancel, onLeave, onPresence, provided, reading, scope, scopeSuspended, seeded, setSink, stamping, stepped, ticks, unanswering, with)
import PUI (acknowledged, continued, introduced, modalOver, supplied) as PUI
import PUI.Web (integral, numeral)
import Unsafe.Coerce (unsafeCoerce)
import Test.Exhaustive as Exhaustive
import Test.Chat as ChatTest
import Test.Conversation as ConversationTest
import Test.Turn as TurnTest
import Test.Data.Profunctor.Keyed as KeyedTest
import Test.Data.Profunctor.Keyed.Structural as StructuralTest
import Test.Data.Variant.Case as CaseTest

-- A component registered for a probe, built under a root scope of its own.
handles :: forall i o. PUI Bare i o -> Effect (Handles i o)
handles = bare <<< Observing.handles

assertEqual :: forall a. Eq a => Show a => String -> a -> a -> Effect Unit
assertEqual msg expected actual =
  when (expected /= actual) $
    void $ throw (msg <> ": expected " <> show expected <> " but got " <> show actual)

-- The diagonal strengths at `Tuple`/`Either`, which `PUI` has no instance
-- for, kept for the co-strengths' retraction laws, which are stated at
-- them: each is its merge with `identity` as the residual operand, the
-- component boxed into one field (case) and the carried `c` into another.
firstBeside :: forall a b c. PUI Bare a b -> PUI Bare (Tuple a c) (Tuple b c)
firstBeside f = dimap (\(Tuple a c) -> { focus: a, rest: c }) (\r -> Tuple r.focus r.rest) $ recordToRecord
  (dimap _.focus { focus: _ } f)
  (dimap _.rest { rest: _ } identity)

leftBeside :: forall a b c. PUI Bare a b -> PUI Bare (Either a c) (Either b c)
leftBeside f = dimap (either (inj (Proxy @"focus")) (inj (Proxy @"rest"))) (on (Proxy @"focus") Left (on (Proxy @"rest") Right case_)) $ variantToVariant
  (dimap (on (Proxy @"focus") identity case_ :: Variant (focus :: a) -> a) (inj (Proxy @"focus")) f)
  (dimap (on (Proxy @"rest") identity case_ :: Variant (rest :: c) -> c) (inj (Proxy @"rest")) identity)

rightBeside :: forall a b c. PUI Bare a b -> PUI Bare (Either c a) (Either c b)
rightBeside f = dimap (either Right Left) (either Right Left) (leftBeside f)

-- A PUI Bare operand whose user-output leg the test fires by hand: it ignores
-- toUser and stores the callback the merge registers via fromUser.
probe :: forall i o. Ref.Ref (Maybe (o -> Effect Unit)) -> PUI Bare i o
probe propRef = fromHandles $ pure
  { toUser: \_ -> pure unit
  , fromUser: \prop -> Ref.write (Just prop) propRef
  }

fire :: forall o. Ref.Ref (Maybe (o -> Effect Unit)) -> o -> Effect Unit
fire propRef o = do
  mProp <- Ref.read propRef
  for_ mProp \prop -> prop o

-- A probe that additionally records what its user-input leg receives.
probeIO :: forall i o. Ref.Ref (Array i) -> Ref.Ref (Maybe (o -> Effect Unit)) -> PUI Bare i o
probeIO insRef propRef = fromHandles $ pure
  { toUser: \i -> Ref.modify_ (_ <> [ i ]) insRef
  , fromUser: \prop -> Ref.write (Just prop) propRef
  }

-- A probe that logs each feed under a tag into a shared log (so the order of
-- feeds across operands is observable) and can be fired by hand.
logged :: forall i o. Show i => String -> Ref.Ref (Array String) -> Ref.Ref (Maybe (o -> Effect Unit)) -> PUI Bare i o
logged tag logRef propRef = fromHandles $ pure
  { toUser: \i -> Ref.modify_ (_ <> [ tag <> show i ]) logRef
  , fromUser: \prop -> Ref.write (Just prop) propRef
  }

-- A probe that answers each feed through `f` (the record-side citizen
-- protocol: every feed echoes) and can also be fired by hand — the `g` the
-- seeded ×-retraction law quantifies over.
echoProbe :: forall i o. (i -> o) -> Ref.Ref (Array i) -> Ref.Ref (Maybe (o -> Effect Unit)) -> PUI Bare i o
echoProbe f insRef propRef = fromHandles $ pure
  { toUser: \i -> do
      Ref.modify_ (_ <> [ i ]) insRef
      mProp <- Ref.read propRef
      for_ mProp \prop -> prop (f i)
  , fromUser: \prop -> Ref.write (Just prop) propRef
  }

-- Collapse consecutive duplicates — the quotient feed-idempotence licenses:
-- laws over inner feed streams are stated up to it.
dedupConsecutive :: forall a. Eq a => Array a -> Array a
dedupConsecutive = foldl (\acc x -> if last acc == Just x then acc else acc <> [ x ]) []

-- `PUI Bare`'s click: a case carrying nothing, whatever the feed —
-- `PUI.occurrences gestures` without a host. `joined` around it is the
-- derivation every vocabulary interaction is (`PUI.replayed`).
clickSource :: forall i. Ref.Ref (Maybe (Effect Unit)) -> PUI Bare i [ clicked :: {} ]
clickSource trigger = fromHandles $ pure
  { toUser: \_ -> pure unit
  , fromUser: \prop -> Ref.write (Just (prop (.clicked {}))) trigger
  }

click :: Ref.Ref (Maybe (Effect Unit)) -> Effect Unit
click trigger = Ref.read trigger >>= \act -> for_ act identity

-- `xs` is a subsequence of `ys` — the refinement order `⊑` on streams: the
-- withholding side emits what the other emits, possibly fewer.
isSubsequence :: forall a. Eq a => Array a -> Array a -> Boolean
isSubsequence xs ys = case uncons xs, uncons ys of
  Nothing, _ -> true
  _, Nothing -> false
  Just x, Just y -> isSubsequence (if x.head == y.head then x.tail else xs) y.tail

-- A **node-wrapping** ocular: a construction-time effect (here, a build log)
-- and untouched channels — the shape of every design-system decoration. The
-- admission law `ocular (first w) = first (ocular w)` holds for exactly this
-- shape.
wrappingOcular :: forall a b. Ref.Ref Int -> PUI Bare a b -> PUI Bare a b
wrappingOcular builds w = fromHandles do
  liftEffect $ Ref.modify_ (_ + 1) builds
  Observing.handles w

-- A **capturing** decoration: observes the emission channel (here, counts it).
-- Still a natural transformation, but not an ocular — it sees what a gate
-- drops, so the admission law fails before priming (the module header's
-- "the counter-example to the ocular admission law").
capturingDecoration :: forall a b. Ref.Ref Int -> PUI Bare a b -> PUI Bare a b
capturingDecoration seen w = fromHandles do
  w' <- Observing.handles w
  pure { toUser: w'.toUser, fromUser: \prop -> w'.fromUser \b -> Ref.modify_ (_ + 1) seen *> prop b }

-- An element probe for the container action: `acted` instantiates the wrapped
-- UI component once per key, so each instantiation registers its own channel legs in
-- the roster (build order) and bumps the build counter — making instance reuse
-- (identity-follows-key) and per-element firing observable at the value level.
type ElemHandle i o = { ins :: Ref.Ref (Array i), prop :: Ref.Ref (Maybe (o -> Effect Unit)) }

elemProbe :: forall i o. Ref.Ref Int -> Ref.Ref (Array (ElemHandle i o)) -> PUI Bare i o
elemProbe builds roster = fromHandles $ liftEffect do
  Ref.modify_ (_ + 1) builds
  ins <- Ref.new []
  propR <- Ref.new Nothing
  Ref.modify_ (_ <> [ { ins, prop: propR } ]) roster
  pure
    { toUser: \i -> Ref.modify_ (_ <> [ i ]) ins
    , fromUser: \prop -> Ref.write (Just prop) propR
    }

-- a display probe: echoes every feed (the }{ law), re-emits on fireElem
displayProbe :: forall i. Ref.Ref Int -> Ref.Ref (Array (ElemHandle i i)) -> PUI Bare i i
displayProbe builds roster = fromHandles $ liftEffect do
  Ref.modify_ (_ + 1) builds
  ins <- Ref.new []
  propR <- Ref.new Nothing
  Ref.modify_ (_ <> [ { ins, prop: propR } ]) roster
  pure
    { toUser: \i -> do
        Ref.modify_ (_ <> [ i ]) ins
        Ref.read propR >>= traverse_ (_ $ i)
    , fromUser: \prop -> Ref.write (Just prop) propR
    }

-- One placement of an ocular for the admission law: what the merge
-- emitted, shown, and how many times the ocular counted. The second
-- operand `v` is a probe too, so it builds nothing: a faceless operand.
type Placement = { outs :: Ref.Ref (Array String), n :: Ref.Ref Int }

type Placements = { inside :: Placement, outside :: Placement }

type Ocularity = forall a b. Ref.Ref Int -> PUI Bare a b -> PUI Bare a b

type Prop e = Ref.Ref (Maybe (e -> Effect Unit))

placed
  :: forall i o e f
   . Show o
  => (Ref.Ref Int -> Prop e -> Prop f -> PUI Bare i o)
  -> (Handles i o -> Prop e -> Prop f -> Effect Unit)
  -> Effect Placement
placed build script = do
  n <- Ref.new 0
  wProp <- Ref.new Nothing
  vProp <- Ref.new Nothing
  outs <- Ref.new []
  m <- handles (build n wProp vProp)
  m.fromUser \o -> Ref.modify_ (_ <> [ show o ]) outs
  script m wProp vProp
  pure { outs, n }

observedAt :: Placement -> Effect { os :: Array String, n :: Int }
observedAt p = { os: _, n: _ } <$> Ref.read p.outs <*> Ref.read p.n

-- ocular (merge w v) against merge (ocular w) v, at one merge.
placements
  :: forall i o e f
   . Show o
  => Ocularity
  -> ((forall a b. PUI Bare a b -> PUI Bare a b) -> Prop e -> Prop f -> PUI Bare i o)
  -> (Handles i o -> Prop e -> Prop f -> Effect Unit)
  -> Effect Placements
placements o merged script = do
  inside <- placed (\n w v -> merged (o n) w v) script
  outside <- placed (\n w v -> o n (merged identity w v)) script
  pure { inside, outside }

type Shown = Variant (s :: String, t :: Boolean)

-- }{: w's emission before v is heard is what the record gate withholds.
narrationPlacements :: Ocularity -> Effect Placements
narrationPlacements o = placements o
  (\inner w v -> recordToRecord (inner (probe w :: PUI Bare { n :: Int } { s :: String })) (probe v :: PUI Bare { n :: Int } { t :: Boolean }))
  \m w v -> do
    m.toUser { n: 1 }
    fire w { s: "a" }
    fire w { s: "b" }
    fire v { t: true }

-- }[: v's cases are what the merge passes by w.
interactionPlacements :: Ocularity -> Effect Placements
interactionPlacements o = placements o
  (\inner w v -> recordToVariant (inner (probe w :: PUI Bare { n :: Int } [ s :: String ])) (probe v :: PUI Bare { n :: Int } [ t :: Boolean ]) :: PUI Bare { n :: Int } Shown)
  \m w v -> do
    m.toUser { n: 1 }
    fire w (inj (Proxy @"s") "a")
    fire v (inj (Proxy @"t") true)
    fire w (inj (Proxy @"s") "b")

-- ][: likewise, v owning its own case of the input.
transactionPlacements :: Ocularity -> Effect Placements
transactionPlacements o = placements o
  (\inner w v -> variantToVariant (inner (probe w :: PUI Bare (Variant (n :: Int)) Shown)) (probe v :: PUI Bare (Variant (m :: Int)) Shown))
  \m w v -> do
    m.toUser (inj (Proxy @"m") 1)
    fire w (inj (Proxy @"s") "a")
    fire v (inj (Proxy @"t") true)
    fire w (inj (Proxy @"s") "b")

-- ]{: both operands emit the one shared row, each emission passed
-- as it is.
conclusionPlacements :: Ocularity -> Effect Placements
conclusionPlacements o = placements o
  (\inner w v -> variantToRecord (inner (probe w :: PUI Bare (Variant (n :: Int)) { s :: String })) (probe v :: PUI Bare (Variant (m :: Int)) { s :: String }))
  \_ w v -> do
    fire w { s: "a" }
    fire v { s: "v" }
    fire w { s: "b" }

fireElem :: forall i o. Ref.Ref (Array (ElemHandle i o)) -> Int -> o -> Effect Unit
fireElem roster n o = do
  enrolled <- Ref.read roster
  for_ (enrolled !! n) \h -> fire h.prop o

-- A component built in a subtree of its own, which the test puts aside,
-- back and away the only ways a scope changes: through a pane (two here,
-- one inside the other) and a collection, whose one item they are. `it`
-- is the component itself; `place` says which panes show; `away` empties
-- the collection.
type Subtree a b =
  { it :: Handles a b
  , place :: { outer :: Boolean, inner :: Boolean } -> Effect Unit
  , away :: Effect Unit
  }

type SubtreeRow = { k :: Int, outer :: [ yes :: {}, no :: {} ], inner :: [ yes :: {}, no :: {} ] }

subtree :: forall a b. PUI Bare a b -> Effect (Subtree a b)
subtree (PUI w) = do
  built <- Ref.new Nothing
  let
    inside :: PUI Bare SubtreeRow SubtreeRow
    inside = PUI do
      reg <- w
      liftEffect $ Ref.write (Just reg) built
      pure pure
    shown on = if on then inj (Proxy @"yes") {} else inj (Proxy @"no") {}
  h <- handles (acted @"k" (inside # provided @"yes" _.inner # provided @"yes" _.outer) :: PUI Bare (Array SubtreeRow) (Array SubtreeRow))
  h.fromUser \_ -> pure unit
  let place p = h.toUser [ { k: 1, outer: shown p.outer, inner: shown p.inner } ]
  place { outer: true, inner: true }
  it <- Ref.read built >>= case _ of
    Nothing -> throw "subtree: the item was not built"
    Just reg -> handles (PUI (pure reg))
  pure { it, place, away: h.toUser [] }

main :: Effect Unit
main = do
  -- the pure layers, each tested beside its modules under extras/
  KeyedTest.run
  StructuralTest.run
  CaseTest.run

  -- the laws of `PUI.Chat`'s session, on `PUI Chat` (test/Chat.purs)
  ChatTest.run
  -- the laws of `PUI.Chat`'s turn, against scripted replies (test/Turn.purs)
  TurnTest.run
  -- the laws of `PUI.Chat`'s conversation, over a scripted channel (test/Conversation.purs)
  ConversationTest.run

  -- }{ merge, `identity` the residual operand (`first` under the
  -- diagonal): a feed of `r` the operand answers with `d` emits
  -- `Record.union d r`.
  do
    outs <- Ref.new ([] :: Array { x :: Int, n :: Int })
    m <- handles (recordToRecord (rmap (\r -> { n: r.x + 1 }) identity) identity :: PUI Bare { x :: Int } { x :: Int, n :: Int })
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser { x: 1 }
    Ref.read outs >>= assertEqual "}{ merge beside `identity`: the row plus the operand's fields" [ { x: 1, n: 2 } ]

  -- ][ merge, `identity` the residual operand (`left` under the
  -- codiagonal): a case of the operand's handed to it, every other case
  -- emitted unchanged — the }{ probe's mirror.
  do
    let
      settledBy :: [ ok :: Int, warn :: Int ] -> [ err :: String, note :: String ]
      settledBy = match { ok: \n -> .err (show n), warn: \n -> .note (show n) }
    outs <- Ref.new ([] :: Array [ err :: String, note :: String ])
    m <- handles (variantToVariant (rmap settledBy identity) identity :: PUI Bare [ ok :: Int, warn :: Int, err :: String, note :: String ] [ err :: String, note :: String ])
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser (.ok 5)
    m.toUser (.warn 6)
    m.toUser (.err "e")
    m.toUser (.note "n")
    Ref.read outs >>= assertEqual "][ merge beside `identity`: the operand's cases handled, the others passing" [ .err "5", .note "6", .err "e", .note "n" ]

  -- action @l f then capture @l': one case handled, then concluded. The
  -- transaction's payload is the row its interaction replayed and it
  -- answers with the case its `Aff` names; the conclusion emits that payload
  -- untouched — the closed singleton unwrapped, an iso with toCase @l
  -- identity both ways. An `Aff` that is `pure` answers within the step
  -- that asked, its indicator started and ended in it.
  do
    outs <- Ref.new ([] :: Array { count :: Int })
    slotLog <- Ref.new ([] :: Array String)
    m <- handles ((action @"Count" (\r -> pure (."Counted" r { count = r.count + 1 })) (lifecycle slotLog) >>> capture @"Counted") :: PUI Bare [ "Count" :: { count :: Int } ] { count :: Int })
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser (."Count" { count: 3 })
    Ref.read outs >>= assertEqual "action/pure: what the transaction answers is emitted within the step that asked" [ { count: 4 } ]
    Ref.read slotLog >>= assertEqual "action/pure: the indicator started and ended within that step" [ "started", "ended" ]
  -- the payload may hold more than the row fed: what the view added is read
  -- and let go
  do
    outs <- Ref.new ([] :: Array { count :: Int })
    m <- handles ((answering @"Count" (\r -> ."Counted" { count: r.count + r.by }) >>> capture @"Counted") :: PUI Bare [ "Count" :: { count :: Int, by :: Int } ] { count :: Int })
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser (."Count" { count: 3, by: 10 })
    Ref.read outs >>= assertEqual "action: a field the view added is read and let go" [ { count: 13 } ]
  -- the status is fed the case, and the payload is emitted untouched
  do
    ins <- Ref.new ([] :: Array [ "Count" :: { count :: Int } ])
    outs <- Ref.new ([] :: Array { count :: Int })
    propRef <- Ref.new Nothing
    m <- handles (concluding @"Count" (probeIO ins propRef) :: PUI Bare [ "Count" :: { count :: Int } ] { count :: Int })
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser (."Count" { count: 3 })
    Ref.read outs >>= assertEqual "concluding: the payload is the emitted row" [ { count: 3 } ]
    Ref.read ins >>= assertEqual "concluding: the status is fed the case" [ ."Count" { count: 3 } ]
  do
    outs <- Ref.new ([] :: Array { count :: Int })
    m <- handles (capture @"Count" :: PUI Bare [ "Count" :: { count :: Int } ] { count :: Int })
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser (."Count" { count: 5 })
    Ref.read outs >>= assertEqual "capture/identity: the closed singleton unwrapped to its row" [ { count: 5 } ]
  do
    outs <- Ref.new ([] :: Array { count :: Int })
    m <- handles (toCase @"Count" identity >>> capture @"Count" :: PUI Bare { count :: Int } { count :: Int })
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser { count: 5 }
    Ref.read outs >>= assertEqual "capture/section" [ { count: 5 } ]
  do
    outs <- Ref.new ([] :: Array [ "Count" :: { count :: Int } ])
    m <- handles (capture @"Count" >>> toCase @"Count" identity :: PUI Bare [ "Count" :: { count :: Int } ] [ "Count" :: { count :: Int } ])
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser (."Count" { count: 5 })
    Ref.read outs >>= assertEqual "capture/retraction" [ ."Count" { count: 5 } ]
  -- two paths of one loop merge at ]{: each emits the whole row, the
  -- latest contribution winning (the copairing of the coproduct)
  do
    outs <- Ref.new ([] :: Array { n :: Int })
    m <- handles (variantToRecord
      ((answering @"A" (\r -> ."A" r { n = r.n + 1 }) >>> capture @"A") :: PUI Bare [ "A" :: { n :: Int } ] { n :: Int })
      ((answering @"B" (\r -> ."B" r { n = r.n * 2 }) >>> capture @"B") :: PUI Bare [ "B" :: { n :: Int } ] { n :: Int }))
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser (."A" { n: 5 })
    m.toUser (."B" { n: 5 })
    Ref.read outs >>= assertEqual "]{ merge: each path emits the whole row" [ { n: 6 }, { n: 10 } ]
  -- OneOf.do: transactions side by side, each owning the case it was
  -- asked, all answering into the one shared row — two may answer with
  -- the same case
  do
    outs <- Ref.new ([] :: Array [ "A" :: { n :: Int }, "Halved" :: { n :: Int }, "Odd" :: { n :: Int } ])
    m <- handles (OneOf.do
      (answering @"A" (\r -> ."A" r { n = r.n + 1 }) :: PUI Bare [ "A" :: { n :: Int } ] [ "A" :: { n :: Int }, "Halved" :: { n :: Int }, "Odd" :: { n :: Int } ])
      (dimap (on (Proxy :: Proxy "B") identity case_) (\r -> if r.n `mod` 2 == 0 then ."Halved" { n: r.n / 2 } else ."Odd" r) identity)
      (dimap (on (Proxy :: Proxy "C") identity case_) (."Odd") identity))
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser (."A" { n: 5 })
    m.toUser (."B" { n: 6 })
    m.toUser (."B" { n: 7 })
    m.toUser (."C" { n: 8 })
    Ref.read outs >>= assertEqual "][: each transaction answers into the shared row" [ ."A" { n: 6 }, ."Halved" { n: 3 }, ."Odd" { n: 7 }, ."Odd" { n: 8 } ]

  -- stepped: interactions, transactions and conclusions as one line of
  -- the body, rows in and rows out. The line passes every row it is fed, once
  -- (passage), and emits what its path emits (emission). The path's
  -- emitted case carries the row it was computed from, so a case computed
  -- from an earlier row emits that row's result: the last writer wins,
  -- and what was fed meanwhile is overwritten.
  do
    propRef <- Ref.new Nothing
    ins <- Ref.new ([] :: Array { count :: Int })
    outs <- Ref.new ([] :: Array { count :: Int })
    m <- handles (stepped (probeIO ins propRef >>> (answering @"Count" (\r -> ."Count" r { count = r.count + 1 }) >>> capture @"Count")) :: PUI Bare { count :: Int } { count :: Int })
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser { count: 3 }
    Ref.read outs >>= assertEqual "stepped/passage: a feed is answered with the row fed, once" [ { count: 3 } ]
    Ref.read ins >>= assertEqual "stepped: the path is fed the row" [ { count: 3 } ]
    fire propRef (."Count" { count: 3 })
    Ref.read outs >>= assertEqual "stepped/emission: the path's row is emitted" [ { count: 3 }, { count: 4 } ]
    m.toUser { count: 10 }
    fire propRef (."Count" { count: 3 })
    Ref.read outs >>= assertEqual "stepped/emission: a case computed from an earlier row overwrites the row fed since"
      [ { count: 3 }, { count: 4 }, { count: 10 }, { count: 4 } ]
  -- one `looped`: an edit above a `stepped` line travels down the body as
  -- a row, the path passes it, and it re-enters at `looped` — so the
  -- case emitted next carries the edited row, and `looped` emits
  -- each state once.
  do
    editRef <- Ref.new Nothing
    eventRef <- Ref.new Nothing
    shown <- Ref.new ([] :: Array { n :: Int })
    outs <- Ref.new ([] :: Array { n :: Int })
    let
      editor :: PUI Bare { n :: Int } { n :: Int }
      editor = fromHandles $ pure
        { toUser: \i -> fire editRef i
        , fromUser: \prop -> Ref.write (Just prop) editRef
        }
    m <- handles (looped (editor >>> stepped (probeIO shown eventRef >>> (answering @"Bump" (\r -> ."Bump" r { n = r.n + 1 }) >>> capture @"Bump"))) :: PUI Bare { n :: Int } { n :: Int })
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser { n: 1 }
    fire editRef { n: 5 }
    Ref.read outs >>= assertEqual "one `looped`: an edit above a `stepped` line reaches `looped` at once" [ { n: 1 }, { n: 5 } ]
    Ref.read shown >>= \rows -> assertEqual "one `looped`: the path was told the edited row" (Just { n: 5 }) (rows !! (length rows - 1))
    fire eventRef (."Bump" { n: 5 })
    Ref.read outs >>= assertEqual "one `looped`: the emitted case carries the edited row" [ { n: 1 }, { n: 5 }, { n: 6 } ]

  -- == Zero-field operands (L6): a contribution of zero fields is no ==
  -- == contribution, so `identity`, a silent display and an announcing one ==
  -- == are one operand. ==

  -- }{ zero-field law: an operand owning zero fields is **pre-satisfied** — its
  -- only possible contribution is the informationless {}, so the gate must
  -- not wait for it. Sharper than `identity` beside it: this operand never emits
  -- at all, where `identity` echoes. It is what lets a vocabulary merge `{}`-output
  -- chrome beside the fields it owns (L6's zero-field clause).
  do
    gProp <- Ref.new Nothing
    silentProp <- Ref.new Nothing
    outs <- Ref.new ([] :: Array { a :: Int })
    m <- handles (recordToRecord (probe silentProp :: PUI Bare {} {}) (probe gProp :: PUI Bare {} { a :: Int }))
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    fire gProp { a: 3 }
    Ref.read outs >>= assertEqual "zero-field law }{: a zero-field operand never starves the gate" [ { a: 3 } ]

  -- }{ empty-row answer: when *no* operand owns a field the merge's
  -- row is the empty one, always known, so a feed is answered by it exactly
  -- once — whether both operands echo, one does, or neither (Answer,
  -- preserved) — and nothing is emitted at registration, where there is
  -- no feed.
  do
    let
      zeroFieldMerge :: PUI Bare { a :: Int } {} -> PUI Bare { a :: Int } {} -> Effect { registered :: Array {}, fed :: Array {} }
      zeroFieldMerge l r = do
        m <- handles (recordToRecord l r :: PUI Bare { a :: Int } {})
        outs <- Ref.new ([] :: Array {})
        m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
        registered <- Ref.read outs
        m.toUser { a: 1 }
        m.toUser { a: 1 }
        fed <- Ref.read outs
        pure { registered, fed }
    ins <- Ref.new []
    both <- join $ zeroFieldMerge <$> (echoProbe (const {}) ins <$> Ref.new Nothing) <*> (echoProbe (const {}) ins <$> Ref.new Nothing)
    assertEqual "empty-row }{: nothing at registration" [] both.registered
    assertEqual "empty-row }{: two echoing operands, one answer per feed" [ {}, {} ] both.fed
    neither <- join $ zeroFieldMerge <$> (probe <$> Ref.new Nothing) <*> (probe <$> Ref.new Nothing)
    assertEqual "empty-row }{: silent operands, still one answer per feed" [ {}, {} ] neither.fed

  -- ]{ empty-row quiet: a dispatched case owes nothing, so the
  -- same empty-row gate stays quiet there.
  do
    p1 <- Ref.new Nothing
    p2 <- Ref.new Nothing
    outs <- Ref.new ([] :: Array {})
    m <- handles (variantToRecord (probe p1 :: PUI Bare [ x :: Unit ] {}) (probe p2 :: PUI Bare [ y :: Unit ] {}))
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser (.x unit)
    m.toUser (.y unit)
    Ref.read outs >>= assertEqual "empty-row ]{: a dispatched case is owed nothing" []

  -- ]{ copairing: each operand emits the whole shared row, forwarded
  -- as it comes — no gate, nothing retained
  do
    p1Prop <- Ref.new Nothing
    p2Prop <- Ref.new Nothing
    outs <- Ref.new ([] :: Array { a :: Int, b :: String })
    m <- handles (variantToRecord
      (probe p1Prop :: PUI Bare [ x :: Unit ] { a :: Int, b :: String })
      (probe p2Prop :: PUI Bare [ y :: Unit ] { a :: Int, b :: String }))
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    fire p2Prop { a: 0, b: "fresh" }
    fire p1Prop { a: 4, b: "fresh" }
    Ref.read outs >>= assertEqual "]{ copairing: emissions forwarded whole, in order" [ { a: 0, b: "fresh" }, { a: 4, b: "fresh" } ]

  -- a case neither operand owns reaches neither
  do
    fed1 <- Ref.new ([] :: Array [ x :: Unit ])
    fed2 <- Ref.new ([] :: Array [ y :: Unit ])
    p1Prop <- Ref.new Nothing
    p2Prop <- Ref.new Nothing
    m <- handles (variantToRecord
      (probeIO fed1 p1Prop :: PUI Bare [ x :: Unit ] {})
      (probeIO fed2 p2Prop :: PUI Bare [ y :: Unit ] {}))
    m.toUser (unsafeCoerce { type: "z", value: unit })
    m.toUser (.y unit)
    fedCounts <- { first: _, second: _ } <$> (length <$> Ref.read fed1) <*> (length <$> Ref.read fed2)
    assertEqual "]{ copairing: a case neither operand owns reaches neither" { first: 0, second: 1 } fedCounts

  -- == The trace quartet: each co-strength closes the loop its strength opens. ==

  -- Costrong/unfirst (×-diagonal trace, state): gated until a first state
  -- emission arrives; thereafter inputs are paired with the retained state.
  do
    ins <- Ref.new ([] :: Array (Tuple Int Boolean))
    gProp <- Ref.new Nothing
    outs <- Ref.new ([] :: Array String)
    m <- handles (unfirst (probeIO ins gProp :: PUI Bare (Tuple Int Boolean) (Tuple String Boolean)))
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser 1
    Ref.read ins >>= assertEqual "unfirst: gated before state exists" []
    fire gProp (Tuple "x" true)
    Ref.read outs >>= assertEqual "unfirst: value leg passes" [ "x" ]
    m.toUser 2
    Ref.read ins >>= assertEqual "unfirst: input paired with retained state" [ Tuple 2 true ]

  -- Cochoice/unleft (+-diagonal trace, iteration): looped-branch emissions
  -- re-enter, exit-branch emissions pass.
  do
    ins <- Ref.new ([] :: Array (Either Int Int))
    gProp <- Ref.new Nothing
    outs <- Ref.new ([] :: Array String)
    m <- handles (unleft (probeIO ins gProp :: PUI Bare (Either Int Int) (Either String Int)))
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser 5
    Ref.read ins >>= assertEqual "unleft: input enters Left" [ Left 5 ]
    fire gProp (Right 7)
    Ref.read outs >>= assertEqual "unleft: looped branch withheld" []
    Ref.read ins >>= assertEqual "unleft: looped branch re-enters" [ Left 5, Right 7 ]
    fire gProp (Left "done")
    Ref.read outs >>= assertEqual "unleft: exit branch passes" [ "done" ]

  -- Coresolving/coresolve (terminating fold): the looped branch accumulates
  -- state silently, the exit branch passes; inputs gated until a first state.
  do
    ins <- Ref.new ([] :: Array (Tuple Int Boolean))
    gProp <- Ref.new Nothing
    outs <- Ref.new ([] :: Array String)
    m <- handles (coresolve (probeIO ins gProp :: PUI Bare (Tuple Int Boolean) (Either String Boolean)))
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser 1
    Ref.read ins >>= assertEqual "coresolve: gated before state" []
    fire gProp (Right true)
    Ref.read outs >>= assertEqual "coresolve: folded state withheld" []
    Ref.read ins >>= assertEqual "coresolve: fold step re-fed eagerly" [ Tuple 1 true ]
    m.toUser 2
    Ref.read ins >>= assertEqual "coresolve: input paired with folded state" [ Tuple 1 true, Tuple 2 true ]
    fire gProp (Left "done")
    Ref.read outs >>= assertEqual "coresolve: exit passes" [ "done" ]

  -- Coretaining/coretain (productive unfold): every emission yields its
  -- value and immediately resumes the UI component with the new state.
  do
    ins <- Ref.new ([] :: Array (Either Int Boolean))
    gProp <- Ref.new Nothing
    outs <- Ref.new ([] :: Array String)
    m <- handles (coretain (probeIO ins gProp :: PUI Bare (Either Int Boolean) (Tuple String Boolean)))
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser 1
    Ref.read ins >>= assertEqual "coretain: input enters fresh" [ Left 1 ]
    fire gProp (Tuple "out" true)
    Ref.read outs >>= assertEqual "coretain: value leg passes" [ "out" ]
    Ref.read ins >>= assertEqual "coretain: state resumes the UI component" [ Left 1, Right true ]

  -- looped (the `}{` self-trace): every emission is re-fed (guarded)
  -- and propagated.
  do
    ins <- Ref.new ([] :: Array { n :: Int })
    gProp <- Ref.new Nothing
    outs <- Ref.new ([] :: Array { n :: Int })
    m <- handles (looped (probeIO ins gProp :: PUI Bare { n :: Int } { n :: Int }))
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser { n: 5 }
    Ref.read ins >>= assertEqual "looped: input feeds through" [ { n: 5 } ]
    fire gProp { n: 7 }
    Ref.read ins >>= assertEqual "looped: emission re-fed" [ { n: 5 }, { n: 7 } ]
    Ref.read outs >>= assertEqual "looped: emission propagates" [ { n: 7 } ]

  -- == The co-strengths' row forms: one per shape, each a labelled channel ==
  -- == tied by its shape's trace. ==

  -- Resolving is the }[ merge beside `identity`: every fed state loops at
  -- once (Right), an emission of g is done at once (Left); g is fed every
  -- input's fresh half.
  do
    ins <- Ref.new ([] :: Array Int)
    gProp <- Ref.new Nothing
    outs <- Ref.new ([] :: Array (Either String Int))
    m <- handles (resolve (probeIO ins gProp :: PUI Bare Int String))
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser (Tuple 1 7)
    Ref.read outs >>= assertEqual "resolve: a fed state loops at once" [ Right 7 ]
    m.toUser (Tuple 2 7)
    Ref.read outs >>= assertEqual "resolve: `identity` echoes every feed" [ Right 7, Right 7 ]
    fire gProp "b"
    Ref.read outs >>= assertEqual "resolve: an emission is done at once" [ Right 7, Right 7, Left "b" ]
    m.toUser (Tuple 2 8)
    Ref.read outs >>= assertEqual "resolve: a changed state loops" [ Right 7, Right 7, Left "b", Right 8 ]
    Ref.read ins >>= assertEqual "resolve: g is fed every fresh half" [ 1, 2, 2 ]

  -- field (the leaf lift): a scalar control lifted under a label is a
  -- whole-row citizen — the background is retained by the merge's `identity`
  -- operand and re-attached to every emission, so the component is
  -- runtime-complete by construction and no output completion exists.
  do
    gProp <- Ref.new Nothing
    outs <- Ref.new ([] :: Array { a :: Int, b :: String })
    m <- handles (focusField @"a" (probe gProp :: PUI Bare Int Int))
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    fire gProp 1
    Ref.read outs >>= assertEqual "focusField: gated before input" []
    m.toUser { a: 0, b: "kept" }
    fire gProp 9
    Ref.read outs >>= assertEqual "focusField: emission over carried background" [ { a: 9, b: "kept" } ]
    m.toUser { a: 2, b: "fresh" }
    fire gProp 7
    Ref.read outs >>= assertEqual "focusField: background follows the latest feed"
      [ { a: 9, b: "kept" }, { a: 7, b: "fresh" } ]

  -- focusField's variant mirror (the dialog's lift): case `a` is handed
  -- to the inner component and leaves as `a` again, every other case
  -- passes on, and the inner component's emissions leave as `a` — no
  -- gate, the + side keeps no state.
  do
    ins <- Ref.new ([] :: Array Int)
    gProp <- Ref.new Nothing
    outs <- Ref.new ([] :: Array [ a :: String, b :: Boolean ])
    m <- handles (focusCase @"a" (probeIO ins gProp :: PUI Bare Int String) :: PUI Bare [ a :: Int, b :: Boolean ] [ a :: String, b :: Boolean ])
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    fire gProp "early"
    m.toUser (.a 1)
    m.toUser (.b true)
    fire gProp "late"
    Ref.read ins >>= assertEqual "focusCase: its case reaches the inner component, the others do not" [ 1 ]
    Ref.read outs >>= assertEqual "focusCase: other cases pass, emissions leave as the case"
      [ .a "early", .b true, .a "late" ]

  -- the single-label grid: at the closed singleton a focus is its two
  -- halves, `focusField @l ≈ toField @l <<< atField @l` and
  -- `focusCase @l ≈ toCase @l <<< atCase @l`.
  do
    let
      double = rmap (_ * 2) identity :: PUI Bare Int Int
      feeds = [ { n: 4 }, { n: 4 }, { n: 5 } ]
    focused <- Ref.new ([] :: Array { n :: Int })
    halves <- Ref.new ([] :: Array { n :: Int })
    f <- handles (focusField @"n" double)
    h <- handles (toField @"n" (atField @"n" double))
    f.fromUser \o -> Ref.modify_ (_ <> [ o ]) focused
    h.fromUser \o -> Ref.modify_ (_ <> [ o ]) halves
    for_ feeds \x -> f.toUser x *> h.toUser x
    expected <- Ref.read halves
    Ref.read focused >>= assertEqual "focusField ≈ toField <<< atField at the closed singleton" expected
  do
    let
      double = rmap (_ * 2) identity :: PUI Bare Int Int
      cases = [ .n 4, .n 5 ] :: Array [ n :: Int ]
    focused <- Ref.new ([] :: Array [ n :: Int ])
    halves <- Ref.new ([] :: Array [ n :: Int ])
    f <- handles (focusCase @"n" double)
    h <- handles (toCase @"n" (atCase @"n" double))
    f.fromUser \o -> Ref.modify_ (_ <> [ o ]) focused
    h.fromUser \o -> Ref.modify_ (_ <> [ o ]) halves
    for_ cases \x -> f.toUser x *> h.toUser x
    expected <- Ref.read halves
    Ref.read focused >>= assertEqual "focusCase ≈ toCase <<< atCase at the closed singleton" expected

  -- with (the discharge form, announce's composition closure): the wrapped
  -- component receives its initial state at registration and the result is
  -- closed — input {}, nothing left to feed
  do
    ins <- Ref.new ([] :: Array { n :: Int })
    gProp <- Ref.new Nothing
    m <- handles (with { n: 1 } (probeIO ins gProp :: PUI Bare { n :: Int } { n :: Int }))
    m.fromUser \_ -> pure unit
    Ref.read ins >>= assertEqual "with: nothing is fed at registration" []
    m.toUser {}
    Ref.read ins >>= assertEqual "with: a feed is answered with the seed" [ { n: 1 } ]
    m.toUser {}
    Ref.read ins >>= assertEqual "with: and so is every feed after it" [ { n: 1 }, { n: 1 } ]

  -- closed (with's mirror, the exit into []): the chain is fed as it is
  -- without the word, and whatever it emits — answering a feed, under
  -- a seed, or fired by hand — nothing is emitted
  do
    ins <- Ref.new ([] :: Array { n :: Int })
    gProp <- Ref.new Nothing
    heard <- Ref.new 0
    m <- handles (closed (with { n: 1 } (echoProbe identity ins gProp :: PUI Bare { n :: Int } { n :: Int })) :: PUI Bare {} [])
    m.fromUser \_ -> Ref.modify_ (_ + 1) heard
    m.toUser {}
    Ref.read ins >>= assertEqual "closed/transparency: the seed reaches the chain on the feed" [ { n: 1 } ]
    fire gProp { n: 2 }
    Ref.read ins >>= assertEqual "closed/transparency: the chain is fed nothing the word adds" [ { n: 1 } ]
    Ref.read heard >>= assertEqual "closed/silence: whatever the chain emits, nothing is emitted" 0
  do
    ins <- Ref.new ([] :: Array { n :: Int })
    gProp <- Ref.new Nothing
    heard <- Ref.new 0
    m <- handles (closed (echoProbe identity ins gProp :: PUI Bare { n :: Int } { n :: Int }))
    m.fromUser \_ -> Ref.modify_ (_ + 1) heard
    m.toUser { n: 3 }
    m.toUser { n: 4 }
    Ref.read ins >>= assertEqual "closed/transparency: every feed reaches the chain" [ { n: 3 }, { n: 4 } ]
    Ref.read heard >>= assertEqual "closed/silence: an answered feed is not emitted" 0

  -- seeded (the announcing primitive): one emission of the seed at
  -- registration, then a plain `identity`
  do
    outs <- Ref.new ([] :: Array Int)
    m <- handles (seeded 1 :: PUI Bare Int Int)
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    Ref.read outs >>= assertEqual "seeded: announce — the seed emits once at registration" [ 1 ]
    m.toUser 2
    Ref.read outs >>= assertEqual "seeded: identity — inputs forward unchanged" [ 1, 2 ]

  -- == The remaining merge laws: gating on }{, and the two ungated ==
  -- == merges (}[ broadcast, ][ dispatch). ==

  -- }{ knowledge-gating (mirror of the ]{ test): nothing propagates until
  -- every field of the merged record is known; later emissions merge with
  -- the other side's retained contribution.
  do
    p1Prop <- Ref.new Nothing
    p2Prop <- Ref.new Nothing
    outs <- Ref.new ([] :: Array { a :: Int, b :: String })
    m <- handles (recordToRecord
      (probe p1Prop :: PUI Bare {} { a :: Int })
      (probe p2Prop :: PUI Bare {} { b :: String }))
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    fire p1Prop { a: 1 }
    Ref.read outs >>= assertEqual "}{ gating: incomplete record withheld" []
    fire p2Prop { b: "s" }
    Ref.read outs >>= assertEqual "}{ gating: completed record propagates" [ { a: 1, b: "s" } ]
    fire p1Prop { a: 2 }
    Ref.read outs >>= assertEqual "}{ gating: later emissions merge with retained side" [ { a: 1, b: "s" }, { a: 2, b: "s" } ]

  -- }[ merge (ungated broadcast): every operand sees the record, either
  -- operand's case exits immediately — no gate on either side.
  do
    ins1 <- Ref.new ([] :: Array { a :: Int })
    ins2 <- Ref.new ([] :: Array { a :: Int })
    p1Prop <- Ref.new Nothing
    p2Prop <- Ref.new Nothing
    outs <- Ref.new ([] :: Array [ x :: Int, y :: String ])
    m <- handles (recordToVariant
      (probeIO ins1 p1Prop :: PUI Bare { a :: Int } [ x :: Int ])
      (probeIO ins2 p2Prop :: PUI Bare { a :: Int } [ y :: String ]))
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser { a: 1 }
    Ref.read ins1 >>= assertEqual "}[ broadcast: left operand sees the record" [ { a: 1 } ]
    Ref.read ins2 >>= assertEqual "}[ broadcast: right operand sees the record" [ { a: 1 } ]
    fire p1Prop (.x 7)
    fire p2Prop (.y "e")
    Ref.read outs >>= assertEqual "}[ broadcast: either operand's case exits, ungated" [ .x 7, .y "e" ]

  -- ][ merge (dispatch): each input case is routed to exactly its one
  -- transaction; outputs may overlap and both exit.
  do
    ins1 <- Ref.new ([] :: Array [ x :: Int ])
    ins2 <- Ref.new ([] :: Array [ y :: String ])
    p1Prop <- Ref.new Nothing
    p2Prop <- Ref.new Nothing
    outs <- Ref.new ([] :: Array [ ok :: Int, err :: String ])
    m <- handles (variantToVariant
      (probeIO ins1 p1Prop :: PUI Bare [ x :: Int ] [ ok :: Int, err :: String ])
      (probeIO ins2 p2Prop :: PUI Bare [ y :: String ] [ ok :: Int, err :: String ]))
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser (.x 5)
    Ref.read ins1 >>= assertEqual "][ dispatch: case routed to its one transaction" [ .x 5 ]
    Ref.read ins2 >>= assertEqual "][ dispatch: the other transaction not invoked" []
    m.toUser (.y "boom")
    Ref.read ins2 >>= assertEqual "][ dispatch: second case routed to its transaction" [ .y "boom" ]
    fire p1Prop (.ok 1)
    fire p2Prop (.err "e")
    Ref.read outs >>= assertEqual "][ dispatch: outputs may overlap, both exit" [ .ok 1, .err "e" ]

  -- == The retraction laws that hold outright (the ungated + channel). ==

  -- Retraction law, the + channel: unleft (left g) = g — the + channel
  -- tied back shut is the identity on g, and (unlike the gated × channel)
  -- it holds outright, no priming needed.
  do
    ins <- Ref.new ([] :: Array Int)
    gProp <- Ref.new Nothing
    outs <- Ref.new ([] :: Array String)
    m <- handles (unleft (leftBeside (probeIO ins gProp :: PUI Bare Int String)))
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser 5
    Ref.read ins >>= assertEqual "unleft (left g) = g: input reaches g" [ 5 ]
    fire gProp "out"
    Ref.read outs >>= assertEqual "unleft (left g) = g: emission passes" [ "out" ]

  -- and its mirror: unright (right g) = g.
  do
    ins <- Ref.new ([] :: Array Int)
    gProp <- Ref.new Nothing
    outs <- Ref.new ([] :: Array String)
    m <- handles (unright (rightBeside (probeIO ins gProp :: PUI Bare Int String)))
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser 6
    Ref.read ins >>= assertEqual "unright (right g) = g: input reaches g" [ 6 ]
    fire gProp "ret"
    Ref.read outs >>= assertEqual "unright (right g) = g: emission passes" [ "ret" ]

  -- debounced, a leaf's edits waiting for quiet. Edits wait and the last
  -- passes: what the component emits outside a feed is withheld for the
  -- window, a newer edit superseding the one pending.
  do
    ins <- Ref.new ([] :: Array Int)
    gProp <- Ref.new Nothing
    outs <- Ref.new ([] :: Array String)
    m <- handles (debounced { ms: 40.0 } (probeIO ins gProp :: PUI Bare Int String))
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser 1
    Ref.read ins >>= assertEqual "debounced: what is fed reaches the leaf at once" [ 1 ]
    fire gProp "burst1"
    fire gProp "burst2"
    Ref.read outs >>= assertEqual "debounced/edits wait: an edit is withheld for the window" []
    launchAff_ do
      delay (Milliseconds 100.0)
      liftEffect $ Ref.read outs >>= assertEqual
        "debounced/the last passes: only the last edit of a burst, after the quiet" [ "burst2" ]

  -- debounced, answers pass: what the component emits inside its own feed
  -- leaves in that step, so a leaf that echoes what it is fed keeps the
  -- row flowing, and a pending edit is neither passed nor dropped by it.
  do
    outs <- Ref.new ([] :: Array Int)
    editRef <- Ref.new Nothing
    let
      echoing :: PUI Bare Int Int
      echoing = fromHandles $ pure
        { toUser: \i -> fire editRef i
        , fromUser: \prop -> Ref.write (Just prop) editRef
        }
    m <- handles (debounced { ms: 40.0 } echoing)
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser 1
    Ref.read outs >>= assertEqual "debounced/answers pass: the answer to a feed leaves within the feed" [ 1 ]
    fire editRef 70
    m.toUser 2
    Ref.read outs >>= assertEqual "debounced/answers pass: while an edit is pending too" [ 1, 2 ]
    launchAff_ do
      delay (Milliseconds 100.0)
      liftEffect $ Ref.read outs >>= assertEqual
        "debounced: the pending edit passes after its window, the feed between left it be" [ 1, 2, 70 ]

  -- debounced, inside the field: the row is put together when the edit
  -- passes, from what was last fed, so what changed beside the field
  -- while the edit waited is kept. Over the whole row the edit would
  -- carry the row as it was when it was made.
  do
    editA <- Ref.new Nothing
    let
      leaf :: PUI Bare Int Int
      leaf = fromHandles $ pure
        { toUser: \i -> fire editA i
        , fromUser: \prop -> Ref.write (Just prop) editA
        }
      inside :: PUI Bare { a :: Int, b :: Int } { a :: Int, b :: Int }
      inside = focusField @"a" (debounced { ms: 30.0 } leaf)
      over :: PUI Bare { a :: Int, b :: Int } { a :: Int, b :: Int }
      over = debounced { ms: 30.0 } (focusField @"a" leaf)
      run w = do
        outs <- Ref.new ([] :: Array { a :: Int, b :: Int })
        m <- handles w
        m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
        m.toUser { a: 1, b: 1 }
        fire editA 9
        m.toUser { a: 1, b: 2 }
        pure outs
    insideOuts <- run inside
    overOuts <- run over
    launchAff_ do
      delay (Milliseconds 90.0)
      liftEffect $ Ref.read insideOuts >>= assertEqual
        "debounced/inside the field: the edit lands on the row last fed"
        [ { a: 1, b: 1 }, { a: 1, b: 2 }, { a: 9, b: 2 } ]
      liftEffect $ Ref.read overOuts >>= assertEqual
        "debounced/over the row: the edit carries the row as it was, undoing what changed since"
        [ { a: 1, b: 1 }, { a: 1, b: 2 }, { a: 9, b: 1 } ]

  -- debounced, the answer of an edit: it is over once the edit has passed
  -- or been superseded and what it started is over — not when it is made.
  do
    over <- Ref.new ([] :: Array String)
    editing <- Ref.new Nothing
    let
      leaf :: PUI Bare Unit Int
      leaf = PUI $ pure \prop -> Ref.write (Just prop) editing $> \_ -> pure (pure unit)
      slow :: PUI Bare Int Unit
      slow = PUI $ pure \_ -> pure \k -> do
        run <- launchAff do
          delay (Milliseconds 30.0)
          liftEffect $ Ref.modify_ (_ <> [ "ran " <> show k ]) over
        pure (joinFiber run)
    _ <- case debounced { ms: 20.0 } leaf >>> slow of PUI built -> bare built >>= (_ $ \_ -> pure (pure unit))
    edit <- Ref.read editing >>= case _ of
      Nothing -> throw "debounced: the leaf was not registered"
      Just prop -> pure prop
    first <- edit 1
    second <- edit 2
    launchAff_ (first *> liftEffect (Ref.modify_ (_ <> [ "first answered" ]) over))
    launchAff_ do
      second
      liftEffect $ Ref.read over >>= assertEqual
        "debounced: the superseded edit is over at its window, the one that passed after what it started"
        [ "first answered", "ran 2" ]

  -- debounced, the scope: an edit whose window closes while its subtree
  -- is put aside is dropped, and the next one passes once it is back.
  do
    ins <- Ref.new ([] :: Array Int)
    gProp <- Ref.new Nothing
    outs <- Ref.new ([] :: Array String)
    s <- subtree (debounced { ms: 30.0 } (probeIO ins gProp :: PUI Bare Int String))
    s.it.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    s.it.toUser 1
    fire gProp "aside"
    s.place { outer: true, inner: false }
    launchAff_ do
      delay (Milliseconds 80.0)
      liftEffect $ Ref.read outs >>= assertEqual "debounced/scope: an edit pending when its subtree is put aside is dropped" []
      liftEffect $ s.place { outer: true, inner: true }
      liftEffect $ fire gProp "back"
      delay (Milliseconds 80.0)
      liftEffect $ Ref.read outs >>= assertEqual "debounced/scope: and the next passes once it is back" [ "back" ]

  -- numeral and integral, the strict reading: a string is a number only
  -- whole — digits, one leading minus at most, one point at most (none
  -- for `integral`) — never by a prefix of it.
  do
    let
      n = inj (Proxy :: Proxy "n")
      i = inj (Proxy :: Proxy "i")
    numbers <- Ref.new ([] :: Array [ n :: Number, i :: String ])
    m <- handles (numeral @"n" @"i" identity :: PUI Bare [ n :: Number, i :: String ] [ n :: Number, i :: String ])
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) numbers
    for_ [ " 12. ", "-1.5", ".5", "-1-2", "1.2.3", "1e3", "12px", "-.", "" ] (m.toUser <<< i)
    m.toUser (n 2.5)
    Ref.read numbers >>= assertEqual "numeral: a string is a number whole or not at all, a number is fed as written"
      [ n 12.0, n (-1.5), n 0.5, i "-1-2", i "1.2.3", i "1e3", i "12px", i "-.", i "", n 2.5 ]
  do
    let
      n = inj (Proxy :: Proxy "n")
      i = inj (Proxy :: Proxy "i")
    ints <- Ref.new ([] :: Array [ n :: Int, i :: String ])
    m <- handles (integral @"n" @"i" identity :: PUI Bare [ n :: Int, i :: String ] [ n :: Int, i :: String ])
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) ints
    for_ [ "-7", "007", "1.0", "1-", "--1", "99999999999" ] (m.toUser <<< i)
    Ref.read ints >>= assertEqual "integral: a fraction, a stray minus and a number no Int holds stay strings"
      [ n (-7), n 7, i "1.0", i "1-", i "--1", i "99999999999" ]

  -- == Registration protocol: the announcing leaves and the compose order ==
  -- == that lets their announcements be heard. ==

  -- announce: exactly one registration-time emission, then silence.
  do
    outs <- Ref.new ([] :: Array { n :: Int })
    m <- handles (announce { n: 42 } :: PUI Bare {} { n :: Int })
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser {}
    Ref.read outs >>= assertEqual "announce: exactly one registration emission" [ { n: 42 } ]

  -- `announce`'s answer law: `announce a` is `identity`'s answer to the
  -- terminal record's one value, announce a ≈ lcmap (const a) identity —
  -- under the mount's protocol (register, feed {} once) the streams agree, and a
  -- further {} feed differs only by stutter (Repetition at {}).
  do
    let
      stream :: PUI Bare {} { n :: Int } -> Effect (Array { n :: Int })
      stream w = do
        outs <- Ref.new []
        m <- handles w
        m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
        m.toUser {}
        m.toUser {}
        Ref.read outs
    point <- stream (announce { n: 7 })
    ident <- stream (lcmap (const { n: 7 }) identity)
    assertEqual "announce/answer: announce emits `identity`'s answer, early" [ { n: 7 } ] point
    assertEqual "announce/answer: `identity` answers every {} feed alike" [ { n: 7 }, { n: 7 } ] ident
    assertEqual "announce/answer: announce a ≈ lcmap (const a) identity up to stutter" (nub point) (nub ident)


  -- compose registers downstream first, so an upstream registration
  -- announcement finds downstream's wiring already listening.
  do
    ins <- Ref.new ([] :: Array { n :: Int })
    gProp <- Ref.new Nothing
    m <- handles ((announce { n: 5 } :: PUI Bare {} { n :: Int }) >>> probeIO ins gProp)
    m.fromUser \_ -> pure unit
    Ref.read ins >>= assertEqual "compose: registration announcement reaches downstream" [ { n: 5 } ]

  -- identity: whatever comes in goes straight back out.
  do
    outs <- Ref.new ([] :: Array Int)
    m <- handles (identity :: PUI Bare Int Int)
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser 3
    Ref.read outs >>= assertEqual "identity: what is fed goes back out" [ 3 ]

  -- == Category laws on `PUI`: `identity` is a two-sided unit of ==
  -- == `>>>` and `>>>` associates. Each law is an equality of the observed ==
  -- == streams on both legs — what the components were fed, what left the ==
  -- == composite — under the registration protocol (register `fromUser` ==
  -- == once, then feed). ==

  -- left identity: identity >>> g = g
  do
    insG <- Ref.new ([] :: Array Int)
    insL <- Ref.new ([] :: Array Int)
    gProp <- Ref.new Nothing
    lProp <- Ref.new Nothing
    outsG <- Ref.new ([] :: Array String)
    outsL <- Ref.new ([] :: Array String)
    g <- handles (probeIO insG gProp :: PUI Bare Int String)
    l <- handles (identity >>> probeIO insL lProp :: PUI Bare Int String)
    g.fromUser \o -> Ref.modify_ (_ <> [ o ]) outsG
    l.fromUser \o -> Ref.modify_ (_ <> [ o ]) outsL
    g.toUser 1 *> g.toUser 2
    l.toUser 1 *> l.toUser 2
    fire gProp "a" *> fire gProp "b"
    fire lProp "a" *> fire lProp "b"
    Ref.read insG >>= \expected -> Ref.read insL >>= assertEqual "Category/left identity: the component is fed the same stream" expected
    Ref.read outsG >>= \expected -> Ref.read outsL >>= assertEqual "Category/left identity: the composite emits the same stream" expected
    Ref.read insL >>= assertEqual "Category/left identity: nothing lost on the way in" [ 1, 2 ]
    Ref.read outsL >>= assertEqual "Category/left identity: nothing lost on the way out" [ "a", "b" ]

  -- right identity: g >>> identity = g
  do
    insG <- Ref.new ([] :: Array Int)
    insR <- Ref.new ([] :: Array Int)
    gProp <- Ref.new Nothing
    rProp <- Ref.new Nothing
    outsG <- Ref.new ([] :: Array String)
    outsR <- Ref.new ([] :: Array String)
    g <- handles (probeIO insG gProp :: PUI Bare Int String)
    r <- handles (probeIO insR rProp >>> identity :: PUI Bare Int String)
    g.fromUser \o -> Ref.modify_ (_ <> [ o ]) outsG
    r.fromUser \o -> Ref.modify_ (_ <> [ o ]) outsR
    g.toUser 1 *> g.toUser 2
    r.toUser 1 *> r.toUser 2
    fire gProp "a" *> fire gProp "b"
    fire rProp "a" *> fire rProp "b"
    Ref.read insG >>= \expected -> Ref.read insR >>= assertEqual "Category/right identity: the component is fed the same stream" expected
    Ref.read outsG >>= \expected -> Ref.read outsR >>= assertEqual "Category/right identity: the composite emits the same stream" expected
    Ref.read insR >>= assertEqual "Category/right identity: nothing lost on the way in" [ 1, 2 ]
    Ref.read outsR >>= assertEqual "Category/right identity: nothing lost on the way out" [ "a", "b" ]

  -- associativity: (f >>> g) >>> h = f >>> (g >>> h), observed at every
  -- component: each grouping is driven through the same script — feed the
  -- composite, fire f (reaches g), fire g (reaches h), fire h (leaves).
  do
    let
      run grouping = do
        fIns <- Ref.new ([] :: Array Int)
        gIns <- Ref.new ([] :: Array String)
        hIns <- Ref.new ([] :: Array Boolean)
        fProp <- Ref.new Nothing
        gProp <- Ref.new Nothing
        hProp <- Ref.new Nothing
        outs <- Ref.new ([] :: Array Number)
        m <- handles (grouping (probeIO fIns fProp) (probeIO gIns gProp) (probeIO hIns hProp) :: PUI Bare Int Number)
        m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
        m.toUser 1 *> m.toUser 2
        fire fProp "f1" *> fire fProp "f2"
        fire gProp true *> fire gProp false
        fire hProp 0.5 *> fire hProp 1.5
        fs <- Ref.read fIns
        gs <- Ref.read gIns
        hs <- Ref.read hIns
        os <- Ref.read outs
        pure { fs, gs, hs, os }
    left <- run \f g h -> (f >>> g) >>> h
    right <- run \f g h -> f >>> (g >>> h)
    assertEqual "Category/associativity: f fed alike" left.fs right.fs
    assertEqual "Category/associativity: g fed alike" left.gs right.gs
    assertEqual "Category/associativity: h fed alike" left.hs right.hs
    assertEqual "Category/associativity: emits alike" left.os right.os
    assertEqual "Category/associativity: the script reached every component" { fs: [ 1, 2 ], gs: [ "f1", "f2" ], hs: [ true, false ], os: [ 0.5, 1.5 ] } left

  -- a `{}`-output operand beside `identity`: unconditional pass-through — no
  -- echo needed from it (its zero-field side is pre-satisfied), and any {}
  -- it does emit is no contribution: nothing re-fires. (A display is no
  -- longer built this way — it is a component emitting the row it shows — but
  -- a vocabulary's chrome beside an owned field is.)
  do
    gProp <- Ref.new Nothing
    outs <- Ref.new ([] :: Array { v :: Int })
    m <- handles (recordToRecord (probe gProp :: PUI Bare { v :: Int } {}) identity)
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser { v: 1 }
    Ref.read outs >>= assertEqual "zero-field operand beside `identity`: every value forwarded, no echo needed" [ { v: 1 } ]
    fire gProp {}
    Ref.read outs >>= assertEqual "zero-field operand beside `identity`: a {} emission contributes nothing" [ { v: 1 } ]

  -- }{ associativity: (a ⊗ b) ⊗ c = a ⊗ (b ⊗ c), observed at every operand
  -- and at the gated output, under one script.
  do
    let
      run grouping = do
        aIns <- Ref.new ([] :: Array { s :: Int })
        bIns <- Ref.new ([] :: Array { s :: Int })
        cIns <- Ref.new ([] :: Array { s :: Int })
        aProp <- Ref.new Nothing
        bProp <- Ref.new Nothing
        cProp <- Ref.new Nothing
        outs <- Ref.new ([] :: Array { a :: Int, b :: String, c :: Boolean })
        m <- handles (grouping (probeIO aIns aProp :: PUI Bare { s :: Int } { a :: Int }) (probeIO bIns bProp :: PUI Bare { s :: Int } { b :: String }) (probeIO cIns cProp :: PUI Bare { s :: Int } { c :: Boolean }))
        m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
        m.toUser { s: 1 } *> m.toUser { s: 2 }
        fire cProp { c: true } *> fire aProp { a: 1 } *> fire bProp { b: "x" } *> fire aProp { a: 2 } *> fire cProp { c: false }
        as <- Ref.read aIns
        bs <- Ref.read bIns
        cs <- Ref.read cIns
        os <- Ref.read outs
        pure { as, bs, cs, os }
    left <- run \a b c -> recordToRecord (recordToRecord a b) c
    right <- run \a b c -> recordToRecord a (recordToRecord b c)
    assertEqual "}{ associativity: operands fed alike and the gated output agrees" left right
    assertEqual "}{ associativity: the script reached every operand and gated correctly"
      { as: [ { s: 1 }, { s: 2 } ], bs: [ { s: 1 }, { s: 2 } ], cs: [ { s: 1 }, { s: 2 } ]
      , os: [ { a: 1, b: "x", c: true }, { a: 2, b: "x", c: true }, { a: 2, b: "x", c: false } ] } left

  -- == The container action (Data.Profunctor.Keyed.Acting): the Array case of ==
  -- == p a b -> p (F a) (F b), keyed. Laws from the module header. ==

  -- empty: fed [], emits [] — the inhabited nullary of μx. 1 + a×x. And only
  -- on feed: registration alone announces nothing ([] is not the only Array b).
  do
    builds <- Ref.new 0
    roster <- Ref.new ([] :: Array (ElemHandle { k :: String, v :: Int } { txt :: String }))
    outs <- Ref.new ([] :: Array (Array { k :: String, txt :: String }))
    m <- handles (acted @"k" (unsafeCoerce (elemProbe builds roster) :: PUI Bare { k :: String, v :: Int } { k :: String, txt :: String }))
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    Ref.read outs >>= assertEqual "acted: registration announces nothing" []
    m.toUser []
    Ref.read outs >>= assertEqual "acted: fed [] emits []" [ [] ]

  -- singleton retraction: fed [a], behaves as the element fed a; an element
  -- emission b emits [b].
  do
    builds <- Ref.new 0
    roster <- Ref.new ([] :: Array (ElemHandle { k :: String, v :: Int } { txt :: String }))
    outs <- Ref.new ([] :: Array (Array { k :: String, txt :: String }))
    m <- handles (acted @"k" (unsafeCoerce (elemProbe builds roster) :: PUI Bare { k :: String, v :: Int } { k :: String, txt :: String }))
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser [ { k: "a", v: 1 } ]
    enrolled <- Ref.read roster
    for_ (enrolled !! 0) \h -> Ref.read h.ins >>= assertEqual "acted/singleton: element fed its value" [ { k: "a", v: 1 } ]
    Ref.read outs >>= assertEqual "acted/singleton: withheld before the element speaks" []
    fireElem roster 0 { txt: "b" }
    Ref.read outs >>= assertEqual "acted/singleton: emission emits the keyed row — key from the input, unforgeable" [ [ { k: "a", txt: "b" } ] ]

  -- gather gate: withheld until every element has spoken; thereafter any
  -- element emission re-emits the whole array from retained last outputs.
  do
    builds <- Ref.new 0
    roster <- Ref.new ([] :: Array (ElemHandle { k :: String, v :: Int } { txt :: String }))
    outs <- Ref.new ([] :: Array (Array { k :: String, txt :: String }))
    m <- handles (acted @"k" (unsafeCoerce (elemProbe builds roster) :: PUI Bare { k :: String, v :: Int } { k :: String, txt :: String }))
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser [ { k: "a", v: 1 }, { k: "b", v: 2 } ]
    fireElem roster 0 { txt: "x" }
    Ref.read outs >>= assertEqual "acted/gate: withheld until every element spoke" []
    fireElem roster 1 { txt: "y" }
    Ref.read outs >>= assertEqual "acted/gate: completes on the last voice" [ [ { k: "a", txt: "x" }, { k: "b", txt: "y" } ] ]
    fireElem roster 0 { txt: "x2" }
    Ref.read outs >>= assertEqual "acted/gate: retain-last re-emits the whole array" [ [ { k: "a", txt: "x" }, { k: "b", txt: "y" } ], [ { k: "a", txt: "x2" }, { k: "b", txt: "y" } ] ]

  -- identity follows key: re-feeding survivors builds nothing new; permuting
  -- keys reorders the gathered output without rebuilding; dropping a key
  -- keeps the survivors' instances and re-gathers immediately.
  do
    builds <- Ref.new 0
    roster <- Ref.new ([] :: Array (ElemHandle { k :: String, v :: Int } { txt :: String }))
    outs <- Ref.new ([] :: Array (Array { k :: String, txt :: String }))
    m <- handles (acted @"k" (unsafeCoerce (elemProbe builds roster) :: PUI Bare { k :: String, v :: Int } { k :: String, txt :: String }))
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser [ { k: "a", v: 1 }, { k: "b", v: 2 } ]
    Ref.read builds >>= assertEqual "acted/keys: two entrants built" 2
    fireElem roster 0 { txt: "x" }
    fireElem roster 1 { txt: "y" }
    m.toUser [ { k: "a", v: 10 }, { k: "b", v: 20 } ]
    Ref.read builds >>= assertEqual "acted/keys: survivors re-fed, nothing rebuilt" 2
    enrolled <- Ref.read roster
    for_ (enrolled !! 0) \h -> Ref.read h.ins >>= assertEqual "acted/keys: survivor re-fed in place" [ { k: "a", v: 1 }, { k: "a", v: 10 } ]
    m.toUser [ { k: "b", v: 21 }, { k: "a", v: 11 } ]
    Ref.read builds >>= assertEqual "acted/keys: permutation rebuilds nothing" 2
    Ref.read outs >>= \os -> assertEqual "acted/keys: output order follows the fed key order" (Just [ { k: "b", txt: "y" }, { k: "a", txt: "x" } ]) (os !! (length os - 1))
    m.toUser [ { k: "a", v: 12 } ]
    Ref.read builds >>= assertEqual "acted/keys: dropping a key rebuilds nothing" 2
    Ref.read outs >>= \os -> assertEqual "acted/keys: after drop, gathers the survivor" (Just [ { k: "a", txt: "x" } ]) (os !! (length os - 1))

  -- gathered / gatheredOf (the }[ member): silent on empty, forwards each
  -- element emission as it happens — ungated.
  do
    builds <- Ref.new 0
    roster <- Ref.new ([] :: Array (ElemHandle { k :: String, v :: Int } [ z :: String ]))
    outs <- Ref.new ([] :: Array [ z :: { at :: String, rows :: Array { k :: String, v :: Int } } ])
    m <- handles (gatheredOf @"k" @"at" _.rows (elemProbe builds roster))
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser { rows: [] }
    Ref.read outs >>= assertEqual "gatheredOf: silent on empty" []
    m.toUser { rows: [ { k: "a", v: 1 }, { k: "b", v: 2 } ] }
    fireElem roster 0 (.z "z")
    Ref.read outs >>= assertEqual "gatheredOf: forwards immediately, the element's payload nested in the row fed"
      [ .z { at: "z", rows: [ { k: "a", v: 1 }, { k: "b", v: 2 } ] } ]
  do
    builds <- Ref.new 0
    roster <- Ref.new ([] :: Array (ElemHandle { k :: String, v :: Int } [ z :: String ]))
    outs <- Ref.new ([] :: Array [ z :: String ])
    m <- handles (gathered @"k" (elemProbe builds roster))
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser [ { k: "a", v: 1 } ]
    Ref.read outs >>= assertEqual "gathered/singleton: a feed fires nothing" []
    fireElem roster 0 (.z "z")
    Ref.read outs >>= assertEqual "gathered/singleton: behaves as the element" [ .z "z" ]
    m.toUser [ { k: "a", v: 2 } ]
    Ref.read builds >>= assertEqual "gathered: a surviving key is re-fed, not rebuilt" 1

  -- actedOf (the list of displays) is `first` around `acted` with the
  -- gathered output dropped: the elements are fed their rows, their
  -- emissions stay inside, and the list emits the row it was fed once
  -- the elements answered — once per feed over displays, which answer
  -- every feed, the empty array included; an element emitting outside a
  -- feed re-emits the fed row (the record merge's retained `identity`), a repetition.
  do
    builds <- Ref.new 0
    roster <- Ref.new ([] :: Array (ElemHandle { k :: String, v :: Int } { k :: String, v :: Int }))
    outs <- Ref.new ([] :: Array { rows :: Array { k :: String, v :: Int } })
    m <- handles (actedOf @"k" _.rows (displayProbe builds roster))
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser { rows: [] }
    Ref.read outs >>= assertEqual "actedOf: the fed row passes, empty array included" [ { rows: [] } ]
    m.toUser { rows: [ { k: "a", v: 1 }, { k: "b", v: 2 } ] }
    Ref.read builds >>= assertEqual "actedOf: one element per key" 2
    fireElem roster 0 { k: "a", v: 99 }
    Ref.read outs >>= assertEqual "actedOf: an element's emission stays inside; the fed row is repeated"
      [ { rows: [] }, { rows: [ { k: "a", v: 1 }, { k: "b", v: 2 } ] }, { rows: [ { k: "a", v: 1 }, { k: "b", v: 2 } ] } ]

  -- actedWithin (the updatable selection) is the same lens over `acted`
  -- with the setter that lands rows by key: the elements are the rows
  -- `select` picks from the stored array, and an emission replaces, in the
  -- stored array, the row of its key and nothing else. Identity: rows
  -- written back unchanged are the row fed. The key is the fed one, unforgeable.
  do
    builds <- Ref.new 0
    roster <- Ref.new ([] :: Array (ElemHandle { k :: String, v :: Int } { k :: String, v :: Int }))
    outs <- Ref.new ([] :: Array { note :: String, rows :: Array { k :: String, v :: Int } })
    let odd r = filter (\e -> e.v `mod` 2 == 1) r.rows
    m <- handles (actedWithin @"k" @"rows" odd (displayProbe builds roster))
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    let fed = { note: "n", rows: [ { k: "a", v: 1 }, { k: "b", v: 2 }, { k: "c", v: 3 } ] }
    m.toUser fed
    Ref.read builds >>= assertEqual "actedWithin: one element per selected row" 2
    enrolled <- Ref.read roster
    for_ (enrolled !! 1) \h -> Ref.read h.ins >>= assertEqual "actedWithin: an element is fed its stored row" [ { k: "c", v: 3 } ]
    Ref.read outs >>= assertEqual "actedWithin/identity: rows written back unchanged are the row fed, once" [ fed ]
    fireElem roster 1 { k: "forged", v: 31 }
    Ref.read outs >>= \os -> assertEqual "actedWithin/landing: an emission replaces the row of its key and nothing else"
      (Just { note: "n", rows: [ { k: "a", v: 1 }, { k: "b", v: 2 }, { k: "c", v: 31 } ] }) (last os)
    m.toUser { note: "n", rows: [ { k: "a", v: 1 }, { k: "b", v: 2 }, { k: "c", v: 4 } ] }
    Ref.read builds >>= assertEqual "actedWithin: a row that left the selection is no rebuild of the survivors" 2
    Ref.read outs >>= \os -> assertEqual "actedWithin: the row that left the selection keeps its stored value"
      (Just { note: "n", rows: [ { k: "a", v: 1 }, { k: "b", v: 2 }, { k: "c", v: 4 } ] }) (last os)
    m.toUser { note: "n", rows: [ { k: "b", v: 2 } ] }
    Ref.read outs >>= \os -> assertEqual "actedWithin: an empty selection passes the row fed"
      (Just { note: "n", rows: [ { k: "b", v: 2 } ] }) (last os)

  -- agreement: the whole array selected is the array stored —
  -- `actedWithin @l @t (get t) ≈ actedAt @l @t`.
  do
    let
      run lifted = do
        builds <- Ref.new 0
        roster <- Ref.new ([] :: Array (ElemHandle { k :: String, v :: Int } { k :: String, v :: Int }))
        outs <- Ref.new ([] :: Array { note :: String, rows :: Array { k :: String, v :: Int } })
        m <- handles (lifted (displayProbe builds roster))
        m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
        m.toUser { note: "n", rows: [ { k: "a", v: 1 }, { k: "b", v: 2 } ] }
        fireElem roster 0 { k: "a", v: 10 }
        m.toUser { note: "m", rows: [ { k: "b", v: 2 }, { k: "a", v: 10 } ] }
        fireElem roster 1 { k: "b", v: 20 }
        Ref.read outs
    whole <- run (actedWithin @"k" @"rows" _.rows)
    stored <- run (actedAt @"k" @"rows")
    assertEqual "actedWithin/agreement: over the whole stored array it is actedAt" stored whole

  -- == The +-input members — one entity at a time, identity read off the ==
  -- == entity's own key field, as the ×-members read it off each row.    ==

  -- dispatched (][): an unknown key instantiates (a new runtime case), a
  -- known key re-feeds exactly its instance, and emissions leave with the
  -- key they were fed under.
  do
    builds <- Ref.new 0
    roster <- Ref.new ([] :: Array (ElemHandle { k :: String, v :: Int } { k :: String, txt :: String }))
    outs <- Ref.new ([] :: Array { k :: String, txt :: String })
    m <- handles (dispatched @"k" (unsafeCoerce (elemProbe builds roster) :: PUI Bare { k :: String, v :: Int } { k :: String, txt :: String }))
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser { k: "a", v: 1 }
    Ref.read builds >>= assertEqual "dispatched: first case instantiates" 1
    m.toUser { k: "b", v: 2 }
    Ref.read builds >>= assertEqual "dispatched: second case instantiates" 2
    m.toUser { k: "a", v: 3 }
    Ref.read builds >>= assertEqual "dispatched: a known key re-feeds, no rebuild" 2
    enrolled <- Ref.read roster
    for_ (enrolled !! 0) \h -> Ref.read h.ins >>= assertEqual "dispatched: targeted feeds reach exactly their case" [ { k: "a", v: 1 }, { k: "a", v: 3 } ]
    for_ (enrolled !! 1) \h -> Ref.read h.ins >>= assertEqual "dispatched: the other case untouched" [ { k: "b", v: 2 } ]
    fireElem roster 1 { k: "forged", txt: "hello" }
    Ref.read outs >>= assertEqual "dispatched: emissions leave under the key they were fed, unforgeable" [ { k: "b", txt: "hello" } ]

  -- accumulated (]{): the keyed Mealy — grows per new key, updates per
  -- known key, emits the whole array once per entity over elements that
  -- answer their feed (the }{ law); element emissions fold back into their
  -- slot; order is first appearance.
  do
    builds <- Ref.new 0
    roster <- Ref.new ([] :: Array (ElemHandle { k :: String, v :: Int } { k :: String, v :: Int }))
    outs <- Ref.new ([] :: Array (Array { k :: String, v :: Int }))
    m <- handles (accumulated @"k" (displayProbe builds roster))
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser { k: "a", v: 1 }
    Ref.read outs >>= assertEqual "accumulated: first case emits the singleton immediately" [ [ { k: "a", v: 1 } ] ]
    m.toUser { k: "b", v: 2 }
    Ref.read outs >>= assertEqual "accumulated: a new key grows the array in first-appearance order" [ [ { k: "a", v: 1 } ], [ { k: "a", v: 1 }, { k: "b", v: 2 } ] ]
    m.toUser { k: "a", v: 10 }
    Ref.read outs >>= assertEqual "accumulated: a known key updated its slot in place" [ [ { k: "a", v: 1 } ], [ { k: "a", v: 1 }, { k: "b", v: 2 } ], [ { k: "a", v: 10 }, { k: "b", v: 2 } ] ]
    Ref.read builds >>= assertEqual "accumulated: two keys, two instances" 2
    fireElem roster 1 { k: "forged", v: 20 }
    Ref.read outs >>= \os -> assertEqual "accumulated: an element emission folds into its slot, key re-set" (Just [ { k: "a", v: 10 }, { k: "b", v: 20 } ]) (os !! (length os - 1))
  do
    builds <- Ref.new 0
    roster <- Ref.new ([] :: Array (ElemHandle { k :: String, v :: Int } { k :: String, v :: Int }))
    outs <- Ref.new ([] :: Array (Array { k :: String, v :: Int }))
    m <- handles (accumulatedOn @"k" @"c" @"rows" (displayProbe builds roster) :: PUI Bare [ c :: { k :: String, v :: Int } ] { rows :: Array { k :: String, v :: Int } })
    m.fromUser \o -> Ref.modify_ (_ <> [ o.rows ]) outs
    m.toUser (.c { k: "a", v: 1 })
    m.toUser (.c { k: "b", v: 2 })
    Ref.read outs >>= assertEqual "accumulatedOn: an item arrives as its case, the array leaves as its field" [ [ { k: "a", v: 1 } ], [ { k: "a", v: 1 }, { k: "b", v: 2 } ] ]
  -- dispatchedOn (][), the member at rows: an item arrives as its case and
  -- leaves as that case, one item per key; every other case passes.
  do
    builds <- Ref.new 0
    roster <- Ref.new ([] :: Array (ElemHandle { k :: String, v :: Int } { k :: String, v :: Int }))
    outs <- Ref.new ([] :: Array String)
    m <- handles (dispatchedOn @"k" @"c" (displayProbe builds roster) :: PUI Bare [ c :: { k :: String, v :: Int }, other :: Int ] [ c :: { k :: String, v :: Int }, other :: Int ])
    m.fromUser \o -> Ref.modify_ (_ <> [ match { c: \r -> r.k <> show r.v, other: \n -> "other " <> show n } o ]) outs
    m.toUser (.c { k: "a", v: 1 })
    m.toUser (.other 7)
    m.toUser (.c { k: "b", v: 2 })
    m.toUser (.c { k: "a", v: 3 })
    Ref.read outs >>= assertEqual "dispatchedOn: each item leaves as its case, another case passes" [ "a1", "other 7", "b2", "a3" ]
    Ref.read builds >>= assertEqual "dispatchedOn: one item per key, a known key re-fed" 2
  -- The two members fed one item at a time, over a function: the item is
  -- read off whatever is fed, whichever case it is. The diagonal one,
  -- `dispatchedOf`, has nowhere to write back to and passes what it was
  -- fed, as `actedOf` does; the mixed one, `accumulatedOf`, emits the
  -- array as its field, as its form at rows does.
  do
    let
      itemOf :: [ c :: { k :: String, v :: Int }, d :: Int ] -> { k :: String, v :: Int }
      itemOf = match { c: identity, d: \n -> { k: "d", v: n } }
      told = match { c: \r -> "c " <> r.k <> show r.v, d: \n -> "d " <> show n }
    builds <- Ref.new 0
    roster <- Ref.new ([] :: Array (ElemHandle { k :: String, v :: Int } { k :: String, v :: Int }))
    passed <- Ref.new ([] :: Array String)
    m <- handles (dispatchedOf @"k" itemOf (displayProbe builds roster))
    m.fromUser \o -> Ref.modify_ (_ <> [ told o ]) passed
    m.toUser (.c { k: "a", v: 1 })
    m.toUser (.d 4)
    m.toUser (.c { k: "a", v: 5 })
    Ref.read passed >>= assertEqual "dispatchedOf: what was fed passes on, once per feed" [ "c a1", "d 4", "c a5" ]
    Ref.read builds >>= assertEqual "dispatchedOf: one item per key the function gives" 2
    enrolled <- Ref.read roster
    for_ (enrolled !! 0) \h -> Ref.read h.ins >>= assertEqual "dispatchedOf: an item is fed what the function read" [ { k: "a", v: 1 }, { k: "a", v: 5 } ]
    for_ (enrolled !! 1) \h -> Ref.read h.ins >>= assertEqual "dispatchedOf: whichever case it came as" [ { k: "d", v: 4 } ]
    builds' <- Ref.new 0
    roster' <- Ref.new ([] :: Array (ElemHandle { k :: String, v :: Int } { k :: String, v :: Int }))
    boards <- Ref.new ([] :: Array (Array Int))
    n <- handles (accumulatedOf @"k" @"rows" itemOf (displayProbe builds' roster') :: PUI Bare [ c :: { k :: String, v :: Int }, d :: Int ] { rows :: Array { k :: String, v :: Int } })
    n.fromUser \o -> Ref.modify_ (_ <> [ map _.v o.rows ]) boards
    n.toUser (.c { k: "a", v: 1 })
    n.toUser (.d 4)
    n.toUser (.c { k: "a", v: 5 })
    Ref.read boards >>= assertEqual "accumulatedOf: the array of what the function read, as its field" [ [ 1 ], [ 1, 4 ], [ 5, 4 ] ]
  -- A collection fed one item at a time fails by name inside `looped`
  -- (guardrails L14): it keeps what it was fed, beside the state the loop
  -- holds. Outside the loop it says nothing, and neither do the
  -- collections fed the whole array, which follow the state.
  do
    warned <- Ref.new ([] :: Array String)
    setSink { trace: \_ _ -> pure unit, warn: \msg _ -> Ref.modify_ (_ <> [ String.take 11 msg ]) warned }
    let
      item :: PUI Bare { k :: String, v :: Int } { k :: String, v :: Int }
      item = identity
      built :: forall i o. PUI Bare i o -> Effect Unit
      built w = void (handles w)
    built (looped (dispatched @"k" item))
    built (looped (rmap (const { k: "a", v: 1 }) (accumulated @"k" item)))
    Ref.read warned >>= assertEqual "outside the loop: each case-fed collection built inside `looped` is named" [ "dispatched:", "accumulated" ]
    Ref.write [] warned
    built (dispatched @"k" item)
    built (accumulated @"k" item)
    built (looped (focusField @"rows" (acted @"k" item) :: PUI Bare { rows :: Array { k :: String, v :: Int } } { rows :: Array { k :: String, v :: Int } }))
    built (looped (rmap (match { c: \r -> { rows: r.rows } }) (gatheredAt @"k" @"rows" @"row" (rmap (inj (Proxy :: Proxy "c")) item :: PUI Bare { k :: String, v :: Int } [ c :: { k :: String, v :: Int } ])) :: PUI Bare { rows :: Array { k :: String, v :: Int } } { rows :: Array { k :: String, v :: Int } }))
    Ref.read warned >>= assertEqual "outside the loop: nothing is said outside it, nor of the collections fed the whole array" []
    setSink { trace: \_ _ -> pure unit, warn: \_ _ -> pure unit }

  -- The two members fed a case are operands of their shapes' merges, as
  -- any component of those shapes is: `dispatchedOn` of the `][` merge,
  -- beside another transaction, and `accumulatedOn` of the `]{` merge,
  -- beside another conclusion of the same row.
  do
    builds <- Ref.new 0
    roster <- Ref.new ([] :: Array (ElemHandle { k :: String, v :: Int } { k :: String, v :: Int }))
    outs <- Ref.new ([] :: Array (Array Int))
    let
      doubled :: PUI Bare [ d :: Int ] [ c :: { k :: String, v :: Int } ]
      doubled = dimap (match { d: identity }) (\n -> inj (Proxy :: Proxy "c") { k: "d", v: n * 2 }) identity
      cleared :: PUI Bare [ reset :: {} ] { rows :: Array { k :: String, v :: Int } }
      cleared = dimap (match { reset: \{} -> { rows: [] } }) identity identity
      transactions :: PUI Bare [ c :: { k :: String, v :: Int }, d :: Int ] [ c :: { k :: String, v :: Int } ]
      transactions = variantToVariant (dispatchedOn @"k" @"c" (displayProbe builds roster)) doubled
      conclusions :: PUI Bare [ c :: { k :: String, v :: Int }, reset :: {} ] { rows :: Array { k :: String, v :: Int } }
      conclusions = variantToRecord (accumulatedOn @"k" @"c" @"rows" identity) cleared
    m <- handles (lcmap (match { c: inj (Proxy :: Proxy "c"), d: inj (Proxy :: Proxy "d") }) transactions >>> lcmap expand conclusions :: PUI Bare [ c :: { k :: String, v :: Int }, d :: Int ] { rows :: Array { k :: String, v :: Int } })
    m.fromUser \o -> Ref.modify_ (_ <> [ map _.v o.rows ]) outs
    m.toUser (.c { k: "a", v: 1 })
    m.toUser (.d 4)
    m.toUser (.c { k: "a", v: 5 })
    Ref.read outs >>= assertEqual "keyed operands of the ][ and ]{ merges: dispatched beside a transaction, accumulated beside a conclusion"
      [ [ 1 ], [ 1, 8 ], [ 5, 8 ] ]
  -- accumulated over an element that does not answer its feed: the gather
  -- gate withholds the vector until every key's element has spoken, and the
  -- element's output row is its own (no `p a a`).
  do
    builds <- Ref.new 0
    roster <- Ref.new ([] :: Array (ElemHandle { k :: String, v :: Int } { k :: String, txt :: String }))
    outs <- Ref.new ([] :: Array (Array { k :: String, txt :: String }))
    m <- handles (accumulated @"k" (elemProbe builds roster))
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser { k: "a", v: 1 }
    m.toUser { k: "b", v: 2 }
    Ref.read outs >>= assertEqual "accumulated: withheld while no element has spoken" []
    fireElem roster 0 { k: "a", txt: "one" }
    Ref.read outs >>= assertEqual "accumulated: withheld while one key is unheard" []
    fireElem roster 1 { k: "forged", txt: "two" }
    Ref.read outs >>= assertEqual "accumulated: emitted whole once every key has spoken, key re-set"
      [ [ { k: "a", txt: "one" }, { k: "b", txt: "two" } ] ]
    m.toUser { k: "a", v: 3 }
    Ref.read outs >>= assertEqual "accumulated: a known key re-fed re-emits from retained slots"
      [ [ { k: "a", txt: "one" }, { k: "b", txt: "two" } ], [ { k: "a", txt: "one" }, { k: "b", txt: "two" } ] ]

  -- == The seeded retraction laws: the                                  ==
  -- == raw ×-side composites deadlock — each gate waits on the other — so ==
  -- == the trace-quartet retractions are stated and tested seeded. Only ==
  -- == Cochoice's `unleft (left g) = g` holds raw (tested above). ==

  -- The seeded × retraction: for a record-side citizen g (echoes each feed —
  -- the protocol), tying first's channel around a seeded chain is g behind a
  -- seeded `identity`: unfirst (seeded (Tuple a0 c0) >>> first g) ≈ seeded a0 >>> g.
  do
    insL <- Ref.new ([] :: Array Int)
    lProp <- Ref.new Nothing
    outsL <- Ref.new ([] :: Array String)
    l <- handles (unfirst (seeded (Tuple 0 true) >>> firstBeside (echoProbe show insL lProp)))
    l.fromUser \o -> Ref.modify_ (_ <> [ o ]) outsL
    insR <- Ref.new ([] :: Array Int)
    rProp <- Ref.new Nothing
    outsR <- Ref.new ([] :: Array String)
    r <- handles (seeded 0 >>> echoProbe show insR rProp)
    r.fromUser \o -> Ref.modify_ (_ <> [ o ]) outsR
    l.toUser 1 *> r.toUser 1
    fire lProp "manual" *> fire rProp "manual"
    Ref.read insR >>= \expected -> Ref.read insL >>= assertEqual "seeded × retraction: g fed alike" expected
    Ref.read outsR >>= \expected -> Ref.read outsL >>= assertEqual "seeded × retraction: boundary emits alike" expected
    Ref.read insL >>= assertEqual "seeded × retraction: seed then input reached g" [ 0, 1 ]
    Ref.read outsL >>= assertEqual "seeded × retraction: echoes and fires pass" [ "0", "1", "manual" ]

  -- Why seeded: the raw composite unfirst (first g) is dead — unfirst's input
  -- gate waits on an emission first's own gate withholds until fed.
  do
    ins <- Ref.new ([] :: Array Int)
    gProp <- Ref.new Nothing
    outs <- Ref.new ([] :: Array String)
    m <- handles (unfirst (firstBeside (probeIO ins gProp :: PUI Bare Int String) :: PUI Bare (Tuple Int Boolean) (Tuple String Boolean)))
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser 1
    fire gProp "x"
    Ref.read ins >>= assertEqual "raw unfirst∘first: inputs never reach g" []
    Ref.read outs >>= assertEqual "raw unfirst∘first: emissions never leave" []

  -- The seeded }[ retraction: coresolve (resolve g >>> seeded (Right c0)) ≈ g
  -- — exact: the loop answered within a feed is that feed's own state, kept.
  do
    insL <- Ref.new ([] :: Array Int)
    lProp <- Ref.new Nothing
    outsL <- Ref.new ([] :: Array String)
    l <- handles (coresolve (resolve (probeIO insL lProp :: PUI Bare Int String) >>> seeded (Right true)))
    l.fromUser \o -> Ref.modify_ (_ <> [ o ]) outsL
    insR <- Ref.new ([] :: Array Int)
    rProp <- Ref.new Nothing
    outsR <- Ref.new ([] :: Array String)
    r <- handles (probeIO insR rProp :: PUI Bare Int String)
    r.fromUser \o -> Ref.modify_ (_ <> [ o ]) outsR
    l.toUser 1 *> r.toUser 1
    fire lProp "out" *> fire rProp "out"
    l.toUser 2 *> r.toUser 2
    fire lProp "again" *> fire rProp "again"
    Ref.read insR >>= \expected -> Ref.read insL >>= assertEqual "seeded }[ retraction: g fed alike" expected
    Ref.read outsR >>= \expected -> Ref.read outsL >>= assertEqual "seeded }[ retraction: boundary emits alike" expected
    Ref.read insL >>= assertEqual "seeded }[ retraction: the script reached g" [ 1, 2 ]

  -- The seeded ]{ retraction: coretain (seeded (Right c0) >>> retain g) ≈ g
  -- (no echo needed — the seed primes retain's gate at registration).
  do
    insL <- Ref.new ([] :: Array Int)
    lProp <- Ref.new Nothing
    outsL <- Ref.new ([] :: Array String)
    l <- handles (coretain (seeded (Right true) >>> retain (probeIO insL lProp :: PUI Bare Int String)))
    l.fromUser \o -> Ref.modify_ (_ <> [ o ]) outsL
    insR <- Ref.new ([] :: Array Int)
    rProp <- Ref.new Nothing
    outsR <- Ref.new ([] :: Array String)
    r <- handles (probeIO insR rProp :: PUI Bare Int String)
    r.fromUser \o -> Ref.modify_ (_ <> [ o ]) outsR
    l.toUser 1 *> r.toUser 1
    fire lProp "out" *> fire rProp "out"
    l.toUser 2 *> r.toUser 2
    Ref.read insR >>= \expected -> Ref.read insL >>= assertEqual "seeded ]{ retraction: g fed alike" expected
    Ref.read outsR >>= \expected -> Ref.read outsL >>= assertEqual "seeded ]{ retraction: boundary emits alike" expected
    Ref.read insL >>= assertEqual "seeded ]{ retraction: the script reached g" [ 1, 2 ]

  -- Retaining pairs an emission with the state last resumed: each half
  -- is withheld until the other has been heard from, the first emission
  -- remembered; a resume after an emission emits it with the new
  -- state, and each emission leaves with the state last resumed.
  do
    ins <- Ref.new ([] :: Array Int)
    gProp <- Ref.new Nothing
    outs <- Ref.new ([] :: Array (Tuple String Boolean))
    m <- handles (retain (probeIO ins gProp :: PUI Bare Int String))
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser (Left 1)
    fire gProp "early"
    Ref.read outs >>= assertEqual "retain: an emission before any state is withheld" []
    m.toUser (Right true)
    Ref.read outs >>= assertEqual "retain: the first resume emits what was held" [ Tuple "early" true ]
    fire gProp "b"
    Ref.read outs >>= assertEqual "retain: each emission leaves with the state last resumed" [ Tuple "early" true, Tuple "b" true ]
    m.toUser (Right false)
    Ref.read outs >>= assertEqual "retain: a resume emits the last emission with the new state" [ Tuple "early" true, Tuple "b" true, Tuple "b" false ]
    Ref.read ins >>= assertEqual "retain: only a fresh input reaches the component" [ 1 ]

  -- The ]{ merge itself (`variantToRecord`): cases owned in, the row
  -- shared out. A case fed reaches the one operand owning its case,
  -- and each emission is the whole row, passed as it is: nothing is
  -- withheld and nothing is remembered.
  do
    insA <- Ref.new ([] :: Array Int)
    insB <- Ref.new ([] :: Array String)
    propA <- Ref.new Nothing
    propB <- Ref.new Nothing
    outs <- Ref.new ([] :: Array { x :: Int, y :: String })
    m <- handles (variantToRecord (atCase @"a" (probeIO insA propA) :: PUI Bare [ a :: Int ] { x :: Int, y :: String }) (atCase @"b" (probeIO insB propB) :: PUI Bare [ b :: String ] { x :: Int, y :: String }))
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser (inj (Proxy @"a") 1)
    m.toUser (inj (Proxy @"b") "one")
    Ref.read insA >>= assertEqual "variantToRecord/dispatch: the first operand is fed its case only" [ 1 ]
    Ref.read insB >>= assertEqual "variantToRecord/dispatch: the second operand is fed its case only" [ "one" ]
    Ref.read outs >>= assertEqual "variantToRecord: a feed emits nothing" []
    fire propA { x: 10, y: "a" }
    Ref.read outs >>= assertEqual "variantToRecord: an emission leaves at once, whole" [ { x: 10, y: "a" } ]
    fire propB { x: 0, y: "p" }
    Ref.read outs >>= assertEqual "variantToRecord: the other operand's emission replaces the row" [ { x: 10, y: "a" }, { x: 0, y: "p" } ]

  -- Why seeded, the ]{ raw half: coretain (retain g) passes feeds but
  -- retain's gate withholds every emission — the resume only emissions could
  -- trigger never arrives.
  do
    ins <- Ref.new ([] :: Array Int)
    gProp <- Ref.new Nothing
    outs <- Ref.new ([] :: Array String)
    m <- handles (coretain (retain (probeIO ins gProp :: PUI Bare Int String) :: PUI Bare (Either Int Boolean) (Tuple String Boolean)))
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser 1
    fire gProp "x"
    Ref.read ins >>= assertEqual "raw coretain∘retain: feeds pass" [ 1 ]
    Ref.read outs >>= assertEqual "raw coretain∘retain: emissions never leave" []

  -- And the }[ raw half: coresolve (resolve g) is input-dead — coresolve's
  -- gate needs a Right that resolve gives only to a feed. (The seeded form
  -- is the }[ retraction, above.)
  do
    ins <- Ref.new ([] :: Array Int)
    gProp <- Ref.new Nothing
    outs <- Ref.new ([] :: Array String)
    m <- handles (coresolve (resolve (probeIO ins gProp :: PUI Bare Int String) :: PUI Bare (Tuple Int Boolean) (Either String Boolean)))
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser 1
    Ref.read ins >>= assertEqual "raw coresolve∘resolve: inputs never reach g" []

  -- == `PUI.looped`'s laws: yanking, conjugation ==
  -- == (the corrected dinaturality), idempotence — and the counterexample ==
  -- == that corrected it. ==

  -- yanking: looped identity = identity.
  do
    outs <- Ref.new ([] :: Array { n :: Int })
    m <- handles (looped (identity :: PUI Bare { n :: Int } { n :: Int }))
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser { n: 3 } *> m.toUser { n: 4 }
    Ref.read outs >>= assertEqual "looped yanking: looped identity = identity" [ { n: 3 }, { n: 4 } ]

  -- conjugation: looped (dimap f f⁻¹ g) = dimap f f⁻¹ (looped g) for an
  -- inverse pair (f, f⁻¹). The fired emission is computed from what g
  -- retained (its last feed), exhibiting the law's content.
  do
    let
      inc r = { n: r.n + 1 }
      dec r = { n: r.n - 1 }
      run w = do
        ins <- Ref.new ([] :: Array { n :: Int })
        gProp <- Ref.new Nothing
        outs <- Ref.new ([] :: Array { n :: Int })
        m <- handles (w ins gProp)
        m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
        m.toUser { n: 0 }
        Ref.read ins >>= \is -> for_ (last is) \v -> fire gProp { n: v.n * 10 }
        Ref.read ins >>= \is -> for_ (last is) \v -> fire gProp { n: v.n * 10 }
        is <- Ref.read ins
        os <- Ref.read outs
        pure { is, os }
    conjIn <- run \ins gProp -> looped (dimap inc dec (probeIO ins gProp))
    conjOut <- run \ins gProp -> dimap inc dec (looped (probeIO ins gProp))
    assertEqual "looped conjugation: g fed alike" conjOut.is conjIn.is
    assertEqual "looped conjugation: boundary emits alike" conjOut.os conjIn.os
    assertEqual "looped conjugation: the script's streams"
      { is: [ { n: 1 }, { n: 10 }, { n: 100 } ], os: [ { n: 9 }, { n: 99 } ] } conjIn
    -- the pre-correction form (`dimap f f`, both positions the same iso)
    -- diverges: the loop path composes f ∘ f
    sameIn <- run \ins gProp -> looped (dimap inc inc (probeIO ins gProp))
    sameOut <- run \ins gProp -> dimap inc inc (looped (probeIO ins gProp))
    assertEqual "looped `dimap f f` counterexample: the loop-inside side" [ { n: 11 }, { n: 121 } ] sameIn.os
    assertEqual "looped `dimap f f` counterexample: the loop-outside side differs" [ { n: 11 }, { n: 101 } ] sameOut.os

  -- idempotence: looped (looped g) ≈ looped g — equal boundary emissions;
  -- nesting only duplicates inner feeds, the quotient feed-idempotence
  -- licenses.
  do
    let
      run w = do
        ins <- Ref.new ([] :: Array { n :: Int })
        gProp <- Ref.new Nothing
        outs <- Ref.new ([] :: Array { n :: Int })
        m <- handles (w ins gProp)
        m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
        m.toUser { n: 5 }
        fire gProp { n: 7 }
        is <- Ref.read ins
        os <- Ref.read outs
        pure { is, os }
    single <- run \ins gProp -> looped (probeIO ins gProp)
    double <- run \ins gProp -> looped (looped (probeIO ins gProp))
    assertEqual "looped idempotence: boundary emits alike" single.os double.os
    assertEqual "looped idempotence: feeds agree up to consecutive duplication"
      (dedupConsecutive single.is) (dedupConsecutive double.is)
    assertEqual "looped idempotence: nesting duplicates the re-feed — what feed-idempotence absorbs"
      [ { n: 5 }, { n: 7 }, { n: 7 } ] double.is

  -- == Named deviations: the strength law holds only as primed ==
  -- == equivalence, and the gated merges break interchange — ==
  -- == one-directionally. ==

  -- The merge beside `identity` against the bare operand: `rmap _.s
  -- (recordToRecord w identity)` and `rmap _.s w` — the gated side DROPS a
  -- pre-feed emission (a permanent prefix difference, not a delay); the
  -- residuals after priming agree.
  do
    lProp <- Ref.new Nothing
    outsL <- Ref.new ([] :: Array String)
    l <- handles (rmap _.s (probe lProp :: PUI Bare { n :: Int } { s :: String }))
    l.fromUser \o -> Ref.modify_ (_ <> [ o ]) outsL
    rProp <- Ref.new Nothing
    outsR <- Ref.new ([] :: Array String)
    r <- handles (rmap _.s (recordToRecord (probe rProp :: PUI Bare { n :: Int } { s :: String }) identity))
    r.fromUser \o -> Ref.modify_ (_ <> [ o ]) outsR
    fire lProp { s: "early" } *> fire rProp { s: "early" }
    Ref.read outsL >>= assertEqual "merge deviation: the bare operand passes the pre-feed emission" [ "early" ]
    Ref.read outsR >>= assertEqual "merge deviation: the gated side drops it — a prefix, not a delay" []
    l.toUser { n: 1 } *> r.toUser { n: 1 }
    fire lProp { s: "b" } *> fire rProp { s: "b" }
    Ref.read outsL >>= assertEqual "merge deviation: primed residuals agree (ungated side)" [ "early", "b" ]
    Ref.read outsR >>= assertEqual "merge deviation: primed residuals agree (gated side)" [ "b" ]

  -- Interchange: (f ⊗ g) >>> (h ⊗ k) vs (f >>> h) ⊗ (g >>> k) — the
  -- merged-first side synchronizes at the middle gate, so it fails on the
  -- nose and holds as refinement: its components' feeds are the withheld tail of
  -- the free side's, and once every operand has spoken the sides agree.
  do
    let
      run grouping = do
        fIns <- Ref.new ([] :: Array { s :: Int })
        fProp <- Ref.new Nothing
        gIns <- Ref.new ([] :: Array { s :: Int })
        gProp <- Ref.new Nothing
        hIns <- Ref.new ([] :: Array { a :: Int })
        hProp <- Ref.new Nothing
        kIns <- Ref.new ([] :: Array { b :: Int })
        kProp <- Ref.new Nothing
        outs <- Ref.new ([] :: Array { c :: Int, d :: Int })
        m <- handles (grouping (probeIO fIns fProp :: PUI Bare { s :: Int } { a :: Int })
                              (probeIO gIns gProp :: PUI Bare { s :: Int } { b :: Int })
                              (probeIO hIns hProp :: PUI Bare { a :: Int } { c :: Int })
                              (probeIO kIns kProp :: PUI Bare { b :: Int } { d :: Int }))
        m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
        m.toUser { s: 1 }
        fire fProp { a: 10 }
        hMid <- Ref.read hIns
        fire gProp { b: 20 }
        fire hProp { c: 1 }
        fire kProp { d: 2 }
        hs <- Ref.read hIns
        os <- Ref.read outs
        pure { hMid, hs, os }
    -- equal-input merges feed h and k the whole middle row, so the synced
    -- side states the projection of that row onto each
    synced <- run \f g h k -> recordToRecord f g >>> recordToRecord (lcmap (\r -> { a: r.a }) h) (lcmap (\r -> { b: r.b }) k)
    free <- run \f g h k -> recordToRecord (f >>> h) (g >>> k)
    assertEqual "interchange: the middle gate withholds h's feed until g spoke" [] synced.hMid
    assertEqual "interchange: the free side feeds h immediately" [ { a: 10 } ] free.hMid
    assertEqual "interchange: once every operand spoke, h-feeds agree — refinement, not divergence" free.hs synced.hs
    assertEqual "interchange: boundary streams agree at the end of the script" free.os synced.os

  -- == Merge symmetry at }{ on owners that answer no feed. Symmetry and ==
  -- == associativity at the other shapes, and at }{ on owners that     ==
  -- == answer, run over every script in test/Exhaustive.purs.           ==

  -- }{ symmetry: operand order is not observable at the boundary.
  do
    let
      run wrapper = do
        p1Prop <- Ref.new Nothing
        p2Prop <- Ref.new Nothing
        outs <- Ref.new ([] :: Array { a :: Int, b :: String })
        m <- handles (wrapper (probe p1Prop :: PUI Bare { s :: Int } { a :: Int }) (probe p2Prop :: PUI Bare { s :: Int } { b :: String }))
        m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
        m.toUser { s: 1 }
        fire p1Prop { a: 1 } *> fire p2Prop { b: "x" } *> fire p1Prop { a: 2 }
        Ref.read outs
    ab <- run recordToRecord
    ba <- run \p1 p2 -> recordToRecord p2 p1
    assertEqual "}{ symmetry: boundary streams agree under either operand order" ab ba
    assertEqual "}{ symmetry: the script's stream" [ { a: 1, b: "x" }, { a: 2, b: "x" } ] ab

  -- == introduced: the derivation of init beside `identity`, then the       ==
  -- == editor under keepingEdits — first feed shown as init, an edit kept  ==
  -- == across a feed that repeats the init, a changed init shown.         ==
  do
    ins <- Ref.new ([] :: Array { n :: Int, x :: Int })
    propRef <- Ref.new Nothing
    outs <- Ref.new ([] :: Array { n :: Int, x :: Int })
    m <- handles (PUI.introduced @"n" (\r -> r.x * 10) (echoProbe identity ins propRef))
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser { x: 1 }
    fire propRef { n: 77, x: 1 }
    m.toUser { x: 1 }
    m.toUser { x: 2 }
    Ref.read ins >>= assertEqual "introduced: init, then the edit kept, then the changed init"
      [ { n: 10, x: 1 }, { n: 77, x: 1 }, { n: 20, x: 2 } ]
    Ref.read outs >>= assertEqual "introduced: the editor's emissions leave as they come"
      [ { n: 10, x: 1 }, { n: 77, x: 1 }, { n: 77, x: 1 }, { n: 20, x: 2 } ]

  -- == acknowledged: introduced's mirror — the leaf it follows beside     ==
  -- == `identity`, its case read off that leaf's closed row, then the     ==
  -- == exit into [], the silent component: the case shown and consumed,   ==
  -- == whatever the leaf emits, every other case passing. The exit        ==
  -- == that names a case is init's mirror: the case leaves as that one.   ==
  do
    shown <- Ref.new ([] :: Array { n :: Int })
    propRef <- Ref.new Nothing
    outs <- Ref.new ([] :: Array [ passed :: Int ])
    m <- handles (PUI.acknowledged (PUI.modalOver @"told" (\_ content -> content) (echoProbe identity shown propRef)) :: PUI Bare [ told :: { n :: Int }, passed :: Int ] [ passed :: Int ])
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser (.told { n: 1 })
    fire propRef { n: 5 }
    m.toUser (.passed 2)
    Ref.read shown >>= assertEqual "acknowledged: its case is shown to the content" [ { n: 1 } ]
    Ref.read outs >>= assertEqual "acknowledged: its case is consumed, every other case passes" [ .passed 2 ]
    exits <- Ref.new ([] :: Array [ passed :: Int ])
    e <- handles (variantToVariant (atCase @"told" (lcmap (\r -> .passed r.n) identity)) identity :: PUI Bare [ told :: { n :: Int }, passed :: Int ] [ passed :: Int ])
    e.fromUser \o -> Ref.modify_ (_ <> [ o ]) exits
    e.toUser (.told { n: 1 })
    e.toUser (.passed 2)
    Ref.read exits >>= assertEqual "exit, init's mirror: the case leaves as the case its exit names" [ .passed 1, .passed 2 ]

  -- == continued: introduced's exact mirror — the leaf it follows, then   ==
  -- == the exit, beside `identity`: what the leaf emits leaves as the     ==
  -- == case the exit names, every other case passing.                     ==
  do
    shown <- Ref.new ([] :: Array { n :: Int })
    propRef <- Ref.new Nothing
    outs <- Ref.new ([] :: Array [ passed :: Int ])
    m <- handles (PUI.continued (match { told: \r -> .passed (r.n * 10) }) (PUI.modalOver @"told" (\_ content -> content) (echoProbe identity shown propRef)) :: PUI Bare [ told :: { n :: Int }, passed :: Int ] [ passed :: Int ])
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser (.told { n: 1 })
    fire propRef { n: 5 }
    m.toUser (.passed 2)
    Ref.read shown >>= assertEqual "continued: its case is shown to the leaf" [ { n: 1 } ]
    Ref.read outs >>= assertEqual "continued: each emission leaves as the case its exit names, every other case passes" [ .passed 10, .passed 50, .passed 2 ]

  -- == supplied: acknowledged's exact mirror — a component out of {}      ==
  -- == beside `identity`: every feed answered with the row fed plus the   ==
  -- == source's value, a report outside a feed leaving as the row last    ==
  -- == fed with the new value, a report before any feed withheld.         ==
  do
    fed <- Ref.new ([] :: Array {})
    propRef <- Ref.new Nothing
    outs <- Ref.new ([] :: Array { n :: Int, x :: Int })
    m <- handles (PUI.supplied (echoProbe (\_ -> { n: 1 }) fed propRef :: PUI Bare {} { n :: Int }) :: PUI Bare { x :: Int } { n :: Int, x :: Int })
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    fire propRef { n: 0 }
    m.toUser { x: 1 }
    fire propRef { n: 2 }
    m.toUser { x: 5 }
    Ref.read outs >>= assertEqual "supplied: the row fed plus the field, a report landing on the row last fed, none before a feed"
      [ { n: 1, x: 1 }, { n: 2, x: 1 }, { n: 1, x: 5 } ]

  -- == unanswering: a component with its answers dropped — silence (a     ==
  -- == feed is answered by no emission), passage (an emission outside a   ==
  -- == feed leaves unchanged), idempotence.                               ==
  do
    let
      run lifted = do
        outs <- Ref.new ([] :: Array Int)
        ins <- Ref.new []
        propRef <- Ref.new Nothing
        m <- handles (lifted (echoProbe identity ins propRef))
        m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
        m.toUser 1
        fire propRef 7
        m.toUser 2
        fire propRef 8
        Ref.read outs
    raw <- run identity
    once <- run unanswering
    twice <- run (unanswering <<< unanswering)
    assertEqual "unanswering: the bare component answers every feed" [ 1, 7, 2, 8 ] raw
    assertEqual "unanswering: silence and passage" [ 7, 8 ] once
    assertEqual "unanswering: idempotence" once twice

  -- == The editing list: `gatheredOf` over an editor under `edits` — the ==
  -- == elements are fed and answer, the list fires nothing on a feed    ==
  -- == (arming), and a user's edit of one element leaves as the case,   ==
  -- == its row nested in the row fed.                                   ==
  do
    builds <- Ref.new 0
    roster <- Ref.new ([] :: Array (ElemHandle { k :: String, v :: Int } { k :: String, v :: Int }))
    outs <- Ref.new ([] :: Array { k :: String, v :: Int })
    m <- handles (displayProbe builds roster # edits @"Edited" # gatheredOf @"k" @"row" _.rows :: PUI Bare { rows :: Array { k :: String, v :: Int } } [ "Edited" :: { row :: { k :: String, v :: Int }, rows :: Array { k :: String, v :: Int } } ])
    m.fromUser \o -> Ref.modify_ (_ <> [ match { "Edited": _.row } o ]) outs
    m.toUser { rows: [ { k: "a", v: 1 }, { k: "b", v: 2 } ] }
    m.toUser { rows: [ { k: "a", v: 1 }, { k: "b", v: 3 } ] }
    Ref.read outs >>= assertEqual "editing list: the elements' answers to a feed emit no case" []
    fireElem roster 1 { k: "b", v: 30 }
    Ref.read outs >>= assertEqual "editing list: a user's edit leaves as the case, carrying its row" [ { k: "b", v: 30 } ]
    Ref.read builds >>= assertEqual "editing list: a surviving key is re-fed, not rebuilt" 2

  -- gatheredAt, the form at rows by label: over the array the fed record
  -- holds it is gatheredOf reading that field — `gatheredAt @l @t @n ≈
  -- gatheredOf @l @n (get t)` — and what a case carries is the record fed
  -- with the item under its field.
  do
    let
      run
        :: ( PUI Bare { k :: String, v :: Int } [ "Edited" :: { k :: String, v :: Int } ]
             -> PUI Bare { note :: String, rows :: Array { k :: String, v :: Int } } [ "Edited" :: { note :: String, row :: { k :: String, v :: Int }, rows :: Array { k :: String, v :: Int } } ]
           )
        -> Effect (Array String)
      run lifted = do
        builds <- Ref.new 0
        roster <- Ref.new ([] :: Array (ElemHandle { k :: String, v :: Int } { k :: String, v :: Int }))
        outs <- Ref.new ([] :: Array String)
        m <- handles (lifted (displayProbe builds roster # edits @"Edited"))
        m.fromUser \o -> Ref.modify_ (_ <> [ match { "Edited": show } o ]) outs
        m.toUser { note: "n", rows: [ { k: "a", v: 1 }, { k: "b", v: 2 } ] }
        fireElem roster 0 { k: "a", v: 10 }
        m.toUser { note: "m", rows: [ { k: "b", v: 3 }, { k: "c", v: 4 } ] }
        fireElem roster 2 { k: "c", v: 40 }
        built <- Ref.read builds
        told <- Ref.read outs
        pure (told <> [ show built ])
    stored <- run (gatheredAt @"k" @"rows" @"row")
    read <- run (gatheredOf @"k" @"row" _.rows)
    assertEqual "gatheredAt/agreement: over the stored array it is gatheredOf reading that field" read stored
    assertEqual "gatheredAt: a case carries the record fed, the item under its field"
      [ "{ note: \"n\", row: { k: \"a\", v: 10 }, rows: [{ k: \"a\", v: 1 },{ k: \"b\", v: 2 }] }"
      , "{ note: \"m\", row: { k: \"c\", v: 40 }, rows: [{ k: \"b\", v: 3 },{ k: \"c\", v: 4 }] }"
      , "3"
      ] stored

  -- edits @l: one editor's edits as a request — its answer to a feed is
  -- no emitted case (silence), a user's edit leaves as the case, unchanged (passage)
  do
    editRef <- Ref.new Nothing
    outs <- Ref.new ([] :: Array [ "Edited" :: { n :: Int } ])
    let
      editor :: PUI Bare { n :: Int } { n :: Int }
      editor = fromHandles $ pure
        { toUser: \i -> fire editRef i
        , fromUser: \prop -> Ref.write (Just prop) editRef
        }
    m <- handles (edits @"Edited" editor)
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser { n: 1 }
    Ref.read outs >>= assertEqual "edits/silence: the editor's answer to a feed emits no case" []
    fire editRef { n: 2 }
    Ref.read outs >>= assertEqual "edits/passage: a user's edit leaves as the case" [ ."Edited" { n: 2 } ]

  -- == Observation levels: the same                                       ==
  -- == interchange that fails at inner surfaces holds at the boundary on ==
  -- == the nose for protocol-respecting operands — a feed is one step, so ==
  -- == each broadcast emits once. ==

  -- Boundary interchange with echo-total operands: the boundary streams are
  -- equal on the nose. Before the stepped broadcast each side stuttered —
  -- the free side emitted the torn { c: 20, d: 101 } between h's and k's
  -- echoes, the merged-first side once more per middle-gate emission; one
  -- emission per feed removes both.
  do
    let
      run grouping = do
        fIns <- Ref.new ([] :: Array { s :: Int })
        fProp <- Ref.new Nothing
        gIns <- Ref.new ([] :: Array { s :: Int })
        gProp <- Ref.new Nothing
        hIns <- Ref.new ([] :: Array { a :: Int })
        hProp <- Ref.new Nothing
        kIns <- Ref.new ([] :: Array { b :: Int })
        kProp <- Ref.new Nothing
        outs <- Ref.new ([] :: Array { c :: Int, d :: Int })
        m <- handles (grouping (echoProbe (\r -> { a: r.s }) fIns fProp)
                              (echoProbe (\r -> { b: r.s + 100 }) gIns gProp)
                              (echoProbe (\r -> { c: r.a * 10 }) hIns hProp)
                              (echoProbe (\r -> { d: r.b }) kIns kProp))
        m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
        m.toUser { s: 1 } *> m.toUser { s: 2 }
        fire fProp { a: 7 }
        fire hProp { c: 99 }
        Ref.read outs
    -- equal-input merges feed h and k the whole middle row, so the synced
    -- side states the projection of that row onto each
    synced <- run \f g h k -> recordToRecord f g >>> recordToRecord (lcmap (\r -> { a: r.a }) h) (lcmap (\r -> { b: r.b }) k)
    free <- run \f g h k -> recordToRecord (f >>> h) (g >>> k)
    assertEqual "boundary interchange: the streams are equal on the nose" free synced
    assertEqual "boundary interchange: the common stream — one emission per feed, every field fresh"
      [ { c: 10, d: 101 }, { c: 20, d: 102 }, { c: 70, d: 102 }, { c: 99, d: 102 } ] free

  -- == One feed, one emission (the stepped broadcast): a feed that changes ==
  -- == several fields emits once, every field fresh — never the torn row ==
  -- == the per-operand row emitted between the two echoes. ==

  do
    aIns <- Ref.new ([] :: Array { s :: Int })
    aProp <- Ref.new Nothing
    bIns <- Ref.new ([] :: Array { s :: Int })
    bProp <- Ref.new Nothing
    outs <- Ref.new ([] :: Array { a :: Int, b :: Int })
    m <- handles (recordToRecord (echoProbe (\r -> { a: r.s }) aIns aProp) (echoProbe (\r -> { b: r.s + 100 }) bIns bProp))
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser { s: 1 } *> m.toUser { s: 2 }
    Ref.read outs >>= assertEqual "one feed, one emission: each broadcast emits once, both fields fresh (no torn { a: 2, b: 101 })"
      [ { a: 1, b: 101 }, { a: 2, b: 102 } ]
    -- a user emission arrives outside any step and leaves at once
    fire aProp { a: 7 }
    Ref.read outs >>= assertEqual "one feed, one emission: a user emission leaves at once"
      [ { a: 1, b: 101 }, { a: 2, b: 102 }, { a: 7, b: 102 } ]

  -- nested: ((a ⊗ b) ⊗ c) fed once emits once — the inner step's single
  -- emission lands in the outer step and leaves with it.
  do
    aIns <- Ref.new ([] :: Array { s :: Int })
    aProp <- Ref.new Nothing
    bIns <- Ref.new ([] :: Array { s :: Int })
    bProp <- Ref.new Nothing
    cIns <- Ref.new ([] :: Array { s :: Int })
    cProp <- Ref.new Nothing
    outs <- Ref.new ([] :: Array { a :: Int, b :: Int, c :: Int })
    m <- handles (recordToRecord (recordToRecord (echoProbe (\r -> { a: r.s }) aIns aProp) (echoProbe (\r -> { b: r.s + 100 }) bIns bProp)) (echoProbe (\r -> { c: r.s + 1000 }) cIns cProp))
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser { s: 1 }
    Ref.read outs >>= assertEqual "one feed, one emission: nested merges emit once" [ { a: 1, b: 101, c: 1001 } ]

  -- == Enrichment: composition and the merges are monotone in `⊑`, which is ==
  -- == what makes the refinement order a 2-cell and not just a remark. ==

  -- p ⊑ p' ⇒ p >>> q ⊑ p' >>> q, with the strength-deviation pair as p ⊑ p'
  -- (the gated side drops a pre-feed emission).
  do
    let
      run p = do
        qIns <- Ref.new ([] :: Array String)
        qProp <- Ref.new Nothing
        gProp <- Ref.new Nothing
        m <- handles (p gProp >>> probeIO qIns qProp)
        m.fromUser \_ -> pure unit
        fire gProp { s: "early" }
        m.toUser { n: 1 }
        fire gProp { s: "b" }
        Ref.read qIns
      gated gProp = rmap _.s (recordToRecord (probe gProp :: PUI Bare { n :: Int } { s :: String }) identity)
      ungated gProp = rmap _.s (probe gProp :: PUI Bare { n :: Int } { s :: String })
    lower <- run gated
    upper <- run ungated
    assertEqual "monotonicity of >>>: p ⊑ p' ⇒ p >>> q ⊑ p' >>> q" true (isSubsequence lower upper)
    assertEqual "monotonicity of >>>: the gated side's component sees the residual only" [ "b" ] lower
    assertEqual "monotonicity of >>>: the ungated side's component sees everything" [ "early", "b" ] upper

  -- and the merge: p ⊑ p' ⇒ p ⊗ r ⊑ p' ⊗ r — the gated leaf lift (`focusField`,
  -- completing each emission from the retained background, so withholding
  -- before a first feed) against the ungated whole-row probe.
  do
    let
      script m fireP rProp = do
        fireP 1 "early"
        fire rProp { c: true }
        m.toUser { a: 0, b: "fed" }
        fireP 2 "fed"
    lower <- do
      gProp <- Ref.new Nothing
      rProp <- Ref.new Nothing
      outs <- Ref.new ([] :: Array { a :: Int, b :: String, c :: Boolean })
      m <- handles (recordToRecord (focusField @"a" (probe gProp :: PUI Bare Int Int)) (probe rProp :: PUI Bare { a :: Int, b :: String } { c :: Boolean }))
      m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
      script m (\n _ -> fire gProp n) rProp
      Ref.read outs
    upper <- do
      gProp <- Ref.new Nothing
      rProp <- Ref.new Nothing
      outs <- Ref.new ([] :: Array { a :: Int, b :: String, c :: Boolean })
      m <- handles (recordToRecord (probe gProp :: PUI Bare { a :: Int, b :: String } { a :: Int, b :: String }) (probe rProp :: PUI Bare { a :: Int, b :: String } { c :: Boolean }))
      m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
      script m (\n b -> fire gProp { a: n, b }) rProp
      Ref.read outs
    assertEqual "monotonicity }{: p ⊑ p' ⇒ p ⊗ r ⊑ p' ⊗ r" true (isSubsequence lower upper)
    assertEqual "monotonicity }{: the gated merge emits the residual only" [ { a: 2, b: "fed", c: true } ] lower
    assertEqual "monotonicity }{: the ungated merge emits everything" [ { a: 1, b: "early", c: true }, { a: 2, b: "fed", c: true } ] upper

  -- == The shape laws (Data.Profunctor.Row, "The laws"): the cells no ==
  -- == earlier probe pins — the component laws at each shape on its own ==
  -- == `identity`, source or merge (with the leaf contracts they used to be ==
  -- == confused with: replay, nothing at registration), and projection's ==
  -- == input half at }{ against `looped`. ==

  -- Repetition at }{, on `identity` merged with an owner that sits
  -- its feeds out: the merge is that owner's `first`, so a feed it does
  -- not answer emits nothing, and feeding the same row twice is one
  -- feed — boundary stream and retained state alike.
  do
    let
      run feeds = do
        pProp <- Ref.new Nothing
        outs <- Ref.new ([] :: Array { a :: Int, b :: String })
        m <- handles (recordToRecord (identity :: PUI Bare { a :: Int } { a :: Int }) (probe pProp :: PUI Bare { a :: Int } { b :: String }))
        m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
        fire pProp { b: "x" }
        for_ feeds m.toUser
        fire pProp { b: "y" }
        Ref.read outs
    once <- run [ { a: 1 } ]
    twice <- run [ { a: 1 }, { a: 1 } ]
    assertEqual "repetition }{: twice is once, up to stutter" (dedupConsecutive once) (dedupConsecutive twice)
    assertEqual "repetition }{: the state retained after two feeds is that after one" [ { a: 1, b: "y" } ] once
    assertEqual "answer }{: a feed its owner sat out is not answered" [ { a: 1, b: "y" } ] twice

  -- Repetition and answer at }[, and the interaction's replay contract, on
  -- `joined` around a click — the library's own interaction derivation: a click
  -- before any feed does nothing (the record merge's gate), a feed emits nothing,
  -- two feeds arm the same one row, and a click replays the whole row last
  -- fed beside its click.
  do
    trigger <- Ref.new Nothing
    outs <- Ref.new ([] :: Array [ clicked :: { payload :: {}, fed :: { a :: Int, b :: String } } ])
    m <- handles (joined @"clicked" (clickSource trigger) :: PUI Bare { a :: Int, b :: String } [ clicked :: { payload :: {}, fed :: { a :: Int, b :: String } } ])
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    click trigger
    Ref.read outs >>= assertEqual "emission }[: a click before any feed does nothing" []
    m.toUser { a: 1, b: "x" }
    Ref.read outs >>= assertEqual "arming }[ (leaf protocol): a feed is answered by no emission" []
    m.toUser { a: 1, b: "x" }
    click trigger
    Ref.read outs >>= assertEqual "repetition }[: fed twice, one click replays the one row" [ .clicked { payload: {}, fed: { a: 1, b: "x" } } ]
    m.toUser { a: 2, b: "y" }
    click trigger
    Ref.read outs >>= assertEqual "emission }[: the whole row last fed"
      [ .clicked { payload: {}, fed: { a: 1, b: "x" } }, .clicked { payload: {}, fed: { a: 2, b: "y" } } ]

  -- No component law at ][ — what `≈` counts, on `identity` and its merge: nothing at
  -- registration, one case forwarded exactly once, two cases
  -- forwarded as two.
  do
    outs <- Ref.new ([] :: Array [ x :: Int ])
    m <- handles (identity :: PUI Bare [ x :: Int ] [ x :: Int ])
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    Ref.read outs >>= assertEqual "emission ][: nothing at registration" []
    m.toUser (.x 1)
    Ref.read outs >>= assertEqual "answer ][: `identity` answers a case exactly once" [ .x 1 ]
    m.toUser (.x 1)
    Ref.read outs >>= assertEqual "repetition ][: twice is two" [ .x 1, .x 1 ]
    outs2 <- Ref.new ([] :: Array [ x :: Int, y :: String ])
    m2 <- handles (variantToVariant (rmap expand identity :: PUI Bare [ x :: Int ] [ x :: Int, y :: String ]) (rmap expand identity :: PUI Bare [ y :: String ] [ x :: Int, y :: String ]))
    m2.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs2
    m2.toUser (.x 1) *> m2.toUser (.x 1) *> m2.toUser (.y "e")
    Ref.read outs2 >>= assertEqual "repetition ][: the merge coalesces nothing either" [ .x 1, .x 1, .y "e" ]

  -- No component law at ]{, on the merge of two echo folds and a status
  -- beside one: nothing at registration, every case fed emitted whole
  -- at once (the copairing keeps no gate), stepped again on a repeated
  -- case, and a status owes the channel nothing.
  do
    aIns <- Ref.new ([] :: Array [ x :: Int ])
    aProp <- Ref.new Nothing
    bIns <- Ref.new ([] :: Array [ y :: String ])
    bProp <- Ref.new Nothing
    outs <- Ref.new ([] :: Array { a :: Int })
    m <- handles (variantToRecord
      (echoProbe (match { x: \n -> { a: n } }) aIns aProp :: PUI Bare [ x :: Int ] { a :: Int })
      (echoProbe (match { y: \t -> { a: String.length t } }) bIns bProp :: PUI Bare [ y :: String ] { a :: Int }))
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    Ref.read outs >>= assertEqual "emission ]{: nothing at registration" []
    m.toUser (.x 1)
    Ref.read outs >>= assertEqual "answer ]{: a case fed emits the whole row at once" [ { a: 1 } ]
    m.toUser (.y "ss")
    Ref.read outs >>= assertEqual "answer ]{: the other owner, another whole row" [ { a: 1 }, { a: 2 } ]
    m.toUser (.x 1)
    Ref.read outs >>= assertEqual "repetition ]{: twice is two — the conclusion emits again (emitting on every case fed, the permitted choice)" [ { a: 1 }, { a: 2 }, { a: 1 } ]
    Ref.read aIns >>= assertEqual "repetition ]{: the owner was stepped twice" [ .x 1, .x 1 ]
    sProp <- Ref.new Nothing
    outsS <- Ref.new ([] :: Array { a :: Int })
    mS <- handles (variantToRecord
      (probe sProp :: PUI Bare [ z :: Unit ] { a :: Int })
      (echoProbe (match { y: \t -> { a: String.length t } }) bIns bProp :: PUI Bare [ y :: String ] { a :: Int }))
    mS.fromUser \o -> Ref.modify_ (_ <> [ o ]) outsS
    mS.toUser (.z unit) *> mS.toUser (.y "s")
    Ref.read outsS >>= assertEqual "answer ]{: a status beside the conclusion owes nothing — the conclusion emits without it" [ { a: 1 } ]

  -- Projection's input half at }{, on owners that answer no feed: an
  -- operand is fed only the merge's feeds; a sibling's emission never
  -- reaches it. `looped` is the contrast — the one place cross-feed
  -- happens. (Every shape, on answering operands: test/Exhaustive.purs.)
  do
    ins1 <- Ref.new ([] :: Array { s :: Int })
    ins2 <- Ref.new ([] :: Array { s :: Int })
    p1Prop <- Ref.new Nothing
    p2Prop <- Ref.new Nothing
    m <- handles (recordToRecord (probeIO ins1 p1Prop :: PUI Bare { s :: Int } { a :: Int }) (probeIO ins2 p2Prop :: PUI Bare { s :: Int } { b :: String }))
    m.fromUser \_ -> pure unit
    m.toUser { s: 1 }
    fire p1Prop { a: 1 } *> fire p2Prop { b: "x" } *> fire p1Prop { a: 2 }
    Ref.read ins1 >>= assertEqual "projection }{: an operand is fed only the merge's feeds" [ { s: 1 } ]
    Ref.read ins2 >>= assertEqual "projection }{: a sibling's emission never reaches it" [ { s: 1 } ]
    lIns1 <- Ref.new ([] :: Array { a :: Int, b :: String })
    lIns2 <- Ref.new ([] :: Array { a :: Int, b :: String })
    l1Prop <- Ref.new Nothing
    l2Prop <- Ref.new Nothing
    l <- handles (looped (recordToRecord (probeIO lIns1 l1Prop :: PUI Bare { a :: Int, b :: String } { a :: Int }) (probeIO lIns2 l2Prop :: PUI Bare { a :: Int, b :: String } { b :: String })))
    l.fromUser \_ -> pure unit
    l.toUser { a: 0, b: "x" }
    fire l1Prop { a: 1 } *> fire l2Prop { b: "y" } *> fire l1Prop { a: 2 }
    Ref.read lIns2 >>= assertEqual "projection }{: under `looped`, and only there, the sibling is re-fed" [ { a: 0, b: "x" }, { a: 1, b: "y" }, { a: 2, b: "y" } ]

  -- The container action's laxity in `⊑`, exhibited: the two-stage form
  -- re-feeds every q-element per p-element emission where the one-stage
  -- form feeds only the element that spoke — a difference at the inner
  -- surface; the boundary agrees.
  do
    let
      run lifted = do
        pBuilds <- Ref.new 0
        pRoster <- Ref.new ([] :: Array (ElemHandle { k :: String, v :: Int } { k :: String, v :: Int }))
        qBuilds <- Ref.new 0
        qRoster <- Ref.new ([] :: Array (ElemHandle { k :: String, v :: Int } { k :: String, v :: Int }))
        outs <- Ref.new ([] :: Array (Array { k :: String, v :: Int }))
        m <- handles (lifted (elemProbe pBuilds pRoster) (elemProbe qBuilds qRoster))
        m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
        m.toUser [ { k: "a", v: 1 }, { k: "b", v: 2 } ]
        fireElem pRoster 0 { k: "a", v: 10 }
        fireElem pRoster 1 { k: "b", v: 20 }
        fireElem pRoster 0 { k: "a", v: 11 }
        q1Ins <- Ref.read qRoster >>= \hs -> case hs !! 1 of
          Just h -> Ref.read h.ins
          Nothing -> pure []
        fireElem qRoster 0 { k: "a", v: 100 }
        fireElem qRoster 1 { k: "b", v: 200 }
        os <- Ref.read outs
        pure { q1Ins, os }
    twoStage <- run \p q -> acted @"k" p >>> acted @"k" q
    oneStage <- run \p q -> acted @"k" (p >>> q)
    assertEqual "acted laxity: the two-stage form re-feeds the untouched q-element on every gather"
      [ { k: "b", v: 20 }, { k: "b", v: 20 } ] twoStage.q1Ins
    assertEqual "acted laxity: the one-stage form feeds only the element that spoke"
      [ { k: "b", v: 20 } ] oneStage.q1Ins
    assertEqual "acted laxity: the boundary agrees" oneStage.os twoStage.os

  -- == The ocular admission law (PUI's header): ocular (merge w v) = ==
  -- == merge (ocular w) v for a faceless v, at each shape's merge. A ==
  -- == node-wrapping ocular passes all four; a capturing decoration, ==
  -- == which sees inside what the gate withholds and outside what v ==
  -- == emits, breaks each. ==
  do
    let
      admitted shape expected ps = do
        inside <- observedAt ps.inside
        outside <- observedAt ps.outside
        assertEqual ("ocular admission at " <> shape <> ": streams and builds agree") inside outside
        assertEqual ("ocular admission at " <> shape <> ": the stream") { os: expected, n: 1 } inside
      refused shape ps = do
        inside <- observedAt ps.inside
        outside <- observedAt ps.outside
        when (inside.n == outside.n) $ void $ throw
          ("capturing decoration at " <> shape <> ": inside and outside the merge it should count differently, counted "
            <> show inside.n <> " both times")
      cases = [ show (inj (Proxy @"s") "a" :: Shown), show (inj (Proxy @"t") true :: Shown), show (inj (Proxy @"s") "b" :: Shown) ]
    narrationPlacements wrappingOcular >>= admitted "}{" [ show { s: "b", t: true } ]
    interactionPlacements wrappingOcular >>= admitted "}[" cases
    transactionPlacements wrappingOcular >>= admitted "][" cases
    conclusionPlacements wrappingOcular >>= admitted "]{" [ show { s: "a" }, show { s: "v" }, show { s: "b" } ]
    narrationPlacements capturingDecoration >>= refused "}{"
    interactionPlacements capturingDecoration >>= refused "}["
    transactionPlacements capturingDecoration >>= refused "]["
    conclusionPlacements capturingDecoration >>= refused "]{"

  -- announce's naturality: rmap f (announce a) = announce (f a).
  do
    let
      run w = do
        outs <- Ref.new ([] :: Array String)
        m <- handles (w :: PUI Bare {} String)
        m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
        Ref.read outs
    l <- run (rmap show (announce 42))
    r <- run (announce (show 42))
    assertEqual "announce naturality: rmap f (announce a) = announce (f a)" r l
    assertEqual "announce naturality: announce fires once" [ "42" ] l

  -- == What one-feed-one-emission is reachable FROM. The torn row        ==
  -- == needs operands owning DISJOINT rows: sources, never editors. ==

  do
    -- `disjointOperands` below is the merge the law is about. Two editors
    -- cannot form it — `OwnedFieldsOut` (the }{ merge's) wants disjoint
    -- ownership, while `focusField @l` makes every editor a whole-row citizen
    -- `p { l | rest } { l | rest }`, so two editors merged in parallel fail
    -- with `Prim.Row.Union` having no instance. Sources can: each owns one
    -- field and answers every feed with its last value, so a feed to
    -- an `AllOf.do` block of sources is exactly this broadcast.
    outs <- Ref.new ([] :: Array { a :: Int, b :: Int })
    m <- handles disjointOperands
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser { s: 5 }
    Ref.read outs >>= assertEqual "disjoint operands are the merge's reachable shape, and emit once" [ { a: 5, b: 105 } ]

  -- == Scope: a subtree that is out is silent — the pane law for the ==
  -- == interactions that originate their cases themselves (`ticks`, `action`). ==
  -- A pane's content is out inside as well as outside: an outcome that
  -- settles while its pane is detached reaches no conclusion standing in
  -- the pane with its action. This is what the scope is for — dropping
  -- what leaves a detached pane at the pane's edge would not do, the
  -- conclusion being inside it — and why `action` reads it.
  do
    concluded <- Ref.new ([] :: Array Int)
    left <- Ref.new ([] :: Array Int)
    let
      run :: { n :: Int, shown :: [ yes :: {}, no :: {} ] } -> Aff [ done :: { n :: Int, shown :: [ yes :: {}, no :: {} ] } ]
      run r = delay (Milliseconds 20.0) $> inj (Proxy :: Proxy "done") r
      slot :: PUI Bare [ started :: {}, ended :: {} ] {}
      slot = PUI $ pure \_ -> pure \_ -> pure (pure unit)
      conclusion :: PUI Bare [ done :: { n :: Int, shown :: [ yes :: {}, no :: {} ] } ] { n :: Int, shown :: [ yes :: {}, no :: {} ] }
      conclusion = PUI $ pure \prop -> pure $ on (Proxy :: Proxy "done") (\r -> Ref.modify_ (_ <> [ r.n ]) concluded *> prop r) case_
      yes = inj (Proxy :: Proxy "yes") {}
      no = inj (Proxy :: Proxy "no") {}
    m <- handles ((feeds @"go" >>> (slot # action @"go" run) >>> conclusion) # provided @"yes" _.shown)
    m.fromUser \r -> Ref.modify_ (_ <> [ r.n ]) left
    m.toUser { n: 1, shown: yes }
    m.toUser { n: 1, shown: no }
    launchAff_ do
      delay (Milliseconds 60.0)
      liftEffect do
        Ref.read concluded >>= assertEqual "a pane detached while its action runs: the outcome reaches no conclusion inside it" []
        Ref.read left >>= assertEqual "a pane detached while its action runs: nothing leaves it" []
        m.toUser { n: 2, shown: yes }
      delay (Milliseconds 60.0)
      liftEffect do
        Ref.read concluded >>= assertEqual "a pane attached while its action runs: the outcome is concluded" [ 2 ]
        Ref.read left >>= assertEqual "a pane attached while its action runs: and leaves" [ 2 ]

  -- == A list given up front: `each` lays it out once, where it is written. ==
  do
    notes <- Ref.new ([] :: Array String)
    let
      note what = Ref.modify_ (_ <> [ what ]) notes
      part :: String -> PUI Bare {} {}
      part name = PUI do
        sc <- scope
        liftEffect $ note ("built " <> name)
        liftEffect $ onCancel sc (note ("ended " <> name))
        pure \_ -> pure \_ -> note ("fed " <> name) $> pure unit
    laid <- Ref.new ([] :: Array Int)
    e <- handles (each [ "a", "b" ] part :: PUI Bare { n :: Int } { n :: Int })
    Ref.read notes >>= assertEqual "each: one component per element, in order, built before any feed" [ "built a", "built b" ]
    e.fromUser \r -> Ref.modify_ (_ <> [ r.n ]) laid
    e.toUser { n: 1 }
    e.toUser { n: 2 }
    Ref.read notes >>= assertEqual "each: every component is fed its one {} and nothing after"
      [ "built a", "built b", "fed a", "fed b" ]
    Ref.read laid >>= assertEqual "each: every feed leaves as it was fed" [ 1, 2 ]

  -- A scope tells what follows its presence — how a host keeps a pane's
  -- content in step: once each time the pane puts it back and each time
  -- it puts it aside, never on a repeat, told before the state changes (a
  -- subtree is in place before it may speak, and still silent while it is
  -- taken away), and its ending is no such notice.
  do
    notes <- Ref.new ([] :: Array String)
    let
      following :: PUI Bare {} {}
      following = PUI do
        sc <- scope
        liftEffect $ onPresence sc \present -> scopeSuspended sc >>= \was ->
          Ref.modify_ (_ <> [ (if present then "back" else "aside") <> if was then ", suspended" else ", active" ]) notes
        pure pure
    h <- subtree following
    h.place { outer: true, inner: true }
    h.place { outer: true, inner: false }
    h.place { outer: true, inner: false }
    h.place { outer: true, inner: true }
    h.away
    Ref.read notes >>= assertEqual "a scope's presence: one notice per change, each before the change, none for its ending"
      [ "back, suspended", "aside, active", "back, suspended" ]

  -- A scope that is cancelled leaves — how a host takes a collection's
  -- item away: what follows its leaving runs once, before the scope ends
  -- (what is taken away is still whole), and a scope that ends with an
  -- ancestor does not leave by itself: it goes with what its ancestor
  -- takes away, so a run of nested items is taken once, at the top.
  do
    notes <- Ref.new ([] :: Array String)
    let
      note what = Ref.modify_ (_ <> [ what ]) notes
      marked :: forall a b. String -> PUI Bare a b -> PUI Bare a b
      marked name (PUI w) = PUI do
        sc <- scope
        liftEffect $ onLeave sc (note (name <> " leaves"))
        liftEffect $ onCancel sc (note (name <> " ends"))
        w
    h <- handles
      ( acted @"k" (marked "outer" (actedAt @"k" @"inner" (marked "inner" identity)))
          :: PUI Bare (Array { k :: Int, inner :: Array { k :: Int } }) (Array { k :: Int, inner :: Array { k :: Int } })
      )
    h.fromUser \_ -> pure unit
    h.toUser [ { k: 1, inner: [ { k: 1 } ] } ]
    h.toUser [ { k: 1, inner: [] } ]
    Ref.read notes >>= assertEqual "a scope's leaving: an item that leaves by itself leaves, then ends" [ "inner leaves", "inner ends" ]
    Ref.write [] notes
    h.toUser [ { k: 1, inner: [ { k: 1 } ] } ]
    h.toUser []
    Ref.read notes >>= assertEqual "a scope's leaving: once, before it ends, and not for what ends inside it"
      [ "outer leaves", "inner ends", "outer ends" ]

  -- A tick source built in a scope beats while the scope is active, skips
  -- its beats while it is suspended (a pane put aside), beats again once
  -- resumed, and ends its loop once cancelled (a leaver).
  do
    beats <- Ref.new 0
    t <- subtree (ticks @"tick" { ms: 10.0 } :: PUI Bare { n :: Int } [ tick :: { n :: Int } ])
    t.it.fromUser \_ -> Ref.modify_ (_ + 1) beats
    t.it.toUser { n: 1 }
    launchAff_ do
      delay (Milliseconds 80.0)
      active <- liftEffect $ Ref.read beats
      liftEffect $ assertEqual "scope: an active scope's ticks beat" true (active > 0)
      liftEffect $ t.place { outer: true, inner: false }
      delay (Milliseconds 20.0)
      atSuspend <- liftEffect $ Ref.read beats
      delay (Milliseconds 80.0)
      suspended <- liftEffect $ Ref.read beats
      liftEffect $ assertEqual "scope: a suspended scope's ticks skip their beats" atSuspend suspended
      liftEffect $ t.place { outer: true, inner: true }
      delay (Milliseconds 80.0)
      resumed <- liftEffect $ Ref.read beats
      liftEffect $ assertEqual "scope: a resumed scope's ticks beat again" true (resumed > suspended)
      liftEffect t.away
      delay (Milliseconds 20.0)
      atCancel <- liftEffect $ Ref.read beats
      delay (Milliseconds 80.0)
      cancelled <- liftEffect $ Ref.read beats
      liftEffect $ assertEqual "scope: a cancelled scope's ticks end" atCancel cancelled

  -- == Cue: `[] → {}`, what starts a component from outside. Watching ==
  -- == starts at registration; each tell is one `{}`; a tell in a      ==
  -- == suspended scope is not passed on; the watch ends with the scope. ==
  do
    tell <- Ref.new (pure unit)
    watching <- Ref.new 0
    cues <- Ref.new 0
    let
      watch t = do
        Ref.write t tell
        Ref.modify_ (_ + 1) watching
        pure (Ref.modify_ (_ - 1) watching)
    c <- subtree (cue watch :: PUI Bare [] {})
    Ref.read watching >>= assertEqual "cue: nothing is watched before registration" 0
    c.it.fromUser \{} -> Ref.modify_ (_ + 1) cues
    Ref.read watching >>= assertEqual "cue: watching starts at registration" 1
    Ref.read cues >>= assertEqual "cue: registration itself is no cue" 0
    join (Ref.read tell)
    join (Ref.read tell)
    Ref.read cues >>= assertEqual "cue: each tell is one {}" 2
    c.place { outer: true, inner: false }
    join (Ref.read tell)
    Ref.read cues >>= assertEqual "cue: a tell in a suspended scope is not passed on" 2
    c.place { outer: true, inner: true }
    join (Ref.read tell)
    Ref.read cues >>= assertEqual "cue: and is not made up for on resume; the next one passes" 3
    c.away
    Ref.read watching >>= assertEqual "cue: the watch ends with the scope" 0
    join (Ref.read tell)
    Ref.read cues >>= assertEqual "cue: a tell after the end is not passed on" 3

  -- A cue at the head of a chain feeds it: each tell reaches the component
  -- after it as one feed of `{}`.
  do
    tell <- Ref.new (pure unit)
    outs <- Ref.new []
    c <- handles (cue (\t -> Ref.write t tell $> pure unit) >>> rmap (const 7) (identity :: PUI Bare {} {}))
    c.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    join (Ref.read tell)
    join (Ref.read tell)
    Ref.read outs >>= assertEqual "cue: a chain under a cue is fed once per tell" [ 7, 7 ]

  -- begun, the cue of having begun: one {} to what follows, once it has
  -- registered, and none after — what `body` puts before an application.
  do
    ins <- Ref.new ([] :: Array { n :: Int })
    gProp <- Ref.new Nothing
    c <- handles (begun >>> with { n: 1 } (probeIO ins gProp :: PUI Bare { n :: Int } { n :: Int }))
    Ref.read ins >>= assertEqual "begun: nothing before registration" []
    c.fromUser \_ -> pure unit
    Ref.read ins >>= assertEqual "begun/once: the chain is fed at registration" [ { n: 1 } ]

  -- A seeded `looped` under a cue starts over on each: the seed answers every
  -- feed, so what was changed since the last cue is gone.
  do
    tell <- Ref.new (pure unit)
    ins <- Ref.new ([] :: Array { n :: Int })
    gProp <- Ref.new Nothing
    c <- handles (cue (\t -> Ref.write t tell $> pure unit) >>> with { n: 1 } (looped (probeIO ins gProp :: PUI Bare { n :: Int } { n :: Int })))
    c.fromUser \_ -> pure unit
    Ref.read ins >>= assertEqual "cue/with: a seeded `looped` no one has cued shows nothing" []
    join (Ref.read tell)
    fire gProp { n: 2 }
    join (Ref.read tell)
    Ref.read ins >>= assertEqual "cue/with: each cue lands the seed on `looped` again" [ { n: 1 }, { n: 2 }, { n: 1 } ]

  -- A child scope is active only while every ancestor is: suspending the
  -- parent silences the child, and cancelling the parent cancels it.
  do
    beats <- Ref.new 0
    t <- subtree (ticks @"tick" { ms: 10.0 } :: PUI Bare { n :: Int } [ tick :: { n :: Int } ])
    t.it.fromUser \_ -> Ref.modify_ (_ + 1) beats
    t.it.toUser { n: 1 }
    launchAff_ do
      delay (Milliseconds 60.0)
      liftEffect $ t.place { outer: false, inner: true }
      delay (Milliseconds 20.0)
      atSuspend <- liftEffect $ Ref.read beats
      delay (Milliseconds 60.0)
      suspended <- liftEffect $ Ref.read beats
      liftEffect $ assertEqual "scope: a suspended parent silences the child" atSuspend suspended
      liftEffect t.away
      delay (Milliseconds 20.0)
      atCancel <- liftEffect $ Ref.read beats
      delay (Milliseconds 60.0)
      cancelled <- liftEffect $ Ref.read beats
      liftEffect $ assertEqual "scope: a cancelled parent ends the child's ticks" atCancel cancelled

  -- == Runs that overlap: one indicator for as long as any is out; an ==
  -- == action runs each feed, asked by a gesture or by the feed       ==
  -- == itself; a gesture is withheld while a run it fed is out.       ==
  do
    slotLog <- Ref.new ([] :: Array String)
    outs <- Ref.new ([] :: Array Int)
    a <- handles (action @"go" paced (lifecycle slotLog) :: PUI Bare [ go :: Paced ] [ done :: { n :: Int } ])
    a.fromUser (match { done: \r -> Ref.modify_ (_ <> [ r.n ]) outs })
    a.toUser (inj (Proxy :: Proxy "go") { ms: 60.0, n: 1 })
    a.toUser (inj (Proxy :: Proxy "go") { ms: 20.0, n: 2 })
    launchAff_ do
      delay (Milliseconds 40.0)
      liftEffect $ Ref.read slotLog >>= assertEqual "action/overlap: the indicator stays while a run is still out" [ "started" ]
      delay (Milliseconds 80.0)
      liftEffect $ Ref.read slotLog >>= assertEqual "action/overlap: started once, ended once the last run is back" [ "started", "ended" ]
      liftEffect $ Ref.read outs >>= assertEqual "action/overlap: every feed runs to its outcome" [ 2, 1 ]

  -- feeds @l: every feed leaves as the case, unchanged, within its step,
  -- a repeated one included, and nothing leaves otherwise
  do
    outs <- Ref.new ([] :: Array [ opened :: Paced ])
    f <- handles (feeds @"opened" :: PUI Bare Paced [ opened :: Paced ])
    Ref.read outs >>= assertEqual "feeds/silence: nothing leaves at registration" []
    f.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    f.toUser { ms: 0.0, n: 1 }
    f.toUser { ms: 0.0, n: 1 }
    Ref.read outs >>= assertEqual "feeds/echo: every feed leaves as the case, a repeated one too" [ .opened { ms: 0.0, n: 1 }, .opened { ms: 0.0, n: 1 } ]

  -- the opening act: the feed asks, an action answers; every feed runs to
  -- its outcome, so where feeds overlap the last answer back is the last out
  do
    slotLog <- Ref.new ([] :: Array String)
    outs <- Ref.new ([] :: Array Int)
    l <- handles (feeds @"opened" >>> action @"opened" paced (lifecycle slotLog) :: PUI Bare Paced [ done :: { n :: Int } ])
    l.fromUser (match { done: \r -> Ref.modify_ (_ <> [ r.n ]) outs })
    l.toUser { ms: 60.0, n: 1 }
    l.toUser { ms: 20.0, n: 2 }
    launchAff_ do
      delay (Milliseconds 120.0)
      liftEffect $ Ref.read outs >>= assertEqual "feeds then action: every feed runs to its outcome, the slower run last" [ 2, 1 ]
      liftEffect $ Ref.read slotLog >>= assertEqual "feeds then action: one indicator over both runs" [ "started", "ended" ]

  do
    withheld <- Ref.new ([] :: Array Boolean)
    outs <- Ref.new ([] :: Array Int)
    let PUI built = action @"go" paced lifecycle' :: PUI Bare [ go :: Paced ] [ done :: { n :: Int } ]
    reg <- bare built
    leg <- reg (match { done: \r -> Ref.modify_ (_ <> [ r.n ]) outs $> pure unit })
    gesture <- gesturing (Milliseconds 10.0) (\on -> Ref.modify_ (_ <> [ on ]) withheld) (leg (inj (Proxy :: Proxy "go") { ms: 30.0, n: 1 }))
    gesture
    gesture
    Ref.read withheld >>= assertEqual "completion: the source is withheld as soon as its emission leaves a run out" [ true ]
    launchAff_ do
      delay (Milliseconds 80.0)
      liftEffect $ Ref.read outs >>= assertEqual "completion: a gesture while the run is out is dropped" [ 1 ]
      liftEffect $ Ref.read withheld >>= assertEqual "completion: let go when the run is over" [ true, false ]
      liftEffect gesture
      delay (Milliseconds 80.0)
      liftEffect $ Ref.read outs >>= assertEqual "completion: and the next gesture runs again" [ 1, 1 ]

  -- the outcome's own run is part of the emission: a run whose outcome
  -- feeds a second run is over when the second is
  do
    withheld <- Ref.new ([] :: Array Boolean)
    let
      PUI built = action @"go" paced lifecycle' >>> action @"done" (\r -> paced { ms: 60.0, n: r.n }) lifecycle'
        :: PUI Bare [ go :: Paced ] [ done :: { n :: Int } ]
    reg <- bare built
    leg <- reg \_ -> pure (pure unit)
    gesture <- gesturing (Milliseconds 10.0) (\on -> Ref.modify_ (_ <> [ on ]) withheld) (leg (inj (Proxy :: Proxy "go") { ms: 20.0, n: 1 }))
    gesture
    launchAff_ do
      delay (Milliseconds 50.0)
      liftEffect $ Ref.read withheld >>= assertEqual "completion: still withheld while the outcome's own run is out" [ true ]
      delay (Milliseconds 80.0)
      liftEffect $ Ref.read withheld >>= assertEqual "completion: over when the last run in the chain is" [ true, false ]

  do
    withheld <- Ref.new ([] :: Array Boolean)
    let PUI built = action @"go" (\(_ :: Paced) -> liftEffect (throw "refused") :: Aff [ done :: { n :: Int } ]) lifecycle' :: PUI Bare [ go :: Paced ] [ done :: { n :: Int } ]
    reg <- bare built
    leg <- reg \_ -> pure (pure unit)
    gesture <- gesturing (Milliseconds 10.0) (\on -> Ref.modify_ (_ <> [ on ]) withheld) (leg (inj (Proxy :: Proxy "go") { ms: 0.0, n: 1 }))
    gesture
    -- two waits: timers set while the tests above still run fire late and
    -- in no order across durations, the second is set once they have
    launchAff_ do
      delay (Milliseconds 20.0)
      delay (Milliseconds 20.0)
      liftEffect $ Ref.read withheld >>= assertEqual "completion: a run that fails lets its source go" [ true, false ]

  do
    withheld <- Ref.new ([] :: Array Boolean)
    emitted <- Ref.new 0
    gesture <- gesturing (Milliseconds 10.0) (\on -> Ref.modify_ (_ <> [ on ]) withheld) (Ref.modify_ (_ + 1) emitted $> pure unit)
    gesture
    gesture
    Ref.read emitted >>= assertEqual "gesture/quantum: a second gesture inside the quantum is dropped" 1
    launchAff_ do
      delay (Milliseconds 20.0)
      delay (Milliseconds 20.0)
      liftEffect gesture
      liftEffect $ Ref.read emitted >>= assertEqual "gesture/quantum: one after it is emitted" 2
      liftEffect $ Ref.read withheld >>= assertEqual "gesture/quantum: withheld for the quantum, let go, withheld again" [ true, false, true ]

  -- the answer crosses a collection: a row's emission that feeds a run
  -- after the list is over when that run is
  do
    withheld <- Ref.new ([] :: Array Boolean)
    rowProp <- Ref.new Nothing
    let
      row = PUI (pure \prop -> Ref.write (Just prop) rowProp $> \_ -> pure (pure unit)) :: PUI Bare Unit Paced
      PUI built = rmap (\(Tuple (_ :: String) p) -> inj (Proxy :: Proxy "go") p) (gathering row) >>> action @"go" paced lifecycle'
        :: PUI Bare (Array (Tuple String Unit)) [ done :: { n :: Int } ]
    reg <- bare built
    leg <- reg \_ -> pure (pure unit)
    _ <- leg [ Tuple "a" unit ]
    gesture <- gesturing (Milliseconds 10.0) (\on -> Ref.modify_ (_ <> [ on ]) withheld) (Ref.read rowProp >>= foldMap (_ $ { ms: 60.0, n: 1 }))
    gesture
    launchAff_ do
      delay (Milliseconds 30.0)
      liftEffect $ Ref.read withheld >>= assertEqual "completion/keyed: a row's source is withheld while the run after the list is out" [ true ]
      delay (Milliseconds 80.0)
      liftEffect $ Ref.read withheld >>= assertEqual "completion/keyed: and let go when it is over" [ true, false ]

  -- the answer crosses the gate: a step that emits answers with what the
  -- emitted row left running, a step that withholds answers complete, and
  -- a contribution held inside a feed leaves its answer to the feed
  do
    laterA <- Ref.new Nothing
    held <- Ref.new ([] :: Array Boolean)
    let
      complete :: Answer -> Effect Boolean
      complete aff = do
        over' <- Ref.new false
        launchAff_ (aff *> liftEffect (Ref.write true over'))
        Ref.read over'
      a = PUI (pure \prop -> Ref.write (Just prop) laterA $> \i -> (prop { a: i.a } >>= complete >>= \c -> Ref.modify_ (_ <> [ c ]) held) $> pure unit)
        :: PUI Bare { a :: Int, b :: Int } { a :: Int }
      b = PUI (pure \prop -> pure \i -> prop { b: i.b }) :: PUI Bare { a :: Int, b :: Int } { b :: Int }
      slow = PUI (pure \_ -> pure \_ -> pure (delay (Milliseconds 40.0))) :: PUI Bare { a :: Int, b :: Int } {}
      PUI built = recordToRecord a b >>> slow
    reg <- bare built
    leg <- reg \_ -> pure (pure unit)
    (Ref.read laterA >>= foldMap (_ $ { a: 1 }) >>= complete) >>= assertEqual "completion/gate: a contribution the gate withholds leaves nothing running" true
    fedOver <- Ref.new false
    leg { a: 1, b: 2 } >>= \fed -> launchAff_ (fed *> liftEffect (Ref.write true fedOver))
    Ref.read fedOver >>= assertEqual "completion/gate: a feed answers with what the row it emitted left running" false
    Ref.read held >>= assertEqual "completion/gate: a contribution held inside the feed leaves its answer to the feed" [ true ]
    (Ref.read laterA >>= foldMap (_ $ { a: 5 }) >>= complete) >>= assertEqual "completion/gate: a contribution that emits answers with what its row left running" false
    launchAff_ do
      delay (Milliseconds 80.0)
      liftEffect $ Ref.read fedOver >>= assertEqual "completion/gate: and the answer is over when the run is" true

  -- the same gate under a collection: the gathered vector's emission
  do
    laterRow <- Ref.new Nothing
    let
      complete :: Answer -> Effect Boolean
      complete aff = do
        over' <- Ref.new false
        launchAff_ (aff *> liftEffect (Ref.write true over'))
        Ref.read over'
      row = PUI (pure \prop -> Ref.write (Just prop) laterRow $> \i -> prop i) :: PUI Bare { k :: String, v :: Int } { k :: String, v :: Int }
      slow = PUI (pure \_ -> pure \_ -> pure (delay (Milliseconds 40.0))) :: PUI Bare (Array { k :: String, v :: Int }) {}
      PUI built = acted @"k" row >>> slow
    reg <- bare built
    leg <- reg \_ -> pure (pure unit)
    (leg [ { k: "a", v: 1 } ] >>= complete) >>= assertEqual "completion/acted: a feed answers with what the vector it gathered left running" false
    (Ref.read laterRow >>= foldMap (_ $ { k: "a", v: 2 }) >>= complete) >>= assertEqual "completion/acted: and so does an element's edit" false

  -- a dialog's answer is the whole of the dialog: over when it has been
  -- decided, cancelled or dismissed and what its emission started is over
  do
    let
      dialog = do
        decideRef <- Ref.new (pure (pure unit))
        cancelRef <- Ref.new (pure unit)
        dismissRef <- Ref.new (pure unit)
        closes <- Ref.new 0
        let
          wiring = variantToVariantLeaf
            { open: pure unit
            , close: Ref.modify_ (_ + 1) closes
            , content: \prop -> prop 7 $> \_ -> pure (pure unit)
            , reports: \decided -> Ref.write decided decideRef
            , cancels: \cancelled -> Ref.write cancelled cancelRef
            , dismissed: \dismissed -> Ref.write dismissed dismissRef
            }
        over' <- Ref.new false
        opened <- wiring \_ -> pure (delay (Milliseconds 30.0))
        opened 7 >>= \answer -> launchAff_ (answer *> liftEffect (Ref.write true over'))
        pure { decide: join (Ref.read decideRef), cancel: join (Ref.read cancelRef), dismiss: join (Ref.read dismissRef), over: Ref.read over' }
    decided <- dialog
    decided.over >>= assertEqual "completion/dialog: an open dialog is not over" false
    _ <- decided.decide
    decided.over >>= assertEqual "completion/dialog: decided, it is not over while what its emission started runs" false
    cancelled <- dialog
    cancelled.cancel
    cancelled.over >>= assertEqual "completion/dialog: cancelled, it is over" true
    dismissed <- dialog
    dismissed.dismiss
    dismissed.over >>= assertEqual "completion/dialog: dismissed by the platform, it is over" true
    launchAff_ do
      delay (Milliseconds 60.0)
      liftEffect $ decided.over >>= assertEqual "completion/dialog: decided, it is over when what its emission started is" true

  -- a leaf answers its feed with what its echo left running
  do
    over' <- Ref.new false
    leaf <- recordToRecordLeaf { show: \(_ :: Int) -> pure unit, held: pure false, reports: \_ -> pure unit, read: pure } \_ -> pure (delay (Milliseconds 30.0))
    leaf 1 >>= \answer -> launchAff_ (answer *> liftEffect (Ref.write true over'))
    Ref.read over' >>= assertEqual "completion/leaf: a display's echo carries back what follows it" false

  -- == A row re-presented beside itself (`derivation`, `derived`): the ==
  -- == derived fields computed at each feed, in one row, inside only. ==
  do
    ins <- Ref.new ([] :: Array { n :: Int, thrice :: Int, twice :: Int })
    prop <- Ref.new Nothing
    outs <- Ref.new ([] :: Array { n :: Int })
    d <- handles
      ( derived
          (recordToRecord (derivation @"twice" (\r -> r.n * 2)) (derivation @"thrice" (\r -> r.n * 3)))
          (echoProbe identity ins prop) :: PUI Bare { n :: Int } { n :: Int }
      )
    d.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    d.toUser { n: 5 }
    Ref.read ins >>= assertEqual "derived: computed at the feed, both fields in one row" [ { n: 5, thrice: 15, twice: 10 } ]
    Ref.read outs >>= assertEqual "derived: the feed is answered without them" [ { n: 5 } ]
    fire prop { n: 6, thrice: 15, twice: 10 }
    Ref.read outs >>= assertEqual "derived: an edit leaves without them" [ { n: 5 }, { n: 6 } ]
    d.toUser { n: 7 }
    Ref.read ins >>= assertEqual "derived: re-fed, computed again" [ { n: 5, thrice: 15, twice: 10 }, { n: 7, thrice: 21, twice: 14 } ]
    Ref.read outs >>= assertEqual "derived: answered once per feed" [ { n: 5 }, { n: 6 }, { n: 7 } ]

  -- == A fact beside the state (`reading`, `stamping`): read at the    ==
  -- == feed or as the emitted case leaves, followed with no turn.     ==
  do
    fact <- Ref.new 1
    changed <- Ref.new (Nothing :: Maybe (Effect Unit))
    let
      now = Ref.read fact
      follow tell = Ref.write (Just tell) changed $> Ref.write Nothing changed
      change n = Ref.write n fact *> (Ref.read changed >>= traverse_ identity)
    ins <- Ref.new ([] :: Array { f :: Int, n :: Int })
    prop <- Ref.new Nothing
    outs <- Ref.new ([] :: Array { n :: Int })
    r <- handles (reading @"f" now follow (echoProbe identity ins prop) :: PUI Bare { n :: Int } { n :: Int })
    r.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    r.toUser { n: 5 }
    Ref.read ins >>= assertEqual "reading: read at the feed" [ { f: 1, n: 5 } ]
    Ref.read outs >>= assertEqual "reading: the row leaves without the fact" [ { n: 5 } ]
    change 2
    Ref.read ins >>= assertEqual "reading: a change re-feeds the row last fed, the fact read again" [ { f: 1, n: 5 }, { f: 2, n: 5 } ]
    Ref.read outs >>= assertEqual "reading: nothing leaves on a change" [ { n: 5 } ]
    fire prop { f: 9, n: 6 }
    Ref.read outs >>= assertEqual "reading: an edit leaves without the fact" [ { n: 5 }, { n: 6 } ]

  do
    fact <- Ref.new 3
    changed <- Ref.new (Nothing :: Maybe (Effect Unit))
    let follow tell = Ref.write (Just tell) changed $> Ref.write Nothing changed
    prop <- Ref.new Nothing
    outs <- Ref.new ([] :: Array { f :: Int, n :: Int })
    s <- handles (stamping @"f" @"go" (Ref.read fact) follow (probe prop) :: PUI Bare {} [ go :: { f :: Int, n :: Int } ])
    s.fromUser \v -> Ref.modify_ (_ <> [ match { go: identity } v ]) outs
    Ref.read changed >>= assertEqual "stamping: the fact is followed from registration" true <<< isJust
    fire prop (.go { n: 1 })
    Ref.write 4 fact
    fire prop (.go { n: 2 })
    Ref.read outs >>= assertEqual "stamping: each emitted case carries the fact as it leaves" [ { f: 3, n: 1 }, { f: 4, n: 2 } ]

  -- == Every script to a bound, exhaustively — test/Exhaustive.purs. ==
  Exhaustive.run


-- The reachable parallel-merge shape: two operands owning disjoint labels —
-- what a merge of sources is; an application
-- merging two `focusField @l` editors cannot build it, since both would own the
-- whole row.
disjointOperands :: PUI Bare { s :: Int } { a :: Int, b :: Int }
disjointOperands = recordToRecord (rmap (\r -> { a: r.s }) idProbe) (rmap (\r -> { b: r.s + 100 }) idProbe)
  where
  idProbe :: PUI Bare { s :: Int } { s :: Int }
  idProbe = identity

type Paced = { ms :: Number, n :: Int }

paced :: Paced -> Aff [ done :: { n :: Int } ]
paced { ms, n } = delay (Milliseconds ms) $> inj (Proxy :: Proxy "done") { n }

lifecycle :: Ref.Ref (Array String) -> PUI Bare [ started :: {}, ended :: {} ] {}
lifecycle logRef = fromHandles $ pure
  { toUser: \v -> Ref.modify_ (_ <> [ match { started: \_ -> "started", ended: \_ -> "ended" } v ]) logRef
  , fromUser: \_ -> pure unit
  }

lifecycle' :: PUI Bare [ started :: {}, ended :: {} ] {}
lifecycle' = fromHandles $ pure { toUser: \_ -> pure unit, fromUser: \_ -> pure unit }

-- An action whose `Aff` is pure, under a silent indicator.
answering :: forall @l a v w. IsSymbol l => Cons l a () v => (a -> [ | w ]) -> PUI Bare [ | v ] [ | w ]
answering f = action @l (pure <<< f) lifecycle'
