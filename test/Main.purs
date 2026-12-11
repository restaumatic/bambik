module Test.Main where

import Prelude

import Data.Array (filter, last, length, nub, uncons, (!!))
import Data.String as String
import Data.Either (Either(..))
import Data.Foldable (foldMap, foldl, for_, traverse_)
import Data.Lens (over, set, view)
import Data.Maybe (Maybe(..), isJust)
import Data.Profunctor.Choice (left, right)
import Data.Profunctor.Cochoice (unleft, unright)
import Data.Profunctor.Costrong (unfirst)
import Data.Profunctor.Strong (first)
import Data.Lens.Colens (colens)
import Data.Lens.Coprism (coprism)
import Data.Lens.Coreel (coreel)
import Data.Lens.Coshutter (coshutter)
import Data.Profunctor.Coresolving (coresolve)
import Data.Profunctor.Coretaining (coretain)
import Data.Profunctor.Row.RecordToRecord (focusField, recordToRecord, onField)
import Data.Profunctor.Row.VariantToRecord (copaired, variantToRecord)
import Data.Profunctor.Row.RecordToVariant (joined, ownedCases)
import Data.Profunctor.Row.VariantToVariant (focusCase, onCase, onCases, variantToVariant)
import Data.Tuple (Tuple(..), fst)
import Data.Time.Duration (Milliseconds(..))
import Data.Profunctor (dimap, lcmap, rmap)
import Data.Profunctor.Row (atCase, atField, toCase, toField)
import Data.Profunctor.Keyed (keyRestored, keyed)
import Data.Profunctor.Keyed.Gathering (gathering)
import Data.Ordering (invert)
import Data.Structural (withStructuralEq, withStructuralOrd)
import Record as Record
import Type.Proxy (Proxy(..))
import Data.Profunctor.Retaining (retain)
import Data.Variant (expand, inj, match)
import Data.Variant.Case (caseText)
import Effect (Effect)
import Effect.Aff (Aff, delay, launchAff_)
import Effect.Class (liftEffect)
import Effect.Exception (throw)
import Effect.Ref as Ref
import Test.Observing (fromHandles, handles)
import PUI (PUI(..), recordToRecordLeaf, variantToVariantLeaf, action, gesturing, load, derivation, derived, ScopeState(..), accumulatedOf, accumulatedOn, acted, actedAt, actedOf, actedWithin, announce, dispatchedOf, editsOf, gathered, gatheredOf, cancelScope, begun, capture, closed, cue, fold, foldInto, folding, inScope, landed, looped, newScope, reading, resolveFor, resumeScope, seeded, stamping, stampingEdits, suspendScope, stepped, ticks, unanswering, with)
import PUI (acknowledged, continued, introduced, modalOver, supplied) as PUI
import Unsafe.Coerce (unsafeCoerce)
import Test.Exhaustive as Exhaustive

assertEqual :: forall a. Eq a => Show a => String -> a -> a -> Effect Unit
assertEqual msg expected actual =
  when (expected /= actual) $
    void $ throw (msg <> ": expected " <> show expected <> " but got " <> show actual)

-- A PUI Effect operand whose user-output leg the test fires by hand: it ignores
-- toUser and stores the callback the merge registers via fromUser.
probe :: forall i o. Ref.Ref (Maybe (o -> Effect Unit)) -> PUI Effect i o
probe propRef = fromHandles $ pure
  { toUser: \_ -> pure unit
  , fromUser: \prop -> Ref.write (Just prop) propRef
  }

fire :: forall o. Ref.Ref (Maybe (o -> Effect Unit)) -> o -> Effect Unit
fire propRef o = do
  mProp <- Ref.read propRef
  for_ mProp \prop -> prop o

-- A probe that additionally records what its user-input leg receives.
probeIO :: forall i o. Ref.Ref (Array i) -> Ref.Ref (Maybe (o -> Effect Unit)) -> PUI Effect i o
probeIO insRef propRef = fromHandles $ pure
  { toUser: \i -> Ref.modify_ (_ <> [ i ]) insRef
  , fromUser: \prop -> Ref.write (Just prop) propRef
  }

-- A probe that logs each feed under a tag into a shared log (so the order of
-- feeds across operands is observable) and can be fired by hand.
logged :: forall i o. Show i => String -> Ref.Ref (Array String) -> Ref.Ref (Maybe (o -> Effect Unit)) -> PUI Effect i o
logged tag logRef propRef = fromHandles $ pure
  { toUser: \i -> Ref.modify_ (_ <> [ tag <> show i ]) logRef
  , fromUser: \prop -> Ref.write (Just prop) propRef
  }

-- A probe that answers each feed through `f` (the record-side citizen
-- protocol: every feed echoes) and can also be fired by hand — the `g` the
-- seeded ×-retraction law quantifies over.
echoProbe :: forall i o. (i -> o) -> Ref.Ref (Array i) -> Ref.Ref (Maybe (o -> Effect Unit)) -> PUI Effect i o
echoProbe f insRef propRef = fromHandles $ pure
  { toUser: \i -> do
      Ref.modify_ (_ <> [ i ]) insRef
      mProp <- Ref.read propRef
      for_ mProp \prop -> prop (f i)
  , fromUser: \prop -> Ref.write (Just prop) propRef
  }

-- Collapse consecutive duplicates — the quotient feed-idempotence licenses:
-- laws over inner feed streams are stated up to it
-- (doc/observational-semantics.md).
dedupConsecutive :: forall a. Eq a => Array a -> Array a
dedupConsecutive = foldl (\acc x -> if last acc == Just x then acc else acc <> [ x ]) []

-- `xs` is a subsequence of `ys` — the refinement order `⊑` on streams: the
-- withholding side emits what the other emits, possibly fewer
-- (doc/observational-semantics.md §2).
-- A refinement of its argument: the same component minus its first
-- emission — the `p ⊑ p'` witness at the shapes where no gate supplies one.
quieter :: forall i o. PUI Effect i o -> PUI Effect i o
quieter g = fromHandles do
  inner <- handles g
  spoken <- Ref.new false
  pure
    { toUser: inner.toUser
    , fromUser: \prop -> inner.fromUser \o -> do
        already <- Ref.read spoken
        if already then prop o else Ref.write true spoken
    }

-- The probe carrier's click: an occurrence carrying nothing, whatever the
-- feed — `PUI.Web.occurrences` without the DOM. `joined` around it is the
-- derivation every vocabulary emitter is (`PUI.Web.replayed`).
clickSource :: forall i. Ref.Ref (Maybe (Effect Unit)) -> PUI Effect i [ clicked :: {} ]
clickSource trigger = fromHandles $ pure
  { toUser: \_ -> pure unit
  , fromUser: \prop -> Ref.write (Just (prop (.clicked {}))) trigger
  }

click :: Ref.Ref (Maybe (Effect Unit)) -> Effect Unit
click trigger = Ref.read trigger >>= \act -> for_ act identity

isSubsequence :: forall a. Eq a => Array a -> Array a -> Boolean
isSubsequence xs ys = case uncons xs, uncons ys of
  Nothing, _ -> true
  _, Nothing -> false
  Just x, Just y -> isSubsequence (if x.head == y.head then x.tail else xs) y.tail

-- A **node-wrapping** ocular: a construction-time effect (here, a build log)
-- and untouched channels — the shape of every design-system decorator. The
-- admission law `ocular (first w) = first (ocular w)` holds for exactly this
-- shape.
wrappingOcular :: forall a b. Ref.Ref Int -> PUI Effect a b -> PUI Effect a b
wrappingOcular builds w = fromHandles do
  Ref.modify_ (_ + 1) builds
  handles w

-- A **capturing** decorator: observes the emission channel (here, counts it).
-- Still a natural transformation, but not an ocular — it sees what a gate
-- drops, so the admission law fails before priming (the module header's
-- "a decorator that captures … breaks these").
capturingDecorator :: forall a b. Ref.Ref Int -> PUI Effect a b -> PUI Effect a b
capturingDecorator seen w = fromHandles do
  w' <- handles w
  pure { toUser: w'.toUser, fromUser: \prop -> w'.fromUser \b -> Ref.modify_ (_ + 1) seen *> prop b }

-- An element probe for the container action: `acted` instantiates the wrapped
-- UI component once per key, so each instantiation registers its own channel legs in
-- the roster (build order) and bumps the build counter — making instance reuse
-- (identity-follows-key) and per-element firing observable at the value level.
type ElemHandle i o = { ins :: Ref.Ref (Array i), prop :: Ref.Ref (Maybe (o -> Effect Unit)) }

elemProbe :: forall i o. Ref.Ref Int -> Ref.Ref (Array (ElemHandle i o)) -> PUI Effect i o
elemProbe builds roster = fromHandles do
  Ref.modify_ (_ + 1) builds
  ins <- Ref.new []
  propR <- Ref.new Nothing
  Ref.modify_ (_ <> [ { ins, prop: propR } ]) roster
  pure
    { toUser: \i -> Ref.modify_ (_ <> [ i ]) ins
    , fromUser: \prop -> Ref.write (Just prop) propR
    }

-- a display probe: echoes every feed (the ×→× law), re-emits on fireElem
displayProbe :: forall i. Ref.Ref Int -> Ref.Ref (Array (ElemHandle i i)) -> PUI Effect i i
displayProbe builds roster = fromHandles do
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

fireElem :: forall i o. Ref.Ref (Array (ElemHandle i o)) -> Int -> o -> Effect Unit
fireElem roster n o = do
  handles <- Ref.read roster
  for_ (handles !! n) \h -> fire h.prop o

main :: Effect Unit
main = do
  -- field = the value-level single-field lens — get / set / over.
  assertEqual "focusField/view" 7 (view (focusField @"foo") { foo: 7, bar: "x" })
  assertEqual "focusField/set" { foo: 9, bar: "x" } (set (focusField @"foo") 9 { foo: 7, bar: "x" })
  assertEqual "focusField/over" { foo: 14, bar: "x" } (over (focusField @"foo") (_ * 2) { foo: 7, bar: "x" })

  -- onField: the stage's output inserted as field l, the fed row passing —
  -- onCase's mirror (the lens whose getter is identity).
  assertEqual "onField: the row plus the computed field"
    { x: 1, n: 2 }
    (onField @"n" (\r -> r.x + 1) { x: 1 })

  -- toCase: a bare output introduced as case l at the closed singleton row;
  -- over a record-reading component it is the ×→+ merge pinned at its unit.
  assertEqual "toCase over a record-reading component"
    (.total 8 :: [ total :: Int ])
    (toCase @"total" (\r -> r.a + r.b) { a: 3, b: 5 })
  assertEqual "toCase"
    (.picked 7 :: [ picked :: Int ])
    (toCase @"picked" _.key { key: 7, label: "x" })

  -- The pure shapes' single-label grid on (->): focus (above, and
  -- focusCase below) and the two halves of the closed-singleton iso
  -- (`at` on the input, `to` on the output), each word mirrored across
  -- records and variants.
  assertEqual "atField" 8 (atField @"n" (_ * 2) { n: 4 })
  assertEqual "atCase" 8 (atCase @"n" (_ * 2) (.n 4))
  assertEqual "toField" { n: 8 } (toField @"n" (_ * 2) 4)
  assertEqual "atField >>> toField = identity at the closed singleton" { n: 4 } ((atField @"n" >>> toField @"n") identity { n: 4 })
  assertEqual "atCase >>> toCase = identity at the closed singleton" (.n 4 :: [ n :: Int ]) ((atCase @"n" >>> toCase @"n") identity (.n 4))
  -- at the closed singleton a focus is its two halves: focusField @l =
  -- toField @l <<< atField @l, focusCase @l = toCase @l <<< atCase @l
  assertEqual "focusField at the closed singleton = toField <<< atField"
    (focusField @"n" (_ * 2) { n: 4 })
    ((toField @"n" <<< atField @"n") (_ * 2) { n: 4 })
  assertEqual "focusCase at the closed singleton = toCase <<< atCase"
    (focusCase @"n" (_ * 2) (.n 4) :: [ n :: Int ])
    ((toCase @"n" <<< atCase @"n") (_ * 2) (.n 4))

  -- fold @l f: one case folding into the model it lands on, the faceless
  -- leaf (`unshown @l # folding @l f`) — on the carrier, where the folds of
  -- a loop run. What it releases is a step, `f` itself, so the probes below
  -- apply it to a row of their own (`rmap (_ $ row)`); the payload, the
  -- view model its emitter replayed, is not read. At `capture @l` the
  -- payload is the row: the closed singleton unwrapped, an iso with
  -- toCase @l identity both ways
  do
    outs <- Ref.new ([] :: Array { count :: Int })
    m <- handles (rmap (_ $ { count: 3 }) (fold @"Count" (\r -> r { count = r.count + 1 })) :: PUI Effect [ "Count" :: { count :: Int } ] { count :: Int })
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser (."Count" { count: 100 })
    Ref.read outs >>= assertEqual "fold: f of the model it lands on is the released row, the payload unread" [ { count: 4 } ]
  -- the status is fed the event, never the fold's result
  do
    ins <- Ref.new ([] :: Array [ "Count" :: { count :: Int } ])
    propRef <- Ref.new Nothing
    m <- handles (rmap (_ $ {}) (folding @"Count" (\{ event: r } -> r { count = r.count + 1 }) (probeIO ins propRef)) :: PUI Effect [ "Count" :: { count :: Int } ] { count :: Int })
    m.fromUser \_ -> pure unit
    m.toUser (."Count" { count: 3 })
    Ref.read ins >>= assertEqual "fold: the status is fed the event" [ ."Count" { count: 3 } ]
  do
    outs <- Ref.new ([] :: Array { count :: Int })
    m <- handles (rmap (_ $ {}) (capture @"Count") :: PUI Effect [ "Count" :: { count :: Int } ] { count :: Int })
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser (."Count" { count: 5 })
    Ref.read outs >>= assertEqual "fold/identity: the closed singleton unwrapped to its row" [ { count: 5 } ]
  do
    outs <- Ref.new ([] :: Array { count :: Int })
    m <- handles (landed (toCase @"Count" identity >>> capture @"Count") :: PUI Effect { count :: Int } { count :: Int })
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser { count: 5 }
    Ref.read outs >>= assertEqual "fold/section" [ { count: 5 } ]
  do
    outs <- Ref.new ([] :: Array [ "Count" :: { count :: Int } ])
    m <- handles (rmap (_ $ {}) (capture @"Count") >>> toCase @"Count" identity :: PUI Effect [ "Count" :: { count :: Int } ] [ "Count" :: { count :: Int } ])
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser (."Count" { count: 5 })
    Ref.read outs >>= assertEqual "fold/retraction" [ ."Count" { count: 5 } ]
  -- two folds of one loop merge at +→×: each releases the whole row, the
  -- latest contribution winning (the copairing of the coproduct)
  do
    outs <- Ref.new ([] :: Array { n :: Int })
    m <- handles (rmap (_ $ { n: 5 }) (copaired
      (fold @"A" (\r -> r { n = r.n + 1 }) :: PUI Effect [ "A" :: {} ] ({ n :: Int } -> { n :: Int }))
      (fold @"B" (\r -> r { n = r.n * 2 }) :: PUI Effect [ "B" :: {} ] ({ n :: Int } -> { n :: Int }))))
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser (."A" {})
    m.toUser (."B" {})
    Ref.read outs >>= assertEqual "fold/merge: each fold releases the whole row" [ { n: 6 }, { n: 10 } ]
  -- folding (const x), a reset: the row released is x whatever the
  -- payload, and the status is still fed the event
  do
    outs <- Ref.new ([] :: Array { count :: Int })
    ins <- Ref.new ([] :: Array [ "New game" :: { count :: Int } ])
    propRef <- Ref.new Nothing
    m <- handles (rmap (_ $ {}) (folding @"New game" (const { count: 0 }) (probeIO ins propRef)) :: PUI Effect [ "New game" :: { count :: Int } ] { count :: Int })
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser (."New game" { count: 7 })
    Ref.read outs >>= assertEqual "folding/const: x is the released row" [ { count: 0 } ]
    Ref.read ins >>= assertEqual "folding/const: the status is fed the event" [ ."New game" { count: 7 } ]

  -- stepped: the event path as one line of the body. What a path releases
  -- is a step; the line passes every row it is fed (passage) and lands a
  -- step on the row it was last fed (landing) — the model as it is when
  -- the event arrives. Before any feed nothing lands (`Strong`'s gate).
  do
    trigger <- Ref.new Nothing
    outs <- Ref.new ([] :: Array { n :: Int })
    m <- handles (stepped (clickSource trigger >>> foldInto @"clicked" (\{ model } -> model { n = model.n + 1 })) :: PUI Effect { n :: Int } { n :: Int })
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    click trigger
    Ref.read outs >>= assertEqual "stepped: an occurrence before any feed lands on nothing" []
    m.toUser { n: 1 }
    Ref.read outs >>= assertEqual "stepped/passage: a feed is answered with the row fed, once" [ { n: 1 } ]
    click trigger
    m.toUser { n: 10 }
    click trigger
    Ref.read outs >>= assertEqual "stepped/landing: each occurrence lands on the row last fed" [ { n: 1 }, { n: 2 }, { n: 10 }, { n: 11 } ]
  -- a fold under stepped lands on the row last fed too: its payload, the
  -- view model its emitter replayed, may be an earlier row and is not read
  do
    propRef <- Ref.new Nothing
    ins <- Ref.new ([] :: Array { count :: Int })
    outs <- Ref.new ([] :: Array { count :: Int })
    m <- handles (stepped (probeIO ins propRef >>> fold @"Count" (\r -> r { count = r.count + 1 })) :: PUI Effect { count :: Int } { count :: Int })
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser { count: 3 }
    m.toUser { count: 10 }
    Ref.read propRef >>= traverse_ (_ $ (."Count" { count: 3 }))
    Ref.read outs >>= assertEqual "stepped: a fold lands on the row last fed, not on the row its event replayed" [ { count: 3 }, { count: 10 }, { count: 11 } ]
  -- landed: the bare landing, for a path before the knot — it answers no
  -- feed and may change the row's type; the model a late outcome lands on
  -- is the row last fed, the payload carrying the stale one beside it
  do
    propRef <- Ref.new Nothing
    ins <- Ref.new ([] :: Array { n :: Int })
    outs <- Ref.new ([] :: Array { seen :: Int, landed :: Int })
    m <- handles (landed (probeIO ins propRef >>> foldInto @"done" (\{ event, model } -> { seen: event.n, landed: model.n })) :: PUI Effect { n :: Int } { seen :: Int, landed :: Int })
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser { n: 1 }
    m.toUser { n: 2 }
    Ref.read outs >>= assertEqual "landed: a feed is answered by nothing" []
    Ref.read propRef >>= traverse_ (_ $ (.done { n: 1 }))
    Ref.read outs >>= assertEqual "landed: an outcome computed from an earlier row lands on the row last fed" [ { seen: 1, landed: 2 } ]
  -- one knot: an edit above an event path travels down the body as a row,
  -- the path passes it, and it re-enters at the knot — so the event that
  -- follows lands on the edited row, and the knot releases each model once.
  -- Under the bare landing the edit stops at the path: the knot releases
  -- nothing until an event.
  do
    editRef <- Ref.new Nothing
    eventRef <- Ref.new Nothing
    shown <- Ref.new ([] :: Array { n :: Int })
    outs <- Ref.new ([] :: Array { n :: Int })
    let
      editor :: PUI Effect { n :: Int } { n :: Int }
      editor = fromHandles $ pure
        { toUser: \i -> fire editRef i
        , fromUser: \prop -> Ref.write (Just prop) editRef
        }
    m <- handles (looped (editor >>> stepped (probeIO shown eventRef >>> fold @"Bump" (\r -> r { n = r.n + 1 }))) :: PUI Effect { n :: Int } { n :: Int })
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser { n: 1 }
    fire editRef { n: 5 }
    Ref.read outs >>= assertEqual "one knot: an edit above an event path reaches the knot at once" [ { n: 1 }, { n: 5 } ]
    fire eventRef (."Bump" { n: 1 })
    Ref.read outs >>= assertEqual "one knot: the event lands on the edited row" [ { n: 1 }, { n: 5 }, { n: 6 } ]
  do
    editRef <- Ref.new Nothing
    eventRef <- Ref.new Nothing
    shown <- Ref.new ([] :: Array { n :: Int })
    outs <- Ref.new ([] :: Array { n :: Int })
    let
      editor :: PUI Effect { n :: Int } { n :: Int }
      editor = fromHandles $ pure
        { toUser: \i -> fire editRef i
        , fromUser: \prop -> Ref.write (Just prop) editRef
        }
    m <- handles (looped (editor >>> landed (probeIO shown eventRef >>> fold @"Bump" (\r -> r { n = r.n + 1 }))) :: PUI Effect { n :: Int } { n :: Int })
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser { n: 1 }
    fire editRef { n: 5 }
    Ref.read outs >>= assertEqual "bare landing: an edit above the path does not reach the knot" []

  -- caseText (label-is-copy): caseText (inj @l a) = reflectSymbol (Proxy @l) —
  -- the case label of a variant value, verbatim, whichever case is inhabited.
  assertEqual "caseText" "Medium roast" (caseText (."Medium roast" {} :: [ "Light roast" :: {}, "Medium roast" :: {} ]))
  assertEqual "caseText/other case" "Light roast" (caseText (."Light roast" {} :: [ "Light roast" :: {}, "Medium roast" :: {} ]))

  -- Data.Profunctor.Keyed: the label forms' two halves — a row beside its
  -- identity field, and the key written back over whatever an element
  -- emitted there.
  assertEqual "keyed/pairs a row with its field" (Tuple 7 { id: 7, title: "a" }) (keyed @"id" { id: 7, title: "a" })
  assertEqual "keyed/keyRestored <<< keyed = identity" { id: 7, title: "a" } (keyRestored @"id" (keyed @"id" { id: 7, title: "a" }))
  assertEqual "keyed/a forged key is replaced" { id: 7, title: "b" } (keyRestored @"id" (Tuple 7 { id: 99, title: "b" }))

  -- Data.Structural: equality and order by structure, no instance asked —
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

  -- == Zero-field operands (L6): a contribution of zero fields is no ==
  -- == contribution, so a wire, a silent display and an announcing one ==
  -- == are one operand. ==

  -- ×→× zero-field law: an operand owning zero fields is **pre-satisfied** — its
  -- only possible contribution is the informationless {}, so the gate must
  -- not wait for it. Sharper than a wire beside it: this operand never emits
  -- at all, where the wire echoes. It is what lets a vocabulary merge `{}`-output
  -- chrome beside the fields it owns (L6's zero-field clause).
  do
    gProp <- Ref.new Nothing
    silentProp <- Ref.new Nothing
    outs <- Ref.new ([] :: Array { a :: Int })
    m <- handles (recordToRecord (probe silentProp :: PUI Effect {} {}) (probe gProp :: PUI Effect {} { a :: Int }))
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    fire gProp { a: 3 }
    Ref.read outs >>= assertEqual "zero-field law ×→×: a zero-field operand never starves the gate" [ { a: 3 } ]

  -- ×→× zero-participant answer: when *no* operand owns a field the merge's
  -- row is the empty one, always known, so a feed is answered by it exactly
  -- once — whether both operands echo, one does, or neither (Answer,
  -- preserved) — and nothing is released at registration, where there is
  -- no feed. Before 2026-09-23 such a merge never answered at all.
  do
    let
      zeroFieldMerge :: PUI Effect { a :: Int } {} -> PUI Effect { a :: Int } {} -> Effect { registered :: Array {}, fed :: Array {} }
      zeroFieldMerge l r = do
        m <- handles (recordToRecord l r :: PUI Effect { a :: Int } {})
        outs <- Ref.new ([] :: Array {})
        m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
        registered <- Ref.read outs
        m.toUser { a: 1 }
        m.toUser { a: 1 }
        fed <- Ref.read outs
        pure { registered, fed }
    ins <- Ref.new []
    both <- join $ zeroFieldMerge <$> (echoProbe (const {}) ins <$> Ref.new Nothing) <*> (echoProbe (const {}) ins <$> Ref.new Nothing)
    assertEqual "zero-participant ×→×: nothing at registration" [] both.registered
    assertEqual "zero-participant ×→×: two echoing operands, one answer per feed" [ {}, {} ] both.fed
    neither <- join $ zeroFieldMerge <$> (probe <$> Ref.new Nothing) <*> (probe <$> Ref.new Nothing)
    assertEqual "zero-participant ×→×: silent operands, still one answer per feed" [ {}, {} ] neither.fed

  -- +→× zero-participant quiet: a dispatched occurrence owes nothing, so the
  -- same empty-row gate stays quiet there.
  do
    p1 <- Ref.new Nothing
    p2 <- Ref.new Nothing
    outs <- Ref.new ([] :: Array {})
    m <- handles (copaired (probe p1 :: PUI Effect [ x :: Unit ] {}) (probe p2 :: PUI Effect [ y :: Unit ] {}))
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser (.x unit)
    m.toUser (.y unit)
    Ref.read outs >>= assertEqual "zero-participant +→×: a dispatched occurrence is owed nothing" []

  -- ×→× runtime-exactness: the operands are fed the merge's whole row, so an
  -- operand that rebuilds its output from its input (a record update, an
  -- `rmap` over the fed row) can emit an object runtime-carrying stale
  -- copies of *sibling* fields while typed at its own narrow row. The gate
  -- must trim to the declared output row, so the stale copy cannot shadow
  -- the sibling's genuine contribution in the left-biased union. The one
  -- shape whose `exact` is a trim: the other three share their output row.
  do
    p1Prop <- Ref.new Nothing
    p2Prop <- Ref.new Nothing
    outs <- Ref.new ([] :: Array { a :: Int, b :: String })
    m <- handles (recordToRecord
      (probe p1Prop :: PUI Effect {} { a :: Int })
      (probe p2Prop :: PUI Effect {} { b :: String }))
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    fire p2Prop { b: "fresh" }
    fire p1Prop (unsafeCoerce { a: 1, b: "stale" } :: { a :: Int })
    Ref.read outs >>= assertEqual "×→× exactness: stale runtime sibling must not shadow" [ { a: 1, b: "fresh" } ]

  -- +→× copairing: each operand releases the whole shared row, forwarded
  -- as it comes — no gate, nothing retained
  do
    p1Prop <- Ref.new Nothing
    p2Prop <- Ref.new Nothing
    outs <- Ref.new ([] :: Array { a :: Int, b :: String })
    m <- handles (copaired
      (probe p1Prop :: PUI Effect [ x :: Unit ] { a :: Int, b :: String })
      (probe p2Prop :: PUI Effect [ y :: Unit ] { a :: Int, b :: String }))
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    fire p2Prop { a: 0, b: "fresh" }
    fire p1Prop { a: 4, b: "fresh" }
    Ref.read outs >>= assertEqual "+→× copairing: releases forwarded whole, in order" [ { a: 0, b: "fresh" }, { a: 4, b: "fresh" } ]

  -- == The trace quartet: each co-strength ties the knot its strength adds. ==

  -- Costrong/unfirst (×-diagonal trace, state): gated until a first state
  -- emission arrives; thereafter inputs are paired with the retained state.
  do
    ins <- Ref.new ([] :: Array (Tuple Int Boolean))
    gProp <- Ref.new Nothing
    outs <- Ref.new ([] :: Array String)
    m <- handles (unfirst (probeIO ins gProp :: PUI Effect (Tuple Int Boolean) (Tuple String Boolean)))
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
    m <- handles (unleft (probeIO ins gProp :: PUI Effect (Either Int Int) (Either String Int)))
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
    m <- handles (coresolve (probeIO ins gProp :: PUI Effect (Tuple Int Boolean) (Either String Boolean)))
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
    m <- handles (coretain (probeIO ins gProp :: PUI Effect (Either Int Boolean) (Tuple String Boolean)))
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser 1
    Ref.read ins >>= assertEqual "coretain: input enters fresh" [ Left 1 ]
    fire gProp (Tuple "out" true)
    Ref.read outs >>= assertEqual "coretain: value leg passes" [ "out" ]
    Ref.read ins >>= assertEqual "coretain: state resumes the UI component" [ Left 1, Right true ]

  -- looped (the ×-diagonal self-trace): every emission is re-fed (guarded)
  -- and propagated.
  do
    ins <- Ref.new ([] :: Array { n :: Int })
    gProp <- Ref.new Nothing
    outs <- Ref.new ([] :: Array { n :: Int })
    m <- handles (looped (probeIO ins gProp :: PUI Effect { n :: Int } { n :: Int }))
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser { n: 5 }
    Ref.read ins >>= assertEqual "looped: input feeds through" [ { n: 5 } ]
    fire gProp { n: 7 }
    Ref.read ins >>= assertEqual "looped: emission re-fed" [ { n: 5 }, { n: 7 } ]
    Ref.read outs >>= assertEqual "looped: emission propagates" [ { n: 7 } ]

  -- == The co-strengths' row forms: one per shape, each a labelled channel ==
  -- == tied by its shape's trace. ==

  -- Resolving/resolveFor (the quiescence step): every emission loops
  -- immediately (Right, gated on a first state), and the last emission of a
  -- burst resolves (Left) once the UI component stays quiet for the window —
  -- transiency derived from time, no wire-level flag.
  do
    gProp <- Ref.new Nothing
    outs <- Ref.new ([] :: Array (Either String Int))
    m <- handles (resolveFor { ms: 40.0 } (probe gProp :: PUI Effect Int String))
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    fire gProp "burst1"
    Ref.read outs >>= assertEqual "resolveFor: loop withheld before state" []
    m.toUser (Tuple 1 7)
    fire gProp "burst2"
    Ref.read outs >>= assertEqual "resolveFor: emission loops immediately" [ Right 7 ]
    launchAff_ do
      delay (Milliseconds 100.0)
      liftEffect do
        Ref.read outs >>= assertEqual "resolveFor: only the last burst value resolves, after quiescence"
          [ Right 7, Left "burst2" ]

  -- == The co-optics: each co-strength induces the reversed optic. ==

  -- Colens (unfirst; ≅ Lens b a t s): each input read against the last
  -- output, outputs mapped; gated before a first emission.
  do
    ins <- Ref.new ([] :: Array String)
    gProp <- Ref.new Nothing
    outs <- Ref.new ([] :: Array Int)
    m <- handles (colens (\s b -> s <> show b) (_ * 10) (probeIO ins gProp :: PUI Effect String Int))
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser "x"
    Ref.read ins >>= assertEqual "colens: gated before first emission" []
    fire gProp 3
    Ref.read outs >>= assertEqual "colens: output mapped" [ 30 ]
    m.toUser "y"
    Ref.read ins >>= assertEqual "colens: input joined with last output" [ "y3" ]

  -- Coprism (unleft; ≅ Prism b a t s): every input embeds as a focus; each
  -- result exits or re-enters as the next focus — tailRec at the optic level.
  do
    ins <- Ref.new ([] :: Array Int)
    gProp <- Ref.new Nothing
    outs <- Ref.new ([] :: Array String)
    m <- handles (coprism identity (\b -> if b > 10 then Left (show b) else Right (b + 1)) (probeIO ins gProp :: PUI Effect Int Int))
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser 3
    Ref.read ins >>= assertEqual "coprism: input embeds as focus" [ 3 ]
    fire gProp 5
    Ref.read outs >>= assertEqual "coprism: looped result withheld" []
    Ref.read ins >>= assertEqual "coprism: looped result re-enters" [ 3, 6 ]
    fire gProp 11
    Ref.read outs >>= assertEqual "coprism: exit passes" [ "11" ]

  -- Coshutter (coresolve; ≅ Reel b a t s): the fold state is a reader —
  -- each emission exits or yields a new way to read inputs; gated until a
  -- first reader exists.
  do
    ins <- Ref.new ([] :: Array Int)
    gProp <- Ref.new Nothing
    outs <- Ref.new ([] :: Array String)
    m <- handles (coshutter (\b -> if b >= 100 then Left (show b) else Right (_ + b)) (probeIO ins gProp :: PUI Effect Int Int))
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser 1
    Ref.read ins >>= assertEqual "coshutter: gated before a first reader" []
    fire gProp 10
    Ref.read ins >>= assertEqual "coshutter: new reader re-reads last input" [ 11 ]
    m.toUser 2
    Ref.read ins >>= assertEqual "coshutter: input read through the fold reader" [ 11, 12 ]
    fire gProp 100
    Ref.read outs >>= assertEqual "coshutter: exit passes" [ "100" ]

  -- Coreel (coretain; ≅ Shutter b a t s): every emission both leaves and
  -- re-enters — a generator.
  do
    ins <- Ref.new ([] :: Array Int)
    gProp <- Ref.new Nothing
    outs <- Ref.new ([] :: Array String)
    m <- handles (coreel identity show (_ + 1) (probeIO ins gProp :: PUI Effect Int Int))
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser 5
    Ref.read ins >>= assertEqual "coreel: input embeds" [ 5 ]
    fire gProp 7
    Ref.read outs >>= assertEqual "coreel: emission leaves" [ "7" ]
    Ref.read ins >>= assertEqual "coreel: emission resumes as next input" [ 5, 8 ]

  -- field (the leaf lift): a scalar control lifted under a label is a
  -- whole-row citizen — the background is retained by the Strong state
  -- channel and re-attached to every emission, so the stage is
  -- runtime-complete by construction and no output completion exists.
  do
    gProp <- Ref.new Nothing
    outs <- Ref.new ([] :: Array { a :: Int, b :: String })
    m <- handles (focusField @"a" (probe gProp :: PUI Effect Int Int))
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

  -- with (the discharge form, announce's composition closure): the wrapped
  -- stage receives its initial state at registration and the result is
  -- closed — input {}, nothing left to feed
  do
    ins <- Ref.new ([] :: Array { n :: Int })
    gProp <- Ref.new Nothing
    m <- handles (with { n: 1 } (probeIO ins gProp :: PUI Effect { n :: Int } { n :: Int }))
    m.fromUser \_ -> pure unit
    Ref.read ins >>= assertEqual "with: nothing is fed at registration" []
    m.toUser {}
    Ref.read ins >>= assertEqual "with: a feed is answered with the seed" [ { n: 1 } ]
    m.toUser {}
    Ref.read ins >>= assertEqual "with: and so is every feed after it" [ { n: 1 }, { n: 1 } ]

  -- closed (with's mirror, the exit into []): the chain is fed as it is
  -- without the word, and nothing it releases — answering a feed, under
  -- a seed, or fired by hand — is emitted
  do
    ins <- Ref.new ([] :: Array { n :: Int })
    gProp <- Ref.new Nothing
    heard <- Ref.new 0
    m <- handles (closed (with { n: 1 } (echoProbe identity ins gProp :: PUI Effect { n :: Int } { n :: Int })) :: PUI Effect {} [])
    m.fromUser \_ -> Ref.modify_ (_ + 1) heard
    m.toUser {}
    Ref.read ins >>= assertEqual "closed/transparency: the seed reaches the chain on the feed" [ { n: 1 } ]
    fire gProp { n: 2 }
    Ref.read ins >>= assertEqual "closed/transparency: the chain is fed nothing the word adds" [ { n: 1 } ]
    Ref.read heard >>= assertEqual "closed/silence: nothing the chain releases is emitted" 0
  do
    ins <- Ref.new ([] :: Array { n :: Int })
    gProp <- Ref.new Nothing
    heard <- Ref.new 0
    m <- handles (closed (echoProbe identity ins gProp :: PUI Effect { n :: Int } { n :: Int }))
    m.fromUser \_ -> Ref.modify_ (_ + 1) heard
    m.toUser { n: 3 }
    m.toUser { n: 4 }
    Ref.read ins >>= assertEqual "closed/transparency: every feed reaches the chain" [ { n: 3 }, { n: 4 } ]
    Ref.read heard >>= assertEqual "closed/silence: an answered feed is not emitted" 0

  -- seeded (the pointedness primitive): one emission of the seed at
  -- registration, then a plain wire
  do
    outs <- Ref.new ([] :: Array Int)
    m <- handles (seeded 1 :: PUI Effect Int Int)
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    Ref.read outs >>= assertEqual "seeded: point — the seed emits once at registration" [ 1 ]
    m.toUser 2
    Ref.read outs >>= assertEqual "seeded: wire — inputs forward unchanged" [ 1, 2 ]

  -- == The remaining merge laws: gating on ×→×, and the two ungated ==
  -- == merges (×→+ broadcast, +→+ dispatch). ==

  -- ×→× knowledge-gating (mirror of the +→× test): nothing propagates until
  -- every field of the merged record is known; later emissions merge with
  -- the other side's retained contribution.
  do
    p1Prop <- Ref.new Nothing
    p2Prop <- Ref.new Nothing
    outs <- Ref.new ([] :: Array { a :: Int, b :: String })
    m <- handles (recordToRecord
      (probe p1Prop :: PUI Effect {} { a :: Int })
      (probe p2Prop :: PUI Effect {} { b :: String }))
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    fire p1Prop { a: 1 }
    Ref.read outs >>= assertEqual "×→× gating: incomplete record withheld" []
    fire p2Prop { b: "s" }
    Ref.read outs >>= assertEqual "×→× gating: completed record propagates" [ { a: 1, b: "s" } ]
    fire p1Prop { a: 2 }
    Ref.read outs >>= assertEqual "×→× gating: later emissions merge with retained side" [ { a: 1, b: "s" }, { a: 2, b: "s" } ]

  -- ×→+ merge (ungated broadcast): every operand sees the record, either
  -- operand's case exits immediately — no gate on either side.
  do
    ins1 <- Ref.new ([] :: Array { a :: Int })
    ins2 <- Ref.new ([] :: Array { a :: Int })
    p1Prop <- Ref.new Nothing
    p2Prop <- Ref.new Nothing
    outs <- Ref.new ([] :: Array [ x :: Int, y :: String ])
    m <- handles (ownedCases
      (probeIO ins1 p1Prop :: PUI Effect { a :: Int } [ x :: Int ])
      (probeIO ins2 p2Prop :: PUI Effect { a :: Int } [ y :: String ]))
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser { a: 1 }
    Ref.read ins1 >>= assertEqual "×→+ broadcast: left operand sees the record" [ { a: 1 } ]
    Ref.read ins2 >>= assertEqual "×→+ broadcast: right operand sees the record" [ { a: 1 } ]
    fire p1Prop (.x 7)
    fire p2Prop (.y "e")
    Ref.read outs >>= assertEqual "×→+ broadcast: either operand's case exits, ungated" [ .x 7, .y "e" ]

  -- +→+ merge (dispatch): each input case is routed to exactly its one
  -- handler; outputs may overlap and both exit.
  do
    ins1 <- Ref.new ([] :: Array [ x :: Int ])
    ins2 <- Ref.new ([] :: Array [ y :: String ])
    p1Prop <- Ref.new Nothing
    p2Prop <- Ref.new Nothing
    outs <- Ref.new ([] :: Array [ ok :: Int, err :: String ])
    m <- handles (variantToVariant
      (probeIO ins1 p1Prop :: PUI Effect [ x :: Int ] [ ok :: Int, err :: String ])
      (probeIO ins2 p2Prop :: PUI Effect [ y :: String ] [ ok :: Int, err :: String ]))
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser (.x 5)
    Ref.read ins1 >>= assertEqual "+→+ dispatch: case routed to its one handler" [ .x 5 ]
    Ref.read ins2 >>= assertEqual "+→+ dispatch: the other handler not invoked" []
    m.toUser (.y "boom")
    Ref.read ins2 >>= assertEqual "+→+ dispatch: second case routed to its handler" [ .y "boom" ]
    fire p1Prop (.ok 1)
    fire p2Prop (.err "e")
    Ref.read outs >>= assertEqual "+→+ dispatch: outputs may overlap, both exit" [ .ok 1, .err "e" ]

  -- == The hand-written ecosystem instances, tested directly, and the ==
  -- == retraction laws that hold outright (the ungated + channel). ==

  -- Strong.first: emissions are withheld until a first input pairs them
  -- (the gating principle all stateful instances share); thereafter each
  -- emission is paired with the retained pair state.
  do
    gProp <- Ref.new Nothing
    outs <- Ref.new ([] :: Array (Tuple String Boolean))
    m <- handles (first (probe gProp :: PUI Effect Int String))
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    fire gProp "early"
    Ref.read outs >>= assertEqual "Strong.first: emission withheld before pair state" []
    m.toUser (Tuple 1 true)
    fire gProp "b"
    Ref.read outs >>= assertEqual "Strong.first: emission paired with retained state" [ Tuple "b" true ]

  -- Choice.left: Left feeds the UI component, Right passes through (after
  -- registration), UI component emissions exit as Left.
  do
    ins <- Ref.new ([] :: Array Int)
    gProp <- Ref.new Nothing
    outs <- Ref.new ([] :: Array (Either String Boolean))
    m <- handles (left (probeIO ins gProp :: PUI Effect Int String))
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser (Left 1)
    Ref.read ins >>= assertEqual "Choice.left: Left feeds the UI component" [ 1 ]
    m.toUser (Right true)
    Ref.read outs >>= assertEqual "Choice.left: Right passes through" [ Right true ]
    fire gProp "b"
    Ref.read outs >>= assertEqual "Choice.left: UI component emission exits as Left" [ Right true, Left "b" ]

  -- Retraction law, the + channel: unleft (left g) = g — Choice's channel
  -- tied back shut is the identity on g, and (unlike the gated × channel)
  -- it holds outright, no priming needed.
  do
    ins <- Ref.new ([] :: Array Int)
    gProp <- Ref.new Nothing
    outs <- Ref.new ([] :: Array String)
    m <- handles (unleft (left (probeIO ins gProp :: PUI Effect Int String)))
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
    m <- handles (unright (right (probeIO ins gProp :: PUI Effect Int String)))
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser 6
    Ref.read ins >>= assertEqual "unright (right g) = g: input reaches g" [ 6 ]
    fire gProp "ret"
    Ref.read outs >>= assertEqual "unright (right g) = g: emission passes" [ "ret" ]

  -- The debouncing theorem, observable half: coresolve (resolveFor w g)
  -- lets only the last emission of a burst through, after quiescence —
  -- `coresolve (resolve g) = debounced g` on the output leg.
  do
    gProp <- Ref.new Nothing
    outs <- Ref.new ([] :: Array String)
    m <- handles (coresolve (resolveFor { ms: 40.0 } (probe gProp :: PUI Effect Int String)))
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    fire gProp "burst1"
    fire gProp "burst2"
    Ref.read outs >>= assertEqual "coresolve∘resolve: burst withheld before quiescence" []
    launchAff_ do
      delay (Milliseconds 100.0)
      liftEffect $ Ref.read outs >>= assertEqual
        "coresolve∘resolve = debounced: only the last of the burst passes, after quiescence" [ "burst2" ]

  -- == focusCase (the value-level case prism) on (->): the Choice strength at ==
  -- == row granularity, checked like focusField above. ==

  assertEqual "focusCase/match"
    (.ok "5" :: [ ok :: String, err :: String ])
    (focusCase @"ok" (show :: Int -> String) (.ok 5 :: [ ok :: Int, err :: String ]))
  assertEqual "focusCase/pass-through"
    (.err "e" :: [ ok :: String, err :: String ])
    (focusCase @"ok" (show :: Int -> String) (.err "e" :: [ ok :: Int, err :: String ]))

  -- == onCase (the consuming case lift) on (->): case `l` handed to a handler ==
  -- == typed at the background row, the other cases passing — the row less `l`. ==

  assertEqual "onCase/handled"
    (.err "5" :: [ err :: String ])
    (onCase @"ok" (\n -> .err (show n)) (.ok 5 :: [ ok :: Int, err :: String ]))
  assertEqual "onCase/pass-through"
    (.err "e" :: [ err :: String ])
    (onCase @"ok" (\n -> .err (show n)) (.err "e" :: [ ok :: Int, err :: String ]))

  -- == onCases (onFields' mirror) on (->): the block's cases handed to it,  ==
  -- == the other cases passing — the row less the block's cases.            ==

  let
    settledBy :: [ ok :: Int, warn :: Int ] -> [ err :: String, note :: String ]
    settledBy = match { ok: \n -> .err (show n), warn: \n -> .note (show n) }
  assertEqual "onCases/handled"
    ([ .err "5", .note "6" ] :: Array [ err :: String, note :: String ])
    (onCases settledBy <$> ([ .ok 5, .warn 6 ] :: Array [ ok :: Int, warn :: Int, err :: String, note :: String ]))
  assertEqual "onCases/pass-through"
    ([ .err "e", .note "n" ] :: Array [ err :: String, note :: String ])
    (onCases settledBy <$> ([ .err "e", .note "n" ] :: Array [ ok :: Int, warn :: Int, err :: String, note :: String ]))
  assertEqual "onCases over one case is onCase"
    (onCase @"ok" (\n -> .err (show n)) <$> ([ .ok 5, .err "e" ] :: Array [ ok :: Int, err :: String ]))
    (onCases (atCase @"ok" (\n -> .err (show n))) <$> ([ .ok 5, .err "e" ] :: Array [ ok :: Int, err :: String ]))

  -- == Registration protocol: the announcing leaves and the compose order ==
  -- == that lets their announcements be heard. ==

  -- announce: exactly one registration-time emission, then silence.
  do
    outs <- Ref.new ([] :: Array { n :: Int })
    m <- handles (announce { n: 42 } :: PUI Effect {} { n :: Int })
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser {}
    Ref.read outs >>= assertEqual "announce: exactly one registration emission" [ { n: 42 } ]

  -- The point's answer law: the point is the wire's answer to the terminal
  -- record's one value, announce a ≈ lcmap (const a) identity — under the
  -- mount's protocol (register, feed {} once) the streams agree, and a
  -- further {} feed differs only by stutter (Repetition at {}).
  do
    let
      stream :: PUI Effect {} { n :: Int } -> Effect (Array { n :: Int })
      stream w = do
        outs <- Ref.new []
        m <- handles w
        m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
        m.toUser {}
        m.toUser {}
        Ref.read outs
    point <- stream (announce { n: 7 })
    wire <- stream (lcmap (const { n: 7 }) identity)
    assertEqual "announce/answer: the point emits the wire's answer, early" [ { n: 7 } ] point
    assertEqual "announce/answer: the wire answers every {} feed alike" [ { n: 7 }, { n: 7 } ] wire
    assertEqual "announce/answer: announce a ≈ lcmap (const a) identity up to stutter" (nub point) (nub wire)


  -- compose registers downstream first, so an upstream registration
  -- announcement finds downstream's wiring already listening.
  do
    ins <- Ref.new ([] :: Array { n :: Int })
    gProp <- Ref.new Nothing
    m <- handles ((announce { n: 5 } :: PUI Effect {} { n :: Int }) >>> probeIO ins gProp)
    m.fromUser \_ -> pure unit
    Ref.read ins >>= assertEqual "compose: registration announcement reaches downstream" [ { n: 5 } ]

  -- identity: the echo wire — whatever comes in goes straight back out.
  do
    outs <- Ref.new ([] :: Array Int)
    m <- handles (identity :: PUI Effect Int Int)
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser 3
    Ref.read outs >>= assertEqual "identity: the echo wire" [ 3 ]

  -- == Category laws on the carrier: `identity` is a two-sided unit of ==
  -- == `>>>` and `>>>` associates. Each law is an equality of the observed ==
  -- == streams on both legs — what the stages were fed, what left the ==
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
    g <- handles (probeIO insG gProp :: PUI Effect Int String)
    l <- handles (identity >>> probeIO insL lProp :: PUI Effect Int String)
    g.fromUser \o -> Ref.modify_ (_ <> [ o ]) outsG
    l.fromUser \o -> Ref.modify_ (_ <> [ o ]) outsL
    g.toUser 1 *> g.toUser 2
    l.toUser 1 *> l.toUser 2
    fire gProp "a" *> fire gProp "b"
    fire lProp "a" *> fire lProp "b"
    Ref.read insG >>= \expected -> Ref.read insL >>= assertEqual "Category/left identity: the stage is fed the same stream" expected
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
    g <- handles (probeIO insG gProp :: PUI Effect Int String)
    r <- handles (probeIO insR rProp >>> identity :: PUI Effect Int String)
    g.fromUser \o -> Ref.modify_ (_ <> [ o ]) outsG
    r.fromUser \o -> Ref.modify_ (_ <> [ o ]) outsR
    g.toUser 1 *> g.toUser 2
    r.toUser 1 *> r.toUser 2
    fire gProp "a" *> fire gProp "b"
    fire rProp "a" *> fire rProp "b"
    Ref.read insG >>= \expected -> Ref.read insR >>= assertEqual "Category/right identity: the stage is fed the same stream" expected
    Ref.read outsG >>= \expected -> Ref.read outsR >>= assertEqual "Category/right identity: the composite emits the same stream" expected
    Ref.read insR >>= assertEqual "Category/right identity: nothing lost on the way in" [ 1, 2 ]
    Ref.read outsR >>= assertEqual "Category/right identity: nothing lost on the way out" [ "a", "b" ]

  -- associativity: (f >>> g) >>> h = f >>> (g >>> h), observed at every
  -- stage: each grouping is driven through the same script — feed the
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
        m <- handles (grouping (probeIO fIns fProp) (probeIO gIns gProp) (probeIO hIns hProp) :: PUI Effect Int Number)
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
    assertEqual "Category/associativity: the script reached every stage" { fs: [ 1, 2 ], gs: [ "f1", "f2" ], hs: [ true, false ], os: [ 0.5, 1.5 ] } left

  -- a `{}`-output operand beside the wire: unconditional pass-through — no
  -- echo needed from it (its zero-field side is pre-satisfied), and any {}
  -- it does emit is no contribution: nothing re-fires. (A display is no
  -- longer built this way — it is a stage releasing the row it shows — but
  -- a vocabulary's chrome beside an owned field is.)
  do
    gProp <- Ref.new Nothing
    outs <- Ref.new ([] :: Array { v :: Int })
    m <- handles (recordToRecord (probe gProp :: PUI Effect { v :: Int } {}) identity)
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser { v: 1 }
    Ref.read outs >>= assertEqual "zero-field operand beside the wire: every value forwarded, no echo needed" [ { v: 1 } ]
    fire gProp {}
    Ref.read outs >>= assertEqual "zero-field operand beside the wire: a {} emission contributes nothing" [ { v: 1 } ]

  -- ×→× associativity: (a ⊗ b) ⊗ c = a ⊗ (b ⊗ c), observed at every operand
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
        m <- handles (grouping (probeIO aIns aProp :: PUI Effect { s :: Int } { a :: Int }) (probeIO bIns bProp :: PUI Effect { s :: Int } { b :: String }) (probeIO cIns cProp :: PUI Effect { s :: Int } { c :: Boolean }))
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
    assertEqual "×→× associativity: operands fed alike and the gated output agrees" left right
    assertEqual "×→× associativity: the script reached every operand and gated correctly"
      { as: [ { s: 1 }, { s: 2 } ], bs: [ { s: 1 }, { s: 2 } ], cs: [ { s: 1 }, { s: 2 } ]
      , os: [ { a: 1, b: "x", c: true }, { a: 2, b: "x", c: true }, { a: 2, b: "x", c: false } ] } left

  -- +→+ associativity: dispatch and shared output agree under both groupings.
  do
    let
      run grouping = do
        aIns <- Ref.new ([] :: Array [ x :: Int ])
        bIns <- Ref.new ([] :: Array [ y :: Int ])
        cIns <- Ref.new ([] :: Array [ z :: Int ])
        aProp <- Ref.new Nothing
        bProp <- Ref.new Nothing
        cProp <- Ref.new Nothing
        outs <- Ref.new ([] :: Array [ ok :: String ])
        m <- handles (grouping (probeIO aIns aProp :: PUI Effect [ x :: Int ] [ ok :: String ]) (probeIO bIns bProp :: PUI Effect [ y :: Int ] [ ok :: String ]) (probeIO cIns cProp :: PUI Effect [ z :: Int ] [ ok :: String ]))
        m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
        m.toUser (.y 1) *> m.toUser (.x 2) *> m.toUser (.z 3) *> m.toUser (.x 4)
        fire cProp (.ok "c") *> fire aProp (.ok "a") *> fire bProp (.ok "b")
        as <- Ref.read aIns
        bs <- Ref.read bIns
        cs <- Ref.read cIns
        os <- Ref.read outs
        pure { as, bs, cs, os }
    left <- run \a b c -> variantToVariant (variantToVariant a b) c
    right <- run \a b c -> variantToVariant a (variantToVariant b c)
    assertEqual "+→+ associativity: dispatch and output agree" left right
    assertEqual "+→+ associativity: each case reached its handler, every emission left"
      { as: [ .x 2, .x 4 ], bs: [ .y 1 ], cs: [ .z 3 ], os: [ .ok "c", .ok "a", .ok "b" ] } left

  -- == The container action (Data.Profunctor.Keyed.Acting): the Array case of ==
  -- == p a b -> p (F a) (F b), keyed. Laws from the module header. ==

  -- empty: fed [], emits [] — the inhabited nullary of μx. 1 + a×x. And only
  -- on feed: registration alone announces nothing ([] is not the only Array b).
  do
    builds <- Ref.new 0
    roster <- Ref.new ([] :: Array (ElemHandle { k :: String, v :: Int } { txt :: String }))
    outs <- Ref.new ([] :: Array (Array { k :: String, txt :: String }))
    m <- handles (acted @"k" (unsafeCoerce (elemProbe builds roster) :: PUI Effect { k :: String, v :: Int } { k :: String, txt :: String }))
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
    m <- handles (acted @"k" (unsafeCoerce (elemProbe builds roster) :: PUI Effect { k :: String, v :: Int } { k :: String, txt :: String }))
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser [ { k: "a", v: 1 } ]
    handles <- Ref.read roster
    for_ (handles !! 0) \h -> Ref.read h.ins >>= assertEqual "acted/singleton: element fed its value" [ { k: "a", v: 1 } ]
    Ref.read outs >>= assertEqual "acted/singleton: withheld before the element speaks" []
    fireElem roster 0 { txt: "b" }
    Ref.read outs >>= assertEqual "acted/singleton: emission emits the keyed row — key from the input, unforgeable" [ [ { k: "a", txt: "b" } ] ]

  -- gather gate: withheld until every element has spoken; thereafter any
  -- element emission re-emits the whole array from retained last outputs.
  do
    builds <- Ref.new 0
    roster <- Ref.new ([] :: Array (ElemHandle { k :: String, v :: Int } { txt :: String }))
    outs <- Ref.new ([] :: Array (Array { k :: String, txt :: String }))
    m <- handles (acted @"k" (unsafeCoerce (elemProbe builds roster) :: PUI Effect { k :: String, v :: Int } { k :: String, txt :: String }))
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
    m <- handles (acted @"k" (unsafeCoerce (elemProbe builds roster) :: PUI Effect { k :: String, v :: Int } { k :: String, txt :: String }))
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser [ { k: "a", v: 1 }, { k: "b", v: 2 } ]
    Ref.read builds >>= assertEqual "acted/keys: two entrants built" 2
    fireElem roster 0 { txt: "x" }
    fireElem roster 1 { txt: "y" }
    m.toUser [ { k: "a", v: 10 }, { k: "b", v: 20 } ]
    Ref.read builds >>= assertEqual "acted/keys: survivors re-fed, nothing rebuilt" 2
    handles <- Ref.read roster
    for_ (handles !! 0) \h -> Ref.read h.ins >>= assertEqual "acted/keys: survivor re-fed in place" [ { k: "a", v: 1 }, { k: "a", v: 10 } ]
    m.toUser [ { k: "b", v: 21 }, { k: "a", v: 11 } ]
    Ref.read builds >>= assertEqual "acted/keys: permutation rebuilds nothing" 2
    Ref.read outs >>= \os -> assertEqual "acted/keys: output order follows the fed key order" (Just [ { k: "b", txt: "y" }, { k: "a", txt: "x" } ]) (os !! (length os - 1))
    m.toUser [ { k: "a", v: 12 } ]
    Ref.read builds >>= assertEqual "acted/keys: dropping a key rebuilds nothing" 2
    Ref.read outs >>= \os -> assertEqual "acted/keys: after drop, gathers the survivor" (Just [ { k: "a", txt: "x" } ]) (os !! (length os - 1))

  -- gathered / gatheredOf (the ×→+ member): silent on empty, forwards each
  -- element emission as it happens — ungated.
  do
    builds <- Ref.new 0
    roster <- Ref.new ([] :: Array (ElemHandle { k :: String, v :: Int } [ z :: String ]))
    outs <- Ref.new ([] :: Array [ z :: String ])
    m <- handles (gatheredOf @"k" identity (elemProbe builds roster))
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser []
    Ref.read outs >>= assertEqual "gatheredOf: silent on empty" []
    m.toUser [ { k: "a", v: 1 }, { k: "b", v: 2 } ]
    fireElem roster 0 (.z "z")
    Ref.read outs >>= assertEqual "gatheredOf: forwards immediately, no gate" [ .z "z" ]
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
  -- releases stay inside, and the list releases the row it was fed once
  -- the elements answered — once per feed over displays, which answer
  -- every feed, the empty array included; an element emitting outside a
  -- feed re-releases the fed row (Strong's retained channel), a repetition.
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
    Ref.read outs >>= assertEqual "actedOf: an element's release stays inside; the fed row is repeated"
      [ { rows: [] }, { rows: [ { k: "a", v: 1 }, { k: "b", v: 2 } ] }, { rows: [ { k: "a", v: 1 }, { k: "b", v: 2 } ] } ]

  -- actedWithin (the updatable selection) is the same lens over `acted`
  -- with the setter that lands rows by key: the elements are the rows
  -- `select` picks from the stored array, and a release replaces, in the
  -- stored array, the row of its key and nothing else. Wire: rows written
  -- back unchanged are the row fed. The key is the fed one, unforgeable.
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
    handles <- Ref.read roster
    for_ (handles !! 1) \h -> Ref.read h.ins >>= assertEqual "actedWithin: an element is fed its stored row" [ { k: "c", v: 3 } ]
    Ref.read outs >>= assertEqual "actedWithin/wire: rows written back unchanged are the row fed, once" [ fed ]
    fireElem roster 1 { k: "forged", v: 31 }
    Ref.read outs >>= \os -> assertEqual "actedWithin/landing: a release replaces the row of its key and nothing else"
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

  -- dispatchedOf (+→+): an unknown key instantiates (a new runtime case), a
  -- known key re-feeds exactly its instance, and emissions leave with the
  -- key they were fed under.
  do
    builds <- Ref.new 0
    roster <- Ref.new ([] :: Array (ElemHandle { k :: String, v :: Int } { k :: String, txt :: String }))
    outs <- Ref.new ([] :: Array { k :: String, txt :: String })
    m <- handles (dispatchedOf @"k" identity (unsafeCoerce (elemProbe builds roster) :: PUI Effect { k :: String, v :: Int } { k :: String, txt :: String }))
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser { k: "a", v: 1 }
    Ref.read builds >>= assertEqual "dispatchedOf: first case instantiates" 1
    m.toUser { k: "b", v: 2 }
    Ref.read builds >>= assertEqual "dispatchedOf: second case instantiates" 2
    m.toUser { k: "a", v: 3 }
    Ref.read builds >>= assertEqual "dispatchedOf: a known key re-feeds, no rebuild" 2
    handles <- Ref.read roster
    for_ (handles !! 0) \h -> Ref.read h.ins >>= assertEqual "dispatchedOf: targeted feeds reach exactly their case" [ { k: "a", v: 1 }, { k: "a", v: 3 } ]
    for_ (handles !! 1) \h -> Ref.read h.ins >>= assertEqual "dispatchedOf: the other case untouched" [ { k: "b", v: 2 } ]
    fireElem roster 1 { k: "forged", txt: "hello" }
    Ref.read outs >>= assertEqual "dispatchedOf: emissions leave under the key they were fed, unforgeable" [ { k: "b", txt: "hello" } ]

  -- accumulatedOf (+→×): the keyed Mealy — grows per new key, updates per
  -- known key, releases the whole array once per entity over elements that
  -- answer their feed (the ×→× law); element emissions fold back into their
  -- slot; order is first appearance.
  do
    builds <- Ref.new 0
    roster <- Ref.new ([] :: Array (ElemHandle { k :: String, v :: Int } { k :: String, v :: Int }))
    outs <- Ref.new ([] :: Array (Array { k :: String, v :: Int }))
    m <- handles (accumulatedOf @"k" identity (displayProbe builds roster))
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser { k: "a", v: 1 }
    Ref.read outs >>= assertEqual "accumulatedOf: first case emits the singleton immediately" [ [ { k: "a", v: 1 } ] ]
    m.toUser { k: "b", v: 2 }
    Ref.read outs >>= assertEqual "accumulatedOf: a new key grows the array in first-appearance order" [ [ { k: "a", v: 1 } ], [ { k: "a", v: 1 }, { k: "b", v: 2 } ] ]
    m.toUser { k: "a", v: 10 }
    Ref.read outs >>= assertEqual "accumulatedOf: a known key updated its slot in place" [ [ { k: "a", v: 1 } ], [ { k: "a", v: 1 }, { k: "b", v: 2 } ], [ { k: "a", v: 10 }, { k: "b", v: 2 } ] ]
    Ref.read builds >>= assertEqual "accumulatedOf: two keys, two instances" 2
    fireElem roster 1 { k: "forged", v: 20 }
    Ref.read outs >>= \os -> assertEqual "accumulatedOf: an element emission folds into its slot, key re-set" (Just [ { k: "a", v: 10 }, { k: "b", v: 20 } ]) (os !! (length os - 1))
  do
    builds <- Ref.new 0
    roster <- Ref.new ([] :: Array (ElemHandle { k :: String, v :: Int } { k :: String, v :: Int }))
    outs <- Ref.new ([] :: Array (Array { k :: String, v :: Int }))
    m <- handles (accumulatedOn @"k" @"c" (displayProbe builds roster) :: PUI Effect [ c :: { k :: String, v :: Int } ] (Array { k :: String, v :: Int }))
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser (.c { k: "a", v: 1 })
    Ref.read outs >>= assertEqual "accumulatedOn: the operand owning case c accumulates it" [ [ { k: "a", v: 1 } ] ]
  -- accumulatedOf over an element that does not answer its feed: the gather
  -- gate withholds the vector until every key's element has spoken, and the
  -- element's output row is its own (no `p a a`).
  do
    builds <- Ref.new 0
    roster <- Ref.new ([] :: Array (ElemHandle { k :: String, v :: Int } { k :: String, txt :: String }))
    outs <- Ref.new ([] :: Array (Array { k :: String, txt :: String }))
    m <- handles (accumulatedOf @"k" identity (elemProbe builds roster))
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser { k: "a", v: 1 }
    m.toUser { k: "b", v: 2 }
    Ref.read outs >>= assertEqual "accumulatedOf: withheld while no element has spoken" []
    fireElem roster 0 { k: "a", txt: "one" }
    Ref.read outs >>= assertEqual "accumulatedOf: withheld while one key is unheard" []
    fireElem roster 1 { k: "forged", txt: "two" }
    Ref.read outs >>= assertEqual "accumulatedOf: released whole once every key has spoken, key re-set"
      [ [ { k: "a", txt: "one" }, { k: "b", txt: "two" } ] ]
    m.toUser { k: "a", v: 3 }
    Ref.read outs >>= assertEqual "accumulatedOf: a known key re-fed re-releases from retained slots"
      [ [ { k: "a", txt: "one" }, { k: "b", txt: "two" } ], [ { k: "a", txt: "one" }, { k: "b", txt: "two" } ] ]

  -- == The seeded retraction laws (doc/observational-semantics.md): the ==
  -- == raw ×-side composites deadlock — each gate waits on the other — so ==
  -- == the trace-quartet retractions are stated and tested seeded. Only ==
  -- == Cochoice's `unleft (left g) = g` holds raw (tested above). ==

  -- The seeded × retraction: for a record-side citizen g (echoes each feed —
  -- the protocol), tying first's channel around a seeded chain is g behind a
  -- seeded wire: unfirst (seeded (Tuple a0 c0) >>> first g) ≈ seeded a0 >>> g.
  do
    insL <- Ref.new ([] :: Array Int)
    lProp <- Ref.new Nothing
    outsL <- Ref.new ([] :: Array String)
    l <- handles (unfirst (seeded (Tuple 0 true) >>> first (echoProbe show insL lProp)))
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
    m <- handles (unfirst (first (probeIO ins gProp :: PUI Effect Int String) :: PUI Effect (Tuple Int Boolean) (Tuple String Boolean)))
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser 1
    fire gProp "x"
    Ref.read ins >>= assertEqual "raw unfirst∘first: inputs never reach g" []
    Ref.read outs >>= assertEqual "raw unfirst∘first: emissions never leave" []

  -- The seeded +→× retraction: coretain (seeded (Right c0) >>> retain g) ≈ g
  -- (no echo needed — the seed primes retain's gate at registration).
  do
    insL <- Ref.new ([] :: Array Int)
    lProp <- Ref.new Nothing
    outsL <- Ref.new ([] :: Array String)
    l <- handles (coretain (seeded (Right true) >>> retain (probeIO insL lProp :: PUI Effect Int String)))
    l.fromUser \o -> Ref.modify_ (_ <> [ o ]) outsL
    insR <- Ref.new ([] :: Array Int)
    rProp <- Ref.new Nothing
    outsR <- Ref.new ([] :: Array String)
    r <- handles (probeIO insR rProp :: PUI Effect Int String)
    r.fromUser \o -> Ref.modify_ (_ <> [ o ]) outsR
    l.toUser 1 *> r.toUser 1
    fire lProp "out" *> fire rProp "out"
    l.toUser 2 *> r.toUser 2
    Ref.read insR >>= \expected -> Ref.read insL >>= assertEqual "seeded +→× retraction: g fed alike" expected
    Ref.read outsR >>= \expected -> Ref.read outsL >>= assertEqual "seeded +→× retraction: boundary emits alike" expected
    Ref.read insL >>= assertEqual "seeded +→× retraction: the script reached g" [ 1, 2 ]

  -- The +→× merge itself (`variantToRecord`): cases owned in, fields owned
  -- out. An occurrence reaches the one operand owning its case; a release
  -- takes its fields' places, and the whole row leaves once every field
  -- has been heard from, retain-last.
  do
    insA <- Ref.new ([] :: Array Int)
    insB <- Ref.new ([] :: Array String)
    propA <- Ref.new Nothing
    propB <- Ref.new Nothing
    outs <- Ref.new ([] :: Array { x :: Int, y :: String })
    m <- handles (variantToRecord (atCase @"a" (probeIO insA propA) :: PUI Effect [ a :: Int ] { x :: Int }) (atCase @"b" (probeIO insB propB) :: PUI Effect [ b :: String ] { y :: String }))
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser (inj (Proxy @"a") 1)
    m.toUser (inj (Proxy @"b") "one")
    Ref.read insA >>= assertEqual "variantToRecord/dispatch: the first operand is fed its case only" [ 1 ]
    Ref.read insB >>= assertEqual "variantToRecord/dispatch: the second operand is fed its case only" [ "one" ]
    Ref.read outs >>= assertEqual "variantToRecord: a feed releases nothing" []
    fire propA { x: 10 }
    Ref.read outs >>= assertEqual "variantToRecord: withheld before every field is heard from" []
    fire propB { y: "p" }
    Ref.read outs >>= assertEqual "variantToRecord: the whole row once every field is known" [ { x: 10, y: "p" } ]
    fire propA { x: 11 }
    Ref.read outs >>= assertEqual "variantToRecord: a release keeps the other operand's last fields" [ { x: 10, y: "p" }, { x: 11, y: "p" } ]

  -- Why seeded, the +→× raw half: coretain (retain g) passes feeds but
  -- retain's gate withholds every emission — the resume only emissions could
  -- trigger never arrives.
  do
    ins <- Ref.new ([] :: Array Int)
    gProp <- Ref.new Nothing
    outs <- Ref.new ([] :: Array String)
    m <- handles (coretain (retain (probeIO ins gProp :: PUI Effect Int String) :: PUI Effect (Either Int Boolean) (Tuple String Boolean)))
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser 1
    fire gProp "x"
    Ref.read ins >>= assertEqual "raw coretain∘retain: feeds pass" [ 1 ]
    Ref.read outs >>= assertEqual "raw coretain∘retain: emissions never leave" []

  -- And the ×→+ raw half: coresolve (resolve g) is input-dead — coresolve's
  -- gate needs a Right that resolve's own gate withholds until fed. (The
  -- seeded form is `debounced`'s body, tested above as the debouncing
  -- theorem.)
  do
    ins <- Ref.new ([] :: Array Int)
    gProp <- Ref.new Nothing
    outs <- Ref.new ([] :: Array String)
    m <- handles (coresolve (resolveFor { ms: 20.0 } (probeIO ins gProp :: PUI Effect Int String) :: PUI Effect (Tuple Int Boolean) (Either String Boolean)))
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser 1
    Ref.read ins >>= assertEqual "raw coresolve∘resolve: inputs never reach g" []

  -- == The knot's laws (PUI.looped): yanking, conjugation ==
  -- == (the corrected dinaturality), idempotence — and the counterexample ==
  -- == that corrected it. ==

  -- yanking: looped identity = identity.
  do
    outs <- Ref.new ([] :: Array { n :: Int })
    m <- handles (looped (identity :: PUI Effect { n :: Int } { n :: Int }))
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

  -- == Named deviations (doc/observational-semantics.md): the ecosystem ==
  -- == Strong law holds only as primed equivalence, and the gated merges ==
  -- == break interchange — one-directionally. ==

  -- Strong: `lmap fst = rmap fst <<< first` — the gated side DROPS a
  -- pre-feed emission (a permanent prefix difference, not a delay); the
  -- residuals after priming agree.
  do
    lProp <- Ref.new Nothing
    outsL <- Ref.new ([] :: Array String)
    l <- handles (lcmap (fst :: Tuple Int Boolean -> Int) (probe lProp :: PUI Effect Int String))
    l.fromUser \o -> Ref.modify_ (_ <> [ o ]) outsL
    rProp <- Ref.new Nothing
    outsR <- Ref.new ([] :: Array String)
    r <- handles (rmap fst (first (probe rProp :: PUI Effect Int String) :: PUI Effect (Tuple Int Boolean) (Tuple String Boolean)))
    r.fromUser \o -> Ref.modify_ (_ <> [ o ]) outsR
    fire lProp "early" *> fire rProp "early"
    Ref.read outsL >>= assertEqual "Strong deviation: lmap fst passes the pre-feed emission" [ "early" ]
    Ref.read outsR >>= assertEqual "Strong deviation: the gated side drops it — a prefix, not a delay" []
    l.toUser (Tuple 1 true) *> r.toUser (Tuple 1 true)
    fire lProp "b" *> fire rProp "b"
    Ref.read outsL >>= assertEqual "Strong deviation: primed residuals agree (ungated side)" [ "early", "b" ]
    Ref.read outsR >>= assertEqual "Strong deviation: primed residuals agree (gated side)" [ "b" ]

  -- Interchange: (f ⊗ g) >>> (h ⊗ k) vs (f >>> h) ⊗ (g >>> k) — the
  -- merged-first side synchronizes at the middle gate, so it fails on the
  -- nose and holds as refinement: its stage feeds are the withheld tail of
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
        m <- handles (grouping (probeIO fIns fProp :: PUI Effect { s :: Int } { a :: Int })
                              (probeIO gIns gProp :: PUI Effect { s :: Int } { b :: Int })
                              (probeIO hIns hProp :: PUI Effect { a :: Int } { c :: Int })
                              (probeIO kIns kProp :: PUI Effect { b :: Int } { d :: Int }))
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

  -- == Merge symmetry and the mixed merges' associativity — completing the ==
  -- == coherence tests (×→× and +→+ associativity are tested above). ==

  -- ×→× symmetry: operand order is not observable at the boundary.
  do
    let
      run wrapper = do
        p1Prop <- Ref.new Nothing
        p2Prop <- Ref.new Nothing
        outs <- Ref.new ([] :: Array { a :: Int, b :: String })
        m <- handles (wrapper (probe p1Prop :: PUI Effect { s :: Int } { a :: Int }) (probe p2Prop :: PUI Effect { s :: Int } { b :: String }))
        m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
        m.toUser { s: 1 }
        fire p1Prop { a: 1 } *> fire p2Prop { b: "x" } *> fire p1Prop { a: 2 }
        Ref.read outs
    ab <- run recordToRecord
    ba <- run \p1 p2 -> recordToRecord p2 p1
    assertEqual "×→× symmetry: boundary streams agree under either operand order" ab ba
    assertEqual "×→× symmetry: the script's stream" [ { a: 1, b: "x" }, { a: 2, b: "x" } ] ab

  -- +→× symmetry: likewise for the copairing.
  do
    let
      run wrapper = do
        p1Prop <- Ref.new Nothing
        p2Prop <- Ref.new Nothing
        outs <- Ref.new ([] :: Array { a :: Int, b :: String })
        m <- handles (wrapper (probe p1Prop :: PUI Effect [ x :: Unit ] { a :: Int, b :: String }) (probe p2Prop :: PUI Effect [ y :: Unit ] { a :: Int, b :: String }))
        m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
        fire p1Prop { a: 1, b: "s" } *> fire p2Prop { a: 1, b: "t" } *> fire p1Prop { a: 2, b: "t" }
        Ref.read outs
    ab <- run copaired
    ba <- run \p1 p2 -> copaired p2 p1
    assertEqual "+→× symmetry: boundary streams agree under either operand order" ab ba
    assertEqual "+→× symmetry: the script's stream" [ { a: 1, b: "s" }, { a: 1, b: "t" }, { a: 2, b: "t" } ] ab

  -- +→× associativity: dispatch and forwarding agree under both
  -- groupings.
  do
    let
      run grouping = do
        aIns <- Ref.new ([] :: Array [ x :: Int ])
        aProp <- Ref.new Nothing
        bIns <- Ref.new ([] :: Array [ y :: Int ])
        bProp <- Ref.new Nothing
        cIns <- Ref.new ([] :: Array [ z :: Int ])
        cProp <- Ref.new Nothing
        outs <- Ref.new ([] :: Array { a :: Int, b :: Int, c :: Int })
        m <- handles (grouping (probeIO aIns aProp :: PUI Effect [ x :: Int ] { a :: Int, b :: Int, c :: Int })
                              (probeIO bIns bProp :: PUI Effect [ y :: Int ] { a :: Int, b :: Int, c :: Int })
                              (probeIO cIns cProp :: PUI Effect [ z :: Int ] { a :: Int, b :: Int, c :: Int }))
        m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
        m.toUser (.x 1) *> m.toUser (.y 2) *> m.toUser (.z 3)
        fire cProp { a: 0, b: 0, c: 9 } *> fire aProp { a: 1, b: 0, c: 9 } *> fire bProp { a: 1, b: 2, c: 9 } *> fire aProp { a: 3, b: 2, c: 9 }
        as <- Ref.read aIns
        bs <- Ref.read bIns
        cs <- Ref.read cIns
        os <- Ref.read outs
        pure { as, bs, cs, os }
    l <- run \a b c -> copaired (copaired a b) c
    r <- run \a b c -> copaired a (copaired b c)
    assertEqual "+→× associativity: dispatch and forwarding agree" l r
    assertEqual "+→× associativity: the script's streams"
      { as: [ .x 1 ], bs: [ .y 2 ], cs: [ .z 3 ]
      , os: [ { a: 0, b: 0, c: 9 }, { a: 1, b: 0, c: 9 }, { a: 1, b: 2, c: 9 }, { a: 3, b: 2, c: 9 } ] } l

  -- ×→+ associativity: broadcast and owned exits agree under both
  -- groupings.
  do
    let
      run grouping = do
        p1Prop <- Ref.new Nothing
        p2Prop <- Ref.new Nothing
        p3Prop <- Ref.new Nothing
        outs <- Ref.new ([] :: Array [ x :: Int, y :: Int, z :: Int ])
        m <- handles (grouping (probe p1Prop :: PUI Effect { s :: Int } [ x :: Int ])
                              (probe p2Prop :: PUI Effect { s :: Int } [ y :: Int ])
                              (probe p3Prop :: PUI Effect { s :: Int } [ z :: Int ]))
        m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
        m.toUser { s: 1 }
        fire p2Prop (.y 2) *> fire p1Prop (.x 1) *> fire p3Prop (.z 3)
        Ref.read outs
    l <- run \a b c -> ownedCases (ownedCases a b) c
    r <- run \a b c -> ownedCases a (ownedCases b c)
    assertEqual "×→+ associativity: broadcast and owned exits agree" l r
    assertEqual "×→+ associativity: the script's stream" [ .y 2, .x 1, .z 3 ] l

  -- == introduced: onField over the wire read through init, then the      ==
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
    Ref.read outs >>= assertEqual "introduced: the editor's releases leave as they come"
      [ { n: 10, x: 1 }, { n: 77, x: 1 }, { n: 77, x: 1 }, { n: 20, x: 2 } ]

  -- == acknowledged: introduced's mirror — onCase over the leaf it       ==
  -- == follows, its case read off that leaf's closed row, then the exit   ==
  -- == into [], the silent component: the case shown and consumed,        ==
  -- == whatever the leaf releases, every other case passing. The exit     ==
  -- == that names a case is init's mirror: the case leaves as that one.   ==
  do
    shown <- Ref.new ([] :: Array { n :: Int })
    propRef <- Ref.new Nothing
    outs <- Ref.new ([] :: Array [ passed :: Int ])
    m <- handles (PUI.acknowledged (PUI.modalOver @"told" (\_ content -> content) (echoProbe identity shown propRef)) :: PUI Effect [ told :: { n :: Int }, passed :: Int ] [ passed :: Int ])
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser (.told { n: 1 })
    fire propRef { n: 5 }
    m.toUser (.passed 2)
    Ref.read shown >>= assertEqual "acknowledged: its case is shown to the content" [ { n: 1 } ]
    Ref.read outs >>= assertEqual "acknowledged: its case is consumed, every other case passes" [ .passed 2 ]
    exits <- Ref.new ([] :: Array [ passed :: Int ])
    e <- handles (onCase @"told" (lcmap (\r -> .passed r.n) identity) :: PUI Effect [ told :: { n :: Int }, passed :: Int ] [ passed :: Int ])
    e.fromUser \o -> Ref.modify_ (_ <> [ o ]) exits
    e.toUser (.told { n: 1 })
    e.toUser (.passed 2)
    Ref.read exits >>= assertEqual "exit, init's mirror: the case leaves as the case its exit names" [ .passed 1, .passed 2 ]

  -- == continued: introduced's exact mirror — onCase over the leaf it     ==
  -- == follows, then the exit: what the leaf releases leaves as the case  ==
  -- == the exit names, every other case passing.                          ==
  do
    shown <- Ref.new ([] :: Array { n :: Int })
    propRef <- Ref.new Nothing
    outs <- Ref.new ([] :: Array [ passed :: Int ])
    m <- handles (PUI.continued (\r -> .passed (r.n * 10)) (PUI.modalOver @"told" (\_ content -> content) (echoProbe identity shown propRef)) :: PUI Effect [ told :: { n :: Int }, passed :: Int ] [ passed :: Int ])
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser (.told { n: 1 })
    fire propRef { n: 5 }
    m.toUser (.passed 2)
    Ref.read shown >>= assertEqual "continued: its case is shown to the leaf" [ { n: 1 } ]
    Ref.read outs >>= assertEqual "continued: each release leaves as the case its exit names, every other case passes" [ .passed 10, .passed 50, .passed 2 ]

  -- == supplied: acknowledged's exact mirror — onField over a stage out   ==
  -- == of {}: every feed answered with the row fed plus the source's      ==
  -- == value, a report outside a feed leaving as the row last fed with    ==
  -- == the new value, a report before any feed withheld.                  ==
  do
    fed <- Ref.new ([] :: Array {})
    propRef <- Ref.new Nothing
    outs <- Ref.new ([] :: Array { n :: Int, x :: Int })
    m <- handles (PUI.supplied (echoProbe (\_ -> { n: 1 }) fed propRef :: PUI Effect {} { n :: Int }) :: PUI Effect { x :: Int } { n :: Int, x :: Int })
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    fire propRef { n: 0 }
    m.toUser { x: 1 }
    fire propRef { n: 2 }
    m.toUser { x: 5 }
    Ref.read outs >>= assertEqual "supplied: the row fed plus the field, a report landing on the row last fed, none before a feed"
      [ { n: 1, x: 1 }, { n: 2, x: 1 }, { n: 1, x: 5 } ]

  -- == unanswering: a stage with its answers dropped — silence (a feed is ==
  -- == answered by no emission), passage (an emission outside a feed    ==
  -- == leaves unchanged), idempotence.                                   ==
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
    assertEqual "unanswering: the bare stage answers every feed" [ 1, 7, 2, 8 ] raw
    assertEqual "unanswering: silence and passage" [ 7, 8 ] once
    assertEqual "unanswering: idempotence" once twice

  -- == The editing list (`editsOf`): an emitting list over editors — the ==
  -- == elements are fed and answer, the list fires nothing on a feed    ==
  -- == (arming), and a user's edit of one element leaves as the case,   ==
  -- == its row.                                                         ==
  do
    builds <- Ref.new 0
    roster <- Ref.new ([] :: Array (ElemHandle { k :: String, v :: Int } { k :: String, v :: Int }))
    outs <- Ref.new ([] :: Array { k :: String, v :: Int })
    m <- handles (editsOf @"Edited" @"k" _.rows (displayProbe builds roster) :: PUI Effect { rows :: Array { k :: String, v :: Int } } [ "Edited" :: { k :: String, v :: Int } ])
    m.fromUser \o -> Ref.modify_ (_ <> [ match { "Edited": identity } o ]) outs
    m.toUser { rows: [ { k: "a", v: 1 }, { k: "b", v: 2 } ] }
    m.toUser { rows: [ { k: "a", v: 1 }, { k: "b", v: 3 } ] }
    Ref.read outs >>= assertEqual "editing list: the elements' answers to a feed are no events" []
    fireElem roster 1 { k: "b", v: 30 }
    Ref.read outs >>= assertEqual "editing list: a user's edit leaves as the case, carrying its row" [ { k: "b", v: 30 } ]
    Ref.read builds >>= assertEqual "editing list: a surviving key is re-fed, not rebuilt" 2

  -- == The container action's wire law: acted @l identity ≈ identity at ==
  -- == Array — elements are echo wires, so every fed array gathers whole ==
  -- == immediately, and a mid-reconcile echo never gathers a torn vector ==
  -- == (the guarded onEmit). ==
  do
    outs <- Ref.new ([] :: Array (Array { k :: String, v :: Int }))
    m <- handles (acted @"k" (identity :: PUI Effect { k :: String, v :: Int } { k :: String, v :: Int }))
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser [ { k: "a", v: 1 }, { k: "b", v: 2 } ]
    Ref.read outs >>= assertEqual "acted identity: the fed array echoes whole, once — no torn mid-reconcile gather"
      [ [ { k: "a", v: 1 }, { k: "b", v: 2 } ] ]
    m.toUser []
    Ref.read outs >>= assertEqual "acted identity: [] echoes []"
      [ [ { k: "a", v: 1 }, { k: "b", v: 2 } ], [] ]
    m.toUser [ { k: "b", v: 3 } ]
    Ref.read outs >>= assertEqual "acted identity: a re-feed with a leaver gathers only the fed vector"
      [ [ { k: "a", v: 1 }, { k: "b", v: 2 } ], [], [ { k: "b", v: 3 } ] ]

  -- == Observation levels (doc/observational-semantics.md §2, §4): the same ==
  -- == interchange that fails at inner surfaces holds at the boundary on ==
  -- == the nose for protocol-respecting operands — a feed is one step, so ==
  -- == each broadcast releases once. ==

  -- Boundary interchange with echo-total operands: the boundary streams are
  -- equal on the nose. Before the stepped broadcast each side stuttered —
  -- the free side emitted the torn { c: 20, d: 101 } between h's and k's
  -- echoes, the merged-first side once more per middle-gate release; one
  -- release per feed removes both.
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

  -- == One feed, one release (the stepped broadcast): a feed that changes ==
  -- == several fields emits once, every field fresh — never the torn row ==
  -- == the per-operand release emitted between the two echoes. ==

  do
    aIns <- Ref.new ([] :: Array { s :: Int })
    aProp <- Ref.new Nothing
    bIns <- Ref.new ([] :: Array { s :: Int })
    bProp <- Ref.new Nothing
    outs <- Ref.new ([] :: Array { a :: Int, b :: Int })
    m <- handles (recordToRecord (echoProbe (\r -> { a: r.s }) aIns aProp) (echoProbe (\r -> { b: r.s + 100 }) bIns bProp))
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser { s: 1 } *> m.toUser { s: 2 }
    Ref.read outs >>= assertEqual "one feed, one release: each broadcast releases once, both fields fresh (no torn { a: 2, b: 101 })"
      [ { a: 1, b: 101 }, { a: 2, b: 102 } ]
    -- a user emission arrives outside any step and releases at once
    fire aProp { a: 7 }
    Ref.read outs >>= assertEqual "one feed, one release: a user emission releases at once"
      [ { a: 1, b: 101 }, { a: 2, b: 102 }, { a: 7, b: 102 } ]

  -- nested: ((a ⊗ b) ⊗ c) fed once releases once — the inner step's single
  -- release lands in the outer step and leaves with it.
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
    Ref.read outs >>= assertEqual "one feed, one release: nested merges release once" [ { a: 1, b: 101, c: 1001 } ]

  -- == The prediction of §8.0: the feed law belongs to INCLUSIVE input. ==
  -- == `+→×` dispatches each feed to the one operand owning its case and ==
  -- == forwards whole rows — no broadcast, so nothing can tear.         ==

  do
    aIns <- Ref.new ([] :: Array [ l :: Int ])
    aProp <- Ref.new Nothing
    bIns <- Ref.new ([] :: Array [ r :: Int ])
    bProp <- Ref.new Nothing
    outs <- Ref.new ([] :: Array { a :: Int })
    m <- handles (copaired
      (echoProbe (\v -> { a: match { l: identity } v }) aIns aProp)
      (echoProbe (\v -> { a: match { r: (_ * 100) } v }) bIns bProp))
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser (.l 1)
    Ref.read outs >>= assertEqual "+→× dispatch: one operand owns the case and releases the whole row" [ { a: 1 } ]
    m.toUser (.r 2)
    Ref.read outs >>= assertEqual "+→× dispatch: the other case, the other operand, another whole row" [ { a: 1 }, { a: 200 } ]
    aFeeds <- Ref.read aIns
    bFeeds <- Ref.read bIns
    assertEqual "+→× dispatch: the `l` operand saw only its own cases" 1 (length aFeeds)
    assertEqual "+→× dispatch: the `r` operand saw only its own — no broadcast" 1 (length bFeeds)

  -- == Enrichment: composition and the merges are monotone in `⊑`, which is ==
  -- == what makes the refinement order a 2-cell and not just a remark. ==

  -- p ⊑ p' ⇒ p >>> q ⊑ p' >>> q, with the Strong-deviation pair as p ⊑ p'
  -- (the gated side drops a pre-feed emission).
  do
    let
      run p = do
        qIns <- Ref.new ([] :: Array String)
        qProp <- Ref.new Nothing
        gProp <- Ref.new Nothing
        m <- handles (p gProp >>> probeIO qIns qProp)
        m.fromUser \_ -> pure unit
        fire gProp "early"
        m.toUser (Tuple 1 true)
        fire gProp "b"
        Ref.read qIns
      gated gProp = rmap fst (first (probe gProp :: PUI Effect Int String) :: PUI Effect (Tuple Int Boolean) (Tuple String Boolean))
      ungated gProp = lcmap (fst :: Tuple Int Boolean -> Int) (probe gProp :: PUI Effect Int String)
    lower <- run gated
    upper <- run ungated
    assertEqual "monotonicity of >>>: p ⊑ p' ⇒ p >>> q ⊑ p' >>> q" true (isSubsequence lower upper)
    assertEqual "monotonicity of >>>: the gated side's stage sees the residual only" [ "b" ] lower
    assertEqual "monotonicity of >>>: the ungated side's stage sees everything" [ "early", "b" ] upper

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
      m <- handles (recordToRecord (focusField @"a" (probe gProp :: PUI Effect Int Int)) (probe rProp :: PUI Effect { a :: Int, b :: String } { c :: Boolean }))
      m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
      script m (\n _ -> fire gProp n) rProp
      Ref.read outs
    upper <- do
      gProp <- Ref.new Nothing
      rProp <- Ref.new Nothing
      outs <- Ref.new ([] :: Array { a :: Int, b :: String, c :: Boolean })
      m <- handles (recordToRecord (probe gProp :: PUI Effect { a :: Int, b :: String } { a :: Int, b :: String }) (probe rProp :: PUI Effect { a :: Int, b :: String } { c :: Boolean }))
      m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
      script m (\n b -> fire gProp { a: n, b }) rProp
      Ref.read outs
    assertEqual "monotonicity ×→×: p ⊑ p' ⇒ p ⊗ r ⊑ p' ⊗ r" true (isSubsequence lower upper)
    assertEqual "monotonicity ×→×: the gated merge emits the residual only" [ { a: 2, b: "fed", c: true } ] lower
    assertEqual "monotonicity ×→×: the ungated merge emits everything" [ { a: 1, b: "early", c: true }, { a: 2, b: "fed", c: true } ] upper

  -- The same at the two shared-output shapes, where nothing gates: with
  -- `quieter g` (g minus its first emission) as p ⊑ p', the merge's output
  -- is the subsequence with exactly that emission missing.
  do
    let
      run q = do
        gProp <- Ref.new Nothing
        rProp <- Ref.new Nothing
        outs <- Ref.new ([] :: Array [ x :: Int, y :: String ])
        m <- handles (ownedCases (q (probe gProp :: PUI Effect { a :: Int } [ x :: Int ])) (probe rProp :: PUI Effect { a :: Int } [ y :: String ]))
        m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
        m.toUser { a: 0 }
        fire gProp (.x 1)
        fire rProp (.y "e")
        fire gProp (.x 2)
        Ref.read outs
    lower <- run quieter
    upper <- run identity
    assertEqual "monotonicity at ×→+: p ⊑ p' ⇒ p ⊗ r ⊑ p' ⊗ r" true (isSubsequence lower upper)
    assertEqual "monotonicity at ×→+: the quieter merge lacks exactly the dropped emission" [ .y "e", .x 2 ] lower
    assertEqual "monotonicity at ×→+: the full merge emits everything" [ .x 1, .y "e", .x 2 ] upper
  do
    let
      run q = do
        gProp <- Ref.new Nothing
        rProp <- Ref.new Nothing
        outs <- Ref.new ([] :: Array [ ok :: Int, err :: String ])
        m <- handles (variantToVariant (q (probe gProp :: PUI Effect [ a :: Int ] [ ok :: Int, err :: String ])) (probe rProp :: PUI Effect [ b :: String ] [ ok :: Int, err :: String ]))
        m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
        m.toUser (.a 0)
        fire gProp (.ok 1)
        fire rProp (.err "e")
        fire gProp (.ok 2)
        Ref.read outs
    lower <- run quieter
    upper <- run identity
    assertEqual "monotonicity at +→+: p ⊑ p' ⇒ p ⊗ r ⊑ p' ⊗ r" true (isSubsequence lower upper)
    assertEqual "monotonicity at +→+: the quieter merge lacks exactly the dropped emission" [ .err "e", .ok 2 ] lower
    assertEqual "monotonicity at +→+: the full merge emits everything" [ .ok 1, .err "e", .ok 2 ] upper

  -- and at +→×, the copairing: the quieter fold's first emission is gone
  -- and every later release forwards unchanged.
  do
    let
      run q = do
        aIns <- Ref.new ([] :: Array [ x :: Int ])
        aProp <- Ref.new Nothing
        bIns <- Ref.new ([] :: Array [ y :: String ])
        bProp <- Ref.new Nothing
        outs <- Ref.new ([] :: Array { a :: Int })
        m <- handles (copaired
          (q (echoProbe (match { x: \n -> { a: n } }) aIns aProp :: PUI Effect [ x :: Int ] { a :: Int }))
          (echoProbe (match { y: \t -> { a: String.length t } }) bIns bProp :: PUI Effect [ y :: String ] { a :: Int }))
        m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
        m.toUser (.x 1) *> m.toUser (.y "s") *> m.toUser (.x 2)
        Ref.read outs
    lower <- run quieter
    upper <- run identity
    assertEqual "monotonicity at +→×: p ⊑ p' ⇒ p ⊗ r ⊑ p' ⊗ r" true (isSubsequence lower upper)
    assertEqual "monotonicity at +→×: the quieter merge misses the first occurrence" [ { a: 1 }, { a: 2 } ] lower
    assertEqual "monotonicity at +→×: the full merge releases on every whole occurrence" [ { a: 1 }, { a: 1 }, { a: 2 } ] upper

  -- == The shape laws (Data.Profunctor.Row, "The laws"): the cells no ==
  -- == earlier probe pins — the component laws at each shape on its own ==
  -- == wire, source or merge (with the leaf contracts they used to be ==
  -- == confused with: replay, nothing at registration), the two missing ==
  -- == symmetries, the identity `exact` at ×→+, and projection's input ==
  -- == half at all four shapes. ==

  -- Repetition and answer at ×→×, on the echo wire merged with an owner: feeding the same
  -- row twice is one feed — boundary stream up to stutter and retained
  -- state alike — and each feed is answered once, whole.
  do
    let
      run feeds = do
        pProp <- Ref.new Nothing
        outs <- Ref.new ([] :: Array { a :: Int, b :: String })
        m <- handles (recordToRecord (identity :: PUI Effect { a :: Int } { a :: Int }) (probe pProp :: PUI Effect { a :: Int } { b :: String }))
        m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
        fire pProp { b: "x" }
        for_ feeds m.toUser
        fire pProp { b: "y" }
        Ref.read outs
    once <- run [ { a: 1 } ]
    twice <- run [ { a: 1 }, { a: 1 } ]
    assertEqual "repetition ×→×: twice is once, up to stutter" (dedupConsecutive once) (dedupConsecutive twice)
    assertEqual "repetition ×→×: the state retained after two feeds is that after one" [ { a: 1, b: "x" }, { a: 1, b: "y" } ] once
    assertEqual "answer ×→×: each feed answered once — the stutter is exactly the second answer" [ { a: 1, b: "x" }, { a: 1, b: "x" }, { a: 1, b: "y" } ] twice

  -- Repetition and answer at ×→+, and the emitter's replay contract, on
  -- `joined` around a click — the library's own emitter derivation: a click
  -- before any feed does nothing (`Strong`'s gate), a feed emits nothing,
  -- two feeds arm the same one row, and a click replays the whole row last
  -- fed beside its event.
  do
    trigger <- Ref.new Nothing
    outs <- Ref.new ([] :: Array [ clicked :: { event :: {}, model :: { a :: Int, b :: String } } ])
    m <- handles (joined @"clicked" (clickSource trigger) :: PUI Effect { a :: Int, b :: String } [ clicked :: { event :: {}, model :: { a :: Int, b :: String } } ])
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    click trigger
    Ref.read outs >>= assertEqual "emission ×→+: a click before any feed does nothing" []
    m.toUser { a: 1, b: "x" }
    Ref.read outs >>= assertEqual "answer ×→+: a feed is answered by no emission — it arms" []
    m.toUser { a: 1, b: "x" }
    click trigger
    Ref.read outs >>= assertEqual "repetition ×→+: fed twice, one click replays the one row" [ .clicked { event: {}, model: { a: 1, b: "x" } } ]
    m.toUser { a: 2, b: "y" }
    click trigger
    Ref.read outs >>= assertEqual "emission ×→+: the whole row last fed"
      [ .clicked { event: {}, model: { a: 1, b: "x" } }, .clicked { event: {}, model: { a: 2, b: "y" } } ]

  -- No component law at +→+ — what `≈` counts, on the forward wire and its merge: nothing at
  -- registration, one occurrence forwarded exactly once, two occurrences
  -- forwarded as two.
  do
    outs <- Ref.new ([] :: Array [ x :: Int ])
    m <- handles (identity :: PUI Effect [ x :: Int ] [ x :: Int ])
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    Ref.read outs >>= assertEqual "emission +→+: nothing at registration" []
    m.toUser (.x 1)
    Ref.read outs >>= assertEqual "answer +→+: the forward wire answers an occurrence exactly once" [ .x 1 ]
    m.toUser (.x 1)
    Ref.read outs >>= assertEqual "repetition +→+: twice is two" [ .x 1, .x 1 ]
    outs2 <- Ref.new ([] :: Array [ x :: Int, y :: String ])
    m2 <- handles (variantToVariant (rmap expand identity :: PUI Effect [ x :: Int ] [ x :: Int, y :: String ]) (rmap expand identity :: PUI Effect [ y :: String ] [ x :: Int, y :: String ]))
    m2.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs2
    m2.toUser (.x 1) *> m2.toUser (.x 1) *> m2.toUser (.y "e")
    Ref.read outs2 >>= assertEqual "repetition +→+: the merge coalesces nothing either" [ .x 1, .x 1, .y "e" ]

  -- No component law at +→×, on the merge of two echo folds and a status
  -- beside one: nothing at registration, every occurrence released whole
  -- at once (the copairing keeps no gate), stepped again on a repeated
  -- occurrence, and a status owes the channel nothing.
  do
    aIns <- Ref.new ([] :: Array [ x :: Int ])
    aProp <- Ref.new Nothing
    bIns <- Ref.new ([] :: Array [ y :: String ])
    bProp <- Ref.new Nothing
    outs <- Ref.new ([] :: Array { a :: Int })
    m <- handles (copaired
      (echoProbe (match { x: \n -> { a: n } }) aIns aProp :: PUI Effect [ x :: Int ] { a :: Int })
      (echoProbe (match { y: \t -> { a: String.length t } }) bIns bProp :: PUI Effect [ y :: String ] { a :: Int }))
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    Ref.read outs >>= assertEqual "emission +→×: nothing at registration" []
    m.toUser (.x 1)
    Ref.read outs >>= assertEqual "answer +→×: an occurrence releases the whole row at once" [ { a: 1 } ]
    m.toUser (.y "ss")
    Ref.read outs >>= assertEqual "answer +→×: the other owner, another whole row" [ { a: 1 }, { a: 2 } ]
    m.toUser (.x 1)
    Ref.read outs >>= assertEqual "repetition +→×: twice is two — the fold steps again (release on every occurrence, the permitted choice)" [ { a: 1 }, { a: 2 }, { a: 1 } ]
    Ref.read aIns >>= assertEqual "repetition +→×: the owner was stepped twice" [ .x 1, .x 1 ]
    sProp <- Ref.new Nothing
    outsS <- Ref.new ([] :: Array { a :: Int })
    mS <- handles (copaired
      (probe sProp :: PUI Effect [ z :: Unit ] { a :: Int })
      (echoProbe (match { y: \t -> { a: String.length t } }) bIns bProp :: PUI Effect [ y :: String ] { a :: Int }))
    mS.fromUser \o -> Ref.modify_ (_ <> [ o ]) outsS
    mS.toUser (.z unit) *> mS.toUser (.y "s")
    Ref.read outsS >>= assertEqual "answer +→×: a status beside the fold owes nothing — the fold releases without it" [ { a: 1 } ]

  -- Symmetry at ×→+: operand order is not observable at the boundary.
  do
    let
      run wrapper = do
        p1Prop <- Ref.new Nothing
        p2Prop <- Ref.new Nothing
        outs <- Ref.new ([] :: Array [ x :: Int, y :: String ])
        m <- handles (wrapper (probe p1Prop :: PUI Effect { s :: Int } [ x :: Int ]) (probe p2Prop :: PUI Effect { s :: Int } [ y :: String ]))
        m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
        m.toUser { s: 1 }
        fire p1Prop (.x 1) *> fire p2Prop (.y "e") *> fire p1Prop (.x 2)
        Ref.read outs
    ab <- run ownedCases
    ba <- run \p1 p2 -> ownedCases p2 p1
    assertEqual "×→+ symmetry: boundary streams agree under either operand order" ab ba
    assertEqual "×→+ symmetry: the script's stream" [ .x 1, .y "e", .x 2 ] ab

  -- Symmetry at +→+: likewise, dispatch and exits alike.
  do
    let
      run wrapper = do
        ins1 <- Ref.new ([] :: Array [ x :: Int ])
        ins2 <- Ref.new ([] :: Array [ y :: String ])
        p1Prop <- Ref.new Nothing
        p2Prop <- Ref.new Nothing
        outs <- Ref.new ([] :: Array [ ok :: Int, err :: String ])
        m <- handles (wrapper (probeIO ins1 p1Prop :: PUI Effect [ x :: Int ] [ ok :: Int, err :: String ]) (probeIO ins2 p2Prop :: PUI Effect [ y :: String ] [ ok :: Int, err :: String ]))
        m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
        m.toUser (.x 1) *> m.toUser (.y "b")
        fire p1Prop (.ok 1) *> fire p2Prop (.err "e") *> fire p1Prop (.ok 2)
        i1 <- Ref.read ins1
        i2 <- Ref.read ins2
        o <- Ref.read outs
        pure { i1, i2, o }
    ab <- run variantToVariant
    ba <- run \p1 p2 -> variantToVariant p2 p1
    assertEqual "+→+ symmetry: boundary streams agree under either operand order" ab ba
    assertEqual "+→+ symmetry: the script's streams" { i1: [ .x 1 ], i2: [ .y "b" ], o: [ .ok 1, .err "e", .ok 2 ] } ab

  -- Projection at ×→+: `exact` is the identity — each operand's case enters
  -- the merged row unmarked, and nothing trims.
  do
    p1Prop <- Ref.new Nothing
    p2Prop <- Ref.new Nothing
    outs <- Ref.new ([] :: Array [ x :: Int, y :: String ])
    m <- handles (ownedCases (probe p1Prop :: PUI Effect { s :: Int } [ x :: Int ]) (probe p2Prop :: PUI Effect { s :: Int } [ y :: String ]))
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser { s: 0 }
    fire p1Prop (.x 1) *> fire p2Prop (.y "e") *> fire p1Prop (.x 2)
    Ref.read outs >>= assertEqual "exactness ×→+: an operand's case enters the merged row as it is, unmarked" [ .x 1, .y "e", .x 2 ]

  -- Projection's input half at all four shapes: an operand is fed only the merge's feeds;
  -- a sibling's emission never reaches it. `looped` is the contrast — the
  -- one place cross-feed happens.
  do
    ins1 <- Ref.new ([] :: Array { s :: Int })
    ins2 <- Ref.new ([] :: Array { s :: Int })
    p1Prop <- Ref.new Nothing
    p2Prop <- Ref.new Nothing
    m <- handles (recordToRecord (probeIO ins1 p1Prop :: PUI Effect { s :: Int } { a :: Int }) (probeIO ins2 p2Prop :: PUI Effect { s :: Int } { b :: String }))
    m.fromUser \_ -> pure unit
    m.toUser { s: 1 }
    fire p1Prop { a: 1 } *> fire p2Prop { b: "x" } *> fire p1Prop { a: 2 }
    Ref.read ins1 >>= assertEqual "projection ×→×: an operand is fed only the merge's feeds" [ { s: 1 } ]
    Ref.read ins2 >>= assertEqual "projection ×→×: a sibling's emission never reaches it" [ { s: 1 } ]
    lIns1 <- Ref.new ([] :: Array { a :: Int, b :: String })
    lIns2 <- Ref.new ([] :: Array { a :: Int, b :: String })
    l1Prop <- Ref.new Nothing
    l2Prop <- Ref.new Nothing
    l <- handles (looped (recordToRecord (probeIO lIns1 l1Prop :: PUI Effect { a :: Int, b :: String } { a :: Int }) (probeIO lIns2 l2Prop :: PUI Effect { a :: Int, b :: String } { b :: String })))
    l.fromUser \_ -> pure unit
    l.toUser { a: 0, b: "x" }
    fire l1Prop { a: 1 } *> fire l2Prop { b: "y" } *> fire l1Prop { a: 2 }
    Ref.read lIns2 >>= assertEqual "projection ×→×: under `looped`, and only there, the sibling is re-fed" [ { a: 0, b: "x" }, { a: 1, b: "y" }, { a: 2, b: "y" } ]
  do
    ins1 <- Ref.new ([] :: Array { s :: Int })
    ins2 <- Ref.new ([] :: Array { s :: Int })
    p1Prop <- Ref.new Nothing
    p2Prop <- Ref.new Nothing
    m <- handles (ownedCases (probeIO ins1 p1Prop :: PUI Effect { s :: Int } [ x :: Int ]) (probeIO ins2 p2Prop :: PUI Effect { s :: Int } [ y :: String ]))
    m.fromUser \_ -> pure unit
    m.toUser { s: 1 }
    fire p1Prop (.x 1) *> fire p2Prop (.y "e")
    Ref.read ins1 >>= assertEqual "projection ×→+: an operand is fed only the merge's feeds" [ { s: 1 } ]
    Ref.read ins2 >>= assertEqual "projection ×→+: a sibling's emission never reaches it" [ { s: 1 } ]
  do
    ins1 <- Ref.new ([] :: Array [ x :: Int ])
    ins2 <- Ref.new ([] :: Array [ y :: String ])
    p1Prop <- Ref.new Nothing
    p2Prop <- Ref.new Nothing
    m <- handles (variantToVariant (probeIO ins1 p1Prop :: PUI Effect [ x :: Int ] [ ok :: Int ]) (probeIO ins2 p2Prop :: PUI Effect [ y :: String ] [ ok :: Int ]))
    m.fromUser \_ -> pure unit
    m.toUser (.x 1) *> m.toUser (.y "b")
    fire p1Prop (.ok 1) *> fire p2Prop (.ok 2)
    Ref.read ins1 >>= assertEqual "projection +→+: an operand is fed only its dispatched cases" [ .x 1 ]
    Ref.read ins2 >>= assertEqual "projection +→+: a sibling's emission never reaches it, even on a case it also declares" [ .y "b" ]
  do
    ins1 <- Ref.new ([] :: Array [ x :: Int ])
    ins2 <- Ref.new ([] :: Array [ y :: String ])
    p1Prop <- Ref.new Nothing
    p2Prop <- Ref.new Nothing
    m <- handles (copaired (probeIO ins1 p1Prop :: PUI Effect [ x :: Int ] { a :: Int }) (probeIO ins2 p2Prop :: PUI Effect [ y :: String ] { a :: Int }))
    m.fromUser \_ -> pure unit
    m.toUser (.x 1) *> m.toUser (.y "b")
    fire p1Prop { a: 1 } *> fire p2Prop { a: 3 } *> fire p1Prop { a: 2 }
    Ref.read ins1 >>= assertEqual "projection +→×: an operand is fed only its dispatched cases" [ .x 1 ]
    Ref.read ins2 >>= assertEqual "projection +→×: a sibling's emission never reaches it" [ .y "b" ]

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

  -- == The Ocular admission law (PUI's header): ocular (first w) = first ==
  -- == (ocular w) for a node-wrapping ocular; a capturing decorator breaks ==
  -- == it before priming. ==
  -- (The two placements instantiate the ocular at different types — inside
  -- the gate at `Int → String`, outside at the pairs — so each side builds
  -- its own from the shared counter rather than sharing one polymorphic
  -- argument, which a let-bound parameter cannot be.)
  do
    let
      script m gProp = do
        fire gProp "early"
        m.toUser (Tuple 1 true)
        fire gProp "x"
    inside <- do
      builds <- Ref.new 0
      gProp <- Ref.new Nothing
      outs <- Ref.new ([] :: Array (Tuple String Boolean))
      m <- handles (first (wrappingOcular builds (probe gProp :: PUI Effect Int String)) :: PUI Effect (Tuple Int Boolean) (Tuple String Boolean))
      m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
      script m gProp
      os <- Ref.read outs
      n <- Ref.read builds
      pure { os, n }
    outside <- do
      builds <- Ref.new 0
      gProp <- Ref.new Nothing
      outs <- Ref.new ([] :: Array (Tuple String Boolean))
      m <- handles (wrappingOcular builds (first (probe gProp :: PUI Effect Int String) :: PUI Effect (Tuple Int Boolean) (Tuple String Boolean)))
      m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
      script m gProp
      os <- Ref.read outs
      n <- Ref.read builds
      pure { os, n }
    assertEqual "ocular admission: ocular (first w) = first (ocular w) — streams and builds agree" inside outside
    assertEqual "ocular admission: the script's stream" { os: [ Tuple "x" true ], n: 1 } inside
  do
    let
      script m gProp = do
        fire gProp "early"
        m.toUser (Tuple 1 true)
        fire gProp "x"
    inside <- do
      seen <- Ref.new 0
      gProp <- Ref.new Nothing
      m <- handles (first (capturingDecorator seen (probe gProp :: PUI Effect Int String)) :: PUI Effect (Tuple Int Boolean) (Tuple String Boolean))
      m.fromUser \_ -> pure unit
      script m gProp
      Ref.read seen
    outside <- do
      seen <- Ref.new 0
      gProp <- Ref.new Nothing
      m <- handles (capturingDecorator seen (first (probe gProp :: PUI Effect Int String) :: PUI Effect (Tuple Int Boolean) (Tuple String Boolean)))
      m.fromUser \_ -> pure unit
      script m gProp
      Ref.read seen
    assertEqual "capturing decorator: inside the gate it sees the dropped emission too" 2 inside
    assertEqual "capturing decorator: outside the gate it does not — the admission law fails, so it is not an ocular" 1 outside

  -- announce's naturality: rmap f (announce a) = announce (f a).
  do
    let
      run w = do
        outs <- Ref.new ([] :: Array String)
        m <- handles (w :: PUI Effect {} String)
        m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
        Ref.read outs
    l <- run (rmap show (announce 42))
    r <- run (announce (show 42))
    assertEqual "announce naturality: rmap f (announce a) = announce (f a)" r l
    assertEqual "announce naturality: the point fires once" [ "42" ] l

  -- == What one-feed-one-release is reachable FROM (doc §8). The torn row ==
  -- == needs operands owning DISJOINT rows: sources, never editors. ==

  do
    -- `disjointOperands` below is the merge the law is about. Two editors
    -- cannot form it — `OwnedRecordOutputs` (the ×→× merge's) wants disjoint
    -- ownership, while `focusField @l` makes every editor a whole-row citizen
    -- `p { l | rest } { l | rest }`, so two editors merged in parallel fail
    -- with `Prim.Row.Union` having no instance. Sources can: each owns one
    -- field and answers every feed with its last value, so a feed to
    -- a `RecordToRecord.do` block of sources is exactly this broadcast.
    outs <- Ref.new ([] :: Array { a :: Int, b :: Int })
    m <- handles disjointOperands
    m.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    m.toUser { s: 5 }
    Ref.read outs >>= assertEqual "disjoint operands are the merge's reachable shape, and release once" [ { a: 5, b: 105 } ]

  -- == Scope: a subtree that is out is silent — the pane law for the ==
  -- == emitters that originate occurrences themselves (`ticks`, `action`). ==
  -- A tick source built in a scope beats while the scope is active, skips
  -- its beats while it is suspended (a detached pane), beats again once
  -- resumed, and ends its loop once cancelled (a leaver, a rebuild).
  do
    sc <- newScope Nothing Active
    beats <- Ref.new 0
    t <- inScope sc (handles (ticks @"tick" { ms: 10.0 } :: PUI Effect { n :: Int } [ tick :: { n :: Int } ]))
    t.fromUser \_ -> Ref.modify_ (_ + 1) beats
    t.toUser { n: 1 }
    launchAff_ do
      delay (Milliseconds 80.0)
      active <- liftEffect $ Ref.read beats
      liftEffect $ assertEqual "scope: an active scope's ticks beat" true (active > 0)
      liftEffect $ suspendScope sc
      delay (Milliseconds 20.0)
      atSuspend <- liftEffect $ Ref.read beats
      delay (Milliseconds 80.0)
      suspended <- liftEffect $ Ref.read beats
      liftEffect $ assertEqual "scope: a suspended scope's ticks skip their beats" atSuspend suspended
      liftEffect $ resumeScope sc
      delay (Milliseconds 80.0)
      resumed <- liftEffect $ Ref.read beats
      liftEffect $ assertEqual "scope: a resumed scope's ticks beat again" true (resumed > suspended)
      liftEffect $ cancelScope sc
      delay (Milliseconds 20.0)
      atCancel <- liftEffect $ Ref.read beats
      delay (Milliseconds 80.0)
      cancelled <- liftEffect $ Ref.read beats
      liftEffect $ assertEqual "scope: a cancelled scope's ticks end" atCancel cancelled

  -- == Cue: `[] → {}`, what starts a component from outside. Watching ==
  -- == starts at registration; each tell is one `{}`; a tell in a      ==
  -- == suspended scope is not passed on; the watch ends with the scope. ==
  do
    sc <- newScope Nothing Active
    tell <- Ref.new (pure unit)
    watching <- Ref.new 0
    cues <- Ref.new 0
    let
      watch t = do
        Ref.write t tell
        Ref.modify_ (_ + 1) watching
        pure (Ref.modify_ (_ - 1) watching)
    c <- inScope sc (handles (cue watch :: PUI Effect [] {}))
    Ref.read watching >>= assertEqual "cue: nothing is watched before registration" 0
    c.fromUser \{} -> Ref.modify_ (_ + 1) cues
    Ref.read watching >>= assertEqual "cue: watching starts at registration" 1
    Ref.read cues >>= assertEqual "cue: registration itself is no cue" 0
    join (Ref.read tell)
    join (Ref.read tell)
    Ref.read cues >>= assertEqual "cue: each tell is one {}" 2
    suspendScope sc
    join (Ref.read tell)
    Ref.read cues >>= assertEqual "cue: a tell in a suspended scope is not passed on" 2
    resumeScope sc
    join (Ref.read tell)
    Ref.read cues >>= assertEqual "cue: and is not made up for on resume; the next one passes" 3
    cancelScope sc
    Ref.read watching >>= assertEqual "cue: the watch ends with the scope" 0
    join (Ref.read tell)
    Ref.read cues >>= assertEqual "cue: a tell after the end is not passed on" 3

  -- A cue at the head of a chain feeds it: each tell reaches the stage
  -- after it as one feed of `{}`.
  do
    tell <- Ref.new (pure unit)
    outs <- Ref.new []
    c <- handles (cue (\t -> Ref.write t tell $> pure unit) >>> rmap (const 7) (identity :: PUI Effect {} {}))
    c.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    join (Ref.read tell)
    join (Ref.read tell)
    Ref.read outs >>= assertEqual "cue: a chain under a cue is fed once per tell" [ 7, 7 ]

  -- begun, the cue of having begun: one {} to what follows, once it has
  -- registered, and none after — what `body` puts before an application.
  do
    ins <- Ref.new ([] :: Array { n :: Int })
    gProp <- Ref.new Nothing
    c <- handles (begun >>> with { n: 1 } (probeIO ins gProp :: PUI Effect { n :: Int } { n :: Int }))
    Ref.read ins >>= assertEqual "begun: nothing before registration" []
    c.fromUser \_ -> pure unit
    Ref.read ins >>= assertEqual "begun/once: the chain is fed at registration" [ { n: 1 } ]

  -- A seeded knot under a cue starts over on each: the seed answers every
  -- feed, so what was changed since the last cue is gone.
  do
    tell <- Ref.new (pure unit)
    ins <- Ref.new ([] :: Array { n :: Int })
    gProp <- Ref.new Nothing
    c <- handles (cue (\t -> Ref.write t tell $> pure unit) >>> with { n: 1 } (looped (probeIO ins gProp :: PUI Effect { n :: Int } { n :: Int })))
    c.fromUser \_ -> pure unit
    Ref.read ins >>= assertEqual "cue/with: a seeded knot no one has cued shows nothing" []
    join (Ref.read tell)
    fire gProp { n: 2 }
    join (Ref.read tell)
    Ref.read ins >>= assertEqual "cue/with: each cue lands the seed on the knot again" [ { n: 1 }, { n: 2 }, { n: 1 } ]

  -- A child scope is active only while every ancestor is: suspending the
  -- parent silences the child, and cancelling the parent cancels it.
  do
    parent <- newScope Nothing Active
    child <- newScope (Just parent) Active
    beats <- Ref.new 0
    t <- inScope child (handles (ticks @"tick" { ms: 10.0 } :: PUI Effect { n :: Int } [ tick :: { n :: Int } ]))
    t.fromUser \_ -> Ref.modify_ (_ + 1) beats
    t.toUser { n: 1 }
    launchAff_ do
      delay (Milliseconds 60.0)
      liftEffect $ suspendScope parent
      delay (Milliseconds 20.0)
      atSuspend <- liftEffect $ Ref.read beats
      delay (Milliseconds 60.0)
      suspended <- liftEffect $ Ref.read beats
      liftEffect $ assertEqual "scope: a suspended parent silences the child" atSuspend suspended
      liftEffect $ cancelScope parent
      delay (Milliseconds 20.0)
      atCancel <- liftEffect $ Ref.read beats
      delay (Milliseconds 60.0)
      cancelled <- liftEffect $ Ref.read beats
      liftEffect $ assertEqual "scope: a cancelled parent ends the child's ticks" atCancel cancelled

  -- == Runs that overlap: one indicator for as long as any is out; an ==
  -- == action runs each feed, a load keeps only the latest; a gesture ==
  -- == is withheld while a run it fed is out.                         ==
  do
    slotLog <- Ref.new ([] :: Array String)
    outs <- Ref.new ([] :: Array Int)
    a <- handles (action @"go" paced (lifecycle slotLog) :: PUI Effect [ go :: Paced ] [ done :: { n :: Int } ])
    a.fromUser (match { done: \r -> Ref.modify_ (_ <> [ r.n ]) outs })
    a.toUser (inj (Proxy :: Proxy "go") { ms: 60.0, n: 1 })
    a.toUser (inj (Proxy :: Proxy "go") { ms: 20.0, n: 2 })
    launchAff_ do
      delay (Milliseconds 40.0)
      liftEffect $ Ref.read slotLog >>= assertEqual "action/overlap: the indicator stays while a run is still out" [ "started" ]
      delay (Milliseconds 80.0)
      liftEffect $ Ref.read slotLog >>= assertEqual "action/overlap: started once, ended once the last run is back" [ "started", "ended" ]
      liftEffect $ Ref.read outs >>= assertEqual "action/overlap: every feed runs to its outcome" [ 2, 1 ]

  do
    slotLog <- Ref.new ([] :: Array String)
    outs <- Ref.new ([] :: Array Int)
    l <- handles (load paced (lifecycle slotLog) :: PUI Effect Paced [ done :: { n :: Int } ])
    l.fromUser (match { done: \r -> Ref.modify_ (_ <> [ r.n ]) outs })
    l.toUser { ms: 60.0, n: 1 }
    l.toUser { ms: 20.0, n: 2 }
    launchAff_ do
      delay (Milliseconds 120.0)
      liftEffect $ Ref.read outs >>= assertEqual "load/latest: the run in flight is killed by a newer feed" [ 2 ]
      liftEffect $ Ref.read slotLog >>= assertEqual "load/latest: one indicator over both runs" [ "started", "ended" ]

  do
    withheld <- Ref.new ([] :: Array Boolean)
    outs <- Ref.new ([] :: Array Int)
    let PUI built = action @"go" paced lifecycle' :: PUI Effect [ go :: Paced ] [ done :: { n :: Int } ]
    reg <- built
    leg <- reg (match { done: \r -> Ref.modify_ (_ <> [ r.n ]) outs $> pure unit })
    click <- gesturing (Milliseconds 10.0) (\on -> Ref.modify_ (_ <> [ on ]) withheld) (leg (inj (Proxy :: Proxy "go") { ms: 30.0, n: 1 }))
    click
    click
    Ref.read withheld >>= assertEqual "completion: the source is withheld as soon as its emission leaves a run out" [ true ]
    launchAff_ do
      delay (Milliseconds 80.0)
      liftEffect $ Ref.read outs >>= assertEqual "completion: a gesture while the run is out is dropped" [ 1 ]
      liftEffect $ Ref.read withheld >>= assertEqual "completion: let go when the run is over" [ true, false ]
      liftEffect click
      delay (Milliseconds 80.0)
      liftEffect $ Ref.read outs >>= assertEqual "completion: and the next gesture runs again" [ 1, 1 ]

  -- the outcome's own run is part of the emission: a run whose outcome
  -- feeds a second run is over when the second is
  do
    withheld <- Ref.new ([] :: Array Boolean)
    let
      PUI built = action @"go" paced lifecycle' >>> action @"done" (\r -> paced { ms: 60.0, n: r.n }) lifecycle'
        :: PUI Effect [ go :: Paced ] [ done :: { n :: Int } ]
    reg <- built
    leg <- reg \_ -> pure (pure unit)
    click <- gesturing (Milliseconds 10.0) (\on -> Ref.modify_ (_ <> [ on ]) withheld) (leg (inj (Proxy :: Proxy "go") { ms: 20.0, n: 1 }))
    click
    launchAff_ do
      delay (Milliseconds 50.0)
      liftEffect $ Ref.read withheld >>= assertEqual "completion: still withheld while the outcome's own run is out" [ true ]
      delay (Milliseconds 80.0)
      liftEffect $ Ref.read withheld >>= assertEqual "completion: over when the last run in the chain is" [ true, false ]

  do
    withheld <- Ref.new ([] :: Array Boolean)
    let PUI built = action @"go" (\(_ :: Paced) -> liftEffect (throw "refused") :: Aff [ done :: { n :: Int } ]) lifecycle' :: PUI Effect [ go :: Paced ] [ done :: { n :: Int } ]
    reg <- built
    leg <- reg \_ -> pure (pure unit)
    click <- gesturing (Milliseconds 10.0) (\on -> Ref.modify_ (_ <> [ on ]) withheld) (leg (inj (Proxy :: Proxy "go") { ms: 0.0, n: 1 }))
    click
    -- two waits: timers set while the tests above still run fire late and
    -- in no order across durations, the second is set once they have
    launchAff_ do
      delay (Milliseconds 20.0)
      delay (Milliseconds 20.0)
      liftEffect $ Ref.read withheld >>= assertEqual "completion: a run that fails lets its source go" [ true, false ]

  do
    withheld <- Ref.new ([] :: Array Boolean)
    emitted <- Ref.new 0
    click <- gesturing (Milliseconds 10.0) (\on -> Ref.modify_ (_ <> [ on ]) withheld) (Ref.modify_ (_ + 1) emitted $> pure unit)
    click
    click
    Ref.read emitted >>= assertEqual "gesture/quantum: a second gesture inside the quantum is dropped" 1
    launchAff_ do
      delay (Milliseconds 20.0)
      delay (Milliseconds 20.0)
      liftEffect click
      liftEffect $ Ref.read emitted >>= assertEqual "gesture/quantum: one after it is an event" 2
      liftEffect $ Ref.read withheld >>= assertEqual "gesture/quantum: withheld for the quantum, let go, withheld again" [ true, false, true ]

  -- the answer crosses a collection: a row's emission that feeds a run
  -- after the list is over when that run is
  do
    withheld <- Ref.new ([] :: Array Boolean)
    rowProp <- Ref.new Nothing
    let
      row = PUI (pure \prop -> Ref.write (Just prop) rowProp $> \_ -> pure (pure unit)) :: PUI Effect Unit Paced
      PUI built = rmap (\(Tuple (_ :: String) p) -> inj (Proxy :: Proxy "go") p) (gathering row) >>> action @"go" paced lifecycle'
        :: PUI Effect (Array (Tuple String Unit)) [ done :: { n :: Int } ]
    reg <- built
    leg <- reg \_ -> pure (pure unit)
    _ <- leg [ Tuple "a" unit ]
    click <- gesturing (Milliseconds 10.0) (\on -> Ref.modify_ (_ <> [ on ]) withheld) (Ref.read rowProp >>= foldMap (_ $ { ms: 60.0, n: 1 }))
    click
    launchAff_ do
      delay (Milliseconds 30.0)
      liftEffect $ Ref.read withheld >>= assertEqual "completion/keyed: a row's source is withheld while the run after the list is out" [ true ]
      delay (Milliseconds 80.0)
      liftEffect $ Ref.read withheld >>= assertEqual "completion/keyed: and let go when it is over" [ true, false ]

  -- the answer crosses the gate: a step that releases answers with what the
  -- released row left running, a step that withholds answers complete, and
  -- a contribution held inside a feed leaves its answer to the feed
  do
    laterA <- Ref.new Nothing
    held <- Ref.new ([] :: Array Boolean)
    let
      complete :: Aff Unit -> Effect Boolean
      complete aff = do
        over' <- Ref.new false
        launchAff_ (aff *> liftEffect (Ref.write true over'))
        Ref.read over'
      a = PUI (pure \prop -> Ref.write (Just prop) laterA $> \i -> (prop { a: i.a } >>= complete >>= \c -> Ref.modify_ (_ <> [ c ]) held) $> pure unit)
        :: PUI Effect { a :: Int, b :: Int } { a :: Int }
      b = PUI (pure \prop -> pure \i -> prop { b: i.b }) :: PUI Effect { a :: Int, b :: Int } { b :: Int }
      slow = PUI (pure \_ -> pure \_ -> pure (delay (Milliseconds 40.0))) :: PUI Effect { a :: Int, b :: Int } {}
      PUI built = recordToRecord a b >>> slow
    reg <- built
    leg <- reg \_ -> pure (pure unit)
    (Ref.read laterA >>= foldMap (_ $ { a: 1 }) >>= complete) >>= assertEqual "completion/gate: a contribution the gate withholds leaves nothing running" true
    fedOver <- Ref.new false
    leg { a: 1, b: 2 } >>= \fed -> launchAff_ (fed *> liftEffect (Ref.write true fedOver))
    Ref.read fedOver >>= assertEqual "completion/gate: a feed answers with what the row it released left running" false
    Ref.read held >>= assertEqual "completion/gate: a contribution held inside the feed leaves its answer to the feed" [ true ]
    (Ref.read laterA >>= foldMap (_ $ { a: 5 }) >>= complete) >>= assertEqual "completion/gate: a contribution that releases answers with what its row left running" false
    launchAff_ do
      delay (Milliseconds 80.0)
      liftEffect $ Ref.read fedOver >>= assertEqual "completion/gate: and the answer is over when the run is" true

  -- the same gate under a collection: the gathered vector's release
  do
    laterRow <- Ref.new Nothing
    let
      complete :: Aff Unit -> Effect Boolean
      complete aff = do
        over' <- Ref.new false
        launchAff_ (aff *> liftEffect (Ref.write true over'))
        Ref.read over'
      row = PUI (pure \prop -> Ref.write (Just prop) laterRow $> \i -> prop i) :: PUI Effect { k :: String, v :: Int } { k :: String, v :: Int }
      slow = PUI (pure \_ -> pure \_ -> pure (delay (Milliseconds 40.0))) :: PUI Effect (Array { k :: String, v :: Int }) {}
      PUI built = acted @"k" row >>> slow
    reg <- built
    leg <- reg \_ -> pure (pure unit)
    (leg [ { k: "a", v: 1 } ] >>= complete) >>= assertEqual "completion/acted: a feed answers with what the vector it gathered left running" false
    (Ref.read laterRow >>= foldMap (_ $ { k: "a", v: 2 }) >>= complete) >>= assertEqual "completion/acted: and so does an element's edit" false

  -- a dialog's answer is the whole of the dialog: over when it has been
  -- decided, cancelled or dismissed and what its release started is over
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
    decided.over >>= assertEqual "completion/dialog: decided, it is not over while what its release started runs" false
    cancelled <- dialog
    cancelled.cancel
    cancelled.over >>= assertEqual "completion/dialog: cancelled, it is over" true
    dismissed <- dialog
    dismissed.dismiss
    dismissed.over >>= assertEqual "completion/dialog: dismissed by the platform, it is over" true
    launchAff_ do
      delay (Milliseconds 60.0)
      liftEffect $ decided.over >>= assertEqual "completion/dialog: decided, it is over when what its release started is" true

  -- a leaf answers its feed with what its echo left running
  do
    over' <- Ref.new false
    leaf <- recordToRecordLeaf { show: \(_ :: Int) -> pure unit, held: pure false, reports: \_ -> pure unit, read: pure } \_ -> pure (delay (Milliseconds 30.0))
    leaf 1 >>= \answer -> launchAff_ (answer *> liftEffect (Ref.write true over'))
    Ref.read over' >>= assertEqual "completion/leaf: a display's echo carries back what follows it" false

  -- == A row re-presented beside itself (`derivation`, `derived`): the ==
  -- == block's fields computed at each feed, in one row, inside only.  ==
  do
    ins <- Ref.new ([] :: Array { n :: Int, thrice :: Int, twice :: Int })
    prop <- Ref.new Nothing
    outs <- Ref.new ([] :: Array { n :: Int })
    d <- handles
      ( derived
          (recordToRecord (derivation @"twice" (\r -> r.n * 2)) (derivation @"thrice" (\r -> r.n * 3)))
          (echoProbe identity ins prop) :: PUI Effect { n :: Int } { n :: Int }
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

  -- == A fact beside the model (`reading`, `stamping`, `stampingEdits`): ==
  -- == read at the feed or as the event leaves, followed with no turn.  ==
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
    r <- handles (reading @"f" now follow (echoProbe identity ins prop) :: PUI Effect { n :: Int } { n :: Int })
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
    s <- handles (stamping @"f" @"go" (Ref.read fact) follow (probe prop) :: PUI Effect {} [ go :: { f :: Int, n :: Int } ])
    s.fromUser \v -> Ref.modify_ (_ <> [ match { go: identity } v ]) outs
    Ref.read changed >>= assertEqual "stamping: the fact is followed from registration" true <<< isJust
    fire prop (.go { n: 1 })
    Ref.write 4 fact
    fire prop (.go { n: 2 })
    Ref.read outs >>= assertEqual "stamping: each event carries the fact as it leaves" [ { f: 3, n: 1 }, { f: 4, n: 2 } ]

  do
    fact <- Ref.new 1
    ins <- Ref.new ([] :: Array { f :: Int, n :: Int })
    prop <- Ref.new Nothing
    outs <- Ref.new ([] :: Array { f :: Int, n :: Int })
    e <- handles (stampingEdits @"f" (Ref.read fact) (\_ -> pure (pure unit)) (echoProbe identity ins prop) :: PUI Effect { f :: Int, n :: Int } { f :: Int, n :: Int })
    e.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
    e.toUser { f: 0, n: 1 }
    Ref.read outs >>= assertEqual "stampingEdits: a feed is answered as fed" [ { f: 0, n: 1 } ]
    fire prop { f: 0, n: 2 }
    Ref.read outs >>= assertEqual "stampingEdits: an edit is stamped" [ { f: 0, n: 1 }, { f: 1, n: 2 } ]

  -- == Every script to a bound, exhaustively — test/Exhaustive.purs. ==
  Exhaustive.run


-- The reachable parallel-merge shape: two operands owning disjoint labels —
-- what a merge of sources is; an application
-- merging two `focusField @l` editors cannot build it, since both would own the
-- whole row. See doc/observational-semantics.md §8.
disjointOperands :: PUI Effect { s :: Int } { a :: Int, b :: Int }
disjointOperands = recordToRecord (rmap (\r -> { a: r.s }) idProbe) (rmap (\r -> { b: r.s + 100 }) idProbe)
  where
  idProbe :: PUI Effect { s :: Int } { s :: Int }
  idProbe = identity

type Paced = { ms :: Number, n :: Int }

paced :: Paced -> Aff [ done :: { n :: Int } ]
paced { ms, n } = delay (Milliseconds ms) $> inj (Proxy :: Proxy "done") { n }

lifecycle :: Ref.Ref (Array String) -> PUI Effect [ started :: {}, ended :: {} ] {}
lifecycle logRef = fromHandles $ pure
  { toUser: \v -> Ref.modify_ (_ <> [ match { started: \_ -> "started", ended: \_ -> "ended" } v ]) logRef
  , fromUser: \_ -> pure unit
  }

lifecycle' :: PUI Effect [ started :: {}, ended :: {} ] {}
lifecycle' = fromHandles $ pure { toUser: \_ -> pure unit, fromUser: \_ -> pure unit }
