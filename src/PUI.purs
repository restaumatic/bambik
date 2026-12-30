-- | The profunctor `PUI` and its combinators.
-- |
-- | **Two compositions.** `PUI` composes sequentially (`Semigroupoid.do`,
-- | emissions feeding downstream) and in parallel (the row merges, the
-- | input broadcast to every operand), and the two interact as in a
-- | duoidal category: a pipeline emulates a merge only through a
-- | component that *duplicates* its input onward — which is what a gated
-- | `}{` leaf is (it hands its input to the host *and* forwards it), and
-- | why such a leaf passes its row on precisely by its gate. The four
-- | shapes compose into a cycle — `}{`, `}[`, `][`, `]{`, back at the
-- | record it began from — and `looped` closes it. Each shape is one
-- | **arrow** of the cycle:
-- |
-- | - **narration**, `}{`: the state passed on, with what a component
-- |   adds beside it, and edits carried back;
-- | - **interaction**, `}[`: emits a case only on an input from its host
-- |   or a settled `Aff`, never on a feed (**arming**);
-- | - **transaction**, `][`: answers a case with the case that says what
-- |   was done, at once or after an `Aff` (`action`);
-- | - **conclusion**, `]{`: a case's payload becomes the state `looped`
-- |   re-feeds (`concluding`, `capture`).
-- |
-- | A `}[`, `][` or `]{` component is named by its arrow: an interaction,
-- | a transaction, a conclusion. What `looped` holds is the **state**; its
-- | value at start, given to `with`, is the **seed**. A **pane** is a
-- | component that exists only while the row is in one case (`provided`,
-- | `inCase`). Applications name the rows between the arrows (the skill's
-- | writing.md, *Terms*).
-- |
-- | **Leaves.** A **leaf** is a component a vocabulary builds directly over
-- | its host, answering in one shape (`recordToRecordLeaf` at `}{`,
-- | `eventLeaf` at `}[`, `variantToVariantLeaf` and `optionLeaf` at `][`,
-- | `statusOver` at `]{`). What leaves promise beyond the six laws is
-- | their **leaf protocol**, arming among it.
-- |
-- | **`PUI`'s contract.** A `PUI` value denotes, per instantiation, one
-- | process reached in three phases: constructed in `m`, then registered
-- | once (`Registration`: handed its `Emit`, it returns its `Feed`), then
-- | feeds and emissions interleaving, each a `Step`. A feed cannot precede
-- | registration, so every instance keeps its state — a gate, a retained
-- | pair, a re-entry cell — in the registration `Effect`, allocated once per
-- | instantiation, and asks of `m` only the structure it composes with:
-- | `Functor` for one operand, `Apply` for two, `Applicative` for none.
-- | `MonadEffect m` is left to what genuinely builds in `m`, two classes
-- | with one use each, divided by when. `Scoped` is building now: the
-- | **scope** a subtree is built in — `PUI`'s record of whether the
-- | subtree is on the host, put aside or gone, and the one place that is
-- | decided. `Hosting` is building after the build is over: a place for
-- | a collection's items, whose number is not known when the component
-- | is built. The six laws — two on
-- | components, four on merges — are stated once in `Data.Profunctor.Row`
-- | ("The laws") and read per shape in the four `Data.Profunctor.Row.*`
-- | headers; nothing of them is restated here. How applications are
-- | written over this module is the skill's `writing.md`.
-- |
-- | **The gate is written out.** A **gate** holds a record output until
-- | every owned field has a value, then keeps the last values. Every
-- | product-shaped output — the `}{` merge over its owned labels, the
-- | keyed collection's gather over its item keys — keeps what each merge
-- | operand or item last said and emits once all have spoken, once per
-- | feed. Each is written in
-- | place on the core type: the values held, the depth of the feed under
-- | way and whether an emission is due, in refs allocated at registration.
-- | What is kept is finite and no payload is inspected, which is what
-- | lets the merge laws be checked over every script to a bound rather
-- | than sampled (test/Exhaustive.purs).
module PUI
  -- the core type, the scope and the host classes, the diagnostics
  ( PUI(..)
  , Registration
  , Feed
  , Emit
  , Step
  , Answer
  , Logged
  , Sink
  , Scope
  , rootScope
  , onCancel
  , onLeave
  , onPresence
  , scopeSuspended
  , class Scoped
  , scope
  , within
  , class Hosting
  , hosting
  , parked
  , setSink
  , setTracing
  , setDiagnostics
  , diagnosticsOn
  -- plumbing: what the vocabularies and the law tests build on.
  -- The leaf protocol by shape: }{
  , recordToRecordLeaf
  , parsed
  , debounced
  -- }[
  , eventLeaf
  , eventLeafOf
  , pickedOf
  , hearing
  , gesturing
  -- ][
  , variantToVariantLeaf
  , optionLeaf
  , confirmedOver
  , waitingOver
  , unanswering
  -- ]{
  , statusOver
  , statusOver'
  , concluding
  -- what enters from the host
  , source
  , reading
  , stamping
  , cue
  , announce
  , begun
  -- the vocabulary: what an application writes, with the words `Adopters` re-exports
  , action
  , feeds
  , capture
  , fold
  , held
  , folded
  , stepped
  , static
  , ticks
  , edits
  , with
  , closed
  , looped
  , inCase
  , inCaseAt
  , awaited
  , each
  , provided
  , providedAt
  , introduced
  , supplied
  , derivation
  , derived
  , acknowledged
  , continued
  , module Adopters
  )
  where

import Data.Profunctor.Keyed.Structural (withStructuralEq)
import Prelude

import Data.Array as Array
import Data.Either (Either(..), either)
import Data.Foldable (elem, foldMap, foldl, for_)
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.Newtype (class Newtype)
import Data.Map as Map
import Data.Set as Set
import Data.Profunctor.Zero (class Zero, zeroArrow)
import Data.Profunctor (class Profunctor, dimap, lcmap, rmap)
import Data.Profunctor.Keyed.ArrayToArray (class ArrayToArray)
import Data.Profunctor.Keyed.ItemToArray (class ItemToArray)
import Data.Profunctor.Keyed.ItemToItem (class ItemToItem)
import Data.Profunctor.Keyed.ArrayToItem (class ArrayToItem)
-- the words an application writes beside the vocabularies' leaves,
-- re-exported so it needs the row modules only for the `.do` merges. The
-- one-label strengths `focusField`/`focusCase` and the adopters
-- (`atField`/`atCase`, `toField`) are deliberately absent: a vocabulary
-- lifts each `}{` leaf by `focusField @l` inside and nests a sub-record
-- itself, and every leaf narrows its input and output itself, so an
-- application places nothing at a row (guardrails L3).
import Data.Profunctor.Row (Ocular) as Adopters
-- Of the keyed square's label forms an application has the ones typed
-- at rows (`Data.Profunctor.Keyed`, *The forms*): an array is a field of a
-- record and an item fed one at a time is the payload of a case, so
-- each is a component of its member's shape and an operand of that
-- shape's merge. `focusArray` alone is given bare, for the content of a word
-- that holds the array's field. The other bare forms, and the forms
-- over a function of the two members fed one item at a time, stay the
-- algebra's: no application has a use for one.
import Data.Profunctor.Keyed.ArrayToArray (focusArray, focusArrayField, focusArrayOf, focusArrayWithin) as Adopters
import Data.Profunctor.Keyed.ItemToArray (toArrayCase) as Adopters
import Data.Profunctor.Keyed.ItemToItem (focusItemCase) as Adopters
import Data.Profunctor.Keyed.ArrayToItem (atArrayField, atArrayOf) as Adopters
import Data.Profunctor.Row (class Owned, ownedLabels, class RecordToRecord, class RecordToVariant, class VariantToRecord, class VariantToVariant, atCase, beside, focusCase, recordToRecord, recordToVariant, toCase, toField, dropped, variantToVariant)
import Data.String (joinWith)
import Data.Int (floor, toNumber)
import Data.DateTime.Instant (unInstant)
import Effect.Now (now)
import Data.Time.Duration (Milliseconds(..))
import Data.Traversable (for, sequence_, traverse, traverse_)
import Data.Tuple (Tuple(..), fst, snd)
import Data.Symbol (class IsSymbol, reflectSymbol)
import Data.Variant (class Contractable, Variant, case_, contract, inj, on, prj)
import Data.Variant.Internal (VariantRep(..))
import Prim.Row (class Cons)
import Type.Proxy (Proxy(..))
import Unsafe.Coerce (unsafeCoerce)
import Effect (Effect)
import Effect.Aff (Aff, attempt, delay, finally, joinFiber, launchAff, launchAff_, makeAff, message, nonCanceler)
import Effect.Class (class MonadEffect, liftEffect)
import Effect.Ref as Ref
import Effect.Unsafe (unsafePerformEffect)
import Record (get, insert, set) as Record
import Record.Unsafe (unsafeDelete, unsafeGet, unsafeSet)

--------------------------------------------------------------------------------
-- The core type
--------------------------------------------------------------------------------

-- | What a step leaves running: complete when the runs the step started
-- | are over — the `Aff` of an `action`, and whatever that run's outcome
-- | started in turn. A step that started nothing answers `pure unit`,
-- | complete as it is launched; steps side by side are over when both
-- | are (`<>`).
type Answer = Aff Unit

-- | One feed or one emission and everything it causes synchronously, as
-- | the laws read it. Within the step the emissions it causes answer the
-- | feed — a record output owes one whole row (law 2), and `unanswering`
-- | drops them; after it, the `Answer` it returns.
type Step = Effect Answer

-- | A component's input leg: each value fed to it is one `Step`.
type Feed i = i -> Step

-- | The continuation a component emits into: each emission is one `Step`.
type Emit o = o -> Step

-- | The one moment an instance is wired up: handed the downstream `Emit`,
-- | it allocates its state and returns its `Feed`. A feed therefore
-- | cannot precede registration, and a component that only forwards needs
-- | no state: the continuation is in scope where the leg is made.
type Registration i o = Emit o -> Effect (Feed i)

-- | A component built in `m`, then registered.
newtype PUI m i o = PUI (m (Registration i o))

--------------------------------------------------------------------------------
-- Composition in sequence
--------------------------------------------------------------------------------

derive instance Newtype (PUI m i o) _

instance Functor m => Profunctor (PUI m) where
  dimap pre post (PUI p) = PUI $ p <#> \reg prop -> (_ <<< pre) <$> reg (prop <<< post)

instance Apply m => Semigroupoid (PUI m) where
  -- downstream registers first: emissions made during upstream's
  -- registration (announcements, seeds) must find downstream's wiring
  -- already listening — and its input leg is what upstream registers with
  compose (PUI p2) (PUI p1) = PUI ado
    reg1 <- p1
    reg2 <- p2
    in \prop -> do
      leg2 <- reg2 prop
      reg1 \x -> do
        tr "compose: passed downstream" x
        leg2 x

-- | `identity` forwards its input straight to its output, each feed
-- | emitted unchanged, and is the unit of `compose`. It is also the unit
-- | of both diagonal merges at their unit object and, entered from the
-- | empty variant, of `]{` — the unit axis of each shape header.
instance Applicative m => Category (PUI m) where
  -- registration hands the continuation over, so `identity` is the
  -- continuation itself: no state, nothing per instantiation
  identity = PUI $ pure pure

--------------------------------------------------------------------------------
-- The start and the two ends
--------------------------------------------------------------------------------

-- | **The start: the terminal record's one answer.** A record row holds a
-- | value from its start; a case of a variant row is merely emitted.
-- | `announce a :: p {} a` is how `PUI` supplies that first value: one
-- | emission of `a` at registration, then nothing — the `{}` it is fed is
-- | ignored. `begun` is derived from it. An application's
-- | seed is no `announce`: `with` answers every feed, the law's
-- | right-hand side below.
-- |
-- | `{}` has exactly one value, so every feed of a `{}`-input component is
-- | a repetition of the first, and the Repetition law of a record input
-- | makes answering it once and answering it every time the same
-- | behaviour:
-- |
-- |   * **answer** — `announce a ≈ lcmap (const a) identity`, up to
-- |     stutter; on a timeless profunctor that is an equality, `const`.
-- |   * **early** — the answer comes at registration, before any feed,
-- |     and (by Repetition) never again: feeding it `{}` changes nothing.
-- |
-- | The earliness is `PUI`'s structure, not algebra, so this is a word
-- | and no class (`(->)` has no registration moment, guardrails L2).
-- | The merge units do *not* announce — the record gates ignore a
-- | contribution of zero fields — so emitting at registration is this
-- | word's work alone (L5).
announce :: forall m a. Applicative m => a -> PUI m {} a
announce a = PUI $ pure \prop -> do
    _ <- prop a
    pure mempty

-- | **Having begun**: one `{}` at registration and none
-- | after — `announce` of the terminal record entered from the empty
-- | variant, `lcmap case_ (announce {})`, so it is no primitive. It is
-- | the head every mount puts before an application (`mounted (begun >>>
-- | app)`, guardrails L7). Law: **once** — exactly one `{}` reaches what
-- | follows, after it has registered and before the mount returns.
-- | Plumbing.
begun :: forall m. Applicative m => PUI m (Variant ()) {}
begun = lcmap case_ (announce {})

-- | Discharge a pipeline's initial obligation with its starting value,
-- | the **seed**: every feed reaches the pipeline as the seed, `lcmap
-- | (const seed)`. After `begun` that is the one feed of `{}`, the start;
-- | after a `cue`, captured, it is every cue, so `c >>> capture @l >>> ( … #
-- | looped # with seed # closed )` starts over on each. Nothing is fed at registration: a
-- | pipeline no one feeds never gets its seed. The seed is whatever the
-- | pipeline's first component takes — the state row into `looped` (`w #
-- | looped # with seed`), or into a pipeline with no `looped` — and its
-- | signature states that row. It is never `{}`: a pipeline opened by an
-- | action (`feeds @l` above `looped`) is written with no `with`. What
-- | `with` is fed is not read, so it stands at any row. A pipeline's
-- | residual input row *is* its initial-state obligation, discharged by
-- | `with` down to `{}`, the one record with a single value, which every
-- | mount demands.
with :: forall a m b r. Applicative m => a -> PUI m a b -> PUI m { | r } b
with a w = lcmap (const a) w

-- | A chain **closed**: the row it ends in is let go and nothing leaves —
-- | `with`'s mirror, the last word of a pipeline (`# looped # with seed #
-- | closed`; `# closed` under a pipeline with no `looped`). `with` enters from
-- | `{}` with a value; this exits into `[]` with none, `}[`'s unit
-- | composed after the chain, and every mount demands both ends: `PUI m
-- | {} []`, the pipeline with nothing left to supply and nothing left to
-- | hear. It takes a **record**: state that leaves
-- | has no reader, and letting it go loses nothing, while a case
-- | that leaves is one nobody heard, so a chain ending in a variant with
-- | a case left is a type error at this word, `Variant` against `Record`
-- | — handle the cases and turn them back into the row (`# stepped`) or
-- | end them (`# acknowledged`). A
-- | chain already at `[]` is closed and takes no word. Laws: **silence**
-- | — whatever the chain emits, at registration or after, nothing is
-- | emitted; **transparency** — the chain is registered and fed exactly
-- | as it is without the word.
closed :: forall m a r. Applicative m => PUI m a { | r } -> PUI m a (Variant ())
closed w = w >>> zeroArrow

-- | `PUI`'s **silent component**: fed anything, emitting nothing —
-- | the one component into `[]`, the variant with no case, and `announce`'s
-- | mirror (`announce a` leaves `{}` and needs a value; this enters `[]`
-- | and needs none). `rmap case_` places it at any variant row
-- | (`acknowledged`'s exit); placed at `[]` it is `}[`'s unit,
-- | `zeroArrow` (guardrails L5), which `closed` composes after a
-- | pipeline. Private: an application reaches `[]` by `closed` or
-- | `acknowledged`.
silent :: forall m a b. Applicative m => PUI m a b
silent = PUI $ pure \_ -> pure mempty

--------------------------------------------------------------------------------
-- The loop
--------------------------------------------------------------------------------

-- | **`looped`** — `announce`'s sibling: `announce` says *a beginning
-- | exists* (one registration moment), `looped` says *feedback exists* (an
-- | emission can re-enter its own input), the two things a timeless
-- | profunctor lacks. The `}{` **self-trace**: feed a
-- | component its own emissions, re-entrancy-guarded — leaves echo on a
-- | feed, and the guard swallows the echoes the re-feed provokes. A
-- | primitive because no ecosystem class reaches it: on a gated
-- | carrier a positional trace (`Costrong`'s `unfirst`) cannot
-- | self-feed (no `c` before the first emission, no emission before the
-- | first input — the gate deadlocks), so `PUI` instantiates no
-- | co-strength. The looped value is the state row, stated by the seed's
-- | signature, not on `looped` (`w # looped # with seed`,
-- | `seed :: { n :: Int }`); a pipeline has only one, cut at the
-- | record junction where the state is held, an emitted case re-entering
-- | through the `]{` component answering its case — so every component
-- | of its body passes the row it is fed (guardrails L7). A loop
-- | through a variant, or through one field of the row, has no word
-- | (`Data.Profunctor.Row`, *What is deliberately not here*).
-- |
-- | Laws — the trace axioms restricted to the diagonal, stated up to
-- | observational equivalence (the component's emissions; inner feeds compared up
-- | to consecutive duplication, the quotient feed-idempotence licenses):
-- |
-- | ```
-- | looped identity         = identity                        (yanking)
-- | looped (dimap f f⁻¹ g)  = dimap f f⁻¹ (looped g)          (conjugation — dinaturality at an iso f)
-- | looped (looped g)       ≈ looped g                        (idempotence: the guard; nesting only duplicates feeds)
-- | ```
-- |
-- | Conjugation needs the inverse pair: `dimap f f` in both positions is
-- | false for every non-involutive iso (counterexample in test/Main.purs).
-- | The triple is necessary, not sufficient — `looped = identity`
-- | satisfies all three — so what the word *means* is a fourth,
-- | behavioral law (temporal, like `announce`'s): **re-entry** — each
-- | emission of the wrapped component is fed back to it exactly once,
-- | before propagating; the echoes that re-feed provokes are swallowed.
-- | The re-entry guard is the Repetition law of a record input made
-- | operational, and `looped` does not deadlock where a positional
-- | trace would because a record input is **shared** — the loop-back
-- | and the outside are two feeders of one input row; what is not a row
-- | consequence is the cycle itself, an emission becoming a feed.
-- | `looped` hides nothing and takes no seed of its own: it exposes the
-- | whole row and is primed by its first feed (`with seed`) — a looped
-- | value is a state field, never a hidden input.
-- |
-- | Wrapped around a record merge it supplies the sibling cross-feed the
-- | gated merge omits — every operand sees every emission re-broadcast,
-- | each gate retaining its side's last contribution. For components
-- | lifted to the whole row the re-broadcast is what keeps exactness
-- | honest: each `focusField @l` lift re-attaches the other fields it
-- | retained at its last feed, and the loop re-feeds every component on
-- | every emission, so none can emit a stale sibling for longer than the
-- | step in flight — which is why such components live inside `looped`.
-- |
-- | Its body is built in a scope of the loop's own, opened here and
-- | never suspended, resumed or cancelled by it: a mark on the subtree,
-- | which is how a collection fed one item at a time fails by name when
-- | it is written inside the loop (guardrails L14).
looped :: forall r m. Scoped m => PUI m { | r } { | r } -> PUI m { | r } { | r }
looped (PUI p) = PUI do
  -- the body is built in a scope of the loop's own, marked and never
  -- changed, so a word that must not stand inside the loop can tell
  outer <- scope
  own <- liftEffect $ scopeMarked true (Just outer) Active
  reg <- within own p
  pure \prop -> do
    busyRef <- Ref.new false
    -- `Just pending` while the body is being wired: downstream registers
    -- first (`compose`), so an emission made during registration — a
    -- seed, announced from the loop's last component — has no input
    -- leg to re-enter yet. It is held and re-fed once the body is wired.
    wiringRef <- Ref.new (Just [])
    legRef <- Ref.new Nothing
    let
      refeed u = do
        busy <- Ref.read busyRef
        if busy
          then tr "looped: echo swallowed (re-entrant)" u $> pure unit
          else do
            tr "looped: re-feeding emission" u
            Ref.write true busyRef
            fed <- Ref.read legRef >>= foldMap (_ $ u)
            Ref.write false busyRef
            out <- prop u
            pure (fed <> out)
    leg <- reg \u -> do
      wiring <- Ref.read wiringRef
      case wiring of
        Just pending -> do
          tr "looped: emission while wiring, held until the body is wired" u
          Ref.write (Just (pending <> [ u ])) wiringRef $> pure unit
        Nothing -> refeed u
    Ref.write (Just leg) legRef
    pending <- Ref.read wiringRef
    Ref.write Nothing wiringRef
    for_ (fromMaybe [] pending) (void <<< refeed)
    pure leg

--------------------------------------------------------------------------------
-- The four merges
--------------------------------------------------------------------------------

-- The four row merges, one instance per shape, in the order of the grid in
-- Data.Profunctor.Row ("The laws"): }{, }[, ][, ]{. Each is its input's
-- half with its output's: a record input is broadcast and a variant
-- input dispatched; a record output is gated (`recordGate`) and a
-- variant output passed on.

instance Applicative m => RecordToRecord (PUI m) where
  recordToRecord
    :: forall i o1 o2 o
     . Owned o1 o2 o
    => PUI m { | i } { | o1 }
    -> PUI m { | i } { | o2 }
    -> PUI m { | i } { | o }
  recordToRecord (PUI q1) (PUI q2) = PUI ado
    reg1 <- q1
    reg2 <- q2
    in \prop -> do
      gate <- recordGate "}{" owned.first owned.second prop
      leg1 <- reg1 gate.first
      leg2 <- reg2 gate.second
      -- broadcast in: every side is fed, so a feed emits when every
      -- side owning a field answered it
      pure \new -> gate.step (\answered -> (Array.null owned.first || answered.first) && (Array.null owned.second || answered.second))
        ((<>) <$> leg1 new <*> leg2 new)
    where
    owned = ownedLabels @o1 @o2 @o

-- The record gate, the output half of the two merges with a record
-- output: what each owned label last held, how deep the feed under way
-- is nested, and which sides answered it. A side's emission inside a
-- feed waits for the feed's end, between feeds it leaves at once,
-- retain-last, and the row leaves whole once every label has been heard
-- from, never torn. A side owning no field has no label here: its only
-- possible emission is the informationless {}, so it never starves its
-- sibling and neither opens the gate nor makes it emit again —
-- `identity @{}`, a silent `{}`-output component and an announcing one
-- are indistinguishable as operands. Which feeds emit is the input
-- half's to say (`step`'s first argument): a feed provoked by an
-- emission only feeds, and the outermost one emits.
recordGate
  :: forall o1 o2 o
   . String
  -> Array String
  -> Array String
  -> Emit { | o }
  -> Effect
       { first :: Emit { | o1 }
       , second :: Emit { | o2 }
       , step :: ({ first :: Boolean, second :: Boolean } -> Boolean) -> Step -> Step
       }
recordGate shape labels1 labels2 prop = do
  knownRef <- Ref.new Map.empty
  depthRef <- Ref.new 0
  answered1Ref <- Ref.new false
  answered2Ref <- Ref.new false
  guard1 <- gateGuard
  guard2 <- gateGuard
  let
    labels = labels1 <> labels2
    emitRow = do
      known <- Ref.read knownRef
      case traverse (\l -> Tuple l <$> Map.lookup l known) labels of
        Just fields -> guard1.fed *> guard2.fed *> prop (assembledRow fields)
        Nothing -> mergeWithheld shape labels1 labels2 guard1 guard2 (Array.filter (not <<< (_ `Map.member` known)) labels) $> pure unit
    contributed answeredRef fields
      | Array.null fields = pure (pure unit)
      | otherwise = do
          Ref.modify_ (\known -> foldl (\m (Tuple l v) -> Map.insert l v m) known fields) knownRef
          depth <- Ref.read depthRef
          if depth > 0 then Ref.write true answeredRef $> pure unit else emitRow
  pure
    { first: contributed answered1Ref <<< fieldsOf labels1
    , second: contributed answered2Ref <<< fieldsOf labels2
    , step: \emits feeding -> do
        Ref.modify_ (_ + 1) depthRef
        fed <- feeding
        depth <- Ref.modify (_ - 1) depthRef
        if depth > 0 then pure fed
        else do
          first <- Ref.read answered1Ref <* Ref.write false answered1Ref
          second <- Ref.read answered2Ref <* Ref.write false answered2Ref
          if emits { first, second } then (fed <> _) <$> emitRow else pure fed
    }

-- Both sides shared. Broadcast in, each emission passed on at once,
-- nothing gated and nothing kept, so what a feed provokes is the
-- operands' (arming and repetition, for a vocabulary's interactions);
-- hence `Applicative m`: no state here.
instance Applicative m => RecordToVariant (PUI m) where
  recordToVariant (PUI p1) (PUI p2) = PUI ado
    reg1 <- p1
    reg2 <- p2
    in \prop -> do
      leg1 <- reg1 prop
      leg2 <- reg2 prop
      pure \new -> leg1 new <> leg2 new

-- The zero, every merge's unit operand.
instance Applicative m => Zero (PUI m) where
  zeroArrow = silent

-- dispatch in, each emission passed on at once — the shape's projection law: no
-- broadcast, so nothing to step; a variant out, so nothing to gate. Hence
-- `Applicative m`: no state here either.
instance Applicative m => VariantToVariant (PUI m) where
  variantToVariant
    :: forall i1 i2 i o
     . Owned i1 i2 i
    => PUI m [ | i1 ] [ | o ]
    -> PUI m [ | i2 ] [ | o ]
    -> PUI m [ | i ] [ | o ]
  variantToVariant (PUI p1) (PUI p2) = PUI ado
    reg1 <- p1
    reg2 <- p2
    in \prop -> do
      leg1 <- reg1 prop
      leg2 <- reg2 prop
      pure \v ->
        if Array.elem (tagOf v) cases.first then leg1 (unsafeCoerce v)
        else if Array.elem (tagOf v) cases.second then leg2 (unsafeCoerce v)
        else mempty
    where
    cases = ownedLabels @i1 @i2 @i
    tagOf :: [ | i ] -> String
    tagOf w = case unsafeCoerce w of VariantRep rep -> rep.type

-- dispatch in, the record gate out: a case reaches the one operand
-- owning it, so a feed emits when that operand answered it, the other
-- operand's fields as last heard. An operand owning no field is
-- already satisfied, as at `}{`: a case fed to it restates the row.
instance Applicative m => VariantToRecord (PUI m) where
  variantToRecord
    :: forall i1 i2 i o1 o2 o
     . Owned i1 i2 i
    => Owned o1 o2 o
    => PUI m [ | i1 ] { | o1 }
    -> PUI m [ | i2 ] { | o2 }
    -> PUI m [ | i ] { | o }
  variantToRecord (PUI p1) (PUI p2) = PUI ado
    reg1 <- p1
    reg2 <- p2
    in \prop -> do
      gate <- recordGate "]{" fields.first fields.second prop
      leg1 <- reg1 gate.first
      leg2 <- reg2 gate.second
      pure \v ->
        if Array.elem (tagOf v) cases.first then gate.step (\answered -> Array.null fields.first || answered.first) (leg1 (unsafeCoerce v))
        else if Array.elem (tagOf v) cases.second then gate.step (\answered -> Array.null fields.second || answered.second) (leg2 (unsafeCoerce v))
        else mempty
    where
    cases = ownedLabels @i1 @i2 @i
    fields = ownedLabels @o1 @o2 @o
    tagOf :: [ | i ] -> String
    tagOf w = case unsafeCoerce w of VariantRep rep -> rep.type

-- | A field's value held by the record merge: stored under its label and
-- | re-attached when the row is emitted, never inspected.
data Field

assembledRow :: forall r. Array (Tuple String Field) -> { | r }
assembledRow = unsafeCoerce <<< foldl (\r (Tuple l v) -> unsafeSet l v r) {}

fieldsOf :: forall r. Array String -> { | r } -> Array (Tuple String Field)
fieldsOf labels r = labels <#> \l -> Tuple l (unsafeGet l r)

-- | A contribution the record merge withholds: traced, and the guard of
-- | the side that has spoken started, naming the fields still waited for
-- | (handed to the sink as data, so a host's sink can point at what it
-- | stamped with them).
mergeWithheld :: String -> Array String -> Array String -> GateGuard -> GateGuard -> Array String -> Effect Unit
mergeWithheld shape labels1 labels2 guard1 guard2 missing = do
  tr ("merge " <> shape <> ": contribution withheld (fields " <> renderFieldNames missing <> " not heard from yet)") missing
  armSpoken labels1 guard1
  armSpoken labels2 guard2
  where
  -- the side that spoke owns fields and none of them is missing
  armSpoken labels guard =
    when (not (Array.null labels) && not (Array.any (_ `elem` missing) labels)) $
      guard.blocked (starving (renderFieldNames labels) (renderFieldNames missing)) missing
  starving mine sibling = shape <> " merge: emissions dropped for 3s — the operand producing " <> mine
    <> " keeps emitting, but the sibling fields " <> sibling
    <> " have never been heard from, so the merged record cannot complete. Nothing gives those fields a value: seed them (`with`), put a source on them, or close a line of interactions and transactions left open (`# stepped`)."

--------------------------------------------------------------------------------
-- Strengths
--------------------------------------------------------------------------------

-- `PUI` has no `Strong` or `Choice` instance: what a strength does is
-- the diagonal merge beside `identity`, its residual operand
-- (Data.Profunctor.Row, "The residual operand"), written over the merge
-- where it is needed — `focusField`/`focusCase` at one label, the merge
-- with `identity` at row granularity.
-- The merge's refs are allocated at registration, once per
-- instantiation, which keeps every `focusArrayOf` row on its own, and an
-- emission before any feed arrived is the merge's to withhold, so the
-- ecosystem law `lmap fst = rmap fst <<< first` would hold only as
-- primed equivalence: a pre-feed emission is dropped, not delayed (a
-- permanent prefix difference, tested as such in test/Main.purs).

--------------------------------------------------------------------------------
-- Scope: a subtree that is out
--------------------------------------------------------------------------------

-- A **scope** is `PUI`'s record of whether a subtree is on the host, and
-- the one place that is decided. A pane **suspends** its content's scope
-- and resumes it, a collection **cancels** the scope of an item that
-- leaves, and two things follow from that one fact. The host
-- puts the content aside and back (`Scoped`: what it built within the
-- scope follows it). And every word whose emissions have no cause in a
-- feed — a tick, an effect settling — reads the scope it was built in,
-- so a `ticks` inside skips its beats and an `action` that settles
-- inside posts nothing: the pane law — a detached interaction *is*
-- silent — holds for interactions that originate their cases themselves,
-- not only for those the host no longer shows. In a cancelled scope a
-- `ticks` ends its loop and the finalizers registered on the scope run
-- (an observer disconnects). Scopes
-- nest, a child active only while every ancestor is. Retention is untouched:
-- suspension stops a subtree from speaking, not from remembering, and a
-- re-attached pane resumes where it was.

-- Whether the subtree a scope governs is attached (`Active`), parked
-- by its pane (`Suspended`) or gone for good (`Cancelled`).
data ScopeState = Active | Suspended | Cancelled

derive instance Eq ScopeState

-- | The scope of a subtree: its own state, its parent (a child is active only
-- | while every ancestor is), its children (cancelled with it), what to
-- | do each time it is resumed or suspended, what to do when it is the
-- | one cancelled, and the finalizers to run once when it ends, cancelled
-- | itself or with an ancestor. It carries one mark besides, which never
-- | changes: whether it is the scope `looped` opened for its body, so a
-- | word that must stand outside the loop can tell when it is built
-- | (`outsideLoop`).
newtype Scope = Scope
  { id :: Int -- among its parent's children
  , state :: Ref.Ref ScopeState
  , parent :: Maybe Scope
  , children :: Ref.Ref (Map.Map Int Scope)
  , born :: Ref.Ref Int -- the children it has had, the last one's `id`
  , presences :: Ref.Ref (Array (Boolean -> Effect Unit))
  , leavings :: Ref.Ref (Array (Effect Unit))
  , finalizers :: Ref.Ref (Array (Effect Unit))
  , looping :: Boolean -- the scope `looped` opens for its body: a mark, never changed
  }

-- | The root scope, on the host from the start: the one a mount opens.
rootScope :: Effect Scope
rootScope = newScope Nothing Active

-- A scope under its parent, starting in the given state.
newScope :: Maybe Scope -> ScopeState -> Effect Scope
newScope = scopeMarked false

scopeMarked :: Boolean -> Maybe Scope -> ScopeState -> Effect Scope
scopeMarked looping parent st = do
  id <- maybe (pure 0) (\(Scope p) -> Ref.modify (_ + 1) p.born) parent
  s <- Scope <$> ({ id, state: _, parent, children: _, born: _, presences: _, leavings: _, finalizers: _, looping }
    <$> Ref.new st <*> Ref.new Map.empty <*> Ref.new 0 <*> Ref.new [] <*> Ref.new [] <*> Ref.new [])
  for_ parent \(Scope p) -> Ref.modify_ (Map.insert id s) p.children
  pure s

-- Whether a subtree stands inside the loop: its scope, or one above it,
-- is the one `looped` opened.
insideLoop :: Scope -> Boolean
insideLoop (Scope s) = s.looping || maybe false insideLoop s.parent

-- | Attached: this scope and every ancestor is `Active`.
scopeActive :: Scope -> Effect Boolean
scopeActive (Scope s) = do
  st <- Ref.read s.state
  if st /= Active then pure false else maybe (pure true) scopeActive s.parent

-- | Gone for good: this scope or an ancestor is `Cancelled`.
scopeCancelled :: Scope -> Effect Boolean
scopeCancelled (Scope s) = do
  st <- Ref.read s.state
  if st == Cancelled then pure true else maybe (pure false) scopeCancelled s.parent

-- | Put aside: this scope itself is `Suspended`, whatever its ancestors
-- | are. What a host builds within such a scope it builds parked (`Scoped`).
scopeSuspended :: Scope -> Effect Boolean
scopeSuspended (Scope s) = Ref.read s.state <#> (_ == Suspended)

-- Put the subtree aside (a pane whose case no longer holds): what
-- follows the scope's presence is told `false`, then the scope is
-- suspended. Nothing happens to a scope that is not active, so it is
-- idempotent, and a cancelled scope stays cancelled.
suspendScope :: Scope -> Effect Unit
suspendScope (Scope s) = do
  st <- Ref.read s.state
  when (st == Active) do
    Ref.read s.presences >>= traverse_ (_ $ false)
    Ref.write Suspended s.state

-- Put the subtree back (a pane whose case holds again): what follows the
-- scope's presence is told `true`, then the scope is active, so the
-- subtree is in place before anything in it may speak. Nothing happens
-- to a scope that is not suspended.
resumeScope :: Scope -> Effect Unit
resumeScope (Scope s) = do
  st <- Ref.read s.state
  when (st == Suspended) do
    Ref.read s.presences >>= traverse_ (_ $ true)
    Ref.write Active s.state

-- | Register what to do each time the scope itself is resumed (`true`)
-- | or suspended (`false`): how a host puts back, and aside, what it
-- | built within it. Told before the state changes, once per change.
onPresence :: Scope -> (Boolean -> Effect Unit) -> Effect Unit
onPresence (Scope s) act = Ref.modify_ (_ <> [ act ]) s.presences

-- End the subtree, for good. What was registered with `onLeave` on
-- this scope runs first, while it is still what it was — the host
-- taking away what it built within it. Then the subtree ends: the
-- scope is cancelled, its children end first, its finalizers run once,
-- and it leaves its parent's children. Only the scope that is
-- cancelled leaves so: what stands inside it goes with it, and its
-- descendants' `onLeave` is not run.
cancelScope :: Scope -> Effect Unit
cancelScope sc@(Scope s) = do
  st <- Ref.read s.state
  unless (st == Cancelled) do
    Ref.read s.leavings >>= sequence_
    ended sc
    for_ s.parent \(Scope p) -> Ref.modify_ (Map.delete s.id) p.children

-- A scope ended, itself or with an ancestor: cancelled, its children
-- ended first, then its finalizers run once and nothing follows it more.
ended :: Scope -> Effect Unit
ended (Scope s) = do
  st <- Ref.read s.state
  unless (st == Cancelled) do
    Ref.write Cancelled s.state
    Ref.read s.children >>= traverse_ ended
    Ref.write Map.empty s.children
    fins <- Ref.read s.finalizers
    for_ [ s.finalizers, s.leavings ] (Ref.write [])
    Ref.write [] s.presences
    sequence_ fins

-- | Register what to do when the scope itself is cancelled: how a host
-- | takes away for good what it built within it (a collection's item
-- | that leaves). It does not run when the scope ends with an ancestor,
-- | whose own leaving takes everything inside along.
onLeave :: Scope -> Effect Unit -> Effect Unit
onLeave (Scope s) act = Ref.modify_ (_ <> [ act ]) s.leavings

-- | Register what to undo when the scope ends, cancelled itself or with
-- | an ancestor (an observer to disconnect, a timer to clear); on a scope
-- | already cancelled it runs now.
onCancel :: Scope -> Effect Unit -> Effect Unit
onCancel sc@(Scope s) fin = do
  cancelled <- scopeCancelled sc
  if cancelled then fin else Ref.modify_ (_ <> [ fin ]) s.finalizers

-- | A construction monad that knows **the scope of the subtree being
-- | built**: `scope` asks for it and `within` builds under another. The
-- | words that originate emissions with no cause in a feed ask for it
-- | (`ticks`, `action`, `source`, `cue`), and `PUI` opens a pane's scope
-- | with `within` (`parked`). A host opens one scope, the root at its
-- | mount (`rootScope`), and suspends, resumes or ends none: `PUI` keeps
-- | those to itself. What a host owes is to follow (`onPresence`,
-- | `onLeave`): whether a subtree is on the host is its scope's to say.
-- | Laws: **within** — `within s scope = pure s`, and the scope is as it
-- | was once `within` is over;
-- | **parked** — what is built within a scope that is suspended is placed
-- | nowhere; **present** — it stands where it was built from when the
-- | scope is resumed until it is suspended again, as it was left.
-- |
-- | `scope` and `within` are the reader of the scope, `ask` and `local`
-- | of `MonadReader Scope`, under names of their own because `local`
-- | owes the host nothing, where `within` owes it the two laws above.
-- | `Effect` carries no scope and has no instance: the law tests have a
-- | host of their own that is this reader and nothing more
-- | (`Test.Observing`'s `Bare`).
class MonadEffect m <= Scoped m where
  -- | The scope of the subtree being built.
  scope :: m Scope
  -- | Build under another scope, what is built following that scope.
  within :: forall a. Scope -> m a -> m a

--------------------------------------------------------------------------------
-- Development diagnostics
--------------------------------------------------------------------------------

-- The emission trace and the gate starvation watchdog: an instrument
-- pointed at the combinators, not part of the algebra they state. Both
-- switches and the log sink are parameters, so this has no JavaScript of
-- its own and both are no-ops until a platform installs a sink at its
-- mount, so a headless `spago test` over its probes is silent.

-- | Whatever a trace line carries, seen opaquely: `tr` is polymorphic in the
-- | logged value but a `Ref` cannot hold a `forall`, so the value crosses to
-- | the sink as this. Declared `foreign import data`, which needs no foreign
-- | *module*.
foreign import data Logged :: Type

-- | Where diagnostics go. A platform installs one; until then both are no-ops,
-- | so nothing prints even with the switches on. `warn` carries, beside the
-- | message, the field labels the failure is about (the starving gate's
-- | missing sibling fields; empty when the failure has no field locus) as
-- | data, so a host's sink can resolve each label to what the host stamped
-- | with it and log that.
type Sink =
  { trace :: String -> Logged -> Effect Unit
  , warn :: String -> Array String -> Effect Unit
  }

-- The one state kept at module level (guardrails L11): where diagnostics
-- go and which are on. Nothing a component is fed or emits depends on
-- it; a mount installs it, and until one does nothing is told.
instrument :: Ref.Ref { sink :: Sink, tracing :: Boolean, watchdog :: Boolean }
instrument = unsafePerformEffect (Ref.new { sink: { trace: \_ _ -> pure unit, warn: \_ _ -> pure unit }, tracing: false, watchdog: false })

-- | Install the sink: a platform passes whatever its host logs to, at its
-- | mount.
setSink :: Sink -> Effect Unit
setSink sink = Ref.modify_ _ { sink = sink } instrument

-- | Turn the emission trace on or off. Off at startup; a platform calls
-- | this with whatever switch its host offers.
setTracing :: Boolean -> Effect Unit
setTracing on = Ref.modify_ _ { tracing = on } instrument

-- | Turn the starvation watchdog on or off. Off at startup, so a `PUI m`
-- | that never opts in — the law tests' — stays silent. It switches only
-- | the watchdog, which costs a timer per gate: a failure (`warn`) is
-- | told whenever a sink is installed.
setDiagnostics :: Boolean -> Effect Unit
setDiagnostics on = Ref.modify_ _ { watchdog = on } instrument

-- | Whether development diagnostics are on — for a platform's own
-- | dev-only annotations.
diagnosticsOn :: Effect Boolean
diagnosticsOn = Ref.read instrument <#> _.watchdog

-- | Dev-mode emission trace: with `setTracing true`, log every propagation
-- | decision — values flowing between the components of a pipeline, loop
-- | re-feeds and swallowed echoes, and (most importantly) emissions
-- | *withheld* by gates, which are otherwise unseen. Zero cost when off beyond
-- | one flag read per emission.
tr :: forall a. String -> a -> Effect Unit
tr tag a = do
  { sink, tracing } <- Ref.read instrument
  when tracing $ sink.trace tag (unsafeCoerce a)

-- | Report a failure through the installed sink. Unlike `tr` this is **not**
-- | gated on the trace switch — a swallowed failure is exactly what leaves a
-- | pipeline dead with no diagnosis — but it is still a no-op until a
-- | platform installs a sink, so a headless `spago test` stays silent.
warn :: String -> Effect Unit
warn msg = do
  { sink } <- Ref.read instrument
  sink.warn msg []

type GateGuard = { blocked :: String -> Array String -> Effect Unit, fed :: Effect Unit }

-- | One-shot **starvation watchdog** for a gate, which otherwise
-- | withholds silently: `blocked msg labels` (called on each withheld
-- | emission or input) sets a timer on its first call; if the gate hasn't
-- | opened (`fed`) within 3 seconds, one warning prints `msg`, naming the
-- | gate and what it is waiting for, and hands the sink `labels`, the
-- | missing fields as data (`[]` where the failure has no field locus).
-- | Fires at most once per gate instance, and only under `setDiagnostics
-- | true`.
gateGuard :: Effect GateGuard
gateGuard = do
  fedRef <- Ref.new false
  armedRef <- Ref.new false
  pure
    { blocked: \msg labels -> do
        enabled <- diagnosticsOn
        armed <- Ref.read armedRef
        when (enabled && not armed) do
          Ref.write true armedRef
          launchAff_ do
            delay (Milliseconds 3000.0)
            liftEffect do
              fed <- Ref.read fedRef
              unless fed do
                { sink } <- Ref.read instrument
                sink.warn msg labels
    , fed: Ref.write true fedRef
    }

renderFieldNames :: Array String -> String
renderFieldNames [] = "{}"
renderFieldNames ls = "{ " <> joinWith ", " ls <> " }"

--------------------------------------------------------------------------------
-- The leaf protocol
--------------------------------------------------------------------------------

-- The leaf protocol, in the order of the shapes: }{, }[, ][, ]{.
-- Every leaf of every vocabulary is one of these over its own host
-- part, so the echoed feed a gate depends on, the guard around a write
-- to the host and the one-registration listener are written once, here.
-- What a host hands over is worded alike throughout: `show` writes to
-- it, `reports` registers what it tells back.

-- | The **`}{` leaf**: a value the host holds and may change from
-- | outside, or never changes (`held` false, `reports` registering
-- | nothing, `read` `pure`). `show` writes each fed value to the host
-- | unless `held` says a change is under way there (the hold guard — a
-- | feed never overwrites a change in progress); every feed is **echoed**
-- | whether written or not, so the lifted component emits the row and
-- | an enclosing gate opens; `reports` registers what the host signals
-- | when the value changed, and `read` reads that value off the host
-- | given the row last fed (so it can put the host's value back into the
-- | row). A report while a write is in progress is the write's own echo
-- | and is dropped, and a report before any feed has nothing to complete
-- | and is dropped too.
recordToRecordLeaf
  :: forall a
   . { show :: a -> Effect Unit
     , held :: Effect Boolean
     , reports :: Effect Unit -> Effect Unit
     , read :: a -> Effect a
     }
  -> Registration a a
recordToRecordLeaf leaf prop = do
  lastRef <- Ref.new Nothing
  guard <- writeGuard
  leaf.reports $ guard.reported do
    last <- Ref.read lastRef
    for_ last \a -> void $ leaf.read a >>= prop
  pure \a -> do
    Ref.write (Just a) lastRef
    isHeld <- leaf.held
    unless isHeld (guard.writing (leaf.show a))
    prop a

-- The guard around a leaf's own write to the host: what the host
-- reports while the leaf is writing is the leaf's doing, not the other
-- party's, and is not passed on.
writeGuard :: Effect { writing :: Effect Unit -> Effect Unit, reported :: Effect Unit -> Effect Unit }
writeGuard = Ref.new false <#> \busyRef ->
  { writing: \write -> Ref.write true busyRef *> write *> Ref.write false busyRef
  , reported: \report -> Ref.read busyRef >>= \busy -> unless busy report
  }

-- The record merge of a gesture source with `identity`, the row fed
-- riding beside the source: the source's case carries nothing, so the
-- case that leaves is `l` carrying `f` of the row last fed. Replay is
-- the merge's retention and nothing else: a case emitted before any
-- feed is withheld, a feed never emits.
replayed :: forall @l m r k v. Applicative m => IsSymbol l => Cons l k () v => ({ | r } -> k) -> PUI m { | r } [ occurred :: {} ] -> PUI m { | r } [ | v ]
replayed f src = rmap (inj (Proxy @l) <<< f <<< _.fed) (beside src)

-- | A host's **gestures**, as an interaction hears them: what a host
-- | reports about a gesture on something it built — the other party
-- | taking it up — is a `reports`, registering an action run on each, and
-- | a `withhold`, marking what was built unavailable or available again.
-- | Heard, each gesture runs `emit` and withholds what was built as
-- | `gesturing` says, for `PUI`'s repeat quantum. Which gesture counts,
-- | and on what, is the platform's to say: every platform hears its own
-- | through this, so every gesture is withheld alike. What it gives is
-- | what `eventLeaf` and `eventLeafOf` take, and what a leaf with a part
-- | of its own that emits registers with (the decision of a `][` leaf,
-- | `variantToVariantLeaf`'s `reports`). Plumbing.
hearing :: { reports :: Effect Unit -> Effect Unit, withhold :: Boolean -> Effect Unit } -> Step -> Effect Unit
hearing { reports, withhold } emit = gesturing repeatQuantum withhold emit >>= reports

-- | What a source does on each gesture: emit, and withhold itself — the
-- | host made to mark what it built unavailable, every further gesture
-- | dropped — until `quantum` has passed and what the emission started is
-- | over: the `Aff` the emission returned, joined with the wait. The
-- | quantum is what makes the second of two gestures in quick succession
-- | emit no case. Plumbing.
gesturing :: Milliseconds -> (Boolean -> Effect Unit) -> Step -> Effect (Effect Unit)
gesturing quantum withhold emit = do
  withheldRef <- Ref.new false
  pure do
    withheld <- Ref.read withheldRef
    unless withheld do
      Ref.write true withheldRef
      withhold true
      waited <- launchAff (delay quantum)
      running' <- emit
      launchAff_ do
        _ <- attempt running'
        joinFiber waited
        liftEffect do
          Ref.write false withheldRef
          withhold false

-- | How long after a gesture a further one on the same place emits no
-- | case: `PUI`'s repeat quantum.
repeatQuantum :: Milliseconds
repeatQuantum = Milliseconds 300.0

-- The source a gesture interaction is built from: each gesture `heard`
-- gives, a platform's gestures on what the content built last, read
-- where the content has been built, leaves as a case carrying nothing;
-- the content is fed the row and its output written off. One fixed
-- case: `replayed @l` relabels it while it attaches the row.
occurrences :: forall m a b. Apply m => m (Step -> Effect Unit) -> PUI m a b -> PUI m a [ occurred :: {} ]
occurrences heard (PUI content) = PUI ado
  reg <- content
  occurred <- heard
  in \prop -> do
    -- the content's output is not used: give it a sink so echoes flow
    leg <- reg \_ -> pure (pure unit)
    occurred (prop (inj (Proxy @"occurred") {}))
    pure leg

-- | The **`}[` leaf**, the gesture interaction over content built on the
-- | host: the content is fed the row and its output written off, and
-- | each gesture `heard` gives — a platform's gestures on what the
-- | content built last — leaves as case `l` carrying `f` of the row last
-- | fed. It is the record merge of the gestures with `identity`, so the
-- | replay is the merge's retention: a gesture before any row arrived is
-- | withheld, and a feed emits nothing (arming). Law: **one emission at
-- | a time** — after a gesture what was built is marked unavailable, a
-- | further gesture on it dropped, for 300 ms and for as long as what
-- | its emission started is still running (an `action`). Plumbing.
eventLeafOf :: forall @l m r k v b. Applicative m => IsSymbol l => Cons l k () v => ({ | r } -> k) -> m (Step -> Effect Unit) -> PUI m { | r } b -> PUI m { | r } [ | v ]
eventLeafOf f heard content = replayed @l f (occurrences heard content)

-- | `eventLeafOf` over a part that reads nothing, the case carrying the
-- | whole row: every vocabulary's plain gesture interactions are this
-- | over their own host part and their platform's gestures. Plumbing.
eventLeaf :: forall @l m r v. Applicative m => IsSymbol l => Cons l { | r } () v => m (Step -> Effect Unit) -> PUI m {} {} -> PUI m { | r } [ | v ]
eventLeaf heard chrome = eventLeafOf @l identity heard (lcmap (const {}) chrome)

-- | The **`][` leaf**: the leaf is `a → a`, a case's payload, lifted by
-- | `focusCase @l` into the variant row as a `}{` leaf's `a → a` is lifted
-- | by `focusField @l` into the record row. On a feed it `open`s and
-- | feeds the payload to its `content` — the `}{` component it holds
-- | while open — and answers **nothing**: a `][` leaf may wait, and this
-- | one waits for the host. When `reports` fires — the host's decision,
-- | registered with a `Step` where the other leaves register an `Effect
-- | Unit`, since the decision is a gesture and is heard as one
-- | (`hearing`), which waits out what the emission started —
-- | it `close`s and emits the row the content last answered, once; a
-- | decision before any feed has nothing to emit and is dropped, as is
-- | a second one before the next feed. When `cancels` fires — the host's
-- | cancel — it `close`s and emits nothing, forgetting the row;
-- | `dismissed` fires when the host closes it by itself, emitting
-- | nothing. Under `waitingOver` it has no cancel, and `acknowledged` drops
-- | its emission (beside `identity`, the case consumed); under
-- | `confirmedOver` it re-emits it (`focusCase @l`). The feed's **answer**
-- | is the whole span the leaf is open: over when it has been decided,
-- | cancelled or dismissed and what its emission started has finished, so
-- | the interaction that opened it is withheld until then. `reports` takes
-- | the decision with its answer, for a deciding source that is withheld
-- | like any interaction.
variantToVariantLeaf
  :: forall a
   . { open :: Effect Unit
     , close :: Effect Unit
     , content :: Registration a a
     , reports :: Step -> Effect Unit
     , cancels :: Effect Unit -> Effect Unit
     , dismissed :: Effect Unit -> Effect Unit
     }
  -> Registration a a
variantToVariantLeaf leaf prop = do
  shownRef <- Ref.new Nothing
  openingRef <- Ref.new Nothing
  let
    taken = Ref.read openingRef <* Ref.write Nothing openingRef
    over answer = traverse_ \opening -> do
      waiting <- Ref.read opening
      Ref.write (Right answer) opening
      for_ (either identity (const []) waiting) (_ $ answer)
  content <- leaf.content \a -> Ref.write (Just a) shownRef $> pure unit
  leaf.reports do
    shown <- Ref.read shownRef
    shown # foldMap \a -> do
      Ref.write Nothing shownRef
      opening <- taken
      leaf.close
      answer <- prop a
      over answer opening
      pure answer
  leaf.cancels do
    Ref.write Nothing shownRef
    opening <- taken
    leaf.close
    over (pure unit) opening
  leaf.dismissed (taken >>= over (pure unit))
  pure \a -> do
    opening <- Ref.read openingRef >>= case _ of
      Just opening -> pure opening
      Nothing -> do
        opening <- Ref.new (Left [])
        Ref.write (Just opening) openingRef
        pure opening
    leaf.open
    fed <- content a
    pure $ fed <> join (makeAff \settled -> do
      Ref.read opening >>= case _ of
        Right answer -> settled (Right answer)
        Left waiting -> Ref.write (Left (waiting <> [ settled <<< Right ])) opening
      pure nonCanceler)


-- | The **option leaf** — one case `c` of a field holding a variant,
-- | `[ c :: {} ] → [ | o ]`: options are merged `OneOf.do`, so each is
-- | fed only when the field holds its case. Fed, it marks itself picked
-- | on the host (`show`) and **echoes** its case, so the lifted merge
-- | answers every feed (one feed, one option, one echo). When `reports`
-- | fires and `picked` says the host picked it, it emits its case; a
-- | report while its own write is in progress is that write's echo and
-- | is dropped. Exclusivity is the merge's and the host's.
optionLeaf
  :: forall @c v b o
   . IsSymbol c
  => Cons c {} () v
  => Cons c {} b o
  => { show :: Effect Unit
     , reports :: Effect Unit -> Effect Unit
     , picked :: Effect Boolean
     }
  -> Registration [ | v ] [ | o ]
optionLeaf leaf prop = do
  guard <- writeGuard
  let emit = prop (inj (Proxy @c) {})
  leaf.reports $ guard.reported do
    picked <- leaf.picked
    when picked (void emit)
  pure \_ -> guard.writing leaf.show *> emit

-- | The **confirming `][` leaf** over a vocabulary's confirming `face`:
-- | `variantToVariantLeaf` over a host part of the vocabulary's own,
-- | handed the case label, which names its decision, and the content
-- | component. It emits the content's row once on the decision and
-- | nothing on a cancel. Here it is `focusCase @l`: opened by case `l`,
-- | the decision re-emitting it with the content's row, a cancel
-- | consuming it, every other case passing. How the cancel is worded is
-- | the face's to say. Plumbing.
confirmedOver
  :: forall @l m r b v
   . Applicative m
  => IsSymbol l
  => Cons l { | r } b v
  => (String -> PUI m { | r } { | r } -> PUI m { | r } { | r })
  -> PUI m { | r } { | r }
  -> PUI m [ | v ] [ | v ]
confirmedOver face content = focusCase @l $ face (reflectSymbol (Proxy @l)) content

-- | The **waiting `][` leaf** over a vocabulary's waiting `face`, handed
-- | the case label, which is its title, and the content component. It
-- | owns case `l`: opened by it, its content fed the payload until the
-- | other party closes it, which emits the case again with the content's
-- | row; a dismissal by the host emits nothing. The closing decides
-- | nothing, so how it is worded is the face's to say. Plumbing.
waitingOver
  :: forall @l m r v b o
   . Applicative m
  => IsSymbol l
  => Cons l { | r } () v
  => Cons l { | r } b o
  => (String -> PUI m { | r } { | r } -> PUI m { | r } { | r })
  -> PUI m { | r } { | r }
  -> PUI m [ | v ] [ | o ]
waitingOver face content = toCase @l $ atCase @l $ face (reflectSymbol (Proxy @l)) content

-- | A `]{` leaf over the leaf's drawn part, `face`, handed a function
-- | giving case `l`'s label, adopted at case `l` — every vocabulary's
-- | `]{` leaves owning one case are this over their own drawn part. The
-- | drawn part is fed the case and what is emitted is its payload,
-- | untouched: the payload is the next state, computed by the transaction
-- | that emitted the case. Plumbing.
statusOver
  :: forall @l m a v
   . Applicative m
  => IsSymbol l
  => Cons l a () v
  => ((a -> String) -> PUI m a {})
  -> PUI m [ | v ] a
statusOver face = statusOver' @l face (const (reflectSymbol (Proxy @l)))

-- | `statusOver` handing the drawn part `line`, a string of the payload,
-- | instead of the case label — every vocabulary's primed `]{` leaf.
-- | Plumbing.
statusOver'
  :: forall @l m a v
   . Applicative m
  => IsSymbol l
  => Cons l a () v
  => ((a -> String) -> PUI m a {})
  -> (a -> String)
  -> PUI m [ | v ] a
statusOver' face line = face line # atCase @l # concluding @l

-- | A `String` leaf **read as a value** it may not hold: `parsed @n @i
-- | render parse leaf` is the leaf at a two-case variant, case `n` holding
-- | what `parse` reads and case `i` the string it does not, so an invalid
-- | string stays in the state — where a pane can read it and a `provided`
-- | can withhold on it — instead of in the host alone, where a leaf typed
-- | at the bare value would leave it for the next broadcast to erase. Fed
-- | case `n`, the leaf is fed its `render`, so a string comes back as
-- | `render` writes it once the change is over (the hold guard keeps a
-- | change under way); fed the invalid string, it is fed it verbatim; fed
-- | any other case, the empty string. Which strings are values is the
-- | vocabulary's to say. Plumbing.
parsed
  :: forall @n @i m a v nr ir
   . Functor m
  => IsSymbol n
  => IsSymbol i
  => Cons n a nr v
  => Cons i String ir v
  => (a -> String)
  -> (String -> Maybe a)
  -> PUI m String String
  -> PUI m [ | v ] [ | v ]
parsed render parse = dimap written (\s -> maybe (inj (Proxy @i) s) (inj (Proxy @n)) (parse s))
  where
  written va = maybe (fromMaybe "" (prj (Proxy @i) va)) render (prj (Proxy @n) va)

--------------------------------------------------------------------------------
-- What comes from outside: sources, cues, facts and time
--------------------------------------------------------------------------------

-- | A **source**: a value the host gives from outside, which no seed can
-- | supply. The host's own facts (where the device is, the time) are
-- | never sources: a source owns a state field, and each change would
-- | be a turn of `looped`; they are read beside the state (`reading`). A source
-- | owns one field, `l`, and reads nothing, so its input is `{}`: it
-- | stands at the head of a pipeline, and one placed after a component
-- | that emits any field is a type error (there it is `# supplied`).
-- | It **announces** its first value at registration
-- | (`now`), so a merge of sources is a row the gate emits at once and
-- | keeps current. Every feed is answered with the last value held
-- | (Answer at `}{`), and each change the host reports is an emission
-- | outside any feed — a `}{` component whose edits are the host's. A
-- | value the host may never supply is a variant with its named cases,
-- | never a `Maybe`, so the gate never starves on it. The watch is quiet
-- | while the scope is suspended (a detached pane) and ends when it is
-- | cancelled. Several sources are merged, `AllOf.do`, each owning its
-- | field — the `}{` merge with owned fields at work, since a component
-- | lifted by `focusField @l` owns the whole row.
source
  :: forall @l m a r
   . Scoped m
  => IsSymbol l
  => Cons l a () r
  => Effect a
  -> ((a -> Effect Unit) -> Effect (Effect Unit))
  -> PUI m {} { | r }
source now watch = PUI do
  sc <- scope
  first <- liftEffect now
  lastRef <- liftEffect $ Ref.new first
  let row a = Record.insert (Proxy @l) a {}
  pure \prop -> do
    void $ Ref.read lastRef >>= prop <<< row
    stop <- watch \a -> do
      Ref.write a lastRef
      active <- scopeActive sc
      when active $ void $ prop (row a)
    onCancel sc stop
    pure \_ -> Ref.read lastRef >>= prop <<< row

-- | A **cue**: what starts a component from outside, `[] → [ l :: {} ]`
-- | — never fed, emitting case `l` each time `watch` signals, a
-- | subscription with no payload. A vocabulary's cues are this at one
-- | occasion each, the label being the application's name for what the
-- | occasion starts. It is a `][` operand owning no case, so cues merge
-- | as every `][` component does (`OneOf.do`), sharing the row they
-- | emit into; what follows owns the case, a transaction or a `capture`.
-- | `watch` is started at registration and ended with the scope; a cue
-- | in a suspended scope is not passed on. Plumbing.
cue :: forall @l m v. Scoped m => IsSymbol l => Cons l {} () v => (Effect Unit -> Effect (Effect Unit)) -> PUI m (Variant ()) [ | v ]
cue watch = PUI do
  sc <- scope
  pure \prop -> do
    stop <- watch do
      active <- scopeActive sc
      when active $ void $ prop (inj (Proxy @l) {})
    onCancel sc stop
    pure case_

-- | A component that **reads a fact beside the state**: the inner
-- | component is fed its row with `now` read under field `l`, and fed the
-- | row it was last fed again each time `follow` reports a change — a
-- | vocabulary's host facts are this at one fact each. A fact of the host
-- | is no state, so it is no state field and none of its changes is a
-- | turn of `looped`. Laws: **read at the feed** — every feed reaches the
-- | inner component with `now` as it is then; **followed** — each change
-- | reported re-feeds it the row last fed, with `now` read again, quietly
-- | while the scope is suspended; **nothing leaves on a change** — what
-- | it passes on while a change re-feeds it is not passed on; **the row
-- | leaves** — what it does emit, an edit, leaves without
-- | field `l`. The field must be one the row does not have: a fact
-- | written over a state field would be dropped with it on the way out.
-- | `follow` is started at registration and ended with the scope.
-- | Plumbing.
reading
  :: forall @l m a r t
   . Scoped m
  => IsSymbol l
  => Cons l a r t
  => Effect a
  -> (Effect Unit -> Effect (Effect Unit))
  -> PUI m { | t } { | t }
  -> PUI m { | r } { | r }
reading now follow (PUI inner) = PUI ado
  changeReg <- changes
  innerReg <- inner
  in \prop -> do
    rowRef <- Ref.new Nothing
    followingRef <- Ref.new false
    feedInner <- innerReg \o -> do
      following <- Ref.read followingRef
      if following then pure (pure unit) else prop (unsafeDelete name o)
    let feed row = now >>= \a -> feedInner (unsafeSet name a row)
    _ <- changeReg \_ -> Ref.read rowRef >>= foldMap \row -> do
      Ref.write true followingRef
      fed <- feed row
      Ref.write false followingRef
      pure fed
    pure \row -> do
      Ref.write (Just row) rowRef
      feed row
  where
  name = reflectSymbol (Proxy @l)
  PUI changes = followed follow :: PUI m {} { change :: Unit }

-- | An interaction whose case **carries a fact** as it leaves: `now` is
-- | read then and joins the payload of case `c` under field `l` (a
-- | vocabulary's stamping words are this). The function given to
-- | `action` still takes the case alone. `follow` runs from registration
-- | to the end of the scope and reports to no one: it keeps a fact the
-- | host only learns by watching (where the device is) current for the
-- | moment of the emission. Plumbing.
stamping
  :: forall @l @c m a b t v w i
   . Scoped m
  => IsSymbol l
  => IsSymbol c
  => Cons c { | a } () v
  => Cons l t a b
  => Cons c { | b } () w
  => Effect t
  -> (Effect Unit -> Effect (Effect Unit))
  -> PUI m i [ | v ]
  -> PUI m i [ | w ]
stamping now follow (PUI inner) = PUI ado
  changeReg <- changes
  innerReg <- inner
  in \prop -> do
    _ <- changeReg \_ -> pure (pure unit)
    innerReg
      ( on (Proxy @c)
          (\payload -> now >>= \a -> prop (inj (Proxy @c) (unsafeSet (reflectSymbol (Proxy @l)) a payload)))
          case_
      )
  where
  PUI changes = followed follow :: PUI m {} { change :: Unit }

-- What `reading` and `stamping` follow, as a source: one `change` per
-- report, quiet while the scope is suspended and ended with it.
followed :: forall m. Scoped m => (Effect Unit -> Effect (Effect Unit)) -> PUI m {} { change :: Unit }
followed follow = source @"change" (pure unit) \tell -> follow (tell unit)

-- | The **tick interaction**: the `}[` component owning case `l`
-- | (`ticks @l { ms: 1000.0 }`) — every `interval`, the row it was last
-- | fed leaves as case `l`; replay is the `}{` strength's retention.
-- | Feeds are retained, never answered; nothing ticks before the first
-- | feed. Beats are due at whole intervals from registration, so the
-- | handling of one does not delay the next. A beat in a suspended scope
-- | (a detached pane) is skipped, and a cancelled scope ends the loop. It
-- | builds nothing on the host: what a tick should make of the state is
-- | for the transaction answering its case to decide.
ticks
  :: forall @l m r v
   . Scoped m
  => IsSymbol l
  => Cons l { | r } () v
  => { ms :: Number }
  -> PUI m { | r } [ | v ]
ticks interval = PUI do
  sc <- scope
  lastRef <- liftEffect $ Ref.new Nothing
  pure \prop -> do
    Milliseconds started <- unInstant <$> now
    let
      -- beat `n` is due `n` intervals after the start, whatever the
      -- beats before it took: a late beat does not delay the next, and
      -- beats the host slept through are skipped, not made up for
      loop beat = do
        Milliseconds woken <- liftEffect $ unInstant <$> now
        let next = max (beat + 1) (floor ((woken - started) / interval.ms) + 1)
        delay (Milliseconds (started + toNumber next * interval.ms - woken))
        cancelled <- liftEffect $ scopeCancelled sc
        unless cancelled do
          liftEffect do
            active <- scopeActive sc
            fed <- Ref.read lastRef
            when active $ for_ fed \r -> void $ prop (inj (Proxy @l) r)
          loop next
    launchAff_ (loop 0)
    pure \r -> Ref.write (Just r) lastRef $> pure unit

-- | **Debounce a leaf's edits.** What the component emits inside its own
-- | feed, its answer, passes at once: what is fed keeps flowing and a
-- | gate waiting for the leaf opens. What it emits outside a feed, an
-- | edit, waits out `ms` of quiet: the last of a burst passes, a newer
-- | edit superseding the one pending. An edit's answer is over once it
-- | has passed or been superseded and what it started is over.
-- |
-- | It stands **inside the field**, on the bare value a leaf holds
-- | (`fieldLeaf @l $ debounced settle leaf`): the row is put together
-- | when the edit passes, from what was last fed, so nothing in it is out
-- | of date. Over a whole row it would pass the row as it was when the
-- | edit was made, and undo what changed since; no application writes it.
-- |
-- | A pending edit follows its scope (L1): it is dropped when its window
-- | closes on a scope that is suspended or over. Laws: **answers pass**,
-- | **edits wait**, **the last passes**. A `PUI` primitive of time, as
-- | `ticks` is: quiescence is no merge's to supply. It withholds, so it
-- | is no ocular (`Ocular`). Plumbing.
debounced :: forall m a b. Scoped m => { ms :: Number } -> PUI m a b -> PUI m a b
debounced millis (PUI p) = PUI do
  sc <- scope
  reg <- p
  pure \prop -> do
    latestRef <- Ref.new 0
    toldApart reg \answering b ->
      if answering then prop b
      else do
        mine <- Ref.modify (_ + 1) latestRef
        settled <- launchAff do
          delay (Milliseconds millis.ms)
          join $ liftEffect do
            latest <- Ref.read latestRef
            active <- scopeActive sc
            if latest == mine && active then prop b else pure (pure unit)
        pure $ void $ attempt $ joinFiber settled

--------------------------------------------------------------------------------
-- Narration: fields beside the row
--------------------------------------------------------------------------------

-- | A field **derived** from the row: the `}{` producer that reads the
-- | row and owns one field, `f` of what it is fed, answering every feed —
-- | the operand of a merge of derivations (`AllOf.do`), each
-- | computed once per feed and emitted together, the row re-presented
-- | in the terms its readers need. It is what a source is with the row
-- | read instead of `{}` fed: the second operand kind of the `}{`
-- | replace cell (guardrails L3). It is never a string made for the
-- | host: a derivation is a read several components share, and such a
-- | string stays a function at the leaf that takes it (L17).
derivation
  :: forall @l m a r s
   . Applicative m
  => IsSymbol l
  => Cons l a () s
  => ({ | r } -> a)
  -> PUI m { | r } { | s }
derivation f = toField @l (lcmap f identity)

-- | A component **over the row plus fields derived from it**: the derived
-- | fields are computed at each feed and put beside the row for the
-- | components inside, which read them by label like any field, and taken
-- | off again on the way out, so nothing derived reaches `looped` or the
-- | seed. The derivations merged with `identity` in, the components inside, the
-- | derived labels deleted out — refinement at `}{` as re-presentation
-- | under the diagonal. Laws: **computed at the feed** — every feed
-- | reaches the components inside with the derived fields as they are
-- | then, in one row; **the row leaves** — what they emit, a feed
-- | answered or an edit, leaves without them. Components that all read
-- | one expensive derivation read it once (`w # derived (derivation @l
-- | f)`).
derived
  :: forall m d r v
   . Applicative m
  => Owned d r v
  => PUI m { | r } { | d }
  -> PUI m { | v } { | v }
  -> PUI m { | r } { | r }
derived fields inner = rmap forget (recordToRecord fields identity >>> inner)
  where
  forget :: { | v } -> { | r }
  forget v = unsafeCoerce (foldl (\row l -> unsafeDelete l row :: { | v }) v (ownedLabels @d @r @v).first)

-- | The **introducing form of a `}{` component**: field `l` inserted into
-- | the row fed, from `init` of the other fields, in front of a component lifted
-- | to the whole row — `{ | b } → { l :: a | b }`. For a pipeline with
-- | no `looped`, which states each field's initial value after the
-- | component owning it instead of in a seed (`w # introduced @l init`),
-- | so it needs no `looped` and no `with`; a pipeline whose transactions
-- | write into its fields keeps the lifted component in a `looped` row,
-- | where `looped` re-feeds the field's current value and a reset lands
-- | as a feed of the whole row.
-- |
-- | It is two components in sequence: `derivation @l init` merged with
-- | `identity` (`recordToRecord … identity`), the pure insertion, and the
-- | component under `keepingEdits @l`, `PUI`'s part: in a chain of
-- | such components an edit upstream re-feeds every component below it,
-- | which the insertion alone would answer by feeding each init again
-- | over the value edited. Consequences, accepted with the word: state
-- | the row does not hold, an init typed at the row the components above
-- | it have built (so their order appears in the init's type), and no
-- | introducing component under a pane — a pane is `{ | r } → { | r }`,
-- | so a field whose component exists sometimes is a state field.
-- |
-- | **The square of trailing words.** `introduced` takes its label, the
-- | component's own, because the component is open on the other fields of its
-- | row; a label can be read off a closed row only, which is how its three
-- | siblings take none, and stand over any number of fields or cases:
-- | `supplied` (a source out of `{}` beside `identity`, the init no function
-- | names — the source gives it), `continued` (a component closed on its
-- | input beside `identity`, the mirror: an **exit** `[ | s ] → [ | b ]`
-- | after the component where `init :: { | b } → a` stands before it —
-- | the case leaving as one of the other cases, the field computed from the
-- | other fields) and `acknowledged` (the exit into `[]`, which no function need
-- | name: a component typed at `[]` emits nothing, where an init out of
-- | `{}` is still a value somebody has to give — a record must be whole,
-- | a case may end).
introduced
  :: forall @l m a b r s
   . Applicative m
  => IsSymbol l
  => Cons l a b r
  => Cons l a () s
  => Owned s b r
  => ({ | b } -> a)
  -> PUI m { | r } { | r }
  -> PUI m { | b } { | r }
introduced init editor = recordToRecord field identity >>> keepingEdits @l editor
  where
  field :: PUI m { | b } { | s }
  field = derivation @l init

-- | Fields **supplied**: the source it follows is fed nothing and what
-- | it emits is put beside the row — `{ | b } → { | s + b }`, every
-- | other field passing untouched. It is how a source stands **after** a
-- | component that has emitted a field, where the bare source, typed
-- | `{} → { l :: a }`, is a compile error: the row is kept and the
-- | source's value joins it (`source @l now watch # supplied`). Every feed
-- | is answered with the row fed and the source's last value, and each
-- | change the host reports leaves as the row last fed with the new
-- | value; a report before any feed is withheld (the merge's: no row has
-- | been fed yet). Sources that open a pipeline together are merged,
-- | `AllOf.do`, and such a merge may stand under `supplied` as
-- | well, each source owning its field. It takes no label: the source it
-- | follows is closed on its output, so its fields are read off its row
-- | (the square, at `introduced`). It is the source fed `{}`, merged with
-- | `identity`.
supplied
  :: forall m b r s
   . Applicative m
  => Owned s b r
  => PUI m {} { | s }
  -> PUI m { | b } { | r }
supplied leaf = recordToRecord (lcmap (const {}) leaf) identity

-- | A component that **keeps its edited value of field `l`** across feeds
-- | that bring nothing new for it: a feed whose `l` equals the last fed
-- | `l` reaches it with the value it last emitted instead, and a feed
-- | whose `l` changed with the new one. Laws: **first feed** — passed as
-- | fed; **kept** — after an edit to `x`, a feed repeating the old `l`
-- | reaches the component with `l = x`; **replaced** — a feed with a new
-- | `l` reaches it as fed. Structural equality, so no `Eq` is asked of the
-- | field's type. Private: the state it keeps is the one `introduced`
-- | was accepted with.
keepingEdits
  :: forall @l m a b r
   . Functor m
  => IsSymbol l
  => Cons l a b r
  => PUI m { | r } { | r }
  -> PUI m { | r } { | r }
keepingEdits (PUI p) = PUI $ p <#> \reg prop -> do
  lastFed <- Ref.new Nothing
  current <- Ref.new Nothing
  leg <- reg \r -> do
    Ref.write (Just (Record.get (Proxy @l) r)) current
    prop r
  pure \r -> do
    let i = Record.get (Proxy @l) r
    prev <- Ref.read lastFed
    cur <- Ref.read current
    Ref.write (Just i) lastFed
    let shown = withStructuralEq @a (if prev == Just i then fromMaybe i cur else i)
    Ref.write (Just shown) current
    leg (Record.set (Proxy @l) shown r)

--------------------------------------------------------------------------------
-- The cycle: interactions, transactions, conclusions
--------------------------------------------------------------------------------

-- | The **feeds as a request** — the `}[` component that builds nothing:
-- | every feed leaves as case `l` carrying the row fed, the request
-- | nobody makes. It is how a pipeline opens on an effect: above
-- | `looped`, asked by `begun`'s one feed of `{}`, its transaction an action
-- | whose outcome is the state `looped` loops (`feeds @l >>> (slot #
-- | action @l load) >>> capture @o`) — and after a cue, asked again at
-- | each. It is `capture @l`'s mirror: that one is the `]{` component
-- | that builds nothing, this the `}[` one. **Derived**: `identity`
-- | at case `l`, `toCase @l identity` (the `}[` residual operand under
-- | the label). It does not arm — it answers every feed, a repeated one
-- | included — so it stands only where each feed is an occasion: above
-- | `looped`, never inside it, where every turn of `looped` would ask it
-- | again.
-- | Laws: **echo** — a feed leaves as case `l`, unchanged, within its
-- | step; **silence** — nothing leaves but on a feed. Closed to its
-- | case, like every interaction.
feeds :: forall @l m r v. Applicative m => IsSymbol l => Cons l { | r } () v => PUI m { | r } [ | v ]
feeds = toCase @l identity

-- | A `}{` component's **edits as a request**: an edit — an emission
-- | outside a feed — leaves as case `l` carrying the row the component
-- | emits, the row it was fed with the edit in it, and the component's
-- | answer to a feed emits no case — `w # edits @l` in an interaction
-- | merge, handled by `action @l run`. It is how an edit with
-- | consequences goes the way every request goes: its transaction runs once,
-- | on that edit, where a function mapped over the component's output
-- | would run on every pass and have to be idempotent. Closed to its
-- | case, like every interaction, so it takes a stamp (`# edits @l #
-- | stamping …`). Laws are `unanswering`'s, read through the case:
-- | **silence** (a feed is answered by no emission) and **passing** (an
-- | edit leaves as case `l`, unchanged); so is its precondition, the
-- | component answers within its feed. **Derived**: `toCase @l` over
-- | `unanswering`.
edits
  :: forall @l m r v
   . Functor m
  => IsSymbol l
  => Cons l { | r } () v
  => PUI m { | r } { | r }
  -> PUI m { | r } [ | v ]
edits editor = toCase @l (unanswering editor)

-- | A component with **its answers dropped**: what it emits inside its
-- | own feed is withheld, what it emits outside one passes. It is the
-- | bridge between the two shapes' answers — a `}{` component must answer
-- | every feed, a `}[` one is owed nothing and an interaction arms — so a
-- | `}{` component under it is an interaction of its edits and of nothing
-- | else (`edits @l`; an item so wrapped is an `atArrayOf` collection's,
-- | for a projection with no way back). An answer is distinguished
-- | from an edit by **when** it comes, so the laws hold for a component
-- | that answers within its feed, as the leaf protocol does
-- | (`recordToRecordLeaf` echoes inside its feed): **silence** — a feed
-- | is answered by no emission; **passing** — an emission outside a feed
-- | leaves unchanged; **idempotence** — `unanswering <<< unanswering ≈
-- | unanswering`. A component that answers later is outside them: its
-- | answer passes as if it were an edit (a leaf under `debounced` is not
-- | one: its answers pass inside the feed, only its edits wait). Plumbing, not vocabulary.
unanswering :: forall m a b. Functor m => PUI m a b -> PUI m a b
unanswering (PUI p) = PUI $ p <#> \reg prop -> toldApart reg \answering o ->
  if answering
    then tr "unanswering: an answer to the feed emits no case" o $> pure unit
    else prop o

-- A registration whose emissions are told apart by **when** they come:
-- an **answer**, emitted inside the component's own feed, or an edit,
-- emitted outside one. The one place that rule is written; `unanswering`
-- drops the answers and `debounced` holds back the edits.
toldApart :: forall a b. Registration a b -> (Boolean -> Emit b) -> Effect (Feed a)
toldApart reg emit = do
  feeding <- Ref.new false
  leg <- reg \o -> Ref.read feeding >>= \answering -> emit answering o
  pure \i -> do
    Ref.write true feeding
    fed <- leg i
    Ref.write false feeding
    pure fed

-- | An action **owns the case it handles**: the transaction, the `][`
-- | component of case `l` (`slot # action @l run`), fed the row the
-- | interaction replayed, running the `Aff` on it, its outcome leaving as a
-- | case of the row `w`. That row is the **one row its merge's transactions
-- | share**: every transaction's `Aff` is typed at the pipeline's whole
-- | outcome variant and answers with whichever of its cases it means, so
-- | two transactions may answer with the same case, the pipeline names only
-- | the request, and every hole stays determined — what follows the
-- | merge, the `]{` components and the waiting `][` leaves after it,
-- | fixes the row. `PUI` has no other transaction: one that need not
-- | wait answers with `pure` and is run within the step that asked. It
-- | stands **after the interactions**: in sequence after its interaction,
-- | or in the transactions' merge.
-- |
-- | It is **opened by its slot**: the slot is a `]{` component of the
-- | run's two lifecycle cases, `started` and `ended`, and of
-- | nothing else — a `]{` component answering an outcome is never the
-- | slot, and the types forbid it. The outcome is answered after the
-- | action by the `]{` component owning its case (`capture @l` where
-- | nothing more is needed). Each outcome carries the next state, whole:
-- | the `Aff` read the row once, when it was asked, and what it answers
-- | replaces whatever the state became while it ran.
-- | No pipeline holds a "busy" field: the slot is fed `started` and
-- | `ended` — of the first run out and the last one back, where runs
-- | overlap — and the gesture interaction that fed the run is withheld until
-- | the run is over (and for 300 ms at least, as after every gesture), so
-- | a second gesture cannot send it twice. The action a pipeline runs at
-- | its start is asked by `begun`'s one `{}`, read as a request
-- | (`feeds @l`).
-- |
-- | A failing action is **reported, not swallowed**: `ended` is dispatched
-- | whichever way the `Aff` ends — so a throw cannot leave the slot
-- | `started` — and the error reaches the diagnostics sink by name;
-- | nothing is posted onward, so a failure the pipeline must answer is an
-- | outcome case. An outcome that settles in a suspended or cancelled
-- | scope — the pane that held the action detached meanwhile — is
-- | dropped, so a detached action is silent like a detached interaction; the
-- | slot is still fed `ended`, so a re-attached slot is not left
-- | `started`.
action
  :: forall @l w a v v1 m
   . IsSymbol l
  => Cons l a () v
  => Scoped m
  => Contractable ( started :: {}, ended :: {} ) v1
  => (a -> Aff [ | w ])
  -> PUI m [ | v1 ] {}
  -> PUI m [ | v ] [ | w ]
action run (PUI slot) = atCase @l $ PUI do
  slotReg <- slot
  sc <- scope
  pure \prop -> do
    slotLeg <- slotReg \_ -> pure (pure unit)
    -- the slot is fed `started` when the first run goes out and `ended`
    -- when the last is back, so runs that overlap open the slot once; a
    -- feed's completion is its run's, the outcome's own included
    outRef <- Ref.new 0
    let
      tell v = for_ (contract (v :: [ started :: {}, ended :: {} ]) :: Maybe _) (void <<< slotLeg)
      begin = do
        out <- Ref.modify (_ + 1) outRef
        when (out == 1) $ tell (inj (Proxy @"started") {})
      end = do
        out <- Ref.modify (_ - 1) outRef
        when (out == 0) $ tell (inj (Proxy @"ended") {})
    pure \i -> do
      begin
      fiber <- launchAff do
        result <- finally (liftEffect end) (attempt (run i))
        case result of
          Left err -> liftEffect $ warn $ "action: the Aff failed and nothing was emitted — " <> message err
          Right o -> do
            on <- liftEffect $ scopeActive sc
            if on
              then join $ liftEffect $ prop o
              else liftEffect $ tr "action: outcome dropped, the scope is suspended or cancelled" o
      pure $ void $ attempt $ joinFiber fiber

-- | A case **acknowledged**: the component it follows is handed its cases
-- | and they end there — `[ | s + b ] → [ | b ]`, every other case
-- | passing untouched, so what follows is typed at the cases that go on.
-- | Written after a waiting `][` leaf (`waitingOver`), the case ends once
-- | the host has closed it (`h # acknowledged`). It takes no label: the
-- | component it follows is closed on its input, so its cases are read
-- | off its row (the square, at `introduced`) — one leaf's, or a
-- | `OneOf.do` block's, each leaf owning its case. It is the component
-- | with its exit into `[]` (`silent`, placed by `rmap case_`), merged
-- | with `identity`.
acknowledged
  :: forall m b v s x
   . Applicative m
  => Owned s b v
  => PUI m [ | s ] x
  -> PUI m [ | v ] [ | b ]
acknowledged leaf = variantToVariant (leaf >>> rmap case_ silent) identity

-- | A case **continued**: the component it follows is handed its cases,
-- | and what it emits leaves as the case `exit` names among the cases
-- | that go on — `[ | s + b ] → [ | b ]`, every other case passing
-- | untouched. Written after a waiting `][` leaf (`waitingOver`), the
-- | pipeline goes on, once the host has closed it, as it would have
-- | without it, the case it held now one of the rest; over a `OneOf.do`
-- | block of such leaves, several (`h # continued exit`, then the
-- | component answering the case `exit` gives). `exit` is a function of the
-- | component's cases, typed at exactly the cases the components after it
-- | handle (`exit :: [ a :: x, b :: x ] -> [ c :: x ]`). Closing such a
-- | leaf any other way than by its decision emits nothing, so nothing goes
-- | on. It takes no label, like `acknowledged`: the component it follows
-- | is closed on its input (the square, at `introduced`). It is the
-- | component with `exit` after it, merged with `identity`.
continued
  :: forall m b v s
   . Applicative m
  => Owned s b v
  => ([ | s ] -> [ | b ])
  -> PUI m [ | s ] [ | s ]
  -> PUI m [ | v ] [ | b ]
continued exit leaf = variantToVariant (rmap exit leaf) identity

-- | One case **captured** (`]{`): the component owning case `l` that
-- | builds nothing, whose payload is the next state, whole (`capture @o`
-- | after `action @l run`) — the `]{` component where nothing more is
-- | needed. Where more is, a vocabulary's `]{` leaf over the case answers
-- | it (`statusOver`). A `]{` leaf decides nothing: what a case leaves in
-- | the state is its transaction's to compute, so a `]{` leaf takes no
-- | function but one making a string for the host (guardrails L17). A
-- | line has one: cases concluded alike are one case.
capture
  :: forall @l m v o
   . Applicative m
  => IsSymbol l
  => Cons l o () v
  => PUI m [ | v ] o
capture = concluding @l (dropped @l)

-- | Case `c` **folded** into field `l` (`]{`): the operand owning the
-- | case `c` and the one field `l`, which starts at `initial` and after
-- | each case is `next` of the case's payload and what the field was.
-- | It says its initial value when it is registered and its next value
-- | on every case, so merged (`EachOf.do`) with other folds it leaves the
-- | gate nothing to wait for: if every operand has an initial value, so
-- | has the merge. It decides its own field and no other, and stands
-- | only in the block `folded` takes (guardrails L7, L14). Both its rows
-- | are closed by its labels, so the block is fixed without `next`
-- | (L18); several cases changing one field are made one case at `][`.
fold
  :: forall @l @c m v p a o
   . Applicative m
  => IsSymbol l
  => IsSymbol c
  => Cons l a () o
  => Cons c p () v
  => a
  -> (p -> a -> a)
  -> PUI m [ | v ] { | o }
fold initial next = folding initial (next <<< on (Proxy @c) identity case_) said
  where
  said :: a -> { | o }
  said a = unsafeCoerce (unsafeSet (reflectSymbol (Proxy @l)) a {})

-- | Case `c` **held** as the state (`]{`): the operand owning the case
-- | `c` and every field of its payload's row, which starts at `initial`
-- | and after each case is the case's payload — `capture @c` with an
-- | initial row, a `fold` of every field at once whose `next` is the
-- | payload itself, so it takes no function: what the row becomes is its
-- | transaction's to compute. It is the block `folded` takes where the
-- | cases done replace the row whole and no field has a case of its
-- | own, and it stands there alone: no label of its closes its row, so a
-- | merge beside it could not tell whose fields are whose where the row
-- | is still open (guardrails L18).
held
  :: forall @c m v r
   . Applicative m
  => IsSymbol c
  => Cons c { | r } () v
  => { | r }
  -> PUI m [ | v ] { | r }
held initial = folding initial (const <<< on (Proxy @c) identity case_) identity

-- What a fold is: a value kept from `initial`, said when the operand is
-- registered and again, as `next` makes it, on every case.
folding :: forall m i a o. Applicative m => a -> (i -> a -> a) -> (a -> o) -> PUI m i o
folding initial next said = PUI $ pure \prop -> do
  kept <- Ref.new initial
  _ <- prop (said initial)
  pure \v -> Ref.modify (next v) kept >>= prop <<< said

-- | A line of narration, interactions and transactions **folded**: its
-- | cases done are answered by `folds`, an `EachOf.do` block of the
-- | operands that hold the state (`fold`, `held`) and of those owning no
-- | field, whose row is what the line is fed next. The folds' initial
-- | values are the first row: said to no one when the folds are
-- | registered, and fed to the line when `folded` is first fed, whatever
-- | it is fed — after `begun`, the one `{}`. It stands where `# stepped
-- | # looped # with seed` does, the seed being the folds' own.
-- |
-- | **Derived**: the line and the folds after it under `looped`, the
-- | folds built once. What they say while they are registered, the row
-- | of their initial values, is kept instead of passed on, and is what
-- | every feed of `folded` feeds the loop. Experimental: a feed after
-- | the first restates the initial values to a loop whose folds have
-- | gone on.
folded
  :: forall m r d x
   . Scoped m
  => PUI m [ | d ] { | r }
  -> PUI m { | r } [ | d ]
  -> PUI m { | x } { | r }
folded (PUI folds) asking = PUI do
  initialRef <- liftEffect $ Ref.new Nothing
  let
    PUI loop = looped $ asking >>> PUI
      ( folds <#> \reg prop -> do
          registered <- Ref.new false
          leg <- reg \row -> Ref.read registered >>= if _ then prop row else Ref.write (Just row) initialRef $> mempty
          Ref.write true registered
          pure leg
      )
  reg <- loop
  pure \prop -> do
    leg <- reg prop
    pure \_ -> Ref.read initialRef >>= foldMap leg

-- | The `]{` answer behind every `]{` leaf — plumbing: a `{}`-output
-- | component owning case `l` (`w`), and the case's payload
-- | emitted untouched, in one leaf. The vocabularies build their `]{`
-- | leaves with it through `statusOver`, and `capture @l` is it over
-- | `dropped @l`, which builds nothing. `w` is fed the case; what is
-- | emitted is its payload.
-- |
-- | **Derived**: `identity` and `w` under the `}{` merge, fed the
-- | case and its payload in one two-field record, `{ fed, payload }` —
-- | `w` contributes no field and is inert to the gate, `identity`
-- | answers every feed with the payload, emitted once per feed.
concluding
  :: forall @l m a v
   . Applicative m
  => IsSymbol l
  => Cons l a () v
  => PUI m [ | v ] {}
  -> PUI m [ | v ] a
concluding w = dimap (\v -> { fed: v, payload: on (Proxy @l) identity case_ v }) _.payload $ recordToRecord
  (dimap _.payload { payload: _ } identity :: PUI m { fed :: [ | v ], payload :: a } { payload :: a })
  (lcmap _.fed w :: PUI m { fed :: [ | v ], payload :: a } {})

-- | Interactions, transactions and conclusions as **one component of `looped`'s
-- | body** (`}{` over `}[ … ]{`): fed a row it passes the row on, like
-- | every other component there, and an emitted case emits the next
-- | state — the row its transaction answered with, passed on by the `]{`
-- | component owning its case (`( Semigroupoid.do AnyOf.do …; OneOf.do
-- | …; capture @l ) # stepped`). It is what one `looped` per pipeline asks of such a
-- | `Semigroupoid.do` sequence (guardrails L7): a bare sequence answers no
-- | feed and would leave `looped` holding the row from before an edit
-- | above it, so `stepped path` answers every feed with the row fed.
-- |
-- | **Derived**: `identity` and `path` merged (`}[`), each under its
-- | case, both cases carrying the row — nothing is held between the case
-- | and its answer: an emitted case is read once, where it is asked, and
-- | what its transaction answers replaces whatever the state became meanwhile.
-- |
-- | Laws: **passing** — a feed is answered with the row fed, once
-- | (`stepped silent ≈ identity`); **emission** — what `path` emits
-- | outside a feed leaves as it is.
stepped :: forall m r. Applicative m => PUI m { | r } { | r } -> PUI m { | r } { | r }
stepped path = rmap (on (Proxy @"fed") identity (on (Proxy @"emitted") identity case_)) $ recordToVariant
  (toCase @"fed" identity)
  (toCase @"emitted" path)

--------------------------------------------------------------------------------
-- Oculars
--------------------------------------------------------------------------------

-- `Ocular` is `Data.Profunctor.Row`'s, where its law is stated. In `PUI`
-- the law holds for everything that merely wraps what the host builds
-- or attaches to it; among the operands `v` that build nothing is an
-- interaction that builds nothing (`ticks`). A wrapper that observes the
-- flow — counts, buffers, replays or withholds it — breaks it and states
-- a protocol of its own (`debounced`; `variantToVariantLeaf`'s). Both
-- halves are tested in test/Main.purs.

-- | A component with **nothing in it** but what an ocular builds: the
-- | ocular applied to `identity`. Reads nothing, changes nothing: like
-- | every static it is `identity` at its row, so it stands in a
-- | `Semigroupoid.do` block beside the vocabularies' other statics.
static :: forall p r. Category p => Adopters.Ocular p -> p { | r } { | r }
static o = o identity

--------------------------------------------------------------------------------
-- Panes
--------------------------------------------------------------------------------

-- | A pane's content, **parked**: built within a scope of its own that
-- | starts suspended, so the host builds it placed nowhere (`Scoped`).
-- | `resume` and `suspend` do that to the scope, and that is all a pane
-- | does to the host: the content is put back and aside by following its
-- | scope. Both are idempotent. The panes
-- | (`inCase`, `provided`, `awaited`) are this and nothing else, and so
-- | is a leaf of a vocabulary that holds content only for a while.
-- | Plumbing.
parked :: forall m r. Scoped m => m r -> m { result :: r, resume :: Effect Unit, suspend :: Effect Unit }
parked content = do
  outer <- scope
  child <- liftEffect $ newScope (Just outer) Suspended
  result <- within child content
  pure { result, resume: resumeScope child, suspend: suspendScope child }

-- The one body of every pane: the content parked, put in place and fed
-- while `holds` says so of what is fed, put aside otherwise, `absent`
-- answering the feed in its stead. In place before it is fed: a
-- component that measures what it built on a feed measures it where it
-- stands.
paned :: forall m a b. Scoped m => (a -> Boolean) -> (Emit b -> a -> Step) -> PUI m a b -> PUI m a b
paned holds absent (PUI content) = PUI do
  { result: reg, resume, suspend } <- parked content
  pure \prop -> reg prop <#> \leg a ->
    if holds a then resume *> leg a else suspend *> absent prop a

-- An absent pane that answers nothing: an interaction is owed no answer.
silently :: forall a b. Emit b -> a -> Step
silently _ _ = pure (pure unit)

-- | `inCase`, the pane over a `}{` component at the whole row — a leaf, or a
-- | pipeline of them — that *exists* only while the function it takes yields
-- | case `l`: attached and fed the whole row on that case, detached on
-- | any other, the fed row emitted always, so the pane passes its row on
-- | (`w # inCaseAt @c @l`). A field that exists only in one case is
-- | therefore not a payload to fold back into the row by hand but a
-- | whole-row component whose existence is gated, its `focusField @l`
-- | lift re-attaching the other fields. One emission per feed either
-- | way: attached, the content's own answer is the emission; detached,
-- | `identity` speaks for the absent content. What an edit does to the other
-- | fields is that edit's transaction's to say, the component under
-- | `edits @l`. The function is typed at the component's
-- | row, and the pane names only its case (guardrails L18); a variant the
-- | state stores is named by its label instead, `inCaseAt`.
inCase
  :: forall @l m v r a b
   . Scoped m => IsSymbol l => Cons l a b v
  => ({ | r } -> [ | v ]) -> PUI m { | r } { | r } -> PUI m { | r } { | r }
-- `identity` speaks only for the absent content: attached, the content's
-- own answer is the emission (one feed, one emission)
inCase f = paned (isJust <<< prj (Proxy @l) <<< f) identity

-- | Content **awaited**: built parked and attached at its first feed, for
-- | good — the pane with no case to name, for content with nothing to do
-- | until its row arrives: `looped` an opening action primes (`( … ) #
-- | looped # awaited`). Fed, it is the content: every feed passes to it
-- | and whatever it emits leaves. Until then nothing of it is attached
-- | and its scope is suspended, so it is silent as a detached pane is.
awaited :: forall m a b. Scoped m => PUI m a b -> PUI m a b
awaited = paned (const true) silently

-- | `inCase` over a variant the state stores: the content exists in case
-- | `c` of field `l`, both named by label (`# inCaseAt @c @l`).
inCaseAt
  :: forall @c @l m r a v b1 b2
   . Scoped m => IsSymbol c => IsSymbol l => Cons c a b1 v => Cons l [ | v ] b2 r
  => PUI m { | r } { | r } -> PUI m { | r } { | r }
inCaseAt = inCase @c (Record.get (Proxy @l))

-- | `provided`, the pane over an interaction: the content is attached and
-- | fed the row while the function `provided` takes yields case `l`,
-- | detached on every other case (`e #
-- | provided @l f`). The content is an interaction (`}[`), and that is what
-- | makes the pane lawful: a variant output is owed nothing, and a
-- | vocabulary's interaction arms, emitting nothing on a feed, so a
-- | detached one emitting nothing is the same answer — an interaction
-- | removed by `provided` *is* silent. It is silent for one reason, its
-- | scope: the content is built in a scope the pane suspends while the
-- | case does not hold, so the host has put it aside, where the other
-- | party cannot reach it, and what originates inside reads the same
-- | scope — a tick skips its beat and an outcome that settles meanwhile is
-- | dropped ("Scope", above). The pane family is indexed by the shape of
-- | what the pane holds: `provided` for interactions, `inCase` for `}{`
-- | components (`identity` while detached). An absent pane contributes
-- | nothing, so anything downstream waiting on it waits rather than
-- | receiving a stale or invented value. There is no `Maybe` form: a
-- | condition a pane depends on is a variant with named cases, and where
-- | several conditions are mutually exclusive one such function states them
-- | and each pane adopts its own case, so two panes can never both be
-- | attached. The pane names only its case (guardrails L18); a variant
-- | the state stores is named by its label instead, `providedAt`.
provided :: forall @l m v r a b o. Scoped m => IsSymbol l => Cons l a b v => ({ | r } -> [ | v ]) -> PUI m { | r } o -> PUI m { | r } o
provided f = paned (isJust <<< prj (Proxy @l) <<< f) silently

-- | `provided` over a variant the state stores: the interaction exists in case
-- | `c` of field `l`, both named by label (`# providedAt @c @l`).
providedAt :: forall @c @l m r a v o b1 b2. Scoped m => IsSymbol c => IsSymbol l => Cons c a b1 v => Cons l [ | v ] b2 r => PUI m { | r } o -> PUI m { | r } o
providedAt = provided @c (Record.get (Proxy @l))

--------------------------------------------------------------------------------
-- Structure from data
--------------------------------------------------------------------------------

-- | A list **given up front**: one component for each element, built
-- | once, in order, where the word stands — the courses on a menu, a row
-- | of presets (`each courses courseLine`). It is fixed structure written
-- | by a function instead of by hand: each component is fed its one `{}`
-- | at registration and nothing after, and the word is `identity` at its
-- | row. A list the state holds, or one projected from it, is a
-- | collection's (`focusArray`, `focusArrayOf`). Laws: **laid out** — one
-- | component per element, in the list's order, built before any feed;
-- | **passing** — every feed leaves as it was fed.
each :: forall m a r. Applicative m => Array a -> (a -> PUI m {} {}) -> PUI m { | r } { | r }
each items build = PUI $ traverse (\item -> case build item of PUI w -> w) items <#> \regs prop -> do
  for_ regs \reg -> reg (\_ -> pure (pure unit)) >>= \leg -> void (leg {})
  pure prop

--------------------------------------------------------------------------------
-- Collections
--------------------------------------------------------------------------------

-- The keyed square on `PUI`. The classes, their laws and the label forms
-- are Data.Profunctor.Keyed.{ArrayToArray, ArrayToItem, ItemToItem,
-- ItemToArray}'s; the instances live with `PUI`, like the merge
-- instances, and all four are one discipline over what a host
-- contributes (`Hosting`). A `×` input is the whole key set, reconciled
-- (`reconcileKeyed`); a `+` input is one key, its item built when first
-- seen and never removed, the absence of a key being no signal
-- (`ensureInstance`). A `×` output gates over the keys as the record
-- merge does over its labels (`focusArrayWith`, `toArrayWith`); a `+`
-- output passes each emission as it comes (`atArrayWith`,
-- `focusItemWith`). The key rides beside the item, out of its reach, so
-- identity is unforgeable (guardrails L9).

-- | What a host `m` contributes to `PUI m`'s keyed collections, and its
-- | one use: **a place for items**, any number of them, built after the
-- | build is over. It builds and places what it is handed without
-- | knowing why, in a scope `PUI` opens and ends (`itemsOf`), which is
-- | why a host is `Scoped`. Laws: **placed** — each item `hosting` builds
-- | stands where the collection was written, last among its items, and
-- | `toEnd` puts it last again, so the items stand in the order they were
-- | last put; **gone** — an item is off the host for good once the scope
-- | it was built in is the one cancelled (`onLeave`), as a pane's content
-- | is aside while its scope is suspended.
class Scoped m <= Hosting m where
  -- | A place for a collection's items, where the collection is built:
  -- | each run of what it hands back builds one more item there, in the
  -- | scope given, with how to put it last again.
  hosting :: forall r. m r -> m (Scope -> Effect { result :: r, toEnd :: Effect Unit })

-- One more **item** of a collection, each run: built by the host where
-- the collection stands, in a scope of its own under the one the
-- collection was built in, with how to put it last again (`toEnd`) and
-- how it leaves: its scope cancelled, which takes it off the host.
type Item a b = { register :: Registration a b, toEnd :: Effect Unit, leave :: Effect Unit }

itemsOf :: forall m a b. Hosting m => PUI m a b -> m (Effect (Item a b))
itemsOf (PUI w) = ado
  outer <- scope
  built <- hosting w
  in do
    own <- newScope (Just outer) Active
    { result: register, toEnd } <- built own
    pure { register, toEnd, leave: cancelScope own }

-- | Keyed, retaining collection on any `PUI m` with `Hosting m` (laws in
-- | `Data.Profunctor.Keyed.ArrayToArray`'s header; the bare label form is `focusArray @l`).
instance Hosting m => ArrayToArray (PUI m) where
  arrayToArray w = PUI $ focusArrayWith <$> itemsOf w

-- | One item per key on any `PUI m` with `Hosting m` (laws in
-- | `Data.Profunctor.Keyed.ItemToItem`'s header; the label forms are
-- | `focusItem @l`, `focusItemCase @l @c`, `focusItemOf @l proj`).
instance Hosting m => ItemToItem (PUI m) where
  itemToItem w = PUI $ outsideLoop "focusItem" *> (focusItemWith <$> itemsOf w)

-- | The emitting collection on any `PUI m` with `Hosting m` (laws in
-- | `Data.Profunctor.Keyed.ArrayToItem`'s header; the label forms are
-- | `atArray @l`, `atArrayField @l @t @n`, `atArrayOf @l @n proj`).
instance Hosting m => ArrayToItem (PUI m) where
  arrayToItem w = PUI $ atArrayWith <$> itemsOf w

-- | The keyed Mealy on any `PUI m` with `Hosting m` (laws in
-- | `Data.Profunctor.Keyed.ItemToArray`'s header; the label forms are
-- | `toArray @l`, `toArrayCase @l @c @t`, `toArrayOf @l @t proj`).
instance Hosting m => ItemToArray (PUI m) where
  itemToArray w = PUI $ outsideLoop "toArray" *> (toArrayWith <$> itemsOf w)

-- The watchdog of the rule for a collection fed one item at a time
-- (guardrails L14): it keeps every item it was fed, which inside
-- `looped` is state held beside the state the loop holds. No type tells
-- where a component stands, so it fails by name when it is built.
outsideLoop :: forall m. Scoped m => String -> m Unit
outsideLoop word = do
  sc <- scope
  when (insideLoop sc) $ liftEffect $ warn $
    word <> ": a collection fed one item at a time stands inside `looped`. It keeps every item it was fed, beside the state the loop holds, and the two cannot be kept in step. Put it in a line an interaction feeds, outside the loop; inside one, hold the array in the state and show it with `focusArrayField`."

-- | The **picking collection** the vocabularies build their picking leaves
-- | on: one item component per item of the projection, keyed by field
-- | `k`, each gesture `heard` gives on an item leaving as case `l`
-- | carrying the row the collection was fed with the picked item under
-- | field `p` — `atArrayOf @k @p f` over `eventLeafOf` at each item.
-- | Plumbing.
pickedOf
  :: forall @l @k @p m r e pr key b v o
   . Hosting m
  => IsSymbol l
  => IsSymbol k
  => IsSymbol p
  => Cons k key b e
  => Cons p { | e } r pr
  => Cons l { | pr } () v
  => ({ | r } -> Array { | e })
  -> m (Step -> Effect Unit)
  -> PUI m { | e } o
  -> PUI m { | r } [ | v ]
pickedOf f heard item = rmap (on (Proxy @"picked") (inj (Proxy @l)) case_) picked
  where
  picked :: PUI m { | r } [ picked :: { | pr } ]
  picked = Adopters.atArrayOf @k @p f (eventLeafOf @"picked" identity heard item :: PUI m { | e } [ picked :: { | e } ])

-- The dispatch mode: one item per key, fed on its key, its emissions
-- forwarded as they come; nothing is ever detached.
focusItemWith :: forall k a b. Ord k => Effect (Item a b) -> Registration (Tuple k a) (Tuple k b)
focusItemWith instantiate prop = do
  indexRef <- Ref.new Map.empty
  let onEmit k b = prop (Tuple k b)
  pure \(Tuple k a) -> do
    e <- ensureInstance instantiate onEmit indexRef k
    e.feed a

-- The accumulate mode: the keyed vector over the keys seen so far, in
-- first-appearance order, each item's last emission kept. A feed is
-- one step: it enrols its key if new, feeds the one item, and
-- emits the whole vector at its end once every key's item has
-- spoken; between feeds an item's emission takes its slot and the
-- whole is emitted again, retain-last. The key is enrolled before its
-- item is built, so an item speaking at registration finds its
-- slot.
toArrayWith :: forall k a b. Ord k => Effect (Item a b) -> Registration (Tuple k a) (Array (Tuple k b))
toArrayWith instantiate prop = do
  keysRef <- Ref.new []
  knownRef <- Ref.new Map.empty
  depthRef <- Ref.new 0
  indexRef <- Ref.new Map.empty
  let
    emitRow = do
      keys <- Ref.read keysRef
      known <- Ref.read knownRef
      case traverse (\k -> Tuple k <$> Map.lookup k known) keys of
        Just vector -> prop vector
        Nothing -> tr "toArray: vector withheld (elements not heard from yet)" (Array.filter (not <<< (_ `Map.member` known)) keys) $> pure unit
    onEmit k b = do
      keys <- Ref.read keysRef
      if not (k `elem` keys) then pure (pure unit)
      else do
        Ref.modify_ (Map.insert k b) knownRef
        depth <- Ref.read depthRef
        if depth > 0 then pure (pure unit) else emitRow
  pure \(Tuple k a) -> do
    Ref.modify_ (_ + 1) depthRef
    Ref.modify_ (\keys -> if k `elem` keys then keys else keys <> [ k ]) keysRef
    e <- ensureInstance instantiate onEmit indexRef k
    fed <- e.feed a
    depth <- Ref.modify (_ - 1) depthRef
    if depth > 0 then pure fed else (fed <> _) <$> emitRow

-- Look up the item for a runtime key, instantiating it on first
-- appearance and wiring its emissions through `onEmit` over its own key.
-- The +-input members never detach or restack: the absence of a key is
-- no signal, and the host places items as they are instantiated, in
-- first-appearance order.
ensureInstance
  :: forall k a b
   . Ord k
  => Effect (Item a b)
  -> (k -> Emit b)
  -> Ref.Ref (Map.Map k (ActingEntry k a))
  -> k
  -> Effect (ActingEntry k a)
ensureInstance instantiate onEmit indexRef k = do
  index <- Ref.read indexRef
  case Map.lookup k index of
    Just e -> pure e
    Nothing -> do
      e <- instantiated instantiate onEmit k
      Ref.write (Map.insert k e index) indexRef
      pure e

-- The shared keyed reconciler: one entry per key, holding the item's
-- feed leg and its place on the host. Both emission modes are wired through `onEmit` at build time.
-- `Ord k` is an indexing requirement (the reconciler keeps a `Map` for
-- O(log n) lookups); identity semantics remain equality — keys must be
-- unique, and identity is never read back from what the host holds.
type ActingEntry k a =
  { key :: k
  , feed :: Feed a
  , toEnd :: Effect Unit
  , leave :: Effect Unit
  }

-- Reconcile the entry vector against a fed array: survivors re-fed in place,
-- entrants instantiated (their emissions wired to `onEmit` over their own
-- key), leavers' scopes cancelled, which takes them away, the items put in
-- order again — each last, in turn — only when the key sequence changed. The busy guard stops an item's echo from double-building
-- mid-reconcile.
reconcileKeyed
  :: forall k a b
   . Ord k
  => Effect (Item a b)
  -> (k -> Emit b)
  -> Ref.Ref Boolean
  -> Ref.Ref (Array (ActingEntry k a))
  -> Array (Tuple k a)
  -> Step
reconcileKeyed instantiate onEmit busyRef entriesRef items =
  actingGuarded busyRef do
    Ref.write true busyRef
    old <- Ref.read entriesRef
    let oldByKey = Map.fromFoldable (map (\e -> Tuple e.key e) old)
    fed <- for items \(Tuple k a) ->
      case Map.lookup k oldByKey of
        Just e -> Tuple e <$> e.feed a
        Nothing -> instantiated instantiate onEmit k >>= \e -> Tuple e <$> e.feed a
    let entries = map fst fed
    let keep = Set.fromFoldable (map _.key entries)
    for_ old \e -> unless (Set.member e.key keep) e.leave
    when (map _.key old /= map _.key entries) $ for_ entries _.toEnd
    Ref.write entries entriesRef
    Ref.write false busyRef
    pure $ foldMap snd fed

-- An item instantiated and listened to. It is built here, apart from
-- the reconcile, so that the subscription an item keeps for life closes
-- over its own key only: written inside `reconcileKeyed` it would hold
-- that reconcile's previous entries, and through them every generation of
-- items the collection ever held.
instantiated
  :: forall k a b
   . Effect (Item a b)
  -> (k -> Emit b)
  -> k
  -> Effect (ActingEntry k a)
instantiated instantiate onEmit k = do
  item <- instantiate
  feed <- item.register (onEmit k)
  pure { key: k, feed, toEnd: item.toEnd, leave: item.leave }

-- Skip a feed that arrives while a reconcile is in flight: the whole step,
-- rekeying included, so a mid-reconcile re-feed can neither enrol keys the
-- reconcile is not building nor gather a half-updated vector.
actingGuarded :: Ref.Ref Boolean -> Step -> Step
actingGuarded busyRef act = do
  busy <- Ref.read busyRef
  if busy then pure (pure unit) else act

-- The gather mode: the record merge's gate at runtime keys, each
-- item's last emission kept under its key. A feed is one step: the
-- fed key sequence becomes the vector's — survivors keep their slot,
-- entrants have none yet, leavers are forgotten — then the reconcile, and
-- one emission at the step's end gathers the whole vector once every
-- item has spoken: `[]` emits `[]`, survivors re-emit from kept
-- slots without waiting, and an echo provoked *during* the reconcile (an
-- item answering its feed: the `}{` leaf protocol, every feed echoed) lands but
-- cannot gather a half-updated vector (the identity law, over every script in
-- test/Exhaustive.purs). Between feeds an item's emission takes its
-- slot and the whole is emitted again, retain-last. The keys are set
-- before the reconcile so that an entrant's echo finds its slot.
focusArrayWith :: forall k a b. Ord k => Effect (Item a b) -> Registration (Array (Tuple k a)) (Array (Tuple k b))
focusArrayWith instantiate prop = do
  keysRef <- Ref.new []
  membersRef <- Ref.new Set.empty
  knownRef <- Ref.new Map.empty
  depthRef <- Ref.new 0
  entriesRef <- Ref.new []
  busyRef <- Ref.new false
  let
    emitRow = do
      keys <- Ref.read keysRef
      known <- Ref.read knownRef
      case traverse (\k -> Tuple k <$> Map.lookup k known) keys of
        Just vector -> prop vector
        Nothing -> tr "focusArray: vector withheld (elements not heard from yet)" (Array.filter (not <<< (_ `Map.member` known)) keys) $> pure unit
    onEmit k b = do
      members <- Ref.read membersRef
      if not (Set.member k members) then pure (pure unit)
      else do
        Ref.modify_ (Map.insert k b) knownRef
        depth <- Ref.read depthRef
        if depth > 0 then pure (pure unit) else emitRow
  pure \items -> actingGuarded busyRef do
    let
      keys = map fst items
      members = Set.fromFoldable keys
    Ref.modify_ (_ + 1) depthRef
    Ref.write keys keysRef
    Ref.write members membersRef
    Ref.modify_ (Map.filterKeys (_ `Set.member` members)) knownRef
    fed <- reconcileKeyed instantiate onEmit busyRef entriesRef items
    depth <- Ref.modify (_ - 1) depthRef
    if depth > 0 then pure fed else (fed <> _) <$> emitRow

-- The forward (collapsed) mode: each item's emission leaves on the shared
-- output as it happens; nothing gates.
atArrayWith :: forall k a b. Ord k => Effect (Item a b) -> Registration (Array (Tuple k a)) (Tuple k b)
atArrayWith instantiate prop = do
  entriesRef <- Ref.new []
  busyRef <- Ref.new false
  let onEmit k o = prop (Tuple k o)
  pure \items -> reconcileKeyed instantiate onEmit busyRef entriesRef items
