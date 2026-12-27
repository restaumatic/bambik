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
-- | its host, answering in one shape (`recordToRecordLeaf`,
-- | `variantToVariantLeaf`, `eventLeaf`). What leaves promise beyond the
-- | six laws is their **leaf protocol**, arming among it.
-- |
-- | **`PUI`'s contract.** A `PUI` value denotes, per instantiation, one
-- | process reached in three phases: constructed in `m`, then registered
-- | once (`Registration`: handed its `Emit`, it returns its `Feed`), then
-- | feeds and emissions interleaving, each a `Step`. A feed cannot precede
-- | registration, so every instance keeps its state — a gate, a retained
-- | pair, a re-entry cell — in the registration `Effect`, allocated once per
-- | instantiation, and asks of `m` only the structure it composes with:
-- | `Functor` for one operand, `Apply` for two, `Applicative` for none.
-- | `MonadEffect m` is left to what genuinely builds in `m` — the scope a
-- | word reads (`Scoped`), the host placing collection items
-- | (`Hosting`). The six laws — two
-- | on components, four on merges — are stated once in
-- | `Data.Profunctor.Row` ("The laws") and read per shape in the four
-- | `Data.Profunctor.Row.*` headers; nothing of them is restated here. How
-- | applications are written over this module is
-- | the skill's `writing.md`.
-- |
-- | **The gate is written out.** A **gate** holds a record output until
-- | every owned field has a value, then keeps the last values. Every
-- | product-shaped output
-- | — the `}{` merge over its owned labels, the keyed collection's
-- | gather over its item keys — keeps what each merge operand or item last said
-- | and emits once all have spoken, once per feed. Each is written in
-- | place on the core type: the values held, the depth of the feed under
-- | way and whether an emission is due, in refs allocated at registration.
-- | What is kept is finite and no payload is inspected, which is what
-- | lets the merge laws be checked over every script to a bound rather
-- | than sampled (test/Exhaustive.purs).
module PUI
  ( Ocular
  , class RowShaped
  , Decoration
  , class Collected
  , PUI(..)
  , Registration
  , Feed
  , Emit
  , Step
  , Answer
  , Hooks
  , Logged
  , Sink
  , Scope
  , ScopeState(..)
  , class Scoped
  , scope
  , newScope
  , suspendScope
  , resumeScope
  , cancelScope
  , onCancel
  , scopeActive
  , scopeCancelled
  , inScope
  , class Hosting
  , hosting
  , attachable
  , setSink
  , setTracing
  , setDiagnostics
  , diagnosticsOn
  -- `PUI` plumbing the vocabularies and the law tests build on, not
  -- application vocabulary: no application writes one (`introduced` closes over
  -- `announce`; the retraction laws prime their loops with `seeded`)
  , announce
  , seeded
  , concluding
  , recordToRecordLeaf
  , variantToVariantLeaf
  , optionLeaf
  , numeral
  , integral
  , replayed
  , source
  , reading
  , stamping
  , cue
  , begun
  , class Interacting
  , gestured
  , focused
  , Gesture(..)
  , occurrencesOn
  , gesturing
  , gestures
  , departures
  , eventLeaf
  , statusOver
  , statusOver'
  , Modal
  , confirmedOver
  , confirmedOver'
  , modalOver
  , unanswering
  , keepingEdits
  -- the vocabulary: what an application writes, with the words `Adopters` re-exports
  , action
  , feeds
  , capture
  , stepped
  , class NestedCases
  , nesting
  , pickedOf
  , gatheredOf
  , gatheredAt
  , static
  , ticks
  , debounced
  , edits
  , editsOf
  , with
  , closed
  , looped
  , inCase
  , inCaseAt
  , awaited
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
import Data.Foldable (all, elem, foldMap, foldl, for_)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Newtype (class Newtype)
import Data.Map as Map
import Data.Set as Set
import Data.Profunctor (class Profunctor, dimap, lcmap, rmap)
import Data.Profunctor.Keyed.Acting (class Acting)
import Data.Profunctor.Keyed.Accumulating (class Accumulating)
import Data.Profunctor.Keyed.Dispatching (class Dispatching)
import Data.Profunctor.Keyed.Gathering (class Gathering)
import Data.Profunctor.Cochoice (class Cochoice)
import Data.Profunctor.Costrong (class Costrong)
-- the words an application writes beside the vocabularies' leaves,
-- re-exported so it needs the row modules only for the `.do` merges. The
-- one-label strengths `focusField`/`focusCase` and the adopters
-- (`atField`/`atCase`, `toField`) are deliberately absent: a vocabulary
-- lifts each `}{` leaf by `focusField @l` inside and nests a sub-record
-- itself, and every leaf narrows its input and output itself, so an
-- application places nothing at a row (guardrails L3).
import Data.Profunctor.Row (class OwnedFieldsOut, joined, type (+)) as Adopters
import Data.Profunctor.Keyed.Acting (acted, actedAt, actedOf, actedWithin) as Adopters
import Data.Profunctor.Keyed.Accumulating (accumulated, accumulatedOf, accumulatedOn) as Adopters
import Data.Profunctor.Keyed.Dispatching (dispatched, dispatchedOf, dispatchedOn) as Adopters
import Data.Profunctor.Keyed.Gathering (gathered) as Adopters
import Data.Profunctor.Keyed.Gathering (gatheredOf) as Keyed
import Data.Profunctor.Coresolving (class Coresolving)
import Data.Profunctor.Resolving (class Resolving)
import Data.Profunctor.Row (class OwnedFieldsOut, class OwnedCasesIn, casesOwnedIn, fieldsOwnedOut, class RecordToRecord, class RecordToVariant, class VariantToRecord, class VariantToVariant, atCase, focusCase, recordToRecord, recordToVariant, toCase, toField, dropped, recordToVariantResidual, recordToVariantUnit, variantToVariant)
import Data.String (joinWith, trim)
import Data.String.CodeUnits (toCharArray)
import Data.Int (fromString) as Int
import Data.Int (floor, toNumber)
import Data.DateTime.Instant (unInstant)
import Effect.Now (now)
import Data.Number (fromString) as Number
import Data.Number.Format (toString)
import Data.Profunctor.Coretaining (class Coretaining)
import Data.Profunctor.Retaining (class Retaining)
import Data.Time.Duration (Milliseconds(..))
import Data.Traversable (for, sequence_, traverse, traverse_)
import Data.Tuple (Tuple(..), fst, snd)
import Data.Symbol (class IsSymbol, reflectSymbol)
import Data.Variant (class Contractable, Variant, case_, contract, inj, on, prj)
import Data.Variant.Internal (VariantRep(..))
import Prim.Row (class Cons)
import Prim.RowList (class RowToList)
import Prim.RowList as RL
import Prim.TypeError (class Fail, Text)
import Type.Proxy (Proxy(..))
import Unsafe.Coerce (unsafeCoerce)
import Effect (Effect)
import Effect.Aff (Aff, attempt, delay, error, finally, forkAff, joinFiber, killFiber, launchAff, launchAff_, makeAff, message, nonCanceler)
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

-- | **The start: the terminal record's one answer.** A record row
-- | holds a value from its start; a case of a variant row
-- | is merely emitted. `announce a :: p {} a` is how `PUI`
-- | supplies that first value: one emission of `a` at registration, then
-- | nothing — the informationless `{}` it is fed is ignored. `seeded`, the
-- | announcing `identity` the seeded retractions prime their loops with, is
-- | derived from it through the `][` merge. An application's seed is no
-- | `announce`: `with` answers every feed, the law's right-hand side below.
-- |
-- | `{}` has exactly one value, so every feed of a `{}`-input component is
-- | a repetition of the first, and the Repetition law of a record input
-- | makes answering it once and answering it every time the same
-- | behaviour —
-- |
-- |   * **answer** — `announce a ≈ lcmap (const a) identity`: `announce a` is
-- |     `identity`'s answer to the terminal record's one value (up to
-- |     stutter). On a timeless profunctor that is an equality, `const`.
-- |   * **early** — a profunctor with a registration moment gives the answer
-- |     at registration, before any feed arrives, and (by Repetition)
-- |     never again: feeding it `{}` changes nothing.
-- |
-- | That earliness is `PUI`'s structure, not algebra (a `Seeding` class
-- | with a `(->)` instance was dropped for it): a seeded
-- | retraction composes `seeded` into a positional loop no feed
-- | can reach, and primes it only because the answer comes before the first input. The
-- | merge units do *not* announce: the record gates ignore a contribution
-- | of zero fields — emitting at registration is this word's work
-- | alone. Every starvation bug in the library's history was variant
-- | behaviour where record behaviour was required; the units and this
-- | word make that a diagnosable error.
announce :: forall m a. Applicative m => a -> PUI m {} a
announce a = PUI $ pure \prop -> do
    _ <- prop a
    pure mempty

-- | The **seeded `identity`**: `identity`'s pass-through plus `announce`,
-- | derived through the `][` merge — `announce` owns one case, `identity`
-- | the other, and both answer into the one row they share — so the
-- | announcing `identity` needs no second primitive. It is the first-value
-- | supply a seeded value-level trace builds on: the seeded retractions
-- | prime their loops by composing one into the traced chain.
seeded :: forall m a. Applicative m => a -> PUI m a a
seeded a = dimap (inj (Proxy @"passing")) (on (Proxy @"seeded") identity case_) $ variantToVariant
  (dimap (const {}) (inj (Proxy @"seeded")) (announce a) :: PUI m [ start :: {} ] [ seeded :: a ])
  (dimap (on (Proxy @"passing") identity case_) (inj (Proxy @"seeded")) identity :: PUI m [ passing :: a ] [ seeded :: a ])

-- | The cue of **having begun**: one `{}` at registration and none
-- | after — `announce` of the terminal record entered from the empty
-- | variant, `lcmap case_ (announce {})`, so it is no primitive. It is
-- | the head every vocabulary's `body` puts before an application
-- | (`body app = mounted (begun >>> app)`). Law: **once** — exactly one
-- | `{}` reaches what follows, after it has registered and before
-- | `mounted` returns. Plumbing.
begun :: forall m. Applicative m => PUI m (Variant ()) {}
begun = lcmap case_ (announce {})

-- | Discharge a pipeline's initial obligation with its starting value:
-- | every feed reaches the pipeline as the seed, `lcmap (const seed)`.
-- | After `begun` that is the one feed of `{}`, the start; after a `cue`
-- | it is every cue, so `c >>> ( … # looped # with seed # closed )`
-- | starts over on each, as an action the feed asks before `looped` lands
-- | again on each.
-- | Nothing is fed at registration: a pipeline no one feeds never gets
-- | its seed. The seed is whatever the pipeline's first component takes:
-- | the state row into `looped` (`w # looped # with seed`) or into a
-- | pipeline with no `looped`, the seed's signature stating the row. Never `{}`:
-- | an action standing before `looped`, asked by the start's feed
-- | (`feeds @l`), runs with no seed written. What `with` is fed is not
-- | read, so it sits at any row. A pipeline's residual input row *is* its
-- | initial-state obligation, discharged by `with` down to `{}`, the one
-- | record with a single value, which the vocabularies' entry demands.
with :: forall a m b r. Applicative m => a -> PUI m a b -> PUI m { | r } b
with a w = lcmap (const a) w

-- | A chain **closed**: the row it ends in is let go and nothing leaves —
-- | `with`'s mirror, the last word of a pipeline (`# looped # with seed #
-- | closed`; `# closed` under a pipeline with no `looped`). `with` enters from
-- | `{}` with a value; this exits into `[]` with none, `}[`'s
-- | unit composed after the chain, and the vocabularies' entry demands
-- | both ends: `PUI m {} []`, the pipeline with nothing left to supply
-- | and nothing left to hear. It takes a **record**: state that leaves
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
closed w = w >>> recordToVariantUnit

-- | `PUI`'s **silent component**: fed anything, emitting nothing —
-- | the one component into `[]`, the variant with no case, and `announce`'s
-- | mirror (`announce a` leaves `{}` and needs a value; this enters `[]`
-- | and needs none). `rmap case_` places it at any variant row
-- | (`acknowledged`'s exit); placed at `[]` it is `}[`'s unit,
-- | `recordToVariantUnit` (guardrails L5), which `closed` composes after a
-- | pipeline. Private: an application reaches `[]` by `closed` or
-- | `acknowledged`.
silent :: forall m a. Applicative m => PUI m a (Variant ())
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
-- | primitive because no ecosystem class reaches it: on gated
-- | `PUI`, `Costrong`'s `unfirst` cannot self-feed (no `c` before the
-- | first emission, no emission before the first input — the gate
-- | deadlocks). The looped value is the state row, stated by the seed's
-- | signature, not on `looped` (`w # looped # with seed`,
-- | `seed :: { n :: Int }`); a pipeline has only one, cut at the
-- | record junction where the state is held, an emitted case re-entering
-- | through the `]{` component answering its case — so every component
-- | of its body passes the row it is fed (guardrails L7). The variant
-- | side needs no primitive (`Cochoice`'s `unleft` holds raw) and a
-- | one-field record `looped` would be a seeded `unfirst`; neither has a word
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
-- | operational, and `looped` does not deadlock where positional
-- | `unfirst` does because a record input is **shared** — the loop-back
-- | and the outside are two feeders of one input row; what is not a row
-- | consequence is the cycle itself, an emission becoming a feed.
-- | `looped` hides nothing and takes no seed of its own: it exposes the
-- | whole row and is primed by its first feed (`with seed`) — a looped
-- | value is a state field, never a hidden input (a `Looping` class
-- | with this one instance was dropped).
-- |
-- | Wrapped around a record merge it supplies the sibling cross-feed the
-- | gated merge omits — every operand sees every emission re-broadcast,
-- | each gate retaining its side's last contribution. For components
-- | lifted to the whole row the re-broadcast is what keeps exactness
-- | honest: each `focusField @l` lift re-attaches the other fields it
-- | retained at its last feed, and the loop re-feeds every component on
-- | every emission, so none can emit a stale sibling for longer than the
-- | step in flight — which is why such components live inside `looped`.
looped :: forall r m. Functor m => PUI m { | r } { | r } -> PUI m { | r } { | r }
looped (PUI p) = PUI $ p <#> \reg prop -> do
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
-- Data.Profunctor.Row ("The laws"): }{, }[, ][, ]{. The two with a
-- record output keep what their operands last emitted; the other two
-- are routing.

instance Applicative m => RecordToRecord (PUI m) where
  recordToRecord = pairing

instance Applicative m => RecordToVariant (PUI m) where
  -- broadcast in, each emission passed on at once — the shape's projection law. A variant
  -- output has nothing to gate and every operand is typed at the one
  -- row, so an emission leaves as it is: the merge is a bare pass-through and
  -- what a feed provokes is the operands' (arming and repetition, for a
  -- vocabulary's interactions); hence `Applicative m`: no state here.
  recordToVariant (PUI p1) (PUI p2) = PUI ado
    reg1 <- p1
    reg2 <- p2
    in \prop -> do
      leg1 <- reg1 (prop <<< emitted)
      leg2 <- reg2 (prop <<< emitted)
      pure \new -> leg1 new <> leg2 new
  recordToVariantUnit = silent

-- dispatch in, each emission passed on at once — the shape's projection law: no
-- broadcast, so nothing to step; a variant out, so nothing to gate. Hence
-- `Applicative m`: no state here either.
instance Applicative m => VariantToVariant (PUI m) where
  variantToVariant = copairing

-- the `][` merge's own body at a record output: a case reaches the one
-- operand owning it, and the row that operand emits leaves as it is.
instance Applicative m => VariantToRecord (PUI m) where
  variantToRecordUnit = lcmap case_ identity
  variantToRecord = copairing

-- The pairing, the body of the `}{` merge.
pairing
  :: forall m i o1 o2 o
   . Applicative m
  => OwnedFieldsOut o1 o2 o
  => PUI m { | i } { | o1 }
  -> PUI m { | i } { | o2 }
  -> PUI m { | i } { | o }
pairing (PUI q1) (PUI q2) = PUI ado
  reg1 <- q1
  reg2 <- q2
  in \prop -> do
    -- what each owned label last held, how deep the feed under way is
    -- nested, and which sides answered it: a feed emits at its end
    -- when every side owning a field did, so beside `identity` a
    -- component is its own `first`. A side owning no
    -- field has no label here: its only possible emission is the
    -- informationless {}, so it never starves its sibling and neither
    -- opens the merge nor makes it emit again — `identity @{}`, a silent `{}`-output
    -- component and an announcing one are indistinguishable as operands
    knownRef <- Ref.new Map.empty
    depthRef <- Ref.new 0
    answered1Ref <- Ref.new false
    answered2Ref <- Ref.new false
    guard1 <- gateGuard
    guard2 <- gateGuard
    let
      -- the whole row once every label has been heard from, never torn
      emitRow = do
        known <- Ref.read knownRef
        case traverse (\l -> Tuple l <$> Map.lookup l known) labels of
          Just fields -> guard1.fed *> guard2.fed *> prop (assembledRow fields)
          Nothing -> mergeWithheld labels1 labels2 guard1 guard2 (Array.filter (not <<< (_ `Map.member` known)) labels) $> pure unit
      -- an operand's emission: inside a feed it waits for the feed's
      -- end, between feeds it emits at once, retain-last
      contributed answeredRef fields
        | Array.null fields = pure (pure unit)
        | otherwise = do
            Ref.modify_ (\known -> foldl (\m (Tuple l v) -> Map.insert l v m) known fields) knownRef
            depth <- Ref.read depthRef
            if depth > 0 then Ref.write true answeredRef $> pure unit else emitRow
    leg1 <- reg1 (contributed answered1Ref <<< fieldsOf labels1)
    leg2 <- reg2 (contributed answered2Ref <<< fieldsOf labels2)
    -- broadcast in, one emission out per feed its sides answered — the
    -- shape's projection and preservation laws. A feed provoked by an emission only feeds:
    -- the outermost feed emits
    pure \new -> do
      Ref.modify_ (_ + 1) depthRef
      fed <- (<>) <$> leg1 new <*> leg2 new
      depth <- Ref.modify (_ - 1) depthRef
      if depth > 0 then pure fed
      else do
        answered1 <- Ref.read answered1Ref <* Ref.write false answered1Ref
        answered2 <- Ref.read answered2Ref <* Ref.write false answered2Ref
        if (Array.null labels1 || answered1) && (Array.null labels2 || answered2) then (fed <> _) <$> emitRow else pure fed
  where
  owned = fieldsOwnedOut (Proxy @o1) (Proxy @o2) (Proxy @o)
  labels1 = owned.first
  labels2 = owned.second
  labels = labels1 <> labels2

-- The copairing, the body of both merges fed a variant: a case is
-- dispatched to the one operand owning it and what that operand gives
-- leaves as it is. The output is shared, one type on all three sides,
-- a variant at `][` and a record at `]{`.
copairing
  :: forall m i1 i2 i o
   . Applicative m
  => OwnedCasesIn i1 i2 i
  => PUI m [ | i1 ] o
  -> PUI m [ | i2 ] o
  -> PUI m [ | i ] o
copairing (PUI p1) (PUI p2) = PUI ado
  reg1 <- p1
  reg2 <- p2
  in \prop -> do
    leg1 <- reg1 prop
    leg2 <- reg2 prop
    pure \v ->
      if Array.elem (tagOf v) owned.first then leg1 (unsafeCoerce v)
      else if Array.elem (tagOf v) owned.second then leg2 (unsafeCoerce v)
      else mempty
  where
  owned = casesOwnedIn (Proxy @i1) (Proxy @i2) (Proxy @i)
  tagOf :: [ | i ] -> String
  tagOf w = case unsafeCoerce w of VariantRep rep -> rep.type

-- An interaction's case enters the merged row as it is: a variant carries its
-- one tag, and the `Union` that says so is beneath `OwnedCasesOut`,
-- where an instance body cannot read it.
emitted :: forall o1 o. [ | o1 ] -> [ | o ]
emitted = unsafeCoerce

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
mergeWithheld
  :: Array String
  -> Array String
  -> { blocked :: String -> Array String -> Effect Unit, fed :: Effect Unit }
  -> { blocked :: String -> Array String -> Effect Unit, fed :: Effect Unit }
  -> Array String
  -> Effect Unit
mergeWithheld labels1 labels2 guard1 guard2 missing = do
  tr ("merge }{: contribution withheld (fields " <> renderFieldNames missing <> " not heard from yet)") missing
  armSpoken labels1 guard1
  armSpoken labels2 guard2
  where
  -- the side that spoke owns fields and none of them is missing
  armSpoken labels guard =
    when (not (Array.null labels) && not (Array.any (_ `elem` missing) labels)) $
      guard.blocked (starving (renderFieldNames labels) (renderFieldNames missing)) missing
  starving mine sibling = "}{ merge: emissions dropped for 3s — the operand producing " <> mine
    <> " keeps emitting, but the sibling fields " <> sibling
    <> " have never been heard from, so the merged record cannot complete. Prime the silent operand (`seeded`/`announce`) or check that it emits at all."

--------------------------------------------------------------------------------
-- Strengths and their retractions
--------------------------------------------------------------------------------

-- `PUI` has no `Strong` or `Choice` instance: what a strength does is
-- the diagonal merge beside `identity`, its residual operand
-- (Data.Profunctor.Row, "The residual operand"), written over the merge
-- where it is needed — `focusField`/`focusCase` at one label, the merge
-- with `identity` at row granularity.
-- The merge's refs are allocated at registration, once per
-- instantiation, which keeps every `actedOf` row on its own, and an
-- emission before any feed arrived is the merge's to withhold, so the
-- ecosystem law `lmap fst = rmap fst <<< first` would hold only as
-- primed equivalence: a pre-feed emission is dropped, not delayed (a
-- permanent prefix difference, tested as such in test/Main.purs).

-- | One step of a loop, **the `}[` merge beside the residual operand**:
-- | `f` reads the field `fresh` and owns the case `done`, `identity`
-- | (`recordToVariantResidual`) reads `rest` and owns the case `rest`,
-- | echoing every `c` it is fed. Every `Right c` is that `c` as it is
-- | fed, every `Left b` an emission of `f`, each passed at once.
instance Applicative m => Resolving (PUI m) where
  resolve :: forall a b c. PUI m a b -> PUI m (Tuple a c) (Either b c)
  resolve f = dimap split resolved $ recordToVariant
    (dimap _.fresh (inj (Proxy @"done")) f :: PUI m { fresh :: a, rest :: c } [ done :: b ])
    (lcmap (\{ rest } -> { rest }) recordToVariantResidual :: PUI m { fresh :: a, rest :: c } [ rest :: c ])
    where
    split (Tuple fresh rest) = { fresh, rest }
    resolved = on (Proxy @"done") Left (on (Proxy @"rest") Right case_)

-- | The Mealy step: a `Left a` is fed to `f`, a `Right c` replaces the
-- | retained `c`, and each emission `b` of `f` and each new `c` emits
-- | `Tuple b c` with the other half last held — withheld until both
-- | have been heard from (a `Tuple` with a missing half would be a
-- | fabrication). A resume provoked by the emission itself is only kept,
-- | which is what makes the seeded retraction exact. It is **not** the
-- | `]{` merge beside `identity`: that merge shares its output and
-- | remembers nothing, so the halves a `Tuple b c` retains are this
-- | instance's own.
instance Functor m => Retaining (PUI m) where
  retain (PUI p) = PUI $ p <#> \reg prop -> do
    bRef <- Ref.new Nothing
    cRef <- Ref.new Nothing
    emittingRef <- Ref.new false
    let
      emitRow = do
        emitting <- Ref.read emittingRef
        b <- Ref.read bRef
        c <- Ref.read cRef
        if emitting then pure (pure unit) else (Tuple <$> b <*> c) # foldMap \known -> do
          Ref.write true emittingRef
          sent <- prop known
          Ref.write false emittingRef
          pure sent
    leg <- reg \b -> Ref.write (Just b) bRef *> emitRow
    pure $ either leg \c -> Ref.write (Just c) cRef *> emitRow

-- | Register with the input leg in scope of the continuation: a feedback
-- | re-entering the component from its own emission. A re-entry emitted
-- | during registration is held and delivered once the leg exists.
registeredSelf :: forall i o. Registration i o -> (Feed i -> Emit o) -> Effect (Feed i)
registeredSelf reg continuation = do
  legRef <- Ref.new (Left [])
  let
    self i = Ref.read legRef >>= case _ of
      Right leg -> leg i
      Left held -> Ref.write (Left (held <> [ i ])) legRef $> pure unit
  leg <- reg (continuation self)
  held <- Ref.read legRef
  Ref.write (Right leg) legRef
  either (traverse_ (void <<< leg)) (const (pure unit)) held
  pure leg

-- | The `×`-diagonal **trace** (dual of `Strong`): the `c` a component emits is
-- | retained and paired with its next input — feedback of a retained value.
-- | Gated like every stateful instance: inputs are withheld until a
-- | first `c` exists, so the loop needs priming — route the first `c` in
-- | through the component's input where possible, or use `looped` for the
-- | self-feeding diagonal special case, which has no gate.
-- |
-- | The raw retraction composite `unfirst (first g)` is **dead** on
-- | `PUI`: `unfirst`'s input gate waits on an emission that `first`'s own
-- | gate withholds until fed, and no outside input breaks the circle. So
-- | the retraction law is stated (and tested) in **seeded** form, for `g`
-- | honoring the `}{` leaf protocol (every feed echoed):
-- |
-- | ```
-- | unfirst (seeded (Tuple a0 c0) >>> first g) ≈ seeded a0 >>> g
-- | ```
-- |
-- | — which is why the loop at a record junction is `looped`
-- | (the self-feeding diagonal, ungated) rather than a derivation from
-- | this class. Contrast `Cochoice` below, whose retraction holds raw:
-- | `PUI` is genuinely traced over `+` and over `×` only once
-- | seeded.
instance Functor m => Costrong (PUI m) where
  unfirst (PUI p) = PUI $ p <#> \reg prop -> do
    cRef <- Ref.new Nothing
    guard <- gateGuard
    leg <- reg \(Tuple b c) -> do
      guard.fed
      Ref.write (Just c) cRef
      prop b
    pure \a -> Ref.read cRef >>= case _ of
      Nothing -> do
        guard.blocked "Costrong.unfirst: inputs dropped for 3s — the state feedback channel was never primed (the traced component never emitted). Loop state through `looped` instead (closed by `with`), or seed a raw `unfirst`/`colens` chain from inside (`seeded`)." []
        tr "Costrong.unfirst: input withheld (state unprimed)" a $> pure unit
      Just c -> leg $ Tuple a c
  unsecond (PUI p) = PUI $ p <#> \reg prop -> do
    aRef <- Ref.new Nothing
    guard <- gateGuard
    leg <- reg \(Tuple a c) -> do
      guard.fed
      Ref.write (Just a) aRef
      prop c
    pure \b -> Ref.read aRef >>= case _ of
      Nothing -> do
        guard.blocked "Costrong.unsecond: inputs dropped for 3s — the state feedback channel was never primed (the traced component never emitted). Loop state through `looped` instead (closed by `with`), or seed a raw chain from inside (`seeded`)." []
        tr "Costrong.unsecond: input withheld (state unprimed)" b $> pure unit
      Just a -> leg $ Tuple a b

-- | The `+`-diagonal **trace** (dual of `Choice`): a looped-branch emission
-- | re-enters the component as input — feedback of a case, i.e. iteration —
-- | until an exit-branch emission passes through. The re-entry is a feed,
-- | so in `PUI` the loop is an *emission* loop: it advances on the component's next
-- | emission (variant-output components do not echo, so the leaf protocol cannot
-- | provoke a synchronous spin — that no case is echoed synchronously is this
-- | instance's termination argument). Retraction law: `unleft (left g) = g`,
-- | holding **raw** — no seed: the one trace whose yanking needs no `seeded`
-- | (the `+`/`×` asymmetry).
instance Functor m => Cochoice (PUI m) where
  unleft (PUI p) = PUI $ p <#> \reg prop -> (_ <<< Left) <$> registeredSelf reg \self -> case _ of
    Left b -> prop b
    Right c -> do
      tr "Cochoice.unleft: looping back" c
      self $ Right c
  unright (PUI p) = PUI $ p <#> \reg prop -> (_ <<< Right) <$> registeredSelf reg \self -> case _ of
    Right b -> prop b
    Left c -> do
      tr "Cochoice.unright: looping back" c
      self $ Left c

-- | The `}[` **co-strength** (retraction of `Resolving`): a `Right c`
-- | emission is the retained `c` and a `Left b` exits. A `Right
-- | c` emitted between feeds is a fold step, re-fed **eagerly** with the
-- | last input, so the component is fed again at it; one answered within
-- | a feed is that feed's own retained `c` and is only kept — no feed is
-- | re-entered, as the record merges hold an answer for the feed it
-- | answers. Gated like `Costrong` (a first `c` must arrive before inputs
-- | pass). The raw composite `coresolve (resolve g)` is input-dead (each
-- | gate waits on the other), so the retraction is stated seeded:
-- | `coresolve (resolve g >>> seeded (Right c0)) ≈ g`.
instance Functor m => Coresolving (PUI m) where
  coresolve (PUI p) = PUI $ p <#> \reg prop -> do
    aRef <- Ref.new Nothing
    cRef <- Ref.new Nothing
    feedingRef <- Ref.new false
    guard <- gateGuard
    let
      feeding into a c = do
        Ref.write true feedingRef
        answered <- into (Tuple a c)
        Ref.write false feedingRef
        pure answered
    leg <- registeredSelf reg \self -> case _ of
      Left b -> prop b
      Right c -> do
        guard.fed
        Ref.write (Just c) cRef
        inFeed <- Ref.read feedingRef
        if inFeed then tr "Coresolving.coresolve: the feed's own state, kept" c $> pure unit else do
          tr "Coresolving.coresolve: fold step, re-feeding" c
          Ref.read aRef >>= foldMap \a -> feeding self a c
    pure \a -> do
      Ref.write (Just a) aRef
      Ref.read cRef >>= case _ of
        Nothing -> do
          guard.blocked "Coresolving.coresolve: inputs dropped for 3s — the loop state was never primed (no loop-branch emission arrived). Seed the loop branch (`seeded`); an application loop closes at its record junction instead (`looped`)." []
          tr "Coresolving.coresolve: input withheld (loop state unprimed)" a $> pure unit
        Just c -> feeding leg a c

-- | The `]{` **co-strength** (retraction of `Retaining`): every emission
-- | `Tuple b c` yields `b` and immediately re-enters the component as a
-- | `Right c` resume — a **productive unfold**/generator.
-- | The raw composite `coretain (retain g)` is output-dead (`retain`'s gate
-- | waits on a resume only emissions can trigger), so the retraction is
-- | stated seeded: `coretain (seeded (Right c0) >>> retain g) ≈ g`.
instance Functor m => Coretaining (PUI m) where
  coretain (PUI p) = PUI $ p <#> \reg prop -> do
    -- the resume re-entry is guarded: a record-output component echoes on
    -- its input, and an unguarded re-feed would loop on its own echo
    busyRef <- Ref.new false
    leg <- registeredSelf reg \self (Tuple b c) -> do
      out <- prop b
      busy <- Ref.read busyRef
      if busy then pure out else do
        tr "Coretaining.coretain: resuming with state" c
        Ref.write true busyRef
        resumed <- self $ Right c
        Ref.write false busyRef
        pure (out <> resumed)
    pure \a -> leg $ Left a

--------------------------------------------------------------------------------
-- Scope: a subtree that is out
--------------------------------------------------------------------------------

-- ## Scope: a subtree that is out
--
-- Every word whose emissions have no cause in a feed — a tick, an
-- effect settling — runs in a **scope**, `PUI`'s record of whether the
-- subtree it was built in is attached. A pane parks its content and
-- **suspends** its scope, so a `ticks` inside skips its beats and an
-- `action` that settles inside posts nothing: the pane law — a detached
-- interaction *is* silent — holds for interactions that originate their
-- cases themselves, not only for those whose cases come from a host node
-- no longer attached. A collection's leaver and a vocabulary's rebuild
-- **cancel** their scope: a cancelled `ticks` ends its loop and the
-- finalizers registered on the scope run (an observer disconnects). Scopes
-- nest, a child active only while every ancestor is. Retention is untouched:
-- suspension stops a subtree from speaking, not from remembering, and a
-- re-attached pane resumes where it was.

-- | Whether the subtree a scope governs is attached (`Active`), parked
-- | by its pane (`Suspended`) or gone for good (`Cancelled`).
data ScopeState = Active | Suspended | Cancelled

derive instance Eq ScopeState

-- | The scope of a subtree: its own state, its parent (a child is active only
-- | while every ancestor is), its children (cancelled with it) and the
-- | finalizers to run once when it is cancelled.
newtype Scope = Scope
  { id :: Int
  , state :: Ref.Ref ScopeState
  , parent :: Maybe Scope
  , children :: Ref.Ref (Map.Map Int Scope)
  , finalizers :: Ref.Ref (Array (Effect Unit))
  }

scopeCounter :: Ref.Ref Int
scopeCounter = unsafePerformEffect (Ref.new 0)

-- | A scope under its parent (`Nothing`: a root), starting in the given state.
newScope :: Maybe Scope -> ScopeState -> Effect Scope
newScope parent st = do
  id <- Ref.modify (_ + 1) scopeCounter
  s <- Scope <$> ({ id, state: _, parent, children: _, finalizers: _ } <$> Ref.new st <*> Ref.new Map.empty <*> Ref.new [])
  for_ parent \(Scope p) -> Ref.modify_ (Map.insert id s) p.children
  pure s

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

-- | Park the subtree (a pane detaching its content); a cancelled scope stays cancelled.
suspendScope :: Scope -> Effect Unit
suspendScope (Scope s) = Ref.modify_ (\st -> if st == Cancelled then st else Suspended) s.state

-- | Put the subtree back (a pane attaching its content); a cancelled scope stays cancelled.
resumeScope :: Scope -> Effect Unit
resumeScope (Scope s) = Ref.modify_ (\st -> if st == Cancelled then st else Active) s.state

-- | End the subtree: its children are cancelled first, then its finalizers
-- | run once, and it leaves its parent's children.
cancelScope :: Scope -> Effect Unit
cancelScope (Scope s) = do
  st <- Ref.read s.state
  unless (st == Cancelled) do
    Ref.write Cancelled s.state
    Ref.read s.children >>= traverse_ cancelScope
    Ref.write Map.empty s.children
    fins <- Ref.read s.finalizers
    Ref.write [] s.finalizers
    sequence_ fins
    for_ s.parent \(Scope p) -> Ref.modify_ (Map.delete s.id) p.children

-- | Register what to undo when the scope is cancelled (an observer to
-- | disconnect, a timer to clear); on a scope already cancelled it runs now.
onCancel :: Scope -> Effect Unit -> Effect Unit
onCancel sc@(Scope s) fin = do
  cancelled <- scopeCancelled sc
  if cancelled then fin else Ref.modify_ (_ <> [ fin ]) s.finalizers

-- | A construction monad that knows the scope of the subtree being built:
-- | `Web` keeps it in its state, opened by the panes and the collections;
-- | `Effect`, `PUI Effect`'s monad, reads an ambient one (`inScope`), the root
-- | by default, so the law tests run in an always-active scope.
class MonadEffect m <= Scoped m where
  scope :: m Scope

ambientScopeRef :: Ref.Ref Scope
ambientScopeRef = unsafePerformEffect (newScope Nothing Active >>= Ref.new)

instance Scoped Effect where
  scope = Ref.read ambientScopeRef

-- | Build in `Effect`, for `PUI Effect`, under a scope of the test's choosing.
inScope :: forall a. Scope -> Effect a -> Effect a
inScope sc act = do
  prev <- Ref.read ambientScopeRef
  Ref.write sc ambientScopeRef
  r <- act
  Ref.write prev ambientScopeRef
  pure r

--------------------------------------------------------------------------------
-- Development diagnostics
--------------------------------------------------------------------------------

-- ## Development diagnostics
--
-- The emission trace and the gate starvation watchdog: an instrument
-- pointed at the combinators below, not part of the algebra they state. Both
-- switches and the log sink are parameters, so this has no JavaScript of its
-- own and both are no-ops until a host binding installs a sink
-- (`PUI.Web.adoptHostDiagnostics` passes the browser console at the mount
-- entries), so a headless `spago test` over `PUI Effect` probes is silent.

-- | Whatever a trace line carries, seen opaquely: `tr` is polymorphic in the
-- | logged value but a `Ref` cannot hold a `forall`, so the value crosses to
-- | the sink as this. Declared `foreign import data`, which needs no foreign
-- | *module*.
foreign import data Logged :: Type

-- | Where diagnostics go. A host binding installs one; until then both are no-ops,
-- | so nothing prints even with the switches on. `warn` carries, beside the
-- | message, the field labels the failure is about (the starving gate's
-- | missing sibling fields; empty when the failure has no field locus) as
-- | data, so a host's sink can resolve each label to what the host stamped
-- | with it and log that.
type Sink =
  { trace :: String -> Logged -> Effect Unit
  , warn :: String -> Array String -> Effect Unit
  }

sinkRef :: Ref.Ref Sink
sinkRef = unsafePerformEffect (Ref.new { trace: \_ _ -> pure unit, warn: \_ _ -> pure unit })

-- | Install the sink. `PUI.Web` passes the browser console at its mount
-- | entries; a different host passes whatever it logs to.
setSink :: Sink -> Effect Unit
setSink sink = Ref.write sink sinkRef

tracingRef :: Ref.Ref Boolean
tracingRef = unsafePerformEffect (Ref.new false)

diagnosticsRef :: Ref.Ref Boolean
diagnosticsRef = unsafePerformEffect (Ref.new false)

-- | Turn the emission trace on or off. Off at startup; a host binding calls this
-- | with whatever its host offers (`PUI.Web` reads `window.__bambikTrace` and
-- | the `bambik-trace` local-storage key).
setTracing :: Boolean -> Effect Unit
setTracing on = Ref.write on tracingRef

-- | Turn starvation warnings on or off. Off at startup, so a `PUI m` that
-- | never opts in — `PUI Effect`, which the law tests run on — stays
-- | silent.
setDiagnostics :: Boolean -> Effect Unit
setDiagnostics on = Ref.write on diagnosticsRef

-- | Whether development diagnostics are on — for a host binding's own
-- | dev-only annotations.
diagnosticsOn :: Effect Boolean
diagnosticsOn = Ref.read diagnosticsRef

-- | Dev-mode emission trace: with `setTracing true`, log every propagation
-- | decision — values flowing between the components of a pipeline, loop
-- | re-feeds and swallowed echoes, and (most importantly) emissions
-- | *withheld* by gates, which are otherwise unseen. Zero cost when off beyond
-- | one flag read per emission.
tr :: forall a. String -> a -> Effect Unit
tr tag a = do
  on <- Ref.read tracingRef
  when on do
    sink <- Ref.read sinkRef
    sink.trace tag (unsafeCoerce a)

-- | Report a failure through the installed sink. Unlike `tr` this is **not**
-- | gated on the trace switch — a swallowed failure is exactly what leaves a
-- | pipeline dead with no diagnosis — but it is still a no-op until a host binding
-- | installs a sink, so a headless `spago test` stays silent.
warn :: String -> Effect Unit
warn msg = do
  sink <- Ref.read sinkRef
  sink.warn msg []

-- | One-shot **starvation watchdog** for a gate, which otherwise
-- | withholds silently: `blocked msg labels` (called on each withheld
-- | emission or input) sets a timer on its first call; if the gate hasn't
-- | opened (`fed`) within 3 seconds, one warning prints `msg`, naming the
-- | gate and what it is waiting for, and hands the sink `labels`, the
-- | missing fields as data (`[]` where the failure has no field locus).
-- | Fires at most once per gate instance, and only under `setDiagnostics
-- | true`.
gateGuard :: Effect { blocked :: String -> Array String -> Effect Unit, fed :: Effect Unit }
gateGuard = do
  fedRef <- Ref.new false
  armedRef <- Ref.new false
  pure
    { blocked: \msg labels -> do
        enabled <- Ref.read diagnosticsRef
        armed <- Ref.read armedRef
        when (enabled && not armed) do
          Ref.write true armedRef
          launchAff_ do
            delay (Milliseconds 3000.0)
            liftEffect do
              fed <- Ref.read fedRef
              unless fed do
                sink <- Ref.read sinkRef
                sink.warn msg labels
    , fed: Ref.write true fedRef
    }

renderFieldNames :: Array String -> String
renderFieldNames [] = "{}"
renderFieldNames ls = "{ " <> joinWith ", " ls <> " }"

--------------------------------------------------------------------------------
-- The leaf protocol
--------------------------------------------------------------------------------

-- The leaf protocol, as functions, one per shape a leaf answers in.
-- Every leaf of every vocabulary is one of these over its own host
-- binding (a `}[` leaf is `eventLeaf`, a derivation), so the echoed feed
-- a gate depends on, the
-- busy guard around a write to the host and the one-registration
-- listener are written once here.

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
  busyRef <- Ref.new false
  leaf.reports do
    busy <- Ref.read busyRef
    unless busy do
      last <- Ref.read lastRef
      for_ last \a -> void $ leaf.read a >>= prop
  pure \a -> do
    Ref.write (Just a) lastRef
    held <- leaf.held
    unless held do
      Ref.write true busyRef
      leaf.show a
      Ref.write false busyRef
    prop a

-- | The **`][` leaf**: the leaf is `a → a`, a case's payload, lifted by
-- | `focusCase @l` into the variant row as a `}{` leaf's `a → a` is lifted
-- | by `focusField @l` into the record row. On a feed it `open`s and
-- | feeds the payload to its `content` — the `}{` component it holds
-- | while open — and answers **nothing**: a `][` leaf may wait, and this
-- | one waits for the host. When `reports` fires — the host's decision —
-- | it `close`s and emits the row the content last answered, once; a
-- | decision before any feed has nothing to emit and is dropped, as is
-- | a second one before the next feed. When `cancels` fires — the host's
-- | cancel — it `close`s and emits nothing, forgetting the row;
-- | `dismissed` fires when the host closes it by itself, emitting
-- | nothing. Under `modalOver` it has no cancel, and `acknowledged` drops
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
  busyRef <- Ref.new false
  let emit = prop (inj (Proxy @c) {})
  leaf.reports do
    busy <- Ref.read busyRef
    unless busy do
      picked <- leaf.picked
      when picked (void emit)
  pure \_ -> do
    Ref.write true busyRef
    leaf.show
    Ref.write false busyRef
    emit

-- | `joined` at the empty payload: the gesture source's case
-- | carries nothing, so its `payload` field is dropped, `f` is read off the
-- | row last fed and the case is renamed from the source's to `l`. Replay
-- | is the `}{` strength's retention and nothing else — the primed
-- | strength law: a case emitted before any feed is withheld, a feed never
-- | emits. With `occurrencesOn` this is how a vocabulary builds a pick
-- | that carries a field of the row it was fed: `replayed @l (Record.get
-- | (Proxy @k)) (occurrencesOn Click content)`. Plumbing.
replayed :: forall @l m r k v. Applicative m => IsSymbol l => Cons l k () v => ({ | r } -> k) -> PUI m { | r } [ occurred :: {} ] -> PUI m { | r } [ | v ]
replayed f src = Adopters.joined @"occurred" src # rmap (on (Proxy @"occurred") (inj (Proxy @l) <<< f <<< _.fed) case_)

-- | What a host reports about gestures on what it built, for the
-- | interactions that read nothing else: a **gesture** on the host
-- | node built last (`occurrencesOn`), and the **focus** of the container
-- | being built (`departures`). Each method is read at build time and
-- | hands back the registration, so the place it speaks of is fixed where
-- | the source is written. `Web` answers from its host; the `Effect`
-- | probe has no gestures and never emits on its own.
class MonadEffect m <= Interacting m where
  -- | The host node built last: register an action run on each `gesture`
  -- | on it, and mark it unavailable or available again (`withhold`).
  gestured :: Gesture -> m { listen :: Effect Unit -> Effect Unit, withhold :: Boolean -> Effect Unit }
  -- | The container being built: move the focus inside it (unless it is
  -- | there already), and register an action run each time it leaves.
  focused :: m { focusInside :: Effect Unit, onDeparture :: Effect Unit -> Effect Unit }

-- | The gestures a gesture interaction listens for.
data Gesture = Click | DoubleClick

instance Interacting Effect where
  gestured _ = pure { listen: \_ -> pure unit, withhold: \_ -> pure unit }
  focused = pure { focusInside: pure unit, onDeparture: \_ -> pure unit }

-- | The source a vocabulary's gesture interactions are built from:
-- | each `gesture` on the host node built last (the content's own) — a
-- | `Click` for most, a `DoubleClick` where a vocabulary asks for one —
-- | leaves as a case carrying nothing; the content is fed the row
-- | and its output written off. At the closed empty row,
-- | `occurrencesOn Click c :: PUI m {} [ occurred :: {} ]` is `announce`'s
-- | dual, a case out of the terminal record (`ticks` is its timer
-- | sibling). One fixed case: the label is the leaf's to state, and
-- | `replayed @l` relabels while it attaches the row. Law: **one emission
-- | at a time** — after a gesture the node is marked unavailable, a
-- | further gesture on it dropped, for 300 ms and for as long as what its
-- | emission started is still running (an `action`). Plumbing.
occurrencesOn :: forall m a b. Interacting m => Gesture -> PUI m a b -> PUI m a [ occurred :: {} ]
occurrencesOn gesture (PUI content) = PUI do
  reg <- content
  occurred <- gestures gesture
  pure \prop -> do
    -- the content's output is not used: give it a sink so echoes flow
    leg <- reg \_ -> pure (pure unit)
    occurred (prop (inj (Proxy @"occurred") {}))
    pure leg

-- | The gestures of the host node built last, as an interaction hears them:
-- | each runs `emit` and withholds the node as `gesturing` says. For a
-- | leaf with a part of its own that emits — the decision of a `][` leaf
-- | (`variantToVariantLeaf`'s `reports`). Plumbing.
gestures :: forall m. Interacting m => Gesture -> m (Step -> Effect Unit)
gestures gesture = gestured gesture <#> \{ listen, withhold } emit ->
  gesturing doubleClickQuantum withhold emit >>= listen

-- | What a source does on each gesture: emit, and withhold itself — the
-- | host made to mark the node unavailable, every further gesture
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

-- | How long after a gesture a further one on the same node emits
-- | no case: `PUI`'s repeat quantum.
doubleClickQuantum :: Milliseconds
doubleClickQuantum = Milliseconds 300.0

-- | The **departure** source of a container: a case each time the
-- | focus leaves the container and, on every feed, the focus moved to the
-- | container's first host node unless it is already inside, so content a
-- | pane attaches is ready at once. Nothing leaves inside a feed. Placed
-- | after a `}{` component in its container, it is the commit of what
-- | that component emitted: `w >>> replayed @l identity departures` (a
-- | vocabulary builds its in-place leaf so). Plumbing.
departures :: forall m a. Interacting m => PUI m a [ occurred :: {} ]
departures = PUI do
  container <- focused
  pure \prop -> do
    container.onDeparture (void $ prop (inj (Proxy @"occurred") {}))
    pure \_ -> container.focusInside $> pure unit

-- | The gesture-interaction protocol over any `{}`-output component built on
-- | the host: replay the row last fed on each `Click`, as case `l` (a
-- | gesture before any row arrived is withheld) — `replayed` over the
-- | component's `Click` gestures, the component placed at the row by
-- | `lcmap (const {})`, the host node built last listening. Every
-- | vocabulary's gesture interactions are this over their own host part.
-- | Plumbing.
eventLeaf :: forall @l m r v. Interacting m => IsSymbol l => Cons l { | r } () v => PUI m {} {} -> PUI m { | r } [ | v ]
eventLeaf chrome = replayed @l identity (occurrencesOn Click (lcmap (const {}) chrome))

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

-- | What a vocabulary builds its waiting `][` leaves over:
-- | `variantToVariantLeaf` over a host part of the vocabulary's own, with
-- | an optional `title`, the `decide` label, an optional `cancel` label
-- | and the content component, emitting the content's row once on the
-- | decision and
-- | nothing on a cancel.
type Modal m r
  = { title :: Maybe String, decide :: String, cancel :: Maybe String }
  -> PUI m { | r } { | r }
  -> PUI m { | r } { | r }

-- | The **confirming `][` leaf** over a vocabulary's `Modal`: `focusCase @l`,
-- | opened by case `l`, with no `title`, its decision labelled by the
-- | case and re-emitting it with the content's row, its cancel (labelled
-- | "Cancel") consuming it, every other case passing. Every vocabulary's
-- | confirming `][` leaf is this over its `Modal`. Plumbing.
confirmedOver
  :: forall @l m r b v
   . Applicative m
  => IsSymbol l
  => Cons l { | r } b v
  => Modal m r
  -> PUI m { | r } { | r }
  -> PUI m [ | v ] [ | v ]
confirmedOver = confirmedOver' @l "Cancel"

-- | `confirmedOver` with its cancel labelled `cancel` — every
-- | vocabulary's primed confirming leaf. Plumbing.
confirmedOver'
  :: forall @l m r b v
   . Applicative m
  => IsSymbol l
  => Cons l { | r } b v
  => String
  -> Modal m r
  -> PUI m { | r } { | r }
  -> PUI m [ | v ] [ | v ]
confirmedOver' cancel modal content = focusCase @l $ modal
  { title: Nothing, decide: reflectSymbol (Proxy @l), cancel: Just cancel } content

-- | The **waiting `][` leaf** over a vocabulary's `Modal`, owning case
-- | `l` — opened by it, its `title` the case label, its content fed the
-- | payload until the host decides, closed by its "OK", which emits
-- | the case again with the content's row; a dismissal by the host
-- | emits nothing. The "OK" decides nothing, so, like `confirmedOver`'s
-- | default cancel, it is fixed and takes no label. Every vocabulary's
-- | waiting `][` leaf is this over its own `Modal`. Plumbing.
modalOver
  :: forall @l m r v b o
   . Applicative m
  => IsSymbol l
  => Cons l { | r } () v
  => Cons l { | r } b o
  => Modal m r
  -> PUI m { | r } { | r }
  -> PUI m [ | v ] [ | o ]
modalOver modal content = toCase @l $ atCase @l $ modal
  { title: Just (reflectSymbol (Proxy @l)), decide: "OK", cancel: Nothing } content

-- | A `String` leaf read as a **number**: `numeral @n @i leaf` is the leaf
-- | at a two-case variant, case `n` holding the number and case `i` the
-- | string that is not one, so an invalid string stays in the state —
-- | where a pane can read it and a `provided` can withhold on it —
-- | instead of in the host alone, where a leaf typed at a bare `Number`
-- | would leave it for the next broadcast to erase. Fed a number, the
-- | leaf is fed its `toString`, so "12." comes back as "12" once the
-- | change is over (the hold guard keeps a change under way); fed the
-- | invalid string, it is fed it verbatim; fed any other case, the empty
-- | string. The parse is strict — digits, at most one point, a leading
-- | minus — never `parseFloat`'s prefix. Plumbing: the web vocabularies
-- | build their number leaves on it.
numeral
  :: forall @n @i m v nr ir
   . Functor m
  => IsSymbol n
  => IsSymbol i
  => Cons n Number nr v
  => Cons i String ir v
  => PUI m String String
  -> PUI m [ | v ] [ | v ]
numeral = dimap render parse
  where
  render va = case prj (Proxy @n) va of
    Just x -> toString x
    Nothing -> fromMaybe "" (prj (Proxy @i) va)
  parse s = maybe (inj (Proxy @i) s) (inj (Proxy @n)) (strictNumber s)

-- | `numeral` for a **whole number**: case `n` holds an `Int`, and a
-- | string that is not one — a fraction included — stays as case `i`. Fed
-- | a number, the leaf is fed its `show`; the parse is strict — digits
-- | and a leading minus. Plumbing: the web vocabularies build their
-- | integer leaves on it.
integral
  :: forall @n @i m v nr ir
   . Functor m
  => IsSymbol n
  => IsSymbol i
  => Cons n Int nr v
  => Cons i String ir v
  => PUI m String String
  -> PUI m [ | v ] [ | v ]
integral = dimap render parse
  where
  render va = case prj (Proxy @n) va of
    Just k -> show k
    Nothing -> fromMaybe "" (prj (Proxy @i) va)
  parse s = maybe (inj (Proxy @i) s) (inj (Proxy @n)) (strictInt s)

strictInt :: String -> Maybe Int
strictInt s =
  let
    t = trim s
    chars = toCharArray t
    wellFormed = all (\c -> c == '-' || (c >= '0' && c <= '9')) chars && Array.elemIndex '-' chars `elem` [ Nothing, Just 0 ]
  in
    if t == "" || t == "-" || not wellFormed then Nothing else Int.fromString t

strictNumber :: String -> Maybe Number
strictNumber s =
  let
    t = trim s
    chars = toCharArray t
    numeric c = c == '.' || c == '-' || (c >= '0' && c <= '9')
    wellFormed = all numeric chars && Array.length (Array.filter (_ == '.') chars) <= 1 && Array.elemIndex '-' chars `elem` [ Nothing, Just 0 ]
  in
    if t == "" || t == "-" || t == "." || t == "-." || not wellFormed then Nothing else Number.fromString t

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

-- | A **cue**: what starts a component from outside, `[] → {}` — never
-- | fed, emitting `{}` each time `watch` signals, a subscription with no
-- | payload. The web vocabulary's cues are this at one occasion each
-- | (`PUI.Web`). `watch` is started at registration and ended with the
-- | scope; a cue in a suspended scope is not passed on. Plumbing.
cue :: forall m. Scoped m => (Effect Unit -> Effect (Effect Unit)) -> PUI m (Variant ()) {}
cue watch = PUI do
  sc <- scope
  pure \prop -> do
    stop <- watch do
      active <- scopeActive sc
      when active $ void $ prop {}
    onCancel sc stop
    pure case_

-- | A component that **reads a fact beside the state**: the inner
-- | component is fed its row with `now` read under field `l`, and fed the
-- | row it was last fed again each time `follow` reports a change — the
-- | web vocabulary's host facts are this at one fact each (`PUI.Web`). A
-- | fact of the host is no state, so it is no state field and none of
-- | its changes is a turn of `looped`. Laws: **read at the feed** — every
-- | feed reaches the inner component with `now` as it is then;
-- | **followed** — each change reported re-feeds it the row last fed,
-- | with `now` read again, quietly while the scope is suspended;
-- | **nothing leaves on a change**
-- | — what it passes on while a change re-feeds it is not passed on;
-- | **the row leaves** — what it does emit, an edit, leaves without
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
-- | read then and joins the payload of case `c` under field `l` (the web
-- | vocabulary's stamping words are this, `PUI.Web`). The function given to
-- | `action` still takes the case alone. `follow` runs from registration to the
-- | end of the scope and reports to no one: it keeps a fact the host only
-- | learns by watching (where the device is) current for the moment of
-- | the emission.
-- | Plumbing.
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
  keptReg <- kept'
  innerReg <- inner
  in \prop -> do
    _ <- keptReg \_ -> pure (pure unit)
    innerReg
      ( on (Proxy @c)
          (\payload -> now >>= \a -> prop (inj (Proxy @c) (unsafeSet (reflectSymbol (Proxy @l)) a payload)))
          case_
      )
  where
  PUI kept' = followed follow :: PUI m {} { change :: Unit }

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

-- | Debounce the component: values feed it live, and its emissions forward
-- | only after `millis` of quiescence — the last value of a burst passes,
-- | a newer emission superseding the pending one. A `PUI` primitive of
-- | time, as `ticks` is: quiescence is no merge's to supply.
debounced :: forall m. Functor m => { ms :: Number } -> Decoration (PUI m)
debounced millis (PUI p) = PUI $ p <#> \reg prop -> do
  pendingRef <- Ref.new Nothing
  reg \b -> do
    launchAff_ do
      pending <- liftEffect $ Ref.read pendingRef
      for_ pending $ killFiber (error "Superseded by a newer emission")
      settled <- forkAff do
        delay (Milliseconds millis.ms)
        liftEffect $ void $ prop b
      liftEffect $ Ref.write (Just settled) pendingRef
    pure (pure unit)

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
  => OwnedFieldsOut d r v
  => PUI m { | r } { | d }
  -> PUI m { | v } { | v }
  -> PUI m { | r } { | r }
derived fields inner = rmap forget (recordToRecord fields identity >>> inner)
  where
  forget :: { | v } -> { | r }
  forget v = unsafeCoerce (foldl (\row l -> unsafeDelete l row :: { | v }) v (fieldsOwnedOut (Proxy @d) (Proxy @r) (Proxy @v)).first)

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
  => OwnedFieldsOut s b r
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
  => OwnedFieldsOut s b r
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
-- | field's type. Plumbing: the state it keeps is the one `introduced`
-- | was accepted with, and no application writes it.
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
-- | at case `l`, `toCase @l identity` (`recordToVariantResidual` under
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
-- | else (`editsOf` is `gatheredOf` over it). An answer is distinguished
-- | from an edit by **when** it comes, so the laws hold for a component
-- | that answers within its feed, as the leaf protocol does
-- | (`recordToRecordLeaf` echoes inside its feed): **silence** — a feed
-- | is answered by no emission; **passing** — an emission outside a feed
-- | leaves unchanged; **idempotence** — `unanswering <<< unanswering ≈
-- | unanswering`. A component that answers later (one under `debounced`,
-- | whose every emission waits out its window) is outside them: its
-- | answer passes as if it were an edit. Plumbing, not vocabulary.
unanswering :: forall m a b. Functor m => PUI m a b -> PUI m a b
unanswering (PUI p) = PUI $ p <#> \reg prop -> do
  feeding <- Ref.new false
  leg <- reg \o -> do
    answering <- Ref.read feeding
    if answering
      then tr "unanswering: an answer to the feed emits no case" o $> pure unit
      else prop o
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
-- | Written after a waiting `][` leaf (`modalOver`), the case ends once
-- | the host has closed it (`h # acknowledged`). It takes no label: the
-- | component it follows is closed on its input, so its cases are read
-- | off its row (the square, at `introduced`) — one leaf's, or a
-- | `OneOf.do` block's, each leaf owning its case. It is the component
-- | with its exit into `[]` (`silent`, placed by `rmap case_`), merged
-- | with `identity`.
acknowledged
  :: forall m b v s x
   . Applicative m
  => OwnedCasesIn s b v
  => PUI m [ | s ] x
  -> PUI m [ | v ] [ | b ]
acknowledged leaf = variantToVariant (leaf >>> rmap case_ silent) identity

-- | A case **continued**: the component it follows is handed its cases,
-- | and what it emits leaves as the case `exit` names among the cases
-- | that go on — `[ | s + b ] → [ | b ]`, every other case passing
-- | untouched. Written after a waiting `][` leaf (`modalOver`), the
-- | pipeline goes on, once the host has closed it, as it would have
-- | without it, the case it held now one of the rest; over a `OneOf.do`
-- | block of such leaves, several (`h # continued exit`, then the
-- | component answering the case `exit` gives). `exit` is a function of the
-- | component's cases, typed at exactly the cases the components after it
-- | handle (`exit :: [ a :: x, b :: x ] -> [ c :: x ]`). Closing such a
-- | leaf any other way than its "OK" emits nothing, so nothing goes
-- | on. It takes no label, like `acknowledged`: the component it follows
-- | is closed on its input (the square, at `introduced`). It is the
-- | component with `exit` after it, merged with `identity`.
continued
  :: forall m b v s
   . Applicative m
  => OwnedCasesIn s b v
  => ([ | s ] -> [ | b ])
  -> PUI m [ | s ] [ | s ]
  -> PUI m [ | v ] [ | b ]
continued exit leaf = variantToVariant (rmap exit leaf) identity

-- | One case **captured** (`]{`): the component owning case `l` that
-- | builds nothing, whose payload is the next state, whole (`capture @o`
-- | after `action @l run`) — the `]{` component where nothing more is
-- | needed. Where more is, a vocabulary's `]{` leaf over the case answers
-- | it (`statusOver`). A `]{` leaf decides nothing: what a case leaves in
-- | the state is its transaction's to compute, so the leaves of an
-- | `EachOf.do` block take no function but one making a string for the
-- | host (guardrails L17).
capture
  :: forall @l m v o
   . Applicative m
  => IsSymbol l
  => Cons l o () v
  => PUI m [ | v ] o
capture = concluding @l (dropped @l)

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
-- | …; EachOf.do … ) # stepped`). It is what one `looped` per pipeline asks of such a
-- | `Semigroupoid.do` sequence (guardrails L7): a bare sequence answers no
-- | feed and would leave `looped` holding the row from before an edit
-- | above it, so `stepped path` answers every feed with the row fed.
-- |
-- | **Derived**: `identity` and `path` merged (`}[`), each owning its
-- | case, both cases carrying the row — nothing is held between the case
-- | and its answer: an emitted case is read once, where it is asked, and
-- | what its transaction answers replaces whatever the state became meanwhile.
-- |
-- | Laws: **passing** — a feed is answered with the row fed, once
-- | (`stepped silent ≈ identity`); **emission** — what `path` emits
-- | outside a feed leaves as it is.
stepped :: forall m r. Applicative m => PUI m { | r } { | r } -> PUI m { | r } { | r }
stepped path = rmap (on (Proxy @"fed") identity (on (Proxy @"emitted") identity case_)) $ recordToVariant
  (toCase @"fed" identity :: PUI m { | r } [ fed :: { | r } ])
  (toCase @"emitted" path :: PUI m { | r } [ emitted :: { | r } ])

--------------------------------------------------------------------------------
-- Oculars and decorations
--------------------------------------------------------------------------------

-- | The transpose of an optic: the optic families quantify the *profunctor*
-- | (`Lens s t a b = forall p. Strong p => Optic p s t a b`) to gain
-- | access to the data; fix the profunctor and quantify the *data* instead
-- | and you gain access to the profunctor — a shape-preserving decoration,
-- | which by parametricity cannot read or produce a value flowing through
-- | it. The data is quantified over **rows**
-- | only (`RowShaped`: a record or a variant), the types every component
-- | of a vocabulary is typed at; a leaf built at a `String` is decorated
-- | before it meets its label, with a `Decoration`, which a vocabulary
-- | exports only for what the host attaches to what it builds (`PUI.Web`'s
-- | attributes and classes), never as an ocular. It is the endomorphism monoid of
-- | `p` (`identity` and `<<<`), so every ocular commutes with the `dimap`-only
-- | adopters for free. Sliding past the **merges** is the extra law, and
-- | the admission test for anything called an ocular, one equation at
-- | each shape's merge, for every operand `v` that builds nothing:
-- |
-- | ```
-- | ocular (merge w v) = merge (ocular w) v
-- | ```
-- |
-- | On the diagonals `v = identity`, the residual operand, makes it the
-- | strength law (`ocular (first w) = first (ocular w)`, `left` likewise),
-- | which is why an ocular slides freely past `focusField @l`. At `]{`
-- | `identity` under a map is such a `v` (a `]{` component that builds
-- | nothing); at `}[` so is `identity` read at the shape, passing a changed
-- | field as its case, and an interaction of `PUI`'s that builds nothing
-- | (`ticks`). An `Ocular` owes all four equations; a wrapper typed at
-- | one shape only, a container restricted to one shape, owes the one at its shape.
-- | They hold for everything that merely
-- | wraps host nodes; a decoration that observes the flow — counts,
-- | buffers, replays or withholds it — breaks them, since inside the merge
-- | it sees what a gate withholds and outside what `v` emits, and needs a
-- | stated protocol instead (`variantToVariantLeaf`'s, say). Both halves
-- | are tested in test/Main.purs.
type Ocular :: (Type -> Type -> Type) -> Type
type Ocular p = forall a b. RowShaped a => RowShaped b => p a b -> p a b

-- | The two shapes of a row, a record and a variant, and
-- | nothing else, so an ocular is shape-preserving over rows only. A
-- | keyed collection's container is typed over `Collected` instead, its
-- | items wrapped one by one by an `Ocular`.
class RowShaped :: Type -> Constraint
class RowShaped a

instance RowShaped (Record r)
else instance RowShaped (Variant r)
else instance Fail (Text "An ocular wraps a component typed at rows: a Record or a Variant on each side") => RowShaped a

-- | A row, or an array of rows: what a container of a collection wraps
-- | (the array the collection words give, `w # acted @k`, its items
-- | rows). The array is the rows closed under `μ`, not a fifth shape, so
-- | only the words that hold a collection are typed over it.
class Collected :: Type -> Constraint
class Collected a

instance Collected (Record r)
else instance Collected (Variant r)
else instance RowShaped a => Collected (Array a)
else instance Fail (Text "A collection's container wraps a component typed at rows or at an array of rows") => Collected a

-- | What an ocular is built from: a shape-preserving decoration at any
-- | types, a leaf's `String` included. A vocabulary builds its leaves
-- | with these, and exports them only for what the host attaches to what
-- | it builds (`PUI.Web`'s attributes and classes), never as oculars.
type Decoration :: (Type -> Type -> Type) -> Type
type Decoration p = forall a b. p a b -> p a b

-- | A component with **nothing in it** but what an ocular builds: the
-- | ocular applied to `identity`. Reads nothing, changes nothing: like
-- | every static it is `identity` at its row, so it stands in a
-- | `Semigroupoid.do` block beside the vocabularies' other statics.
static :: forall p r. Category p => Ocular p -> p { | r } { | r }
static o = o identity

--------------------------------------------------------------------------------
-- Panes
--------------------------------------------------------------------------------

-- | What a host `m` contributes to `PUI m`'s keyed collection: how to
-- | **instantiate** one item component at runtime and how to **place** it —
-- | detach a leaver, restack survivors into the current key order. The keyed
-- | reconciler and both emission modes are generic in `m` above this, so
-- | `Acting (PUI m)` holds for every `m` with `Hosting m`: an `m` with host
-- | nodes supplies their placement, while `Effect` (below) is placement-free
-- | — `PUI Effect`, which the value-level law tests run on.
class MonadEffect m <= Hosting m node | m -> node where
  hosting :: forall a b. PUI m a b -> m (Hooks a b node)
  -- | Build a pane's content parked, in a scope of its own that starts
  -- | suspended, and hand back how to attach and park it: `ensureAttached`
  -- | places it and resumes its scope, `ensureDetached` takes it away and
  -- | suspends the scope. Both are idempotent. The panes (`inCase`,
  -- | `provided`) are this and nothing else of the host.
  attachable :: forall r. m r -> m { result :: r, ensureAttached :: Effect Unit, ensureDetached :: Effect Unit }

type Hooks a b node =
  { instantiate :: Effect { register :: Registration a b, node :: node, cancel :: Effect Unit }
  , detach :: node -> Effect Unit
  , restack :: Array node -> Effect Unit
  }

-- | Placement-free: an item is just its registration, built in
-- | a scope of its own under the ambient one, cancelled when it leaves.
instance Hosting Effect Unit where
  hosting (PUI w) = pure
    { instantiate: do
        outer <- scope
        child <- newScope (Just outer) Active
        register <- inScope child w
        pure { register, node: unit, cancel: cancelScope child }
    , detach: \_ -> pure unit
    , restack: \_ -> pure unit
    }
  attachable build = do
    outer <- scope
    child <- newScope (Just outer) Suspended
    result <- inScope child build
    pure { result, ensureAttached: resumeScope child, ensureDetached: suspendScope child }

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
  :: forall @l m node v r a b
   . Hosting m node => IsSymbol l => Cons l a b v
  => ({ | r } -> [ | v ]) -> PUI m { | r } { | r } -> PUI m { | r } { | r }
inCase f (PUI content) = PUI do
  { result: reg, ensureAttached, ensureDetached } <- attachable content
  pure \prop -> do
    editor <- reg prop
    pure \row -> case prj (Proxy @l) (f row) of
      -- `identity` speaks only for the absent content: attached, the
      -- content's own answer is the emission (one feed, one emission)
      Nothing -> ensureDetached *> prop row
      -- attach before feeding, as `provided` does
      Just _ -> ensureAttached *> editor row

-- | Content **awaited**: built parked and attached at its first feed, for
-- | good — the pane with no case to name, for content with nothing to do
-- | until its row arrives: `looped` an opening action primes (`( … ) #
-- | looped # awaited`). Fed, it is the content: every feed passes to it
-- | and whatever it emits leaves. Until then nothing of it is attached
-- | and its scope is suspended, so it is silent as a detached pane is.
awaited :: forall m node a b. Hosting m node => PUI m a b -> PUI m a b
awaited (PUI content) = PUI do
  { result: reg, ensureAttached } <- attachable content
  pure \prop -> reg prop <#> \leg a -> ensureAttached *> leg a

-- | `inCase` over a variant the state stores: the content exists in case
-- | `c` of field `l`, both named by label (`# inCaseAt @c @l`).
inCaseAt
  :: forall @c @l m node r a v b1 b2
   . Hosting m node => IsSymbol c => IsSymbol l => Cons c a b1 v => Cons l [ | v ] b2 r
  => PUI m { | r } { | r } -> PUI m { | r } { | r }
inCaseAt = inCase @c (Record.get (Proxy @l))

-- | `provided`, the pane over an interaction: the content is attached and
-- | fed the row while the function `provided` takes yields case `l`,
-- | detached on every other case (`e #
-- | provided @l f`). The content is an interaction (`}[`), and that is what
-- | makes the pane lawful: a variant output is owed nothing, and a
-- | vocabulary's interaction arms, emitting nothing on a feed, so a
-- | detached one emitting nothing is the same answer — an interaction
-- | removed by `provided` *is* silent. For a gesture source that is the host's doing (a parked
-- | node gets no gestures); for a `ticks` or an `action` inside, whose
-- | emissions have no cause in a feed, it is the pane's **scope**:
-- | the content is built in a scope the pane suspends while detached, so
-- | a tick skips its beat and an outcome that settles meanwhile is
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
provided :: forall @l m node v r a b o. Hosting m node => IsSymbol l => Cons l a b v => ({ | r } -> [ | v ]) -> PUI m { | r } o -> PUI m { | r } o
provided f (PUI content) = PUI do
  { result: reg, ensureAttached, ensureDetached } <- attachable content
  pure \prop -> reg prop <#> \leg fed -> case prj (Proxy @l) (f fed) of
    Nothing -> ensureDetached $> pure unit
    -- attach before feeding: a component that measures its host node on
    -- a feed needs it attached first, or it measures a detached node
    Just _ -> ensureAttached *> leg fed

-- | `provided` over a variant the state stores: the interaction exists in case
-- | `c` of field `l`, both named by label (`# providedAt @c @l`).
providedAt :: forall @c @l m node r a v o b1 b2. Hosting m node => IsSymbol c => IsSymbol l => Cons c a b1 v => Cons l [ | v ] b2 r => PUI m { | r } o -> PUI m { | r } o
providedAt = provided @c (Record.get (Proxy @l))

--------------------------------------------------------------------------------
-- Collections
--------------------------------------------------------------------------------

-- The keyed square on PUI (classes in Data.Profunctor.Keyed.{Acting,
-- Dispatching, Gathering, Accumulating} — the pure algebra; instances live with
-- `PUI`, like the merge instances above).
--
-- Four classes, one per shape, share one instance discipline: the item
-- is a row and rows carry their identity, so every member is
-- keyed by a **materialized identity field** `@l` of the row — a ×-input
-- is the whole array, identity read off each row; a +-input is one item
-- at a time, identity read off that row. Each class has the same three
-- forms: bare over the item's row, `…Of @l proj` over a projection,
-- and `…At @l @t` over a stored array (× input) or `…On @l @c` over a
-- case (+ input).
--
--   class / bare       | input              | item         | output           | primed by        | emits                  | nullary case
--   -------------------|--------------------|--------------|------------------|------------------|------------------------|--------------
--   Acting / acted     | Array {l::k|r} (×) | p {l::k|ra}  | Array {l::k|rb}  | item             | whole array, once      | emits []
--                      |                    |   {l::k|rb}  |              (×) | emissions (gate) | every item spoke;      |
--                      |                    |              |                  |                  | retain-last after      |
--   actedOf            | a (×), proj to     | p {l::k|r}   | a            (×) | item answers     | the fed value, once    | passes it
--     (first . acted)  |   the array        |   {l::k|r}   |                  | (acted's gate)   | the items answered     |
--   Gathering /        | Array {l::k|r} (×) | p {l::k|r}   | [|v]         (+) | — (nothing kept) | each emission, as it   | silent
--     gathered         |                    |   [|v]       |                  |                  | happens                |
--   Dispatching /      | {l::k|r}       (+) | p {l::k|ra}  | {l::k|rb}    (+) | — (nothing kept) | the fed item's         | unknown key =
--     dispatched       |                    |   {l::k|rb}  |                  |                  | emissions, key re-set  | new item
--   Accumulating /     | {l::k|ra}      (+) | p {l::k|ra}  | Array {l::k|rb}  | item             | whole array, once      | grows per new
--     accumulated      |                    |   {l::k|rb}  |              (×) | emissions (gate) | every key spoke        | key; none before
--
-- Which member: everything at once (a projection of the state) → ×-input;
-- one item at a time (a stream, a tick, a push) → +-input. Then an
-- individual emission → gathered/dispatched; the aggregate as a joint
-- decision → acted; the aggregate as running state of a stream →
-- accumulated; a collection that passes its row on → actedOf. The
-- +-members never detach or restack: the absence of a key is no signal,
-- so removal and ordering are a ×-member's upstream. In the
-- product-output members `PUI` re-sets the key on every emission
-- from the input row, so identity is unforgeable (guardrails L9).

-- | Keyed, retaining collection on any `PUI m` with `Hosting m` (laws in
-- | `Data.Profunctor.Keyed.Acting`'s header; the vocabulary form is `acted @l`).
instance Hosting m node => Acting (PUI m) where
  acting w = PUI do
    hooks <- hosting w
    pure $ actedWith hooks

-- | One item per key on any `PUI m` with `Hosting m` (laws in
-- | `Data.Profunctor.Keyed.Dispatching`'s header; the vocabulary forms are
-- | `dispatched @l`, `dispatchedOf @l proj`, `dispatchedOn @l @c`).
instance Hosting m node => Dispatching (PUI m) where
  dispatching w = PUI do
    hooks <- hosting w
    pure $ dispatchedWith hooks

-- | The emitting collection on any `PUI m` with `Hosting m` (laws in
-- | `Data.Profunctor.Keyed.Gathering`'s header; the vocabulary forms are
-- | `gathered @l`, `gatheredOf @l proj`, `gatheredAt @l @t`).
instance Hosting m node => Gathering (PUI m) where
  gathering w = PUI do
    hooks <- hosting w
    pure $ collapsedWith hooks

-- | The keyed Mealy on any `PUI m` with `Hosting m` (laws in
-- | `Data.Profunctor.Keyed.Accumulating`'s header; the vocabulary forms are
-- | `accumulated @l`, `accumulatedOf @l proj`, `accumulatedOn @l @c`).
instance Hosting m node => Accumulating (PUI m) where
  accumulating w = PUI do
    hooks <- hosting w
    pure $ accumulatedWith hooks

-- | `NestedCases p r vl w`: `w` holds each case of the row list `vl`, its
-- | payload `a` become the row `r` with `a` under field `p`. Decided by
-- | the cases alone.
class NestedCases :: Symbol -> Row Type -> RL.RowList Type -> Row Type -> Constraint
class NestedCases p r vl w | p r vl -> w

instance NestedCases p r RL.Nil ()

instance
  ( NestedCases p r tl w0
  , Cons p a r pr
  , Cons l { | pr } w0 w
  ) =>
  NestedCases p r (RL.Cons l a tl) w

-- | Every case of a source leaving as **the row the source was last fed,
-- | its own payload under field `p`** — the record merge with `identity`,
-- | as `joined`, the payload written into the row rather than set beside
-- | it. The relation of `v` to `w` is the caller's signature to state
-- | (`NestedCases`, or its one case written out). Plumbing.
nesting :: forall @p m r v w. Applicative m => IsSymbol p => PUI m { | r } [ | v ] -> PUI m { | r } [ | w ]
nesting src = rmap (\o -> nest o.fed o.emitted) $ recordToRecord
  (toField @"emitted" src)
  (toField @"fed" identity)
  where
  nest :: { | r } -> [ | v ] -> [ | w ]
  nest r e = case (unsafeCoerce e :: VariantRep _) of
    VariantRep case' -> unsafeCoerce (VariantRep { type: case'.type, value: unsafeSet (reflectSymbol (Proxy @p)) case'.value r })

-- | The **emitting collection** over a projection of the row, keyed by
-- | field `k` of its items: what an item asks leaves as the same
-- | case, carrying the row the collection was fed with the item's
-- | own payload under field `p` (`w # gatheredOf @"id" @"item" items`: a
-- | case `l` that `w` emits with its own row leaves as `[ l :: { item ::
-- | { | e } | r } ]`). An item is fed its own row and asks with it;
-- | the collection is where the row the whole collection was fed joins
-- | it, so a transaction reads the item and answers with the whole row.
-- | Nested collections nest.
gatheredOf
  :: forall @k @p m node r e key b v vl w
   . Hosting m node
  => IsSymbol k
  => IsSymbol p
  => Cons k key b e
  => RowToList v vl
  => NestedCases p r vl w
  => ({ | r } -> Array { | e })
  -> PUI m { | e } [ | v ]
  -> PUI m { | r } [ | w ]
gatheredOf f w = nesting @p (Keyed.gatheredOf @k f w)

-- | `gatheredOf` over an array the row stores: keyed by field `k` of each
-- | item, the array field `t` of the fed row, the item's payload
-- | under field `p` (`# gatheredAt @"key" @"cells" @"cell"`).
gatheredAt
  :: forall @k @t @p m node r e key b b1 v vl w
   . Hosting m node
  => IsSymbol k
  => IsSymbol t
  => IsSymbol p
  => Cons k key b e
  => Cons t (Array { | e }) b1 r
  => RowToList v vl
  => NestedCases p r vl w
  => PUI m { | e } [ | v ]
  -> PUI m { | r } [ | w ]
gatheredAt = gatheredOf @k @p (Record.get (Proxy @t))

-- | The **picking collection** the vocabularies build their picking leaves
-- | on: one item component per item of the projection, keyed by
-- | field `k`, its case `occurred` leaving as case `l` carrying the
-- | row the collection was fed with the picked item under field `p` —
-- | `gatheredOf @k @p f` over the item's emitted cases. Plumbing.
pickedOf
  :: forall @l @k @p m node r e pr key b v
   . Hosting m node
  => IsSymbol l
  => IsSymbol k
  => IsSymbol p
  => Cons k key b e
  => Cons p { | e } r pr
  => Cons l { | pr } () v
  => ({ | r } -> Array { | e })
  -> PUI m { | e } [ occurred :: {} ]
  -> PUI m { | r } [ | v ]
pickedOf f row = rmap (on (Proxy @"picked") (inj (Proxy @l)) case_) picked
  where
  picked :: PUI m { | r } [ picked :: { | pr } ]
  picked = nesting @p (Keyed.gatheredOf @k f (replayed @"picked" identity row :: PUI m { | e } [ picked :: { | e } ]))

-- | The **editing collection** — `gatheredOf` over `}{` items: the
-- | same keyed and retaining reconciliation over items that are `}{`
-- | components, an edit of an item leaving as case `l` carrying the
-- | row the collection was fed with the edited item under field `p`,
-- | while an item's answer to the collection's own feed — every `}{`
-- | leaf echoes what it is fed — emits no case and is dropped inside
-- | that feed (`unanswering`). It is the collection for a projection that
-- | joins or reshapes its rows, which has no canonical way back —
-- | `w # editsOf @l @k @p f`, the transaction writing the edit back by key; a
-- | projection that only selects rows of a stored array has one, and is
-- | edited in place (`actedWithin`), and a stored array's `}{` items
-- | are `acted`. **Derived**: `gatheredOf @k proj` over the item under
-- | `unanswering`, its emission injected as case `l`; closed to that case,
-- | like every interaction. `unanswering`'s precondition is its own: the
-- | item answers **within its feed**, so an item under `debounced`
-- | is outside it.
editsOf
  :: forall @l @k @p r e m node key b pr v
   . Hosting m node
  => IsSymbol l
  => IsSymbol k
  => IsSymbol p
  => Cons k key b e
  => Cons p { | e } r pr
  => Cons l { | pr } () v
  => ({ | r } -> Array { | e })
  -> PUI m { | e } { | e }
  -> PUI m { | r } [ | v ]
editsOf f editor = nesting @p (Keyed.gatheredOf @k f (edits @"edited" editor)) # rmap relabel
  where
  relabel :: [ edited :: { | pr } ] -> [ | v ]
  relabel = on (Proxy @"edited") (inj (Proxy @l)) case_

-- The dispatch mode: one item per key, fed on its key, its emissions
-- forwarded as they come; nothing is ever detached.
dispatchedWith :: forall k a b node. Ord k => Hooks a b node -> Registration (Tuple k a) (Tuple k b)
dispatchedWith hooks prop = do
  indexRef <- Ref.new Map.empty
  orderRef <- Ref.new []
  let onEmit k b = prop (Tuple k b)
  pure \(Tuple k a) -> do
    e <- ensureInstance hooks onEmit indexRef orderRef k
    e.feed a

-- The accumulate mode: the keyed vector over the keys seen so far, in
-- first-appearance order, each item's last emission kept. A feed is
-- one step: it enrols its key if new, feeds the one item, and
-- emits the whole vector at its end once every key's item has
-- spoken; between feeds an item's emission takes its slot and the
-- whole is emitted again, retain-last. The key is enrolled before its
-- item is built, so an item speaking at registration finds its
-- slot.
accumulatedWith :: forall k a b node. Ord k => Hooks a b node -> Registration (Tuple k a) (Array (Tuple k b))
accumulatedWith hooks prop = do
  keysRef <- Ref.new []
  knownRef <- Ref.new Map.empty
  depthRef <- Ref.new 0
  indexRef <- Ref.new Map.empty
  orderRef <- Ref.new []
  let
    emitRow = do
      keys <- Ref.read keysRef
      known <- Ref.read knownRef
      case traverse (\k -> Tuple k <$> Map.lookup k known) keys of
        Just vector -> prop vector
        Nothing -> tr "accumulated: vector withheld (elements not heard from yet)" (Array.filter (not <<< (_ `Map.member` known)) keys) $> pure unit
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
    e <- ensureInstance hooks onEmit indexRef orderRef k
    fed <- e.feed a
    depth <- Ref.modify (_ - 1) depthRef
    if depth > 0 then pure fed else (fed <> _) <$> emitRow

-- Look up the item for a runtime case, instantiating it on first
-- appearance and wiring its emissions through `onEmit` over its own key.
-- The +-input members never detach or restack: the absence of a key is
-- no signal, and node order is first-appearance order (kept in the order
-- array; the Map is the O(log n) index for the per-case feed path).
ensureInstance
  :: forall k a b node
   . Ord k
  => Hooks a b node
  -> (k -> Emit b)
  -> Ref.Ref (Map.Map k (ActingEntry k a node))
  -> Ref.Ref (Array (ActingEntry k a node))
  -> k
  -> Effect (ActingEntry k a node)
ensureInstance hooks onEmit indexRef orderRef k = do
  index <- Ref.read indexRef
  case Map.lookup k index of
    Just e -> pure e
    Nothing -> do
      e <- instantiated hooks onEmit k
      Ref.write (Map.insert k e index) indexRef
      Ref.modify_ (_ <> [ e ]) orderRef
      pure e

-- The shared keyed reconciler: one entry per key, holding the item's
-- feed leg and its host node. Both emission modes are wired through `onEmit` at build time.
-- `Ord k` is an indexing requirement (the reconciler keeps a `Map` for
-- O(log n) lookups); identity semantics remain equality — keys must be
-- unique, and identity is never read back from what the host holds.
type ActingEntry k a node =
  { key :: k
  , feed :: Feed a
  , node :: node
  , cancel :: Effect Unit
  }

-- Reconcile the entry vector against a fed array: survivors re-fed in place,
-- entrants instantiated (their emissions wired to `onEmit` over their own
-- key), leavers detached and their scopes cancelled, nodes restacked only
-- when the key sequence changed. The busy guard stops an item's echo from double-building
-- mid-reconcile.
reconcileKeyed
  :: forall k a b node
   . Ord k
  => Hooks a b node
  -> (k -> Emit b)
  -> Ref.Ref Boolean
  -> Ref.Ref (Array (ActingEntry k a node))
  -> Array (Tuple k a)
  -> Step
reconcileKeyed hooks onEmit busyRef entriesRef items =
  actingGuarded busyRef do
    Ref.write true busyRef
    old <- Ref.read entriesRef
    let oldByKey = Map.fromFoldable (map (\e -> Tuple e.key e) old)
    fed <- for items \(Tuple k a) ->
      case Map.lookup k oldByKey of
        Just e -> Tuple e <$> e.feed a
        Nothing -> instantiated hooks onEmit k >>= \e -> Tuple e <$> e.feed a
    let entries = map fst fed
    let keep = Set.fromFoldable (map _.key entries)
    for_ old \e -> unless (Set.member e.key keep) (hooks.detach e.node *> e.cancel)
    when (map _.key old /= map _.key entries) $ hooks.restack (map _.node entries)
    Ref.write entries entriesRef
    Ref.write false busyRef
    pure $ foldMap snd fed

-- An item instantiated and listened to. It is built here, apart from
-- the reconcile, so that the subscription an item keeps for life closes
-- over its own key only: written inside `reconcileKeyed` it would hold
-- that reconcile's previous entries, and through them every generation of
-- items the collection ever held.
instantiated
  :: forall k a b node
   . Hooks a b node
  -> (k -> Emit b)
  -> k
  -> Effect (ActingEntry k a node)
instantiated hooks onEmit k = do
  inst <- hooks.instantiate
  feed <- inst.register (onEmit k)
  pure { key: k, feed, node: inst.node, cancel: inst.cancel }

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
actedWith :: forall k a b node. Ord k => Hooks a b node -> Registration (Array (Tuple k a)) (Array (Tuple k b))
actedWith hooks prop = do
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
        Nothing -> tr "acted: vector withheld (elements not heard from yet)" (Array.filter (not <<< (_ `Map.member` known)) keys) $> pure unit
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
    fed <- reconcileKeyed hooks onEmit busyRef entriesRef items
    depth <- Ref.modify (_ - 1) depthRef
    if depth > 0 then pure fed else (fed <> _) <$> emitRow

-- The forward (collapsed) mode: each item's emission leaves on the shared
-- output as it happens; nothing gates.
collapsedWith :: forall k a b node. Ord k => Hooks a b node -> Registration (Array (Tuple k a)) (Tuple k b)
collapsedWith hooks prop = do
  entriesRef <- Ref.new []
  busyRef <- Ref.new false
  let onEmit k o = prop (Tuple k o)
  pure \items -> reconcileKeyed hooks onEmit busyRef entriesRef items
