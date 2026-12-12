-- | The core profunctor UI type and its combinators.
-- |
-- | **Two compositions.** `PUI` composes sequentially (`Semigroupoid.do`,
-- | emissions feeding downstream) and in parallel (the row merges, the
-- | input broadcast to every operand), and the two interact as in a
-- | duoidal category: a pipeline emulates a merge only through a stage
-- | that *duplicates* its input onward — which is what a gated display is
-- | (render *and* forward), and why a display is a pass-through stage
-- | precisely by its gate. The four shapes are the four arrows of an
-- | application's cycle, named in CLAUDE.md (*Core Type*); `looped`
-- | closes it.
-- |
-- | **The carrier contract.** A `PUI` value denotes, per instantiation, one
-- | process reached in three phases: constructed in `m`, then registered
-- | once, which hands the downstream continuation over and returns the
-- | input leg, then feeds and emissions interleaving. A feed cannot precede
-- | registration, so every instance keeps its state — a gate, a retained
-- | pair, a re-entry cell — in the registration `Effect`, allocated once per
-- | instantiation, and asks of `m` only the structure it composes with:
-- | `Functor` for one operand, `Apply` for two, `Applicative` for none.
-- | `MonadEffect m` is left to what genuinely builds in `m` — the scope a
-- | word reads (`Scoped`), the host placing collection elements
-- | (`Hosting`). The six laws — two
-- | on components, four on merges — are stated once in
-- | `Data.Profunctor.Row` ("The laws") and read per shape in the four
-- | `Data.Profunctor.Row.*` headers; nothing of them is restated here. How
-- | applications are written over this module is
-- | `.claude/skills/developing-bambik-apps/writing.md`.
-- |
-- | **The knowledge gate is written out.** Every product-shaped output
-- | — the `×→×` merge over its owned labels, the container action's
-- | gather over its element keys — keeps what each participant last said
-- | and releases once all have spoken, once per feed. Each is written in
-- | place on the core type: the values known, the depth of the feed under
-- | way and whether a release is due, in refs allocated at registration.
-- | What is kept is finite and no payload is inspected, which is what
-- | lets the merge laws be checked over every script to a bound rather
-- | than sampled (test/Exhaustive.purs).
module PUI
  ( Action
  , Ocular
  , class RowShaped
  , Decoration
  , PresentationOcular
  , CollectionOcular
  , class Collected
  , InteractionOcular
  , InterpretationOcular
  , TransitionOcular
  , PUI(..)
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
  -- carrier plumbing the vocabularies and the law tests build on, not
  -- application vocabulary: no demo writes one (`introduced` closes over
  -- `announce`, `debounced` over `seeded` and `resolveFor`)
  , announce
  , seeded
  , resolveFor
  , folding
  , recordToRecordLeaf
  , variantToVariantLeaf
  , optionLeaf
  , Slot
  , inPlace
  , placed
  , beforeFeed
  , afterFeed
  , afterEmission
  , emitsOn
  , unheard
  , besideUnheard
  , editorOver
  , displayOver
  , optionOver
  , dialogOver
  , indicatorOver
  , numeral
  , integral
  , replayed
  , source
  , reading
  , stamping
  , stampingEdits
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
  , Modal
  , confirmedOver
  , confirmedOver'
  , modalOver
  , unanswering
  , keepingEdits
  -- the vocabulary: what a view writes, with the words `Adopters` re-exports
  , action
  , load
  , fold
  , reset
  , capture
  , kept
  , captured
  , foldInto
  , stepped
  , landed
  , static
  , ticks
  , debounced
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
-- the words a view writes beside the leaves, re-exported so demos need the
-- row modules only for the `.do` merges. The one-label strengths `focusField`/`focusCase` and the adopters
-- (`atField`/`atCase`, `toField`) are deliberately absent: every vocabulary
-- editor is `focusField @l`-lifted inside, `group @l` carries sub-model
-- nesting, and every leaf narrows its input and output itself, so a view
-- places nothing at a row (guardrails L3).
import Data.Profunctor.Row (class OwnedRecordOutputs, joined, settled, type (+)) as Adopters
import Data.Profunctor.Keyed.Acting (acted, actedAt, actedOf, actedWithin) as Adopters
import Data.Profunctor.Keyed.Accumulating (accumulated, accumulatedOf, accumulatedOn) as Adopters
import Data.Profunctor.Keyed.Dispatching (dispatched, dispatchedOf, dispatchedOn) as Adopters
import Data.Profunctor.Keyed.Gathering (gathered, gatheredAt, gatheredOf) as Adopters
import Data.Profunctor.Coresolving (class Coresolving, coresolve)
import Data.Profunctor.Resolving (class Resolving)
import Data.Profunctor.Row (class OwnedRecordOutputs, class OwnedVariantInputs, class RecordToRecord, class RecordToVariant, class RowLabels, class VariantToRecord, class VariantToVariant, atCase, exactRow, focusCase, ownedCases, recordToRecord, rowLabels, toCase, toField, unshown, variantToVariant)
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
import Prim.Row (class Cons)
import Prim.RowList (class RowToList)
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
-- The carrier
--------------------------------------------------------------------------------

-- | Built in `m`, then **registered**: handed the downstream continuation,
-- | registration returns the input leg. A feed therefore cannot precede
-- | registration, and a stage that only forwards needs no state: the
-- | continuation is in scope where the input leg is made.
-- |
-- | Each leg answers with what its step left running: a feed or an
-- | emission is one synchronous step, as the laws read it, and the `Aff`
-- | it returns completes when the runs it started are over — the `Aff` of
-- | an `action`, and whatever that run's outcome started in turn. A step
-- | that started nothing returns `pure unit`, complete as it is launched;
-- | steps side by side are over when both are (`<>`).
newtype PUI m i o = PUI (m ((o -> Effect (Aff Unit)) -> Effect (i -> Effect (Aff Unit))))

-- The leaf protocol, as functions, one per shape a leaf answers in: every
-- leaf of every vocabulary is one of these over its own element
-- (an emitter is `eventLeaf`, a derivation), so the echo a gate depends
-- on, the busy guard around a programmatic write and the one-registration
-- listener are written once here.

-- | The **`×→×` leaf** — an editor, and a display, which is
-- | an editor the user never changes (`held` false, `reports` registering
-- | nothing, `read` `pure`): `show` writes each fed value to the
-- | element unless `held` says the user is in it (the focus guard — a model
-- | update never clobbers a field being typed in); every feed is **echoed**
-- | whether written or not, so the lifted stage releases the row and an
-- | enclosing gate opens; `reports` registers the platform event that
-- | means the user changed the value, and `read` reads that value off the
-- | element given the row last fed (a slider reads its position into the
-- | quantity it was shown). A report while a write is in progress is the
-- | write's own echo and is dropped, and a report before any feed has
-- | nothing to complete and is dropped too.
recordToRecordLeaf
  :: forall a
   . { show :: a -> Effect Unit
     , held :: Effect Boolean
     , reports :: Effect Unit -> Effect Unit
     , read :: a -> Effect a
     }
  -> (a -> Effect (Aff Unit))
  -> Effect (a -> Effect (Aff Unit))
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

-- | The **`+→+` leaf**, a dialog: the leaf is `a → a`, a
-- | case's payload, lifted by `focusCase @l` into the event row as an
-- | editor's `a → a` is lifted by `focusField @l` into the model row. On a
-- | feed it `open`s and feeds the payload to its `content` — the stage the
-- | dialog shows, a display or editors — and answers **nothing**: a `+→+`
-- | leaf may wait, and a dialog waits for the user. When `reports` fires —
-- | the deciding button — it `close`s and releases the row the content
-- | last answered, once; a decision before any feed has nothing to release
-- | and is dropped, as is a second one before the next feed. When
-- | `cancels` fires — the cancel button — it `close`s and releases
-- | nothing, forgetting the row; `dismissed` fires when the platform
-- | closes it by itself (Escape, the scrim), releasing nothing.
-- | `acknowledged` drops the release (beside the wire, the case consumed)
-- | and has no cancel; `confirmed` re-emits it (`focusCase @l`). The feed's
-- | **answer** is the whole of the dialog: over when it has been decided,
-- | cancelled or dismissed and what its release started has finished, so
-- | the emitter that opened it is withheld until then. `reports` takes
-- | the decision with its answer, for a deciding button that is withheld
-- | like any emitter.
variantToVariantLeaf
  :: forall a
   . { open :: Effect Unit
     , close :: Effect Unit
     , content :: (a -> Effect (Aff Unit)) -> Effect (a -> Effect (Aff Unit))
     , reports :: Effect (Aff Unit) -> Effect Unit
     , cancels :: Effect Unit -> Effect Unit
     , dismissed :: Effect Unit -> Effect Unit
     }
  -> (a -> Effect (Aff Unit))
  -> Effect (a -> Effect (Aff Unit))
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


-- | The **option leaf** — one case `c` of a selector's field,
-- | `[ c :: {} ] → [ | o ]`: options are merged `VariantToVariant.do` under
-- | a selector group, so each is fed only when the field holds its case.
-- | Fed, it `show`s itself picked and **echoes** its case, so the group's
-- | lifted editor answers every feed (one feed, one option, one echo).
-- | When `reports` fires and `picked` says the user chose it, it emits its
-- | case; a report while its own write is in progress is that write's echo
-- | and is dropped. Exclusivity is the group's and the platform's.
optionLeaf
  :: forall @c v b o
   . IsSymbol c
  => Cons c {} () v
  => Cons c {} b o
  => { show :: Effect Unit
     , reports :: Effect Unit -> Effect Unit
     , picked :: Effect Boolean
     }
  -> ([ | o ] -> Effect (Aff Unit))
  -> Effect ([ | v ] -> Effect (Aff Unit))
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

--------------------------------------------------------------------------------
-- The leaf protocols, lifted: how a vocabulary builds
--------------------------------------------------------------------------------

-- | A component **built in place** inside a vocabulary's builder, its
-- | registration held where the vocabulary cannot call it: a builder can
-- | only place it (`placed`), hand it to a protocol (`dialogOver`'s
-- | content) or pass it through the law-keeping transformers below. A
-- | vocabulary that holds no constructor holds no leg, so every feed it
-- | builds over reaches the component whole, once, and every emission
-- | leaves once — the component laws of what it wraps are kept by
-- | construction, not by review.
newtype Slot i o = Slot ((o -> Effect (Aff Unit)) -> Effect (i -> Effect (Aff Unit)))

-- | Build `w` here, in the builder's place.
inPlace :: forall m i o. Functor m => PUI m i o -> m (Slot i o)
inPlace (PUI w) = Slot <$> w

-- | The component a builder made of its slot: everything else the builder
-- | did is chrome around it. `placed (inPlace w) = w`.
placed :: forall m i o. Functor m => m (Slot i o) -> PUI m i o
placed build = PUI (build <#> \(Slot reg) -> reg)

-- | A host effect before each feed reaches the slot — a container cleared
-- | before its options show the fed case. The feed and its answer pass
-- | unchanged.
beforeFeed :: forall i o. (i -> Effect Unit) -> Slot i o -> Slot i o
beforeFeed f (Slot reg) = Slot \prop -> reg prop <#> \leg i -> f i *> leg i

-- | A host effect after each feed has reached the slot — a list re-laid out
-- | once its rows are. The feed and its answer pass unchanged.
afterFeed :: forall i o. (i -> Effect Unit) -> Slot i o -> Slot i o
afterFeed f (Slot reg) = Slot \prop -> reg prop <#> \leg i -> leg i <* f i

-- | A host effect after each emission of the slot has left — a stepper's
-- | caption re-read once a dot is picked. The emission and its answer pass
-- | unchanged.
afterEmission :: forall i o. (o -> Effect Unit) -> Slot i o -> Slot i o
afterEmission f (Slot reg) = Slot \prop -> reg \o -> prop o <* f o

-- | More occurrences the slot emits, from sources outside its feeds: `sources`
-- | is handed the emitter once, at registration, and wires it to what the
-- | platform reports — an optional selector's empty option picked, a click
-- | on the drawing, a cue. Each emission's answer is returned to the
-- | source, so a gesture is withheld while what it started runs. Nothing
-- | the slot is fed fires a source.
emitsOn :: forall i o. ((o -> Effect (Aff Unit)) -> Effect Unit) -> Slot i o -> Slot i o
emitsOn sources (Slot reg) = Slot \prop -> do
  leg <- reg prop
  sources prop
  pure leg

-- | The slot with its emissions unheard: content whose echoes have no row
-- | to land in — a display inside a gesture's host, a status face's copy.
unheard :: forall i o x. Slot i o -> Slot i x
unheard (Slot reg) = Slot \_ -> reg \_ -> pure (pure unit)

-- | Two slots fed alike, the first's emissions leaving, the second's
-- | unheard: content beside a navigation that speaks for both.
besideUnheard :: forall i o x. Slot i o -> Slot i x -> Slot i o
besideUnheard (Slot heard) (Slot beside) = Slot \prop -> do
  heardLeg <- heard prop
  besideLeg <- beside \_ -> pure (pure unit)
  pure \i -> (<>) <$> heardLeg i <*> besideLeg i

-- | The **`×→×` leaf** over the face a builder makes: `recordToRecordLeaf`.
editorOver
  :: forall m a
   . Functor m
  => m { show :: a -> Effect Unit, held :: Effect Boolean, reports :: Effect Unit -> Effect Unit, read :: a -> Effect a }
  -> PUI m a a
editorOver build = PUI (recordToRecordLeaf <$> build)

-- | A **display**: the `×→×` leaf the user never changes, its face only
-- | what it shows.
displayOver :: forall m a. Functor m => m (a -> Effect Unit) -> PUI m a a
displayOver build = editorOver $ build <#> \show -> { show, held: pure false, reports: \_ -> pure unit, read: pure }

-- | The **option leaf** over the face a builder makes: `optionLeaf`.
optionOver
  :: forall @c m v b o
   . Functor m
  => IsSymbol c
  => Cons c {} () v
  => Cons c {} b o
  => m { show :: Effect Unit, reports :: Effect Unit -> Effect Unit, picked :: Effect Boolean }
  -> PUI m [ | v ] [ | o ]
optionOver build = PUI (optionLeaf @c <$> build)

-- | The **`+→+` leaf** over the face a builder makes, its content a slot:
-- | `variantToVariantLeaf`.
dialogOver
  :: forall m a
   . Functor m
  => m
       { open :: Effect Unit
       , close :: Effect Unit
       , content :: Slot a a
       , reports :: Effect (Aff Unit) -> Effect Unit
       , cancels :: Effect Unit -> Effect Unit
       , dismissed :: Effect Unit -> Effect Unit
       }
  -> PUI m a a
dialogOver build = PUI $ build <#> \face ->
  let Slot content = face.content in variantToVariantLeaf (face { content = content })

-- | An **indicator**: fed occurrences it shows, and emitting nothing — an
-- | action slot's progress bar, fed `started` and `ended`.
indicatorOver :: forall m i o. Functor m => m (i -> Effect Unit) -> PUI m i o
indicatorOver build = PUI $ build <#> \show _ -> pure \i -> show i $> pure unit

-- | Register with the input leg in scope of the continuation: a feedback
-- | re-entering the component from its own emission. A re-entry fired
-- | during registration is held and delivered once the leg exists.
registeredSelf :: forall i o. ((o -> Effect (Aff Unit)) -> Effect (i -> Effect (Aff Unit))) -> ((i -> Effect (Aff Unit)) -> o -> Effect (Aff Unit)) -> Effect (i -> Effect (Aff Unit))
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


--------------------------------------------------------------------------------
-- Instances (the Hosting/Acting instances live with the container-action machinery below)
--------------------------------------------------------------------------------

derive instance Newtype (PUI m i o) _

instance Functor m => Profunctor (PUI m) where
  dimap pre post (PUI p) = PUI $ p <#> \reg prop -> (_ <<< pre) <$> reg (prop <<< post)

-- `PUI` has no `Strong` or `Choice` instance: what a strength does is
-- the diagonal merge beside the wire, its residual operand
-- (Data.Profunctor.Row, "Strength and merge"), written over the merge
-- where it is needed — `focusField`/`focusCase` at one label, the merge
-- with `identity` at a block, and the two below for the carrier's own
-- words.
-- The merge's refs are allocated at registration, once per
-- instantiation, which keeps every `actedOf` row on its own, and an
-- emission before any feed arrived is the merge's to withhold, so the
-- ecosystem law `lmap fst = rmap fst <<< first` would hold only as
-- primed equivalence: a pre-feed emission is dropped, not delayed (a
-- permanent prefix difference, tested as such in test/Main.purs).
besideRest :: forall m a b c. Applicative m => PUI m a b -> PUI m { focus :: a, rest :: c } { focus :: b, rest :: c }
besideRest f = recordToRecord
  (dimap _.focus { focus: _ } f)
  (dimap _.rest { rest: _ } identity)

inFocus :: forall a c. a -> Variant (focus :: a, rest :: c)
inFocus = inj (Proxy @"focus")

atRest :: forall a c. c -> Variant (focus :: a, rest :: c)
atRest = inj (Proxy @"rest")

besideRestCase :: forall m a b c. Applicative m => PUI m a b -> PUI m (Variant (focus :: a, rest :: c)) (Variant (focus :: b, rest :: c))
besideRestCase f = variantToVariant
  (dimap (on (Proxy @"focus") identity case_ :: Variant (focus :: a) -> a) inFocus f)
  (dimap (on (Proxy @"rest") identity case_ :: Variant (rest :: c) -> c) atRest identity)


-- | A text leaf read as a **number field**: `numeral @n @i leaf` edits a
-- | two-case field, case `n` holding the number and case `i` the text
-- | that is not one, so an invalid entry stays in the model — where a pane
-- | can show it and a `provided` can withhold on it — instead of in the
-- | DOM alone, where a leaf typed at a bare `Number` would leave it for
-- | the next broadcast to erase. Shown a number, the leaf renders it with
-- | `toString`, so "12." re-shows as "12" once the field is left (the
-- | focus guard keeps what is being typed); shown the invalid text, it
-- | shows it verbatim; shown any other case, nothing. The parse is strict
-- | — digits, at most one point, a leading minus — never `parseFloat`'s
-- | prefix. Plumbing: a vocabulary's number field is this over its text
-- | leaf (`filledNumberField @l @n @i`, MDC2/MDC3).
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

-- | `numeral` for a **whole number**: case `n` holds an `Int`, and text
-- | that is not one — a fraction included — stays as case `i`. Shown a
-- | number, the leaf renders it with `show`; the parse is strict — digits
-- | and a leading minus. Plumbing: a vocabulary's integer field is this
-- | over its text leaf (`filledIntegerField @l @n @i`, MDC2/MDC3).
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

-- | The **introducing form of an editor**: field `l` inserted into the
-- | row fed, from `init` of the rest, in front of the lens editor — `{ | b }
-- | → { l :: a | b }`. For a knotless form, which states each field's
-- | blank after its editor instead of in a seed (`filledTextField @"Email"
-- | # introduced @"Email" blankEmail`, signup-form), so it needs no
-- | `looped` and no `with`; a document whose logic writes into its fields
-- | keeps the lens editor in a `looped` row, where the knot re-feeds the
-- | field's current value and a reset lands as a feed of the whole row.
-- |
-- | It is two stages: `derivation @l init` merged with the wire
-- | (`recordToRecord … identity`), the pure insertion, and the editor
-- | under `keepingEdits @l`, the carrier's part: in a chain of such
-- | editors an upstream edit re-feeds every editor below it, which the
-- | insertion alone would re-show each init over the user's value.
-- | Consequences, accepted with the word (2026-10-17): a state the row
-- | does not show, an init typed at the row the editors above it have
-- | built (screen order in the view model's signatures), and no
-- | introducing editor under a pane — a pane is `{ | r } → { | r }`, so a
-- | field whose editor exists sometimes is model state.
-- |
-- | **The square of trailing words.** `introduced` takes its label, the
-- | editor's own, because the editor is open on the rest of its row; a
-- | label can be read off a closed row only, which is how its three
-- | siblings take none, and stand over any number of fields or cases:
-- | `supplied` (a source out of `{}` beside the wire, the init no function
-- | names — the source gives it), `continued` (a leaf closed on its input
-- | beside the wire, the mirror: an **exit** `[ | s ] → [ | b ]` after
-- | the leaf where `init :: { | b } → a` stands before the editor — the
-- | case leaving as one of the rest, the field computed from the rest)
-- | and `acknowledged` (the exit into `[]`, which no function need name: a
-- | stage typed at `[]` emits nothing, where an init out of `{}` is still
-- | a value somebody has to give — a record must be whole, an event may
-- | end).
introduced
  :: forall @l m a b r s sl bl
   . Applicative m
  => IsSymbol l
  => Cons l a b r
  => Cons l a () s
  => OwnedRecordOutputs s b r sl bl
  => ({ | b } -> a)
  -> PUI m { | r } { | r }
  -> PUI m { | b } { | r }
introduced init editor = recordToRecord (derivation @l init) identity >>> keepingEdits @l editor

-- | Fields **supplied**: the source it follows is fed nothing and what
-- | it releases is put beside the row — `{ | b } → { | s + b }`, every
-- | other field passing untouched. It is how a source stands
-- | **below** a line that has released a field, where the bare source,
-- | typed `{} → { l :: a }`, is a compile error: the row is kept and the
-- | fact joins it (`( label $ Semigroupoid.do staticText "Photo ";
-- | filePicked @"Photo" ) # supplied`, under the description field of
-- | incident-report). Every feed
-- | is answered with the row fed and the source's last value, and each
-- | change the platform reports leaves as the row last fed with the new
-- | value; a report before any feed is withheld (the merge's: the row
-- | is not known yet). Sources that open a flow together are merged,
-- | `RecordToRecord.do`, and such a block may stand under `supplied` as
-- | well, each source owning its field. It takes no label: the source it
-- | follows is closed on its output, so its fields are read off its row
-- | (the square, at `introduced`). It is the source fed `{}`, merged with
-- | the wire.
supplied
  :: forall m b r s sl bl
   . Applicative m
  => OwnedRecordOutputs s b r sl bl
  => PUI m {} { | s }
  -> PUI m { | b } { | r }
supplied leaf = recordToRecord (lcmap (const {}) leaf) identity

-- | An editor that **keeps the user's value of field `l`** across feeds
-- | that bring nothing new for it: a feed whose `l` equals the last fed
-- | `l` shows the value the editor last released instead, and a feed
-- | whose `l` changed shows the new one. Laws: **first feed** — shown as
-- | fed; **kept** — after an edit to `x`, a feed repeating the old `l`
-- | reaches the editor with `l = x`; **replaced** — a feed with a new `l`
-- | reaches it as fed. Structural equality, so no `Eq` is asked of the
-- | field's type. Plumbing: the state it keeps is the one `introduced`
-- | was accepted with, and no view writes it.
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

-- | The `×`-diagonal **trace** (dual of `Strong`): the `c` a UI component emits is
-- | retained and paired with its next input — feedback of **state**.
-- | Knowledge-gated like every stateful instance: inputs are withheld until a
-- | first `c` exists, so the loop needs priming — route the initial state in
-- | through the UI component's input where possible, or use `looped` for the
-- | self-feeding diagonal special case, which has no gate.
-- |
-- | The raw retraction composite `unfirst (first g)` is **dead** on this
-- | carrier: `unfirst`'s input gate waits on an emission that `first`'s own
-- | gate withholds until fed, and no outside channel breaks the circle. So
-- | the retraction law is stated (and tested) in **seeded** form, for `g`
-- | honoring the record-echo protocol (each feed answered):
-- |
-- | ```
-- | unfirst (seeded (Tuple a0 c0) >>> first g) ≈ seeded a0 >>> g
-- | ```
-- |
-- | — which is why the knot at a record junction is `looped`
-- | (the self-feeding diagonal, ungated) rather than a derivation from
-- | this class. Contrast `Cochoice` below, whose retraction holds raw:
-- | this carrier is genuinely traced over `+` and only pointed-traced
-- | over `×`.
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
        guard.blocked "Costrong.unfirst: inputs dropped for 3s — the state feedback channel was never primed (the traced UI component never emitted). Loop state through the model instead (`looped`, closed by `with`), or seed a raw `unfirst`/`colens` chain from inside (`seeded`)." []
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
        guard.blocked "Costrong.unsecond: inputs dropped for 3s — the state feedback channel was never primed (the traced UI component never emitted). Loop state through the model instead (`looped`, closed by `with`), or seed a raw chain from inside (`seeded`)." []
        tr "Costrong.unsecond: input withheld (state unprimed)" b $> pure unit
      Just a -> leg $ Tuple a b

-- | The `+`-diagonal **trace** (dual of `Choice`): a looped-branch emission
-- | re-enters the UI component as input — feedback of **control**, i.e. iteration —
-- | until an exit-branch emission passes through. The re-entry is a feed,
-- | so in `PUI` the loop is an *event* loop: it advances on the UI component's next
-- | emission (variant-output UI components do not echo, so the leaf protocol cannot
-- | provoke a synchronous spin — the no-synchronous-event-echo law is this
-- | instance's termination argument). Retraction law: `unleft (left g) = g`,
-- | holding **raw** — no seed: the one trace whose yanking needs no pointing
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

-- | The `× → +` **co-strength** (retraction of `Resolving`): a `Right c`
-- | emission is retained as the fold state and — **eagerly** — re-fed to
-- | the UI component joined with the last input (guarded), so the UI component
-- | re-renders at every fold step; a `Left b` exits. Gated like `Costrong`
-- | (a first `c` must arrive before inputs pass — `announce` an initial
-- | state to prime it). The raw composite `coresolve (resolve g)` is
-- | input-dead (each gate waits on the other), so the retraction is stated
-- | seeded — and the seeded composite IS `debounced`:
-- | `coresolve (resolve g >>> seeded (Right c0)) ≈ debounced g`.
instance Functor m => Coresolving (PUI m) where
  coresolve (PUI p) = PUI $ p <#> \reg prop -> do
    aRef <- Ref.new Nothing
    cRef <- Ref.new Nothing
    busyRef <- Ref.new false
    guard <- gateGuard
    leg <- registeredSelf reg \self -> case _ of
      Left b -> prop b
      Right c -> do
        guard.fed
        tr "Coresolving.coresolve: fold step, re-feeding" c
        Ref.write (Just c) cRef
        busy <- Ref.read busyRef
        if busy then pure (pure unit) else do
          Ref.write true busyRef
          fed <- Ref.read aRef >>= foldMap \a -> self $ Tuple a c
          Ref.write false busyRef
          pure fed
    pure \a -> do
      Ref.write (Just a) aRef
      Ref.read cRef >>= case _ of
        Nothing -> do
          guard.blocked "Coresolving.coresolve: inputs dropped for 3s — the fold state was never primed (no loop-branch emission arrived). Seed the loop branch (`seeded`, as `debounced` does); an application loop closes at its record junction instead (`looped`)." []
          tr "Coresolving.coresolve: input withheld (fold state unprimed)" a $> pure unit
        Just c -> leg $ Tuple a c

-- | The `+ → ×` **co-strength** (retraction of `Retaining`): every emission
-- | `Tuple b c` yields `b` and immediately re-enters the UI component as a
-- | `Right c` resume — a **productive unfold**/generator.
-- | The raw composite `coretain (retain g)` is output-dead (`retain`'s gate
-- | waits on a resume only emissions can trigger), so the retraction is
-- | stated seeded: `coretain (seeded (Right c0) >>> retain g) ≈ g`.
instance Functor m => Coretaining (PUI m) where
  coretain (PUI p) = PUI $ p <#> \reg prop -> do
    -- the resume re-entry is guarded: a record-output UI component echoes on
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

instance Apply m => Semigroupoid (PUI m) where
  -- downstream registers first: emissions fired during upstream's
  -- registration (announcements, seeds) must find downstream's wiring
  -- already listening — and its input leg is what upstream registers with
  compose (PUI p2) (PUI p1) = PUI ado
    reg1 <- p1
    reg2 <- p2
    in \prop -> do
      leg2 <- reg2 prop
      reg1 \x -> do
        tr "stage → stage" x
        leg2 x

-- | `identity` forwards its input straight to its output: the echo wire, and
-- | the unit of `compose`. It is also the unit of both diagonal merges at
-- | their unit object and, entered from the empty variant, of `+→×` — the
-- | unit axis of each shape header.
instance Applicative m => Category (PUI m) where
  -- registration hands the continuation over, so the wire is the
  -- continuation itself: no state, nothing per instantiation
  identity = PUI $ pure pure

-- | **Pointedness: the terminal record's one answer.** An entity (a record
-- | channel) has a known initial state; an event (a variant channel) merely
-- | occurs. The **point** `announce a :: p {} a` is how this carrier
-- | supplies that initial state: one emission of `a` at registration, then
-- | nothing — the informationless `{}` it is fed is ignored. `seeded`, the
-- | echo wire `debounced` primes its loop branch with, is derived from it
-- | through the `+→+` merge. An application's seed is not a point: `with` answers
-- | every feed, the law's right-hand side below.
-- |
-- | `{}` has exactly one value, so every feed of a `{}`-input component is
-- | a repetition of the first, and the Repetition law of a record input
-- | makes answering it once and answering it every time the same
-- | behaviour —
-- |
-- |   * **answer** — `announce a ≈ lcmap (const a) identity`: the point is
-- |     the wire's answer to the terminal record's one value (up to
-- |     stutter). On a timeless carrier that is an equality, `const`.
-- |   * **early** — a carrier with a registration moment gives the answer
-- |     at registration, before any feed arrives, and (by Repetition)
-- |     never again: feeding it `{}` changes nothing.
-- |
-- | That earliness is carrier structure, not algebra (a `Seeding` class
-- | with a `(->)` instance was dropped for it, 2026-10-14): `debounced`
-- | composes a `seeded` wire into a positional loop no feed can reach, and
-- | primes it only because the answer comes before the first input. The
-- | merge units are *not* pointed: the record gates ignore a contribution
-- | of zero fields — pointing is this word's business alone.
announce :: forall m a. Applicative m => a -> PUI m {} a
announce a = placed $ emitsOn (\emit -> void (emit a)) <$> inPlace (indicatorOver (pure \_ -> pure unit))

-- | The **seeded echo wire**: `identity`'s pass-through plus the point,
-- | derived through the `+→+` merge — the point owns one case, the wire
-- | the other, and both rejoin — so the pointed wire needs no second
-- | primitive. It is the initial-state supply a seeded
-- | value-level trace builds on: `debounced` primes its loop branch by
-- | composing one into the traced chain.
seeded :: forall m a. Applicative m => a -> PUI m a a
seeded a = dimap atRest (on (Proxy @"focus") identity (on (Proxy @"rest") identity case_)) (besideRestCase (announce a))

-- | Discharge a chain's initial obligation with its starting value: every
-- | feed is answered with the seed, `lcmap (const seed)`. Under `body`
-- | that is the one feed of `{}`, the start; under a cue it is every cue,
-- | so `windowFocused >>> ( … # looped # with seed # closed )` starts
-- | over on each focus, as a load before the knot lands again on each.
-- | Nothing is fed at registration: a chain no one feeds shows nothing.
-- | The seed is whatever the chain's first stage takes: a model row into
-- | the knot (`w # looped # with seed`, the app shape) or into a
-- | knotless flow (`# with invitation`, potluck), the seed's signature
-- | stating the row. Never `{}`: a load action standing before the knot
-- | runs on `body`'s feed with no seed written. What it is fed is not
-- | read, so it sits at any row. A pipeline's residual input row *is* its
-- | initial-state obligation, discharged by `with` down to `{}`, the one
-- | self-pointed record, which `body` demands.
with :: forall a m b r. Applicative m => a -> PUI m a b -> PUI m { | r } b
with a w = lcmap (const a) w

-- | A chain **closed**: the row it ends in is let go and nothing leaves —
-- | `with`'s mirror, the last word of an application (`# looped # with
-- | seed # closed`, the app shape; `# closed` under a knotless flow).
-- | `with` enters from `{}` with a value, the point; this exits into `[]`
-- | with none, `silent` composed after the chain, and `body` demands both
-- | ends: `PUI Web {} []`, the application with nothing left to supply
-- | and nothing left to hear. It takes a **record**: a model that leaves
-- | is state with no reader, and letting it go loses nothing, while an
-- | event that leaves is an occurrence nobody heard, so a chain ending in
-- | a variant with a case left is a type error at this word, `Variant`
-- | against `Record` — fold the cases (`# stepped`, `# landed`) or end
-- | them (`# acknowledged`). A
-- | chain already at `[]` is closed and takes no word. Laws: **silence**
-- | — whatever the chain releases, at registration or after, nothing is
-- | emitted; **transparency** — the chain is registered and fed exactly
-- | as it is without the word.
closed :: forall m a r. Applicative m => PUI m a { | r } -> PUI m a (Variant ())
closed w = w >>> silent

-- | **The knot** — the point's sibling: the point says *a beginning
-- | exists* (one registration moment), the knot says *feedback exists* (an
-- | emission can re-enter its own input), the two things a timeless
-- | carrier lacks. The `×`-diagonal **self-trace** at record rows: feed a
-- | UI component its own emissions, re-entrancy-guarded — leaf UI
-- | components echo on a feed, and the guard swallows the echoes the
-- | re-feed provokes. A primitive because no ecosystem class reaches it: on
-- | this knowledge-gated carrier `Costrong`'s `unfirst` cannot self-feed
-- | (no `c` before the first emission, no emission before the first input
-- | — the gate deadlocks). The looped value is a model row, stated by the
-- | seed's signature, not on the knot (`w # looped # with freshCount`,
-- | `freshCount :: { counted :: Int }`); it is the app's only knot, cut
-- | at the record junction where the model holds the state, an event
-- | re-entering through its fold as the step `stepped` lands — so every
-- | line of its body passes the row it is fed (guardrails L7). The variant
-- | side needs no primitive (`Cochoice`'s `unleft` holds raw) and a
-- | one-field `×`-knot would be a seeded `unfirst`; neither has a word
-- | (`Data.Profunctor.Row`, *What is deliberately not here*).
-- |
-- | Laws — the trace axioms restricted to the diagonal, stated up to
-- | observational equivalence (boundary channels; inner feeds compared up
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
-- | behavioral law (temporal, like the point's): **re-entry** — each
-- | emission of the wrapped UI component is fed back to it exactly once,
-- | before propagating; the echoes that re-feed provokes are swallowed.
-- | The re-entry guard is the Repetition law of a record input made
-- | operational, and the knot does not deadlock where positional
-- | `unfirst` does because a record input is **shared** — the loop-back
-- | and the outside are two feeders of one input row; what is not a row
-- | consequence is the cycle itself, an emission becoming a feed. The
-- | knot hides nothing and takes no seed of its own: it exposes the whole
-- | row and is primed by its first feed (`with seed`) — a looped state is
-- | a model field, never a hidden channel (a `Looping` class with this
-- | one instance was dropped, 2026-10-14).
-- |
-- | Wrapped around a record merge it supplies the sibling cross-feed the
-- | gated merge omits — every operand sees every emission re-broadcast,
-- | each gate retaining its side's last contribution. For whole-row editor
-- | stages the re-broadcast is what keeps exactness honest: each editor's
-- | `focusField @l` lift re-attaches the background it retained at its
-- | last feed, and the loop re-feeds every stage on every emission, so no
-- | editor can emit a stale sibling for longer than the turn in flight —
-- | which is why editors live inside the application's `looped`.
looped :: forall r m. Functor m => PUI m { | r } { | r } -> PUI m { | r } { | r }
looped (PUI p) = PUI $ p <#> \reg prop -> do
    busyRef <- Ref.new false
    -- `Just pending` while the body is being wired: downstream registers
    -- first (`compose`), so an emission fired during registration — a
    -- `fold`'s seed, announced from the loop's last stage — has no input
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

-- The four row merges, one instance per shape, in the order of the grid in
-- Data.Profunctor.Row ("The laws"): ×→×, ×→+, +→+, +→×. The two with a
-- record output keep what their operands last released; the other two
-- are routing.

instance Applicative m => RecordToRecord (PUI m) where
  recordToRecord p1@(PUI q1) p2@(PUI q2) = PUI ado
    reg1 <- q1
    reg2 <- q2
    in \prop -> do
      -- what each owned label last held, how deep the feed under way is
      -- nested, and which sides answered it: a feed releases at its end
      -- when every side owning a field did, so beside the wire a
      -- component is its own `first`. A side owning no
      -- field has no label here: its only possible emission is the
      -- informationless {}, so it never starves its sibling and neither
      -- opens the merge nor re-fires it — `identity @{}`, a silent display
      -- and an announcing one are indistinguishable as operands
      knownRef <- Ref.new Map.empty
      depthRef <- Ref.new 0
      answered1Ref <- Ref.new false
      answered2Ref <- Ref.new false
      guard1 <- gateGuard
      guard2 <- gateGuard
      let
        -- the whole row once every label has been heard from, never torn
        release = do
          known <- Ref.read knownRef
          case traverse (\l -> Tuple l <$> Map.lookup l known) labels of
            Just fields -> guard1.fed *> guard2.fed *> prop (assembledRow fields)
            Nothing -> mergeWithheld labels1 labels2 guard1 guard2 (Array.filter (not <<< (_ `Map.member` known)) labels) $> pure unit
        -- an operand's emission: inside a feed it waits for the feed's
        -- end, between feeds it releases at once, retain-last
        contributed answeredRef fields
          | Array.null fields = pure (pure unit)
          | otherwise = do
              Ref.modify_ (\known -> foldl (\m (Tuple l v) -> Map.insert l v m) known fields) knownRef
              depth <- Ref.read depthRef
              if depth > 0 then Ref.write true answeredRef $> pure unit else release
      leg1 <- reg1 (contributed answered1Ref <<< fieldsOf labels1 <<< exactRow)
      leg2 <- reg2 (contributed answered2Ref <<< fieldsOf labels2 <<< exactRow)
      -- broadcast in, one release out per feed its sides answered — the
      -- shape's projection and preservation laws. A feed provoked by a release only feeds:
      -- the outermost feed releases
      pure \new -> do
        Ref.modify_ (_ + 1) depthRef
        fed <- (<>) <$> leg1 (same new) <*> leg2 (same new)
        depth <- Ref.modify (_ - 1) depthRef
        if depth > 0 then pure fed
        else do
          answered1 <- Ref.read answered1Ref <* Ref.write false answered1Ref
          answered2 <- Ref.read answered2Ref <* Ref.write false answered2Ref
          if (Array.null labels1 || answered1) && (Array.null labels2 || answered2) then (fed <> _) <$> release else pure fed
    where
    labels1 = labelsOf p1
    labels2 = labelsOf p2
    labels = labels1 <> labels2

instance Applicative m => RecordToVariant (PUI m) where
  -- broadcast in, passage out — the shape's projection law. A variant
  -- output has nothing to gate and every operand is typed at the one
  -- row, so an emission leaves as it is: the merge is a bare pass-through and
  -- the one-thing-per-feed obligation falls on the operands (the answer
  -- law at ×→+, arming); hence `Applicative m`: no state here.
  recordToVariant (PUI p1) (PUI p2) = PUI ado
    reg1 <- p1
    reg2 <- p2
    in \prop -> do
      leg1 <- reg1 (prop <<< same)
      leg2 <- reg2 (prop <<< same)
      pure \new -> leg1 (same new) <> leg2 (same new)

-- dispatch in, passage out — the shape's projection law: no
-- broadcast, so nothing to step; a variant out, so nothing to gate. Hence
-- `Applicative m`: the one merge with no state at all.
instance Applicative m => VariantToVariant (PUI m) where
  variantToVariant (PUI p1) (PUI p2) = PUI ado
    reg1 <- p1
    reg2 <- p2
    in \prop -> do
      leg1 <- reg1 (prop <<< same)
      leg2 <- reg2 (prop <<< same)
      pure \v -> foldMap leg1 (contract v :: Maybe _) <> foldMap leg2 (contract v :: Maybe _)

instance Applicative m => VariantToRecord (PUI m) where
  -- dispatch in, owned fields out: a case reaches the one operand owning
  -- it, whose emission takes its fields' places; the whole row leaves once
  -- every field has been heard from, retain-last
  variantToRecord p1@(PUI q1) p2@(PUI q2) = PUI ado
    reg1 <- q1
    reg2 <- q2
    in \prop -> do
      knownRef <- Ref.new Map.empty
      let
        release = do
          known <- Ref.read knownRef
          maybe (pure (pure unit)) (prop <<< assembledRow) (traverse (\l -> Tuple l <$> Map.lookup l known) labels)
        contributed fields
          | Array.null fields = pure (pure unit)
          | otherwise = do
              Ref.modify_ (\known -> foldl (\m (Tuple l v) -> Map.insert l v m) known fields) knownRef
              release
      leg1 <- reg1 (contributed <<< fieldsOf labels1 <<< exactRow)
      leg2 <- reg2 (contributed <<< fieldsOf labels2 <<< exactRow)
      pure \v -> foldMap leg1 (contract v :: Maybe _) <> foldMap leg2 (contract v :: Maybe _)
    where
    labels1 = labelsOf p1
    labels2 = labelsOf p2
    labels = labels1 <> labels2

-- A shared side's three types are one (`SharedRecordInputs`,
-- `SharedVariantOutputs`), which an instance body cannot
-- read off the constraint: the value passes as it is.
same :: forall a b. a -> b
same = unsafeCoerce

-- | `RowList` variables are not in scope in its body).
labelsOf :: forall m a r rl. RowToList r rl => RowLabels rl => PUI m a { | r } -> Array String
labelsOf _ = rowLabels (Proxy @rl)

-- | A field's value held by the record merge: stored under its label and
-- | re-attached at release, never inspected.
data Field

assembledRow :: forall r. Array (Tuple String Field) -> { | r }
assembledRow = unsafeCoerce <<< foldl (\r (Tuple l v) -> unsafeSet l v r) {}

fieldsOf :: forall r. Array String -> { | r } -> Array (Tuple String Field)
fieldsOf labels r = labels <#> \l -> Tuple l (unsafeGet l r)

-- | A contribution the record merge withholds: traced, and the guard of
-- | the side that has spoken armed, naming the fields still waited for
-- | (handed to the sink as data, so the browser can point at their stamped
-- | host elements).
mergeWithheld
  :: Array String
  -> Array String
  -> { blocked :: String -> Array String -> Effect Unit, fed :: Effect Unit }
  -> { blocked :: String -> Array String -> Effect Unit, fed :: Effect Unit }
  -> Array String
  -> Effect Unit
mergeWithheld labels1 labels2 guard1 guard2 missing = do
  tr ("merge ×→×: contribution withheld (fields " <> renderFieldNames missing <> " not heard from yet)") missing
  armSpoken labels1 guard1
  armSpoken labels2 guard2
  where
  -- the side that spoke owns fields and none of them is missing
  armSpoken labels guard =
    when (not (Array.null labels) && not (Array.any (_ `elem` missing) labels)) $
      guard.blocked (starving (renderFieldNames labels) (renderFieldNames missing)) missing
  starving mine sibling = "×→× merge: emissions dropped for 3s — the operand producing " <> mine
    <> " keeps emitting, but the sibling fields " <> sibling
    <> " have never been heard from, so the merged record cannot complete. Prime the silent operand (`seeded`/`announce`) or check that it renders at all."

-- | The loop step, with transiency **derived from time**: the input
-- | `Tuple a c` shows `a` to the inner UI component and retains `c`. Every
-- | emission of the inner UI component loops immediately — `Right c`, the
-- | retained state escapes (withheld until a first `c` exists) — and
-- | (re)arms a quiescence timer; when the UI component stays quiet for the
-- | window, the last emission resolves: `Left b`. **Loop = still moving,
-- | Done = quiescence** — which is the definition of debouncing, so the
-- | seeded retraction reads
-- | `coresolve (resolve g >>> seeded (Right c0)) ≈ debounced g` — the tied
-- | loop IS debouncing. The window is `resolveFor`'s parameter; the
-- | instance fixes the carrier's **quiescence quantum**, 300ms — a semantic
-- | constant of this instance, not of the class (`resolveFor` re-scopes it
-- | per stage).
instance Functor m => Resolving (PUI m) where
  resolve = resolveFor { ms: 300.0 }

-- | `resolve` with an explicit quiescence window — see the `Resolving`
-- | instance. `Done` needs no state and fires (after the window) even
-- | unprimed; only the `Loop` branch is gated on a first `c`.
resolveFor :: forall m a b c. Functor m => { ms :: Number } -> PUI m a b -> PUI m (Tuple a c) (Either b c)
resolveFor millis (PUI p) = PUI $ p <#> \reg prop -> do
  cRef <- Ref.new Nothing
  mFiberRef <- Ref.new Nothing
  guard <- gateGuard
  leg <- reg \b -> do
    -- (re)arm the quiescence timer: a newer emission supersedes the
    -- pending Done, so only the last value of a burst resolves
    launchAff_ do
      mFiber <- liftEffect $ Ref.read mFiberRef
      for_ mFiber $ killFiber (error "Superseded by a newer emission")
      newFiber <- forkAff do
        delay (Milliseconds millis.ms)
        liftEffect $ void $ prop $ Left b
      liftEffect $ Ref.write (Just newFiber) mFiberRef
    -- loop immediately with the retained state
    Ref.read cRef >>= case _ of
      Nothing -> do
        guard.blocked "Resolving.resolve: loop-branch emissions dropped for 3s — no input has primed the retained state (only quiescence resolutions pass). Feed the stage a first value." []
        tr "Resolving.resolve: loop branch withheld (state unprimed)" b $> pure unit
      Just c -> prop $ Right c
  pure \(Tuple a c) -> do
    guard.fed
    Ref.write (Just c) cRef
    leg a

-- | The Mealy step: a fresh `Left a` feeds the inner UI component, a `Right c`
-- | (re)places the retained state. When the inner UI component emits `b`, the
-- | output pairs it with the retained `c` — and is **withheld until a `c`
-- | has arrived** (a `Tuple b c` with unknown `c` would be a fabrication),
-- | mirroring the knowledge-gated record merges.
instance Functor m => Retaining (PUI m) where
  retain (PUI p) = PUI $ p <#> \reg prop -> do
    cRef <- Ref.new Nothing
    guard <- gateGuard
    leg <- reg \b -> Ref.read cRef >>= case _ of
      Nothing -> do
        guard.blocked "Retaining.retain: emissions dropped for 3s — the retained state was never fed (no state-case input arrived), so the gate cannot complete a Tuple. Prime the state channel: seed the state case (`seeded`); an application loop closes at its record junction instead (`looped`)." []
        tr "Retaining.retain: emission withheld (state unprimed)" b $> pure unit
      Just c -> prop $ Tuple b c
    pure case _ of
      Left a -> leg a
      Right c -> do
        guard.fed
        Ref.write (Just c) cRef $> pure unit


--------------------------------------------------------------------------------
-- Combinators, machinery, diagnostics
--------------------------------------------------------------------------------

-- ## Scope: a subtree that is out
--
-- Every word whose emissions have no cause on the channel — a tick, an
-- effect settling — runs in a **scope**, the carrier's record of whether the
-- subtree it was built in is on the screen. A pane parks its content and
-- **suspends** its scope, so a `ticks` inside skips its beats and an
-- `action` that settles inside posts nothing: the pane law — a detached
-- emitter *is* silent — holds for emitters that originate occurrences
-- themselves, not only for those whose occurrences come from a node the
-- document no longer holds. A collection's leaver and a `dynamic` rebuild
-- **cancel** their scope: a cancelled `ticks` ends its loop and the
-- finalizers registered on the scope run (an observer disconnects). Scopes
-- nest, a child active only while every ancestor is. Retention is untouched:
-- suspension stops a subtree from speaking, not from remembering, and a
-- re-attached pane resumes where it was.

-- | Whether the subtree a scope governs is on the screen (`Active`), parked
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

-- | On the screen: this scope and every ancestor is `Active`.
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
-- | `Effect`, the probe carrier, reads an ambient one (`inScope`), the root
-- | by default, so the law tests run in an always-active scope.
class MonadEffect m <= Scoped m where
  scope :: m Scope

ambientScopeRef :: Ref.Ref Scope
ambientScopeRef = unsafePerformEffect (newScope Nothing Active >>= Ref.new)

instance Scoped Effect where
  scope = Ref.read ambientScopeRef

-- | Build on the `Effect` carrier under a scope of the test's choosing.
inScope :: forall a. Scope -> Effect a -> Effect a
inScope sc act = do
  prev <- Ref.read ambientScopeRef
  Ref.write sc ambientScopeRef
  r <- act
  Ref.write prev ambientScopeRef
  pure r

-- ## Development diagnostics
--
-- The emission trace and the knowledge-gate starvation watchdog: an instrument
-- pointed at the combinators below, not part of the algebra they state. Both
-- switches and the log sink are parameters, so this has no JavaScript of its
-- own and both are no-ops until a carrier installs a sink
-- (`PUI.Web.adoptHostDiagnostics` passes the browser console at the mount
-- entries), so a headless `spago test` over `PUI Effect` probes is silent.

-- | Whatever a trace line carries, seen opaquely: `tr` is polymorphic in the
-- | logged value but a `Ref` cannot hold a `forall`, so the value crosses to
-- | the sink as this. Declared `foreign import data`, which needs no foreign
-- | *module*.
foreign import data Logged :: Type

-- | Where diagnostics go. A carrier installs one; until then both are no-ops,
-- | so nothing prints even with the switches on. `warn` carries, beside the
-- | message, the field labels the failure is about (the starving gate's
-- | missing sibling fields; empty when the failure has no field locus) as
-- | data, so the browser sink can resolve each label through the stamp
-- | invariant (`[name=…]`/`[aria-label=…]`) and log the elements themselves.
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

-- | Turn the emission trace on or off. Off at startup; a carrier calls this
-- | with whatever its host offers (`PUI.Web` reads `window.__bambikTrace` and
-- | the `bambik-trace` local-storage key).
setTracing :: Boolean -> Effect Unit
setTracing on = Ref.write on tracingRef

-- | Turn starvation warnings on or off. Off at startup, so a carrier that
-- | never opts in — the `Effect` probe carrier the law tests run on — stays
-- | silent.
setDiagnostics :: Boolean -> Effect Unit
setDiagnostics on = Ref.write on diagnosticsRef

-- | Whether development diagnostics are on — for a carrier's own
-- | dev-only annotations (`PUI.Web.text`'s comment marker).
diagnosticsOn :: Effect Boolean
diagnosticsOn = Ref.read diagnosticsRef

-- | Dev-mode emission trace: with `setTracing true`, log every propagation
-- | decision — values flowing between pipeline stages, loop re-feeds and
-- | swallowed echoes, and (most importantly) emissions *withheld* by
-- | knowledge gates, which are otherwise invisible. Zero cost when off beyond
-- | one flag read per emission.
tr :: forall a. String -> a -> Effect Unit
tr tag a = do
  on <- Ref.read tracingRef
  when on do
    sink <- Ref.read sinkRef
    sink.trace tag (unsafeCoerce a)

-- | Report a failure through the installed sink. Unlike `tr` this is **not**
-- | gated on the trace switch — a swallowed failure is exactly what leaves a
-- | UI dead with no diagnosis — but it is still a no-op until a carrier
-- | installs a sink, so a headless `spago test` stays silent.
warn :: String -> Effect Unit
warn msg = do
  sink <- Ref.read sinkRef
  sink.warn msg []

-- | One-shot **starvation watchdog** for a knowledge gate, which otherwise
-- | withholds silently: `blocked msg labels` (called on each withheld
-- | emission or input) arms a timer on its first call; if the gate hasn't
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

-- | The **tick source**: the `×→+` leaf owning case `l`
-- | (`ticks @"Clock ticked" tickPeriod`, ticker) — every `interval`, the
-- | row it was last fed leaves as case `l`; replay is the `×→×`
-- | strength's retention. Feeds are retained, never answered; nothing ticks before
-- | the first feed. Beats are due at whole intervals from registration, so
-- | the handling of one does not delay the next. A beat in a suspended
-- | scope (a detached pane) is skipped, and a cancelled scope ends the loop. A tick that needs
-- | telling is told by the status that folds it, so the source opens with
-- | none.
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
      -- beats the page slept through are skipped, not made up for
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


-- | A **source**: a value the user gives through the platform rather than
-- | through an editor, which the app cannot seed — the file picked
-- | (`filePicked`). The host's own facts (where the device is, the time,
-- | the colour scheme) are never sources: a source owns a field of the
-- | model, and each change would turn the knot; they are read beside it
-- | (`reading`). A source owns one field, `l`, and reads nothing,
-- | so its input is `{}`: it stands at the head of a flow, and one placed
-- | after a stage that releases any field is a type error (below such a
-- | line it is `# supplied`). It is **pointed**: it announces its first
-- | value at registration (`now`), so a merge of sources is a row the gate
-- | releases at once and keeps current. Every feed is answered with the
-- | last value known (Answer at `×→×`), and each change the platform
-- | reports is an emission outside any feed — the editor whose user is the
-- | platform. A value the platform may never supply is a variant with its
-- | named cases (`filePicked`'s `picked`/`none`), never a `Maybe`, so the
-- | gate never starves on it. The watch is quiet while the scope is
-- | suspended (a detached pane) and ends when it is cancelled. Several
-- | sources are merged, `RecordToRecord.do`, each owning its field — the
-- | `×→×` merge's application shape, since every editor owns the whole
-- | row.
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

-- | A field **derived** from the row: the `×→×` producer that reads the
-- | row and owns one field, `f` of what it is fed, answering every feed —
-- | the operand of a block of derivations (`RecordToRecord.do`), each
-- | computed once per feed and released together, the row the screen
-- | re-presented in its own terms. It is what a source is with the row
-- | read instead of `{}` fed: the second operand kind of the `×→×`
-- | replace cell (guardrails L3). It is never copy: a derivation is a
-- | read several lines share, and a sentence stays a copy function at its
-- | display (L17).
derivation
  :: forall @l m a r s
   . Applicative m
  => IsSymbol l
  => Cons l a () s
  => ({ | r } -> a)
  -> PUI m { | r } { | s }
derivation f = toField @l (lcmap f identity)

-- | A view **over the row plus fields derived from it**: the block's
-- | fields are computed at each feed and put beside the row for the
-- | lines inside, which read them by label like any field, and taken off
-- | again on the way out, so nothing derived reaches the knot or the
-- | seed. The block merged with the wire in, the lines, the derived labels
-- | deleted out — refinement at `×→×` as re-presentation under the
-- | diagonal. Laws: **computed at the
-- | feed** — every feed reaches the lines with the block's fields as
-- | they are then, in one row; **the row leaves** — what the lines
-- | release, a feed answered or an edit, leaves without them. A station
-- | whose lines all read one expensive derivation reads it once
-- | (Diner's Statystyki: `# derived (derivation @"sought" soughtSales)`).
derived
  :: forall m d dl r rl v
   . Applicative m
  => OwnedRecordOutputs d r v dl rl
  => PUI m { | r } { | d }
  -> PUI m { | v } { | v }
  -> PUI m { | r } { | r }
derived block inner = rmap forget (recordToRecord block identity >>> inner)
  where
  forget :: { | v } -> { | r }
  forget v = unsafeCoerce (foldl (\row l -> unsafeDelete l row :: { | v }) v (rowLabels (Proxy @dl)))

-- | A **cue**: what starts a component from outside, `[] → {}` — never
-- | fed, emitting `{}` each time `watch` tells, a subscription with no
-- | payload. The host words are this at one occasion each (`pageReady`,
-- | `pageShown`, `windowFocused`, `sentinel` in `PUI.Web`). `watch` is started at
-- | registration and ended with the scope; a cue in a suspended scope is
-- | not passed on. Plumbing.
cue :: forall m. Scoped m => (Effect Unit -> Effect (Effect Unit)) -> PUI m (Variant ()) {}
cue watch = placed do
  sc <- scope
  let
    cued emit = do
      stop <- watch do
        active <- scopeActive sc
        when active $ void $ emit {}
      onCancel sc stop
  emitsOn cued <$> inPlace (indicatorOver (pure case_))

-- | The cue of **having begun**: one `{}` at registration and none
-- | after — the point of the terminal record entered from the empty
-- | variant, `lcmap case_ (announce {})`, so it is no primitive. It is
-- | the head every vocabulary's `body` puts before an application
-- | (`body app = mounted (begun >>> app)`). Law: **once** — exactly one
-- | `{}` reaches what follows, after it has registered and before
-- | `mounted` returns. Plumbing.
begun :: forall m. Applicative m => PUI m (Variant ()) {}
begun = lcmap case_ (announce {})

-- | A line that **reads a fact beside the model**: the stage is fed its
-- | row with `now` read under field `l`, and fed the row it was last fed
-- | again each time `follow` reports a change — the host words are this
-- | at one fact each (`timestamped`, `geolocated`, `viewport`, … in
-- | `PUI.Web`). A fact of the host is no state of the application, so it
-- | is no model field and its changes never turn the knot. Laws: **read at
-- | the feed** — every feed reaches the stage with `now` as it is then;
-- | **followed** — each change reported re-feeds the stage the row last
-- | fed, with `now` read again, quietly while the scope is suspended;
-- | **nothing leaves on a change** — what the stage passes on while a
-- | change re-feeds it is not passed on; **the row leaves** — what the
-- | stage does release, an edit, leaves without field `l`. The field must
-- | be one the row does not have: a fact written over a field of the model
-- | would be dropped with it on the way out. `follow` is started at
-- | registration and ended with the scope. Plumbing.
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

-- | An emitter whose event **carries a fact** as it leaves: `now` is read
-- | then and joins the payload of case `c` under field `l` (`timestamping`,
-- | `geolocating` in `PUI.Web`). The fold stays a function of the event
-- | and the model. `follow` runs from registration to the end of the
-- | scope and reports to no one: it keeps a fact the host only learns by
-- | watching (where the device is) current for the moment of the event.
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

-- | An editor whose **edit carries a fact** as it leaves (`timingEdits` in
-- | `PUI.Web`): field `l` of a row released outside a feed is `now` read
-- | then; an answer within a feed leaves as fed, so a turn of the knot
-- | stamps nothing. `follow` as `stamping`'s. Plumbing.
stampingEdits
  :: forall @l m a b r
   . Scoped m
  => IsSymbol l
  => Cons l a b r
  => Effect a
  -> (Effect Unit -> Effect (Effect Unit))
  -> PUI m { | r } { | r }
  -> PUI m { | r } { | r }
stampingEdits now follow (PUI inner) = PUI ado
  keptReg <- kept'
  innerReg <- inner
  in \prop -> do
    _ <- keptReg \_ -> pure (pure unit)
    feeding <- Ref.new false
    leg <- innerReg \o -> do
      answering <- Ref.read feeding
      if answering then prop o else now >>= \a -> prop (unsafeSet (reflectSymbol (Proxy @l)) a o)
    pure \i -> do
      Ref.write true feeding
      fed <- leg i
      Ref.write false feeding
      pure fed
  where
  PUI kept' = followed follow :: PUI m {} { change :: Unit }

followed :: forall m. Scoped m => (Effect Unit -> Effect (Effect Unit)) -> PUI m {} { change :: Unit }
followed follow = source @"change" (pure unit) \tell -> follow (tell unit)

-- | `joined` at the empty payload: the click source's occurrence carries
-- | nothing, so the event is dropped, `f` is read off the row last fed and
-- | the case is renamed from the source's to `l`. Replay is the `×→×`
-- | strength's retention and nothing else — the primed strength law: an occurrence
-- | before any feed is withheld, a feed never emits. With `occurrencesOn`
-- | this is how a vocabulary builds a pick that carries a field of what
-- | it showed (`listOf @l @k`, `tile @l @k`): `replayed @l (Record.get
-- | (Proxy @k)) (occurrencesOn Click content)`. Plumbing.
replayed :: forall @l m r k v. Applicative m => IsSymbol l => Cons l k () v => ({ | r } -> k) -> PUI m { | r } [ occurred :: {} ] -> PUI m { | r } [ | v ]
replayed f src = Adopters.joined @"occurred" src # rmap (on (Proxy @"occurred") (inj (Proxy @l) <<< f <<< _.model) case_)

-- | What a host tells about the user's hands on what it built, for the
-- | occurrence sources that read nothing else: a **gesture** on the element
-- | built last (`occurrencesOn`), and the **focus** of the container being
-- | built (`departures`). Each method is read at build time and hands back
-- | the registration, so the place it speaks of is fixed where the source
-- | is written. `Web` answers on the DOM; the `Effect` probe has no user
-- | and never fires.
class MonadEffect m <= Interacting m where
  -- | The element built last: register an action run on each `gesture` on
  -- | it, and show it unavailable or available again.
  gestured :: Gesture -> m { listen :: Effect Unit -> Effect Unit, withhold :: Boolean -> Effect Unit }
  -- | The container being built: move the focus inside it (unless it is
  -- | there already), and register an action run each time it leaves.
  focused :: m { focusInside :: Effect Unit, onDeparture :: Effect Unit -> Effect Unit }

-- | The gestures an occurrence source listens for.
data Gesture = Click | DoubleClick

instance Interacting Effect where
  gestured _ = pure { listen: \_ -> pure unit, withhold: \_ -> pure unit }
  focused = pure { focusInside: pure unit, onDeparture: \_ -> pure unit }

-- | The occurrence source every emitter is built from: each `gesture` on
-- | the last-built element (the content's own node) — a `Click` for every
-- | emitter, a `DoubleClick` for MDC3's `doubleClickTile` — leaves as an
-- | occurrence carrying nothing; the content is fed the row and its output
-- | written off. At the closed empty row, `occurrencesOn Click chrome ::
-- | PUI m {} [ occurred :: {} ]` is the point's dual, an occurrence out of
-- | the terminal record (`ticks` is its timer sibling). One fixed case:
-- | the business label is the vocabulary leaf's to state, and `replayed
-- | @l` relabels while it attaches the row. Law: **one emission at a time**
-- | — after a gesture the element is shown unavailable, a further gesture
-- | on it dropped, for 300 ms and for as long as what its emission
-- | started is still running (an `action`). Plumbing.
occurrencesOn :: forall m a b. Interacting m => Gesture -> PUI m a b -> PUI m a [ occurred :: {} ]
occurrencesOn gesture content = placed do
  -- the content is display-only: its echoes are unheard
  reg <- inPlace content
  occurred <- gestures gesture
  pure $ emitsOn (\emit -> occurred (emit (inj (Proxy @"occurred") {}))) (unheard reg)

-- | The gestures of the element last built, as an emitter hears them:
-- | each runs `emit` and withholds the element as `gesturing` says. For a
-- | leaf whose own button emits — a dialog's deciding button. Plumbing.
gestures :: forall m. Interacting m => Gesture -> m (Effect (Aff Unit) -> Effect Unit)
gestures gesture = gestured gesture <#> \{ listen, withhold } emit ->
  gesturing doubleClickQuantum withhold emit >>= listen

-- | What a source does on each gesture: emit, and withhold itself — the
-- | host told to show the element unavailable, every further gesture
-- | dropped — until `quantum` has passed and what the emission started is
-- | over: the `Aff` the emission returned, joined with the wait. The
-- | quantum is what makes the second click of an accidental double click
-- | no event. Plumbing.
gesturing :: Milliseconds -> (Boolean -> Effect Unit) -> Effect (Aff Unit) -> Effect (Effect Unit)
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

-- | How long after a gesture a further one on the same element is no
-- | event: the carrier's double-click quantum.
doubleClickQuantum :: Milliseconds
doubleClickQuantum = Milliseconds 300.0

-- | The **departure** source of an in-place editor's container: an
-- | occurrence each time the focus leaves the container — a click
-- | elsewhere, Tab, or Enter, which leaves the element it is pressed in —
-- | and, on every feed, the focus moved to the container's first element
-- | unless it is already inside, so an editor shown by a pane is ready to
-- | type in. Nothing leaves inside a feed. Placed after the editor in its
-- | container, it is the commit of what the editor released:
-- | `span $ input @k "text" >>> replayed @l identity departures`
-- | (`PUI.Web.HTML.inPlaceInput`). Plumbing.
departures :: forall m a. Interacting m => PUI m a [ occurred :: {} ]
departures = placed do
  container <- focused
  emitsOn (\emit -> container.onDeparture (void $ emit (inj (Proxy @"occurred") {})))
    <$> inPlace (indicatorOver (pure \_ -> container.focusInside))

-- | The click-emitter protocol over any `{}`-output element chrome: replay
-- | the row last fed on click, as case `l` (a click before any value
-- | arrived is withheld) — `replayed` over the chrome's click occurrences,
-- | the chrome placed at the row by `lcmap (const {})`, the last-built
-- | element listening. Every vocabulary's `button` family is this over
-- | its own chrome. Plumbing.
eventLeaf :: forall @l m r v. Interacting m => IsSymbol l => Cons l { | r } () v => PUI m {} {} -> PUI m { | r } [ | v ]
eventLeaf chrome = replayed @l identity (occurrencesOn Click (lcmap (const {}) chrome))

-- | A status over its vocabulary's face: the face shown case `l`'s label,
-- | adopted at case `l` and folding its payload by `f` — every
-- | vocabulary's `snackbar`/`toast`/`messageBar`/`output` is this over
-- | its own face (`snackbar = statusOver @l snackbarFace`). Plumbing.
statusOver
  :: forall @l m a v i o
   . Applicative m
  => IsSymbol l
  => Cons l a () v
  => (String -> PUI m a {})
  -> ({ event :: a, model :: i } -> o)
  -> PUI m [ | v ] (i -> o)
statusOver face f = face (reflectSymbol (Proxy @l)) # atCase @l # folding @l f

-- | A vocabulary's modal, which the dialog leaves are built over:
-- | `variantToVariantLeaf` over the catalogue's dialog, an optional
-- | title, the content stage, an optional cancel button and the deciding
-- | button, releasing the content's row once on the decision and nothing
-- | on a cancel.
type Modal m r
  = { title :: Maybe String, decide :: String, cancel :: Maybe String }
  -> PUI m { | r } { | r }
  -> PUI m { | r } { | r }

-- | The **witness rung** over a vocabulary's modal: `focusCase @l`, opened
-- | by case `l`, untitled, its confirm button captioned by the case and
-- | re-emitting it with the content's row, its Cancel consuming it, every
-- | other case passing. Every vocabulary's `confirmed` is this over its
-- | `modal` (the contract is stated at `PUI.Web.MDC2.confirmed`). Plumbing.
confirmedOver
  :: forall @l m r b v
   . Applicative m
  => IsSymbol l
  => Cons l { | r } b v
  => Modal m r
  -> PUI m { | r } { | r }
  -> PUI m [ | v ] [ | v ]
confirmedOver = confirmedOver' @l "Cancel"

-- | `confirmedOver` with its Cancel captioned `cancel` — every
-- | vocabulary's `confirmed'`. Plumbing.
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

-- | The **modal leaf** over a vocabulary's modal: the `+→+` leaf owning
-- | case `l` — opened by it, titled by it, its content shown the payload
-- | for as long as the user wants it, closed by its "OK", which releases
-- | the case again with the content's row; Escape and the scrim close it
-- | releasing nothing. The "OK" decides nothing, so, like `confirmed`'s
-- | Cancel left uncaptioned, it is chrome and takes no caption. Every vocabulary's `modal`
-- | is this over its own (the contract is stated at
-- | `PUI.Web.MDC2.modal`). Plumbing.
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

-- | A case **acknowledged**: the leaf it follows is handed its cases and
-- | they end there — `[ | s + b ] → [ | b ]`, every other case passing
-- | untouched, so what follows is typed at the cases that go on.
-- | Written after a modal, it is the dialog for the outcome the user must
-- | read and can only close — a rejection and its reason, a notice
-- | (`( modal @"Total missing" $ … ) # acknowledged` after its action,
-- | order-form): the persistent member of the status family. A `snackbar`
-- | tells its case and is gone, so it carries no copy; a message the user
-- | closes is not ephemeral, so its content may read the payload. It takes
-- | no label: the leaf it follows is closed on its input, so its cases are
-- | read off its row (the square, at `introduced`) — one modal's, or a
-- | `VariantToVariant.do` block's, each modal owning its case (`(
-- | VariantToVariant.do { modal @"Station offline" $ …; modal @"Station
-- | under maintenance" $ … } ) # acknowledged`, weather). It is the leaf
-- | with its exit into `[]` (`silent`, placed by `rmap case_`), merged
-- | with the wire.
acknowledged
  :: forall m b v s x sl bl
   . Applicative m
  => OwnedVariantInputs s b v sl bl
  => PUI m [ | s ] x
  -> PUI m [ | v ] [ | b ]
acknowledged leaf = variantToVariant (leaf >>> rmap case_ silent) identity

-- | A case **continued**: the leaf it follows is handed its cases, and
-- | what the leaf releases leaves as the case `exit` names among the
-- | cases that go on — `[ | s + b ] → [ | b ]`, every other case
-- | passing untouched. Written after a modal, it is the notice the user
-- | must read before the flow goes on as it would have: a warning that
-- | comes with a forecast, which then is the forecast; over a
-- | `VariantToVariant.do` block of modals, several such notices (`(
-- | VariantToVariant.do { modal @"Weather warning" $ …; modal @"Heat
-- | warning" $ … } ) # continued asForecast`, then `foldInto @"Forecast
-- | fetched" rememberReport`, weather). `exit` is a view model function of
-- | the leaf's cases, `asForecast :: [ "Heat warning" :: Report, "Weather
-- | warning" :: Report ] -> [ "Forecast fetched" :: Report ]`, typed at
-- | exactly the cases the stages after it handle. Closing a modal any
-- | other way than its "OK" releases nothing, so nothing goes on. It takes
-- | no label, like `acknowledged`: the leaf it follows is closed on its
-- | input (the square, at `introduced`). It is the leaf with `exit` after
-- | it, merged with the wire.
continued
  :: forall m b v s sl bl
   . Applicative m
  => OwnedVariantInputs s b v sl bl
  => ([ | s ] -> [ | b ])
  -> PUI m [ | s ] [ | s ]
  -> PUI m [ | v ] [ | b ]
continued exit leaf = variantToVariant (rmap exit leaf) identity

-- | The carrier's **silent component**: fed anything, emitting nothing —
-- | the one stage into `[]`, the variant with no case, and the point's
-- | mirror (`announce a` leaves `{}` and needs a value; this enters `[]`
-- | and needs none). `rmap case_` places it at any variant row
-- | (`acknowledged`'s exit); it is `×→+`'s unit (guardrails L5), and what
-- | `closed` composes after an application. Private: a view reaches `[]`
-- | by `closed` or `acknowledged`.
silent :: forall m a. Applicative m => PUI m a (Variant ())
silent = indicatorOver (pure \_ -> pure unit)

-- Optics

type Action s t a b = forall m. MonadEffect m => PUI m a b -> PUI m s t

-- | The transpose of an optic: the optic families quantify the *carrier*
-- | (`Lens s t a b = forall p. Strong p => Optic p s t a b`) to gain
-- | access to the data; fix the carrier and quantify the *data* instead
-- | and you gain access to the carrier — a shape-preserving decorator, a
-- | design system's chrome, which by parametricity cannot read or produce
-- | a value flowing through it. The data is quantified over **rows**
-- | only (`RowShaped`: a record or a variant), the types every component
-- | of a vocabulary is typed at; a leaf built at a `String` is decorated
-- | before it meets its label, with a `Decoration` (`el`, `cl`, `attr`),
-- | which a design system never exports. It is the endomorphism monoid of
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
-- | which is why chrome slides freely past `focusField @l`. At `+→×` the
-- | wire under a map is such a `v` (a faceless fold); at `×→+` no
-- | operand from the algebra is, since one answering a feed in its own
-- | step breaks the shape's arming, so there `v` is a faceless source of
-- | the carrier's (`ticks`). An `Ocular` owes all four equations, a
-- | shape's ocular (below) the one at its shape. They hold for everything
-- | that merely wraps nodes; a decorator that observes the flow — counts,
-- | buffers, replays or withholds it — breaks them, since inside the merge
-- | it sees what a gate withholds and outside what `v` emits, and needs a
-- | stated protocol instead (a modal, say). Both halves are tested in
-- | test/Main.purs.
type Ocular :: (Type -> Type -> Type) -> Type
type Ocular p = forall a b. RowShaped a => RowShaped b => p a b -> p a b

-- | The two carriers of a row, a record (`×`) and a variant (`+`), and
-- | nothing else, so an ocular is shape-preserving over rows only. A
-- | keyed collection is wrapped by a `CollectionOcular`, its elements
-- | one by one (`listItem`).
class RowShaped :: Type -> Constraint
class RowShaped a

instance RowShaped (Record r)
else instance RowShaped (Variant r)
else instance Fail (Text "An ocular wraps a component typed at rows: a Record or a Variant on each side") => RowShaped a

-- | An ocular that serves **one shape**, named by its arrow of the app's
-- | cycle: a container whose content has one role — a form's fields
-- | (presentation, `×→×`), a row of buttons (interaction, `×→+`), a
-- | dialog's decision (interpretation, `+→+`), a status area (transition,
-- | `+→×`). Every `Ocular` is each of them; one of these wrapped around
-- | content of another shape is a type error, and it owes the admission
-- | law at its own shape only.
type PresentationOcular :: (Type -> Type -> Type) -> Type
type PresentationOcular p = forall r s. p { | r } { | s } -> p { | r } { | s }

type InteractionOcular :: (Type -> Type -> Type) -> Type
type InteractionOcular p = forall r s. p { | r } (Variant s) -> p { | r } (Variant s)

type InterpretationOcular :: (Type -> Type -> Type) -> Type
type InterpretationOcular p = forall r s. p (Variant r) (Variant s) -> p (Variant r) (Variant s)

type TransitionOcular :: (Type -> Type -> Type) -> Type
type TransitionOcular p = forall r s. p (Variant r) { | s } -> p (Variant r) { | s }

-- | A **collection's container** — a list, a table body, an image grid —
-- | wraps rows like any ocular, and a keyed collection too: the array the
-- | collection words give (`group @"Guests" $ list $ item # acted
-- | @"name"`), its elements rows. The array is the rows closed under `μ`,
-- | not a fifth shape, so only the words that hold a collection take it.
type CollectionOcular :: (Type -> Type -> Type) -> Type
type CollectionOcular p = forall a b. Collected a => Collected b => p a b -> p a b

-- | A row, or an array of rows: what a `CollectionOcular` wraps.
class Collected :: Type -> Constraint
class Collected a

instance Collected (Record r)
else instance Collected (Variant r)
else instance RowShaped a => Collected (Array a)
else instance Fail (Text "A collection's container wraps a component typed at rows or at an array of rows") => Collected a

-- | What an ocular is built from: a shape-preserving decorator at any
-- | types, a leaf's `String` included. A design system builds its leaves
-- | with these (`el`, `cl`, `attr`) and exports only oculars.
type Decoration :: (Type -> Type -> Type) -> Type
type Decoration p = forall a b. p a b -> p a b

-- | An element with **nothing in it**: an ocular applied to the wire — a
-- | ripple, a focus ring, a decorative circle, an empty cell. Reads
-- | nothing, changes nothing: like every static it is the wire at its row,
-- | so it is a line of a `Semigroupoid.do` block beside `staticText` and
-- | `staticHTML`, the other two statics. `static (span >>> cl
-- | "mdc-button__ripple")`.
static :: forall p r. Category p => Ocular p -> p { | r } { | r }
static o = o identity

-- | An action **owns its button's case**: the `+→+` leaf of case `l`
-- | (`action @"Charge card" chargeFlaky`, payment), fed the row the button
-- | replayed, running the `Aff` on it, its outcome leaving as a case of
-- | the row `t` the `Aff`'s signature names. Like a status it narrows its
-- | input to its one case; its output is **exactly** its outcomes, so it
-- | widens nothing and the view writes no row for it: the statuses or
-- | folds after it own their cases and close `t`. It stands **after the
-- | emitters**: on the line after its button (payment), or with its
-- | outcome's statuses as one operand of the fold block (order-form).
-- |
-- | It is **opened by its progress indicator**: the slot is a `+→×`
-- | citizen of the run's two lifecycle occurrences, `started` and `ended`
-- | (`indeterminateCircularProgress # action @"Charge card" …`), and of
-- | nothing else — a status that tells an outcome is never the slot, and
-- | the types forbid it. The outcome is folded after the action by the
-- | statuses that tell it (`snackbar @"Card charged" captured`), or by
-- | `foldInto @l f` where nothing needs telling, and it lands on the model
-- | as it is when it lands, so an edit made while the `Aff` ran is kept.
-- | No application owns a "busy": the indicator shows between `started`
-- | and `ended` — of the first run out and the last one back, where runs
-- | overlap — and the button whose click fed the run is unavailable until
-- | the run is over (and for 300 ms at least, as after every click), so a
-- | second click cannot send it twice. The action a mount runs, fed `body`'s one `{}` rather
-- | than a case, is `load`.
-- |
-- | A failing action is **reported, not swallowed**: `ended` is dispatched
-- | whichever way the `Aff` ends — so a throw cannot strand the spinner —
-- | and the error reaches the diagnostics sink by name; nothing is posted
-- | onward, so a failure the user must see is an outcome case. An outcome
-- | that settles in a suspended or cancelled scope — the pane that held
-- | the action detached meanwhile — is dropped, so a detached action is
-- | silent like a detached button; the slot is still told `ended`, so a
-- | re-attached indicator is not left running.
action
  :: forall @l t a v v1 m
   . IsSymbol l
  => Cons l a () v
  => Scoped m
  => Contractable ( started :: {}, ended :: {} ) v1
  => (a -> Aff [ | t ])
  -> PUI m [ | v1 ] {}
  -> PUI m [ | v ] [ | t ]
action arr slot = atCase @l (running Concurrent arr slot)

-- | The action a **feed** runs — `×→+`, the row fed is the `Aff`'s
-- | argument and its outcome leaves as the case the `Aff` names: the
-- | **load** standing before the knot, run by `body`'s one feed of `{}`
-- | (`( indeterminateLinearProgress # load loadOrder; snackbar @"Order
-- | loaded" captured ) # landed`, order-form), its outcome the model the
-- | knot loops. Typed at exactly its outcomes; opened by its progress
-- | indicator, reported and scoped as `action` is. Law: **the latest feed
-- | wins** — a feed arriving while a run is out kills that run, so only
-- | the newest outcome leaves and an older answer never lands over it.
load
  :: forall t r v1 m
   . Scoped m
  => Contractable ( started :: {}, ended :: {} ) v1
  => ({ | r } -> Aff [ | t ])
  -> PUI m [ | v1 ] {}
  -> PUI m { | r } [ | t ]
load = running Superseding

-- The run behind `action` and `load`. The slot is told `started` when
-- the first run goes out and `ended` when the last is back, so runs that
-- overlap show one indicator for as long as any is out. `Concurrent` runs
-- each feed to its outcome; `Superseding` kills the run in flight when a
-- newer feed arrives. A feed's completion is its run's, the outcome's own
-- included, whichever way the run ends.
data Overlap = Concurrent | Superseding

running
  :: forall t a v1 m
   . Scoped m
  => Contractable ( started :: {}, ended :: {} ) v1
  => Overlap
  -> (a -> Aff [ | t ])
  -> PUI m [ | v1 ] {}
  -> PUI m a [ | t ]
running overlap run (PUI slot) = PUI do
  slotReg <- slot
  sc <- scope
  pure \prop -> do
    slotLeg <- slotReg \_ -> pure (pure unit)
    outRef <- Ref.new 0
    fiberRef <- Ref.new Nothing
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
      case overlap of
        Concurrent -> pure unit
        Superseding -> Ref.read fiberRef >>= traverse_ \fiber ->
          launchAff_ $ killFiber (error "load: superseded by a newer feed") fiber
      fiber <- launchAff do
        result <- finally (liftEffect end) (attempt (run i))
        case result of
          Left err -> liftEffect $ warn $ "action: the Aff failed and nothing was emitted — " <> message err
          Right o -> do
            on <- liftEffect $ scopeActive sc
            if on
              then join $ liftEffect $ prop o
              else liftEffect $ tr "action: outcome dropped, the scope is suspended or cancelled" o
      Ref.write (Just fiber) fiberRef
      pure $ void $ attempt $ joinFiber fiber

-- | The event path as **one line of the body** (`×→×` over `×→+ … +→×`):
-- | fed a row it passes the row on, like every other line, and an event
-- | releases the next model — the step its fold released, applied to the
-- | row the line was last fed (`( Semigroupoid.do RecordToVariant.do …;
-- | VariantToRecord.do … ) # stepped`). It is what one knot per
-- | application asks of an event path (guardrails L7): a bare `emitters
-- | >>> folds` answers no feed and would leave the knot holding the row
-- | from before an edit above it, so the path answers every feed with the
-- | row fed, and the model an event lands on is the model.
-- |
-- | **Derived**: `landed` over the path merged (`×→+`) with the wire —
-- | two sources, each owning its case, a feed and a step — the feed read
-- | as the unit step, `identity`: steps are the endomorphisms of the row,
-- | a feed changes nothing, an event applies its step.
-- |
-- | Laws: **passage** — a feed is answered with the row fed, once
-- | (`stepped silent ≈ identity`); **landing** — a step released outside a
-- | feed leaves as the step of the row last fed.
stepped :: forall m r. Applicative m => PUI m { | r } ({ | r } -> { | r }) -> PUI m { | r } { | r }
stepped path = landed $ rmap (on (Proxy @"fed") (const identity) (on (Proxy @"step") identity case_)) $ ownedCases
  (toCase @"fed" (rmap (const {}) identity) :: PUI m { | r } [ fed :: {} ])
  (toCase @"step" path :: PUI m { | r } [ step :: { | r } -> { | r } ])

-- | A step **landed** on the row its path was fed — the lens whose getter
-- | is `identity` and whose setter applies what the path releases, a
-- | step, to that row: the `×→×` merge beside the wire. Answers no
-- | feed and may change the row's type, so it is the landing of a path
-- | that stands **before** the knot and primes it: a load, landing on the
-- | `{}` that `body` feeds (`( … # load loadOrder; snackbar @"Order
-- | loaded" captured ) # landed`, order-form). Inside the knot a path is
-- | `stepped`.
landed :: forall m i o. Applicative m => PUI m i (i -> o) -> PUI m i o
landed path = dimap (\model -> { focus: model, rest: model }) (\r -> r.focus r.rest) (besideRest path)

-- | One case **folded into the model it lands on** (`+→×`): the faceless
-- | leaf owning case `l`, releasing `f` as its step — the next model is
-- | `f` of the row the event's path was last fed, `fold @"Count" increment`
-- | (counter). A loop's folds are one per event case, merged by
-- | `VariantToRecord.do`. The payload is not read: an emitter's event
-- | carries the view model the user acted upon, which is the model only
-- | until something waits — an effect, a dialog — so the fold reads the
-- | model where it lands and not the row the click replayed; an event
-- | whose payload the fold needs is `foldInto @l f`.
fold
  :: forall @l m a v i o
   . Applicative m
  => IsSymbol l
  => Cons l a () v
  => (i -> o)
  -> PUI m [ | v ] (i -> o)
fold f = folding @l (\{ model } -> f model) (unshown @l)

-- | One case **folded with its payload** into the model it lands on
-- | (`+→×`): `f` of the event's payload and the row its path was last
-- | fed, one record — `foldInto @"Person picked" pick`, `pick ::
-- | { event :: Int, model :: Catalogue } -> Catalogue` (crud). The fold of
-- | an event whose payload says what the model cannot: a list pick, a
-- | canvas click, an action's outcome.
foldInto
  :: forall @l m a v i o
   . Applicative m
  => IsSymbol l
  => Cons l a () v
  => ({ event :: a, model :: i } -> o)
  -> PUI m [ | v ] (i -> o)
foldInto f = folding @l f (unshown @l)

-- | One case folded into the record by **resetting** it to `x`
-- | (`reset @"New game" openingPosition`, tic-tac-toe): the next model is
-- | `x` whole, whatever the payload and the model it lands on. `reset @l x = fold @l (const x)`; a
-- | status resets the same way, `snackbar @"Order placed" (const
-- | usualOrder)` (espresso-bar).
reset
  :: forall @l m a v i o
   . Applicative m
  => IsSymbol l
  => Cons l a () v
  => o
  -> PUI m [ | v ] (i -> o)
reset x = fold @l (const x)

-- | One case folded into the record by **capturing** its payload as the
-- | model whole (`capture @"Password generated"`, password-generator): the case an effect
-- | returns the model under — a load, a fetch, a server's answer — where
-- | nothing needs telling. `capture @l = foldInto @l captured`; a status
-- | captures with `captured` (`snackbar @"Order loaded" captured`,
-- | order-form).
capture
  :: forall @l m v i o
   . Applicative m
  => IsSymbol l
  => Cons l o () v
  => PUI m [ | v ] (i -> o)
capture = foldInto @l captured

-- | The fold that **keeps the model** an event lands on: `kept =
-- | _.model`. For an outcome that is told and changes nothing —
-- | `snackbar @"Order submitted" kept` (order-form).
kept :: forall a i. { event :: a, model :: i } -> i
kept = _.model

-- | The fold that **captures the event** as the model whole: `captured =
-- | _.event`, `kept`'s sibling — `snackbar @"Card charged" captured`
-- | (payment).
captured :: forall a i. { event :: a, model :: i } -> a
captured = _.event

-- | The fold behind every `+→×` leaf — plumbing: a status face owning case
-- | `l` and the fold of its payload, in one leaf. The vocabularies build
-- | their statuses with it through `statusOver`, and `foldInto @l f` is it
-- | over the faceless `unshown @l`. The status is fed the **event**, never
-- | the fold's result, and what is released is the **step**: `f` of the
-- | payload and the model `stepped` lands it on.
-- |
-- | **Derived**: the wire and the status under the `×→×` merge, fed the
-- | occurrence's step and the occurrence in one two-field record — the
-- | status contributes no field and is inert to the gate, the wire answers
-- | every feed with the step, released once per feed.
folding
  :: forall @l m a v i o
   . Applicative m
  => IsSymbol l
  => Cons l a () v
  => ({ event :: a, model :: i } -> o)
  -> PUI m [ | v ] {}
  -> PUI m [ | v ] (i -> o)
folding f status = dimap (\v -> { event: v, model: on (Proxy @l) (\event model -> f { event, model }) case_ v }) _.model $ recordToRecord
  (dimap _.model { model: _ } identity :: PUI m { event :: [ | v ], model :: i -> o } { model :: i -> o })
  (lcmap _.event status :: PUI m { event :: [ | v ], model :: i -> o } {})

-- Oculars

-- | Debounce the UI component: values feed it live, and its emissions forward
-- | only after `millis` of quiescence — the last value of a burst resolves,
-- | the rest loop. Not primitive: the `Coresolving` retraction law made
-- | the body, `coresolve (resolve g >>> seeded (Right c0)) ≈ debounced g`
-- | — the one place a seeded `×`-side trace survives.
debounced :: forall m. Applicative m => { ms :: Number } -> Decoration (PUI m)
debounced millis w = coresolve (resolveFor millis w >>> seeded (Right unit))

-- The keyed square on PUI (classes in Data.Profunctor.Keyed.{Acting,
-- Dispatching, Gathering, Accumulating} — the pure algebra; instances live with the
-- carriers, like the merge instances above).
--
-- Four classes, one per shape, share one instance discipline: the element
-- is a data-model row and rows carry their identity, so every member is
-- keyed by a **materialized identity field** `@l` of the row — a ×-input
-- is the whole array, identity read off each row; a +-input is one entity
-- at a time, identity read off that row. Each class has the same three
-- forms: bare over the element's row, `…Of @l proj` over a projection,
-- and `…At @l @t` over a stored array (× input) or `…On @l @c` over a
-- case (+ input).
--
--   class / bare       | input              | element      | output           | primed by        | emits                  | nullary case
--   -------------------|--------------------|--------------|------------------|------------------|------------------------|--------------
--   Acting / acted     | Array {l::k|r} (×) | p {l::k|ra}  | Array {l::k|rb}  | element          | whole array, once      | emits []
--                      |                    |   {l::k|rb}  |              (×) | emissions (gate) | every element spoke;   |
--                      |                    |              |                  |                  | retain-last after      |
--   actedOf            | a (×), proj to     | p {l::k|r}   | a            (×) | element answers  | the fed value, once    | passes it
--     (first . acted)  |   the array        |   {l::k|r}   |                  | (acted's gate)   | the elements answered  |
--   Gathering /        | Array {l::k|r} (×) | p {l::k|r}   | [|v]         (+) | — (no slots)     | each emission, as it   | silent
--     gathered         |                    |   [|v]       |                  |                  | happens                |
--   Dispatching /      | {l::k|r}       (+) | p {l::k|ra}  | {l::k|rb}    (+) | — (no slots)     | the fed entity's       | unknown key =
--     dispatched       |                    |   {l::k|rb}  |                  |                  | emissions, key re-set  | new instance
--   Accumulating /     | {l::k|ra}      (+) | p {l::k|ra}  | Array {l::k|rb}  | element          | whole array, once      | grows per new
--     accumulated      |                    |   {l::k|rb}  |              (×) | emissions (gate) | every key spoke        | key; none before
--
-- Which member: everything at once (a model projection) → ×-input; one
-- entity at a time (a stream, a tick, a push) → +-input. Then an
-- individual event → gathered/dispatched; the aggregate as a joint
-- decision → acted; the aggregate as running state of a stream →
-- accumulated; a list that only shows → actedOf. The +-members never
-- detach or restack: the absence of a key is no signal, so removal and
-- ordering are a ×-stage's upstream. In the product-output members the
-- carrier re-sets the key on every emission from the input row, so
-- identity is unforgeable (guardrails L9).


-- | What a stateful carrier contributes to the container action: how to
-- | **instantiate** one element UI component at runtime and how to **place** it —
-- | detach a leaver, restack survivors into the current key order. The keyed
-- | reconciler and both emission modes are carrier-generic above this, so
-- | `Acting (PUI m)` holds for every hosting carrier: a display carrier
-- | supplies node placement, while `Effect` (below) is placement-free — the
-- | probe carrier the value-level law tests run on.
class MonadEffect m <= Hosting m node | m -> node where
  hosting :: forall a b. PUI m a b -> m (Hooks a b node)
  -- | Build a pane's content parked, in a scope of its own that starts
  -- | suspended, and hand back how to show and park it: `ensureAttached`
  -- | places it and resumes its scope, `ensureDetached` takes it away and
  -- | suspends the scope. Both are idempotent. The panes (`inCase`,
  -- | `provided`) are this and nothing else of the host.
  attachable :: forall r. m r -> m { result :: r, ensureAttached :: Effect Unit, ensureDetached :: Effect Unit }

type Hooks a b node =
  { instantiate :: Effect { register :: (b -> Effect (Aff Unit)) -> Effect (a -> Effect (Aff Unit)), node :: node, cancel :: Effect Unit }
  , detach :: node -> Effect Unit
  , restack :: Array node -> Effect Unit
  }

-- | Placement-free: an element instance is just its registration, built in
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


-- | Keyed, retaining collection on any hosting carrier (laws in
-- | `Data.Profunctor.Keyed.Acting`'s header; the vocabulary form is `acted @l`).
instance Hosting m node => Acting (PUI m) where
  acting w = PUI do
    hooks <- hosting w
    pure $ actedWith hooks

-- | One instance per key on any hosting carrier (laws in
-- | `Data.Profunctor.Keyed.Dispatching`'s header; the vocabulary forms are
-- | `dispatched @l`, `dispatchedOf @l proj`, `dispatchedOn @l @c`).
instance Hosting m node => Dispatching (PUI m) where
  dispatching w = PUI do
    hooks <- hosting w
    pure $ dispatchedWith hooks

-- | The emitting collection on any hosting carrier (laws in
-- | `Data.Profunctor.Keyed.Gathering`'s header; the vocabulary forms are
-- | `gathered @l`, `gatheredOf @l proj`, `gatheredAt @l @t`).
instance Hosting m node => Gathering (PUI m) where
  gathering w = PUI do
    hooks <- hosting w
    pure $ collapsedWith hooks

-- | The keyed Mealy on any hosting carrier (laws in
-- | `Data.Profunctor.Keyed.Accumulating`'s header; the vocabulary forms are
-- | `accumulated @l`, `accumulatedOf @l proj`, `accumulatedOn @l @c`).
instance Hosting m node => Accumulating (PUI m) where
  accumulating w = PUI do
    hooks <- hosting w
    pure $ accumulatedWith hooks

-- | The **pane**: a whole-row citizen — a display, an editor, or a pipeline
-- | of them — that *exists* only while the classifier yields case `l`:
-- | attached and fed the whole row on that case, detached on any other,
-- | the fed row released always, so the pane is a stage (`text ticketLine
-- | # inCaseAt @"serving" @"display"`). A field that exists only in one
-- | mode is therefore not a payload to fold back into the row by hand but
-- | a whole-row editor whose existence is gated, its `focusField @l` lift
-- | re-attaching the rest of the row. One release per feed either way:
-- | attached, the editor's own echo is the release; detached, the wire
-- | speaks for the absent editor. What the edit does to the rest of the
-- | row is a `settled` normalization on the same stage when it is a state
-- | invariant (meeting-booker's `seatsInRoom`). The classifier is a
-- | business function typed at the stage's row, and the pane names only
-- | its case (guardrails L18); a variant the model stores is named by its
-- | label instead, `inCaseAt`.
inCase
  :: forall @l m node v r a b
   . Hosting m node => IsSymbol l => Cons l a b v
  => ({ | r } -> [ | v ]) -> PUI m { | r } { | r } -> PUI m { | r } { | r }
inCase f (PUI content) = PUI do
  { result: reg, ensureAttached, ensureDetached } <- attachable content
  pure \prop -> do
    editor <- reg prop
    pure \row -> case prj (Proxy @l) (f row) of
      -- the wire speaks only for the absent editor: attached, the
      -- editor's own echo is the release (one feed, one release)
      Nothing -> ensureDetached *> prop row
      -- attach before feeding, as `provided` does
      Just _ -> ensureAttached *> editor row

-- | Content **awaited**: built parked and attached at its first feed, for
-- | good — the pane with no case to name, for what has nothing to show
-- | until its row arrives: the knot a load primes (`( … ) # looped #
-- | awaited`, diner: no tab bar under the progress bar while the day
-- | loads). Fed, it is the content: every feed passes to it and whatever
-- | it emits leaves. Until then nothing of it is on screen and its scope
-- | is suspended, so it is silent as a detached pane is.
awaited :: forall m node a b. Hosting m node => PUI m a b -> PUI m a b
awaited content = placed do
  { result: reg, ensureAttached } <- attachable (inPlace content)
  pure $ beforeFeed (\_ -> ensureAttached) reg

-- | `inCase` over a variant the model stores: the editor exists in case `c`
-- | of field `l`, both named by label (`# inCaseAt @"return flight" @"Flight type"`).
inCaseAt
  :: forall @c @l m node r a v b1 b2
   . Hosting m node => IsSymbol c => IsSymbol l => Cons c a b1 v => Cons l [ | v ] b2 r
  => PUI m { | r } { | r } -> PUI m { | r } { | r }
inCaseAt = inCase @c (Record.get (Proxy @l))

-- | The **emitter pane**: the content is attached and fed the row while
-- | the classifier yields case `l`, detached on every other case (`listOf
-- | … # provided @"asking" quizPhase`, quiz). The content is an emitter
-- | (`×→+`), and that is what makes the pane lawful: a feed arms an
-- | emitter and fires nothing, so a detached one firing nothing is the
-- | same answer — an emitter removed by `provided` *is* silent. For a
-- | button that is the document's doing (a parked node gets no clicks);
-- | for a `ticks` or an `action` inside, whose occurrences have no cause
-- | on the channel, it is the pane's **scope**: the content is built in a
-- | scope the pane suspends while detached, so a tick skips its beat and
-- | an outcome that settles meanwhile is dropped ("Scope", above). The
-- | pane family is indexed by the shape of what the pane holds: `provided`
-- | for emitters, `inCase` for displays and editors (the wire while
-- | detached). An absent pane contributes nothing, so anything downstream
-- | waiting on it waits rather than showing a stale or invented value.
-- | There is no `Maybe` form: a state a pane depends on is a variant with
-- | named cases, and where several states are mutually exclusive one
-- | classifier states them and each pane adopts its own case, so two panes
-- | can never both be on screen. The pane names only its case (guardrails
-- | L18); a variant the model stores is named by its label instead,
-- | `providedAt`.
provided :: forall @l m node v r a b o. Hosting m node => IsSymbol l => Cons l a b v => ({ | r } -> [ | v ]) -> PUI m { | r } o -> PUI m { | r } o
provided f (PUI content) = PUI do
  { result: reg, ensureAttached, ensureDetached } <- attachable content
  pure \prop -> reg prop <#> \leg fed -> case prj (Proxy @l) (f fed) of
    Nothing -> ensureDetached $> pure unit
    -- attach before feeding: a component that measures itself on a feed
    -- (the MDC slider positions its thumb from the track width) needs to
    -- be in the document first, or it lays out against a zero-width
    -- detached node
    Just _ -> ensureAttached *> leg fed

-- | `provided` over a variant the model stores: the emitter exists in case
-- | `c` of field `l`, both named by label (`# providedAt @"halted" @"phase"`).
providedAt :: forall @c @l m node r a v o b1 b2. Hosting m node => IsSymbol c => IsSymbol l => Cons c a b1 v => Cons l [ | v ] b2 r => PUI m { | r } o -> PUI m { | r } o
providedAt = provided @c (Record.get (Proxy @l))

-- | The **editing list** — `gatheredOf` over editors: the same keyed and
-- | retaining reconciliation over elements that are `×→×` citizens (a row
-- | holding a toggle, a field), a user's edit of an element leaving as
-- | case `l` carrying the element's row, while an element's answer to the
-- | list's own feed — every editor echoes what it is shown — is no event
-- | and is dropped inside that feed (`unanswering`). It is the list for a
-- | projection that joins or reshapes its rows, which has no canonical
-- | way back — `( row ) # editsOf @"Quantity changed" @"product"
-- | cartLines`, the fold writing the edit back by key (`foldInto`); a
-- | projection that only selects rows of a stored array has one, and is
-- | edited in place (`actedWithin`), and a stored array's editors are
-- | `acted`. **Derived**: `gatheredOf @k proj` over the editor under
-- | `unanswering`, its release injected as case `l`; closed to that case,
-- | like every emitter. `unanswering`'s precondition is its own: the
-- | element answers **within its feed**, so an element under `debounced`
-- | is outside it.
editsOf
  :: forall @l @k r m node key b a v
   . Hosting m node
  => IsSymbol l
  => IsSymbol k
  => Cons k key b r
  => Cons l { | r } () v
  => (a -> Array { | r })
  -> PUI m { | r } { | r }
  -> PUI m a [ | v ]
editsOf f editor = Adopters.gatheredOf @k f (toCase @l (unanswering editor))

-- | A stage with **its answers dropped**: what it emits inside its own
-- | feed is withheld, what it emits outside one passes. It is the bridge
-- | between the two component laws — a `×→×` stage must answer every
-- | feed, a `×→+` one must not — so an editor under it is an emitter of
-- | the user's edits and of nothing else (`editsOf` is `gatheredOf` over
-- | it). An answer is told from an
-- | edit by **when** it comes, so the laws hold for a stage that answers
-- | within its feed, as the leaf protocol does (`recordToRecordLeaf`
-- | echoes inside its feed): **silence** — a feed is answered by no
-- | emission; **passage** — an emission outside a feed leaves unchanged;
-- | **idempotence** — `unanswering <<< unanswering ≈ unanswering`. A
-- | stage that answers later (one under `debounced`, whose every emission
-- | waits out its window) is outside them: its answer passes as if the
-- | user had made it. Plumbing, not vocabulary.
unanswering :: forall m a b. Functor m => PUI m a b -> PUI m a b
unanswering (PUI p) = PUI $ p <#> \reg prop -> do
  feeding <- Ref.new false
  leg <- reg \o -> do
    answering <- Ref.read feeding
    if answering
      then tr "unanswering: an answer to the feed is no event" o $> pure unit
      else prop o
  pure \i -> do
    Ref.write true feeding
    fed <- leg i
    Ref.write false feeding
    pure fed

-- The dispatch mode: one instance per key, fed on its key, its emissions
-- forwarded as they come; nothing is ever detached.
dispatchedWith :: forall k a b node. Ord k => Hooks a b node -> ((Tuple k b) -> Effect (Aff Unit)) -> Effect ((Tuple k a) -> Effect (Aff Unit))
dispatchedWith hooks prop = do
  indexRef <- Ref.new Map.empty
  orderRef <- Ref.new []
  let onEmit k b = prop (Tuple k b)
  pure \(Tuple k a) -> do
    e <- ensureInstance hooks onEmit indexRef orderRef k
    e.feed a

-- The accumulate mode: the keyed vector over the keys seen so far, in
-- first-appearance order, each element's last emission kept. A feed is
-- one step: it enrols its key if new, feeds the one instance, and
-- releases the whole vector at its end once every key's element has
-- spoken; between feeds an element's emission takes its slot and the
-- whole is released again, retain-last. The key is enrolled before its
-- instance is built, so an element speaking at registration finds its
-- slot.
accumulatedWith :: forall k a b node. Ord k => Hooks a b node -> ((Array (Tuple k b)) -> Effect (Aff Unit)) -> Effect ((Tuple k a) -> Effect (Aff Unit))
accumulatedWith hooks prop = do
  keysRef <- Ref.new []
  knownRef <- Ref.new Map.empty
  depthRef <- Ref.new 0
  indexRef <- Ref.new Map.empty
  orderRef <- Ref.new []
  let
    release = do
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
        if depth > 0 then pure (pure unit) else release
  pure \(Tuple k a) -> do
    Ref.modify_ (_ + 1) depthRef
    Ref.modify_ (\keys -> if k `elem` keys then keys else keys <> [ k ]) keysRef
    e <- ensureInstance hooks onEmit indexRef orderRef k
    fed <- e.feed a
    depth <- Ref.modify (_ - 1) depthRef
    if depth > 0 then pure fed else (fed <> _) <$> release

-- Look up the instance for a runtime case, instantiating it on first
-- appearance and wiring its emissions through `onEmit` over its own key.
-- The +-input members never detach or restack: the absence of a key is
-- no signal, and node order is first-appearance order (kept in the order
-- array; the Map is the O(log n) index for the per-case feed path).
ensureInstance
  :: forall k a b node
   . Ord k
  => Hooks a b node
  -> (k -> b -> Effect (Aff Unit))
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

-- The shared keyed reconciler: one entry per key, holding the element
-- instance's feed leg and its carrier node. Both emission modes are wired through `onEmit` at build time.
-- `Ord k` is an indexing requirement (the reconciler keeps a `Map` for
-- O(log n) lookups); identity semantics remain equality — keys must be
-- unique, and identity is never read back from what an element shows.
type ActingEntry k a node =
  { key :: k
  , feed :: a -> Effect (Aff Unit)
  , node :: node
  , cancel :: Effect Unit
  }

-- Reconcile the entry vector against a fed array: survivors re-fed in place,
-- entrants instantiated (their emissions wired to `onEmit` over their own
-- key), leavers detached and their scopes cancelled, nodes restacked only
-- when the key sequence changed. The busy guard stops an element echo from double-building
-- mid-reconcile.
reconcileKeyed
  :: forall k a b node
   . Ord k
  => Hooks a b node
  -> (k -> b -> Effect (Aff Unit))
  -> Ref.Ref Boolean
  -> Ref.Ref (Array (ActingEntry k a node))
  -> Array (Tuple k a)
  -> Effect (Aff Unit)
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

-- An element instantiated and listened to. It is built here, apart from
-- the reconcile, so that the subscription an element keeps for life closes
-- over its own key only: written inside `reconcileKeyed` it would hold
-- that reconcile's previous entries, and through them every generation of
-- elements the list ever showed.
instantiated
  :: forall k a b node
   . Hooks a b node
  -> (k -> b -> Effect (Aff Unit))
  -> k
  -> Effect (ActingEntry k a node)
instantiated hooks onEmit k = do
  inst <- hooks.instantiate
  feed <- inst.register (onEmit k)
  pure { key: k, feed, node: inst.node, cancel: inst.cancel }

-- Skip a feed that arrives while a reconcile is in flight: the whole step,
-- rekeying included, so a mid-reconcile re-feed can neither enrol keys the
-- reconcile is not building nor gather a half-updated vector.
actingGuarded :: Ref.Ref Boolean -> Effect (Aff Unit) -> Effect (Aff Unit)
actingGuarded busyRef act = do
  busy <- Ref.read busyRef
  if busy then pure (pure unit) else act

-- The gather mode: the record merge's knowledge at runtime keys, each
-- element's last emission kept under its key. A feed is one step: the
-- fed key sequence becomes the vector's — survivors keep their slot,
-- entrants are unknown, leavers are forgotten — then the reconcile, and
-- one release at the step's end gathers the whole vector once every
-- element has spoken: `[]` releases `[]`, survivors re-release from kept
-- slots without waiting, and an echo provoked *during* the reconcile (an
-- element answering its feed, per the record-echo protocol) lands but
-- cannot gather a half-updated vector (the wire law, over every script in
-- test/Exhaustive.purs). Between feeds an element's emission takes its
-- slot and the whole is released again, retain-last. The keys are set
-- before the reconcile so that an entrant's echo finds its slot.
actedWith :: forall k a b node. Ord k => Hooks a b node -> ((Array (Tuple k b)) -> Effect (Aff Unit)) -> Effect ((Array (Tuple k a)) -> Effect (Aff Unit))
actedWith hooks prop = do
  keysRef <- Ref.new []
  membersRef <- Ref.new Set.empty
  knownRef <- Ref.new Map.empty
  depthRef <- Ref.new 0
  entriesRef <- Ref.new []
  busyRef <- Ref.new false
  let
    release = do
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
        if depth > 0 then pure (pure unit) else release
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
    if depth > 0 then pure fed else (fed <> _) <$> release

-- The forward (collapsed) mode: element emissions exit onto the shared
-- channel as they happen; nothing gates.
collapsedWith :: forall k a b node. Ord k => Hooks a b node -> ((Tuple k b) -> Effect (Aff Unit)) -> Effect ((Array (Tuple k a)) -> Effect (Aff Unit))
collapsedWith hooks prop = do
  entriesRef <- Ref.new []
  busyRef <- Ref.new false
  let onEmit k o = prop (Tuple k o)
  pure \items -> reconcileKeyed hooks onEmit busyRef entriesRef items
