-- | `PUI Chat`: the algebra instantiated for a party that reads text and
-- | answers in text — an LLM — beside `PUI Web`, where the party looks at
-- | a page and points. Nothing of `PUI` changes: `Chat` is one more
-- | construction monad with the three host classes (`Scoped`,
-- | `Interacting`, `Hosting`), and every leaf below is one of `PUI`'s leaf
-- | protocols over it.
-- |
-- | An application is written as the chat's part of a conversation, each
-- | word a verb whose subject is the chat: it `says` what is so, `asks`
-- | for what it needs, `offers` what it can do, has that `confirmed`, and
-- | `reports` what was done. Nothing here names a page's element.
-- |
-- | **The chat layer's words.** The **document** is what a mounted
-- | application holds for the LLM to read: **lines** of text and
-- | **moves**, in code order. A line is text a component writes and
-- | keeps current. A move is one thing the LLM may do, listed where it
-- | stands: a **ref** the session gives it, the word that wrote it
-- | (`asks`, `offers`), its label, and for `asks` the answer it holds
-- | and what it takes. A leaf's label is the copy the move carries:
-- | `offers @"Count"` reads `[e1] offers "Count"`. A **session** is one
-- | mounted application as the LLM meets it — `present` reads the
-- | document, `perform` makes a move. The **outline** is the document as
-- | it was built, before anything was fed: every line and move the
-- | application can ever write, whatever its state. A **driver** is
-- | whatever stands between a session, an LLM and the person the LLM
-- | speaks for: the loop that sends the document and carries the calls
-- | back. It is no part of this module, which knows no LLM and has no
-- | transport (guardrails L14): `Session` is all a driver needs, and
-- | `chat` hands it back. A driver is a port of this module to one
-- | LLM: `PUI.Chat.Claude` is the one to Claude, and its `claudeChat`
-- | is what an application calls.
-- |
-- | **A document is whole.** `looped` feeds the whole state at every
-- | turn, so what `present` reads is never a change to an earlier
-- | reading: it is all the application holds for the LLM, complete. A
-- | driver therefore has no reason to keep a document, a call or its
-- | result once a later document is read, and nothing the LLM read
-- | earlier, and may no longer be so, need stay before it. What the LLM
-- | and the person say to each other is the driver's to carry: no
-- | component here hears it, and the state holds none of it.
-- |
-- | **An outline is what the build knows.** A component is built before
-- | it is registered and registered before it is fed (`PUI m i o` is `m`
-- | of a registration), so what building alone made is knowledge of the
-- | application that no state enters: its topics, every move by word
-- | and label, what stands under a pane, one item of each collection,
-- | each confirmation and each report. From it an LLM can say what the
-- | application is for, what can be done with it and what can happen,
-- | and whether something asked for is possible at all, before the
-- | first interaction and at any time after. It does not say which case
-- | attaches a pane or which move leads to which report: those are in
-- | types and functions, which a build does not read.
-- |
-- | **The four arrows, as the LLM meets them.**
-- |
-- | - narration, `}{` — what the chat says: `says`, `saysAt`, and the
-- |   fixed `topic`; and what it asks for and holds, moves with an
-- |   answer: `asks` (any text), `asksWhether` (yes or no), `asksWhich`
-- |   of `option`s (one of them);
-- | - interaction, `}[` — the moves with none: `offers`;
-- | - transaction, `][` — `PUI.action` over the slot `working`, and the
-- |   **confirmation** `confirmed`, which waits for the LLM as a dialog
-- |   waits for a person;
-- | - conclusion, `]{` — `reports`, a case said once.
-- |
-- | A collection's item is one line of the document, marked `- `. The
-- | panes are `PUI`'s own words, imported from there.
-- |
-- | **Laws of the session.**
-- |
-- | - **code order is document order** — a line or a move stands in
-- |   the narration where its word stands in the pipeline;
-- | - **current** — `present` reads the document as it is then; reading
-- |   feeds nothing and emits nothing;
-- | - **outlined** — `outline` is one string for the life of a session,
-- |   read off the build before the first feed: a topic as written and
-- |   a line that follows the state as `…`, a move by word and label
-- |   (with what it takes, when that is listed), a pane's content under
-- |   `at times:`, one item of a collection under `each:`, a
-- |   confirmation under `confirms:`, a report as `reports` and its
-- |   label. Every move `present` ever lists stands in it;
-- | - **said once** — a report is in the `reports` of the first
-- |   `present` after its case and in no later one;
-- | - **availability** — a move is listed in `interactions` exactly
-- |   while it is attached (panes, collections), has been fed (arming),
-- |   is not withheld, and no confirmation is open that it stands
-- |   outside; `perform` on any other ref, or with a value outside the
-- |   options a move lists, is refused and emits nothing;
-- | - **settled** — the continuation of `perform` runs once, when what
-- |   the move started is over or a confirmation has opened, so the
-- |   document a driver reads next is the one the move left.
-- |
-- | **Leaf protocols** are `PUI`'s, unchanged: `offers` is `eventLeaf`
-- | (arming, one emission at a time), the three `asks`
-- | `recordToRecordLeaf` (every feed echoed, a report read off the
-- | host), `option` `optionLeaf`, `confirmed` `confirmedOver` over a
-- | `Modal`, `reports` `statusOver`. An answer's report is over when the
-- | answer of its emission is (guardrails L1), which is how an edit with
-- | consequences (`# edits @l`) settles.
module PUI.Chat
  ( Chat
  , Session
  , Presentation
  , Available
  , Outcome
  , chat
  , says
  , saysAt
  , topic
  , asks
  , asksWhether
  , asksWhich
  , option
  , offers
  , working
  , confirmed
  , reports
  , reports'
  )
  where

import Prelude

import Control.Monad.State (class MonadState, StateT, get, gets, modify_, runStateT)
import Data.Array as Array
import Data.Foldable (elem, fold, for_, sequence_)
import Data.Maybe (Maybe(..))
import Data.Profunctor.Row (focusField)
import Data.String (joinWith)
import Data.Symbol (class IsSymbol, reflectSymbol)
import Data.Traversable (for, traverse)
import Data.Tuple (fst)
import Data.Variant (case_, inj, match)
import Effect (Effect)
import Effect.Aff (attempt, launchAff_)
import Effect.Class (class MonadEffect, liftEffect)
import Effect.Ref as Ref
import PUI (class Hosting, class Interacting, class Scoped, Answer, Gesture(..), Modal, PUI(..), Registration, Scope, ScopeState(..), begun, cancelScope, confirmedOver, eventLeaf, gestures, newScope, optionLeaf, recordToRecordLeaf, resumeScope, statusOver, statusOver', suspendScope, variantToVariantLeaf)
import Prim.Row (class Cons)
import Record as Record
import Type.Proxy (Proxy(..))

-- The document

data Node
  = Line (Ref.Ref String)
  | Open Move
  | Group Grouping
  | Template (Ref.Ref (Array Node)) -- one item of a collection, built for the outline and never fed
  | Said String -- a report, by its label: in the outline alone

type Grouping = { id :: Int, framing :: Framing, present :: Ref.Ref Boolean, children :: Ref.Ref (Array Node) }

-- how a group's lines are laid out: one under another, joined into one
-- line after a prefix, or set apart as a confirmation
data Framing = Block | Inline String | Asking

type Move =
  { ref :: String
  , role :: String
  , label :: String
  , value :: Ref.Ref String
  , options :: Ref.Ref (Array String)
  , armed :: Ref.Ref Boolean
  , withheld :: Ref.Ref Boolean
  , taken :: Ref.Ref (String -> Effect Unit)
  }

-- what the session counts across the whole document: groups and refs given, reports
-- not yet presented, moves withheld, runs out (a slot's and an editor's
-- report alike), confirmations open, and the continuations waiting for it
-- to settle
type Desk =
  { ids :: Ref.Ref Int
  , refs :: Ref.Ref Int
  , statuses :: Ref.Ref (Array String)
  , withheld :: Ref.Ref Int
  , running :: Ref.Ref Int
  , asking :: Ref.Ref Int
  , waiting :: Ref.Ref (Array (Effect Unit))
  }

type Building =
  { into :: Ref.Ref (Array Node) -- the group being built
  , last :: Maybe Move -- the move built last (`Interacting`'s host node)
  , choosing :: Maybe { move :: Move, picks :: Ref.Ref (Array (Effect Unit)) } -- the `asksWhich` being built
  , scope :: Scope
  , desk :: Desk
  }

-- | The construction monad of `PUI Chat`: builds the document, keeping
-- | track of the group being built and the move built last.
newtype Chat a = Chat (StateT Building Effect a)

derive newtype instance Functor Chat
derive newtype instance Apply Chat
derive newtype instance Applicative Chat
derive newtype instance Bind Chat
derive newtype instance Monad Chat
derive newtype instance MonadEffect Chat
derive newtype instance MonadState Building Chat

instance Scoped Chat where
  scope = gets _.scope

-- | The move built last is the host node: a `Click` is the LLM taking
-- | it up, and withholding it takes it off the interactions listed. A
-- | document has no double click and no focus, so neither ever reports.
instance Interacting Chat where
  gestured gesture = do
    desk <- gets _.desk
    gets _.last <#> case gesture, _ of
      Click, Just move ->
        { listen: \taken -> Ref.write (const taken) move.taken
        , withhold: \on -> do
            was <- Ref.read move.withheld
            when (was /= on) do
              Ref.write on move.withheld
              Ref.modify_ (if on then (_ + 1) else (_ - 1)) desk.withheld
              settle desk
        }
      _, _ -> { listen: \_ -> pure unit, withhold: \_ -> pure unit }
  focused = pure { focusInside: pure unit, onDeparture: \_ -> pure unit }

-- | A collection stands where its word does, and its item is one line
-- | there, marked `- `, known to `PUI` by its number and built in a
-- | scope cancelled when it leaves; a pane's content is a group present
-- | while attached.
instance Hosting Chat Int where
  hosting (PUI w) = do
    outer <- get
    place <- liftEffect $ grouped Block true outer.desk
    placed (Group place)
    let building = outer { into = place.children }
    liftEffect do
      template <- Ref.new []
      desk <- newDesk
      apart <- newScope (Just building.scope) Suspended
      _ <- built { into: template, last: Nothing, choosing: Nothing, scope: apart, desk } w
      Ref.modify_ (_ <> [ Template template ]) building.into
    pure
      { instantiate: do
          child <- newScope (Just building.scope) Active
          grouping <- grouped (Inline "- ") true building.desk
          register <- built building { into = grouping.children, last = Nothing, choosing = Nothing, scope = child } w
          Ref.modify_ (_ <> [ Group grouping ]) building.into
          pure { register, node: grouping.id, cancel: cancelScope child }
      , detach: \id -> Ref.modify_ (Array.filter (not <<< among [ id ])) building.into
      , restack: \ids -> Ref.modify_ (\nodes -> Array.filter (not <<< among ids) nodes <> Array.mapMaybe (\id -> Array.find (among [ id ]) nodes) ids) building.into
      }
    where
    among ids = case _ of
      Group grouping -> grouping.id `elem` ids
      _ -> false
  attachable content = do
    building <- get
    child <- liftEffect $ newScope (Just building.scope) Suspended
    grouping <- liftEffect $ grouped Block false building.desk
    placed (Group grouping)
    modify_ _ { into = grouping.children, scope = child }
    result <- content
    modify_ _ { into = building.into, scope = building.scope }
    pure
      { result
      , ensureAttached: Ref.write true grouping.present *> resumeScope child
      , ensureDetached: Ref.write false grouping.present *> suspendScope child
      }

newDesk :: Effect Desk
newDesk = { ids: _, refs: _, statuses: _, withheld: _, running: _, asking: _, waiting: _ }
  <$> Ref.new 0
  <*> Ref.new 0
  <*> Ref.new []
  <*> Ref.new 0
  <*> Ref.new 0
  <*> Ref.new 0
  <*> Ref.new []

built :: forall a. Building -> Chat a -> Effect a
built building (Chat builder) = fst <$> runStateT builder building

grouped :: Framing -> Boolean -> Desk -> Effect Grouping
grouped framing present desk =
  { id: _, framing, present: _, children: _ } <$> Ref.modify (_ + 1) desk.ids <*> Ref.new present <*> Ref.new []

placed :: Node -> Chat Unit
placed node = gets _.into >>= liftEffect <<< Ref.modify_ (_ <> [ node ])

within :: forall a. Framing -> Boolean -> Chat a -> Chat { grouping :: Grouping, result :: a }
within framing present content = do
  building <- get
  grouping <- liftEffect $ grouped framing present building.desk
  placed (Group grouping)
  modify_ _ { into = grouping.children }
  result <- content
  modify_ _ { into = building.into }
  pure { grouping, result }

opened :: String -> String -> Chat Move
opened role label = do
  desk <- gets _.desk
  move <- liftEffect do
    ref <- Ref.modify (_ + 1) desk.refs
    { ref: "e" <> show ref, role, label, value: _, options: _, armed: _, withheld: _, taken: _ }
      <$> Ref.new ""
      <*> Ref.new []
      <*> Ref.new false
      <*> Ref.new false
      <*> Ref.new (\_ -> pure unit)
  placed (Open move)
  modify_ _ { last = Just move }
  pure move

-- The session

-- | One mounted application as the LLM meets it. `outline` is what the
-- | build made, the same at every reading (the module header's *An
-- | outline is what the build knows*); `present` reads the
-- | document; `perform` makes the move `ref` names with `value` — the
-- | answer to an `asks`, ignored by an `offers` — and runs its continuation when the
-- | session has settled (the module header's laws).
type Session =
  { outline :: String
  , present :: Effect Presentation
  , perform :: { ref :: String, value :: String } -> (Outcome -> Effect Unit) -> Effect Unit
  }

-- | How `perform` answered: the move was made, or the call was
-- | refused, and why.
type Outcome = [ performed :: {}, refused :: String ]

-- | The document as read: the `narration`, every line and move in
-- | code order; the `reports` said since the last reading; and the
-- | `interactions` available now, each as its narration line names it.
type Presentation = { narration :: String, reports :: Array String, interactions :: Array Available }

-- | A move available now: `role` is the word that wrote it (`asks`,
-- | `offers`); `options` is what its answer must be one of, and empty
-- | when it takes any text or none.
type Available = { ref :: String, role :: String, label :: String, value :: String, options :: Array String }

type Reading = { lines :: Array String, moves :: Array Move }

-- `open` says whether moves here can be made: everywhere while no
-- confirmation is open, inside the open ones while one is
reading :: Boolean -> Node -> Effect Reading
reading open = case _ of
  Line line -> Ref.read line <#> \copy -> { lines: if copy == "" then [] else [ copy ], moves: [] }
  Open move -> do
    value <- Ref.read move.value
    options <- Ref.read move.options
    available <- (open && _) <$> ((&&) <$> Ref.read move.armed <*> (not <$> Ref.read move.withheld))
    let
      held
        | move.role == "offers" = ""
        | Array.null options = ": " <> show value
        | otherwise = ": " <> value <> " (one of " <> joinWith ", " options <> ")"
      named = move.role <> " " <> show move.label <> held
    pure
      if available then { lines: [ "[" <> move.ref <> "] " <> named ], moves: [ move ] }
      else { lines: [ named <> " (unavailable)" ], moves: [] }
  Template _ -> pure mempty
  Said _ -> pure mempty
  Group grouping -> do
    present <- Ref.read grouping.present
    if not present then pure mempty
    else do
      let inside = case grouping.framing of
            Asking -> true
            _ -> open
      { lines, moves } <- Ref.read grouping.children >>= traverse (reading inside) <#> fold
      pure
        { moves
        , lines: case grouping.framing of
            Block -> lines
            Inline prefix -> if Array.null lines then [] else [ prefix <> joinWith " " lines ]
            Asking -> map ("> " <> _) lines
        }

-- the nodes as the build left them: read before registration, when a
-- line holds copy only if it is fixed and a group is absent only if it
-- is a pane's
outlined :: Ref.Ref (Array Node) -> Effect (Array String)
outlined nodes = Ref.read nodes >>= traverse outlining <#> join
  where
  outlining = case _ of
    Line line -> Ref.read line <#> \copy -> [ if copy == "" then "…" else copy ]
    Open move -> Ref.read move.options <#> \options ->
      [ move.role <> " " <> show move.label <> if Array.null options then "" else ": one of " <> joinWith ", " options ]
    Template children -> outlined children <#> \lines -> under "each:" if Array.null lines then [] else [ "- " <> joinWith " " lines ]
    Said label -> pure [ "reports " <> show label ]
    Group grouping -> do
      present <- Ref.read grouping.present
      lines <- outlined grouping.children
      pure case grouping.framing of
        Inline prefix -> if Array.null lines then [] else [ prefix <> joinWith " " lines ]
        Asking -> under "confirms:" lines
        Block -> if present then lines else under "at times:" lines
  under title lines = [ title ] <> map ("  " <> _) lines

read :: Desk -> Ref.Ref (Array Node) -> Effect Reading
read desk root = do
  asking <- Ref.read desk.asking
  Ref.read root >>= traverse (reading (asking == 0)) <#> fold

settled :: Desk -> Effect Boolean
settled desk = do
  asking <- Ref.read desk.asking
  withheld <- Ref.read desk.withheld
  running <- Ref.read desk.running
  pure (asking > 0 || (withheld == 0 && running == 0))

settle :: Desk -> Effect Unit
settle desk = settled desk >>= flip when do
  waiting <- Ref.read desk.waiting
  Ref.write [] desk.waiting
  sequence_ waiting

-- a run out until `answer` is over
out :: Desk -> Answer -> Effect Unit
out desk answer = do
  Ref.modify_ (_ + 1) desk.running
  launchAff_ do
    _ <- attempt answer
    liftEffect $ Ref.modify_ (_ - 1) desk.running *> settle desk

-- an editor's leaf: `recordToRecordLeaf`, its report a run until the
-- answer of the emission is over
edited :: forall a. Desk -> { show :: a -> Effect Unit, reports :: Effect Unit -> Effect Unit, read :: a -> Effect a } -> Registration a a
edited desk leaf prop = do
  reporting <- Ref.new false
  recordToRecordLeaf
    { show: leaf.show
    , held: pure false
    , reports: \report -> leaf.reports (Ref.write true reporting *> report *> Ref.write false reporting)
    , read: leaf.read
    }
    \a -> do
      answer <- prop a
      Ref.read reporting >>= flip when (out desk answer)
      pure answer

-- | Mount the app as a session, for a driver to take: `claudeChat app`
-- | is `chat app` handed to Claude's (`PUI.Chat.Claude`). It is
-- | what `body` is to a page: it demands `PUI Chat {} []`, feeds `{}`
-- | once after registration and listens with `case_` (guardrails L7).
-- | A page is the one place a browser shows, so `body` returns nothing;
-- | a document stands nowhere a driver could find it without a global
-- | (guardrails L11), so the session is handed back.
chat :: PUI Chat {} [] -> Effect Session
chat app = mounted (begun >>> app)

mounted :: PUI Chat [] [] -> Effect Session
mounted (PUI ui) = do
  desk <- newDesk
  root <- Ref.new []
  scope <- newScope Nothing Active
  register <- built { into: root, last: Nothing, choosing: Nothing, scope, desk } ui
  outline <- joinWith "\n" <$> outlined root
  void $ register case_
  pure
    { outline
    , present: do
        { lines, moves } <- read desk root
        said <- Ref.read desk.statuses
        Ref.write [] desk.statuses
        interactions <- for moves \move ->
          { ref: move.ref, role: move.role, label: move.label, value: _, options: _ }
            <$> Ref.read move.value
            <*> Ref.read move.options
        pure { narration: joinWith "\n" lines, reports: said, interactions }
    , perform: \{ ref, value } continue -> do
        { moves } <- read desk root
        found <- for (Array.find (\move -> move.ref == ref) moves) \move -> { move, options: _ } <$> Ref.read move.options
        case found of
          Nothing -> continue (refused ("No move " <> ref <> " is available now."))
          Just { move, options }
            | not (Array.null options || value `elem` options) ->
                continue (refused (show value <> " is no option of " <> ref <> ": it takes one of " <> joinWith ", " options <> "."))
            | otherwise -> do
                taken <- Ref.read move.taken
                taken value
                now <- settled desk
                if now then continue performed else Ref.modify_ (_ <> [ continue performed ]) desk.waiting
    }
  where
  performed = inj (Proxy @"performed") {}
  refused = inj (Proxy @"refused")

-- What the chat says

-- | A line that follows the row: `says heatingLine` (thermostat). Copy
-- | is a named function of the business module (guardrails L17); a field
-- | read as stored is `saysAt @l`. It passes its row.
says :: forall r. ({ | r } -> String) -> PUI Chat { | r } { | r }
says line = PUI do
  copy <- liftEffect $ Ref.new ""
  placed (Line copy)
  pure $ recordToRecordLeaf { show: \a -> Ref.write (line a) copy, held: pure false, reports: \_ -> pure unit, read: pure }

-- | `says` of one field read as it is stored (`saysAt @"title"`).
saysAt :: forall @l b r. IsSymbol l => Cons l String b r => PUI Chat { | r } { | r }
saysAt = says (Record.get (Proxy @l))

-- | What the lines after it are about, as written: a line marked `# `,
-- | in the document whatever the state, and so in the outline
-- | (`topic "Menu"`). `identity` at any row.
topic :: forall r. String -> PUI Chat { | r } { | r }
topic copy = PUI do
  line <- liftEffect $ Ref.new ("# " <> copy)
  placed (Line line)
  pure pure

-- What the chat asks for and offers

-- | Something the chat can do, asked for by name: case `l` leaves
-- | carrying the row the move was last fed (`offers @"Warmer"`). An
-- | interaction, `}[`: unavailable until it has been fed, and while what
-- | making it started is still running.
offers :: forall @l r v. IsSymbol l => Cons l { | r } () v => PUI Chat { | r } [ | v ]
offers = eventLeaf @l $ PUI do
  move <- opened "offers" (reflectSymbol (Proxy @l))
  pure \prop -> pure \fed -> Ref.write true move.armed *> prop fed

-- | The answer held in a `String` field, any text (`asks @"Name"`).
asks :: forall @l r b. IsSymbol l => Cons l String b r => PUI Chat { | r } { | r }
asks = focusField @l $ PUI do
  desk <- gets _.desk
  move <- opened "asks" (reflectSymbol (Proxy @l))
  pure $ edited desk
    { show: \value -> Ref.write value move.value *> Ref.write true move.armed
    , reports: \report -> Ref.write (\value -> Ref.write value move.value *> report) move.taken
    , read: \_ -> Ref.read move.value
    }

-- | The answer held in a `Boolean` field, `yes` or `no`
-- | (`asksWhether @"By the window"`).
asksWhether :: forall @l r b. IsSymbol l => Cons l Boolean b r => PUI Chat { | r } { | r }
asksWhether = focusField @l $ PUI do
  desk <- gets _.desk
  move <- opened "asks" (reflectSymbol (Proxy @l))
  liftEffect $ Ref.write [ yes, "no" ] move.options
  pure $ edited desk
    { show: \on -> Ref.write (if on then yes else "no") move.value *> Ref.write true move.armed
    , reports: \report -> Ref.write (\value -> Ref.write value move.value *> report) move.taken
    , read: \_ -> (_ == yes) <$> Ref.read move.value
    }
  where
  yes = "yes"

-- | The answer held in a field that is a variant, one of the `option`s
-- | merged `OneOf.do` (`asksWhich @"Guests" $ OneOf.do …`). Like the
-- | other two its report is a run until the answer of its emission is
-- | over.
asksWhich :: forall @l w b r. IsSymbol l => Cons l [ | w ] b r => PUI Chat [ | w ] [ | w ] -> PUI Chat { | r } { | r }
asksWhich (PUI options) = focusField @l $ PUI do
  move <- opened "asks" (reflectSymbol (Proxy @l))
  picks <- liftEffect $ Ref.new []
  desk <- gets _.desk
  reporting <- liftEffect $ Ref.new false
  liftEffect $ Ref.write (\picked -> Ref.write picked move.value *> Ref.write true reporting *> (Ref.read picks >>= sequence_) *> Ref.write false reporting) move.taken
  outer <- gets _.choosing
  modify_ _ { choosing = Just { move, picks } }
  register <- options
  modify_ _ { choosing = outer, last = Just move }
  let
    tracked prop picked = do
      answer <- prop picked
      Ref.read reporting >>= flip when (out desk answer)
      pure answer
  pure \prop -> register (tracked prop) <#> \leg fed -> Ref.write "" move.value *> Ref.write true move.armed *> leg fed

-- | One answer `asksWhich` takes, named by its case (`option @"Two"`).
option :: forall @c v b o. IsSymbol c => Cons c {} () v => Cons c {} b o => PUI Chat [ | v ] [ | o ]
option = PUI do
  let named = reflectSymbol (Proxy @c)
  gets _.choosing >>= case _ of
    Nothing -> pure $ optionLeaf @c { show: pure unit, reports: \_ -> pure unit, picked: pure false }
    Just { move, picks } -> do
      liftEffect $ Ref.modify_ (_ <> [ named ]) move.options
      pure $ optionLeaf @c
        { show: Ref.write named move.value
        , reports: \report -> Ref.modify_ (_ <> [ report ]) picks
        , picked: (_ == named) <$> Ref.read move.value
        }

-- Transactions and conclusions

-- | A run's slot (`working # action @"Warmer" turnUp`): the session
-- | is unsettled between a run's `started` and `ended`, so `perform`
-- | answers once the run is back. It writes no line: the LLM is not
-- | reading while it waits.
working :: PUI Chat [ started :: {}, ended :: {} ] {}
working = PUI do
  desk <- gets _.desk
  pure \_ -> pure \run -> do
    Ref.modify_ (match { started: \_ -> (_ + 1), ended: \_ -> (_ - 1) } run) desk.running
    settle desk
    pure (pure unit)

-- | The **confirmation**: the confirming `][` leaf — `focusCase @l` over
-- | a group absent until case `l` opens it, its content fed the payload,
-- | with two moves: one named by the case, re-emitting it with the
-- | row the content answered, and "Cancel", consuming it; every other
-- | case passes. While it is open only its moves are available, and
-- | `perform` has settled: the LLM reads it and decides,
-- | by itself or after asking whoever it speaks for.
confirmed :: forall @l r b v. IsSymbol l => Cons l { | r } b v => PUI Chat { | r } { | r } -> PUI Chat [ | v ] [ | v ]
confirmed = confirmedOver @l confirmation

confirmation :: forall r. Modal Chat r
confirmation { title, decide, cancel } (PUI content) = PUI do
  desk <- gets _.desk
  { grouping, result } <- within Asking false do
    for_ title \copy -> liftEffect (Ref.new copy) >>= placed <<< Line
    shown <- content
    cancelling <- for cancel (answering)
    _ <- answering decide
    decided <- gestures Click
    pure { shown, cancelling, decided }
  let
    turned open = do
      was <- Ref.read grouping.present
      when (was /= open) do
        Ref.write open grouping.present
        Ref.modify_ (if open then (_ + 1) else (_ - 1)) desk.asking
        settle desk
  pure $ variantToVariantLeaf
    { open: turned true
    , close: turned false
    , content: result.shown
    , reports: result.decided
    , cancels: \cancelled -> for_ result.cancelling \move -> Ref.write (const cancelled) move.taken
    , dismissed: \_ -> pure unit
    }
  where
  answering label = do
    move <- opened "offers" label
    liftEffect $ Ref.write true move.armed
    pure move

-- | What was just done, said once: the case's label is a report of the
-- | next `present`, and its payload is emitted untouched (`reports
-- | @"Order placed"`). A `]{` leaf; `reports'` says a line of the payload.
reports :: forall @l a v. IsSymbol l => Cons l a () v => PUI Chat [ | v ] a
reports = statusOver @l (stated (reflectSymbol (Proxy @l)))

reports' :: forall @l a v. IsSymbol l => Cons l a () v => (a -> String) -> PUI Chat [ | v ] a
reports' = statusOver' @l (stated (reflectSymbol (Proxy @l)))

stated :: forall a r. String -> (a -> String) -> PUI Chat a { | r }
stated label line = PUI do
  placed (Said label)
  desk <- gets _.desk
  pure \_ -> pure \a -> Ref.modify_ (_ <> [ line a ]) desk.statuses $> pure unit
