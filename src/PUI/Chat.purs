-- | `PUI Chat`: chat user interfaces. The application's other party is
-- | an LLM, which reads what the application writes and answers by
-- | making moves. `Chat` is the monad a chat component is built in. It
-- | implements `PUI`'s two host classes (`Scoped`, `Hosting`) and gives
-- | its `gestures`, and every leaf below is one of `PUI`'s leaf protocols.
-- |
-- | Each word is a verb whose subject is the chat: it `says` what is
-- | so, `asks` for what it needs, `offers` what it can do, has that
-- | `confirmed`, and `reports` what was done.
-- |
-- | **Words.**
-- |
-- | - **document** — what a mounted application holds for the LLM to
-- |   read: lines and moves, in code order. `looped` feeds the whole
-- |   state at every turn, so each reading is complete, never a change
-- |   to an earlier one;
-- | - **line** — text a component writes and keeps current. A
-- |   collection's item is one line, marked `- `;
-- | - **move** — one thing the LLM may do: its ref, the word that wrote
-- |   it (`asks`, `offers`), its label and, for `asks`, the answer it
-- |   holds and what it takes. `offers @"Count"` reads
-- |   `[e1] offers "Count"`;
-- | - **ref** — the name the session gives a move;
-- | - **session** — one mounted application, which `chat` hands back:
-- |   `outline`, `present` (reads the document) and `perform` (makes a
-- |   move);
-- | - **outline** — the document as built, before anything was fed:
-- |   every line and move the application can ever write, whatever its
-- |   state. From it an LLM can tell what the application is for and
-- |   whether a request is possible at all. It does not say which case
-- |   attaches a pane or which move leads to which report: those are in
-- |   types and functions, which a build does not read;
-- | - **driver** — the loop between a session, an LLM and the person
-- |   the LLM speaks for: `turn`, over a `Driver` (the session, a way
-- |   to ask, a way to say). This module names no LLM and has no
-- |   transport (**port**, below); a port such as `PUI.Chat.Claude`
-- |   supplies the asking. Because a document is complete, a request
-- |   carries no earlier document, call or result. What the LLM and
-- |   the person say to each other is the driver's to carry: no
-- |   component hears it, and the state holds none of it.
-- |
-- | **The four shapes.**
-- |
-- | - narration, `}{` — what the chat says: `says`, `saysAt` and the
-- |   fixed `topic`; and the moves with an answer: `asks` (any text),
-- |   `asksWhether` (yes or no), `asksWhich` of `option`s (one of them);
-- |   and `asksAbout`, which holds what its content asks in one field;
-- | - interaction, `}[` — the moves that take no answer: `offers`;
-- | - transaction, `][` — `PUI.action` over the slot `working`, and the
-- |   **confirmation** `confirmed`, which waits for the LLM;
-- | - conclusion, `]{` — `reports`, a line of a case's payload, said
-- |   once.
-- |
-- | The panes and collections are `PUI`'s own words, imported from there.
-- |
-- | **Laws of the session.**
-- |
-- | - **code order is document order** — a line or a move stands in
-- |   the narration where its word stands in the pipeline;
-- | - **current** — `present` reads the document as it is then; reading
-- |   feeds nothing and emits nothing;
-- | - **outlined** — `outline` is one string for the life of a session,
-- |   read off the build before the first feed: a topic as written, a
-- |   line that follows the state as `…`, a move by word and label
-- |   (with what it takes, when that is listed), what `asksAbout` holds
-- |   under `asks about` and its label, a pane's content under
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
-- | **The turn.** `turn` is one turn of the conversation: a `Request`
-- | carries the outline, the conversation, the document as it stands
-- | and what was tried on that document in vain; a `Reply` is words,
-- | calls of `perform`, or both. Its doc comment states the loop, and
-- | test/Turn.purs checks it against scripted replies.
-- |
-- | **The guardrails in chat.** The guardrails (CLAUDE.md, L1–L22) are
-- | written in no platform's words; this is what they come to here,
-- | each note as normative as the rule it names.
-- |
-- | - **catalogue** (L20) — one, this module. Chat has none of the
-- |   web's leaves (`button`, `textbox`, `heading`). *Rejected:* a
-- |   chat vocabulary of ARIA roles mirroring `PUI.Web.HTML`;
-- | - **port** — chat's own rule, since its other party is reached
-- |   through a transport: this module MUST NOT name what stands at
-- |   its far end, so it knows no LLM. A port is a module of its own
-- |   (`PUI.Chat.Claude`), the one that reaches the far end; it
-- |   carries the session to its party and nothing else, and MUST NOT
-- |   offer its transport to the application;
-- | - **wording** (L22) — *model* here is an LLM's, never the state;
-- | - **mount** (L7) — `chat`, at `PUI Chat {} []`, which hands back
-- |   the session. An application calls its port's mount
-- |   (`claudeChat`);
-- | - **decorations** (L3) — none; **framing** (L3) — `asksAbout @l`
-- |   holds its content in one field;
-- | - **identity** (L9) — never a ref;
-- | - **wiring** (L10) — each document is read off the wiring whole
-- |   and current, never as a change to an earlier one; code order is
-- |   document order; no document or prompt templates; a part rebuilt
-- |   whole (`PUI.dynamic`) is in the document as last built, and in the
-- |   outline, which is read before any row arrives, as a line yet to
-- |   come (`…`);
-- | - **copy** (L17) — `says` and `saysAt @l`; `reports @l line` has
-- |   the line form alone, so it carries no prime (L21);
-- | - **labels** (L21) — a `Boolean` enters through `asksWhether`;
-- |   text that is not a label is `topic`;
-- | - **scope** (L14) — no prompt templates, transcript or memory
-- |   store, retrieval, model choice or agent loop;
-- | - **fixtures and laws** (L13, L15) — `demo/chat/`; gate step 1
-- |   compiles it, and step 2 checks the session's laws
-- |   (test/Chat.purs) and the turn (test/Turn.purs) on applications
-- |   written in the tests. No step runs a chat demo against an LLM;
-- | - **checks** — the web's two view checks do not yet run over
-- |   `demo/chat/`, so L17, L18 and L21 are unchecked there.
-- |
-- | **Leaf protocols** are `PUI`'s, unchanged: `offers` is `eventLeaf`
-- | (arming, one emission at a time), the three `asks`
-- | `recordToRecordLeaf` (every feed echoed, a report read off the
-- | host), `option` `optionLeaf`, `confirmed` `confirmedOver` over a
-- | `Modal`, `reports` `statusOver'`. An answer's report is over when the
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
  , asksAbout
  , option
  , offers
  , working
  , confirmed
  , reports
  , Driver
  , Request
  , Reply
  , Call
  , Tried
  , Remark
  , turn
  )
  where

import Prelude

import Control.Monad.State (class MonadState, StateT, get, gets, modify_, runStateT)
import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (any, elem, fold, foldM, for_, sequence_)
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.Profunctor.Row (focusField)
import Data.String (Pattern(..), Replacement(..), contains, joinWith, replace, split, trim)
import Data.Symbol (class IsSymbol, reflectSymbol)
import Data.Traversable (for, traverse)
import Data.Tuple (fst)
import Data.Variant (case_, inj, match)
import Effect (Effect)
import Effect.Aff (Aff, attempt, launchAff_, makeAff, nonCanceler)
import Effect.Class (class MonadEffect, liftEffect)
import Effect.Ref as Ref
import PUI (class Hosting, class Scoped, Step, hearing, Answer, Modal, PUI(..), Registration, Scope, ScopeState(..), begun, confirmedOver, eventLeaf, newScope, optionLeaf, recordToRecordLeaf, statusOver', variantToVariantLeaf, onResume, onSuspend, scopeSuspended, onLeave)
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
-- line after a prefix, indented under a title, or set apart as a
-- confirmation
data Framing = Block | Inline String | Under String | Asking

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
  , last :: Maybe Move -- the move built last (what `gestures` are heard on)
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

-- | The session's gestures, as `PUI.eventLeaf` and a `][` leaf's decision
-- | take them: the LLM taking up the move built last, and withholding it
-- | takes it off the interactions listed.
gestures :: Chat (Step -> Effect Unit)
gestures = do
  desk <- gets _.desk
  gets _.last <#> hearing <<< case _ of
    Just move ->
      { listen: \taken -> Ref.write (const taken) move.taken
      , withhold: \on -> do
          was <- Ref.read move.withheld
          when (was /= on) do
            Ref.write on move.withheld
            Ref.modify_ (if on then (_ + 1) else (_ - 1)) desk.withheld
            settle desk
      }
    Nothing -> { listen: \_ -> pure unit, withhold: \_ -> pure unit }

-- | The scope of the subtree being built is in the builder's state. What
-- | is built within a suspended scope — a pane's content — is a group
-- | where it is written, present while its scope is active. What is built
-- | later — a part rebuilt whole — is a group in a place of its own,
-- | lines as they are, gone when its scope leaves; the outline shows the
-- | place as a line yet to come.
instance Scoped Chat where
  scope = gets _.scope
  within sc content = do
    building <- get
    parked <- liftEffect $ scopeSuspended sc
    if not parked then do
      modify_ _ { scope = sc }
      result <- content
      modify_ _ { scope = building.scope }
      pure result
    else do
      grouping <- liftEffect $ grouped Block false building.desk
      placed (Group grouping)
      liftEffect $ onResume sc (Ref.write true grouping.present) *> onSuspend sc (Ref.write false grouping.present)
      modify_ _ { into = grouping.children, scope = sc }
      result <- content
      modify_ _ { into = building.into, scope = building.scope }
      pure result
  later = do
    outer <- get
    place <- liftEffect $ grouped Block true outer.desk
    placed (Group place)
    -- a line with no copy: nothing in a document, `…` in the outline,
    -- which is read before anything is built here
    liftEffect $ Ref.new "" >>= \yet -> Ref.write [ Line yet ] place.children
    let building = outer { into = place.children }
    pure \own content -> do
      grouping <- grouped Block true building.desk
      result <- built building { into = grouping.children, last = Nothing, choosing = Nothing, scope = own } content
      Ref.modify_ (_ <> [ Group grouping ]) building.into
      let
        it = case _ of
          Group other -> other.id == grouping.id
          _ -> false
      onLeave own (Ref.modify_ (Array.filter (not <<< it)) building.into)
      pure result

-- | A collection stands where its word does, and its item is one line
-- | there, marked `- `.
instance Hosting Chat where
  hosting item = do
    outer <- get
    place <- liftEffect $ grouped Block true outer.desk
    placed (Group place)
    let building = outer { into = place.children }
    liftEffect do
      -- the template is an item nobody is: built once, under a scope
      -- that is never resumed, so nothing in it speaks
      template <- Ref.new []
      desk <- newDesk
      apart <- newScope (Just building.scope) Suspended
      _ <- built { into: template, last: Nothing, choosing: Nothing, scope: apart, desk } item
      Ref.modify_ (_ <> [ Template template ]) building.into
    pure \own -> do
      grouping <- grouped (Inline "- ") true building.desk
      result <- built building { into = grouping.children, last = Nothing, choosing = Nothing, scope = own } item
      Ref.modify_ (_ <> [ Group grouping ]) building.into
      let
        it = case _ of
          Group other -> other.id == grouping.id
          _ -> false
      onLeave own (Ref.modify_ (Array.filter (not <<< it)) building.into)
      pure { result, toEnd: Ref.modify_ (\nodes -> Array.filter (not <<< it) nodes <> Array.filter it nodes) building.into }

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
-- | build made, the same at every reading (the module header's
-- | *outline*); `present` reads the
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
            Under title -> if Array.null lines then [] else under title lines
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
        Under title -> under title lines
        Asking -> under "confirms:" lines
        Block -> if present then lines else under "at times:" lines

under :: String -> Array String -> Array String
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

-- | Mount the app as a session, for a driver to take. It demands
-- | `PUI Chat {} []`, feeds `{}` once after registration and listens
-- | with `case_` (guardrails L7). A document stands nowhere a driver
-- | could find it without a global (guardrails L11), so the session is
-- | handed back.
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
offers = eventLeaf @l gestures $ PUI do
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

-- | What the chat asks about one thing, held together in field `l`:
-- | the content's lines and moves stand indented under
-- | `asks about "Person":`, and its row is the field's
-- | (`asksAbout @"Person" $ Semigroupoid.do …`). The content is any
-- | component at the field's type, and nothing else changes:
-- |
-- | ```
-- | asksAbout @l w = focusField @l w, under its title
-- | ```
asksAbout :: forall @l f f' b s t. IsSymbol l => Cons l f b s => Cons l f' b t => PUI Chat f f' -> PUI Chat { | s } { | t }
asksAbout (PUI content) = focusField @l $ PUI $ _.result <$> within (Under ("asks about " <> show (reflectSymbol (Proxy @l)) <> ":")) true content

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
    decided <- gestures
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

-- | What was just done, said once: the line of the case's payload is a
-- | report of the next `present`, and the payload is emitted untouched
-- | (`reports @"Order placed" placedLine`). The label names the case
-- | and stands in the outline; the line is what the LLM reads, so it
-- | says what was done, not only that it was. A `]{` leaf.
reports :: forall @l a v. IsSymbol l => Cons l a () v => (a -> String) -> PUI Chat [ | v ] a
reports = statusOver' @l (stated (reflectSymbol (Proxy @l)))

stated :: forall a r. String -> (a -> String) -> PUI Chat a { | r }
stated label line = PUI do
  placed (Said label)
  desk <- gets _.desk
  pure \_ -> pure \a -> Ref.modify_ (_ <> [ line a ]) desk.statuses $> pure unit

-- The turn

-- | One entry of the conversation: what a party said, a move Claude
-- | made, or one that was refused.
type Remark = [ said :: { speaker :: String, words :: String }, did :: String, refused :: String ]

-- | A call of `perform`, as a reply names it.
type Call = { id :: String, ref :: String, value :: String }

-- | A reply: words for the person, calls, why it stopped
-- | (`end_turn`, `tool_use`, …), and the reply as the port must send
-- | it back when the same context is asked again.
type Reply content = { words :: String, calls :: Array Call, stopped :: String, content :: content }

-- | A reply whose calls left the document as it was, and what each
-- | call came to.
type Tried content = { reply :: Reply content, results :: Array { id :: String, failed :: Boolean, result :: String } }

-- | All a request carries: the outline, the conversation line by line,
-- | the document, and what was tried on that document in vain.
type Request content = { outline :: String, conversation :: Array String, document :: String, tried :: Array (Tried content) }

type Driver content = { session :: Session, ask :: Request content -> Aff (Reply content), say :: String -> Effect Unit }

type Standing = { narration :: String, reports :: Array String }

type Made = { call :: Call, shown :: String, refused :: Maybe String, changed :: Boolean, replaced :: Maybe String }

steps :: Int
steps = 24

tries :: Int
tries = 3

written :: Remark -> String
written = match
  { said: \{ speaker, words } -> speaker <> ": " <> words
  , did: \move -> "(App made this move, and it is done: " <> move <> ")"
  , refused: \move -> "(Refused: " <> move <> ")"
  }

-- reports are said once, so only the narration tells whether a later reading differs
documented :: Standing -> String
documented stand = joinWith "\n" $ map (\report -> "(" <> report <> ")") stand.reports <> [ stand.narration ]

standing :: Session -> Aff Standing
standing session = liftEffect $ session.present <#> \shown -> { narration: shown.narration, reports: shown.reports }

performing :: Session -> Call -> Aff (Maybe String)
performing session { ref, value } = makeAff \done -> do
  session.perform { ref, value } (done <<< Right <<< match { performed: \_ -> Nothing, refused: Just })
  pure nonCanceler

-- a move as the document showed it when it was made, and what it was given
quoted :: String -> Call -> String
quoted document { ref, value } =
  maybe ref (replace (Pattern mark) (Replacement "")) (Array.find (contains (Pattern mark)) (split (Pattern "\n") document))
    <> (if value == "" then "" else ", giving " <> show value)
  where
  mark = "[" <> ref <> "] "

-- the calls in order, until one is refused
making :: Session -> Standing -> Array Call -> Aff { made :: Array Made, latest :: Standing, reports :: Array String }
making session current = foldM move { made: [], latest: current, reports: [] }
  where
  move so call
    | any (isJust <<< _.refused) so.made = pure so
    | otherwise = do
        refused <- performing session call
        next <- if isJust refused then pure so.latest else standing session
        let
          lines = split (Pattern "\n")
          before = Array.filter (not <<< flip Array.elem (lines next.narration)) (lines so.latest.narration)
          few = not (Array.null before) && Array.length before < 4
        pure
          { made: so.made <>
              [ { call
                , shown: documented so.latest
                , refused
                , changed: isNothing refused && (next.reports /= [] || next.narration /= so.latest.narration)
                , replaced: if few then Just (joinWith " / " before) else Nothing
                }
              ]
          , latest: next
          , reports: so.reports <> (if isJust refused then [] else next.reports)
          }

recorded :: Made -> Array Remark
recorded move =
  (if move.changed then [ .did (quoted move.shown move.call <> maybe "" (". Before it the document read: " <> _) move.replaced) ] else [])
    <> maybe [] (\why -> [ .refused (quoted move.shown move.call <> ". " <> why) ]) move.refused

-- | One turn: the person's `words` join the remarks (the opening turn
-- | has none, and what is replied in it is said and not kept), then
-- | the driver asks, each time with the remarks and the document, until
-- | it is answered in words only. A reply's calls are made in order
-- | until one is refused. A call that changed the document joins the
-- | remarks as something done, and so do the words beside it and a
-- | refusal among them; the next request starts from the document they
-- | left. A reply whose calls changed nothing is asked again with what
-- | they came to, `tries` times at most. The remarks are never cut or
-- | rewritten: the turn gives back the ones it was given, and more.
turn :: forall content. Driver content -> Array Remark -> Maybe String -> Aff (Array Remark)
turn driver before words = do
  current <- standing driver.session
  go { remarks: before <> maybe [] (\said -> [ .said { speaker: "User", words: said } ]) words, current, tried: [], step: 0, tries: 0, mismatches: 0 }
  where
  say = liftEffect <<< driver.say
  go state
    | state.step == steps = say ("(stopped: " <> show steps <> " requests without a reply)") $> state.remarks
    | otherwise = do
        reply <- driver.ask { outline: driver.session.outline, conversation: map written state.remarks, document: documented state.current, tried: state.tried }
        if reply.stopped == "schema_enforcement_failed" && state.mismatches < 2 then
          go state { step = state.step + 1, mismatches = state.mismatches + 1 }
        else do
          let
            calls = if reply.stopped == "tool_use" then reply.calls else []
            spoken = trim reply.words
          moved <- making driver.session state.current calls
          let
            made = moved.made
            changed = any _.changed made
            voiced = spoken /= "" && (Array.null calls || changed)
            remarks = state.remarks <> (if voiced && isJust words then [ .said { speaker: "App", words: spoken } ] else [])
          when voiced $ say spoken
          if Array.null calls then do
            if reply.stopped /= "end_turn" then say ("(stopped: " <> reply.stopped <> ")")
            else when (spoken == "") $ say "(no reply)"
            pure remarks
          else if changed then
            go state { remarks = remarks <> (made >>= recorded), current = moved.latest { reports = moved.reports }, tried = [], step = state.step + 1, tries = 0 }
          else if state.tries + 1 == tries then
            say ("(stopped: " <> fromMaybe "the document does not change" (Array.findMap _.refused made) <> ")") $> remarks
          else
            go state { tried = state.tried <> [ { reply, results: Array.mapWithIndex (result made) calls } ], step = state.step + 1, tries = state.tries + 1 }
  result made nth call = case Array.index made nth of
    Nothing -> { id: call.id, failed: true, result: "Not tried: an earlier move was refused." }
    Just move -> { id: call.id, failed: isJust move.refused, result: fromMaybe "Done, and the document is as it was." move.refused }
