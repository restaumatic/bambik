-- | `PUI Chat`: chat user interfaces. The application's other party is
-- | an LLM, which reads what the application writes and answers by
-- | making moves. `Chat` is the monad a chat component is built in. It
-- | implements `PUI`'s three host classes (`Scoped`, `Interacting`,
-- | `Hosting`), and every leaf below is one of `PUI`'s leaf protocols.
-- |
-- | Each word is a verb whose subject is the chat: it `says` what is
-- | so, `asks` for what it needs, `offers` what it can do, has that
-- | `confirmed`, and `reports` what was done; it `waits` so long for
-- | the person to speak, and `loses` them when they leave.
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
-- |   `[e1] offers "Count"`. A **move of the driver's** is one the LLM
-- |   cannot make: the driver makes it when something befalls the
-- |   conversation itself, the person's silence (`waits`) or their
-- |   leaving (`loses`). It reads by its word and label alone
-- |   (`waits "No answer"`);
-- | - **ref** — the name the session gives a move;
-- | - **session** — one mounted application, which `chat` hands back:
-- |   `outline`, `present` (reads the document) and `perform` (makes a
-- |   move), and for the driver's moves `watched` (lists them),
-- |   `befall` (makes one) and `wakes` (takes what a report runs);
-- | - **outline** — the document as built, before anything was fed:
-- |   every line and move the application can ever write, whatever its
-- |   state. From it an LLM can tell what the application is for and
-- |   whether a request is possible at all. It does not say which case
-- |   attaches a pane or which move leads to which report: those are in
-- |   types and functions, which a build does not read;
-- | - **driver** — the loop between a session, an LLM and the person
-- |   the LLM speaks for: `conversation` and its `turn`, over a
-- |   `Driver` (the session, a way to ask, a way to reach the
-- |   person). This module names no LLM and has no transport (**port**,
-- |   below); a port such as `PUI.Chat.Claude` supplies the asking.
-- |   Because a document is complete, a request carries no earlier
-- |   document, call of `perform` or result. What the LLM and the
-- |   person say to each other is the driver's to carry: no component
-- |   hears it, and the state holds none of it;
-- | - **call** — a chat held by voice. A chat is typed and read, and
-- |   nothing said in it is cut off. On a call the person hears the
-- |   words said to them and may **cut in** while they are said, and
-- |   what they say arrives as a transcript of their speech. A call is
-- |   a script of its own (*call*, below). This module names no way of
-- |   reaching the person either: the terminal of a chat and the voice
-- |   of a call are modules of their own (`PUI.Chat.Terminal`,
-- |   `PUI.Chat.Voice`).
-- |
-- | **The four shapes.**
-- |
-- | - narration, `}{` — what the chat says: `says`, `saysAt` and the
-- |   fixed `topic`; and the moves with an answer: `asks` (any text),
-- |   `asksWhether` (yes or no), `asksWhich` of `option`s (one of them);
-- |   and `asksAbout`, which holds what its content asks in one field;
-- | - interaction, `}[` — the moves that take no answer: `offers`,
-- |   and the driver's, `waits` and `loses`;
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
-- |   options a move lists, is refused and emits nothing. A move of
-- |   the driver's is never in `interactions`: it is listed in
-- |   `watched` exactly while it is attached, has been fed and is not
-- |   withheld, an open confirmation or not, since whether the person
-- |   speaks or stays is not the LLM's to decide. `perform` refuses
-- |   its ref, and `befall` every ref but such a one;
-- | - **settled** — the continuation of `perform`, and of `befall`,
-- |   runs once, when what the move started is over or a confirmation
-- |   has opened, so the document a driver reads next is the one the
-- |   move left;
-- | - **confirming** — a reading says a confirmation is open exactly
-- |   while one is;
-- | - **woken** — what `wakes` was given runs once for each report
-- |   written.
-- |
-- | **The turn.** `turn` is one turn of the conversation: a `Request`
-- | carries the outline, the conversation, the document as it stands
-- | and what was tried on that document in vain; a `Reply` is words,
-- | calls of `perform`, or both. Its doc comment states the loop, and
-- | test/Turn.purs checks it against scripted replies. Four of its
-- | laws are a call's, and hold trivially in a typed chat, where
-- | nothing is cut off:
-- |
-- | - **heard, not said** — the App's words join the conversation as
-- |   far as they were heard: cut off, they are kept as cut off, with
-- |   no words when none was heard. The LLM is never shown as said
-- |   what the person did not hear;
-- | - **a cut ends the turn** — the moves beside words cut off are
-- |   made and kept, and nothing more is asked: what the person cut
-- |   in with starts the next turn, on the document as it then stands;
-- | - **unsaid, not lost** — a report is read from the session once,
-- |   so the reports that words cut off were to tell join the
-- |   conversation as unsaid, for the next turn to tell;
-- | - **cut off, not confirmed** — while the App's last words stand
-- |   cut off, a move on a document with an open confirmation is
-- |   refused untried: the person has not heard out what they would
-- |   agree to. Words of the App heard through lift it.
-- |
-- | **The conversation.** `conversation` is all the turns of one
-- | session: the opening, a turn for each thing the person says, and a
-- | turn of the application's own for a report written while nobody
-- | speaks (`reported`), so what the application does by itself is
-- | said when it happens. Between turns it keeps the driver's watch.
-- | Its doc comment states the loop, and test/Conversation.purs checks
-- | it with the test speaking for the person:
-- |
-- | - **in the order heard** — a turn for each thing said, in order;
-- |   what is said while a turn is under way waits for its end;
-- | - **the watch** — a `waits` befalls once its time has passed since
-- |   the end of the last turn in which something was said and since
-- |   the person last began to speak, whichever is later, and not
-- |   again before one of the two happens;
-- | - **leaving** — when the person leaves, every available `loses`
-- |   befalls, in document order, and the conversation is over when
-- |   the last has settled.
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
-- | - **call** — chat's own rule too, since the person is reached
-- |   through a transport as the LLM is: this module MUST NOT name
-- |   how. The terminal of a chat and the voice of a call are modules
-- |   of their own, and MUST NOT name an LLM. A chat and a call are
-- |   different scripts, each saying which it is at its mount, a port
-- |   offering one for each (`claudeChat`, `claudeCall`): what a call
-- |   needs — one thing asked at a time, what was heard said back,
-- |   silence and leaving answered — its script MUST make sure of with
-- |   panes, a confirmation over `edits @l`, `waits` and `loses`, never
-- |   leave to the port's prompt. The words are the same in both: what
-- |   only a call can do is a law of the turn that holds trivially in
-- |   a typed chat, never a word of its own. *Rejected:* a voice
-- |   vocabulary beside this one, whose leaves would mirror these
-- |   (L20); one script run as a chat or as a call by a flag of the
-- |   process, which left a call to the prompt;
-- | - **the driver's moves** (L14) — `waits` and `loses` are
-- |   interactions, as `PUI`'s `ticks` is: each emits a case and reads
-- |   no fact into the row. Time by the clock stays `ticks`; `waits`
-- |   counts from the conversation, which only the driver sees.
-- |   **Gaps:** no word ends the conversation from the application's
-- |   side, and none hears a key pressed;
-- | - **wording** (L22) — *model* here is an LLM's, never the state;
-- | - **mount** (L7) — `chat`, at `PUI Chat {} []`, which hands back
-- |   the session. An application calls the mount of its port that
-- |   its script is written for (`claudeChat`, `claudeCall`);
-- | - **decorations** (L3) — none; **framing** (L3) — `asksAbout @l`
-- |   holds its content in one field;
-- | - **identity** (L9) — never a ref;
-- | - **wiring** (L10) — each document is read off the wiring whole
-- |   and current, never as a change to an earlier one; code order is
-- |   document order; no document or prompt templates;
-- | - **copy** (L17) — `says` and `saysAt @l`; `reports @l line` has
-- |   the line form alone, so it carries no prime (L21);
-- | - **labels** (L21) — a `Boolean` enters through `asksWhether`;
-- |   text that is not a label is `topic`;
-- | - **scope** (L14) — no prompt templates, transcript or memory
-- |   store, retrieval, model choice or agent loop; no speech
-- |   recognition or synthesis but what a call's browser has;
-- | - **fixtures and laws** (L13, L15) — `demo/chat/`; gate step 1
-- |   compiles it, and step 2 checks the session's laws
-- |   (test/Chat.purs), the turn (test/Turn.purs) and the conversation
-- |   (test/Conversation.purs) on applications written in the tests;
-- |   step 4 checks the voice of a call against its page in a
-- |   browser, its speech stood in for. No step runs a chat demo
-- |   against an LLM, and none makes a sound;
-- | - **checks** — the web's two view checks do not yet run over
-- |   `demo/chat/`, so L17, L18 and L21 are unchecked there.
-- |
-- | **Leaf protocols** are `PUI`'s, unchanged: `offers`, `waits` and
-- | `loses` are `eventLeaf` (arming, one emission at a time), the three
-- | `asks`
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
  , waits
  , loses
  , Watching
  , Watched
  , Heard
  , Channel
  , Driver
  , Request
  , Reply
  , Call
  , Tried
  , Remark
  , Occasion
  , turn
  , conversation
  )
  where

import Prelude

import Control.Monad.State (class MonadState, StateT, get, gets, modify_, runStateT)
import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (any, elem, fold, foldM, for_, sequence_, traverse_)
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.Profunctor.Row (focusField)
import Data.String (Pattern(..), Replacement(..), contains, joinWith, replace, split, trim)
import Data.Symbol (class IsSymbol, reflectSymbol)
import Data.Traversable (for, traverse)
import Data.Tuple (fst)
import Data.Variant (case_, inj, match)
import Effect (Effect)
import Effect.Aff (Aff, Milliseconds(..), attempt, delay, error, killFiber, launchAff, launchAff_, makeAff, nonCanceler)
import Effect.Class (class MonadEffect, liftEffect)
import Effect.Ref as Ref
import PUI (class Hosting, class Interacting, class Scoped, Answer, Gesture(..), Modal, PUI(..), Registration, Scope, ScopeState(..), begun, cancelScope, confirmedOver, eventLeaf, gestures, newScope, optionLeaf, recordToRecordLeaf, resumeScope, statusOver', suspendScope, variantToVariantLeaf)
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
  , watching :: Maybe Watching -- what the driver watches for, on a move that is its own
  }

-- what the session counts across the whole document: groups and refs given, reports
-- not yet presented, moves withheld, runs out (a slot's and an editor's
-- report alike), confirmations open, the continuations waiting for it
-- to settle, and what a report wakes
type Desk =
  { ids :: Ref.Ref Int
  , refs :: Ref.Ref Int
  , statuses :: Ref.Ref (Array String)
  , withheld :: Ref.Ref Int
  , running :: Ref.Ref Int
  , asking :: Ref.Ref Int
  , waiting :: Ref.Ref (Array (Effect Unit))
  , woken :: Ref.Ref (Effect Unit)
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
newDesk = { ids: _, refs: _, statuses: _, withheld: _, running: _, asking: _, waiting: _, woken: _ }
  <$> Ref.new 0
  <*> Ref.new 0
  <*> Ref.new []
  <*> Ref.new 0
  <*> Ref.new 0
  <*> Ref.new 0
  <*> Ref.new []
  <*> Ref.new (pure unit)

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
opened = opening Nothing

opening :: Maybe Watching -> String -> String -> Chat Move
opening for role label = do
  desk <- gets _.desk
  move <- liftEffect do
    ref <- Ref.modify (_ + 1) desk.refs
    { ref: "e" <> show ref, role, label, value: _, options: _, armed: _, withheld: _, taken: _, watching: for }
      <$> Ref.new ""
      <*> Ref.new []
      <*> Ref.new false
      <*> Ref.new false
      <*> Ref.new (\_ -> pure unit)
  placed (Open move)
  modify_ _ { last = Just move }
  pure move

-- The session

-- | One mounted application as the LLM and its driver meet it.
-- | `outline` is what the build made, the same at every reading (the
-- | module header's *outline*); `present` reads the document; `perform`
-- | makes the move `ref` names with `value` — the answer to an `asks`,
-- | ignored by an `offers` — and runs its continuation when the session
-- | has settled (the module header's laws). The other three are the
-- | driver's alone: `watched` lists its moves available now, `befall`
-- | makes one, answering as `perform` does, and `wakes` takes what is
-- | run each time a report is written.
type Session =
  { outline :: String
  , present :: Effect Presentation
  , perform :: { ref :: String, value :: String } -> (Outcome -> Effect Unit) -> Effect Unit
  , watched :: Effect (Array Watched)
  , befall :: String -> (Outcome -> Effect Unit) -> Effect Unit
  , wakes :: Effect Unit -> Effect Unit
  }

-- | How `perform` answered: the move was made, or the call was
-- | refused, and why.
type Outcome = [ performed :: {}, refused :: String ]

-- | The document as read: the `narration`, every line and move in
-- | code order; the `reports` said since the last reading; the
-- | `interactions` available now, each as its narration line names it;
-- | and whether a confirmation is open (`confirming`).
type Presentation = { narration :: String, reports :: Array String, interactions :: Array Available, confirming :: Boolean }

-- | A move available now: `role` is the word that wrote it (`asks`,
-- | `offers`); `options` is what its answer must be one of, and empty
-- | when it takes any text or none.
type Available = { ref :: String, role :: String, label :: String, value :: String, options :: Array String }

-- | What the driver watches the conversation for: the person saying
-- | nothing for so long, or their leaving.
type Watching = [ silence :: { ms :: Number }, leaving :: {} ]

-- | A move of the driver's available now: what it watches `for`, and
-- | the ref `befall` takes.
type Watched = { ref :: String, label :: String, for :: Watching }

-- `moves` are the LLM's, `watched` the driver's
type Reading = { lines :: Array String, moves :: Array Move, watched :: Array Move }

-- `open` says whether moves here can be made: everywhere while no
-- confirmation is open, inside the open ones while one is
reading :: Boolean -> Node -> Effect Reading
reading open = case _ of
  Line line -> Ref.read line <#> \copy -> { lines: if copy == "" then [] else [ copy ], moves: [], watched: [] }
  Open move -> do
    value <- Ref.read move.value
    options <- Ref.read move.options
    ready <- (&&) <$> Ref.read move.armed <*> (not <$> Ref.read move.withheld)
    let
      available = open && ready
      held
        | move.role == "asks" && Array.null options = ": " <> show value
        | move.role == "asks" = ": " <> value <> " (one of " <> joinWith ", " options <> ")"
        | otherwise = ""
      named = move.role <> " " <> show move.label <> held
    pure case move.watching of
      -- the driver's: its line carries no ref, since the LLM cannot make it,
      -- and no confirmation keeps it back, since it is not the LLM's to make
      Just _ -> { lines: [ named ], moves: [], watched: if ready then [ move ] else [] }
      Nothing
        | available -> { lines: [ "[" <> move.ref <> "] " <> named ], moves: [ move ], watched: [] }
        | otherwise -> { lines: [ named <> " (unavailable)" ], moves: [], watched: [] }
  Template _ -> pure mempty
  Said _ -> pure mempty
  Group grouping -> do
    present <- Ref.read grouping.present
    if not present then pure mempty
    else do
      let inside = case grouping.framing of
            Asking -> true
            _ -> open
      { lines, moves, watched } <- Ref.read grouping.children >>= traverse (reading inside) <#> fold
      pure
        { moves
        , watched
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
  let
    made move value continue = do
      taken <- Ref.read move.taken
      taken value
      now <- settled desk
      if now then continue performed else Ref.modify_ (_ <> [ continue performed ]) desk.waiting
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
        confirming <- (_ > 0) <$> Ref.read desk.asking
        pure { narration: joinWith "\n" lines, reports: said, interactions, confirming }
    , perform: \{ ref, value } continue -> do
        { moves } <- read desk root
        found <- for (Array.find (\move -> move.ref == ref) moves) \move -> { move, options: _ } <$> Ref.read move.options
        case found of
          Nothing -> continue (refused ("No move " <> ref <> " is available now."))
          Just { move, options }
            | not (Array.null options || value `elem` options) ->
                continue (refused (show value <> " is no option of " <> ref <> ": it takes one of " <> joinWith ", " options <> "."))
            | otherwise -> made move value continue
    , watched: read desk root <#> \{ watched } -> Array.mapMaybe (\move -> { ref: move.ref, label: move.label, for: _ } <$> move.watching) watched
    , befall: \ref continue -> do
        { watched } <- read desk root
        case Array.find (\move -> move.ref == ref) watched of
          Nothing -> continue (refused ("Nothing is watched for under " <> ref <> " now."))
          Just move -> made move "" continue
    , wakes: \woken -> Ref.write woken desk.woken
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

-- | What the chat does when the person has said nothing for so long:
-- | case `l` leaves carrying the row the move was last fed
-- | (`waits @"No answer" { ms: 20000.0 }`). An interaction, `}[`, and a
-- | move of the driver's: it stands in the document without a ref, the
-- | driver makes it (`befall`), and the time is counted from the end of
-- | the last turn in which something was said, or from when the person
-- | last began to speak. An open confirmation does not keep it back:
-- | whether the person speaks is not the LLM's to decide.
waits :: forall @l r v. IsSymbol l => Cons l { | r } () v => { ms :: Number } -> PUI Chat { | r } [ | v ]
waits = watching @l "waits" <<< .silence

-- | What the chat does when the person has left it: case `l` leaves
-- | carrying the row the move was last fed (`loses @"Caller gone"`). An
-- | interaction, `}[`, and a move of the driver's, as `waits` is; the
-- | conversation is over once what it started is.
loses :: forall @l r v. IsSymbol l => Cons l { | r } () v => PUI Chat { | r } [ | v ]
loses = watching @l "loses" (.leaving {})

watching :: forall @l r v. IsSymbol l => Cons l { | r } () v => String -> Watching -> PUI Chat { | r } [ | v ]
watching role for = eventLeaf @l $ PUI do
  move <- opening (Just for) role (reflectSymbol (Proxy @l))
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
  pure \_ -> pure \a -> Ref.modify_ (_ <> [ line a ]) desk.statuses *> join (Ref.read desk.woken) $> pure unit

-- The turn

-- | One entry of the conversation: what a party said; words of the
-- | App the person cut off, as far as they were heard (none, when they
-- | cut in before the first); a report those words were to tell and
-- | the person has not heard; a move the LLM made; or one that was
-- | refused.
type Remark = [ said :: { speaker :: String, words :: String }, cut :: String, unsaid :: String, did :: String, refused :: String ]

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

-- | What is heard of the person: something they `said`, whole; that
-- | they have begun to speak (`stirred`), where that can be told
-- | before they are done; and that they have `left`.
type Heard = [ said :: String, stirred :: {}, left :: {} ]

-- | How the driver reaches the person, the terminal of a chat or the
-- | voice of a call: `hears` takes what is run with each thing heard
-- | of them; `say` says words to them and is over when they have been
-- | said, or when the person cut in, with the words as far as they
-- | were heard — all of them unless cut off.
type Channel = { hears :: (Heard -> Effect Unit) -> Effect Unit, say :: String -> Aff String }

type Driver content = { session :: Session, ask :: Request content -> Aff (Reply content), channel :: Channel }

-- | What starts a turn: the session `opened`, the person `said`
-- | something, or the application `reported` by itself.
type Occasion = [ opened :: {}, said :: String, reported :: {} ]

type Standing = { narration :: String, reports :: Array String, confirming :: Boolean }

type Made = { call :: Call, shown :: String, refused :: Maybe String, changed :: Boolean, replaced :: Maybe String }

steps :: Int
steps = 24

tries :: Int
tries = 3

written :: Remark -> String
written = match
  { said: \{ speaker, words } -> speaker <> ": " <> words
  , cut: \heard ->
      if heard == "" then "App (cut off by the user before a word was heard)"
      else "App (cut off by the user, who heard only this much): " <> heard
  , unsaid: \report -> "(The application reported this, and the user has not heard it: " <> report <> ")"
  , did: \move -> "(App made this move, and it is done: " <> move <> ")"
  , refused: \move -> "(Refused: " <> move <> ")"
  }

-- whether the App's last words were cut off
unheard :: Array Remark -> Boolean
unheard = fromMaybe false <<< Array.findMap spoke <<< Array.reverse
  where
  spoke = match
    { said: \{ speaker } -> if speaker == "App" then Just false else Nothing
    , cut: \_ -> Just true
    , unsaid: \_ -> Nothing
    , did: \_ -> Nothing
    , refused: \_ -> Nothing
    }

-- reports are said once, so only the narration tells whether a later reading differs
documented :: Standing -> String
documented stand = joinWith "\n" $ map (\report -> "(" <> report <> ")") stand.reports <> [ stand.narration ]

standing :: Session -> Aff Standing
standing session = liftEffect $ session.present <#> \shown -> { narration: shown.narration, reports: shown.reports, confirming: shown.confirming }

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

-- the calls in order, until one is refused; with `interrupted`, a call
-- on a document that holds an open confirmation is refused here
making :: Session -> Boolean -> Standing -> Array Call -> Aff { made :: Array Made, latest :: Standing, reports :: Array String }
making session interrupted current = foldM move { made: [], latest: current, reports: [] }
  where
  move so call
    | any (isJust <<< _.refused) so.made = pure so
    | otherwise = do
        refused <-
          if interrupted && so.latest.confirming then pure (Just "The user cut in before they had heard you out, so they have not agreed to this: put the confirmation to them again and wait for their reply.")
          else performing session call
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

-- | One turn, started by its `Occasion`. What the person `said` joins
-- | the remarks; a turn that `opened` the session has no words of
-- | theirs, and what is replied in it is said and not kept; a turn the
-- | application `reported` in asks nothing when no report is waiting.
-- | Then the driver asks, each time with the remarks and the document,
-- | until it is answered in words only. A reply's calls are made in
-- | order until one is refused. A call that changed the document joins
-- | the remarks as something done, and so do the words beside it and a
-- | refusal among them; the next request starts from the document they
-- | left. A reply whose calls changed nothing is asked again with what
-- | they came to, `tries` times at most.
-- |
-- | Words are said to the person and join the remarks as far as `say`
-- | answers they were heard: words cut off are kept as cut off and end
-- | the turn where they stopped, the moves beside them made and
-- | nothing more asked. The reports those words answered, and the ones
-- | their moves led to, were read from the session and will not be
-- | read again, so they join the remarks as unsaid. While the App's
-- | last words stand cut off, a call of `perform` on a document with
-- | an open confirmation is refused without being tried.
-- |
-- | The remarks are never cut or rewritten: the turn gives back the
-- | ones it was given, and more.
turn :: forall content. Driver content -> Array Remark -> Occasion -> Aff (Array Remark)
turn driver before occasion = do
  current <- standing driver.session
  if idle current then pure before
  else go { remarks: before <> spoken, current, tried: [], step: 0, tries: 0, mismatches: 0 }
  where
  say = driver.channel.say
  kept = match { opened: \_ -> false, said: \_ -> true, reported: \_ -> true } occasion
  spoken = match { opened: \_ -> [], said: \words -> [ .said { speaker: "User", words } ], reported: \_ -> [] } occasion
  idle current = match { opened: \_ -> false, said: \_ -> false, reported: \_ -> Array.null current.reports } occasion
  go state
    | state.step == steps = say ("(stopped: " <> show steps <> " requests without a reply)") $> state.remarks
    | otherwise = do
        reply <- driver.ask { outline: driver.session.outline, conversation: map written state.remarks, document: documented state.current, tried: state.tried }
        if reply.stopped == "schema_enforcement_failed" && state.mismatches < 2 then
          go state { step = state.step + 1, mismatches = state.mismatches + 1 }
        else do
          let
            calls = if reply.stopped == "tool_use" then reply.calls else []
            words = trim reply.words
          moved <- making driver.session (unheard state.remarks) state.current calls
          let
            made = moved.made
            changed = any _.changed made
            voiced = words /= "" && (Array.null calls || changed)
          heard <- if voiced then say words else pure words
          let
            whole = heard == words
            uttered
              | not voiced || not kept = []
              | whole = [ .said { speaker: "App", words } ]
              | otherwise = [ .cut (trim heard) ]
            unsaid = if whole || not kept then [] else map (.unsaid) (state.current.reports <> moved.reports)
            remarks = state.remarks <> uttered
          if Array.null calls then do
            when whole
              if reply.stopped /= "end_turn" then void $ say ("(stopped: " <> reply.stopped <> ")")
              else when (words == "") $ void $ say "(no reply)"
            pure (remarks <> unsaid)
          else if changed && not whole then
            pure (remarks <> (made >>= recorded) <> unsaid)
          else if changed then
            go state { remarks = remarks <> (made >>= recorded), current = moved.latest { reports = moved.reports }, tried = [], step = state.step + 1, tries = 0 }
          else if state.tries + 1 == tries then
            say ("(stopped: " <> fromMaybe "the document does not change" (Array.findMap _.refused made) <> ")") $> remarks
          else
            go state { tried = state.tried <> [ { reply, results: Array.mapWithIndex (result made) calls } ], step = state.step + 1, tries = state.tries + 1 }
  result made nth call = case Array.index made nth of
    Nothing -> { id: call.id, failed: true, result: "Not tried: an earlier move was refused." }
    Just move -> { id: call.id, failed: isJust move.refused, result: fromMaybe "Done, and the document is as it was." move.refused }

-- The conversation

type Passing = [ said :: String, stirred :: {}, left :: {}, woken :: {}, passed :: { round :: Int, ref :: String } ]

-- what has come to pass and is not yet taken up, and who waits for more
type Inbox = { pending :: Ref.Ref (Array Passing), waiter :: Ref.Ref (Maybe (Passing -> Effect Unit)) }

arrive :: Inbox -> Passing -> Effect Unit
arrive inbox passing = Ref.read inbox.waiter >>= case _ of
  Just taking -> Ref.write Nothing inbox.waiter *> taking passing
  Nothing -> Ref.modify_ (_ <> [ passing ]) inbox.pending

await :: Inbox -> Aff Passing
await inbox = makeAff \taking -> do
  Ref.read inbox.pending <#> Array.uncons >>= case _ of
    Just { head, tail } -> Ref.write tail inbox.pending *> taking (Right head)
    Nothing -> Ref.write (Just (taking <<< Right)) inbox.waiter
  pure nonCanceler

befalling :: Session -> String -> Aff Unit
befalling session ref = makeAff \done -> session.befall ref (\_ -> done (Right unit)) $> nonCanceler

-- | A whole conversation: the opening turn, then a turn for each thing
-- | the person says, in the order heard, and a turn of the
-- | application's own each time a report is written while nobody
-- | speaks. Between turns it keeps the driver's watch. Each `waits`
-- | available when a turn ends in which something was said, or when
-- | the person begins to speak, befalls once its time has passed with
-- | neither happening again; a `waits` that has befallen does not
-- | befall again before one of them does. When the person leaves,
-- | every `loses` available then befalls, in document order, and the
-- | conversation is over when the last has settled.
-- | What the person says while a turn is under way waits for it to
-- | end, unless it cut the App's words off, which ends the turn.
conversation :: forall content. Driver content -> Aff Unit
conversation driver = do
  inbox <- liftEffect $ { pending: _, waiter: _ } <$> Ref.new [] <*> Ref.new Nothing
  timing <- liftEffect $ Ref.new []
  liftEffect do
    driver.channel.hears (arrive inbox <<< match { said: \words -> .said words, stirred: \_ -> .stirred {}, left: \_ -> .left {} })
    driver.session.wakes (arrive inbox (.woken {}))
  let
    unwatch = liftEffect (Ref.read timing <* Ref.write [] timing) >>= traverse_ (killFiber (error "The watch is over."))
    -- a watch replaces the one before it
    watch round = unwatch *> liftEffect do
      watched <- driver.session.watched
      for_ watched \{ ref, for } -> for # match
        { silence: \{ ms } -> launchAff (delay (Milliseconds ms) *> liftEffect (arrive inbox (.passed { round, ref }))) >>= \timer -> Ref.modify_ (_ <> [ timer ]) timing
        , leaving: \_ -> pure unit
        }
    -- a turn in which something was said starts the watch again
    after state remarks
      | Array.length remarks > Array.length state.remarks = watch (state.round + 1) *> held { remarks, round: state.round + 1 }
      | otherwise = held state
    held state = await inbox >>= match
      { said: \words -> if trim words == "" then held state else turn driver state.remarks (.said words) >>= after state
      , stirred: \_ -> watch (state.round + 1) *> held state { round = state.round + 1 }
      , woken: \_ -> turn driver state.remarks (.reported {}) >>= after state
      , passed: \{ round, ref } -> when (round == state.round) (befalling driver.session ref) *> held state
      , left: \_ -> do
          unwatch
          watched <- liftEffect driver.session.watched
          for_ watched \{ ref, for } -> for # match { silence: \_ -> pure unit, leaving: \_ -> befalling driver.session ref }
      }
  remarks <- turn driver [] (.opened {})
  watch 0
  held { remarks, round: 0 }
