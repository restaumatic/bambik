-- | `PUI Chat`: the algebra instantiated for a party that reads text and
-- | answers in text — an LLM — beside `PUI Web`, where the party looks at
-- | a page and points. Nothing of `PUI` changes: `Chat` is one more
-- | construction monad with the three host classes (`Scoped`,
-- | `Interacting`, `Hosting`), and every leaf below is one of `PUI`'s leaf
-- | protocols over it, as every web leaf is.
-- |
-- | **The chat layer's words.** The **document** is what a mounted
-- | application holds for the LLM to read: **lines** of text and
-- | **offers**, in code order. A line is text a component writes and
-- | keeps current. An offer is one thing the LLM may do, listed where it
-- | stands: a **ref** the session gives it, a **role** (`button`,
-- | `textbox`, `checkbox`, `radiogroup`), its label and the value it
-- | holds. A leaf's label is the copy the offer carries: `button
-- | @"Count"` reads `[e1] button "Count"`. A **session** is one mounted
-- | application as the LLM meets it — `present` reads the document,
-- | `perform` takes up an offer. The **person** is whoever the LLM
-- | speaks with, and for. **Speech** is words one of the two says to the
-- | other, and it is no offer: it has no ref and stands in no list. The
-- | session takes it as an edit — `hear` the person's words, `say` the
-- | LLM's — of the fields the speech editors `heard` and `said` hold. A
-- | **driver** is whatever stands between a session, an LLM and a
-- | person: the loop that sends the document and carries the calls and
-- | the words back. It is no part of this module, which has no transport
-- | (guardrails L14): `Session` is all a driver needs.
-- |
-- | **A document is a whole context.** `looped` feeds the whole state at
-- | every turn, so what `present` reads is never a change to an earlier
-- | reading: it is all the application holds for the LLM, complete. A
-- | driver can therefore send the LLM that document and nothing else,
-- | each time anew, and keep no transcript: nothing the LLM read earlier,
-- | and may no longer be so, stays before it. What the LLM is to know
-- | from one reading to the next is then state like any other (guardrails
-- | L14), the conversation first: fields the speech editors write, which
-- | the application keeps and narrates as it does every other field. How
-- | much of a conversation is kept is the application's to decide.
-- |
-- | **The four arrows, as the LLM meets them.**
-- |
-- | - narration, `}{` — the lines: `text`, `textAt`, `staticText`; the
-- |   editors, which are offers that hold a value (`textbox`,
-- |   `checkbox`, `radiogroup` of `radio`); and the speech editors
-- |   `heard` and `said`, which hold what was said last;
-- | - interaction, `}[` — the offers that hold none: `button`;
-- | - transaction, `][` — `PUI.action` over the slot `working`, and the
-- |   **question** `confirmed`, which waits for the LLM as a dialog
-- |   waits for a person;
-- | - conclusion, `]{` — `status`, a case said once.
-- |
-- | The framing words `heading`, `paragraph`, `list` and `item` shape the
-- | lines; `group @l` is the labelled group over one sub-record of the
-- | state; the panes are `PUI`'s, re-exported.
-- |
-- | **Laws of the session.**
-- |
-- | - **code order is document order** — a line or an offer stands in
-- |   the narration where its word stands in the pipeline;
-- | - **current** — `present` reads the document as it is then; reading
-- |   feeds nothing and emits nothing;
-- | - **said once** — a status is in the `statuses` of the first
-- |   `present` after its case and in no later one;
-- | - **availability** — an offer is listed in `interactions` exactly
-- |   while it is attached (panes, collections), has been fed (arming),
-- |   is not withheld, and no question is open that it stands outside;
-- |   `perform` on any other ref, or with a value a `radiogroup` does not
-- |   list, is refused and emits nothing;
-- | - **speech** — `hear` hands its words to every attached `heard`
-- |   editor, `say` to every attached `said` one, as an edit of the
-- |   field; where none is attached it is refused and emits nothing. No
-- |   speech editor is listed in `interactions`, and an open question
-- |   does not close one: a question is put to the person in speech;
-- | - **settled** — the continuation of `perform`, `hear` and `say` runs
-- |   once, when what it started is over or, for `perform`, a question
-- |   has opened, so the document a driver reads next is the one it left.
-- |
-- | **Leaf protocols** are `PUI`'s, unchanged: `button` is `eventLeaf`
-- | (arming, one emission at a time), the editors and the speech editors
-- | `recordToRecordLeaf` (every feed echoed, a report read off the
-- | host), `radio` `optionLeaf`, `confirmed` `confirmedOver` over a
-- | `Modal`, `status` `statusOver`. An editor's report is over when the
-- | answer of its emission is (guardrails L1), which is how an edit with
-- | consequences (`# edits @l`) settles.
module PUI.Chat
  ( Chat
  , Session
  , Presentation
  , Available
  , Outcome
  , body
  , mounted
  , module Panes
  , text
  , textAt
  , staticText
  , heading
  , paragraph
  , list
  , item
  , group
  , heard
  , said
  , textbox
  , checkbox
  , radiogroup
  , radio
  , button
  , working
  , confirmed
  , status
  , status'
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
import Data.Tuple (fst, snd)
import Data.Variant (case_, inj, match)
import Effect (Effect)
import Effect.Aff (attempt, launchAff_)
import Effect.Class (class MonadEffect, liftEffect)
import Effect.Ref as Ref
import PUI (awaited, inCase, inCaseAt, provided, providedAt) as Panes
import PUI (class Collected, class Hosting, class Interacting, class Scoped, Answer, Decoration, Gesture(..), Modal, Ocular, PUI(..), Registration, Scope, ScopeState(..), begun, cancelScope, confirmedOver, eventLeaf, gestures, newScope, optionLeaf, recordToRecordLeaf, resumeScope, scopeActive, statusOver, statusOver', suspendScope, variantToVariantLeaf)
import Prim.Row (class Cons)
import Record as Record
import Type.Proxy (Proxy(..))

-- The document

data Node
  = Line (Ref.Ref String)
  | Offered Offer
  | Group Grouping

type Grouping = { id :: Int, framing :: Framing, present :: Ref.Ref Boolean, children :: Ref.Ref (Array Node) }

-- how a group's lines are laid out: one under another, joined into one
-- line after a prefix, or set apart as a question
data Framing = Block | Inline String | Asking

type Offer =
  { ref :: String
  , role :: String
  , label :: String
  , value :: Ref.Ref String
  , options :: Ref.Ref (Array String)
  , armed :: Ref.Ref Boolean
  , withheld :: Ref.Ref Boolean
  , taken :: Ref.Ref (String -> Effect Unit)
  }

-- what the session keeps across the whole document: groups and refs
-- given, statuses not yet presented, offers withheld, runs out (a slot's
-- and an editor's report alike), questions open, the continuations
-- waiting and what each waits for, and the speech editors of either party
type Desk =
  { ids :: Ref.Ref Int
  , refs :: Ref.Ref Int
  , statuses :: Ref.Ref (Array String)
  , withheld :: Ref.Ref Int
  , running :: Ref.Ref Int
  , asking :: Ref.Ref Int
  , waiting :: Ref.Ref (Array { ready :: Effect Boolean, continue :: Effect Unit })
  , heard :: Ref.Ref (Array Voice)
  , said :: Ref.Ref (Array Voice)
  }

-- a speech editor as the session reaches it: whether it is attached, and
-- the edit that takes the words
type Voice = { attached :: Effect Boolean, take :: String -> Effect Unit }

type Building =
  { into :: Ref.Ref (Array Node) -- the group being built
  , last :: Maybe Offer -- the offer built last (`Interacting`'s host node)
  , radios :: Maybe { offer :: Offer, picks :: Ref.Ref (Array (Effect Unit)) } -- the radiogroup being built
  , scope :: Scope
  , desk :: Desk
  }

-- | The construction monad of `PUI Chat`: builds the document, keeping
-- | track of the group being built and the offer built last.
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

-- | The offer built last is the host node: a `Click` is the LLM taking
-- | it up, and withholding it takes it off the interactions listed. A
-- | document has no double click and no focus, so neither ever reports.
instance Interacting Chat where
  gestured gesture = do
    desk <- gets _.desk
    gets _.last <#> case gesture, _ of
      Click, Just offer ->
        { listen: \taken -> Ref.write (const taken) offer.taken
        , withhold: \on -> do
            was <- Ref.read offer.withheld
            when (was /= on) do
              Ref.write on offer.withheld
              Ref.modify_ (if on then (_ + 1) else (_ - 1)) desk.withheld
              settle desk
        }
      _, _ -> { listen: \_ -> pure unit, withhold: \_ -> pure unit }
  focused = pure { focusInside: pure unit, onDeparture: \_ -> pure unit }

-- | A collection's item is a group of its own under the group the
-- | collection stands in, known to `PUI` by its number and built in a
-- | scope cancelled when it leaves; a pane's content is a group present
-- | while attached.
instance Hosting Chat Int where
  hosting (PUI w) = do
    building <- get
    pure
      { instantiate: do
          child <- newScope (Just building.scope) Active
          grouping <- grouped Block true building.desk
          register <- built building { into = grouping.children, last = Nothing, radios = Nothing, scope = child } w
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

offered :: String -> String -> Chat Offer
offered role label = do
  desk <- gets _.desk
  offer <- liftEffect do
    ref <- Ref.modify (_ + 1) desk.refs
    { ref: "e" <> show ref, role, label, value: _, options: _, armed: _, withheld: _, taken: _ }
      <$> Ref.new ""
      <*> Ref.new []
      <*> Ref.new false
      <*> Ref.new false
      <*> Ref.new (\_ -> pure unit)
  placed (Offered offer)
  modify_ _ { last = Just offer }
  pure offer

-- The session

-- | One mounted application as the LLM meets it. `present` reads the
-- | document; `perform` takes up the offer `ref` names with `value` — the
-- | text for a `textbox`, the option for a `radiogroup`, ignored by a
-- | `button` and a `checkbox`; `hear` takes what the person said to the
-- | LLM and `say` what the LLM says to the person. Each of the three runs
-- | its continuation when the session has settled (the module header's
-- | laws).
type Session =
  { present :: Effect Presentation
  , perform :: { ref :: String, value :: String } -> (Outcome -> Effect Unit) -> Effect Unit
  , hear :: String -> (Outcome -> Effect Unit) -> Effect Unit
  , say :: String -> (Outcome -> Effect Unit) -> Effect Unit
  }

-- | How the session answered: it took what it was given, or refused it
-- | and says why.
type Outcome = [ performed :: {}, refused :: String ]

-- | The document as read: the `narration`, every line and offer in
-- | code order; the `statuses` said since the last reading; and the
-- | `interactions` available now, each as its narration line names it.
type Presentation = { narration :: String, statuses :: Array String, interactions :: Array Available }

-- | An offer available now: `options` is what a `radiogroup` takes, and
-- | empty for every other role.
type Available = { ref :: String, role :: String, label :: String, value :: String, options :: Array String }

type Reading = { lines :: Array String, offers :: Array Offer }

-- `open` says whether offers here can be taken up: everywhere while no
-- question is open, inside the open questions while one is
reading :: Boolean -> Node -> Effect Reading
reading open = case _ of
  Line line -> Ref.read line <#> \copy -> { lines: if copy == "" then [] else [ copy ], offers: [] }
  Offered offer -> do
    value <- Ref.read offer.value
    options <- Ref.read offer.options
    available <- (open && _) <$> ((&&) <$> Ref.read offer.armed <*> (not <$> Ref.read offer.withheld))
    let
      held = case offer.role of
        "button" -> ""
        "textbox" -> ": " <> show value
        "radiogroup" -> ": " <> value <> " (one of " <> joinWith ", " options <> ")"
        _ -> ": " <> value
      named = offer.role <> " " <> show offer.label <> held
    pure
      if available then { lines: [ "[" <> offer.ref <> "] " <> named ], offers: [ offer ] }
      else { lines: [ named <> " (unavailable)" ], offers: [] }
  Group grouping -> do
    present <- Ref.read grouping.present
    if not present then pure mempty
    else do
      let inside = case grouping.framing of
            Asking -> true
            _ -> open
      { lines, offers } <- Ref.read grouping.children >>= traverse (reading inside) <#> fold
      pure
        { offers
        , lines: case grouping.framing of
            Block -> lines
            Inline prefix -> if Array.null lines then [] else [ prefix <> joinWith " " lines ]
            Asking -> map ("> " <> _) lines
        }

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

-- no run is out: what a speech started is over, whether or not a
-- question is open
quiet :: Desk -> Effect Boolean
quiet desk = (_ == 0) <$> Ref.read desk.running

settle :: Desk -> Effect Unit
settle desk = do
  waiting <- Ref.read desk.waiting
  { yes, no } <- partitioned waiting
  Ref.write no desk.waiting
  for_ yes _.continue
  where
  partitioned waiting = do
    ready <- traverse _.ready waiting
    let marked = Array.zip ready waiting
    pure { yes: map snd (Array.filter fst marked), no: map snd (Array.filter (not <<< fst) marked) }

-- run `continue` once `ready` holds: now, or at the `settle` that finds it so
awaiting :: Desk -> Effect Boolean -> Effect Unit -> Effect Unit
awaiting desk ready continue = ready >>= if _ then continue else Ref.modify_ (_ <> [ { ready, continue } ]) desk.waiting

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

-- | Mount the app as a session — the one call an application makes:
-- | `body $ … # looped # with freshCount # closed` (counter). Like every
-- | vocabulary's `body` it demands `PUI Chat {} []`, feeds `{}` once
-- | after registration and listens with `case_` (guardrails L7); unlike
-- | a page, a document stands nowhere a driver could find it, so the
-- | session is handed back.
body :: PUI Chat {} [] -> Effect Session
body app = mounted (begun >>> app)

-- | Mount a component closed to `[] → []` as a session: registered and
-- | never fed. `body app` is `mounted (begun >>> app)`.
mounted :: PUI Chat [] [] -> Effect Session
mounted (PUI ui) = do
  desk <- { ids: _, refs: _, statuses: _, withheld: _, running: _, asking: _, waiting: _, heard: _, said: _ }
    <$> Ref.new 0
    <*> Ref.new 0
    <*> Ref.new []
    <*> Ref.new 0
    <*> Ref.new 0
    <*> Ref.new 0
    <*> Ref.new []
    <*> Ref.new []
    <*> Ref.new []
  root <- Ref.new []
  scope <- newScope Nothing Active
  register <- built { into: root, last: Nothing, radios: Nothing, scope, desk } ui
  void $ register case_
  pure
    { present: do
        { lines, offers } <- read desk root
        statuses <- Ref.read desk.statuses
        Ref.write [] desk.statuses
        interactions <- for offers \offer ->
          { ref: offer.ref, role: offer.role, label: offer.label, value: _, options: _ }
            <$> Ref.read offer.value
            <*> Ref.read offer.options
        pure { narration: joinWith "\n" lines, statuses, interactions }
    , perform: \{ ref, value } continue -> do
        { offers } <- read desk root
        found <- for (Array.find (\offer -> offer.ref == ref) offers) \offer -> { offer, options: _ } <$> Ref.read offer.options
        case found of
          Nothing -> continue (refused ("No interaction " <> ref <> " is available now."))
          Just { offer, options }
            | offer.role == "radiogroup" && not (value `elem` options) ->
                continue (refused (show value <> " is no option of " <> ref <> ": it takes one of " <> joinWith ", " options <> "."))
            | otherwise -> do
                taken <- Ref.read offer.taken
                taken value
                awaiting desk (settled desk) (continue performed)
    , hear: spoken desk desk.heard "Nobody here hears the person: the application has no `heard` editor attached."
    , say: spoken desk desk.said "Nothing here takes what is said to the person: the application has no `said` editor attached."
    }
  where
  performed = inj (Proxy @"performed") {}
  refused = inj (Proxy @"refused")
  spoken desk voices nobody words continue = do
    attached <- Ref.read voices >>= traverse (\editor -> { editor, attached: _ } <$> editor.attached) <#> Array.filter _.attached
    if Array.null attached then continue (refused nobody)
    else do
      for_ attached \{ editor } -> editor.take words
      awaiting desk (quiet desk) (continue performed)

-- Lines

-- | A line that follows the row: `heading $ text countLine` (counter).
-- | Copy is a function, as in every vocabulary (guardrails L17); a field
-- | read as stored is `textAt @l`. A display: the row it reads is the
-- | row it emits.
text :: forall r. ({ | r } -> String) -> PUI Chat { | r } { | r }
text = textLeaf

-- | `text` of one field read as it is stored (`textAt @"title"`).
textAt :: forall @l b r. IsSymbol l => Cons l String b r => PUI Chat { | r } { | r }
textAt = text (Record.get (Proxy @l))

textLeaf :: forall a. (a -> String) -> PUI Chat a a
textLeaf line = PUI do
  copy <- liftEffect $ Ref.new ""
  placed (Line copy)
  pure $ recordToRecordLeaf { show: \a -> Ref.write (line a) copy, held: pure false, reports: \_ -> pure unit, read: pure }

-- | Copy that is part of the structure: a line in the document before,
-- | and whatever, any state. `identity` at any row.
staticText :: forall r. String -> PUI Chat { | r } { | r }
staticText copy = PUI do
  line <- liftEffect $ Ref.new copy
  placed (Line line)
  pure pure

framed :: Framing -> Decoration (PUI Chat)
framed framing (PUI w) = PUI (_.result <$> within framing true w)

-- | What the document is about, or a section of it: its content joined
-- | into one line, marked `# `.
heading :: Ocular (PUI Chat)
heading = framed (Inline "# ")

-- | A run of text: its content joined into one line.
paragraph :: Ocular (PUI Chat)
paragraph = framed (Inline "")

-- | A list of `item`s — a collection's place.
list :: forall a b. Collected a => Collected b => PUI Chat a b -> PUI Chat a b
list = framed Block

-- | One item of a `list`: its content joined into one line, marked `- `.
item :: Ocular (PUI Chat)
item = framed (Inline "- ")

-- | A **labelled group** — the contract is `PUI.Web.MDC2.group`'s:
-- | `group @l w` writes the label as a heading and nests `w`'s row under
-- | field `l`. A transaction inside it answers with the sub-record, so
-- | the rest of the state stays as last fed: what a question asked
-- | inside one group leaves, when it is decided, does not undo what was
-- | said meanwhile in another. Derived, not primitive:
-- |
-- | ```
-- | group @l w = heading (staticText l) >>> focusField @l w
-- | ```
group
  :: forall @l f f' b s t
   . IsSymbol l
  => Cons l f b s
  => Cons l f' b t
  => PUI Chat f f'
  -> PUI Chat { | s } { | t }
group w = (heading $ staticText (reflectSymbol (Proxy @l))) >>> focusField @l w

-- Speech

-- | What the person said last: the editor of a `String` field whose
-- | edits are the person's words, as the session `hear`s them (`heard
-- | @"Guest" # edits @"Guest spoke"`, the transaction of the case adding
-- | the words to the conversation the state keeps). It writes no line
-- | and is no offer: what the document tells of the conversation is a
-- | `text` line's to say.
heard :: forall @l r b. IsSymbol l => Cons l String b r => PUI Chat { | r } { | r }
heard = focusField @l (voice _.heard)

-- | What the LLM said to the person last: `heard`'s mirror, edited by
-- | what the session is given to `say`.
said :: forall @l r b. IsSymbol l => Cons l String b r => PUI Chat { | r } { | r }
said = focusField @l (voice _.said)

voice :: (Desk -> Ref.Ref (Array Voice)) -> PUI Chat String String
voice voices = PUI do
  { desk, scope } <- get
  words <- liftEffect $ Ref.new ""
  pure $ edited desk
    { show: \value -> Ref.write value words
    , reports: \report -> Ref.modify_ (_ <> [ { attached: scopeActive scope, take: \value -> Ref.write value words *> report } ]) (voices desk)
    , read: \_ -> Ref.read words
    }

-- Offers

-- | The LLM asks for something by name: case `l` leaves carrying the row
-- | the offer was last fed (`button @"Count"`). An interaction, `}[`:
-- | unavailable until it has been fed, and while what taking it up
-- | started is still running.
button :: forall @l r v. IsSymbol l => Cons l { | r } () v => PUI Chat { | r } [ | v ]
button = eventLeaf @l $ PUI do
  offer <- offered "button" (reflectSymbol (Proxy @l))
  pure \prop -> pure \fed -> Ref.write true offer.armed *> prop fed

-- | The editor of a `String` field: the offer holds the field and takes
-- | a new text for it (`textbox @"Todo"`).
textbox :: forall @l r b. IsSymbol l => Cons l String b r => PUI Chat { | r } { | r }
textbox = focusField @l $ PUI do
  desk <- gets _.desk
  offer <- offered "textbox" (reflectSymbol (Proxy @l))
  pure $ edited desk
    { show: \value -> Ref.write value offer.value *> Ref.write true offer.armed
    , reports: \report -> Ref.write (\value -> Ref.write value offer.value *> report) offer.taken
    , read: \_ -> Ref.read offer.value
    }

-- | The editor of a `Boolean` field: the offer holds `checked` or
-- | `unchecked`, and taking it up turns it over (`checkbox @"Done"`).
checkbox :: forall @l r b. IsSymbol l => Cons l Boolean b r => PUI Chat { | r } { | r }
checkbox = focusField @l $ PUI do
  desk <- gets _.desk
  offer <- offered "checkbox" (reflectSymbol (Proxy @l))
  pure $ edited desk
    { show: \on -> Ref.write (if on then checked else "unchecked") offer.value *> Ref.write true offer.armed
    , reports: \report -> Ref.write (\_ -> Ref.modify_ (\value -> if value == checked then "unchecked" else checked) offer.value *> report) offer.taken
    , read: \_ -> (_ == checked) <$> Ref.read offer.value
    }
  where
  checked = "checked"

-- | One choice out of a fixed list: the editor of a field holding a
-- | variant, over `radio` leaves merged `OneOf.do`. The offer holds the
-- | case picked and takes one of its options.
radiogroup :: forall @l w b r. IsSymbol l => Cons l [ | w ] b r => PUI Chat [ | w ] [ | w ] -> PUI Chat { | r } { | r }
radiogroup (PUI options) = focusField @l $ PUI do
  offer <- offered "radiogroup" (reflectSymbol (Proxy @l))
  picks <- liftEffect $ Ref.new []
  liftEffect $ Ref.write
    ( \option -> do
        known <- Ref.read offer.options
        when (option `elem` known) do
          Ref.write option offer.value
          Ref.read picks >>= sequence_
    )
    offer.taken
  outer <- gets _.radios
  modify_ _ { radios = Just { offer, picks } }
  register <- options
  modify_ _ { radios = outer, last = Just offer }
  pure \prop -> register prop <#> \leg fed -> Ref.write "" offer.value *> Ref.write true offer.armed *> leg fed

-- | One option of a `radiogroup`, named by its case.
radio :: forall @c v b o. IsSymbol c => Cons c {} () v => Cons c {} b o => PUI Chat [ | v ] [ | o ]
radio = PUI do
  let option = reflectSymbol (Proxy @c)
  gets _.radios <#> case _ of
    Nothing -> optionLeaf @c { show: pure unit, reports: \_ -> pure unit, picked: pure false }
    Just { offer, picks } -> \prop -> do
      Ref.modify_ (_ <> [ option ]) offer.options
      optionLeaf @c
        { show: Ref.write option offer.value
        , reports: \report -> Ref.modify_ (_ <> [ report ]) picks
        , picked: (_ == option) <$> Ref.read offer.value
        }
        prop

-- Transactions and conclusions

-- | A run's slot (`working # action @"Count" increment`): the session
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

-- | The **question**: the confirming `][` leaf — `focusCase @l` over a
-- | group absent until case `l` opens it, its content fed the payload,
-- | with two offers: one captioned by the case, re-emitting it with the
-- | row the content answered, and "Cancel", consuming it; every other
-- | case passes. While it is open only its offers are available, and
-- | `perform` has settled: the LLM reads the question and answers it,
-- | by itself or after asking whoever it speaks for.
confirmed :: forall @l r b v. IsSymbol l => Cons l { | r } b v => PUI Chat { | r } { | r } -> PUI Chat [ | v ] [ | v ]
confirmed = confirmedOver @l question

question :: forall r. Modal Chat r
question { title, decide, cancel } (PUI content) = PUI do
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
    , cancels: \cancelled -> for_ result.cancelling \offer -> Ref.write (const cancelled) offer.taken
    , dismissed: \_ -> pure unit
    }
  where
  answering label = do
    offer <- offered "button" label
    liftEffect $ Ref.write true offer.armed
    pure offer

-- | What was just done, said once: the case's label is a status of the
-- | next `present`, and its payload is emitted untouched (`status @"Card
-- | charged"`). A `]{` leaf; `status'` says a line of the payload.
status :: forall @l a v. IsSymbol l => Cons l a () v => PUI Chat [ | v ] a
status = statusOver @l stated

status' :: forall @l a v. IsSymbol l => Cons l a () v => (a -> String) -> PUI Chat [ | v ] a
status' = statusOver' @l stated

stated :: forall a r. (a -> String) -> PUI Chat a { | r }
stated line = PUI do
  desk <- gets _.desk
  pure \_ -> pure \a -> Ref.modify_ (_ <> [ line a ]) desk.statuses $> pure unit
