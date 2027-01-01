-- | The HTML vocabulary — one name per HTML element, plus a leaf over each
-- | of HTML's native form controls.
-- |
-- | **Elements** (`div`, `p`, `ul`, `li`, `a`, `table`, `h1`–`h6`, ...) wrap
-- | content; `fieldset` with its `legend` is the platform's own grouping
-- | surface, and `group @l` is the labelled group over it. **The leaves over native form controls** are the places a plain-HTML screen takes a
-- | value: `input` and `textArea` edit a string, `select`/`rangeInput` a
-- | choice and a bounded quantity, `progress` shows a fraction, `output`
-- | tells a case, `button` reports a click. `hr` is fixed decoration,
-- | and `body` mounts the finished screen.
-- |
-- | **The list elements are collections** (`ul`, `ol`, `dl`, `tbody`):
-- | each takes the key of an item as its type argument, a function that
-- | reads the rows off the row fed, and the line of one item as its
-- | content (`ul @"number" lapRows $ li $ …`), so the element is what says
-- | its rows are an `Array`, as `input` says its field holds a `String`.
-- | Its `…At` sibling takes the field that holds the array instead and
-- | writes an item's emission back to it (`ulAt @"number" @"orders" $ li $
-- | …`), as `textAt` is `text`'s; `ulNested` is the list of a structure
-- | nested in itself. A list written by hand is a list over rows the
-- | business module names. A collection under any other element is
-- | written with `PUI`'s trailing words (`… # focusArrayField @l @t`).
-- |
-- | Everything that names no element — the decorations, the text leaves,
-- | the pointer interactions, the panes, the facts of the host and the
-- | structure builders — lives in the parent module, `PUI.Web`, shared
-- | with SVG and the design systems.
module PUI.Web.HTML
  ( confirmed
  , confirmed'
  , modal
  , a
  , article
  , aside
  , body
  , mounted
  , button
  , blockquote
  , code
  , dd
  , div
  , dl
  , dlAt
  , dt
  , em
  , fieldset
  , footer
  , h1
  , h2
  , h3
  , h4
  , h5
  , h6
  , header
  , hr
  , i
  , img
  , input
  , inPlaceInput
  , filePicked
  , group
  , label
  , legend
  , li
  , ol
  , olAt
  , option
  , indeterminateLinearProgress
  , output
  , output'
  , p
  , progress
  , rangeInput
  , section
  , select
  , selectUnpicked
  , selectOptional
  , span
  , strong
  , table
  , tbody
  , tbodyAt
  , td
  , textArea
  , th
  , thead
  , tr
  , ul
  , ulAt
  , ulNested
  )
  where

import Prelude hiding (div)

import Control.Monad.State (gets)
import Data.Foldable (for_)
import Data.Traversable (for)
import Data.Maybe (Maybe(..), fromMaybe, isNothing)
import Data.Number (fromString) as Number
import Data.Symbol (class IsSymbol, reflectSymbol)
import Data.Variant (case_, inj, match)
import Effect (Effect)
import Effect.Class (liftEffect)
import Prim.Row (class Cons)
import Type.Proxy (Proxy(..))
import Data.Profunctor.Row (focusCase, focusField)
import Data.Newtype (class Newtype, un)
import Data.Variant.Distribute (class Distributed)
import Prim.RowList (class RowToList)
import PUI (atArrayNested, focusArrayField, focusArrayOf, tellingLeaf, begun, recordToVariantLeaf, Ocular, PUI(..), recordToRecordLeaf, variantToVariantLeaf, optionLeaf, optionOver, source, variantToRecordLeaf, variantToRecordLeaf', confirmedOver, waitingOver)
import PUI.Web (gestures, departures, onClosed, chrome, fieldLeaf, staticHTML, Web, adoptHostDiagnostics, onFilePicked, attribute, documentBody, el, element, getValue, isFocused, listenNode, runDomInNode, removeAttribute, setAttribute, setValue, staticText, statusText, separating, invokeMethod, showModalOnce, (:=), (:=>))

-- UIs

-- | A single-line input of the given `type` ("text", "number",
-- | "email", ...), label-indexed at the `String` field it edits: shows the
-- | string it is given, reports every keystroke, and stamps its label as
-- | the host `name` (`input @"Celsius" "text"`, temperature-converter). The
-- | floor has no caption of its own, so a caption is a sibling
-- | `label $ staticText`. Typing is never interrupted: while the field has
-- | focus, values arriving from elsewhere are not written into it, and it
-- | picks the state up again the moment it loses focus.
input :: forall @l r b. IsSymbol l => Cons l String b r => String -> PUI Web { | r } { | r }
input type_ = fieldLeaf @l $ "type" := type_ $ PUI do
  element "input" (pure unit)
  node <- gets _.sibling
  pure $ recordToRecordLeaf
    { show: setValue node
    , held: isFocused node
    , reports: listenNode node "input"
    , read: \_ -> getValue node
    }

-- | The **in-place text input** of a grid or a list — a sheet's cell
-- | while it is edited: `input @k` over field `k`, its edits kept until
-- | the user leaves it (a click elsewhere, Tab, Enter), when the row with
-- | field `k` as typed leaves as case `l`. Shown by a pane while its
-- | element is being edited, it takes the focus when shown
-- | (`inPlaceInput @"Formula entered" @"Formula" # providedAt @"editing"
-- | @"mode"`, cells). `}[`: a leaving is the commit.
inPlaceInput
  :: forall @l @k r b1 v
   . IsSymbol l
  => IsSymbol k
  => Cons k String b1 r
  => Cons l { | r } () v
  => PUI Web { | r } [ | v ]
inPlaceInput = span $ input @k "text" >>> departures @l

-- | A **file picker** — a capture, not an editor: the user supplies the
-- | file and the platform cannot be shown one, so it gives its field like a
-- | source (`PUI.source`) and is fed `{}` like one: `none` until a file is
-- | chosen, then `picked`
-- | with its name, size and MIME type. Label-indexed, `name` stamped.
filePicked
  :: forall @l r
   . IsSymbol l
  => Cons l [ picked :: { name :: String, size :: Number, mime :: String }, none :: {} ] () r
  => PUI Web {} { | r }
filePicked = "name" := reflectSymbol (Proxy @l) $ "type" := "file" $ PUI do
  element "input" (pure unit)
  node <- gets _.sibling
  un PUI (source @l (pure (inj (Proxy @"none") {})) \tell -> onFilePicked node (tell <<< inj (Proxy @"picked")))

-- | The multi-line `input` — same citizenship (label-indexed, `name`
-- | stamped) and same guarantee: typing is never interrupted by values
-- | arriving from elsewhere.
textArea :: forall @l r b. IsSymbol l => Cons l String b r => PUI Web { | r } { | r }
textArea = fieldLeaf @l $ PUI do
  element "textArea" (pure unit)
  node <- gets _.sibling
  pure $ recordToRecordLeaf
    { show: setValue node
    , held: isFocused node
    , reports: listenNode node "input"
    , read: \_ -> getValue node
    }

-- | One choice out of a fixed list — the native `<select>` of `option`
-- | leaves merged `OneOf.do`, with no decoration and no label of its
-- | own. The field holds the option itself; the siblings `selectUnpicked
-- | @l @c` (a choice owed) and `selectOptional @l @c @n` (a choice that may
-- | be left unmade) hold a variant. Every one is an editor: every feed is
-- | answered with the row, every pick stored.
select :: forall @l w b r. IsSymbol l => Cons l [ | w ] b r => PUI Web [ | w ] [ | w ] -> PUI Web { | r } { | r }
select options = fieldLeaf @l $ selectGroupOf false options

-- | `select` for a choice owed but not yet made: field `l` is a variant
-- | whose case `c` is the made choice, seeded at an unpicked case; nothing
-- | is checked until the user picks, and a pick cannot be taken back.
selectUnpicked :: forall @l @c w b1 v b r. IsSymbol l => IsSymbol c => Cons c [ | w ] b1 v => Cons l [ | v ] b r => PUI Web [ | w ] [ | w ] -> PUI Web { | r } { | r }
selectUnpicked options = fieldLeaf @l $ selectGroupOf false (focusCase @c options)

-- | `select` for a choice the user may leave unmade: field `l` is a variant
-- | whose case `c` is the made choice and case `n` none, seeded at `n`;
-- | an empty first option clears it, storing `n` again.
selectOptional :: forall @l @c @n w b1 b2 v b r. IsSymbol l => IsSymbol c => IsSymbol n => Cons c [ | w ] b1 v => Cons n {} b2 v => Cons l [ | v ] b r => PUI Web [ | w ] [ | w ] -> PUI Web { | r } { | r }
selectOptional options = fieldLeaf @l $ selectGroupOf true (blankEmits @n (focusCase @c options))

-- | One option of a `select`: a native `<option>` showing its case.
option :: forall @c v b o. IsSymbol c => Cons c {} () v => Cons c {} b o => PUI Web [ | v ] [ | o ]
option = optionOver @c $ PUI do
  let tag = reflectSymbol (Proxy @c)
  selectNode <- gets _.parent
  element "option" (chrome (staticText tag))
  optionNode <- gets _.sibling
  liftEffect $ setAttribute optionNode "value" tag
  pure $ optionLeaf
    { show: setValue selectNode tag
    , reports: listenNode selectNode "change"
    , picked: (_ == tag) <$> getValue selectNode
    }

-- The native `<select>` around the options, cleared before every feed so
-- a case that is no option's shows nothing picked; `blank` leads with an empty
-- option, the one a cleared optional select shows.
selectGroupOf :: forall w. Boolean -> PUI Web [ | w ] [ | w ] -> PUI Web [ | w ] [ | w ]
selectGroupOf blank options = el "select" $ PUI do
  selectNode <- gets _.parent
  when blank do
    element "option" (pure unit)
    noneNode <- gets _.sibling
    liftEffect $ setAttribute noneNode "value" ""
  reg <- un PUI options
  pure \prop -> reg prop <#> \leg fed -> setValue selectNode "" *> leg fed

-- The clearing of an optional select: picking the empty option emits `n`.
blankEmits :: forall @n b v. IsSymbol n => Cons n {} b v => PUI Web [ | v ] [ | v ] -> PUI Web [ | v ] [ | v ]
blankEmits options = PUI do
  selectNode <- gets _.parent
  reg <- un PUI options
  pure \prop -> do
    leg <- reg prop
    listenNode selectNode "change" do
      value <- getValue selectNode
      when (value == "") $ void $ prop (inj (Proxy @n) {})
    pure leg

-- | The native range slider (`<input type="range">`), with no decoration and no
-- | readout of its own, reporting while the user drags. The range is part
-- | of the quantity: `{ current, min, max, step }` is one value,
-- | so limits come from the data and can change while the app runs; `step`
-- | is `.discrete n` or `.continuous {}`.
rangeInput :: forall @l r b. IsSymbol l => Cons l { current :: Number, min :: Number, max :: Number, step :: [ discrete :: Number, continuous :: {} ] } b r => PUI Web { | r } { | r }
rangeInput = fieldLeaf @l $ "type" := "range" $ PUI do
  element "input" (pure unit)
  node <- gets _.sibling
  pure $ recordToRecordLeaf
    { show: \q -> do
        setAttribute node "min" (show q.min)
        setAttribute node "max" (show q.max)
        setAttribute node "step" (match { discrete: show, continuous: \_ -> "any" } q.step)
        setValue node (show q.current)
    , held: pure false
    , reports: listenNode node "input"
    , read: \q -> getValue node <#> \value -> q { current = fromMaybe q.current (Number.fromString value) }
    }

-- | The native `<progress>` gauge, `value` running 0 to 1. As much a gauge
-- | as a progress indicator — a quota, a share, a fraction elapsed —
-- | `progress progressFraction`: the value is a **function of the
-- | row** like every display's, since a fraction is derived (a ratio
-- | of fields), not a state field.
progress
  :: forall r
   . ({ | r } -> Number) -> PUI Web { | r } { | r }
progress f = PUI do
  element "progress" (pure unit)
  attribute "max" "1"
  node <- gets _.sibling
  pure $ tellingLeaf (\r -> setAttribute node "value" (show (f r)))

-- | What just happened, stated in place — the native `<output>`, HTML's
-- | element for the result of a user action: the floor's status, showing
-- | the latest case's label and keeping it on the page (plain
-- | HTML has nothing that dismisses itself). A `]{` leaf: it answers its
-- | case, emitting the payload untouched (`output @"Card charged"`, the
-- | case carrying the row emitted next); a status tells its case
-- | (guardrails L17). `output'` tells a line of that row.
output
  :: forall @l a v
   . IsSymbol l
  => Cons l a () v
  => PUI Web [ | v ] a
output = variantToRecordLeaf @l outputFace

output'
  :: forall @l a v
   . IsSymbol l
  => Cons l a () v
  => (a -> String)
  -> PUI Web [ | v ] a
output' = variantToRecordLeaf' @l outputFace

outputFace :: forall a r. (a -> String) -> PUI Web a { | r }
outputFace line = el "output" $ statusText line

-- TODO disable button after click?
-- | The **confirming `][` leaf** — see `PUI.Web.MDC2.confirmed`: `focusCase @l`
-- | over the modal, the `][` component of case `l`, its confirm button
-- | captioned by the case and re-emitting it with the row its content
-- | answered, a cancel consuming it, every other case passing. Over the native `<dialog>`, opened with `showModal`.
confirmed
  :: forall @l r b v
   . IsSymbol l
  => Cons l { | r } b v
  => PUI Web { | r } { | r }
  -> PUI Web [ | v ] [ | v ]
confirmed = confirmedOver @l (confirmingFace "Cancel")

-- | `confirmed` with options: `cancel:` captions its Cancel with the copy
-- | the screen speaks (`confirmed' @"Usuń danie" { cancel: "Nie, nie
-- | usuwaj dania" } $ …`, diner); the Cancel still consumes the case.
confirmed'
  :: forall @l r b v
   . IsSymbol l
  => Cons l { | r } b v
  => { cancel :: String }
  -> PUI Web { | r } { | r }
  -> PUI Web [ | v ] [ | v ]
confirmed' { cancel } = confirmedOver @l (confirmingFace cancel)

-- | The **modal** — see `PUI.Web.MDC2.modal`: the leaf with case `l`,
-- | showing it as its title and showing its payload until the user
-- | closes it with its "OK", which emits the case again; followed on
-- | a `stepped` line by `# acknowledged`. Over the native `<dialog>`.
modal
  :: forall @l r v b o
   . IsSymbol l
  => Cons l { | r } () v
  => Cons l { | r } b o
  => PUI Web { | r } { | r }
  -> PUI Web [ | v ] [ | o ]
modal = waitingOver @l waitingFace

-- the modal as a confirmation asks: no heading, the decision named by
-- the case, and a cancel
confirmingFace :: forall r. String -> String -> PUI Web { | r } { | r } -> PUI Web { | r } { | r }
confirmingFace cancel decide = modalFace { title: Nothing, decide, cancel: Just cancel }

-- the modal as a wait shows: headed by the case, closed by its "OK"
waitingFace :: forall r. String -> PUI Web { | r } { | r } -> PUI Web { | r } { | r }
waitingFace title = modalFace { title: Just title, decide: "OK", cancel: Nothing }

-- the modal the dialog leaves are built over: `variantToVariantLeaf`
-- over the native `<dialog>`, opened modal, an optional heading, the
-- content, an optional cancel button and the deciding button, named
-- by the heading or else by the decision; Escape closes the element by
-- itself, emitting nothing
modalFace
  :: forall r
   . { title :: Maybe String, decide :: String, cancel :: Maybe String }
  -> PUI Web { | r } { | r }
  -> PUI Web { | r } { | r }
modalFace { title, decide, cancel } content = PUI do
  { shown, cancelNode, decided } <- element "dialog" do
    for_ title \t -> chrome (h2 $ staticText t)
    shown <- un PUI (div $ content)
    cancelNode <- for cancel \c -> chrome (el "button" >>> "type" := "button" $ staticText c) *> gets _.sibling
    chrome (el "button" >>> "type" := "button" $ staticText decide)
    decided <- gestures
    pure { shown, cancelNode, decided }
  attribute "aria-label" (fromMaybe decide title)
  dialogNode <- gets _.sibling
  pure $ variantToVariantLeaf
    { open: showModalOnce dialogNode
    , close: invokeMethod "close" dialogNode
    , content: shown
    , reports: decided
    , cancels: \cancelled -> for_ cancelNode \node -> listenNode node "click" cancelled
    , dismissed: onClosed "close" dialogNode
    }

-- | A bare `<button>`, captioned by its label verbatim. It reports, as case
-- | `l`, that the user requested something, carrying the row it was being
-- | shown at the time: `button @"Count"`. An interaction, `}[`,
-- | disabled until it has been shown something (a click before any value
-- | arrived has nothing to report), and unavailable while a run its click
-- | fed is out.
button :: forall @l r v. IsSymbol l => Cons l { | r } () v => PUI Web { | r } [ | v ]
button = recordToVariantLeaf @l gestures $ el "button" >>> "disabled" :=> (\x -> if isNothing x then Just "true" else Nothing) $ staticText config.label
  where
  config = { label: reflectSymbol (Proxy @l) } :: { label :: String }

-- | A horizontal rule separating sections — fixed decoration, and the one
-- | element with nothing inside it, so it is written as a leaf rather than
-- | wrapped around content.
hr :: Ocular (PUI Web)
hr = separating (staticHTML "<hr>")

-- UIOculars

-- | The all-purpose box: grouping and layout where no other element carries
-- | meaning.
div :: Ocular (PUI Web)
div = el "div"

-- | The all-purpose inline wrapper: a run of text singled out for styling,
-- | inside a line rather than around it.
span :: Ocular (PUI Web)
span = el "span"

-- | Content beside the main content — a sidebar, a pull quote, a nav panel.
aside :: Ocular (PUI Web)
aside = el "aside"

-- | A self-contained piece of content — a post, a card's subject, an entry
-- | that would still make sense on its own.
article :: Ocular (PUI Web)
article = el "article"

-- | The introductory band of a page or a section: title, subtitle, the
-- | leaves that belong to what follows.
header :: Ocular (PUI Web)
header = el "header"

-- | The closing band of a page or a section: fine print, attribution,
-- | secondary links.
footer :: Ocular (PUI Web)
footer = el "footer"

-- | A thematic section of a page, the unit a heading introduces.
section :: Ocular (PUI Web)
section = el "section"

-- | The caption that belongs to a form control. Wrapping the form control makes the
-- | words part of its hit area, so clicking the text works the form control.
label :: Ocular (PUI Web)
label = el "label"

-- | A set of related form controls named by its `legend` — the platform's own
-- | grouping surface: the group role and the accessible name come from
-- | the element itself, so nothing is stamped. A fieldset whose content is
-- | one sub-record of the state is not a static but the labelled group,
-- | `group @l`.
fieldset :: forall r s. PUI Web { | r } { | s } -> PUI Web { | r } { | s }
fieldset = el "fieldset"

-- | The caption of a `fieldset`, written as its first line.
legend :: Ocular (PUI Web)
legend = el "legend"

-- | A **labelled group** — the contract is `PUI.Web.MDC2.group`'s:
-- | `group @l w` renders `w` in a `fieldset` whose `legend` is the label
-- | verbatim and nests `w`'s row under field `l`; the platform names a
-- | fieldset by its legend, so nothing is stamped. Derived, not primitive:
-- |
-- | ```
-- | group @l w = fieldset (legend >>> focusField @l w)
-- | ```
group
  :: forall @l f f' b s t
   . IsSymbol l
  => Cons l f b s
  => Cons l f' b t
  => PUI Web f f'
  -> PUI Web { | s } { | t }
group w = fieldset $ (legend $ staticText (reflectSymbol (Proxy @l))) >>> focusField @l w

-- | A picture. The source and alternative text are attributes:
-- | `"src" := url $ "alt" := "Cover" $ img …`.
img :: Ocular (PUI Web)
img = el "img"

-- | Strong importance — the words a reader must not miss, rendered bold.
strong :: Ocular (PUI Web)
strong = el "strong"

-- | Emphasis — a stress in the reading, rendered italic.
em :: Ocular (PUI Web)
em = el "em"

-- | Text that is code: a literal value, a command, an identifier, in a
-- | monospaced face.
code :: Ocular (PUI Web)
code = el "code"

-- | A quotation set apart from the surrounding text.
blockquote :: Ocular (PUI Web)
blockquote = el "blockquote"

-- | A paragraph — the default block of running text.
p :: Ocular (PUI Web)
p = el "p"

-- | An alternate voice or mood set off from the surrounding text — and, by
-- | long convention, the element icon fonts hang their glyphs on.
i :: Ocular (PUI Web)
i = el "i"

-- | A link. The destination is an attribute: `"href" := url $ a …`.
a :: Ocular (PUI Web)
a = el "a"

-- | An unordered list, a collection whose order carries no meaning: one
-- | item per row of the array a function reads off the row fed, each
-- | keyed by its field `l`, the item an `li` line fed its own row
-- | (`ul @"number" lapRows $ li $ …`). The array is derived, so nothing is
-- | written back and the row fed passes on: `focusArrayOf` inside the
-- | element, which is what says its rows are an `Array`.
ul :: forall @l k b1 b2 r1 r2 a. IsSymbol l => Cons l k b1 r1 => Cons l k b2 r2 => (a -> Array { | r1 }) -> PUI Web { | r1 } { | r2 } -> PUI Web a a
ul rows = el "ul" <<< focusArrayOf @l rows

-- | `ul` over the array the field `t` of the row fed holds
-- | (`ulAt @"number" @"orders" $ li $ …`). The array is written back whole
-- | when an item emits, the rest of the row carried: `focusArrayField`
-- | inside the element.
ulAt
  :: forall @l @t k b1 b2 b3 r1 r2 r3 r
   . IsSymbol l
  => IsSymbol t
  => Cons l k b1 r1
  => Cons l k b2 r2
  => Cons t (Array { | r1 }) b3 r3
  => Cons t (Array { | r2 }) b3 r
  => PUI Web { | r1 } { | r2 }
  -> PUI Web { | r3 } { | r }
ulAt = el "ul" <<< focusArrayField @l @t

-- | `ul` over an array of rows nested in their own kind, its items
-- | emitting cases: the list of a structure nested in itself, each
-- | case carrying the item under field `n` beside the row fed
-- | (`ulNested @"id" @"inside" @"subfolder" $ li $ …`; `atArrayNested`
-- | inside the element).
ulNested
  :: forall @l @t @n r e nt k b b1 v vl w
   . IsSymbol l
  => IsSymbol t
  => IsSymbol n
  => Newtype nt { | e }
  => Cons l k b e
  => Cons t (Array nt) b1 r
  => RowToList v vl
  => Distributed n r vl w
  => PUI Web { | e } [ | v ]
  -> PUI Web { | r } [ | w ]
ulNested = el "ul" <<< atArrayNested @l @t @n

-- | An ordered list, a collection where the numbering is part of the
-- | content (steps, a ranking): `ul`'s sibling, written the same way.
ol :: forall @l k b1 b2 r1 r2 a. IsSymbol l => Cons l k b1 r1 => Cons l k b2 r2 => (a -> Array { | r1 }) -> PUI Web { | r1 } { | r2 } -> PUI Web a a
ol rows = el "ol" <<< focusArrayOf @l rows

-- | `ol` over the array the field `t` holds, as `ulAt` is `ul`'s.
olAt
  :: forall @l @t k b1 b2 b3 r1 r2 r3 r
   . IsSymbol l
  => IsSymbol t
  => Cons l k b1 r1
  => Cons l k b2 r2
  => Cons t (Array { | r1 }) b3 r3
  => Cons t (Array { | r2 }) b3 r
  => PUI Web { | r1 } { | r2 }
  -> PUI Web { | r3 } { | r }
olAt = el "ol" <<< focusArrayField @l @t

-- | One item of a `ul` or `ol`.
li :: Ocular (PUI Web)
li = el "li"

-- | A description list: terms, each followed by its description, as bare
-- | `dt`/`dd` siblings — the one HTML list whose item is two elements
-- | and nothing wrapping them (both nodes move and leave with the key;
-- | reorder-html). A collection as `ul` is, over the array a function
-- | reads off the row fed (`dl @"id" tracks $ Semigroupoid.do { dt $ …; dd $ … }`).
dl :: forall @l k b1 b2 r1 r2 a. IsSymbol l => Cons l k b1 r1 => Cons l k b2 r2 => (a -> Array { | r1 }) -> PUI Web { | r1 } { | r2 } -> PUI Web a a
dl rows = el "dl" <<< focusArrayOf @l rows

-- | `dl` over the array the field `t` holds, as `ulAt` is `ul`'s
-- | (`dlAt @"id" @"Setlist" $ Semigroupoid.do { dt $ …; dd $ … }`).
dlAt
  :: forall @l @t k b1 b2 b3 r1 r2 r3 r
   . IsSymbol l
  => IsSymbol t
  => Cons l k b1 r1
  => Cons l k b2 r2
  => Cons t (Array { | r1 }) b3 r3
  => Cons t (Array { | r2 }) b3 r
  => PUI Web { | r1 } { | r2 }
  -> PUI Web { | r3 } { | r }
dlAt = el "dl" <<< focusArrayField @l @t

-- | A term of a `dl`.
dt :: Ocular (PUI Web)
dt = el "dt"

-- | The description of the `dt` before it.
dd :: Ocular (PUI Web)
dd = el "dd"

-- table elements get real oculars (not `staticHTML`): the raw-HTML parser
-- drops `tr`/`td`/`thead` fragments outside a table context

-- | A table: data in rows and columns, where the position of a value in the
-- | grid is what gives it meaning. Not for page layout.
table :: Ocular (PUI Web)
table = el "table"

-- | The table's header band, holding the row of `th` column headings.
thead :: Ocular (PUI Web)
thead = el "thead"

-- | The table's body, the rows of data: a collection as `ul` is, one
-- | `tr` line per row of the array a function reads off the row fed,
-- | keyed by `l` (`table $ tbody @"pair" quotes $ tr $ …`).
tbody :: forall @l k b1 b2 r1 r2 a. IsSymbol l => Cons l k b1 r1 => Cons l k b2 r2 => (a -> Array { | r1 }) -> PUI Web { | r1 } { | r2 } -> PUI Web a a
tbody rows = el "tbody" <<< focusArrayOf @l rows

-- | `tbody` over the array the field `t` holds, as `ulAt` is `ul`'s
-- | (`table $ tbodyAt @"pair" @"rates" $ tr $ …`).
tbodyAt
  :: forall @l @t k b1 b2 b3 r1 r2 r3 r
   . IsSymbol l
  => IsSymbol t
  => Cons l k b1 r1
  => Cons l k b2 r2
  => Cons t (Array { | r1 }) b3 r3
  => Cons t (Array { | r2 }) b3 r
  => PUI Web { | r1 } { | r2 }
  -> PUI Web { | r3 } { | r }
tbodyAt = el "tbody" <<< focusArrayField @l @t

-- | One row of a table.
tr :: Ocular (PUI Web)
tr = el "tr"

-- | A heading cell: the name of a column (or of a row), not a value.
th :: Ocular (PUI Web)
th = el "th"

-- | A data cell — one value in a table row.
td :: Ocular (PUI Web)
td = el "td"

-- | The page's top-level heading: what the screen *is*. One per screen.
h1 :: Ocular (PUI Web)
h1 = el "h1"

-- | A second-level heading — a major section of the screen.
h2 :: Ocular (PUI Web)
h2 = el "h2"

-- | A third-level heading — a subsection of an `h2`.
h3 :: Ocular (PUI Web)
h3 = el "h3"

-- | A fourth-level heading. Headings step down one level at a time; the
-- | rank is the outline, not the size (size is the design system's).
h4 :: Ocular (PUI Web)
h4 = el "h4"

-- | A fifth-level heading.
h5 :: Ocular (PUI Web)
h5 = el "h5"

-- | A sixth-level heading, the deepest rank.
h6 :: Ocular (PUI Web)
h6 = el "h6"

-- | Mount the app in the page's `<body>` — the one call an application
-- | makes: `body $ … # looped # with freshCount # closed` (counter). The plain-HTML
-- | floor's entry; every design-system module exports a `body` of the same
-- | signature that first dresses the page for its catalogue and then
-- | mounts here, so no vocabulary acts on the page at import time
-- | (guardrails L11). The app must be closed at both ends, `PUI Web {}
-- | []`, as a program is an `Effect Unit`: a `looped` left unprimed is a
-- | compile error here naming the missing fields, and a case left
-- | unheard is one at `closed` (L7). Nothing is discarded at mount: the
-- | listener is `case_`. Mounting
-- | registers the wiring and then feeds `{}` **once**, the terminal
-- | record's one value, before `body` returns: a `{}`-input display
-- | renders on that feed and a seed (`with`) answers it;
-- | `announce` has already answered at registration and, by Repetition
-- | at `{}`, has nothing more to say. That one feed is the cue
-- | `begun` at the application's head: `body` is `mounted` under it.
body :: PUI Web {} [] -> Effect Unit
body app = mounted (begun >>> app)

-- | Mount a component closed to `[] → []` in the page's `<body>`:
-- | registered and never fed — nothing can be, and nothing leaves. The
-- | host supplies no feed; whatever starts the component stands at its
-- | head as a cue, and the application is fed once per cue: `mounted $
-- | windowFocused @l >>> capture @l >>> ( … # closed )`, cues merged by
-- | `OneOf.do` (at-a-glance). `body app` is `mounted (begun >>> app)`. Every
-- | design-system module exports a `mounted` of the same signature that
-- | first dresses the page, as its `body` does.
mounted :: PUI Web [] [] -> Effect Unit
mounted ui = do
  adoptHostDiagnostics
  node <- documentBody
  runDomInNode node do
    reg <- un PUI ui
    liftEffect $ void $ reg case_

-- | The **indeterminate progress bar**: a status fed a run's `started` and
-- | `ended`, shown between them — what `PUI.action`'s slot dispatches
-- | (`indeterminateLinearProgress # action submit`). No label: it names no
-- | field and no case.
indeterminateLinearProgress :: PUI Web [ started :: {}, ended :: {} ] {}
indeterminateLinearProgress = PUI do
  element "progress" (pure unit)
  attribute "value" "0"
  attribute "style" hiddenStyle
  node <- gets _.sibling
  pure \_ -> pure $ (_ $> pure unit) <<< match
    { started: \_ -> removeAttribute node "value" *> setAttribute node "style" visibleStyle
    , ended: \_ -> setAttribute node "style" hiddenStyle *> setAttribute node "value" "0" }
  where
  visibleStyle = "width: 100%; min-width: 200px;"
  hiddenStyle = "width: 100%; min-width: 200px; visibility: hidden;"
