-- | The **Bootstrap** vocabulary (https://getbootstrap.com) — the CSS-only
-- | member of the family: Bootstrap ships a stylesheet, not components, so
-- | every leaf here is a native element (`<input>`, `<select>`,
-- | `<button>`) wearing the documented classes, with no custom elements,
-- | no foundation instances and no FFI beyond the toast's dismissal timer
-- | (`autoDismiss`, the one behaviour Bootstrap's own JS plugin would
-- | supply). Many of its names coincide with the Material modules';
-- | none has to (guardrails L20). Its gaps
-- | stay gaps: `sliderLive` only, no dialog.
-- |
-- | **The page must load** the Bootstrap 5 stylesheet. No scripts and no
-- | fonts — the design system rides the system font stack. Its `body` is
-- | `PUI.Web.HTML.body` under this vocabulary's name: the reboot needs
-- | nothing on the page body.
-- |
-- | The catalogue: `textField`, `sliderLive` and `toggleSwitch` to enter
-- | values, `select` to choose one, `button` to act, `toast` to say what
-- | happened, `progress` to show a figure, `card`,
-- | `listGroup`/`listGroupItem` and `badge` for structure, `body` to mount
-- | the app. Typography is deliberately absent: Bootstrap styles plain HTML,
-- | so the `PUI.Web.HTML` elements are the type scale.
module PUI.Web.Bootstrap
  ( badge
  , body
  , mounted
  , button
  , card
  , group
  , listGroup
  , listGroupAt
  , listGroupItem
  , option
  , indeterminateLinearProgress
  , progress
  , select
  , selectUnpicked
  , selectOptional
  , sliderLive
  , sliderLive'
  , textField
  , textField'
  , toast
  , toast'
  , toggleSwitch
  ) where

import Prelude hiding (div)

import Control.Monad.State (gets)
import Data.Int (round)
import Data.Maybe (fromMaybe)
import Data.Number (fromString) as Number
import Data.Number.Format (toString)
import Data.Variant (match) as Variant
import Effect (Effect)
import Effect.Class (liftEffect)
import Data.Newtype (un)
import PUI (focusArrayField, focusArrayOf, tellingLeaf, Ocular, PUI(..), recordToRecordLeaf, variantToRecordLeaf, variantToRecordLeaf', recordToVariantLeaf)
import Data.Profunctor.Row (focusCase, focusField)
import PUI.Web.HTML (div, h5, label, span)
import PUI.Web.HTML (body, mounted, option) as HTML
import PUI.Web (gestures, chrome, fieldLeaf, Web, attribute, autoDismiss, cl, el, element, getChecked, getValue, isFocused, listenNode, setAttribute, setChecked, setValue, staticText, text, statusText, uniqueId, (:=))
import Type.Proxy (Proxy(..))
import Prim.Row (class Cons)
import Data.Variant (inj)
import Data.Symbol (class IsSymbol, reflectSymbol)

-- Implementation notes — the reference above is the contract.
--
-- The leaf protocols are the MDC modules' (focus-guarded text field,
-- per-feed display echo, a selection editor answering every feed with its
-- row), over native elements. The `dimap` round-trip contract for editors
-- holds as in `PUI.Web.MDC2`.

-- UIs

-- | The **primary button** (`.btn.btn-primary`): on click it emits the
-- | row it was showing as its case, which captions it — `button @"Apply
-- | for the loan"`.
button :: forall @l r v. IsSymbol l => Cons l { | r } () v => PUI Web { | r } [ | v ]
button = let config = { label: reflectSymbol (Proxy @l) } :: { label :: String } in recordToVariantLeaf @l gestures $
  (el "button" >>> "type" := "button" $ staticText config.label) # cl "btn" # cl "btn-primary"

-- | The **text field** (`.form-control` under its `.form-label`): a
-- | single-line input editing field `l`. Shows the string it is given and
-- | reports each edit; typing is never interrupted by values arriving
-- | from elsewhere.
textField :: forall @l r b. IsSymbol l => Cons l String b r => PUI Web { | r } { | r }
textField = fieldLeaf @l $ inputLeaf (reflectSymbol (Proxy @l)) ""

-- | `textField` with a `hint` under it — a format or an example the label
-- | is not (`textField' @"Start date" { hint: "DD.MM.YYYY" }`), shown as
-- | Bootstrap's form text describing the input.
textField' :: forall @l r b. IsSymbol l => Cons l String b r => { hint :: String } -> PUI Web { | r } { | r }
textField' { hint } = fieldLeaf @l $ inputLeaf (reflectSymbol (Proxy @l)) hint

inputLeaf :: String -> String -> PUI Web String String
inputLeaf lbl hint = el "div" >>> "style" := "width: 100%;" $ PUI do
  hintId <- liftEffect uniqueId
  chrome ((label $ staticText lbl) # cl "form-label")
  element "input" (pure unit)
  attribute "type" "text"
  attribute "class" "form-control"
  when (hint /= "") $ attribute "aria-describedby" hintId
  node <- gets _.sibling
  wiring <- pure $ recordToRecordLeaf
    { show: setValue node
    , held: isFocused node
    , reports: listenNode node "input"
    , read: \_ -> getValue node
    }
  when (hint /= "") $
    chrome ((div >>> "id" := hintId $ staticText hint) # cl "form-text")
  pure wiring

-- | The **live slider** (`.form-range`): a quantity chosen by feel. The
-- | field is the bounded quantity `{ current, min, max, step }`, one
-- | value, so the limits come from the data and may change while
-- | the app runs; `step` is `.discrete n` or `.continuous {}`. It reports
-- | on **every drag step** — the native range input has no commit-only
-- | behaviour, hence the name — so what it drives should be cheap to redo.
-- | The current number is shown at the end of the label line, since the
-- | editor has no readout of its own.
sliderLive :: forall @l r b. IsSymbol l => Cons l { current :: Number, min :: Number, max :: Number, step :: [ discrete :: Number, continuous :: {} ] } b r => PUI Web { | r } { | r }
sliderLive = fieldLeaf @l $ rangeLeaf (reflectSymbol (Proxy @l)) ""

-- | `sliderLive` whose value is read in a `unit` (`sliderLive' @"Amount"
-- | { unit: "€" }`), shown after the number in the readout.
sliderLive' :: forall @l r b. IsSymbol l => Cons l { current :: Number, min :: Number, max :: Number, step :: [ discrete :: Number, continuous :: {} ] } b r => { unit :: String } -> PUI Web { | r } { | r }
sliderLive' config = fieldLeaf @l $ rangeLeaf (reflectSymbol (Proxy @l)) config.unit

rangeLeaf :: String -> String -> PUI Web { current :: Number, min :: Number, max :: Number, step :: [ discrete :: Number, continuous :: {} ] } { current :: Number, min :: Number, max :: Number, step :: [ discrete :: Number, continuous :: {} ] }
rangeLeaf lbl measure = div >>> "style" := "width: 100%;" $ PUI do
  readoutReg <- un PUI $ (label $ PUI do
      chrome (span $ staticText lbl)
      un PUI ((span $ text _.readout) # cl "text-body-secondary")
    ) # cl "form-label" # cl "d-flex" # cl "justify-content-between"
  -- the readout is written, never listened to
  readout <- liftEffect $ readoutReg \_ -> pure (pure unit)
  element "input" (pure unit)
  attribute "type" "range"
  attribute "class" "form-range"
  node <- gets _.sibling
  pure $ recordToRecordLeaf
    { show: \q -> do
        setAttribute node "min" (show q.min)
        setAttribute node "max" (show q.max)
        setAttribute node "step" (Variant.match { discrete: show, continuous: \_ -> "any" } q.step)
        setValue node (show q.current)
        void $ readout { readout: measured q.current }
    , held: pure false
    , reports: listenNode node "input"
    , read: \q -> getValue node <#> \value -> q { current = fromMaybe q.current (Number.fromString value) }
    }
  where
  measured n = if measure == "" then toString n else toString n <> " " <> measure

-- | The **select** (`.form-select` under its label): one choice out of a
-- | list. Its options are `option` leaves (the native `<option>`), one
-- | per case of the field, merged `OneOf.do` in the order
-- | written; the merge closes the field's cases and the select lifts it
-- | onto field `l`, which holds the option itself. Two siblings hold a
-- | variant instead: `selectUnpicked @l @c` for a choice owed but not yet
-- | made, `selectOptional @l @c @n` for one the user may leave unmade.
-- | All three are editors: every feed is answered with the row, every
-- | pick stored.
select :: forall @l w b r. IsSymbol l => Cons l [ | w ] b r => PUI Web [ | w ] [ | w ] -> PUI Web { | r } { | r }
select options = fieldLeaf @l $ selectGroupOf @l false options

-- | `select` for a choice owed but not yet made: field `l` is a variant
-- | whose case `c` is the made choice, seeded at an unpicked case; nothing
-- | is checked until the user picks, and a pick cannot be taken back.
selectUnpicked :: forall @l @c w b1 v b r. IsSymbol l => IsSymbol c => Cons c [ | w ] b1 v => Cons l [ | v ] b r => PUI Web [ | w ] [ | w ] -> PUI Web { | r } { | r }
selectUnpicked options = fieldLeaf @l $ selectGroupOf @l false (focusCase @c options)

-- | `select` for a choice the user may leave unmade: field `l` is a variant
-- | whose case `c` is the made choice and case `n` none, seeded at `n`;
-- | an empty first option clears it, storing `n` again.
selectOptional :: forall @l @c @n w b1 b2 v b r. IsSymbol l => IsSymbol c => IsSymbol n => Cons c [ | w ] b1 v => Cons n {} b2 v => Cons l [ | v ] b r => PUI Web [ | w ] [ | w ] -> PUI Web { | r } { | r }
selectOptional options = fieldLeaf @l $ selectGroupOf @l true (blankEmits @n (focusCase @c options))

-- The label and the `.form-select` around the options, cleared before every
-- feed so a case that is no option's shows nothing picked; `blank` leads with an
-- empty option, the one a cleared optional select shows.
selectGroupOf :: forall @l w. IsSymbol l => Boolean -> PUI Web [ | w ] [ | w ] -> PUI Web [ | w ] [ | w ]
selectGroupOf blank options = div >>> "style" := "width: 100%;" $ PUI do
  chrome ((label $ staticText (reflectSymbol (Proxy @l))) # cl "form-label")
  un PUI $ el "select" >>> "class" := "form-select" $ PUI do
    selectNode <- gets _.parent
    when blank do
      element "option" (pure unit)
      noneNode <- gets _.sibling
      liftEffect $ setAttribute noneNode "value" ""
    reg <- un PUI options
    pure \prop -> reg prop <#> \leg fed -> setValue selectNode "" *> leg fed

-- | One option of a `select`: the native `<option>` showing its case.
option :: forall @c v b o. IsSymbol c => Cons c {} () v => Cons c {} b o => PUI Web [ | v ] [ | o ]
option = HTML.option @c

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

-- | The **switch** (`.form-check.form-switch`): a Boolean setting that
-- | takes effect the moment it is flipped. The label is part of the
-- | target, so clicking the words toggles it too.
toggleSwitch :: forall @l r b. IsSymbol l => Cons l Boolean b r => PUI Web { | r } { | r }
toggleSwitch = let config = { label: reflectSymbol (Proxy @l) } in fieldLeaf @l $ (el "div" $ PUI do
  inputId <- liftEffect uniqueId
  element "input" (pure unit)
  node <- gets _.sibling
  liftEffect do
    setAttribute node "class" "form-check-input"
    setAttribute node "type" "checkbox"
    setAttribute node "role" "switch"
    setAttribute node "id" inputId
  chrome ((label >>> "for" := inputId $ staticText config.label) # cl "form-check-label")
  pure $ recordToRecordLeaf
    { show: setChecked node
    , held: pure false
    , reports: listenNode node "change"
    , read: \_ -> getChecked node
    }) # cl "form-check" # cl "form-switch"

-- | The **progress bar** (`.progress` over `.progress-bar`): a fraction
-- | 0–1 of how far along something is — as much a gauge as a progress
-- | indicator. Takes a function of the row and no label (guardrails L17):
-- | `progress progressFraction`.
progress
  :: forall r
   . ({ | r } -> Number) -> PUI Web { | r } { | r }
progress f = PUI do
  barNode <- element "div" do
    element "div" (pure unit)
    bar <- gets _.sibling
    liftEffect $ setAttribute bar "class" "progress-bar"
    pure bar
  node <- gets _.sibling
  liftEffect do
    setAttribute node "class" "progress"
    setAttribute node "role" "progressbar"
    setAttribute node "style" "width: 100%; min-width: 200px;"
  pure $ tellingLeaf (\r -> setAttribute barNode "style" ("width: " <> show (round (f r * 100.0)) <> "%;"))

-- | The **toast** (`.toast` fixed at the bottom, dismissed after a few
-- | seconds by the hand-wired `autoDismiss` timer): a brief message that
-- | never interrupts. A status, it tells its case — the case label is its
-- | whole copy — and emits its payload (`toast @"Application
-- | received"`; `toast' @l line` tells a line of that payload; see
-- | `PUI.Web.MDC2.snackbar`).
toast
  :: forall @l a v
   . IsSymbol l
  => Cons l a () v
  => PUI Web [ | v ] a
toast = variantToRecordLeaf @l toastFace

toast'
  :: forall @l a v
   . IsSymbol l
  => Cons l a () v
  => (a -> String)
  -> PUI Web [ | v ] a
toast' = variantToRecordLeaf' @l toastFace

toastFace :: forall a r. (a -> String) -> PUI Web a { | r }
toastFace line = PUI do
  reg <- un PUI $ (el "div" >>> "role" := "status"
    >>> "style" := "position: fixed; bottom: 16px; left: 50%; transform: translateX(-50%); z-index: 1000;" $
      (el "div" $ statusText line) # cl "toast-body")
    # cl "toast" # cl "text-bg-primary" # cl "border-0"
  node <- gets _.sibling
  pure \prop -> reg prop <#> \leg i -> leg i <* autoDismiss node "show" 5000

-- UIOculars

-- | A **card** (`.card`): a surface holding one subject's content, its
-- | body stacking the children with even spacing. A plain ocular with no
-- | config: a heading is typography in its content, styled with the
-- | documented `card-title` where a card wants one (`h5 … # cl
-- | "card-title"`).
card :: Ocular (PUI Web)
card content =
  (div $ (div $ content)
    # cl "card-body" # cl "d-flex" # cl "flex-column" # cl "align-items-start" # cl "gap-3"
  ) # cl "card"

-- | The **labelled group** — the contract is `PUI.Web.MDC2.group`'s:
-- | `w` on a `card` headed by the label verbatim as its `card-title`, its
-- | row nested under field `l`, the label the accessible group name.
-- | Derived: `group @l w = card (heading >>> focusField @l w)` plus the
-- | a11y stamp.
group
  :: forall @l f f' b s t
   . IsSymbol l
  => Cons l f b s
  => Cons l f' b t
  => PUI Web f f'
  -> PUI Web { | s } { | t }
group w = PUI do
  headingId <- liftEffect uniqueId
  un PUI $ "role" := "group" $ "aria-labelledby" := headingId $ card $
    ("id" := headingId $ h5 >>> cl "card-title" $ staticText (reflectSymbol (Proxy @l))) >>> focusField @l w

-- | A **list group** (`.list-group`): rows sharing one bordered surface,
-- | one `listGroupItem` per row of the array a function reads off the row
-- | fed, each keyed by its field `l` (`listGroup @"figure" figures $
-- | listGroupItem $ textAt @"line"`). The list group is the collection: it
-- | is what says its rows are an `Array` (`focusArrayOf` inside it).
listGroup :: forall @l k b1 b2 r1 r2 a. IsSymbol l => Cons l k b1 r1 => Cons l k b2 r2 => (a -> Array { | r1 }) -> PUI Web { | r1 } { | r2 } -> PUI Web a a
listGroup rows item = (el "ul" $ item # focusArrayOf @l rows) # cl "list-group" # cl "w-100"

-- | `listGroup` over the array the field `t` of the row fed holds, its
-- | rows editing their items (`focusArrayField` inside it).
listGroupAt
  :: forall @l @t k b1 b2 b3 r1 r2 r3 r
   . IsSymbol l
  => IsSymbol t
  => Cons l k b1 r1
  => Cons l k b2 r2
  => Cons t (Array { | r1 }) b3 r3
  => Cons t (Array { | r2 }) b3 r
  => PUI Web { | r1 } { | r2 }
  -> PUI Web { | r3 } { | r }
listGroupAt item = (el "ul" $ item # focusArrayField @l @t) # cl "list-group" # cl "w-100"

-- | One row of a `listGroup`.
listGroupItem :: Ocular (PUI Web)
listGroupItem w = (el "li" $ w) # cl "list-group-item"

-- | A **badge** (`.badge.text-bg-*`): a value called out inline — a
-- | count, a figure, a status word. `variant` is the contextual colour
-- | ("primary", "success", "danger", …).
badge :: String -> Ocular (PUI Web)
badge variant w = span w # cl "badge" # cl ("text-bg-" <> variant)

-- Entry point

-- | Mount the app in the page's `<body>`: `PUI.Web.HTML.body` unchanged,
-- | under this vocabulary's name (same signature, same closed-app
-- | demand), since Bootstrap's reboot needs nothing on the page body.
body :: PUI Web {} [] -> Effect Unit
body = HTML.body

-- | Mount a component closed to `[] → []`, dressed as `body` dresses the
-- | page and never fed: `PUI.Web.HTML.mounted` under this vocabulary's
-- | page setup, for an application headed by a cue (`mounted $
-- | windowFocused >>> ( … # closed )`).
mounted :: PUI Web [] [] -> Effect Unit
mounted = HTML.mounted

-- | The **indeterminate progress bar** (the striped, animated
-- | `.progress-bar`): the action slot, fed a run's `started` and `ended`
-- | and shown between them (`indeterminateLinearProgress # action @l
-- | f`). No label: it names no field and no case.
indeterminateLinearProgress :: PUI Web [ started :: {}, ended :: {} ] {}
indeterminateLinearProgress = PUI do
  bar <- element "div" do
    element "div" (pure unit)
    bar <- gets _.sibling
    liftEffect $ setAttribute bar "class" resting
    pure bar
  node <- gets _.sibling
  liftEffect do
    setAttribute node "class" "progress"
    setAttribute node "role" "progressbar"
    setAttribute node "style" hiddenStyle
  pure \_ -> pure $ (_ $> pure unit) <<< Variant.match
    { started: \_ -> setAttribute bar "class" (resting <> " progress-bar-animated") *> setAttribute node "style" visibleStyle
    , ended: \_ -> setAttribute node "style" hiddenStyle *> setAttribute bar "class" resting }
  where
  resting = "progress-bar progress-bar-striped w-100"
  visibleStyle = "width: 100%; min-width: 200px;"
  hiddenStyle = "width: 100%; min-width: 200px; visibility: hidden;"
