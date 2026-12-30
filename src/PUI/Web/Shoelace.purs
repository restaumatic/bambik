-- | The **Shoelace** vocabulary (https://shoelace.style, continued as Web
-- | Awesome), over the `@shoelace-style/shoelace` custom elements. Many
-- | of its names coincide with the Material modules'; none has to
-- | (guardrails L20), and it has its own where
-- | Shoelace's wording differs (`textField` with Shoelace's plain `label`,
-- | `toast`, `progressBar`). Its exclusive is the star `rating`, which
-- | Material has no counterpart for.
-- |
-- | **The page must load** the Shoelace light theme stylesheet from the
-- | same release as the bundled components; icons load from the matching
-- | CDN, whose base path `body` sets at mount. No webfont: Shoelace uses
-- | the system font stack.
-- |
-- | The catalogue: `textField`/`textArea`, `rating`, `sliderLive` and
-- | `toggleSwitch` to enter values, `select` to choose one, `button` to
-- | act, `toast` to say what happened, `progressBar` to show a figure,
-- | `card` and `divider` for structure, `body` to mount the app.
-- | Typography is deliberately absent: Shoelace styles plain HTML, so the
-- | `PUI.Web.HTML` elements are the type scale.
module PUI.Web.Shoelace
  ( confirmed
  , confirmed'
  , modal
  , body
  , mounted
  , button
  , card
  , group
  , divider
  , indeterminateLinearProgress
  , option
  , progressBar
  , rating
  , select
  , selectUnpicked
  , selectOptional
  , sliderLive
  , sliderLive'
  , textArea
  , textField
  , textField'
  , toast
  , toast'
  , toggleSwitch
  ) where

import Prelude hiding (div)

import Control.Monad.State (gets)
import Data.Traversable (for)
import Data.Maybe (Maybe(..), fromMaybe, isNothing)
import Data.Variant (inj, match) as Variant
import Effect (Effect)
import Effect.Class (liftEffect)
import Data.Profunctor.Row (focusCase, focusField)
import Data.Foldable (for_)
import Data.Newtype (un)
import PUI (tellingLeaf, Ocular, PUI(..), optionLeaf, optionOver, recordToRecordLeaf, variantToVariantLeaf, variantToRecordLeaf, variantToRecordLeaf', confirmedOver, waitingOver, recordToVariantLeaf)
import PUI.Web.HTML (div, span)
import PUI.Web.HTML (body, mounted) as HTML
import PUI.Web (gestures, onClosed, chrome, fieldLeaf, Node, OptCaption(..), Web, attribute, el, element, getChecked, getValue, isFocused, listenNode, removeAttribute, setAttribute, setChecked, setValue, staticHTML, staticText, statusText, separating, invokeMethod, uniqueId, (:=))
import Type.Proxy (Proxy(..))
import Prim.Row (class Cons)
import Data.Symbol (class IsSymbol, reflectSymbol)
import ConvertableOptions (class ConvertOptionsWithDefaults, convertOptionsWithDefaults)

-- Implementation notes — the reference above is the contract.
--
-- The `PUI.Web.MDC3` recipe over Shoelace's custom elements, registered by
-- importing the FFI module: a leaf is `element "sl-..."` plus
-- property/event wiring, and the leaf protocols are the shared ones
-- (focus-guarded text fields, per-feed display echo, a selection editor
-- answering every feed with its row). The catalogue has no fill/outline
-- split, so there is one `textField`. The `dimap` round-trip contract for
-- editors holds as in `PUI.Web.MDC2`.

-- UIs

-- | The **primary button** (`<sl-button variant="primary">`): on click it
-- | emits the row it was showing as its case, which captions it —
-- | `button @"Submit the review"`.
button :: forall @l r v. IsSymbol l => Cons l { | r } () v => PUI Web { | r } [ | v ]
button = let config = { label: reflectSymbol (Proxy @l) } :: { label :: String } in recordToVariantLeaf @l gestures $
  el "sl-button" >>> "variant" := "primary" $ staticText config.label

-- | The **text field** (`<sl-input>`): a labelled single-line input
-- | editing field `l`. Shows the string it is given and reports each
-- | edit; typing is never interrupted by values arriving from elsewhere.
textField :: forall @l r b. IsSymbol l => Cons l String b r => PUI Web { | r } { | r }
textField = fieldLeaf @l $ inputLeaf (reflectSymbol (Proxy @l)) ""

-- | `textField` with a `hint` under it — a format or an example the label
-- | is not (`textField' @"Start date" { hint: "DD.MM.YYYY" }`), shown as
-- | Shoelace's help text.
textField' :: forall @l r b. IsSymbol l => Cons l String b r => { hint :: String } -> PUI Web { | r } { | r }
textField' { hint } = fieldLeaf @l $ inputLeaf (reflectSymbol (Proxy @l)) hint

inputLeaf :: String -> String -> PUI Web String String
inputLeaf lbl hint = PUI do
  -- the shadow input keeps the host as `activeElement`, so the focus guard
  -- reads the host
  element "sl-input" (pure unit)
  attribute "label" lbl
  when (hint /= "") $ attribute "help-text" hint
  node <- gets _.sibling
  pure $ recordToRecordLeaf
    { show: setValue node
    , held: isFocused node
    , reports: listenNode node "sl-input"
    , read: \_ -> getValue node
    }

-- | The **multi-line text field** (`<sl-textarea>`), `rows` lines tall
-- | — a note, a review, a message. Otherwise `textField`.
textArea :: forall @l r b provided. IsSymbol l => Cons l String b r => ConvertOptionsWithDefaults OptCaption { label :: String } { | provided } { label :: String, rows :: Int } => { | provided } -> PUI Web { | r } { | r }
textArea provided = let config = convertOptionsWithDefaults OptCaption { label: reflectSymbol (Proxy @l) } provided in fieldLeaf @l $ PUI do
  element "sl-textarea" (pure unit)
  attribute "label" config.label
  attribute "rows" (show config.rows)
  node <- gets _.sibling
  pure $ recordToRecordLeaf
    { show: setValue node
    , held: isFocused node
    , reports: listenNode node "sl-input"
    , read: \_ -> getValue node
    }

-- | The **star rating** (`<sl-rating>`) — Shoelace's exclusive, the star
-- | *editor* Material lacks: a judgement given by picking a point on a
-- | scale. The field is `{ current, max }`, one value, so how
-- | many stars there are comes from the data and may differ between
-- | contexts. The label is drawn above the stars.
rating :: forall @l r b. IsSymbol l => Cons l { current :: Number, max :: Int } b r => PUI Web { | r } { | r }
rating = let config = { label: reflectSymbol (Proxy @l) } in fieldLeaf @l $
  div >>> "style" := "display: inline-flex; flex-direction: column; gap: var(--sl-spacing-3x-small);" $ PUI do
    chrome (span >>> "style" := "font-size: var(--sl-input-label-font-size-medium); color: var(--sl-input-label-color);" $ staticText config.label)
    element "sl-rating" (pure unit)
    attribute "label" config.label
    node <- gets _.sibling
    pure $ recordToRecordLeaf
      { show: \q -> do
          setAttribute node "max" (show q.max)
          setNumberProp "value" node q.current
      , held: pure false
      , reports: listenNode node "sl-change"
      , read: \q -> getNumberProp "value" node <#> \v -> q { current = v }
      }

-- | The **live slider** (`<sl-range>`): a quantity chosen by feel. The
-- | field is the bounded quantity `{ current, min, max, step }`, one
-- | value, so the limits come from the data and may change while
-- | the app runs; `step` is `.discrete n` or `.continuous {}`. It reports
-- | on **every change**, following the drag — hence the name; the
-- | catalogue has no commit-only slider — so what it drives should be
-- | cheap to redo. The current number shows in the
-- | editor's own tooltip while dragging.
sliderLive :: forall @l r b. IsSymbol l => Cons l { current :: Number, min :: Number, max :: Number, step :: [ discrete :: Number, continuous :: {} ] } b r => PUI Web { | r } { | r }
sliderLive = fieldLeaf @l $ rangeLeaf (reflectSymbol (Proxy @l)) ""

-- | `sliderLive` whose value is read in a `unit` (`sliderLive' @"Amount"
-- | { unit: "€" }`), shown after the number in the tooltip.
sliderLive' :: forall @l r b. IsSymbol l => Cons l { current :: Number, min :: Number, max :: Number, step :: [ discrete :: Number, continuous :: {} ] } b r => { unit :: String } -> PUI Web { | r } { | r }
sliderLive' config = fieldLeaf @l $ rangeLeaf (reflectSymbol (Proxy @l)) config.unit

rangeLeaf :: String -> String -> PUI Web { current :: Number, min :: Number, max :: Number, step :: [ discrete :: Number, continuous :: {} ] } { current :: Number, min :: Number, max :: Number, step :: [ discrete :: Number, continuous :: {} ] }
rangeLeaf lbl measure = PUI do
  element "sl-range" (pure unit)
  attribute "label" lbl
  attribute "style" "width: 100%; min-width: 240px;"
  node <- gets _.sibling
  liftEffect $ when (measure /= "") $ setTooltipUnit node measure
  pure $ recordToRecordLeaf
    { show: \q -> do
        setAttribute node "min" (show q.min)
        setAttribute node "max" (show q.max)
        Variant.match { discrete: \s -> setAttribute node "step" (show s), continuous: \_ -> removeAttribute node "step" } q.step
        setNumberProp "value" node q.current
    , held: pure false
    , reports: listenNode node "sl-input"
    , read: \q -> getNumberProp "value" node <#> \v -> q { current = v }
    }

-- | The **switch** (`<sl-switch>`): a Boolean setting that takes effect
-- | the moment it is flipped. The label sits beside it and is part of the
-- | target, so clicking the words toggles it too.
toggleSwitch :: forall @l r b. IsSymbol l => Cons l Boolean b r => PUI Web { | r } { | r }
toggleSwitch = let config = { label: reflectSymbol (Proxy @l) } in fieldLeaf @l $ PUI do
  element "sl-switch" (chrome (staticText config.label))
  node <- gets _.sibling
  pure $ recordToRecordLeaf
    { show: setChecked node
    , held: pure false
    , reports: listenNode node "sl-change"
    , read: \_ -> getChecked node
    }

-- | The **select** (`<sl-select>`): one choice out of a list too long to
-- | lay out in the open. Its options are `option` leaves, one per case of
-- | the field, merged `OneOf.do` in the order shown: `select
-- | @"Owned for" $ OneOf.do option @"Under a month"; option
-- | @"Over a year"`. The merge closes the field's cases and the select
-- | lifts it onto field `l`, which holds the option itself. Two siblings
-- | hold a variant instead: `selectUnpicked @l @c` for a choice owed but
-- | not yet made, `selectOptional @l @c @n` for one the user may leave
-- | unmade. All three are editors: every feed is answered with the row,
-- | every pick stored.
-- A selector group over one clearing of its options: every feed first
-- shows nothing picked, then the one option with the fed case shows
-- itself, so a case that is no option's (an unpicked one) shows nothing.
select :: forall @l w b r. IsSymbol l => Cons l [ | w ] b r => PUI Web [ | w ] [ | w ] -> PUI Web { | r } { | r }
select options = fieldLeaf @l $ selectGroupOf @l false options

-- | `select` for a choice owed but not yet made: field `l` is a variant
-- | whose case `c` holds the made choice, seeded at an unpicked case;
-- | nothing is checked until the user picks, and a pick cannot be taken
-- | back.
selectUnpicked :: forall @l @c w b1 v b r. IsSymbol l => IsSymbol c => Cons c [ | w ] b1 v => Cons l [ | v ] b r => PUI Web [ | w ] [ | w ] -> PUI Web { | r } { | r }
selectUnpicked options = fieldLeaf @l $ selectGroupOf @l false (focusCase @c options)

-- | `select` for a choice the user may leave unmade: field `l` is a variant
-- | whose case `c` holds the made choice and case `n` none, seeded at `n`;
-- | its clear button clears it, storing `n` again.
selectOptional :: forall @l @c @n w b1 b2 v b r. IsSymbol l => IsSymbol c => IsSymbol n => Cons c [ | w ] b1 v => Cons n {} b2 v => Cons l [ | v ] b r => PUI Web [ | w ] [ | w ] -> PUI Web { | r } { | r }
selectOptional options = fieldLeaf @l $ selectGroupOf @l true (clearEmits @n (focusCase @c options))

selectGroupOf :: forall @l w. IsSymbol l => Boolean -> PUI Web [ | w ] [ | w ] -> PUI Web [ | w ] [ | w ]
selectGroupOf clearable options = el "sl-select" >>> "label" := reflectSymbol (Proxy @l) >>> clearing >>> "style" := "min-width: 240px;" $ PUI do
  selectNode <- gets _.parent
  reg <- un PUI options
  pure \prop -> reg prop <#> \leg a -> setValue selectNode "" *> leg a
  where
  clearing :: Ocular (PUI Web)
  clearing = if clearable then "clearable" := "" else identity

-- The clearing of an optional select: its clear button empties the value,
-- which emits `n`.
clearEmits :: forall @n b v. IsSymbol n => Cons n {} b v => PUI Web [ | v ] [ | v ] -> PUI Web [ | v ] [ | v ]
clearEmits options = PUI do
  selectNode <- gets _.parent
  reg <- un PUI options
  pure \prop -> do
    leg <- reg prop
    listenNode selectNode "sl-change" do
      value <- getValue selectNode
      when (value == "") $ void $ prop (Variant.inj (Proxy @n) {})
    pure leg

-- | One option of a `select`: an `<sl-option>` captioned by its case. A
-- | Shoelace option value holds no space (values are space-separated for
-- | multiple selection), so the case rides it URI-encoded.
option :: forall @c v b o. IsSymbol c => Cons c {} () v => Cons c {} b o => PUI Web [ | v ] [ | o ]
option = optionOver @c $ PUI do
  selectNode <- gets _.parent
  element "sl-option" (chrome (staticText (reflectSymbol (Proxy @c))))
  attribute "value" value
  pure $ optionLeaf
    { show: setValue selectNode value
    , reports: listenNode selectNode "sl-change"
    , picked: (_ == value) <$> getValue selectNode
    }
  where
  value = optionValue (reflectSymbol (Proxy @c))

-- | The **progress bar** (`<sl-progress-bar>`): a fraction 0–1 of how
-- | far along something is — as much a gauge as a progress indicator.
-- | Takes a function of the row and no label (guardrails L17):
-- | `progressBar progressFraction`.
progressBar
  :: forall r
   . ({ | r } -> Number) -> PUI Web { | r } { | r }
progressBar f = PUI do
  element "sl-progress-bar" (pure unit)
  attribute "style" "width: 100%; min-width: 200px;"
  node <- gets _.sibling
  -- sl-progress-bar runs 0–100
  pure $ tellingLeaf (\r -> setNumberProp "value" node (f r * 100.0))

-- | The **toast** (`<sl-alert>`, fixed at the bottom, dismissing itself
-- | through its own `duration`): a brief message that never interrupts.
-- | A status, it tells its case — the case label is its whole copy — and
-- | emits its payload (`toast @"Review submitted"`; `toast' @l line`
-- | tells a line of that payload; see `PUI.Web.MDC2.snackbar`).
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
  reg <- un PUI $ el "sl-alert" >>> "variant" := "primary" >>> "duration" := "5000" >>> "closable" := ""
    >>> "style" := "position: fixed; bottom: 16px; left: 50%; transform: translateX(-50%); z-index: 1000; min-width: 300px;" $ PUI do
    chrome (el "sl-icon" >>> "slot" := "icon" >>> "name" := "check2-circle" $ staticText "")
    un PUI (statusText line)
  node <- gets _.sibling
  pure \prop -> reg prop <#> \leg i -> leg i <* showAlert node

-- UIOculars

-- | `confirmed` — see `PUI.Web.MDC2.confirmed`; over `<sl-dialog>`.
confirmed
  :: forall @l r b v
   . IsSymbol l
  => Cons l { | r } b v
  => PUI Web { | r } { | r }
  -> PUI Web [ | v ] [ | v ]
confirmed = confirmedOver @l (confirmingFace "Cancel")

-- | `confirmed` with options: `cancel:` captions its Cancel
-- | (`confirmed' @"Usuń danie" { cancel: "Nie, nie usuwaj dania" } $ …`,
-- | diner); the Cancel still consumes the case.
confirmed'
  :: forall @l r b v
   . IsSymbol l
  => Cons l { | r } b v
  => { cancel :: String }
  -> PUI Web { | r } { | r }
  -> PUI Web [ | v ] [ | v ]
confirmed' { cancel } = confirmedOver @l (confirmingFace cancel)

-- | The **modal** — see `PUI.Web.MDC2.modal`; over `<sl-dialog>`.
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
-- over `<sl-dialog>`, its title the `label` (its header hidden when there
-- is none, the label naming it still), the content, an optional
-- cancel button and the deciding button in the footer; Escape and the
-- overlay close the element by itself, emitting nothing
modalFace
  :: forall r
   . { title :: Maybe String, decide :: String, cancel :: Maybe String }
  -> PUI Web { | r } { | r }
  -> PUI Web { | r } { | r }
modalFace { title, decide, cancel } content = PUI do
  { shown, cancelNode, decided } <- element "sl-dialog" do
    shown <- un PUI (div $ content)
    cancelNode <- for cancel \c -> chrome (el "sl-button" >>> "slot" := "footer" $ staticText c) *> gets _.sibling
    chrome (el "sl-button" >>> "slot" := "footer" >>> "variant" := "primary" $ staticText decide)
    decided <- gestures
    pure { shown, cancelNode, decided }
  attribute "label" (fromMaybe decide title)
  when (isNothing title) $ attribute "no-header" ""
  dialogNode <- gets _.sibling
  pure $ variantToVariantLeaf
    { open: invokeMethod "show" dialogNode
    , close: invokeMethod "hide" dialogNode
    , content: shown
    , reports: decided
    , cancels: \cancelled -> for_ cancelNode \node -> listenNode node "click" cancelled
    , dismissed: onClosed "sl-after-hide" dialogNode
    }

-- | A **card** (`<sl-card>`): a surface holding one subject's content,
-- | its body stacking the children with even spacing. A plain ocular with
-- | no config: a heading is typography in its content (the HTML oculars,
-- | Shoelace's type scale).
card :: Ocular (PUI Web)
card content = el "sl-card" $ div >>> "style" := cardBodyStyle $ content

cardBodyStyle :: String
cardBodyStyle = "display: flex; flex-direction: column; align-items: flex-start; gap: var(--sl-spacing-medium);"

-- | The **labelled group** — the contract is `PUI.Web.MDC2.group`'s:
-- | `w` on an `<sl-card>` whose `header` slot holds the label verbatim,
-- | its row nested under field `l`, the label the accessible group
-- | name. Derived: `group @l w = card (heading >>> focusField @l w)` plus
-- | the a11y stamp.
group
  :: forall @l f f' b s t
   . IsSymbol l
  => Cons l f b s
  => Cons l f' b t
  => PUI Web f f'
  -> PUI Web { | s } { | t }
group w = PUI do
  headingId <- liftEffect uniqueId
  un PUI $ "role" := "group" $ "aria-labelledby" := headingId $ el "sl-card" $
    (div >>> "slot" := "header" >>> "id" := headingId $ staticText (reflectSymbol (Proxy @l)))
      >>> (div >>> "style" := cardBodyStyle $ focusField @l w)

-- statics (lines that edit nothing, `identity` at any row)

-- the divider's element, a `{}`-static
dividerExact :: PUI Web {} {}
dividerExact = staticHTML "<sl-divider style=\"width: 100%;\"></sl-divider>"

-- | A **divider** (`<sl-divider>`): the hairline rule between sections,
-- | shown only between things (`separating`). Carries no data.
divider :: Ocular (PUI Web)
divider = separating dividerExact

-- Private

foreign import setNumberProp :: String -> Node -> Number -> Effect Unit
foreign import setTooltipUnit :: Node -> String -> Effect Unit
foreign import getNumberProp :: String -> Node -> Effect Number
foreign import showAlert :: Node -> Effect Unit
foreign import optionValue :: String -> String

-- Entry point

-- | Mount the app in the page's `<body>` as `PUI.Web.HTML.body` does (same
-- | signature, same closed-app demand), after setting the icon base path
-- | — where `sl-rating`'s stars and the alert icons are fetched from, the
-- | CDN release matching the bundled components. Nothing runs at import
-- | time (guardrails L11).
body :: PUI Web {} [] -> Effect Unit
body ui = adoptIconBasePath *> HTML.body ui

-- | Mount a component closed to `[] → []`, dressed as `body` dresses the
-- | page and never fed: `PUI.Web.HTML.mounted` under this vocabulary's
-- | page setup, for an application headed by a cue (`mounted $
-- | windowFocused >>> ( … # closed )`).
mounted :: PUI Web [] [] -> Effect Unit
mounted ui = adoptIconBasePath *> HTML.mounted ui

foreign import adoptIconBasePath :: Effect Unit

-- | The **indeterminate progress bar**: the action slot, fed a run's
-- | `started` and `ended` and shown between them
-- | (`indeterminateLinearProgress # action @l f`). No label: it names no
-- | field and no case.
indeterminateLinearProgress :: PUI Web [ started :: {}, ended :: {} ] {}
indeterminateLinearProgress = PUI do
  element "sl-progress-bar" (pure unit)
  attribute "style" hiddenStyle
  node <- gets _.sibling
  pure \_ -> pure $ (_ $> pure unit) <<< Variant.match
    { started: \_ -> setAttribute node "indeterminate" "" *> setAttribute node "style" visibleStyle
    , ended: \_ -> setAttribute node "style" hiddenStyle *> removeAttribute node "indeterminate" }
  where
  visibleStyle = "width: 100%; min-width: 200px;"
  hiddenStyle = "width: 100%; min-width: 200px; visibility: hidden;"
