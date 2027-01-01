-- | The **Material Design 2** vocabulary (https://m2.material.io) — the
-- | catalogue as far as MDC Web implements it, and the counterpart of
-- | `PUI.Web.MDC3`: where a concept survived into Material 3 it keeps the
-- | same name and the same signature there, so a screen changes design
-- | system by changing this one import.
-- |
-- | **The page must load** the prebuilt MDC Web stylesheet, the Material
-- | Icons font and Roboto. Unlike `PUI.Web.MDC3`, whose component styles
-- | ship in the bundle, Material 2's come from the page. The app enters
-- | through this vocabulary's `body`, which puts the MD2 typography
-- | baseline on the page body before mounting.
-- |
-- | The catalogue, by what the user does with it:
-- |
-- |   * **enter a value** — `filledTextField`/`outlinedTextField` (and
-- |     `debouncedTextField`), `filledTextArea`, `slider`/`sliderLive`,
-- |     `checkbox`, `toggleSwitch`, `filterChip`, `iconToggle`
-- |   * **choose among options** — `radioButton` and `segmentedButton` (a
-- |     handful, all visible), `select` (a longer list), `tabBar` (the
-- |     sections of a screen), `pickList` (a list built from data, picked by
-- |     clicking a row)
-- |   * **act** — `button`, with `outlinedButton` and `textButton` at the
-- |     lower emphasis levels; `fab`; `iconButton`; `menu`/`menuItem`
-- |   * **learn something** — `snackbar` (passing), `banner` (until
-- |     dismissed), `dialog`/`confirmed`/`modal` (must be answered),
-- |     `linearProgress`, `indeterminateLinearProgress`,
-- |     `indeterminateCircularProgress`, `tooltip`
-- |   * **collections** — `list` (with `listAt`, `listWithin`, `listArray`,
-- |     `listItemCase`, `listArrayCase`) and `imageList`: the list is the
-- |     collection, typed at the `Array` it shows, its content the line of
-- |     one `listItem`
-- |   * **structure and surface** — `card`/`cardActions`,
-- |     `dataTable`/`dataRow`/`dataCell`, `imageList`/`imagePane`,
-- |     `layoutGrid`/`layoutCell`, `topAppBar`, `drawer`, `chipSet`,
-- |     `divider`, the type scale (`headline1` … `overline`) and the
-- |     elevations (`elevation1`/`elevation10`/`elevation20`)
-- |   * **enter** — `body`, the page mounted and dressed for Material 2
-- |
-- | Anything in the Material 2 catalogue that MDC Web never implemented
-- | (backdrop, bottom app bar, bottom navigation, date pickers, navigation
-- | rail, sheets) is absent here too: this vocabulary offers only what the
-- | design system actually ships.
module PUI.Web.MDC2
  ( banner
  , body
  , mounted
  , body1
  , body2
  , button
  , button'
  , caption
  , card
  , cardActions
  , checkbox
  , chipSet
  , dataCell
  , dataRow
  , columnHeader
  , rowHeader
  , dataTable
  , dataTable'
  , debouncedTextField
  , dialog
  , divider
  , drawer
  , elevation1
  , elevation10
  , elevation20
  , fab
  , filledTextArea
  , filledNumberField
  , filledIntegerField
  , filledTextField
  , filledTextField'
  , filterChip
  , group
  , headline1
  , headline2
  , headline3
  , headline4
  , headline5
  , headline6
  , iconButton
  , iconButton'
  , icon
  , iconToggle
  , imageList
  , imagePane
  , indeterminateCircularProgress
  , indeterminateLinearProgress
  , layoutCell
  , layoutGrid
  , linearProgress
  , list
  , listArray
  , listArrayCase
  , listAt
  , listItem
  , listItemCase
  , listWithin
  , pickList
  , pickList'
  , pickListAt
  , pickListAt'
  , menu
  , menuItem
  , outlinedButton
  , outlinedNumberField
  , outlinedIntegerField
  , outlinedTextField
  , outlinedTextField'
  , overline
  , radioButton
  , radio
  , radioButtonUnpicked
  , radioButtonOptional
  , segmentedButton
  , segment
  , segmentedButtonUnpicked
  , segmentedButtonOptional
  , rangeSlider
  , rangeSliderLive
  , select
  , select'
  , option
  , selectUnpicked
  , selectOptional
  , confirmed
  , confirmed'
  , modal
  , slider
  , sliderLive
  , snackbar
  , snackbar'
  , subtitle1
  , subtitle2
  , tabBar
  , tab
  , tab'
  , textButton
  , toggleSwitch
  , tooltip
  , topAppBar
  )
  where

import Prelude hiding (div)

import Control.Monad.State (gets)
import ConvertableOptions (class ConvertOptionsWithDefaults, convertOptionsWithDefaults)
import Data.Foldable (for_, traverse_)
import Data.Traversable (for)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Profunctor.Row (focusCase, focusField)
import Data.Variant (inj, match, prj) as Variant
import Data.Variant (Variant)
import Data.Variant.Case (caseText)
import Effect (Effect)
import Effect.Class (liftEffect)
import Effect.Ref as Ref
import Data.Newtype (un)
import PUI (focusArray, focusArrayField, focusArrayOf, focusArrayWithin, focusItemCase, toArrayCase, tellingLeaf, Registration, Ocular, PUI(..), confirmedOver, recordToVariantLeaf, waitingOver, optionLeaf, optionOver, pickedOf, recordToRecordLeaf, static, variantToRecordLeaf, variantToRecordLeaf', variantToVariantLeaf, debounced)
import PUI.Web.HTML (div, h1, h2, h3, h4, h5, h6, i, img, label, li, p, span, td, th, thead, tr)
import PUI.Web.HTML (body, mounted) as HTML
import PUI.Web (gestures, integral, numeral, onClosed, chrome, removeAttribute, removeClass, fieldLeaf, grouping, member, unpickAll, clearedByRepress, hasClass, listenCapture, Node, OptCaption(..), OptLabelIcon(..), OptSelected(..), Web, addClass, attribute, attrWith, cl, clazz, clWhen, documentBody, el, element, getChecked, getValue, init, isFocused, listenNode, setAttribute, setChecked, staticHTML, staticText, text, statusText, uniqueId, separating, (:=))
import QualifiedDo.Semigroupoid as Semigroupoid
import Prim.Row (class Cons, class Lacks)
import Data.Profunctor.Keyed.Structural (withStructuralOrd)
import Data.Symbol (class IsSymbol, reflectSymbol)
import Record as Record
import Type.Proxy (Proxy(..))

-- Implementation notes — the reference above is the contract.
--
-- Built on the MDC Web foundation classes from `material-components-web`:
-- a component leaf is the catalog's documented DOM markup plus a foundation
-- instance (`newComponent material.x."MDCX"`) wired through its documented
-- properties and events — the foundation owns ripples, label float,
-- activation and aria. Every component is a citizen of exactly one row
-- shape (guardrails L3); many names coincide with `PUI.Web.MDC3`'s,
-- and none has to (L20); the oculars
-- (`card`, `dialog`, `menu`, the type scale, the elevations, …) keep
-- whatever shape they decorate, and `divider` is a static.
-- Statuses are `[ started, ended ] → { | r }` (the progress slots) or
-- `]{` leaves with an element of their own (`snackbar`).
--
-- Internally the live leaf of a compound is `focusField @l`-lifted, so
-- every editor is a whole-row citizen `p { l | b } { l | b }` whose
-- emissions re-attach the other fields `focusField @l` retains; what it
-- draws beside its wired element is hand-fused in the `Web` monad, and
-- groups that edit nothing (button content, progress bars) are
-- `Semigroupoid.do` blocks of statics. Code order =
-- DOM order throughout.
--
-- **The `dimap` round-trip contract for editors.** An editor bracketed by
-- `dimap f g` must round-trip: `f` maps the row fed into the editor's
-- canonical value, `g` maps edits back. If `g >>> f` is not the identity
-- on the values the user actually enters, the field visibly *normalizes*
-- input on each echo — the focus guard suppresses this only for the field
-- currently being typed in. Conversions that can fail or lose information
-- belong in the state (a fold of the edit, `edits @l`),
-- not in a leaf bracket (temperature-converter).

-- UIs

-- | The **raised button** — Material's high-emphasis action and the default
-- | choice; `outlinedButton` and `textButton` are the same button at medium
-- | and low emphasis, for the secondary actions beside it.
-- |
-- | It reports on click, carrying the data it was showing, under the name
-- | the app gives the action: `button @"Book the flight"`, the case label
-- | verbatim as its caption, so the case *is* the copy. `button'`
-- | takes the button's options.
button
  :: forall @l r v
   . IsSymbol l
  => Cons l { | r } () v
  => PUI Web { | r } [ | v ]
button = buttonOf @l (Just "mdc-button--raised") {}

-- | `button` with options for how it is drawn: `icon: "add"` puts a Material
-- | Icons glyph before the label (`button' @"Place order" { icon:
-- | "local_cafe" }`), `label:` overrides the caption with copy the case
-- | cannot be, and `disabled:` takes a predicate on the row — while it
-- | holds for the row last fed, the button is drawn disabled and reports
-- | no click (`button' @"Add" { icon: "add", disabled: isSoldOut }`).
-- | A decoration: `disabled: const false` is the button itself.
button'
  :: forall @l provided r v
   . IsSymbol l
  => Cons l { | r } () v
  => ConvertOptionsWithDefaults OptLabelIcon { label :: Maybe String, icon :: Maybe String, disabled :: { | r } -> Boolean } { | provided } { label :: Maybe String, icon :: Maybe String, disabled :: { | r } -> Boolean }
  => { | provided }
  -> PUI Web { | r } [ | v ]
button' = buttonOf @l (Just "mdc-button--raised")

-- | `button` at medium emphasis — outlined, no fill: an important action
-- | that is not *the* action of the screen.
outlinedButton
  :: forall @l r v
   . IsSymbol l
  => Cons l { | r } () v
  => PUI Web { | r } [ | v ]
outlinedButton = buttonOf @l (Just "mdc-button--outlined") {}

-- | `button` at the lowest emphasis — label only, no fill or outline: the
-- | dismissive or tertiary action (Cancel, Learn more), and what belongs in
-- | dialogs and cards.
textButton
  :: forall @l r v
   . IsSymbol l
  => Cons l { | r } () v
  => PUI Web { | r } [ | v ]
textButton = buttonOf @l Nothing {}

buttonOf
  :: forall @l provided r v
   . IsSymbol l
  => Cons l { | r } () v
  => ConvertOptionsWithDefaults OptLabelIcon { label :: Maybe String, icon :: Maybe String, disabled :: { | r } -> Boolean } { | provided } { label :: Maybe String, icon :: Maybe String, disabled :: { | r } -> Boolean }
  => Maybe String
  -> { | provided }
  -> PUI Web { | r } [ | v ]
buttonOf mModifier provided = disabledWhen config.disabled $ recordToVariantLeaf @l gestures $
  -- aria-label carries the caption VERBATIM: MD2's stylesheet uppercases the
  -- rendered label, and Chrome computes accessible names from rendered text,
  -- so without the stamp this button would announce and match as "COUNT"
  -- where its label says "Count" — presentation leaking into the name
  el "button" >>> cl "mdc-button" >>> modifier >>> "aria-label" := fromMaybe (reflectSymbol (Proxy @l)) config.label >>> init (newComponent material.ripple."MDCRipple") mempty mempty $ Semigroupoid.do
    static (span >>> cl "mdc-button__ripple")
    static (span >>> cl "mdc-button__focus-ring")
    case config.icon of
      Just icon' -> i >>> cl "material-icons" >>> cl "mdc-button__icon" >>> "aria-hidden" := "true" $ staticText icon'
      Nothing -> identity
    case config.label of
      Just label' -> span >>> cl "mdc-button__label" $ staticText label'
      Nothing -> identity
  where
  config = convertOptionsWithDefaults OptLabelIcon { label: Just (reflectSymbol (Proxy @l)), icon: Nothing, disabled: const false } provided :: { label :: Maybe String, icon :: Maybe String, disabled :: { | r } -> Boolean }
  modifier = case mModifier of
    Just m -> cl m
    Nothing -> identity


-- The `disabled` attribute of the element just built, set while `holds`
-- is true of the row fed: a disabled leaf reports no click.
disabledWhen :: forall r a. ({ | r } -> Boolean) -> PUI Web { | r } a -> PUI Web { | r } a
disabledWhen holds (PUI w) = PUI do
  reg <- w
  node <- gets _.sibling
  pure \prop -> reg prop <#> \leg row -> do
    if holds row then setAttribute node "disabled" "" else removeAttribute node "disabled"
    leg row

-- | The **floating action button**: the one action a screen is *for*, kept
-- | in view above the content. Reports on click carrying what it was
-- | showing, like `button`. The `icon` is required — a FAB is recognised by
-- | its glyph; the `label` — the extended FAB's words beside the glyph —
-- | defaults to the case label verbatim (`label: Nothing` gives
-- | the icon-only FAB, `label:` copy overrides).
fab
  :: forall @l r v
   . IsSymbol l
  => Cons l { | r } () v
  => String
  -> PUI Web { | r } [ | v ]
fab glyph = recordToVariantLeaf @l gestures $
  -- the announced name is the CASE label even for the glyph-only button —
  -- the action's word, never the icon ligature
  el "button" >>> cl "mdc-fab" >>> extended >>> "aria-label" := fromMaybe (reflectSymbol (Proxy @l)) config.label >>> init (newComponent material.ripple."MDCRipple") mempty mempty $ Semigroupoid.do
    static (div >>> cl "mdc-fab__ripple")
    static (span >>> cl "mdc-fab__focus-ring")
    span >>> cl "mdc-fab__icon" >>> cl "material-icons" $ staticText glyph
    case config.label of
      Just label' -> span >>> cl "mdc-fab__label" $ staticText label'
      Nothing -> identity
  where
  config = { label: Just (reflectSymbol (Proxy @l)) } :: { label :: Maybe String }
  extended = case config.label of
    Just _ -> cl "mdc-fab--extended"
    Nothing -> identity

-- | A **Material icon** as a static: `icon "check_circle"` draws the named
-- | glyph inline, spaced from the copy after it, and reads and changes
-- | nothing — decoration a pane can show by case (`icon "check_circle" #
-- | inCaseAt @"plated" @"state"`, diner's kitchen). Hidden from assistive
-- | technology: what it marks is said by the copy beside it or by the
-- | row's own state.
icon :: forall r. String -> PUI Web { | r } { | r }
icon name = el "span" >>> cl "material-icons" >>> "aria-hidden" := "true" >>> "style" := "vertical-align: middle; margin-inline-end: 8px;" $ staticText name

-- | A compact **icon-only action**, for toolbars, list rows and card
-- | corners where a labelled button would not fit. `label` is not drawn —
-- | it is what assistive technology announces, defaulting to
-- | the case label verbatim. For an icon that stays pressed
-- | (favourite, mute), use `iconToggle` instead.
iconButton :: forall @l r v. IsSymbol l => Cons l { | r } () v => String -> PUI Web { | r } [ | v ]
iconButton glyph = recordToVariantLeaf @l gestures $
  el "button" >>> cl "mdc-icon-button" >>> cl "material-icons" >>> "aria-label" := config.label >>> "data-mdc-ripple-is-unbounded" := "" >>> init (newComponent material.ripple."MDCRipple") mempty mempty $ Semigroupoid.do
    static (div >>> cl "mdc-icon-button__ripple")
    static (span >>> cl "mdc-icon-button__focus-ring")
    staticText glyph
  where
  config = { label: reflectSymbol (Proxy @l) } :: { label :: String }

-- | `iconButton` with options: `disabled:` takes a predicate on the row,
-- | as `button'`'s does — while it holds for the row last fed, the button
-- | is drawn disabled and reports no click (`iconButton' @"Add a portion"
-- | "add" { disabled: noneLeft }`, diner). `disabled: const false` is the
-- | button itself.
iconButton'
  :: forall @l provided r v
   . IsSymbol l
  => Cons l { | r } () v
  => ConvertOptionsWithDefaults OptLabelIcon { disabled :: { | r } -> Boolean } { | provided } { disabled :: { | r } -> Boolean }
  => String
  -> { | provided }
  -> PUI Web { | r } [ | v ]
iconButton' glyph provided = disabledWhen config.disabled (iconButton @l glyph)
  where
  config = convertOptionsWithDefaults OptLabelIcon { disabled: const false } provided :: { disabled :: { | r } -> Boolean }

-- | One choice in a `menu`: reports the data it was showing when picked,
-- | and the menu closes itself. The line's text defaults to
-- | the case label verbatim (`label:` overrides with real copy).
menuItem :: forall @l r v. IsSymbol l => Cons l { | r } () v => PUI Web { | r } [ | v ]
menuItem = recordToVariantLeaf @l gestures $
  li >>> cl "mdc-deprecated-list-item" >>> "role" := "menuitem" >>> "tabindex" := "-1" $ Semigroupoid.do
    static (span >>> cl "mdc-deprecated-list-item__ripple")
    span >>> cl "mdc-deprecated-list-item__text" $ staticText config.label
  where
  config = { label: reflectSymbol (Proxy @l) } :: { label :: String }

-- TODO support input types: email, text, password, number, search, tel, url
-- | The **filled text field** — Material's default single-line input.
-- | `floatingLabel` names the field and rises above the text once there is
-- | any, so the label is never lost while the field is filled in.
-- |
-- | Shows the string it is given and reports each edit; typing is never
-- | interrupted by values arriving from elsewhere. A whole-row citizen:
-- | fed the wide row, it edits field `l` and carries the rest.
filledTextField :: forall @l r b. IsSymbol l => Cons l String b r => PUI Web { | r } { | r }
filledTextField = let config = { floatingLabel: reflectSymbol (Proxy @l) } in fieldLeaf @l $ (textFieldLeaf "filled" config.floatingLabel "")

-- | `filledTextField` with a `hint` under it — a format or an example the
-- | label is not (`filledTextField' @"Start date" { hint: "DD.MM.YYYY" }`),
-- | so the label stays the field's name. Shown as MD2's persistent helper
-- | text, which describes the input.
filledTextField' :: forall @l r b. IsSymbol l => Cons l String b r => { hint :: String } -> PUI Web { | r } { | r }
filledTextField' { hint } = fieldLeaf @l $ hinted $ (textFieldLeaf "filled" (reflectSymbol (Proxy @l)) hint)

-- | `filledTextField` in Material's outlined variant — a border instead of
-- | a fill. Same behaviour; pick one variant and keep to it across a form.
outlinedTextField :: forall @l r b. IsSymbol l => Cons l String b r => PUI Web { | r } { | r }
outlinedTextField = let config = { floatingLabel: reflectSymbol (Proxy @l) } in fieldLeaf @l $ (textFieldLeaf "outlined" config.floatingLabel "")

-- | `outlinedTextField` with a `hint` under it, as `filledTextField'`.
outlinedTextField' :: forall @l r b. IsSymbol l => Cons l String b r => { hint :: String } -> PUI Web { | r } { | r }
outlinedTextField' { hint } = fieldLeaf @l $ hinted $ (textFieldLeaf "outlined" (reflectSymbol (Proxy @l)) hint)

-- | `filledTextField` read as a **number**: `filledNumberField @"Amount"
-- | @"number" @"invalid"` edits a field `[ number :: Number, invalid ::
-- | String ]` — the case names the view's, as `checkbox`'s are — holding
-- | the number when the text parses and the text itself when it does not,
-- | so an invalid entry is state a pane shows (`# inCaseAt
-- | @"invalid" @"Amount"`) and a `provided` withholds the submit on, never
-- | a fact only the DOM holds. `PUI.Web.numeral` states the parse and what a
-- | parsed number keeps of its text.
filledNumberField :: forall @l @n @i r b v nr ir. IsSymbol l => IsSymbol n => IsSymbol i => Cons l [ | v ] b r => Cons n Number nr v => Cons i String ir v => PUI Web { | r } { | r }
filledNumberField = fieldLeaf @l $ numeral @n @i (textFieldLeaf "filled" (reflectSymbol (Proxy @l)) "")

-- | `outlinedTextField` read as a number, as `filledNumberField`.
outlinedNumberField :: forall @l @n @i r b v nr ir. IsSymbol l => IsSymbol n => IsSymbol i => Cons l [ | v ] b r => Cons n Number nr v => Cons i String ir v => PUI Web { | r } { | r }
outlinedNumberField = fieldLeaf @l $ numeral @n @i (textFieldLeaf "outlined" (reflectSymbol (Proxy @l)) "")

-- | `filledTextField` read as a **whole number**: `filledIntegerField
-- | @"Portions" @"count" @"invalid"` edits a field `[ count :: Int, invalid
-- | :: String ]`, as `filledNumberField` does a `Number`; a fraction is
-- | invalid text. `PUI.Web.integral` states the parse.
filledIntegerField :: forall @l @n @i r b v nr ir. IsSymbol l => IsSymbol n => IsSymbol i => Cons l [ | v ] b r => Cons n Int nr v => Cons i String ir v => PUI Web { | r } { | r }
filledIntegerField = fieldLeaf @l $ integral @n @i (textFieldLeaf "filled" (reflectSymbol (Proxy @l)) "")

-- | `outlinedTextField` read as a whole number, as `filledIntegerField`.
outlinedIntegerField :: forall @l @n @i r b v nr ir. IsSymbol l => IsSymbol n => IsSymbol i => Cons l [ | v ] b r => Cons n Int nr v => Cons i String ir v => PUI Web { | r } { | r }
outlinedIntegerField = fieldLeaf @l $ integral @n @i (textFieldLeaf "outlined" (reflectSymbol (Proxy @l)) "")

-- the field and its helper line are siblings in MD2's markup, so a hinted
-- field is wrapped to stay one element under the label's stamp
hinted :: Ocular (PUI Web)
hinted = el "div" >>> "style" := "display: inline-flex; flex-direction: column;"

-- | `filledTextField` that waits `ms` after the last keystroke before
-- | reporting — for a field that drives expensive work (a search, a
-- | recomputed preview) and should not fire once per character.
debouncedTextField :: forall @l r b. IsSymbol l => Cons l String b r => { ms :: Number } -> PUI Web { | r } { | r }
debouncedTextField settleTime = fieldLeaf @l $ debounced settleTime (textFieldLeaf "filled" (reflectSymbol (Proxy @l)) "")

-- the raw MD2 text field — scalar, so private; the documented markup per
-- variant plus an `MDCTextField` foundation, values written through the
-- foundation's `value` property so the label float and line ripple stay
-- foundation-managed. Focus-guarded like `Web.input`: feeds never
-- clobber the field being typed in, but still echo so the row keeps
-- flowing. A field that waits for the typing to settle is this leaf
-- under `PUI`'s `debounced`, inside its field (`debouncedTextField`).
textFieldLeaf :: String -> String -> String -> PUI Web String String
textFieldLeaf variant floatingLabel hint = PUI do
  labelId <- liftEffect uniqueId
  hintId <- liftEffect uniqueId
  inputNode <- element "label" do
    if variant == "outlined"
      then chrome $ span >>> cl "mdc-notched-outline" $ Semigroupoid.do
        static (span >>> cl "mdc-notched-outline__leading")
        span >>> cl "mdc-notched-outline__notch" $
          span >>> cl "mdc-floating-label" >>> "id" := labelId $ staticText floatingLabel
        static (span >>> cl "mdc-notched-outline__trailing")
      else do
        chrome (static (span >>> cl "mdc-text-field__ripple"))
        chrome (span >>> cl "mdc-floating-label" >>> "id" := labelId $ staticText floatingLabel)
    element "input" (pure unit)
    clazz "mdc-text-field__input"
    attribute "type" "text"
    attribute "aria-labelledby" labelId
    when (hint /= "") $ attribute "aria-describedby" hintId
    node <- gets _.sibling
    when (variant == "filled") $
      chrome (static (span >>> cl "mdc-line-ripple"))
    pure node
  clazz "mdc-text-field"
  clazz ("mdc-text-field--" <> variant)
  fieldNode <- gets _.sibling
  comp <- liftEffect $ newComponent material.textField."MDCTextField" fieldNode
  when (hint /= "") $
    chrome (div >>> cl "mdc-text-field-helper-line" $ div >>> cl "mdc-text-field-helper-text" >>> cl "mdc-text-field-helper-text--persistent" >>> "id" := hintId $ staticText hint)
  pure $ textFieldRegistration comp inputNode

-- the shared text-field/text-area registration: write through the foundation's
-- `value` (focus-guarded, echoing), read the native input's events
textFieldRegistration :: Component -> Node -> Registration String String
textFieldRegistration comp inputNode = recordToRecordLeaf
  { show: setStringProp "value" comp
  , held: isFocused inputNode
  , reports: listenNode inputNode "input"
  , read: \_ -> getValue inputNode
  }

-- | The **multi-line text field**, sized in `rows` and `columns` of text (4 by 40 unless given) —
-- | a note, a description, a message. Otherwise `filledTextField`: the label
-- | floats (`floatingLabel` overrides it for real copy), shows a string,
-- | reports each edit, never interrupts typing.
filledTextArea :: forall @l r b provided. IsSymbol l => Cons l String b r => ConvertOptionsWithDefaults OptCaption { floatingLabel :: String, columns :: Int, rows :: Int } { | provided } { floatingLabel :: String, columns :: Int, rows :: Int } => { | provided } -> PUI Web { | r } { | r }
filledTextArea provided = let config = convertOptionsWithDefaults OptCaption { floatingLabel: reflectSymbol (Proxy @l), columns: 40, rows: 4 } provided in fieldLeaf @l $ PUI do
  labelId <- liftEffect uniqueId
  inputNode <- element "label" do
    chrome (static (span >>> cl "mdc-text-field__ripple"))
    chrome (span >>> cl "mdc-floating-label" >>> "id" := labelId $ staticText config.floatingLabel)
    node <- element "span" do
      element "textarea" (pure unit)
      clazz "mdc-text-field__input"
      attribute "rows" (show config.rows)
      attribute "cols" (show config.columns)
      attribute "aria-labelledby" labelId
      gets _.sibling
    clazz "mdc-text-field__resizer"
    chrome (static (span >>> cl "mdc-line-ripple"))
    pure node
  clazz "mdc-text-field"
  clazz "mdc-text-field--filled"
  clazz "mdc-text-field--textarea"
  fieldNode <- gets _.sibling
  comp <- liftEffect $ newComponent material.textField."MDCTextField" fieldNode
  pure $ textFieldRegistration comp inputNode

-- | The Material **checkbox**, captioned beside it by its label verbatim,
-- | properly associated, so clicking the words toggles the box and the
-- | whole line is a comfortable target.
-- |
-- | The field is a **named two-case variant** the application spells:
-- | `checkbox @"Terms" @"accepted" @"declined"` is ticked exactly while
-- | `"Terms"` sits at `accepted`; ticking reports `.accepted {}`, clearing
-- | reports `.declined {}`. Use a checkbox for a fact the user states as
-- | part of a form; use `toggleSwitch` for a setting that takes effect at
-- | once.
checkbox :: forall @l @c @n r b v cr nr. IsSymbol l => IsSymbol c => IsSymbol n => Cons l [ | v ] b r => Cons c {} cr v => Cons n {} nr v => PUI Web { | r } { | r }
checkbox = fieldLeaf @l $ PUI do
  checkboxId <- liftEffect uniqueId
  aRef <- liftEffect $ Ref.new {}
  parts <- element "div" do
    inputNode <- element "div" do
      element "input" (pure unit)
      clazz "mdc-checkbox__native-control"
      attribute "type" "checkbox"
      attribute "id" checkboxId
      node <- gets _.sibling
      chrome $ div >>> cl "mdc-checkbox__background" $ Semigroupoid.do
        staticHTML """
          <svg class="mdc-checkbox__checkmark" viewBox="0 0 24 24">
            <path class="mdc-checkbox__checkmark-path" fill="none" d="M1.73,12.91 8.1,19.28 22.79,4.59"></path>
          </svg>""" -- Without raw HTML it doesn't work
        static (div >>> cl "mdc-checkbox__mixedmark")
      chrome (static (div >>> cl "mdc-checkbox__ripple"))
      chrome (static (div >>> cl "mdc-checkbox__focus-ring"))
      pure node
    clazz "mdc-checkbox"
    cbNode <- gets _.sibling
    cbComp <- liftEffect $ newComponent material.checkbox."MDCCheckbox" cbNode
    chrome (label >>> "for" := checkboxId $ staticText (reflectSymbol (Proxy @l)))
    pure { inputNode, cbComp }
  clazz "mdc-form-field"
  ffNode <- gets _.sibling
  ffComp <- liftEffect $ newComponent material.formField."MDCFormField" ffNode
  liftEffect $ setFormFieldInput ffComp parts.cbComp
  pure $ recordToRecordLeaf
    { show: \ma -> do
        case Variant.prj (Proxy @c) ma of
          Nothing -> setChecked parts.inputNode false
          Just newa -> do
            setChecked parts.inputNode true
            Ref.write newa aRef
    , held: pure false
    , reports: listenNode parts.inputNode "change"
    , read: \_ -> do
        checked <- getChecked parts.inputNode
        a <- Ref.read aRef
        pure (if checked then Variant.inj (Proxy @c) a else Variant.inj (Proxy @n) {})
    }

-- | The Material **radio group**: one choice among a handful, every option
-- | visible and comparable at a glance. Beyond about five options, or where
-- | the options don't deserve the space, use `select`.
-- |
-- | The options are leaves, one per case of the field, merged
-- | `OneOf.do` in the order they are shown:
-- | `radioButton @"Roast" $ OneOf.do radio @"Light"; radio @"Dark"`.
-- | The merge closes the field's cases; the group lifts it onto field `l`,
-- | so the state always has one. Two siblings hold a variant instead:
-- | `radioButtonUnpicked @l @c` for a choice owed but not yet made,
-- | `radioButtonOptional @l @c @n` for one the user may leave unmade. Every
-- | one is an editor: every feed is answered with the row, every pick
-- | stored.
-- A selector group in three forms, over one clearing of its options:
-- every feed first shows nothing picked, then the one option with the
-- fed case shows itself, so a case that is no option's (an unpicked one) shows
-- nothing. The plain form's field holds the options' case; the `…Unpicked`
-- form's is a variant whose case `c` holds it, every other case unpicked;
-- the `…Optional` form adds a named none case `n` that the user's clearing
-- gesture stores.
radioButton :: forall @l w b r. IsSymbol l => Cons l [ | w ] b r => PUI Web [ | w ] [ | w ] -> PUI Web { | r } { | r }
radioButton options = fieldLeaf @l $ radioGroupOf options

-- | `radioButton` for a choice owed but not yet made: field `l` is a variant
-- | whose case `c` holds the options' case, seeded at an unpicked case;
-- | nothing is checked until the user picks, and a pick cannot be taken back.
radioButtonUnpicked :: forall @l @c w b1 v b r. IsSymbol l => IsSymbol c => Cons c [ | w ] b1 v => Cons l [ | v ] b r => PUI Web [ | w ] [ | w ] -> PUI Web { | r } { | r }
radioButtonUnpicked options = fieldLeaf @l $ radioGroupOf (focusCase @c options)

-- | `radioButton` for a choice the user may leave unmade: field `l` is a
-- | variant whose case `c` holds the options' case and case `n` none,
-- | seeded at `n`; pressing the checked radio again clears it, storing `n`.
radioButtonOptional :: forall @l @c @n w b1 b2 v b r. IsSymbol l => IsSymbol c => IsSymbol n => Cons c [ | w ] b1 v => Cons n {} b2 v => Cons l [ | v ] b r => PUI Web [ | w ] [ | w ] -> PUI Web { | r } { | r }
radioButtonOptional options = fieldLeaf @l $ radioGroupOf (clearedByRepress @n radioBeforeClick (focusCase @c options))

radioGroupOf :: forall w. PUI Web [ | w ] [ | w ] -> PUI Web [ | w ] [ | w ]
radioGroupOf options =
  div >>> "style" := "display: flex; flex-direction: column; align-items: flex-start;" >>> "role" := "radiogroup" $ PUI do
    { result: inner, members } <- grouping (un PUI options)
    liftEffect do
      groupName <- uniqueId
      members >>= traverse_ \m -> setAttribute m.node "name" groupName
    pure \prop -> inner prop <#> \leg a -> unpickAll members *> leg a

radioBeforeClick :: Node -> Effect Unit -> Effect Unit
radioBeforeClick container snapshot = do
  listenNode container "pointerdown" snapshot
  listenNode container "keydown" snapshot

-- | One option of a `radioButton` group: an MD2 radio captioned by its case.
-- | The native radio reports a change only when it becomes checked, so
-- | only a new pick leaves.
radio :: forall @c v b o. IsSymbol c => Cons c {} () v => Cons c {} b o => PUI Web [ | v ] [ | o ]
radio = optionOver @c $ PUI do
  uid <- liftEffect uniqueId
  chrome $ div >>> cl "mdc-form-field" $ Semigroupoid.do
    staticHTML (radioMarkup uid)
    label >>> "for" := uid $ staticText (reflectSymbol (Proxy @c))
  root <- gets _.sibling
  inputNode <- liftEffect $ querySelectorIn root "input"
  _ <- member { node: inputNode, picked: getChecked inputNode, unpick: setChecked inputNode false }
  liftEffect do
    radioNode <- querySelectorIn root ".mdc-radio"
    radioComp <- newComponent material.radio."MDCRadio" radioNode
    ffComp <- newComponent material.formField."MDCFormField" root
    setFormFieldInput ffComp radioComp
    pure $ optionLeaf
      { show: setChecked inputNode true
      , reports: listenNode inputNode "change"
      , picked: getChecked inputNode
      }
  where
  radioMarkup uid =
    "<div class=\"mdc-radio\">"
      <> "<input class=\"mdc-radio__native-control\" type=\"radio\" id=\"" <> uid <> "\">"
      <> "<div class=\"mdc-radio__background\"><div class=\"mdc-radio__outer-circle\"></div><div class=\"mdc-radio__inner-circle\"></div></div>"
      <> "<div class=\"mdc-radio__ripple\"></div>"
      <> "<div class=\"mdc-radio__focus-ring\"></div>"
      <> "</div>"

-- | The Material **switch**: a setting that takes effect the moment it is
-- | flipped — notifications on, dark mode on. (A `checkbox` states a fact
-- | to be submitted with the rest of a form; a switch acts immediately.)
toggleSwitch :: forall @l r b. IsSymbol l => Cons l Boolean b r => PUI Web { | r } { | r }
toggleSwitch = let config = { label: reflectSymbol (Proxy @l) } in fieldLeaf @l $ (switchLeaf config.label)

switchLeaf :: String -> PUI Web Boolean Boolean
switchLeaf lbl = el "div" >>> "style" := "display: flex; align-items: center; gap: 8px;" $ PUI do
  switchId <- liftEffect uniqueId
  chrome (staticHTML (switchMarkup switchId))
  node <- gets _.sibling
  comp <- liftEffect $ newComponent material.switchControl."MDCSwitch" node
  chrome (label >>> "for" := switchId $ staticText lbl)
  -- MDCSwitch toggles itself on click; read the post-toggle state
  pure $ recordToRecordLeaf
    { show: setBoolProp "selected" comp
    , held: pure false
    , reports: listenNode node "click"
    , read: \_ -> getBoolProp "selected" comp
    }
  where
  switchMarkup switchId =
    "<button id=\"" <> switchId <> "\" class=\"mdc-switch mdc-switch--unselected\" type=\"button\" role=\"switch\" aria-checked=\"false\">"
      <> """
      <div class="mdc-switch__track"></div>
      <div class="mdc-switch__handle-track">
        <div class="mdc-switch__handle">
          <div class="mdc-switch__shadow"><div class="mdc-elevation-overlay"></div></div>
          <div class="mdc-switch__ripple"></div>
          <div class="mdc-switch__focus-ring-wrapper"><div class="mdc-switch__focus-ring"></div></div>
          <div class="mdc-switch__icons">
            <svg class="mdc-switch__icon mdc-switch__icon--on" viewBox="0 0 24 24"><path d="M19.69,5.23L8.96,15.96l-4.65-4.65L3,12.62l6.31,6.31l12-12L19.69,5.23z" /></svg>
            <svg class="mdc-switch__icon mdc-switch__icon--off" viewBox="0 0 24 24"><path d="M20 13H4v-2h16v2z" /></svg>
          </div>
        </div>
      </div>
    </button>"""

-- | The **slider**: a quantity chosen by feel, where the range matters more
-- | than the exact number — a volume, a tip, a budget.
-- |
-- | The range is part of the quantity: `{ current, min, max, step }` is one
-- | value, so the limits come from the data and may change while
-- | the app runs, and a range nobody supplied is a compile error. `step` is
-- | `.discrete n` or `.continuous {}`.
-- |
-- | It reports on **release**, once per adjustment, so one drag is one
-- | entry in the history — one undo step, one audit line. For a readout
-- | that follows the thumb, use `sliderLive`.
slider :: forall @l r b. IsSymbol l => Cons l { current :: Number, min :: Number, max :: Number, step :: [ discrete :: Number, continuous :: {} ] } b r => PUI Web { | r } { | r }
slider = let config = { label: reflectSymbol (Proxy @l) } in fieldLeaf @l $ (sliderLeaf false config.label)

-- | `slider` reporting continuously while the thumb moves — for a live
-- | readout or preview that has to follow the drag. Whatever it drives
-- | should be cheap to redo; a drag that should land in the history as one
-- | change needs the plain `slider`.
sliderLive :: forall @l r b. IsSymbol l => Cons l { current :: Number, min :: Number, max :: Number, step :: [ discrete :: Number, continuous :: {} ] } b r => PUI Web { | r } { | r }
sliderLive = let config = { label: reflectSymbol (Proxy @l) } in fieldLeaf @l $ (sliderLeaf true config.label)

-- `MDCSlider`'s value API is method-based (`getValue`/`setValue`), the one
-- foundation here off the property-wiring convention; its bounds are
-- read from the DOM at construction only, so a bounds change rewrites the
-- input attributes and constructs a fresh foundation over the same markup
sliderLeaf :: Boolean -> String -> PUI Web { current :: Number, min :: Number, max :: Number, step :: [ discrete :: Number, continuous :: {} ] } { current :: Number, min :: Number, max :: Number, step :: [ discrete :: Number, continuous :: {} ] }
sliderLeaf live label = PUI do
  chrome (staticHTML markup)
  node <- gets _.sibling
  liftEffect $ querySelectorIn node "input" >>= \input -> setAttribute input "aria-label" label
  stateRef <- liftEffect $ Ref.new Nothing
  let
    scoped q = do
      st <- Ref.read stateRef
      case st of
        Just s | s.quantity.min == q.min, s.quantity.max == q.max, s.quantity.step == q.step -> do
          Ref.write (Just s { quantity = q }) stateRef
          pure s.comp
        _ -> do
          for_ st \s -> destroyComponent s.comp
          Variant.match
            { discrete: \step -> configureMdcSlider node q.min q.max step true q.current
            , continuous: \_ -> configureMdcSlider node q.min q.max 0.0 false q.current
            } q.step
          comp <- newComponent material.slider."MDCSlider" node
          Ref.write (Just { comp, quantity: q }) stateRef
          pure comp
  -- the foundation's events surface on the root node, and the node outlives
  -- every rebuild — so listen once, not per rebuild inside `scoped`
  -- (`MDCComponent.listen` is `addEventListener` and `destroy` removes
  -- nothing, so re-listening per rebuild would leak a handler each time);
  -- the read goes through the *current* foundation in the state ref, since
  -- a bounds change replaces it
  pure $ recordToRecordLeaf
    { show: \q -> do
        comp <- scoped q
        setSliderValue comp q.current
        -- construction may have happened before styles applied; re-measure
        layoutComponent comp
    , held: pure false
    , reports: \report -> do
        when live $ listenNode node "MDCSlider:input" report
        listenNode node "MDCSlider:change" report
    , read: \q -> do
        st <- Ref.read stateRef
        case st of
          Just st' -> getSliderValue st'.comp <#> \v -> q { current = v }
          Nothing -> pure q
    }
  where
  markup =
    "<div class=\"mdc-slider\" style=\"min-width: 200px;\">"
      <> "<input class=\"mdc-slider__input\" type=\"range\" min=\"0\" max=\"100\" value=\"0\">"
      <> "<div class=\"mdc-slider__track\">"
      <> "<div class=\"mdc-slider__track--inactive\"></div>"
      <> "<div class=\"mdc-slider__track--active\"><div class=\"mdc-slider__track--active_fill\"></div></div>"
      <> "</div>"
      <> "<div class=\"mdc-slider__thumb\">"
      <> "<div class=\"mdc-slider__thumb-knob\"></div>"
      <> "</div>"
      <> "</div>"

-- | The **range slider**: an interval chosen by feel between two thumbs — a
-- | price band, a time window, the hours a shop is open. Like `slider`'s
-- | quantity the interval is one value, `{ start, end, min, max,
-- | step }`, its bounds from the data; `start ≤ end` is the value's
-- | invariant, which the thumbs cannot cross. Reports on **release**, once
-- | per adjustment, like `slider`; `rangeSliderLive` follows the drag.
-- | (HTML's `rangeInput` is the native single-thumb input, a quantity.)
rangeSlider :: forall @l r b. IsSymbol l => Cons l { start :: Number, end :: Number, min :: Number, max :: Number, step :: [ discrete :: Number, continuous :: {} ] } b r => PUI Web { | r } { | r }
rangeSlider = fieldLeaf @l $ rangeSliderLeaf false (reflectSymbol (Proxy @l))

-- | `rangeSlider` reporting continuously while a thumb moves, as
-- | `sliderLive` does.
rangeSliderLive :: forall @l r b. IsSymbol l => Cons l { start :: Number, end :: Number, min :: Number, max :: Number, step :: [ discrete :: Number, continuous :: {} ] } b r => PUI Web { | r } { | r }
rangeSliderLive = fieldLeaf @l $ rangeSliderLeaf true (reflectSymbol (Proxy @l))

-- `sliderLeaf` over MDC's two-thumb markup: the foundation's `getValue`/
-- `setValue` are the end thumb, `getValueStart`/`setValueStart` the start,
-- and a write that would cross the thumbs is ordered so it never does
rangeSliderLeaf :: Boolean -> String -> PUI Web { start :: Number, end :: Number, min :: Number, max :: Number, step :: [ discrete :: Number, continuous :: {} ] } { start :: Number, end :: Number, min :: Number, max :: Number, step :: [ discrete :: Number, continuous :: {} ] }
rangeSliderLeaf live label = PUI do
  chrome (staticHTML markup)
  node <- gets _.sibling
  liftEffect do
    querySelectorIn node ".mdc-slider__input:first-of-type" >>= \i -> setAttribute i "aria-label" (label <> " start")
    querySelectorIn node ".mdc-slider__input:last-of-type" >>= \i -> setAttribute i "aria-label" (label <> " end")
  stateRef <- liftEffect $ Ref.new Nothing
  let
    scoped q = do
      st <- Ref.read stateRef
      case st of
        Just s | s.interval.min == q.min, s.interval.max == q.max, s.interval.step == q.step -> do
          Ref.write (Just s { interval = q }) stateRef
          pure s.comp
        _ -> do
          for_ st \s -> destroyComponent s.comp
          Variant.match
            { discrete: \step -> configureMdcRangeSlider node q.min q.max step true q.start q.end
            , continuous: \_ -> configureMdcRangeSlider node q.min q.max 0.0 false q.start q.end
            } q.step
          comp <- newComponent material.slider."MDCSlider" node
          Ref.write (Just { comp, interval: q }) stateRef
          pure comp
  pure $ recordToRecordLeaf
    { show: \q -> do
        comp <- scoped q
        end' <- getSliderValue comp
        if q.start <= end'
          then setSliderValueStart comp q.start *> setSliderValue comp q.end
          else setSliderValue comp q.end *> setSliderValueStart comp q.start
        layoutComponent comp
    , held: pure false
    , reports: \report -> do
        when live $ listenNode node "MDCSlider:input" report
        listenNode node "MDCSlider:change" report
    , read: \q -> do
        st <- Ref.read stateRef
        case st of
          Just st' -> do
            start <- getSliderValueStart st'.comp
            end <- getSliderValue st'.comp
            pure q { start = start, end = end }
          Nothing -> pure q
    }
  where
  markup =
    "<div class=\"mdc-slider mdc-slider--range\" style=\"min-width: 200px;\">"
      <> "<input class=\"mdc-slider__input\" type=\"range\" min=\"0\" max=\"50\" value=\"25\">"
      <> "<input class=\"mdc-slider__input\" type=\"range\" min=\"25\" max=\"100\" value=\"75\">"
      <> "<div class=\"mdc-slider__track\">"
      <> "<div class=\"mdc-slider__track--inactive\"></div>"
      <> "<div class=\"mdc-slider__track--active\"><div class=\"mdc-slider__track--active_fill\"></div></div>"
      <> "</div>"
      <> "<div class=\"mdc-slider__thumb\">"
      <> "<div class=\"mdc-slider__thumb-knob\"></div>"
      <> "</div>"
      <> "<div class=\"mdc-slider__thumb\">"
      <> "<div class=\"mdc-slider__thumb-knob\"></div>"
      <> "</div>"
      <> "</div>"

-- | The Material **exposed dropdown**: one choice out of a list too long to
-- | lay out in the open. The field's label names it and stays visible
-- | above the choice once one is made. For a handful of options worth
-- | comparing side by side, prefer `radioButton` or `segmentedButton`.
-- |
-- | Same selection contract as `radioButton`, with the same two siblings
-- | (`selectUnpicked`, `selectOptional`); its options are `option` leaves.
select :: forall @l w b r. IsSymbol l => Cons l [ | w ] b r => PUI Web [ | w ] [ | w ] -> PUI Web { | r } { | r }
select options = fieldLeaf @l $ selectGroupOf @l false options

-- | `select` whose options the row fed may rule out: `select' @"Table"
-- | { unavailable: busyTables }` draws every option and disables the cases
-- | `unavailable` returns for the row it is fed, re-read on every feed — a
-- | disabled option is shown, never pickable. A decoration of `select`,
-- | so its editor laws are `select`'s, and `select' { unavailable: const
-- | [] } ≈ select`; a disabled case already stored stays shown, the
-- | state's to change.
select' :: forall @l w b r. IsSymbol l => Cons l [ | w ] b r => { unavailable :: { | r } -> Array [ | w ] } -> PUI Web [ | w ] [ | w ] -> PUI Web { | r } { | r }
select' { unavailable } options = PUI do
  reg <- un PUI (select @l options)
  node <- gets _.sibling
  pure \prop -> reg prop <#> \leg row -> do
    disableOptions node (map caseText (unavailable row))
    leg row

-- | `select` for a choice owed but not yet made: field `l` is a variant
-- | whose case `c` holds the options' case, seeded at an unpicked case;
-- | nothing is picked until the user picks, and a pick cannot be taken back.
selectUnpicked :: forall @l @c w b1 v b r. IsSymbol l => IsSymbol c => Cons c [ | w ] b1 v => Cons l [ | v ] b r => PUI Web [ | w ] [ | w ] -> PUI Web { | r } { | r }
selectUnpicked options = fieldLeaf @l $ selectGroupOf @l false (focusCase @c options)

-- | `select` for a choice the user may leave unmade: field `l` is a
-- | variant whose case `c` holds the options' case and case `n` none,
-- | seeded at `n`; an empty first option, which picked stores `n` again.
selectOptional :: forall @l @c @n w b1 b2 v b r. IsSymbol l => IsSymbol c => IsSymbol n => Cons c [ | w ] b1 v => Cons n {} b2 v => Cons l [ | v ] b r => PUI Web [ | w ] [ | w ] -> PUI Web { | r } { | r }
selectOptional options = fieldLeaf @l $ selectGroupOf @l true (blankEmits @n (focusCase @c options))

-- MDCSelect reads its items at construction, so the group builds the
-- documented markup with the options' items in its list first, then the
-- foundation over it, stashed on the root for the options to reach. Every
-- programmatic pick is quiet (no MDCSelect:change), so the change event
-- is the user's alone.
selectGroupOf :: forall @l w. IsSymbol l => Boolean -> PUI Web [ | w ] [ | w ] -> PUI Web [ | w ] [ | w ]
selectGroupOf blank options = div >>> cl "mdc-select" >>> cl "mdc-select--filled" >>> "style" := "min-width: 200px;" $ PUI do
  root <- gets _.parent
  labelId <- liftEffect uniqueId
  textId <- liftEffect uniqueId
  chrome $ div >>> cl "mdc-select__anchor" >>> "role" := "button" >>> "aria-haspopup" := "listbox" >>> "aria-expanded" := "false" >>> "aria-labelledby" := (labelId <> " " <> textId) $ Semigroupoid.do
    static (span >>> cl "mdc-select__ripple")
    span >>> cl "mdc-floating-label" >>> "id" := labelId $ staticText (reflectSymbol (Proxy @l))
    staticText " "
    staticHTML (anchorRest textId)
  inner <- element "div" do
    inner <- element "ul" do
      when blank $ chrome (staticHTML "<li class=\"mdc-deprecated-list-item\" data-value=\"\" role=\"option\" aria-selected=\"false\"><span class=\"mdc-deprecated-list-item__ripple\"></span></li>")
      un PUI options
    attribute "class" "mdc-deprecated-list"
    attribute "role" "listbox"
    pure inner
  attribute "class" "mdc-select__menu mdc-menu mdc-menu-surface mdc-menu-surface--fullwidth"
  comp <- liftEffect $ newComponent material.select."MDCSelect" root
  liftEffect $ stashComponent root comp
  pure \prop -> inner prop <#> \leg a -> selectQuietly comp "" *> leg a
  where
  anchorRest textId =
    "<span class=\"mdc-select__selected-text-container\"><span class=\"mdc-select__selected-text\" id=\"" <> textId <> "\"></span></span>"
      <> "<span class=\"mdc-select__dropdown-icon\">"
      <> "<svg class=\"mdc-select__dropdown-icon-graphic\" viewBox=\"7 10 10 5\" focusable=\"false\">"
      <> "<polygon class=\"mdc-select__dropdown-icon-inactive\" stroke=\"none\" fill-rule=\"evenodd\" points=\"7 10 12 15 17 10\"></polygon>"
      <> "<polygon class=\"mdc-select__dropdown-icon-active\" stroke=\"none\" fill-rule=\"evenodd\" points=\"7 15 12 10 17 15\"></polygon>"
      <> "</svg>"
      <> "</span>"
      <> "<span class=\"mdc-line-ripple\"></span>"

-- The clearing of an optional select: picking the empty option emits `n`.
blankEmits :: forall @n b v. IsSymbol n => Cons n {} b v => PUI Web [ | v ] [ | v ] -> PUI Web [ | v ] [ | v ]
blankEmits options = PUI do
  items <- gets _.parent
  reg <- un PUI options
  pure \prop -> do
    leg <- reg prop
    root <- closestOf ".mdc-select" items
    listenNode root "MDCSelect:change" do
      value <- componentWithin ".mdc-select" root >>= getStringProp "value"
      when (value == "") $ void $ prop (Variant.inj (Proxy @n) {})
    pure leg

-- | One option of a `select`: a list item headed by its case, its value
-- | the case too.
option :: forall @c v b o. IsSymbol c => Cons c {} () v => Cons c {} b o => PUI Web [ | v ] [ | o ]
option = optionOver @c $ PUI do
  chrome $ li >>> cl "mdc-deprecated-list-item" >>> "data-value" := tag >>> "role" := "option" >>> "aria-selected" := "false" $ Semigroupoid.do
    static (span >>> cl "mdc-deprecated-list-item__ripple")
    span >>> cl "mdc-deprecated-list-item__text" $ staticText tag
  item <- gets _.sibling
  pure $ optionLeaf
    { show: componentWithin ".mdc-select" item >>= \comp -> selectQuietly comp tag
    , reports: \k -> closestOf ".mdc-select" item >>= \root -> listenNode root "MDCSelect:change" k
    , picked: componentWithin ".mdc-select" item >>= getStringProp "value" <#> (_ == tag)
    }
  where
  tag = reflectSymbol (Proxy @c)

-- | The Material **segmented button**: two to five options joined in one
-- | editor, all visible, one selected — a filter row, a view switch, a
-- | size. Compact where a radio group would be airy and a dropdown would
-- | hide the alternatives. Same selection contract as `select`; its
-- | options are `segment` leaves.
segmentedButton :: forall @l w b r. IsSymbol l => Cons l [ | w ] b r => PUI Web [ | w ] [ | w ] -> PUI Web { | r } { | r }
segmentedButton options = fieldLeaf @l $ segmentGroupOf options

-- | `segmentedButton` for a choice owed but not yet made: field `l` is a
-- | variant whose case `c` holds the options' case, seeded at an unpicked
-- | case; nothing is selected until the user picks, and a pick cannot be
-- | taken back.
segmentedButtonUnpicked :: forall @l @c w b1 v b r. IsSymbol l => IsSymbol c => Cons c [ | w ] b1 v => Cons l [ | v ] b r => PUI Web [ | w ] [ | w ] -> PUI Web { | r } { | r }
segmentedButtonUnpicked options = fieldLeaf @l $ segmentGroupOf (focusCase @c options)

-- | `segmentedButton` for a choice the user may leave unmade: field `l` is
-- | a variant whose case `c` holds the options' case and case `n` none,
-- | seeded at `n`; clicking the selected segment again clears it, storing
-- | `n` again.
segmentedButtonOptional :: forall @l @c @n w b1 b2 v b r. IsSymbol l => IsSymbol c => IsSymbol n => Cons c [ | w ] b1 v => Cons n {} b2 v => Cons l [ | v ] b r => PUI Web [ | w ] [ | w ] -> PUI Web { | r } { | r }
segmentedButtonOptional options = fieldLeaf @l $ segmentGroupOf (clearedByRepress @n segmentBeforeClick (focusCase @c options))

segmentGroupOf :: forall w. PUI Web [ | w ] [ | w ] -> PUI Web [ | w ] [ | w ]
segmentGroupOf options = div >>> cl "mdc-segmented-button" >>> cl "mdc-segmented-button--single-select" >>> "role" := "radiogroup" $ PUI do
  { result: inner, members } <- grouping (un PUI options)
  pure \prop -> inner prop <#> \leg a -> unpickAll members *> leg a

-- | One segment of a `segmentedButton`, captioned by its case. Pressing
-- | the segment already selected picks nothing new.
segment :: forall @c v b o. IsSymbol c => Cons c {} () v => Cons c {} b o => PUI Web [ | v ] [ | o ]
segment = optionOver @c $ PUI do
  -- aria-label = the case verbatim: MD2 uppercases the rendered segment
  -- text, and the computed name follows rendering without the stamp
  chrome $ el "button" >>> cl "mdc-segmented-button__segment" >>> "role" := "radio" >>> "aria-checked" := "false" >>> "aria-label" := tag $ Semigroupoid.do
    static (div >>> cl "mdc-segmented-button__ripple")
    div >>> cl "mdc-segmented-button__label" $ staticText tag
  node <- gets _.sibling
  members <- member
    { node
    , picked: hasClass segmentSelected node
    , unpick: do
        setClassIf node segmentSelected false
        setAttribute node "aria-checked" "false"
    }
  let
    selectSelf = do
      unpickAll members
      setClassIf node segmentSelected true
      setAttribute node "aria-checked" "true"
  pure $ optionLeaf
    { show: selectSelf
    , reports: \k -> listenNode node "click" do
        already <- hasClass segmentSelected node
        unless already (selectSelf *> k)
    , picked: pure true
    }
  where
  tag = reflectSymbol (Proxy @c)

segmentSelected :: String
segmentSelected = "mdc-segmented-button__segment--selected"

segmentBeforeClick :: Node -> Effect Unit -> Effect Unit
segmentBeforeClick container snapshot = listenCapture container "click" snapshot

-- | The Material **filter chip**: a small tag the user switches on or off,
-- | showing a checkmark while on. Chips come in sets where any number may
-- | be active at once — dietary tags, categories, facets. Put them in a
-- | `chipSet`.
filterChip :: forall @l r b. IsSymbol l => Cons l Boolean b r => PUI Web { | r } { | r }
filterChip = let config = { label: reflectSymbol (Proxy @l) } in fieldLeaf @l $ (chipLeaf config.label)

-- deprecated `mdc-chip` markup on purpose: the prebuilt v14 CSS bundle has
-- no `mdc-evolution-chip` rules at all
chipLeaf :: String -> PUI Web Boolean Boolean
chipLeaf lbl = PUI do
  chrome $ div >>> cl "mdc-chip" >>> "role" := "row" $ Semigroupoid.do
    staticHTML chipMarkup
    span >>> "role" := "gridcell" $ span >>> "role" := "checkbox" >>> "tabindex" := "0" >>> "aria-checked" := "false" >>> cl "mdc-chip__primary-action" $ span >>> cl "mdc-chip__text" $ staticText lbl
  node <- gets _.sibling
  actionNode <- liftEffect $ querySelectorIn node ".mdc-chip__primary-action"
  stateRef <- liftEffect $ Ref.new false
  let render b = do
        Ref.write b stateRef
        setClassIf node "mdc-chip--selected" b
        setAttribute actionNode "aria-checked" (if b then "true" else "false")
  -- the deprecated chip toggles nothing itself: a click flips the kept state
  pure $ recordToRecordLeaf
    { show: render
    , held: pure false
    , reports: listenNode node "click"
    , read: \_ -> do
        b <- not <$> Ref.read stateRef
        render b
        pure b
    }
  where
  chipMarkup =
    "<div class=\"mdc-chip__ripple\"></div>"
      <> "<span class=\"mdc-chip__checkmark\">"
      <> "<svg class=\"mdc-chip__checkmark-svg\" viewBox=\"-2 -3 30 30\">"
      <> "<path class=\"mdc-chip__checkmark-path\" fill=\"none\" stroke=\"black\" d=\"M1.73,12.91 8.1,19.28 22.79,4.59\" />"
      <> "</svg>"
      <> "</span>"

-- | An **icon that stays pressed** — favourite, bookmark, mute, pin:
-- | `onIcon` is shown while it is on, `offIcon` while it is off, and
-- | `label` is what assistive technology announces. The compact form of a
-- | `toggleSwitch`, for list rows and toolbars.
iconToggle :: forall @l r b provided. IsSymbol l => Cons l Boolean b r => ConvertOptionsWithDefaults OptCaption { label :: String } { | provided } { onIcon :: String, offIcon :: String, label :: String } => { | provided } -> PUI Web { | r } { | r }
iconToggle provided = let config = convertOptionsWithDefaults OptCaption { label: reflectSymbol (Proxy @l) } provided in fieldLeaf @l $ (iconToggleLeaf config)

iconToggleLeaf :: { onIcon :: String, offIcon :: String, label :: String } -> PUI Web Boolean Boolean
iconToggleLeaf config = PUI do
  chrome $ el "button" >>> cl "mdc-icon-button" >>> "aria-label" := config.label >>> "aria-pressed" := "false" $ Semigroupoid.do
    static (div >>> cl "mdc-icon-button__ripple")
    static (span >>> cl "mdc-icon-button__focus-ring")
    i >>> cl "material-icons" >>> cl "mdc-icon-button__icon" >>> cl "mdc-icon-button__icon--on" $ staticText config.onIcon
    i >>> cl "material-icons" >>> cl "mdc-icon-button__icon" $ staticText config.offIcon
  node <- gets _.sibling
  comp <- liftEffect $ newComponent material.iconButton."MDCIconButtonToggle" node
  pure $ recordToRecordLeaf
    { show: setBoolProp "on" comp
    , held: pure false
    , reports: listen comp "MDCIconButtonToggle:change"
    , read: \_ -> getBoolProp "on" comp
    }

-- | The Material **tab bar**: the top-level sections of one screen, one
-- | open at a time. Arrow-key navigation and the sliding indicator come
-- | with it. Its options are `tab` leaves (`tab'` with an icon).
-- |
-- | Unlike `segmentedButton` a tab bar is never in a "nothing picked"
-- | state — some section is always open — which is what makes it the
-- | selector to build a sectioned editor around: the tab bar beside one
-- | `inCase @l` editor pane per section, each pane editing its own part of
-- | the state.
-- MDCTabBar reads its tabs at construction, so the group builds the
-- documented markup with the tabs inside its scroll content first, then
-- the foundation over it, stashed on the root for the tabs to reach.
tabBar :: forall @l w b r. IsSymbol l => Cons l [ | w ] b r => PUI Web [ | w ] [ | w ] -> PUI Web { | r } { | r }
tabBar options = fieldLeaf @l $ div >>> cl "mdc-tab-bar" >>> "role" := "tablist" $ PUI do
  root <- gets _.parent
  inner <- element "div" do
    inner <- element "div" do
      inner <- element "div" (un PUI options)
      clazz "mdc-tab-scroller__scroll-content"
      pure inner
    clazz "mdc-tab-scroller__scroll-area"
    pure inner
  clazz "mdc-tab-scroller"
  comp <- liftEffect $ newComponent material.tabBar."MDCTabBar" root
  liftEffect $ stashComponent root comp
  pure inner

-- | One tab of a `tabBar`, captioned by its case.
tab :: forall @c v b o. IsSymbol c => Cons c {} () v => Cons c {} b o => PUI Web [ | v ] [ | o ]
tab = tabWith @c Nothing

-- | `tab` with a Material icon drawn above its caption.
tab' :: forall @c v b o. IsSymbol c => Cons c {} () v => Cons c {} b o => { icon :: String } -> PUI Web [ | v ] [ | o ]
tab' { icon: glyph } = tabWith @c (Just glyph)

-- A programmatic activation fires MDCTabBar:activated too; the wiring's
-- busy guard drops it.
tabWith :: forall @c v b o. IsSymbol c => Cons c {} () v => Cons c {} b o => Maybe String -> PUI Web [ | v ] [ | o ]
tabWith glyph = optionOver @c $ PUI do
  -- aria-label = the case verbatim: MD2 uppercases the rendered tab
  -- text, and the computed name follows rendering without the stamp
  chrome $ el "button" >>> cl "mdc-tab" >>> "role" := "tab" >>> "aria-selected" := "false" >>> "tabindex" := "-1" >>> "aria-label" := tag $ Semigroupoid.do
    span >>> cl "mdc-tab__content" $ Semigroupoid.do
      maybe identity (\icn -> span >>> cl "mdc-tab__icon" >>> cl "material-icons" >>> "aria-hidden" := "true" $ staticText icn) glyph
      span >>> cl "mdc-tab__text-label" $ staticText tag
    staticHTML tabRest
  node <- gets _.sibling
  pure $ optionLeaf
    { show: componentWithin ".mdc-tab-bar" node >>= \comp -> activateTabNode comp node
    , reports: \k -> closestOf ".mdc-tab-bar" node >>= \bar -> listenNode bar "MDCTabBar:activated" k
    , picked: hasClass "mdc-tab--active" node
    }
  where
  tag = reflectSymbol (Proxy @c)
  tabRest =
    "<span class=\"mdc-tab-indicator\"><span class=\"mdc-tab-indicator__content mdc-tab-indicator__content--underline\"></span></span>"
      <> "<span class=\"mdc-tab__ripple\"></span>"

-- | The **indeterminate progress bar**: work is under way and there is no
-- | telling how long — a request in flight, a file being processed. A
-- | **status**, not a display: it is fed the run's two cases,
-- | `started` and `ended`, and shows between them — what `PUI.action`'s
-- | slot dispatches (`indeterminateLinearProgress # action submit`). It
-- | carries no label (it names no field and no case) and emits nothing,
-- | so its output is `{}`, the row `action` takes its slot at:
-- | a line after it that reads a field is a type error. Between runs it
-- | keeps its place, out of sight and still: every transaction has one, and
-- | an indicator that animated unseen would be paid for in every frame.
indeterminateLinearProgress :: PUI Web [ started :: {}, ended :: {} ] {}
indeterminateLinearProgress = PUI do
  chrome $ div >>> "role" := "progressbar" >>> cl "mdc-linear-progress" >>> cl "mdc-linear-progress--indeterminate" >>> "aria-valuemin" := "0" >>> "aria-valuemax" := "1" >>> "aria-valuenow" := "0" $ linearProgressInnards
  node <- gets _.sibling
  comp <- liftEffect $ newComponent material.linearProgress."MDCLinearProgress" node
  liftEffect $ close comp *> addClass node still
  pure \_ -> pure $ (_ $> pure unit) <<< Variant.match { started: \_ -> open comp, ended: \_ -> close comp *> addClass node still }
  where
  still = "mdc-linear-progress--closed-animation-off"

-- | The **determinate progress bar**: how far along something is, `value`
-- | running 0 to 1. As much a gauge as a progress indicator — a quiz's
-- | position, a budget's use, a quota — written as `linearProgress
-- | progressFraction`: the value is a **function of the row** like every
-- | display's (guardrails L17).
linearProgress
  :: forall r
   . ({ | r } -> Number) -> PUI Web { | r } { | r }
linearProgress f = PUI do
  chrome $ div >>> "role" := "progressbar" >>> cl "mdc-linear-progress" >>> "aria-valuemin" := "0" >>> "aria-valuemax" := "1" $ linearProgressInnards
  node <- gets _.sibling
  comp <- liftEffect $ newComponent material.linearProgress."MDCLinearProgress" node
  pure $ tellingLeaf (\r -> setNumberProp "progress" comp (f r))

-- the documented buffer/bar innards shared by both linear variants
linearProgressInnards :: PUI Web {} {}
linearProgressInnards = Semigroupoid.do
  div >>> cl "mdc-linear-progress__buffer" $ Semigroupoid.do
    static (div >>> cl "mdc-linear-progress__buffer-bar")
    static (div >>> cl "mdc-linear-progress__buffer-dots")
  div >>> cl "mdc-linear-progress__bar" >>> cl "mdc-linear-progress__primary-bar" $
    static (span >>> cl "mdc-linear-progress__bar-inner")
  div >>> cl "mdc-linear-progress__bar" >>> cl "mdc-linear-progress__secondary-bar" $
    static (span >>> cl "mdc-linear-progress__bar-inner")

-- | The **spinner** — `indeterminateLinearProgress` in circular form, for
-- | inline and compact places (a button, a card corner) where a bar across
-- | the width would be too much.
indeterminateCircularProgress :: PUI Web [ started :: {}, ended :: {} ] {}
indeterminateCircularProgress = PUI do
  chrome $ div >>> cl "mdc-circular-progress" >>> cl "mdc-circular-progress--indeterminate" >>> "style" := "width: 48px; height: 48px;" >>> "role" := "progressbar" >>> "aria-valuemin" := "0" >>> "aria-valuemax" := "1" $ staticHTML innards
  node <- gets _.sibling
  comp <- liftEffect $ newComponent material.circularProgress."MDCCircularProgress" node
  liftEffect $ close comp *> removeClass node spinning
  pure \_ -> pure $ (_ $> pure unit) <<< Variant.match { started: \_ -> addClass node spinning *> open comp, ended: \_ -> close comp *> removeClass node spinning }
  where
  spinning = "mdc-circular-progress--indeterminate"
  innards = """
    <div class="mdc-circular-progress__determinate-container">
      <svg class="mdc-circular-progress__determinate-circle-graphic" viewBox="0 0 48 48" xmlns="http://www.w3.org/2000/svg">
        <circle class="mdc-circular-progress__determinate-track" cx="24" cy="24" r="18" stroke-width="4"/>
        <circle class="mdc-circular-progress__determinate-circle" cx="24" cy="24" r="18" stroke-dasharray="113.097" stroke-dashoffset="113.097" stroke-width="4"/>
      </svg>
    </div>
    <div class="mdc-circular-progress__indeterminate-container">
      <div class="mdc-circular-progress__spinner-layer">
        <div class="mdc-circular-progress__circle-clipper mdc-circular-progress__circle-left">
          <svg class="mdc-circular-progress__indeterminate-circle-graphic" viewBox="0 0 48 48" xmlns="http://www.w3.org/2000/svg">
            <circle cx="24" cy="24" r="18" stroke-dasharray="113.097" stroke-dashoffset="56.549" stroke-width="4"/>
          </svg>
        </div>
        <div class="mdc-circular-progress__gap-patch">
          <svg class="mdc-circular-progress__indeterminate-circle-graphic" viewBox="0 0 48 48" xmlns="http://www.w3.org/2000/svg">
            <circle cx="24" cy="24" r="18" stroke-dasharray="113.097" stroke-dashoffset="56.549" stroke-width="3.2"/>
          </svg>
        </div>
        <div class="mdc-circular-progress__circle-clipper mdc-circular-progress__circle-right">
          <svg class="mdc-circular-progress__indeterminate-circle-graphic" viewBox="0 0 48 48" xmlns="http://www.w3.org/2000/svg">
            <circle cx="24" cy="24" r="18" stroke-dasharray="113.097" stroke-dashoffset="56.549" stroke-width="4"/>
          </svg>
        </div>
      </div>
    </div>"""

-- UIOculars

-- the MD2 typography scale, via the `mdc-typography--*` classes from the
-- prebuilt stylesheet — each step is also the matching HTML element, so
-- the document outline follows the visual hierarchy

-- | The largest display type — a splash figure or a hero number, at most
-- | once on a screen. Also the page's top-level heading.
headline1 :: Ocular (PUI Web)
headline1 w = h1 w # cl "mdc-typography--headline1"

-- | Display type one step down — still expressive, for a landing or
-- | marketing surface rather than a working screen.
headline2 :: Ocular (PUI Web)
headline2 w = h2 w # cl "mdc-typography--headline2"

-- | The smallest of the three display steps, where expressive type meets
-- | ordinary page titling.
headline3 :: Ocular (PUI Web)
headline3 w = h3 w # cl "mdc-typography--headline3"

-- | The workaday screen title — large enough to lead a page without
-- | shouting.
headline4 :: Ocular (PUI Web)
headline4 w = h4 w # cl "mdc-typography--headline4"

-- | A section heading within a screen.
headline5 :: Ocular (PUI Web)
headline5 w = h5 w # cl "mdc-typography--headline5"

-- | The smallest heading — a card title, a group label, a dialog title.
headline6 :: Ocular (PUI Web)
headline6 w = h6 w # cl "mdc-typography--headline6"

-- | A line of supporting text under a heading — a subtitle or a list row's
-- | primary line.
subtitle1 :: Ocular (PUI Web)
subtitle1 w = p w # cl "mdc-typography--subtitle1"

-- | Supporting text one step smaller than `subtitle1` — a list row's
-- | secondary line.
subtitle2 :: Ocular (PUI Web)
subtitle2 w = p w # cl "mdc-typography--subtitle2"

-- | Running text — the default for paragraphs a user reads.
body1 :: Ocular (PUI Web)
body1 w = p w # cl "mdc-typography--body1"

-- | Running text one step smaller than `body1`, for denser passages.
body2 :: Ocular (PUI Web)
body2 w = p w # cl "mdc-typography--body2"

-- | The smallest type: an annotation beside an editor, a timestamp, a
-- | footnote — read only if looked for.
caption :: Ocular (PUI Web)
caption w = span w # cl "mdc-typography--caption"

-- | A short all-caps label above a group — a category or an eyebrow line.
overline :: Ocular (PUI Web)
overline w = span w # cl "mdc-typography--overline"

-- MD2 elevation levels as surface decorations (`mdc-elevation--z*` from the
-- prebuilt stylesheet; levels 10 and 20 pad like `PUI.Web.MDC3`'s
-- `elevation3`/`elevation5`)

-- | Lift the content onto a **barely raised surface** — the resting height
-- | of a card: enough shadow to separate it from the background.
elevation1 :: Ocular (PUI Web)
elevation1 w = div w # cl "mdc-elevation--z1"

-- | Lift the content onto a **clearly raised, padded panel** — a surface
-- | that reads as floating above the page, like a menu or a picked-up card.
elevation10 :: Ocular (PUI Web)
elevation10 w = div w # cl "mdc-elevation--z10" # "style" := "padding: 25px"

-- | Lift the content **highest**, onto a padded panel with a deep shadow —
-- | the topmost surface on the screen, for a modal-weight panel.
elevation20 :: Ocular (PUI Web)
elevation20 w = div w # cl "mdc-elevation--z20" # "style" := "padding: 25px"

-- | A **card**: a raised surface holding one subject's content and actions
-- | — an order, a product, a summary. Takes any content; put a row of
-- | buttons in `cardActions`.
-- |
-- | A plain ocular with no config: MD2 defines a card as a *surface* with
-- | no title, so a card's heading is typography in its content
-- | (`headline6`, `subtitle1`, `caption`). A card whose content is one
-- | sub-record of the state is the labelled group, `group @l`.
card :: Ocular (PUI Web)
card content =
  div >>> cl "mdc-card" >>> "style" := "padding: 10px; margin: 15px 0 15px 0; text-align: justify;" $ content

-- | The card's **action row**: the buttons belonging to the card, side by
-- | side at their natural width instead of stretched down its column.
cardActions :: forall r s. PUI Web { | r } (Variant s) -> PUI Web { | r } (Variant s)
cardActions = div >>> cl "mdc-card__actions"

-- | A **labelled group**: `group @l w` renders `w` on a `card` headed
-- | by the label verbatim (`subtitle1`) and nests `w`'s row under field
-- | `l`, stamping the label as the accessible group name (`role="group"`,
-- | `aria-labelledby` the heading). It draws the surface, so it leads its
-- | lines like any container (`group @"Customer" $ …`).
-- |
-- | Derived, not primitive:
-- |
-- | ```
-- | group @l w = card (heading >>> focusField @l w)      -- + the a11y stamp
-- | ```
-- |
-- | well-defined because an ocular commutes with the strengths (`Ocular`'s
-- | admission law): `card w # focusField @l = card (w # focusField @l)`.
-- | The focus is any type `focusField @l` accepts — an editor ensemble
-- | (order-form's `group @"Fulfillment"` with its case panes), a
-- | collection's array (reorder's `group @"Setlist"` over `focusArray`). A card
-- | grouping no field stays the blind `card` (guardrails L3: the blind
-- | `card` only for surfaces that edit nothing).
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
    ("id" := headingId $ subtitle1 $ staticText (reflectSymbol (Proxy @l))) >>> focusField @l w

-- | A **modal dialog** — dimmed backdrop, trapped focus, Esc to leave — for
-- | the decision that must be made before anything else continues.
-- |
-- | It opens the moment it is given something to show and closes when its
-- | content reports a decision. That *is* the exchange: show the dialog
-- | only for the case that calls for it, put the deciding buttons inside,
-- | and the decision both dismisses the dialog and travels on. So put only
-- | deciding leaves at the end of its content — something that reports
-- | without the user deciding would dismiss the dialog as it opens.
dialog :: forall r s. String -> PUI Web { | r } (Variant s) -> PUI Web { | r } (Variant s)
dialog title content = PUI do
  titleId <- liftEffect uniqueId
  contentId <- liftEffect uniqueId
  un PUI $ div >>> cl "mdc-dialog" >>> init (newComponent material.dialog."MDCDialog") open close $ PUI do
    result <- un PUI $
      div >>> cl "mdc-dialog__container" $
        div >>> cl "mdc-dialog__surface" >>> "role" := "alertdialog" >>> "aria-modal" := "true" >>> "aria-labelledby" := titleId >>> "aria-describedby" := contentId $ PUI do
          chrome (h2 >>> cl "mdc-dialog__title" >>> "id" := titleId $ staticText title)
          un PUI (div >>> cl "mdc-dialog__content" >>> "id" := contentId $ content)
    chrome (static (div >>> cl "mdc-dialog__scrim"))
    pure result

-- | `dialog` with a **confirm button** built in — `focusCase @l` over a
-- | modal, the `][` dual of an editor under `focusField @l`: opened by case `l`, its
-- | content (a display or editors over the payload) shown the row the
-- | button that opened it replayed, the flow **withheld until the user
-- | confirms** with the button the case **captions** verbatim, when the
-- | case leaves again carrying the row the content last answered, handled
-- | in the transactions' merge like any emitted case (`confirmed @"Refund a
-- | customer" $ body1 $ text refundLine` among the dialogs, `action
-- | @"Refund a customer" refundStandard` among the actions, cashbox).
-- | The dialog has no title of
-- | its own; the content states what is at stake. Cancel (or Escape, or
-- | the scrim) consumes the case, so a declined decision reaches no
-- | transaction; its caption is fixed copy, "Cancel", unless `confirmed'`
-- | gives the copy the screen speaks. Every other case passes through
-- | untouched. The
-- | content needs no button of its own: a display emits the row it
-- | shows, and editors inside amend the payload before it goes on. Not an
-- | `Ocular`: the confirm replays the row last shown, and replay is lawful
-- | over records only, so a dialog is opened by an emitted case and shows a row.
-- | For a reading that changes nothing, `modal`.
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

-- | The **modal**: the leaf with case `l` — opened by it, which it
-- | shows as its title, its content shown the payload for as long as the
-- | user wants it, closed by its "OK", which emits the case again
-- | with the content's row; Escape and the scrim close it emitting
-- | nothing. The "OK" decides nothing, so it is fixed copy and takes no
-- | caption. It takes its case and is open on its output, so modals stand
-- | side by side in a `OneOf.do` block; on a `stepped` line a
-- | modal or a merge of them is followed by the word that says what
-- | becomes of the cases — `# acknowledged`
-- | (`PUI`) ends it there and lets every other case pass (`( modal @"About
-- | this dashboard" $ body1 $ text aboutLine ) # acknowledged`, weather),
-- | `# continued exit` lets it go on.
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
-- over the MDCDialog foundation's markup, an optional title, the content,
-- an optional cancel button and the deciding button, named by the
-- title or else by the decision; Escape and the scrim close the
-- foundation by itself, emitting nothing
modalFace
  :: forall r
   . { title :: Maybe String, decide :: String, cancel :: Maybe String }
  -> PUI Web { | r } { | r }
  -> PUI Web { | r } { | r }
modalFace { title, decide, cancel } content = PUI do
  contentId <- liftEffect uniqueId
  { shown, cancelNode, decided } <- element "div" do
    container <- element "div" do
      surface <- element "div" do
        for_ title \t -> chrome (h2 >>> cl "mdc-dialog__title" $ staticText t)
        shown <- un PUI (div >>> cl "mdc-dialog__content" >>> "id" := contentId $ content)
        actions <- element "div" do
          cancelNode <- for cancel \c -> chrome (dialogButton c) *> gets _.sibling
          chrome (dialogButton decide)
          decided <- gestures
          pure { cancelNode, decided }
        clazz "mdc-dialog__actions"
        pure { shown, cancelNode: actions.cancelNode, decided: actions.decided }
      clazz "mdc-dialog__surface"
      attribute "role" "alertdialog"
      attribute "aria-modal" "true"
      attribute "aria-label" (fromMaybe decide title)
      attribute "aria-describedby" contentId
      pure surface
    clazz "mdc-dialog__container"
    chrome (static (div >>> cl "mdc-dialog__scrim"))
    pure container
  clazz "mdc-dialog"
  dialogNode <- gets _.sibling
  component <- liftEffect $ newComponent material.dialog."MDCDialog" dialogNode
  pure $ variantToVariantLeaf
    { open: open component
    , close: close component
    , content: shown
    , reports: decided
    , cancels: \cancelled -> for_ cancelNode \node -> listenNode node "click" cancelled
    , dismissed: onClosed "MDCDialog:closed" dialogNode
    }
  where
  dialogButton :: forall r1. String -> PUI Web { | r1 } { | r1 }
  dialogButton label =
    el "button" >>> "type" := "button" >>> "aria-label" := label >>> cl "mdc-button" >>> cl "mdc-dialog__button" >>> init (newComponent material.ripple."MDCRipple") mempty mempty $ Semigroupoid.do
      static (div >>> cl "mdc-button__ripple")
      span >>> cl "mdc-button__label" $ staticText label

-- | The **snackbar**: a brief message at the bottom of the screen,
-- | dismissing itself, for something that has just happened and needs no
-- | reply ("Order placed"). It never interrupts — for something the user
-- | must acknowledge, use `banner` or a `dialog`.
-- |
-- | A status **tells its case** (guardrails L17): its caption is the case
-- | label verbatim (`snackbar @"Card charged"`); mutually exclusive
-- | outcomes are sibling snackbars, one per case. A `]{` leaf, it
-- | **emits** its case's payload untouched and decides nothing: the
-- | payload is the whole row emitted next, computed by the transaction that
-- | named the case. The only function a status takes is copy: `snackbar'
-- | @l line` tells `line` of that row instead of the label (`snackbar'
-- | @"Quote fetched" quoteLine`).
snackbar
  :: forall @l a v
   . IsSymbol l
  => Cons l a () v
  => PUI Web [ | v ] a
snackbar = variantToRecordLeaf @l snackbarFace

snackbar'
  :: forall @l a v
   . IsSymbol l
  => Cons l a () v
  => (a -> String)
  -> PUI Web [ | v ] a
snackbar' = variantToRecordLeaf' @l snackbarFace

snackbarFace :: forall a r. (a -> String) -> PUI Web a { | r }
snackbarFace line = snackbarContainer $ statusText line

-- opens on every message and auto-dismisses on the foundation's timeout;
-- closing on emission instead would race the open (the `text` leaf echoes
-- synchronously inside every feed)
snackbarContainer :: Ocular (PUI Web)
snackbarContainer content =
  el "aside" >>> cl "mdc-snackbar" >>> init (newComponent material.snackbar."MDCSnackbar") open mempty $
    el "div" >>> cl "mdc-snackbar__surface" >>> "role" := "status" >>> "aria-relevant" := "additions" $
      el "div" >>> cl "mdc-snackbar__label" >>> "aria-atomic" := "false" $
        content

-- | The **banner**: a prominent message at the top of the content for
-- | something the user should actually read — an outage, an empty inbox, a
-- | required action — where a `snackbar` would slip past unnoticed. A
-- | banner stays while its state holds, so it is an ocular over a display,
-- | shown by a pane on the state (`( banner $ staticText "Inbox zero!" ) #
-- | inCase @"empty" inboxState`, inbox), with no dismiss of its own. MD3
-- | dropped the banner, so `PUI.Web.MDC3` has none.
banner :: Ocular (PUI Web)
banner content =
  -- the foundation would size the root to its absolutely positioned content
  -- when opening; a banner shown by a pane is open while attached, so the
  -- content sits in flow and the root takes its height
  div >>> cl "mdc-banner" >>> cl "mdc-banner--open" >>> "style" := "height: auto;" >>> "role" := "banner" $
    div >>> cl "mdc-banner__content" >>> "style" := "position: static;" >>> "role" := "status" $
      div >>> cl "mdc-banner__graphic-text-wrapper" $ div >>> cl "mdc-banner__text" $ content

-- | A **menu**: a labelled button that opens a short list of `menuItem`
-- | actions and closes again when one is picked. For actions; for choosing
-- | a value the state keeps, use `select`.
menu :: forall r s. String -> PUI Web { | r } (Variant s) -> PUI Web { | r } (Variant s)
menu anchorCaption content = div >>> cl "mdc-menu-surface--anchor" >>> "style" := "display: inline-block;" $ PUI do
  chrome $ el "button" >>> cl "mdc-button" >>> cl "mdc-button--outlined" >>> "aria-label" := anchorCaption $ Semigroupoid.do
    static (span >>> cl "mdc-button__ripple")
    span >>> cl "mdc-button__label" $ staticText anchorCaption
    i >>> cl "material-icons" >>> cl "mdc-button__icon" >>> "aria-hidden" := "true" $ staticText "arrow_drop_down"
  anchorNode <- gets _.sibling
  _ <- liftEffect $ newComponent material.ripple."MDCRipple" anchorNode
  w <- un PUI (div >>> cl "mdc-menu" >>> cl "mdc-menu-surface" $ el "ul" >>> cl "mdc-deprecated-list" >>> "role" := "menu" >>> "aria-hidden" := "true" >>> "aria-orientation" := "vertical" $ content)
  menuNode <- gets _.sibling
  comp <- liftEffect $ newComponent material.menu."MDCMenu" menuNode
  liftEffect $ listenNode anchorNode "click" (setBoolProp "open" comp true)
  pure w

-- | The wrapping row a group of `filterChip`s sits in — chips are a set,
-- | never a lone editor.
chipSet :: forall r s. PUI Web { | r } { | s } -> PUI Web { | r } { | s }
chipSet content =
  div >>> cl "mdc-chip-set" >>> cl "mdc-chip-set--filter" >>> "role" := "grid" $ content

-- | A **list**: one `listItem` per row of the array a function reads off
-- | the row fed, each keyed by its field `l`, with Material's row rhythm and keyboard navigation
-- | (`list @"number" punches $ listItem $ text punchLine`). The list is the
-- | collection: it is what says its rows are an `Array`. The array is
-- | derived, so nothing is written back and the row fed passes on
-- | (`focusArrayOf` inside the list). A list written by hand is a list
-- | over rows the business module names; a list whose rows are picked
-- | from is `pickList`.
list :: forall @l k b1 b2 r1 r2 a. IsSymbol l => Cons l k b1 r1 => Cons l k b2 r2 => (a -> Array { | r1 }) -> PUI Web { | r1 } { | r2 } -> PUI Web a a
list rows = listFrame <<< focusArrayOf @l rows

-- | `list` over the array the field `t` of the row fed holds, its rows
-- | editing their items: the array is written back whole when a row
-- | emits, the rest of the row carried (`listAt @"zone" @"zones" $ listItem
-- | $ …`; `focusArrayField` inside the list).
listAt
  :: forall @l @t k b1 b2 b3 r1 r2 r3 r
   . IsSymbol l
  => IsSymbol t
  => Cons l k b1 r1
  => Cons l k b2 r2
  => Cons t (Array { | r1 }) b3 r3
  => Cons t (Array { | r2 }) b3 r
  => PUI Web { | r1 } { | r2 }
  -> PUI Web { | r3 } { | r }
listAt = listFrame <<< focusArrayField @l @t

-- | `listAt` over a selection of the array: the rows `select` picks from
-- | field `t` are the list's, and a row's emission is written back where
-- | its key is stored (`listWithin @"id" @"todos" visibleEntries $ listItem
-- | $ …`; `focusArrayWithin` inside the list).
listWithin
  :: forall @l @t k b1 b2 r1 r
   . IsSymbol l
  => IsSymbol t
  => Cons l k b1 r1
  => Cons t (Array { | r1 }) b2 r
  => ({ | r } -> Array { | r1 })
  -> PUI Web { | r1 } { | r1 }
  -> PUI Web { | r } { | r }
listWithin selection = listFrame <<< focusArrayWithin @l @t selection

-- | `list` fed the array itself, as the content of a component that
-- | holds the array's field (`group @"Guests" $ listArray @"name" $ listItem
-- | $ …`; `focusArray` inside the list).
listArray :: forall @l k b1 b2 r1 r2. IsSymbol l => Cons l k b1 r1 => Cons l k b2 r2 => PUI Web { | r1 } { | r2 } -> PUI Web (Array { | r1 }) (Array { | r2 })
listArray = listFrame <<< focusArray @l

-- | A list fed **one item at a time**, as the payload of case `c`: a row
-- | is built when its key is first seen and fed again when it returns,
-- | and none is removed (`listItemCase @"code" @"Flight announced" $
-- | listItem $ …`; `focusItemCase` inside the list).
listItemCase :: forall @l @c k b1 b2 b3 r r1 v1 v2. IsSymbol l => IsSymbol c => Cons l k b1 r => Cons l k b2 r1 => Cons c { | r } b3 v1 => Cons c { | r1 } b3 v2 => PUI Web { | r } { | r1 } -> PUI Web [ | v1 ] [ | v2 ]
listItemCase = listFrame <<< focusItemCase @l @c

-- | `listItemCase` whose rows leave as the array they make, field `t` of
-- | a record (`listArrayCase @"team" @"Goal scored" @"scores" $ listItem $
-- | …`; `toArrayCase` inside the list).
listArrayCase :: forall @l @c @t k b1 b2 r r1 v o. IsSymbol l => IsSymbol c => IsSymbol t => Cons l k b1 r => Cons l k b2 r1 => Cons c { | r } () v => Cons t (Array { | r1 }) () o => Lacks t () => PUI Web { | r } { | r1 } -> PUI Web [ | v ] { | o }
listArrayCase = listFrame <<< toArrayCase @l @c @t

listFrame :: Ocular (PUI Web)
listFrame content = PUI do
  w <- un PUI (el "ul" >>> cl "mdc-deprecated-list" $ content)
  node <- gets _.sibling
  _ <- liftEffect $ newComponent material.list."MDCList" node
  liftEffect $ fixListTabIndexes node
  pure w

-- | One **list row**. Material's single-line row is 48 px tall and clips
-- | what does not fit — right for text, wrong for a row with an editor in
-- | it. This row keeps 48 px as its floor but lets the content set the
-- | height and lays it out as one centred line, so a label beside a
-- | segmented button sits side by side unclipped, while a plain text row
-- | looks exactly as before.
listItem :: Ocular (PUI Web)
listItem content = li >>> cl "mdc-deprecated-list-item" >>> "style" := "height: auto; min-height: 48px;" $ PUI do
  chrome (static (span >>> cl "mdc-deprecated-list-item__ripple"))
  un PUI (span >>> cl "mdc-deprecated-list-item__text" >>> "style" := "display: flex; align-items: center; gap: 16px; width: 100%; white-space: normal; overflow: visible;" $ content)

-- | A **list built from data**: one row per item of the collection the
-- | projection names, each row drawn by the given UI component. Rows matching
-- | `selected` take Material's selected styling — `pickList` selects
-- | nothing — and clicking a row reports *that row*: case `l` carrying the
-- | row the list was fed, with the picked item under field `p`
-- | (`pickList @"Person picked" @"key" @"person" …`, `[ "Person picked" ::
-- | { person :: Entry | Catalogue } ]`), so the list is both how a
-- | collection is shown and how the user picks from it.
-- |
-- | The key is a field the projection builds into each row, named rather
-- | than computed, and must be unique: matched keys are updated in place
-- | and a row's node moves with its key, so the list refreshes under the
-- | user without flicker. The row each item is drawn from is the
-- | projection's signature.
pickList
  :: forall @l @k @p r i ip b2 o key v
   . IsSymbol l
  => IsSymbol k
  => IsSymbol p
  => Cons k key b2 r
  => Cons p { | r } i ip
  => Cons l { | ip } () v
  => ({ | i } -> Array { | r })
  -> PUI Web { | r } o
  -> PUI Web { | i } [ | v ]
pickList = pickList' @l @k @p {}


-- | `pickList` with options: `selected` takes a predicate on a row, and the
-- | rows it holds take the catalogue's selected styling (`pickList'
-- | @"Person picked" @"key" @"person" { selected: isSelected } entries
-- | item`).
pickList'
  :: forall @l @k @p r provided i ip b2 o key v
   . IsSymbol l
  => IsSymbol k
  => IsSymbol p
  => Cons k key b2 r
  => Cons p { | r } i ip
  => Cons l { | ip } () v
  => ConvertOptionsWithDefaults OptSelected { selected :: { | r } -> Boolean } { | provided } { selected :: { | r } -> Boolean }
  => { | provided }
  -> ({ | i } -> Array { | r })
  -> PUI Web { | r } o
  -> PUI Web { | i } [ | v ]
pickList' provided f item = withStructuralOrd @key $ PUI do
  w <- un PUI $ el "ul" >>> cl "mdc-deprecated-list" >>> "style" := "overflow-y: auto;" $
    ( clWhen config.selected "mdc-deprecated-list-item--selected"
        $ el "li" >>> cl "mdc-deprecated-list-item" >>> "style" := "cursor: pointer;" $ item
    ) # pickedOf @l @k @p f gestures
  node <- gets _.sibling
  comp <- liftEffect $ newComponent material.list."MDCList" node
  pure \prop -> w prop <#> \leg items -> do
    fed <- leg items
    fixListTabIndexes node
    layoutComponent comp
    pure fed
  where
  config = convertOptionsWithDefaults OptSelected { selected: const false } provided

-- | `pickList` over an array the state stores: the rows are field `t` of the
-- | fed row, named by its label after the key, the picked item's field
-- | last (`pickListAt @"Message opened" @"id" @"messages" @"message" item`).
-- | Rows derived from the row are a projection, `pickList`.
pickListAt
  :: forall @l @k @t @p i ip r b2 b3 o key v
   . IsSymbol l
  => IsSymbol k
  => IsSymbol t
  => IsSymbol p
  => Cons k key b2 r
  => Cons t (Array { | r }) b3 i
  => Cons p { | r } i ip
  => Cons l { | ip } () v
  => PUI Web { | r } o
  -> PUI Web { | i } [ | v ]
pickListAt = pickListAt' @l @k @t @p {}

-- | `pickListAt` with options: `selected` takes a predicate on a row, and the
-- | rows it holds take the catalogue's selected styling
-- | (`pickListAt' @"Message opened" @"id" @"messages" @"message" {
-- | selected: highlighted } item`).
pickListAt'
  :: forall @l @k @t @p provided i ip r b2 b3 o key v
   . IsSymbol l
  => IsSymbol k
  => IsSymbol t
  => IsSymbol p
  => Cons k key b2 r
  => Cons t (Array { | r }) b3 i
  => Cons p { | r } i ip
  => Cons l { | ip } () v
  => ConvertOptionsWithDefaults OptSelected { selected :: { | r } -> Boolean } { | provided } { selected :: { | r } -> Boolean }
  => { | provided }
  -> PUI Web { | r } o
  -> PUI Web { | i } [ | v ]
pickListAt' provided = pickList' @l @k @p provided (Record.get (Proxy @t))

-- | A **data table**: values in rows and columns, where the column a value
-- | sits in is what says what it means. Its header slot holds the fixed
-- | headings, one `columnHeader "…"` each, and its first argument is what
-- | assistive technology announces the table as (`dataTable "Cart"`); the
-- | body is `dataRow`s of `dataCell`s, usually one row per item of a
-- | collection.
dataTable :: forall a b. String -> PUI Web {} {} -> PUI Web a b -> PUI Web a b
dataTable tableName = dataTable' tableName { fullWidth: false }

-- | `dataTable` with options: `fullWidth: true` stretches the table across
-- | the width its container gives it, its columns spread out, instead of
-- | hugging its content (`dataTable' "Statystyki" { fullWidth: true }`,
-- | diner). `fullWidth: false` is `dataTable`.
dataTable' :: forall a b. String -> { fullWidth :: Boolean } -> PUI Web {} {} -> PUI Web a b -> PUI Web a b
dataTable' tableName { fullWidth } headerCells content =
  el "div" >>> cl "mdc-data-table" >>> (if fullWidth then "style" := "display: flex; width: 100%; align-self: stretch;" else identity) $
    el "div" >>> cl "mdc-data-table__table-container" $
      el "table" >>> cl "mdc-data-table__table" >>> "aria-label" := tableName $ PUI do
        chrome (thead $ tr >>> cl "mdc-data-table__header-row" $ headerCells)
        un PUI (el "tbody" >>> cl "mdc-data-table__content" $ content)

-- | One **column header** of a `dataTable` — static copy naming the column,
-- | its text a value like every static: `columnHeader "Qty"`.
columnHeader :: forall r. String -> PUI Web { | r } { | r }
columnHeader heading = th >>> cl "mdc-data-table__header-cell" >>> "role" := "columnheader" >>> "scope" := "col" $ staticText heading

-- | The **row header** of a `dataRow`, in its first cell — static copy
-- | naming the row, as `columnHeader` names a column: `rowHeader "Total"`
-- | heads a totals row, its values in `dataCell`s beside it.
rowHeader :: forall r. String -> PUI Web { | r } { | r }
rowHeader heading = th >>> cl "mdc-data-table__cell" >>> "role" := "rowheader" >>> "scope" := "row" $ staticText heading

-- | One row of a `dataTable` — a single record's line across the columns.
dataRow :: Ocular (PUI Web)
dataRow content = tr >>> cl "mdc-data-table__row" $ content

-- | One cell of a `dataRow`: the value under one column heading. Cells are
-- | written in the same order as the table's `columns`.
dataCell :: Ocular (PUI Web)
dataCell content = td >>> cl "mdc-data-table__cell" $ content

-- | An **image list**: pictures laid out in `columns` masonry columns, one
-- | `imagePane` per row of the array a function reads off the row fed,
-- | each keyed by its field `l` — a gallery, where the pictures are the
-- | content rather than an illustration of it (`imageList @"shot" 3
-- | albumShots $ imagePane developedShot`). The image list is the
-- | collection, as `list` is.
imageList :: forall @l k b1 b2 r1 r2 a. IsSymbol l => Cons l k b1 r1 => Cons l k b2 r2 => Int -> (a -> Array { | r1 }) -> PUI Web { | r1 } { | r2 } -> PUI Web a a
imageList columns rows item =
  el "ul" >>> cl "mdc-image-list" >>> cl "mdc-image-list--masonry" >>> "style" := ("column-count: " <> show columns <> "; column-gap: 16px; margin: 0;") $ item # focusArrayOf @l rows

-- | Material's **responsive layout grid**: the column grid a screen's
-- | regions are placed on, holding `layoutCell`s.
layoutGrid :: Ocular (PUI Web)
layoutGrid content = div >>> cl "mdc-layout-grid" $ div >>> cl "mdc-layout-grid__inner" $ content

-- | One region of a `layoutGrid`, `span` columns wide out of twelve — the
-- | grid reflows to fewer columns on narrow screens.
layoutCell :: Int -> Ocular (PUI Web)
layoutCell cellSpan content = div >>> cl "mdc-layout-grid__cell" >>> cl ("mdc-layout-grid__cell--span-" <> show cellSpan) $ content

-- | The **top app bar**: the band carrying the screen's title, with the
-- | content laid out beneath it and clear of it.
topAppBar :: String -> Ocular (PUI Web)
topAppBar title content = PUI do
  chrome $ el "header" >>> cl "mdc-top-app-bar" $ div >>> cl "mdc-top-app-bar__row" $ el "section" >>> cl "mdc-top-app-bar__section" >>> cl "mdc-top-app-bar__section--align-start" $ span >>> cl "mdc-top-app-bar__title" $ staticText title
  headerNode <- gets _.sibling
  _ <- liftEffect $ newComponent material.topAppBar."MDCTopAppBar" headerNode
  un PUI (div >>> cl "mdc-top-app-bar--fixed-adjust" $ content)

-- | The permanent **navigation drawer**: a titled nav panel pinned beside
-- | the content, both fed what the drawer is fed. The nav is live, not a
-- | static menu — it is the component itself, so what it emits is the drawer's
-- | output: a selectable nav (a `pickList` of sections with its transaction, `#
-- | stepped`) lands its pick on the row, the app's `looped` feeds the drawer
-- | again, and the content shows that state beside it
-- | (photo-gallery).
drawer :: forall r o. { title :: String, subtitle :: String } -> PUI Web { | r } o -> PUI Web { | r } { | r } -> PUI Web { | r } o
drawer config nav content = el "div" >>> "style" := "display: flex;" $ PUI do
  nav' <- un PUI $ el "aside" >>> cl "mdc-drawer" $ PUI do
    chrome $ div >>> cl "mdc-drawer__header" $ Semigroupoid.do
      h3 >>> cl "mdc-drawer__title" $ staticText config.title
      h6 >>> cl "mdc-drawer__subtitle" $ staticText config.subtitle
    un PUI (el "div" >>> cl "mdc-drawer__content" $ nav)
  content' <- un PUI (div >>> cl "mdc-drawer-app-content" >>> "style" := "flex: 1; padding: 16px;" $ content)
  pure \prop -> do
    navLeg <- nav' prop
    -- the content is a display: its echoes are the row the nav already has
    contentLeg <- content' \_ -> pure (pure unit)
    pure \r -> (<>) <$> navLeg r <*> contentLeg r

-- | Attach a **tooltip** to a leaf: the short explanation that appears
-- | on hover or keyboard focus. For clarification only — never for
-- | information the user needs to complete the task, which belongs on the
-- | screen. The tip is static: its text is fixed when the leaf is
-- | built, never read from data. Wrap a single leaf, and write it
-- | trailing so the leaf still reads first:
-- | `checkbox @"Loyalty member" @"member" @"guest" # tooltip "Members get 10% off"`.
tooltip :: String -> Ocular (PUI Web)
tooltip tipText content = PUI do
  tipId <- liftEffect uniqueId
  w <- un PUI ("aria-describedby" := tipId $ content)
  chrome $ div >>> "id" := tipId >>> cl "mdc-tooltip" >>> "role" := "tooltip" >>> "aria-hidden" := "true" $ div >>> cl "mdc-tooltip__surface" >>> cl "mdc-tooltip__surface-animation" $ staticText tipText
  tipNode <- gets _.sibling
  _ <- liftEffect $ newComponent material.tooltip."MDCTooltip" tipNode
  pure w

-- statics (lines that edit nothing, `identity` at any row)

-- | A **divider**: the hairline rule between list rows or card sections,
-- | for separating groups that belong to the same surface. Fixed
-- | decoration, carrying no data.
dividerExact :: PUI Web {} {}
dividerExact = staticHTML "<hr class=\"mdc-deprecated-list-divider\" style=\"width: 100%;\">"

divider :: Ocular (PUI Web)
divider = separating dividerExact

-- | One picture in an `imageList`: like any display it takes a function of
-- | the row, the row in and the picture's `{ src, alt }` out
-- | (`imageList @"shot" 3 albumShots $ imagePane developedShot`), each item
-- | built once and updated in place.
imagePane :: forall r. ({ | r } -> { src :: String, alt :: String }) -> PUI Web { | r } { | r }
imagePane picture = imagePaneFace picture

imagePaneFace :: forall r. ({ | r } -> { src :: String, alt :: String }) -> PUI Web { | r } { | r }
imagePaneFace picture =
  li >>> cl "mdc-image-list__item" >>> "style" := "margin-bottom: 16px;" $ Semigroupoid.do
    img >>> cl "mdc-image-list__image" >>> attrWith "src" (_.src <<< picture) >>> attrWith "alt" (_.alt <<< picture) $ identity
    div >>> cl "mdc-image-list__supporting" $ span >>> cl "mdc-image-list__label" $ text (_.alt <<< picture)

-- Private

foreign import disableOptions :: Node -> Array String -> Effect Unit
foreign import data Component :: Type
foreign import data ComponentClass :: Type

-- foundation construction and its method-based protocols
foreign import newComponent :: ComponentClass -> Node -> Effect Component
foreign import open :: Component -> Effect Unit
foreign import close :: Component -> Effect Unit
foreign import layoutComponent :: Component -> Effect Unit
foreign import stashComponent :: Node -> Component -> Effect Unit
foreign import componentWithin :: String -> Node -> Effect Component
foreign import closestOf :: String -> Node -> Effect Node
foreign import selectQuietly :: Component -> String -> Effect Unit
foreign import activateTabNode :: Component -> Node -> Effect Unit
foreign import getSliderValue :: Component -> Effect Number
foreign import setSliderValue :: Component -> Number -> Effect Unit
foreign import getSliderValueStart :: Component -> Effect Number
foreign import setSliderValueStart :: Component -> Number -> Effect Unit
foreign import setFormFieldInput :: Component -> Component -> Effect Unit

-- property access — MDC foundations expose their state as component
-- properties (value, selected, selectedIndex, on, open, progress, ...),
-- the same mechanism as `PUI.Web.MDC3`'s element properties
foreign import setStringProp :: String -> Component -> String -> Effect Unit
foreign import setNumberProp :: String -> Component -> Number -> Effect Unit
foreign import getStringProp :: String -> Component -> Effect String
foreign import setBoolProp :: String -> Component -> Boolean -> Effect Unit
foreign import getBoolProp :: String -> Component -> Effect Boolean

-- component/node events and DOM odds and ends
foreign import listen :: Component -> String -> Effect Unit -> Effect Unit
foreign import destroyComponent :: Component -> Effect Unit
foreign import configureMdcSlider :: Node -> Number -> Number -> Number -> Boolean -> Number -> Effect Unit
foreign import configureMdcRangeSlider :: Node -> Number -> Number -> Number -> Boolean -> Number -> Number -> Effect Unit
foreign import setClassIf :: Node -> String -> Boolean -> Effect Unit
foreign import querySelectorIn :: Node -> String -> Effect Node
foreign import fixListTabIndexes :: Node -> Effect Unit

foreign import material
  :: { textField :: { "MDCTextField" :: ComponentClass }
     , ripple :: { "MDCRipple" :: ComponentClass }
     , tabBar :: { "MDCTabBar" :: ComponentClass }
     , dialog :: { "MDCDialog" :: ComponentClass }
     , snackbar :: { "MDCSnackbar" :: ComponentClass }
     , banner :: { "MDCBanner" :: ComponentClass }
     , radio :: { "MDCRadio" :: ComponentClass }
     , select :: { "MDCSelect" :: ComponentClass }
     , list :: { "MDCList" :: ComponentClass }
     , menu :: { "MDCMenu" :: ComponentClass }
     , checkbox :: { "MDCCheckbox" :: ComponentClass }
     , formField :: { "MDCFormField" :: ComponentClass }
     , linearProgress :: { "MDCLinearProgress" :: ComponentClass }
     , circularProgress :: { "MDCCircularProgress" :: ComponentClass }
     , slider :: { "MDCSlider" :: ComponentClass }
     , switchControl :: { "MDCSwitch" :: ComponentClass }
     , iconButton :: { "MDCIconButtonToggle" :: ComponentClass }
     , tooltip :: { "MDCTooltip" :: ComponentClass }
     , topAppBar :: { "MDCTopAppBar" :: ComponentClass }
     }

-- Entry point

-- | Mount the app in the page's `<body>`, dressed for Material 2: the MD2
-- | typography baseline (`mdc-typography`) goes on the page body, so plain
-- | text between components rides the type scale too, and the app then
-- | mounts as `PUI.Web.HTML.body` does — same signature, same closed-app
-- | demand (`PUI Web {} []`). Nothing runs at import time (guardrails L11).
body :: PUI Web {} [] -> Effect Unit
body ui = dressed *> HTML.body ui

-- | Mount a component closed to `[] → []`, dressed as `body` dresses the
-- | page and never fed: `PUI.Web.HTML.mounted` under this vocabulary's
-- | page setup, for an application headed by a cue (`mounted $
-- | windowFocused >>> ( … # closed )`).
mounted :: PUI Web [] [] -> Effect Unit
mounted ui = dressed *> HTML.mounted ui

dressed :: Effect Unit
dressed = do
  page <- documentBody
  addClass page "mdc-typography"
