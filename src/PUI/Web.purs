-- | `PUI Web`, and the root of everything web-specific: the `Web`
-- | monad (`StateT DOM Effect`) the algebra is instantiated at for the
-- | browser, the DOM builder and FFI, and the **element-neutral
-- | words** every vocabulary beneath this module is written with.
-- |
-- | **The web layer's words.** An **element** is a DOM node a component
-- | builds. A leaf's label is also the copy it draws: `button @"Count"`
-- | shows "Count". The kinds of leaf are the **editor** (a `}{` leaf the
-- | person changes), the **display** (a `}{` leaf that only shows) and the
-- | **status** (a `]{` leaf that tells its case); a `}[` or `][` leaf is
-- | named by its arrow (`PUI`'s header). A **design system** is a
-- | third-party look with its own **catalogue** of components (Material
-- | Design 2 or 3, Shoelace, Fluent, Bootstrap; plain HTML is none); a
-- | **vocabulary** is the module naming one catalogue's components
-- | (`PUI.Web.MDC3`, …, or `PUI.Web.HTML`); a **twin** is the same
-- | application's view under another vocabulary, calling the same
-- | functions.
-- |
-- | **The guardrails on the web.** The guardrails (CLAUDE.md, L1–L22)
-- | are written in no platform's words; this is what they come to here,
-- | each note as normative as the rule it names. A **view** is what
-- | they call an application's vocabulary module. A confirmation is a
-- | **dialog**, which waits for a button, or a **drag**, which waits
-- | for the pointer to be let go; platform, design system, catalogue,
-- | vocabulary and twin are theirs (L20), and the paragraph above says
-- | what each is on the web.
-- |
-- | - **catalogues** (L20) — `HTML`, `MDC2`, `MDC3`, `Shoelace`,
-- |   `Fluent`, `Bootstrap`. A vocabulary MUST NOT build a leaf its
-- |   catalogue lacks from a bare element, and the web has none of
-- |   chat's leaves (`says`, `offers`);
-- | - **mount** (L7, L11) — `body`, or `mounted`, at `PUI Web {} []`;
-- |   it does the catalogue's page setup, and nothing acts on the page
-- |   at import;
-- | - **decorations** (L3, L19) — element attributes and classes (`cl`,
-- |   `attr`, `attrDyn`, `init`, `el`, …), `separating`, `revealing`;
-- |   a decoration attaches to its element;
-- | - **framing** (L3) — `group @l` holds its content in one field;
-- |   `card` takes no label and wraps no editor;
-- | - **identity** (L9) — never a DOM annotation, a render index or
-- |   anything read back from an element;
-- | - **wiring** (L10) — no virtual DOM, no tree diffing, no
-- |   re-rendering to reconcile; code order is DOM order; wholesale
-- |   rebuild is `dynamic` and `each`; no markup DSL, template language
-- |   or HTML strings;
-- | - **no handle on the host** (L11) — no context provider, portal or
-- |   ref escape hatch;
-- | - **copy** (L17) — `text` and `textAt @l`; the numeric displays
-- |   `linearProgress`, `progressBar`, `ratingDisplay` and packaged
-- |   ones such as order-dashboard's `gauge`; a status shows its case
-- |   (`snackbar @"Card charged"`) and its primed variant a line
-- |   (`snackbar' @l line`);
-- | - **labels** (L21) — a `Boolean` enters through `checkbox`,
-- |   `toggleSwitch` or `iconToggle`; text that is not a label is
-- |   `staticText`, `topAppBar`, `columnHeader`;
-- | - **wording** (L22) — a DOM event stays a DOM event;
-- | - **scope** (L14) — no router, animation system, theme engine,
-- |   CSS-in-PS layer, state-management add-on or HTTP client;
-- | - **fixtures and laws** (L13, L15) — `demo/7guis/`, `demo/nguis/`,
-- |   `demo/diner/`; gate steps 3 and 4 bundle and run them; the
-- |   leaf-law bench checks each vocabulary's leaves on the real DOM;
-- | - **checks**, over the registered web demos — `npm run
-- |   check-view-model` rejects editors inside `actedOf` items (L13), a
-- |   lambda in a `text` read (L17), `_.l` (L18) and a row declared in
-- |   a view (L21); `npm run check-determined` checks L18's holes.
-- |   writing.md (*Formatting*, *The anchor invariant*) states L19 and
-- |   L21 for a view.
-- |
-- | No *element* lives here — elements are the submodules' to name
-- | (`PUI.Web.HTML`, `PUI.Web.SVG` for a drawing's shapes, and one module
-- | per design system). What
-- | lives here works on whatever element was built last, or on no element
-- | at all. Two floors share the module (guardrails L16): the **words**
-- | an application imports —
-- |
-- | - **decorations** — `attr`/`:=` and `attrDyn`/`:=>`, `cl`, and the
-- |   row-fed `attrWith`, `attrAt` and `clWhen`; `init` for per-element
-- |   setup;
-- | - **text leaves** — `text`, `textAt`, `staticText`;
-- | - **pointer interactions** — `onClickedXY @l`, `onHoveredXY @l`,
-- |   `onContextMenuXY @l`, each on its container or on one shape of a
-- |   drawing, the point in the container's own coordinates; and the
-- |   pointer's confirmation, `dragged @l`, a press carried until it is
-- |   let go;
-- | - **panes** (re-exported from `PUI`) — `provided`, `inCase`,
-- |   `providedAt`, `inCaseAt`, and `awaited`, content absent until its
-- |   first feed;
-- | - **facts of the host beside the state**, never in it — each a line
-- |   that reads the fact under field `l` of its row and follows it
-- |   (`PUI.reading` at one fact): `geolocated`, `online`, `colorScheme`,
-- |   `reducedMotion`, `pointer`, `viewport`, `language`, `timeZone`,
-- |   `timestamped` (the wall clock) and `timed` (the time run since the
-- |   page opened, to measure with); and the emitted case that carries one
-- |   as it leaves (`PUI.stamping`): `geolocating`, `timestamping`,
-- |   `timing`;
-- | - **decorations that watch the DOM** — `separating`, a rule shown only
-- |   between things, and `revealing`, a scroller that shows what it was
-- |   last given;
-- | - **cues**, `[] → {}`, each starting what follows at one occasion of
-- |   the page — `pageReady`, `pageShown`, `windowFocused`, `sentinel`;
-- | - `captioned`, a run's slot under a line saying what is under way;
-- | - **structure from data** — `dynamic`, `each`, and `el` for a computed
-- |   tag —
-- |
-- | and the **internals** only the vocabularies reach: the DOM builder and
-- | FFI (`element`, `Node`, `runDomInNode`, `onFilePicked`, …), `staticHTML`
-- | (kept off the words an application imports, L10), `statusText`, and the
-- | leaf parts over `PUI`'s host-neutral leaf protocols — `fieldLeaf`,
-- | `chrome`, `listenNode`/`listenNodeDeferred`/`listenCapture`,
-- | `ensureStyle`, `autoDismiss`, the selector-group helpers (`grouping`,
-- | `member`, `Member`, `unpickAll`, `hasClass`, `clearedByRepress`), the
-- | presentation-option tags `OptCaption`, `OptLabelIcon`, `OptSelected`,
-- | and what `PUI`'s protocols come to on a page: which gesture an
-- | interaction listens for (`Gesture`, `gestures`, `occurrencesOn`), the focus
-- | leaving a container (`departures`), and a text input read as a number
-- | (`numeral`, `integral`).
module PUI.Web
  ( DOM
  , Event
  , Node
  , OptCaption(..)
  , OptLabelIcon(..)
  , OptSelected(..)
  , invokeMethod
  , showModalOnce
  , onClosed
  , fieldLeaf
  , chrome
  , Gesture(..)
  , gestures
  , occurrencesOn
  , departures
  , numeral
  , integral
  , listenNode
  , listenNodeDeferred
  , afterTask
  , hasClass
  , listenCapture
  , Member
  , grouping
  , member
  , unpickAll
  , clearedByRepress
  , ensureStyle
  , autoDismiss
  , Web
  , addClass
  , addEventListener
  , appendChild
  , attribute
  , clazz
  , createElementNS
  , createTextNode
  , createCommentNode
  , adoptHostDiagnostics
  , pageReady
  , pageShown
  , windowFocused
  , sentinel
  , documentBody
  , element
  , getChecked
  , getValue
  , isFocused
  , onInputDebounced
  , onPointerXY
  , removeAllChildren
  , removeAttribute
  , removeClass
  , runDomInNode
  , setAttribute
  , setChecked
  , staticHTML
  , setTextNodeValue
  , setValue
  , uniqueId
  , revealing
  , captioned
  , separating
  , geolocated
  , geolocating
  , online
  , reducedMotion
  , pointer
  , viewport
  , language
  , timeZone
  , timestamped
  , timestamping
  , timed
  , timing
  , colorScheme
  , onFilePicked
  , module Panes
  , text
  , textAt
  , statusText
  , staticText
  , attr
  , (:=)
  , cl
  , init
  , attrDyn
  , (:=>)
  , clWhen
  , attrWith
  , attrAt
  , onClickedXY
  , onContextMenuXY
  , onHoveredXY
  , dragged
  , dynamic
  , each
  , el
  )
  where

import Prelude

import Control.Monad.State (class MonadState, StateT, gets, modify_, runStateT)
import ConvertableOptions (class ConvertOption)
import Data.Symbol (class IsSymbol, reflectSymbol)
import Data.Profunctor.Row (focusCase, focusField)
import Data.Variant (inj, match)
import Type.Proxy (Proxy(..))
import Data.Array as Array
import Data.Foldable (all, fold, for_, traverse_)
import Data.Int (fromString) as Int
import Data.Number (fromString) as Number
import Data.Number.Format (toString)
import Data.String (trim)
import Data.String.CodeUnits (toCharArray)
import Data.Traversable (for)
import Data.Maybe (Maybe(..), isNothing, maybe)
import Data.Tuple (fst)
import Effect (Effect)
import Effect.Class (class MonadEffect, liftEffect)
import Effect.Ref as Ref
import Effect.Unsafe (unsafePerformEffect)
import PUI (awaited, inCase, inCaseAt, provided, providedAt) as Panes
import PUI (Step, hearing, onResume, onSuspend, parked, scopeSuspended, occurrences, parsed, cue, reading, recordToRecordLeaf, stamping, variantToVariantLeaf, class Hosting, class Scoped, Ocular, PUI(..), Logged, Scope, ScopeState(..), cancelScope, diagnosticsOn, newScope, onCancel, setDiagnostics, setSink, setTracing)
import Prim.Row (class Cons)
import Prim.RowList (class RowToList)
import Prim.RowList as RL
import Record as Record
import Record.Unsafe (unsafeSet)

foreign import data Node :: Type

-- Builds Web Document keeping track of parent/last sibling node
newtype Web a = Web (StateT DOM Effect a) -- TODO rename to DocumentBuilder?

type DOM =
  { parent :: Node
  , sibling :: Node -- last sibling
  , scope :: Scope -- the subtree being built (`PUI`'s scope: suspended by a pane, cancelled by a leaver)
  , group :: Maybe (Ref.Ref (Array Member)) -- the selector group being built, its options registering in it
  }

derive newtype instance Functor Web
derive newtype instance Apply Web
derive newtype instance Applicative Web
derive newtype instance Bind Web
derive newtype instance Monad Web
derive newtype instance MonadEffect Web
derive newtype instance MonadState DOM Web

-- | The page's gestures, as `PUI.eventLeaf` and a `][` leaf's decision
-- | take them: clicks on the node built last, heard as every gesture is
-- | (`PUI.hearing`). A leaf that asks for another kind is `occurrencesOn`.
gestures :: Web (Step -> Effect Unit)
gestures = gesturedOn Click <#> hearing

-- | The gestures a gesture interaction listens for.
data Gesture = Click | DoubleClick

-- The node built last: `gesture`s on it, and its being marked unavailable.
gesturedOn :: Gesture -> Web { listen :: Effect Unit -> Effect Unit, withhold :: Boolean -> Effect Unit }
gesturedOn gesture = gets _.sibling <#> \node ->
  { listen: \action -> void $ addEventListener eventName node (const action)
  , withhold: withholdNode node
  }
  where
  eventName = case gesture of
    Click -> "click"
    DoubleClick -> "dblclick"

-- | `PUI.occurrences` at one kind of gesture: each `gesture` on the node
-- | the content built last leaves as a case carrying nothing, withheld as
-- | every gesture is (`PUI.hearing`). A `Click` for most leaves, a
-- | `DoubleClick` where a vocabulary asks for one.
occurrencesOn :: forall a b. Gesture -> PUI Web a b -> PUI Web a [ occurred :: {} ]
occurrencesOn gesture = occurrences (gesturedOn gesture <#> hearing)

-- | The **departure** source of a container: a case each time the focus
-- | leaves the container being built and, on every feed, the focus moved
-- | to the container's first node unless it is already inside, so content
-- | a pane attaches is ready at once. Nothing leaves inside a feed. Placed
-- | after a `}{` component in its container, it is the commit of what
-- | that component emitted: `w >>> replayed @l identity departures` (the
-- | in-place leaves are built so).
departures :: forall a. PUI Web a [ occurred :: {} ]
departures = PUI do
  container <- gets _.parent
  pure \prop -> do
    onDeparture container (void $ prop (inj (Proxy @"occurred") {}))
    pure \_ -> focusWithin container $> pure unit

-- | A text input read as a **number**: `PUI.parsed` at `Number`, so
-- | `numeral @n @i leaf` is the leaf at a two-case variant, case `n`
-- | holding the number and case `i` the string that is not one. Fed a
-- | number, the leaf is fed its `toString`, so "12." comes back as "12"
-- | once the change is over. The parse is strict — digits, at most one
-- | point, a leading minus — never `parseFloat`'s prefix.
numeral
  :: forall @n @i m v nr ir
   . Functor m
  => IsSymbol n
  => IsSymbol i
  => Cons n Number nr v
  => Cons i String ir v
  => PUI m String String
  -> PUI m [ | v ] [ | v ]
numeral = parsed @n @i toString (strict true >=> Number.fromString)

-- | `numeral` for a **whole number**: case `n` holds an `Int`, and a
-- | string that is not one — a fraction included — stays as case `i`. Fed
-- | a number, the leaf is fed its `show`; the parse is strict — digits
-- | and a leading minus.
integral
  :: forall @n @i m v nr ir
   . Functor m
  => IsSymbol n
  => IsSymbol i
  => Cons n Int nr v
  => Cons i String ir v
  => PUI m String String
  -> PUI m [ | v ] [ | v ]
integral = parsed @n @i show (strict false >=> Int.fromString)

-- The string trimmed, if it is written strictly: digits — one at least —
-- after at most one leading minus, with at most one point among them
-- where `fractional`.
strict :: Boolean -> String -> Maybe String
strict fractional s = if wellFormed then Just t else Nothing
  where
  t = trim s
  chars = toCharArray t
  digits = if Array.head chars == Just '-' then Array.drop 1 chars else chars
  digit c = c >= '0' && c <= '9'
  points = Array.length (Array.filter (_ == '.') digits)
  wellFormed = Array.any digit digits && all (\c -> digit c || c == '.') digits && points <= (if fractional then 1 else 0)


-- others

-- What is built within a suspended scope: built into a parked fragment,
-- its place marked by two placeholders, put between them each time the
-- scope is resumed and taken back out each time it is suspended.
parkedWeb :: forall r. Scope -> Web r -> Web r
parkedWeb sc dom = do
  parent <- gets _.parent
  slotNo <- liftEffect $ Ref.modify (_ + 1) slotCounter
  { attach, detach, initialDocumentFragment } <- liftEffect do
    placeholderBefore <- placeholderBeforeSlot slotNo
    placeholderAfter <- placeholderAfterSlot slotNo

    appendChild placeholderBefore parent
    appendChild placeholderAfter parent

    -- parked under the parent's namespace, so a pane in a drawing builds shapes
    initialDocumentFragment <- parkedFragment parent
    detachedDocumentFragmentRef <- Ref.new $ Just initialDocumentFragment

    let
      attach :: Effect Unit
      attach = do
        detachedDocumentFragment <- Ref.modify' (\documentFragment -> { state: Nothing, value: documentFragment}) detachedDocumentFragmentRef
        for_ detachedDocumentFragment \documentFragment -> do
          removeAllNodesBetweenSiblings placeholderBefore placeholderAfter
          documentFragment `insertBefore` placeholderAfter

      detach :: Effect Unit
      detach = do
        detachedDocumentFragment <- Ref.read detachedDocumentFragmentRef
        when (isNothing detachedDocumentFragment) do
          documentFragment <- createDocumentFragment
          moveAllNodesBetweenSiblings placeholderBefore placeholderAfter documentFragment
          Ref.write (Just documentFragment) detachedDocumentFragmentRef

    pure $ { attach, detach, initialDocumentFragment }
  liftEffect $ onResume sc attach *> onSuspend sc detach
  modify_ _ { parent = initialDocumentFragment }
  result <- dom
  newSibling <- liftEffect $ lastChild initialDocumentFragment
  modify_ _ { parent = parent, sibling = newSibling }
  pure result
placeholderBeforeSlot :: Int -> Effect Node
placeholderBeforeSlot slotNo = createCommentNode $ "begin slot " <> show slotNo

placeholderAfterSlot :: Int -> Effect Node
placeholderAfterSlot slotNo = createCommentNode $ "end slot " <> show slotNo

--- private

-- | The SVG namespace, the one the DOM builder distinguishes: SVG needs its
-- | elements created with `createElementNS`, or the browser treats them as
-- | unknown HTML.
svgNS :: String
svgNS = "http://www.w3.org/2000/svg"

-- | The namespace rule for `element`: an `svg` tag opens the SVG namespace;
-- | every other element inherits its parent's.
childNS :: String -> String -> String
childNS parentNS tagName = if tagName == "svg" then svgNS else parentNS

element :: forall a. String -> Web a -> Web a
element tagName contents = do
  parentNode <- gets _.parent
  parentNS <- liftEffect $ namespaceURI parentNode
  -- HTML elements go through plain createElement (MDC's component init is
  -- sensitive to how form controls are created); only SVG-namespaced elements
  -- need createElementNS.
  let ns = childNS parentNS tagName
  newNode <- liftEffect $ if ns == svgNS then createElementNS ns tagName else createElement tagName
  liftEffect $ appendChild newNode parentNode
  modify_ _ { parent = newNode}
  result <- contents
  modify_ _ { parent = parentNode, sibling = newNode}
  pure result

attribute :: String -> String -> Web Unit
attribute name value = do
  node <- gets _.sibling
  liftEffect $ setAttribute node name value

-- read: class
clazz :: String -> Web Unit
clazz name = do
  node <- gets _.sibling
  liftEffect $ addClass node name
  pure unit

foreign import data Event :: Type
foreign import isFocused :: Node -> Effect Boolean
foreign import getValue :: Node -> Effect String
foreign import setValue :: Node -> String -> Effect Unit
foreign import getChecked :: Node -> Effect Boolean
foreign import setChecked :: Node -> Boolean -> Effect Unit
foreign import documentBody :: Effect Node
foreign import createTextNode :: String -> Effect Node
foreign import createDocumentFragment :: Effect Node
foreign import parkedFragment :: Node -> Effect Node
foreign import createElement :: String -> Effect Node
foreign import createElementNS :: String -> String -> Effect Node
foreign import namespaceURI :: Node -> Effect String
foreign import insertBefore :: Node -> Node -> Effect Unit
foreign import appendChild :: Node -> Node -> Effect Unit
foreign import removeAllNodesBetweenSiblings :: Node -> Node -> Effect Unit
foreign import appendRawHtml :: String -> Node -> Effect Node
foreign import moveAllNodesBetweenSiblings :: Node -> Node -> Node -> Effect Unit
foreign import afterTask :: Effect Unit -> Effect Unit
foreign import hasClass :: String -> Node -> Effect Boolean
foreign import listenCapture :: Node -> String -> Effect Unit -> Effect Unit
foreign import addEventListener :: String -> Node -> (Event -> Effect Unit) -> Effect (Effect Unit)
foreign import createCommentNode :: String -> Effect Node
foreign import separatorRule :: Node -> Node -> Node -> Effect (Effect Unit)
foreign import revealRule :: Node -> Effect (Effect Unit)
foreign import listenNodeDeferred :: Node -> String -> Effect Unit -> Effect Unit
foreign import ensureStyle :: String -> String -> Effect Unit
foreign import autoDismiss :: Node -> String -> Int -> Effect Unit
foreign import invokeMethod :: String -> Node -> Effect Unit
foreign import showModalOnce :: Node -> Effect Unit
foreign import onClosed :: String -> Node -> Effect Unit -> Effect Unit
foreign import setAttribute :: Node -> String -> String -> Effect Unit
foreign import removeAttribute :: Node -> String -> Effect Unit
foreign import withholdNode :: Node -> Boolean -> Effect Unit
foreign import removeAllChildren :: Node -> Effect Unit
foreign import addClass :: Node -> String -> Effect Unit
foreign import removeClass :: Node -> String -> Effect Unit
foreign import setTextNodeValue :: Node -> String -> Effect Unit
foreign import uniqueId :: Effect String
foreign import lastChild :: Node -> Effect Node
foreign import childCount :: Node -> Effect Int
foreign import childrenFrom :: Int -> Node -> Effect (Array Node)
foreign import liveRun :: Array Node -> Effect (Array Node)
foreign import placeLast :: Node -> Array Node -> Effect Unit
foreign import removeNode :: Node -> Effect Unit

-- | Pointer-down interaction with coordinates mapped into the element's local
-- | space (the drawing's units for an `<svg>` and everything in one, CSS
-- | pixels otherwise) — works for mouse, touch and pen alike.
foreign import onPointerXY :: String -> Node -> (Number -> Number -> Effect Unit) -> Effect Unit
foreign import dragWatch
  :: Node
  -> (Number -> Number -> Effect Unit)
  -> Effect Unit
  -> Effect Unit
  -> Effect { open :: Effect Unit, close :: Effect Unit, stop :: Effect Unit }
foreign import onDeparture :: Node -> Effect Unit -> Effect Unit
foreign import focusWithin :: Node -> Effect Unit
foreign import positionNow :: forall a. ({ lat :: Number, lng :: Number } -> a) -> a -> a -> Effect a
foreign import positionChanges :: Effect Unit -> Effect (Effect Unit)
foreign import isOnline :: Effect Boolean
foreign import onlineChanges :: Effect Unit -> Effect (Effect Unit)
foreign import mediaMatches :: String -> Effect Boolean
foreign import mediaChanges :: Array String -> Effect Unit -> Effect (Effect Unit)
foreign import viewportNow :: Effect { width :: Int, height :: Int }
foreign import viewportChanges :: Effect Unit -> Effect (Effect Unit)
foreign import languageNow :: Effect String
foreign import languageChanges :: Effect Unit -> Effect (Effect Unit)
foreign import timeZoneNow :: Effect String
foreign import localTime :: Effect { hours :: Int, minutes :: Int, seconds :: Int }
foreign import timeRun :: Effect { ms :: Number }
foreign import everyMs :: Number -> Effect Unit -> Effect (Effect Unit)
foreign import onFilePicked :: Node -> ({ name :: String, size :: Number, mime :: String } -> Effect Unit) -> Effect (Effect Unit)
foreign import onInputDebounced :: Node -> Number -> (String -> Effect Unit) -> Effect Unit

foreign import hostTracing :: Effect Boolean
foreign import hostDiagnostics :: Effect Boolean
foreign import traceSink :: String -> Logged -> Effect Unit
foreign import warnSink :: String -> Array String -> Effect Unit

-- | Hand the browser's console and diagnostics switches to `PUI`'s diagnostics,
-- | which take all three as parameters and have no JavaScript of their own:
-- | `window.__bambikTrace = true`
-- | (or `localStorage.setItem("bambik-trace", "true")`) turns the emission
-- | trace on, and `window.__bambikNoWarn = true` silences the starvation
-- | watchdog. Called at the mount entries, so a `PUI m` that never mounts —
-- | `PUI Effect`, which the law tests run on — leaves both off.
adoptHostDiagnostics :: Effect Unit
adoptHostDiagnostics = do
  setSink { trace: traceSink, warn: warnSink }
  hostTracing >>= setTracing
  hostDiagnostics >>= setDiagnostics

runDomInNode :: forall a. Node -> Web a -> Effect a
runDomInNode node builder = do
  root <- newScope Nothing Active
  runDomInScope root node builder

-- a build under a given scope — a collection's item, a `dynamic` rebuild
runDomInScope :: forall a. Scope -> Node -> Web a -> Effect a
runDomInScope sc node (Web domBuilder) = fst <$> runStateT domBuilder { sibling: node, parent: node, scope: sc, group: Nothing }

-- | The scope of the subtree being built is in the builder's state. What
-- | is built within a suspended scope — a pane's content — is built into
-- | a parked fragment and stands between two placeholders while its scope
-- | is active; within any other scope it is built where it is written.
instance Scoped Web where
  scope = gets _.scope
  within sc content = do
    outer <- gets _.scope
    parked <- liftEffect $ scopeSuspended sc
    modify_ _ { scope = sc }
    result <- if parked then parkedWeb sc content else content
    modify_ _ { scope = outer }
    pure result

-- | A collection marks where it is written with two comment nodes, and its
-- | items stand between them: each is built, put just before the closing
-- | one, and put there again by `toEnd` (moving an existing node, so
-- | identity — focus, local state — travels with it), so a collection
-- | stands where it is written, among its siblings or alone in a
-- | container. An item is a run of
-- | siblings, and the run is read when it is moved or removed, from its
-- | first node to its last: a pane or a collection standing among them
-- | places its content after the build, between two markers of the run,
-- | and that content leaves and moves with the item.
instance Hosting Web where
  hosting item = do
    parent <- gets _.parent
    outer <- gets _.scope
    end <- liftEffect do
      createCommentNode "items" >>= (_ `appendChild` parent)
      end <- createCommentNode "/items"
      appendChild end parent
      pure end
    pure do
      -- an item is the run of nodes its builder appended — one for a
      -- wrapped item, several for a bare group of siblings, none for `blank`
      before <- childCount parent
      result <- runDomInScope outer parent item
      nodes <- childrenFrom before parent
      placeLast end nodes
      pure
        { result
        , toEnd: liveRun nodes >>= placeLast end
        , remove: liveRun nodes >>= traverse_ removeNode
        }

-- | A static given as a raw markup string — for what a design
-- | system only documents as markup. Like `staticText` it never changes and
-- | carries no data; unlike it, the string is inserted as markup, so it must
-- | be written in the source and never assembled from state or user text:
-- | a runtime string — a caption, a title, a URL — is a `staticText` or an
-- | attribute (`:=`) on an element built with `el`. Internal
-- | plumbing (guardrails L10): the design-system modules reach it,
-- | application code does not.
staticHTML :: forall r. String -> PUI Web { | r } { | r }
staticHTML html = built do
  parent <- gets _.parent
  newNode <- liftEffect $ appendRawHtml html parent
  modify_ _ { sibling = newNode }

slotCounter :: Ref.Ref Int
slotCounter = unsafePerformEffect $ Ref.new 0

-- | Marks a leaf's caption field (`label`/`floatingLabel`) as optional —
-- | left out, it defaults to the row label **verbatim**; nothing derives a
-- | caption from an identifier (guardrails L3). The
-- | `ConvertOptionsWithDefaults` tag the design systems' captioned leaves
-- | share.
-- |
-- | The **stamp invariant**, vocabulary-wide: every label-indexed leaf
-- | stamps its label on its host element — `name` where the element is a
-- | form citizen, `aria-label` where it is a display — so inspecting any
-- | element answers which `@l` in the code it is (`text` carries no label
-- | to stamp; under host diagnostics it plants a bare `text` comment
-- | marker). Its second half is the **accessible name**, the caption
-- | verbatim: browsers compute names from rendered text, so every element
-- | whose styling transforms its caption (MD2's stylesheet uppercases
-- | buttons, tabs, segments and the menu anchor) and every element the
-- | platform cannot name by itself (MD3's checkbox and switch, whose
-- | wrapping `<label>` never reaches the input in their shadow root) stamps
-- | `aria-label` with the caption. The smoke harness enforces both halves:
-- | role + accessible-name locators match exactly (scripts/smoke/a11y.mjs),
-- | and axe's name-and-reference rules run per vocabulary
-- | (tests/a11y-laws.mjs).
data OptCaption = OptCaption

instance ConvertOption OptCaption sym a a where
  convertOption _ _ = identity

-- Conversion tags scope which field names lift a bare value to `Just`:
-- a field may be optional on some leaves and required on others (`label`
-- is optional on `button`, required on `slider`), so the *tag*, not a
-- global per-symbol instance, decides which fields are optional for a
-- given leaf. One tag per distinct optional-field set, shared by the
-- vocabularies that have the leaf.

-- | Marks `label` and `icon` as optional on the buttons — write either,
-- | both or neither, as a plain string.
data OptLabelIcon = OptLabelIcon

instance ConvertOption OptLabelIcon "label" String (Maybe String) where
  convertOption _ _ = Just
else instance ConvertOption OptLabelIcon "icon" String (Maybe String) where
  convertOption _ _ = Just
else instance ConvertOption OptLabelIcon sym a a where
  convertOption _ _ = identity

-- | Marks a list's `selected` test as optional — `listOfAt` selects
-- | nothing.
data OptSelected = OptSelected

instance ConvertOption OptSelected sym a a where
  convertOption _ _ = identity

-- | The editor of field `l` over its leaf: the leaf lifted by
-- | `focusField @l`, so it is a whole-row citizen, and its host stamped
-- | with the label as its `name` (the stamp invariant, `OptCaption`).
-- | Every vocabulary's editors and selectors are this over their own leaf
-- | (`textField = fieldLeaf @l $ inputLeaf …`).
fieldLeaf :: forall @l a b r. IsSymbol l => Cons l a b r => PUI Web a a -> PUI Web { | r } { | r }
fieldLeaf leaf = focusField @l $ "name" := reflectSymbol (Proxy @l) $ leaf

-- | Build a component inside a leaf's builder, **unwired**: placed where
-- | the builder stands and never fed or listened to — a caption, a ripple,
-- | a static's markup beside the element the leaf wires. The one way a
-- | vocabulary places a component it does not wire: built, and never
-- | registered.
chrome :: forall a b. PUI Web a b -> Web Unit
chrome (PUI w) = void w

-- | Listen for a DOM event on a node, the remover discarded: a leaf's node is
-- | detached whole with its listeners, never unwired.
listenNode :: Node -> String -> Effect Unit -> Effect Unit
listenNode node event handler = void $ addEventListener event node (const handler)

-- | One option of a selector group, as it registers with the group: its
-- | element, whether it shows itself picked, and how it stops.
type Member = { node :: Node, picked :: Effect Boolean, unpick :: Effect Unit }

-- | Build a selector group: every option built inside registers with it
-- | (`member`), so the group knows its options by composition rather than
-- | by finding them in the DOM. Returns the result and the members.
grouping :: forall a. Web a -> Web { result :: a, members :: Effect (Array Member) }
grouping w = do
  outer <- gets _.group
  ref <- liftEffect $ Ref.new []
  modify_ _ { group = Just ref }
  result <- w
  modify_ _ { group = outer }
  pure { result, members: Ref.read ref }

-- | Register an option with the group being built around it, handing back
-- | the group's members (none outside a group).
member :: Member -> Web (Effect (Array Member))
member m = gets _.group >>= case _ of
  Nothing -> pure (pure [])
  Just ref -> liftEffect (Ref.modify_ (_ <> [ m ]) ref) $> Ref.read ref

-- | Show every member unpicked.
unpickAll :: Effect (Array Member) -> Effect Unit
unpickAll members = members >>= traverse_ _.unpick

-- The clearing gesture of an optional group: pressing (pointer or key) the
-- option already picked and letting its click land clears the group and
-- emits case `n`. `beforeClick` registers, on the group's container, the
-- snapshot of which option was picked before a click: on the press for
-- radios (whose arrow keys synthesize clicks), on the click's capture
-- phase for segments. So a click the platform synthesizes for an
-- arrow-key move never clears; the clear runs after the element's own
-- click handling, which re-checks a radio.
clearedByRepress :: forall @n b v. IsSymbol n => Cons n {} b v => (Node -> Effect Unit -> Effect Unit) -> PUI Web [ | v ] [ | v ] -> PUI Web [ | v ] [ | v ]
clearedByRepress beforeClick (PUI options) = PUI do
  container <- gets _.parent
  members <- gets _.group <#> maybe (pure []) Ref.read
  reg <- options
  pure \prop -> do
    members >>= traverse_ \m -> do
      pressedRef <- Ref.new false
      beforeClick container (m.picked >>= flip Ref.write pressedRef)
      listenNode m.node "click" do
        pressed <- Ref.read pressedRef
        Ref.write false pressedRef
        when pressed $ afterTask do
          unpickAll members
          void $ prop (inj (Proxy @n) {})
    reg prop

-- The element-neutral words (see the module header).

-- | A **separator**: a static rule shown only *between* things. The rule
-- | is built before the content, and an observer on their parent keeps it
-- | visible exactly while something rendered precedes it and the content
-- | renders something — a detached pane, an empty collection or a blank
-- | leaf on either side hides it, a feed that fills them shows it again.
-- | "Something" is decided on the DOM, not the data: a non-blank text node,
-- | a replaced or custom element, or an element containing one; comments,
-- | hidden nodes and other rules count for nothing. So the separator is a
-- | decoration — `forall a b`, it reads no row and touches neither input
-- | nor output, it only watches the UI it decorates — and is written leading like every
-- | static: `divider $ slider @"Attendees" # inCaseAt @"chosen" @"Room"`
-- | (meeting-booker: no rule above an absent slider). Every vocabulary's
-- | `divider`, and HTML's `hr`, is `separating` over its own rule.
separating :: forall a b. PUI Web {} {} -> PUI Web a b -> PUI Web a b
separating rule (PUI w) = PUI do
  parentNode <- gets _.parent
  sc <- gets _.scope
  start <- liftEffect $ createCommentNode "separator"
  liftEffect $ appendChild start parentNode
  chrome rule
  ruleEnd <- liftEffect $ lastChild parentNode
  reg <- w
  end <- liftEffect $ createCommentNode "/separator"
  liftEffect $ appendChild end parentNode
  disconnect <- liftEffect $ separatorRule start ruleEnd end
  liftEffect $ onCancel sc disconnect
  pure reg

-- | A scroller that **shows what it was last given**: the element built
-- | last scrolls, itself and nothing around it, just far enough to bring
-- | into view the element that last entered it or the one whose text last
-- | changed, with as much around it as fits (a row for a cell) — `( orderRow # gatheredOf @"dish" tableLines ) # scrolling #
-- | revealing` (diner: a dish added from the menu is seen on the order,
-- | wherever the order was scrolled to). Decided on the DOM, not the data,
-- | like `separating`: it is a decoration, reads no row and touches neither
-- | input nor output. A text written again as it was moves nothing, and so does
-- | whatever is already in view.
revealing :: forall a b. PUI Web a b -> PUI Web a b
revealing (PUI w) = PUI do
  sc <- gets _.scope
  reg <- w
  node <- gets _.sibling
  disconnect <- liftEffect $ revealRule node
  liftEffect $ onCancel sc disconnect
  pure reg

-- | A run's slot **with its caption**: the slot under a line saying what
-- | is under way, the two shown between the run's `started` and `ended`
-- | and hidden, their room kept, otherwise — `bodySmall $ captioned
-- | "Fetching the forecast…" indeterminateLinearProgress # action
-- | @"Forecast requested" fetchReport` (weather). The caption is static
-- | copy: it names no field and no case, and the slot is fed as before.
captioned :: String -> PUI Web [ started :: {}, ended :: {} ] {} -> PUI Web [ started :: {}, ended :: {} ] {}
captioned caption (PUI slot) = PUI do
  reg <- element "div" do
    chrome $ el "div" $ staticText caption
    slot
  node <- gets _.sibling
  attribute "style" hiddenStyle
  pure \prop -> reg prop <#> \leg run -> do
    match
      { started: \_ -> setAttribute node "style" ""
      , ended: \_ -> setAttribute node "style" hiddenStyle } run
    leg run
  where
  hiddenStyle = "visibility: hidden;"

-- | Show a string that changes — a readout, a total, a sentence, a name in
-- | a list row (`text countLine`, counter); wording that doesn't change is
-- | `staticText`. **Copy is a function, not a field** (guardrails L17): the
-- | argument is a named function of the row, typed at
-- | the row its line is fed, so `text` takes no label — its content *is*
-- | the copy, and a caption is surrounding static copy. A field shown as stored
-- | is `textAt @"title"`. Like every display it changes no data: the row it
-- | shows is the row it emits, so it is a line of a `Semigroupoid.do`
-- | block in its place on the screen.
text :: forall r. ({ | r } -> String) -> PUI Web { | r } { | r }
text = textLeaf

-- | `text` of one field shown as it is stored: the field is named by its
-- | label, never picked by a function (`textAt @"title"`). A line that
-- | formats, joins or derives takes a function of the row, `text`.
textAt :: forall @l b r. IsSymbol l => Cons l String b r => PUI Web { | r } { | r }
textAt = text (Record.get (Proxy @l))

-- | `text`'s status sibling, vocabulary-internal: a status's drawn part renders its
-- | line — the case label verbatim, or a line of the payload — on
-- | every case fed, adopted as its case by `atCase @l`; nothing shows
-- | before the first. Unlike the display it renders with, it
-- | **emits nothing**: the `]{` merge forwards every emission as the
-- | whole shared row, so the leaf's echo is swallowed here and the output
-- | is typed at every row, as the silent component's is.
statusText :: forall a r. (a -> String) -> PUI Web a { | r }
statusText line = PUI do
  let PUI leaf = textLeaf line
  reg <- leaf
  pure \_ -> reg \_ -> pure (pure unit)

textLeaf :: forall a. (a -> String) -> PUI Web a a
textLeaf f = PUI do
  parentNode <- gets _.parent
  newNode <- liftEffect $ do
    -- a text node carries no attributes, so under host diagnostics a bare
    -- comment marks it (the leaf has no label to stamp: copy is a function)
    diag <- diagnosticsOn
    when diag do
      marker <- createCommentNode "text"
      appendChild marker parentNode
    node <- createTextNode ""
    appendChild node parentNode
    pure node
  modify_ _ { sibling = newNode}
  node <- gets (_.sibling)
  -- the display's answer to the feed is the row it was fed, so the
  -- component after it is fed it (`confirmed`'s confirm replays what its
  -- content last answered). Nothing at registration, since an answer
  -- needs a feed. Every display follows this protocol (`recordToRecordLeaf` with nothing reported).
  pure $ recordToRecordLeaf { show: \s -> setTextNodeValue node (f s), held: pure false, reports: \_ -> pure unit, read: pure }

-- | **Static copy**: text that is part of the structure — on screen before,
-- | and regardless of, any state value — a value, never a label, since it
-- | names no field and no case: `h3 $ staticText "Hours"`. Rendered at
-- | build, `identity` at any row; a static inside a pane is still a static
-- | (`staticText "Error" # inCaseAt @"faulty" @"condition"`, calculator).
-- | Which copy is static and which a constant in a function of the row is
-- | writing.md's *Fixed copy is static or constant*.
staticText :: forall r. String -> PUI Web { | r } { | r }
staticText content = built do
  parentNode <- gets _.parent
  newNode <- liftEffect $ do
    node <- createTextNode content
    appendChild node parentNode
    pure node
  modify_ _ { sibling = newNode }

-- | Set a fixed attribute on the element being decorated, written infix as
-- | `:=`: `"placeholder" := "you@example.com" $ input "email" $ …`. For an
-- | attribute that follows the data (a colour, a style), use `attrWith`;
-- | where a shape of a drawing is and how large is the shape's own read
-- | function (`PUI.Web.SVG`).
attr :: String -> String -> Ocular (PUI Web)
attr name value (PUI w) = PUI (w <* attribute name value)

-- | `attr` written infix: `"src" := url $ img $ …`.
infixr 10 attr as :=

-- | Add a fixed class to the element being decorated — how a design
-- | system's stylesheet is applied. For a class that comes and goes with the
-- | data, use `clWhen`.
cl :: String -> Ocular (PUI Web)
cl name (PUI w) = PUI (w <* clazz name)

-- | Hand the element just built to a third-party component library and run
-- | its hooks around the traffic: the first function receives the element
-- | once and returns whatever handle the library gives back, the second runs
-- | before every value is shown, the third after every report. This is how a
-- | design-system vocabulary attaches an off-the-shelf component — a
-- | dialog's show and close, a ripple. Application code has no use for it.
init :: forall a. (Node -> Effect a) -> (a -> Effect Unit) -> (a -> Effect Unit) -> Ocular (PUI Web)
init nodeInitializer pre post (PUI w) = PUI do
  reg <- w
  node <- gets _.sibling
  ctx <- liftEffect $ nodeInitializer node
  pure \prop -> do
    leg <- reg \change -> prop change <* post ctx
    pure \new -> pre ctx *> leg new

-- | An attribute that marks the "nothing to show yet" state. The function
-- | learns whether the element has been given a value yet, and its answer
-- | sets the attribute or removes it — this is how an editor stays disabled
-- | until its data arrives. Written infix as `:=>`. For an attribute
-- | computed from the data itself, use `attrWith`.
attrDyn :: String -> (Maybe {} -> Maybe String) -> Ocular (PUI Web)
attrDyn name valueFunction (PUI w) = PUI do
  reg <- w
  node <- gets _.sibling
  liftEffect $ updateAttribute node Nothing
  pure \prop -> reg prop <#> \leg mch -> do
    updateAttribute node $ Just mch
    leg mch
    where
      updateAttribute node mnewa = case valueFunction (mnewa $> {}) of
        Just value -> setAttribute node name value
        Nothing -> removeAttribute node name

-- | `attrDyn` written infix, and read the same way as `:=` — the value is
-- | computed rather than given.
infixr 10 attrDyn as :=>

-- | Style by data: the class is on exactly while the test holds for what is
-- | being shown — the strike-through on a completed todo (`clWhen isCompleted
-- | "todo-done"`, todo-list). Styling only: to make something *appear and
-- | disappear*, use a pane. Applies to the last element built, not to a
-- | group of siblings.
clWhen :: forall r a. ({ | r } -> Boolean) -> String -> PUI Web { | r } a -> PUI Web { | r } a
clWhen pred name (PUI w) = PUI do
  reg <- w
  node <- gets _.sibling
  pure \prop -> reg prop <#> \leg fed -> do
    (if pred fed then addClass else removeClass) node name
    leg fed

-- | An attribute computed from the data being shown — a swatch's colour, a
-- | circle's fill, a cell's inline style (`td >>> attrWith "style"
-- | cellFace`, tic-tac-toe; `circle circleDisc # attrWith "fill"
-- | circleFill`, circle-drawer).
-- |
-- | This is what keeps a drawing or a large grid from being rebuilt: the
-- | element is created once and restyled in place as values arrive, so
-- | selection, focus and scrolling survive every update. Pair it with
-- | `actedOf` for a collection whose items are never torn down.
attrWith :: forall r a. String -> ({ | r } -> String) -> PUI Web { | r } a -> PUI Web { | r } a
attrWith name valueOf (PUI w) = PUI do
  reg <- w
  node <- gets _.sibling
  pure \prop -> reg prop <#> \leg fed -> do
    setAttribute node name (valueOf fed)
    leg fed

-- | `attrWith` of one field set as it is stored, the field named by its
-- | label before the attribute's name: `# attrAt @"name" "title"`
-- | (color-mixer).
attrAt :: forall @l b r a. IsSymbol l => Cons l String b r => String -> PUI Web { | r } a -> PUI Web { | r } a
attrAt name = attrWith name (Record.get (Proxy @l))

-- | Report *where* the user clicked, in the container's own coordinates —
-- | inside an `<svg>` those are its drawing coordinates, so a click and the
-- | shapes are in the same units whatever size the drawing is on screen.
-- | The canvas gesture, where the place clicked *is* the case emitted:
-- | `svg >>> "viewBox" := "0 0 500 300" $ onClickedXY @"Canvas clicked"
-- | @"at" $ …`. An interaction: case `l` leaves carrying the row
-- | the container was fed, with the point under field `p`, as a stamped
-- | button carries its time. The container is the element the word is
-- | written in — the whole drawing, or one group of it, heard alone and
-- | reporting in the drawing's coordinates all the same (`g $ onClickedXY
-- | @"Table grabbed" @"from" $ …`, floor-plan). It reports the press, not
-- | the release, so it is also what opens a drag (`dragged`). The primary
-- | button only; a right click is `onContextMenuXY`'s.
onClickedXY :: forall @l @p r rp a v. IsSymbol l => IsSymbol p => Cons p { x :: Number, y :: Number } r rp => Cons l { | rp } () v => PUI Web { | r } a -> PUI Web { | r } [ | v ]
onClickedXY = pointedAt @l @p "pointerdown"

-- | `onClickedXY`'s sibling for the pointer **moving** over the container:
-- | every move leaves as case `l` with the point under the pointer, and so
-- | does the point where it leaves — the hover gesture, what lies under the
-- | pointer *is* the case emitted (circle-drawer's nearest circle). Merged
-- | beside the other sources of one container, `onHoveredXY @"Canvas
-- | hovered" @"at" identity` when it has no content of its own.
onHoveredXY :: forall @l @p r rp a v. IsSymbol l => IsSymbol p => Cons p { x :: Number, y :: Number } r rp => Cons l { | rp } () v => PUI Web { | r } a -> PUI Web { | r } [ | v ]
onHoveredXY = pointedAt @l @p "pointermove"

-- | `onClickedXY`'s sibling for the **context-menu** gesture — a right
-- | click, a long press — the point leaving as case `l` and the browser's
-- | own menu kept away, so the app's popup takes its place.
onContextMenuXY :: forall @l @p r rp a v. IsSymbol l => IsSymbol p => Cons p { x :: Number, y :: Number } r rp => Cons l { | rp } () v => PUI Web { | r } a -> PUI Web { | r } [ | v ]
onContextMenuXY = pointedAt @l @p "contextmenu"

pointedAt :: forall @l @p r rp a v. IsSymbol l => IsSymbol p => Cons p { x :: Number, y :: Number } r rp => Cons l { | rp } () v => String -> PUI Web { | r } a -> PUI Web { | r } [ | v ]
pointedAt eventType (PUI content) = PUI do
  reg <- content
  node <- gets _.parent
  pure \prop -> do
    shownRef <- Ref.new Nothing
    leg <- reg \_ -> pure (pure unit)
    onPointerXY eventType node \x y -> Ref.read shownRef >>= traverse_ \r ->
      prop (inj (Proxy @l) (unsafeSet (reflectSymbol (Proxy @p)) { x, y } r :: { | rp }))
    pure \r -> Ref.write (Just r) shownRef *> leg r

-- | The **drag**: the confirmation a pointer gives by staying down and
-- | letting go — `dragged @"Table grabbed" @"by" $ ghost`, between the
-- | interactions and the actions like every confirmation, the action for
-- | its case among the actions (floor-plan). Case `l` opens it, emitted by
-- | a press (`onClickedXY @l`, on the container or on one shape of it).
-- | While the pointer stays down the content stands where the word does,
-- | fed the case's row with field `p` beside it: how far the pointer is
-- | from where it was when the drag opened, in the container's own
-- | coordinates — a drawing's units inside an `<svg>`, as the pointer
-- | interactions report. The release re-emits case `l` with the row the
-- | content last answered, so the action is handed what was pressed and
-- | how far it was carried, and decides what that means; what is shown
-- | meanwhile is the content's, and nothing of it is state.
-- |
-- | It is `PUI`'s waiting `][` leaf (`variantToVariantLeaf`) over the
-- | pointer held down, as a dialog is that leaf over a modal: the release
-- | is its decision, and Escape, or the platform taking the pointer away
-- | (`pointercancel`), its cancel. Laws, beside that leaf's:
-- |
-- | - **opened at rest** — on case `l` the content is attached and fed
-- |   `p` as `{ x: 0.0, y: 0.0 }`;
-- | - **followed** — each move of the pointer feeds the content once and
-- |   emits nothing;
-- | - **decided once** — the release emits case `l` once, with `p` as it
-- |   stood then, and detaches the content; a press let go where it was
-- |   made is a drag by nothing;
-- | - **cancelled** — Escape, or a pointer taken away, detaches the
-- |   content and emits nothing;
-- | - **passing** — every other case passes untouched.
-- |
-- | A container whose drags a touch screen must not scroll away says so
-- | itself (`touch-action: none`). The leaf-law bench checks these with a
-- | real mouse (scripts/smoke/tests/leaf-laws.mjs).
dragged
  :: forall @l @p r rp b v w
   . IsSymbol l
  => IsSymbol p
  => Cons p { x :: Number, y :: Number } r rp
  => Cons l { | r } b v
  => Cons l { | rp } b w
  => PUI Web { | rp } { | rp }
  -> PUI Web [ | v ] [ | w ]
dragged (PUI content) = focusCase @l $ PUI do
  container <- gets _.parent
  sc <- gets _.scope
  { result: shown, ensureAttached, ensureDetached } <- parked content
  pure \prop -> do
    carriedRef <- Ref.new Nothing
    legRef <- Ref.new Nothing
    releasedRef <- Ref.new (pure unit)
    cancelledRef <- Ref.new (pure unit)
    let carried by = unsafeSet (reflectSymbol (Proxy @p)) by :: { | r } -> { | rp }
    watch <- dragWatch container
      ( \x y -> do
          row <- Ref.read carriedRef
          leg <- Ref.read legRef
          for_ row \r -> for_ leg \feed -> void $ feed (carried { x, y } r) )
      (join $ Ref.read releasedRef)
      (join $ Ref.read cancelledRef)
    onCancel sc watch.stop
    leg <- variantToVariantLeaf
      { open: ensureAttached *> watch.open
      , close: watch.close *> ensureDetached *> Ref.write Nothing carriedRef
      , content: \emit -> do
          feed <- shown emit
          Ref.write (Just feed) legRef
          pure feed
      , reports: \decide -> Ref.write (void decide) releasedRef
      , cancels: \cancel -> Ref.write cancel cancelledRef
      , dismissed: \_ -> pure unit
      } prop
    pure \r -> Ref.write (Just r) carriedRef *> leg (carried { x: 0.0, y: 0.0 } r)

-- | Build a UI component per item from a function — for a list whose items
-- | differ in *shape*, not just in value: the blocks of a rendered markdown
-- | document, where one is a heading and the next a list
-- | (`el ("h" <> show level)`).
-- |
-- | The container is redrawn whenever the list arrives, so use it only when
-- | the shape really does vary. When the shape is fixed and only the values
-- | move, `actedOf` with `text` and `attrWith` updates the same elements in
-- | place instead — no flicker, nothing losing focus. It owns the element it
-- | sits in, so give it its own container rather than a shared one.
foreachWith :: forall a b. (a -> PUI Web {} b) -> PUI Web (Array a) b
foreachWith build = PUI do
  parent <- gets _.parent
  outer <- gets _.scope
  -- each feed's build has a scope of its own, cancelled by the next feed
  -- with the elements it rebuilt
  builtRef <- liftEffect $ Ref.new Nothing
  pure \prop -> pure \items -> do
    Ref.read builtRef >>= traverse_ cancelScope
    child <- newScope (Just outer) Active
    Ref.write (Just child) builtRef
    removeAllChildren parent
    fold <$> for items \item -> do
      let PUI element = build item
      leg <- runDomInScope child parent element >>= (_ $ prop)
      leg {}

-- | Draw a UI component from a function for a single value and
-- | redraw when the value changes — the scene whose whole composition
-- | depends on the data. `div $ dynamic renderSwatch`. Owns the element it
-- | sits in.
dynamic :: forall r. ({ | r } -> PUI Web {} {}) -> PUI Web { | r } { | r }
dynamic build = PUI do
  let PUI drawn = foreachWith build
  reg <- drawn
  pure \prop -> do
    leg <- reg \_ -> pure (pure unit)
    pure \value -> (<>) <$> leg [ value ] <*> prop value

-- | Lay out a list that is given up front and never changes — the courses
-- | on a menu, a row of preset swatches: `ul $ each courses renderCourse`.
-- | Like every static it is built once, at registration, on screen before
-- | any feed, and is `identity` at its row: the items are fed nothing, and
-- | the row passes.
each :: forall a r. Array a -> (a -> PUI Web {} {}) -> PUI Web { | r } { | r }
each items build = built do
  let PUI laid = foreachWith build
  reg <- laid
  liftEffect do
    leg <- reg \_ -> pure (pure unit)
    void $ leg items

-- A static is `identity` with something built at registration: what `built`
-- builds is on screen before any feed, and every feed passes through it.
built :: forall a r. Web a -> PUI Web { | r } { | r }
built build = PUI (build $> pure)

-- Facts beside the state

-- | A line that **reads where the device is** under field `l`:
-- | `located` with its coordinates once the platform answers, `unknown`
-- | until then, `denied` when the user refuses or the platform has no
-- | geolocation — `( headlineSmall $ text whereLine ) # geolocated
-- | @"position"` (here-and-now). The line follows the device; the state
-- | holds no position. `reading`'s laws, all four. One platform watch is
-- | shared by every reader and runs while any is registered.
geolocated
  :: forall @l r t
   . IsSymbol l
  => Cons l [ located :: { lat :: Number, lng :: Number }, unknown :: {}, denied :: {} ] r t
  => PUI Web { | t } { | t }
  -> PUI Web { | r } { | r }
geolocated = reading @l position positionChanges

-- | An interaction whose case **carries where the device was** when it
-- | left, `geolocated`'s cases, under field `l` of its payload — `button
-- | @"File the report" # geolocating @"position"` (incident-report): a
-- | place the state keeps is a fact of the case, never the device's
-- | live position. The platform is watched from registration, so the
-- | case carries the last answer, `unknown` before the first.
geolocating
  :: forall @l c a b v w i
   . IsSymbol l
  => IsSymbol c
  => RowToList v (RL.Cons c { | a } RL.Nil)
  => Cons c { | a } () v
  => Cons l [ located :: { lat :: Number, lng :: Number }, unknown :: {}, denied :: {} ] a b
  => Cons c { | b } () w
  => RowToList w (RL.Cons c { | b } RL.Nil)
  => PUI Web i [ | v ]
  -> PUI Web i [ | w ]
geolocating = stamping @l @c position positionChanges

position :: Effect [ located :: { lat :: Number, lng :: Number }, unknown :: {}, denied :: {} ]
position = positionNow (inj (Proxy @"located")) (inj (Proxy @"unknown") {}) (inj (Proxy @"denied") {})

-- | A line that **reads whether the browser is online**, as it reports
-- | it, under field `l` — `( p $ text connectionLine ) # online
-- | @"connection"` (here-and-now). `reading`'s laws.
online
  :: forall @l r t
   . IsSymbol l
  => Cons l [ online :: {}, offline :: {} ] r t
  => PUI Web { | t } { | t }
  -> PUI Web { | r } { | r }
online = reading @l (onlineCase <$> isOnline) onlineChanges
  where
  onlineCase on = if on then inj (Proxy @"online") {} else inj (Proxy @"offline") {}

-- | A line that **reads the colour scheme the user prefers**, `light` or
-- | `dark`, under field `l`, followed as the system setting changes —
-- | `( p $ text schemeLine ) # colorScheme @"scheme"` (here-and-now). For
-- | styling alone the stylesheet's `prefers-color-scheme` needs no word;
-- | this is for a line whose words or data differ. `reading`'s laws.
colorScheme
  :: forall @l r t
   . IsSymbol l
  => Cons l [ light :: {}, dark :: {} ] r t
  => PUI Web { | t } { | t }
  -> PUI Web { | r } { | r }
colorScheme = reading @l (schemeCase <$> mediaMatches dark) (mediaChanges [ dark ])
  where
  dark = "(prefers-color-scheme: dark)"
  schemeCase d = if d then inj (Proxy @"dark") {} else inj (Proxy @"light") {}

-- | A line that **reads whether the user asks for less motion**, the
-- | platform's `prefers-reduced-motion` — `reduce` or `noPreference` —
-- | under field `l` (`( p $ text motionLine ) # reducedMotion @"motion"`,
-- | here-and-now). `reading`'s laws.
reducedMotion
  :: forall @l r t
   . IsSymbol l
  => Cons l [ reduce :: {}, noPreference :: {} ] r t
  => PUI Web { | t } { | t }
  -> PUI Web { | r } { | r }
reducedMotion = reading @l (motionCase <$> mediaMatches reduce) (mediaChanges [ reduce ])
  where
  reduce = "(prefers-reduced-motion: reduce)"
  motionCase r = if r then inj (Proxy @"reduce") {} else inj (Proxy @"noPreference") {}

-- | A line that **reads what the user points with**, the platform's
-- | primary `pointer` — `coarse` (a finger), `fine` (a mouse, a pen) or
-- | `none` — under field `l` (`( p $ text pointerLine ) # pointer
-- | @"pointer"`, here-and-now). `reading`'s laws.
pointer
  :: forall @l r t
   . IsSymbol l
  => Cons l [ coarse :: {}, fine :: {}, none :: {} ] r t
  => PUI Web { | t } { | t }
  -> PUI Web { | r } { | r }
pointer = reading @l pointerCase (mediaChanges [ coarse, fine ])
  where
  coarse = "(pointer: coarse)"
  fine = "(pointer: fine)"
  pointerCase = do
    isCoarse <- mediaMatches coarse
    isFine <- mediaMatches fine
    pure
      if isCoarse then inj (Proxy @"coarse") {}
      else if isFine then inj (Proxy @"fine") {}
      else inj (Proxy @"none") {}

-- | A line that **reads the size of the window**, its layout viewport in
-- | CSS pixels, under field `l`, followed as it is resized — `( p $ text
-- | windowLine ) # viewport @"window"` (here-and-now). For layout alone a
-- | media query needs no word; this is for a line whose words or data
-- | differ by size. `reading`'s laws.
viewport
  :: forall @l r t
   . IsSymbol l
  => Cons l { width :: Int, height :: Int } r t
  => PUI Web { | t } { | t }
  -> PUI Web { | r } { | r }
viewport = reading @l viewportNow viewportChanges

-- | A line that **reads the user's preferred language**, as a BCP 47 tag
-- | (`"pl-PL"`), under field `l`, followed as the browser's setting
-- | changes — `( p $ text languageLine ) # language @"language"`
-- | (here-and-now). `reading`'s laws.
language
  :: forall @l r t
   . IsSymbol l
  => Cons l String r t
  => PUI Web { | t } { | t }
  -> PUI Web { | r } { | r }
language = reading @l languageNow languageChanges

-- | A line that **reads the time zone** the platform keeps, as an IANA name
-- | (`"Europe/Warsaw"`), under field `l` — `( p $ text whenLine ) #
-- | timeZone @"zone" # timestamped @"time" clockPeriod` (here-and-now).
-- | The platform reports no change, so the zone is read at each feed;
-- | under `timestamped`, as here, every beat is one. `reading`'s laws.
timeZone
  :: forall @l r t
   . IsSymbol l
  => Cons l String r t
  => PUI Web { | t } { | t }
  -> PUI Web { | r } { | r }
timeZone = reading @l timeZoneNow unwatched

-- | A line that **reads the time**: the line is fed its row with the wall
-- | clock under field `l` — `( labelLarge $ text waitLine ) # timestamped
-- | @"time" clockPeriod`, `waitLine :: { placed :: Time, time :: { hours ::
-- | Int, minutes :: Int, seconds :: Int } | r } -> String` — and fed it
-- | again every `period`, so the time is a fact of the platform the line
-- | reads where it is drawn and no field of the state. `reading`'s laws,
-- | the change being each `period`. The time has no source of its own: a
-- | source would make it a field of the state, and each beat a turn of
-- | `looped`. Beats fall on whole periods of the wall clock, one timer for
-- | every use of a period.
timestamped
  :: forall @l r t
   . IsSymbol l
  => Cons l { hours :: Int, minutes :: Int, seconds :: Int } r t
  => { ms :: Number }
  -> PUI Web { | t } { | t }
  -> PUI Web { | r } { | r }
timestamped period = reading @l localTime (everyMs period.ms)

-- | A line that **reads the time run**: `timestamped` with the stopwatch's
-- | clock for the wall's — field `l` is the milliseconds run since the
-- | page opened, to the fraction, on a clock that only runs forward
-- | (`( displaySmall $ text elapsedLine ) # timed @"time" tickPeriod`,
-- | stopwatch). It is the time to measure with: two readings subtract to
-- | what passed between them, whatever the wall clock was set to
-- | meanwhile, and a moment of `{ ms: 0.0 }` in a seed is the moment the
-- | page opened, so an application that runs from its start seeds one and
-- | needs no emitted case to stamp its start. `reading`'s laws.
timed
  :: forall @l r t
   . IsSymbol l
  => Cons l { ms :: Number } r t
  => { ms :: Number }
  -> PUI Web { | t } { | t }
  -> PUI Web { | r } { | r }
timed period = reading @l timeRun (everyMs period.ms)

-- | An interaction whose case **carries the time it left at**: the wall
-- | clock is read as the case leaves and joins its payload under field
-- | `l` — `button @"Punch in" # timestamping @"time"`, handled by
-- | `action @"Punch in" punchIn`, `punchIn :: Clocked -> Aff [ "Punched in" :: Shift ]`, `Clocked` the
-- | shift with the time beside it. The function given to `action` still
-- | takes its payload alone; no timer runs. Takes an interaction closed to one case, whose
-- | payload is a record without field `l`.
timestamping
  :: forall @l c a b v w i
   . IsSymbol l
  => IsSymbol c
  => RowToList v (RL.Cons c { | a } RL.Nil)
  => Cons c { | a } () v
  => Cons l { hours :: Int, minutes :: Int, seconds :: Int } a b
  => Cons c { | b } () w
  => RowToList w (RL.Cons c { | b } RL.Nil)
  => PUI Web i [ | v ]
  -> PUI Web i [ | w ]
timestamping = stamping @l @c localTime unwatched

-- | An interaction whose case **carries the time run** when it left:
-- | `timestamping` with `timed`'s clock — `button' @"Lap" { icon: "flag" }
-- | # timing @"time"`, handled by `action @"Lap" recordLap` (stopwatch).
timing
  :: forall @l c a b v w i
   . IsSymbol l
  => IsSymbol c
  => RowToList v (RL.Cons c { | a } RL.Nil)
  => Cons c { | a } () v
  => Cons l { ms :: Number } a b
  => Cons c { | b } () w
  => RowToList w (RL.Cons c { | b } RL.Nil)
  => PUI Web i [ | v ]
  -> PUI Web i [ | w ]
timing = stamping @l @c timeRun unwatched

unwatched :: Effect Unit -> Effect (Effect Unit)
unwatched _ = pure (pure unit)

-- Cues: what starts a component from outside, at `[] → {}`

-- | The page **ready**: one cue when the document has been parsed —
-- | `DOMContentLoaded`, or at registration when that has passed. Law:
-- | **once** — one cue in the life of the page. An application that must
-- | not wait for the page takes `body`'s own head, `begun`.
pageReady :: PUI Web [] {}
pageReady = cue pageReadyWatch

-- | The page **shown** again: a cue each time the page turns from hidden
-- | to visible — its tab chosen again, its window restored
-- | (`visibilitychange`). The word for *the user is back*. Law: **one per
-- | return** — none while the page stays visible, none at registration
-- | even when it is, and none for a click into the page, so what the cue
-- | starts never races the click that brought the user back.
pageShown :: PUI Web [] {}
pageShown = cue pageShownWatch

-- | The window **focused**: a cue each time the window gains focus, which
-- | `pageShown` misses between two windows both in view. Law: **one per
-- | gain** — none while the window keeps the focus, none at registration
-- | even when it has it. The focus arrives before the click that brought
-- | it: what the cue starts runs first, and an action it starts lands after
-- | that click, over what the click did — the cue for what only reads,
-- | `pageShown` for an action that lands on an edited state.
windowFocused :: PUI Web [] {}
windowFocused = cue windowFocusWatch

-- | The **sentinel**: an empty element where the word stands, a cue each
-- | time it scrolls into view (an `IntersectionObserver`). The element
-- | is the vocabulary's to name: `sentinel div`. Laws: **one per
-- | entrance** — a cue when the element comes into view, the first when
-- | it is in view at registration, none while it stays there; **placed**
-- | — the element stands where the word does, which is the head of its
-- | chain, since nothing can be fed to it.
sentinel :: Ocular (PUI Web) -> PUI Web [] {}
sentinel ocular = ocular $ PUI do
  node <- gets _.parent
  let PUI watched = cue (sentinelWatch node)
  watched

foreign import pageReadyWatch :: Effect Unit -> Effect (Effect Unit)
foreign import pageShownWatch :: Effect Unit -> Effect (Effect Unit)
foreign import windowFocusWatch :: Effect Unit -> Effect (Effect Unit)
foreign import sentinelWatch :: Node -> Effect Unit -> Effect (Effect Unit)

-- Any element by name

-- | Any element by name — for a tag no vocabulary names, and
-- | for a tag computed at runtime (`el ("h" <> show level)`).

el :: String -> Ocular (PUI Web)
el tagName (PUI w) = PUI (element tagName w)
