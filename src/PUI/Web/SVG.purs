-- | The drawing vocabulary: the web's words for the plane, written beside
-- | any design system's — one name per SVG element it offers, and what
-- | each is drawn from.
-- |
-- | **Basis.** SVG, the browser's own: no stylesheet, no script, no page
-- | setup and no mount of its own — a drawing stands in a page some other
-- | vocabulary mounts. A **drawing** is what one `svg` holds; its
-- | **units** are those its `viewBox` states, and every number here is in
-- | them: a **point** is `{ x, y }`, the same record the pointer
-- | interactions report (`PUI.Web`'s `onClickedXY`) and a drag carries
-- | (`dragged`), so a shape, a press and a drag speak one coordinate
-- | system whatever size the drawing is on screen.
-- |
-- | **Its words.**
-- |
-- | - **containers**, oculars like every element: `svg`, the drawing;
-- |   `g`, a group of shapes placed, styled and pressed as one; `text`,
-- |   text in the drawing, its content `PUI.Web`'s text leaves;
-- | - **shapes**, displays (`}{`): `circle`, `rect`, `polyline`. A shape
-- |   takes a read function for where it is and how large, a named
-- |   function of the business module typed at the row its line is fed
-- |   (guardrails L17: a leaf that tells numbers), and passes its row on
-- |   like `text`; the geometry is plain numbers, never a string the
-- |   application assembles (L10);
-- | - **fixed shapes**, statics: `staticCircle`, `staticRect` — part of
-- |   the drawing whatever the state, their geometry a value, as
-- |   `staticText`'s copy is;
-- | - **placement**, a decoration fed the row: `translated` moves what it
-- |   rides — a group, a text — to a point, and `translatedAt @l` to the
-- |   point a field stores.
-- |
-- | How a shape looks — its fill, its stroke, a class — is `PUI.Web`'s
-- | decorations trailing it (`circle tableTop # cl "top"`, `# attrWith
-- | "fill" circleFill`), and what a drawing asks is `PUI.Web`'s pointer
-- | words: a press on the drawing or on one group of it (`g $ onClickedXY
-- | @"Table grabbed" @"from" $ …`), and the drag that follows it
-- | (`dragged`).
-- |
-- | **Laws.** A shape is a display: fed a row it draws the geometry its
-- | function reads and answers with the row, once, within the step; it
-- | emits nothing else and holds nothing. It is drawn once and moved in
-- | place (L10): a feed sets its attributes and builds no element. A
-- | fixed shape is `identity` at its row, drawn at registration.
-- |
-- | **Gaps.** `path`: its data is a language of its own, and a string an
-- | application passes is copy, never structure (L10), so an outline is
-- | the straight segments of `polyline`. `line`, `ellipse`, `polygon`,
-- | gradients, markers, clipping, `foreignObject` and SMIL animation have
-- | no word yet; a fixed `polyline` has none either. A shape moving
-- | smoothly from one feed to the next is the page's stylesheet at work
-- | (a `transition` on a class the view names), not a word (L14).
-- |
-- | Import it qualified (`import PUI.Web.SVG as SVG`) when a line needs
-- | both the drawing's `text` and the text leaf `text` that shows a string.
module PUI.Web.SVG
  ( circle
  , g
  , polyline
  , rect
  , staticCircle
  , staticRect
  , svg
  , text
  , translated
  , translatedAt
  ) where

import Prelude

import Control.Monad.State (gets)
import Data.String (joinWith)
import Data.Symbol (class IsSymbol)
import Effect (Effect)
import Effect.Class (liftEffect)
import Prim.Row (class Cons)
import PUI (Ocular, PUI(..), recordToRecordLeaf)
import PUI.Web (Node, Web, attrWith, el, element, setAttribute)
import Record as Record
import Type.Proxy (Proxy(..))

-- | The drawing everything else goes inside. Its `viewBox` states the
-- | units the shapes are written in — and the units the pointer words
-- | report back, so a drawing and the gestures on it agree whatever size
-- | it is on screen: `svg >>> "viewBox" := "0 0 500 300" $ …`.
svg :: Ocular (PUI Web)
svg = el "svg"

-- | A group: shapes and text placed, styled and pressed as one — a table
-- | with its number, `g >>> translatedAt @"at" $ …` (floor-plan). A press
-- | written inside it is heard on the whole group (`g $ onClickedXY @l @p
-- | $ …`).
g :: Ocular (PUI Web)
g = el "g"

-- | Text inside a drawing — an axis tick, a table's number — its content
-- | `PUI.Web`'s text leaves and its place a `translated` or the `x` and
-- | `y` attributes: `SVG.text $ textAt @"number"`.
text :: Ocular (PUI Web)
text = el "text"

-- | A circle, drawn from its centre and radius: the point of a scatter
-- | plot, a node of a diagram, a table top — `circle circleDisc`
-- | (circle-drawer). A shape display (the module header's laws).
circle :: forall r. ({ | r } -> { x :: Number, y :: Number, r :: Number }) -> PUI Web { | r } { | r }
circle discOf = shape "circle" \node -> drawCircle node <<< discOf

-- | A circle that is part of the drawing whatever the state: a ring, a
-- | dial's face — `staticCircle { x: 50.0, y: 50.0, r: 47.0 }`
-- | (restaurant-menu). A fixed shape.
staticCircle :: forall r. { x :: Number, y :: Number, r :: Number } -> PUI Web { | r } { | r }
staticCircle disc = fixed "circle" \node -> drawCircle node disc

-- | A rectangle, drawn from its top left corner, its width and its
-- | height: a bar of a chart, a share of a whole — `rect occupancyBar`
-- | (floor-plan). A shape display.
rect
  :: forall r
   . ({ | r } -> { x :: Number, y :: Number, width :: Number, height :: Number })
  -> PUI Web { | r } { | r }
rect boxOf = shape "rect" \node -> drawRect node <<< boxOf

-- | A rectangle that is part of the drawing whatever the state: a frame,
-- | a track a bar fills — `staticRect { x: 20.0, y: 372.0, width: 560.0,
-- | height: 12.0 }` (floor-plan). A fixed shape.
staticRect :: forall r. { x :: Number, y :: Number, width :: Number, height :: Number } -> PUI Web { | r } { | r }
staticRect box = fixed "rect" \node -> drawRect node box

-- | An outline through points, in the order given, left open: the line
-- | of a chart — `polyline trendLine` (order-dashboard's `trendChart`).
-- | No point draws nothing. A shape display.
polyline :: forall r. ({ | r } -> Array { x :: Number, y :: Number }) -> PUI Web { | r } { | r }
polyline pointsOf = shape "polyline" \node row ->
  setAttribute node "points" (joinWith " " (pointsOf row <#> \p -> show p.x <> "," <> show p.y))

-- | Move what it rides to a point of the drawing, the point read from the
-- | row: `g >>> translated landingSpot $ …`, the group's own shapes
-- | written around `{ x: 0.0, y: 0.0 }`. A decoration fed the row, like
-- | `attrWith`: it applies to the element built last.
translated :: forall r a. ({ | r } -> { x :: Number, y :: Number }) -> PUI Web { | r } a -> PUI Web { | r } a
translated pointOf = attrWith "transform" \row ->
  let p = pointOf row in "translate(" <> show p.x <> " " <> show p.y <> ")"

-- | `translated` to the point field `l` stores, the field named by its
-- | label: `g >>> translatedAt @"at" $ …`.
translatedAt
  :: forall @l b r a
   . IsSymbol l
  => Cons l { x :: Number, y :: Number } b r
  => PUI Web { | r } a
  -> PUI Web { | r } a
translatedAt = translated (Record.get (Proxy @l))

-- a shape display: the element built once, its geometry set on every feed
shape :: forall a. String -> (Node -> a -> Effect Unit) -> PUI Web a a
shape tagName draw = PUI do
  element tagName (pure unit)
  node <- gets _.sibling
  pure $ recordToRecordLeaf { show: draw node, held: pure false, reports: \_ -> pure unit, read: pure }

-- a fixed shape: the element built and drawn at registration, `identity` at its row
fixed :: forall a. String -> (Node -> Effect Unit) -> PUI Web a a
fixed tagName draw = PUI do
  element tagName (pure unit)
  node <- gets _.sibling
  liftEffect $ draw node
  pure pure

drawCircle :: Node -> { x :: Number, y :: Number, r :: Number } -> Effect Unit
drawCircle node disc = do
  setAttribute node "cx" (show disc.x)
  setAttribute node "cy" (show disc.y)
  setAttribute node "r" (show disc.r)

drawRect :: Node -> { x :: Number, y :: Number, width :: Number, height :: Number } -> Effect Unit
drawRect node box = do
  setAttribute node "x" (show box.x)
  setAttribute node "y" (show box.y)
  setAttribute node "width" (show box.width)
  setAttribute node "height" (show box.height)
