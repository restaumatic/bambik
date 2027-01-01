module LawBenchHTML (lawBenchHTML) where

import Prelude hiding (div)

import Data.Profunctor.Row.VariantToVariant as OneOf
import Effect (Effect)
import LawBench (bench, runBench)
import PUI (acknowledged, focusArrayField, closed, PUI)
import PUI.Web (Web, cl, dragged, each, inCase, inCaseAt, onClickedXY, onContextMenuXY, onHoveredXY, provided, providedAt, staticText, text, textAt)
import PUI.Web.HTML (confirmed, body, button, div, dl, dlAt, dt, li, ol, olAt, table, tbody, tbodyAt, td, tr, ul, ulAt, filePicked, group, inPlaceInput, indeterminateLinearProgress, input, output, option, progress, rangeInput, select, selectOptional, selectUnpicked, textArea, modal)
import QualifiedDo.Semigroupoid as Semigroupoid
import PUI.Web.SVG (circle, g, polyline, rect, staticCircle, staticRect, svg, translated, translatedAt)

lawBenchHTML :: Effect Unit
lawBenchHTML = do
  body (staticText "Leaf-law bench · HTML" # closed)
  runBench
    [ bench "input" "}{" texts (input @"Name" "text")
    , bench "group" "}{" grouped (group @"Customer" (input @"Name" "text"))
    , bench "textArea" "}{" texts (textArea @"Name")
    , bench "rangeInput" "}{" quantities (rangeInput @"Amount")
    , bench "progress" "}{" fractions (progress fractionOf)
    , bench "indeterminateLinearProgress" "]{" runs indeterminateLinearProgress
    , bench "select" "}{" chosen (select @"Pick" options)
    , bench "selectUnpicked" "}{" picks (selectUnpicked @"Pick" @"chosen" options)
    , bench "selectOptional" "}{" picks (selectOptional @"Pick" @"chosen" @"unchosen" options)
    , bench "text" "}{" titled (text titleOf)
    , bench "textAt" "}{" titled (textAt @"title")
    , bench "each" "}{" units (each [ "a", "b" ] staticText)
    , bench "inCase" "}{" gated (inCase @"on" modeOf (input @"Name" "text"))
    , bench "inCaseAt" "}{" gated (inCaseAt @"on" @"mode" (input @"Name" "text"))
    , bench "inCase display" "}{" gated (inCase @"on" modeOf (textAt @"Name"))
    , bench "inCaseAt display" "}{" gated (inCaseAt @"on" @"mode" (textAt @"Name"))
    , bench "provided" "}[" modes (provided @"on" modeOf (button @"Go"))
    , bench "providedAt" "}[" modes (providedAt @"on" @"mode" (button @"Go"))
    , bench "button" "}[" rows (button @"Go")
    , bench "onClickedXY" "}[" units (onClickedXY @"at" @"point" (div (staticText "canvas")))
    , bench "onHoveredXY" "}[" units (onHoveredXY @"at" @"point" (div (staticText "canvas")))
    , bench "onContextMenuXY" "}[" units (onContextMenuXY @"at" @"point" (div (staticText "canvas")))
    , bench "output" "]{" events (output @"event")
    -- the drawing: every shape alone in a drawing of its own
    , bench "circle" "}{" drawn (svg (circle discOf))
    , bench "rect" "}{" drawn (svg (rect boxOf))
    , bench "polyline" "}{" drawn (svg (polyline outlineOf))
    , bench "staticCircle" "}{" units (svg (staticCircle { x: 30.0, y: 20.0, r: 10.0 }))
    , bench "staticRect" "}{" units (svg (staticRect { x: 5.0, y: 6.0, width: 70.0, height: 8.0 }))
    , bench "translated" "}{" drawn (svg (translated spotOf (g (staticCircle { x: 0.0, y: 0.0, r: 10.0 }))))
    , bench "translatedAt" "}{" drawn (svg (translatedAt @"at" (g (staticCircle { x: 0.0, y: 0.0, r: 10.0 }))))
    -- placement: a collection stands where it is written, with no element
    -- of its own — among its siblings, and as a pane's whole content
    , bench "focusArrayField among siblings" "}{" setlists $ Semigroupoid.do
        div (staticText "before")
        div (textAt @"name") # focusArrayField @"name" @"rows"
        div (staticText "after")
    , bench "focusArrayField in a pane" "}{" setlists $ Semigroupoid.do
        div (staticText "before")
        ( div (textAt @"name") # focusArrayField @"name" @"rows" ) # inCaseAt @"on" @"mode"
        div (staticText "after")
    , bench "ul" "}{" setlists (ul @"name" rowsOf (li (textAt @"name")))
    , bench "ulAt" "}{" setlists (ulAt @"name" @"rows" (li (textAt @"name")))
    , bench "ol" "}{" setlists (ol @"name" rowsOf (li (textAt @"name")))
    , bench "olAt" "}{" setlists (olAt @"name" @"rows" (li (textAt @"name")))
    , bench "dl" "}{" setlists (dl @"name" rowsOf (dt (textAt @"name")))
    , bench "dlAt" "}{" setlists (dlAt @"name" @"rows" (dt (textAt @"name")))
    , bench "tbody" "}{" setlists (table (tbody @"name" rowsOf (tr (td (textAt @"name")))))
    , bench "tbodyAt" "}{" setlists (table (tbodyAt @"name" @"rows" (tr (td (textAt @"name")))))
    , bench "inCaseAt drawing" "}{" gated (svg (inCaseAt @"on" @"mode" (staticCircle { x: 30.0, y: 20.0, r: 10.0 })))
    , bench "dragged" "][" grabs (svg (dragged @"grabbed" @"by" (translatedAt @"by" (cl "ghost" (g (staticCircle { x: 0.0, y: 0.0, r: 10.0 }))))))
    , bench "filePicked" "}{" units (filePicked @"Photo")
    , bench "inPlaceInput" "}[" texts (inPlaceInput @"entered" @"Name")
    -- the dialogs last: a modal open traps the page's focus, so nothing is typed after them
    , bench "confirmed" "][" decisions (confirmed @"decision" (text nLine))
    , bench "modal" "][" decisions (modal @"decision" (text nLine))
    , bench "acknowledged" "][" decisions (modal @"decision" (text nLine) # acknowledged)
    ]
  where
  texts = [ { "Name": "alpha", other: 1 }, { "Name": "beta", other: 2 } ]
  grouped = [ { "Customer": { "Name": "alpha" }, other: 1 }, { "Customer": { "Name": "beta" }, other: 2 } ]
  quantity current = { current, min: 1.0, max: 10.0, step: .discrete 1.0 }
  quantities = [ { "Amount": quantity 3.0, other: 1 }, { "Amount": quantity 7.0, other: 2 } ]
  fractions = [ { fraction: 0.25 }, { fraction: 0.75 } ]
  runs = [ .started {}, .ended {} ]
  options :: PUI Web [ one :: {}, two :: {} ] [ one :: {}, two :: {} ]
  options = OneOf.do
    option @"one"
    option @"two"
  chosen = [ { "Pick": .one {} }, { "Pick": .two {} } ]
  picks = [ { "Pick": .unchosen {} }, { "Pick": .chosen (.one {}) }, { "Pick": .chosen (.two {}) } ] :: Array { "Pick" :: [ chosen :: [ one :: {}, two :: {} ], unchosen :: {} ] }
  titled = [ { title: "first", other: 1 }, { title: "second", other: 2 } ]
  units = [ {}, {} ]
  rowsOf { rows: held } = held
  setlists =
    [ { mode: .on {}, rows: [ { name: "a" }, { name: "b" } ] }
    , { mode: .off {}, rows: [ { name: "c" }, { name: "a" }, { name: "b" } ] }
    , { mode: .on {}, rows: [ { name: "b" }, { name: "c" } ] }
    ]
  gated = [ { mode: .on { n: "shown" }, "Name": "alpha", other: 1 }, { mode: .off {}, "Name": "beta", other: 2 } ]
  modes = [ { mode: .on { n: "shown" } }, { mode: .off {} } ]
  rows = [ { n: 1 }, { n: 2 } ]
  decisions = [ .decision { n: 1 }, .decision { n: 2 } ] :: Array [ decision :: { n :: Int } ]
  nLine { n } = "n = " <> show n
  events = [ .event "hello", .event "world" ]
  fractionOf { fraction } = fraction
  drawn = [ { at: { x: 30.0, y: 20.0 }, size: 10.0, other: 1 }, { at: { x: 60.0, y: 40.0 }, size: 15.0, other: 2 } ]
  discOf { at, size } = { x: at.x, y: at.y, r: size }
  boxOf { at, size } = { x: at.x, y: at.y, width: 2.0 * size, height: size }
  outlineOf { at, size } = [ { x: 0.0, y: 0.0 }, at, { x: at.x + size, y: 0.0 } ]
  spotOf { at } = at
  grabs = [ .grabbed { n: 1 }, .grabbed { n: 2 } ] :: Array [ grabbed :: { n :: Int } ]

modeOf :: forall r1. { mode :: [ on :: { n :: String }, off :: {} ] | r1 } -> [ on :: { n :: String }, off :: {} ]
modeOf { mode } = mode

titleOf :: forall r1. { title :: String | r1 } -> String
titleOf { title } = title
