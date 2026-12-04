module LawBenchShoelace (lawBenchShoelace) where

import Prelude

import Data.Profunctor.Row.VariantToVariant as VariantToVariant
import Effect (Effect)
import LawBench (bench, benchStep, runBench)
import PUI (acknowledged, closed, PUI)
import PUI.Web (Web, text, staticText)
import PUI.Web.Shoelace (confirmed, body, button, group, indeterminateLinearProgress, option, progressBar, rating, select, selectOptional, selectUnpicked, sliderLive, textArea, textField, toast, toggleSwitch, modal)

lawBenchShoelace :: Effect Unit
lawBenchShoelace = do
  body (staticText "Leaf-law bench · Shoelace" # closed)
  runBench
    [ bench "textField" "×→×" texts (textField @"Name")
    , bench "group" "×→×" grouped (group @"Customer" (textField @"Name"))
    , bench "textArea" "×→×" texts (textArea @"Name" { rows: 2 })
    , bench "toggleSwitch" "×→×" flags (toggleSwitch @"On")
    , bench "sliderLive" "×→×" quantities (sliderLive @"Amount")
    , bench "rating" "×→×" ratings (rating @"Stars")
    , bench "progressBar" "×→×" fractions (progressBar fractionOf)
    , bench "indeterminateLinearProgress" "+→×" runs indeterminateLinearProgress
    , bench "select" "×→×" chosen (select @"Pick" options)
    , bench "selectUnpicked" "×→×" picks (selectUnpicked @"Pick" @"chosen" options)
    , bench "selectOptional" "×→×" picks (selectOptional @"Pick" @"chosen" @"unchosen" options)
    , bench "button" "×→+" rows (button @"Go")
    , benchStep "toast" "+→×" events (toast @"event" (const {}))
    -- the dialogs last: a modal open traps the page's focus, so nothing is typed after them
    , bench "confirmed" "+→+" decisions (confirmed @"decision" (text nLine))
    , bench "modal" "+→+" decisions (modal @"decision" (text nLine))
    , bench "acknowledged" "+→+" decisions (modal @"decision" (text nLine) # acknowledged)
    ]
  where
  fractionOf { fraction } = fraction
  texts = [ { "Name": "alpha", other: 1 }, { "Name": "beta", other: 2 } ]
  grouped = [ { "Customer": { "Name": "alpha" }, other: 1 }, { "Customer": { "Name": "beta" }, other: 2 } ]
  flags = [ { "On": true, other: 1 }, { "On": false, other: 2 } ]
  quantity current = { current, min: 1.0, max: 10.0, step: .discrete 1.0 }
  quantities = [ { "Amount": quantity 3.0, other: 1 }, { "Amount": quantity 7.0, other: 2 } ]
  ratings = [ { "Stars": { current: 2.0, max: 5 }, other: 1 }, { "Stars": { current: 4.0, max: 5 }, other: 2 } ]
  fractions = [ { fraction: 0.25 }, { fraction: 0.75 } ]
  runs = [ .started {}, .ended {} ]
  options :: PUI Web [ one :: {}, two :: {} ] [ one :: {}, two :: {} ]
  options = VariantToVariant.do
    option @"one"
    option @"two"
  chosen = [ { "Pick": .one {} }, { "Pick": .two {} } ]
  picks = [ { "Pick": .unchosen {} }, { "Pick": .chosen (.one {}) }, { "Pick": .chosen (.two {}) } ] :: Array { "Pick" :: [ chosen :: [ one :: {}, two :: {} ], unchosen :: {} ] }
  rows = [ { n: 1 }, { n: 2 } ]
  decisions = [ .decision { n: 1 }, .decision { n: 2 } ] :: Array [ decision :: { n :: Int } ]
  nLine { n } = "n = " <> show n
  events = [ .event "hello", .event "world" ]
