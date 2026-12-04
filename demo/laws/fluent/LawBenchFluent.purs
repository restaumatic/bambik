module LawBenchFluent (lawBenchFluent) where

import Prelude

import Data.Profunctor.Row.VariantToVariant as VariantToVariant
import Effect (Effect)
import LawBench (bench, benchStep, runBench)
import PUI (acknowledged, closed, PUI)
import PUI.Web (Web, text, staticText)
import PUI.Web.Fluent (confirmed, body, button, dropdown, dropdownOptional, dropdownUnpicked, group, indeterminateLinearProgress, messageBar, option, progressBar, radio, radioGroup, radioGroupOptional, radioGroupUnpicked, ratingDisplay, slider, textField, toggleSwitch, modal)

lawBenchFluent :: Effect Unit
lawBenchFluent = do
  body (staticText "Leaf-law bench · Fluent" # closed)
  runBench
    [ bench "textField" "×→×" texts (textField @"Name")
    , bench "group" "×→×" grouped (group @"Customer" (textField @"Name"))
    , bench "toggleSwitch" "×→×" flags (toggleSwitch @"On")
    , bench "slider" "×→×" quantities (slider @"Amount")
    , bench "ratingDisplay" "×→×" fractions (ratingDisplay fractionOf)
    , bench "progressBar" "×→×" fractions (progressBar fractionOf)
    , bench "indeterminateLinearProgress" "+→×" runs indeterminateLinearProgress
    , bench "dropdown" "×→×" chosen (dropdown @"Pick" dropdownOptions)
    , bench "dropdownUnpicked" "×→×" picks (dropdownUnpicked @"Pick" @"chosen" dropdownOptions)
    , bench "dropdownOptional" "×→×" picks (dropdownOptional @"Pick" @"chosen" @"unchosen" dropdownOptions)
    , bench "radioGroup" "×→×" chosen (radioGroup @"Pick" radioOptions)
    , bench "radioGroupUnpicked" "×→×" picks (radioGroupUnpicked @"Pick" @"chosen" radioOptions)
    , bench "radioGroupOptional" "×→×" picks (radioGroupOptional @"Pick" @"chosen" @"unchosen" radioOptions)
    , bench "button" "×→+" rows (button @"Go")
    , benchStep "messageBar" "+→×" events (messageBar @"event" (const {}))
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
  fractions = [ { fraction: 0.25 }, { fraction: 0.75 } ]
  runs = [ .started {}, .ended {} ]
  dropdownOptions :: PUI Web [ one :: {}, two :: {} ] [ one :: {}, two :: {} ]
  dropdownOptions = VariantToVariant.do
    option @"one"
    option @"two"
  radioOptions :: PUI Web [ one :: {}, two :: {} ] [ one :: {}, two :: {} ]
  radioOptions = VariantToVariant.do
    radio @"one"
    radio @"two"
  chosen = [ { "Pick": .one {} }, { "Pick": .two {} } ]
  picks = [ { "Pick": .unchosen {} }, { "Pick": .chosen (.one {}) }, { "Pick": .chosen (.two {}) } ] :: Array { "Pick" :: [ chosen :: [ one :: {}, two :: {} ], unchosen :: {} ] }
  rows = [ { n: 1 }, { n: 2 } ]
  decisions = [ .decision { n: 1 }, .decision { n: 2 } ] :: Array [ decision :: { n :: Int } ]
  nLine { n } = "n = " <> show n
  events = [ .event "hello", .event "world" ]
