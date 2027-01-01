module LawBenchMDC3 (lawBenchMDC3) where

import Prelude

import Data.Profunctor.Row.VariantToVariant as OneOf
import Effect (Effect)
import PUI (acknowledged, closed, PUI)
import LawBench (bench, runBench)
import PUI.Web (Web, text, staticText, textAt)
import PUI.Web.MDC3 (body, button, button', checkbox, confirmed, debouncedTextField, doubleClickTile, elevatedButton, fab, filledIntegerField, filledNumberField, filledTextArea, filledTextField, filterChip, group, iconButton, iconButton', iconToggle, imageList, imagePane, indeterminateCircularProgress, indeterminateLinearProgress, linearProgress, list, listArray, listArrayCase, listAt, listItem, listItemCase, pickList, pickListAt, listWithin, menuItem, modal, option, outlinedButton, outlinedIntegerField, outlinedNumberField, outlinedTextField, radio, radioButton, radioButtonOptional, radioButtonUnpicked, rangeSlider, rangeSliderLive, segment, segmentedButton, segmentedButtonOptional, segmentedButtonUnpicked, select, select', selectOptional, selectUnpicked, slider, sliderLive, snackbar, tab, tab', tabBar, textButton, tile, toggleSwitch, tonalButton)

lawBenchMDC3 :: Effect Unit
lawBenchMDC3 = do
  body (staticText "Leaf-law bench · MDC3" # closed)
  runBench
    [ bench "filledTextField" "}{" texts (filledTextField @"Name")
    , bench "outlinedTextField" "}{" texts (outlinedTextField @"Name")
    , bench "filledNumberField" "}{" numerals (filledNumberField @"Amount" @"number" @"invalid")
    , bench "outlinedNumberField" "}{" numerals (outlinedNumberField @"Amount" @"number" @"invalid")
    , bench "filledIntegerField" "}{" integers (filledIntegerField @"Amount" @"number" @"invalid")
    , bench "outlinedIntegerField" "}{" integers (outlinedIntegerField @"Amount" @"number" @"invalid")
    , bench "debouncedTextField" "}{" texts (debouncedTextField @"Name" { ms: 200.0 })
    , bench "filledTextArea" "}{" texts (filledTextArea @"Name" { columns: 20, rows: 2 })
    , bench "checkbox" "}{" ticks (checkbox @"Terms" @"accepted" @"declined")
    , bench "toggleSwitch" "}{" flags (toggleSwitch @"On")
    , bench "filterChip" "}{" flags (filterChip @"On")
    , bench "iconToggle" "}{" flags (iconToggle @"On" { onIcon: "star", offIcon: "star_border" })
    , bench "slider" "}{" quantities (slider @"Amount")
    , bench "sliderLive" "}{" quantities (sliderLive @"Amount")
    , bench "rangeSlider" "}{" intervals (rangeSlider @"Window")
    , bench "rangeSliderLive" "}{" intervals (rangeSliderLive @"Window")
    , bench "linearProgress" "}{" fractions (linearProgress fractionOf)
    , bench "imagePane" "}{" images (imagePane identity)
    , bench "group" "}{" grouped (group @"Customer" (filledTextField @"Name"))
    , bench "tabBar" "}{" tabs (tabBar @"Tab" tabOptions)
    , bench "tabBar'" "}{" tabs (tabBar @"Tab" iconTabOptions)
    , bench "select" "}{" chosen (select @"Pick" selectOptions)
    , bench "select'" "}{" ruled (select' @"Pick" { unavailable: ruledOut } selectOptions)
    , bench "radioButton" "}{" chosen (radioButton @"Pick" radioOptions)
    , bench "selectUnpicked" "}{" picks (selectUnpicked @"Pick" @"chosen" selectOptions)
    , bench "selectOptional" "}{" picks (selectOptional @"Pick" @"chosen" @"unchosen" selectOptions)
    , bench "radioButtonUnpicked" "}{" picks (radioButtonUnpicked @"Pick" @"chosen" radioOptions)
    , bench "radioButtonOptional" "}{" picks (radioButtonOptional @"Pick" @"chosen" @"unchosen" radioOptions)
    , bench "segmentedButton" "}{" chosen (segmentedButton @"Pick" segmentOptions)
    , bench "segmentedButtonUnpicked" "}{" picks (segmentedButtonUnpicked @"Pick" @"chosen" segmentOptions)
    , bench "segmentedButtonOptional" "}{" picks (segmentedButtonOptional @"Pick" @"chosen" @"unchosen" segmentOptions)
    , bench "button" "}[" rows (button @"Go")
    , bench "outlinedButton" "}[" rows (outlinedButton @"Go")
    , bench "textButton" "}[" rows (textButton @"Go")
    , bench "elevatedButton" "}[" rows (elevatedButton @"Go")
    , bench "tonalButton" "}[" rows (tonalButton @"Go")
    , bench "fab" "}[" rows (fab @"Go" "add")
    , bench "iconButton" "}[" rows (iconButton @"Go" "add")
    , bench "iconButton'" "}[" rows (iconButton' @"Go" "add" { disabled: const false })
    , bench "button'" "}[" rows (button' @"Go" { icon: "add", disabled: const false })
    , bench "tile" "}[" rows (tile @"Go" (staticText "Go"))
    , bench "doubleClickTile" "}[" rows (doubleClickTile @"Go" (staticText "Go"))
    , bench "menuItem" "}[" rows (menuItem @"Go")
    , bench "list" "}{" lists (list @"id" itemsOf (listItem (textAt @"title")))
    , bench "listAt" "}{" lists (listAt @"id" @"items" (listItem (textAt @"title")))
    , bench "listWithin" "}{" lists (listWithin @"id" @"items" itemsOf (listItem (textAt @"title")))
    , bench "listArray" "}{" arrays (listArray @"id" (listItem (textAt @"title")))
    , bench "listItemCase" "][" arrivals (listItemCase @"id" @"arrived" (listItem (textAt @"title")))
    , bench "listArrayCase" "]{" arrivals (listArrayCase @"id" @"arrived" @"items" (listItem (textAt @"title")))
    , bench "imageList" "}{" lists (imageList @"id" 2 itemsOf (imagePane pictureOf))
    , bench "pickList" "}[" lists (pickList @"picked" @"id" @"item" itemsOf (textAt @"title"))
    , bench "pickListAt" "}[" lists (pickListAt @"picked" @"id" @"items" @"item" (textAt @"title"))
    , bench "snackbar" "]{" events (snackbar @"event")
    , bench "indeterminateLinearProgress" "]{" runs (indeterminateLinearProgress)
    , bench "indeterminateCircularProgress" "]{" runs (indeterminateCircularProgress)
    -- the dialogs last: a modal open traps the page's focus, so nothing is typed after them
    , bench "confirmed" "][" decisions (confirmed @"decision" (text nLine))
    , bench "modal" "][" decisions (modal @"decision" (text nLine))
    , bench "acknowledged" "][" decisions (modal @"decision" (text nLine) # acknowledged)
    ]
  where
  fractionOf { fraction } = fraction
  itemsOf { items } = items
  pictureOf { title } = { src: "", alt: title }
  texts = [ { "Name": "alpha", other: 1 }, { "Name": "beta", other: 2 } ]
  numerals = [ { "Amount": .number 3.0, other: 1 }, { "Amount": .invalid "abc", other: 2 } ]
  integers = [ { "Amount": .number 3, other: 1 }, { "Amount": .invalid "abc", other: 2 } ]
  ticks = [ { "Terms": .accepted {}, other: 1 }, { "Terms": .declined {}, other: 2 } ]
  flags = [ { "On": true, other: 1 }, { "On": false, other: 2 } ]
  quantity current = { current, min: 1.0, max: 10.0, step: .discrete 1.0 }
  quantities = [ { "Amount": quantity 3.0, other: 1 }, { "Amount": quantity 7.0, other: 2 } ]
  interval start end = { start, end, min: 0.0, max: 10.0, step: .discrete 1.0 }
  intervals = [ { "Window": interval 2.0 6.0, other: 1 }, { "Window": interval 3.0 8.0, other: 2 } ]
  tabA = .a {} :: [ a :: {}, b :: {} ]
  tabB = .b {} :: [ a :: {}, b :: {} ]
  tabs = [ { "Tab": tabA, other: 1 }, { "Tab": tabB, other: 2 } ]
  fractions = [ { fraction: 0.25 }, { fraction: 0.75 } ]
  images = [ { src: "a.png", alt: "A" }, { src: "b.png", alt: "B" } ]
  grouped = [ { "Customer": { "Name": "alpha" }, other: 1 }, { "Customer": { "Name": "beta" }, other: 2 } ]
  tabOptions :: PUI Web [ a :: {}, b :: {} ] [ a :: {}, b :: {} ]
  tabOptions = OneOf.do
    tab @"a"
    tab @"b"
  iconTabOptions :: PUI Web [ a :: {}, b :: {} ] [ a :: {}, b :: {} ]
  iconTabOptions = OneOf.do
    tab' @"a" { icon: "star" }
    tab' @"b" { icon: "home" }
  selectOptions :: PUI Web [ one :: {}, two :: {} ] [ one :: {}, two :: {} ]
  selectOptions = OneOf.do
    option @"one"
    option @"two"
  radioOptions :: PUI Web [ one :: {}, two :: {} ] [ one :: {}, two :: {} ]
  radioOptions = OneOf.do
    radio @"one"
    radio @"two"
  segmentOptions :: PUI Web [ one :: {}, two :: {} ] [ one :: {}, two :: {} ]
  segmentOptions = OneOf.do
    segment @"one"
    segment @"two"
  chosen = [ { "Pick": .one {} }, { "Pick": .two {} } ]
  ruled = [ { "Pick": .one {}, out: [ .two {} ] }, { "Pick": .two {}, out: [] } ]
  ruledOut r = r.out
  picks = [ { "Pick": .unchosen {} }, { "Pick": .chosen (.one {}) }, { "Pick": .chosen (.two {}) } ] :: Array { "Pick" :: [ chosen :: [ one :: {}, two :: {} ], unchosen :: {} ] }
  rows = [ { n: 1 }, { n: 2 } ]
  decisions = [ .decision { n: 1 }, .decision { n: 2 } ] :: Array [ decision :: { n :: Int } ]
  nLine { n } = "n = " <> show n
  arrays = [ [ { id: 1, title: "first" }, { id: 2, title: "second" } ], [ { id: 2, title: "second" } ] ]
  arrivals = [ .arrived { id: 1, title: "first" }, .arrived { id: 2, title: "second" } ] :: Array [ arrived :: { id :: Int, title :: String } ]
  lists = [ { items: [ { id: 1, title: "first" }, { id: 2, title: "second" } ] }, { items: [ { id: 2, title: "second" } ] } ]
  events = [ .event "hello", .event "world" ]
  runs = [ .started {}, .ended {} ]
