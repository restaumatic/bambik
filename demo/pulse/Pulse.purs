module Pulse (focusCounter, focusForm, focusLoad, focusLoadKnot, focusNow, focusOrReady, sentinelLoad) where

import Prelude (Unit, (#), ($), (>>>))

import Counter (countLine, freshCount, increment)
import Data.Profunctor.Row.VariantToRecord as VariantToRecord
import Effect (Effect)
import HereAndNow (whenLine)
import PUI (actedAt, captured, closed, fold, introduced, landed, load, looped, stepped, with)
import PUI.Web (pageReady, sentinel, text, textAt, timeZone, timestamped, windowFocused)
import PUI.Web.HTML (button, h2, indeterminateLinearProgress, input, li, mounted, output, p, ul)
import PulseModel (blankName, glancePeriod, greetLine, nextPage, pageLine, visit, visitLine)
import QualifiedDo.Semigroupoid as Semigroupoid

focusNow :: Effect Unit
focusNow =
  mounted $ windowFocused >>> Semigroupoid.do
    ( p $ text whenLine ) # timeZone @"zone" # timestamped @"time" glancePeriod
  # closed

focusOrReady :: Effect Unit
focusOrReady =
  mounted $ VariantToRecord.do
    pageReady
    windowFocused
  >>> Semigroupoid.do
    ( p $ text whenLine ) # timeZone @"zone" # timestamped @"time" glancePeriod
  # closed

focusCounter :: Effect Unit
focusCounter = mounted $ windowFocused >>> counter
  where
  counter = Semigroupoid.do
      h2 $ text countLine
      ( Semigroupoid.do
        button @"Count"
        fold @"Count" increment ) # stepped
    # looped # with freshCount # closed

focusLoad :: Effect Unit
focusLoad =
  mounted $ VariantToRecord.do
    pageReady
    windowFocused
  >>> Semigroupoid.do
    ( Semigroupoid.do
      indeterminateLinearProgress # load visit
      output @"Visited" captured ) # landed
    p $ text visitLine
  # closed

focusLoadKnot :: Effect Unit
focusLoadKnot =
  mounted $ VariantToRecord.do
    pageReady
    windowFocused
  >>> Semigroupoid.do
    ( Semigroupoid.do
      indeterminateLinearProgress # load visit
      output @"Visited" captured ) # landed
    ( Semigroupoid.do
      p $ text visitLine
      input @"Note" "text" ) # looped
  # closed

sentinelLoad :: Effect Unit
sentinelLoad =
  mounted $ sentinel >>> Semigroupoid.do
    ( Semigroupoid.do
      indeterminateLinearProgress # load nextPage
      output @"Page fetched" captured ) # landed
    h2 $ text pageLine
    ul $ ( li $ textAt @"title" ) # actedAt @"title" @"rows"
  # closed

focusForm :: Effect Unit
focusForm =
  mounted $ VariantToRecord.do
    pageReady
    windowFocused
  >>> Semigroupoid.do
    input @"Name" "text" # introduced @"Name" blankName
    p $ text greetLine
  # closed
