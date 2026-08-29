module CounterHTML (counterHTML) where

import Prelude ((#), ($), Unit, identity, show, (<<<))

import CounterLogic (freshCount, increment)
import Effect (Effect)
import PUI (applied, mvu, toCase, projection)
import PUI.Web.HTML (body, button, div, h4, staticText, textAs)
import QualifiedDo.Category as Category

counterHTML :: Effect Unit
counterHTML =
  body $ div $ ( Category.do
      h4 (textAs @"formattedCount" (\(r :: { count :: Int }) -> show r.count))
      button (staticText "Count") # toCase @"increment" identity # applied increment
  ) # mvu freshCount
