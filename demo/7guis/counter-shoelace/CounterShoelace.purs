module CounterShoelace (counterShoelace) where

import Prelude ((#), ($), Unit, show, (<<<))

import CounterLogic (freshCount, increment)
import Effect (Effect)
import PUI (applied, mvu, projection)
import PUI.Web.HTML (body, h4, textAs)
import PUI.Web.Shoelace (button, card)
import QualifiedDo.Category as Category

counterShoelace :: Effect Unit
counterShoelace =
  body $
    card $ ( Category.do
        h4 (textAs @"formattedCount" (\(r :: { count :: Int }) -> show r.count))
        button @"Count" {} # applied increment
    ) # mvu freshCount
