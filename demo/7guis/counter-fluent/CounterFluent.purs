module CounterFluent (counterFluent) where

import Prelude ((#), ($), Unit, show, (<<<))

import CounterLogic (freshCount, increment)
import Effect (Effect)
import PUI (applied, mvu, projection)
import PUI.Web.Fluent (button, card, title3)
import PUI.Web.HTML (body, textAs)
import QualifiedDo.Category as Category

counterFluent :: Effect Unit
counterFluent =
  body $
    card $ ( Category.do
        title3 (textAs @"formattedCount" (\(r :: { count :: Int }) -> show r.count))
        button @"Count" {} # applied increment
    ) # mvu freshCount
