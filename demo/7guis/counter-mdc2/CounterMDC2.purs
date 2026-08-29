module CounterMDC2 (counterMDC2) where

import Prelude ((#), ($), Unit, show, (<<<))

import CounterLogic (freshCount, increment)
import Effect (Effect)
import PUI (applied, mvu)
import PUI.Web.HTML (body, textAs)
import PUI.Web.MDC2 (button, card, elevation20, headline4)
import QualifiedDo.Category as Category

counterMDC2 :: Effect Unit
counterMDC2 =
  body $
    elevation20 $
      card $ ( Category.do
          headline4 (textAs @"formattedCount" (\(r :: { count :: Int }) -> show r.count))
          button @"Count" {} # applied increment
      ) # mvu freshCount
