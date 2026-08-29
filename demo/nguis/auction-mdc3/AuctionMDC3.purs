module AuctionMDC3 (auctionMDC3) where

import Prelude ((#), ($), Unit, (<<<))

import AuctionLogic (dollars, noBids, openingBid, raiseTop, topBidText, yourBidText)
import Data.Profunctor.Row.RecordToRecord (feedback)
import Data.Profunctor.Row.RecordToRecord as RecordToRecord
import Effect (Effect)
import PUI (projection, mvu, settled)
import PUI.Web.HTML (body, shown, staticChrome, staticText, text, textAs)
import PUI.Web.MDC3 (bodyMedium, card, elevation5, headlineSmall, sliderLive)
import QualifiedDo.Category as Category

auctionMDC3 :: Effect Unit
auctionMDC3 =
  body $
    elevation5 $
      card $ ( Category.do
          ( bodyMedium $ RecordToRecord.do
              staticChrome "Your current bid: $"
              textAs @"yourBidText" yourBidText )
          ( Category.do
              sliderLive @"Your bid ($)" {} # settled raiseTop
              ( headlineSmall $ RecordToRecord.do
                  staticChrome "Highest bid so far: $"
                  textAs @"topBidText" topBidText ) ) # feedback noBids
      ) # mvu openingBid
