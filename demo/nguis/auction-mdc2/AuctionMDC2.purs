module AuctionMDC2 (auctionMDC2) where

import Prelude ((#), ($), Unit, (<<<))

import AuctionLogic (dollars, noBids, openingBid, raiseTop, topBidText, yourBidText)
import Data.Profunctor.Row.RecordToRecord (feedback)
import Data.Profunctor.Row.RecordToRecord as RecordToRecord
import Effect (Effect)
import PUI (mvu, projection, settled)
import PUI.Web.HTML (body, shown, staticChrome, staticText, text, textAs)
import PUI.Web.MDC2 (body2, card, elevation20, headline6, sliderLive)
import QualifiedDo.Category as Category

auctionMDC2 :: Effect Unit
auctionMDC2 =
  body $
    elevation20 $
      card $ ( Category.do
          ( body2 $ Category.do
              staticText "Your current bid: $"
              textAs @"yourBidText" yourBidText )
          ( Category.do
              sliderLive @"Your bid ($)" {} # settled raiseTop
              ( headline6 $ Category.do
                  staticText "Highest bid so far: $"
                  textAs @"topBidText" topBidText ) ) # feedback noBids
      ) # mvu openingBid
