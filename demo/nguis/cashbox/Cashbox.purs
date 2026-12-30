module Cashbox (Till, balanceLine, moved, openedBalance, payCourier, payoutLine, refundLine, refundStandard, takeDeposit) where

import Prelude (negate, pure, ($), (+), (<>), show)

import Effect.Aff (Aff)

import Data.Maybe (fromMaybe)
import Data.String (Pattern(..), stripSuffix)

type Till = { balance :: Number }

openedBalance :: Number
openedBalance = 200.0

balanceLine :: Till -> String
balanceLine { balance } = "Till balance: €" <> euros balance

refundLine :: Till -> String
refundLine _ = "Hand €" <> euros standardRefund <> " back to the customer."

payoutLine :: Till -> String
payoutLine _ = "Hand €" <> euros courierFee <> " to the courier."

type Done = [ "Cash moved" :: Number ]

refundStandard :: Till -> Aff Done
refundStandard _ = pure $ ."Cash moved" (-standardRefund)

payCourier :: Till -> Aff Done
payCourier _ = pure $ ."Cash moved" (-courierFee)

takeDeposit :: Till -> Aff Done
takeDeposit _ = pure $ ."Cash moved" customerDeposit

moved :: Number -> Number -> Number
moved by balance = balance + by

standardRefund :: Number
standardRefund = 25.0

courierFee :: Number
courierFee = 10.0

customerDeposit :: Number
customerDeposit = 50.0

euros :: Number -> String
euros n = let s = show n in fromMaybe s (stripSuffix (Pattern ".0") s)
