module Parcel.MDC2 (parcel) where

import Prelude (Unit, (#), ($))

import Effect (Effect)
import Parcel (draftParcel, parcelLine)
import PUI (closed, looped, PUI, with)
import PUI.Web (Web, text)
import PUI.Web.MDC2 (body, body1, filledTextField, group)
import QualifiedDo.Semigroupoid as Semigroupoid

parcel :: Effect Unit
parcel =
  body $ Semigroupoid.do
    filledTextField @"Recipient"
    group @"Address" addressForm
    body1 $ text parcelLine
  # looped # with draftParcel # closed

addressForm
  :: PUI Web { "City" :: String, "Street" :: String } { "City" :: String, "Street" :: String }
addressForm = Semigroupoid.do
  filledTextField @"Street"
  filledTextField @"City"
