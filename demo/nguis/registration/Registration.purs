module Registration (Attempt, Registration, attempted, blankRegistration, confirmationFeedback, emailFeedback, emailRefused, nameFeedback, register, ticketsFeedback) where

import Prelude (const, not, otherwise, pure, (&&), (<), (<#>), (==))

import Data.Array (elem, snoc)
import Data.Int (fromString)
import Data.Maybe (Maybe(..))
import Data.String (Pattern(..), contains, split, toLower, trim)
import Data.Variant (match, on)
import Effect.Aff (Aff)
import Registration.Desk (admit)
import Type.Proxy (Proxy(..))

type Registration =
  { "Confirm email" :: String
  , "Email" :: String
  , "Full name" :: String
  , "Tickets" :: String
  , attempt :: Attempt
  , refused :: Array String
  }

type Attempt = [ made :: {}, none :: {} ]

blankRegistration :: Registration
blankRegistration = { "Full name": "", "Email": "", "Confirm email": "", "Tickets": "", attempt: .none {}, refused: [] }

nameFeedback :: Registration -> [ "Enter your full name" :: {}, fine :: {} ]
nameFeedback form
  | blank form."Full name" && attemptMade form = ."Enter your full name" {}
  | otherwise = .fine {}

emailFeedback
  :: Registration
  -> [ "Enter a valid email address" :: {}, "Enter your email" :: {}, "This address is already registered" :: {}, fine :: {} ]
emailFeedback form
  | blank form."Email" = if attemptMade form then ."Enter your email" {} else .fine {}
  | not (wellFormed form."Email") = ."Enter a valid email address" {}
  | address form `elem` form.refused = ."This address is already registered" {}
  | otherwise = .fine {}

confirmationFeedback :: Registration -> [ "Repeat your email" :: {}, "The two addresses differ" :: {}, fine :: {} ]
confirmationFeedback form
  | blank form."Confirm email" = if attemptMade form then ."Repeat your email" {} else .fine {}
  | toLower (trim form."Confirm email") == address form = .fine {}
  | otherwise = ."The two addresses differ" {}

ticketsFeedback
  :: Registration
  -> [ "Enter a whole number" :: {}, "Enter the number of tickets" :: {}, "Order at least one ticket" :: {}, fine :: {} ]
ticketsFeedback form
  | blank form."Tickets" = if attemptMade form then ."Enter the number of tickets" {} else .fine {}
  | otherwise = case fromString (trim form."Tickets") of
    Nothing -> ."Enter a whole number" {}
    Just n | n < 1 -> ."Order at least one ticket" {}
    _ -> .fine {}

register :: Registration -> Aff [ "Email already registered" :: { email :: String }, "Form incomplete" :: {}, "Registered" :: {} ]
register form
  | complete form = admit (address form) <#> match
    { admitted: \_ -> ."Registered" {}
    , duplicate: \_ -> ."Email already registered" { email: address form }
    }
  | otherwise = pure (."Form incomplete" {})

attempted :: { event :: {}, model :: Registration } -> Registration
attempted { model } = model { attempt = .made {} }

emailRefused :: { event :: { email :: String }, model :: Registration } -> Registration
emailRefused { event: { email }, model } = model { refused = snoc model.refused email }

complete :: Registration -> Boolean
complete form =
  let checked = form { attempt = .made {} }
  in fine (nameFeedback checked) && fine (emailFeedback checked) && fine (confirmationFeedback checked) && fine (ticketsFeedback checked)

fine :: forall v. [ fine :: {} | v ] -> Boolean
fine = on (Proxy @"fine") (const true) (const false)

attemptMade :: Registration -> Boolean
attemptMade { attempt } = match { made: const true, none: const false } attempt

address :: Registration -> String
address form = toLower (trim form."Email")

blank :: String -> Boolean
blank s = trim s == ""

wellFormed :: String -> Boolean
wellFormed email = case split (Pattern "@") (trim email) of
  [ user, domain ] -> not (blank user) && contains (Pattern ".") domain
  _ -> false
