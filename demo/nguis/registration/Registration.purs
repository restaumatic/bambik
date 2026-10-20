module Registration (Attempt, Registration, Validated, attempted, blankRegistration, checked, emailRefused, register) where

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
  { "Confirm email" :: Validated ( "Repeat your email" :: {}, "The two addresses differ" :: {} )
  , "Email" :: Validated ( "Enter a valid email address" :: {}, "Enter your email" :: {}, "This address is already registered" :: {} )
  , "Full name" :: Validated ( "Enter your full name" :: {} )
  , "Tickets" :: Validated ( "Enter a whole number" :: {}, "Enter the number of tickets" :: {}, "Order at least one ticket" :: {} )
  , attempt :: Attempt
  , refused :: Array String
  }

type Validated faults = { value :: String, feedback :: [ sound :: {} | faults ] }

type Attempt = [ made :: {}, none :: {} ]

blankRegistration :: Registration
blankRegistration =
  { "Full name": unchecked
  , "Email": unchecked
  , "Confirm email": unchecked
  , "Tickets": unchecked
  , attempt: .none {}
  , refused: []
  }

unchecked :: forall faults. Validated faults
unchecked = { value: "", feedback: .sound {} }

checked :: Registration -> Registration
checked form = form
  { "Full name" = verdict form."Full name" fullName
  , "Email" = verdict form."Email" email
  , "Confirm email" = verdict form."Confirm email" confirmation
  , "Tickets" = verdict form."Tickets" tickets
  }
  where
  fullName v
    | blank v && attemptMade form = ."Enter your full name" {}
    | otherwise = .sound {}
  email v
    | blank v = if attemptMade form then ."Enter your email" {} else .sound {}
    | not (wellFormed v) = ."Enter a valid email address" {}
    | address form `elem` form.refused = ."This address is already registered" {}
    | otherwise = .sound {}
  confirmation v
    | blank v = if attemptMade form then ."Repeat your email" {} else .sound {}
    | toLower (trim v) == address form = .sound {}
    | otherwise = ."The two addresses differ" {}
  tickets v
    | blank v = if attemptMade form then ."Enter the number of tickets" {} else .sound {}
    | otherwise = case fromString (trim v) of
      Nothing -> ."Enter a whole number" {}
      Just n | n < 1 -> ."Order at least one ticket" {}
      _ -> .sound {}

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
  let c = checked form { attempt = .made {} }
  in sound c."Full name".feedback && sound c."Email".feedback && sound c."Confirm email".feedback && sound c."Tickets".feedback

verdict :: forall faults. Validated faults -> (String -> [ sound :: {} | faults ]) -> Validated faults
verdict field rule = field { feedback = rule field.value }

sound :: forall faults. [ sound :: {} | faults ] -> Boolean
sound = on (Proxy @"sound") (const true) (const false)

attemptMade :: Registration -> Boolean
attemptMade { attempt } = match { made: const true, none: const false } attempt

address :: Registration -> String
address form = toLower (trim form."Email".value)

blank :: String -> Boolean
blank s = trim s == ""

wellFormed :: String -> Boolean
wellFormed email = case split (Pattern "@") (trim email) of
  [ user, domain ] -> not (blank user) && contains (Pattern ".") domain
  _ -> false
