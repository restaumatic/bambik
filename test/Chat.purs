-- | The laws of `PUI.Chat`'s session, checked on `PUI Chat` itself: a
-- | document needs no page, so what the smoke harness does for `PUI Web`
-- | in a browser runs here under `spago test`. Three applications
-- | written as a view is, a form, a shelf and a ledger, are mounted and
-- | taken through a script of `present` and `perform`; each assertion
-- | names its law (`PUI.Chat`'s header).
-- |
-- | - **outlined**: the outline of the form and of the shelf, line by
-- |   line: fixed copy, offers by role and label, a pane, a question, the
-- |   statuses and one item of a collection, none of it read off a state.
-- | - **code order is document order**, **current**: the form's first
-- |   narration, line by line, and a second reading equal to the first.
-- | - **the editors**: a `textbox` takes its text, a `checkbox` turns
-- |   over, a `radiogroup` takes one of its options and nothing else.
-- | - **availability**: an unknown ref, an offer in a detached pane, a
-- |   button while its run is out, an offer outside an open question and
-- |   a value a `radiogroup` does not list are refused, and none is
-- |   listed.
-- | - **settled**: `perform`'s continuation waits for the run it started,
-- |   a button's and an edit's with consequences alike, and runs at once
-- |   when a question opens.
-- | - **said once**: a status is in the next reading and no later one.
-- | - **the question**: its cancel consumes the case, its decision
-- |   re-emits it.
-- | - **collections**: items stand in key order, an offer's ref travels
-- |   with its item when the order changes, and a leaver's is refused.
module Test.Chat (run) where

import Prelude

import Data.Array (reverse, takeEnd, (!!))
import Data.Either (Either(..))
import Data.Maybe (fromMaybe)
import Data.Profunctor.Row.RecordToVariant as AnyOf
import Data.Profunctor.Row.VariantToRecord as EachOf
import Data.Profunctor.Row.VariantToVariant as OneOf
import Data.String (Pattern(..), joinWith, split)
import Data.Time.Duration (Milliseconds(..))
import Data.Variant (match)
import Effect (Effect)
import Effect.Aff (Aff, delay, launchAff_, makeAff, nonCanceler)
import Effect.Class (liftEffect)
import Effect.Exception (throw)
import Effect.Ref as Ref
import PUI (actedAt, action, capture, closed, edits, looped, stepped, with)
import PUI.Chat (Session, body, button, checkbox, confirmed, heading, item, list, paragraph, providedAt, radio, radiogroup, staticText, status, status', text, textAt, textbox, working)
import QualifiedDo.Semigroupoid as Semigroupoid

assertEqual :: forall a. Eq a => Show a => String -> a -> a -> Aff Unit
assertEqual law expected actual = liftEffect $
  unless (expected == actual) $ throw $ "chat: " <> law <> "\n  expected: " <> show expected <> "\n  actual:   " <> show actual

perform :: Session -> String -> String -> Aff String
perform session ref value = makeAff \settled -> do
  session.perform { ref, value } (settled <<< Right <<< match { performed: \_ -> "performed", refused: \_ -> "refused" })
  pure nonCanceler

narration :: Session -> Aff String
narration session = liftEffect $ _.narration <$> session.present

listed :: Session -> Aff (Array String)
listed session = liftEffect $ map _.ref <<< _.interactions <$> session.present

type Order =
  { "Name" :: String
  , "Urgent" :: Boolean
  , "Size" :: [ "Small" :: {}, "Large" :: {} ]
  , stage :: [ draft :: {}, sent :: {} ]
  , sends :: Int
  }

blankOrder :: Order
blankOrder = { "Name": "", "Urgent": false, "Size": ."Small" {}, stage: .draft {}, sends: 0 }

orderLine :: Order -> String
orderLine order = order."Name" <> (if order."Urgent" then "!" else "") <> ", " <> match { "Small": \_ -> "small", "Large": \_ -> "large" } order."Size" <> ", sent " <> show order.sends

discardLine :: Order -> String
discardLine order = "The order for " <> order."Name" <> " will be discarded."

sentLine :: Order -> String
sentLine order = "Sent for " <> order."Name"

type Done = [ "Sent" :: Order, "Start over" :: Order ]

send :: Order -> Aff Done
send order = do
  delay (Milliseconds 50.0)
  pure $ ."Sent" order { sends = order.sends + 1, stage = .sent {} }

startOver :: Order -> Aff Done
startOver _ = pure $ ."Start over" blankOrder

form :: Effect Session
form =
  body $ Semigroupoid.do
    heading $ staticText "Order"
    textbox @"Name"
    checkbox @"Urgent"
    radiogroup @"Size" $ OneOf.do
      radio @"Small"
      radio @"Large"
    paragraph $ text orderLine
    ( Semigroupoid.do
      AnyOf.do
        button @"Send" # providedAt @"draft" @"stage"
        button @"Start over"
      confirmed @"Start over" $ paragraph $ text discardLine
      OneOf.do
        working # action @"Send" send
        working # action @"Start over" startOver
      EachOf.do
        status' @"Sent" sentLine
        status @"Start over" ) # stepped
  # looped # with blankOrder # closed

type Shelf = { books :: Array { id :: Int, title :: String, "Read" :: Boolean } }

fullShelf :: Shelf
fullShelf = { books: [ { id: 1, title: "Emma", "Read": false }, { id: 2, title: "Ulysses", "Read": false } ] }

turnAround :: Shelf -> Aff [ "Turned" :: Shelf ]
turnAround books = pure $ ."Turned" books { books = reverse books.books }

shelveFirst :: Shelf -> Aff [ "Turned" :: Shelf ]
shelveFirst books = pure $ ."Turned" books { books = [ { id: 1, title: "Emma", "Read": true } ] }

shelf :: Effect Session
shelf =
  body $ Semigroupoid.do
    list $
      ( item $ Semigroupoid.do
        checkbox @"Read"
        textAt @"title" ) # actedAt @"id" @"books"
    ( Semigroupoid.do
      AnyOf.do
        button @"Turn around"
        button @"Keep the first"
      OneOf.do
        working # action @"Turn around" turnAround
        working # action @"Keep the first" shelveFirst
      capture @"Turned" ) # stepped
  # looped # with fullShelf # closed

type Ledger = { "Entry" :: String, entries :: String }

blankLedger :: Ledger
blankLedger = { "Entry": "", entries: "" }

enter :: Ledger -> Aff [ "Entered" :: Ledger ]
enter book = do
  delay (Milliseconds 50.0)
  pure $ ."Entered" book { "Entry" = "", entries = book.entries <> book."Entry" <> "; " }

ledger :: Effect Session
ledger =
  body $ Semigroupoid.do
    paragraph $ textAt @"entries"
    ( Semigroupoid.do
      textbox @"Entry" # edits @"Entry edited"
      working # action @"Entry edited" enter
      capture @"Entered" ) # stepped
  # looped # with blankLedger # closed

run :: Effect Unit
run = launchAff_ do
  do
    session <- liftEffect form
    let
      opening = joinWith "\n"
        [ "# Order"
        , "[e1] textbox \"Name\": \"\""
        , "[e2] checkbox \"Urgent\": unchecked"
        , "[e3] radiogroup \"Size\": Small (one of Small, Large)"
        , ", small, sent 0"
        , "[e4] button \"Send\""
        , "[e5] button \"Start over\""
        ]
    assertEqual "outlined: what the build made, before any feed"
      ( joinWith "\n"
          [ "# Order"
          , "textbox \"Name\""
          , "checkbox \"Urgent\""
          , "radiogroup \"Size\": one of Small, Large"
          , "…"
          , "at times:"
          , "  button \"Send\""
          , "button \"Start over\""
          , "question:"
          , "  …"
          , "  button \"Cancel\""
          , "  button \"Start over\""
          , "status \"Sent\""
          , "status \"Start over\""
          ]
      )
      session.outline
    narration session >>= assertEqual "code order is document order" opening
    narration session >>= assertEqual "current: reading feeds nothing and emits nothing" opening
    listed session >>= assertEqual "availability: every attached, fed offer is listed" [ "e1", "e2", "e3", "e4", "e5" ]

    perform session "e1" "Ada" >>= assertEqual "textbox: performed" "performed"
    _ <- perform session "e2" ""
    _ <- perform session "e3" "Large"
    edited <- narration session
    perform session "e3" "Huge" >>= assertEqual "availability: a value a radiogroup does not list is refused" "refused"
    narration session >>= assertEqual "radiogroup: what is no option of it changes nothing" edited
    assertEqual "the editors: the text taken, the checkbox turned over, the option picked"
      ( joinWith "\n"
          [ "# Order"
          , "[e1] textbox \"Name\": \"Ada\""
          , "[e2] checkbox \"Urgent\": checked"
          , "[e3] radiogroup \"Size\": Large (one of Small, Large)"
          , "Ada!, large, sent 0"
          , "[e4] button \"Send\""
          , "[e5] button \"Start over\""
          ]
      )
      edited

    perform session "e9" "" >>= assertEqual "availability: an unknown ref is refused" "refused"

    observed <- liftEffect $ Ref.new { continued: true, listed: [] }
    makeAff \settled -> do
      continuedRef <- Ref.new false
      session.perform { ref: "e4", value: "" } \_ -> Ref.write true continuedRef *> settled (Right unit)
      continued <- Ref.read continuedRef
      during <- session.present
      Ref.write { continued, listed: map _.ref during.interactions } observed
      pure nonCanceler
    liftEffect (Ref.read observed) >>= assertEqual "settled, availability: while its run is out `perform` has not continued and the button is not listed"
      { continued: false, listed: [ "e1", "e2", "e3", "e5" ] }
    sent <- liftEffect session.present
    assertEqual "settled: the reading after `perform` is the one its run left" "Ada!, large, sent 1" (orderLine' sent.narration)
    assertEqual "said once: the status is in the next reading" [ "Sent for Ada" ] sent.statuses
    liftEffect session.present >>= \again -> assertEqual "said once: and in no later one" [] again.statuses
    listed session >>= assertEqual "availability: an offer in a detached pane is not listed" [ "e1", "e2", "e3", "e5" ]
    perform session "e4" "" >>= assertEqual "availability: and is refused" "refused"

    perform session "e5" "" >>= assertEqual "settled: `perform` continues when a question opens" "performed"
    asked <- liftEffect session.present
    assertEqual "the question: its content and its two offers stand set apart"
      [ "> The order for Ada will be discarded.", "> [e6] button \"Cancel\"", "> [e7] button \"Start over\"" ]
      (lastLines 3 asked.narration)
    assertEqual "availability: only an open question's offers are listed" [ "e6", "e7" ] (map _.ref asked.interactions)
    perform session "e1" "Bob" >>= assertEqual "availability: an offer outside it is refused" "refused"
    _ <- perform session "e6" ""
    cancelled <- liftEffect session.present
    assertEqual "the question: a cancel consumes the case" { line: "Ada!, large, sent 1", statuses: [] } { line: orderLine' cancelled.narration, statuses: cancelled.statuses }
    listed session >>= assertEqual "the question: closed, the document's offers are available again" [ "e1", "e2", "e3", "e5" ]
    _ <- perform session "e5" ""
    _ <- perform session "e7" ""
    decided <- liftEffect session.present
    assertEqual "the question: its decision re-emits the case" { narration: opening, statuses: [ "Start over" ] } { narration: decided.narration, statuses: decided.statuses }

  do
    session <- liftEffect shelf
    assertEqual "outlined: one item of a collection stands for all, and takes no ref"
      ( joinWith "\n"
          [ "each:"
          , "  - checkbox \"Read\" …"
          , "button \"Turn around\""
          , "button \"Keep the first\""
          ]
      )
      session.outline
    narration session >>= assertEqual "collections: items stand in key order"
      ( joinWith "\n"
          [ "- [e3] checkbox \"Read\": unchecked Emma"
          , "- [e4] checkbox \"Read\": unchecked Ulysses"
          , "[e1] button \"Turn around\""
          , "[e2] button \"Keep the first\""
          ]
      )
    _ <- perform session "e4" ""
    _ <- perform session "e1" ""
    narration session >>= assertEqual "collections: an offer's ref travels with its item"
      ( joinWith "\n"
          [ "- [e4] checkbox \"Read\": checked Ulysses"
          , "- [e3] checkbox \"Read\": unchecked Emma"
          , "[e1] button \"Turn around\""
          , "[e2] button \"Keep the first\""
          ]
      )
    _ <- perform session "e2" ""
    narration session >>= assertEqual "collections: a leaver's lines leave the document, a stayer is fed"
      ( joinWith "\n"
          [ "- [e3] checkbox \"Read\": checked Emma"
          , "[e1] button \"Turn around\""
          , "[e2] button \"Keep the first\""
          ]
      )
    perform session "e4" "" >>= assertEqual "collections: a leaver's offer is refused" "refused"

  do
    session <- liftEffect ledger
    observed <- liftEffect $ Ref.new true
    makeAff \settled -> do
      continuedRef <- Ref.new false
      session.perform { ref: "e1", value: "rent" } \_ -> Ref.write true continuedRef *> settled (Right unit)
      Ref.read continuedRef >>= flip Ref.write observed
      pure nonCanceler
    liftEffect (Ref.read observed) >>= assertEqual "settled: while the run an edit started is out, `perform` has not continued" false
    narration session >>= assertEqual "settled: the reading after an edit with consequences is the one its run left"
      "rent; \n[e1] textbox \"Entry\": \"\""
  where
  orderLine' = fromMaybe "" <<< (_ !! 4) <<< split (Pattern "\n")
  lastLines n = takeEnd n <<< split (Pattern "\n")
