-- | The laws of `PUI.Chat`'s session, checked on `PUI Chat` itself: a
-- | document needs no browser, so they run under `spago test`. Seven
-- | applications written as a view is, a form, a shelf, a ledger, a
-- | fitter, a jotter, a party and a notebook, are mounted and
-- | taken through a script of `present` and `perform`; each assertion
-- | names its law (`PUI.Chat`'s header).
-- |
-- | - **outlined**: the outline of the form and of the shelf, line by
-- |   line: a topic, moves by word and label, a pane, a confirmation,
-- |   the reports and one item of a collection, none of it read off a
-- |   state.
-- | - **code order is document order**, **current**: the form's first
-- |   narration, line by line, and a second reading equal to the first.
-- | - **the answers**: `asks` takes its text, `asksWhether` yes or no,
-- |   `asksWhich` one of its options and nothing else.
-- | - **availability**: an unknown ref, a move in a detached pane, an
-- |   `offers` while its run is out, a move outside an open confirmation
-- |   and a value outside a move's options are refused, and none is
-- |   listed.
-- | - **settled**: `perform`'s continuation waits for the run it started,
-- |   an `offers`' and an edit's with consequences alike (`asks` and
-- |   `asksWhich` both), and runs at
-- |   once when a confirmation opens.
-- | - **said once**: a report is in the next reading and no later one.
-- | - **the confirmation**: its cancel consumes the case, its decision
-- |   re-emits it.
-- | - **collections**: items stand in key order, a move's ref travels
-- |   with its item when the order changes, and a leaver's is refused.
-- | - **asked about**: what `asksAbout` holds stands under its title in
-- |   the outline and the narration, and an answer inside it lands in
-- |   its field.
-- | - **laid out**: a list given up front (`PUI.each`) stands where it
-- |   is written, one line per element, whatever the row.
-- | - **collections, the other three members**: an item that emits
-- |   (`atArrayField`) is listed with its move, its case carries it and a
-- |   leaver's move goes with it; an item fed as a case (`focusItemCase`,
-- |   `toArrayCase`) stands by its key in the order the keys first
-- |   came, and the accumulated array reaches the line after it.
-- | - **the driver's moves**: a call's `waits` and `loses`
-- |   (`PUI.Chat.Call`) stand in the outline and the narration by word
-- |   and label, with no ref, and are no interactions; `perform`
-- |   refuses their refs and `befall` the LLM's; `watched` lists them,
-- |   with what each watches for, exactly while they are attached, an
-- |   open confirmation or not; `befall` makes one and continues when
-- |   the session has settled.
-- | - **woken**: what `wakes` was given runs once for each report
-- |   written.
-- | - **confirming**: a reading says a confirmation is open exactly
-- |   while one is.
module Test.Chat (run) where

import Prelude

import Data.Array (filter, length, reverse, takeEnd, (!!))
import Data.Either (Either(..))
import Data.Maybe (fromMaybe)
import Data.Profunctor.Row.RecordToVariant as AnyOf
import Data.Profunctor.Row.VariantToRecord as EachOf
import Data.Profunctor.Row.VariantToVariant as OneOf
import Data.String (Pattern(..), joinWith, split)
import Data.String as String
import Data.Time.Duration (Milliseconds(..))
import Data.Variant (match)
import Effect (Effect)
import Effect.Aff (Aff, delay, launchAff_, makeAff, nonCanceler)
import Effect.Class (liftEffect)
import Effect.Exception (throw)
import Effect.Ref as Ref
import PUI (toArrayCase, focusArrayField, action, capture, closed, focusItemCase, each, edits, atArrayField, introduced, looped, providedAt, PUI, stepped, with)
import PUI.Chat (Chat, Session, asks, asksAbout, asksWhether, asksWhich, chat, confirmed, offers, option, reports, says, saysAt, topic, working)
import PUI.Chat.Call (loses, waits)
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

startOverLine :: Order -> String
startOverLine _ = "A blank order"

type Done = [ "Sent" :: Order, "Start over" :: Order ]

send :: Order -> Aff Done
send order = do
  delay (Milliseconds 50.0)
  pure $ ."Sent" order { sends = order.sends + 1, stage = .sent {} }

startOver :: Order -> Aff Done
startOver _ = pure $ ."Start over" blankOrder

wordLine :: String -> PUI Chat {} {}
wordLine word = says \_ -> "word: " <> word

jotter :: Effect Session
jotter =
  chat $ Semigroupoid.do
    asks @"Words"
    each [ "tea", "milk" ] wordLine
    says \_ -> "end"
  # looped # with { "Words": "" } # closed

form :: Effect Session
form =
  chat $ Semigroupoid.do
    topic "Order"
    asks @"Name"
    asksWhether @"Urgent"
    asksWhich @"Size" $ OneOf.do
      option @"Small"
      option @"Large"
    says orderLine
    ( Semigroupoid.do
      AnyOf.do
        offers @"Send" # providedAt @"draft" @"stage"
        offers @"Start over"
      confirmed @"Start over" $ says discardLine
      OneOf.do
        working # action @"Send" send
        working # action @"Start over" startOver
      EachOf.do
        reports @"Sent" sentLine
        reports @"Start over" startOverLine ) # stepped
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
  chat $ Semigroupoid.do
    ( Semigroupoid.do
      asksWhether @"Read"
      saysAt @"title" ) # focusArrayField @"id" @"books"
    ( Semigroupoid.do
      AnyOf.do
        offers @"Turn around"
        offers @"Keep the first"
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
  chat $ Semigroupoid.do
    saysAt @"entries"
    ( Semigroupoid.do
      asks @"Entry" # edits @"Entry edited"
      working # action @"Entry edited" enter
      capture @"Entered" ) # stepped
  # looped # with blankLedger # closed

type Fitting = { "Size" :: [ "Small" :: {}, "Large" :: {} ], fittings :: Int }

fittingLine :: Fitting -> String
fittingLine fitting = "fitted " <> show fitting.fittings

fit :: Fitting -> Aff [ "Fitted" :: Fitting ]
fit fitting = do
  delay (Milliseconds 50.0)
  pure $ ."Fitted" fitting { fittings = fitting.fittings + 1 }

fitter :: Effect Session
fitter =
  chat $ Semigroupoid.do
    says fittingLine
    ( Semigroupoid.do
      ( asksWhich @"Size" $ OneOf.do
        option @"Small"
        option @"Large" ) # edits @"Size edited"
      working # action @"Size edited" fit
      capture @"Fitted" ) # stepped
  # looped # with { "Size": ."Small" {}, fittings: 0 } # closed

type Card = { "Person" :: { "Name" :: String, "Adult" :: Boolean }, "Note" :: String }

blankCard :: Card
blankCard = { "Person": { "Name": "", "Adult": false }, "Note": "" }

cardLine :: Card -> String
cardLine { "Person": person, "Note": note } = person."Name" <> (if person."Adult" then ", adult" else ", minor") <> "; " <> note

card :: Effect Session
card =
  chat $ Semigroupoid.do
    asksAbout @"Person" $ Semigroupoid.do
      asks @"Name"
      asksWhether @"Adult"
    asks @"Note"
    says cardLine
  # looped # with blankCard # closed

type Party = { guests :: Array { id :: Int, name :: String } }

twoGuests :: Party
twoGuests = { guests: [ { id: 1, name: "Ada" }, { id: 2, name: "Bo" } ] }

uninvite :: { guest :: { id :: Int, name :: String }, guests :: Array { id :: Int, name :: String } } -> Aff [ "Party changed" :: Party ]
uninvite { guest, guests } = pure $ ."Party changed" { guests: filter (\g -> g.id /= guest.id) guests }

party :: Effect Session
party =
  chat $ Semigroupoid.do
    ( Semigroupoid.do
      ( Semigroupoid.do
        saysAt @"name"
        offers @"Uninvite" ) # atArrayField @"id" @"guests" @"guest"
      working # action @"Uninvite" uninvite
      capture @"Party changed" ) # stepped
  # looped # with twoGuests # closed

type Note = { word :: String, letters :: Int }

blankWord :: {} -> String
blankWord _ = ""

noted :: { "Word" :: String } -> Aff [ "Noted" :: Note ]
noted { "Word": word } = pure $ ."Noted" { word, letters: String.length word }

lettersLine :: Note -> String
lettersLine note = note.word <> " has " <> show note.letters

countLine :: { notes :: Array Note } -> String
countLine { notes } = show (length notes) <> " noted"

notebook :: Effect Session
notebook =
  chat $ Semigroupoid.do
    asks @"Word" # introduced @"Word" blankWord
    offers @"Note it"
    working # action @"Note it" noted
    saysAt @"word" # focusItemCase @"word" @"Noted"
    says lettersLine # toArrayCase @"word" @"Noted" @"notes"
    says countLine
  # closed

type Line = { stage :: [ open :: {}, over :: {} ], nudges :: Int }

lineLine :: Line -> String
lineLine line = match { open: \_ -> "Open", over: \_ -> "Over" } line.stage <> ", asked " <> show line.nudges <> " times"

partingLine :: Line -> String
partingLine _ = "The line will be closed."

nudgedLine :: Line -> String
nudgedLine line = "Nobody answered, " <> show line.nudges <> " times"

type Closing = [ "Nudged" :: Line, "Closed" :: Line ]

nudge :: Line -> Aff Closing
nudge line = do
  delay (Milliseconds 50.0)
  pure $ ."Nudged" line { nudges = line.nudges + 1 }

close :: Line -> Aff Closing
close line = pure $ ."Closed" line { stage = .over {} }

hotline :: Effect Session
hotline =
  chat $ Semigroupoid.do
    says lineLine
    ( Semigroupoid.do
      AnyOf.do
        offers @"Hang up"
        waits @"No answer" { ms: 20000.0 } # providedAt @"open" @"stage"
        loses @"Caller gone"
      confirmed @"Hang up" $ says partingLine
      OneOf.do
        working # action @"Hang up" close
        working # action @"No answer" nudge
        working # action @"Caller gone" close
      EachOf.do
        reports @"Nudged" nudgedLine
        capture @"Closed" ) # stepped
  # looped # with { stage: .open {}, nudges: 0 } # closed

befall :: Session -> String -> Aff String
befall session ref = makeAff \settled -> do
  session.befall ref (settled <<< Right <<< match { performed: \_ -> "performed", refused: \_ -> "refused" })
  pure nonCanceler

watched :: Session -> Aff (Array String)
watched session = liftEffect $ session.watched <#> map \{ ref, label, for } ->
  ref <> " " <> label <> ": " <> match { silence: \{ ms } -> "silence of " <> show ms, leaving: \_ -> "leaving" } for

run :: Effect Unit
run = launchAff_ do
  do
    session <- liftEffect hotline
    assertEqual "the driver's moves: the outline names them by word and label"
      ( joinWith "\n"
          [ "…"
          , "offers \"Hang up\""
          , "at times:"
          , "  waits \"No answer\""
          , "loses \"Caller gone\""
          , "confirms:"
          , "  …"
          , "  offers \"Cancel\""
          , "  offers \"Hang up\""
          , "reports \"Nudged\""
          ]
      )
      session.outline
    narration session >>= assertEqual "the driver's moves: the narration names them with no ref"
      "Open, asked 0 times\n[e1] offers \"Hang up\"\nwaits \"No answer\"\nloses \"Caller gone\""
    listed session >>= assertEqual "the driver's moves: they are no interactions" [ "e1" ]
    watched session >>= assertEqual "the driver's moves: watched, with what each watches for"
      [ "e2 No answer: silence of 20000.0", "e3 Caller gone: leaving" ]
    perform session "e2" "" >>= assertEqual "the driver's moves: `perform` refuses one" "refused"
    befall session "e1" >>= assertEqual "the driver's moves: `befall` refuses a move of the LLM's" "refused"
    befall session "e9" >>= assertEqual "the driver's moves: `befall` refuses an unknown ref" "refused"
    narration session >>= assertEqual "the driver's moves: a refusal emits nothing" "Open, asked 0 times\n[e1] offers \"Hang up\"\nwaits \"No answer\"\nloses \"Caller gone\""

    woken <- liftEffect $ Ref.new 0
    liftEffect $ session.wakes (Ref.modify_ (_ + 1) woken)
    befall session "e2" >>= assertEqual "the driver's moves: `befall` makes one" "performed"
    liftEffect (Ref.read woken) >>= assertEqual "woken: once for the report" 1
    liftEffect session.present >>= \shown -> do
      assertEqual "the driver's moves: `befall` continues on the reading its run left" "Open, asked 1 times" (fromMaybe "" (split (Pattern "\n") shown.narration !! 0))
      assertEqual "the driver's moves: what it led to is reported" [ "Nobody answered, 1 times" ] shown.reports
      assertEqual "confirming: none is open" false shown.confirming

    _ <- perform session "e1" ""
    liftEffect session.present <#> _.confirming >>= assertEqual "confirming: one is open" true
    listed session >>= assertEqual "the driver's moves: an open confirmation keeps the LLM's moves back" [ "e4", "e5" ]
    watched session >>= assertEqual "the driver's moves: and not the driver's"
      [ "e2 No answer: silence of 20000.0", "e3 Caller gone: leaving" ]
    befall session "e2" >>= assertEqual "the driver's moves: one befalls while a confirmation is open" "performed"
    delay (Milliseconds 150.0)
    liftEffect session.present >>= \shown -> do
      assertEqual "the driver's moves: what it led to is reported beside the open confirmation" [ "Nobody answered, 2 times" ] shown.reports
      assertEqual "confirming: it is still open" true shown.confirming
    _ <- perform session "e4" ""
    liftEffect session.present <#> _.confirming >>= assertEqual "confirming: cancelled, none is open" false

    befall session "e3" >>= assertEqual "the driver's moves: the person's leaving befalls" "performed"
    narration session >>= assertEqual "the driver's moves: a detached pane's is absent from the narration"
      "Over, asked 2 times\n[e1] offers \"Hang up\"\nloses \"Caller gone\""
    watched session >>= assertEqual "the driver's moves: and not watched" [ "e3 Caller gone: leaving" ]
    liftEffect (Ref.read woken) >>= assertEqual "woken: not without a report" 2

  do
    session <- liftEffect card
    assertEqual "asked about: the outline sets what it holds under its title"
      ( joinWith "\n"
          [ "asks about \"Person\":"
          , "  asks \"Name\""
          , "  asks \"Adult\": one of yes, no"
          , "asks \"Note\""
          , "…"
          ]
      )
      session.outline
    narration session >>= assertEqual "asked about: and so does the narration"
      ( joinWith "\n"
          [ "asks about \"Person\":"
          , "  [e1] asks \"Name\": \"\""
          , "  [e2] asks \"Adult\": no (one of yes, no)"
          , "[e3] asks \"Note\": \"\""
          , ", minor; "
          ]
      )
    _ <- perform session "e1" "Ada"
    _ <- perform session "e2" "yes"
    _ <- perform session "e3" "tall"
    narration session >>= assertEqual "asked about: an answer inside lands in its field, one outside beside it"
      ( joinWith "\n"
          [ "asks about \"Person\":"
          , "  [e1] asks \"Name\": \"Ada\""
          , "  [e2] asks \"Adult\": yes (one of yes, no)"
          , "[e3] asks \"Note\": \"tall\""
          , "Ada, adult; tall"
          ]
      )

  do
    session <- liftEffect form
    let
      opening = joinWith "\n"
        [ "# Order"
        , "[e1] asks \"Name\": \"\""
        , "[e2] asks \"Urgent\": no (one of yes, no)"
        , "[e3] asks \"Size\": Small (one of Small, Large)"
        , ", small, sent 0"
        , "[e4] offers \"Send\""
        , "[e5] offers \"Start over\""
        ]
    assertEqual "outlined: what the build made, before any feed"
      ( joinWith "\n"
          [ "# Order"
          , "asks \"Name\""
          , "asks \"Urgent\": one of yes, no"
          , "asks \"Size\": one of Small, Large"
          , "…"
          , "at times:"
          , "  offers \"Send\""
          , "offers \"Start over\""
          , "confirms:"
          , "  …"
          , "  offers \"Cancel\""
          , "  offers \"Start over\""
          , "reports \"Sent\""
          , "reports \"Start over\""
          ]
      )
      session.outline
    narration session >>= assertEqual "code order is document order" opening
    narration session >>= assertEqual "current: reading feeds nothing and emits nothing" opening
    listed session >>= assertEqual "availability: every attached, fed move is listed" [ "e1", "e2", "e3", "e4", "e5" ]

    perform session "e1" "Ada" >>= assertEqual "asks: performed" "performed"
    _ <- perform session "e2" "yes"
    _ <- perform session "e3" "Large"
    edited <- narration session
    perform session "e3" "Huge" >>= assertEqual "availability: a value a move does not list is refused" "refused"
    narration session >>= assertEqual "asksWhich: what is no option of it changes nothing" edited
    assertEqual "the answers: the text, the yes and the option taken"
      ( joinWith "\n"
          [ "# Order"
          , "[e1] asks \"Name\": \"Ada\""
          , "[e2] asks \"Urgent\": yes (one of yes, no)"
          , "[e3] asks \"Size\": Large (one of Small, Large)"
          , "Ada!, large, sent 0"
          , "[e4] offers \"Send\""
          , "[e5] offers \"Start over\""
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
    liftEffect (Ref.read observed) >>= assertEqual "settled, availability: while its run is out `perform` has not continued and its move is not listed"
      { continued: false, listed: [ "e1", "e2", "e3", "e5" ] }
    sent <- liftEffect session.present
    assertEqual "settled: the reading after `perform` is the one its run left" "Ada!, large, sent 1" (orderLine' sent.narration)
    assertEqual "said once: the report is in the next reading" [ "Sent for Ada" ] sent.reports
    liftEffect session.present >>= \again -> assertEqual "said once: and in no later one" [] again.reports
    listed session >>= assertEqual "availability: a move in a detached pane is not listed" [ "e1", "e2", "e3", "e5" ]
    perform session "e4" "" >>= assertEqual "availability: and is refused" "refused"

    perform session "e5" "" >>= assertEqual "settled: `perform` continues when a confirmation opens" "performed"
    asked <- liftEffect session.present
    assertEqual "the confirmation: its content and its two moves stand set apart"
      [ "> The order for Ada will be discarded.", "> [e6] offers \"Cancel\"", "> [e7] offers \"Start over\"" ]
      (lastLines 3 asked.narration)
    assertEqual "availability: only an open confirmation's moves are listed" [ "e6", "e7" ] (map _.ref asked.interactions)
    perform session "e1" "Bob" >>= assertEqual "availability: a move outside it is refused" "refused"
    _ <- perform session "e6" ""
    cancelled <- liftEffect session.present
    assertEqual "the confirmation: a cancel consumes the case" { line: "Ada!, large, sent 1", reports: [] } { line: orderLine' cancelled.narration, reports: cancelled.reports }
    listed session >>= assertEqual "the confirmation: closed, the document's moves are available again" [ "e1", "e2", "e3", "e5" ]
    _ <- perform session "e5" ""
    _ <- perform session "e7" ""
    decided <- liftEffect session.present
    assertEqual "the confirmation: its decision re-emits the case" { narration: opening, reports: [ "A blank order" ] } { narration: decided.narration, reports: decided.reports }

  do
    session <- liftEffect shelf
    assertEqual "outlined: one item of a collection stands for all, and takes no ref"
      ( joinWith "\n"
          [ "each:"
          , "  - asks \"Read\": one of yes, no …"
          , "offers \"Turn around\""
          , "offers \"Keep the first\""
          ]
      )
      session.outline
    narration session >>= assertEqual "collections: items stand in key order"
      ( joinWith "\n"
          [ "- [e3] asks \"Read\": no (one of yes, no) Emma"
          , "- [e4] asks \"Read\": no (one of yes, no) Ulysses"
          , "[e1] offers \"Turn around\""
          , "[e2] offers \"Keep the first\""
          ]
      )
    _ <- perform session "e4" "yes"
    _ <- perform session "e1" ""
    narration session >>= assertEqual "collections: a move's ref travels with its item"
      ( joinWith "\n"
          [ "- [e4] asks \"Read\": yes (one of yes, no) Ulysses"
          , "- [e3] asks \"Read\": no (one of yes, no) Emma"
          , "[e1] offers \"Turn around\""
          , "[e2] offers \"Keep the first\""
          ]
      )
    _ <- perform session "e2" ""
    narration session >>= assertEqual "collections: a leaver's lines leave the document, a stayer is fed"
      ( joinWith "\n"
          [ "- [e3] asks \"Read\": yes (one of yes, no) Emma"
          , "[e1] offers \"Turn around\""
          , "[e2] offers \"Keep the first\""
          ]
      )
    perform session "e4" "" >>= assertEqual "collections: a leaver's move is refused" "refused"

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
      "rent; \n[e1] asks \"Entry\": \"\""

  do
    session <- liftEffect fitter
    observed <- liftEffect $ Ref.new true
    atContinuation <- liftEffect $ Ref.new ""
    makeAff \settled -> do
      continuedRef <- Ref.new false
      session.perform { ref: "e1", value: "Large" } \_ -> do
        Ref.write true continuedRef
        session.present >>= \left -> Ref.write left.narration atContinuation
        settled (Right unit)
      Ref.read continuedRef >>= flip Ref.write observed
      pure nonCanceler
    liftEffect (Ref.read observed) >>= assertEqual "settled: while the run a choice started is out, `perform` has not continued" false
    liftEffect (Ref.read atContinuation) >>= assertEqual "settled: the reading `perform` continues on is the one a choice's run left"
      "fitted 1\n[e1] asks \"Size\": Large (one of Small, Large)"

  -- An item that emits (`atArrayField`): its move is listed with it, the
  -- case it emits carries the item beside the row, and a leaver's move
  -- goes with it.
  do
    session <- liftEffect party
    assertEqual "collections/atArray: the outline shows one item, its move with it"
      "each:\n  - … offers \"Uninvite\"" session.outline
    narration session >>= assertEqual "collections/atArray: each item stands with its own move"
      "- Ada [e1] offers \"Uninvite\"\n- Bo [e2] offers \"Uninvite\""
    perform session "e2" "" >>= assertEqual "collections/atArray: an item's move is made" "performed"
    narration session >>= assertEqual "collections/atArray: the case carried the item it came from"
      "- Ada [e1] offers \"Uninvite\""
    perform session "e2" "" >>= assertEqual "collections/atArray: a leaver's move is refused" "refused"

  -- The collections fed one item at a time, in a line an interaction
  -- feeds: `focusItemCase` shows one item per key in the order the keys
  -- first came and passes the case on; `toArrayCase` shows them too
  -- and tells the whole array to the line after it.
  do
    session <- liftEffect notebook
    narration session >>= assertEqual "collections/fed one at a time: nothing stands before an item has come"
      "[e1] asks \"Word\": \"\"\n[e2] offers \"Note it\""
    let note word = perform session "e1" word *> perform session "e2" ""
    _ <- note "tea"
    narration session >>= assertEqual "collections/fed one at a time: an item arrives as its case and stands by its key"
      "[e1] asks \"Word\": \"tea\"\n[e2] offers \"Note it\"\n- tea\n- tea has 3\n1 noted"
    _ <- note "milk"
    _ <- note "tea"
    narration session >>= assertEqual "collections/fed one at a time: one item per key, in the order the keys first came, and the array told whole"
      "[e1] asks \"Word\": \"tea\"\n[e2] offers \"Note it\"\n- tea\n- milk\n- tea has 3\n- milk has 4\n2 noted"
    listed session >>= assertEqual "collections/fed one at a time: the moves above them stay as they were" [ "e1", "e2" ]

  -- A list given up front (`PUI.each`) means in a document what it means
  -- on a page: one line per element, in order, where it is written,
  -- whatever the row.
  do
    session <- liftEffect jotter
    narration session >>= assertEqual "laid out: one line per element, in order, where the list is written"
      "[e1] asks \"Words\": \"\"\nword: tea\nword: milk\nend"
    _ <- perform session "e1" "rice"
    narration session >>= assertEqual "laid out: the list stays as it was laid out when the row changes"
      "[e1] asks \"Words\": \"rice\"\nword: tea\nword: milk\nend"
  where
  orderLine' = fromMaybe "" <<< (_ !! 4) <<< split (Pattern "\n")
  lastLines n = takeEnd n <<< split (Pattern "\n")
