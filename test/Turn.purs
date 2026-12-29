-- | The laws of `PUI.Chat`'s turn, checked with no LLM: `turn`
-- | is run on a mounted application against a script of replies, and
-- | each assertion names its law.
-- |
-- | - **the opening**: what is answered before the person has spoken
-- |   is said and not kept.
-- | - **words end the turn**: an answer in words alone is said, joins
-- |   the conversation, and nothing more is asked.
-- | - **moves in order**: an answer's calls are made in the order
-- |   given; each that changed the document joins the conversation as
-- |   done, after the words beside them, and the next request carries
-- |   the document they left and nothing tried.
-- | - **a refusal stops the answer**: the calls after a refused one are
-- |   not made, and the refusal joins the conversation.
-- | - **in vain**: an answer whose calls changed nothing is asked again
-- |   on the same document with what each call came to, its words
-- |   unsaid, and after three such answers the turn stops and says why.
-- | - **a mismatch is asked again**: an answer stopped by schema
-- |   enforcement is put again as it was.
-- | - **the conversation only grows**: every request's conversation
-- |   begins with the one before it.
-- | - **heard, not said**: words that `say` answers were cut off join
-- |   the conversation as far as they were heard, marked so; cut off
-- |   before a word, they join it with none.
-- | - **a cut ends the turn**: the moves beside words cut off are made
-- |   and kept, and nothing more is asked.
-- | - **unsaid, not lost**: the reports that words cut off were to
-- |   tell, the ones they answered and the ones their moves led to,
-- |   join the conversation as unsaid.
-- | - **cut off, not confirmed**: while the App's last words stand cut
-- |   off, before the first of them too, a move on an open
-- |   confirmation is refused untried, and made once words of the App
-- |   have been heard through.
-- | - **reported**: a turn the application reports in is asked with
-- |   the report, its words said and kept; with no report waiting it
-- |   asks nothing.
module Test.Turn (run) where

import Prelude

import Data.Array (all, drop, length, mapWithIndex, take, takeEnd, uncons, zip, (!!))
import Data.Either (Either(..))
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Time.Duration (Milliseconds(..))
import Data.Profunctor.Row.RecordToVariant as AnyOf
import Data.Profunctor.Row.VariantToRecord as EachOf
import Data.Profunctor.Row.VariantToVariant as OneOf
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Aff (Aff, delay, launchAff_, makeAff, nonCanceler)
import Effect.Class (liftEffect)
import Effect.Exception (throw)
import Effect.Ref as Ref
import PUI (action, closed, looped, stepped, with)
import PUI.Chat (Driver, Reply, Request, Session, asks, chat, confirmed, offers, reports, says, turn, working)
import PUI.Chat.Call (waits)
import QualifiedDo.Semigroupoid as Semigroupoid

assertEqual :: forall a. Eq a => Show a => String -> a -> a -> Aff Unit
assertEqual law expected actual = liftEffect $
  unless (expected == actual) $ throw $ "turn: " <> law <> "\n  expected: " <> show expected <> "\n  actual:   " <> show actual

type Order = { "Name" :: String, sends :: Int }

orderLine :: Order -> String
orderLine order = "For " <> order."Name" <> ", sent " <> show order.sends

sentLine :: Order -> String
sentLine order = "Sent for " <> order."Name"

send :: Order -> Aff [ "Sent" :: Order ]
send order = do
  delay (Milliseconds 20.0)
  pure $ ."Sent" order { sends = order.sends + 1 }

form :: Effect Session
form =
  chat $ Semigroupoid.do
    asks @"Name"
    says orderLine
    ( Semigroupoid.do
      offers @"Send"
      working # action @"Send" send
      reports @"Sent" sentLine ) # stepped
  # looped # with { "Name": "", sends: 0 } # closed

partingLine :: Order -> String
partingLine order = "This sends it for " <> order."Name" <> "."

nudgedLine :: Order -> String
nudgedLine order = "Nobody answered about " <> order."Name"

type Done = [ "Sent" :: Order, "Nudged" :: Order ]

dispatch :: Order -> Aff Done
dispatch order = pure $ ."Sent" order { sends = order.sends + 1 }

nudge :: Order -> Aff Done
nudge order = pure $ ."Nudged" order

-- the same order behind a confirmation, with a move of the driver's
counter :: Effect Session
counter =
  chat $ Semigroupoid.do
    says orderLine
    ( Semigroupoid.do
      AnyOf.do
        offers @"Send"
        waits @"No answer" { ms: 60000.0 }
      confirmed @"Send" $ says partingLine
      OneOf.do
        working # action @"Send" dispatch
        working # action @"No answer" nudge
      EachOf.do
        reports @"Sent" sentLine
        reports @"Nudged" nudgedLine ) # stepped
  # looped # with { "Name": "Anna", sends: 0 } # closed

words :: String -> Reply Unit
words said = { words: said, calls: [], stopped: "end_turn", content: unit }

calls :: String -> Array { ref :: String, value :: String } -> Reply Unit
calls said made = { words: said, calls: mapWithIndex (\nth { ref, value } -> { id: "c" <> show nth, ref, value }) made, stopped: "tool_use", content: unit }

type Desk = { driver :: Driver Unit, requests :: Effect (Array (Request Unit)), said :: Effect (Array String), cutting :: String -> Effect Unit }

-- a session answered from a script, one answer a request, the person never
-- heard and hearing all that is said to them, but for the next words after
-- `cutting`, heard only so far
scripted :: Array (Reply Unit) -> Aff Desk
scripted = scriptedOn form

scriptedOn :: Effect Session -> Array (Reply Unit) -> Aff Desk
scriptedOn mounting script = liftEffect do
  session <- mounting
  left <- Ref.new script
  requests <- Ref.new []
  said <- Ref.new []
  cut <- Ref.new Nothing
  let
    ask request = liftEffect do
      Ref.modify_ (_ <> [ request ]) requests
      Ref.read left <#> uncons >>= case _ of
        Nothing -> throw "turn: asked beyond the script"
        Just { head, tail } -> Ref.write tail left $> head
    say text = liftEffect do
      Ref.modify_ (_ <> [ text ]) said
      Ref.read cut <* Ref.write Nothing cut <#> fromMaybe text
  pure { driver: { session, ask, channel: { hears: \_ -> pure unit, say } }, requests: Ref.read requests, said: Ref.read said, cutting: \heard -> Ref.write (Just heard) cut }

run :: Effect Unit
run = launchAff_ do
  do
    desk <- scripted [ words "Welcome.", words "Hello." ]
    opened <- turn desk.driver [] (.opened {})
    _ <- turn desk.driver opened (.said "hi")
    liftEffect desk.said >>= assertEqual "the opening: it is said" [ "Welcome.", "Hello." ]
    liftEffect desk.requests <#> map _.conversation >>= assertEqual "the opening: it is not kept" [ [], [ "User: hi" ] ]

  do
    desk <- scripted [ words "Which name?", words "Thanks." ]
    first <- turn desk.driver [] (.said "an order please")
    _ <- turn desk.driver first (.said "Anna")
    liftEffect desk.requests <#> map _.conversation >>= assertEqual "words end the turn: one request a turn, the words kept"
      [ [ "User: an order please" ], [ "User: an order please", "App: Which name?", "User: Anna" ] ]

  do
    desk <- scripted [ calls "On it." [ { ref: "e1", value: "Anna" }, { ref: "e2", value: "" } ], words "Sent." ]
    _ <- turn desk.driver [] (.said "send one for Anna")
    requests <- liftEffect desk.requests
    assertEqual "moves in order: the conversation"
      [ [ "User: send one for Anna" ]
      , [ "User: send one for Anna"
        , "App: On it."
        , "(App made this move, and it is done: asks \"Name\": \"\", giving \"Anna\". Before it the document read: [e1] asks \"Name\": \"\" / For , sent 0)"
        , "(App made this move, and it is done: offers \"Send\". Before it the document read: For Anna, sent 0)"
        ]
      ]
      (map _.conversation requests)
    assertEqual "moves in order: the documents"
      [ blank, "(Sent for Anna)\n[e1] asks \"Name\": \"Anna\"\nFor Anna, sent 1\n[e2] offers \"Send\"" ]
      (map _.document requests)
    assertEqual "moves in order: nothing tried" [ 0, 0 ] (map (length <<< _.tried) requests)
    liftEffect desk.said >>= assertEqual "moves in order: the words beside moves are said" [ "On it.", "Sent." ]

  do
    desk <- scripted [ calls "" [ { ref: "e1", value: "Bo" }, { ref: "e9", value: "" }, { ref: "e2", value: "" } ], words "Done." ]
    _ <- turn desk.driver [] (.said "for Bo")
    requests <- liftEffect desk.requests
    assertEqual "a refusal stops the answer: the conversation"
      [ [ "User: for Bo", "(App made this move, and it is done: asks \"Name\": \"\", giving \"Bo\". Before it the document read: [e1] asks \"Name\": \"\" / For , sent 0)", "(Refused: e9. No move e9 is available now.)" ] ]
      (map _.conversation (drop 1 requests))
    assertEqual "a refusal stops the answer: the call after it is not made" [ "[e1] asks \"Name\": \"Bo\"\nFor Bo, sent 0\n[e2] offers \"Send\"" ] (map _.document (drop 1 requests))

  do
    desk <- scripted [ calls "Trying." [ { ref: "e1", value: "" } ], calls "Again." [ { ref: "e9", value: "" }, { ref: "e2", value: "" } ], calls "Again." [ { ref: "e9", value: "" } ] ]
    left <- turn desk.driver [] (.said "hm")
    requests <- liftEffect desk.requests
    assertEqual "in vain: asked again on the same document" [ blank, blank, blank ] (map _.document requests)
    assertEqual "in vain: with what each call came to"
      [ []
      , [ [ unchanged ] ]
      , [ [ unchanged ], [ { id: "c0", failed: true, result: "No move e9 is available now." }, { id: "c1", failed: true, result: "Not tried: an earlier move was refused." } ] ]
      ]
      (map (map _.results <<< _.tried) requests)
    liftEffect desk.said >>= assertEqual "in vain: the words are unsaid, and the turn says why it stops" [ "(stopped: No move e9 is available now.)" ]
    again <- scripted [ words "Yes." ]
    _ <- turn again.driver left (.said "still there?")
    liftEffect again.requests <#> map _.conversation >>= assertEqual "in vain: nothing of it is kept" [ [ "User: hm", "User: still there?" ] ]

  do
    desk <- scripted [ (words "") { stopped = "schema_enforcement_failed" }, words "Hello." ]
    _ <- turn desk.driver [] (.said "hi")
    requests <- liftEffect desk.requests
    assertEqual "a mismatch is asked again: as it was" [ [ "User: hi" ], [ "User: hi" ] ] (map _.conversation requests)
    liftEffect desk.said >>= assertEqual "a mismatch is asked again: only the answer is said" [ "Hello." ]

  do
    desk <- scripted
      [ calls "On it." [ { ref: "e1", value: "Anna" } ]
      , calls "" [ { ref: "e9", value: "" } ]
      , words "Named."
      , calls "" [ { ref: "e2", value: "" } ]
      , words "Sent."
      ]
    first <- turn desk.driver [] (.said "for Anna")
    _ <- turn desk.driver first (.said "send it")
    conversations <- liftEffect desk.requests <#> map _.conversation
    assertEqual "the conversation only grows: every request's begins with the one before it" true
      (all (\(Tuple earlier later) -> take (length earlier) later == earlier) (zip conversations (drop 1 conversations)))
    assertEqual "the conversation only grows: five requests" 5 (length conversations)

  do
    desk <- scripted [ words "Which name shall I put on the order?", words "Sorry?" ]
    liftEffect $ desk.cutting "Which name"
    first <- turn desk.driver [] (.said "an order")
    liftEffect $ desk.cutting ""
    second <- turn desk.driver first (.said "Anna")
    after <- scripted [ words "Go on." ]
    _ <- turn after.driver second (.said "hello?")
    liftEffect desk.said >>= assertEqual "heard, not said: the whole words are given to say" [ "Which name shall I put on the order?", "Sorry?" ]
    liftEffect desk.requests <#> map _.conversation >>= assertEqual "heard, not said: kept as far as heard"
      [ [ "User: an order" ], [ "User: an order", "App (cut off by the user, who heard only this much): Which name", "User: Anna" ] ]
    liftEffect after.requests <#> map (takeEnd 3 <<< _.conversation) >>= assertEqual "heard, not said: cut off before a word, kept with none"
      [ [ "User: Anna", "App (cut off by the user before a word was heard)", "User: hello?" ] ]

  do
    desk <- scripted [ calls "On it, sending one for Anna now." [ { ref: "e1", value: "Anna" }, { ref: "e2", value: "" } ] ]
    liftEffect $ desk.cutting "On it,"
    left <- turn desk.driver [] (.said "send one for Anna")
    liftEffect desk.requests <#> length >>= assertEqual "a cut ends the turn: nothing more is asked" 1
    after <- scripted [ words "It is sent." ]
    _ <- turn after.driver left (.said "wait")
    liftEffect after.requests <#> map _.conversation >>= assertEqual "a cut ends the turn: the moves beside the words are made and kept"
      [ [ "User: send one for Anna"
        , "App (cut off by the user, who heard only this much): On it,"
        , "(App made this move, and it is done: asks \"Name\": \"\", giving \"Anna\". Before it the document read: [e1] asks \"Name\": \"\" / For , sent 0)"
        , "(App made this move, and it is done: offers \"Send\". Before it the document read: For Anna, sent 0)"
        , "(The application reported this, and the user has not heard it: Sent for Anna)"
        , "User: wait"
        ]
      ]

  do
    desk <- scriptedOn counter
      [ calls "" [ { ref: "e1", value: "" } ]
      , words "This sends it for Anna. Shall I?"
      , calls "" [ { ref: "e4", value: "" } ]
      , words "This sends it for Anna. Shall I go ahead?"
      , calls "" [ { ref: "e4", value: "" } ]
      , words "Sent."
      ]
    liftEffect $ desk.cutting "This sends"
    first <- turn desk.driver [] (.said "send it")
    second <- turn desk.driver first (.said "yes")
    requests <- liftEffect desk.requests
    assertEqual "cut off, not confirmed: the confirmation is open, its words cut off"
      [ open, open ] (map _.document (take 2 (drop 1 requests)))
    assertEqual "cut off, not confirmed: the call is refused untried, and asked again with why"
      [ [], [ [ { id: "c0", failed: true, result: unheard } ] ] ] (map (map _.results <<< _.tried) (take 2 (drop 2 requests)))
    assertEqual "cut off, not confirmed: the document is as it was" open (fromMaybe "" (map _.document (requests !! 3)))

    none <- scriptedOn counter [ calls "" [ { ref: "e1", value: "" } ], words "This sends it for Anna. Shall I?", calls "" [ { ref: "e4", value: "" } ], words "Shall I send it for Anna?" ]
    liftEffect $ none.cutting ""
    unheardFirst <- turn none.driver [] (.said "send it")
    _ <- turn none.driver unheardFirst (.said "yes")
    liftEffect none.requests <#> map (map _.results <<< _.tried) <#> takeEnd 1 >>= assertEqual "cut off, not confirmed: cut off before the first word too"
      [ [ [ { id: "c0", failed: true, result: unheard } ] ] ]
    _ <- turn desk.driver second (.said "yes")
    liftEffect desk.requests <#> map _.document >>= \documents ->
      assertEqual "cut off, not confirmed: heard through, the same call is made" (Just "(Sent for Anna)\nFor Anna, sent 1\n[e1] offers \"Send\"\nwaits \"No answer\"") (documents !! 5)
    liftEffect desk.requests <#> map _.conversation >>= \conversations ->
      assertEqual "cut off, not confirmed: the conversation keeps what was heard, and nothing of the refused call"
        (Just
          [ "User: send it"
          , "(App made this move, and it is done: offers \"Send\". Before it the document read: [e1] offers \"Send\")"
          , "App (cut off by the user, who heard only this much): This sends"
          , "User: yes"
          , "App: This sends it for Anna. Shall I go ahead?"
          , "User: yes"
          ])
        (conversations !! 4)

  do
    desk <- scriptedOn counter [ calls "" [ { ref: "e1", value: "" } ], words "Shall I?", calls "Sending it now." [ { ref: "e4", value: "" } ] ]
    first <- turn desk.driver [] (.said "send it")
    liftEffect $ desk.cutting "Sending"
    second <- turn desk.driver first (.said "yes")
    after <- scriptedOn counter [ words "It is sent." ]
    _ <- turn after.driver second (.said "is it done?")
    liftEffect after.requests <#> map (takeEnd 4 <<< _.conversation) >>= assertEqual "unsaid, not lost: the report a move beside cut-off words led to"
      [ [ "App (cut off by the user, who heard only this much): Sending"
        , "(App made this move, and it is done: > offers \"Send\")"
        , "(The application reported this, and the user has not heard it: Sent for Anna)"
        , "User: is it done?"
        ]
      ]

    told <- scriptedOn counter [ words "Nobody answered. Are you there?" ]
    watched <- liftEffect told.driver.session.watched
    makeAff \done -> told.driver.session.befall (fromMaybe "" (map _.ref (watched !! 0))) (\_ -> done (Right unit)) $> nonCanceler
    liftEffect $ told.cutting "Nobody"
    cut <- turn told.driver [] (.reported {})
    next <- scriptedOn counter [ words "Yes?" ]
    _ <- turn next.driver cut (.said "what?")
    liftEffect next.requests <#> map _.conversation >>= assertEqual "unsaid, not lost: the report cut-off words answered"
      [ [ "App (cut off by the user, who heard only this much): Nobody"
        , "(The application reported this, and the user has not heard it: Nobody answered about Anna)"
        , "User: what?"
        ]
      ]

  do
    desk <- scriptedOn counter [ words "Are you still there?" ]
    idle <- turn desk.driver [] (.reported {})
    liftEffect desk.requests <#> length >>= assertEqual "reported: with no report waiting nothing is asked" 0
    watched <- liftEffect desk.driver.session.watched
    makeAff \done -> desk.driver.session.befall (fromMaybe "" (map _.ref (watched !! 0))) (\_ -> done (Right unit)) $> nonCanceler
    told <- turn desk.driver idle (.reported {})
    liftEffect desk.requests <#> map _.document >>= assertEqual "reported: asked with the report"
      [ "(Nobody answered about Anna)\nFor Anna, sent 0\n[e1] offers \"Send\"\nwaits \"No answer\"" ]
    liftEffect desk.said >>= assertEqual "reported: its words are said" [ "Are you still there?" ]
    again <- scriptedOn counter [ words "Yes?" ]
    _ <- turn again.driver told (.said "yes")
    liftEffect again.requests <#> map _.conversation >>= assertEqual "reported: and kept" [ [ "App: Are you still there?", "User: yes" ] ]
  where
  open = "For Anna, sent 0\noffers \"Send\" (unavailable)\nwaits \"No answer\"\n> This sends it for Anna.\n> [e3] offers \"Cancel\"\n> [e4] offers \"Send\""
  unheard = "The user cut in before they had heard you out, so they have not agreed to this: put the confirmation to them again and wait for their reply."
  blank = "[e1] asks \"Name\": \"\"\nFor , sent 0\n[e2] offers \"Send\""
  unchanged = { id: "c0", failed: false, result: "Done, and the document is as it was." }
