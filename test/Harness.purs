-- | The laws of `PUI.Chat.Harness`'s turn, checked with no LLM: `turn`
-- | is run on a mounted application against a script of answers, and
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
module Test.Harness (run) where

import Prelude

import Data.Array (all, drop, length, mapWithIndex, take, uncons, zip)
import Data.Maybe (Maybe(..))
import Data.Time.Duration (Milliseconds(..))
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Aff (Aff, delay, launchAff_)
import Effect.Class (liftEffect)
import Effect.Exception (throw)
import Effect.Ref as Ref
import PUI (action, closed, looped, stepped, with)
import PUI.Chat (Session, asks, chat, offers, reports, says, working)
import PUI.Chat.Harness (Answer, Driver, Request, turn)
import QualifiedDo.Semigroupoid as Semigroupoid

assertEqual :: forall a. Eq a => Show a => String -> a -> a -> Aff Unit
assertEqual law expected actual = liftEffect $
  unless (expected == actual) $ throw $ "harness: " <> law <> "\n  expected: " <> show expected <> "\n  actual:   " <> show actual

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

words :: String -> Answer Unit
words said = { words: said, calls: [], stopped: "end_turn", content: unit }

calls :: String -> Array { ref :: String, value :: String } -> Answer Unit
calls said made = { words: said, calls: mapWithIndex (\nth { ref, value } -> { id: "c" <> show nth, ref, value }) made, stopped: "tool_use", content: unit }

type Desk = { driver :: Driver Unit, requests :: Effect (Array (Request Unit)), said :: Effect (Array String) }

-- a session answered from a script, one answer a request
scripted :: Array (Answer Unit) -> Aff Desk
scripted script = liftEffect do
  session <- form
  left <- Ref.new script
  requests <- Ref.new []
  said <- Ref.new []
  let
    ask request = liftEffect do
      Ref.modify_ (_ <> [ request ]) requests
      Ref.read left <#> uncons >>= case _ of
        Nothing -> throw "harness: asked beyond the script"
        Just { head, tail } -> Ref.write tail left $> head
  pure { driver: { session, ask, say: \text -> Ref.modify_ (_ <> [ text ]) said }, requests: Ref.read requests, said: Ref.read said }

run :: Effect Unit
run = launchAff_ do
  do
    desk <- scripted [ words "Welcome.", words "Hello." ]
    opened <- turn desk.driver [] Nothing
    _ <- turn desk.driver opened (Just "hi")
    liftEffect desk.said >>= assertEqual "the opening: it is said" [ "Welcome.", "Hello." ]
    liftEffect desk.requests <#> map _.conversation >>= assertEqual "the opening: it is not kept" [ [], [ "User: hi" ] ]

  do
    desk <- scripted [ words "Which name?", words "Thanks." ]
    first <- turn desk.driver [] (Just "an order please")
    _ <- turn desk.driver first (Just "Anna")
    liftEffect desk.requests <#> map _.conversation >>= assertEqual "words end the turn: one request a turn, the words kept"
      [ [ "User: an order please" ], [ "User: an order please", "App: Which name?", "User: Anna" ] ]

  do
    desk <- scripted [ calls "On it." [ { ref: "e1", value: "Anna" }, { ref: "e2", value: "" } ], words "Sent." ]
    _ <- turn desk.driver [] (Just "send one for Anna")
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
    _ <- turn desk.driver [] (Just "for Bo")
    requests <- liftEffect desk.requests
    assertEqual "a refusal stops the answer: the conversation"
      [ [ "User: for Bo", "(App made this move, and it is done: asks \"Name\": \"\", giving \"Bo\". Before it the document read: [e1] asks \"Name\": \"\" / For , sent 0)", "(Refused: e9. No move e9 is available now.)" ] ]
      (map _.conversation (drop 1 requests))
    assertEqual "a refusal stops the answer: the call after it is not made" [ "[e1] asks \"Name\": \"Bo\"\nFor Bo, sent 0\n[e2] offers \"Send\"" ] (map _.document (drop 1 requests))

  do
    desk <- scripted [ calls "Trying." [ { ref: "e1", value: "" } ], calls "Again." [ { ref: "e9", value: "" }, { ref: "e2", value: "" } ], calls "Again." [ { ref: "e9", value: "" } ] ]
    left <- turn desk.driver [] (Just "hm")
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
    _ <- turn again.driver left (Just "still there?")
    liftEffect again.requests <#> map _.conversation >>= assertEqual "in vain: nothing of it is kept" [ [ "User: hm", "User: still there?" ] ]

  do
    desk <- scripted [ (words "") { stopped = "schema_enforcement_failed" }, words "Hello." ]
    _ <- turn desk.driver [] (Just "hi")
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
    first <- turn desk.driver [] (Just "for Anna")
    _ <- turn desk.driver first (Just "send it")
    conversations <- liftEffect desk.requests <#> map _.conversation
    assertEqual "the conversation only grows: every request's begins with the one before it" true
      (all (\(Tuple earlier later) -> take (length earlier) later == earlier) (zip conversations (drop 1 conversations)))
    assertEqual "the conversation only grows: five requests" 5 (length conversations)
  where
  blank = "[e1] asks \"Name\": \"\"\nFor , sent 0\n[e2] offers \"Send\""
  unchanged = { id: "c0", failed: false, result: "Done, and the document is as it was." }
