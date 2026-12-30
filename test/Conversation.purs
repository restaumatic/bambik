-- | The laws of `PUI.Chat`'s conversation, checked with no LLM and no
-- | person: `conversation` is run on a mounted application against a
-- | script of replies, the test speaking for the person, and each
-- | assertion names its law.
-- |
-- | - **in the order heard**: the opening turn first, then a turn for
-- |   each thing the person says, in order; what they say while a turn
-- |   is under way waits for it to end.
-- | - **the watch**: a `waits` befalls once its time has passed since
-- |   the last turn in which something was said, and not before; a
-- |   report it leads to is said in a turn of the application's own,
-- |   which starts the watch again; one that has befallen and led to no
-- |   words does not befall again.
-- | - **words keep the watch**: while the person keeps speaking within
-- |   its time, a `waits` never befalls; nor while they have begun to
-- |   speak and are not done, and its time is counted again from when
-- |   they began.
-- | - **leaving**: when the person leaves, every `loses` befalls, in
-- |   document order, and the conversation is over only when what they
-- |   started is.
module Test.Conversation (run) where

import Prelude

import Data.Array (length, uncons)
import Data.Maybe (Maybe(..))
import Data.Profunctor.Row.RecordToVariant as AnyOf
import Data.Profunctor.Row.VariantToVariant as OneOf
import Data.Time.Duration (Milliseconds(..))
import Effect (Effect)
import Effect.Aff (Aff, delay, forkAff, joinFiber, launchAff_)
import Effect.Class (liftEffect)
import Effect.Exception (throw)
import Effect.Ref as Ref
import PUI (action, capture, closed, looped, provided, stepped, with)
import PUI.Chat (Driver, Heard, Reply, Request, chat, conversation, reports, says, working)
import PUI.Chat.Call (loses, waits)
import QualifiedDo.Semigroupoid as Semigroupoid

assertEqual :: forall a. Eq a => Show a => String -> a -> a -> Aff Unit
assertEqual law expected actual = liftEffect $
  unless (expected == actual) $ throw $ "conversation: " <> law <> "\n  expected: " <> show expected <> "\n  actual:   " <> show actual

-- a line somebody called: how often it asked into the silence, and what it did once they were gone
type Line = { nudges :: Int, trail :: String }

lineLine :: Line -> String
lineLine line = "Asked " <> show line.nudges <> " times" <> (if line.trail == "" then "" else ", then " <> line.trail)

nudgedLine :: Line -> String
nudgedLine line = "Nobody has answered, " <> show line.nudges <> " times now"

-- the first two silences are asked into, the third is not
patience :: Line -> [ asking :: {}, spent :: {} ]
patience line = if line.nudges < 2 then .asking {} else .spent {}

nudge :: Line -> Aff [ "Nudged" :: Line ]
nudge line = pure $ ."Nudged" line { nudges = line.nudges + 1 }

giveUp :: Line -> Aff [ "Closed" :: Line ]
giveUp line = pure $ ."Closed" line { nudges = line.nudges + 1 }

hangUp :: Line -> Aff [ "Closed" :: Line ]
hangUp line = do
  delay (Milliseconds 30.0)
  pure $ ."Closed" line { trail = line.trail <> "hung up" }

file :: Line -> Aff [ "Closed" :: Line ]
file line = pure $ ."Closed" line { trail = line.trail <> ", filed" }

type Desk =
  { driver :: Driver Unit
  , requests :: Effect (Array (Request Unit))
  , said :: Effect (Array String)
  , hear :: Heard -> Effect Unit
  , narration :: Effect String
  }

-- a line whose `waits` takes `ms`, answered from a script, the first
-- answer after `slow`, the test speaking for the person
scripted :: Number -> Number -> Array String -> Aff Desk
scripted ms slow script = liftEffect do
  session <- chat $ Semigroupoid.do
    says lineLine
    ( Semigroupoid.do
      waits @"No answer" { ms } # provided @"asking" patience
      working # action @"No answer" nudge
      reports @"Nudged" nudgedLine ) # stepped
    ( Semigroupoid.do
      AnyOf.do
        waits @"Still no answer" { ms } # provided @"spent" patience
        loses @"Gone"
        loses @"Line dropped"
      OneOf.do
        working # action @"Still no answer" giveUp
        working # action @"Gone" hangUp
        working # action @"Line dropped" file
      capture @"Closed" ) # stepped
    # looped # with { nudges: 0, trail: "" } # closed
  left <- Ref.new script
  requests <- Ref.new []
  said <- Ref.new []
  hearing <- Ref.new (\_ -> pure unit)
  let
    ask :: Request Unit -> Aff (Reply Unit)
    ask request = do
      first <- liftEffect $ Ref.read requests <#> (_ == [])
      liftEffect $ Ref.modify_ (_ <> [ request ]) requests
      when first $ delay (Milliseconds slow)
      liftEffect $ Ref.read left <#> uncons >>= case _ of
        Nothing -> throw "conversation: asked beyond the script"
        Just { head, tail } -> Ref.write tail left $> { words: head, calls: [], stopped: "end_turn", content: unit }
    channel =
      { hears: \taking -> Ref.write taking hearing
      , say: \text -> liftEffect (Ref.modify_ (_ <> [ text ]) said) $> text
      }
  pure
    { driver: { session, ask, channel }
    , requests: Ref.read requests
    , said: Ref.read said
    , hear: \heard -> Ref.read hearing >>= (_ $ heard)
    , narration: _.narration <$> session.present
    }

pause :: Number -> Aff Unit
pause = delay <<< Milliseconds

-- waits for what is to come about, however long the laws tested beside
-- this one keep the process busy
eventually :: String -> Effect Boolean -> Aff Unit
eventually law holds = go 0
  where
  go tried = liftEffect holds >>= case _ of
    true -> pure unit
    false
      | tried == 1000 -> liftEffect $ throw $ "conversation: " <> law <> "\n  it never came about"
      | otherwise -> pause 10.0 *> go (tried + 1)

run :: Effect Unit
run = launchAff_ do
  do
    -- 80 ms, and not the 60 ms test/Main.purs's completion law waits: Node runs the
    -- timers of one length together, so an earlier one of that length runs that wait early
    desk <- scripted 60000.0 80.0 [ "Welcome.", "One.", "Two." ]
    held <- forkAff $ conversation desk.driver
    pause 20.0
    liftEffect $ desk.hear (.said "first") *> desk.hear (.said "second")
    liftEffect desk.requests <#> map _.conversation >>= assertEqual "in the order heard: what is said during a turn waits for it" [ [] ]
    eventually "in the order heard: three turns" (desk.said <#> length >>> (_ == 3))
    liftEffect desk.said >>= assertEqual "in the order heard: the opening, then a turn each" [ "Welcome.", "One.", "Two." ]
    liftEffect desk.requests <#> map _.conversation >>= assertEqual "in the order heard: the conversations"
      [ [], [ "User: first" ], [ "User: first", "App: One.", "User: second" ] ]
    liftEffect $ desk.hear (.left {})
    joinFiber held

  do
    desk <- scripted 300.0 0.0 [ "Welcome.", "Are you there?", "Hello?" ]
    held <- forkAff $ conversation desk.driver
    pause 150.0
    liftEffect desk.narration >>= assertEqual "the watch: not before its time" (asked 0)
    eventually "the watch: once its time has passed, its report is said" (desk.said <#> length >>> (_ == 2))
    liftEffect desk.said >>= assertEqual "the watch: the report is said in a turn of the application's own" [ "Welcome.", "Are you there?" ]
    liftEffect desk.requests <#> map _.document >>= assertEqual "the watch: that turn is asked with the report"
      [ asked 0, "(Nobody has answered, 1 times now)\n" <> asked 1 ]
    eventually "the watch: words of the application start it again" (desk.said <#> length >>> (_ == 3))
    liftEffect desk.said >>= assertEqual "the watch: the second report" [ "Welcome.", "Are you there?", "Hello?" ]
    eventually "the watch: and again, to no words this time" (desk.narration <#> (_ == asked 3))
    pause 900.0
    liftEffect desk.narration >>= assertEqual "the watch: befallen to no words, it does not befall again" (asked 3)
    liftEffect desk.requests <#> map _.conversation >>= assertEqual "the watch: the application's own words are kept"
      [ [], [], [ "App: Are you there?" ] ]
    liftEffect $ desk.hear (.left {})
    joinFiber held
    liftEffect desk.narration >>= assertEqual "leaving: every `loses` befalls, in document order, and the conversation is over once they have settled"
      "Asked 3 times, then hung up, filed\nwaits \"Still no answer\"\nloses \"Gone\"\nloses \"Line dropped\""

  do
    desk <- scripted 300.0 0.0 [ "Welcome.", "Yes?", "Yes?", "Yes?" ]
    held <- forkAff $ conversation desk.driver
    pause 150.0
    liftEffect $ desk.hear (.said "one")
    pause 150.0
    liftEffect $ desk.hear (.said "two")
    pause 150.0
    liftEffect $ desk.hear (.said "three")
    pause 150.0
    liftEffect desk.narration >>= assertEqual "words keep the watch: nothing has befallen" (asked 0)
    liftEffect $ desk.hear (.left {})
    joinFiber held

  do
    desk <- scripted 300.0 0.0 [ "Welcome.", "Are you there?" ]
    held <- forkAff $ conversation desk.driver
    pause 200.0
    liftEffect $ desk.hear (.stirred {})
    pause 200.0
    liftEffect desk.narration >>= assertEqual "words keep the watch: nor while the person has begun to speak" (asked 0)
    eventually "words keep the watch: its time is counted again from when they began" (desk.narration <#> (_ == asked 1))
    liftEffect $ desk.hear (.left {})
    joinFiber held
  where
  asked times = "Asked " <> show times <> " times\nwaits \"" <> (if times < 2 then "No answer" else "Still no answer") <> "\"\nloses \"Gone\"\nloses \"Line dropped\""
