module Thermostat (Conversation, Heating, Home, Remark, Speaker, heatingLine, mildEvening, remarkLine, residentSpoke, turnDown, turnUp, youSpoke) where

import Prelude (pure, show, ($), (+), (-), (<>))

import Data.Array (last, snoc, takeEnd)
import Data.Maybe (maybe)
import Data.Variant.Case (caseText)
import Effect.Aff (Aff)

-- | What the home holds: the conversation with its resident, and the heating.
type Home = { "Conversation" :: Conversation, "Heating" :: Heating }

-- | The temperature the house is heated to, in °C.
type Heating = { target :: Int }

-- | The home as the evening starts: nothing said, the heating mild.
mildEvening :: Home
mildEvening = { "Conversation": silence, "Heating": { target: 20 } }

-- | The setting, as a sentence.
heatingLine :: Heating -> String
heatingLine { target } = "The heating is set to " <> show target <> "°C."

-- | One degree warmer.
turnUp :: Heating -> Aff [ "Heating changed" :: Heating ]
turnUp heating = pure $ ."Heating changed" $ heating { target = heating.target + 1 }

-- | One degree cooler.
turnDown :: Heating -> Aff [ "Heating changed" :: Heating ]
turnDown heating = pure $ ."Heating changed" $ heating { target = heating.target - 1 }

-- | Who said a remark: the resident, or the assistant, "You" to whoever reads the conversation.
type Speaker = [ "Resident" :: {}, "You" :: {} ]

-- | Something said, and its place in the conversation.
type Remark = { nth :: Int, speaker :: Speaker, words :: String }

-- | The conversation: what each party said last, and the remarks kept.
type Conversation = { "Resident" :: String, "You" :: String, remarks :: Array Remark }

-- | A conversation before anybody has spoken.
silence :: Conversation
silence = { "Resident": "", "You": "", remarks: [] }

-- | A remark as the conversation tells it.
remarkLine :: Remark -> String
remarkLine { speaker, words } = caseText speaker <> ": " <> words

-- | The resident's words join the conversation.
residentSpoke :: Conversation -> Aff [ "Remark noted" :: Conversation ]
residentSpoke talk = pure $ ."Remark noted" $ noted (."Resident" {}) talk."Resident" talk

-- | The assistant's words join the conversation.
youSpoke :: Conversation -> Aff [ "Remark noted" :: Conversation ]
youSpoke talk = pure $ ."Remark noted" $ noted (."You" {}) talk."You" talk

-- The conversation keeps its last twelve remarks: what was said before
-- them is no longer told.
noted :: Speaker -> String -> Conversation -> Conversation
noted speaker words talk = talk { remarks = takeEnd 12 $ snoc talk.remarks { nth: maybe 1 (\remark -> remark.nth + 1) (last talk.remarks), speaker, words } }
