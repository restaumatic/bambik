-- | The terminal as a channel of `PUI.Chat`: the person types a line
-- | and reads what is said. Nothing here is cut off, so `say` always
-- | answers with all its words. An empty line or the end of the input
-- | is the person leaving. It names no LLM: a port takes it
-- | (`PUI.Chat.Claude`).
module PUI.Chat.Terminal (terminal) where

import Prelude

import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Class (liftEffect)
import PUI.Chat (Channel)

-- | The channel of this process's terminal, opened once.
terminal :: Effect Channel
terminal = opened <#> \lines ->
  { hears: \taking -> heard lines (taking <<< Just) (taking Nothing)
  , say: \words -> liftEffect (said lines words) $> words
  }

foreign import data Lines :: Type
foreign import opened :: Effect Lines
foreign import heard :: Lines -> (String -> Effect Unit) -> Effect Unit -> Effect Unit
foreign import said :: Lines -> String -> Effect Unit
