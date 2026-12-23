-- | The port of `PUI.Chat` to Claude: a driver that holds a conversation
-- | in the terminal between a person, Claude and a session. `PUI.Chat`
-- | knows no LLM; everything that is Claude's is here, in the foreign
-- | module — the model, the prompt, the one tool `perform`, the
-- | Anthropic SDK and its credentials (`ant auth login`, or
-- | ANTHROPIC_API_KEY).
-- |
-- | **The driver keeps no earlier document.** `looped` feeds the whole
-- | state at every turn, so the document a session presents is complete,
-- | and a request to Claude carries no earlier document, call or result.
-- | It carries three things, from what changes least to what changes
-- | most:
-- |
-- | - the outline of the application, in the system prompt: the same
-- |   for every request, and so cached. From it Claude says what the
-- |   application is for and what it can and cannot do;
-- | - the conversation: every remark of the person and of Claude and
-- |   every move Claude has made, in order. The driver keeps them and
-- |   the application holds none of it. It only grows and is never
-- |   rewritten, so each request's conversation is a prefix of the
-- |   next one's, and is cached like the outline;
-- | - the document as it stands.
-- |
-- | Claude answers a request with moves (calls of `perform`, made in
-- | order until one is refused), with words for the person, or with
-- | both. Moves that changed the document end that context, and the
-- | next request starts from the new document; an answer whose moves
-- | left it as it was, a refused one above all, is answered in the same
-- | context. Words alone end the
-- | turn. The first turn is Claude's: it opens the session with a
-- | summary of what the outline says can happen, which is said to the
-- | person and not kept in the conversation, since the outline itself
-- | is in every request.
-- |
-- | With `--show` among the process's arguments the driver also prints
-- | each call of the API as it is: the request's body and the response,
-- | as JSON, and after each response its tokens and price and the
-- | session's so far.
module PUI.Chat.Claude (claudeChat) where

import Prelude

import Effect (Effect)
import PUI (PUI)
import PUI.Chat (Chat, Session, chat)

-- | Mount the app and hold its conversation with Claude in the terminal
-- | — the one call an application makes: `claudeChat $ … # looped # with
-- | mildEvening # closed` (thermostat). It is `chat` with the session
-- | handed to the driver, so it demands what `chat` does.
claudeChat :: PUI Chat {} [] -> Effect Unit
claudeChat app = chat app >>= conversing

foreign import conversing :: Session -> Effect Unit
