-- | The port of `PUI.Chat` to Claude: a driver that holds a conversation
-- | between a person, Claude and a session. `PUI.Chat` knows no LLM;
-- | everything that is Claude's is here, in the foreign module — the
-- | model, the prompt, the one tool `perform`, the Anthropic SDK and
-- | its credentials (`ant auth login`, or ANTHROPIC_API_KEY).
-- |
-- | **A mount for each kind of script.** A chat and a call are written
-- | as different scripts, and each says which it is by its mount:
-- | `claudeChat` holds the conversation in the terminal
-- | (`PUI.Chat.Terminal`), `claudeCall` on a voice call
-- | (`PUI.Chat.Voice`). The scripts are where the two differ most: a
-- | call asks one thing at a time, says back what it heard and answers
-- | silence and hanging up (`PUI.Chat`'s header, *call*). This port
-- | adds little to that: how the person is reached, and on a call a
-- | paragraph of the prompt on what speech asks for — words written
-- | for the ear, a transcript that can mishear, remarks that were cut
-- | off. The session, the request and the loop are the same for both,
-- | and nothing a call must be able to count on rests on that
-- | paragraph.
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
-- | The loop is `PUI.Chat`'s `conversation` and its `turn`, which name
-- | nothing of Claude's. What is Claude's is here: the request's `body`
-- | and the prompt in it, the prices, and the foreign module, the SDK
-- | call. It installs `PUI`'s diagnostics at either mount, before the app
-- | is built: a failure, a word standing where it must not and a starved
-- | gate are told on the process's error stream.
-- |
-- | With `--show` among the process's arguments the driver also prints
-- | each call of the API as it is: the request's body and the response,
-- | as JSON, and after each response its tokens and price and the
-- | session's so far.
module PUI.Chat.Claude (claudeChat, claudeCall) where

import Prelude

import Data.Array as Array
import Data.Either (Either(..), either)
import Data.Int (toNumber)
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.Number.Format (fixed, toStringWith)
import Data.String (Pattern(..), joinWith, stripPrefix)
import Effect (Effect)
import Effect.Aff (Error, makeAff, message, nonCanceler, runAff_)
import Effect.Class (liftEffect)
import Effect.Console (warn)
import Effect.Ref as Ref
import Foreign (Foreign, unsafeToForeign)
import PUI (PUI, setDiagnostics, setSink)
import PUI.Chat (Call, Channel, Chat, Request, Session, chat, conversation)
import PUI.Chat.Terminal (terminal)
import PUI.Chat.Voice (voice)

-- | Mount the app and hold its conversation with Claude in the
-- | terminal — the one call an application makes:
-- | `claudeChat $ … # looped # with mildEvening # closed` (thermostat).
-- | It is `chat` with the session handed to the driver, so it demands
-- | what `chat` does.
claudeChat :: PUI Chat {} [] -> Effect Unit
claudeChat app = diagnosed *> chat app >>= conversing false terminal

-- | Mount the app and hold its conversation with Claude on a voice
-- | call, in the page `PUI.Chat.Voice` serves: `claudeCall $ … # looped
-- | # with blankRide # closed` (taxi-line). It demands what `chat` does.
claudeCall :: PUI Chat {} [] -> Effect Unit
claudeCall app = diagnosed *> chat app >>= conversing true voice

-- the process is this driver's, so the diagnostics go to its error
-- stream: installed before the app is built, since a word may fail by
-- name as it is built
diagnosed :: Effect Unit
diagnosed = do
  setSink
    { trace: \tag _ -> warn ("trace: " <> tag)
    , warn: \msg labels -> warn ("bambik: " <> msg <> if Array.null labels then "" else " (" <> joinWith ", " labels <> ")")
    }
  setDiagnostics true


model :: String
model = "claude-haiku-5-5"

-- dollars per million tokens; a cache write costs 1.25 times the input price
prices :: Array { name :: String, input :: Number, output :: Number, cached :: Number }
prices =
  [ { name: "claude-haiku-5-5", input: 0.1, output: 0.5, cached: 0.01 }
  , { name: "claude-sonnet-5-6", input: 2.0, output: 10.0, cached: 0.1 }
  , { name: "claude-opus-5-6", input: 4.0, output: 20.0, cached: 0.2 }
  ]

briefing :: Boolean -> String -> String
briefing aloud outline = """You operate an application for a user and speak with them about it. The user cannot see the application; they read only what you write to them.

You have no memory between requests. Every request shows you two things, and they are all there is. The conversation is everything the user and you have said to each other, in order, your own remarks marked "App", since to the user you are the application, and in parentheses, where you made it, each move you have made. Those moves are done and their effect is already in the document. A move listed after the user's last remark is one you have already made for that remark: never make it again unless the user asked for it more than once. Moves listed before it answered earlier remarks, and the application may have changed since. The document is the application as it stands at that moment, complete and current. Earlier documents, your earlier calls and your earlier thinking are not kept. If the last remark of the conversation is the user's, they are waiting for you. If it is not, and the document begins with lines in parentheses, the application has done something by itself while nobody spoke: tell the user what it was.

If the conversation is empty and the document begins with no line in parentheses, the session is only starting and the user has not spoken yet. Open it yourself, without a call: tell them in a few sentences what this application is for, what they can do with it and what it will lead to, as the outline below and the document show it, and where things stand now. That opening is said to the user but is not kept in the conversation: once they have spoken, take it that they have heard it, and do not repeat it. If the conversation is empty but the document begins with lines in parentheses, you have already opened the session and the user has not spoken since: do not open it again, and tell them what those lines say.

Answer each request in one of three ways:
- Call perform, to make moves the document lists. Make in one answer every move you can already see is needed, one call each: they are made in the order you give them, and if one is refused the ones after it are not tried. You are then shown the document they left, as a new request, with no memory of this one.
- Write to the user, without a call. Your words are said to them and join the conversation, and your turn ends: you are next shown the document when they have replied.
- Do both. Words written alongside calls are said and join the conversation too, and you go on.

The conversation is your only memory, so use it to keep your place. Before you call, read what you have already done since the user last spoke and what the document shows, and do only what is still missing. When nothing is missing, tell the user briefly what is done, without a call.

Reading the document:
- A line starting with a ref in square brackets, like [e3], is a move: something you can do now by passing that ref to perform. A line that reads offers "…" is something the application can do, and you ask for it by its ref alone. A line that reads asks "…": is something the application wants to know, followed by the answer it holds now. Give a new answer as value: one of the listed options when it says (one of …), any text otherwise.
- A line marked (unavailable) cannot be done now.
- A line that reads waits "…" or loses "…", with no ref, is something the application does by itself when the user stays silent for a while or leaves. You cannot do it and need not mention it.
- Lines starting with ">" are a confirmation the application is waiting on, and until it is decided only the moves inside it can be made. The decision is the user's, not yours: asking you for the thing is not yet agreeing to what the confirmation says. Put it to them in your own words, without a call, and wait for their reply. Decide it yourself only when the last thing the user said answers this very confirmation.
- Lines in parentheses at the top say what the application has just done. They are shown once and are not kept.

The application's outline is below. Unlike the document it never changes: it lists everything the application can ever show or offer, whatever state it is in. Use it to answer questions about the application itself: what it is for, what can be done with it, what can happen, and whether something the user asks for is possible at all. In the outline "…" stands for a line that follows the state, "at times:" introduces what is there only in some states, "each:" introduces one item of a list, "confirms:" introduces what the application has confirmed before it goes on, and a "reports" line is something the application says once it has done it. What can be done right now is for the document to say, not the outline. If what the user asks for is not something the application offers, say so.
""" <> (if aloud then call else "") <> """
<outline>
""" <> outline <> """
</outline>"""
  where
  call = """
This conversation is a voice call. The user does not read: your words are read aloud to them, and what they say reaches you as a transcript of their speech.
- Write for the ear. One or two short sentences at a time, and one question at a time. No lists, headings, markdown, symbols or refs. Write numbers, times and amounts the way they are said. Do not read out all the document shows: say what answers the user and what they need next. Open briefly: a greeting, what this line is for in one sentence, and the first thing you need from them.
- The transcript can mishear, names, numbers and words that sound alike above all, and it has little punctuation. Take the listed option that sounds like what was said. When nothing listed does, or when an answer that matters (a name, a number, an address) may have been misheard, say it back to the user and ask.
- A remark of yours marked as cut off is one the user interrupted: they heard only the words shown, and nothing you meant to say after them. Do not take anything from the unheard part as said. Answer what they cut in with. A line that says the application reported something the user has not heard is what you were telling them when they cut in: tell it once it fits what they ask.
"""

-- One block a remark, so that the conversation, which only grows, is a cached
-- prefix of the next request; the document, which is replaced, comes after it
body :: Boolean -> Request Foreign -> Foreign
body aloud request = unsafeToForeign
  { model
  , max_tokens: 16000
  , betas: [ "server-side-fallback-2026-07-01" ]
  , fallbacks: "default"
  , output_config: { effort: "medium" }
  , system: [ { "type": "text", text: briefing aloud request.outline, cache_control: ephemeral } ]
  , tools:
      [ { name: "perform"
        , description: "Make one of the moves the document lists, named by its ref. Call it once for each move; several calls in one answer are made in order."
        , strict: true
        , input_schema:
            { "type": "object"
            , properties:
                { ref: { "type": "string", description: "The ref in square brackets at the start of the line, for example e3." }
                , value: { "type": "string", description: "The answer for a move that asks: one of its listed options, or any text when it lists none. Empty for a move that offers." }
                }
            , required: [ "ref", "value" ]
            , additionalProperties: false
            }
        }
      ]
  , messages: [ unsafeToForeign { role: "user", content: opening } ] <> (request.tried >>= again)
  }
  where
  ephemeral = { "type": "ephemeral" }
  block text = unsafeToForeign { "type": "text", text }
  marked text = unsafeToForeign { "type": "text", text, cache_control: ephemeral }
  last = Array.length request.conversation - 1
  opening = [ block "<conversation>\n" ]
    <> Array.mapWithIndex (\nth said -> (if nth == last then marked else block) (said <> "\n")) request.conversation
    <> [ block ("</conversation>\n\n<document>\n" <> request.document <> "\n</document>") ]
  again { reply, results } =
    [ unsafeToForeign { role: "assistant", content: reply.content }
    , unsafeToForeign { role: "user", content: results <#> \{ id, failed, result } -> { "type": "tool_result", tool_use_id: id, is_error: failed, content: result } }
    ]

type Usage = { fresh :: Int, written :: Int, cached :: Int, output :: Int }

type Response = { model :: String, stopped :: String, words :: String, calls :: Array Call, content :: Foreign, usage :: Usage, json :: String }

-- priced at the model that answered; one with no price listed counts its tokens only
dollars :: Response -> Maybe Number
dollars reply = Array.find (\price -> isJust (stripPrefix (Pattern price.name) reply.model)) prices <#> \price ->
  (toNumber reply.usage.fresh * price.input + toNumber reply.usage.written * price.input * 1.25 + toNumber reply.usage.cached * price.cached + toNumber reply.usage.output * price.output) / 1.0e6

foreign import create :: Foreign -> (Error -> Effect Unit) -> (Response -> Effect Unit) -> Effect Unit
foreign import json :: Foreign -> String
foreign import showing :: Effect Boolean
foreign import dim :: String -> Effect Unit
foreign import grouped :: Int -> String
foreign import lamented :: String -> Effect Unit
foreign import exit :: Effect Unit

conversing :: Boolean -> Effect Channel -> Session -> Effect Unit
conversing aloud reaching session = do
  shown <- showing
  channel <- reaching
  total <- Ref.new { requests: 0, input: 0, output: 0, dollars: 0.0, unpriced: 0 }
  let
    priced = maybe "no price listed" (\cost -> "$" <> toStringWith (fixed 4) cost)
    meter reply = do
      let
        cost = dollars reply
        input = reply.usage.fresh + reply.usage.written + reply.usage.cached
      so <- Ref.modify (\so -> so { requests = so.requests + 1, input = so.input + input, output = so.output + reply.usage.output, dollars = so.dollars + fromMaybe 0.0 cost, unpriced = so.unpriced + (if isNothing cost then 1 else 0) }) total
      dim $ reply.model <> " (" <> reply.stopped <> "): " <> grouped input <> " tokens in, " <> grouped reply.usage.cached <> " of them cached, " <> grouped reply.usage.output <> " out, " <> priced cost
        <> " · session: " <> show so.requests <> " requests, " <> grouped so.input <> " in, " <> grouped so.output <> " out, " <> priced (Just so.dollars)
        <> (if so.unpriced > 0 then " and " <> show so.unpriced <> " unpriced" else "")
    ask request = do
      let sent = body aloud request
      when shown $ liftEffect $ dim ("request\n" <> json sent <> "\n")
      reply <- makeAff \done -> create sent (done <<< Left) (done <<< Right) $> nonCanceler
      when shown $ liftEffect $ dim ("response\n" <> reply.json <> "\n") *> meter reply
      pure { words: reply.words, calls: reply.calls, stopped: reply.stopped, content: reply.content }
  -- an application may still be keeping time, so the process is ended
  runAff_ (\outcome -> either (lamented <<< message) pure outcome *> exit) (conversation { session, ask, channel })
