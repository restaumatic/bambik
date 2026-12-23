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
-- | The loop of one turn is `turn`, written over a `Driver`: the
-- | session, a way to ask (a `Request` for an `Answer`) and a way to
-- | say. It names nothing of Claude's, so test/Claude.purs runs it
-- | against scripted answers. What is Claude's is the request's `body`
-- | and the prompt in it, the prices, and the foreign module: the SDK
-- | call and the terminal.
-- |
-- | With `--show` among the process's arguments the driver also prints
-- | each call of the API as it is: the request's body and the response,
-- | as JSON, and after each response its tokens and price and the
-- | session's so far.
module PUI.Chat.Claude (Answer, Call, Driver, Remark, Request, Tried, claudeChat, turn) where

import Prelude

import Data.Array as Array
import Data.Either (Either(..), either)
import Data.Foldable (any, foldM)
import Data.Int (toNumber)
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.Number.Format (fixed, toStringWith)
import Data.String (Pattern(..), Replacement(..), contains, joinWith, replace, split, stripPrefix, trim)
import Data.Variant (match)
import Effect (Effect)
import Effect.Aff (Aff, Error, makeAff, message, nonCanceler, runAff_)
import Effect.Class (liftEffect)
import Effect.Console (log)
import Effect.Ref as Ref
import Foreign (Foreign, unsafeToForeign)
import PUI (PUI)
import PUI.Chat (Chat, Session, chat)

-- | Mount the app and hold its conversation with Claude in the terminal
-- | — the one call an application makes: `claudeChat $ … # looped # with
-- | mildEvening # closed` (thermostat). It is `chat` with the session
-- | handed to the driver, so it demands what `chat` does.
claudeChat :: PUI Chat {} [] -> Effect Unit
claudeChat app = chat app >>= conversing

-- The turn

-- | One entry of the conversation: what a party said, a move Claude
-- | made, or one that was refused.
type Remark = [ said :: { speaker :: String, words :: String }, did :: String, refused :: String ]

-- | A call of `perform`, as an answer names it.
type Call = { id :: String, ref :: String, value :: String }

-- | What was answered: words for the person, calls, why it stopped
-- | (`end_turn`, `tool_use`, …), and the answer as the port must send
-- | it back when the same context is asked again.
type Answer content = { words :: String, calls :: Array Call, stopped :: String, content :: content }

-- | An answer whose calls left the document as it was, and what each
-- | call came to.
type Tried content = { answer :: Answer content, results :: Array { id :: String, failed :: Boolean, result :: String } }

-- | All a request carries: the outline, the conversation line by line,
-- | the document, and what was tried on that document in vain.
type Request content = { outline :: String, conversation :: Array String, document :: String, tried :: Array (Tried content) }

type Driver content = { session :: Session, ask :: Request content -> Aff (Answer content), say :: String -> Effect Unit }

type Reading = { narration :: String, reports :: Array String }

type Made = { call :: Call, shown :: String, refused :: Maybe String, changed :: Boolean, replaced :: Maybe String }

steps :: Int
steps = 24

tries :: Int
tries = 3

written :: Remark -> String
written = match
  { said: \{ speaker, words } -> speaker <> ": " <> words
  , did: \move -> "(App made this move, and it is done: " <> move <> ")"
  , refused: \move -> "(Refused: " <> move <> ")"
  }

-- reports are said once, so only the narration tells whether a later reading differs
documented :: Reading -> String
documented { narration, reports } = joinWith "\n" $ map (\report -> "(" <> report <> ")") reports <> [ narration ]

reading :: Session -> Aff Reading
reading session = liftEffect $ session.present <#> \{ narration, reports } -> { narration, reports }

performing :: Session -> Call -> Aff (Maybe String)
performing session { ref, value } = makeAff \settled -> do
  session.perform { ref, value } (settled <<< Right <<< match { performed: \_ -> Nothing, refused: Just })
  pure nonCanceler

-- a move as the document showed it when it was made, and what it was given
taken :: String -> Call -> String
taken document { ref, value } =
  maybe ref (replace (Pattern mark) (Replacement "")) (Array.find (contains (Pattern mark)) (split (Pattern "\n") document))
    <> (if value == "" then "" else ", giving " <> show value)
  where
  mark = "[" <> ref <> "] "

-- the calls in order, until one is refused
making :: Session -> Reading -> Array Call -> Aff { made :: Array Made, latest :: Reading, reports :: Array String }
making session current = foldM move { made: [], latest: current, reports: [] }
  where
  move so call
    | any (isJust <<< _.refused) so.made = pure so
    | otherwise = do
        refused <- performing session call
        next <- if isJust refused then pure so.latest else reading session
        let
          lines = split (Pattern "\n")
          before = Array.filter (not <<< flip Array.elem (lines next.narration)) (lines so.latest.narration)
          few = not (Array.null before) && Array.length before < 4
        pure
          { made: so.made <>
              [ { call
                , shown: documented so.latest
                , refused
                , changed: isNothing refused && (next.reports /= [] || next.narration /= so.latest.narration)
                , replaced: if few then Just (joinWith " / " before) else Nothing
                }
              ]
          , latest: next
          , reports: so.reports <> (if isJust refused then [] else next.reports)
          }

recorded :: Made -> Array Remark
recorded move =
  (if move.changed then [ .did (taken move.shown move.call <> maybe "" (". Before it the document read: " <> _) move.replaced) ] else [])
    <> maybe [] (\why -> [ .refused (taken move.shown move.call <> ". " <> why) ]) move.refused

-- | One turn: the person's `words` join the remarks (the opening turn
-- | has none, and what is answered in it is said and not kept), then
-- | the driver asks, each time with the remarks and the document, until
-- | it is answered in words only. An answer's calls are made in order
-- | until one is refused. A call that changed the document joins the
-- | remarks as something done, and so do the words beside it and a
-- | refusal among them; the next request starts from the document they
-- | left. An answer whose calls changed nothing is asked again with what
-- | they came to, `tries` times at most. The remarks are never cut or
-- | rewritten: the turn gives back the ones it was given, and more.
turn :: forall content. Driver content -> Array Remark -> Maybe String -> Aff (Array Remark)
turn driver before words = do
  current <- reading driver.session
  go { remarks: before <> maybe [] (\said -> [ .said { speaker: "User", words: said } ]) words, current, tried: [], step: 0, tries: 0, mismatches: 0 }
  where
  say = liftEffect <<< driver.say
  go state
    | state.step == steps = say ("(stopped: " <> show steps <> " requests without a reply)") $> state.remarks
    | otherwise = do
        answer <- driver.ask { outline: driver.session.outline, conversation: map written state.remarks, document: documented state.current, tried: state.tried }
        if answer.stopped == "schema_enforcement_failed" && state.mismatches < 2 then
          go state { step = state.step + 1, mismatches = state.mismatches + 1 }
        else do
          let
            calls = if answer.stopped == "tool_use" then answer.calls else []
            spoken = trim answer.words
          { made, latest, reports } <- making driver.session state.current calls
          let
            changed = any _.changed made
            voiced = spoken /= "" && (Array.null calls || changed)
            remarks = state.remarks <> (if voiced && isJust words then [ .said { speaker: "App", words: spoken } ] else [])
          when voiced $ say spoken
          if Array.null calls then do
            if answer.stopped /= "end_turn" then say ("(stopped: " <> answer.stopped <> ")")
            else when (spoken == "") $ say "(no reply)"
            pure remarks
          else if changed then
            go state { remarks = remarks <> (made >>= recorded), current = latest { reports = reports }, tried = [], step = state.step + 1, tries = 0 }
          else if state.tries + 1 == tries then
            say ("(stopped: " <> fromMaybe "the document does not change" (Array.findMap _.refused made) <> ")") $> remarks
          else
            go state { tried = state.tried <> [ { answer, results: Array.mapWithIndex (result made) calls } ], step = state.step + 1, tries = state.tries + 1 }
  result made nth call = case Array.index made nth of
    Nothing -> { id: call.id, failed: true, result: "Not tried: an earlier move was refused." }
    Just move -> { id: call.id, failed: isJust move.refused, result: fromMaybe "Done, and the document is as it was." move.refused }

-- Claude

model :: String
model = "claude-haiku-5-5"

-- dollars per million tokens; a cache write costs 1.25 times the input price
prices :: Array { name :: String, input :: Number, output :: Number, cached :: Number }
prices =
  [ { name: "claude-haiku-5-5", input: 0.1, output: 0.5, cached: 0.01 }
  , { name: "claude-sonnet-5-6", input: 2.0, output: 10.0, cached: 0.1 }
  , { name: "claude-opus-5-6", input: 4.0, output: 20.0, cached: 0.2 }
  ]

briefing :: String -> String
briefing outline = """You operate an application for a user and speak with them about it. The user cannot see the application; they read only what you write to them.

You have no memory between requests. Every request shows you two things, and they are all there is. The conversation is everything the user and you have said to each other, in order, your own remarks marked "App", since to the user you are the application, and in parentheses, where you made it, each move you have made. Those moves are done and their effect is already in the document. A move listed after the user's last remark is one you have already made for that remark: never make it again unless the user asked for it more than once. Moves listed before it answered earlier remarks, and the application may have changed since. The document is the application as it stands at that moment, complete and current. Earlier documents, your earlier calls and your earlier thinking are not kept. If the last remark of the conversation is the user's, they are waiting for you.

If the conversation is empty, the session is only starting and the user has not spoken yet. Open it yourself, without a call: tell them in a few sentences what this application is for, what they can do with it and what it will lead to, as the outline below and the document show it, and where things stand now. That opening is said to the user but is not kept in the conversation: once they have spoken, take it that they have heard it, and do not repeat it.

Answer each request in one of three ways:
- Call perform, to make moves the document lists. Make in one answer every move you can already see is needed, one call each: they are made in the order you give them, and if one is refused the ones after it are not tried. You are then shown the document they left, as a new request, with no memory of this one.
- Write to the user, without a call. Your words are said to them and join the conversation, and your turn ends: you are next shown the document when they have replied.
- Do both. Words written alongside calls are said and join the conversation too, and you go on.

The conversation is your only memory, so use it to keep your place. Before you call, read what you have already done since the user last spoke and what the document shows, and do only what is still missing. When nothing is missing, tell the user briefly what is done, without a call.

Reading the document:
- A line starting with a ref in square brackets, like [e3], is a move: something you can do now by passing that ref to perform. A line that reads offers "…" is something the application can do, and you ask for it by its ref alone. A line that reads asks "…": is something the application wants to know, followed by the answer it holds now. Give a new answer as value: one of the listed options when it says (one of …), any text otherwise.
- A line marked (unavailable) cannot be done now.
- Lines starting with ">" are a confirmation the application is waiting on, and until it is decided only the moves inside it can be made. The decision is the user's, not yours: asking you for the thing is not yet agreeing to what the confirmation says. Put it to them in your own words, without a call, and wait for their reply. Decide it yourself only when the last thing the user said answers this very confirmation.
- Lines in parentheses at the top say what the application has just done. They are shown once and are not kept.

The application's outline is below. Unlike the document it never changes: it lists everything the application can ever show or offer, whatever state it is in. Use it to answer questions about the application itself: what it is for, what can be done with it, what can happen, and whether something the user asks for is possible at all. In the outline "…" stands for a line that follows the state, "at times:" introduces what is there only in some states, "each:" introduces one item of a list, "confirms:" introduces what the application has confirmed before it goes on, and a "reports" line is something the application says once it has done it. What can be done right now is for the document to say, not the outline. If what the user asks for is not something the application offers, say so.

<outline>
""" <> outline <> """
</outline>"""

-- One block a remark, so that the conversation, which only grows, is a cached
-- prefix of the next request; the document, which is replaced, comes after it
body :: Request Foreign -> Foreign
body request = unsafeToForeign
  { model
  , max_tokens: 16000
  , betas: [ "server-side-fallback-2026-07-01" ]
  , fallbacks: "default"
  , output_config: { effort: "medium" }
  , system: [ { "type": "text", text: briefing request.outline, cache_control: ephemeral } ]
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
  again { answer, results } =
    [ unsafeToForeign { role: "assistant", content: answer.content }
    , unsafeToForeign { role: "user", content: results <#> \{ id, failed, result } -> { "type": "tool_result", tool_use_id: id, is_error: failed, content: result } }
    ]

type Usage = { fresh :: Int, written :: Int, cached :: Int, output :: Int }

type Reply = { model :: String, stopped :: String, words :: String, calls :: Array Call, content :: Foreign, usage :: Usage, json :: String }

-- priced at the model that answered; one with no price listed counts its tokens only
dollars :: Reply -> Maybe Number
dollars reply = Array.find (\price -> isJust (stripPrefix (Pattern price.name) reply.model)) prices <#> \price ->
  (toNumber reply.usage.fresh * price.input + toNumber reply.usage.written * price.input * 1.25 + toNumber reply.usage.cached * price.cached + toNumber reply.usage.output * price.output) / 1.0e6

foreign import create :: Foreign -> (Error -> Effect Unit) -> (Reply -> Effect Unit) -> Effect Unit
foreign import json :: Foreign -> String
foreign import showing :: Effect Boolean
foreign import dim :: String -> Effect Unit
foreign import grouped :: Int -> String
foreign import data Terminal :: Type
foreign import terminal :: Effect Terminal
foreign import heard :: Terminal -> (String -> Effect Unit) -> Effect Unit -> Effect Unit
foreign import closed :: Terminal -> Effect Unit
foreign import lamented :: String -> Effect Unit
foreign import exit :: Effect Unit

conversing :: Session -> Effect Unit
conversing session = do
  shown <- showing
  total <- Ref.new { requests: 0, input: 0, output: 0, dollars: 0.0, unpriced: 0 }
  reader <- terminal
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
      let sent = body request
      when shown $ liftEffect $ dim ("request\n" <> json sent <> "\n")
      reply <- makeAff \done -> create sent (done <<< Left) (done <<< Right) $> nonCanceler
      when shown $ liftEffect $ dim ("response\n" <> reply.json <> "\n") *> meter reply
      pure { words: reply.words, calls: reply.calls, stopped: reply.stopped, content: reply.content }
    driver = { session, ask, say: \text -> log ("\n" <> text <> "\n") }
    hear = makeAff \done -> heard reader (done <<< Right <<< Just) (done (Right Nothing)) $> nonCanceler
    talk remarks = hear >>= case _ of
      Just words | trim words /= "" -> turn driver remarks (Just words) >>= talk
      _ -> pure unit
  -- an application may still be keeping time, so the process is ended
  runAff_ (\outcome -> either (lamented <<< message) pure outcome *> closed reader *> exit) (turn driver [] Nothing >>= talk)
