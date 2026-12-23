-- | The harness of `PUI.Chat`: the loop that puts an LLM in front of a
-- | session, and what the LLM is shown. It names no LLM: a port (such as
-- | `PUI.Chat.Claude`) supplies the way to ask, and a front the way to
-- | say.
-- |
-- | A `Driver` is the session, a way to ask (a `Request` for an
-- | `Answer`) and a way to say. A request carries the outline, the
-- | conversation, the document as it stands and what was tried on that
-- | document in vain, and no earlier document. `turn` is one turn of the
-- | conversation, and its doc comment states the loop; test/Harness.purs
-- | checks it against scripted answers.
module PUI.Chat.Harness (Answer, Call, Driver, Remark, Request, Tried, turn) where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (any, foldM)
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.String (Pattern(..), Replacement(..), contains, joinWith, replace, split, trim)
import Data.Variant (match)
import Effect (Effect)
import Effect.Aff (Aff, makeAff, nonCanceler)
import Effect.Class (liftEffect)
import PUI.Chat (Session)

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
