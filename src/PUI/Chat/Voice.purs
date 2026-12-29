-- | The voice of a call, how `PUI.Chat`'s driver reaches a person who
-- | speaks and listens: they do so in a page this process serves on
-- | 127.0.0.1, which a browser opens. The page recognizes their speech
-- | and reads the words said to them aloud, both with the browser's
-- | own Web Speech API, so nothing of the call leaves the browser but
-- | through it. It names no LLM: a port takes it for its call mount
-- | (`PUI.Chat.Claude`'s `claudeCall`).
-- |
-- | **What it answers.**
-- |
-- | - `hears`: each thing the person said, once the browser has it
-- |   whole (a final transcript), or typed into the page; that they
-- |   have begun to speak, at the first transcript of each thing they
-- |   say; and their leaving, when they hang up, or when the page is
-- |   closed and not opened again at once (a reload keeps the call);
-- | - `say`: over when the words have been read out, with all of
-- |   them; or when the person started to speak (or type) meanwhile,
-- |   which stops the reading at once, with the words read before
-- |   that. Where the voice reports word boundaries that is exact;
-- |   where it does not, it is reckoned from the time spent reading.
-- |   Words the browser failed to read count as cut off where the
-- |   failure came. Nothing is read before the person has pressed
-- |   Start; a `say` under way when the page closes, or made after
-- |   they left, answers with no words.
-- |
-- | **Only the page may reach it.** A request is served only when it
-- | names this address as its host and, where the browser says so,
-- | comes from this page: another site's page can neither take the
-- | words to say nor speak for the person.
-- |
-- | **The page hears itself** unless the person wears headphones:
-- | while words are read out and for a moment after, a transcript
-- | whose every word is among those words is taken for their echo and
-- | dropped. The page's *Headphones* box turns that off.
-- |
-- | The port is PUI_VOICE_PORT, or 8765, or any free one when that is
-- | taken; the address is printed. Recognition needs a browser that
-- | has it (Chrome, Edge, Safari); in any other the person types.
module PUI.Chat.Voice (voice) where

import Prelude

import Data.Either (Either(..))
import Effect (Effect)
import Effect.Aff (makeAff, nonCanceler)
import PUI.Chat (Channel)

-- | The voice of a call, its page served from now on.
voice :: Effect Channel
voice = served <#> \call ->
  { hears: \taking -> heard call (\words -> taking (.said words)) (taking (.stirred {})) (taking (.left {}))
  , say: \words -> makeAff \done -> uttered call words (done <<< Right) $> nonCanceler
  }

foreign import data Call :: Type
foreign import served :: Effect Call
foreign import heard :: Call -> (String -> Effect Unit) -> Effect Unit -> Effect Unit -> Effect Unit
foreign import uttered :: Call -> String -> (String -> Effect Unit) -> Effect Unit
