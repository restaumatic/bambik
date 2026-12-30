-- | What only a call has: the words of `PUI Chat` for a chat held by
-- | voice, beside `PUI.Chat`'s own, which mean the same typed or
-- | spoken and are imported from there. A script that imports this
-- | module is a call, and mounts as one (`PUI.Chat.Claude`'s
-- | `claudeCall`).
-- |
-- | Each word is a verb whose subject is the call: it `waits` so long
-- | for the person to speak, and `loses` them when they hang up.
-- |
-- | **The words.** Both are interactions, `}[`, and moves of the
-- | driver's (`PUI.Chat`'s header, *move*): the LLM cannot make them,
-- | they stand in the document by word and label with no ref
-- | (`waits "No answer"`), and their cases are answered by actions of
-- | the business module like any other.
-- |
-- | - `waits @l { ms }` — the person has said nothing for so long;
-- | - `loses @l` — the person has left the call.
-- |
-- | **Laws.** The session's and the conversation's, stated in
-- | `PUI.Chat`'s header and checked by test/Chat.purs and
-- | test/Conversation.purs:
-- |
-- | - **availability** — each is watched for exactly while it is
-- |   attached, has been fed and is not withheld, an open confirmation
-- |   or not; `perform` refuses its ref;
-- | - **the watch** — `waits` befalls once its time has passed since
-- |   the end of the last turn in which something was said and since
-- |   the person last began to speak, whichever is later, and not
-- |   again before one of the two happens;
-- | - **leaving** — when the person leaves, every available `loses`
-- |   befalls, in document order, and the call is over when the last
-- |   has settled.
-- |
-- | **Leaf protocol**: `PUI`'s `recordToVariantLeaf`, through `PUI.Chat`'s
-- | `watching`.
-- |
-- | **Gaps.** No word ends the call from the application's side, none
-- | hears a key pressed, and none says a line as it is written. What a
-- | call says back of what it heard is still written with `PUI`'s
-- | `edits @l` and `PUI.Chat`'s `confirmed`, not with a word of its
-- | own.
module PUI.Chat.Call (waits, loses) where

import Prelude

import Data.Symbol (class IsSymbol)
import PUI (PUI)
import PUI.Chat (Chat, watching)
import Prim.Row (class Cons)

-- | What the call does when the person has said nothing for so long:
-- | case `l` leaves carrying the row the move was last fed
-- | (`waits @"No answer" { ms: 20000.0 }`). The time is counted from
-- | the end of the last turn in which something was said, or from when
-- | the person last began to speak.
waits :: forall @l r v. IsSymbol l => Cons l { | r } () v => { ms :: Number } -> PUI Chat { | r } [ | v ]
waits = watching @l "waits" <<< .silence

-- | What the call does when the person has left it: case `l` leaves
-- | carrying the row the move was last fed (`loses @"Caller gone"`).
-- | The call is over once what it started is.
loses :: forall @l r v. IsSymbol l => Cons l { | r } () v => PUI Chat { | r } [ | v ]
loses = watching @l "loses" (.leaving {})
