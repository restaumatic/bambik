-- | The leaf protocols of the kernel (`recordToRecordLeaf`, `optionLeaf`,
-- | `variantToVariantLeaf`) checked against their specifications over every
-- | script to a bound. Every leaf of every vocabulary is one of these over
-- | its own face, and a vocabulary holds no constructor (guardrails L16), so
-- | what is proven here is what every leaf keeps: the face is the only
-- | thing left to a vocabulary.
-- |
-- | A **face** here is a fake element on refs: a value, a focus flag, the
-- | platform event registered by the protocol, fired at will. A **step**
-- | is something the model or the user does to it; a **specification** is
-- | a small machine stating, step by step, what the leaf writes to its
-- | element, what it emits, and for the dialog whether it is open and how
-- | many feeds still wait for their answer. A face that reports its own
-- | writes (`echoing`, as a foundation-driven field does) must change
-- | nothing: its echo is dropped.
module Test.Leaves (run) where

import Prelude

import Data.Array as Array
import Data.Foldable (traverse_)
import Data.Maybe (Maybe(..), maybe)
import Data.Tuple (Tuple(..))
import Data.Variant (Variant)
import Effect (Effect, foreachE)
import Effect.Aff (launchAff_)
import Effect.Class (liftEffect)
import Effect.Class.Console (log)
import Effect.Exception (throw)
import Effect.Ref as Ref
import PUI (optionLeaf, recordToRecordLeaf, variantToVariantLeaf)

data Step = Feed | FeedAgain | Type | Hold | Release | Pick | Unpick | Edit | Decide | Cancel | Dismiss

derive instance Eq Step

instance Show Step where
  show = case _ of
    Feed -> "Feed"
    FeedAgain -> "FeedAgain"
    Type -> "Type"
    Hold -> "Hold"
    Release -> "Release"
    Pick -> "Pick"
    Unpick -> "Unpick"
    Edit -> "Edit"
    Decide -> "Decide"
    Cancel -> "Cancel"
    Dismiss -> "Dismiss"

-- | A leaf on its face: take a step with a fresh token, say what it observed.
type Rig = Step -> Int -> Effect String

type Spec s = s -> Step -> Int -> Tuple s String

scriptsOf :: Array Step -> Int -> Array (Array Step)
scriptsOf _ 0 = [ [] ]
scriptsOf alphabet n = do
  s <- scriptsOf alphabet (n - 1)
  k <- alphabet
  pure (Array.snoc s k)

check :: forall s. String -> Array Step -> Int -> Effect Rig -> s -> Spec s -> Effect Int
check name alphabet len mk s0 spec = do
  log ("Leaves: " <> name)
  let scripts = scriptsOf alphabet len
  foreachE scripts \script -> do
    rig <- mk
    stateRef <- Ref.new s0
    foreachE (Array.mapWithIndex Tuple script) \(Tuple i step) -> do
      observed <- rig step (i + 1)
      s <- Ref.read stateRef
      let Tuple s' expected = spec s step (i + 1)
      Ref.write s' stateRef
      if observed == expected then pure unit
      else throw (name <> " fails on " <> show (Array.take (i + 1) script) <> ": observed " <> observed <> ", specified " <> expected)
  pure (Array.length scripts)

recording :: Effect { out :: Ref.Ref (Array String), note :: String -> Effect Unit, said :: Effect (Array String) }
recording = do
  out <- Ref.new []
  pure { out, note: \s -> Ref.modify_ (_ <> [ s ]) out, said: Ref.read out <* Ref.write [] out }

--------------------------------------------------------------------------------
-- ×→×: every feed is written unless the user holds the element, and echoed
-- either way; a report after a feed emits what `read` makes of the row last
-- fed and the element; a report before any feed emits nothing.
--------------------------------------------------------------------------------

editorRig :: Boolean -> Effect Rig
editorRig echoing = do
  value <- Ref.new 0
  held <- Ref.new false
  report <- Ref.new (pure unit)
  lastFed <- Ref.new Nothing
  r <- recording
  let
    fireReport = join (Ref.read report)
  leg <- recordToRecordLeaf
    { show: \a -> r.note ("write " <> show a) *> Ref.write a value *> when echoing fireReport
    , held: Ref.read held
    , reports: \cb -> Ref.write cb report
    , read: \last -> Ref.read value <#> \v -> last * 100 + v
    }
    \a -> r.note ("emit " <> show a) $> pure unit
  let feed n = Ref.write (Just n) lastFed *> void (leg n)
  pure \step n -> do
    case step of
      Feed -> feed n
      FeedAgain -> Ref.read lastFed >>= traverse_ feed
      Type -> Ref.write n value *> fireReport
      Hold -> Ref.write true held
      Release -> Ref.write false held
      _ -> pure unit
    show <$> r.said

type Editor = { last :: Maybe Int, held :: Boolean }

editorSpec :: Spec Editor
editorSpec s step n = case step of
  Feed -> fed n
  FeedAgain -> maybe (quiet s) fed s.last
  Type -> Tuple s (show (maybe [] (\l -> [ "emit " <> show (l * 100 + n) ]) s.last))
  Hold -> quiet s { held = true }
  Release -> quiet s { held = false }
  _ -> quiet s
  where
  fed a = Tuple s { last = Just a } (show ((if s.held then [] else [ "write " <> show a ]) <> [ "emit " <> show a ]))

quiet :: forall s. s -> Tuple s String
quiet s = Tuple s (show ([] :: Array String))

--------------------------------------------------------------------------------
-- An option: fed, it shows itself picked and echoes its case; a report
-- emits its case when the user picked it, nothing when the user picked a
-- sibling.
--------------------------------------------------------------------------------

optionRig :: Boolean -> Effect Rig
optionRig echoing = do
  picked <- Ref.new false
  report <- Ref.new (pure unit)
  r <- recording
  let fireReport = join (Ref.read report)
  leg <- optionLeaf @"c"
    { show: r.note "write" *> Ref.write true picked *> when echoing fireReport
    , reports: \cb -> Ref.write cb report
    , picked: Ref.read picked
    }
    \(_ :: Variant (c :: {})) -> r.note "emit c" $> pure unit
  pure \step _ -> do
    case step of
      Feed -> void (leg (.c {}))
      Pick -> Ref.write true picked *> fireReport
      Unpick -> Ref.write false picked *> fireReport
      _ -> pure unit
    show <$> r.said

optionSpec :: Spec Unit
optionSpec s step _ = case step of
  Feed -> Tuple s (show [ "write", "emit c" ])
  Pick -> Tuple s (show [ "emit c" ])
  _ -> quiet s

--------------------------------------------------------------------------------
-- A dialog: a feed opens it and shows its content, answering nothing within
-- its step; the content's own answers replace the row shown; deciding
-- closes it and releases the row shown, once; cancelling or the platform's
-- own close release nothing. Every feed's answer waits until the dialog is
-- decided, cancelled or dismissed. The face's buttons exist only while it
-- is open, and the platform reports every close, programmatic ones too.
--------------------------------------------------------------------------------

dialogRig :: Effect Rig
dialogRig = do
  opened <- Ref.new false
  reported <- Ref.new (pure (pure unit))
  cancelled <- Ref.new (pure unit)
  dismissed <- Ref.new (pure unit)
  answered <- Ref.new (\_ -> pure (pure unit))
  pending <- Ref.new 0
  lastFed <- Ref.new Nothing
  r <- recording
  let closed = Ref.write false opened *> join (Ref.read dismissed)
  leg <- variantToVariantLeaf
    { open: Ref.write true opened
    , close: closed
    , content: \cb -> Ref.write cb answered $> cb
    , reports: \cb -> Ref.write cb reported
    , cancels: \cb -> Ref.write cb cancelled
    , dismissed: \cb -> Ref.write cb dismissed
    }
    \a -> r.note ("emit " <> show a) $> pure unit
  let
    feed n = do
      Ref.write (Just n) lastFed
      answer <- leg n
      Ref.modify_ (_ + 1) pending
      launchAff_ (answer *> liftEffect (Ref.modify_ (_ - 1) pending))
    whileOpen act = Ref.read opened >>= \o -> when o act
  pure \step n -> do
    case step of
      Feed -> feed n
      FeedAgain -> Ref.read lastFed >>= traverse_ feed
      Edit -> whileOpen (Ref.read answered >>= \cb -> void (cb n))
      Decide -> whileOpen (void (join (Ref.read reported)))
      Cancel -> whileOpen (join (Ref.read cancelled))
      Dismiss -> whileOpen closed
      _ -> pure unit
    said <- r.said
    o <- Ref.read opened
    p <- Ref.read pending
    pure (dialogObservation said o p)

dialogObservation :: Array String -> Boolean -> Int -> String
dialogObservation said open pending =
  show said <> (if open then " open" else " closed") <> ", " <> show pending <> " waiting"

type Dialog = { open :: Boolean, shown :: Maybe Int, last :: Maybe Int, pending :: Int }

dialogSpec :: Spec Dialog
dialogSpec s step n = case step of
  Feed -> fed n
  FeedAgain -> maybe (same s []) fed s.last
  Edit | s.open -> same s { shown = Just n } []
  Decide | s.open -> same (over s) (maybe [] (\a -> [ "emit " <> show a ]) s.shown)
  Cancel | s.open -> same (over s) []
  Dismiss | s.open -> same (over s) []
  _ -> same s []
  where
  fed a = same s { open = true, shown = Just a, last = Just a, pending = s.pending + 1 } []
  over d = d { open = false, shown = Nothing, pending = 0 }
  same d said = Tuple d (dialogObservation said d.open d.pending)

run :: Effect Unit
run = do
  total <- Ref.new 0
  let count n = Ref.modify_ (_ + n) total
  let editor = [ Feed, FeedAgain, Type, Hold, Release ]
  check "×→× leaf" editor 7 (editorRig false) { last: Nothing, held: false } editorSpec >>= count
  check "×→× leaf on a face echoing its writes" editor 7 (editorRig true) { last: Nothing, held: false } editorSpec >>= count
  let option = [ Feed, Pick, Unpick ]
  check "option leaf" option 8 (optionRig false) unit optionSpec >>= count
  check "option leaf on a face echoing its writes" option 8 (optionRig true) unit optionSpec >>= count
  let dialog = [ Feed, FeedAgain, Edit, Decide, Cancel, Dismiss ]
  check "+→+ leaf" dialog 6 dialogRig { open: false, shown: Nothing, last: Nothing, pending: 0 } dialogSpec >>= count
  n <- Ref.read total
  log ("Leaves: 5 checks over " <> show n <> " scripts, every step as specified")
