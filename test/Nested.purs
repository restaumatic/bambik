-- | **A structure nested in itself** (`folder`), and its laws, checked on
-- | `PUI Bare`: an item whose row holds a collection of its own kind
-- | is a recursive component, written
-- | with a component that refers to itself (`defer`, `PUI`'s
-- | `Control.Lazy` instance: `defer (\_ -> w) ≈ w`) as the item of
-- | `atArrayNested`, the collection over a row that contains itself, each
-- | level closed where it stands by a `stepped` line that answers its
-- | items' cases (agreement with `atArrayField` up to the newtype;
-- | write-back, survivors and unfolding at every level).
module Test.Nested (run) where

import Prelude

import Control.Lazy (defer)
import Data.Array as Array
import Data.Foldable (for_)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Newtype (class Newtype, unwrap, wrap)
import Data.Profunctor (dimap)
import Data.Profunctor.Keyed.ArrayToArray (focusArray)
import Data.Profunctor.Keyed.ArrayToItem (atArrayField, atArrayNested)
import Data.Profunctor.Zero (none)
import Data.Variant (match)
import Effect (Effect)
import Effect.Aff (Aff)
import Effect.Class (liftEffect)
import Effect.Class.Console (log)
import Effect.Exception (throw)
import Effect.Ref as Ref
import PUI (PUI, action, capture, edits, stepped)
import Test.Observing (Bare, bare, fromHandles, handles)

type Slot = { k :: Int, s :: Int }

-- An element that echoes every feed, counts its instances and can be
-- fired per key.
type Probe i o =
  { p :: PUI Bare i o
  , fire :: Int -> Int -> Effect Unit
  , built :: Ref.Ref Int
  , fed :: Ref.Ref (Array Int)
  }

probe :: forall i o. (i -> Int) -> (i -> o) -> (i -> Int -> o) -> Effect (Probe i o)
probe key echo fired = do
  registry <- Ref.new Map.empty
  built <- Ref.new 0
  fed <- Ref.new []
  let
    p = fromHandles do
      liftEffect $ Ref.modify_ (_ + 1) built
      prop <- liftEffect $ Ref.new Nothing
      let emit o = Ref.read prop >>= \mp -> for_ mp (_ $ o)
      pure
        { toUser: \i -> do
            Ref.modify_ (_ <> [ key i ]) fed
            Ref.modify_ (Map.insert (key i) (emit <<< fired i)) registry
            emit (echo i)
        , fromUser: \k -> Ref.write (Just k) prop
        }
  pure { p, fire: \k n -> Ref.read registry >>= \m -> for_ (Map.lookup k m) (_ $ n), built, fed }

armedProbe :: Effect { p :: PUI Bare Slot [ picked :: Slot ], fire :: Int -> Int -> Effect Unit }
armedProbe = do
  registry <- Ref.new Map.empty
  let
    p = fromHandles do
      prop <- liftEffect $ Ref.new Nothing
      pure
        { toUser: \i -> Ref.modify_ (Map.insert i.k (\n -> Ref.read prop >>= \mp -> for_ mp (_ $ .picked (i { s = n })))) registry
        , fromUser: \k -> Ref.write (Just k) prop
        }
  pure { p, fire: \k n -> Ref.read registry >>= \m -> for_ (Map.lookup k m) (_ $ n) }

slotProbe :: Effect (Probe Slot Slot)
slotProbe = probe _.k identity (\item n -> item { s = n })

observed :: forall i o. PUI Bare i o -> Effect { feed :: i -> Effect Unit, outs :: Ref.Ref (Array o) }
observed m = do
  h <- bare $ handles m
  outs <- Ref.new []
  h.fromUser \o -> Ref.modify_ (_ <> [ o ]) outs
  pure { feed: h.toUser, outs }

slot :: Int -> Int -> Slot
slot k s = { k, s }

--------------------------------------------------------------------------------
-- A structure nested in itself
--------------------------------------------------------------------------------

type NodeRow r = ( id :: Int, size :: Int, inside :: Array Folder | r )

newtype Folder = Folder Node

derive instance Newtype Folder _
derive instance Eq Folder

instance Show Folder where
  show (Folder r) = show r

type Node = { | NodeRow () }

folder :: PUI Bare Node Node -> PUI Bare Node Node
folder own = own >>> stepped
  ( atArrayNested @"id" @"inside" @"sub" (edits @"edited" (defer \_ -> folder own))
      >>> action @"edited" kept (none :: PUI Bare [ started :: {}, ended :: {} ] {})
      >>> capture @"kept"
  )

kept :: { | NodeRow ( sub :: Node ) } -> Aff [ kept :: Node ]
kept { id, size, inside, sub } = pure $ .kept { id, size, inside: map (\held -> if (unwrap held).id == sub.id then wrap sub else held) inside }

node :: Int -> Int -> Array Folder -> Folder
node id size inside = Folder { id, size, inside }

chain :: Int -> Folder
chain depth = if depth == 0 then node 0 0 [] else node depth depth [ chain (depth - 1) ]

nested :: Effect Unit
nested = do
  do
    el <- probe _.id identity (\r n -> r { size = n })
    m <- observed (dimap unwrap wrap (folder el.p))
    m.feed (node 1 10 [ node 2 20 [ node 4 40 [] ], node 3 30 [] ])
    Ref.read el.fed >>= assertEqual "nested: each level is fed before the levels inside it" [ 1, 2, 4, 3 ]
    Ref.read m.outs >>= assertEqual "nested: a feed is answered once, whole" [ node 1 10 [ node 2 20 [ node 4 40 [] ], node 3 30 [] ] ]
    el.fire 4 99
    Ref.read m.outs <#> Array.last >>= assertEqual "nested: an emission three levels in is written back level by level, each level answering its own item"
      (Just (node 1 10 [ node 2 20 [ node 4 99 [] ], node 3 30 [] ]))
    Ref.read m.outs <#> Array.length >>= assertEqual "nested: and leaves the root once" 2
    m.feed (node 1 10 [ node 2 20 [ node 4 41 [], node 5 50 [] ] ])
    Ref.read el.built >>= assertEqual "nested: survivors kept at every level, one item built for the entrant" 5
    -- node 4 moves from under 2 to under 3: a different collection's key
    m.feed (node 1 10 [ node 2 20 [ node 5 50 [] ], node 3 30 [ node 4 41 [] ] ])
    Ref.read el.built >>= assertEqual "nested: a node moved to another parent is a leaver there and an entrant here" 7

  do
    el <- probe _.id identity (\r n -> r { size = n })
    m <- observed (dimap unwrap wrap (folder el.p))
    m.feed (chain 200)
    Ref.read el.built >>= assertEqual "nested: the definition unfolds as deep as the data" 201
    Ref.read m.outs >>= assertEqual "nested: and answers the feed once" [ chain 200 ]

type Shelf = { id :: Int, inside :: Array Slot }

type Case = { id :: Int, size :: Int, inside :: Array Boxed }

newtype Boxed = Boxed Slot

derive instance Newtype Boxed _
derive instance Eq Boxed

instance Show Boxed where
  show (Boxed r) = show r

laws :: Effect Unit
laws = do
  do
    plain <- slotProbe
    deferred <- slotProbe
    a <- observed (focusArray @"k" plain.p)
    b <- observed (focusArray @"k" (defer \_ -> deferred.p))
    for_ [ a, b ] \m -> m.feed [ slot 1 10, slot 2 20 ]
    plain.fire 2 7 *> deferred.fire 2 7
    for_ [ a, b ] \m -> m.feed [ slot 2 21 ]
    left <- Ref.read a.outs
    Ref.read b.outs >>= assertEqual "defer: defer (\\_ -> w) ≈ w" left
    Ref.read deferred.built >>= assertEqual "defer: built as often as the component it stands for" 2

  do
    onField <- armedProbe
    onNested <- armedProbe
    a <- observed (atArrayField @"k" @"inside" @"item" onField.p :: PUI Bare Shelf _)
    b <- observed (atArrayNested @"k" @"inside" @"item" onNested.p :: PUI Bare Case _)
    let
      shelf items = { id: 0, inside: items }
      boxed r = { id: r.id, size: 0, inside: map wrap r.inside }
      both items = a.feed (shelf items) *> b.feed (boxed (shelf items))
    both [ slot 1 10, slot 2 20 ]
    onField.fire 2 7 *> onNested.fire 2 7
    both [ slot 2 21, slot 3 30 ]
    onField.fire 3 9 *> onNested.fire 3 9
    left <- Ref.read a.outs <#> map (match { picked: \o -> { item: o.item, keys: map _.k o.inside } })
    right <- Ref.read b.outs <#> map (match { picked: \o -> { item: o.item, keys: map (_.k <<< unwrap) o.inside } })
    assertEqual "nested agreement: atArrayNested @l @t @n ≈ atArrayField @l @t @n up to the newtype" left right
    assertEqual "nested agreement: and the cases are an item's, beside the record fed" [ { item: slot 2 7, keys: [ 1, 2 ] }, { item: slot 3 9, keys: [ 2, 3 ] } ] right

assertEqual :: forall a. Eq a => Show a => String -> a -> a -> Effect Unit
assertEqual msg expected actual =
  when (expected /= actual) $
    void $ throw (msg <> ": expected " <> show expected <> " but got " <> show actual)

run :: Effect Unit
run = do
  laws
  nested
  log "Nested: a structure nested in itself (defer, atArrayNested)"
