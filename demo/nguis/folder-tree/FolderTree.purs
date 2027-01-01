module FolderTree (Folder, FolderRow, Holding, Subfolder(..), addInside, home, keepSubfolder, removeSubfolder, treeLine) where

import Prelude (map, max, pure, show, ($), (+), (/=), (<>), (==))

import Data.Array (filter, foldl, snoc)
import Data.Newtype (class Newtype, unwrap, wrap)
import Effect.Aff (Aff)
import Record.Extra (pick)

-- | A folder: its name and the folders inside it. `id` tells it from the
-- | folders beside it, and from no others.
type FolderRow r = ( "Name" :: String, id :: Int, inside :: Array Subfolder | r )

type Folder = { | FolderRow () }

-- | A folder held inside another. A folder holds folders, so its type
-- | contains itself, which is written as a newtype.
newtype Subfolder = Subfolder Folder

derive instance Newtype Subfolder _

-- | A folder with one of the folders inside it, as that one is now.
type Holding = { | FolderRow ( subfolder :: Folder ) }

-- | The tree the app opens with.
home :: Folder
home = folder 1 "home"
  [ folder 1 "docs" [ folder 1 "taxes" [ folder 1 "2026" [] ], folder 2 "letters" [] ]
  , folder 2 "music" []
  ]
  where
  folder id name inside = { id, "Name": name, inside: map wrap inside }

-- | A new folder appears inside this one, last, named after its place.
addInside :: Folder -> Aff [ "Folder changed" :: Folder ]
addInside folder@{ inside } = pure $ ."Folder changed" $
  folder { inside = snoc inside (wrap { id, "Name": "folder " <> show id, inside: [] }) }
  where
  id = 1 + foldl (\highest sub -> max highest (unwrap sub).id) 0 inside

-- | A folder inside this one has changed: it is kept as it is now, where it was.
keepSubfolder :: Holding -> Aff [ "Folder changed" :: Folder ]
keepSubfolder holding@{ subfolder, inside } = pure $ ."Folder changed" $
  pick holding { inside = map (\sub -> if (unwrap sub).id == subfolder.id then wrap subfolder else sub) inside }

-- | A folder inside this one is gone, with everything inside it.
removeSubfolder :: Holding -> Aff [ "Folder changed" :: Folder ]
removeSubfolder holding@{ subfolder, inside } = pure $ ."Folder changed" $
  pick holding { inside = filter (\sub -> (unwrap sub).id /= subfolder.id) inside }

-- | How many folders the tree holds, this one counted, and how deep it goes.
treeLine :: Folder -> String
treeLine folder = counted (size folder) <> ", " <> show (depth folder) <> " deep"
  where
  counted n = if n == 1 then "1 folder" else show n <> " folders"
  size { inside } = foldl (\n sub -> n + size (unwrap sub)) 1 inside
  depth { inside } = 1 + foldl (\deepest sub -> max deepest (depth (unwrap sub))) 0 inside
