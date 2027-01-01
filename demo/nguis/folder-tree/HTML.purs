module FolderTree.HTML (folderTree) where

import Prelude ((#), ($), Unit)

import Control.Lazy (defer)
import Data.Profunctor.Row.RecordToVariant as AnyOf
import Data.Profunctor.Row.VariantToVariant as OneOf
import Effect (Effect)
import FolderTree (Folder, addInside, home, keepSubfolder, removeSubfolder, treeLine)
import PUI (PUI, action, capture, closed, edits, looped, stepped, with)
import PUI.Web (Web, staticText, text)
import PUI.Web.HTML (body, button, div, h3, indeterminateLinearProgress, input, li, p, section, ulNested)
import QualifiedDo.Semigroupoid as Semigroupoid

folderTree :: Effect Unit
folderTree =
  body $ div $ Semigroupoid.do
    h3 $ staticText "Folders"
    p $ text treeLine
    section $ folder
  # looped # with home # closed

folder :: PUI Web Folder Folder
folder =
  Semigroupoid.do
    input @"Name" "text"
    ( Semigroupoid.do
      AnyOf.do
        button @"New folder inside"
        ulNested @"id" @"inside" @"subfolder" $ li $ AnyOf.do
          button @"Remove"
          defer (\_ -> folder) # edits @"Subfolder edited"
      OneOf.do
        indeterminateLinearProgress # action @"New folder inside" addInside
        indeterminateLinearProgress # action @"Subfolder edited" keepSubfolder
        indeterminateLinearProgress # action @"Remove" removeSubfolder
      capture @"Folder changed" ) # stepped
