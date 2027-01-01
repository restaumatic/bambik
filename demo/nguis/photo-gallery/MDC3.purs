module PhotoGallery.MDC3 (photoGallery) where

import Prelude ((#), ($), Unit)

import Effect (Effect)
import PhotoGallery (albumChoices, albumShots, darkroomNotes, developedShot, favoriteShots, isOpen, landscapesOpen, openAlbum)
import PUI (action, capture, closed, looped, stepped, with)
import PUI.Web (staticText, textAt)
import PUI.Web.MDC3 (body, displayMedium, divider, drawer, imageList, imagePane, indeterminateLinearProgress, labelSmall, list, listItem, pickList', topAppBar)
import QualifiedDo.Semigroupoid as Semigroupoid

photoGallery :: Effect Unit
photoGallery =
  body $
    topAppBar "Photo Gallery" $
      ( drawer { title: "Darkroom", subtitle: "photos drawn on the spot" }
        ( Semigroupoid.do
          ( Semigroupoid.do
            pickList' @"Album opened" @"name" @"opened" { selected: isOpen } albumChoices $ textAt @"name"
            indeterminateLinearProgress # action @"Album opened" openAlbum
            capture @"Album shown" ) # stepped
          divider $ Semigroupoid.do
            list @"note" darkroomNotes $ listItem $ textAt @"note"
            labelSmall $ staticText "Favorites"
            imageList @"shot" 2 favoriteShots $ imagePane developedShot )
        ( Semigroupoid.do
          displayMedium $ textAt @"album"
          imageList @"shot" 3 albumShots $ imagePane developedShot )
      ) # looped # with landscapesOpen # closed
