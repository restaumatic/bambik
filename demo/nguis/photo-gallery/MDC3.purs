module PhotoGallery.MDC3 (photoGallery) where

import Prelude ((#), ($), Unit)

import Effect (Effect)
import PhotoGallery (albumChoices, albumShots, developedShot, favoriteShots, isOpen, landscapesOpen, openAlbum)
import PUI (focusArrayOf, action, capture, closed, looped, stepped, with)
import PUI.Web (each, staticText, textAt)
import PUI.Web.MDC3 (body, displayMedium, divider, drawer, imageList, imageListItem, imagePane, indeterminateLinearProgress, labelSmall, list, listItem, listOf', topAppBar)
import QualifiedDo.Semigroupoid as Semigroupoid

photoGallery :: Effect Unit
photoGallery =
  body $
    topAppBar "Photo Gallery" $
      ( drawer { title: "Darkroom", subtitle: "photos drawn on the spot" }
        ( Semigroupoid.do
          ( Semigroupoid.do
            listOf' @"Album opened" @"name" @"opened" { selected: isOpen } albumChoices $ textAt @"name"
            indeterminateLinearProgress # action @"Album opened" openAlbum
            capture @"Album shown" ) # stepped
          divider $ Semigroupoid.do
            list $ Semigroupoid.do
              listItem $ staticText "Every photo is an SVG developed from its caption"
              listItem $ staticText "No network involved"
            labelSmall $ staticText "Favorites"
            imageList 2 $ each favoriteShots imageListItem )
        ( Semigroupoid.do
          displayMedium $ textAt @"album"
          imageList 3 $ imagePane developedShot # focusArrayOf @"shot" albumShots )
      ) # looped # with landscapesOpen # closed
