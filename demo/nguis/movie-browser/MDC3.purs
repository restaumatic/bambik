module MovieBrowser.MDC3 (movieBrowser) where

import Prelude ((#), ($), Unit)

import Data.Profunctor.Row.VariantToVariant as OneOf
import Effect (Effect)
import MovieBrowser (favoritesLine, listingLine, movieCatalogue, visibleMovies)
import PUI (closed, looped, with)
import PUI.Web (text)
import PUI.Web.HTML (span)
import PUI.Web.MDC3 (body, chipSet, elevation1, filterChip, iconToggle, listItem, listWithin, tab, tabBar, titleMedium)
import QualifiedDo.Semigroupoid as Semigroupoid

movieBrowser :: Effect Unit
movieBrowser =
  body $ Semigroupoid.do
    tabBar @"Category" $ OneOf.do
      tab @"All"
      tab @"Action"
      tab @"Drama"
      tab @"Comedy"
    chipSet $ Semigroupoid.do
      filterChip @"Classic"
      filterChip @"Cult"
      filterChip @"Oscar"
    elevation1 $ titleMedium $ text favoritesLine
    listWithin @"title" @"movies" visibleMovies $
      listItem $ Semigroupoid.do
        span $ text listingLine
        iconToggle @"Favorite" { onIcon: "star", offIcon: "star_border" }
  # looped # with movieCatalogue # closed
