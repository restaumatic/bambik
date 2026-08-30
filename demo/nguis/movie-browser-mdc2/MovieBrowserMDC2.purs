module MovieBrowserMDC2 (movieBrowserMDC2) where

import Prelude ((#), ($), Unit, show, (<<<))

import Data.Variant (match)
import Effect (Effect)
import MovieBrowserLogic (favoriteMark, favorites, markFavorite, movieCatalogue, ratingLine, ratingText, resultCountText, visibleMovies)
import PUI (foreach, muted, mvu, projection, toCase, updated)
import PUI.Web (choice)
import PUI.Web.HTML (body, clWhen, shown, shownWhen, span, staticChrome, staticText, text, textAs)
import PUI.Web.MDC2 (card, chipSet, elevation1, elevation10, filterChip, iconToggle, list, listItem, subtitle1, tabBar)
import QualifiedDo.Category as Category
import Data.Profunctor.Row.RecordToRecord as RecordToRecord

movieBrowserMDC2 :: Effect Unit
movieBrowserMDC2 =
  body $
    elevation10 $
      card $ ( Category.do
          tabBar @"category"
            [ choice @"All", choice @"Action", choice @"Drama", choice @"Comedy" ]
          chipSet ( Category.do
              filterChip @"Classic" {}
              filterChip @"Cult" {}
              filterChip @"Oscar" {} )
          ( elevation1 $ subtitle1 $ RecordToRecord.do
              textAs @"resultCountText" resultCountText
              staticChrome " favorite" ) # shownWhen @"sole" favorites
          ( elevation1 $ subtitle1 $ RecordToRecord.do
              textAs @"resultCountText" resultCountText
              staticChrome " favorites" ) # shownWhen @"several" favorites
          list $
            ( clWhen _."Favorite" "mdc-deprecated-list-item--selected"
                $ listItem $ ( Category.do
                    ( RecordToRecord.do
                        span (text @"title")
                        span (text @"year") # projection show
                        span ( RecordToRecord.do
                            staticChrome "★ "
                            textAs @"ratingLine" ratingLine ) ) # shown
                    iconToggle @"Favorite" { onIcon: "star", offIcon: "star_border" } ) ) # foreach @"title" visibleMovies # toCase @"favored" favoriteMark # updated (match { favored: markFavorite })
      ) # mvu movieCatalogue
