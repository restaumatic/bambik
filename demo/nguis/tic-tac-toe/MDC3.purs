module TicTacToe.MDC3 (ticTacToe) where

import Prelude ((#), ($), (<>), (>>>), Unit)

import Data.Profunctor.Row.RecordToVariant as Interaction
import Data.Profunctor.Row.VariantToVariant as Transaction
import Data.Profunctor.Row.VariantToRecord as Conclusion
import Data.Variant (match)
import Effect (Effect)
import PUI (action, capture, closed, gatheredOf, looped, stepped, with)
import PUI.Web (attrWith, inCase, staticText, text, (:=))
import PUI.Web.HTML (div)
import PUI.Web.MDC3 (body, button', headlineSmall, indeterminateLinearProgress, tile)
import QualifiedDo.Semigroupoid as Semigroupoid
import TicTacToe (cellMark, cells, claimCell, gameOutcome, openingPosition, startOver, toMoveLine, wonLine)

ticTacToe :: Effect Unit
ticTacToe =
  body $ Semigroupoid.do
    ( headlineSmall $ text wonLine ) # inCase @"won" gameOutcome
    ( headlineSmall $ staticText "Draw" ) # inCase @"drawn" gameOutcome
    ( headlineSmall $ text toMoveLine ) # inCase @"toMove" gameOutcome
    ( Semigroupoid.do
      Interaction.do
        div >>> "style" := "display: grid; grid-template-columns: repeat(3, 72px); gap: 4px; width: max-content; margin-bottom: 10px;" $
          ( tile @"Cell claimed" $ text cellMark ) # attrWith "style" cellFace # gatheredOf @"key" @"claimed" cells
        button' @"New game" { icon: "replay" }
      Transaction.do
        indeterminateLinearProgress # action @"Cell claimed" claimCell
        indeterminateLinearProgress # action @"New game" startOver
      Conclusion.do
        capture @"Move played"
        capture @"Game restarted" ) # stepped
  # looped # with openingPosition # closed

cellFace
  :: { key :: Int
     , line :: [ plain :: {}, winning :: {} ]
     , mark :: [ free :: {}, o :: {}, x :: {} ]
     }
  -> String
cellFace { line } = cellStyle <> match { winning: \_ -> "background: #a5d6a7;", plain: \_ -> "background: #eceff1;" } line

cellStyle :: String
cellStyle =
  "height: 72px; display: flex; align-items: center; justify-content: center; "
    <> "font-size: 40px; font-family: Roboto, sans-serif; cursor: pointer; border-radius: 4px; "
