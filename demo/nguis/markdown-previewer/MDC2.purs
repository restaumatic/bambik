module MarkdownPreviewer.MDC2 (markdownPreviewer) where

import Prelude (Unit, (#), ($), (>>>))

import Effect (Effect)
import MarkdownPreviewer (Run, documentBlocks, welcomeDocument)
import PUI (PUI, focusArrayField, focusArrayOf, closed, looped, with)
import PUI.Web (Web, inCaseAt, textAt, (:=))
import PUI.Web.HTML (blockquote, code, em, h1, h2, h3, li, p, strong, ul)
import PUI.Web.MDC2 (body, filledTextArea, layoutCell, layoutGrid)
import QualifiedDo.Semigroupoid as Semigroupoid

markdownPreviewer :: Effect Unit
markdownPreviewer =
  body $ layoutGrid $ Semigroupoid.do
    layoutCell 6 $ filledTextArea @"Source" { columns: 60, rows: 24 }
    layoutCell 6 $
      ( Semigroupoid.do
        ( h1 $ run # focusArrayField @"at" @"runs" ) # inCaseAt @"h1" @"kind"
        ( h2 $ run # focusArrayField @"at" @"runs" ) # inCaseAt @"h2" @"kind"
        ( h3 $ run # focusArrayField @"at" @"runs" ) # inCaseAt @"h3" @"kind"
        ( p $ run # focusArrayField @"at" @"runs" ) # inCaseAt @"paragraph" @"kind"
        ( ul $ ( li $ run # focusArrayField @"at" @"runs" ) # focusArrayField @"at" @"items" ) # inCaseAt @"bullets" @"kind"
        ( blockquote >>> "style" := "border-left: 4px solid #ccc; margin-left: 0; padding-left: 12px; color: #555;" $ run # focusArrayField @"at" @"runs" ) # inCaseAt @"quote" @"kind"
      ) # focusArrayOf @"at" documentBlocks
  # looped # with welcomeDocument # closed

run :: PUI Web Run Run
run = Semigroupoid.do
  textAt @"text" # inCaseAt @"plain" @"style"
  ( strong $ textAt @"text" ) # inCaseAt @"bold" @"style"
  ( em $ textAt @"text" ) # inCaseAt @"italic" @"style"
  ( code >>> "style" := "background: #f0f0f0; padding: 1px 4px; border-radius: 3px;" $ textAt @"text" ) # inCaseAt @"code" @"style"
