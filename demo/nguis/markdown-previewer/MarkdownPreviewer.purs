module MarkdownPreviewer (Block, Document, Item, Run, documentBlocks, welcomeDocument) where

import Prelude (not, otherwise, (&&), (+), (/=), (<#>), (<<<), (<>), (==), (>), (||))

import Data.Array (any, cons, mapWithIndex, span, uncons)
import Data.Maybe (Maybe(..), isJust)
import Data.String (Pattern(..), split, trim)
import Data.String.CodeUnits (drop, indexOf, length, stripPrefix, take)
import Data.String.Common (joinWith)

type Document = { "Source" :: String }

-- One block of the document, at its place among the blocks: its kind,
-- the runs of its text, and for a bullet list its items.
type Block =
  { at :: Int
  , kind :: [ bullets :: {}, h1 :: {}, h2 :: {}, h3 :: {}, paragraph :: {}, quote :: {} ]
  , runs :: Array Run
  , items :: Array Item
  }

-- One item of a bullet list, at its place in the list.
type Item = { at :: Int, runs :: Array Run }

-- One run of text in one style, at its place in its line.
type Run = { at :: Int, style :: [ bold :: {}, code :: {}, italic :: {}, plain :: {} ], text :: String }

welcomeDocument :: Document
welcomeDocument =
  { "Source": """# Markdown Previewer

## What it does

Type markdown on the left, see it rendered on the right.

### Supported constructs

This paragraph shows **bold**, *italic* and `inline code` text.

- headings, three levels
- bullet lists like this one
- blank-line-separated paragraphs

> Blockquotes work too - and raw HTML like <b>this</b> stays literal text.
"""
  }

documentBlocks :: Document -> Array Block
documentBlocks document = mapWithIndex (\at block -> { at, kind: block.kind, runs: block.runs, items: block.items })
  (blocks (split (Pattern "\n") document."Source"))

blocks :: Array String -> Array { kind :: [ bullets :: {}, h1 :: {}, h2 :: {}, h3 :: {}, paragraph :: {}, quote :: {} ], runs :: Array Run, items :: Array Item }
blocks ls = case uncons ls of
  Nothing -> []
  Just { head: l, tail }
    | trim l == "" -> blocks tail
    | Just t <- stripPrefix (Pattern "### ") l -> cons { kind: .h3 {}, runs: runsOf t, items: [] } (blocks tail)
    | Just t <- stripPrefix (Pattern "## ") l -> cons { kind: .h2 {}, runs: runsOf t, items: [] } (blocks tail)
    | Just t <- stripPrefix (Pattern "# ") l -> cons { kind: .h1 {}, runs: runsOf t, items: [] } (blocks tail)
    | isBullet l ->
      let grouped = span isBullet (cons l tail)
      in cons { kind: .bullets {}, runs: [], items: mapWithIndex (\at item -> { at, runs: runsOf (dropMarker item) }) grouped.init } (blocks grouped.rest)
    | isQuote l ->
      let grouped = span isQuote (cons l tail)
      in cons { kind: .quote {}, runs: runsOf (joinWith " " (grouped.init <#> dropMarker)), items: [] } (blocks grouped.rest)
    | otherwise ->
      let grouped = span isPlainLine (cons l tail)
      in cons { kind: .paragraph {}, runs: runsOf (joinWith " " grouped.init), items: [] } (blocks grouped.rest)

isBullet :: String -> Boolean
isBullet = isJust <<< stripPrefix (Pattern "- ")

isQuote :: String -> Boolean
isQuote = isJust <<< stripPrefix (Pattern "> ")

dropMarker :: String -> String
dropMarker = drop 2

isHeading :: String -> Boolean
isHeading l = any (\marker -> isJust (stripPrefix (Pattern marker) l)) [ "# ", "## ", "### " ]

isPlainLine :: String -> Boolean
isPlainLine l = trim l /= "" && not (isHeading l || isBullet l || isQuote l)

runsOf :: String -> Array Run
runsOf line = mapWithIndex (\at run -> { at, style: run.style, text: run.text }) (parseInlines line)

parseInlines :: String -> Array { style :: [ bold :: {}, code :: {}, italic :: {}, plain :: {} ], text :: String }
parseInlines s
  | s == "" = []
  | otherwise = case earliestSpan s of
    Nothing -> [ { style: .plain {}, text: s } ]
    Just { at, open, close, style } ->
      let afterOpen = drop (at + length open) s
          before = if at > 0 then [ { style: .plain {}, text: take at s } ] else []
      in case indexOf (Pattern close) afterOpen of
        Just end | end > 0 ->
          before <> cons { style, text: take end afterOpen } (parseInlines (drop (end + length close) afterOpen))
        _ ->
          before <> cons { style: .plain {}, text: open } (parseInlines afterOpen)

earliestSpan
  :: String
  -> Maybe { at :: Int, open :: String, close :: String, style :: [ bold :: {}, code :: {}, italic :: {}, plain :: {} ] }
earliestSpan s = pick (candidate "**" "**" (.bold {})) (pick (candidate "*" "*" (.italic {})) (candidate "`" "`" (.code {})))
  where
  candidate open close style = indexOf (Pattern open) s <#> \at -> { at, open, close, style }
  pick ma mb = case ma, mb of
    Just a, Just b -> Just (if a.at > b.at then b else a)
    Just a, Nothing -> Just a
    Nothing, mb' -> mb'
