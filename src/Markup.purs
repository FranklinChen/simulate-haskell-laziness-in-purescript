-- | A minimal typed model of HTML and SVG documents. Building a tree and
-- | rendering it once, at the end, means that escaping cannot be forgotten.
module Markup
  ( Attribute
  , Markup
  , attribute
  , element
  , prose
  , render
  , renderAll
  , text
  , (:=)
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldMap)
import Data.Int (odd)
import Data.String (Pattern(..), Replacement(..), replaceAll, split)

-- | An element with its attributes and children, or plain text.
data Markup
  = Element String (Array Attribute) (Array Markup)
  | Text String

-- | A name and its value.
data Attribute = Attribute String String

attribute :: String -> String -> Attribute
attribute = Attribute

infix 4 attribute as :=

element :: String -> Array Attribute -> Array Markup -> Markup
element = Element

text :: String -> Markup
text = Text

-- | A sentence in which backticks mark code, as in Markdown. Splitting at the
-- | backticks leaves the code in the pieces with odd positions.
prose :: String -> Array Markup
prose = Array.mapWithIndex piece <<< split (Pattern "`")
  where
  piece position content
    | odd position = element "code" [] [ text content ]
    | otherwise = text content

-- | Convert to source text. An element without children is written `<name />`,
-- | which suits SVG and HTML's void elements, such as `input`. Other HTML elements
-- | must therefore have children.
render :: Markup -> String
render = case _ of
  Text content -> escape content
  Element name attributes children ->
    "<" <> name <> foldMap renderAttribute attributes <> case children of
      [] -> " />"
      _ -> ">" <> foldMap render children <> "</" <> name <> ">"

renderAll :: Array Markup -> String
renderAll = foldMap render

renderAttribute :: Attribute -> String
renderAttribute (Attribute name value) = " " <> name <> "=\"" <> escape value <> "\""

-- | Replace the characters that have a special meaning. `&` must come first, or
-- | it would damage the replacements for the others.
escape :: String -> String
escape =
  replaceAll (Pattern "&") (Replacement "&amp;")
    >>> replaceAll (Pattern "<") (Replacement "&lt;")
    >>> replaceAll (Pattern ">") (Replacement "&gt;")
    >>> replaceAll (Pattern "\"") (Replacement "&quot;")
