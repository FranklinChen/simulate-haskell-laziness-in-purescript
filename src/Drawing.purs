-- | The shapes and colors that all pictures share.
module Drawing
  ( Appearance
  , LabelStyle
  , appearance
  , demand
  , faded
  , ink
  , label
  , margin
  , paper
  , rectangle
  , svg
  , terminal
  , translate
  ) where

import Prelude

import Data.String (joinWith)
import Markup (Attribute, Markup, element, text, (:=))
import Replay (ThunkState(..))

-- | The space around a picture.
margin :: Int
margin = 16

-- | The outer element. The picture brings its own background, so that it can be
-- | read on a dark page as well.
svg :: Int -> Int -> String -> Array Markup -> Markup
svg width height description children =
  element "svg"
    [ "xmlns" := "http://www.w3.org/2000/svg"
    , "viewBox" := joinWith " " (map show [ 0, 0, fullWidth, fullHeight ])
    , "width" := show fullWidth
    , "height" := show fullHeight
    , "role" := "img"
    , "aria-label" := description
    , "font-family" := "ui-monospace, SFMono-Regular, Menlo, Consolas, monospace"
    ]
    [ rectangle { x: 0, y: 0, width: fullWidth, height: fullHeight } [ "fill" := paper, "rx" := "8" ]
    , translate margin margin children
    ]
  where
  fullWidth = width + 2 * margin
  fullHeight = height + 2 * margin

--------------------------------------------------------------------------------
-- The states of a thunk
--------------------------------------------------------------------------------

-- | How a state looks. The words repeat what the color says.
type Appearance =
  { fill :: String, stroke :: String, ink :: String, border :: Array Attribute, words :: String }

appearance :: ThunkState -> Appearance
appearance = case _ of
  Waiting ->
    { fill: paper, stroke: "#8b93a1", ink: "#5b6472", border: [ "stroke-dasharray" := "4 3" ], words: "not evaluated" }
  Evaluating ->
    { fill: "#ffd666", stroke: "#b98900", ink, border: [], words: "evaluating" }
  Evaluated value ->
    { fill: "#cfe8ff", stroke: "#2f74b5", ink, border: [], words: value }
  Failed ->
    { fill: "#b3261e", stroke: "#7d1a15", ink: paper, border: [], words: "crash" }

--------------------------------------------------------------------------------
-- Colors and shapes
--------------------------------------------------------------------------------

ink :: String
ink = "#1b2330"

-- | The color of an arrow while something is being asked for.
demand :: String
demand = "#b98900"

faded :: String
faded = "#6b7380"

paper :: String
paper = "#ffffff"

terminal :: String
terminal = "#1b2330"

rectangle :: { x :: Int, y :: Int, width :: Int, height :: Int } -> Array Attribute -> Markup
rectangle { x, y, width, height } attributes =
  element "rect"
    ([ "x" := show x, "y" := show y, "width" := show width, "height" := show height ] <> attributes)
    []

type LabelStyle =
  { x :: Int, y :: Int, anchor :: String, size :: Int, weight :: String, color :: String }

label :: LabelStyle -> String -> Markup
label style content =
  element "text"
    [ "x" := show style.x
    , "y" := show style.y
    , "text-anchor" := style.anchor
    , "font-size" := show style.size
    , "font-weight" := style.weight
    , "fill" := style.color
    ]
    [ text content ]

translate :: Int -> Int -> Array Markup -> Markup
translate x y = element "g" [ "transform" := ("translate(" <> show x <> " " <> show y <> ")") ]
