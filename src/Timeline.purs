-- | Draws a replayed trace as an SVG timeline.
-- |
-- | Time runs from left to right, one column for each step. Every thunk has a row
-- | showing its state, and the bottom row shows what was printed at each step:
-- |
-- | ```text
-- |                 1               2            3          4
-- | argument   not evaluated   evaluating     MkData _ ..........
-- | field      not evaluated ....................................
-- | printed                                              [1,
-- | ```
-- |
-- | Colors are repeated in words, so that nothing depends on seeing them.
module Timeline
  ( Run
  , comparison
  , frame
  ) where

import Prelude

import Data.Array as Array
import Data.Array.NonEmpty (NonEmptyArray)
import Data.Array.NonEmpty as NonEmpty
import Data.Foldable (foldl, maximum, sum)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String (joinWith)
import Markup (Attribute, Markup, element, text, (:=))
import Replay (Snapshot, ThunkState(..))
import Trace (Thunk, thunkLabel)

-- | A program together with its replay.
type Run = { haskell :: String, thunks :: Array Thunk, snapshots :: Array Snapshot }

--------------------------------------------------------------------------------
-- Measurements, in SVG units
--------------------------------------------------------------------------------

margin :: Int
margin = 16

-- | Space for the row labels.
labelWidth :: Int
labelWidth = 84

columnWidth :: Int
columnWidth = 116

rowHeight :: Int
rowHeight = 38

-- | The height of the colored band within a row.
bandHeight :: Int
bandHeight = 28

-- | Space for the step numbers.
numbersHeight :: Int
numbersHeight = 24

-- | Space for the program's source above its timeline.
titleHeight :: Int
titleHeight = 30

-- | The left edge of a column, counted from zero.
columnLeft :: Int -> Int
columnLeft column = labelWidth + column * columnWidth

runWidth :: Run -> Int
runWidth run = columnLeft (Array.length run.snapshots)

-- | Step numbers, one row for each thunk, and the row of printed text.
runHeight :: Run -> Int
runHeight run = numbersHeight + rowHeight * (Array.length run.thunks + 1)

--------------------------------------------------------------------------------
-- Whole pictures
--------------------------------------------------------------------------------

-- | The timeline up to and including one step, counted from zero. Later columns
-- | are empty, so that the reader can predict what comes next.
frame :: Int -> Run -> Markup
frame step run = svg (runWidth run) (runHeight run) description [ timeline step run ]
  where
  description = "Timeline of " <> run.haskell <> " up to step " <> show (step + 1)

-- | Complete timelines, one above another, each below its source.
comparison :: String -> Array Run -> Markup
comparison description runs = svg width height description (foldl place { top: 0, drawn: [] } runs).drawn
  where
  width = fromMaybe 0 (maximum (map runWidth runs))
  height = sum (map blockHeight runs)

  blockHeight :: Run -> Int
  blockHeight run = titleHeight + runHeight run + margin

  place :: { top :: Int, drawn :: Array Markup } -> Run -> { top :: Int, drawn :: Array Markup }
  place { top, drawn } run =
    { top: top + blockHeight run
    , drawn: Array.snoc drawn $ translate 0 top
        [ label { x: 0, y: 18, anchor: "start", size: 15, weight: "600", color: ink } run.haskell
        , translate 0 titleHeight [ timeline (Array.length run.snapshots - 1) run ]
        ]
    }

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
-- One timeline
--------------------------------------------------------------------------------

timeline :: Int -> Run -> Markup
timeline step run = element "g" [] $
  Array.mapWithIndex (stepNumber step) run.snapshots
    <> Array.concat (Array.mapWithIndex thunkRow run.thunks)
    <> printedRow
  where
  -- The part of the story told so far.
  visible :: Array Snapshot
  visible = Array.take (step + 1) run.snapshots

  thunkRow :: Int -> Thunk -> Array Markup
  thunkRow row thunk =
    [ rowLabel (rowTop row) (thunkLabel thunk) ]
      <> bands (rowTop row) (Array.group (Array.mapMaybe (stateOf thunk) visible))

  printedRow :: Array Markup
  printedRow =
    [ rowLabel top "printed"
    , rectangle
        { x: labelWidth, y: top, width: runWidth run - labelWidth, height: bandHeight }
        [ "fill" := terminal, "rx" := "4" ]
    ] <> Array.concat (Array.mapWithIndex printedText visible)
    where
    top = rowTop (Array.length run.thunks)

    printedText :: Int -> Snapshot -> Array Markup
    printedText column snapshot = case snapshot.printed of
      Nothing -> []
      Just output ->
        [ label
            { x: columnLeft column + 10
            , y: top + 19
            , anchor: "start"
            , size: 14
            , weight: "600"
            , color: paper
            }
            output
        ]

rowTop :: Int -> Int
rowTop row = numbersHeight + row * rowHeight

stateOf :: Thunk -> Snapshot -> Maybe ThunkState
stateOf thunk snapshot =
  map _.state (Array.find (\entry -> entry.thunk == thunk) snapshot.states)

-- | The number above a column. The current step is emphasized.
stepNumber :: Int -> Int -> Snapshot -> Markup
stepNumber step column _ =
  label
    { x: columnLeft column + columnWidth / 2
    , y: 12
    , anchor: "middle"
    , size: 12
    , weight: if column == step then "700" else "400"
    , color: if column == step then ink else faded
    }
    (show (column + 1))

rowLabel :: Int -> String -> Markup
rowLabel top = label
  { x: 0, y: top + 19, anchor: "start", size: 13, weight: "400", color: ink }

-- | One band for each stretch of steps in which the state stays the same.
bands :: Int -> Array (NonEmptyArray ThunkState) -> Array Markup
bands top stretches = (foldl add { column: 0, drawn: [] } stretches).drawn
  where
  add { column, drawn } stretch =
    { column: column + NonEmpty.length stretch
    , drawn: Array.snoc drawn (band top column (NonEmpty.length stretch) (NonEmpty.head stretch))
    }

band :: Int -> Int -> Int -> ThunkState -> Markup
band top column columns state = element "g" []
  [ rectangle
      { x: columnLeft column + 1, y: top, width: columns * columnWidth - 2, height: bandHeight }
      ([ "fill" := look.fill, "stroke" := look.stroke, "rx" := "4" ] <> look.border)
  , label
      { x: columnLeft column + 10, y: top + 18, anchor: "start", size: 12, weight: "400", color: look.ink }
      look.words
  ]
  where
  look = appearance state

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
