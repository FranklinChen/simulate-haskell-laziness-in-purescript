-- | Draws which thunks exist at one step, and what refers to what.
-- |
-- | ```text
-- | the list: evaluating   argument: evaluating   field: not evaluated
-- | [ fData o ]            [ MkData o ]           [ 10 ]
-- |         |                 ^     |                ^
-- |         +--- demand ------+     +----------------+
-- | ```
-- |
-- | The state and the value of each thunk come from the recording. What an
-- | unevaluated thunk contains comes from the description of the program. An arrow
-- | is highlighted while the thing at its start is waiting for the thunk at its end.
module Diagram
  ( Arrow
  , Box
  , BoxName(..)
  , arrowsAt
  , boxesAt
  , diagram
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (any, foldl, maximum, sum)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.String as String
import Data.String (Pattern(..), stripSuffix)
import Drawing (appearance, demand, faded, ink, label, rectangle, svg, translate)
import Markup (Markup, element, text, (:=))
import Programs (Piece(..))
import Replay (Snapshot, ThunkState(..))
import Run (Run)
import Trace (Thunk(..), thunkLabel)

-- | A box is a thunk, or the list that is being printed.
data BoxName
  = TheList
  | TheThunk Thunk

derive instance Eq BoxName

type Box = { name :: BoxName, state :: ThunkState, content :: Array Piece }

-- | From a pointer inside one box to another box. An active arrow carries demand.
type Arrow = { from :: BoxName, cell :: Int, to :: BoxName, active :: Boolean }

--------------------------------------------------------------------------------
-- What there is to see
--------------------------------------------------------------------------------

-- | The boxes at one step, the list first.
boxesAt :: Run -> Snapshot -> Array Box
boxesAt run snapshot = Array.cons list (map thunkBox run.program.thunks)
  where
  list =
    { name: TheList
    , state: listState snapshot
    , content:
        if snapshot.output == "" then run.program.list.expression else run.program.list.value
    }

  thunkBox { thunk, expression } =
    let
      state = maybe Waiting _.state (Array.find (\entry -> entry.thunk == thunk) snapshot.states)
    in
      { name: TheThunk thunk
      , state
      , content: case state of
          Evaluated value -> valuePieces value
          Waiting -> expression
          Evaluating -> expression
          Failed -> expression
      }

-- | There is no probe around the list. But its state follows from the recording:
-- | the first thing printed is its bracket, and that requires the list.
listState :: Snapshot -> ThunkState
listState snapshot
  | snapshot.output /= "" = Evaluated ""
  | any (\entry -> entry.state == Evaluating) snapshot.states = Evaluating
  | any (\entry -> entry.state == Failed) snapshot.states = Failed
  | any (\entry -> entry.state /= Waiting) snapshot.states = Evaluating
  | otherwise = Waiting

-- | In a recorded value, `_` stands for a field that has not been looked at.
valuePieces :: String -> Array Piece
valuePieces value = case stripSuffix (Pattern "_") value of
  Just constructor -> [ Code constructor, Pointer Field ]
  Nothing -> [ Code value ]

-- | All arrows between the boxes of one step.
arrowsAt :: Array Box -> Array Arrow
arrowsAt boxes = do
  box <- boxes
  let found = pointers box.content
  { cell, thunk } <- found
  target <- Array.filter (\other -> other.name == TheThunk thunk) boxes
  pure
    { from: box.name
    , cell
    , to: target.name
    -- A list that is already known can still ask for its elements, to print them. It
    -- prints them in order, so of two equal elements, the first one asks.
    , active: target.state == Evaluating
        && (box.name == TheList || box.state == Evaluating)
        && Array.find (\other -> other.thunk == thunk) found == Just { cell, thunk }
    }

-- | The pointers in a text, with their positions counted in characters.
pointers :: Array Piece -> Array { cell :: Int, thunk :: Thunk }
pointers = _.found <<< foldl add { cell: 0, found: [] }
  where
  add { cell, found } piece =
    { cell: cell + pieceLength piece
    , found: case piece of
        Code _ -> found
        Pointer thunk -> Array.snoc found { cell, thunk }
    }

pieceLength :: Piece -> Int
pieceLength = case _ of
  Code code -> String.length code
  Pointer _ -> 1

--------------------------------------------------------------------------------
-- Drawing it
--------------------------------------------------------------------------------

-- | The width of one character of code. The pictures force this width, so that the
-- | dots are in the right place whatever font the reader has.
cellWidth :: Int
cellWidth = 9

padding :: Int
padding = 12

gap :: Int
gap = 36

boxTop :: Int
boxTop = 22

boxHeight :: Int
boxHeight = 38

-- | Enough for the arrows, which run below the boxes.
height :: Int
height = 104

-- | The picture for one step, counted from zero.
diagram :: Int -> Run -> Markup
diagram step run = svg totalWidth height description $
  Array.concat (Array.mapWithIndex (drawArrow places) (arrowsAt boxes))
    <> Array.zipWith (drawBox previous) places boxes
  where
  boxes = maybe [] (boxesAt run) (Array.index run.snapshots step)
  previous = maybe [] (boxesAt run) (Array.index run.snapshots (step - 1))
  places = layout run
  totalWidth = sum (map _.width places) + gap * (Array.length places - 1)
  description = "What exists in " <> run.program.haskell <> " at step " <> show (step + 1)

type Place = { name :: BoxName, left :: Int, width :: Int }

-- | Boxes keep their places and sizes for the whole run, so that only what really
-- | changes appears to change.
layout :: Run -> Array Place
layout run = (foldl add { left: 0, places: [] } names).places
  where
  allBoxes = Array.concatMap (boxesAt run) run.snapshots
  names = Array.nubEq (map _.name allBoxes)

  add { left, places } name =
    let
      width = widthOf name
    in
      { left: left + width + gap, places: Array.snoc places { name, left, width } }

  widthOf name = max 176 $ 2 * padding + cellWidth * fromMaybe 0
    ( maximum
        (map (sum <<< map pieceLength <<< _.content) (Array.filter (\box -> box.name == name) allBoxes))
    )

drawBox :: Array Box -> Place -> Box -> Markup
drawBox previous place box = element "g" [ "class" := joinClasses ] [ translate place.left 0 parts ]
  where
  look = appearance box.state

  -- The style sheet animates boxes with these classes.
  joinClasses = "box" <> (if changed then " changed" else "") <> case box.state of
    Evaluating -> " evaluating"
    Failed -> " failed"
    Waiting -> ""
    Evaluated _ -> ""

  changed = case Array.find (\old -> old.name == box.name) previous of
    Just old -> old.state /= box.state || old.content /= box.content
    Nothing -> false

  parts =
    [ label { x: 0, y: 12, anchor: "start", size: 12, weight: "400", color: ink }
        (title <> ": " <> stateWords)
    , rectangle { x: 0, y: boxTop, width: place.width, height: boxHeight }
        ([ "fill" := look.fill, "stroke" := look.stroke, "rx" := "6" ] <> look.border)
    ] <> (foldl addPiece { cell: 0, drawn: [] } box.content).drawn

  title = case box.name of
    TheList -> "the list"
    TheThunk thunk -> thunkLabel thunk

  stateWords = case box.state of
    Evaluated _ -> "evaluated"
    _ -> look.words

  addPiece { cell, drawn } piece =
    { cell: cell + pieceLength piece
    , drawn: Array.snoc drawn case piece of
        Code code -> element "text"
          [ "x" := show (padding + cell * cellWidth)
          , "y" := show (boxTop + 24)
          , "font-size" := "14"
          , "fill" := look.ink
          , "xml:space" := "preserve"
          , "textLength" := show (String.length code * cellWidth)
          ]
          [ text code ]
        Pointer _ -> element "circle"
          [ "cx" := show (dotInside cell)
          , "cy" := show dotTop
          , "r" := "4"
          , "fill" := look.ink
          ]
          []
    }

-- | The center of a dot, measured from the left edge of its box.
dotInside :: Int -> Int
dotInside cell = padding + cell * cellWidth + cellWidth / 2

dotTop :: Int
dotTop = boxTop + boxHeight / 2

-- | A curve below the boxes, and an arrowhead that touches the target from below.
drawArrow :: Array Place -> Int -> Arrow -> Array Markup
drawArrow places index arrow = fromMaybe [] do
  source <- find arrow.from
  target <- find arrow.to
  let
    startX = source.left + dotInside arrow.cell
    -- Arrows to the same box end next to each other.
    endX = target.left + target.width / 2 + index * 18 - 9
    endY = boxTop + boxHeight + 3
    color = if arrow.active then demand else faded
    path = "M" <> point startX dotTop <> " C" <> point startX (height + 14) <> " "
      <> point endX (height + 14)
      <> " "
      <> point endX (endY + 7)
  pure
    [ element "path"
        [ "d" := path
        , "fill" := "none"
        , "stroke" := color
        , "stroke-width" := (if arrow.active then "3" else "1.5")
        , "class" := (if arrow.active then "demand" else "reference")
        ]
        []
    , element "path"
        [ "d" := ("M" <> point endX endY <> " L" <> point (endX - 5) (endY + 9) <> " L" <> point (endX + 5) (endY + 9) <> " Z")
        , "fill" := color
        ]
        []
    ]
  where
  find name = Array.find (\place -> place.name == name) places
  point x y = show x <> " " <> show y
