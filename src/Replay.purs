-- | Turns a trace into the sequence of situations that a reader steps through.
module Replay
  ( Snapshot
  , ThunkState(..)
  , replay
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (any)
import Data.Generic.Rep (class Generic)
import Data.Maybe (Maybe(..))
import Data.Show.Generic (genericShow)
import Data.String (Pattern(..), joinWith, stripSuffix)
import Trace (Ending(..), Event(..), Thunk(..), Trace)

-- | What has become of a thunk so far.
data ThunkState
  = Waiting -- ^ not evaluated; perhaps it never will be
  | Evaluating -- ^ started, but not finished
  | Evaluated String -- ^ replaced by this value
  | Failed -- ^ crashed

derive instance Eq ThunkState
derive instance Generic ThunkState _

instance Show ThunkState where
  show = genericShow

-- | The situation after one event.
type Snapshot =
  { states :: Array { thunk :: Thunk, state :: ThunkState }
  , printed :: Maybe String -- ^ the text that this event printed, if any
  , output :: String -- ^ everything printed so far
  , caption :: String -- ^ the event in words, with code between backticks
  }

-- | One snapshot for the start, then one after each event.
replay :: Array Thunk -> Trace -> Array Snapshot
replay thunks trace =
  addEnding trace.ending (Array.cons start (Array.scanl next start trace.events))
  where
  start :: Snapshot
  start =
    { states: map { thunk: _, state: Waiting } thunks
    , printed: Nothing
    , output: ""
    , caption: "Nothing has been evaluated yet. Now we ask to print the list."
    }

-- | The situation that an event leads to.
next :: Snapshot -> Event -> Snapshot
next before event = case event of
  Began thunk ->
    { states: become thunk Evaluating
    , printed: Nothing
    , output: before.output
    , caption: case thunksThatAre Evaluating before of
        -- Printing asks for the list itself first, and only then for its elements.
        [] | before.output == "" ->
          "Nothing can be printed until we know the list, and that depends on "
            <> inWords thunk
            <> ". So its evaluation begins."
        [] -> "Printing the next element needs " <> inWords thunk <> ", so its evaluation begins."
        waiting -> "Evaluating " <> listInWords waiting <> " requires " <> inWords thunk
          <> ", so that is evaluated too."
    }
  Returned thunk value ->
    { states: become thunk (Evaluated value)
    , printed: Nothing
    , output: before.output
    , caption: "The result is `" <> value <> "`. " <> case stripSuffix (Pattern "_") value of
        Just _ -> "The `_` stands for the field, which is still not evaluated."
        Nothing -> "It is remembered, so " <> inWords thunk <> " is never evaluated again."
    }
  Threw thunk ->
    { states: become thunk Failed
    , printed: Nothing
    , output: before.output
    , caption:
        if any (\entry -> entry.state == Failed) before.states then
          "The crash passes on to " <> inWords thunk <> ", which was waiting for the result."
        else "Evaluating " <> inWords thunk <> " crashes, because it is undefined."
    }
  Printed text ->
    { states: before.states
    , printed: Just text
    , output: before.output <> text
    , caption: "Now `" <> text <> "` can be printed, without evaluating any other thunk shown here."
    }
  where
  become :: Thunk -> ThunkState -> Array { thunk :: Thunk, state :: ThunkState }
  become thunk state = before.states <#> \entry ->
    if entry.thunk == thunk then entry { state = state } else entry

-- | Complete the last caption with how the program ended.
addEnding :: Ending -> Array Snapshot -> Array Snapshot
addEnding ending snapshots = case Array.unsnoc snapshots of
  Nothing -> snapshots
  Just { init, last } -> Array.snoc init last { caption = last.caption <> " " <> summary last }
  where
  summary :: Snapshot -> String
  summary last = case ending of
    Crashed _ -> "The program ends here."
    Finished -> case thunksThatAre Waiting last of
      [] -> "The list is complete."
      unused -> "The list is complete, and nothing ever needed " <> listInWords unused <> "."

thunksThatAre :: ThunkState -> Snapshot -> Array Thunk
thunksThatAre state snapshot =
  map _.thunk (Array.filter (\entry -> entry.state == state) snapshot.states)

inWords :: Thunk -> String
inWords = case _ of
  Argument -> "the argument"
  Field -> "the field"
  Variable -> "`n`"

listInWords :: Array Thunk -> String
listInWords = joinWith " or " <<< map inWords
