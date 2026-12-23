-- | Tests for the recordings and their replay, from which the pictures are made.
-- |
-- | That the recordings agree with real Haskell is checked separately, by
-- | comparing `docs/traces.txt` with the output of `haskell/Reference.hs`.
module Test.TraceTest (tests) where

import Prelude

import Data.Array as Array
import Data.Foldable (all, for_)
import Data.Lazy (Lazy, defer)
import Data.List.Lazy (nil)
import Data.Maybe (Maybe(..))
import Data.String (Pattern(..), contains)
import Effect.Class (liftEffect)
import Laziness (undefined)
import Programs (DataType(..), Given(..), Program, Use(..), allPrograms, experiment)
import Replay (Snapshot, ThunkState(..), replay)
import Test.Transcript (transcriptOf)
import Test.Unit (Test, TestSuite, suite, test)
import Test.Unit.Assert as Assert
import Trace (Ending(..), Event(..), Thunk(..), Trace, ignoreEvents, printedBy, probe, record)

tests :: TestSuite
tests = do
  suite "Recording" do
    test "creating a probe evaluates nothing" do
      trace <- liftEffect $ record \report -> defer \_ ->
        const nil (probe report Variable show (undefined :: Lazy Int))
      Assert.equal { events: [ Printed "[]" ], ending: Finished } trace
    test "a strict field is evaluated inside its constructor" do
      trace <- liftEffect (record strictField.run)
      Assert.equal
        { events: [ Began Argument, Began Field, Threw Field, Threw Argument ]
        , ending: Crashed "Prelude.undefined"
        }
        trace
    test "recording does not change what is printed" do
      forEachTrace \program trace -> do
        transcript <- liftEffect (transcriptOf (program.run ignoreEvents))
        Assert.equal transcript
          { output: printedBy trace, ending: trace.ending }

  suite "Replay" do
    test "has one snapshot for the start and one for each event" do
      forEachTrace \program trace ->
        Assert.equal (Array.length trace.events + 1)
          (Array.length (replay (thunksOf program) trace))
    test "shows every thunk that was evaluated" do
      forEachTrace \program trace ->
        Assert.assert ("missing a thunk: " <> program.haskell)
          (all (_ `Array.elem` thunksOf program) (Array.mapMaybe startedThunk trace.events))
    test "explains whether the list or an element is needed" do
      trace <- liftEffect (record dataField.run)
      Assert.equal
        [ "Nothing can be printed until we know the list, and that depends on the argument. So its evaluation begins."
        , "Printing the next element needs the field, so its evaluation begins."
        ]
        ( Array.filter (contains (Pattern "evaluation begins"))
            (map _.caption (replay (thunksOf dataField) trace))
        )
    test "never changes a thunk after its evaluation has ended" do
      forEachTrace \program trace -> do
        let snapshots = replay (thunksOf program) trace
        Assert.assert ("a finished thunk changed: " <> program.haskell)
          (all identity (Array.zipWith keepsFinished snapshots (Array.drop 1 snapshots)))
    test "fits the number of steps that docs/lesson.css supports" do
      forEachTrace \program trace ->
        Assert.assert ("too many steps: " <> program.haskell)
          (Array.length (replay (thunksOf program) trace) <= 8)

-- | Matching on an undefined field, lazy and strict.
dataField :: Program
dataField = experiment { dataType: LazyField, given: UndefinedField, use: WholeList }

strictField :: Program
strictField = experiment { dataType: StrictField, given: UndefinedField, use: WholeList }

thunksOf :: Program -> Array Thunk
thunksOf program = map _.thunk program.thunks

-- | Run a check on the recording of every example program.
forEachTrace :: (Program -> Trace -> Test) -> Test
forEachTrace check = for_ allPrograms \program -> do
  trace <- liftEffect (record program.run)
  check program trace

startedThunk :: Event -> Maybe Thunk
startedThunk = case _ of
  Began thunk -> Just thunk
  Returned _ _ -> Nothing
  Threw _ -> Nothing
  Printed _ -> Nothing

-- | Whether every thunk that had a value or had crashed is still the same.
keepsFinished :: Snapshot -> Snapshot -> Boolean
keepsFinished before after = all identity (Array.zipWith unchanged before.states after.states)
  where
  unchanged old new = case old.state of
    Waiting -> true
    Evaluating -> true
    Evaluated _ -> old == new
    Failed -> old == new
