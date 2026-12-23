-- | Tests for the diagrams and the laboratory.
-- |
-- | A diagram combines a recording with a description of the program. These tests
-- | check that the two fit together.
module Test.DiagramTest (tests) where

import Prelude

import Data.Array as Array
import Data.Foldable (all, for_)
import Diagram (arrowsAt, boxesAt)
import Effect.Class (liftEffect)
import Laboratory (outcomeOf, outcomes)
import Programs (allExperiments, allPrograms, experiment)
import Replay (ThunkState(..))
import Run (Run, runProgram)
import Test.Unit (Test, TestSuite, suite, test)
import Test.Unit.Assert as Assert

tests :: TestSuite
tests = do
  suite "Diagrams" do
    test "show what every thunk under evaluation is needed for" do
      forEachRun \run -> for_ run.snapshots \snapshot -> do
        let
          boxes = boxesAt run snapshot
          asked = map _.to (Array.filter _.active (arrowsAt boxes))
          evaluating = Array.filter (\box -> box.state == Evaluating) (Array.drop 1 boxes)
        Assert.assert ("nothing asks for a thunk: " <> run.program.haskell)
          (all (\box -> box.name `Array.elem` asked) evaluating)
    test "let only one place at a time ask the same box for the same thunk" do
      -- In [n, n], the first element asks. The second finds the value.
      forEachRun \run -> for_ run.snapshots \snapshot -> do
        let
          asking = map (\arrow -> { from: arrow.from, to: arrow.to })
            (Array.filter _.active (arrowsAt (boxesAt run snapshot)))
        Assert.equal (Array.length (Array.nubEq asking)) (Array.length asking)
    test "show the list as evaluated when something has been printed" do
      forEachRun \run -> for_ run.snapshots \snapshot ->
        Assert.equal (snapshot.output /= "")
          (map _.state (Array.head (boxesAt run snapshot)) == pure (Evaluated ""))

  suite "Laboratory" do
    test "offers the outcome of every experiment" do
      for_ allExperiments \chosen -> do
        run <- liftEffect (runProgram (experiment chosen))
        Assert.assert ("not offered: " <> run.program.haskell)
          (outcomeOf run `Array.elem` outcomes)

-- | Run a check on every example program.
forEachRun :: (Run -> Test) -> Test
forEachRun check = for_ allPrograms \program -> liftEffect (runProgram program) >>= check
