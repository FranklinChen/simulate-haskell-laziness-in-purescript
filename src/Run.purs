-- | A program together with what happened when it ran. All pictures start here.
module Run (Run, runProgram, printedIn) where

import Prelude

import Data.Array as Array
import Data.Maybe (maybe)
import Effect (Effect)
import Programs (Program)
import Replay (Snapshot, replay)
import Trace (Ending, record)

type Run = { program :: Program, snapshots :: Array Snapshot, ending :: Ending }

-- | Record a program and replay the recording step by step.
runProgram :: Program -> Effect Run
runProgram program = do
  trace <- record program.run
  pure { program, snapshots: replay (map _.thunk program.thunks) trace, ending: trace.ending }

-- | Everything that the program printed.
printedIn :: Run -> String
printedIn run = maybe "" _.output (Array.last run.snapshots)
