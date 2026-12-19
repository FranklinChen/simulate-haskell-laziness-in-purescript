-- | Test helper that records what a list prints, and whether it crashed.
module Test.Transcript
  ( Transcript
  , crashedAfter
  , printed
  , transcriptOf
  ) where

import Prelude

import Data.Lazy (Lazy)
import Data.List.Lazy (List)
import Effect (Effect)
import Trace (Ending(..), printedBy, record)

-- | Everything that was printed, and how it ended. This is a `Trace` without the
-- | evaluation events.
type Transcript = { output :: String, ending :: Ending }

-- | The transcript of a list that printed completely.
printed :: String -> Transcript
printed output = { output, ending: Finished }

-- | The transcript of a list that printed this much and then evaluated
-- | `undefined`.
crashedAfter :: String -> Transcript
crashedAfter output = { output, ending: Crashed "Prelude.undefined" }

-- | Print a list into memory instead of to the terminal.
transcriptOf :: Lazy (List (Lazy Int)) -> Effect Transcript
transcriptOf lazyList = do
  trace <- record (const lazyList)
  pure { output: printedBy trace, ending: trace.ending }
