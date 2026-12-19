-- | The demonstration in the terminal: run it with `spago run`.
-- |
-- | Each line shows a Haskell expression, followed by what gets printed when we
-- | try to print its value. The place where the output stops is the place where
-- | `undefined` was evaluated.
module Main (main) where

import Prelude

import Data.Either (Either(..))
import Data.Foldable (for_)
import Effect (Effect)
import Effect.Exception (message)
import Observe (tryPrintList, writeStdout)
import Programs (Program, allPrograms)
import Trace (ignoreEvents)

-- | Print one line: the Haskell source, then the result of printing its value.
demonstrate :: Program -> Effect Unit
demonstrate program = do
  writeStdout (program.haskell <> "  =>  ")
  result <- tryPrintList writeStdout (program.run ignoreEvents)
  writeStdout case result of
    Right _ -> "\n"
    Left error -> "*** Exception: " <> message error <> "\n"

main :: Effect Unit
main = for_ allPrograms demonstrate
