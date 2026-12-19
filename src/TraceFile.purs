-- | Traces as plain text, so that they can be compared with the ones that
-- | `haskell/Reference.hs` records under GHC.
module TraceFile (renderTrace) where

import Prelude

import Data.Foldable (foldMap)
import Trace (Ending(..), Event(..), Trace, thunkLabel)

-- | The program's source, followed by one indented line for each event.
renderTrace :: String -> Trace -> String
renderTrace haskell trace =
  haskell <> "\n"
    <> foldMap (\event -> "  " <> renderEvent event <> "\n") trace.events
    <> "  "
    <> renderEnding trace.ending
    <> "\n"

renderEvent :: Event -> String
renderEvent = case _ of
  Began thunk -> "begin " <> thunkLabel thunk
  Returned thunk value -> "return " <> thunkLabel thunk <> " = " <> value
  Threw thunk -> "crash " <> thunkLabel thunk
  Printed text -> "print " <> text

renderEnding :: Ending -> String
renderEnding = case _ of
  Finished -> "finished"
  Crashed message -> "crashed: " <> message
