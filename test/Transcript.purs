-- | Test helper that records what a list prints, and whether it crashed.
module Test.Transcript
  ( Ending(..)
  , Transcript
  , crashedAfter
  , printed
  , transcriptOf
  ) where

import Prelude

import Data.Either (Either(..))
import Data.Generic.Rep (class Generic)
import Data.Lazy (Lazy)
import Data.List.Lazy (List)
import Data.Show.Generic (genericShow)
import Effect (Effect)
import Effect.Exception (message)
import Effect.Ref as Ref
import Observe (tryPrintList)

-- | How printing ended. A crash keeps its message, so that a test cannot pass
-- | because of some unrelated error.
data Ending
  = Finished
  | Crashed String

derive instance Eq Ending
derive instance Generic Ending _

instance Show Ending where
  show = genericShow

-- | Everything that was printed, and how it ended.
type Transcript = { output :: String, ending :: Ending }

-- | The transcript of a list that printed completely.
printed :: String -> Transcript
printed output = { output, ending: Finished }

-- | The transcript of a list that printed this much and then evaluated
-- | `undefined`.
crashedAfter :: String -> Transcript
crashedAfter output = { output, ending: Crashed "undefined" }

-- | Print a list into memory instead of to the terminal.
transcriptOf :: forall a. Show a => Lazy (List (Lazy a)) -> Effect Transcript
transcriptOf lazyList = do
  outputRef <- Ref.new ""
  result <- tryPrintList (\text -> Ref.modify_ (_ <> text) outputRef) lazyList
  output <- Ref.read outputRef
  pure case result of
    Right _ -> { output, ending: Finished }
    Left error -> { output, ending: Crashed (message error) }
