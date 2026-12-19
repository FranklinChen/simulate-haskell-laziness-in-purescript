-- | Recording what is evaluated, and when.
-- |
-- | The pictures in this project are not drawn by hand. A *probe* wraps a thunk
-- | and reports when its evaluation begins and how it ends. The functions in
-- | `Laziness` run unmodified on probed thunks, so a trace records what they
-- | really do.
module Trace
  ( Ending(..)
  , Event(..)
  , Recorder
  , Thunk(..)
  , Trace
  , ignoreEvents
  , printedBy
  , probe
  , record
  , thunkLabel
  ) where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (foldMap)
import Data.Generic.Rep (class Generic)
import Data.Lazy (Lazy, defer)
import Data.List.Lazy (List)
import Data.Maybe (Maybe(..))
import Data.Show.Generic (genericShow)
import Effect (Effect)
import Effect.Exception (message, throwException, try)
import Effect.Ref as Ref
import Effect.Unsafe (unsafePerformEffect)
import Observe (evaluate, tryPrintList)

-- | The thunks that our example programs watch.
data Thunk
  = Argument -- ^ the value passed to a function, such as `MkData undefined`
  | Field -- ^ the field inside a constructor
  | Variable -- ^ a `let`-bound variable

derive instance Eq Thunk
derive instance Generic Thunk _

instance Show Thunk where
  show = genericShow

-- | The short name of a thunk, used in trace files and as a label in pictures.
thunkLabel :: Thunk -> String
thunkLabel = case _ of
  Argument -> "argument"
  Field -> "field"
  Variable -> "n"

-- | One observable moment in the run of a program.
data Event
  = Began Thunk -- ^ something needed this thunk, so its evaluation started
  | Returned Thunk String -- ^ evaluation produced this value
  | Threw Thunk -- ^ evaluation crashed
  | Printed String -- ^ this text was printed

derive instance Eq Event
derive instance Generic Event _

instance Show Event where
  show = genericShow

-- | How a whole program ended. A crash carries its message.
data Ending
  = Finished
  | Crashed String

derive instance Eq Ending
derive instance Generic Ending _

instance Show Ending where
  show = genericShow

-- | Everything that happened in one run, in order.
type Trace = { events :: Array Event, ending :: Ending }

-- | Somewhere to report events.
type Recorder = Event -> Effect Unit

-- | A recorder for running a program without tracing it.
ignoreEvents :: Recorder
ignoreEvents _ = pure unit

-- | Wrap a thunk so that evaluating it is reported. Creating the probe evaluates
-- | nothing, and a crash passes through unchanged.
-- |
-- | The function argument describes the resulting value. It must not evaluate any
-- | further thunks, or the probe would disturb what it measures.
-- |
-- | `unsafePerformEffect` is normally to be avoided, because it hides effects in
-- | a pure value. Here that is the point: evaluation is invisible to pure code,
-- | and we want to see it.
probe :: forall a. Recorder -> Thunk -> (a -> String) -> Lazy a -> Lazy a
probe report thunk describe lazyX = defer \_ -> unsafePerformEffect do
  report (Began thunk)
  result <- try (evaluate lazyX)
  case result of
    Left error -> do
      report (Threw thunk)
      throwException error
    Right x -> do
      report (Returned thunk (describe x))
      pure x

-- | Print a program's list, recording every event instead of showing the output.
record :: (Recorder -> Lazy (List (Lazy Int))) -> Effect Trace
record program = do
  eventsRef <- Ref.new []
  let report event = Ref.modify_ (\events -> Array.snoc events event) eventsRef
  result <- tryPrintList (report <<< Printed) (program report)
  events <- Ref.read eventsRef
  pure
    { events: mergePrinted events
    , ending: case result of
        Right _ -> Finished
        Left error -> Crashed (message error)
    }

-- | Everything that was printed during a run.
printedBy :: Trace -> String
printedBy trace = foldMap printedText trace.events
  where
  printedText :: Event -> String
  printedText = case _ of
    Printed text -> text
    Began _ -> ""
    Returned _ _ -> ""
    Threw _ -> ""

-- | Join text printed without any evaluation in between, so that `[`, `1`, `,`
-- | becomes the single event `[1,`.
mergePrinted :: Array Event -> Array Event
mergePrinted = Array.foldl add []
  where
  add :: Array Event -> Event -> Array Event
  add merged event = case Array.unsnoc merged, event of
    Just { init, last: Printed before }, Printed after -> Array.snoc init (Printed (before <> after))
    _, _ -> Array.snoc merged event
