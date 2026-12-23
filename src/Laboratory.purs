-- | The laboratory: the reader builds an experiment and predicts its outcome, and the
-- | program then really runs in the page, with the same probes as everywhere else.
-- |
-- | The choices are few enough that `Programs.allPrograms` contains every one of them.
-- | So GHC has checked each recording that can appear here.
module Laboratory
  ( Outcome
  , controls
  , outcomeOf
  , outcomes
  , question
  , verdict
  ) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Markup (Markup, element, prose, text, (:=))
import Programs (DataType(..), Experiment, Given(..), Use(..), allGivens, allTypes, allUses)
import Run (Run, printedIn)
import Stepper (paragraph, stepper)
import Trace (Ending(..))

-- | What a program does, as far as someone who only sees its output can tell.
type Outcome = { printed :: String, crashes :: Boolean }

outcomeOf :: Run -> Outcome
outcomeOf run =
  { printed: printedIn run
  , crashes: case run.ending of
      Finished -> false
      Crashed _ -> true
  }

-- | The possible answers. A test checks that every experiment has one of them.
outcomes :: Array Outcome
outcomes =
  [ { printed: "[1,10]", crashes: false }
  , { printed: "[1]", crashes: false }
  , { printed: "[1,", crashes: true }
  , { printed: "", crashes: true }
  ]

describe :: Outcome -> String
describe { printed, crashes }
  | printed == "" = "It crashes before printing anything"
  | crashes = "It prints `" <> printed <> "` and then crashes"
  | otherwise = "It prints `" <> printed <> "`"

-- | Three drop-down lists, one for each choice.
controls :: Experiment -> Markup
controls chosen = element "div" [ "class" := "controls" ]
  [ choice "type" "Type" typeName chosen.dataType allTypes
  , choice "given" "Undefined part" givenName chosen.given allGivens
  , choice "use" "What is needed" useName chosen.use allUses
  ]
  where
  typeName = case _ of
    LazyField -> "Data"
    StrictField -> "StrictData"
    NoConstructor -> "Newtype"

  givenName = case _ of
    DefinedField -> "nothing"
    UndefinedField -> "the field"
    UndefinedArgument -> "the whole argument"

  useName = case _ of
    WholeList -> "the whole list"
    FirstElement -> "only its first element"
    ArgumentIgnored -> "nothing from the argument"

choice :: forall a. Eq a => String -> String -> (a -> String) -> a -> Array a -> Markup
choice identifier title name chosen options = element "label" []
  [ text title, element "select" [ "id" := identifier ] (map option options) ]
  where
  option value = element "option"
    (if value == chosen then [ "selected" := "selected" ] else [])
    [ text (name value) ]

-- | Ask for a prediction. The program has run already, but its result stays hidden.
question :: Run -> Array Markup
question run =
  [ element "pre" [] [ element "code" [] [ text ("print (" <> run.program.haskell <> ")") ] ]
  , paragraph "What will happen?"
  , element "div" [ "class" := "predictions" ] (map answerButton outcomes)
  ]
  where
  answerButton outcome =
    element "button" [ "type" := "button", "class" := "prediction" ] (prose (describe outcome))

-- | Compare a prediction with what happened, and show the recording.
verdict :: Int -> Run -> Array Markup
verdict predicted run =
  [ element "p" [ "class" := "verdict", "role" := "status" ]
      ( prose
          if Array.index outcomes predicted == Just actual then
            "Right. " <> describe actual <> ". Watch why:"
          else "Not this time. " <> describe actual <> ". Watch why:"
      )
  , stepper "laboratory-steps" run
  ]
  where
  actual = outcomeOf run
