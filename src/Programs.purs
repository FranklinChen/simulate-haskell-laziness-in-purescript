-- | The example programs. The demonstration, the pictures, the trace file, the
-- | laboratory, and the comparison with GHC all use this one list.
-- |
-- | `haskell/Reference.hs` contains the same programs, in the same order.
module Programs
  ( DataType(..)
  , Experiment
  , Given(..)
  , Piece(..)
  , Program
  , Use(..)
  , allExperiments
  , allPrograms
  , allTypes
  , allGivens
  , allUses
  , experiment
  , sharing
  , unusedElement
  ) where

import Prelude

import Data.Lazy (Lazy, defer)
import Data.List.Lazy (List, cons, nil)
import Laziness (Data'(..), Newtype(..), StrictData'(..), fData, fNewtype, fStrict, mkData, mkStrict, takeN, undefined)
import Trace (Recorder, Thunk(..), probe)

-- | An expression whose value is a list of numbers.
type Program =
  { haskell :: String -- ^ the expression in Haskell
  , thunks :: Array { thunk :: Thunk, expression :: Array Piece }
  -- ^ the thunks that exist in it, outermost first, and what each will evaluate
  , list :: { expression :: Array Piece, value :: Array Piece }
  -- ^ the list as a whole, before and after it is known, for drawing it
  , run :: Recorder -> Lazy (List (Lazy Int)) -- ^ the same expression, with probes
  }

-- | Part of an expression in a picture: code, or a place that refers to a thunk.
data Piece
  = Code String
  | Pointer Thunk

derive instance Eq Piece

-- | Every program: two about thunks in general, then every possible experiment.
allPrograms :: Array Program
allPrograms = [ sharing, unusedElement ] <> map experiment allExperiments

--------------------------------------------------------------------------------
-- Thunks in general
--------------------------------------------------------------------------------

-- | One thunk used twice is evaluated once.
sharing :: Program
sharing =
  { haskell: "let n = 2 + 3 in [n, n]"
  , thunks: [ { thunk: Variable, expression: [ Code "2 + 3" ] } ]
  , list: { expression: pair, value: pair }
  , run: \report -> defer \_ ->
      let
        n = probe report Variable show (defer \_ -> 2 + 3)
      in
        cons n (cons n nil)
  }
  where
  pair = [ Code "[", Pointer Variable, Code ", ", Pointer Variable, Code "]" ]

-- | A thunk nobody needs is never evaluated.
unusedElement :: Program
unusedElement =
  { haskell: "let n = undefined in take 1 [1, n]"
  , thunks: [ { thunk: Variable, expression: [ Code "undefined" ] } ]
  , list:
      { expression: [ Code "take 1 [1, ", Pointer Variable, Code "]" ]
      , value: [ Code "[1]" ]
      }
  , run: \report -> defer \_ ->
      takeN 1 (cons (pure 1) (cons (probe report Variable show undefined) nil))
  }

--------------------------------------------------------------------------------
-- Experiments with the three types
--------------------------------------------------------------------------------

-- | Three choices that together determine a program.
type Experiment = { dataType :: DataType, given :: Given, use :: Use }

-- | Every experiment that the laboratory offers.
allExperiments :: Array Experiment
allExperiments = do
  use <- allUses
  given <- allGivens
  dataType <- allTypes
  pure { dataType, given, use }

-- | The type under study, and with it the function that matches on it.
data DataType = LazyField | StrictField | NoConstructor

derive instance Eq DataType

-- | The argument of the function.
data Given
  = DefinedField -- ^ `MkData 10`
  | UndefinedField -- ^ `MkData undefined`
  | UndefinedArgument -- ^ `undefined`

derive instance Eq Given

-- | How much of the result is needed.
data Use
  = WholeList -- ^ `fData x`
  | FirstElement -- ^ `take 1 (fData x)`
  | ArgumentIgnored -- ^ `const [1] x`

derive instance Eq Use

allTypes :: Array DataType
allTypes = [ LazyField, StrictField, NoConstructor ]

allGivens :: Array Given
allGivens = [ DefinedField, UndefinedField, UndefinedArgument ]

allUses :: Array Use
allUses = [ WholeList, FirstElement, ArgumentIgnored ]

-- | The program for an experiment.
experiment :: Experiment -> Program
experiment { dataType, given, use } =
  { haskell: before <> argument <> after
  , thunks
  , list:
      { expression: [ Code before, Pointer outermost, Code after ]
      , value: case use of
          WholeList -> [ Code "[1, ", Pointer element, Code "]" ]
          FirstElement -> [ Code "[1]" ]
          ArgumentIgnored -> [ Code "[1]" ]
      }
  , run: \report -> defer \_ -> case dataType of
      LazyField -> consume fData case given of
        UndefinedArgument -> probe report Argument describeData undefined
        _ -> probe report Argument describeData (mkData (probedField report))
      StrictField -> consume fStrict case given of
        UndefinedArgument -> probe report Argument describeStrict undefined
        _ -> probe report Argument describeStrict (mkStrict (probedField report))
      -- There is no thunk around a newtype constructor, so there is only one place
      -- for a probe. It goes by the name of whatever the program supplies.
      NoConstructor -> consume fNewtype case given of
        UndefinedArgument -> MkNewtype (probe report Argument show undefined)
        _ -> MkNewtype (probedField report)
  }
  where
  names = case dataType of
    LazyField -> { function: "fData", constructor: "MkData" }
    StrictField -> { function: "fStrict", constructor: "MkStrict" }
    NoConstructor -> { function: "fNewtype", constructor: "MkNewtype" }

  { before, after } = case use of
    WholeList -> { before: names.function <> " ", after: "" }
    FirstElement -> { before: "take 1 (" <> names.function <> " ", after: ")" }
    ArgumentIgnored -> { before: "const [1] ", after: "" }

  -- The same choice as in `before`, for running instead of writing.
  consume :: forall a. (a -> List (Lazy Int)) -> a -> List (Lazy Int)
  consume function x = case use of
    WholeList -> function x
    FirstElement -> takeN 1 (function x)
    ArgumentIgnored -> const (cons (pure 1) nil) x

  field :: { haskell :: String, value :: Lazy Int }
  field = case given of
    DefinedField -> { haskell: "10", value: pure 10 }
    UndefinedField -> { haskell: "undefined", value: undefined }
    UndefinedArgument -> { haskell: "undefined", value: undefined }

  probedField :: Recorder -> Lazy Int
  probedField report = probe report Field show field.value

  argument = case given of
    UndefinedArgument -> "undefined"
    _ -> "(" <> names.constructor <> " " <> field.haskell <> ")"

  wholeArgument = { thunk: Argument, expression: _ }
  onlyField = { thunk: Field, expression: [ Code field.haskell ] }

  thunks = case given, dataType of
    UndefinedArgument, _ -> [ wholeArgument [ Code "undefined" ] ]
    _, NoConstructor -> [ onlyField ]
    _, _ -> [ wholeArgument [ Code (names.constructor <> " "), Pointer Field ], onlyField ]

  -- What the function receives, and what ends up in its list.
  outermost = case given, dataType of
    UndefinedArgument, _ -> Argument
    _, NoConstructor -> Field
    _, _ -> Argument

  element = case given of
    UndefinedArgument -> Argument
    _ -> Field

--------------------------------------------------------------------------------
-- Describing values
--------------------------------------------------------------------------------

-- | The field may be unevaluated and must stay that way, so it is shown as `_`,
-- | as GHCi's `:sprint` command does.
describeData :: Data' -> String
describeData (MkData _) = "MkData _"

-- | The field is certain to be evaluated, so it can be shown.
describeStrict :: StrictData' -> String
describeStrict (MkStrict n) = "MkStrict " <> show n
