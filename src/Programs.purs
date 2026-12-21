-- | The example programs. The demonstration, the pictures, the trace file, and
-- | the comparison with GHC all use this one list.
-- |
-- | `haskell/Reference.hs` contains the same programs, in the same order.
module Programs
  ( Program
  , allPrograms
  , dataArgument
  , dataDefined
  , dataField
  , newtypeArgument
  , newtypeDefined
  , newtypeField
  , sharing
  , strictArgument
  , strictDefined
  , strictField
  , strictUnused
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
  , thunks :: Array Thunk -- ^ the thunks that exist in it, outermost first
  , run :: Recorder -> Lazy (List (Lazy Int)) -- ^ the same expression, with probes
  }

-- | Every program, grouped by experiment. The lesson presents them type by type
-- | instead.
allPrograms :: Array Program
allPrograms =
  [ sharing
  , unusedElement
  , dataDefined
  , strictDefined
  , newtypeDefined
  , dataField
  , strictField
  , newtypeField
  , dataArgument
  , strictArgument
  , newtypeArgument
  , strictUnused
  ]

--------------------------------------------------------------------------------
-- Thunks in general
--------------------------------------------------------------------------------

-- | One thunk used twice is evaluated once.
sharing :: Program
sharing =
  { haskell: "let n = 2 + 3 in [n, n]"
  , thunks: [ Variable ]
  , run: \report -> defer \_ ->
      let
        n = probe report Variable show (defer \_ -> 2 + 3)
      in
        cons n (cons n nil)
  }

-- | A thunk nobody needs is never evaluated.
unusedElement :: Program
unusedElement =
  { haskell: "let n = undefined in take 1 [1, n]"
  , thunks: [ Variable ]
  , run: \report -> defer \_ ->
      takeN 1 (cons (pure 1) (cons (probe report Variable show undefined) nil))
  }

--------------------------------------------------------------------------------
-- A defined field
--------------------------------------------------------------------------------

dataDefined :: Program
dataDefined = onData "fData (MkData 10)" (pure 10)

strictDefined :: Program
strictDefined = onStrict "fStrict (MkStrict 10)" (pure 10)

newtypeDefined :: Program
newtypeDefined = onNewtype "fNewtype (MkNewtype 10)" (pure 10)

--------------------------------------------------------------------------------
-- An undefined field
--------------------------------------------------------------------------------

dataField :: Program
dataField = onData "fData (MkData undefined)" undefined

strictField :: Program
strictField = onStrict "fStrict (MkStrict undefined)" undefined

newtypeField :: Program
newtypeField = onNewtype "fNewtype (MkNewtype undefined)" undefined

-- | `MkData` applied to a field: two thunks.
onData :: String -> Lazy Int -> Program
onData haskell field =
  { haskell
  , thunks: [ Argument, Field ]
  , run: \report -> defer \_ ->
      fData (probe report Argument describeData (mkData (probe report Field show field)))
  }

-- | `MkStrict` applied to a field. The field starts out as a thunk, but
-- | evaluating the argument evaluates it too.
onStrict :: String -> Lazy Int -> Program
onStrict haskell field =
  { haskell
  , thunks: [ Argument, Field ]
  , run: \report -> defer \_ ->
      fStrict (probe report Argument describeStrict (mkStrict (probe report Field show field)))
  }

-- | `MkNewtype` applied to a field. There is no thunk around the constructor, so
-- | there is nothing to probe there.
onNewtype :: String -> Lazy Int -> Program
onNewtype haskell field =
  { haskell
  , thunks: [ Field ]
  , run: \report -> defer \_ -> fNewtype (MkNewtype (probe report Field show field))
  }

--------------------------------------------------------------------------------
-- An undefined argument
--------------------------------------------------------------------------------

dataArgument :: Program
dataArgument =
  { haskell: "fData undefined"
  , thunks: [ Argument ]
  , run: \report -> defer \_ -> fData (probe report Argument describeData undefined)
  }

strictArgument :: Program
strictArgument =
  { haskell: "fStrict undefined"
  , thunks: [ Argument ]
  , run: \report -> defer \_ -> fStrict (probe report Argument describeStrict undefined)
  }

-- | With no constructor at run time, the argument and its field are one thunk.
newtypeArgument :: Program
newtypeArgument =
  { haskell: "fNewtype undefined"
  , thunks: [ Argument ]
  , run: \report -> defer \_ -> fNewtype (MkNewtype (probe report Argument show undefined))
  }

-- | A strict field is not evaluated until its constructor is.
strictUnused :: Program
strictUnused =
  { haskell: "const [1] (MkStrict undefined)"
  , thunks: [ Argument, Field ]
  , run: \report -> defer \_ ->
      const (cons (pure 1) nil)
        (probe report Argument describeStrict (mkStrict (probe report Field show undefined)))
  }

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
