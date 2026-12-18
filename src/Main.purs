-- | The demonstration: run it with `spago run`.
-- |
-- | Each line shows a Haskell expression, followed by what gets printed when we
-- | try to print its value. The place where the output stops is the place where
-- | `undefined` was evaluated.
module Main (main) where

import Prelude

import Data.Either (Either(..))
import Data.Lazy (Lazy, defer, force)
import Data.List.Lazy (List, cons, nil)
import Effect (Effect)
import Effect.Exception (message)
import Laziness (Newtype(..), fData, fNewtype, fStrict, lazyIf, mkData, mkStrict, oneTwoThree, takeN, undefined)
import Observe (tryPrintList, writeStdout)

-- | Print one line: the Haskell source, then the result of printing its value.
-- |
-- | The expression is passed as a thunk. A PureScript function call evaluates
-- | immediately, so without `defer` at the call sites below, `fData undefined`
-- | would crash before this function even started.
demonstrate :: String -> Lazy (List (Lazy Int)) -> Effect Unit
demonstrate haskellSource lazyList = do
  writeStdout ("  " <> haskellSource <> "  =>  ")
  result <- tryPrintList writeStdout lazyList
  writeStdout case result of
    Right _ -> "\n"
    Left error -> "*** Exception: " <> message error <> "\n"

main :: Effect Unit
main = do
  writeStdout "Simulating Haskell laziness in PureScript\n"

  writeStdout "\n1. With ordinary values, all three types look the same.\n\n"
  demonstrate "fData (MkData 10)" $ defer \_ -> fData (mkData (pure 10))
  demonstrate "fStrict (MkStrict 10)" $ defer \_ -> fStrict (mkStrict (pure 10))
  demonstrate "fNewtype (MkNewtype 10)" $ defer \_ -> fNewtype (MkNewtype (pure 10))

  writeStdout "\n2. An undefined field: only the strict field is evaluated by the match.\n\n"
  demonstrate "fData (MkData undefined)" $ defer \_ -> fData (mkData undefined)
  demonstrate "fStrict (MkStrict undefined)" $ defer \_ -> fStrict (mkStrict undefined)
  demonstrate "fNewtype (MkNewtype undefined)" $ defer \_ -> fNewtype (MkNewtype undefined)

  writeStdout "\n3. An undefined argument: only the newtype match succeeds.\n\n"
  demonstrate "fData undefined" $ defer \_ -> fData undefined
  demonstrate "fStrict undefined" $ defer \_ -> fStrict undefined
  -- With no constructor at run time, `undefined :: Newtype` and
  -- `MkNewtype undefined` are the same value, so this repeats the line above.
  demonstrate "fNewtype undefined" $ defer \_ -> fNewtype (MkNewtype undefined)

  writeStdout "\n4. What is never demanded never crashes.\n\n"
  demonstrate "take 2 [1, 2, 3]" $ defer \_ -> takeN 2 (force oneTwoThree)
  demonstrate "take 1 [1, undefined]" $ defer \_ -> takeN 1 (cons (pure 1) (cons undefined nil))
  demonstrate "[lazyIf True 1 undefined]" $ defer \_ -> cons (lazyIf (pure true) (pure 1) undefined) nil
