-- | Tools for watching evaluation happen.
-- |
-- | Laziness is invisible in a program that succeeds. To see it, we print a list
-- | piece by piece and note how much appears before an `undefined` crashes.
module Observe
  ( Write
  , evaluate
  , printList
  , tryPrintList
  , writeStdout
  ) where

import Prelude

import Data.Either (Either)
import Data.Lazy (Lazy, force)
import Data.List.Lazy (List, step)
import Data.List.Lazy.Types (Step(..))
import Effect (Effect)
import Effect.Exception (Error, try)

-- | Somewhere to send output. The demonstration uses `writeStdout`; the tests
-- | use a function that records the text, so they can check exactly what was
-- | printed before a crash.
type Write = String -> Effect Unit

-- | Write to standard output without adding a newline, unlike `Effect.Console.log`.
-- | Implemented in `Observe.js`.
foreign import writeStdout :: Write

-- | Haskell: `Control.Exception.evaluate`
-- |
-- | Force a thunk as a step of an `Effect`. A crash then happens while the
-- | effect is running, where `try` can catch it. A bare `force` in an argument
-- | would crash while the effect was still being built, outside any `try`.
evaluate :: forall a. Lazy a -> Effect a
evaluate lazyX = do
  x <- pure lazyX
  pure (force x)

-- | Haskell: `putStr (show list)`
-- |
-- | Print a list from left to right, forcing each piece only when it is about to
-- | be printed. The order matches Haskell's `show`:
-- |
-- | 1. Force the list itself, to learn whether it is empty.
-- | 2. Print `[`.
-- | 3. Force and print each element in turn, with `,` in between.
-- | 4. Print `]`.
-- |
-- | So a crash in step 1 prints nothing, while a crash in the second element
-- | comes after `[1,` has been printed.
-- |
-- | Why not `traverse_ (write <<< show <<< force)`? It builds the effects for
-- | all the elements before running any of them, so `force` would crash before
-- | anything was printed. Here each `force` waits for its turn, in `evaluate`.
printList :: forall a. Show a => Write -> Lazy (List (Lazy a)) -> Effect Unit
printList write lazyList = do
  list <- evaluate lazyList
  case step list of
    Nil -> write "[]"
    Cons lazyFirst rest -> do
      write "["
      printElement lazyFirst
      printRest rest
  where
  printElement :: Lazy a -> Effect Unit
  printElement lazyX = do
    x <- evaluate lazyX
    write (show x)

  -- Everything after the first element, including the closing bracket.
  printRest :: List (Lazy a) -> Effect Unit
  printRest list = case step list of
    Nil -> write "]"
    Cons lazyX rest -> do
      write ","
      printElement lazyX
      printRest rest

-- | Like `printList`, but return a crash as `Left` instead of letting it end the
-- | program. Whatever was printed before the crash stays printed.
tryPrintList :: forall a. Show a => Write -> Lazy (List (Lazy a)) -> Effect (Either Error Unit)
tryPrintList write lazyList = try (printList write lazyList)
