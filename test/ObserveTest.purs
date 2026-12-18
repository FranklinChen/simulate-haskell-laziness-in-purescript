-- | Tests for the measuring instrument. The other suite draws conclusions from
-- | what `printList` outputs, so its format and its order must be right.
module Test.ObserveTest (tests) where

import Prelude

import Data.Lazy (Lazy, defer)
import Data.List.Lazy (List, cons, nil)
import Effect.Class (liftEffect)
import Laziness (oneTwoThree, undefined)
import Test.Transcript (crashedAfter, printed, transcriptOf)
import Test.Unit (TestSuite, suite, test)
import Test.Unit.Assert as Assert

tests :: TestSuite
tests = suite "printList" do
  test "prints an empty list" do
    actual <- liftEffect (transcriptOf emptyList)
    Assert.equal (printed "[]") actual
  test "prints in Haskell's format" do
    actual <- liftEffect (transcriptOf oneTwoThree)
    Assert.equal (printed "[1,2,3]") actual
  test "prints nothing when the list itself is undefined" do
    actual <- liftEffect (transcriptOf undefinedList)
    Assert.equal (crashedAfter "") actual
  test "prints the bracket before evaluating the first element" do
    actual <- liftEffect (transcriptOf undefinedFirst)
    Assert.equal (crashedAfter "[") actual
  where
  emptyList :: Lazy (List (Lazy Int))
  emptyList = pure nil

  undefinedList :: Lazy (List (Lazy Int))
  undefinedList = undefined

  undefinedFirst :: Lazy (List (Lazy Int))
  undefinedFirst = defer \_ -> cons undefined nil
