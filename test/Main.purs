-- | Entry point for `spago test`: runs every suite.
module Test.Main (main) where

import Prelude

import Effect (Effect)
import Test.LazinessTest as LazinessTest
import Test.ObserveTest as ObserveTest
import Test.Unit.Main (runTest)

main :: Effect Unit
main = runTest do
  LazinessTest.tests
  ObserveTest.tests
