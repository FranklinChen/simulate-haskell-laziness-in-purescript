-- | Entry point for `spago test`: runs every suite.
module Test.Main (main) where

import Prelude

import Effect (Effect)
import Test.DiagramTest as DiagramTest
import Test.LazinessTest as LazinessTest
import Test.MarkupTest as MarkupTest
import Test.ObserveTest as ObserveTest
import Test.SnippetTest as SnippetTest
import Test.TraceTest as TraceTest
import Test.Unit.Main (runTest)

main :: Effect Unit
main = runTest do
  LazinessTest.tests
  ObserveTest.tests
  TraceTest.tests
  DiagramTest.tests
  MarkupTest.tests
  SnippetTest.tests
