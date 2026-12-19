-- | Tests for copying code from source files into documents.
module Test.SnippetTest (tests) where

import Prelude

import Data.Either (Either(..))
import Data.String (joinWith)
import Snippet (SnippetError(..), SourceFile, extract, fillDocument)
import Test.Unit (TestSuite, suite, test)
import Test.Unit.Assert as Assert

source :: SourceFile
source =
  { path: "Example.hs"
  , content: joinWith "\n"
      [ "-- snippet: both"
      , "-- snippet: one"
      , "one = 1"
      , "-- end: one"
      , ""
      , "-- | A comment."
      , ""
      , "two = 2"
      , "-- end: both"
      ]
  }

-- | A document whose code block has the given content.
document :: String -> String
document code = joinWith "\n"
  [ "Before", "<!-- snippet: Example.hs one -->", "```haskell", code, "```", "After" ]

tests :: TestSuite
tests = suite "Snippets" do
  test "are found inside one another" do
    Assert.equal (Right "one = 1") (extract "one" source)
  test "leave out comments and the gaps they leave" do
    Assert.equal (Right "one = 1\n\ntwo = 2") (extract "both" source)
  test "must exist" do
    Assert.equal (Left (MissingMarker "Example.hs: -- snippet: three")) (extract "three" source)
  test "replace outdated code in a document" do
    Assert.equal (Right (document "one = 1")) (fillDocument [ source ] (document "one = 0"))
  test "must come from a known file" do
    Assert.equal (Left (UnknownFile "Example.hs")) (fillDocument [] (document "one = 1"))
  test "need a code block to go into" do
    Assert.equal (Left (MissingCodeBlock "<!-- snippet: Example.hs one -->"))
      (fillDocument [ source ] "<!-- snippet: Example.hs one -->\ntext")
