-- | Tests for rendering HTML and SVG.
module Test.MarkupTest (tests) where

import Prelude

import Data.Foldable (foldMap)
import Markup (element, prose, render, text, (:=))
import Test.Unit (TestSuite, suite, test)
import Test.Unit.Assert as Assert

tests :: TestSuite
tests = suite "Markup" do
  test "closes an element without children" do
    Assert.equal "<input name=\"a\" />" (render (element "input" [ "name" := "a" ] []))
  test "marks code between backticks" do
    Assert.equal "Print <code>[1,</code> now" (foldMap render (prose "Print `[1,` now"))
  test "escapes text and attributes once" do
    Assert.equal "<p title=\"&quot;&amp;&quot;\">a &lt; b &amp;amp; c &gt; d</p>"
      (render (element "p" [ "title" := "\"&\"" ] [ text "a < b &amp; c > d" ]))
