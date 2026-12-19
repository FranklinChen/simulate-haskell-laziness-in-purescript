-- | Tests for rendering HTML and SVG.
module Test.MarkupTest (tests) where

import Prelude

import Markup (element, render, text, (:=))
import Test.Unit (TestSuite, suite, test)
import Test.Unit.Assert as Assert

tests :: TestSuite
tests = suite "Markup" do
  test "closes an element without children" do
    Assert.equal "<input name=\"a\" />" (render (element "input" [ "name" := "a" ] []))
  test "escapes text and attributes once" do
    Assert.equal "<p title=\"&quot;&amp;&quot;\">a &lt; b &amp;amp; c &gt; d</p>"
      (render (element "p" [ "title" := "\"&\"" ] [ text "a < b &amp; c > d" ]))
