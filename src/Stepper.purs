-- | A recorded run that the reader steps through.
-- |
-- | It works without JavaScript: the steps are radio buttons, and `docs/lesson.css`
-- | shows the frame that belongs to the chosen one. `Playback` adds buttons that
-- | choose the steps automatically.
module Stepper (paragraph, scrollable, stepper) where

import Prelude

import Data.Array as Array
import Diagram (diagram)
import Markup (Markup, element, prose, text, (:=))
import Replay (Snapshot)
import Run (Run)
import Timeline (frame)

-- | One button for each step. The identifier must be unique on the page, because it
-- | ties the buttons together.
stepper :: String -> Run -> Markup
stepper identifier run = element "fieldset" [ "class" := "stepper" ] $
  [ element "legend" [] [ element "code" [] [ text run.program.haskell ] ] ]
    <> [ element "span" [ "class" := "hint" ] [ text "Steps" ] ]
    <> Array.mapWithIndex button run.snapshots
    <> [ element "div" [ "class" := "frames" ] (Array.mapWithIndex picture run.snapshots) ]
  where
  button :: Int -> Snapshot -> Markup
  button step _ = element "input"
    ( [ "type" := "radio"
      , "name" := identifier
      , "aria-label" := ("Step " <> show (step + 1))
      ] <> if step == 0 then [ "checked" := "checked" ] else []
    )
    []

  -- What exists now, what just happened, and the whole story so far.
  picture :: Int -> Snapshot -> Markup
  picture step snapshot = element "figure" []
    [ scrollable [ diagram step run ]
    , element "figcaption" [] (prose snapshot.caption)
    , scrollable [ frame step run ]
    ]

-- | On a narrow screen, a wide picture scrolls instead of shrinking.
scrollable :: Array Markup -> Markup
scrollable = element "div" [ "class" := "scrollable" ]

paragraph :: String -> Markup
paragraph content = element "p" [] (prose content)
