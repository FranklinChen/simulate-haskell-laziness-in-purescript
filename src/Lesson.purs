-- | The text of the visual lesson, `docs/index.html`.
-- |
-- | Each chapter asks for a prediction, lets the reader step through recorded
-- | runs, and then explains. The page needs no JavaScript: the steps are radio
-- | buttons, and `docs/lesson.css` shows the frame that belongs to the chosen one.
module Lesson (LessonCode, LessonRuns, TypeCode, lessonPage) where

import Prelude

import Data.Array as Array
import Markup (Markup, element, text, (:=))
import Replay (Snapshot)
import Timeline (Run, comparison, frame)

-- | The recorded runs that the lesson shows.
type LessonRuns =
  { sharing :: Run
  , unusedElement :: Run
  , dataDefined :: Run
  , dataField :: Run
  , strictDefined :: Run
  , strictField :: Run
  , strictUnused :: Run
  , newtypeDefined :: Run
  , newtypeField :: Run
  , fields :: Array Run
  , arguments :: Array Run
  }

-- | The code that the lesson shows, copied from source files.
type LessonCode =
  { types :: String -- ^ all three types in Haskell
  , forData :: TypeCode
  , forStrict :: TypeCode
  , forNewtype :: TypeCode
  }

-- | One of the types, with its function in Haskell.
type TypeCode = { haskell :: String, purescript :: String }

-- | The complete HTML document.
lessonPage :: LessonCode -> LessonRuns -> Markup
lessonPage source runs = element "html" [ "lang" := "en" ]
  [ element "head" []
      [ element "meta" [ "charset" := "utf-8" ] []
      , element "meta" [ "name" := "viewport", "content" := "width=device-width, initial-scale=1" ] []
      , element "title" [] [ text "See Haskell's laziness" ]
      , element "link" [ "rel" := "stylesheet", "href" := "lesson.css" ] []
      ]
  , element "body" []
      [ element "main" [] (introduction source <> Array.concat (chapters source runs) <> sources) ]
  ]

introduction :: LessonCode -> Array Markup
introduction source =
  [ element "h1" [] [ text "See Haskell's laziness" ]
  , paragraph
      "Haskell evaluates nothing until it is needed. You cannot see that happen, which makes it hard to learn. This page shows recordings of real runs, so that you can watch it step by step."
  , code source.types
  , paragraph "By the end, you will be able to tell these three types apart by what they evaluate, and when."
  , paragraph
      "In each recording, time runs from left to right. Choose a step, or select one and press the arrow keys. Try to predict each step before you look at it."
  ]

chapters :: LessonCode -> LessonRuns -> Array (Array Markup)
chapters source runs =
  [ chapter "1. Thunks"
      [ paragraph
          "An expression that has not been evaluated yet is called a thunk. Here n is a thunk for 2 + 3, and the list uses it twice. How many times will the addition happen?"
      , stepper "sharing" runs.sharing
      , answer "Once. The first use evaluates the thunk and replaces it with its value. The second use finds 5 already there."
      , paragraph
          "The value undefined crashes when it is evaluated. That makes it a good probe: a crash tells you that evaluation happened. Will this program crash?"
      , stepper "unused" runs.unusedElement
      , answer "No. Only the first element is printed, so nothing needs n, and it stays a thunk forever."
      ]
  , chapter "2. data: the constructor first, the field later"
      [ code source.forData.haskell
      , paragraph
          "There are two thunks to watch now: the argument as a whole, and the field inside it. Pattern matching needs to see the constructor. Does it need the field as well?"
      , stepper "data-defined" runs.dataDefined
      , answer "No. The match evaluates the argument only as far as MkData _. The field waits until its value has to be printed."
      , paragraph "So how much is printed if the field is undefined?"
      , stepper "data-field" runs.dataField
      , answer "[1, is printed. The match succeeds, and the crash comes only when the field is needed."
      , inPureScript
          "Two thunks, so Lazy appears twice: around the constructor and around the field."
          source.forData.purescript
      ]
  , chapter "3. A strict field: both at once"
      [ code source.forStrict.haskell
      , paragraph "The only change is the exclamation mark. Compare step 3 with the previous chapter."
      , stepper "strict-defined" runs.strictDefined
      , answer "The field is evaluated inside the evaluation of the argument. MkStrict cannot exist around an unevaluated field."
      , paragraph "What does that mean for an undefined field?"
      , stepper "strict-field" runs.strictField
      , answer "Nothing is printed. The crash happens during the match, before the list has even started."
      , paragraph
          "It is tempting to conclude that a strict field is evaluated immediately. Then this program would crash, because const ignores its second argument:"
      , stepper "strict-unused" runs.strictUnused
      , answer "It does not crash. The field is evaluated whenever the constructor is, and here nothing needs the constructor."
      , inPureScript
          "The field is a plain Int. The force is inside the defer, so it happens together with the constructor, not before."
          source.forStrict.purescript
      ]
  , chapter "4. newtype: no constructor to evaluate"
      [ code source.forNewtype.haskell
      , paragraph
          "A newtype constructor exists only while the program is compiled. Notice that a row is missing: at run time there is no separate argument, just the field. What does pattern matching evaluate?"
      , stepper "newtype-defined" runs.newtypeDefined
      , answer "Nothing. Printing [1, is the very first thing that happens."
      , stepper "newtype-field" runs.newtypeField
      , inPureScript
          "One thunk, around the field. PureScript's newtype constructors also vanish when the program is compiled."
          source.forNewtype.purescript
      ]
  , chapter "5. Telling them apart"
      [ paragraph "Two experiments are enough to identify each type. First, put undefined in the field:"
      , scrollable [ comparison "Complete timelines for an undefined field" runs.fields ]
      , paragraph "Only the strict field crashes before anything is printed. Next, make the whole argument undefined:"
      , scrollable [ comparison "Complete timelines for an undefined argument" runs.arguments ]
      , paragraph
          "Now only the newtype prints something. Its argument and its field are the same thunk, so undefined and MkNewtype undefined are the same value."
      ]
  ]

sources :: Array Markup
sources =
  [ element "h2" [] [ text "Where the pictures come from" ]
  , paragraph
      "None of them is drawn by hand. Each thunk is wrapped in a probe that reports when its evaluation begins and ends, and the pictures are generated from those reports. The same programs run with the same probes in real Haskell, and the two recordings must be identical."
  , element "h2" [] [ text "Where to go next" ]
  , element "p" []
      [ text "In Lean, lazy and strict programs can be proved equal, and yet they run differently. The next lesson shows how: "
      , element "a" [ "href" := "https://franklinchen.github.io/laziness-lean/" ] [ text "What a proof cannot see" ]
      , text "."
      ]
  ]

--------------------------------------------------------------------------------
-- Building blocks
--------------------------------------------------------------------------------

chapter :: String -> Array Markup -> Array Markup
chapter title content = [ element "h2" [] [ text title ] ] <> content

paragraph :: String -> Markup
paragraph content = element "p" [] [ text content ]

code :: String -> Markup
code content = element "pre" [] [ element "code" [] [ text content ] ]

-- | On a narrow screen, a wide picture scrolls instead of shrinking.
scrollable :: Array Markup -> Markup
scrollable = element "div" [ "class" := "scrollable" ]

-- | An explanation that stays closed until the reader has made a prediction.
answer :: String -> Markup
answer content = element "details" [] [ element "summary" [] [ text "Answer" ], paragraph content ]

-- | How the type is translated. In PureScript, laziness is visible in the types.
inPureScript :: String -> String -> Markup
inPureScript explanation source = element "section" [ "class" := "purescript" ]
  [ element "h3" [] [ text "In PureScript" ], code source, paragraph explanation ]

-- | A recorded run with one button for each step. The identifier must be unique on
-- | the page, because it ties the buttons together.
stepper :: String -> Run -> Markup
stepper identifier run = element "fieldset" [] $
  [ element "legend" [] [ element "code" [] [ text run.haskell ] ] ]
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

  picture :: Int -> Snapshot -> Markup
  picture step snapshot = element "figure" []
    [ scrollable [ frame step run ], element "figcaption" [] [ text snapshot.caption ] ]
