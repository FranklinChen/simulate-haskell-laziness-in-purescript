-- | Regenerates everything in `docs` except the style sheet, and the marked code
-- | blocks in `README.md`:
-- |
-- | ```bash
-- | spago run --main Generate
-- | ```
module Generate (main) where

import Prelude

import Data.Either (Either, either)
import Data.Foldable (fold)
import Data.Traversable (for)
import Effect (Effect)
import Effect.Exception (throw)
import Lesson (LessonCode, TypeCode, lessonPage)
import Markup (Markup, render)
import Node.Encoding (Encoding(..))
import Node.FS.Sync (readTextFile, writeTextFile)
import Programs (Program)
import Programs as Programs
import Replay (replay)
import Snippet (SnippetError, SourceFile, describeError, extract, fillDocument)
import Timeline (Run, comparison)
import Trace (record)
import TraceFile (renderTrace)

main :: Effect Unit
main = do
  haskell <- readSource "haskell/Reference.hs"
  purescript <- readSource "src/Laziness.purs"

  readme <- readTextFile UTF8 "README.md"
  writeTextFile UTF8 "README.md" =<< orThrow (fillDocument [ haskell, purescript ] readme)

  traces <- for Programs.allPrograms \program ->
    renderTrace program.haskell <$> record program.run
  writeTextFile UTF8 "docs/traces.txt" (fold traces)

  sharing <- runProgram Programs.sharing
  unusedElement <- runProgram Programs.unusedElement
  dataDefined <- runProgram Programs.dataDefined
  dataField <- runProgram Programs.dataField
  dataArgument <- runProgram Programs.dataArgument
  strictDefined <- runProgram Programs.strictDefined
  strictField <- runProgram Programs.strictField
  strictArgument <- runProgram Programs.strictArgument
  strictUnused <- runProgram Programs.strictUnused
  newtypeDefined <- runProgram Programs.newtypeDefined
  newtypeField <- runProgram Programs.newtypeField
  newtypeArgument <- runProgram Programs.newtypeArgument

  -- The two pictures in the README.
  writeMarkup "docs/undefined-field.svg" "" $
    comparison "Timelines for an undefined field" [ dataField, strictField, newtypeField ]
  writeMarkup "docs/undefined-argument.svg" "" $
    comparison "Timelines for an undefined argument" [ dataArgument, strictArgument, newtypeArgument ]

  code <- orThrow (lessonCode haskell purescript)
  writeMarkup "docs/index.html" "<!DOCTYPE html>\n" $ lessonPage code
    { sharing
    , unusedElement
    , dataDefined
    , dataField
    , dataArgument
    , strictDefined
    , strictField
    , strictArgument
    , strictUnused
    , newtypeDefined
    , newtypeField
    , newtypeArgument
    }

-- | Collect the code that the lesson shows.
lessonCode :: SourceFile -> SourceFile -> Either SnippetError LessonCode
lessonCode haskell purescript = do
  types <- extract "types" haskell
  forData <- typeCode "Data" "fData"
  forStrict <- typeCode "StrictData" "fStrict"
  forNewtype <- typeCode "Newtype" "fNewtype"
  pure { types, forData, forStrict, forNewtype }
  where
  typeCode :: String -> String -> Either SnippetError TypeCode
  typeCode typeName functionName = do
    declaration <- extract typeName haskell
    function <- extract functionName haskell
    translation <- extract typeName purescript
    pure { haskell: declaration <> "\n\n" <> function, purescript: translation }

readSource :: String -> Effect SourceFile
readSource path = { path, content: _ } <$> readTextFile UTF8 path

-- | Stop generating if a snippet cannot be found.
orThrow :: forall a. Either SnippetError a -> Effect a
orThrow = either (throw <<< describeError) pure

-- | Record a program and replay it for drawing.
runProgram :: Program -> Effect Run
runProgram program = do
  trace <- record program.run
  pure { haskell: program.haskell, thunks: program.thunks, snapshots: replay program.thunks trace }

-- | Write a document after the given first line.
writeMarkup :: String -> String -> Markup -> Effect Unit
writeMarkup path prologue markup = writeTextFile UTF8 path (prologue <> render markup <> "\n")
