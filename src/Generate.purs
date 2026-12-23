-- | Regenerates everything in `docs` except the style sheet and the script, and the
-- | marked code blocks in `README.md`:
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
import Programs (DataType(..), Given(..), Use(..))
import Programs as Programs
import Run (runProgram)
import Snippet (SnippetError, SourceFile, describeError, extract, fillDocument)
import Timeline (comparison)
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
  dataDefined <- whole LazyField DefinedField
  dataField <- whole LazyField UndefinedField
  dataArgument <- whole LazyField UndefinedArgument
  strictDefined <- whole StrictField DefinedField
  strictField <- whole StrictField UndefinedField
  strictArgument <- whole StrictField UndefinedArgument
  strictUnused <- runExperiment StrictField UndefinedField ArgumentIgnored
  newtypeDefined <- whole NoConstructor DefinedField
  newtypeField <- whole NoConstructor UndefinedField
  newtypeArgument <- whole NoConstructor UndefinedArgument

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
  where
  whole dataType given = runExperiment dataType given WholeList
  runExperiment dataType given use = runProgram (Programs.experiment { dataType, given, use })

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

-- | Write a document after the given first line.
writeMarkup :: String -> String -> Markup -> Effect Unit
writeMarkup path prologue markup = writeTextFile UTF8 path (prologue <> render markup <> "\n")
