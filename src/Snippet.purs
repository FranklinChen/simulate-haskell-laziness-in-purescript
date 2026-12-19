-- | Copies code from source files into the lesson and the README, so that the code
-- | a reader sees is always code that is compiled and run.
-- |
-- | A snippet is marked by two comments, in PureScript and Haskell alike:
-- |
-- | ```text
-- | -- snippet: Newtype
-- | newtype Newtype = MkNewtype Int
-- | -- end: Newtype
-- | ```
-- |
-- | Snippets may contain one another. All comment lines are left out of the copy.
module Snippet
  ( SnippetError(..)
  , SourceFile
  , describeError
  , extract
  , fillDocument
  ) where

import Prelude

import Data.Array as Array
import Data.Either (Either, note)
import Data.Generic.Rep (class Generic)
import Data.Maybe (Maybe(..), isJust)
import Data.Show.Generic (genericShow)
import Data.String (Pattern(..), joinWith, split, stripPrefix, stripSuffix, trim)

-- | A source file that snippets can be taken from.
type SourceFile = { path :: String, content :: String }

data SnippetError
  = UnknownFile String -- ^ a document refers to a file that was not supplied
  | MissingMarker String -- ^ this marker does not occur
  | MissingCodeBlock String -- ^ no code block follows this marker in a document

derive instance Eq SnippetError
derive instance Generic SnippetError _

instance Show SnippetError where
  show = genericShow

describeError :: SnippetError -> String
describeError = case _ of
  UnknownFile path -> "Snippets cannot be taken from this file: " <> path
  MissingMarker marker -> "This marker is missing: " <> marker
  MissingCodeBlock marker -> "No complete code block follows this marker: " <> marker

-- | The code between the two markers with this name.
extract :: String -> SourceFile -> Either SnippetError String
extract name source = do
  { after } <- splitAt ("-- snippet: " <> name) (lines source.content)
  { before } <- splitAt ("-- end: " <> name) after
  pure (joinWith "\n" (tidyBlankLines (Array.filter (not <<< isComment) before)))
  where
  splitAt marker =
    note (MissingMarker (source.path <> ": " <> marker)) <<< splitAtLine (_ == marker)

  isComment line = isJust (stripPrefix (Pattern "--") (trim line))

-- | Refresh the code blocks of a Markdown document. A block to be filled follows a
-- | comment that names a file and a snippet:
-- |
-- | ```text
-- | <!-- snippet: haskell/Reference.hs types -->
-- | ```
fillDocument :: Array SourceFile -> String -> Either SnippetError String
fillDocument sources document = joinWith "\n" <$> fill (lines document)
  where
  fill :: Array String -> Either SnippetError (Array String)
  fill remaining = case splitAtLine (isJust <<< parseReference) remaining of
    Nothing -> pure remaining
    Just { before, line, after } -> do
      code <- lookUp line
      block <- note (MissingCodeBlock line) (splitBlock after)
      rest <- fill block.after
      pure (before <> [ line, block.opening, code, fence ] <> rest)

  lookUp :: String -> Either SnippetError String
  lookUp line = do
    reference <- note (MissingMarker line) (parseReference line)
    source <- note (UnknownFile reference.path)
      (Array.find (\file -> file.path == reference.path) sources)
    extract reference.name source

-- | The file and the snippet that a comment in a document names.
parseReference :: String -> Maybe { path :: String, name :: String }
parseReference line = do
  body <- stripSuffix (Pattern " -->") =<< stripPrefix (Pattern "<!-- snippet: ") line
  case split (Pattern " ") body of
    [ path, name ] -> Just { path, name }
    _ -> Nothing

-- | Take the code block that starts on the first line. Its old content is dropped.
splitBlock :: Array String -> Maybe { opening :: String, after :: Array String }
splitBlock document = do
  { head: opening, tail } <- Array.uncons document
  _ <- stripPrefix (Pattern fence) opening
  { after } <- splitAtLine (_ == fence) tail
  pure { opening, after }

fence :: String
fence = "```"

lines :: String -> Array String
lines = split (Pattern "\n")

-- | Split at the first line that satisfies a condition.
splitAtLine
  :: (String -> Boolean)
  -> Array String
  -> Maybe { before :: Array String, line :: String, after :: Array String }
splitAtLine condition allLines = do
  index <- Array.findIndex condition allLines
  line <- Array.index allLines index
  pure { before: Array.take index allLines, line, after: Array.drop (index + 1) allLines }

-- | Removing comments leaves gaps. Keep at most one blank line in a row, and none
-- | at either end.
tidyBlankLines :: Array String -> Array String
tidyBlankLines = Array.dropWhile isBlank >>> Array.foldl add [] >>> dropLastBlank
  where
  add kept line
    | isBlank line && (isBlank <$> Array.last kept) == Just true = kept
    | otherwise = Array.snoc kept line

  dropLastBlank kept = case Array.unsnoc kept of
    Just { init, last } | isBlank last -> init
    _ -> kept

isBlank :: String -> Boolean
isBlank line = trim line == ""
