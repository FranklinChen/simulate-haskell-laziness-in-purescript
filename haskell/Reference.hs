{-# LANGUAGE RankNTypes #-}

-- | The same programs as @src/Programs.purs@, in real Haskell.
--
-- Run it with @runghc haskell/Reference.hs@. It prints a trace of each program in
-- the format of @docs/traces.txt@, which PureScript generates. CI requires the two
-- to be identical, which is how we know that the simulation, and every picture
-- made from it, shows what Haskell really does.
--
-- Use @scripts/compare-with-ghc.sh@ to make the comparison.
--
-- It needs only the @base@ library, so there is no Cabal project.
module Main (main) where

import Control.Exception (ErrorCall (..), evaluate, throwIO, try)
import Data.Foldable (for_, traverse_)
import Data.IORef (modifyIORef', newIORef, readIORef)
import System.IO.Unsafe (unsafePerformIO)

-- The types and functions of the lesson ---------------------------------------

-- The "snippet" and "end" comments mark code that the generator copies into the
-- lesson and the README. See src/Snippet.purs.

-- snippet: types
-- snippet: Data
data Data = MkData Int
-- end: Data
-- snippet: StrictData
data StrictData = MkStrict !Int
-- end: StrictData
-- snippet: Newtype
newtype Newtype = MkNewtype Int
-- end: Newtype
-- end: types

-- snippet: functions
-- snippet: fData
fData :: Data -> [Int]
fData (MkData n) = [1, n]
-- end: fData

-- snippet: fStrict
fStrict :: StrictData -> [Int]
fStrict (MkStrict n) = [1, n]
-- end: fStrict

-- snippet: fNewtype
fNewtype :: Newtype -> [Int]
fNewtype (MkNewtype n) = [1, n]
-- end: fNewtype
-- end: functions

-- Recording -------------------------------------------------------------------

data Thunk = Argument | Field | Variable

data Event
  = Began Thunk
  | Returned Thunk String
  | Threw Thunk
  | Printed String

type Recorder = Event -> IO ()

-- | Wrap a value so that evaluating it is reported. The function describes the
-- result, and must not evaluate anything further.
probe :: Recorder -> Thunk -> (a -> String) -> a -> a
probe report thunk describe x = unsafePerformIO $ do
  report (Began thunk)
  result <- try (evaluate x)
  case result of
    Left failure -> do
      report (Threw thunk)
      throwIO (failure :: ErrorCall)
    Right value -> do
      report (Returned thunk (describe value))
      pure value
{-# NOINLINE probe #-}

-- | Print a list one character at a time, recording every event. The characters
-- come from Haskell's own 'show', which produces them lazily.
record :: (Recorder -> [Int]) -> IO ([Event], Either ErrorCall ())
record program = do
  eventsRef <- newIORef []
  let report event = modifyIORef' eventsRef (event :)
  ending <- try (traverse_ (\char -> report (Printed [char])) (show (program report)))
  events <- readIORef eventsRef
  pure (mergePrinted (reverse events), ending)

-- | Join text printed without any evaluation in between.
mergePrinted :: [Event] -> [Event]
mergePrinted (Printed a : Printed b : rest) = mergePrinted (Printed (a ++ b) : rest)
mergePrinted (event : rest) = event : mergePrinted rest
mergePrinted [] = []

-- The programs ----------------------------------------------------------------

programs :: [(String, Recorder -> [Int])]
programs =
  [ ( "let n = 2 + 3 in [n, n]"
    , \report -> let n = probe report Variable show (2 + 3) in [n, n]
    )
  , ( "let n = undefined in take 1 [1, n]"
    , \report -> let n = probe report Variable show undefined in take 1 [1, n]
    )
  ]
    ++ concatMap experiments uses

-- | A way to use a function and its argument, in writing and for real.
data Use = Use (String -> String -> String) (forall a. (a -> [Int]) -> a -> [Int])

uses :: [Use]
uses =
  [ Use (\f x -> f ++ " " ++ x) (\f x -> f x)
  , Use (\f x -> "take 1 (" ++ f ++ " " ++ x ++ ")") (\f x -> take 1 (f x))
  , Use (\_ x -> "const [1] " ++ x) (\_ x -> const [1] x)
  ]

-- | Every type with a defined field, an undefined field, and an undefined argument.
experiments :: Use -> [(String, Recorder -> [Int])]
experiments (Use write use) =
  concatMap withField [("10", 10), ("undefined", undefined)]
    ++ [ ( write "fData" "undefined"
         , \report -> use fData (probe report Argument describeData undefined)
         )
       , ( write "fStrict" "undefined"
         , \report -> use fStrict (probe report Argument describeStrict undefined)
         )
       , ( write "fNewtype" "undefined"
         , \report -> use fNewtype (probe report Argument describeNewtype undefined)
         )
       ]
  where
    withField :: (String, Int) -> [(String, Recorder -> [Int])]
    withField (source, n) =
      [ (write "fData" ("(MkData " ++ source ++ ")"), \report -> use fData (dataOf report n))
      , (write "fStrict" ("(MkStrict " ++ source ++ ")"), \report -> use fStrict (strictOf report n))
      , (write "fNewtype" ("(MkNewtype " ++ source ++ ")"), \report -> use fNewtype (newtypeOf report n))
      ]

-- | @MkData n@, with probes on the argument and the field.
dataOf :: Recorder -> Int -> Data
dataOf report n = probe report Argument describeData (MkData (probe report Field show n))

-- | @MkStrict n@, with probes on the argument and the field.
strictOf :: Recorder -> Int -> StrictData
strictOf report n = probe report Argument describeStrict (MkStrict (probe report Field show n))

-- | @MkNewtype n@, with a probe on the field, the only thunk there is.
newtypeOf :: Recorder -> Int -> Newtype
newtypeOf report n = MkNewtype (probe report Field show n)

describeData :: Data -> String
describeData (MkData _) = "MkData _"

describeStrict :: StrictData -> String
describeStrict (MkStrict n) = "MkStrict " ++ show n

describeNewtype :: Newtype -> String
describeNewtype (MkNewtype n) = show n

-- Output ----------------------------------------------------------------------

label :: Thunk -> String
label Argument = "argument"
label Field = "field"
label Variable = "n"

renderEvent :: Event -> String
renderEvent (Began thunk) = "begin " ++ label thunk
renderEvent (Returned thunk value) = "return " ++ label thunk ++ " = " ++ value
renderEvent (Threw thunk) = "crash " ++ label thunk
renderEvent (Printed text) = "print " ++ text

renderEnding :: Either ErrorCall () -> String
renderEnding (Right ()) = "finished"
renderEnding (Left (ErrorCall message)) = "crashed: " ++ message

main :: IO ()
main = for_ programs $ \(source, program) -> do
  (events, ending) <- record program
  putStrLn source
  for_ events $ \event -> putStrLn ("  " ++ renderEvent event)
  putStrLn ("  " ++ renderEnding ending)
