-- | Tests for the lesson: what each type evaluates, and when.
-- |
-- | Checking only *that* something crashes would prove little, since the types
-- | differ in *when* they crash. So most tests compare a whole transcript: the
-- | text printed before the crash, and the crash itself.
module Test.LazinessTest (tests) where

import Prelude

import Data.Either (isLeft, isRight)
import Data.Lazy (Lazy, defer, force)
import Data.List.Lazy (List, cons, nil, take)
import Effect.Class (liftEffect)
import Effect.Exception (try)
import Laziness (Newtype(..), fData, fNewtype, fStrict, lazyIf, mkData, mkStrict, oneTwoThree, takeN, undefined)
import Observe (evaluate)
import Programs (DataType(..), Given(..), Program, Use(..), experiment, unusedElement)
import Test.Transcript (Transcript, crashedAfter, printed, transcriptOf)
import Test.Unit (Test, TestSuite, suite, test)
import Test.Unit.Assert as Assert
import Test.Unit.QuickCheck (quickCheck)
import Trace (ignoreEvents)

-- | Check exactly what printing a list produces.
shouldPrint :: Lazy (List (Lazy Int)) -> Transcript -> Test
shouldPrint lazyList expected = do
  actual <- liftEffect (transcriptOf lazyList)
  Assert.equal expected actual

-- | Check exactly what one of the example programs prints.
shouldRunTo :: Program -> Transcript -> Test
shouldRunTo program = shouldPrint (program.run ignoreEvents)

-- | The program that prints the whole result of matching.
whole :: DataType -> Given -> Program
whole dataType given = experiment { dataType, given, use: WholeList }

-- | Check that forcing a thunk crashes.
-- |
-- | Callers wrap the whole expression in `defer`, so that if it wrongly crashes
-- | while being built, one test fails instead of the entire run stopping.
shouldCrash :: forall a. Lazy a -> Test
shouldCrash lazyX = do
  result <- liftEffect (try (evaluate lazyX))
  Assert.assert "expected a crash, but evaluation succeeded" (isLeft result)

-- | Check that forcing a thunk succeeds. Only the outermost layer is forced;
-- | thunks inside the result stay unevaluated.
shouldEvaluate :: forall a. Lazy a -> Test
shouldEvaluate lazyX = do
  result <- liftEffect (try (evaluate lazyX))
  Assert.assert "expected evaluation to succeed, but it crashed" (isRight result)

-- | Evaluate every element, so that lists can be compared with `==`.
values :: List (Lazy Int) -> List Int
values = map force

-- | The list every match should produce for a defined field: `[1, n]`.
oneAnd :: Int -> List Int
oneAnd n = cons 1 (cons n nil)

tests :: TestSuite
tests = do
  suite "Constructors" do
    test "evaluating MkData leaves its field alone" do
      shouldEvaluate (mkData undefined)
    test "evaluating MkStrict evaluates its field" do
      shouldCrash (defer \_ -> force (mkStrict undefined))
    test "building MkStrict evaluates nothing" do
      -- The inner `mkStrict undefined` is built but never forced.
      shouldEvaluate (defer \_ -> mkStrict undefined)

  suite "Matching a defined value gives [1, n]" do
    test "fData (MkData n)" do
      quickCheck \n -> values (fData (mkData (pure n))) == oneAnd n
    test "fStrict (MkStrict n)" do
      quickCheck \n -> values (fStrict (mkStrict (pure n))) == oneAnd n
    test "fNewtype (MkNewtype n)" do
      quickCheck \n -> values (fNewtype (MkNewtype (pure n))) == oneAnd n

  suite "Matching an undefined field" do
    test "fData (MkData undefined) crashes at the second element" do
      whole LazyField UndefinedField `shouldRunTo` crashedAfter "[1,"
    test "fStrict (MkStrict undefined) crashes before printing" do
      whole StrictField UndefinedField `shouldRunTo` crashedAfter ""
    test "fNewtype (MkNewtype undefined) crashes at the second element" do
      whole NoConstructor UndefinedField `shouldRunTo` crashedAfter "[1,"

  suite "Matching an undefined argument" do
    test "fData undefined crashes before printing" do
      whole LazyField UndefinedArgument `shouldRunTo` crashedAfter ""
    test "fStrict undefined crashes before printing" do
      whole StrictField UndefinedArgument `shouldRunTo` crashedAfter ""
    test "fNewtype undefined crashes at the second element" do
      whole NoConstructor UndefinedArgument `shouldRunTo` crashedAfter "[1,"

  suite "takeN" do
    test "keeps the first elements" do
      (defer \_ -> takeN 2 (force oneTwoThree)) `shouldPrint` printed "[1,2]"
    test "stops at the end of a short list" do
      (defer \_ -> takeN 5 (force oneTwoThree)) `shouldPrint` printed "[1,2,3]"
    test "agrees with the library's take for every count" do
      quickCheck \n -> values (takeN n (force oneTwoThree)) == values (take n (force oneTwoThree))
    test "never evaluates an element" do
      unusedElement `shouldRunTo` printed "[1]"

  suite "lazyIf" do
    test "chooses the same branch as the built-in if" do
      quickCheck \condition (t :: Int) e ->
        force (lazyIf (pure condition) (pure t) (pure e)) == if condition then t else e
    test "never evaluates the branch not taken" do
      shouldEvaluate (lazyIf (pure true) (pure 1) undefined)
      shouldEvaluate (lazyIf (pure false) undefined (pure 1))
    test "evaluates the condition when the result is demanded" do
      shouldCrash (defer \_ -> force (lazyIf undefined (pure 1) (pure 2)))
    test "does not evaluate the condition before then" do
      shouldEvaluate (defer \_ -> lazyIf undefined (pure 1) (pure 2))
