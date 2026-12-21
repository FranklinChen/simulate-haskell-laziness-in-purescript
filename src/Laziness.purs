-- | The lesson itself: Haskell's `data`, strict fields, and `newtype`,
-- | translated into PureScript.
-- |
-- | Haskell is lazy by default and PureScript is strict by default, so the
-- | laziness that Haskell leaves implicit has to be written down here. One rule
-- | drives every translation in this module:
-- |
-- | > A Haskell value of type `a` becomes a PureScript value of type `Lazy a`.
-- |
-- | A `Lazy a` is a *thunk*: a suspended computation that runs the first time
-- | it is passed to `force`, and remembers its result from then on. `defer`
-- | creates a thunk.
-- |
-- | The three types below differ only in where `Lazy` appears:
-- |
-- | | Haskell                         | Around the constructor | Around the field |
-- | | ------------------------------- | ---------------------- | ---------------- |
-- | | `data Data = MkData Int`        | `Lazy`                 | `Lazy`           |
-- | | `data StrictData = MkStrict !Int` | `Lazy`               | none             |
-- | | `newtype Newtype = MkNewtype Int` | none                 | `Lazy`           |
-- |
-- | (The `snippet` and `end` comments mark code that is copied into the lesson and
-- | the README. See `Snippet`.)
module Laziness
  ( Data
  , Data'(..)
  , Newtype(..)
  , StrictData
  , StrictData'(..)
  , fData
  , fNewtype
  , fStrict
  , lazyIf
  , mkData
  , mkStrict
  , oneTwoThree
  , takeN
  , undefined
  ) where

import Prelude

import Data.Lazy (Lazy, defer, force)
import Data.List.Lazy (List, cons, nil, step)
import Data.List.Lazy.Types (Step(..))
import Partial.Unsafe (unsafeCrashWith)

--------------------------------------------------------------------------------
-- undefined
--------------------------------------------------------------------------------

-- | Haskell: `undefined :: a`
-- |
-- | A value that crashes when it is evaluated, and is harmless until then. That
-- | makes it a good detector: wherever the crash appears is where evaluation
-- | happened.
-- |
-- | By the translation rule, Haskell's `a` becomes `Lazy a`. Without the
-- | `defer`, strict PureScript would crash while loading this module. The message
-- | is the one that GHC gives.
undefined :: forall a. Lazy a
undefined = defer \_ -> unsafeCrashWith "Prelude.undefined"

--------------------------------------------------------------------------------
-- data: lazy constructor, lazy field
--------------------------------------------------------------------------------

-- snippet: Data

-- | Haskell: `data Data = MkData Int`
-- |
-- | There are two places to suspend evaluation: the outer `Lazy` delays finding
-- | out which constructor we have, and the inner one delays the field.
type Data = Lazy Data'

-- | The evaluated form of `Data`: the constructor is known, but its field may
-- | still be an unevaluated thunk.
data Data' = MkData (Lazy Int)

-- end: Data

-- | Haskell: the expression `MkData n`
-- |
-- | Evaluates nothing, and neither does forcing the result: that reveals the
-- | constructor and leaves the field alone.
mkData :: Lazy Int -> Data
mkData lazyN = defer \_ -> MkData lazyN

-- | Haskell:
-- |
-- | ```haskell
-- | fData :: Data -> [Int]
-- | fData (MkData n) = [1, n]
-- | ```
-- |
-- | Matching on a `data` constructor forces the outer thunk, because we have to
-- | see the constructor. The field passes through unevaluated.
fData :: Data -> List (Lazy Int)
fData lazyData = case force lazyData of
  MkData lazyN -> oneAnd lazyN

--------------------------------------------------------------------------------
-- data with a strict field: lazy constructor, evaluated field
--------------------------------------------------------------------------------

-- snippet: StrictData

-- | Haskell: `data StrictData = MkStrict !Int`
-- |
-- | The value as a whole is still lazy. Only the field has lost its `Lazy`.
type StrictData = Lazy StrictData'

-- | The evaluated form of `StrictData`. The field is a plain `Int`, so the type
-- | itself guarantees that it has already been evaluated.
-- |
-- | To translate a Haskell expression `MkStrict n`, use `mkStrict`.
data StrictData' = MkStrict Int

-- | Haskell: the expression `MkStrict n`
-- |
-- | The `!` does not mean "evaluate the field right now". It means "whenever
-- | the constructor is evaluated, evaluate the field as well". That is why the
-- | `force` sits inside the `defer`: `mkStrict undefined` is harmless until
-- | something demands it.
mkStrict :: Lazy Int -> StrictData
mkStrict lazyN = defer \_ -> MkStrict (force lazyN)

-- end: StrictData

-- | Haskell:
-- |
-- | ```haskell
-- | fStrict :: StrictData -> [Int]
-- | fStrict (MkStrict n) = [1, n]
-- | ```
-- |
-- | Matching forces the outer thunk, exactly as in `fData`. This time, though,
-- | that thunk also evaluates the field (see `mkStrict`).
fStrict :: StrictData -> List (Lazy Int)
fStrict lazyStrict = case force lazyStrict of
  -- `n` is already evaluated. `pure` wraps it as a `Lazy Int` only because that
  -- is the element type of the list.
  MkStrict n -> oneAnd (pure n)

--------------------------------------------------------------------------------
-- newtype: no constructor at run time, lazy field
--------------------------------------------------------------------------------

-- snippet: Newtype

-- | Haskell: `newtype Newtype = MkNewtype Int`
-- |
-- | A newtype constructor exists only at compile time, so there is nothing to
-- | suspend and no outer `Lazy`. At run time a `Newtype` *is* its `Lazy Int`.
-- | PureScript's own `newtype` is erased in the same way.
newtype Newtype = MkNewtype (Lazy Int)

-- end: Newtype

-- | Haskell:
-- |
-- | ```haskell
-- | fNewtype :: Newtype -> [Int]
-- | fNewtype (MkNewtype n) = [1, n]
-- | ```
-- |
-- | Compare this with `fData`: there is no `force`. Matching on a newtype only
-- | relabels the value, so it can never crash.
fNewtype :: Newtype -> List (Lazy Int)
fNewtype (MkNewtype lazyN) = oneAnd lazyN

-- | Haskell: `[1, n]`
-- |
-- | The shared result of the three functions above. In a Haskell list every
-- | element is lazy, hence `List (Lazy Int)`.
oneAnd :: Lazy Int -> List (Lazy Int)
oneAnd lazyN = cons (pure 1) (cons lazyN nil)

--------------------------------------------------------------------------------
-- Further examples
--------------------------------------------------------------------------------

-- | Haskell: `[1, 2, 3]`
oneTwoThree :: Lazy (List (Lazy Int))
oneTwoThree = defer \_ -> cons (pure 1) (cons (pure 2) (cons (pure 3) nil))

-- | Haskell: `take`
-- |
-- | Keeps at most the first `n` elements. It walks the list but never forces an
-- | element, so an `undefined` element does no harm here.
-- |
-- | One difference from Haskell: the recursive call is an ordinary strict
-- | PureScript argument, so all `n` steps happen at once instead of on demand.
takeN :: forall a. Int -> List (Lazy a) -> List (Lazy a)
takeN n list
  | n <= 0 = nil
  | otherwise = case step list of
      Nil -> nil
      Cons lazyX rest -> cons lazyX (takeN (n - 1) rest)

-- | Haskell:
-- |
-- | ```haskell
-- | lazyIf :: Bool -> a -> a -> a
-- | lazyIf condition t e = if condition then t else e
-- | ```
-- |
-- | In a lazy language `if` can be an ordinary function, because the branch not
-- | taken is never evaluated. The outer `defer` keeps the condition unevaluated
-- | too, until someone demands the result.
lazyIf :: forall a. Lazy Boolean -> Lazy a -> Lazy a -> Lazy a
lazyIf condition thenBranch elseBranch = defer \_ ->
  if force condition then force thenBranch else force elseBranch
