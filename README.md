# Simulate Haskell laziness in PureScript

[![CI](https://github.com/FranklinChen/simulate-haskell-laziness-in-purescript/actions/workflows/ci.yml/badge.svg)](https://github.com/FranklinChen/simulate-haskell-laziness-in-purescript/actions/workflows/ci.yml)

What is the difference between these three Haskell types?

```haskell
data    Data       = MkData    Int
data    StrictData = MkStrict  !Int
newtype Newtype    = MkNewtype Int
```

With ordinary values they behave alike. The difference is in *when* things are
evaluated, and Haskell keeps that out of sight. PureScript looks much like
Haskell but is strict, so any laziness has to be written down. Translating the
three types into PureScript makes the difference visible in the types.

The examples come from [this video](https://www.youtube.com/watch?v=xOGsS9rApD8).

## A puzzle to start with

Define the same function for each type:

```haskell
fData    (MkData n)    = [1, n]
fStrict  (MkStrict n)  = [1, n]
fNewtype (MkNewtype n) = [1, n]
```

In Haskell, `undefined` crashes when it is evaluated and is harmless until then.
Before reading on, guess how much of the list each of these prints before it
crashes:

| Argument                     | `fData` | `fStrict` | `fNewtype` |
| ---------------------------- | ------- | --------- | ---------- |
| the constructor on `undefined` | ?     | ?         | ?          |
| `undefined` itself           | ?       | ?         | ?          |

## The one idea you need

A **thunk** is a suspended computation. PureScript's `Lazy a` is a thunk that
produces an `a`:

- `defer \_ -> x` creates a thunk without evaluating `x`.
- `force thunk` evaluates it, and remembers the result for next time.

In Haskell, every value may be a thunk. That gives one translation rule:

> A Haskell value of type `a` becomes a PureScript value of type `Lazy a`.

`undefined`, for example, has the Haskell type `a`, so here it is a `Lazy a`.

## The three types

Apply the rule to both the whole value and its field, then remove the `Lazy`
wherever Haskell does not have a thunk.

### `data`: two thunks

```purescript
type Data = Lazy Data'
data Data' = MkData (Lazy Int)
```

The value is a thunk, and so is its field. Pattern matching has to find out which
constructor it has, so it forces the outer thunk. It leaves the field alone.

### `data` with a strict field: one thunk, around everything

```purescript
type StrictData = Lazy StrictData'
data StrictData' = MkStrict Int

mkStrict :: Lazy Int -> StrictData
mkStrict lazyN = defer \_ -> MkStrict (force lazyN)
```

The field is a plain `Int`, so it must be evaluated before the constructor can
exist.

It is tempting to read `!` as "evaluate the field right now". Look at where the
`force` is: *inside* the `defer`. The `!` really means "whenever the constructor
is evaluated, evaluate the field too". `MkStrict undefined` is harmless until
something demands it.

### `newtype`: one thunk, around the field

```purescript
newtype Newtype = MkNewtype (Lazy Int)
```

A newtype constructor exists only at compile time. There is nothing to evaluate
at run time, so there is no outer thunk, and pattern matching forces nothing.

### Side by side

| Haskell                           | Outer thunk? | Field thunk? | Matching evaluates        |
| --------------------------------- | ------------ | ------------ | ------------------------- |
| `data Data = MkData Int`          | yes          | yes          | the constructor           |
| `data StrictData = MkStrict !Int` | yes          | no           | the constructor and field |
| `newtype Newtype = MkNewtype Int` | no           | yes          | nothing                   |

## The answer

| Argument                     | `fData`      | `fStrict`    | `fNewtype`   |
| ---------------------------- | ------------ | ------------ | ------------ |
| the constructor on `undefined` | `[1,` crash | crash       | `[1,` crash  |
| `undefined` itself           | crash        | crash        | `[1,` crash  |

- **First row:** `fStrict` stands out, because evaluating its constructor also
  evaluates the field. The other two get as far as printing the field.
- **Second row:** `fNewtype` stands out, because it has no constructor to
  evaluate. For a newtype, `undefined` and `MkNewtype undefined` are the same
  value, which is why its two answers are equal.

Each column is different, so these two experiments are enough to tell the three
types apart.

## Run it

You need [Node.js](https://nodejs.org/) and these tools (the versions CI uses):

```bash
npm install --global purescript@0.15.17 spago@1.0.6
```

Then:

```bash
spago run    # print the demonstration
spago test   # check every claim above
```

The heart of the demonstration's output:

```text
2. An undefined field: only the strict field is evaluated by the match.

  fData (MkData undefined)  =>  [1,*** Exception: undefined
  fStrict (MkStrict undefined)  =>  *** Exception: undefined
  fNewtype (MkNewtype undefined)  =>  [1,*** Exception: undefined

3. An undefined argument: only the newtype match succeeds.

  fData undefined  =>  *** Exception: undefined
  fStrict undefined  =>  *** Exception: undefined
  fNewtype undefined  =>  [1,*** Exception: undefined
```

## Read the code

Start with `src/Laziness.purs`. It is the whole lesson, and it is written to be
read from top to bottom.

| File                     | Purpose                                              |
| ------------------------ | ---------------------------------------------------- |
| `src/Laziness.purs`      | The three types, their functions, and `undefined`    |
| `src/Observe.purs`       | Prints a list piece by piece, and catches the crash  |
| `src/Observe.js`         | Writes to standard output without a newline          |
| `src/Main.purs`          | The demonstration                                    |
| `test/LazinessTest.purs` | Checks what each type evaluates, and when            |
| `test/ObserveTest.purs`  | Checks the printing that the other tests rely on     |
| `test/Transcript.purs`   | Records what was printed before a crash              |

## Exercises

1. In `mkStrict`, move the `force` outside the `defer`. Which tests fail, and
   what would that version of `!` mean?
2. Add `data Both = MkBoth Int !Int`. Where does each `Lazy` go? What should
   matching on `MkBoth undefined 2` evaluate, and what about
   `MkBoth 1 undefined`?
3. `takeN` takes all its steps at once. Make it lazy, like Haskell's `take`, so
   that it walks the list only as elements are demanded.

## Limits of the simulation

- **Function calls are still strict.** Calling `fData undefined` in PureScript
  crashes immediately, whereas in Haskell the call is itself a thunk. The
  demonstration and the tests therefore write `defer \_ -> fData undefined`.
- **Only what matters is lazy.** Translating Haskell completely would wrap every
  argument and result in `Lazy`. For example, `takeN` takes a plain `Int`.

To work on the project itself, see [AGENTS.md](AGENTS.md).
