# Simulate Haskell laziness in PureScript

[![CI](https://github.com/FranklinChen/simulate-haskell-laziness-in-purescript/actions/workflows/ci.yml/badge.svg)](https://github.com/FranklinChen/simulate-haskell-laziness-in-purescript/actions/workflows/ci.yml)

**Interactive lesson: <https://franklinchen.github.io/simulate-haskell-laziness-in-purescript/>**

What is the difference between these three Haskell types?

<!-- snippet: haskell/Reference.hs types -->
```haskell
data Data = MkData Int
data StrictData = MkStrict !Int
newtype Newtype = MkNewtype Int
```

With ordinary values they behave alike. The difference is in *when* things are
evaluated, and Haskell keeps that out of sight. This project makes it visible in
two ways:

- **In pictures**, generated from recordings of real runs.
- **In types**, by translating Haskell into PureScript. It looks much like Haskell
  but is strict, so any laziness has to be written down.

The examples come from [this video](https://www.youtube.com/watch?v=xOGsS9rApD8).

## Start with the visual lesson

**[Open the lesson](https://franklinchen.github.io/simulate-haskell-laziness-in-purescript/)**

In five short chapters, you predict what happens, watch the recording move step by step,
and then read the explanation. In a sixth, you build your own experiments, and the
PureScript runs in your browser. Nothing needs to be installed. To read it offline, clone the
repository and open `docs/index.html`.

A second lesson, [What a proof cannot see](https://franklinchen.github.io/laziness-lean/),
continues the story in Lean, where lazy and strict programs are provably equal.

## The lesson in two pictures

Take the same function for each type:

<!-- snippet: haskell/Reference.hs functions -->
```haskell
fData :: Data -> [Int]
fData (MkData n) = [1, n]

fStrict :: StrictData -> [Int]
fStrict (MkStrict n) = [1, n]

fNewtype :: Newtype -> [Int]
fNewtype (MkNewtype n) = [1, n]
```

In Haskell, `undefined` crashes when it is evaluated and is harmless until then, so
a crash reveals when evaluation happens. Time runs from left to right.

**An undefined field.** Only `fStrict` crashes before printing anything, because
its field is evaluated *during* the evaluation of the argument:

![Timelines for an undefined field. fData and fNewtype print "[1," and then crash. fStrict crashes before printing anything.](docs/undefined-field.svg)

**An undefined argument.** Only `fNewtype` prints something. A newtype has no
constructor at run time, so matching on it evaluates nothing:

![Timelines for an undefined argument. fData and fStrict crash before printing anything. fNewtype prints "[1," and then crashes.](docs/undefined-argument.svg)

Each type behaves differently across the two experiments, so together they tell
the three types apart.

## Why you can trust the pictures

None of them is drawn by hand:

1. Each thunk is wrapped in a *probe*, which reports when its evaluation begins
   and how it ends. The functions being studied are not modified.
2. The programs run, and their reports are recorded in
   [docs/traces.txt](docs/traces.txt).
3. The pictures are generated from the recordings.
4. [haskell/Reference.hs](haskell/Reference.hs) runs the same programs with the
   same probes in real Haskell. CI fails unless both recordings are identical.
5. The label of each picture, such as `fData (MkData undefined)`, is also run as a
   Haskell expression. It must print the same text and end in the same way.

The code shown here and in the lesson is copied from the source files by the same
generator.

## The translation into PureScript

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

<!-- snippet: src/Laziness.purs Data -->
```purescript
type Data = Lazy Data'

data Data' = MkData (Lazy Int)
```

The value is a thunk, and so is its field. Pattern matching has to find out which
constructor it has, so it forces the outer thunk. It leaves the field alone.

### `data` with a strict field: one thunk, around everything

<!-- snippet: src/Laziness.purs StrictData -->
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

<!-- snippet: src/Laziness.purs Newtype -->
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

## Run it

You need [Node.js](https://nodejs.org/) and these tools (the versions CI uses):

```bash
npm install --global purescript@0.15.17 spago@1.0.6 esbuild@0.28.2
```

Then:

```bash
spago run                  # print what each program prints
spago run --main Generate  # record the programs and regenerate docs/
spago bundle               # rebuild the script of the lesson page
spago test                 # run the tests
```

With [GHC](https://www.haskell.org/ghcup/) installed, you can compare the
recordings with real Haskell yourself:

```bash
scripts/compare-with-ghc.sh
```

## Read the code

Start with `src/Laziness.purs`, which contains the three types and is written to be
read from top to bottom. Then look at `probe` in `src/Trace.purs`.

| File                   | Purpose                                                  |
| ---------------------- | -------------------------------------------------------- |
| `src/Laziness.purs`    | The three types, their functions, and `undefined`        |
| `src/Programs.purs`    | The example programs, with probes                        |
| `src/Observe.purs`     | Prints a list piece by piece, and catches the crash      |
| `src/Trace.purs`       | Probes, and recording a run                              |
| `src/Replay.purs`      | Turns a recording into steps, with captions              |
| `src/Diagram.purs`     | Draws which thunks exist, and what asks for them         |
| `src/Timeline.purs`    | Draws the whole story from left to right                 |
| `src/Laboratory.purs`  | The experiments that readers build themselves            |
| `src/Lesson.purs`      | The text of the visual lesson                            |
| `src/Snippet.purs`     | Copies code from the source into the lesson and README   |
| `src/Generate.purs`    | Writes the page and the pictures in `docs`               |
| `haskell/Reference.hs` | The same programs in Haskell                             |

## Exercises

1. In `mkStrict`, evaluate the field too early:

   ```purescript
   mkStrict lazyN = let n = force lazyN in defer \_ -> MkStrict n
   ```

   Predict which recordings change. Then run `spago run --main Generate` and look at
   `git diff docs/traces.txt`.

   <details><summary>Answer</summary>

   Those that contain `MkStrict`. The field is now evaluated before the
   argument, not inside it, and `const [1] (MkStrict undefined)` crashes although nothing
   needs the constructor.

   </details>
2. Add the program `let n = 2 + 3 in take 1 [n, n]` to `src/Programs.purs` and
   `haskell/Reference.hs`, at the same place in both lists. Predict its recording, then
   regenerate `docs/` and run `scripts/compare-with-ghc.sh`.
3. Add the type `data Both = MkBoth Int !Int`. Where does each `Lazy` go? What
   should matching on `MkBoth undefined 2` evaluate, and what about
   `MkBoth 1 undefined`?

   <details><summary>Answer</summary>

   ```purescript
   type Both = Lazy Both'

   data Both' = MkBoth (Lazy Int) Int

   mkBoth :: Lazy Int -> Lazy Int -> Both
   mkBoth lazyA lazyB = defer \_ -> MkBoth lazyA (force lazyB)
   ```

   Matching always evaluates the constructor and the second field. So it succeeds on
   `MkBoth undefined 2` and crashes on `MkBoth 1 undefined`.

   </details>
4. `takeN` takes all its steps at once. Make it lazy, like Haskell's `take`, so
   that it walks the list only as elements are demanded. To see the difference, print
   the first two elements of a list whose tail is `undefined`.

   <details><summary>Hint</summary>

   A `List` from `Data.List.Lazy` is a wrapper around a `Lazy (Step a)`. Its constructor
   is in `Data.List.Lazy.Types`, so you can `defer` the whole body of `takeN`.

   </details>

## Limits of the simulation

- **GHC may evaluate earlier when it optimizes.** Haskell promises the result of a
  program, not the order of evaluation. The recordings are compared with unoptimized
  code, which follows the simple rules taught here. With `-O2`, GHC 9.14.1 evaluates `n`
  in `let n = 2 + 3 in [n, n]` before it prints `[`.
- **Function calls are still strict.** Calling `fData undefined` in PureScript
  crashes immediately, whereas in Haskell the call is itself a thunk. The
  programs and the tests therefore write `defer \_ -> fData undefined`.
- **Only what matters is lazy.** Translating Haskell completely would wrap every
  argument and result in `Lazy`. For example, `takeN` takes a plain `Int`.

To work on the project itself, see [AGENTS.md](AGENTS.md).
