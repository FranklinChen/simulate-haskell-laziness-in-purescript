# Contributor guide

Guidance for anyone, human or coding agent, changing this repository. The
[README](README.md) teaches the concepts; this file covers the design and the
workflow.

## Purpose

This is teaching material. It shows how Haskell's `data`, strict fields (`!`),
and `newtype` differ in evaluation, by translating them into PureScript with
explicit `Lazy` thunks and by generating pictures from recorded runs. Prefer
clarity over brevity or generality.

## Commands

```bash
spago build --strict --pedantic-packages               # Build; warnings are errors
spago test                                             # Run all tests
spago run                                              # Run the demonstration
spago run --main Generate                              # Regenerate docs/ and README code
scripts/compare-with-ghc.sh                            # Compare with GHC
shellcheck scripts/*.sh                                # Check shell scripts
purs-tidy format-in-place 'src/**/*.purs' 'test/**/*.purs'  # Format
```

Spago does not repeat warnings for modules that are already compiled. Delete
`output/` first to be sure that a build is clean.

CI (`.github/workflows/ci.yml`) checks formatting and `spago.lock`, builds from scratch, runs the
tests, and runs the demonstration. It also fails if the generated documents are not
up to date, if the recordings differ from those of GHC, or if a shell script does
not pass `shellcheck`.

## Design

- **`src/Laziness.purs`** is the lesson. It has no effects and no output.
- **`src/Observe.purs`** makes evaluation order visible. `printList` takes its
  output function as an argument.
- **`src/Programs.purs`** lists the example programs. Everything else uses this
  list. `haskell/Reference.hs` repeats it in Haskell, in the same order.
- **`src/Main.purs`** prints what each program prints.

The pictures come from a pipeline in which only the first and last steps have
effects:

```text
Programs --record--> Trace --replay--> Snapshot --frame--> Markup --render--> docs/
         (Trace)           (Replay)            (Timeline,          (Markup,
                                                Lesson)             Generate)
```

- **`probe`** in `src/Trace.purs` is the key to accuracy. It wraps a thunk in
  another thunk that reports its evaluation, so the lesson's functions run
  unmodified.
- **`src/Snippet.purs`** copies marked code from `haskell/Reference.hs` and
  `src/Laziness.purs` into the lesson and the README. Edit the source, not the copy.
- **Duplication:** `haskell/Reference.hs` repeats the types, functions, programs, and
  probe on purpose, because the comparison needs an independent implementation.
  Nothing else should be written twice.
- **`docs/index.html`** needs no JavaScript. Each run is a group of radio buttons,
  and `docs/lesson.css` shows the frame that belongs to the chosen one.
- **`docs/lesson.css`** is the only file in `docs/` that is edited by hand. GitHub Pages
  publishes this folder from the `main` branch. The empty file `.nojekyll` tells it to
  serve the files unchanged.
- **`test/Transcript.purs`** passes a function that records text instead, so a
  test can compare exactly what was printed before a crash.

## Things that are easy to get wrong

- **The `force` in `mkStrict` belongs inside its `defer`.** A strict field is
  evaluated together with its constructor, not when the expression is built.
- **`try` catches only crashes that happen while an effect runs.** PureScript
  evaluates arguments first, so in `try (f (force x))` a crash in `force x`
  happens before `try` starts. Use `evaluate` to make forcing part of the effect.
- **Wrap calls at the call site.** Write `defer \_ -> fData undefined`, because
  the call itself is strict.
- **Do not print with `traverse_`.** It builds the effects for all elements
  before running any, so a crash comes before the output that should precede it.
- **Test when a crash happens, not just that it happens.** The three types differ
  only in timing. Use `shouldPrint` with `crashedAfter`.
- **A probe's description must not force another thunk.** That would change the
  evaluation order being measured. This is why `MkData` is described as `MkData _`.
- **Never edit a picture or a recording to fix it.** If one looks wrong, the
  program, the probe, or the drawing code is wrong.
- **A label must describe its program.** `scripts/compare-with-ghc.sh` runs each label
  as Haskell, but it compares only what is printed and how the run ends. It cannot
  tell `fStrict undefined` from `fStrict (MkStrict undefined)`.
- **Compare only with unoptimized Haskell.** `runghc` does not optimize. With `-O2`, GHC
  evaluates `n` in the first program earlier, so its recording differs.
- **`spago build --pure` does not notice an outdated `spago.lock`.** It silently builds
  the old versions. After changing `spago.yaml`, run `spago install` and commit both
  files. CI checks this.

## Conventions

- Comment every exported definition. Where one mirrors Haskell, begin its comment
  with the Haskell source.
- When a program changes, change `haskell/Reference.hs` too and regenerate `docs/`.
- The explanations in `src/Lesson.purs` and the README are written by hand. Check
  them against the recordings when behavior changes.
- Declare every directly imported package in `spago.yaml`, and commit
  `spago.lock` with it.
- The toolchain versions appear in both the workflow and the README. Change them
  together, and use current releases of all GitHub Actions.
