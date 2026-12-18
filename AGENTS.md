# Contributor guide

Guidance for anyone, human or coding agent, changing this repository. The
[README](README.md) teaches the concepts; this file covers the design and the
workflow.

## Purpose

This is teaching material. It shows how Haskell's `data`, strict fields (`!`),
and `newtype` differ in evaluation by translating them into PureScript with
explicit `Lazy` thunks. Prefer clarity over brevity or generality.

## Commands

```bash
spago build --strict --pedantic-packages               # Build; warnings are errors
spago test                                             # Run all tests
spago run                                              # Run the demonstration
purs-tidy format-in-place 'src/**/*.purs' 'test/**/*.purs'  # Format
```

Spago does not repeat warnings for modules that are already compiled. Delete
`output/` first to be sure that a build is clean.

CI (`.github/workflows/ci.yml`) checks formatting, builds from scratch, runs the
tests, and runs the demonstration.

## Design

- **`src/Laziness.purs`** is the lesson. It has no effects and no output.
- **`src/Observe.purs`** makes evaluation order visible. `printList` takes its
  output function as an argument.
- **`src/Main.purs`** prints the demonstration, passing `writeStdout`.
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

## Conventions

- Comment every exported definition. Where one mirrors Haskell, begin its comment
  with the Haskell source.
- When behavior changes, update the README tables and sample output.
- Declare every directly imported package in `spago.yaml`, and commit
  `spago.lock` with it.
- The toolchain versions appear in both the workflow and the README. Change them
  together, and use current releases of all GitHub Actions.
