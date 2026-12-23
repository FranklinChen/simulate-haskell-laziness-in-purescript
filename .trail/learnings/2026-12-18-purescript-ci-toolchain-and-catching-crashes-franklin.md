---
title: PureScript CI toolchain and catching crashes
author: Franklin
date: 2026-12-18
branch: main
cost: { minutes: 32, tokens: 753025 }
id: l-72df24fb
scope: repo
status: active
src: agent
touches:
  - ".github/workflows/ci.yml"
  - spago.yaml
  - src/Programs.purs
---

CI installs purescript, spago and purs-tidy from npm instead of using purescript-contrib/setup-purescript, because on 2026-12-18 that action (v3.1.0 and main) still declared the node20 runtime, which GitHub Actions has deprecated. Check its action.yml before switching back.

The old JavaScript try/catch helpers were unnecessary: Effect.Exception.try does catch unsafeCrashWith, but only if the crash happens while the effect runs. Observe.evaluate exists so that forcing a thunk is part of the effect.

test-unit itself compiles with 15 warnings, so spago.yaml sets censorLibraryWarnings. A cached output directory hides warnings; delete it to check that a build is clean.

## Decided
Franklin found a README made only of text insufficient for teaching, so the lesson centers on visualizations of evaluation. They are generated from recordings of real runs, never drawn by hand, and the same programs recorded in real Haskell must give an identical trace. That is what makes the pictures trustworthy.

The step-through page uses radio buttons and CSS instead of JavaScript, so it opens straight from disk.
Franklin asked for more dynamic visualizations, so the page now has playback and a laboratory that runs PureScript in the browser. The chapters still work through radio buttons and CSS alone, and the script is a plain one, not a module, because browsers refuse to load modules from disk.

The laboratory offers a fixed set of choices instead of free input. That way every experiment a reader can build is in the list of programs that GHC checks.

## Watch out
A probe's description of a value must not force another thunk, or it changes the evaluation order it measures.

In the code: `probe` in `src/Trace.purs`, `docs/traces.txt`, `haskell/Reference.hs`.
Animations start because a frame becomes visible, so they need no script. The bundled script is committed, and the bundler's version must match the one in CI, or the check for outdated files fails.

In the code: `allPrograms` in `src/Programs.purs`, `ESBUILD_VERSION` in `.github/workflows/ci.yml`, `docs/lesson.js`.
