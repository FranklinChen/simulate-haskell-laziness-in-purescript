---
title: PureScript CI toolchain and catching crashes
author: Franklin
date: 2026-12-18
branch: main
cost: { minutes: 1, tokens: 6142 }
id: l-72df24fb
scope: repo
status: active
src: agent
touches:
  - ".github/workflows/ci.yml"
  - spago.yaml
---

CI installs purescript, spago and purs-tidy from npm instead of using purescript-contrib/setup-purescript, because on 2026-12-18 that action (v3.1.0 and main) still declared the node20 runtime, which GitHub Actions has deprecated. Check its action.yml before switching back.

The old JavaScript try/catch helpers were unnecessary: Effect.Exception.try does catch unsafeCrashWith, but only if the crash happens while the effect runs. Observe.evaluate exists so that forcing a thunk is part of the effect.

test-unit itself compiles with 15 warnings, so spago.yaml sets censorLibraryWarnings. A cached output directory hides warnings; delete it to check that a build is clean.
