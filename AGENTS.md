# AGENTS.md

Guidance for coding agents (and people) working in this repository.

## Build and test

- Scala 2.12, Spark 3.1, JDK 11: `sbt compile`, `sbt test`.
- The exact package's contract: `sbt "testOnly l1mde.refined.*VectorsSpec"`.
- Haskell reference: `cabal build`, `cabal test` (`sdt-haskell.cabal`).
- Lean bridge: `cd src/main/lean && lake build` (requires ProveDog `v0.1.0`).

## Rules

- Outputs never change silently. `sbt test` stays green and the shared vectors in
  `src/test/resources/l1mde/vectors` pass exactly. The vectors are written by ProveDog; never edit them here.
- No exact decision on a floating-point comparison: labels, counts and dyadics are exact integers or rationals.
- A bad input is a refusal returned as a value, not a thrown exception.
- A change of algorithm, not just of implementation, needs its mathematics in ProveDog: see
  [`docs/VERIFYING.md`](docs/VERIFYING.md) and [`docs/TRACEABILITY.md`](docs/TRACEABILITY.md).
- New files carry the Apache-2.0 header used throughout the project (`Copyright 2026 The SparkDensityTree Authors`).
- An agent is a tool, never an author. The person you work for is the author: they review the work, sign off every
  commit (`git commit -s`, the DCO) and open the pull request. Never add a `Signed-off-by` line or any line crediting
  a tool or its provider (in commits, file headers or `AUTHORS`), and never commit, open pull requests, file issues or
  post comments on your own. See "Authorship and the use of tools" in `CONTRIBUTING.md`.

## Where things are

- `src/main/scala/l1mde/refined`: the exact distributed estimator; `src/main/scala`: the original library.
- `src/main/haskell`: the single-machine reference.
- `docs/EXAMPLES.md`: how to run the examples on a cluster. `ROADMAP.md`: open work.
