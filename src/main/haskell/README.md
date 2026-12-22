# The L1-MDE Haskell reference

This is an exact, single-machine reference implementation of the L1 minimum-density-estimation (L1-MDE) arithmetic
on regular pavings: numbers and dyadics, labels (heap codes), the merge walk, the backtrack path (the "T4" study),
and the shared vectors' reader/writer.

## Modules (this directory)

- `L1mdeNumbers.hs` -- dyadic numbers in one canonical form, heap codes (a cell's label: root 1, children `2v` and
  `2v+1`), root boxes (`R`, `R+`, the centred cube), cell indices, `labelAt`, neighbour labels, and exact reals
  (a function from a precision to a nested dyadic interval, never decided on). Written near-bijectively so a Lean
  twin of each definition is mechanical.
- `L1mdeCore.hs` -- sparse pavings by their stored leaves (antichains in left-right order), the sparse union, the
  mapped regular-paving arithmetic (`mrpOperate`), count tables (finitely supported maps, merge/relabel/coarsen),
  and regular pavings by their ancestor-closed set of internal nodes.
- `L1mdeMerge.hs` -- the merge walk: the streaming raise-and-emit walk `W(delta)`, the driver walk `W(0)` on
  collected partition outputs, and the threshold leaves (the internal nodes of `s*` that hold more than `cap`
  points).
- `L1mdeT4.hs` -- the T4 core: a SplitMix64 sampler of depth-D heap-code labels from a step density, the threshold
  paving `s*` under condition (G), the backtrack path under both rules (least count; least `|a-b|`), and the exact
  L1 error (Rational arithmetic) of every state along the path.
- `L1mdeVector.hs` -- the canonical-JSON vector format and its writer/parser/verifier (`render`, `parseFile`,
  `verifyCommitted`), the framed transport (`VECTOR-BEGIN` / `VECTOR-END` / `VECTORS-DONE`), and a from-scratch
  SHA-256 (FIPS 180-4) used to checksum each vector file.

The test suite (`Spec.hs`, under `src/test/haskell/`) exercises every module: it checks the laws on every run (the
backtrack path ends at the root, merges each internal node of `s*` exactly once, and is no worse than the original
density), an exact canary (the uniform density has L1 error exactly 0 under both rules), and cross-checks the T4
study's laws against the Spark replicates `t4-all` and `t4-reps`. It also writes and verifies the shared vectors.

## How this relates to the Scala and the Lean

This library computes the same mathematical objects as the Scala implementation under `src/main/scala/l1mde/refined/`,
on one machine, in exact arithmetic (`Integer`, `Rational`, dyadics -- never `Double` on a decision path). The shared
JSON vectors under `src/test/resources/l1mde/vectors/` (format documented in that directory's own README) are the
contract all three implementations meet:

- Haskell (here): the reference and writer at the L0 level.
- Lean: the computable twin and, from L1 up, the vector writer (see `src/main/lean/README.md`).
- Scala (`src/main/scala/l1mde/refined/` and its specs): the production implementation, checked against the same
  vectors.

A reader that re-renders a vector file gets its bytes back exactly (canonical JSON: no whitespace, sorted keys,
ASCII strings, integers only where every reader holds them exactly). No float ever decides anything recorded in a
vector: every decision field is an integer, a rational or a dyadic.

## Build and run

This package uses only GHC's boot libraries (`base`, `containers`, `bytestring`): no network access is needed at
build time.

```sh
# from the directory holding sdt-haskell.cabal and cabal.project
cabal test t4
```

or, without cabal's test wrapper (to see the full log including the vector frames):

```sh
cabal build t4
cabal run -- t4
```

`ghc -O2 -Wall` compiles every module with incomplete-pattern and incomplete-record-update warnings promoted to
errors; the test suite's RTS is capped at 1536 MiB (`-with-rtsopts=-M1536m -s`) and reports its own residency.

## Licence

Apache-2.0. See the repository's top-level `LICENSE` and `NOTICE`.
