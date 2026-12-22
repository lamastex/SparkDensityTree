# Checking a change against ProveDog

SparkDensityTree's arithmetic is specified and proved in the Lean library
[ProveDog](https://git.vake.works/lamastex/provedog). A rewrite (faster Scala, another partitioning, a newer Spark) is
correct when it computes the same objects. Three checks, in order:

## 1. The shared vectors (every change)

```
sbt "testOnly l1mde.refined.*VectorsSpec"
```

Every case must pass exactly. The vectors in `src/test/resources/l1mde/vectors` are written by ProveDog's executable
Lean code: inputs, outputs and refusals, in canonical JSON. They are never edited from the Scala side.

## 2. The laws (every change)

```
sbt test
```

The property specs compare the distributed results with the one-machine reference at 1, 2, 7 and 64 partitions,
bit for bit, on random inputs (for example `MergeWalkSpec`, `PartitionersSpec`, `SelectionSpec`). A faster
implementation of the same function passes them unchanged. The Haskell reference is a third implementation:
`cabal test` (see `sdt-haskell.cabal`).

## 3. The proofs (when the algorithm changes)

A change of implementation needs nothing more. A change of algorithm (a new merge order, a new split rule, a new
estimator) needs its mathematics in ProveDog:

1. Find the function's Lean counterpart in [`TRACEABILITY.md`](TRACEABILITY.md).
2. State the new function in ProveDog's definitions (`ProveDogDefs`) and its claims in `ProveDogStatements`: that it
   equals the existing one, or the new theorem it satisfies.
3. Prove them in `ProveDog`, under the same names, and add vector cases through ProveDog's vector writer.

## Getting ProveDog

- Prebuilt: the Docker image of the release (`provedog:v0.1.0`), with Lean, Mathlib and ProveDog already built.
- From source: clone ProveDog at tag `v0.1.0`, then `lake exe cache get` and `lake build`.
- From this repository: `src/main/lean` is a Lake project that requires ProveDog at `v0.1.0`.

## Regenerating the vectors

In ProveDog, `lake exe vectorwriter <out dir>` writes every vector set. Compare with this repository's copy byte for
byte:

```
diff -r <out dir> src/test/resources/l1mde/vectors
```
