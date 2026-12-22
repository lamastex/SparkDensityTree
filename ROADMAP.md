# SparkDensityTree roadmap

SparkDensityTree estimates densities on regular pavings in Apache Spark, exactly: the same estimate at any number of
partitions. Three implementations meet one contract, the shared JSON vectors in
`src/test/resources/l1mde/vectors`: the Scala library (`src/main/scala`), a Haskell single-machine reference
(`src/main/haskell`) and the Lean library ProveDog, which proves the arithmetic and writes the vectors. The Lean
bridge in `src/main/lean` requires ProveDog at a tag; the proofs are never copied here.

## Where it stands (v0.2.0)

- The theory and design: the book [ScaSCatBiT](https://vake.works/books/ScaSCatBiT/).

- Scala 2.12, Spark 3.1, JDK 11 (sbt); GHC and cabal for the Haskell reference; Lean v4.36 for the bridge.
- The 2026 fixes to the published estimator (see `CHANGES-2026.md`); `scheffeSetsValidationCount` renamed
  `yatracosSetsValidationCount`, the old name kept as a deprecated alias.
- The new `l1mde.refined` package: exact labels at any depth, the streaming merge walk, safe partitioners, the
  certified gap search, axis transforms and the burst store, with counters for shuffle and driver bytes.

## Contributions welcome

1. **Scale.** Runs at terabyte scale of the refined pipeline, reporting time, shuffle bytes and driver bytes from
   its counters. Start from the runnable `spark-submit` examples in `docs/EXAMPLES.md` and scale up `n`,
   partitions and executors from there.
2. **Speed without changing an output.** Faster Scala on the hot paths (BigInt labels past depth 62, the per-partition
   sort, the driver-side assembly). Every change keeps `sbt test` green and the shared vectors byte-equal.
3. **Upgrades.** Newer Spark and Scala versions, with the same tests.
4. **Docs and examples** for users of the library.
5. **Proofs.** The statements behind the code live in ProveDog; its `ROADMAP.md` lists what is open.

## Next releases

- A software paper on v0.2.x: the library, its cost model, the theorems behind its arithmetic and large-scale runs.
- The remaining results of the L1 minimum-distance estimation paper, in code and in ProveDog.

See `CONTRIBUTING.md` for how to submit.
