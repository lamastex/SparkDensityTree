# SparkDensityTree

SparkDensityTree estimates densities with universal performance guarantees on regular pavings, distributed over
Apache Spark. Version 0.2.0 is a substantially revised library: the 2026 fixes to the published estimator, and a new
package, `l1mde.refined`, that computes the L1 minimum-distance estimate **exactly**, giving the same estimate on
one machine as on any number of partitions.

## What it is for

Give it a large data set in any dimension and it returns an estimate of where the data's probability mass lies: a
tree of boxes, each with a density height, chosen by the data. No shape is assumed in advance; heavy tails, spikes,
gaps and jumps are all handled. With that one object you can:

- **Detect anomalies.** Score a new point by the estimated density of its box: points in low-density or empty boxes
  are unusual relative to everything seen so far, without a model of what normal behaviour looks like.
- **Watch for change.** Compare the estimates of two time windows, two sites or two populations by their L1 distance
  to see whether, and where, the data has shifted.
- **Summarise and condition.** Keep a small, mergeable summary of billions of records; read off marginal and
  conditional densities, and regions holding a given share of the mass.

## Why L1

The L1 distance between two densities is twice the largest difference in probability they give to any event. A
guarantee in L1 is therefore a guarantee about every question you may later ask of the estimate (how likely is this
region, is this point unusual), not about one summary of it. It is always finite, needs no smoothness or tail
assumptions, and does not change when the coordinates are rescaled or transformed (Devroye and Györfi,
*Nonparametric Density Estimation: The L1 View*, 1985). The minimum-distance estimator chosen here comes with a
performance guarantee that holds whatever the true density is.

## Why this implementation

- **It scales out.** The work is distributed over Apache Spark; the examples in `docs/EXAMPLES.md` run on any
  Spark cluster, and terabyte-scale runs are the next step.
- **It is exact.** The same estimate comes out on one machine as on any number of partitions, so results are
  reproducible and auditable, and a change of cluster size never changes an answer.
- **It is checked.** The arithmetic it relies on is proved and machine-checked in Lean 4 with ProveDog, and three
  implementations reproduce the same test vectors byte for byte (see below).

## The book: theory and approach

The reference for SparkDensityTree from v0.2.0 on is the book
**[ScaSCatBiT: Scalable Sparse Catalan Binary Trees for Reliable, Statistical and Distributed Computing](https://vake.works/books/ScaSCatBiT/)**.
It develops the theory this library implements: regular pavings as sparse binary trees and their exact arithmetic,
the L1 minimum-distance estimator and its universal performance guarantees, and the cost of computing them on a
distributed cluster. Each result in the book is

- **proved** in the text,
- **machine-checked** in Lean 4 where it carries a certificate, with the library
  [ProveDog](https://git.vake.works/lamastex/provedog), and
- **simulated** where it is marked so: checked numerically, including on Apache Spark clusters with this library,
  on the example densities of `docs/EXAMPLES.md` (heavy-tailed and exploding ones included).

The approach of the code is one mathematics, three implementations, and proofs:

- The arithmetic the code depends on (labels, counts, merges, pavings, the selection) is stated and proved in Lean 4,
  in the library [ProveDog](https://git.vake.works/lamastex/provedog).
- ProveDog's executable Lean code writes shared test vectors; the Scala library here, a single-machine Haskell
  reference and ProveDog must reproduce them byte for byte. A passing spec is the code agreeing with what is proved,
  not merely with itself.
- Exactness is a rule of the code: no decision is made by a floating-point comparison, and a bad input is a refusal
  returned as a value.

## Layout

| Language | Source | Tests | Build |
|---|---|---|---|
| Scala | `src/main/scala` | `src/test/scala` | sbt |
| Haskell (single-machine reference) | `src/main/haskell` | `src/test/haskell` | cabal (`sdt-haskell.cabal` at the repository root) |
| Lean 4 (bridge to ProveDog) | `src/main/lean` | - | Lake project, requires ProveDog v0.1.0 from <https://git.vake.works/lamastex/provedog> |
| Shared test vectors | `src/test/resources/l1mde/vectors` | read by all three above | - |

## What v0.2.0 adds

Each item names the sections of [ScaSCatBiT](https://vake.works/books/ScaSCatBiT/) (chapter.section) where its
mathematics is developed.

- **Exact labels** (§8.1 *The root box*; §13.9). Points are labelled to heap codes at any depth from a power-of-two
  root box around the data's convex hull, with no floating-point rounding deciding a label (`ExactLabel`,
  `L0Exact`, `Label64`, `LabelOps`).
- **The merge walk** (§9.1 *Threshold pavings*; §13.1 *The merge walk*; §13.2 *What the walk computes*). A
  streaming local-then-driver walk builds the threshold paving s\* of a sample from its count table, with refusals
  (an out-of-order input, a depth past the limit, and so on) returned as values, never thrown (`MergeWalk`,
  `CountTables`, `Pavings`, `Thresholds`).
- **Partitioners** (§13.3 *Safe depth limits*; Appendix B.2 *Longest-processing-time assignment*). Exact
  record-rank range partitioning and a longest-processing-time assignment of subtree roots to partitions, both safe
  at a computed depth (`Partitioners`).
- **Selection by exact minimum-distance estimation** (§12.5 *A bound against the whole path*; §13.5 *The
  backtrack*; §13.6 *The Yatracos counts*; Appendix A.10 *The gap search*). The backtrack path and a certified gap
  search choose a density estimate by exact L1 distance, in a fast floating-point mode and an exact `BigInt` mode
  that agree (`Selection`, `Backtrack`).
- **Axis transforms** (§12.5, the fitted maps). A second, per-axis resolution tier reparametrises an axis through a
  taut string (Davies and Kovac 2004), an empirical-CDF-like fit, or the truth's own CDF, each a strictly increasing
  map onto `(0, 1)` (`AxisTransform`, `TautString`).
- **The frame of forests: axis-rule pavings** (§9.2 *The split rule: axis-rule pavings*; §12.8 *Axis-rule pavings
  in the pipeline*). A data-chosen split axis per node, with canonical codes that identify the same partition across
  different trees (`AxisRule`, `ArpCode`).
- **Union search over the forest** (§12.7 *The selection over the forest*). A search over several candidate density
  arms (root geometries, partitionings, tiers, background floors), restricted to their common overlay, scored
  first in floating point then re-decided exactly near the floating-point optimum (`UnionSearch`, `XSelection`).
- **Streaming bursts** (§9.7 *Consistency by coarsening*; §13.4 *Without condition (G)*; §15.4 *Layer 4: the
  pipeline*). A sorted store that accepts a sample in bursts, keeping one sorted run per spatial unit merged
  incrementally, so the threshold paving is read off without re-sorting the whole sample at every burst
  (`EBBursts`).
- **2026 fixes to the original code.** Eight defect fixes and the Scheffe-to-Yatracos rename, the old method name
  kept as a deprecated alias; see `CHANGES-2026.md` and `CHANGES.md`.
- **Examples** (§16.1 *The runs of the final algorithm*). Runnable `spark-submit` examples for every example
  density of the book (heavy-tailed and exploding ones included) and the frame-of-forests arms: see
  `docs/EXAMPLES.md`.

## Building and testing

Requires Scala 2.12, Spark 3.1 and JDK 11; built with `sbt`.

```
sbt compile
sbt test
sbt "testOnly l1mde.refined.*"
```

A single spec runs the same way, for example `sbt "testOnly l1mde.refined.MergeWalkSpec"`. The Haskell reference:
`cabal test`. To check a change against ProveDog, see `docs/VERIFYING.md`; for the file-by-file map from the Scala to
the mathematics, ProveDog and the vectors, see `docs/TRACEABILITY.md`.

## Contributing, citing, licence

- How to contribute: `CONTRIBUTING.md`; open work: `ROADMAP.md`; for coding tools: `AGENTS.md`.
- How to cite: `CITATION.cff`. Cite the version you used, by its tag. This version:

  ```
  @software{SparkDensityTree_v0_2_0,
    author  = {{The SparkDensityTree Authors}},
    title   = {SparkDensityTree},
    version = {v0.2.0},
    year    = {2026},
    url     = {https://git.vake.works/lamastex/SparkDensityTree/src/tag/v0.2.0}
  }
  ```

  The original library (2023, before the 2026 fixes and `l1mde.refined`) is tag `v0.1.0`:
  https://git.vake.works/lamastex/SparkDensityTree/src/tag/v0.1.0
- Licence: Apache-2.0 (`LICENSE`, `NOTICE`); the contributors are listed in `AUTHORS`.

## Earlier work

The earlier papers, preprints, theses and talks on SparkDensityTree are cited in the book
[ScaSCatBiT](https://vake.works/books/ScaSCatBiT/), the reference for this library. Its earlier contributors are
listed in `AUTHORS`.

Oral presentation: Raazesh Sainudiin, "Scalable Minimum Distance Estimator for L1-Density Estimation with Universal
Performance Guarantees", IMS International Conference on Statistics and Data Science (ICSDS 2023), Lisbon, Portugal,
18 December 2023 ([video](https://youtu.be/60_m2kOtz5Q),
[slides](https://vake.works/preprints/20231218_SparkDensityTreeIMSLisbonPortugal.pdf)).

## Support

- This work was initiated with support from project CORCON: Correctness by Construction, Seventh Framework Programme
  of the European Union, Marie Curie Actions-People, International Research Staff Exchange Scheme (IRSES) with
  counter-part funding from the Royal Society of New Zealand.
- Combient Competence Centre for Data Engineering Sciences.
- This research was partially supported by the Wallenberg AI, Autonomous Systems and Software Program funded by Knut
  and Alice Wallenberg Foundation and Databricks University Alliance with infrastructure credits from AWS.
- Version 0.2.0 was developed by Raazesh Sainudiin with the support of VakeWorks AB.
