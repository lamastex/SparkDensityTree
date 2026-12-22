# Changes in 2026 (branch fixes-2026)

Fixes to defects found by reading the code at c0a1837 (master, the same as
github.com/lamastex/SparkDensityTree). One fix per commit, each with its own
test in `src/test/scala`. Line numbers refer to c0a1837.

Contributed by Raazesh Sainudiin, 2026, under the Apache License 2.0 of the
project.

## 1. Operand swap in nested collation

**Defect.** `src/main/scala/LeafMap.scala:195-197`, `LeafMapFunctions.mrpOperate`
with `nested = true`. The operand with more leaves is first taken as the finer
one; when a later check finds that the other operand is finer, the swap reads

```scala
val tmp = finer
finer = coarser
coarser = finer
```

so both `finer` and `coarser` become the truly finer truncation.

**Effect.** `rpUnionNested` then returns only the finer histogram's leaves. The
collated histogram loses every cell that only the coarser histogram covers,
and those cells' densities are lost with them.

**What it can affect.** The minimum distance estimate. `spacedHistToCRP`
collates the candidate histograms coarsest-first, and the running collation
often has more leaves than the next, truly finer histogram (many empty filler
cells), above all on sparse or line-concentrated data. The Yatracos sets, the
deltas and so the selected estimate can be wrong. The merged histogram
(`mergeLeavesRDD`, `mergeLeavesHistogram`) does not use collation and is not
affected.

**Fix.** `coarser = tmp`. This was not enough on its own: the check that
leads to the swap can miss a wrong guess, and the loop runs on after a swap.
Fix 8 replaces the guess, the check and the swap.

**Test.** `CollationTests.scala`: collating the single-leaf histograms at the
root, rho-L and rho-LL (labels 1, 2, 4) must give the leaves 4, 5, 3 (not the
single leaf 4), with each key's density carried to every cell it covers; also
`mrpOperate` directly, in both argument orders.

## 2. Input checks for the MDE search

**Defect.** `src/main/scala/MinimumDistanceEstimation.scala`.
`mdeStep` (lines 419-420) computes `stepSize = stopIndex / (k-1)`: it divides by
zero for `k = 1`, and when there are fewer than `k - 1` merges to make
(`stopIndex < k - 1`) the step size is 0 and the loop in `spacedBacktrack`
(line 135) never ends. `getMDE` (lines 575-621) loops while `sizeDiff > k/2`
(line 600); each step's new `sizeDiff` is `(2 * sizeDiff) / (k-1)`, which for
`k = 3` equals `sizeDiff`, so unless the finest candidate wins the loop never
ends; for `k = 2` it doubles.

**Effect.** A hang (or an `ArithmeticException`) instead of an error message
for a bad `k` or a too-small histogram.

**What it can affect.** Only runs with `k <= 3` in `getMDE`, or with too few
leaves for `k`; valid runs are unchanged.

**Fix.** `getMDE`: `require(k >= 4)` and `require(hist.counts.leaves.length >= k)`.
`mdeStep`: `require(k >= 2)` and `require(stopIndex >= k - 1)` (the exact
condition for a step size of at least 1), checked before any Spark work.
`spacedBacktrack`: `require(stepSize >= 1)`. Each with a message saying why.
`mdeStep` keeps accepting `k = 2` and `k = 3` for a single step, which always
ends: the existing `MDETests` call it directly with `k = 2`. `getMDE`'s own
final step uses `k = 2 * sizeDiff + 1 >= 5` with `stopIndex = k - 1` and passes
the checks.

**Test.** `MDEInputChecksTests.scala`: `getMDE` throws
`IllegalArgumentException` for `k = 3, 2, 1` and for fewer than `k` leaves;
`mdeStep` throws for `k = 1` and for too few leaves; `spacedBacktrack` throws
for a step size of 0. The messages are checked.

## 3. leftRightOrd as a lawful total order

**Defect.** `src/main/scala/NodeLabel.scala:207-210`. `leftRightOrd.compare`
compares the two labels truncated to the shallower depth; for an
ancestor-descendant pair both truncations are the ancestor, and `compare`
returns +1 in both directions. That is not a lawful `Ordering`.

**Effect.** Sorting or binary searching a collection that holds an
ancestor-descendant pair can give an arbitrary order, or fail with "Comparison
method violates its general contract".

**What it can affect.** Only collections with ancestor-descendant pairs. All
current uses sort leaves of a truncation, cells of a histogram or labels at one
depth, where the order is unchanged.

**Fix.** On an ancestor-descendant pair the ancestor comes first; every other
pair compares as before. This is the pre-order of the binary tree, a total
order on all labels. Scaladoc added.

**Test.** `NodeLabelOrderTests.scala`, over all labels up to depth 5:
antisymmetry (`compare(a,b) == -compare(b,a)`, and 0 only for equal labels),
transitivity on all triples, agreement with the old `compare` whenever neither
label is an ancestor of the other, ancestor first on ancestor pairs, and
sorting gives the pre-order.

## 4. A partition's lone subtree relabelled as the root

**Defect.** `src/main/scala/SubtreePartitioner.scala:240-241`,
`maximalSubtreesDecreaseDepth`: a single subtree becomes `rootLabel`,
whatever the depth limit. Each partition's local walk
(`MergeEstimator.scala:287`) calls it with the depth limit, so a partition
whose data lie below one node at or below the depth limit emits the root. That
is only right for a walk over all the data. `mergeLeavesRDD`
(`MergeEstimator.scala:303-330`) runs the driver walk only when a partition
flagged a merge above the depth limit (line 320).

**Effect.** The merged cells can overlap: the root next to other partitions'
cells, or the root twice. `mergeLeavesHistogram` then builds a histogram with
overlapping leaves, and `fromNodeLabelMap` keeps one count for the duplicated
root.

**What it can affect.** The merged histogram, and everything built on it,
whenever at least one partition ends its local walk with a single subtree.

**Fix.** (a) A lone subtree is raised only to its ancestor at the depth limit
(`truncate(depthLimit)`); with depth limit 0 (the partitioner and the driver
walk) this is still the root. In the walk the other subtrees of a partition
were already raised only as far as the depth limit and their neighbours allow.
(b) The driver walk with depth limit 0 always runs on the collected local
outputs (they were already collected), so cells are merged across partitions
and raised above the depth limit there. About 20 lines; no public signatures
changed.

**Test.** `LocalMergeTests.scala`: one partition whose data lie below node 8
(depth 3, depth limit 2) with total count within the limit gives the root
alone; two partitions (data below nodes 4 and 7) give cells 2 and 3 (at
c0a1837: the root twice), or the root alone when the count limit allows; and
the two functions on their own.

**Follow-up (commit ba21b17).** With the driver walk always run, an input RDD
without partitions failed the walk's `require(len > 0)`; at c0a1837 it gave an
empty result. The driver walk now runs only when there is something to merge.
Test in `LocalMergeTests.scala`.

## 5. Yatracos set counts summed as values, not accumulators

**Defect.** `src/main/scala/MinimumDistanceEstimation.scala`: `mdeStep`
(lines 467-497) adds each partition's Yatracos set count matrix to
`longAccumulator`s inside `scheffeSetsValidationCount` (lines 383-388), which
runs in a `mapPartitions` transformation (lines 480-484).

**Effect.** Spark applies accumulator updates made in a transformation once per
task execution, so a re-executed task (a retry, speculation, or recomputing a
lost partition) adds its counts again, silently.

**What it can affect.** The empirical measures of the Yatracos sets, the deltas
and so the selected estimate, on clusters where tasks are re-executed.

**Fix.** New `yatracosSetsValidationCountMatrix` returns a partition's merged
validation leaves and count matrix as values; new `sumCountMatrices` sums the
matrices with `treeAggregate`, an action, so each partition counts once.
`mdeStep` persists the per-partition results, sums the matrices, and builds
the merged validation data from the same results (still one pass over the
data). On a single execution the counts and the merged validation data are the
same as before. The old function, now `yatracosSetsValidationCount` (section
9), keeps its parameters and behaviour, now on top of the new function, and is
deprecated; `mdeStep` no longer uses it.

**Test.** `YatracosCountTests.scala`, local Spark with 4 partitions: the counts
of the `MDETests` example (6 and 6 of 32 points); equal counts and merged
leaves to the accumulator version for 2 and 3 histograms; and, with the
partitions computed twice, unchanged counts from `sumCountMatrices` while the
accumulator version doubles.

## 6. The first cell of each merge walk not checked against the count limit

**Defect.** `src/main/scala/MergeEstimator.scala`,
`maximalCountSubtreeGeneration`. Each walk starts with
`var subtree = (leaves(0)._1, leaves(0)._2)` (line 241) and never compares
that cell's count with `countLimit`. The throw at line 264 needs
`subtree._1 == commonAncestor`, which never holds for distinct labels of one
depth; the check at line 278 covers only the cells that start a later subtree.

**Effect.** An over-full first cell is emitted with its count, silently: the
first record of a partition, the only record of a partition, or a first record
whose first merge is refused at the depth limit. Whether a violation stopped the
run or returned an over-full leaf depended on the partitioner and on the cell's
position.

**What it can affect.** The merged histogram when some finest cell holds more
than the count limit. With this fix condition (G) of the paper (every finest,
depth-D cell holds at most the count limit) is fully checked: every finest cell
is compared with the limit, and a violation always stops the run with an
error. When (G) holds, as it does when `getCountLimit` is called first, nothing
changes.

**Fix.** The walk compares `leaves(0)._2` with `countLimit` at the start and
throws the same `IllegalArgumentException` as for a later cell. The driver walk
calls the same function, so it is covered too.

**Test.** `CountLimitTests.scala`: an over-full first cell throws, also when the
next merge is refused at the depth limit; a single over-full cell throws; an
over-full later cell still throws; a first cell exactly at the limit is
accepted; `mergeLeavesRDD` fails for a partition whose only record is
over-full. At c0a1837, 4 of these 6 tests fail (the other two are controls).

## 7. Ties between cherries in the backtrack left to the heap

**Defect.** `src/main/scala/Histogram.scala`, `backtrackNumSteps` (lines
180-274) builds a fresh priority queue of cherries ordered by priority only,
`ord.reverse.on(_._1)` (line 191). Ties between cherries of equal priority (with
the default count priority: equal counts) are decided by the heap layout.
`backtrackNumStepsVerification` (line 295) and the deprecated
`backtrackWithNodes` (line 393) do the same.

**Effect.** A queue built afresh from a later state can merge a different
cherry than the queue carried on from an earlier state, so
`backtrackNumSteps(k)` and k calls of `backtrackNumSteps(1)` can give different
histograms. `spacedBacktrack` makes one call per candidate, and each later
round of `getMDE` restarts from a candidate.

**What it can affect.** The candidates of the MDE search. With the fix, each
merge is a function of the current histogram (tie-breaking condition (T) of
the paper), so every candidate of every round lies on one path, the backtrack
path from the starting histogram. At c0a1837 the candidates that
`spacedBacktrack` returned for a sparse test histogram with ties did not lie on
one such path.

**Fix.** New `HistogramUtilityFunctions.cherryMergeOrder`: by priority, then by
the cherry's label in `leftRightOrd` (cherries are disjoint, so this is their
left-to-right order). The three queues use its reverse, so the cherry of
smallest priority, and among equals the leftmost one, is merged first.
`backtrackToWithNodes`, used only by the deprecated `mergeLeaves`, is not
changed.

**Test.** `BacktrackOrderTests.scala`: three cherries of equal count; the
leftmost is merged first, and `backtrackNumSteps(k)` equals k single steps for
every k up to the root. The same on a sparse histogram with many ties, for the
count priority and for a volume-dependent one. `spacedBacktrack`'s histograms
equal `backtrackNumSteps(i * stepSize)`, and the deprecated `backtrack` stream
follows the same path. At c0a1837, 5 of these 6 tests fail. The last one
passes there too, because both functions carry one queue on.

## 8. Which operand of a nested collation is finer

**Defect.** `src/main/scala/LeafMap.scala:183-200`, the nested branch of
`mrpOperate`. It guesses the finer operand from the number of leaves. It then
checks the guess by comparing `finer.leaves(i)` with `coarser.leaves(i)` at
the same index i, and stops at the first ancestor pair. After lone-child lifts
the two lists are misaligned, so a wrong guess can go undetected. Example:
along the backtrack chain `{10, 3} -> {5, 3} -> {2, 3} -> {1}`, collated
coarsest-first, the running collation `{4, 5, 3}` has more leaves than the
finer `{10, 3}`. The index-by-index check (4 against 10, then 5 against 3)
finds no ancestor pair. `rpUnionNested` then runs with its operands reversed
and returns `[10, 4, 5, 3]`, unordered and overlapping, instead of the common
refinement `[4, 10, 11, 3]`.

This happened with fix 1 in place: the new test failed with fixes 1-7 and not
this one. The same test found a second defect in the check loop, made visible
by fix 1. After a swap the loop sets `i = coarser.leaves.length` and then
swaps. The loop bound is then read again from the new, longer `coarser`, so the
loop goes on past the swap and can index beyond the shorter list
(`IndexOutOfBoundsException`). At c0a1837 both names held the same truncation,
which hid this.

**Effect.** A wrong collation: misordered, overlapping or missing cells, and
densities carried to the wrong cells; or the exception above.

**What it can affect.** The collation of the candidates, and through it the
Yatracos sets, the deltas and the selected estimate, whenever a backtrack chain
has lone-child lifts (common on sparse data). The merged histogram is not
affected.

**Fix.** Decide by containment. New `LeafMapFunctions.liesAtOrBelow(finer,
coarser)` is true when every leaf of `finer` is at or below some leaf of
`coarser`, by one pass over both ordered leaf lists. The nested branch calls
`rpUnionNested` with the operand that lies below the other as the finer one. It
falls back to the general `rpUnion` when neither lies below the other. This
replaces the guess, the check and the swap of fix 1. `spacedHistToCRP` is also
called finest-first (in `MDETests`), so the order is not passed in from there.

**Test.** `CollationChainTests.scala`. The example chain, collated
coarsest-first in full and spaced (`{1}, {5, 3}, {10, 3}`), gives the leaves
4, 10, 11, 3, with each key's density copied down. Also: `mrpOperate` on
`{4, 5, 3}` and `{10, 3}` in both argument orders; `liesAtOrBelow` on nested
and non-nested pairs; the fallback for non-nested operands; and spaced backtrack
chains of a sparse histogram with many lone-child lifts (several step sizes,
coarsest-first and finest-first, and `spacedBacktrack`'s own chain). Each
collation is checked against the definition: an ordered antichain of leaves
that refines and tiles every histogram, with every key's density and volume
correct on every leaf. With fixes 1-7 and not this one, 5 of the 6 tests that
do not call `liesAtOrBelow` failed.

## 9. Scheffe sets renamed Yatracos sets

**Why.** The sets {f_i > f_j} of the minimum distance estimate, and the
selection by minimum distance over them, are Yatracos's: Y. G. Yatracos (1985),
"Rates of convergence of minimum distance estimators and Kolmogorov's entropy",
Ann. Statist. 13(2) 768-774, Lemma 2, Theorem 1 and Proposition 2. Devroye and
Lugosi credit the idea to Yatracos (L. Devroye and G. Lugosi, Combinatorial
Methods in Density Estimation, Springer 2001, sections 6.9, 7.2 and 7.7).
Scheffe's contribution is the identity and convergence theorem (H. Scheffe
1947). The code now uses the name Yatracos for these sets.

**Renamed** (commits a2791cc and c07fde8; no behaviour changes):

| On fixes-2026 before | Now |
|---|---|
| `scheffeSetsValidationCount` (still `@deprecated`) | `yatracosSetsValidationCount` |
| `scheffeSetsValidationCountMatrix` (added by fix 5) | `yatracosSetsValidationCountMatrix` |
| parameter `sheffeCountAccumulators` | `yatracosCountAccumulators` |
| `mdeStep`: `scheffeIntegrals`, `scheffeEmpiricals`, `scheffeCounts` | `yatracosIntegrals`, `yatracosEmpiricals`, `yatracosCounts` |
| `getDelta`: `scheffeSets`, `scheffeDS` | `yatracosSets`, `yatracosDS` |
| `MDETests`: `scheffeIntegrals`, `scheffeEmpiricals`, `scheffeCountAccumulators` | `yatracosIntegrals`, `yatracosEmpiricals`, `yatracosCountAccumulators` |
| `src/test/scala/ScheffeCountTests.scala`, class `ScheffeCountTests` | `YatracosCountTests.scala`, class `YatracosCountTests` |
| comments, scaladoc, the header block of `MinimumDistanceEstimation.scala` and the verbose output: "Scheffe set(s)" (also "Sheffe", "scheffe") | "Yatracos set(s)" |

After the rename, `git grep -i scheff` finds nothing in `src/`. No use of the
name meant Scheffe's identity or theorem, so none was kept.

**Compatibility.** No aliases are kept under the old names. Code that calls
`scheffeSetsValidationCount` (deprecated since fix 5) must use
`yatracosSetsValidationCount`. The example notebooks of
SparkDensityTree-examples (at 2cf1b6d, the version mirrored here) do not call
these functions: `git grep -i scheff` finds nothing there.

**Test.** The full suite, unchanged apart from the names (see "What was built
and run"); and a differential re-run, which selected the same histograms as
before the rename (branch `differential-2026`).

## What was built and run

- Built and tested with sbt 1.9.2, Scala 2.12.15 and Spark 3.1.2 (as in
  `build.sbt`) on Java 11, in a podman container from the image
  `docker.io/library/eclipse-temurin:11-jdk`. Nothing was built on the host.
- Full suite on the code of this branch (commit ba21b17): 167 tests in 13
  suites, all passed. These are the 122 existing tests and 45 new ones, and
  include the existing comparisons with the deprecated `backtrack` and
  `mergeLeaves`. With fixes 1-5 alone, 146 tests in 10 suites passed.
- After the rename of section 9 (commit c07fde8), the full suite was run again
  in the same way: 167 tests in 13 suites, all passed (`YatracosCountTests` in
  place of `ScheffeCountTests`).
- The new tests were also run against c0a1837 with the original code. For
  fixes 1, 3 and 4: 10 of the 15 tests fail. The 5 that pass hold both before
  and after the fixes, for example the one-partition case of fix 4 and the
  agreement with the old order where neither label is an ancestor of the
  other. For fixes 6 and 7: 9 of the 12 tests fail (see their sections).
  `MDEInputChecksTests` was not run there, because `spacedBacktrack` loops
  forever at c0a1837. `YatracosCountTests` and `CollationChainTests` were not
  run there either, because they use functions that fixes 5 and 8 add. The fix
  8 tests that do not use the new function were run with fixes 1-7 and not 8;
  see section 8.
- `DensityTests`, "backtrackNumSteps should produce the same histogram as
  backtrack" (an existing test, not changed) writes parquet files to `../tmp`
  in overwrite mode. When the project sits directly below `/`, `../tmp` is
  `/tmp`; the overwrite then deletes Spark's shuffle directories and the test
  fails for that reason only. The full run above therefore used a copy of the
  branch whose `../tmp` was a directory of its own, with Spark's local
  directories outside `/tmp` (`SPARK_LOCAL_DIRS`).
- Not done: a run on a cluster, and timings. Fix 5 adds one persist of the
  per-partition results in each MDE step; the number of passes over the data
  is unchanged.
- `build.sbt` sets `test / fork` and `test / parallelExecution`; sbt 1.9 warns
  that `test / fork` is not used (the key would be `Test / fork`), so the
  tests run inside the sbt JVM. Not changed here.
