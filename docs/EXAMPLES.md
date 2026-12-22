# Examples: running the L1-MDE simulations on your own cluster

This page lets you reproduce, on your own (possibly larger) Spark cluster, the example densities of the L1
minimum-distance estimation (L1-MDE) work in the book [ScaSCatBiT](https://vake.works/books/ScaSCatBiT/)
(§16.1 *The runs of the final algorithm*; heavy-tailed and exploding densities included) and the "frame of
forests" examples (the data-chosen split axis, the per-axis tier-1 reparametrisation and the union search over
several candidate estimators) that were run during development. Every argument below is read directly from each
app's own command-line parser in `src/main/scala/l1mde/refined/`, so every example here is runnable as written.

## 1. Build

Requires **Spark 3.1** (3.1.2), **Scala 2.12** (2.12.15) and **JDK 11**, matching the rest of the project.

```
sbt package
```

produces the jar at

```
target/scala-2.12/disthist_2.12-0.2.0.jar
```

(the name and version come from `build.sbt`'s `name := "disthist"` and `version := "0.1.0"`). This is a *thin*
jar: it holds only this project's own compiled classes, not Spark's. That is enough here — none of the apps
below use any external library beyond Spark itself (`spark-sql`, `spark-mllib`), which a Spark 3.1.2 installation
already provides to `spark-submit`. No `--packages` or `--jars` flags are needed.

## 2. The apps and their arguments

All five apps take `key=value` command-line arguments (unknown keys are ignored; an unparseable or out-of-range
value is refused before any Spark work starts). A comma-separated value such as `ns=1000,10000,100000` runs the
whole app once per value (or, for `arms`, `roots`, `partitioners`, `rules`, `paths`, `t1`, once per value within a
single run). Numbers may be written as `1e5` etc.

### `l1mde.refined.EBHarness`

The exactness and L1-error study: for a growing sample size, checks that the distributed merge reproduces the
single-partition result bit for bit under several root-box and partitioning choices, and reports the Monte Carlo
L1 error of each against the truth.

| Argument | Meaning | Default |
|---|---|---|
| `truth` | the density to sample from (see "Densities" below) | `cross2d:t1` |
| `ns` | comma-separated sample sizes `n` | `10000` |
| `seeds` | comma-separated PRNG seeds; one run per `(n, seed)` | `20261202` |
| `arms` | comma-separated root/depth schemes to run: `A` (the root box built from the sample's hull, finest depth counted from a fixed unit scale), `B` (the same root, depth counted from the root itself instead), `C` (the per-coordinate map `x/(1+\|x\|)` onto `[-1,1)^d`, depth from its own unit scale) | `A,B,C` |
| `c` | the depth schedule's constant, extra depth `D' = ceil(c * log2(n))` | `1` |
| `alpha` | the count-cap exponent, cap `= ceil(n^alpha)` | `0.5` |
| `genParts` | partitions used to generate the sample | `16` |
| `parts` | comma-separated partition counts to run the distributed merge at | `7,64` |
| `M` | number of Monte Carlo draws used to estimate the L1 error | `100000` |
| `mcParts` | partitions used for the Monte Carlo evaluation | `16` |
| `checkMaxN` | above this `n`, skip the (slow) cross-check against the published tree-building code (arms A/B only) | `100000` |
| `bursts` | comma-separated burst sizes to check against one batch on the pooled sample; empty skips it | (empty) |
| `roots` | comma-separated root-box choices: `R` (hull-based box), `centred` (a power-of-two cube) | `R` |
| `partitioners` | comma-separated partitioners to test: `sort`, `subtree`, `hash` | `sort` |
| `select` | `true` also runs a training/validation split, the validation reference count and the certified gap search | `false` |
| `phi` | validation fraction, in thousandths (`phi`/1000 of the sample) | `300` |
| `qs` | comma-separated numbers of validation partitions to test | `1,2,7,64` |
| `paths` | comma-separated backtrack-path forms: `P` (full path), `Pc` (compressed, lone-child chains collapsed) | `Pc,P` |
| `rules` | comma-separated backtrack rules: `LeastCount`, `LeastDifference` | `LeastCount,LeastDifference` |
| `k` | states sampled per round of the gap search | `16` |
| `xi` | the gap search's relative slack | `0.1` |
| `eps0` | the gap search's absolute slack | `0.001` |
| `fast` | `true` uses a fast floating-point search mode (informative only, never certifies a result) | `false` |
| `failAt` | inject one failed task attempt at partition `failAt mod (partitions made)`, to exercise Spark's retry path; `-1` disables it | `-1` |
| `replay` | `true` recomputes the count map from the raw points for every partitioner instead of reusing one cached count map | `false` |
| `grid` | floor every coordinate to the `2^-grid` lattice before counting (integer, `-60..60`); omit for no grid | (none) |
| `hashMaxStored` | skip the `hash` partitioner's merge above this many stored (cell, count) pairs, to protect the driver's memory | `500000` |

`select=true` additionally requires `k >= 2`, `0 < phi < 1000` and every `q >= 1`; `bursts` requires `select=false`
and no `grid`.

### `l1mde.refined.EBSelect`

Minimum-distance selection: tier 0 (the plain paving) and, optionally, tier 1 (a per-axis reparametrisation),
the data-chosen split axis ("rung"), and a union search over several candidate estimators at once.

**Core**

| Argument | Meaning | Default |
|---|---|---|
| `truth` | one or more density specs separated by `;` (sweeps several truths in one run) | `cross2d:t1` |
| `ns` | comma-separated sample sizes | `100000` |
| `seeds` | comma-separated seeds | `1` |
| `c`, `alpha` | depth schedule and count-cap exponent, as in EBHarness | `1`, `0.5` |
| `genParts` | generation partitions | `16` |
| `M` | Monte Carlo draws | `100000` |
| `mcParts` | Monte Carlo partitions | `16` |
| `phi` | validation fraction, in thousandths | `300` |
| `fixedTrain` | `true` uses ALL `n` points for training and draws a separate, equally-proportioned validation sample instead of splitting one sample | `false` |
| `root` | root-box choice: `centred`, `Rplus`, `R` | `centred` |
| `rules`, `paths` | as in EBHarness | `LeastCount,LeastDifference`, `P,Pc` |
| `k`, `xi`, `eps0`, `fast` | gap-search parameters, as in EBHarness | `16`, `0.1`, `0.001`, `false` |

**Tier 1 (axis transform)**

| Argument | Meaning | Default |
|---|---|---|
| `tiers` | `0` (tier 0 only) or `0,1` (also fit and score tier 1) | `0` |
| `t1` | comma-separated tier-1 builders: `levels` (an order-statistic stand-in), `taut` (a taut-string fit), `mde` (each axis's own one-dimensional estimate), `ecdf` (the empirical CDF), `true` (the truth's own marginal CDFs — an **oracle**, never a candidate of the union) | `levels` |
| `ecdfMax` | `ecdf`/`true` hold one knot per training point on the driver; skipped above this many points | `150000` |
| `t1Select` | `true` also runs the gap search in x-space on every tier-1 estimate (needs `tiers=1`) | `false` |

**Rung (the data-chosen split axis / "frame of forests")**

| Argument | Meaning | Default |
|---|---|---|
| `axisGuard` | comma-separated aspect guards `g >= 1`: adds a tier-0 arm per `(g, z2)` fitted on the training points | (none) |
| `axisGuardT1` | comma-separated guards for the same kind of rule fitted on the tier-1 points instead (needs `tiers=1`) | (none) |
| `axisZ2` | comma-separated noise-gate thresholds `z2 >= 0` for every rule fit above | `9` |
| `axisLocal` | below this many active points, finish a rule fit on the driver instead of across the cluster | `200000` |

**Union search**

| Argument | Meaning | Default |
|---|---|---|
| `union` | `true` runs one minimum-distance search over the union of every tier-0 arm's paths | `false` |
| `unionFloor` | comma-separated `k` (`1..62`): add floored candidates at `e = 2^-k` to the union, besides `e = 0` | (none) |
| `unionMaxCells` | refuse the union if its overlay would exceed this many cells | `300000` |
| `unionMaxCost` | refuse the union if its scoring cost would exceed this | `3e11` |
| `unionT1` | `true` also adds every tier-1 estimate as an arm of the union (needs `union=true`, `t1Select=true`) | `false` |
| `unionFloorX` | `true` floors the tier-1 arms too, uniformly on the training hull (needs `unionT1=true`) | `false` |
| `unionDedup` | `true` counts only the distinct candidate functions (not raw states) in the union's error bound | `false` |
| `unionOverlay` | `true` adds the overlay's own empirical histogram as one further union candidate | `false` |

**Pairwise-dependence screen (diagnostic only, never an estimator)**

| Argument | Meaning | Default |
|---|---|---|
| `screen` | `true` prints one dependence-diagnostic line per pair of axes | `false` |
| `screenM` | the screen's grid resolution, side `2^screenM` (`1..10`) | `6` |
| `screenPerms` | permutations used for the screen's p-value | `199` |
| `screenAlpha` | the screen's significance level | `0.01` |

### `l1mde.refined.EBBurstsApp`

The streaming sorted store: accepts the sample in bursts and checks the running threshold paving against one
batch on the pooled sample, burst by burst, reporting shuffle and driver byte counts along the way.

| Argument | Meaning | Default |
|---|---|---|
| `truth` | a density spec (as above), or `box:lo:hi` (a uniform box, `lo`/`hi` comma-separated per axis — a stress test that can straddle a high dyadic boundary) | `cross2d:t1` |
| `seed` | PRNG seed | `20261203` |
| `n0` | the first burst's size | `10000` |
| `steps` | number of further bursts | `4` |
| `equal` | `true` makes every burst exactly `n0` points; otherwise burst sizes double (`n0, 2n0, 4n0, ...`) | `false` |
| `c`, `alpha` | depth schedule and count-cap exponent | `1`, `0.5` |
| `parts` | partitions for the unit partitioner | `8` |
| `genParts` | generation partitions | `16` |
| `M`, `mcParts` | Monte Carlo draws and partitions | `100000`, `16` |
| `atomEvery` | force a tied point every `K`-th draw (to exercise an over-full cell on purpose); `0` disables it | `0` |
| `unitMax` | split a spatial unit once it holds more than this many points (decided once, at burst 1); `0` picks `max(cap_1, n / (4*parts))` | `0` |
| `root` | `centred` or `Rplus` (`R` is refused: its sides can be smaller than the unit) | `centred` |

### `l1mde.refined.E1Merge`

A fixed-density (2-D Gaussian mixture, unit Gaussians at `(0,0)` and `(4,4)`, box `[-10,10)^2`) check that the
distributed merge equals the one-partition result bit for bit under several partitioners and partition counts.

| Argument | Meaning | Default |
|---|---|---|
| `n` | sample size | `10000000` |
| `seed` | PRNG seed | `20261111` |
| `genParts` | generation partitions | `64` |
| `d0` | the fixed generation depth | `40` |
| `parts` | comma-separated partition counts to test | `1,2,7,64` |
| `partitioners` | comma-separated partitioners: `range`, `snapped`, `subtree` | `range,snapped,subtree` |
| `extra` | comma-separated extra depths beyond the least depth with no over-full cell, also tested | `5` |
| `maxAtoms` | skip a depth whose stored-label count exceeds this | `3000000` |

### `l1mde.refined.E1Scores`

The same fixed 2-D Gaussian mixture, but the whole pipeline (split, box from the training points, merge,
validation reference count, gap search under both backtrack rules), bit for bit across partitionings.

| Argument | Meaning | Default |
|---|---|---|
| `n` | sample size | `10000000` |
| `seed` | PRNG seed | `20261111` |
| `genParts` | generation partitions | `64` |
| `d0` | the fixed generation depth | `40` |
| `phi` | validation fraction, in thousandths | `300` |
| `parts` | comma-separated partition counts | `1,2,7,64` |
| `partitioners` | comma-separated partitioners: `snapped`, `subtree` | `snapped,subtree` |
| `qs` | comma-separated validation-partition counts | `1,2,7,64` |
| `k`, `xi`, `eps0` | gap-search parameters | `16`, `0.1`, `0.001` |

## 3. The densities ("truths")

`EBHarness`, `EBSelect` and `EBBurstsApp` all read `truth=<spec>` through the same parser (`EBTruths.truth` and,
for `EBBurstsApp` only, the extra `box:lo:hi` form). Every sampler is exact (no rejection bias) and never emits a
non-finite coordinate.

A **kernel** `K` is either `gauss` (Gaussian) or `t<nu>` (Student-t with `nu` degrees of freedom; `t1` is Cauchy —
no mean; `t2` has no variance; larger `nu` approaches the Gaussian).

| Spec | Parameters | What it tests |
|---|---|---|
| `cross2d:K` | kernel `K` on both arms of a 2-D crossing mixture (two diagonals, 10 components each) | a dependent, multi-modal density; with a Student-t kernel, heavy tails |
| `cross2d:K1:K2` | one kernel per diagonal | mixing a heavy-tailed arm with a lighter one in a single density |
| `cross10d:K` | the same crossing mixture in 10 dimensions | heavy tails together with a higher dimension |
| `uniform:d` | the uniform density on `[0,1)^d` | a bounded, flat control with no tail or jump behaviour |
| `radial:d:a:b` | the radial kernel `C \|y\|^-a (1+\|y\|)^-b` at the origin, scale `I`; needs `0 < a < d < a+b` | **explosion** (unbounded density) at a single point, together with a polynomial **heavy tail** of index `a+b-d` |
| `ell:K:mu:s` | kernel `K` at location `mu` (comma-separated per axis) with scale matrix `diag(s^2)` (`s` comma-separated per axis) | **anisotropy**: very different spread per axis, so the default (aspect-bounded) split rule must work harder; `K=t1` makes the axes dependent as well as unequally scaled |
| `ck:d:k:sigma` | a mixture of `Beta(k+2,k+2)`-shaped (`C^k`-smooth) boxes of half-width `sigma` along the diagonals of `[0,1]^d` (`k=-1`: hard-edged uniform boxes) | **jumps** at every box face (`k=-1`); **zero-mass gaps** between boxes once `sigma < 1/24` |
| `boundary:d:k:sigma:lambda` | `lambda` times the uniform cube plus `(1-lambda)` times `ck:d:k:sigma`, `0 < lambda < 1` | a density with an exact **jump** at the mixture's box boundaries |
| `shell:d:r1:r2` | uniform mass on the shell `r1 <= \|x\| < r2`, `0 <= r1 < r2` | **zero mass** inside the hole, strictly inside the sample's own bounding box |
| `cantor:d:N:offset` | the product, over `d` axes, of the fat Cantor set at depth `N` (`0 <= N <= 24`), shifted by `offset` (a number, or `irr` for `sqrt(2)-1`, off the dyadic grid) | self-similar **zero-mass gaps** at every scale |
| `box:lo:hi` (`EBBurstsApp` only) | the uniform density on an explicit box, `lo`/`hi` comma-separated per axis | a root-box cost stress test, e.g. a box straddling a high dyadic boundary |

## 4. Examples to run

Each line below is complete and uses only arguments confirmed in the apps' own parsers (section 2). Replace
`--master <master>` with your cluster's master (`yarn`, `spark://host:7077`, `k8s://...`, or `local[*]` to try one
on a laptop first), and see "Scaling up" below for resource flags.

### `EBHarness`: the universal root-box guarantee, heavy tails included

A Cauchy 2-D crossing mixture, comparing the three root/depth schemes (`A`: unit-scale depth, the one with the
consistency guarantee; `B`: depth from the root, the contrast that should *not* converge on heavy tails; `C`: the
bounded transform) and checking the distributed merge against one partition:

```
spark-submit --class l1mde.refined.EBHarness --master <master> \
  target/scala-2.12/disthist_2.12-0.2.0.jar \
  truth=cross2d:t1 ns=1000,10000,100000,1000000 seeds=1,2,3 \
  arms=A,B,C c=1 alpha=0.5 genParts=16 parts=7,64 M=1000000 mcParts=16 \
  roots=R,centred partitioners=sort,subtree,hash select=true
```

The same in 10 dimensions (`c=2` is the schedule used at this dimension):

```
spark-submit --class l1mde.refined.EBHarness --master <master> \
  target/scala-2.12/disthist_2.12-0.2.0.jar \
  truth=cross10d:t2 ns=10000,100000,1000000 seeds=1,2,3 \
  arms=A,B,C c=2 alpha=0.5 genParts=32 parts=7,64 M=1000000 mcParts=32
```

The exploding, heavy-tailed radial density (unbounded at the origin, tail index `a+b-d = 0.5`):

```
spark-submit --class l1mde.refined.EBHarness --master <master> \
  target/scala-2.12/disthist_2.12-0.2.0.jar \
  truth=radial:2:1.5:1 ns=10000,100000,1000000 seeds=1,2,3 \
  arms=A,B,C c=1 alpha=0.5 M=1000000
```

### `EBSelect`: the jump and zero-mass-gap densities

```
spark-submit --class l1mde.refined.EBSelect --master <master> \
  target/scala-2.12/disthist_2.12-0.2.0.jar \
  truth=uniform:2 ns=10000,100000 seeds=1,2,3
```

```
spark-submit --class l1mde.refined.EBSelect --master <master> \
  target/scala-2.12/disthist_2.12-0.2.0.jar \
  truth=ck:2:2:0.1 ns=10000,100000 seeds=1,2,3
```

```
spark-submit --class l1mde.refined.EBSelect --master <master> \
  target/scala-2.12/disthist_2.12-0.2.0.jar \
  truth=ck:2:-1:0.02 ns=10000,100000 seeds=1,2,3 screen=true
```

```
spark-submit --class l1mde.refined.EBSelect --master <master> \
  target/scala-2.12/disthist_2.12-0.2.0.jar \
  truth=boundary:2:2:0.1:0.3 ns=10000,100000 seeds=1,2,3
```

```
spark-submit --class l1mde.refined.EBSelect --master <master> \
  target/scala-2.12/disthist_2.12-0.2.0.jar \
  truth=shell:3:1:2 ns=10000,100000 seeds=1,2,3
```

```
spark-submit --class l1mde.refined.EBSelect --master <master> \
  target/scala-2.12/disthist_2.12-0.2.0.jar \
  truth=cantor:2:10:irr ns=10000,100000 seeds=1,2,3
```

### `EBSelect`: the frame-of-forests arms, on an anisotropic density

An anisotropic Cauchy (scale ratio 1000:1 between its two axes, and dependent axes since the kernel is `t1`),
run with tier 1, the data-chosen split axis at several aspect guards, and the union search over all of them:

```
spark-submit --class l1mde.refined.EBSelect --master <master> \
  target/scala-2.12/disthist_2.12-0.2.0.jar \
  truth=ell:t1:0,0:1000,1 ns=1000,10000,100000 seeds=1,2,3,4 \
  tiers=0,1 t1=levels,taut,mde axisGuard=1,4,10 axisGuardT1=10 axisZ2=9 \
  union=true unionT1=true unionFloor=4,8 screen=true
```

Its isotropic-axes twin (same scale ratio, but `gauss` makes the two axes independent, so tier 1 should gain much
less):

```
spark-submit --class l1mde.refined.EBSelect --master <master> \
  target/scala-2.12/disthist_2.12-0.2.0.jar \
  truth=ell:gauss:0,0:1000,1 ns=1000,10000,100000 seeds=1,2,3,4 \
  tiers=0,1 t1=levels,taut,mde axisGuard=1,4,10 axisGuardT1=10 \
  union=true unionT1=true
```

### `EBBurstsApp`: streaming the anisotropic density, and a root-box stress case

```
spark-submit --class l1mde.refined.EBBurstsApp --master <master> \
  target/scala-2.12/disthist_2.12-0.2.0.jar \
  truth=ell:t1:0,0:1000,1 seed=20261203 n0=10000 steps=3 \
  c=1 alpha=0.5 parts=8 genParts=16 M=1000000 mcParts=16 root=centred
```

A uniform box straddling the dyadic boundary at 1024:

```
spark-submit --class l1mde.refined.EBBurstsApp --master <master> \
  target/scala-2.12/disthist_2.12-0.2.0.jar \
  truth=box:1000,1000:1030,1030 seed=20261203 n0=10000 steps=3 root=Rplus
```

### `E1Merge` and `E1Scores`: the fixed-density, large-n bit-for-bit checks

```
spark-submit --class l1mde.refined.E1Merge --master <master> \
  target/scala-2.12/disthist_2.12-0.2.0.jar \
  n=10000000 seed=20261111 genParts=64 d0=40 parts=1,2,7,64 \
  partitioners=range,snapped,subtree extra=5
```

```
spark-submit --class l1mde.refined.E1Scores --master <master> \
  target/scala-2.12/disthist_2.12-0.2.0.jar \
  n=10000000 seed=20261111 genParts=64 d0=40 phi=300 \
  parts=1,2,7,64 partitioners=snapped,subtree qs=1,2,7,64
```

### Scaling up

To run these on a larger cluster than the one they were developed on:

- Raise `n` / `ns` (and, for `EBBurstsApp`, `n0` and `steps`) to the sample sizes you want; the count cap and
  depth schedule (`alpha`, `c`) scale with `n` automatically.
- Raise `genParts` and `mcParts` roughly in proportion to your cluster's total core count, so that generating the
  sample and evaluating the Monte Carlo L1 error both parallelise well.
- Add more values to `parts` / `qs` (the partition counts tested) so that at least one of them matches your
  cluster's executor count.
- Raise `M` (Monte Carlo draws) for a tighter L1 standard error at a larger `n`.
- Add the usual `spark-submit` resource flags sized to your cluster, e.g. `--num-executors`, `--executor-cores`,
  `--executor-memory`, and `--driver-memory` (the driver holds the final merged result and, with `select=true` or
  `EBSelect`, the validation reference count, so give it enough heap at large `n`).
- `EBHarness`'s `hashMaxStored` protects the driver against the `hash` partitioner's merge at very large stored
  cell counts; lower it if you see driver out-of-memory errors, or raise it once your driver has more heap. The
  `subtree` and `hash` partitioners already sort each partition via Spark's external (spill-to-disk) sorter, so
  raising `parts`/executor count is usually a better first lever than raising executor memory alone.

## 5. What the output means

Each app prints one JSON line per check as it runs (field `"check"` names the record type below), then a
compact, human-readable block between `*-RESULTS-BEGIN` and `*-RESULTS-END` markers, and a final pass/fail line.
A non-zero process exit means at least one check failed.

| App | Record (`check`) | What it reports |
|---|---|---|
| `EBHarness` | `sample` | the sample actually drawn: points kept/dropped, the root box chosen, its depth |
| | `merge` | whether one partitioner/partition-count reproduces the single-partition merge bit for bit |
| | `warning` | a finest cell held more points than the count cap allows (condition (G) failed); the merged result falls back to the coarser paving |
| | `arm` | per root/arm: leaf count, mass outside the root, and the Monte Carlo L1 error with its standard error |
| | `kappa-driver` / `kappa` | the validation-point reference count, computed on the driver and under each partitioning, compared for agreement |
| | `search` | the certified gap search's outcome: `theta_hat`, its L1 error, the proven error bound, whether it holds, and whether the search settled |
| | `failures` | how many injected task failures (`failAt`) were observed vs. expected |
| | `EB` | the run's overall verdict |
| `EBSelect` | `base` / `base-hull` / `base-rule` | tier 0's (optionally rule-fitted, optionally hull-cut) merged estimate and its L1 error |
| | `sides` | leaf shape statistics (longest/shortest side, aspect ratio, which axis is longest) — how elongated the leaves are |
| | `tier1` / `tier1-rule` | a tier-1 estimate's L1 error, by builder, with or without a fitted split rule on top |
| | `search` (with `"space":"x"` for an x-space search) | as `EBHarness`'s `search`, per candidate estimator |
| | `union` | the frame-of-forests union search's winning arm, its L1 error, and the proven error bound against every candidate |
| | `pair-screen` | the pairwise-dependence diagnostic for one pair of axes (informational, never an estimator) |
| | `EBSEL` | the run's overall settlement/bound-holds verdict |
| `EBBurstsApp` | `burst` | per burst: sample size, units, leaves, mass outside the root, whether it matches one batch on the pooled sample, and the Monte Carlo L1 error |
| | `phase` | per processing phase, the Spark shuffle record/byte counts and bytes sent to the driver |
| | `EBBursts` | the run's overall verdict |
| `E1Merge` | `points` / `depth` / `reference` | the generated sample, the chosen depth, and the single-partition reference merge |
| | `merge` | a partitioner/partition-count's merge checked against the reference, bit for bit |
| | `path` | the backtrack path's hash, for both rules |
| | `E1a` | the run's overall verdict |
| `E1Scores` | `split` / `depth` | the training/validation split and the chosen depth |
| | `merge` | a partitioner/partition-count's merge checked against the reference |
| | `kappa` / `search` | the validation reference count and certified gap search, as in `EBHarness` |
| | `E1c` | the run's overall verdict |
