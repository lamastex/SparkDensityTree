/*
 * SPDX-License-Identifier: Apache-2.0
 * Copyright 2026 The SparkDensityTree Authors
 *
 * The Scala leg of L1, its thresholds part : the library that
 * L1ThresholdsVectorsSpec.scala reproduces every case of vectors/L1/thresholds.json against
 * (written by Lean C, ProveDog.RegularPaving.Thresholds, through the exe vectorwriter). Each Scala definition below
 * is its Lean C twin of the same name, one to one, at the BigInt instance of LabelOps (heap codes at any depth) and
 * BigInt counts: CountTables.relabel, CountTables.normalize, CountTables.emptyCT, Pavings.codeSet,
 * Pavings.pavingLeaves, Pavings.codeDepth and Pavings.Paving are REUSED unchanged from CountTables.scala and
 * Pavings.scala, exactly as the Lean module reuses CountTables' and Pavings' own definitions (its own "How the twin
 * reads the Haskell" note) -- no bit arithmetic or table logic is re-derived here. Generic in the count function
 * (Dfn-Threshold): `thresholdInternal` takes any table of node counts, `leavesOf` any set of internal nodes; the
 * regular paving's instance (`thresholdPaving`, `sStar`) tabulates node counts through `nodeCounts`. No refusal:
 * every definition here is total, as the Lean's is (its own note, "No refusal: every definition here is total, and
 * the Haskell has no `error` here"); `thresholds.json` carries no refusal case (its `exact` list is output-only, no
 * `refusal.kind`), so this object introduces no sealed refusal trait and no new case class -- every input and output
 * here is already a `CountTable`, a `BigInt` (a heap code or a count), an `Int` (a depth) or a `Pavings.Paving`.
 * `cap` is read off the vectors as a plain JSON number (small, as `depth` is: thInEnc's `numJ`, not a decimal
 * string, unlike a table's own counts), but is BigInt here because it decides against a count (also BigInt): every
 * threshold comparison is BigInt, never Int (C6, C8).
 *
 * Mapping (Scala name = its Lean C twin, ProveDog.RegularPaving.Thresholds, same order of arguments):
 *   nodeCountsLevels(k, m) = nodeCountsLevels k m; unionLeft(a, b) = unionLeft a b; nodeCounts(dD, leafCounts) =
 *   nodeCounts dD leafCounts; thresholdInternal(dD, cap, cs) = thresholdInternal dD cap cs; condG(cap, leafCounts) =
 *   condG cap leafCounts; leavesOf(i) = leavesOf i; thresholdPaving(dD, cap, leafCounts) = thresholdPaving dD cap
 *   leafCounts; sStar(dD, cap, leafCounts) = sStar dD cap leafCounts.
 *
 * `nodeCounts` halves the root to code `0` (`nodeCountsLevels`' `relabel` by `c / 2`, the Haskell's `c div 2`): a
 * code below `1` is carried through `CountTables.relabel`/`.normalize` unchanged, never refused here
 * (CountTables.scala's own header note, "a code below 1 is carried, never refused"; the vectors' off-setting
 * `nodeCounts-off-*` cases exercise it, a shallower table halved past the root).
 *
 * Overlaid at src/main/scala/l1mde/refined/Thresholds.scala (beside CountTables.scala and Pavings.scala), the spec
 * at src/test/scala/l1mde/refined/L1ThresholdsVectorsSpec.scala, the vector at
 * src/test/resources/l1mde/vectors/L1/thresholds.json; the file missing from the classpath FAILS (never skipped).
 */
package l1mde.refined

/** The Lean C namespace `ProveDog.RegularPaving.Thresholds`'s functions, one to one, at BigInt heap codes and BigInt
  * counts (Dfn-Threshold, Lem-Threshold, over Dfn-Scheme, Dfn-RP and Lem-Internal). No new type: every input and
  * output here is a `CountTable`, a `BigInt`, an `Int` (a depth) or a `Pavings.Paving`, all already defined in
  * CountTables.scala and Pavings.scala; this object introduces no case class and no refusal (the Lean module has
  * none). */
object Thresholds {

  /** `nodeCountsLevels`' loop, built forward by a `@tailrec` walk (C12): `cur` is relabelled (halved and
    * re-normalized) `remaining` more times, each table built so far kept in `acc` (reversed, in the order built), so
    * no call stack grows with the number of levels. */
  @scala.annotation.tailrec
  private def nodeCountsLevelsGo(remaining: Int, cur: CountTable, acc: List[CountTable]): List[CountTable] =
    if (remaining <= 0) (cur :: acc).reverse
    else nodeCountsLevelsGo(remaining - 1, CountTables.relabel(c => c / 2)(cur), cur :: acc)

  /** `nodeCounts`' `levels k m` (Lean `nodeCountsLevels`): the table `m`, then `k` more tables, each the one before
    * with every code halved (the Haskell's `c div 2`, the root going to `0`) and the counts summed by code
    * (`CountTables.relabel`, which normalizes: Lean `M.fromListWith (+)`, CountTables' own `relabel`). Result:
    * `[m, relabel(half)(m), relabel(half)(relabel(half)(m)), ...]`, `k + 1` tables. */
  def nodeCountsLevels(k: Int, m: CountTable): List[CountTable] = nodeCountsLevelsGo(k, m, Nil)

  /** `M.union`, left-biased (Lean `unionLeft`): the pairs of `a`, and those of `b` at the codes `a` does not list, as
    * one table (`CountTables.normalize` the smart constructor, as the Lean's `M.union`'s result is always a valid
    * map; `CountTables.normalize` drops a zero count, which `M.union` keeps -- never above a count limit either
    * way, so `thresholdInternal`'s output is unaffected, as the Lean's own note on `normalize` states). The codes `a`
    * lists are looked up in a Set, and the pairs are sorted by code before `normalize`: its sum by code is the same
    * for any order of the pairs (addition commutes), and `CountTables.sumByKey` is linear on ascending input, so
    * `nodeCounts`' fold stays near-linear in the table at any size (an unsorted concatenation is quadratic there). */
  def unionLeft(a: CountTable, b: CountTable): CountTable = {
    val inA: Set[BigInt] = a.entries.iterator.map(_._1).toSet
    CountTables.normalize((a.entries ++ b.entries.filter { case (c, _) => !inA(c) }).sortBy(_._1))
  }

  /** The counts `#(u)` of every node of depth at most `dD` holding a point, from the depth-`dD` count table
    * `leafCounts` (Lean `nodeCounts`, `M.unions (levels dD leafCounts)`, `M.unions` being `foldl union empty`): the
    * coarsenings of the table, level by level, folded left with `unionLeft` from `CountTables.emptyCT`
    * (`List.foldLeft`, not a recursion written here, so no call stack grows with the number of levels). */
  def nodeCounts(dD: Int, leafCounts: CountTable): CountTable =
    nodeCountsLevels(dD, leafCounts).foldLeft(CountTables.emptyCT)(unionLeft)

  /** The internal nodes of the threshold paving (Dfn-Threshold's `S_{cap,D}`; Lean `thresholdInternal`): the nodes
    * `u` of the table of node counts `cs` with `#(u) > cap` and `|u| < dD`, as a set (`Pavings.codeSet`). Generic in
    * the count function the table `cs` tabulates (the Haskell's `cnt cs u`, `CountTables.countAt`'s own notion,
    * read here straight off `cs`'s own listed pairs, as the Lean's `cs.entries.filter` does); the regular paving's
    * table is `nodeCounts`. */
  def thresholdInternal(dD: Int, cap: BigInt, cs: CountTable): List[BigInt] =
    Pavings.codeSet(cs.entries.filter { case (c, n) => cap < n && Pavings.codeDepth(c) < dD }.map(_._1))

  /** Condition (G) at the table's depth (Lean `condG`): every cell of the count table holds at most `cap` points
    * (the Haskell's `all (<= cap)` over `M.elems`, written with `any`, exactly as `Pavings.refines` writes its own
    * `all` with `any`). */
  def condG(cap: BigInt, leafCounts: CountTable): Boolean =
    !leafCounts.entries.exists { case (_, n) => !(n <= cap) }

  /** The leaves of the paving with internal nodes `i`, as a set (Lean `leavesOf`): the root alone when `i` is empty,
    * else the children of the internal nodes that are not internal (`Pavings.pavingLeaves`, reused, read in
    * ascending code through `Pavings.codeSet`, the Haskell's `S.fromList`, where `pavingLeaves` gives the
    * left-right order). */
  def leavesOf(i: List[BigInt]): List[BigInt] = Pavings.codeSet(Pavings.pavingLeaves(Pavings.Paving(i)))

  /** The threshold paving `s*_D` of the regular paving (Dfn-Threshold; Lean `thresholdPaving`): the paving whose
    * internal nodes are the nodes of `#(u) > cap` and `|u| < dD`, with `#` tabulated by `nodeCounts dD leafCounts`
    * from the depth-`dD` count table (the oracle's `i0 = thresholdInternal dD cap (nodeCounts dD lc)` in
    * `runCell`). */
  def thresholdPaving(dD: Int, cap: BigInt, leafCounts: CountTable): Pavings.Paving =
    Pavings.Paving(thresholdInternal(dD, cap, nodeCounts(dD, leafCounts)))

  /** `s*_D` as its leaf set (a paving is the leaf set of its tree, Dfn-Scheme), in ascending code: the oracle's
    * `l0 = leavesOf i0` (`runCell`, the backtrack's first state), Spec.hs's `sStar d` (Lean `sStar`). */
  def sStar(dD: Int, cap: BigInt, leafCounts: CountTable): List[BigInt] =
    leavesOf(thresholdPaving(dD, cap, leafCounts).splits)
}
