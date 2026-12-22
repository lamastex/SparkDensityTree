/*
 * SPDX-License-Identifier: Apache-2.0
 * Copyright 2026 The SparkDensityTree Authors
 *
 * The Scala leg of L1, its count-tables part : the library that
 * L1CountTablesVectorsSpec.scala reproduces every case of vectors/L1/count-tables.json
 * against (written by Lean C, ProveDog.RegularPaving.CountTables, through the exe vectorwriter). Each Scala
 * definition below is its Lean C twin of the same name, one to one, at the BigInt instance of LabelOps (heap codes
 * at any depth, as the harness's unit-scale depths need): LabelOps.bigInt.depth, .truncate and .isAncestorOf are reused
 * unchanged (no bit arithmetic is re-derived here). Counts are BigInt (Lean's `Nat`; no overflow
 * argument needed, C8); heap codes are BigInt, meant to be at least 1 (checked at the vectors' reader, VecRead.heap,
 * not here: CountTable.Valid below is the predicate the Lean states, not an invariant this type enforces by
 * construction, as the Lean's is not either).
 *
 * The map from the Lean (CountTables.lean's own "How the twin reads the Haskell" note, carried here): the keys are
 * BigInt heap codes (root 1, children 2v and 2v + 1), where the Lean's are L0's `HeapCode`; the Lean's structural
 * recursions (`insertAdd`, `sumByKey`, `countAtGo`) run here as a @tailrec walk or a List fold (C12), returning the
 * Lean's lists, so no call stack grows with a table; `normalize` stays quadratic in the number of pairs, as the
 * Lean's is ("as the vectors are small"). A code below 1 (Thresholds' `nodeCounts` halves the root to 0) is carried,
 * never refused, as the Lean carries it.
 */
package l1mde.refined

/** A count table (Lean `CountTable`; the Haskell's `newtype CountTable m = CountTable (M.Map Code m)` at `Nat`): its
  * (heap code, count) pairs, in the order given.
  *
  * Departs from C10 (identities are private-constructor types with an Either-returning smart constructor): the
  * Lean's `structure CountTable where entries : List (HeapCode x Nat)` has a PUBLIC constructor, and canonicity
  * (`CountTable.Canonical`) is a PREDICATE on it, never an invariant of construction. The vectors need the same
  * freedom: count-tables.json's off-setting cases (`countAt-off-45`, `maxCnt-off-46`, `countAt-off-47`) feed `countAt`
  * and `maxCnt` RAW, non-canonical tables on purpose (repeated codes, zero counts, unsorted; Lean C reads the FIRST
  * pair at a code there, not the sum), and `total`, `merge`, `coarsen`, `mergeSubtree` and `mass` are stated by the
  * Lean's Statements layer to hold on ANY table, canonical or not. So `CountTable` here is a public-constructor case
  * class over the raw entries, as listed; `canonical` and `valid` are exposed predicates, mirroring
  * `CountTable.Canonical` and `CountTable.Valid`, not enforced invariants. `CountTables.normalize` below is the one
  * way to reach a table known canonical. */
final case class CountTable(entries: List[(BigInt, BigInt)]) {

  /** The canonical form (Lean `CountTable.Canonical`): the codes ascend strictly (so no code occurs twice), and no
    * count is zero. Checked on adjacent pairs only, which is equivalent to checking every pair since `<` on BigInt
    * is a strict total order (transitive). */
  def canonical: Boolean =
    entries.zip(entries.drop(1)).forall { case ((c1, _), (c2, _)) => c1 < c2 } && entries.forall(_._2 != 0)

  /** Every code is a valid heap code, at least 1 (Lean `CountTable.Valid`): each names a cell. The vectors' reader
    * (VecRead.heap) already refuses a code below 1 before a table reaches this class, so this predicate is exposed
    * for parity with the Lean, not relied on as a precondition here. */
  def valid: Boolean = entries.forall { case (code, _) => code >= 1 }
}

/** The Lean C namespace `ProveDog.RegularPaving.CountTables`'s functions, one to one, at BigInt heap codes. */
object CountTables {

  /** `M.fromListWith (+)`'s step (Lean `insertAdd`): `e` inserted into a list sorted ascending by code, its count
    * added to that of an equal code. The Lean adds `old + new` where the Haskell adds `new + old`: equal, addition
    * on `Nat` (here BigInt) being commutative. The Lean's structural recursion `x :: insertAdd e rest` is run as a
    * @tailrec walk (C12): the codes passed over wait reversed in `acc` and go back in front, in their order, where `e`
    * lands, so the list returned is the Lean's. */
  def insertAdd(e: (BigInt, BigInt), l: List[(BigInt, BigInt)]): List[(BigInt, BigInt)] = {
    @scala.annotation.tailrec
    def go(acc: List[(BigInt, BigInt)], rest: List[(BigInt, BigInt)]): List[(BigInt, BigInt)] = rest match {
      case Nil => acc.reverse ::: List(e)
      case x :: xs =>
        if (e._1 < x._1) acc.reverse ::: (e :: rest)
        else if (e._1 == x._1) acc.reverse ::: ((x._1, x._2 + e._2) :: xs)
        else go(x :: acc, xs)
    }
    go(Nil, l)
  }

  /** `M.fromListWith (+)` (Lean `sumByKey`, `e :: rest => insertAdd e (sumByKey rest)`): the pairs summed by code, in
    * ascending code. That recursion is a right fold, and Scala 2.12's List.foldRight folds the reversed list from the
    * left, so no call stack grows with the input (C12). Quadratic in the number of pairs, as the Lean's is. */
  def sumByKey(l: List[(BigInt, BigInt)]): List[(BigInt, BigInt)] =
    l.foldRight(List.empty[(BigInt, BigInt)])((e, acc) => insertAdd(e, acc))

  /** The smart constructor (Lean `normalize`; Prop-Relabel's canonical table): the pairs summed by code, ascending,
    * the zero counts dropped (`M.filter (/= 0)`). Public and total over any raw list (the class doc): it is the one
    * way to reach a table known `canonical`, never returning a refusal, as the Lean's does not either. */
  def normalize(pairs: List[(BigInt, BigInt)]): CountTable =
    CountTable(sumByKey(pairs).filter { case (_, c) => c != 0 })

  /** The listing, in its table's own order (Lean `countTable`; the Haskell's `M.toList`). Ascending and distinct
    * once the table is `canonical`. */
  def countTable(t: CountTable): List[(BigInt, BigInt)] = t.entries

  /** The empty table (Lean `emptyCT`). */
  val emptyCT: CountTable = CountTable(Nil)

  /** `countAt`'s lookup (Lean `countAtGo`): the count of the FIRST pair at the code `v`, `0` if there is none. Reads
    * the raw entries in their own order, never their sum (count-tables.json's `countAt-off-45`, `-47`: a table with
    * the same code twice answers by its first occurrence). Tail-recursive: the call in the `else` branch is the last
    * thing done. */
  @scala.annotation.tailrec
  def countAtGo(v: BigInt, l: List[(BigInt, BigInt)]): BigInt = l match {
    case Nil => BigInt(0)
    case e :: rest => if (e._1 == v) e._2 else countAtGo(v, rest)
  }

  /** The count at the code `v`, `0` off the table (Lean `countAt`; the Haskell's `M.findWithDefault 0`; F's value
    * `c u` of a count map). */
  def countAt(t: CountTable, v: BigInt): BigInt = countAtGo(v, t.entries)

  /** The count table of a list of codes, one count per occurrence (Lean `countOf`; Dfn-Relabel's `countOf_D` on the
    * points' depth-D codes). */
  def countOf(ls: List[BigInt]): CountTable = normalize(ls.map(l => (l, BigInt(1))))

  /** The counts added code by code (Lean `merge`, `M.unionWith (+)`; Prop-Relabel's `+`). Holds on any table,
    * canonical or not (the class doc): both arguments' raw entries are simply concatenated, then normalized. */
  def merge(a: CountTable, b: CountTable): CountTable = normalize(a.entries ++ b.entries)

  /** The pushforward along `f`: each code mapped through `f`, then the counts summed by code (Lean `relabel`;
    * Dfn-Relabel's `relabel_f`). Curried as the Lean's is, so `coarsen` and `mergeSubtree` below partially apply it
    * to their own `f`. */
  def relabel(f: BigInt => BigInt)(t: CountTable): CountTable =
    normalize(t.entries.map { case (c, n) => (f(c), n) })

  /** A code's ancestor-or-self at depth at most `k` (Lean `truncateTo`; Labels' `truncate`): `v` itself when it is no
    * deeper than `k`, else its ancestor at depth `k`. Reuses LabelOps.bigInt.truncate unchanged -- the same bit
    * arithmetic (`v >> (depth(v) - k)`), not re-derived here. */
  def truncateTo(k: Int, v: BigInt): BigInt = LabelOps.bigInt.truncate(v, k)

  /** The counts of the cells at depth at most `k` (Lean `coarsen`; Dfn-Relabel's `coarsen_j`). */
  def coarsen(k: Int, t: CountTable): CountTable = relabel(v => truncateTo(k, v))(t)

  /** The number of points, the sum of the counts (Lean `total`; Prop-Relabel's total; the Haskell's `mass`). Folds
    * over the raw entries directly: holds on any table, canonical or not. */
  def total(t: CountTable): BigInt = t.entries.foldLeft(BigInt(0)) { case (acc, (_, c)) => acc + c }

  /** The count `#_c(u)` of the node `u` (Lean `mass`; Dfn-Relabel): the count at `u` after coarsening to `u`'s depth
    * (F's `mass`). */
  def mass(t: CountTable, u: BigInt): BigInt = countAt(coarsen(LabelOps.bigInt.depth(u), t), u)

  /** The largest count, `0` on the empty table (Lean `maxCnt`; Prop-Relabel's largest count). Folds over the raw
    * entries directly: holds on any table, canonical or not. */
  def maxCnt(t: CountTable): BigInt = t.entries.foldLeft(BigInt(0)) { case (acc, (_, c)) => acc.max(c) }

  /** The code a leaf `v` moves to when the subtree at `a` is merged: `a` itself if `v` is at or below `a` (Lean
    * `collapse`; F's `collapse`). LabelOps.bigInt.isAncestorOf is STRICT (`depth(a) < depth(b)`), unlike the Lean's
    * `isAncestorOrSelf`, so the self case (`a == v`) is handled explicitly here (equivalent to MergeWalk.contains's
    * "u contains x: x is u or lies below it"). */
  def collapse(a: BigInt, v: BigInt): BigInt =
    if (a == v || LabelOps.bigInt.isAncestorOf(a, v)) a else v

  /** The leaves at or below `a` become the single leaf `a`, carrying the sum of their counts (Lean `mergeSubtree`;
    * F's `mergeSubtree`). */
  def mergeSubtree(a: BigInt, t: CountTable): CountTable = relabel(v => collapse(a, v))(t)
}
