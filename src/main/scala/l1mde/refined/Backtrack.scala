/*
 * SPDX-License-Identifier: Apache-2.0
 * Copyright 2026 The SparkDensityTree Authors
 *
 * B5, first part, of the refined SparkDensityTree : the
 * backtrack path P of the gap search, with the merge rule as a parameter. Runs on the driver over the collected merged
 * histogram.
 *
 * Input: the stored (point-holding) leaves of s* with their training counts, an antichain of Label64. The internal
 * nodes of s* are the strict ancestors of the stored leaves (every internal node holds a point); a leaf of s* that holds
 * no point is not stored, and its count is 0 (a lone child, Lem-Arc (i)).
 *
 * The path: from s*, merge at each step a cherry (an internal node neither of whose children is internal) that is least
 * in (key, heap code), until the root is merged. The heap code breaks every tie, so the path is a function of the
 * counts alone: condition (T) (Rmk-Ties), which the code at c0a1837 does not guarantee (its priority queue orders by
 * count alone and is rebuilt at each call). Two keys, the ruling of 2026-11-11 (~03:00), the arc-length rule as an
 * option beside the least-count rule:
 *   LeastCount       key a + b, the count of the cherry: Lem-Backtrack, the reverse of an SEBTreeMC run under (G);
 *   LeastDifference  key |a - b|, the L1 step of Lem-Arc (i) times n': Thm-ArcPath, whose path passes through the
 *                    coarsest constant paving of a generic R-MRP density with probability tending to one.
 * Every number here is an integer (counts and their differences); the arc lengths are |a - b| / n' (Lem-Arc (i)), kept
 * as integers so the selection can be exact (Cor-Transfer).
 *
 * P_c (steps with chainsAtomic, any label type; the 'one possible solution', 2026-12-02): a cherry with an empty
 * child takes its whole lone-child chain, up through empty siblings, as one step, L1 length 2 (c/n') (1 - 2^-m) for m
 * levels; a cherry with two nonempty children is merged alone. Arcs exact: n' 2^S times the L1 length (S = 0 for P).
 */
package l1mde.refined

import scala.collection.mutable

object Backtrack {

  sealed trait Rule
  /** Merge the cherry of least count (Lem-Backtrack). */
  case object LeastCount extends Rule
  /** Merge the cherry of least |a - b| (Thm-ArcPath); with atomic chains, of least L1 step. */
  case object LeastDifference extends Rule

  // Label64 forms for the E1 runs (path, arcs, Merge, internalCodes, nodeCounts): BacktrackL64, E1Compat.scala.

  /** One step: `nodes` merged, bottom first (one node, or a lone-child chain); `left`, `right` the counts of the bottom
    * node's children; `arc` n' 2^scaleExp times the L1 distance between the states before and after it. */
  final case class Step[L](nodes: Vector[L], left: Long, right: Long, arc: BigInt) {
    def node: L = nodes.head
    def count: Long = left + right
  }

  /** The steps from s* to the root; arcs(t) = n' 2^scaleExp times the arc length of the first t steps. */
  final case class Path[L](steps: Vector[Step[L]], scaleExp: Int) {
    lazy val arcs: Vector[BigInt] = steps.scanLeft(BigInt(0))(_ + _.arc)
  }

  def internalNodes[L](leaves: Seq[(L, Long)])(implicit ops: LabelOps[L]): Set[L] = {
    val out = mutable.HashSet.empty[L]
    for ((l, _) <- leaves) {
      var x = l
      while (ops.depth(x) > 0 && out.add(ops.parent(x))) x = ops.parent(x)
    }
    out.toSet
  }

  def counts[L](leaves: Seq[(L, Long)])(implicit ops: LabelOps[L]): Map[L, Long] = {
    val out = mutable.HashMap.empty[L, Long]
    for ((l, c) <- leaves) {
      var x = l
      out(x) = out.getOrElse(x, 0L) + c
      while (ops.depth(x) > 0) { x = ops.parent(x); out(x) = out.getOrElse(x, 0L) + c }
    }
    out.toMap
  }

  /** P (chainsAtomic false: one merge per step, its arcs |a - b| 2^0) or P_c (chainsAtomic true). */
  def steps[L](leaves: Seq[(L, Long)], rule: Rule, chainsAtomic: Boolean)(implicit ops: LabelOps[L]): Path[L] = {
    require(leaves.map(_._1).distinct.size == leaves.size, "Backtrack: the stored leaves must be distinct")
    require(leaves.forall(_._2 > 0L), "Backtrack: a stored leaf holds at least one point")
    val internal = mutable.HashSet.empty[L] ++= internalNodes(leaves)
    require(leaves.forall { case (l, _) => !internal.contains(l) }, "Backtrack: the stored leaves must be an antichain")
    val count = counts(leaves)
    def cnt(x: L): Long = count.getOrElse(x, 0L)
    def childCounts(x: L): (Long, Long) = (cnt(ops.left(x)), cnt(ops.right(x)))
    def isCherry(x: L): Boolean = internal.contains(x) && !internal.contains(ops.left(x)) && !internal.contains(ops.right(x))
    val scaleExp = if (chainsAtomic && leaves.nonEmpty) leaves.map(l => ops.depth(l._1)).max else 0
    /** What choosing the cherry x merges: x, and with atomic chains, if x is a lone-child node, every ancestor reached
      * through an empty sibling. A node's children and counts are fixed, so this is fixed once x is a cherry. */
    def unit(x: L): Vector[L] = {
      val (a, b) = childCounts(x)
      if (!chainsAtomic || (a > 0L && b > 0L)) Vector(x)
      else {
        val u = Vector.newBuilder[L]
        u += x
        var y = x
        while (ops.depth(y) > 0 && cnt(ops.sibling(y)) == 0L) { y = ops.parent(y); u += y }
        u.result()
      }
    }
    def arcOf(x: L, m: Int): BigInt = {
      val (a, b) = childCounts(x)
      if (m == 1) BigInt(math.abs(a - b)) << scaleExp
      else (BigInt(a + b) * ((BigInt(1) << m) - 1)) << (scaleExp - m + 1) // 2 c (1 - 2^-m), times n' 2^scaleExp
    }
    def key(x: L): BigInt = rule match {
      case LeastCount => { val (a, b) = childCounts(x); BigInt(a + b) }
      case LeastDifference => arcOf(x, unit(x).length)
    }
    // A min-queue on (key, heap code). A node becomes a cherry once and its key never changes, so each step's bottom
    // enters the queue exactly once; the other nodes of a chain become cherries only inside their step.
    val byKey: Ordering[(BigInt, L)] = Ordering.Tuple2(Ordering.BigInt, ops.heapOrder)
    val queue = mutable.PriorityQueue.empty[(BigInt, L)](byKey.reverse)
    internal.foreach(x => if (isCherry(x)) queue.enqueue((key(x), x)))
    val out = Vector.newBuilder[Step[L]]
    while (queue.nonEmpty) {
      val (_, x) = queue.dequeue()
      val u = unit(x)
      val (a, b) = childCounts(x)
      out += Step(u, a, b, arcOf(x, u.length))
      u.foreach(internal -= _)
      val top = u.last
      if (ops.depth(top) > 0) {
        val p = ops.parent(top)
        if (isCherry(p)) queue.enqueue((key(p), p))
      }
    }
    assert(internal.isEmpty, "Backtrack: every internal node is merged once, the root last")
    Path(out.result(), scaleExp)
  }

  /** The leaves of the state after t steps, with their training counts: each stored leaf goes to its shallowest
    * ancestor merged in the first t steps (itself if none). Leaves holding no point are not listed. */
  def stateLeaves[L](leaves: Seq[(L, Long)], path: Path[L], t: Int)(implicit ops: LabelOps[L]): Map[L, Long] = {
    val merged = mutable.HashSet.empty[L]
    path.steps.take(t).foreach(s => merged ++= s.nodes)
    val out = mutable.HashMap.empty[L, Long]
    for ((l, c) <- leaves) {
      var top = l
      var x = l
      while (ops.depth(x) > 0) { x = ops.parent(x); if (merged.contains(x)) top = x }
      out(top) = out.getOrElse(top, 0L) + c
    }
    out.toMap
  }
}
