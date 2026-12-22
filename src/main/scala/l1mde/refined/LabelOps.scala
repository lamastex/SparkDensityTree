/*
 * SPDX-License-Identifier: Apache-2.0
 * Copyright 2026 The SparkDensityTree Authors
 *
 * The label operations the merge walk reads (the harness).
 *
 * The walk of Lem-Merge reads labels through six operations only: the depth, the ancestor at a depth, the join, the two
 * children, the strict-ancestor test and the left-right order. Two representations carry them:
 *   label64  Label64, one Long, depth at most 62 (Lem-FixedWidth): the E1 runs.
 *   bigInt   the heap code as a BigInt, as the published NodeLabel and ExactLabel: any depth. The harness's unit-scale depth
 *            L_n + D'_n (Cor-CoarsenEvery) passes 62 under heavy tails: about 81 for a Cauchy cross at d = 2 and
 *            n = 1e8, about 277 at d = 10 and n = 1e7.
 * Both use the heap code (root 1, children 2v and 2v + 1), so a label of depth at most 62 is the same node in both, and
 * the walk returns the same nodes; MergeWalkSpec checks this.
 *
 * The order is the left end of a node's cell, compared at a common depth, then the depth: a total order on all labels,
 * and on an antichain the left-right order of Dfn-LeftRight. On labels of one depth it is the numeric order of the codes.
 */
package l1mde.refined

trait LabelOps[L] extends Serializable {
  def depth(l: L): Int

  /** The ancestor at depth `toDepth`, or l when toDepth >= depth(l). */
  def truncate(l: L, toDepth: Int): L

  /** The closest common ancestor. */
  def join(a: L, b: L): L

  def left(l: L): L
  def right(l: L): L

  /** a is a strict ancestor of b. */
  def isAncestorOf(a: L, b: L): Boolean

  /** By the left end of the cell, then by depth. */
  def order: Ordering[L]

  /** By heap code: the backtrack's tie order (T). */
  def heapOrder: Ordering[L]

  def parent(l: L): L = truncate(l, depth(l) - 1)
  def sibling(l: L): L = { val p = parent(l); if (left(p) == l) right(p) else left(p) }
}

object LabelOps {

  implicit val label64: LabelOps[Label64] = new LabelOps[Label64] {
    def depth(l: Label64): Int = l.depth
    def truncate(l: Label64, toDepth: Int): Label64 = l.truncate(toDepth)
    def join(a: Label64, b: Label64): Label64 = Label64.join(a, b)
    def left(l: Label64): Label64 = l.left
    def right(l: Label64): Label64 = l.right
    def isAncestorOf(a: Label64, b: Label64): Boolean = Label64.isAncestorOf(a, b)
    val order: Ordering[Label64] =
      Ordering.by((l: Label64) => (l.code << (Label64.MaxDepth - l.depth), l.depth))
    val heapOrder: Ordering[Label64] = Ordering.by((l: Label64) => l.code)
  }

  implicit val bigInt: LabelOps[BigInt] = new LabelOps[BigInt] {
    def depth(l: BigInt): Int = l.bitLength - 1
    def truncate(l: BigInt, toDepth: Int): BigInt = {
      val d = depth(l)
      if (toDepth >= d) l else l >> (d - toDepth)
    }
    def join(a: BigInt, b: BigInt): BigInt = {
      val d = math.min(depth(a), depth(b))
      val at = truncate(a, d)
      val bt = truncate(b, d)
      at >> (at ^ bt).bitLength
    }
    def left(l: BigInt): BigInt = l << 1
    def right(l: BigInt): BigInt = (l << 1) + 1
    def isAncestorOf(a: BigInt, b: BigInt): Boolean = depth(a) < depth(b) && truncate(b, depth(a)) == a
    val order: Ordering[BigInt] = new Ordering[BigInt] {
      def compare(a: BigInt, b: BigInt): Int = {
        val (da, db) = (depth(a), depth(b))
        val d = math.max(da, db)
        val c = (a << (d - da)).compare(b << (d - db))
        if (c != 0) c else Integer.compare(da, db)
      }
    }
    val heapOrder: Ordering[BigInt] = Ordering.BigInt
  }
}
