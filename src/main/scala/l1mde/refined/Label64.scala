/*
 * SPDX-License-Identifier: Apache-2.0
 * Copyright 2026 The SparkDensityTree Authors
 *
 * B1 of the refined SparkDensityTree : fixed-width node labels.
 * An overlay on SparkDensityTree c0a1837 (package co.wiklund.disthist), whose published sources stay byte-identical.
 *
 * A label is the heap code of a node of the infinite binary tree: the root is 1, the left child of v is 2v, the right
 * child 2v+1, so the depth of v is floor(log2 v) and the bits below the leading one are the path (0 = left, 1 = right),
 * exactly as the published NodeLabel(lab: BigInt). Here the code lives in one Long, so a label of depth at most 62 is
 * one machine word and every operation below is a shift, a mask or a comparison on it. The monograph's Lem-FixedWidth
 * states that every listed operation on such words equals the unbounded one and that no intermediate value reaches
 * 2^63; the test Label64Spec checks this against NodeLabel on seeded random labels (the [SIM] of Lem-FixedWidth).
 * Depths 63 to 126 take the two-word label of Lem-FixedWidth (B1b, to come); this class refuses them.
 *
 * Every method mirrors the NodeLabel or NodeLabelFunctions method of the same name at c0a1837, including its
 * conventions: isStrictLeftOf compares the two labels truncated to each other's depth, so an ancestor and its
 * descendant are neither strictly left nor strictly right of each other.
 */
package l1mde.refined

import co.wiklund.disthist.NodeLabel

final case class Label64(code: Long) extends Ordered[Label64] {
  require(code >= 1L, s"Label64: a heap code is at least 1 (the root), got $code")

  /** floor(log2 code): the number of turns from the root. */
  def depth: Int = 63 - java.lang.Long.numberOfLeadingZeros(code)

  def left: Label64 = { require(depth < Label64.MaxDepth, s"Label64: no child below depth ${Label64.MaxDepth}"); Label64(code << 1) }
  def right: Label64 = { require(depth < Label64.MaxDepth, s"Label64: no child below depth ${Label64.MaxDepth}"); Label64((code << 1) | 1L) }
  def isRight: Boolean = (code & 1L) == 1L
  def isLeft: Boolean = !isRight

  /** The ancestor `level` steps up; level must not exceed the depth (NodeLabel does not check; this class does). */
  def ancestor(level: Int): Label64 = {
    require(level >= 0 && level <= depth, s"Label64: ancestor($level) of a node of depth $depth")
    Label64(code >>> level)
  }
  def parent: Label64 = ancestor(1)
  def sibling: Label64 = { require(depth >= 1, "Label64: the root has no sibling"); Label64(code ^ 1L) }

  /** The ancestor at depth `toDepth`, or this label when toDepth >= depth (NodeLabel.truncate). */
  def truncate(toDepth: Int): Label64 = if (toDepth >= depth) this else Label64(code >>> (depth - toDepth))

  def toNodeLabel: NodeLabel = NodeLabel(BigInt(code))

  /** The left-right order of the monograph's Dfn-LeftRight, as leftRightOrd at c0a1837: equal, or left of, or right of.
    * As there, it is a total order only on an antichain (IasCert.L1MDE.Labels leftRight_total_on_antichain); an ancestor
    * and its descendant compare +1 both ways (leftRight_not_antisymmetric), so sort only antichains with it. */
  def compare(that: Label64): Int =
    if (this == that) 0 else if (Label64.isLeftOf(this, that)) -1 else 1
}

object Label64 {
  /** The deepest label one Long holds: code < 2^63. */
  val MaxDepth: Int = 62
  val root: Label64 = Label64(1L)

  def fromNodeLabel(l: NodeLabel): Label64 = {
    require(l.lab >= 1 && l.lab.bitLength <= 63, s"Label64: depth ${l.lab.bitLength - 1} exceeds $MaxDepth")
    Label64(l.lab.toLong)
  }

  private def bitLength(x: Long): Int = 64 - java.lang.Long.numberOfLeadingZeros(x)

  /** Closest common ancestor (NodeLabelFunctions.join): truncate both to the shallower depth, then drop the differing bits. */
  def join(a: Label64, b: Label64): Label64 = {
    val d = math.min(a.depth, b.depth)
    val at = a.truncate(d)
    val bt = b.truncate(d)
    Label64(at.code >>> bitLength(at.code ^ bt.code))
  }

  /** Strict ancestor (NodeLabelFunctions.isAncestorOf). */
  def isAncestorOf(a: Label64, b: Label64): Boolean = a.code < b.code && b.truncate(a.depth) == a
  def isDescendantOf(a: Label64, b: Label64): Boolean = isAncestorOf(b, a)

  def isStrictLeftOf(a: Label64, b: Label64): Boolean = a.truncate(b.depth).code < b.truncate(a.depth).code
  def isLeftOf(a: Label64, b: Label64): Boolean = a == b || isStrictLeftOf(a, b)
  def isRightOf(a: Label64, b: Label64): Boolean = !isStrictLeftOf(a, b)
  def isStrictRightOf(a: Label64, b: Label64): Boolean = !isLeftOf(b, a)

  def inLeftSubtreeOf(a: Label64, b: Label64): Boolean = a == b.left || isAncestorOf(b.left, a)
  def inRightSubtreeOf(a: Label64, b: Label64): Boolean = a == b.right || isAncestorOf(b.right, a)

  /** The label of `node` with the ancestor `root` taken as the root (NodeLabelFunctions.rootAtNode). */
  def rootAtNode(root: Label64, node: Label64): Label64 = {
    val k = node.depth - root.depth
    require(k >= 0 && node.truncate(root.depth) == root, "Label64: rootAtNode needs root to be an ancestor of node, or node")
    Label64((node.code - (root.code << k)) | (1L << k))
  }

  /** The label of `node` grafted below `root` (NodeLabelFunctions.descendantFromRoot), refused beyond MaxDepth. */
  def descendantFromRoot(root: Label64, node: Label64): Label64 = {
    require(root.depth + node.depth <= MaxDepth, s"Label64: grafting gives depth ${root.depth + node.depth} > $MaxDepth")
    Label64((root.code << node.depth) + (node.code & ~(1L << node.depth)))
  }

  /** The left-right order as an Ordering, for sorts and range partitioning. */
  val leftRightOrd: Ordering[Label64] = new Ordering[Label64] { def compare(a: Label64, b: Label64): Int = a.compare(b) }
}
