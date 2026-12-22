/*
 * SPDX-License-Identifier: Apache-2.0
 * Copyright 2026 The SparkDensityTree Authors
 *
 * U1 of the refined SparkDensityTree : Label64 against the
 * published NodeLabel (BigInt) of c0a1837, on seeded random labels to depth 62. Overlaid at
 * src/test/scala/l1mde/refined/Label64Spec.scala; run with ias.spark submit --build-only --sbt "testOnly l1mde.refined.*".
 * It is the Scala form of the monograph's [SIM] for Lem-FixedWidth: every listed operation on one 64-bit word equals the
 * unbounded value, and no code reaches 2^63.
 */
package l1mde.refined

import org.scalatest.FunSuite
import scala.util.Random
import co.wiklund.disthist.{ NodeLabel, NodeLabelFunctions, leftRightOrd }

class Label64Spec extends FunSuite {

  private val Seed = 20261111L
  private val Pairs = 20000

  /** A uniform depth in [0, maxDepth], then uniform path bits below the leading one. */
  private def randomLabel(r: Random, maxDepth: Int = Label64.MaxDepth): Label64 = {
    val d = r.nextInt(maxDepth + 1)
    val bits = if (d == 0) 0L else r.nextLong() >>> (64 - d)
    Label64((1L << d) | bits)
  }

  /** A pair that shares a random prefix, so joins, ancestors and left-right ties are exercised, not only the root. */
  private def relatedPair(r: Random): (Label64, Label64) = {
    val a = randomLabel(r)
    val prefix = a.truncate(r.nextInt(a.depth + 1))
    val tail = randomLabel(r, Label64.MaxDepth - prefix.depth)
    (a, Label64.descendantFromRoot(prefix, tail))
  }

  private def pairs: Iterator[(Label64, Label64)] = {
    val r = new Random(Seed)
    Iterator.fill(Pairs)(if (r.nextBoolean()) (randomLabel(r), randomLabel(r)) else relatedPair(r))
  }

  test("the code round-trips through NodeLabel and the depth agrees") {
    for ((a, b) <- pairs; x <- Seq(a, b)) {
      val n = x.toNodeLabel
      assert(Label64.fromNodeLabel(n) == x)
      assert(x.depth == n.depth)
      assert(x.code > 0L)
    }
  }

  test("children, parent, sibling, ancestor and truncate agree with NodeLabel") {
    val r = new Random(Seed + 1)
    for ((a, _) <- pairs) {
      val n = a.toNodeLabel
      if (a.depth < Label64.MaxDepth) {
        assert(a.left.toNodeLabel == n.left)
        assert(a.right.toNodeLabel == n.right)
        assert(a.left.isLeft && a.right.isRight)
      } else {
        intercept[IllegalArgumentException](a.left)
        intercept[IllegalArgumentException](a.right)
      }
      if (a.depth >= 1) {
        assert(a.parent.toNodeLabel == n.parent)
        assert(a.sibling.toNodeLabel == n.sibling)
      }
      val level = r.nextInt(a.depth + 1)
      assert(a.ancestor(level).toNodeLabel == n.ancestor(level))
      val to = r.nextInt(Label64.MaxDepth + 1)
      assert(a.truncate(to).toNodeLabel == n.truncate(to))
    }
  }

  test("join, ancestry and the left-right predicates agree with NodeLabelFunctions") {
    for ((a, b) <- pairs) {
      val (na, nb) = (a.toNodeLabel, b.toNodeLabel)
      assert(Label64.join(a, b).toNodeLabel == NodeLabelFunctions.join(na, nb))
      assert(Label64.isAncestorOf(a, b) == NodeLabelFunctions.isAncestorOf(na, nb))
      assert(Label64.isDescendantOf(a, b) == NodeLabelFunctions.isDescendantOf(na, nb))
      assert(Label64.isStrictLeftOf(a, b) == NodeLabelFunctions.isStrictLeftOf(na, nb))
      assert(Label64.isLeftOf(a, b) == NodeLabelFunctions.isLeftOf(na, nb))
      assert(Label64.isRightOf(a, b) == NodeLabelFunctions.isRightOf(na, nb))
      assert(Label64.isStrictRightOf(a, b) == NodeLabelFunctions.isStrictRightOf(na, nb))
      assert(math.signum(a.compare(b)) == math.signum(leftRightOrd.compare(na, nb)))
      if (b.depth < Label64.MaxDepth) {
        assert(Label64.inLeftSubtreeOf(a, b) == NodeLabelFunctions.inLeftSubtreeOf(na, nb))
        assert(Label64.inRightSubtreeOf(a, b) == NodeLabelFunctions.inRightSubtreeOf(na, nb))
      }
    }
  }

  test("rootAtNode and descendantFromRoot agree with NodeLabelFunctions and invert each other") {
    val r = new Random(Seed + 2)
    for ((a, _) <- pairs) {
      val root = a.truncate(r.nextInt(a.depth + 1))
      val rel = Label64.rootAtNode(root, a)
      assert(rel.toNodeLabel == NodeLabelFunctions.rootAtNode(root.toNodeLabel, a.toNodeLabel))
      assert(Label64.descendantFromRoot(root, rel) == a)
      assert(Label64.descendantFromRoot(root, rel).toNodeLabel ==
        NodeLabelFunctions.descendantFromRoot(root.toNodeLabel, rel.toNodeLabel))
    }
  }

  test("the left-right order sorts an antichain as the published order does") {
    val r = new Random(Seed + 3)
    for (_ <- 1 to 200) {
      // an antichain: distinct labels at one random depth
      val d = 1 + r.nextInt(Label64.MaxDepth)
      val xs = Seq.fill(50)(randomLabel(r, d)).map(_.truncate(d)).filter(_.depth == d).distinct
      val ours = xs.sorted(Label64.leftRightOrd).map(_.toNodeLabel)
      val theirs = xs.map(_.toNodeLabel).sorted(leftRightOrd)
      assert(ours == theirs)
    }
  }

  test("depth 63 is refused, so no code reaches 2^63") {
    val deepest = Label64(Long.MaxValue) // all 63 low bits set: depth 62
    assert(deepest.depth == Label64.MaxDepth)
    intercept[IllegalArgumentException](deepest.left)
    intercept[IllegalArgumentException](Label64.fromNodeLabel(NodeLabel(BigInt(1) << 63)))
    intercept[IllegalArgumentException](Label64(0L))
  }
}
