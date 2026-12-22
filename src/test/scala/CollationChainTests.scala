/**************************************************************************
 * Copyright 2026 Raazesh Sainudiin
 *
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at
 *
 * http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 **************************************************************************/

import scala.math.abs

import org.scalatest.{ FlatSpec, Matchers }

import co.wiklund.disthist._
import co.wiklund.disthist.Types._
import co.wiklund.disthist.HistogramUtilityFunctions._
import co.wiklund.disthist.NodeLabelFunctions._
import co.wiklund.disthist.LeafMapFunctions._
import co.wiklund.disthist.MDEFunctions._

/**
 * Nested collation along a backtrack chain with lone-child lifts.
 *
 * The chain {10, 3} -> {5, 3} -> {2, 3} -> {1} lifts the lone child 10 to 5 and 5 to 2.
 * Collated coarsest-first, the running collation of {1}, {2, 3} and {5, 3} is {4, 5, 3}
 * (three leaves) and the next, finer histogram {10, 3} has two. Comparing the two lists
 * index by index (4 with 10, then 5 with 3) finds no ancestor pair, so a guess of which
 * operand is finer made from the leaf counts is never corrected. The correct collation has
 * the leaves 4, 10, 11, 3 (the common refinement), and each key's density is copied down to
 * every cell below one of its leaves.
 */
class CollationChainTests extends FlatSpec with Matchers {

  private val tn: Int => NodeLabel = NodeLabel(_)
  private val tree = WidestSplitTree(Rectangle(Vector(0.0, 0.0), Vector(1.0, 1.0)))
  private val byCount: PriorityFunction[Count] = (_, c, _) => c
  private val tol = 1e-12

  private def hist(labs: Vector[Int], counts: Vector[Long]): Histogram =
    Histogram(tree, counts.sum, LeafMap(Truncation(labs.map(tn)), counts))

  private def isRoot(h: Histogram): Boolean = h.counts.leaves == Vector(rootLabel)

  /* The backtrack chain from h to the root, one merge at a time, finest first */
  private def chain(h: Histogram): Vector[Histogram] = {
    var out = Vector(h)
    while (!isRoot(out.last)) {
      out = out :+ out.last.backtrackNumSteps(byCount, 1)
    }
    out
  }

  /* The density of h on the cell u: that of h's leaf at or above u, or 0 if there is none */
  private def densityOn(h: Histogram, u: NodeLabel): Double =
    h.counts.toIterable.find { case (l, _) => l == u || isAncestorOf(l, u) } match {
      case Some((l, c)) => c / (h.totalCount * h.tree.volumeAt(l))
      case None => 0.0
    }

  /**
   * The collation of hists (key s"$j" for hists(j)) is checked against its definition:
   * the leaves are a left-to-right ordered antichain that refines every histogram (no leaf
   * lies strictly above a histogram leaf, and the leaves below each histogram leaf tile it),
   * and each key's density and volume on each leaf are those of its histogram.
   */
  private def checkCollation(hists: Vector[Histogram], crp: CollatedHistogram[String]): Unit = {
    val leaves = crp.densities.leaves
    for (i <- 1 until leaves.length) {
      assert(leftRightOrd.compare(leaves(i - 1), leaves(i)) < 0, s"leaves not in order at $i: $leaves")
      assert(!isAncestorOf(leaves(i - 1), leaves(i)), s"overlapping leaves ${leaves(i - 1)}, ${leaves(i)}")
    }
    for ((h, j) <- hists.zipWithIndex; l <- h.counts.leaves) {
      leaves.foreach(u => assert(!isAncestorOf(u, l), s"collated leaf $u lies above leaf $l of histogram $j"))
      val covered = leaves.filter(u => u == l || isAncestorOf(l, u)).map(tree.volumeAt(_)).sum
      assert(abs(covered - tree.volumeAt(l)) < tol, s"leaf $l of histogram $j is not tiled by the collated leaves")
    }
    for ((u, m) <- leaves.zip(crp.densities.vals); (h, j) <- hists.zipWithIndex) {
      val (dens, vol) = m(s"$j")
      assert(abs(dens - densityOn(h, u)) < tol, s"key $j on leaf $u: $dens, expected ${densityOn(h, u)}")
      assert(abs(vol - tree.volumeAt(u)) < tol, s"key $j on leaf $u: volume $vol")
    }
  }

  private val finest = hist(Vector(10, 3), Vector(4L, 6L))

  "backtrackNumSteps" should "lift the lone children in the example chain" in {
    chain(finest).map(_.counts.leaves.map(_.lab.toInt)) shouldEqual
      Vector(Vector(10, 3), Vector(5, 3), Vector(2, 3), Vector(1))
  }

  "mrpOperate (nested)" should "collate {4, 5, 3} with the finer {10, 3}, in both argument orders" in {
    val running = LeafMap(Truncation(Vector(4, 5, 3) map tn), Vector(1, 2, 3))
    val finer = LeafMap(Truncation(Vector(10, 3) map tn), Vector(10, 30))
    val op = (x: Int, y: Int) => x + y

    val r1 = mrpOperate(running, finer, op, 0, true)
    r1.leaves shouldEqual (Vector(4, 10, 11, 3) map tn)
    r1.vals shouldEqual Vector(1, 12, 2, 33)

    val r2 = mrpOperate(finer, running, op, 0, true)
    r2.leaves shouldEqual (Vector(4, 10, 11, 3) map tn)
    r2.vals shouldEqual Vector(1, 12, 2, 33)
  }

  "liesAtOrBelow" should "tell which of two nested truncations is the finer one" in {
    def t(labs: Int*) = Truncation(labs.toVector map tn)
    liesAtOrBelow(t(10, 3), t(4, 5, 3)) shouldEqual true
    liesAtOrBelow(t(4, 5, 3), t(10, 3)) shouldEqual false
    liesAtOrBelow(t(4, 5, 3), t(1)) shouldEqual true
    liesAtOrBelow(t(1), t(4, 5, 3)) shouldEqual false
    liesAtOrBelow(t(4, 5, 3), t(4, 5, 3)) shouldEqual true
    liesAtOrBelow(t(8, 3), t(4, 31)) shouldEqual false
    liesAtOrBelow(t(4, 31), t(8, 3)) shouldEqual false
  }

  "mrpOperate (nested)" should "fall back to the general union for operands that are not nested" in {
    val a = LeafMap(Truncation(Vector(8, 3) map tn), Vector(1, 2))
    val b = LeafMap(Truncation(Vector(4, 31) map tn), Vector(10, 20))
    val op = (x: Int, y: Int) => x + y
    mrpOperate(a, b, op, 0, true) shouldEqual mrpOperate(a, b, op, 0, false)
  }

  "spacedHistToCRP" should "collate the example chain coarsest-first into the common refinement" in {
    val coarsestFirst = chain(finest).reverse
    val crp = spacedHistToCRP(coarsestFirst)
    crp.densities.leaves shouldEqual (Vector(4, 10, 11, 3) map tn)
    checkCollation(coarsestFirst, crp)
  }

  it should "do so for the spaced chain {1}, {5, 3}, {10, 3}" in {
    val c = chain(finest)
    val spaced = Vector(c(3), c(1), c(0))
    val crp = spacedHistToCRP(spaced)
    crp.densities.leaves shouldEqual (Vector(4, 10, 11, 3) map tn)
    checkCollation(spaced, crp)
  }

  /* A sparse histogram at depth 7 (about half the cells), whose chain has many lone-child lifts */
  private val sparse = {
    val labs = (128 until 256).filter(l => (l * 13) % 17 < 7).toVector
    hist(labs, labs.map(l => 1L + (l % 3)))
  }

  it should "collate spaced backtrack chains of a sparse histogram, coarsest-first and finest-first" in {
    val c = chain(sparse)
    for (step <- Vector(1, 2, 3, 5, 8)) {
      val spaced = (0 until c.length by step).map(c(_)).toVector
      checkCollation(spaced.reverse, spacedHistToCRP(spaced.reverse))
      checkCollation(spaced, spacedHistToCRP(spaced))
    }
  }

  it should "give the same collation as mdeStep's own backtrack" in {
    val n = sparse.counts.leaves.length
    for (stepSize <- Vector(1, 4, 9)) {
      val spaced = spacedBacktrack(sparse, 0, n - 1, stepSize).reverse
      checkCollation(spaced, spacedHistToCRP(spaced))
    }
  }
}
