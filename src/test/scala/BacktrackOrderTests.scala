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

import org.scalatest.{ FlatSpec, Matchers }

import co.wiklund.disthist._
import co.wiklund.disthist.Types._
import co.wiklund.disthist.HistogramUtilityFunctions._
import co.wiklund.disthist.NodeLabelFunctions._
import co.wiklund.disthist.MDEFunctions._

/**
 * A backtrack merges, at each step, the cherry of smallest priority and, among cherries of
 * equal priority, the leftmost one. Each step is then a function of the current histogram,
 * so backtrackNumSteps(k) gives the same histogram as k calls of backtrackNumSteps(1), and
 * the histograms spacedBacktrack returns lie on one backtrack path.
 */
class BacktrackOrderTests extends FlatSpec with Matchers {

  private val tn: Int => NodeLabel = NodeLabel(_)
  private val tree = WidestSplitTree(Rectangle(Vector(0.0), Vector(1.0)))

  private val byCount: PriorityFunction[Count] = (_, c, _) => c

  private def hist(labs: Vector[Int], counts: Vector[Long]): Histogram =
    Histogram(tree, counts.sum, LeafMap(Truncation(labs.map(tn)), counts))

  private def isRoot(h: Histogram): Boolean = h.counts.leaves == Vector(rootLabel)

  /* k single steps, stopping at the root (a single step from the root itself is not defined) */
  private def stepwise[H](h: Histogram, prio: PriorityFunction[H], k: Int)(implicit ord: Ordering[H]): Histogram = {
    var cur = h
    var i = 0
    while (i < k && !isRoot(cur)) {
      cur = cur.backtrackNumSteps(prio, 1)
      i += 1
    }
    cur
  }

  private def same(a: Histogram, b: Histogram): Unit = {
    a.counts.leaves shouldEqual b.counts.leaves
    a.counts.vals shouldEqual b.counts.vals
    a.totalCount shouldEqual b.totalCount
  }

  /* Three cherries of equal count (4, 5 and 6, each with count 2) and the leaf 7 */
  private val s = hist(Vector(8, 9, 10, 11, 12, 13, 7), Vector.fill(7)(1L))

  "backtrackNumSteps" should "merge the leftmost of three cherries of equal count first" in {
    s.backtrackNumSteps(byCount, 1).counts.leaves shouldEqual (Vector(4, 10, 11, 12, 13, 7) map tn)
    s.backtrackNumSteps(byCount, 2).counts.leaves shouldEqual (Vector(4, 5, 12, 13, 7) map tn)
  }

  it should "give the same histogram in k steps as in k single steps, with three cherries of equal count" in {
    for (k <- 1 to 7) {
      same(s.backtrackNumSteps(byCount, k), stepwise(s, byCount, k))
    }
  }

  /* A sparse histogram at depth 6 with many ties: about half the cells, counts 1 or 2 */
  private val sparse = {
    val labs = (64 until 128).filter(l => (l * 7) % 11 < 5).toVector
    hist(labs, labs.map(l => 1L + (l % 2)))
  }

  it should "give the same histogram in k steps as in k single steps on a sparse histogram with ties" in {
    val n = sparse.counts.leaves.length
    for (k <- 1 to 2 * n) {
      same(sparse.backtrackNumSteps(byCount, k), stepwise(sparse, byCount, k))
    }
  }

  it should "do so also for a priority that depends on the volume" in {
    val total = sparse.totalCount
    val prio: PriorityFunction[Double] = (_, c, v) => (1 - (1.0 * c) / total) * v
    val n = sparse.counts.leaves.length
    for (k <- 1 to 2 * n) {
      same(sparse.backtrackNumSteps(prio, k), stepwise(sparse, prio, k))
    }
  }

  "spacedBacktrack" should "return histograms on one backtrack path" in {
    val n = sparse.counts.leaves.length
    for (stepSize <- Vector(1, 2, 3, 5)) {
      val spaced = spacedBacktrack(sparse, 0, n - 1, stepSize)
      for (i <- 1 until spaced.length) {
        same(spaced(i), sparse.backtrackNumSteps(byCount, i * stepSize))
      }
    }
  }

  "backtrack" should "follow the same path as backtrackNumSteps" in {
    val path = sparse.backtrack(byCount).toVector
    for (k <- 1 until path.length) {
      same(path(k), sparse.backtrackNumSteps(byCount, k))
    }
  }
}
