/*
 * SPDX-License-Identifier: Apache-2.0
 * Copyright 2026 The SparkDensityTree Authors
 *
 * The Label64 forms of the backtrack path and the gap search, for the E1 apps (E1Merge, E1Scores), T4PathStudy and
 * their specs . Overlaid at
 * src/main/scala/l1mde/refined/E1Compat.scala. Each delegates to the generic Backtrack.steps, Selection.search and
 * Selection.LabelLocator on P, and returns what the E1 runs recorded: the same merges, arcs, scores and theta_hat. Kept
 * apart from Backtrack and Selection so the harness apps need not carry them under its overlay cap.
 */
package l1mde.refined

import scala.collection.mutable

object BacktrackL64 {

  /** One backtrack step: the cherry `node` is merged; its children held `left` and `right` training points. */
  final case class Merge(node: Label64, left: Long, right: Long) {
    def count: Long = left + right
    /** n' times the L1 distance between the states before and after the step (Lem-Arc (i)). */
    def diff: Long = math.abs(left - right)
  }

  /** The internal nodes of s*: the strict ancestors of the stored leaves, as heap codes. */
  def internalCodes(leaves: Seq[(Label64, Long)]): Set[Long] = {
    val out = mutable.HashSet.empty[Long]
    for ((l, _) <- leaves) {
      var x = l.code >>> 1
      while (x >= 1L && out.add(x)) x >>>= 1
    }
    out.toSet
  }

  /** The count of every node at or above a stored leaf: the sum of the stored counts below it. */
  def nodeCounts(leaves: Seq[(Label64, Long)]): Map[Long, Long] = {
    val out = mutable.HashMap.empty[Long, Long]
    for ((l, c) <- leaves) {
      var x = l.code
      while (x >= 1L) { out(x) = out.getOrElse(x, 0L) + c; x >>>= 1 }
    }
    out.toMap
  }

  /** The backtrack path P from s* to the root, as the sequence of merges: the state after t merges is s* with the first
    * t merged nodes made leaves. Its length is the number of internal nodes of s*. */
  def path(leaves: Seq[(Label64, Long)], rule: Backtrack.Rule): Vector[Merge] =
    Backtrack.steps(leaves, rule, chainsAtomic = false).steps.map(s => Merge(s.node, s.left, s.right))

  /** The cumulative arc lengths times n': arcs(t) = sum over the first t merges of |a - b| (Lem-Arc (ii)). */
  def arcs(merges: Vector[Merge]): Vector[Long] = merges.scanLeft(0L)(_ + _.diff)
}

object SelectionL64 {

  /** Selection.LabelLocator on Label64. */
  final class Locator(stored: Seq[Label64]) extends Serializable {
    private val g = new Selection.LabelLocator(stored)
    def locate(x: Label64): Label64 = g.locate(x)
  }

  /** The leaves of s* as a paving: the stored leaves and the empty children of its internal nodes. */
  def completion(stored: Seq[(Label64, Long)]): Vector[Label64] = Selection.completionOf(stored)

  final case class GapResult(
    pathLength: Int, arcs: Vector[Long], dbar: Double, denom: BigInt,
    rounds: Int, scored: Vector[Selection.Scored], u: Vector[Int],
    finalExact: Vector[(Int, BigInt)], finalFloat: Vector[(Int, Double)],
    thetaHat: Int, floatWinner: Int, epsFp: Double, settled: Boolean)

  /**
   * The gap search on P. stored = the stored leaves of s* with training counts; kappa = validation counts per completion
   * leaf by heap code (missing = 0); nPrime = training points; phin = all validation points, those outside the box
   * included; d = the run's depth D. States are indexed by t = 0 .. H, the number of merges along P.
   */
  def gapSearch(stored: Seq[(Label64, Long)], kappa: Map[Long, Long], nPrime: Long, phin: Long, d: Int,
                rule: Backtrack.Rule, k: Int, xi: Double, eps0: Double, dbar: Double): GapResult = {
    require((64 - java.lang.Long.numberOfLeadingZeros(nPrime)) + d <= 62,
      s"Selection: n' 2^D must fit a Long (n' = $nPrime, D = $d); the exact scores need the BigInt path")
    val s = Selection.search(stored, kappa.map { case (c, v) => (Label64(c), v) }, nPrime, phin, d, rule, k, xi, eps0,
      dbar, chainsAtomic = false)
    GapResult(s.pathLength, s.path.arcs.map(_.toLong), s.dbar, s.denom, s.rounds, s.scored, s.u, s.finalExact,
      s.finalFloat, s.thetaHat, s.floatWinner, s.epsFp, s.settled)
  }
}
