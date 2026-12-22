/*
 * SPDX-License-Identifier: Apache-2.0
 * Copyright 2026 The SparkDensityTree Authors
 *
 * The L1 error of the harness (the L1MDE monograph
 * sec. 5). A histogram is its leaves on the paving of an exact root box (ExactLabel), by heap code at any depth, with
 * heights; a point is located by one exact label at the deepest leaf depth and its ancestor at each leaf depth, so
 * leaves past depth 62 and pi*'s over-full atoms (Lem-MergeNoG) need nothing special. The error is int |f - f_n|, by
 * Monte Carlo from f's sampler with its standard error, or exactly against the uniform truth.
 */
package l1mde.refined

/** A histogram on a paving of an exact root box (the regular one, ExactRootBox, or a split rule's, RuleTree): its leaves
  * by heap code, each with its height. The leaves are an antichain; they need not cover the box (a missing cell has
  * height 0). A cell of depth h has volume vol(box) 2^-h under any rule. */
final class LeafHistogram(val root: Paving, val heights: Map[BigInt, Double]) extends Serializable {
  require(heights.forall { case (lab, h) => lab >= 1 && h >= 0 && !h.isNaN && !h.isInfinite },
    "LeafHistogram: heap codes are at least 1 and heights finite and at least 0")

  /** The depths that hold leaves, shallowest first. */
  val depths: Array[Int] = heights.keys.map(_.bitLength - 1).toArray.distinct.sorted
  val maxDepth: Int = if (depths.isEmpty) 0 else depths.last
  private val log2RootVolume: Int = root.box.sideExp.sum
  /** label(_, maxDepth) with its per-depth work done once, for every point heightAt locates. */
  private val labeller: PavingLabeller = root.labeller(maxDepth)

  /** log2 of the volume of a cell at this depth: the cells of one depth share their volume. */
  def log2CellVolume(depth: Int): Int = log2RootVolume - depth

  /** The height of the leaf that holds x, and 0 outside the root box or outside every leaf. */
  def heightAt(x: Array[Double]): Double =
    if (heights.isEmpty) 0.0
    else labeller(x) match {
      case None => 0.0
      case Some(lab) =>
        var i = 0
        var h = 0.0
        var found = false
        while (!found && i < depths.length) {
          heights.get(lab >> (maxDepth - depths(i))) match {
            case Some(v) =>
              h = v
              found = true
            case None =>
          }
          i += 1
        }
        h
    }

  /** The integral of the histogram. */
  def mass: Double =
    heights.iterator.map { case (lab, h) => java.lang.Math.scalb(h, log2CellVolume(lab.bitLength - 1)) }.sum

  /** No leaf is a strict ancestor of another. */
  def isAntichain: Boolean = heights.keys.forall { lab =>
    val dl = lab.bitLength - 1
    depths.forall(dd => dd >= dl || !heights.contains(lab >> (dl - dd)))
  }
}

object LeafHistogram {
  /** The histogram of a count table over an antichain of cells: the height of a cell is count / (n vol(cell)). */
  def fromCounts(root: Paving, counts: Map[BigInt, Long], n: Long): LeafHistogram = {
    require(n >= 1 && counts.values.forall(_ >= 0), "fromCounts: n is at least 1 and the counts at least 0")
    val log2Root = root.box.sideExp.sum
    new LeafHistogram(root, counts.map { case (lab, c) =>
      lab -> java.lang.Math.scalb(c.toDouble / n, (lab.bitLength - 1) - log2Root)
    })
  }
}

/** The cells of a paving of an exact root box. */
object Cells {
  /** The cell of a heap code, one [low, high) per axis, in double precision, from the exact box of subBox (which reads
    * the rule): exact while the corner and the cell width fit together in 53 bits on each axis. */
  def bounds(root: Paving, lab: BigInt): Array[(Double, Double)] = {
    require(lab >= 1, "Cells: a heap code is at least 1")
    val b = root.subBox(lab).box
    Array.tabulate(root.dim) { j =>
      val low = java.lang.Math.scalb(b.q(j).toDouble, b.cornerExp(j))
      (low, low + java.lang.Math.scalb(1.0, b.sideExp(j)))
    }
  }

  def volume(b: Array[(Double, Double)]): Double = b.map { case (lo, hi) => hi - lo }.product
}

/** An L1 error with its Monte Carlo standard error (0, with 0 draws, for an exact value). */
final case class L1Estimate(value: Double, stdErr: Double, draws: Long)

object L1Evaluator {
  /** int |f - f_n| by Monte Carlo from f, through Scheffe's identity: with rho = f_n(Y) / f(Y) for Y drawn from f and
    * m_n the mass of f_n,
    *   int |f - f_n| = 1 + m_n - 2 int min(f, f_n) = E_f [1 + m_n - 2 min(1, rho)],
    * exact for every truth (int f = 1), the cells outside its support included. Each draw's term lies in
    * [m_n - 1, m_n + 1], so its variance is finite and the standard error valid under any tail; the plain average of
    * |1 - rho| is not (rho is unbounded where f_n > 0 and f is small, and its variance can be infinite). min(1, rho) is
    * taken through logarithms and never formed above 1, so neither a far draw where f underflows nor a ratio past the
    * double range matters, and a draw at an explosion point (f = +infinity) gives min(1, rho) = 0. */
  def monteCarlo(f: TestDensity, fn: LeafHistogram, draws: Int, rng: Rng): L1Estimate = {
    require(draws >= 2 && f.dim == fn.root.dim, "monteCarlo: at least two draws, and f and f_n on one R^d")
    val massN = fn.mass
    var mean = 0.0
    var m2 = 0.0
    var i = 0
    while (i < draws) {
      val y = f.draw(rng)
      val h = fn.heightAt(y)
      val t = term(f.logDensity(y), if (h == 0.0) Double.NegativeInfinity else math.log(h), massN)
      i += 1
      val delta = t - mean
      mean += delta / i
      m2 += delta * (t - mean)
    }
    L1Estimate(mean, math.sqrt(m2 / (draws - 1) / draws), draws)
  }

  /** One draw's term 1 + m_n - 2 min(1, f_n(Y) / f(Y)) from log f(Y) and log f_n(Y) (-infinity where f_n is 0), for any
    * f_n, a histogram or its image under a change of variables (the harness's transform arm), and for draws spread over
    * executors. */
  def term(logF: Double, logHeight: Double, massN: Double): Double = {
    require(logF > Double.NegativeInfinity && !logF.isNaN,
      "monteCarlo: a draw where f is 0: the sampler and the closed form disagree")
    val minRho =
      if (logHeight == Double.NegativeInfinity) 0.0
      else { val lr = logHeight - logF; if (lr >= 0) 1.0 else math.exp(lr) }
    1 + massN - 2 * minRho
  }

  /** int |f - f_n| for the uniform truth f on prod_j [lo_j, hi_j), exactly up to double rounding: each leaf pays
    * |h - 1/V| on its part inside the box and h outside it, and the box pays 1/V where no leaf covers it. */
  def exactAgainstUniform(u: UniformBox, fn: LeafHistogram): L1Estimate = {
    require(u.dim == fn.root.dim, "exactAgainstUniform: f and f_n on one R^d")
    val inv = 1 / u.volume
    var total = 0.0
    var covered = 0.0
    fn.heights.foreach { case (lab, h) =>
      val b = Cells.bounds(fn.root, lab)
      val overlap = b.indices.map(j => math.max(0.0, math.min(u.hi(j), b(j)._2) - math.max(u.lo(j), b(j)._1))).product
      total += overlap * math.abs(h - inv) + (Cells.volume(b) - overlap) * h
      covered += overlap
    }
    L1Estimate(total + (u.volume - covered) * inv, 0.0, 0)
  }
}
