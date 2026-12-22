/*
 * SPDX-License-Identifier: Apache-2.0
 * Copyright 2026 The SparkDensityTree Authors
 *
 * The pair screen (the L1MDE monograph, Sec. 2, 4 and 6), a DIAGNOSTIC arm. Per pair of axes (j, k), on the FITTING
 * points only (sec. 4, caution 2):
 * - the empirical copula C_n from ordinal ranks (ties broken by a seeded random key per axis), on the grid Z of the 4^m corners
 *   z = (a / 2^m, b / 2^m), a, b = 1..2^m: a point of rank R has cell c = ceil(R 2^m / n) - 1, so R / n <= a / 2^m iff
 *   c < a, and C_n(z) = N(a, b) / n with N the points whose two cells are below (a, b);
 * - the statistic S = max over Z of |C_n(z) - ab / 4^m|, exactly the integer |N(a, b) 4^m - a b n| over n 4^m, with its
 *   corner and sign (+: more mass in the lower orthant than independence);
 * - the explicit tube of sec. 2 : sup_Z |C_n - C| <= eps_Z + 2 eps_1 + 2 / n with probability >= 1 - delta,
 *   delta split three ways; the tube verdict S > eps (dependence certified with the tube's guarantee), void on ties;
 * - the rank-permutation p-value (: the tube is loose, ell:t1 needs n ~ 3e5): under independence axis k's cells
 *   are exchangeable given axis j's, so p = (1 + #{S_perm >= S}) / (R + 1) over R permutations of them is valid; its
 *   verdict per pair (unadjusted) and Holm's over all pairs (the review of S1);
 * - Spearman's rho from the same ranks.
 * Everything is exact integer arithmetic except eps, the p-value's fraction and rho. EBSelect's screen=true prints it.
 */
package l1mde.refined

object PairScreen {

  /** The ordinal ranks 1..n of one axis, equal values ordered by an independent seeded random key (review,
    *: one shared index order would make a block tied on both axes comonotone, a spurious dependence that voids
    * the permutation test under H0); give each axis its own seed. */
  def ranks(col: Array[Double], seed: Long): Array[Long] = {
    val rng = new java.util.SplittableRandom(seed)
    val key = Array.fill(col.length)(rng.nextLong())
    val order = col.indices.toArray.sortWith((i, j) => col(i) < col(j) || (col(i) == col(j) && key(i) < key(j)))
    val r = new Array[Long](col.length)
    var i = 0
    while (i < order.length) { r(order(i)) = i + 1L; i += 1 }
    r
  }

  /** The points of one axis whose value another point shares (-0.0 equals 0.0). */
  def tied(col: Array[Double]): Int = {
    val s = col.sorted
    s.indices.count(i => (i > 0 && s(i - 1) == s(i)) || (i + 1 < s.length && s(i + 1) == s(i)))
  }

  /** The cell of each rank on the 2^m grid: ceil(R 2^m / n) - 1, in 0..2^m - 1. */
  def cells(rk: Array[Long], m: Int): Array[Int] = {
    require(m >= 1 && m <= 15, s"PairScreen: 1 <= m <= 15, got $m")
    val n = rk.length.toLong
    rk.map(r => (((r << m) + n - 1) / n - 1).toInt)
  }

  /** S's numerator |N(a, b) 4^m - a b n| (over n 4^m), its corner (a, b) (the first in (a, b) order) and its sign. */
  final case class Sup(num: Long, a: Int, b: Int, sign: Int)

  def sup(cu: Array[Int], cv: Array[Int], m: Int): Sup = {
    require(cu.length == cv.length && cu.nonEmpty, "PairScreen: two cell arrays of one positive length")
    val g = 1 << m
    val cnt = new Array[Long](g * g)
    var i = 0
    while (i < cu.length) { cnt(cu(i) * g + cv(i)) += 1; i += 1 }
    // 2-D prefix sums in place: cnt(a' g + b') becomes N(a' + 1, b' + 1)
    for (a <- 0 until g; b <- 1 until g) cnt(a * g + b) += cnt(a * g + b - 1)
    for (a <- 1 until g; b <- 0 until g) cnt(a * g + b) += cnt((a - 1) * g + b)
    val n = cu.length.toLong
    val four = 1L << (2 * m)
    var best = Sup(-1L, 0, 0, 0)
    for (a <- 1 to g; b <- 1 to g) {
      val diff = cnt((a - 1) * g + b - 1) * four - a.toLong * b * n
      if (math.abs(diff) > best.num) best = Sup(math.abs(diff), a, b, java.lang.Long.signum(diff))
    }
    best
  }

  /** sec. 2's explicit tube at level delta , delta split three ways: (eps_Z, eps_1, eps_Z + 2 eps_1 + 2 / n),
    * eps_Z = sqrt(log(6 |Z| / delta) / (2 n)), |Z| = 4^m, and eps_1 = sqrt(log(6 / delta) / (2 n)) (Massart's 1-D DKW). */
  def tubeEps(n: Long, m: Int, delta: Double): (Double, Double, Double) = {
    require(n >= 1 && delta > 0 && delta < 1, s"PairScreen: n >= 1 and 0 < delta < 1, got $n, $delta")
    val l6 = math.log(6.0 / delta)
    val epsZ = math.sqrt((l6 + 2 * m * math.log(2.0)) / (2.0 * n))
    val eps1 = math.sqrt(l6 / (2.0 * n))
    (epsZ, eps1, epsZ + 2 * eps1 + 2.0 / n)
  }

  /** The rank-permutation test of S: R permutations of cv (Fisher-Yates, seeded), the count of S_perm >= S, the p-value
    * (1 + count) / (R + 1) and the permuted statistics' ceil((1 - alpha)(R + 1))-th smallest, as a numerator. */
  def permutation(cu: Array[Int], cv: Array[Int], m: Int, stat: Long, perms: Int, alpha: Double, seed: Long): (Int, Double, Long) = {
    require(perms >= 1 && alpha > 0 && alpha < 1, s"PairScreen: perms >= 1 and 0 < alpha < 1, got $perms, $alpha")
    val rng = new java.util.SplittableRandom(seed)
    val w = cv.clone()
    val got = Array.fill(perms) {
      var i = w.length - 1
      while (i > 0) { val j = rng.nextInt(i + 1); val t = w(i); w(i) = w(j); w(j) = t; i -= 1 }
      sup(cu, w, m).num
    }
    val ge = got.count(_ >= stat)
    val sorted = got.sorted
    val q = math.min(perms, math.max(1, math.ceil((1 - alpha) * (perms + 1)).toInt))
    (ge, (1.0 + ge) / (perms + 1), sorted(q - 1))
  }

  /** Spearman's rho, 1 - 6 sum (R_u - R_v)^2 / (n (n^2 - 1)). */
  def spearman(ru: Array[Long], rv: Array[Long]): Double = {
    val n = ru.length.toDouble
    var s = 0.0
    var i = 0
    while (i < ru.length) { val d = (ru(i) - rv(i)).toDouble; s += d * d; i += 1 }
    if (n < 2) 0.0 else 1 - 6 * s / (n * (n * n - 1))
  }

  /** One pair's screen. tubeDependent is void ("void: ties") when either axis has ties: the tube's strip argument needs
    * continuous margins. permUnadjusted is the verdict at alpha for this pair alone; permHolm is Holm's step-down over
    * every pair of the screen (review), "underpowered" when R + 1 < pairs / alpha, since then the
    * least p-value 1 / (R + 1) exceeds alpha / pairs and Holm can never reject. */
  final case class Result(j: Int, k: Int, n: Long, m: Int, stat: Double, sup: Sup, epsZ: Double, eps1: Double,
                          eps: Double, delta: Double, tiesJ: Int, tiesK: Int, tubeDependent: Boolean, perms: Int,
                          permGe: Int, pValue: Double, crit: Double, alpha: Double, permUnadjusted: Boolean,
                          permHolm: Any, spearman: Double, secs: Double) {
    def fields: Seq[(String, Any)] = Seq("pair" -> s"$j,$k", "nFit" -> n, "m" -> m, "stat" -> stat,
      "corner" -> s"${sup.a}/2^$m,${sup.b}/2^$m", "sign" -> sup.sign, "epsZ" -> epsZ, "eps1" -> eps1, "eps" -> eps,
      "delta" -> delta, "ties" -> s"$tiesJ/$tiesK",
      "tubeDependent" -> (if (tiesJ + tiesK > 0) "void: ties" else tubeDependent), "perms" -> perms,
      "permGe" -> permGe, "p" -> pValue, "crit" -> crit, "alpha" -> alpha, "permUnadjusted" -> permUnadjusted,
      "permHolm" -> permHolm, "spearman" -> spearman, "pairSecs" -> secs)
  }

  /** Every pair j < k of the points' axes: delta (the whole screen's level) is split over the d (d - 1) / 2 pairs by a
    * union bound; each axis's tie order and each pair's permutations from their own streams of seed. */
  def screen(points: Array[Array[Double]], m: Int, perms: Int, alpha: Double, delta: Double, seed: Long): Seq[Result] = {
    require(points.nonEmpty, "PairScreen: no points")
    val d = points.head.length
    val n = points.length.toLong
    val cols = Array.tabulate(d)(j => points.map(_(j)))
    val rk = Array.tabulate(d)(j => ranks(cols(j), EBTruths.mix64(seed ^ (0x71e5L + j))))
    val ties = cols.map(tied)
    val cl = rk.map(cells(_, m))
    val pairs = for (j <- 0 until d; k <- j + 1 until d) yield (j, k)
    val np = math.max(1, pairs.length)
    val dPair = delta / np
    val (epsZ, eps1, eps) = tubeEps(n, m, dPair)
    val den = n.toDouble * (1L << (2 * m)).toDouble
    val raw = pairs.map { case (j, k) =>
      val t0 = System.nanoTime
      val s = sup(cl(j), cl(k), m)
      val (ge, p, crit) = permutation(cl(j), cl(k), m, s.num, perms, alpha, EBTruths.mix64(seed ^ (j.toLong << 32 | k)))
      Result(j, k, n, m, s.num / den, s, epsZ, eps1, eps, dPair, ties(j), ties(k), s.num / den > eps, perms, ge, p,
        crit / den, alpha, p <= alpha, false, spearman(rk(j), rk(k)), (System.nanoTime - t0) / 1e9)
    }
    // Holm: the i-th smallest p (i from 0) rejects iff it and every smaller one is at most alpha / (pairs - i)
    val holm = new Array[Boolean](raw.length)
    var go = true
    for ((i, rank) <- raw.indices.sortBy(i => (raw(i).pValue, i)).zipWithIndex) {
      go = go && raw(i).pValue <= alpha / (np - rank)
      holm(i) = go
    }
    val underpowered = perms + 1 < np / alpha
    raw.zipWithIndex.map { case (r, i) =>
      r.copy(permHolm = if (underpowered) s"underpowered: R + 1 = ${perms + 1} < pairs / alpha = ${np / alpha}" else holm(i))
    }
  }
}
