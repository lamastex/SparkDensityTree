/*
 * SPDX-License-Identifier: Apache-2.0
 * Copyright 2026 The SparkDensityTree Authors
 *
 * Phase 4 of the refined SparkDensityTree : the selection, B8's
 * split, B5's gap search, B7's exact scores.
 *   isValidation  B8: a SplitMix64 hash of (seed, point id) against phi thousandths (Dfn-Exec (X1)).
 *   locate        Thm-DSSC (iv): a depth-D label's leaf of s* by binary search; in no stored leaf, the label cut to
 *                 1 + its deeper join with the two neighbours (an empty child).
 *   search        A.10 on P or P_c: k states spaced by arc length, then each round the midpoint state of each unsettled
 *                 gap (targets exact in integers); settled when arc_J / 2 <= max(xi low_J, eps0), low_J = Delta_u +
 *                 Delta_u' - 2 Dbar - arc_J / 2 (Thm-Certified); theta_hat the first MDE over U, Yatracos class of U.
 *                 The settling test decides U, so it is EXACT (the Scala standard's C6, C7b): in BigInt on the
 *                 exact Deltas, the exact arc, Dbar' (dbarFor: an outward dyadic upper bound of Dbar) and the exact values
 *                 of xi and eps0. Only `fast` keeps the float test (a CLOSE-column mode, never used to make a vector).
 *   exact scores  B7: n' 2^D times f_tau's mass on a completion leaf is an exact integer; Delta with BigInt numerators,
 *                 the float Delta beside it; eps_fp their largest gap.
 *   fast          (the team, 2026-12-02 ~21:25 CET; Cor-Transfer) float rounds; the final float over U, then exact for the
 *                 states within 2 epsB of its minimum, which hold the exact minimiser: |U|^2 nc |cand|, not |U|^3 nc.
 *   floor         (UG; ARP note sec. 3d) the path of f_e = (1 - e) f_t + e u, u uniform on the root box, e = p / 2^k:
 *                 the same partitions, every key (q - p) c 2^|L| + p n' over q = 2^k, the arcs times 1 - e; Floor.Zero
 *                 leaves every number as it was.
 * One kappa* pass serves every round (Thm-DSSC (iv), Rmk-RoundRecords (a)). Label64 forms for E1: E1Compat.scala.
 */
package l1mde.refined

import scala.collection.mutable
import MergeWalk.contains

object Selection {

  // ---- B8: the split ----

  def mix64(z0: Long): Long = {
    var z = z0 + 0x9E3779B97F4A7C15L
    z = (z ^ (z >>> 30)) * 0xBF58476D1CE4E5B9L
    z = (z ^ (z >>> 27)) * 0x94D049BB133111EBL
    z ^ (z >>> 31)
  }

  /** True for a validation point: the hash of (seed, id) falls below phi thousandths. */
  def isValidation(seed: Long, id: Long, phiPermille: Int): Boolean =
    java.lang.Long.remainderUnsigned(mix64(seed ^ mix64(id)), 1000L) < phiPermille

  // ---- point location in s* ----

  /** The leaf of s* (as a paving) holding a label at least as deep as every stored leaf: the last stored leaf at or
    * before it in left-right order if it holds the label; else the label truncated to m + 1, m the deeper of its joins
    * with the two neighbouring stored leaves. Its Label64 form is SelectionL64.Locator (E1Compat.scala). */
  final class LabelLocator[L](stored: Seq[L])(implicit ops: LabelOps[L]) extends Serializable {
    private val leaves: Vector[L] = stored.sorted(ops.order).toVector
    require(leaves.nonEmpty, "Selection: s* has no stored leaf")

    def locate(x: L): L = {
      var lo = 0
      var hi = leaves.length
      while (lo < hi) { val mid = (lo + hi) >>> 1; if (ops.order.lteq(leaves(mid), x)) lo = mid + 1 else hi = mid }
      val i = lo - 1
      if (i >= 0 && contains(leaves(i), x)) leaves(i)
      else {
        val left = if (i >= 0) ops.depth(ops.join(x, leaves(i))) else -1
        val right = if (i + 1 < leaves.length) ops.depth(ops.join(x, leaves(i + 1))) else -1
        ops.truncate(x, math.max(left, right) + 1)
      }
    }
  }

  /** The leaves of s* as a paving: the stored leaves and the empty children of its internal nodes. */
  def completionOf[L](stored: Seq[(L, Long)])(implicit ops: LabelOps[L]): Vector[L] = {
    val internal = Backtrack.internalNodes(stored)
    val storedSet = stored.map(_._1).toSet
    val empty = internal.toVector.flatMap(x => Seq(ops.left(x), ops.right(x)))
      .filter(c => !internal.contains(c) && !storedSet.contains(c))
    (stored.map(_._1).toVector ++ empty).sorted(ops.order)
  }

  // ---- the gap search ----

  /** The floor e = p / 2^exp in [0, 1) of f_e = (1 - e) f + e u, u uniform on the root box (ARP note sec. 3d). */
  final case class Floor(p: Long, exp: Int) {
    require(exp >= 0 && exp <= 62 && p >= 0 && p < (1L << exp), s"Selection: a floor is p / 2^exp in [0, 1), got $p / 2^$exp")
    def e: Double = p.toDouble / (1L << exp).toDouble
    /** 1 - e, exactly (both are integers over 2^exp). */
    def oneMinus: Double = ((1L << exp) - p).toDouble / (1L << exp).toDouble
  }

  object Floor {
    val Zero: Floor = Floor(0L, 0)
    /** e = 2^-k. */
    def pow2(k: Int): Floor = Floor(1L, k)
  }

  final case class Scored(state: Int, round: Int, exactNum: BigInt, asDouble: Double, floatDelta: Double)

  /** search's result: the path it ran on (P or P_c), with the rounds, the scored states and theta_hat; arcFactor is
    * 1 - e on a floored path. */
  final case class SearchResult[L](
    path: Backtrack.Path[L], dbar: Double, denom: BigInt,
    rounds: Int, scored: Vector[Scored], u: Vector[Int],
    finalExact: Vector[(Int, BigInt)], finalFloat: Vector[(Int, Double)],
    thetaHat: Int, floatWinner: Int, epsFp: Double, settled: Boolean, arcFactor: Double = 1.0) {
    def pathLength: Int = path.steps.length
    /** The arc length of the whole path, in L1 units. */
    def totalArc(nPrime: Long): Double =
      arcFactor * path.arcs.last.toDouble / (nPrime.toDouble * math.pow(2.0, path.scaleExp))
  }

  /** The gap search for any label type, on P (chainsAtomic false) or P_c (true). stored = the stored leaves of s* with
    * training counts; kappa = validation counts per completion leaf (missing = 0); nPrime = training points; phin = all
    * validation points, those outside the box included; d = the run's depth D, at least every completion leaf's.
    * States are indexed by t = 0 .. H, the number of steps along the path. Its Label64 form on P is
    * SelectionL64.gapSearch (E1Compat.scala). */
  def search[L](stored: Seq[(L, Long)], kappa: Map[L, Long], nPrime: Long, phin: Long, d: Int,
                rule: Backtrack.Rule, k: Int, xi: Double, eps0: Double, dbar: Double, chainsAtomic: Boolean,
                fast: Boolean = false, floor: Floor = Floor.Zero)(implicit ops: LabelOps[L]): SearchResult[L] = {
    require(k >= 2 && phin >= 1L && nPrime >= 1L)
    val path = Backtrack.steps(stored, rule, chainsAtomic)
    val h = path.steps.length
    val arcs = path.arcs
    // a floored path's arc lengths are 1 - e times the path's: the same partitions, every height times 1 - e
    val arcScale = nPrime.toDouble * math.pow(2.0, path.scaleExp) / floor.oneMinus
    val counts = Backtrack.counts(stored)
    val tau = mutable.HashMap.empty[L, Int] // the step at which each internal node of s* is merged
    path.steps.zipWithIndex.foreach { case (s, i) => s.nodes.foreach(x => tau(x) = i) }
    val comp = completionOf(stored)
    require(d < 960 && comp.forall(l => ops.depth(l) <= d), s"Selection: D = $d too deep, or a leaf deeper than D")
    val nc = comp.length
    val kap = comp.map(l => kappa.getOrElse(l, 0L)).toArray
    // the ancestors of each completion leaf, root first, with their merge times (-1 for a leaf of s*)
    val chains: Array[Vector[L]] = comp.map(l => (0 to ops.depth(l)).map(hh => ops.truncate(l, hh)).toVector).toArray

    /** The leaf of state t holding the completion leaf j: the shallowest ancestor not internal in state t. */
    def leafOf(t: Int, j: Int): L = {
      val ch = chains(j)
      var i = 0
      while (i < ch.length - 1 && tau.getOrElse(ch(i), -1) >= t) i += 1
      ch(i)
    }
    val two = BigInt(2)
    val q = BigInt(1) << floor.exp
    val floored = floor.p > 0L
    val pn = BigInt(floor.p) * BigInt(nPrime) // the floor's part of every key
    val denom = BigInt(nPrime) * two.pow(d) * BigInt(phin) * q
    val massCache = mutable.HashMap.empty[Int, Array[BigInt]] // n' q 2^D times f_t's mass on each completion leaf
    val keyCache = mutable.HashMap.empty[Int, Array[Double]] // a key increasing in f_t on each completion leaf
    val keyExact = mutable.HashMap.empty[Int, Array[BigInt]] // under a floor: the keys themselves (their doubles can tie)
    def prep(t: Int): Unit = if (!massCache.contains(t)) {
      val m = new Array[BigInt](nc)
      val key = new Array[Double](nc)
      val kx = if (floored) new Array[BigInt](nc) else null
      for (j <- 0 until nc) {
        val lf = leafOf(t, j)
        val ld = ops.depth(lf)
        val c = BigInt(counts.getOrElse(lf, 0L))
        // n' q vol(R) f_t on the leaf: c 2^|L| unfloored (q = 1), (q - p) c 2^|L| + p n' under a floor
        val kb = (((q - floor.p) * c) << ld) + pn
        m(j) = kb << (d - ops.depth(comp(j)))
        key(j) = kb.toDouble // exact unfloored (c < 2^53, D < 960); under a floor rounded, ties decided by kx
        if (floored) kx(j) = kb
      }
      massCache(t) = m
      keyCache(t) = key
      if (floored) keyExact(t) = kx
    }

    /** Scores of the states `news` over the Yatracos class of `cls` (ordered pairs of distinct states); not exact: the
      * float sums of the exact terms only, the BigInt numerator left 0. */
    def score(news: Seq[Int], cls: Seq[Int], exact: Boolean): Map[Int, (BigInt, Double)] = {
      (news ++ cls).distinct.foreach(prep)
      val best = mutable.HashMap.empty[Int, (BigInt, Double)]
      news.foreach(t => best(t) = (BigInt(0), 0.0))
      val nd = BigInt(nPrime) * two.pow(d) * q
      val scale = nPrime.toDouble * math.pow(2.0, d) * q.toDouble
      val nw = news.toArray
      val masses = nw.map(massCache)
      val fm = nw.map(t => massCache(t).map(_.toDouble)) // each exact unfloored (at most 53 significant bits)
      val s = new Array[BigInt](nw.length)
      val sf = new Array[Double](nw.length)
      for (a <- cls; b <- cls if a != b) {
        val ka = keyCache(a); val kb = keyCache(b)
        val xa = if (floored) keyExact(a) else null
        val xb = if (floored) keyExact(b) else null
        var nA = 0L
        var z = 0
        while (z < s.length) { s(z) = BigInt(0); sf(z) = 0.0; z += 1 }
        var j = 0
        while (j < nc) {
          // rounding is monotone: unequal doubles order the keys; equal ones are equal keys unless floored
          if (ka(j) > kb(j) || (floored && ka(j) == kb(j) && xa(j) > xb(j))) {
            nA += kap(j)
            var q = 0
            if (exact) while (q < nw.length) { s(q) = s(q) + masses(q)(j); q += 1 }
            else while (q < nw.length) { sf(q) += fm(q)(j); q += 1 }
          }
          j += 1
        }
        var q = 0
        while (q < nw.length) {
          val t = nw(q)
          val num = if (exact) (BigInt(phin) * s(q) - nd * BigInt(nA)).abs else BigInt(0)
          val fl = math.abs((if (exact) s(q).toDouble else sf(q)) / scale - nA.toDouble / phin.toDouble)
          val (bn, bf) = best(t)
          best(t) = (if (num > bn) num else bn, math.max(bf, fl))
          q += 1
        }
      }
      best.toMap
    }
    def toD(num: BigInt): Double = (BigDecimal(num) / BigDecimal(denom)).toDouble
    // the settling test's exact inputs (C6, C7b): arc_J = span (q - p) / (n' 2^S q), the arcs' scale arcScale exactly;
    // Dbar' (an outward dyadic), xi and eps0 as the exact values of their doubles
    val arcDen = BigInt(nPrime) * (BigInt(1) << path.scaleExp) * q
    val arcNum = q - floor.p
    val (dbarN, dbarD) = exactOf(dbar)
    val (xiN, xiD) = exactOf(xi)
    val (eps0N, eps0D) = exactOf(eps0)
    val deltaNum = mutable.HashMap.empty[Int, BigInt] // each scored state's exact Delta numerator, over denom

    // the first round, at most k states (all of the path when k exceeds its length): for j = 0..k-2 the first state
    // whose arc length reaches total j / (k - 1), compared exactly in integers, arc (k - 1) >= total j (no floor), and
    // theta_H (the first state reaching the last target can precede theta_H when the last steps have arc length 0)
    val total = arcs(h)
    val u0 = if (k > h) (0 to h).toVector else ((0 until k - 1).map { j =>
      if (total == 0) math.round(j.toDouble * h / (k - 1)).toInt
      else { val target = total * j; arcs.indexWhere(a => a * (k - 1) >= target) }
    } ++ Seq(0, h)).distinct.sorted.toVector
    val scored = mutable.LinkedHashMap.empty[Int, Scored]
    val delta = mutable.HashMap.empty[Int, Double]
    var rounds = 0
    var news: Vector[Int] = u0
    var cls: Vector[Int] = u0
    var u = Vector.empty[Int]
    var settledAll = false
    while (news.nonEmpty) {
      rounds += 1
      val r = score(news, cls, !fast)
      news.foreach { t =>
        val (num, fl) = r(t)
        val dl = if (fast) fl else toD(num)
        scored(t) = Scored(t, rounds, num, dl, fl)
        delta(t) = dl
        deltaNum(t) = num
      }
      u = (u ++ news).distinct.sorted
      val next = Vector.newBuilder[Int]
      val ends = Vector.newBuilder[Int]
      u.sliding(2).foreach {
        case Vector(a, b) if b - a >= 2 =>
          val splits =
            if (fast) { // the float test: fast is a CLOSE-column mode, never used to make a vector (C6)
              val arcJ = (arcs(b) - arcs(a)).toDouble / arcScale
              val low = delta(a) + delta(b) - 2 * dbar - arcJ / 2
              arcJ / 2 > math.max(xi * low, eps0)
            } else splitsExact(deltaNum(a) + deltaNum(b), denom, arcs(b) - arcs(a), arcNum, arcDen,
              (dbarN, dbarD), (xiN, xiD), (eps0N, eps0D))
          if (splits) {
            // the first state whose arc length reaches the gap's midpoint, exactly: 2 (arc - arc_a) >= arc_b - arc_a
            val span = arcs(b) - arcs(a)
            val t = math.min(math.max(arcs.indexWhere(x => (x - arcs(a)) * 2 >= span), a + 1), b - 1)
            next += t; ends += a; ends += b
          }
        case _ =>
      }
      news = next.result().distinct
      cls = (news ++ ends.result()).distinct.sorted
      if (news.isEmpty) settledAll = true
    }
    // theta_hat: the MDE over U with the Yatracos class of U. When fast, exact only over the states within 2 epsB of the
    // float minimum: |Delta_fp - Delta| <= (nc + 3) 2^-53 < epsB (sums of nc exact terms, then three roundings; under a
    // floor each term is rounded once more, (2 nc + 3) 2^-53 < epsB = (nc + 8) 2^-52), so the exact minimiser t* is
    // one of them: Delta_fp(t*) <= Delta(t*) + epsB <= Delta(t_fp) + epsB <= min_fp + 2 epsB.
    val ff = if (fast) score(u, u, false) else Map.empty[Int, (BigInt, Double)]
    val epsB = (nc + 8) * math.ulp(1.0)
    val cand = if (!fast) u else { val m = u.map(ff(_)._2).min; u.filter(ff(_)._2 <= m + 2 * epsB) }
    val fin = score(cand, u, true)
    def flt(t: Int): Double = if (fast) ff(t)._2 else fin(t)._2
    val finalExact = cand.map(t => (t, fin(t)._1))
    val finalFloat = u.map(t => (t, flt(t)))
    val thetaHat = finalExact.minBy { case (t, num) => (num, t) }._1
    val floatWinner = finalFloat.minBy { case (t, f) => (f, t) }._1
    val epsFp = cand.map(t => math.abs(flt(t) - toD(fin(t)._1))).max
    SearchResult(path, dbar, denom, rounds, scored.values.toVector, u, finalExact, finalFloat, thetaHat, floatWinner,
      epsFp, settledAll, floor.oneMinus)
  }

  /** The exact value of a finite double as a fraction num / den, den > 0 (its decimal expansion terminates). */
  private[refined] def exactOf(x: Double): (BigInt, BigInt) = {
    require(!x.isNaN && !x.isInfinite, s"Selection: $x is not finite")
    val b = new java.math.BigDecimal(x) // the double's exact value
    if (b.scale <= 0) (BigInt(b.toBigIntegerExact), BigInt(1)) else (BigInt(b.unscaledValue), BigInt(10).pow(b.scale))
  }

  /** A.10's settling test, exactly (C6, C7b): split the gap iff arc_J / 2 > max(xi low_J, eps0), with
    * low_J = (Delta_a + Delta_b) - 2 Dbar' - arc_J / 2, Delta_a + Delta_b = deltaNum / denom, arc_J = span arcNum / arcDen,
    * and dbar, xi, eps0 as exact fractions (num, den), den > 0. Two cross-multiplied comparisons in BigInt, every
    * denominator positive: arc_J / 2 > eps0, and arc_J / 2 > xi low_J. */
  private[refined] def splitsExact(deltaNum: BigInt, denom: BigInt, span: BigInt, arcNum: BigInt, arcDen: BigInt,
                                   dbar: (BigInt, BigInt), xi: (BigInt, BigInt), eps0: (BigInt, BigInt)): Boolean = {
    val (dn, dd) = dbar
    val (xn, xd) = xi
    val (en, ed) = eps0
    val a = span * arcNum // arc_J / 2 = a / ha
    val ha = arcDen * 2
    val lowD = denom * dd * ha // low_J = lowN / lowD
    val lowN = deltaNum * dd * ha - dn * 2 * denom * ha - a * denom * dd
    a * ed > en * ha && a * xd * lowD > xn * lowN * ha
  }

  /** Dbar fixed from |P| and phin before the validation points are read: P(E^c) <= 2 |P|^2 exp(-2 phin Dbar^2) = delta,
    * delta = 1 / deltaInv exactly (1/20 by default, not the double nearest 0.05; the book's n^-2 is deltaInv = n^2).
    * An OUTWARD stand-in (the Scala standard's C7b): a double D' >= Dbar, exact as a dyadic, never the nearest rounding;
    * D' >= Dbar keeps the tail bound and only makes the settling test score more (a larger D' lowers low_J, so more gaps
    * split). Its margin, one line per operation, with the propagation of each argument's error (u = 2^-53):
    *   x = 2 |P|^2 deltaInv, an integer, converted once (BigInteger.doubleValue rounds correctly): rel. <= u, 0 below 2^53;
    *   L = StrictMath.log(x), within 1 ulp of ln of the double (fdlibm): rel. <= 2 u; x's rel. error r adds an ABSOLUTE r
    *       to the log, so a RELATIVE r / ln x <= 0.28 u, since x >= 2 deltaInv >= 40 makes ln x >= 3.68: L within 2.3 u;
    *   Q = L / (2 phin): phin < 2^52 converts exactly and doubles exactly; the division rounds once: Q within 3.3 u;
    *   S = sqrt(Q), correctly rounded: half the relative error under it plus its own, S >= Dbar (1 - 2.67 u);
    *   D' = nextUp four times: each step multiplies by more than 1 + u (ulp(v) / v > u for a normal v; S > 2^-27), so
    *       D' > S (1 + 4 u) > Dbar, with room 1.3 u; and D' < Dbar (1 + 11 u). StrictMath, not Math, so D' is the same on
    *       every JVM. SelectionExactSpec checks D' against a 60-digit reference with its own log, its series stopped
    *       below 1e-50 (C16). */
  def dbarFor(pathStates: Int, phin: Long, deltaInv: Long = 20L): Double = {
    require(pathStates >= 1 && phin >= 1L && phin < (1L << 52),
      s"Selection: Dbar needs |P| >= 1 and 1 <= phin < 2^52, got $pathStates, $phin")
    require(deltaInv >= 20L, s"Selection: Dbar needs delta = 1 / deltaInv <= 1/20, got deltaInv = $deltaInv")
    val s = BigInt(pathStates)
    val x = (s * s * 2 * deltaInv).toDouble
    val q = StrictMath.log(x) / (2.0 * phin.toDouble)
    (1 to 4).foldLeft(StrictMath.sqrt(q))((v, _) => java.lang.Math.nextUp(v))
  }
}
