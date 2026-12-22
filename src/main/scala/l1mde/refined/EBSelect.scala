/*
 * SPDX-License-Identifier: Apache-2.0
 * Copyright 2026 The SparkDensityTree Authors
 *
 * The harness's selection . Per (truth, n, seed): the id-hash split (X1), or fixedTrain (all n
 * train, phi n/(1000 - phi) validation points from their own stream); the root by rootOf (root=centred default, Rplus,
 * R); L, the levels above the unit, is its cost; s* at L + D' with the count limit ceil(n'^alpha) as EBBursts.capOf;
 * kappa*; per rule the gap search on P and P_c; ONE Monte Carlo pass (pathErrors) gives theta_hat's L1, the path's
 * least error and Thm-Certified's bound; JSON per search, then the summary over seeds.
 * SIDES (the team, 2026-12-04 ~07:50 CET): the x-space side lengths of every leaf with points, for tier 0's s*, tier 0's
 * selected estimate and tier 1's s*, on the same samples (one "sides" line each; see sides).
 * RUNG (i), the data-chosen split axis (AxisRule.scala; the L1MDE monograph, Sec. 6):
 * axisGuard=g,... adds t0r{g}z{z2}, tier 0 under the rule fitted on the training points (base-rule, its sides, and its
 * gap search per rule and path, records tagged "t0r{g}z{z2}:"); axisGuardT1=g,... (with tiers=1) adds t1ar{g}z{z2}-s*
 * (t1r after the levels map), the rule fitted on the y-points in [0, 1)^d; axisZ2=z,... the gate (default 9); every
 * geometry site reads a Paving, so under rho_0 every number is unchanged.
 * UG (UnionSearch.scala; Cor-UnionSearch, Cor-AdaptiveGuard): union=true adds one MDE over the union of every tier-0
 * arm's paths (t0, the RP, and each t0r{g}z{z2}; per rule, P/P_c, and floor e of unionFloor=k,... as e = 2^-k beside
 * e = 0), searched under ONE Dbar from their total state count, scored on the overlay of the arms' completions; record
 * "union": the selected arm, g, z2, rule, path, e, its L1, the least error over every path's states and the bound.
 * The pair screen (the L1MDE monograph, Sec. 6): screen=true prints one "pair-screen" line per
 * pair of axes (PairScreen.scala, on the training points; screenM, screenPerms, screenAlpha); t1=ecdf (est t1e-s*) is
 * the empirical CDF map at full resolution; t1=true (est t1t-s*) maps by the truth's own marginal CDFs: an ORACLE
 * (MUST), labelled so in every record and never an arm of the union.
 * T1b (the axis note sec. 3 (b)): t1=mde (est t1b-s*) maps each axis by the CDF of its own one-dimensional s* on the
 * training points only (AxisMap.fromLeaves), so the map, like every candidate, is fixed given the training points.
 * T1 (XSelection.scala; the axis note sec. 2 item 4 and sec. 2a): t1Select=true runs tier 1's gap search in x-space on
 * every tier-1 estimator's estimate (t1, t1a, t1b, t1e and their rule arms; never t1t), its errors along the path by
 * xPathErrors (record "search" with "space": "x"; s0L1, state 0's error, is the tier1 record's L1); unionT1=true makes
 * those estimates arms of the union (XSelection's overlay over R, tier 1 at 0 outside B_n; unionFloor=k,... floors the
 * tier-0 paths by u uniform on R, and with unionFloorX=true the x-space paths too, by u_B uniform on B_n: ruled order
 * item 3; off by default, so older args keep their union).
 * t0h ( on the T1 tables, 2026-12-05): with t1Select, t0h-s* (t0's s* with its heights cut by the
 * training hull) gets the same x-space gap search through XSelection.RootGeom (est "t0h"), and with unionT1 it is an arm
 * of the union, so the union holds the comparator of the axis note sec. 11 and Cor-UnionSearch bounds the union by it.
 * The union record ( and extended): dT0/dT0Se and dT0h/dT0hSe, theta_hat's error minus
 * t0-s*'s and t0h-s*'s PAIRED on the shared draws (pairedLogL1); t0hS0L1, coversT0h (the least error over every path's
 * states at most t0h-s*'s) and t0hScored (t0h's state 0 among the candidates).
 * A REPORT on the union record (ArpCode.scala; the burst-fusion note sec. 10; FFReport): distinctN and distinctU,
 * the distinct (geometry, floor, key set) classes among the N states and among U, an UPPER bound on the distinct
 * candidate functions ; shared, the states two arms of one geometry both reach; the selected state's
 * pi, codeSymbols, codeBits, keyBits and codeGuard. unionDedup=true (off by default: the same args, the same union) takes
 * distinctN as N in Dbar (nDbar): valid, as an upper bound is all Prop-OneDelta's union bound needs.
 * A1 (the L1MDE monograph, Sec. 2; the OK, 2026-12-05 ~19:43 CET): unionOverlay=true
 * (off by default) adds the overlay's empirical histogram (training counts on overlay cells) as one more candidate of the
 * union, counted in N, so the union's selection algebra gives every overlay cell its empirical mass (Thm-Cellwise for the
 * union). Its error (ovL1, ovSe) joins minErr; selected, the record's arm is "overlay" and pi its cell count.
 */
package l1mde.refined

import org.apache.spark.SparkContext
import org.apache.spark.sql.SparkSession
import scala.collection.mutable
import EBTruths._

object EBSelect {

  /** err(theta_t) for every state t = 0..H, with standard errors, in ONE Monte Carlo pass (monteCarloL1's draws). A draw
    * labelled x has internal ancestors a_0 (root) .. a_{K-1}, merged at steps tau_0 >= ... >= tau_{K-1}, and a_K, the
    * shallowest not internal; its leaf at t is a_K for t <= tau_{K-1}, a_i for tau_i < t <= tau_{i-1}: a step function
    * of t, summed in difference arrays. */
  def pathErrors(sc: SparkContext, f: TestDensity, pav: Paving, depth: Int, stored: Seq[(BigInt, Long)],
                 path: Backtrack.Path[BigInt], nPrime: Long, mcSeed: Long, draws: Long, parts: Int): (Array[Double], Array[Double]) =
    pathErrorsFloors(sc, f, pav, depth, stored, path, nPrime, mcSeed, draws, parts, Array(0.0))(0)

  /** pathErrors of the floored paths f_e = (1 - e) theta_t + e u (u uniform on the root box; UG), every e of es on the
    * same draws in ONE pass; e = 0 is pathErrors itself, every number unchanged. */
  def pathErrorsFloors(sc: SparkContext, f: TestDensity, pav: Paving, depth: Int, stored: Seq[(BigInt, Long)],
                       path: Backtrack.Path[BigInt], nPrime: Long, mcSeed: Long, draws: Long, parts: Int,
                       es: Array[Double]): Array[(Array[Double], Array[Double])] = {
    val h = path.steps.length
    val ne = es.length
    val tau = mutable.HashMap.empty[BigInt, Int]
    path.steps.zipWithIndex.foreach { case (s, i) => s.nodes.foreach(x => tau(x) = i) }
    // log(n' vol(R)); a cell of depth i has volume vol(R) 2^-i under any split rule
    val logVol = pav.box.sideExp.sum * math.log(2)
    val logBase = math.log(nPrime.toDouble) + logVol
    val mass = stored.map(_._2).sum.toDouble / nPrime
    val masses = es.map(e => (1 - e) * mass + e)
    val b = sc.broadcast((tau.toMap, Backtrack.counts(stored), pav.labeller(depth)))
    val (s1, s2) = sc.range(0L, draws, 1L, parts).mapPartitions { ids =>
      val (tauM, cnt, lab) = b.value
      val d1 = Array.ofDim[Double](ne, h + 2)
      val d2 = Array.ofDim[Double](ne, h + 2)
      ids.foreach { id =>
        val y = f.draw(new Rng(mix64(mcSeed ^ mix64(id))))
        val lf = f.logDensity(y)
        // every floor's term on the states lo..hi, from the log height of the unfloored leaf (outside R: 0 for all)
        def add(lo: Int, hi: Int, lh: Double, inside: Boolean): Unit = if (lo <= hi) {
          var q = 0
          while (q < ne) {
            val v = L1Evaluator.term(lf, if (inside) UnionSearch.logFloored(lh, es(q), logVol) else Double.NegativeInfinity,
              masses(q))
            d1(q)(lo) += v; d1(q)(hi + 1) -= v; d2(q)(lo) += v * v; d2(q)(hi + 1) -= v * v
            q += 1
          }
        }
        lab(y) match {
          case None => add(0, h, Double.NegativeInfinity, inside = false)
          case Some(x) =>
            def logAt(i: Int): Double = {
              val c = cnt.getOrElse(x >> (depth - i), 0L)
              if (c == 0L) Double.NegativeInfinity else math.log(c.toDouble) + i * math.log(2) - logBase
            }
            var k = 0
            while (k < depth && tauM.contains(x >> (depth - k))) k += 1
            var upper = h
            var i = 0
            while (i < k) {
              val ti = tauM(x >> (depth - i))
              add(ti + 1, upper, logAt(i), inside = true)
              upper = math.min(upper, ti)
              i += 1
            }
            add(0, upper, logAt(k), inside = true)
        }
      }
      Iterator((d1, d2))
    }.treeReduce((p, q) => (p._1.indices.map(e => p._1(e).indices.map(j => p._1(e)(j) + q._1(e)(j)).toArray).toArray,
      p._2.indices.map(e => p._2(e).indices.map(j => p._2(e)(j) + q._2(e)(j)).toArray).toArray))
    b.destroy()
    Array.tabulate(ne) { e =>
      val mean = s1(e).scanLeft(0.0)(_ + _).slice(1, h + 2).map(_ / draws)
      val sq = s2(e).scanLeft(0.0)(_ + _).slice(1, h + 2).map(_ / draws)
      (mean, mean.indices.map(t => math.sqrt(math.max(sq(t) - mean(t) * mean(t), 0.0) / (draws - 1))).toArray)
    }
  }

  /** pathErrors of an x-space path (T1, and t0h): a draw's leaf through its label (y's for tier 1), its height
    * c / (n' V_L) with V_L the x-volume of the leaf cut by the box, 0 outside the box; on monteCarloL1's draws. State 0
    * is s*, so errs(0) is the tier1 (or base-hull) record's L1 up to the order of the float sums. */
  def xPathErrors(sc: SparkContext, f: TestDensity, geom: XSelection.XGeom, box: XBox, depth: Int, stored: Seq[(BigInt, Long)],
                  path: Backtrack.Path[BigInt], nPrime: Long, mcSeed: Long, draws: Long, parts: Int): (Array[Double], Array[Double]) =
    xPathErrorsFloors(sc, f, geom, box, depth, stored, path, nPrime, mcSeed, draws, parts, Array(0.0))(0)

  /** xPathErrors of the floored paths f_e = (1 - e) theta_t + e u_B (u_B uniform on the box), every e of es on the same
    * draws in ONE pass: the floor INSIDE the box only (a draw in an empty leaf of the box gets e / V_B; a draw outside
    * keeps height 0 whatever e), masses (1 - e) m + e; e = 0 is xPathErrors, every number unchanged. */
  def xPathErrorsFloors(sc: SparkContext, f: TestDensity, geom: XSelection.XGeom, box: XBox, depth: Int,
                        stored: Seq[(BigInt, Long)], path: Backtrack.Path[BigInt], nPrime: Long, mcSeed: Long, draws: Long,
                        parts: Int, es: Array[Double]): Array[(Array[Double], Array[Double])] = {
    val h = path.steps.length
    val ne = es.length
    val tau = mutable.HashMap.empty[BigInt, Int]
    path.steps.zipWithIndex.foreach { case (s, i) => s.nodes.foreach(x => tau(x) = i) }
    // log(c / n') - log V of every node holding a point: the internal nodes and the stored leaves
    val logH = Backtrack.counts(stored).map { case (v, c) => v -> (math.log(c.toDouble / nPrime) - geom.logXVolume(v, box)) }
    val mass = stored.map(_._2).sum.toDouble / nPrime
    val masses = es.map(e => (1 - e) * mass + e)
    val logVB = logBoxVolume(box)
    val b = sc.broadcast((tau.toMap, logH, geom.labeller(depth), box))
    val (s1, s2) = sc.range(0L, draws, 1L, parts).mapPartitions { ids =>
      val (tauM, lh, lab, bx) = b.value
      val d1 = Array.ofDim[Double](ne, h + 2)
      val d2 = Array.ofDim[Double](ne, h + 2)
      ids.foreach { id =>
        val y = f.draw(new Rng(mix64(mcSeed ^ mix64(id))))
        val lf = f.logDensity(y)
        val inB = bx.contains(y) // the box test BEFORE any floor
        def add(lo: Int, hi: Int, l: Double): Unit = if (lo <= hi) {
          var q = 0
          while (q < ne) {
            val v = L1Evaluator.term(lf, if (inB) UnionSearch.logFloored(l, es(q), logVB) else Double.NegativeInfinity, masses(q))
            d1(q)(lo) += v; d1(q)(hi + 1) -= v; d2(q)(lo) += v * v; d2(q)(hi + 1) -= v * v
            q += 1
          }
        }
        if (!inB) add(0, h, Double.NegativeInfinity)
        else {
          val x = lab(y)
          def logAt(i: Int): Double = lh.getOrElse(x >> (depth - i), Double.NegativeInfinity)
          var k = 0
          while (k < depth && tauM.contains(x >> (depth - k))) k += 1
          var upper = h
          var i = 0
          while (i < k) {
            val ti = tauM(x >> (depth - i))
            add(ti + 1, upper, logAt(i))
            upper = math.min(upper, ti)
            i += 1
          }
          add(0, upper, logAt(k))
        }
      }
      Iterator((d1, d2))
    }.treeReduce((p, q) => (p._1.indices.map(e => p._1(e).indices.map(j => p._1(e)(j) + q._1(e)(j)).toArray).toArray,
      p._2.indices.map(e => p._2(e).indices.map(j => p._2(e)(j) + q._2(e)(j)).toArray).toArray))
    b.destroy()
    Array.tabulate(ne) { e =>
      val mean = s1(e).scanLeft(0.0)(_ + _).slice(1, h + 2).map(_ / draws)
      val sq = s2(e).scanLeft(0.0)(_ + _).slice(1, h + 2).map(_ / draws)
      (mean, mean.indices.map(t => math.sqrt(math.max(sq(t) - mean(t) * mean(t), 0.0) / (draws - 1))).toArray)
    }
  }

  /** The L1 error of a tier-1 histogram (x-space heights) by Monte Carlo from f, on monteCarloL1's draws (mcSeed, id),
    * so tier 0 and tier 1 are compared on the same draws. */
  def monteCarloXL1(sc: SparkContext, f: TestDensity, hist: XHistogram, mcSeed: Long, draws: Long, parts: Int): Moments =
    monteCarloLogL1(sc, f, hist.logHeightAt _, hist.mass, mcSeed, draws, parts)

  /** The L1 error of any histogram given by its log height and its mass, on monteCarloL1's draws (mcSeed, id). */
  def monteCarloLogL1(sc: SparkContext, f: TestDensity, logHeight: Array[Double] => Double, mass: Double, mcSeed: Long,
      draws: Long, parts: Int): Moments = {
    val hB = sc.broadcast(logHeight)
    val res = sc.range(0L, draws, 1L, parts).mapPartitions { ids =>
      val h = hB.value
      var m = Moments(0L, 0.0, 0.0)
      ids.foreach { id =>
        val y = f.draw(new Rng(mix64(mcSeed ^ mix64(id))))
        m = m.add(L1Evaluator.term(f.logDensity(y), h(y), mass))
      }
      Iterator(m)
    }.treeReduce(_ merge _)
    hB.destroy()
    res
  }

  /** Tier 0's leaves on the root r with heights cut by a box, count / (n vol(leaf cut by the box)) and 0 outside it: tier 0
    * on tier 1's support (review (1): tier 1's x-heights are cut by the training hull, tier 0's were not). */
  final class CutHistogram(val root: Paving, val box: XBox, val counts: Map[BigInt, Long], val n: Long)
      extends Serializable {
    private val depths: Array[Int] = counts.keys.map(_.bitLength - 1).toArray.distinct.sorted
    private val maxDepth: Int = if (depths.isEmpty) 0 else depths.last
    private val labeller = root.labeller(maxDepth)
    /** Per axis the width of leaf v cut by the box, exactly; 0 when they do not meet. */
    def widths(v: BigInt): Array[Rational] = {
      val s = root.subBox(v).box
      Array.tabulate(root.dim) { j =>
        val (a, b) = (Rational.of(s.corner(j)), Rational.of(s.upper(j)))
        val lo = if (a > box.lo(j)) a else box.lo(j)
        val hi = if (b < box.hi(j)) b else box.hi(j)
        if (hi > lo) hi - lo else Rational.Zero
      }
    }
    def log2Widths(v: BigInt): Array[Double] = widths(v).map(w => math.log(w.toDouble) / math.log(2))
    private val logHeights: Map[BigInt, Double] = counts.map { case (v, c) =>
      v -> (if (c == 0L) Double.NegativeInfinity else math.log(c.toDouble / n) - widths(v).map(w => math.log(w.toDouble)).sum)
    }
    def mass: Double = counts.values.sum.toDouble / n
    def logHeightAt(x: Array[Double]): Double =
      if (counts.isEmpty || !box.contains(x)) Double.NegativeInfinity
      else labeller(x) match {
        case None => Double.NegativeInfinity
        case Some(lab) =>
          depths.iterator.map(dd => logHeights.get(lab >> (maxDepth - dd))).collectFirst { case Some(h) => h }
            .getOrElse(Double.NegativeInfinity)
      }
  }

  /** The paired difference err(A) - err(B) of two histograms given by their log heights and masses, on monteCarloL1's
    * draws (mcSeed, id): its mean and standard error over the draws ( extended, 2026-12-05: the draws
    * are shared, so a 'worse than' claim carries the paired difference, not two separate standard errors). */
  def pairedLogL1(sc: SparkContext, f: TestDensity, hA: Array[Double] => Double, massA: Double,
                  hB: Array[Double] => Double, massB: Double, mcSeed: Long, draws: Long, parts: Int): Moments = {
    val hBc = sc.broadcast((hA, hB))
    val res = sc.range(0L, draws, 1L, parts).mapPartitions { ids =>
      val (a, b) = hBc.value
      var m = Moments(0L, 0.0, 0.0)
      ids.foreach { id =>
        val y = f.draw(new Rng(mix64(mcSeed ^ mix64(id))))
        val lf = f.logDensity(y)
        m = m.add(L1Evaluator.term(lf, a(y), massA) - L1Evaluator.term(lf, b(y), massB))
      }
      Iterator(m)
    }.treeReduce(_ merge _)
    hBc.destroy()
    res
  }

  /** A state of a tier-0 arm as a histogram: its point-holding leaves on the paving pav of R with counts out of n, heights
    * c / (n vol(R) 2^-|L|), floored by e (f_e = (1 - e) f + e u, u uniform on R), 0 outside R; pathErrorsFloors' heights. */
  final class StateHistogram(val pav: Paving, val counts: Map[BigInt, Long], val n: Long, val e: Double) extends Serializable {
    private val depths: Array[Int] = counts.keys.map(_.bitLength - 1).toArray.distinct.sorted
    private val maxDepth: Int = if (depths.isEmpty) 0 else depths.last
    private val labeller = pav.labeller(maxDepth)
    private val logVol: Double = pav.box.sideExp.sum * math.log(2)
    def mass: Double = (1 - e) * counts.values.sum.toDouble / n + e
    def logHeightAt(x: Array[Double]): Double = labeller(x) match {
      case None => Double.NegativeInfinity
      case Some(lab) =>
        val lh = depths.iterator.map(dd => counts.get(lab >> (maxDepth - dd))
          .map(c => math.log(c.toDouble / n) + dd * math.log(2) - logVol)).collectFirst { case Some(h) => h }
          .getOrElse(Double.NegativeInfinity)
        UnionSearch.logFloored(lh, e, logVol)
    }
  }

  /** A state of an x-space arm (tier 1, or t0h) as a histogram: heights c / (n V_L), V_L the leaf's x-volume cut by the
    * box, floored by e (f_e = (1 - e) f + e u_B, u_B uniform on the box) INSIDE the box only, 0 outside it (2026-12-05); xPathErrorsFloors' heights. */
  final class XStateHistogram(val geom: XSelection.XGeom, val box: XBox, val counts: Map[BigInt, Long], val n: Long,
                              val e: Double = 0.0) extends Serializable {
    private val depths: Array[Int] = counts.keys.map(_.bitLength - 1).toArray.distinct.sorted
    private val maxDepth: Int = if (depths.isEmpty) 0 else depths.last
    private val labeller = geom.labeller(maxDepth)
    private val logH: Map[BigInt, Double] = counts.map { case (v, c) => v -> (math.log(c.toDouble / n) - geom.logXVolume(v, box)) }
    private val logVB: Double = logBoxVolume(box)
    def mass: Double = (1 - e) * counts.values.sum.toDouble / n + e
    def logHeightAt(x: Array[Double]): Double =
      if (!box.contains(x)) Double.NegativeInfinity
      else {
        val lh = if (counts.isEmpty) Double.NegativeInfinity else {
          val lab = labeller(x)
          depths.iterator.map(dd => logH.get(lab >> (maxDepth - dd))).collectFirst { case Some(h) => h }
            .getOrElse(Double.NegativeInfinity)
        }
        UnionSearch.logFloored(lh, e, logVB)
      }
  }

  /** The overlay's empirical histogram (unionOverlay, A1): on overlay cell o its training count over n' vol(o), a point
    * located by its tuple of the arms' completion leaves; 0 outside the root and on a cell with no training point. Its
    * mass is 1: every training point lies in a cell. */
  final class OverlayHistogram(locate: Array[Double] => Option[List[Int]], logH: Map[List[Int], Double]) extends Serializable {
    def logHeightAt(y: Array[Double]): Double = locate(y).flatMap(logH.get).getOrElse(Double.NegativeInfinity)
  }

  /** log vol_x of a box, from its exact widths. */
  def logBoxVolume(box: XBox): Double = (0 until box.dim).map(j => math.log((box.hi(j) - box.lo(j)).toDouble)).sum

  /** The fusion report on a union (ArpCode; the burst-fusion note sec. 10): a state is the set of its cells' keys, and two
    * states of arms of one geometry (tier 0 on R; x-space arms of one map array and one box, so t1a with its rule arms;
    * t0h alone) with one floor and one key set are one function. distinct counts the (geometry, floor, key set) classes
    * among states (m, t) of the specs, equal sums confirmed on the key sets: an UPPER bound on the distinct functions (a
    * split whose two children have equal heights is one function under two key sets), which is all
    * Dbar needs; shared, per pair of arms of one geometry, the key sets both arms'
    * paths reach at any floor (the root at least); encoding, a state's canonical tree and code. Driver-side; it reads the
    * training points' paths only, so it is fixed before the validation points are read. */
  final class FFReport(arms: IndexedSeq[UnionSearch.Arm], xg: Map[Int, XSelection.XVol],
                       specs: IndexedSeq[UnionSearch.PathSpec]) {
    /** One id per geometry: the least arm index of the arms sharing it; keys are root-relative, so arms of two root boxes
      * never share one . */
    val groupOf: Array[Int] = {
      def same(a: Int, b: Int): Boolean = arms(a).pav.box == arms(b).pav.box && ((xg.get(a), xg.get(b)) match {
        case (None, None) => true
        case (Some(p), Some(q)) => p.box == q.box && ((p.geom, q.geom) match {
          case (x: XSelection.MapGeom, y: XSelection.MapGeom) => x.maps.maps eq y.maps.maps
          case (_: XSelection.RootGeom, _: XSelection.RootGeom) => true
          case _ => false
        })
        case _ => false
      })
      val out = new Array[Int](arms.length)
      arms.indices.foreach(a => out(a) = (0 until a).find(b => same(a, b)).map(b => out(b)).getOrElse(a))
      out
    }
    private val keys: IndexedSeq[Map[BigInt, ArpKey]] = arms.map(a => ArpCode.pathKeys(a.pav, a.stored))
    private val bases = mutable.LinkedHashMap.empty[(Int, Backtrack.Rule, Boolean), (Backtrack.Path[BigInt], Array[BigInt])]
    private def base(m: Int): (Backtrack.Path[BigInt], Array[BigInt]) = {
      val s = specs(m)
      bases.getOrElseUpdate((s.arm, s.rule, s.atomic), {
        val p = Backtrack.steps(arms(s.arm).stored, s.rule, s.atomic)
        (p, ArpCode.pathSums(keys(s.arm), arms(s.arm).stored, p))
      })
    }
    private def cells(a: Int, p: Backtrack.Path[BigInt], t: Int): Seq[ArpKey] =
      ArpCode.stateCells(arms(a).stored, p, t).map(keys(a))
    /** The number of states of spec m's path, 0..H. */
    def states(m: Int): Int = base(m)._1.steps.length + 1
    def distinct(sts: Seq[(Int, Int)]): Int = ArpCode.distinctStates(sts.map { case (m, t) =>
      val s = specs(m)
      val (p, sums) = base(m)
      ((groupOf(s.arm), s.floor), sums(t), () => cells(s.arm, p, t))
    })
    def shared: String = {
      specs.indices.foreach(base)
      val reach = arms.indices.map { a =>
        bases.toSeq.filter(_._1._1 == a).flatMap { case (_, (p, sums)) => sums.indices.map(t => sums(t) -> ((p, t))) }.toMap
      }
      (for (a <- arms.indices; b <- arms.indices if a < b && groupOf(a) == groupOf(b)) yield {
        val k = (reach(a).keySet intersect reach(b).keySet).count { s =>
          val ((pa, ta), (pb, tb)) = (reach(a)(s), reach(b)(s))
          ArpCode.sameSet(cells(a, pa, ta), cells(b, pb, tb))
        }
        s"${arms(a).name}~${arms(b).name}=$k"
      }).mkString(";")
    }
    def encoding(m: Int, t: Int): ArpCode.Canonical = {
      val a = specs(m).arm
      ArpCode.canonical(arms(a).pav.box, cells(a, base(m)._1, t))
    }
  }

  /** SIDES: each leaf with points as the point (l_(1) >= ... >= l_(d)) of its log2 x-space side lengths, sorted longest
    * first, weighted by its count. Reported: the leaves with points; the count-weighted 10/50/90% quantiles of the
    * longest side l_(1), the shortest l_(d) and the aspect l_(1) - l_(d); the mass whose longest side lies along each
    * axis, a leaf whose longest side is tied among several axes split equally among them (a cube: every axis; review (1)
    * MUST: ties went to axis 0, so tier 0's split was by the parity of the depth); the cloud on the integer grid (each
    * sorted vector rounded; tier 0's are integers), as l_(1):..:l_(d)=mass/leaves, heaviest bin first. A tier-0 leaf of
    * a cube root has aspect 0 or 1 (the paving bisects the widest side); under a split rule with guard g (t0r), at most
    * g, the root's own aspect aside. */
  def sides(log2w: Seq[(Array[Double], Long)]): Seq[(String, Any)] = {
    val all = log2w.filter(_._2 > 0)
    val pts = all.filter(_._1.forall(x => !x.isInfinite && !x.isNaN))
      .map { case (l, c) => (l.sortBy(x => -x), l.indices.filter(j => l(j) == l.max), c) }
    val tot = pts.map(_._3).sum.toDouble
    def q(v: Seq[(Double, Long)], p: Double): Double = {
      var acc = 0.0
      v.sortBy(_._1).find { case (_, c) => acc += c; acc >= p * tot }.map(_._1).getOrElse(Double.NaN)
    }
    def qs(v: Seq[(Double, Long)]): String = Seq(0.1, 0.5, 0.9).map(p => f"${q(v, p)}%.2f").mkString("/")
    val d = pts.headOption.map(_._1.length).getOrElse(0)
    val cloud = pts.groupBy(p => p._1.map(x => math.round(x)).toSeq).toVector
      .map { case (k, g) => (k, g.map(_._3).sum, g.size) }.sortBy(-_._2)
      .map { case (k, m, cnt) => k.mkString(":") + f"=${m / tot}%.4f/" + cnt }.mkString(";")
    Seq("withPoints" -> pts.size, "degenerate" -> (all.size - pts.size),
      "longest" -> qs(pts.map(p => (p._1.head, p._3))), "shortest" -> qs(pts.map(p => (p._1.last, p._3))),
      "aspect" -> qs(pts.map(p => (p._1.head - p._1.last, p._3))),
      "longAxis" -> (0 until d).map { j =>
        f"${pts.map(p => if (p._2.contains(j)) p._3.toDouble / p._2.size else 0.0).sum / tot}%.3f"
      }.mkString("/"),
      "cloud" -> cloud)
  }

  /** Tier 0's log2 side lengths of the leaves of a histogram on R (under rho_0 or a split rule): exactly the side
    * exponents of subBox. */
  def tier0Log2(r: Paving, leaves: Seq[(BigInt, Long)]): Seq[(Array[Double], Long)] =
    leaves.map { case (v, c) => (r.subBox(v).box.sideExp.map(_.toDouble).toArray, c) }

  def main(args: Array[String]): Unit = {
    val kv = args.flatMap(a => a.split("=", 2) match { case Array(k, v) => Some(k -> v); case _ => None }).toMap
    val specs = kv.getOrElse("truth", "cross2d:t1").split(";").toVector // truths separated by ';'
    val ns = longs(kv, "ns", "100000")
    val seeds = longs(kv, "seeds", "1")
    val c = kv.getOrElse("c", "1").toDouble
    val alpha = kv.getOrElse("alpha", "0.5").toDouble
    val genParts = kv.getOrElse("genParts", "16").toInt
    val draws = longs(kv, "M", "100000").head
    val mcParts = kv.getOrElse("mcParts", "16").toInt
    val phi = kv.getOrElse("phi", "300").toInt
    val k = kv.getOrElse("k", "16").toInt
    val xi = kv.getOrElse("xi", "0.1").toDouble
    val eps0 = kv.getOrElse("eps0", "0.001").toDouble
    val fast = kv.getOrElse("fast", "false").toBoolean // Selection.search's float rounds, exact final candidates
    val fixed = kv.getOrElse("fixedTrain", "false").toBoolean
    val paths = kv.getOrElse("paths", "P,Pc").split(",").toSet // Pc alone skips P
    val root = kv.getOrElse("root", "centred")
    val tiers = kv.getOrElse("tiers", "0").split(",").map(_.trim).toSet // 1: tier 1's s* (axis maps, x-heights) beside tier 0
    // tier 1's builders of T_fit: levels (the stand-in, est t1-s*), taut (T1a, est t1a-s*), mde (T1b, est t1b-s*), ecdf
    // (est t1e-s*), true (est t1t-s*: the truth's marginal CDFs, an ORACLE)
    val t1Builders = kv.getOrElse("t1", "levels").split(",").map(_.trim).toVector
    val t1Prefix = Map("levels" -> "t1", "taut" -> "t1a", "mde" -> "t1b", "ecdf" -> "t1e", "true" -> "t1t")
    t1Builders.foreach(b => require(t1Prefix.contains(b), s"EBSelect: unknown tier-1 builder $b (levels, taut, mde, ecdf, true)"))
    def role(b: String): String = if (b == "true") "oracle (truth's marginals)" else "estimator"
    val ecdfMax = kv.getOrElse("ecdfMax", "150000").toLong // ecdf and true hold a knot per training point on the driver
    // the pair screen (PairScreen.scala): a diagnostic, printed per pair, never an estimator
    val screen = kv.getOrElse("screen", "false").toBoolean
    val screenM = kv.getOrElse("screenM", "6").toInt
    val screenPerms = kv.getOrElse("screenPerms", "199").toInt
    val screenAlpha = kv.getOrElse("screenAlpha", "0.01").toDouble
    // validated before any work; screenM at most 10, since each statistic allocates 4^m counts
    require(screenM >= 1 && screenM <= 10 && screenPerms >= 1 && screenAlpha > 0 && screenAlpha < 1,
      s"EBSelect: screen needs 1 <= screenM <= 10, screenPerms >= 1, 0 < screenAlpha < 1; got $screenM, $screenPerms, $screenAlpha")
    // rung (i), the data-chosen split axis (AxisRule.scala): t0r, tier 0 under a rule fitted on the training points, one
    // arm per (guard g, gate z2); t1ar, the rule fitted on [0, 1)^d after each tier-1 map (t1r after the levels map)
    def intList(key: String): Vector[Int] =
      kv.get(key).map(_.split(",").map(_.trim).filter(_.nonEmpty).map(_.toInt).toVector).getOrElse(Vector.empty)
    val guards = intList("axisGuard")
    val guardsT1 = intList("axisGuardT1")
    val z2s = kv.getOrElse("axisZ2", "9").split(",").map(_.trim.toLong).toVector
    val axisLocal = kv.getOrElse("axisLocal", "200000").toLong // the fit finishes on the driver below this many points
    (guards ++ guardsT1).foreach(g => require(g >= 1, s"EBSelect: an axis guard g is at least 1, got $g"))
    z2s.foreach(z => require(z >= 0, s"EBSelect: an axis gate z2 is at least 0, got $z"))
    // UG (UnionSearch.scala): one MDE over the union of every arm's paths (t0 and each t0r), each rule and path, and
    // each floor e = 2^-k of unionFloor=k,... beside e = 0; refused past unionMaxCells overlay cells or unionMaxCost
    val union = kv.getOrElse("union", "false").toBoolean
    val floorsU = Selection.Floor.Zero +: intList("unionFloor").map { k =>
      require(k >= 1 && k <= 62, s"EBSelect: a union floor exponent k (e = 2^-k) is in 1..62, got $k")
      Selection.Floor.pow2(k)
    }
    val unionMaxCells = kv.getOrElse("unionMaxCells", "300000").toInt
    val unionMaxCost = kv.getOrElse("unionMaxCost", "3e11").toDouble
    require(!(intList("unionFloor").nonEmpty && !union), "EBSelect: unionFloor needs union=true")
    // T1 (XSelection.scala): t1Select=true runs tier 1's gap search in x-space on every tier-1 estimator's estimate (never
    // t1t, an ORACLE); unionT1=true makes those estimates arms of the union, over R with tier 1 at 0 outside B_n
    val t1Select = kv.getOrElse("t1Select", "false").toBoolean
    val unionT1 = kv.getOrElse("unionT1", "false").toBoolean
    require(!t1Select || tiers("1"), "EBSelect: t1Select needs tiers=1")
    require(!unionT1 || (union && t1Select), "EBSelect: unionT1 needs union=true and t1Select=true")
    // unionFloorX=true floors the x-space arms too (u_B, uniform on B_n); off by default, so the args of a run before the
    // x-space floors (fd28afe51) give its union at any later head (2026-12-05 09:37:24: one method per
    // table)
    val unionFloorX = kv.getOrElse("unionFloorX", "false").toBoolean
    require(!unionFloorX || unionT1, "EBSelect: unionFloorX needs unionT1=true")
    // unionDedup=true takes N in Dbar as distinctN, an upper bound on the distinct candidate functions (FFReport);
    // off by default, so the same args give the same union ( rule of 2026-12-05)
    val unionDedup = kv.getOrElse("unionDedup", "false").toBoolean
    require(!unionDedup || union, "EBSelect: unionDedup needs union=true")
    // A1 (the L1MDE monograph, Sec. 2, the union precision of Thm-Cellwise; the OK of
    // ~19:43 CET): unionOverlay=true adds the overlay's empirical histogram (training counts on overlay cells) as one more
    // candidate of the union, counted in N; off by default, so the same args give the same union
    val unionOverlay = kv.getOrElse("unionOverlay", "false").toBoolean
    require(!unionOverlay || union, "EBSelect: unionOverlay needs union=true")
    val ovExtra = if (unionOverlay) 1L else 0L
    ExactRootBox.rootOf(root, Array(0.0), Array(1.0)) // refuses an unknown root before any work
    // ceil(n^alpha), exact at alpha = 1/2 (the least k with k^2 >= n), as EBBursts.capOf, so s* matches the store's
    def capOf(m: Long): Long =
      if (alpha == 0.5) { var q = math.max(0L, math.sqrt(m.toDouble).toLong - 1); while (q * q < m) q += 1; q }
      else math.ceil(math.pow(m.toDouble, alpha)).toLong
    val rules = kv.getOrElse("rules", "LeastCount,LeastDifference").split(",").map(_.trim).toVector.map {
      case "LeastCount" => Backtrack.LeastCount
      case "LeastDifference" => Backtrack.LeastDifference
      case other => throw new IllegalArgumentException(s"EBSelect: unknown rule $other")
    }

    val spark = SparkSession.builder.appName("EBSelect").getOrCreate()
    val sc = spark.sparkContext
    sc.setLogLevel("WARN")
    val t0 = System.nanoTime
    def secs: String = f"${(System.nanoTime - t0) / 1e9}%.1f"
    def out(fields: (String, Any)*): Unit = println(json(fields: _*))
    val recs = mutable.ArrayBuffer.empty[(String, Long, String, Double, Double, Boolean)] // truth n what L1 min holds
    var allSettled = true
    var allHold = true
    var t1Fallbacks = 0 // t1=taut axes that fell back to the levels map (the tube refused an atom)
    var unionSkips = 0 // union=true samples whose overlay or scan was refused (unionMaxCells, unionMaxCost)
    for (spec <- specs; n <- ns; seed <- seeds) {
      val f = truth(spec)
      val d = f.dim
      val ided = sc.range(0L, n, 1L, genParts).map(id => (id, point(f, seed, id))).filter(p => finite(p._2))
      val train = ided.filter(p => fixed || !Selection.isValidation(seed, p._1, phi)).map(_._2)
      val nv = math.round(n * phi / (1000.0 - phi))
      val valid = if (fixed) sc.range(0L, nv, 1L, genParts).map(id => point(f, mix64(seed ^ 0x7a11dL), id)).filter(finite(_))
        else ided.filter(p => Selection.isValidation(seed, p._1, phi)).map(_._2)
      val (nTr, _, mins, maxs) = hull(train, d)
      val phin = valid.count
      val (r, kK, aDepth) = ExactRootBox.rootOf(root, mins, maxs)
      val cap = capOf(nTr)
      // the depth from the ROOT box, for every paving: under a split rule depth L no longer puts every cell at the unit
      // scale, but a cell of depth h keeps the volume vol(R) 2^-h, so t0 and t0r cells of one depth have one volume
      val depth = r.unitDepth + math.ceil(c * math.log(nTr.toDouble) / math.log(2)).toInt
      // s* on a paving: the walk W(0) of the depth-`depth` labels (one depth, so numeric order is the left-right order)
      def sStarOf(lb: PavingLabeller): Vector[(BigInt, Long)] = train.flatMap(x => lb(x).map(l => (l, 1L)))
        .reduceByKey(_ + _).sortByKey(ascending = true, numPartitions = 1)
        .mapPartitions(it => MergeWalk.walk(it, cap, 0).outputs.iterator).collect.toVector
      def kappaOf(lb: PavingLabeller, sS: Vector[(BigInt, Long)]): Map[BigInt, Long] = {
        val loc = sc.broadcast(new Selection.LabelLocator(sS.map(_._1)))
        val kp = valid.flatMap(x => lb(x)).map(l => (loc.value.locate(l), 1L)).reduceByKey(_ + _).collect.toMap
        loc.destroy()
        kp
      }
      val lab = r.labeller(depth)
      val sStar = sStarOf(lab)
      val kappa = kappaOf(lab, sStar)
      val mcSeed = mix64(seed + 0x5eedL)
      val (m0, _) = monteCarloL1(sc, f, LeafHistogram.fromCounts(r, sStar.toMap, nTr), transformed = false, mcSeed,
        draws, mcParts)
      val valOutside = phin - kappa.values.sum // validation points outside R: no label, counted in phin only
      val internalSize = Backtrack.internalNodes(sStar).size
      val nc = Selection.completionOf(sStar).length
      out("check" -> "base", "truth" -> spec, "n" -> n, "seed" -> seed, "root" -> root, "K" -> kK, "aDepth" -> aDepth,
        "train" -> nTr, "phin" -> phin,
        "valOutside" -> valOutside, "L" -> r.unitDepth, "depth" -> depth, "cap" -> cap, "leaves" -> sStar.length,
        "internal" -> internalSize, "completion" -> nc, "L1" -> m0.mean, "se" -> m0.stdErr, "secs" -> secs)
      recs += ((spec, n, "s*", m0.mean, m0.mean, true))
      out(Seq[(String, Any)]("check" -> "sides", "truth" -> spec, "n" -> n, "seed" -> seed, "est" -> "t0-s*") ++
        sides(tier0Log2(r, sStar)): _*)
      // UG: the arms and, per (arm, rule, P or P_c), every floor's errors along the path (one Monte Carlo pass each);
      // armsX, the tier-1 arms (unionT1) with their volumes
      val armsU = mutable.ArrayBuffer.empty[UnionSearch.Arm]
      val armsX = mutable.ArrayBuffer.empty[(UnionSearch.Arm, XSelection.XVol)]
      var cutRef: Option[CutHistogram] = None // t0h-s*, the union's paired comparator beside t0-s* (tiers=1)
      val errsU = mutable.HashMap.empty[(String, String, Boolean), Array[(Array[Double], Array[Double])]]
      val esU = floorsU.map(_.e).toArray
      // T1 (XSelection): the gap search in x-space per rule and path on one x-space estimate (est without "-s*": a tier-1
      // estimate through its maps, or t0h through RootGeom), its errors along the path in ONE Monte Carlo pass; with
      // unionT1 the estimate is also an arm of the union
      def selectOnX(est: String, geom: XSelection.XGeom, box: XBox, sS: Vector[(BigInt, Long)], guard: Int = 0,
                    gate: Long = -1L): Unit = {
        val loc = sc.broadcast((new Selection.LabelLocator(sS.map(_._1)), geom.labeller(depth), box))
        val kap = valid.flatMap { x => val (lc, lb, bx) = loc.value; if (bx.contains(x)) Some((lc.locate(lb(x)), 1L)) else None }
          .reduceByKey(_ + _).collect.toMap
        loc.destroy()
        val vol = new XSelection.XVol(geom, box)
        val ln2 = math.log(2)
        for (rule <- rules; atomic <- Seq(false, true) if paths(if (atomic) "Pc" else "P")) {
          val states = Backtrack.steps(sS, rule, atomic).steps.length + 1
          val dbar = Selection.dbarFor(states, phin)
          val ts = System.nanoTime
          val xs = XSelection.search(sS, kap, vol, nTr, phin, rule, k, xi, eps0, dbar, atomic)
          val searchSec = (System.nanoTime - ts) / 1e9
          val res = xs.res
          val hat = Backtrack.stateLeaves(sS, res.path, res.thetaHat)
          // every union floor's errors in the same pass (u_B: uniform on the box); the search record keeps e = 0
          val all = xPathErrorsFloors(sc, f, geom, box, depth, sS, res.path, nTr, mcSeed, draws, mcParts,
            if (unionFloorX) esU else Array(0.0))
          if (unionT1) errsU((est, rule.toString, atomic)) = all
          val (errs, ses) = all(0)
          val tMin = errs.indices.minBy(t => errs(t))
          val bound = 3 * (1 + xi) * errs(tMin) + 3 * eps0 + 4 * dbar
          val holds = errs(res.thetaHat) <= bound
          allSettled &&= res.settled
          allHold &&= holds
          val pathName = if (atomic) "Pc" else "P"
          out("check" -> "search", "est" -> est, "space" -> "x", "truth" -> spec, "n" -> n, "seed" -> seed,
            "rule" -> rule.toString, "path" -> pathName, "states" -> states, "arc" -> xs.totalArc(nTr), "dbar" -> dbar,
            "rounds" -> res.rounds, "scored" -> res.u.length, "thetaHat" -> res.thetaHat, "leaves" -> hat.size,
            "L1" -> errs(res.thetaHat), "se" -> ses(res.thetaHat), "minErr" -> errs(tMin), "argMin" -> tMin, "s0L1" -> errs(0),
            "bound" -> bound, "boundHolds" -> holds, "settled" -> res.settled, "floatSame" -> (res.floatWinner == res.thetaHat),
            "epsFp" -> res.epsFp, "searchSecs" -> searchSec, "secs" -> secs)
          recs += ((spec, n, est + ":" + rule.toString.take(6) + "-" + pathName, errs(res.thetaHat), errs(tMin), holds))
          out(Seq[(String, Any)]("check" -> "sides", "truth" -> spec, "n" -> n, "seed" -> seed,
            "est" -> (est + "-hat-" + rule.toString.take(6) + "-" + pathName)) ++
            sides(hat.toSeq.map { case (v, cnt) => (geom.xWidths(v, box).map(w => math.log(w.toDouble) / ln2), cnt) }): _*)
        }
        // a rule arm carries its guard and gate ( on the held wiring); the map-only arms keep 0 and -1
        if (unionT1) armsX += ((UnionSearch.Arm(est, geom.paving, sS, kap, guard, gate), vol))
      }
      // the pair screen on the training points (the fitting fraction only), delta = n'^-2 over all pairs
      if (screen) {
        val head = Seq[(String, Any)]("check" -> "pair-screen", "truth" -> spec, "n" -> n, "seed" -> seed)
        if (d < 2) out(head :+ ("skipped" -> "d = 1: no pair"): _*)
        else if (nTr < 2) out(head :+ ("skipped" -> s"n' = $nTr: no tube at delta = 1"): _*)
        else if (nTr > 2000000L) out(head :+ ("skipped" -> s"n' = $nTr > 2e6: the screen collects the points on the driver"): _*)
        else {
          val ts = System.nanoTime
          val res = PairScreen.screen(train.collect, screenM, screenPerms, screenAlpha, 1.0 / (nTr.toDouble * nTr),
            mix64(seed ^ 0x5c3eeL))
          val sSec = (System.nanoTime - ts) / 1e9
          res.foreach(p => out(head ++ p.fields ++ Seq("screenTotalSecs" -> sSec, "secs" -> secs): _*))
        }
      }
      if (tiers("1")) {
        // tier 0 on tier 1's support (review (1)): the same s*, its heights cut by the training hull
        val cut0 = new CutHistogram(r, XBox.hull(mins, maxs), sStar.toMap, nTr)
        val m0h = monteCarloLogL1(sc, f, cut0.logHeightAt _, cut0.mass, mcSeed, draws, mcParts)
        out("check" -> "base-hull", "truth" -> spec, "n" -> n, "seed" -> seed, "L1" -> m0h.mean, "se" -> m0h.stdErr,
          "tier0L1" -> m0.mean, "secs" -> secs)
        recs += ((spec, n, "t0h-s*", m0h.mean, m0h.mean, true))
        out(Seq[(String, Any)]("check" -> "sides", "truth" -> spec, "n" -> n, "seed" -> seed, "est" -> "t0h-s*") ++
          sides(sStar.map { case (v, cnt) => (cut0.log2Widths(v), cnt) }): _*)
        cutRef = Some(cut0)
        //: t0h's path, searched in x-space on the hull-cut heights, and an arm of the union with unionT1. It enters
        // armsX before the tier-1 arms, so an exact Delta tie between a t0h state and a tier-1 state goes to t0h (the index
        // tie rule; XSelectionSpec puts t0h last)
        if (t1Select) selectOnX("t0h", new XSelection.RootGeom(r), cut0.box, sStar)
        // t1=true needs every axis's closed-form marginal CDF; ecdf and true hold a knot per training point (ecdfMax)
        val trueCdfs = (0 until d).map(f.marginalCdf)
        def usable(b: String): Option[String] =
          if ((b == "ecdf" || b == "true") && nTr > ecdfMax) Some(s"n' = $nTr > ecdfMax $ecdfMax: a knot per point")
          else if (b == "true" && trueCdfs.exists(_.isEmpty)) Some("the truth has no closed-form marginal CDF on some axis")
          else None
        for (b <- t1Builders; why <- usable(b))
          out("check" -> "tier1", "builder" -> b, "role" -> role(b), "truth" -> spec, "n" -> n, "seed" -> seed, "skipped" -> why)
        for (b <- t1Builders if usable(b).isEmpty) {
          // tier 1: per-axis maps, y = T(x) labelled in [0, 1)^d at tier 0's depth (the same total depth for both tiers),
          // s* at the same count limit, x-heights on the cells cut by the training hull (XBox.hull; cut by R,
          // ebsel-tiers-d2b, tier 1's edge cells spread their counts over the empty x-volume between the hull and R).
          // levels: T_fit through the order statistics at AxisMap.levels (exact: a distributed sort; the stand-in).
          // taut: T1a, the taut string in the DKW tube of each axis (TautString; the sorted axis collected on the driver);
          // an axis whose atom the tube refuses falls back to the levels map on its own (mapOrLevels, DR2).
          // "axes": the builder of each axis, T0 on a degenerate one.
          val t1 = System.nanoTime
          val (maps, fitKnots, axes) = b match {
            case "levels" =>
              val lv = AxisMap.levels(nTr, cap)
              val rks = lv.map(p => AxisMap.rankAt(p, nTr))
              val rkB = sc.broadcast(rks.toSet)
              val ms = new AxisMaps(Array.tabulate(d) { j =>
                val got = train.map(_(j)).sortBy(identity, ascending = true, numPartitions = genParts).zipWithIndex
                  .filter { case (_, i) => rkB.value.contains(i + 1) }.collect.map { case (v, i) => (i + 1, v) }.toMap
                AxisMap.fromLevels(rks.map(got), lv)
              })
              rkB.destroy()
              (ms, Vector.fill(d)(lv.length), Vector.tabulate(d)(j => if (mins(j) == maxs(j)) "T0" else "levels"))
            case "ecdf" | "true" =>
              // the empirical CDF at every distinct value, or the truth's marginal CDF at the same abscissae
              val ms = Array.tabulate(d) { j =>
                val col = train.map(_(j)).sortBy(identity, ascending = true, numPartitions = genParts).collect
                (if (b == "ecdf") AxisMap.ecdf(col) else AxisMap.fromCdf(col, trueCdfs(j).get),
                  col.map(x => if (x == 0.0) 0.0 else x).distinct.length) // -0.0 is 0.0, one knot
              }
              (new AxisMaps(ms.map(_._1)), ms.map(_._2).toVector,
                Vector.tabulate(d)(j => if (mins(j) == maxs(j)) "T0" else b))
            case "mde" =>
              // T1b: per axis its own one-dimensional s* on the training points (the axis's root by the run's root option,
              // depth L_1 + ceil(c log2 n'), the same count limit), its CDF the map (AxisMap.fromLeaves: knots at the
              // leaves' exact dyadic edges, ordinates cumulative counts over n'); T0 on a degenerate axis
              val dPrime = math.ceil(c * math.log(nTr.toDouble) / math.log(2)).toInt
              val ms = Array.tabulate(d) { j =>
                if (mins(j) == maxs(j)) (AxisMap.t0Map, 0, "T0")
                else {
                  val (r1, _, _) = ExactRootBox.rootOf(root, Array(mins(j)), Array(maxs(j)))
                  val lb1 = r1.labeller(r1.unitDepth + dPrime)
                  val s1 = train.flatMap(x => lb1(Array(x(j))).map(l => (l, 1L))).reduceByKey(_ + _)
                    .sortByKey(ascending = true, numPartitions = 1)
                    .mapPartitions(it => MergeWalk.walk(it, cap, 0).outputs.iterator).collect.toVector
                  val (kx, ky) = AxisMap.cdfKnots(r1, s1)
                  (AxisMap.fromFitDyadic(kx, ky), kx.length, "mde")
                }
              }
              (new AxisMaps(ms.map(_._1)), ms.map(_._2).toVector, ms.map(_._3).toVector)
            case _ =>
              require(nTr <= 4000000L, s"EBSelect: t1=taut collects each sorted axis on the driver; n' = $nTr > 4e6")
              val ms = Array.tabulate(d) { j =>
                TautString.mapOrLevels(train.map(_(j)).sortBy(identity, ascending = true, numPartitions = genParts).collect, cap)
              }
              t1Fallbacks += ms.count(_._3 == "levels")
              (new AxisMaps(ms.map(_._1)), ms.map(_._2).toVector, ms.map(_._3).toVector)
          }
          val est = t1Prefix(b) + "-s*"
          val labY = maps.labeller(depth)
          val sY = train.map(x => (labY(x), 1L)).reduceByKey(_ + _).sortByKey(ascending = true, numPartitions = 1)
            .mapPartitions(it => MergeWalk.walk(it, cap, 0).outputs.iterator).collect.toVector
          val hist = new XHistogram(maps, XBox.hull(mins, maxs), sY.toMap, nTr)
          val e1 = monteCarloXL1(sc, f, hist, mcSeed, draws, mcParts)
          out("check" -> "tier1", "builder" -> b, "role" -> role(b), "axes" -> axes.mkString("/"), "fallbacks" -> axes.count(_ == "levels" && b == "taut"),
            "truth" -> spec, "n" -> n, "seed" -> seed, "fitKnots" -> fitKnots.mkString("/"),
            "knots" -> maps.maps.map(_.xs.length).max, "depth" -> depth, "cap" -> cap, "leaves" -> sY.length,
            "atoms" -> sY.count(_._2 > cap), "tier0Atoms" -> sStar.count(_._2 > cap), "L1" -> e1.mean, "se" -> e1.stdErr,
            "tier0L1" -> m0.mean, "tier0HullL1" -> m0h.mean, "fitSecs" -> (System.nanoTime - t1) / 1e9, "secs" -> secs)
          recs += ((spec, n, est, e1.mean, e1.mean, true))
          val ln2 = math.log(2)
          out(Seq[(String, Any)]("check" -> "sides", "truth" -> spec, "n" -> n, "seed" -> seed, "est" -> est, "role" -> role(b)) ++
            sides(sY.map { case (v, cnt) => (maps.xWidths(v, hist.box).map(w => math.log(w.toDouble) / ln2), cnt) }): _*)
          if (t1Select && b != "true") selectOnX(t1Prefix(b), new XSelection.MapGeom(maps), hist.box, sY)
          // t1ar (rung (i) after tier 1): the split rule fitted on the y-points in [0, 1)^d, per (g, z2); yCell, the labels
          // and the x-widths read the rule through the maps' paving
          for (g <- guardsT1; z2 <- z2s) {
            val estR = s"${t1Prefix(b)}r${g}z$z2-s*"
            val tf = System.nanoTime
            val idxY = new AxisMaps(maps.maps, RuleTree.empty(maps.cube)).labeller(depth)
            val axisRule = AxisRule.fit(train.map(x => idxY.indices(x)), maps.cube, cap, depth, g, z2, axisLocal)
            val fitSec = (System.nanoTime - tf) / 1e9
            val mapsR = new AxisMaps(maps.maps, axisRule)
            val labR = mapsR.labeller(depth)
            val sR = train.map(x => (labR(x), 1L)).reduceByKey(_ + _).sortByKey(ascending = true, numPartitions = 1)
              .mapPartitions(it => MergeWalk.walk(it, cap, 0).outputs.iterator).collect.toVector
            val histR = new XHistogram(mapsR, XBox.hull(mins, maxs), sR.toMap, nTr)
            val eR = monteCarloXL1(sc, f, histR, mcSeed, draws, mcParts)
            out("check" -> "tier1-rule", "est" -> estR, "builder" -> b, "role" -> role(b), "truth" -> spec, "n" -> n, "seed" -> seed,
              "g" -> g, "z2" -> z2, "entries" -> axisRule.entries.size, "offDefault" -> axisRule.offDefault,
              "leaves" -> sR.length, "atoms" -> sR.count(_._2 > cap), "L1" -> eR.mean, "se" -> eR.stdErr,
              "tier1L1" -> e1.mean, "fitSecs" -> fitSec, "secs" -> secs)
            recs += ((spec, n, estR, eR.mean, eR.mean, true))
            out(Seq[(String, Any)]("check" -> "sides", "truth" -> spec, "n" -> n, "seed" -> seed, "est" -> estR, "role" -> role(b)) ++
              sides(sR.map { case (v, cnt) => (mapsR.xWidths(v, histR.box).map(w => math.log(w.toDouble) / ln2), cnt) }): _*)
            if (t1Select && b != "true") selectOnX(estR.stripSuffix("-s*"), new XSelection.MapGeom(mapsR), histR.box, sR, g, z2)
          }
        }
      }
      // the gap search per backtrack rule and path on one estimate's s* and kappa*; est t0 keeps its record names
      def selectOn(est: String, pav: Paving, sS: Vector[(BigInt, Long)], kap: Map[BigInt, Long]): Unit = {
        val tag = if (est == "t0") "" else est + ":"
        val ncS = Selection.completionOf(sS).length
        val minP = mutable.HashMap.empty[String, Double]
        for (rule <- rules; atomic <- Seq(false, true) if paths(if (atomic) "Pc" else "P")) {
          val tb = System.nanoTime
          val states = Backtrack.steps(sS, rule, atomic).steps.length + 1
          val buildSec = (System.nanoTime - tb) / 1e9
          val dbar = Selection.dbarFor(states, phin)
          val ts = System.nanoTime
          val res = Selection.search(sS, kap, nTr, phin, depth, rule, k, xi, eps0, dbar, atomic, fast)
          val searchSec = (System.nanoTime - ts) / 1e9
          val hat = Backtrack.stateLeaves(sS, res.path, res.thetaHat)
          val (errs, ses) =
            if (!union) pathErrors(sc, f, pav, depth, sS, res.path, nTr, mcSeed, draws, mcParts)
            else {
              val all = pathErrorsFloors(sc, f, pav, depth, sS, res.path, nTr, mcSeed, draws, mcParts, esU)
              errsU((est, rule.toString, atomic)) = all
              all(0)
            }
          val tMin = errs.indices.minBy(t => errs(t))
          val bound = 3 * (1 + xi) * errs(tMin) + 3 * eps0 + 4 * dbar
          val holds = errs(res.thetaHat) <= bound
          if (!atomic) minP(rule.toString) = errs(tMin)
          val gap = if (atomic) minP.get(rule.toString).map(p => f"${errs(tMin) - p}%.5f").getOrElse("-") else "-"
          allSettled &&= res.settled
          allHold &&= holds
          val pathName = if (atomic) "Pc" else "P"
          out("check" -> "search", "est" -> est, "truth" -> spec, "n" -> n, "seed" -> seed, "rule" -> rule.toString,
            "path" -> pathName, "states" -> states, "arc" -> res.totalArc(nTr), "dbar" -> dbar, "rounds" -> res.rounds,
            "scored" -> res.u.length, "thetaHat" -> res.thetaHat, "leaves" -> hat.size, "L1" -> errs(res.thetaHat),
            "se" -> ses(res.thetaHat), "minErr" -> errs(tMin), "argMin" -> tMin, "bound" -> bound, "boundHolds" -> holds,
            "minGapToP" -> gap, "settled" -> res.settled, "floatSame" -> (res.floatWinner == res.thetaHat),
            "epsFp" -> res.epsFp, "buildSecs" -> buildSec, "searchSecs" -> searchSec,
            "cost" -> BigInt(res.u.length).pow(3) * ncS, "secs" -> secs)
          recs += ((spec, n, tag + rule.toString.take(6) + "-" + pathName, errs(res.thetaHat), errs(tMin), holds))
          out(Seq[(String, Any)]("check" -> "sides", "truth" -> spec, "n" -> n, "seed" -> seed,
            "est" -> (est + "-hat-" + rule.toString.take(6) + "-" + pathName)) ++ sides(tier0Log2(pav, hat.toSeq)): _*)
        }
      }
      selectOn("t0", r, sStar, kappa)
      armsU += UnionSearch.Arm("t0", r, sStar, kappa)
      // t0r (rung (i)): tier 0 under the split rule fitted on the training points, per (g, z2), on the same root, depth
      // and count limit: s*, kappa* and the search read labels and counts only, so they run unchanged
      for (g <- guards; z2 <- z2s) {
        val est = s"t0r${g}z$z2"
        val tf = System.nanoTime
        val idx0 = RuleTree.empty(r).labeller(depth)
        val axisRule = AxisRule.fit(train.flatMap(x => idx0.indices(x)), r, cap, depth, g, z2, axisLocal)
        val fitSec = (System.nanoTime - tf) / 1e9
        val labR = axisRule.labeller(depth)
        val sR = sStarOf(labR)
        val kR = kappaOf(labR, sR)
        val (mR, _) = monteCarloL1(sc, f, LeafHistogram.fromCounts(axisRule, sR.toMap, nTr), transformed = false, mcSeed,
          draws, mcParts)
        out("check" -> "base-rule", "est" -> est, "truth" -> spec, "n" -> n, "seed" -> seed, "g" -> g, "z2" -> z2,
          "entries" -> axisRule.entries.size, "offDefault" -> axisRule.offDefault, "leaves" -> sR.length,
          "atoms" -> sR.count(_._2 > cap), "L1" -> mR.mean, "se" -> mR.stdErr, "tier0L1" -> m0.mean, "fitSecs" -> fitSec,
          "secs" -> secs)
        recs += ((spec, n, est + "-s*", mR.mean, mR.mean, true))
        out(Seq[(String, Any)]("check" -> "sides", "truth" -> spec, "n" -> n, "seed" -> seed, "est" -> (est + "-s*")) ++
          sides(tier0Log2(axisRule, sR)): _*)
        selectOn(est, axisRule, sR, kR)
        armsU += UnionSearch.Arm(est, axisRule, sR, kR, g, z2)
      }
      // UG: every arm's paths (rules x P/P_c x floors) searched under ONE Dbar from their total state count N, then one
      // MDE over U, the union of their scored states, on the overlay of the arms' completions (Cor-UnionSearch)
      if (union) {
        // tier-0 arms in armsU by construction; tier-1 arms (unionT1) from estimators only: t1t, an ORACLE, is never a
        // candidate (MUST)
        require(armsU.forall(a => a.name == "t0" || a.name.startsWith("t0r")), "EBSelect: a union arm that is not tier 0")
        require(armsX.forall(a => !a._1.name.startsWith("t1t")), "EBSelect: an oracle arm in the union")
        val armsAll = (armsU ++ armsX.map(_._1)).toVector
        val xg = armsX.indices.map(i => (armsU.length + i) -> armsX(i)._2).toMap
        // a tier-0 arm takes every floor (u on R); an x-space arm takes them only with unionFloorX (u_B on the box; ruled
        // order item 3), else e = 0 alone, as before the x-space floors
        val specsU = (for (a <- armsAll.indices; rule <- rules; atomic <- Seq(false, true) if paths(if (atomic) "Pc" else "P");
                           fl <- (if (xg.contains(a) && !unionFloorX) Seq(Selection.Floor.Zero) else floorsU))
          yield UnionSearch.PathSpec(a, rule, atomic, fl)).toVector
        // the fusion report (FFReport), from the training points' paths: the distinct functions among the N states, before
        // the search, so unionDedup can take their count as N in Dbar; a failed report fails a unionDedup run only
        val tk = System.nanoTime
        val ff = scala.util.Try {
          val rep = new FFReport(armsAll, xg, specsU)
          (rep, rep.distinct(specsU.indices.flatMap(m => (0 until rep.states(m)).map(t => (m, t)))))
        }
        require(!unionDedup || ff.isSuccess, s"EBSelect: unionDedup needs the fusion report, which failed: ${ff.failed.map(_.toString).getOrElse("")}")
        // the overlay candidate (unionOverlay) is one more distinct function: counted in N and in nDbar
        val nDbarU = if (unionDedup) Some(ff.get._2.toLong + ovExtra) else None
        val keySec0 = (System.nanoTime - tk) / 1e9
        val ts = System.nanoTime
        val (nU, dbarU, resU) =
          if (xg.isEmpty) UnionSearch.searchPaths(armsU, specsU, nTr, phin, depth, k, xi, eps0, fast, nDbarU, ovExtra)
          else XSelection.searchPaths(armsAll, xg, specsU, nTr, phin, depth, k, xi, eps0, fast, nDbarU, ovExtra)
        val searchSec = (System.nanoTime - ts) / 1e9
        def errOf(m: Int): (Array[Double], Array[Double]) = {
          val s = specsU(m)
          errsU((armsAll(s.arm).name, s.rule.toString, s.atomic))(floorsU.indexOf(s.floor))
        }
        // the report's fields: distinctN (the functions among the N states), distinctU (among U, the scored states),
        // shared (per pair of arms of one geometry, the key sets both reach); nDbar, the N that Dbar took
        val tk2 = System.nanoTime
        val ffFields: Seq[(String, Any)] = ff.flatMap { case (rep, dN) =>
          scala.util.Try(Seq[(String, Any)]("distinctN" -> dN,
            "distinctU" -> rep.distinct(specsU.indices.flatMap(m => resU(m).u.map(t => (m, t)))), "shared" -> rep.shared))
        } match {
          case scala.util.Success(fs) => fs
          case scala.util.Failure(e) => Seq("keyError" -> e.toString)
        }
        val base = Seq[(String, Any)]("check" -> "union", "truth" -> spec, "n" -> n, "seed" -> seed,
          "arms" -> armsAll.map(_.name).mkString("/"), "tier1Arms" -> armsX.length, "paths" -> specsU.length, "N" -> nU,
          "dbar" -> dbarU, "floors" -> floorsU.map(_.e).mkString("/"), "scored" -> resU.map(_.u.length).sum) ++ ffFields ++
          Seq[(String, Any)]("unionDedup" -> unionDedup, "nDbar" -> nDbarU.getOrElse(nU),
            "keySecs" -> (keySec0 + (System.nanoTime - tk2) / 1e9))
        val (candsAll, qExp) = UnionSearch.candidates(armsAll, specsU, resU, nTr)
        val cands = UnionSearch.distinct(candsAll) // one copy of each function per arm (review)
        val ps = UnionSearch.PathSums.of(armsAll, specsU, resU, nTr)
        // the overlay, its validation counts and the scan: UnionSearch's with tier-0 arms only (every number as before),
        // XSelection's with tier-1 arms (the overlay over R, tier 1 at 0 outside B_n)
        val tf = System.nanoTime
        // with unionOverlay the candidates gain the overlay's empirical histogram LAST (an exact tie goes to a path's state),
        // its training counts from one more pass over the training points (all in R), and its histogram for the errors
        val prep: Either[String, (Int, Double, Double, () => UnionSearch.Decision, Array[UnionSearch.Cand], Option[OverlayHistogram])] = try {
          if (xg.isEmpty) {
            val ov = UnionSearch.overlay(r, armsU, unionMaxCells)
            val overlaySec = (System.nanoTime - tf) / 1e9
            val kapO = UnionSearch.kappaOf(sc, valid, armsU, depth, ov)
            require(kapO.sum == kappa.values.sum, "EBSelect: the overlay's validation counts are not t0's")
            val (candsS, ovH) = if (!unionOverlay) (cands, None) else {
              val trO = UnionSearch.kappaOf(sc, train, armsU, depth, ov)
              val logR = r.sideExp.sum
              val lh = ov.cellOf.map { case (t, o) => t -> (if (trO(o) == 0L) Double.NegativeInfinity
                else math.log(trO(o).toDouble / nTr) - (logR - ov.h(o)) * math.log(2)) }
              val (l, c, i) = (armsU.map(_.pav.labeller(depth)).toArray,
                armsU.map(a => new Selection.LabelLocator(a.stored.map(_._1))).toArray, armsU.map(_.compIndex).toArray)
              (cands :+ UnionSearch.overlayCand(ov, trO, qExp, nTr),
                Some(new OverlayHistogram((y: Array[Double]) => UnionSearch.tupleOf(l, c, i, y), lh)))
            }
            val scoring = new UnionSearch.Scoring(ov, kapO, phin, nTr, qExp, candsS, armsU.map(_.comp.length).toArray, ps)
            Right((ov.size, scoring.cost, overlaySec, () => UnionSearch.select(sc, scoring, mcParts), candsS, ovH))
          } else {
            val ov = XSelection.overlay(r, armsAll, xg, unionMaxCells)
            val overlaySec = (System.nanoTime - tf) / 1e9
            val loc = XSelection.locate(armsAll, xg, depth)
            val kapO = XSelection.kappaOf(sc, valid, loc, ov)
            require(kapO.sum == kappa.values.sum, "EBSelect: the overlay's validation counts are not t0's")
            val (candsS, ovH) = if (!unionOverlay) (cands, None) else {
              val trO = XSelection.kappaOf(sc, train, loc, ov)
              val lh = ov.cellOf.map { case (t, o) => t -> (if (trO(o) == 0L) Double.NegativeInfinity
                else math.log(trO(o).toDouble / nTr) - math.log(ov.vol(o).toDouble)) }
              (cands :+ XSelection.overlayCand(ov, trO, nTr), Some(new OverlayHistogram((y: Array[Double]) => loc.tuple(y), lh)))
            }
            val scoring = XSelection.scoring(r, armsAll, xg, ov, kapO, phin, nTr, qExp, candsS, ps)
            Right((ov.size, scoring.cost, overlaySec, () => XSelection.select(sc, scoring, mcParts), candsS, ovH))
          }
        } catch { case e: UnionSearch.OverlayTooLarge => Left(e.getMessage) }
        prep match {
          case Left(why) =>
            unionSkips += 1
            out(base ++ Seq("skipped" -> why, "secs" -> secs): _*)
          case Right((ovSize, cost, overlaySec, run, candsS, ovH)) =>
            val more = Seq[(String, Any)]("candidates" -> candsAll.length, "distinct" -> cands.length,
              "overlayCand" -> unionOverlay, "overlay" -> ovSize, "cost" -> cost, "overlaySecs" -> overlaySec)
            if (cost > unionMaxCost) {
              unionSkips += 1
              out(base ++ more ++ Seq("skipped" -> s"cost $cost > unionMaxCost $unionMaxCost", "secs" -> secs): _*)
            } else {
              val tc = System.nanoTime
              val dec = run()
              val scoreSec = (System.nanoTime - tc) / 1e9
              val hatC = candsS(dec.thetaHat)
              val isOv = hatC.arm < 0 // the overlay's empirical histogram (unionOverlay)
              // its error by Monte Carlo on the shared draws (mass 1): a candidate's error beside the paths' states
              val ovErr = ovH.map(h => monteCarloLogL1(sc, f, h.logHeightAt _, 1.0, mcSeed, draws, mcParts))
              val hatSpec = if (isOv) null else specsU(hatC.path)
              val hatArm = if (isOv) null else armsAll(hatSpec.arm)
              val (hatL1, hatSe) =
                if (isOv) (ovErr.get.mean, ovErr.get.stdErr) else { val (es, ss) = errOf(hatC.path); (es(hatC.t), ss(hatC.t)) }
              // Thm-Certified's bound against the best state of EVERY path, scored or not (Cor-UnionSearch), claimed only
              // when every path's gap search settled (review (c)); at the run's delta = 0.05 (the searches'
              // Dbar) and, labelled apart, at the book's Dbar_n = sqrt(log(2 N^2 n^2) / (2 phi n)), delta = n^-2
              val (pathMin, minPath) = specsU.indices.map(m => (errOf(m)._1.min, m)).minBy(_._1)
              val minErr = ovErr.map(e => math.min(pathMin, e.mean)).getOrElse(pathMin)
              val minName = if (ovErr.exists(_.mean < pathMin)) "overlay" else specsU(minPath).name(armsAll)
              val dbarBook = math.sqrt(math.log(2.0 * nU.toDouble * nU.toDouble * n.toDouble * n.toDouble) / (2.0 * phin))
              val bound = 3 * (1 + xi) * minErr + 3 * eps0 + 4 * dbarU
              val boundBook = 3 * (1 + xi) * minErr + 3 * eps0 + 4 * dbarBook
              val settled = resU.forall(_.settled)
              val holds = settled && hatL1 <= bound
              def claim(ok: Boolean): Any = if (settled) ok else "not claimed: a path is unsettled"
              // extended (a reviewer, 2026-12-05): theta_hat's error minus t0-s*'s and t0h-s*'s, PAIRED on the shared
              // draws (mean and se of the per-draw difference); its mean is errs(thetaHat) - the base (base-hull) L1 up to
              // the order of the float sums
              val hatLeaves =
                if (isOv) Seq.empty[(BigInt, Long)] else Backtrack.stateLeaves(hatArm.stored, resU(hatC.path).path, hatC.t).toSeq
              val (hatH, hatMass): (Array[Double] => Double, Double) =
                if (isOv) (ovH.get.logHeightAt _, 1.0)
                else xg.get(hatSpec.arm) match {
                  case Some(g) => val hh = new XStateHistogram(g.geom, g.box, hatLeaves.toMap, nTr, hatSpec.floor.e); (hh.logHeightAt _, hh.mass)
                  case None => val hh = new StateHistogram(hatArm.pav, hatLeaves.toMap, nTr, hatSpec.floor.e); (hh.logHeightAt _, hh.mass)
                }
              val t0H = new StateHistogram(r, sStar.toMap, nTr, 0.0)
              val dT0 = pairedLogL1(sc, f, hatH, hatMass, t0H.logHeightAt _, t0H.mass, mcSeed, draws, mcParts)
              val dT0h = cutRef.map(c => pairedLogL1(sc, f, hatH, hatMass, c.logHeightAt _, c.mass, mcSeed, draws, mcParts))
              //: t0h-s* (t0h's state 0) is scored, so the union's least error covers it on the shared draws
              val t0hS0 = errsU.collectFirst { case ((nm, _, _), all) if nm == "t0h" => all(0)._1(0) }
              val t0hScored = candsAll.exists(c => armsAll(c.arm).name == "t0h" && c.t == 0)
              val t0hFields: Seq[(String, Any)] = t0hS0.toSeq.flatMap(s0 => Seq("t0hS0L1" -> s0,
                "coversT0h" -> (minErr <= s0 + 1e-12), "t0hScored" -> t0hScored)) ++
                dT0h.toSeq.flatMap(m => Seq("dT0h" -> m.mean, "dT0hSe" -> m.stdErr))
              // the selected state's encoding (its cost, for the cost theorem, the (ac)): pi, its cells; its
              // canonical code's symbols and bits (Lem-CanonicalTree (iv)); its keys' bits, sum_j l_j over the cells; the
              // code's least guard
              val enc: Seq[(String, Any)] = if (isOv) Seq("pi" -> ovSize) // the overlay's cells, no path's tree
                else ff.flatMap(x => scala.util.Try(x._1.encoding(hatC.path, hatC.t))) match {
                  case scala.util.Success(can) => Seq("pi" -> can.cells, "codeSymbols" -> can.symbols,
                    "codeBits" -> math.ceil(can.bits).toLong, "keyBits" -> can.keyBits, "codeGuard" -> can.guard)
                  case scala.util.Failure(e) => Seq("codeError" -> e.toString)
                }
              val ovFields: Seq[(String, Any)] = ovErr.toSeq.flatMap(e => Seq("ovL1" -> e.mean, "ovSe" -> e.stdErr))
              allSettled &&= settled
              if (settled) allHold &&= holds
              out(base ++ more ++ enc ++ Seq[(String, Any)]("arm" -> (if (isOv) "overlay" else hatArm.name),
                "g" -> (if (isOv) 0 else hatArm.guard), "z2" -> (if (isOv) -1L else hatArm.z2),
                "rule" -> (if (isOv) "-" else hatSpec.rule.toString), "path" -> (if (isOv) "-" else if (hatSpec.atomic) "Pc" else "P"),
                "e" -> (if (isOv) 0.0 else hatSpec.floor.e),
                "thetaHat" -> hatC.t, "L1" -> hatL1, "se" -> hatSe, "minErr" -> minErr,
                "minPath" -> minName, "bound" -> bound, "boundHolds" -> claim(holds),
                "dbarBook" -> dbarBook, "boundBook" -> boundBook, "boundBookHolds" -> claim(hatL1 <= boundBook),
                "settled" -> settled, "floatSame" -> (dec.floatWinner == dec.thetaHat), "candSet" -> dec.cand.length,
                "epsB" -> dec.epsB, "exactOps" -> dec.exactOps, "dT0" -> dT0.mean, "dT0Se" -> dT0.stdErr) ++ t0hFields ++
                ovFields ++ Seq[(String, Any)](
                "perPath" -> (specsU.indices.map(m => f"${specsU(m).name(armsAll)}=${resU(m).u.length}/${errOf(m)._1(resU(m).thetaHat)}%.4f" +
                  (if (resU(m).settled) "" else "/UNSETTLED")) ++ ovErr.map(e => f"overlay=1/${e.mean}%.4f")).mkString(";"),
                "searchSecs" -> searchSec, "scoreSecs" -> scoreSec, "secs" -> secs): _*)
              recs += ((spec, n, "union", hatL1, minErr, holds))
              // the overlay candidate's cells are no path's leaves: its sides are not reported
              if (!isOv) {
                val hatSides = xg.get(hatSpec.arm) match {
                  case Some(g) => hatLeaves.map { case (v, cnt) => (g.geom.xWidths(v, g.box).map(w => math.log(w.toDouble) / math.log(2)), cnt) }
                  case None => tier0Log2(hatArm.pav, hatLeaves)
                }
                out(Seq[(String, Any)]("check" -> "sides", "truth" -> spec, "n" -> n, "seed" -> seed, "est" -> "union-hat") ++
                  sides(hatSides): _*)
              }
            }
        }
      }
    }

    // per truth and estimator, at each n: mean L1 +- se over seeds, mean least error, bounds held; slopes of log10
    println("EBSEL-RESULTS-BEGIN")
    for (((t, w), rs) <- recs.groupBy(r => (r._1, r._3)).toVector.sortBy(_._1)) {
      val g = rs.groupBy(_._2).toVector.sortBy(_._1).map { case (n, x) =>
        val m = x.map(_._4).sum / x.size
        val v = x.map(r => (r._4 - m) * (r._4 - m)).sum / math.max(x.size - 1, 1) / x.size
        (math.log10(n.toDouble), m, math.sqrt(v), x.map(_._5).sum / x.size, x.count(_._6), x.size)
      }
      def slope(y: Seq[Double]): Double = {
        val mx = g.map(_._1).sum / g.size; val my = y.sum / y.size
        g.map(_._1).zip(y).map { case (a, b) => (a - mx) * (b - my) }.sum / g.map(e => (e._1 - mx) * (e._1 - mx)).sum
      }
      println(f"$t%-16s $w%-9s " + g.map(e => f"1e${e._1}%.0f ${e._2}%.4f+-${e._3}%.4f min ${e._4}%.4f ok ${e._5}/${e._6}").mkString(" | ") +
        f" | slope ${slope(g.map(e => math.log10(e._2)))}%.3f min ${slope(g.map(e => math.log10(e._4)))}%.3f")
    }
    if (tiers("1") && t1Builders.contains("taut")) println(s"EBSEL t1=taut fallbacks to the levels map: $t1Fallbacks axes")
    if (tiers("1") && t1Builders.contains("true"))
      println("EBSEL the t1t-s* and t1tr{g}z{z2}-s* rows are an ORACLE (the truth's marginal CDFs as the map): never an " +
        "estimator, never in the union")
    if (union) println(s"EBSEL union skipped (unionMaxCells, unionMaxCost): $unionSkips samples")
    println(s"EBSEL ${if (allSettled) "SETTLED" else "UNSETTLED"}, Thm-Certified's bound ${if (allHold) "HOLDS" else "FAILS"} in $secs s")
    println("EBSEL-RESULTS-END")
    spark.stop()
  }
}
