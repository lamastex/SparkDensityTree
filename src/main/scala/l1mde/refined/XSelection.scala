/*
 * SPDX-License-Identifier: Apache-2.0
 * Copyright 2026 The SparkDensityTree Authors
 *
 * T1 (the L1MDE monograph, Sec. 2 item 4, 2a; the README's row):
 * tier 1's selection in x-space, alone (search, on the x-arcs) and as union arms over the tier-0 root R, the part of R
 * outside the box B a background where every tier-1 candidate is 0 (MUST, 2026-12-04 20:50:25). Heights c /
 * (n' V_L), V_L the leaf's x-volume cut by B. Selection.scala and UnionSearch.scala are unchanged.
 * An arm of this kind reads its geometry through XGeom: MapGeom, tier 1's per-axis maps; RootGeom, t0h, tier 0's own
 * paving of R with its cells cut by B ( on the T1 tables, 2026-12-05: t0h-s* beat the union's least
 * error in 5 cells because its path was not in the union).
 * Floors (ruled order item 3): an x-space candidate's floor is uniform on the box, f_e = (1 - e) f + e u_B, so the
 * background stays 0 for it; its Yatracos sets are f's (the floored height is increasing in f's), its arcs 1 - e times
 * f's. Tier 0's floor stays uniform on R.
 * A1: the overlay's empirical histogram as a candidate (overlayCand, UnionSearch.overlayCand's on the x-space overlay):
 * s = c(o) vol(R) / vol_x(o) on overlay cell o, so it gives every overlay cell, the background included, its empirical mass.
 */
package l1mde.refined

import org.apache.spark.SparkContext
import org.apache.spark.rdd.RDD
import scala.collection.mutable
import UnionSearch.{ Arm, Cand, Decision, PathSpec, PathSums }

object XSelection {

  private def absR(r: Rational): Rational = if (r.signum < 0) Rational.Zero - r else r

  /** A point's label at one depth, for a point of the box. */
  trait XLabeller extends Serializable { def apply(x: Array[Double]): BigInt }

  /** An x-space arm's geometry: its paving, the x-cut of a node's midpoint `mid` along axis j (exact; half-open sides
    * kept), the labels of the points of the box, and a node's x-widths cut by a box. */
  sealed trait XGeom extends Serializable {
    def paving: Paving
    def cut(j: Int, mid: Rational): Rational
    def labeller(depth: Int): XLabeller
    def xWidths(v: BigInt, box: XBox): Array[Rational]
    def logXVolume(v: BigInt, box: XBox): Double = xWidths(v, box).map(w => math.log(w.toDouble)).sum
  }

  private final class MapLabeller(l: AxisLabeller) extends XLabeller { def apply(x: Array[Double]): BigInt = l(x) }

  private final class RootLabeller(l: PavingLabeller) extends XLabeller {
    def apply(x: Array[Double]): BigInt =
      l(x).getOrElse(throw new IllegalArgumentException("XSelection: a point of the box outside the root"))
  }

  /** Tier 1: the paving of y = T(x) in [0, 1)^d; a node's cut is T_j^-1 of its y-midpoint. */
  final class MapGeom(val maps: AxisMaps) extends XGeom {
    def paving: Paving = maps.paving
    def cut(j: Int, mid: Rational): Rational = maps.maps(j).inverse(mid).get
    def labeller(depth: Int): XLabeller = new MapLabeller(maps.labeller(depth))
    def xWidths(v: BigInt, box: XBox): Array[Rational] = maps.xWidths(v, box)
  }

  /** t0h: tier 0's paving of R itself (the identity map), its cells cut by the box, so the box's complement in R is the
    * background where t0h is 0, as for tier 1 (EBSelect's CutHistogram, as an arm). */
  final class RootGeom(val root: Paving) extends XGeom {
    def paving: Paving = root
    def cut(j: Int, mid: Rational): Rational = mid
    def labeller(depth: Int): XLabeller = new RootLabeller(root.labeller(depth))
    def xWidths(v: BigInt, box: XBox): Array[Rational] = {
      val s = root.subBox(v).box
      Array.tabulate(root.dim) { j =>
        val (a, b) = (Rational.of(s.corner(j)), Rational.of(s.upper(j)))
        val lo = if (a > box.lo(j)) a else box.lo(j)
        val hi = if (b < box.hi(j)) b else box.hi(j)
        if (hi > lo) hi - lo else Rational.Zero
      }
    }
  }

  /** The x-volume of every node of an x-space arm's paving, cut by the box, exact and memoised on the driver. */
  final class XVol(val geom: XGeom, val box: XBox) {
    def this(maps: AxisMaps, box: XBox) = this(new MapGeom(maps), box)
    private val cache = mutable.HashMap.empty[BigInt, Rational]
    def apply(v: BigInt): Rational = cache.getOrElseUpdate(v, geom.xWidths(v, box).foldLeft(Rational.One)(_ * _))
  }

  // ---- the arcs ----

  /** n' times the x-space L1 length of a merge of children of counts a, b and volumes va, vb. */
  def mergeArc(a: Long, b: Long, va: Rational, vb: Rational): Rational = {
    val s = va + vb
    if (s.signum == 0) Rational.Zero else Rational.of(2L) * absR(Rational.of(a) * vb - Rational.of(b) * va) / s
  }

  /** n' times the x-space L1 length of a lone-child chain of count c, from the nonempty child's volume v0 to the top's vm. */
  def chainArc(c: Long, v0: Rational, vm: Rational): Rational =
    if (vm.signum == 0) Rational.Zero else Rational.of(2L * c) * (Rational.One - v0 / vm)

  /** arcs(t): n' times the x-space arc length of the path's first t steps. */
  def xArcs(path: Backtrack.Path[BigInt], vol: BigInt => Rational): Vector[Rational] =
    path.steps.map { st =>
      val x = st.node
      if (st.nodes.length == 1) mergeArc(st.left, st.right, vol(x << 1), vol((x << 1) + 1))
      else chainArc(st.count, vol(if (st.left > 0L) x << 1 else (x << 1) + 1), vol(st.nodes.last))
    }.scanLeft(Rational.Zero)(_ + _)

  // ---- tier 1's gap search ----

  /** The search's result in Selection's form (denom the least common denominator of the exact Deltas, the scored states'
    * exact numerators 0: the rounds are in floating point) and the x-space arcs. */
  final case class XSearch(res: Selection.SearchResult[BigInt], arcs: Vector[Rational]) {
    /** The whole path's arc length in L1 units; a floored path's is 1 - e times its arcs. */
    def totalArc(nPrime: Long): Double = res.arcFactor * arcs.last.toDouble / nPrime.toDouble
  }

  /** The gap search of a tier-1 estimate in x-space: stored = the stored leaves of its s* with training counts; kappa =
    * validation counts per completion leaf for the points INSIDE the box (the others in phin only); vol = the arm's
    * volumes; dbar fixed before the validation points are read; floor e: the path of f_e = (1 - e) f_t + e u_B. */
  def search(stored: Seq[(BigInt, Long)], kappa: Map[BigInt, Long], vol: XVol, nPrime: Long, phin: Long,
             rule: Backtrack.Rule, k: Int, xi: Double, eps0: Double, dbar: Double, chainsAtomic: Boolean,
             floor: Selection.Floor = Selection.Floor.Zero): XSearch = {
    require(k >= 2 && phin >= 1L && nPrime >= 1L)
    val path = Backtrack.steps(stored, rule, chainsAtomic)
    val h = path.steps.length
    val arcs = xArcs(path, vol(_))
    val floored = floor.p > 0L
    val e = Rational.of(BigInt(floor.p), BigInt(1) << floor.exp)
    val vB = vol(BigInt(1)) // the root's x-volume: the box's
    val counts = Backtrack.counts(stored)
    val tau = mutable.HashMap.empty[BigInt, Int] // the step at which each internal node of s* is merged
    path.steps.zipWithIndex.foreach { case (s, i) => s.nodes.foreach(x => tau(x) = i) }
    // the completion leaves meeting the box in positive volume; the others carry no mass and no validation point
    val comp = Selection.completionOf(stored).filter(l => vol(l).signum > 0)
    val nc = comp.length
    val kap = comp.map(l => kappa.getOrElse(l, 0L)).toArray
    val vc = comp.map(vol(_)).toArray
    val wB = vc.map(v => (v / vB).toDouble) // u_B's mass on each completion leaf
    val chains: Array[Vector[BigInt]] = comp.map(l => (0 until l.bitLength).map(hh => l >> (l.bitLength - 1 - hh)).toVector).toArray
    def leafOf(t: Int, j: Int): BigInt = {
      val ch = chains(j)
      var i = 0
      while (i < ch.length - 1 && tau.getOrElse(ch(i), -1) >= t) i += 1
      ch(i)
    }
    val hEx = mutable.HashMap.empty[BigInt, Rational] // n' times a leaf's height, c / V_L, 0 when c = 0
    def hOf(l: BigInt): Rational = hEx.getOrElseUpdate(l, {
      val c = counts.getOrElse(l, 0L)
      if (c == 0L) Rational.Zero else Rational.of(c) / vol(l)
    })
    final class St(val leaf: Array[BigInt], val hd: Array[Double], val md: Array[Double])
    val ratio = mutable.HashMap.empty[(Int, Int), Double] // V_j / V_L, by (j, |L|)
    val sts = mutable.HashMap.empty[Int, St]
    def st(t: Int): St = sts.getOrElseUpdate(t, {
      val leaf = Array.tabulate(nc)(j => leafOf(t, j))
      val md = Array.tabulate(nc) { j =>
        val c = counts.getOrElse(leaf(j), 0L)
        val m = if (c == 0L) 0.0
          else c.toDouble * ratio.getOrElseUpdate((j, leaf(j).bitLength), (vc(j) / vol(leaf(j))).toDouble) / nPrime.toDouble
        if (floored) floor.oneMinus * m + floor.e * wB(j) else m
      }
      new St(leaf, leaf.map(hOf(_).toDouble), md)
    })
    // every height is ONE monotone conversion (Rational.toDouble), so unequal doubles order the heights and equal ones
    // are decided exactly; the same leaf is the same height. A floor keeps the order ((1 - e) h + e n' / V_B increases
    // in h), so the unfloored heights decide the floored sets
    def gt(a: St, b: St, j: Int): Boolean = {
      if (a.leaf(j) == b.leaf(j)) false
      else {
        val x = a.hd(j)
        val y = b.hd(j)
        if (x != y) x > y else hOf(a.leaf(j)) > hOf(b.leaf(j))
      }
    }
    // Rational.toDouble errs by up to about 3 ulp (16 digits, then a double: a reviewer measured 2.7 ulp(1)); each mass
    // takes that and two more roundings, nc of them sum to at most 1, then nu and the difference; a floor's mass adds
    // u_B's converted mass and three roundings, so the bound doubles
    val epsB = (if (floored) 2 else 1) * (6 * nc + 32) * math.ulp(1.0)

    /** Per state of `news`: its float Delta over the ordered pairs of distinct states of `cls`, and the pairs within
      * 2 epsB of it. */
    def score(news: Seq[Int], cls: Seq[Int]): Map[Int, (Double, List[((Int, Int), Double)])] = {
      val nw = news.toArray
      val ns = nw.map(st)
      val cs = cls.toArray.map(t => (t, st(t)))
      val mx = Array.fill(nw.length)(Double.NegativeInfinity)
      val near = Array.fill(nw.length)(List.empty[((Int, Int), Double)])
      val sums = new Array[Double](nw.length)
      for ((a, sa) <- cs; (b, sb) <- cs if a != b) {
        java.util.Arrays.fill(sums, 0.0)
        var nA = 0L
        var j = 0
        while (j < nc) {
          if (gt(sa, sb, j)) { nA += kap(j); var q = 0; while (q < nw.length) { sums(q) += ns(q).md(j); q += 1 } }
          j += 1
        }
        val nu = nA.toDouble / phin.toDouble
        var q = 0
        while (q < nw.length) {
          val x = math.abs(sums(q) - nu)
          if (x > mx(q)) { mx(q) = x; near(q) = ((a, b), x) :: near(q).filter(_._2 >= x - 2 * epsB) }
          else if (x >= mx(q) - 2 * epsB) near(q) = ((a, b), x) :: near(q)
          q += 1
        }
      }
      nw.indices.map(q => nw(q) -> (if (mx(q) == Double.NegativeInfinity) 0.0 else mx(q), near(q))).toMap
    }

    /** |int_A f_t - nu_n(A)|, A = {f_a > f_b}, exactly; floored, (1 - e) int_A f_t + e vol(A cap B) / V_B. */
    def exact(t: Int, a: Int, b: Int): Rational = {
      val (s, sa, sb) = (st(t), st(a), st(b))
      var m = Rational.Zero
      var vA = Rational.Zero
      var nA = 0L
      var j = 0
      while (j < nc) {
        if (gt(sa, sb, j)) {
          nA += kap(j)
          if (counts.getOrElse(s.leaf(j), 0L) > 0L) m = m + hOf(s.leaf(j)) * vc(j)
          if (floored) vA = vA + vc(j)
        }
        j += 1
      }
      val mass = if (floored) (Rational.One - e) * m / Rational.of(nPrime) + e * vA / vB else m / Rational.of(nPrime)
      absR(mass - Rational.of(BigInt(nA), BigInt(phin)))
    }

    // the first round: k states spaced by arc length (all of the path when k exceeds it), targets compared exactly
    val total = arcs(h)
    val u0 = if (k > h) (0 to h).toVector else ((0 until k - 1).map { j =>
      if (total.signum == 0) math.round(j.toDouble * h / (k - 1)).toInt
      else { val target = total * Rational.of(j.toLong); arcs.indexWhere(a => a * Rational.of((k - 1).toLong) >= target) }
    } ++ Seq(0, h)).distinct.sorted.toVector
    val scored = mutable.LinkedHashMap.empty[Int, Selection.Scored]
    val delta = mutable.HashMap.empty[Int, Double]
    var rounds = 0
    var news: Vector[Int] = u0
    var cls: Vector[Int] = u0
    var u = Vector.empty[Int]
    var settledAll = false
    while (news.nonEmpty) {
      rounds += 1
      val r = score(news, cls)
      news.foreach { t => val dl = r(t)._1; scored(t) = Selection.Scored(t, rounds, BigInt(0), dl, dl); delta(t) = dl }
      u = (u ++ news).distinct.sorted
      val next = Vector.newBuilder[Int]
      val ends = Vector.newBuilder[Int]
      u.sliding(2).foreach {
        case Vector(a, b) if b - a >= 2 =>
          val arcJ = floor.oneMinus * (arcs(b) - arcs(a)).toDouble / nPrime.toDouble
          val low = delta(a) + delta(b) - 2 * dbar - arcJ / 2
          if (arcJ / 2 > math.max(xi * low, eps0)) {
            val span = arcs(b) - arcs(a)
            val t = math.min(math.max(arcs.indexWhere(x => (x - arcs(a)) * Rational.of(2L) >= span), a + 1), b - 1)
            next += t; ends += a; ends += b
          }
        case _ =>
      }
      news = next.result().distinct
      cls = (news ++ ends.result()).distinct.sorted
      if (news.isEmpty) settledAll = true
    }
    // theta_hat over U: the float scores, then exact for the states within 2 epsB of the float minimum
    val fin = score(u, u)
    val fmin = u.map(fin(_)._1).min
    val cand = u.filter(fin(_)._1 <= fmin + 2 * epsB)
    val ex = cand.map(t => t -> fin(t)._2.map { case ((a, b), _) => exact(t, a, b) }
      .foldLeft(Rational.Zero)((m, x) => if (x > m) x else m)).toMap
    val denom = cand.map(ex(_).den).foldLeft(BigInt(1))((l, d) => l / l.gcd(d) * d)
    val finalExact = cand.map(t => (t, ex(t).num * (denom / ex(t).den)))
    val thetaHat = finalExact.minBy { case (t, num) => (num, t) }._1
    val finalFloat = u.map(t => (t, fin(t)._1))
    val floatWinner = finalFloat.minBy { case (t, f) => (f, t) }._1
    val epsFp = cand.map(t => math.abs(fin(t)._1 - ex(t).toDouble)).max
    XSearch(Selection.SearchResult(path, dbar, denom, rounds, scored.values.toVector, u, finalExact, finalFloat, thetaHat,
      floatWinner, epsFp, settledAll, floor.oneMinus), arcs)
  }

  // ---- the union over tier-0 and tier-1 arms ----

  /** Every path's gap search under ONE Dbar from the total state count (Cor-UnionSearch): a tier-1 arm (its volumes in
    * xg) by search above, its floor uniform on the box, a tier-0 arm by Selection.search, its floor uniform on R. nDbar,
    * when given, takes the count's place in Dbar; extra counts the candidates beside the paths' states (both as
    * UnionSearch.searchPaths). */
  def searchPaths(arms: IndexedSeq[Arm], xg: Map[Int, XVol], specs: IndexedSeq[PathSpec], nPrime: Long, phin: Long,
                  depth: Int, k: Int, xi: Double, eps0: Double, fast: Boolean, nDbar: Option[Long] = None,
                  extra: Long = 0L): (Long, Double, Vector[Selection.SearchResult[BigInt]]) = {
    require(extra >= 0L, s"XSelection: extra $extra < 0")
    val n = specs.map(s => Backtrack.steps(arms(s.arm).stored, s.rule, s.atomic).steps.length.toLong + 1L).sum + extra
    require(n <= Int.MaxValue, s"XSelection: $n states")
    require(nDbar.forall(m => m >= 1L && m <= n), s"XSelection: nDbar $nDbar outside 1..$n")
    val dbar = Selection.dbarFor(nDbar.getOrElse(n).toInt, phin)
    val res = specs.map { s =>
      val a = arms(s.arm)
      xg.get(s.arm) match {
        case Some(v) => search(a.stored, a.kappa, v, nPrime, phin, s.rule, k, xi, eps0, dbar, s.atomic, s.floor).res
        case None => Selection.search(a.stored, a.kappa, nPrime, phin, depth, s.rule, k, xi, eps0, dbar, s.atomic, fast, s.floor)
      }
    }.toVector
    (n, dbar, res)
  }

  /** Cell i of the overlay lies in the completion leaf idx(a)(i) of each arm a (-1: outside a tier-1 arm's box, the
    * background) and has x-volume vol(i). */
  final class XOverlay(val idx: Array[Array[Int]], val vol: Array[Rational]) extends Serializable {
    def size: Int = vol.length
    def arms: Int = idx.length
    @transient lazy val cellOf: Map[List[Int], Int] = (0 until size).map(i => idx.map(_(i)).toList -> i).toMap
  }

  /** A piece of the overlay: the box [lo, hi) (null for a background piece) and its leaf indices, the last arm first. */
  private final class Piece(val lo: Array[Rational], val hi: Array[Rational], val t: List[Int])

  private def boxVol(lo: Array[Rational], hi: Array[Rational]): Rational =
    lo.indices.foldLeft(Rational.One)((v, j) => v * (hi(j) - lo(j)))

  /** An arm's internal nodes as reached: the axis, the midpoint along it and the children's pavings. */
  private final class Tree(arm: Arm) {
    private val cache = mutable.HashMap.empty[BigInt, (Int, Rational, Paving, Paving)]
    def at(v: BigInt, pv: Paving): (Int, Rational, Paving, Paving) = cache.getOrElseUpdate(v, {
      val j = pv.axisOf(BigInt(1))
      val right = pv.subBox(BigInt(3))
      (j, Rational.of(right.box.corner(j)), pv.subBox(BigInt(2)), right)
    })
  }

  /** The completion leaves of the arm meeting the box [lo, hi), each with the box's piece in it: node v is cut at cut(j,
    * its midpoint), the midpoint itself for tier 0, its pull-back T_j^-1 for tier 1 (half-open sides kept: T increases). */
  private def descend(arm: Arm, tree: Tree, lo: Array[Rational], hi: Array[Rational], cut: (Int, Rational) => Rational,
                      out: (Int, Array[Rational], Array[Rational]) => Unit): Unit = {
    val ci = arm.compIndex
    def go(v: BigInt, pv: Paving, lo: Array[Rational], hi: Array[Rational]): Unit = ci.get(v) match {
      case Some(i) => out(i, lo, hi)
      case None =>
        val (j, mid, left, right) = tree.at(v, pv)
        val m = cut(j, mid)
        if (hi(j) <= m) go(v << 1, left, lo, hi)
        else if (lo(j) >= m) go((v << 1) + 1, right, lo, hi)
        else {
          val h2 = hi.clone; h2(j) = m
          val l2 = lo.clone; l2(j) = m
          go(v << 1, left, lo, h2)
          go((v << 1) + 1, right, l2, hi)
        }
    }
    go(BigInt(1), arm.pav, lo, hi)
  }

  /** The overlay over the root R of tier-0 arms (first; arm 0 among them) and tier-1 arms (xg), arm by arm; refused past
    * maxCells cells. */
  def overlay(root: ExactRootBox, arms: IndexedSeq[Arm], xg: Map[Int, XVol], maxCells: Int): XOverlay = {
    val firstX = arms.indices.find(xg.contains).getOrElse(arms.length)
    require(firstX >= 1 && (firstX until arms.length).forall(xg.contains), "XSelection: tier-0 arms first, then tier-1 arms")
    // one box B for every tier-1 arm, inside R (else a piece's part outside one box but inside another is lost), and
    // each tier-1 arm labelled by its maps' paving (review of 08cf8c53d)
    require(xg.values.map(_.box).toSet.size <= 1, "XSelection: the tier-1 arms' boxes differ")
    require(xg.values.forall(g => (0 until root.dim).forall(j =>
      g.box.lo(j) >= Rational.of(root.corner(j)) && g.box.hi(j) <= Rational.of(root.upper(j)))), "XSelection: the box is not inside R")
    require(xg.forall { case (a, g) => arms(a).pav == g.geom.paving }, "XSelection: a tier-1 arm's paving is not its geometry's")
    val r0 = new Piece(Array.tabulate(root.dim)(j => Rational.of(root.corner(j))),
      Array.tabulate(root.dim)(j => Rational.of(root.upper(j))), Nil)
    var cells = mutable.ArrayBuffer((r0, boxVol(r0.lo, r0.hi)))
    for (a <- arms.indices) {
      val tree = new Tree(arms(a))
      val next = mutable.ArrayBuffer.empty[(Piece, Rational)]
      def add(p: Piece, v: Rational): Unit = {
        next += ((p, v))
        if (next.length > maxCells) throw new UnionSearch.OverlayTooLarge(s"the overlay passed $maxCells cells at arm ${arms(a).name}")
      }
      val emit = (t: List[Int]) => (i: Int, lo: Array[Rational], hi: Array[Rational]) => add(new Piece(lo, hi, i :: t), boxVol(lo, hi))
      xg.get(a) match {
        case None => cells.foreach { case (p, _) => descend(arms(a), tree, p.lo, p.hi, (_, m) => m, emit(p.t)) }
        case Some(g) =>
          cells.foreach { case (p, v) =>
            if (p.lo == null) add(new Piece(null, null, -1 :: p.t), v)
            else {
              val lo = Array.tabulate(p.lo.length)(j => if (p.lo(j) > g.box.lo(j)) p.lo(j) else g.box.lo(j))
              val hi = Array.tabulate(p.hi.length)(j => if (p.hi(j) < g.box.hi(j)) p.hi(j) else g.box.hi(j))
              if (lo.indices.exists(j => lo(j) >= hi(j))) add(new Piece(null, null, -1 :: p.t), v)
              else {
                val vin = boxVol(lo, hi)
                if ((v - vin).signum > 0) add(new Piece(null, null, -1 :: p.t), v - vin)
                descend(arms(a), tree, lo, hi, (j, m) => g.geom.cut(j, m), emit(p.t))
              }
            }
          }
      }
      cells = next
    }
    val idx = Array.ofDim[Int](arms.length, cells.length)
    cells.indices.foreach(i => cells(i)._1.t.reverse.zipWithIndex.foreach { case (li, a) => idx(a)(i) = li })
    new XOverlay(idx, cells.map(_._2).toArray)
  }

  /** A point's tuple of completion leaves, one per arm (-1 outside a tier-1 arm's box), or None outside the root. */
  final class Locate(val lab0: Array[PavingLabeller], val lab1: Array[XLabeller], val boxes: Array[XBox],
                     val locs: Array[Selection.LabelLocator[BigInt]], val cis: Array[Map[BigInt, Int]]) extends Serializable {
    def tuple(y: Array[Double]): Option[List[Int]] = {
      val t = new Array[Int](locs.length)
      var a = 0
      var inside = true
      while (inside && a < t.length) {
        if (lab1(a) == null) lab0(a)(y) match {
          case None => inside = false
          case Some(l) => t(a) = cis(a)(locs(a).locate(l))
        }
        else t(a) = if (boxes(a).contains(y)) cis(a)(locs(a).locate(lab1(a)(y))) else -1
        a += 1
      }
      if (inside) Some(t.toList) else None
    }
  }

  def locate(arms: IndexedSeq[Arm], xg: Map[Int, XVol], depth: Int): Locate = new Locate(
    arms.indices.map(a => if (xg.contains(a)) null else arms(a).pav.labeller(depth)).toArray,
    arms.indices.map(a => xg.get(a).map(_.geom.labeller(depth)).orNull).toArray,
    arms.indices.map(a => xg.get(a).map(_.box).orNull).toArray,
    arms.map(a => new Selection.LabelLocator(a.stored.map(_._1))).toArray, arms.map(_.compIndex).toArray)

  /** The overlay's empirical histogram as a candidate (UnionSearch.overlayCand's, on the x-space overlay): on cell o its
    * training count over n' vol_x(o), so s = c(o) vol(R) / vol_x(o). No arm and no path; its keys are XScoring's sD. */
  def overlayCand(ov: XOverlay, counts: Array[Long], nPrime: Long): Cand = {
    require(counts.length == ov.size && counts.forall(_ >= 0L) && counts.sum == nPrime,
      "XSelection: the overlay candidate needs one training count per overlay cell, summing to n'")
    new Cand(-1, 0, -1, 0L, counts, new Array[Int](ov.size), new Array[Double](ov.size))
  }

  def countsOn(ov: XOverlay, got: Seq[(List[Int], Long)]): Array[Long] = {
    val k = new Array[Long](ov.size)
    got.foreach { case (t, c) =>
      k(ov.cellOf.getOrElse(t, throw new IllegalStateException(s"XSelection: the leaves $t meet in no overlay cell"))) += c
    }
    k
  }

  /** The validation counts per overlay cell; points outside the root are in no cell (counted in phin only). */
  def kappaOf(sc: SparkContext, valid: RDD[Array[Double]], loc: Locate, ov: XOverlay): Array[Long] = {
    val b = sc.broadcast(loc)
    val got = valid.flatMap(y => b.value.tuple(y).map(t => (t, 1L))).reduceByKey(_ + _).collect
    b.destroy()
    countsOn(ov, got)
  }

  /** The scan's data, shipped to the executors: UnionSearch.Scoring's, with per arm and cell frac = vol(o) / vol(leaf),
    * per arm and node the weight of the node in its parent's rho (1/2 for tier 0, V / V_parent for tier 1), per candidate
    * and completion leaf of its arm s = n' vol(R) f as a double, and for the exact decision per tier-1 arm and node
    * vol(R) / V (lIdx: each tier-1 candidate's state leaf, as a node index, per completion leaf). */
  final class XScoring(val ov: XOverlay, val kap: Array[Long], val phin: Long, val nPrime: Long, val qExp: Int,
                       val cands: Array[Cand], val ncs: Array[Int], val ps: PathSums, val tier1: Array[Boolean],
                       val frac: Array[Array[Double]], val wHalf: Array[Array[Double]], val sD: Array[Array[Double]],
                       val volR: Rational, val ratio: Array[Array[Rational]], val lIdx: Array[Array[Int]])
      extends Serializable {
    require(cands.count(_.arm < 0) <= 1 && cands.forall(c => c.arm >= 0 || c.c.length == ov.size),
      "XSelection: at most one overlay candidate, with one count per overlay cell")
    private val candBase: Array[Int] = cands.map(c => if (c.path < 0) -1 else ps.specBase(c.path))
    private val candE: Array[Double] = cands.map(c => c.p.toDouble / java.lang.Math.scalb(1.0, qExp))
    private val q: BigInt = BigInt(1) << qExp
    /** The overlay candidate's training counts per overlay cell (overlayCand), or null. */
    private val ovC: Array[Long] = cands.find(_.arm < 0).map(_.c).orNull
    /** The index of cell o in candidate c's arrays: its arm's completion leaf (-1 on a tier-1 arm's background), or o
      * itself for the overlay candidate. */
    private def leafOf(c: Cand, o: Int): Int = if (c.arm < 0) o else ov.idx(c.arm)(o)

    /** s = n' vol(R) f of candidate t on its arm's completion leaf j (on overlay cell j for the overlay candidate),
      * exactly. */
    def sEx(t: Int, j: Int): Rational = {
      val c = cands(t)
      if (c.arm < 0) XSelection.overlayS(c, j, ov, volR)
      else if (tier1(c.arm)) tier1S(c, j, lIdx(t), ratio(c.arm), ps.armRoot(c.arm), q, nPrime)
      else Rational.of(UnionSearch.keyOf(q, c.p, nPrime, c.c(j), c.ld(j)), q)
    }

    /** f_a > f_b on cell o, exactly (0 on a tier-1 arm's background): every sD is Rational.toDouble of sEx, ONE monotone
      * conversion for both tiers (: two roundings misorder an exact cross-tier tie), so unequal doubles
      * order the heights and equal ones are decided exactly; on one arm with the same leaf count, depth and floor, equal. */
    def gt(a: Int, b: Int, o: Int): Boolean = {
      val ca = cands(a)
      val cb = cands(b)
      val ja = leafOf(ca, o)
      val jb = leafOf(cb, o)
      if (ca.arm == cb.arm && ja >= 0 && ca.p == cb.p && ca.c(ja) == cb.c(jb) && ca.ld(ja) == cb.ld(jb)) return false
      val x = if (ja < 0) 0.0 else sD(a)(ja)
      val y = if (jb < 0) 0.0 else sD(b)(jb)
      if (x != y) x > y
      else {
        val ex = if (ja < 0) Rational.Zero else sEx(a, ja)
        val ey = if (jb < 0) Rational.Zero else sEx(b, jb)
        ex > ey
      }
    }

    /** out(t) = |int_A f_t - nu_n(A)| for every candidate t, as UnionSearch.Scoring.pairValues with frac and wHalf (the
      * overlay candidate's: its training count in A over n'). It must stay a pure function of (a, b): select's 2 epsB
      * threshold compares pass 2's values with pass 1's maxima, and the specs compare whole Decisions across range cuts. */
    def pairValues(a: Int, b: Int, w: Array[Array[Double]], rho: Array[Array[Double]], m: Array[Array[Double]],
                   s: Array[Array[Double]], out: Array[Double]): Unit = {
      w.foreach(java.util.Arrays.fill(_, 0.0))
      var nuA = 0L
      var ovA = 0L
      var o = 0
      while (o < ov.size) {
        if (gt(a, b, o)) {
          nuA += kap(o)
          if (ovC != null) ovA += ovC(o)
          var r = 0
          while (r < w.length) { val j = ov.idx(r)(o); if (j >= 0) w(r)(j) += frac(r)(o); r += 1 }
        }
        o += 1
      }
      var r = 0
      while (r < w.length) {
        val wr = w(r)
        val tr = rho(r)
        java.util.Arrays.fill(tr, 0.0)
        val ln = ps.armLeafNode(r)
        var j = 0
        while (j < ln.length) { tr(ln(j)) = wr(j); j += 1 }
        val ord = ps.armOrder(r)
        val par = ps.armParent(r)
        val wh = wHalf(r)
        var k = 0
        while (k < ord.length) { val i = ord(k); if (par(i) >= 0) tr(par(i)) += wh(i) * tr(i); k += 1 }
        val coef = ps.armCoef(r)
        val mr = m(r)
        k = 0
        while (k < mr.length) { mr(k) = coef(k) * tr(k); k += 1 }
        r += 1
      }
      var bi = 0
      while (bi < s.length) {
        val ar = ps.baseArm(bi)
        val mr = m(ar)
        val ln = ps.armLeafNode(ar)
        val sb = s(bi)
        var acc = 0.0
        var j = 0
        while (j < ln.length) { acc += mr(ln(j)); j += 1 }
        sb(0) = acc
        val (tp, lI, rI) = (ps.stepTop(bi), ps.stepL(bi), ps.stepR(bi))
        var i = 0
        while (i < tp.length) { acc += mr(tp(i)) - mr(lI(i)) - mr(rI(i)); sb(i + 1) = acc; i += 1 }
        bi += 1
      }
      val nu = nuA.toDouble / phin.toDouble
      var t = 0
      while (t < cands.length) {
        val ct = cands(t)
        if (ct.arm < 0) out(t) = math.abs(ovA.toDouble / nPrime.toDouble - nu)
        else {
          val e = candE(t)
          val st = s(candBase(t))(ct.t)
          val v = if (e == 0.0) st else (1 - e) * st + e * rho(ct.arm)(ps.armRoot(ct.arm))
          out(t) = math.abs(v - nu)
        }
        t += 1
      }
    }

    /** f(pair index, every candidate's value) over the pairs with index in [from, until), pair (a, b) = a |U| + b, a != b. */
    private def eachPair(from: Long, until: Long)(f: (Long, Array[Double]) => Unit): Unit = {
      val u = cands.length
      val w = ncs.map(n => new Array[Double](n))
      val rho = ps.armOrder.map(o => new Array[Double](o.length))
      val m = ps.armOrder.map(o => new Array[Double](o.length))
      val s = ps.stepTop.map(st => new Array[Double](st.length + 1))
      val v = new Array[Double](u)
      var pi = from
      while (pi < until) {
        val a = (pi / u).toInt
        val b = (pi % u).toInt
        if (a != b) { pairValues(a, b, w, rho, m, s, v); f(pi, v) }
        pi += 1
      }
    }

    /** UnionSearch.Scoring.scan's: the one-machine reference of select's two passes. */
    def scan(from: Long, until: Long, epsB: Double): (Array[Double], Array[List[(Long, Double)]]) = {
      val u = cands.length
      val mx = Array.fill(u)(Double.NegativeInfinity)
      val near = Array.fill(u)(List.empty[(Long, Double)])
      eachPair(from, until) { (pi, v) =>
        var t = 0
        while (t < u) {
          val x = v(t)
          if (x > mx(t)) { mx(t) = x; near(t) = (pi, x) :: near(t).filter(_._2 >= x - 2 * epsB) }
          else if (x >= mx(t) - 2 * epsB) near(t) = (pi, x) :: near(t)
          t += 1
        }
      }
      (mx, near)
    }

    /** select's pass 1, as UnionSearch.Scoring.scanMax. */
    def scanMax(from: Long, until: Long): Array[Double] = {
      val mx = Array.fill(cands.length)(Double.NegativeInfinity)
      eachPair(from, until) { (_, v) => var t = 0; while (t < v.length) { if (v(t) > mx(t)) mx(t) = v(t); t += 1 } }
      mx
    }

    /** select's pass 2, as UnionSearch.Scoring.scanExact, the exact values in Rational. */
    def scanExact(from: Long, until: Long, cand: Array[Int], mx: Array[Double], epsB: Double): (Array[Rational], Long) = {
      val u = cands.length
      val best = Array.fill(cand.length)(Rational.Zero)
      var count = 0L
      eachPair(from, until) { (pi, v) =>
        var i = 0
        while (i < cand.length) {
          val t = cand(i)
          if (v(t) >= mx(t) - 2 * epsB) {
            val x = exactValue(t, (pi / u).toInt, (pi % u).toInt)
            if (x > best(i)) best(i) = x
            count += 1
          }
          i += 1
        }
      }
      (best, count)
    }

    /** |int_A f_t - nu_n(A)| exactly: the sum over the cells of A of s_t vol(o) / (n' vol(R)). */
    def exactValue(t: Int, a: Int, b: Int): Rational = {
      val ct = cands(t)
      var sum = Rational.Zero
      var nuA = 0L
      var o = 0
      while (o < ov.size) {
        if (gt(a, b, o)) { nuA += kap(o); val j = leafOf(ct, o); if (j >= 0) sum = sum + sEx(t, j) * ov.vol(o) }
        o += 1
      }
      absR(sum / (Rational.of(nPrime) * volR) - Rational.of(BigInt(nuA), BigInt(phin)))
    }

    /** UnionSearch.Scoring.epsB's bound, with D tripled and the whole doubled twice: frac and wHalf are rounded too. */
    def epsB: Double = {
      val d = ps.maxDepth.toDouble
      4 * (ov.size + (if (ncs.isEmpty) 0 else ncs.max) + 3 * d + 8 + 2 * (ps.maxH + 6) * (d + 2)) * math.ulp(1.0)
    }

    def cost: Double = {
      val u = cands.length.toDouble
      u * (u - 1) * (ov.size.toDouble * (ov.arms + 2) + ps.work + ncs.map(_.toDouble).sum + u)
    }
  }

  /** s = n' vol(R) f of a tier-1 candidate on its arm's completion leaf j, exactly: c volR / V_L (0 on an empty leaf),
    * and under a floor p / q ((q - p) / q) c volR / V_L + (p / q) n' volR / V_B, V_B the root node's x-volume (the
    * box's), so an empty leaf of the box gets u_B's height. leafIdx: the state's leaf per completion leaf, as a node
    * index of ratioArm (volR / V per node). */
  private def tier1S(c: Cand, j: Int, leafIdx: Array[Int], ratioArm: Array[Rational], rootIdx: Int, q: BigInt,
                     nPrime: Long): Rational = {
    val base = if (c.c(j) == 0L) Rational.Zero else Rational.of(c.c(j)) * ratioArm(leafIdx(j))
    if (c.p == 0L) base else Rational.of(q - c.p, q) * base + Rational.of(BigInt(c.p) * nPrime, q) * ratioArm(rootIdx)
  }

  /** s = n' vol(R) f of the overlay candidate on overlay cell o, exactly: c(o) vol(R) / vol_x(o) (every cell has positive
    * volume). */
  private def overlayS(c: Cand, o: Int, ov: XOverlay, volR: Rational): Rational =
    if (c.c(o) == 0L) Rational.Zero else Rational.of(c.c(o)) * volR / ov.vol(o)

  /** The scan's data from the arms (tier-1 volumes in xg), the overlay, its counts and the candidates. */
  def scoring(root: ExactRootBox, arms: IndexedSeq[Arm], xg: Map[Int, XVol], ov: XOverlay, kap: Array[Long], phin: Long,
              nPrime: Long, qExp: Int, cands: Array[Cand], ps: PathSums): XScoring = {
    val logR = root.sideExp.sum
    val volR = if (logR >= 0) Rational.of(BigInt(1) << logR, BigInt(1)) else Rational.dyadic(BigInt(1), -logR)
    val tier1 = arms.indices.map(xg.contains).toArray
    // the nodes in PathSums.of's order (its own expression), checked against its leaf indices
    val nodes = arms.map(a => (Backtrack.internalNodes(a.stored).toVector ++ a.comp).distinct)
    arms.indices.foreach { r =>
      require(nodes(r).length == ps.armOrder(r).length &&
        arms(r).comp.indices.forall(j => nodes(r)(ps.armLeafNode(r)(j)) == arms(r).comp(j)) &&
        nodes(r).indices.forall(i => ps.armParent(r)(i) < 0 || nodes(r)(ps.armParent(r)(i)) == (nodes(r)(i) >> 1)),
        "XSelection: PathSums' node order")
    }
    val leafVol: Array[Array[Rational]] = arms.indices.map { r =>
      arms(r).comp.map(l => xg.get(r).map(_(l)).getOrElse(volR / Rational.dyadic(BigInt(1) << (l.bitLength - 1), 0))).toArray
    }.toArray
    val frac = Array.tabulate(arms.length, ov.size) { (r, o) =>
      val j = ov.idx(r)(o)
      if (j < 0) 0.0 else (ov.vol(o) / leafVol(r)(j)).toDouble
    }
    val wHalf = arms.indices.map { r =>
      val par = ps.armParent(r)
      xg.get(r) match {
        case None => Array.fill(nodes(r).length)(0.5)
        case Some(g) => nodes(r).indices.map { i =>
          if (par(i) < 0) 0.0 else { val vp = g(nodes(r)(par(i))); if (vp.signum == 0) 0.0 else (g(nodes(r)(i)) / vp).toDouble }
        }.toArray
      }
    }.toArray
    val ratio = arms.indices.map { r =>
      xg.get(r).map(g => nodes(r).map(v => { val vv = g(v); if (vv.signum == 0) Rational.Zero else volR / vv }).toArray).orNull
    }.toArray
    val nodeIx = nodes.map(_.zipWithIndex.toMap)
    val lIdx = cands.map { c =>
      if (c.arm < 0 || !tier1(c.arm)) null
      else arms(c.arm).comp.indices.map { j => val x = arms(c.arm).comp(j); nodeIx(c.arm)(x >> (x.bitLength - 1 - c.ld(j))) }.toArray
    }
    val q = BigInt(1) << qExp
    // ONE monotone conversion, Rational.toDouble, for both tiers 
    val sD = cands.indices.map { t =>
      val c = cands(t)
      if (c.arm < 0) Array.tabulate(c.c.length)(o => overlayS(c, o, ov, volR).toDouble)
      else if (tier1(c.arm)) Array.tabulate(c.c.length)(j => tier1S(c, j, lIdx(t), ratio(c.arm), ps.armRoot(c.arm), q, nPrime).toDouble)
      else Array.tabulate(c.c.length)(j => Rational.of(UnionSearch.keyOf(q, c.p, nPrime, c.c(j), c.ld(j)), q).toDouble)
    }.toArray
    new XScoring(ov, kap, phin, nPrime, qExp, cands, arms.map(_.comp.length).toArray, ps, tier1, frac, wHalf, sD, volR,
      ratio, lIdx)
  }

  /** theta_hat over U as UnionSearch.decide, the exact values in Rational over their least common denominator. */
  def decide(s: XScoring, floatMax: Array[Double], near: Array[List[(Long, Double)]]): Decision = {
    val u = s.cands.length
    val fm = floatMax.map(x => if (x == Double.NegativeInfinity) 0.0 else x)
    val fmin = fm.min
    val epsB = s.epsB
    val cand = (0 until u).filter(i => fm(i) <= fmin + 2 * epsB).toVector
    val ex = cand.map(i => i -> near(i).map { case (pi, _) => s.exactValue(i, (pi / u).toInt, (pi % u).toInt) }
      .foldLeft(Rational.Zero)((m, x) => if (x > m) x else m)).toMap
    val denom = cand.map(ex(_).den).foldLeft(BigInt(1))((l, d) => l / l.gcd(d) * d)
    val exact = ex.map { case (i, r) => i -> r.num * (denom / r.den) }
    Decision(fm.toVector, (0 until u).minBy(i => (fm(i), i)), cand, exact, denom, cand.minBy(i => (exact(i), i)), epsB,
      cand.map(i => near(i).length.toLong).sum * s.ov.size)
  }

  def exactMerge(p: (Array[Rational], Long), q: (Array[Rational], Long)): (Array[Rational], Long) =
    (p._1.indices.map(i => if (p._1(i) > q._1(i)) p._1(i) else q._1(i)).toArray, p._2 + q._2)

  /** UnionSearch.decision's driver step: the same Decision as decide, the exact values over their least common
    * denominator. */
  def decision(s: XScoring, mx: Array[Double], exactPass: Array[Int] => (Array[Rational], Long)): Decision = {
    val u = s.cands.length
    val fm = mx.map(x => if (x == Double.NegativeInfinity) 0.0 else x)
    val fmin = fm.min
    val epsB = s.epsB
    val cand = (0 until u).filter(i => fm(i) <= fmin + 2 * epsB).toArray
    val (best, count) = exactPass(cand)
    val ex = cand.indices.map(i => cand(i) -> best(i)).toMap
    val denom = cand.toVector.map(ex(_).den).foldLeft(BigInt(1))((l, d) => l / l.gcd(d) * d)
    val exact = ex.map { case (i, r) => i -> r.num * (denom / r.den) }
    Decision(fm.toVector, (0 until u).minBy(i => (fm(i), i)), cand.toVector, exact, denom, cand.minBy(i => (exact(i), i)),
      epsB, count * s.ov.size)
  }

  /** select's two passes on one machine (the specs' check against scan and decide). */
  def selectLocal(s: XScoring, parts: Int): Decision = {
    val u = s.cands.length
    val rs = UnionSearch.pairRanges(u, parts)
    val mx = rs.map { case (x, y) => s.scanMax(x, y) }.reduceOption(UnionSearch.maxMerge)
      .getOrElse(Array.fill(u)(Double.NegativeInfinity))
    decision(s, mx, cand => rs.map { case (x, y) => s.scanExact(x, y, cand, mx, s.epsB) }.reduceOption(exactMerge)
      .getOrElse((Array.fill(cand.length)(Rational.Zero), 0L)))
  }

  /** UnionSearch.select's two passes: no task ships a near list (ebsel-s2-oom-repro, 73 MiB per task at n = 1e3). */
  def select(sc: SparkContext, s: XScoring, parts: Int): Decision = {
    val u = s.cands.length
    val epsB = s.epsB
    val b = sc.broadcast(s)
    val rs = UnionSearch.pairRanges(u, parts)
    val mx =
      if (rs.isEmpty) Array.fill(u)(Double.NegativeInfinity)
      else sc.parallelize(rs, rs.length).map { case (x, y) => b.value.scanMax(x, y) }.treeReduce(UnionSearch.maxMerge)
    val dec = decision(s, mx, cand =>
      if (rs.isEmpty) (Array.fill(cand.length)(Rational.Zero), 0L)
      else sc.parallelize(rs, rs.length).map { case (x, y) => b.value.scanExact(x, y, cand, mx, epsB) }.treeReduce(exactMerge))
    b.destroy()
    dec
  }
}
