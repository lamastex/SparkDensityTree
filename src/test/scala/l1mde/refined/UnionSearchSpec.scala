/*
 * SPDX-License-Identifier: Apache-2.0
 * Copyright 2026 The SparkDensityTree Authors
 *
 * The Spec of UnionSearch (UG), at one machine. Overlaid at
 * src/test/scala/l1mde/refined/UnionSearchSpec.scala with UnionSearch, Selection, Backtrack, ExactLabel, AxisRule,
 * LabelOps, MergeWalk and Label64; run with ias.spark submit --build-only --sbt "testOnly l1mde.refined.UnionSearchSpec".
 * Every law is checked against the finest grid of the root [0, 1)^2 at the arms' depth D (no leaf has more than D cuts
 * on an axis, so each grid cell lies in one leaf of every arm): the overlay is the set of nonempty intersections with
 * their volumes (Prop-ARPOverlay); the union's theta_hat and its exact Delta are a brute-force MDE over U on the grid,
 * with the state leaves from Backtrack.stateLeaves, not from UnionSearch's own descent; one path alone is
 * Selection.search's own MDE, floored or not (Cor-UnionSearch with M = 1).
 */
package l1mde.refined

import org.scalatest.FunSuite
import scala.util.Random

class UnionSearchSpec extends FunSuite {

  private val Root = ExactRootBox.fromHull(Array(0.0, 0.0), Array(0.75, 0.75)) // [0, 1)^2
  private val D = 6 // the arms' depth: the grid is 2^D x 2^D, cells of volume 2^-2D

  /** A horizontal strip, a vertical strip and a uniform background in [0, 1)^2: the axis rules move cuts. */
  private def sample(r: Random, n: Int): Array[Array[Double]] = Array.fill(n) {
    r.nextInt(3) match {
      case 0 => Array(r.nextDouble(), 0.3 + 0.03 * r.nextDouble())
      case 1 => Array(0.6 + 0.03 * r.nextDouble(), r.nextDouble())
      case _ => Array(r.nextDouble(), r.nextDouble())
    }
  }

  private def sStarOf(pav: Paving, pts: Array[Array[Double]], cap: Long): Vector[(BigInt, Long)] = {
    val lab = pav.labeller(D)
    val atoms = pts.flatMap(x => lab(x)).groupBy(identity).map { case (l, v) => (l, v.length.toLong) }.toVector.sortBy(_._1)
    MergeWalk.walk(atoms.iterator, cap, 0).outputs
  }

  private def kappaOf(pav: Paving, sS: Vector[(BigInt, Long)], valid: Array[Array[Double]]): Map[BigInt, Long] = {
    val lab = pav.labeller(D)
    val loc = new Selection.LabelLocator(sS.map(_._1))
    valid.flatMap(x => lab(x)).map(l => loc.locate(l)).groupBy(identity).map { case (l, v) => (l, v.length.toLong) }
  }

  /** t0 (rho_0) and the rules fitted on the training points at (g, z2). */
  private def armsOf(train: Array[Array[Double]], valid: Array[Array[Double]], cap: Long,
                     rules: Seq[(Int, Long)]): Vector[UnionSearch.Arm] = {
    val s0 = sStarOf(Root, train, cap)
    val idx0 = RuleTree.empty(Root).labeller(D)
    UnionSearch.Arm("t0", Root, s0, kappaOf(Root, s0, valid)) +: rules.toVector.map { case (g, z2) =>
      val rule = AxisRule.fitLocal(train.flatMap(x => idx0.indices(x)).toSeq, Root, cap, D, g, z2)
      val sR = sStarOf(rule, train, cap)
      UnionSearch.Arm(s"t0r${g}z$z2", rule, sR, kappaOf(rule, sR, valid), g, z2)
    }
  }

  private def locators(arms: IndexedSeq[UnionSearch.Arm]) =
    (arms.map(_.pav.labeller(D)).toArray, arms.map(a => new Selection.LabelLocator(a.stored.map(_._1))).toArray,
      arms.map(_.compIndex).toArray)

  /** The grid cells' centres, exact dyadics, row by row. */
  private val grid: Array[Array[Double]] = (for (i <- 0 until (1 << D); j <- 0 until (1 << D))
    yield Array((i + 0.5) / (1 << D), (j + 0.5) / (1 << D))).toArray

  private def overlayKappa(arms: IndexedSeq[UnionSearch.Arm], ov: UnionSearch.Overlay, valid: Array[Array[Double]]): Array[Long] = {
    val (l, c, i) = locators(arms)
    UnionSearch.countsOn(ov, valid.flatMap(y => UnionSearch.tupleOf(l, c, i, y)).groupBy(identity)
      .map { case (t, v) => (t, v.length.toLong) }.toSeq)
  }

  private def instance(seed: Int, rules: Seq[(Int, Long)]) = {
    val r = new Random(seed)
    val train = sample(r, 600)
    val valid = sample(r, 260)
    (train, valid, armsOf(train, valid, 15L, rules))
  }

  test("the overlay is the set of nonempty intersections of one leaf per arm, each cell the union of its grid cells") {
    for (seed <- 1 to 6) {
      val (_, _, arms) = instance(seed, Seq((1, 9L), (3, 0L), (8, 9L), (8, 0L)))
      val ov = UnionSearch.overlay(Root, arms, 1000000)
      val (l, c, i) = locators(arms)
      val byTuple = grid.map(x => UnionSearch.tupleOf(l, c, i, x).get).groupBy(identity).map { case (t, v) => t -> v.length }
      assert(ov.cellOf.keySet == byTuple.keySet, s"seed $seed: the nonempty intersections")
      assert(ov.cellOf.size == ov.size, "no cell twice")
      for ((t, cnt) <- byTuple) assert((cnt.toLong << ov.h(ov.cellOf(t))) == (1L << (2 * D)), "a cell's volume is its grid cells'")
      assert((0 until ov.size).map(k => BigInt(1) << (2 * D - ov.h(k))).sum == BigInt(1) << (2 * D), "the cells tile R")
      for (a <- arms.indices) assert(ov.idx(a).toSet == arms(a).comp.indices.toSet, "every completion leaf is met")
      assert(ov.size >= arms.map(_.comp.length).max && ov.size.toLong <= arms.map(_.comp.length.toLong).product)
    }
    val (_, _, arms) = instance(1, Seq((8, 0L)))
    intercept[UnionSearch.OverlayTooLarge](UnionSearch.overlay(Root, arms, 3))
  }

  /** Delta of every candidate by brute force on the grid, exactly, as (numerator, denominator): the state leaf of each
    * grid cell from Backtrack.stateLeaves, key (q - p) c 2^|L| + p n', A = {key_a > key_b} cell by cell, masses over the
    * common scale n' q 2^2D. */
  private def bruteDeltas(arms: IndexedSeq[UnionSearch.Arm], specs: IndexedSeq[UnionSearch.PathSpec],
                          res: IndexedSeq[Selection.SearchResult[BigInt]], cands: Array[UnionSearch.Cand], qExp: Int,
                          nPrime: Long, valid: Array[Array[Double]], phin: Long,
                          extra: Seq[Array[Long]] = Nil): Array[(BigInt, BigInt)] = { // extra: more candidates' keys per grid cell, last
    val q = 1L << qExp
    val keys: Array[Array[Long]] = cands.map { cd =>
      val arm = arms(cd.arm)
      val st = Backtrack.stateLeaves(arm.stored, res(cd.path).path, cd.t)
      val internal = Backtrack.internalNodes(st.toSeq)
      val lab = arm.pav.labeller(D)
      val p = specs(cd.path).floor.p << (qExp - specs(cd.path).floor.exp)
      grid.map { x =>
        val v = lab(x).get
        var i = 0
        while (internal.contains(v >> (D - i))) i += 1
        ((q - p) * st.getOrElse(v >> (D - i), 0L) << i) + p * nPrime
      }
    } ++ extra
    val cellOfPoint: Array[Int] = valid.flatMap { y =>
      if (y.forall(c => c >= 0.0 && c < 1.0)) Some((y(0) * (1 << D)).toInt * (1 << D) + (y(1) * (1 << D)).toInt) else None
    }
    val kap = new Array[Long](grid.length)
    cellOfPoint.foreach(g => kap(g) += 1)
    val u = keys.length
    val gN = grid.length
    val best = Array.fill(u)(BigInt(0))
    val scale = BigInt(nPrime) * q * (BigInt(1) << (2 * D))
    val in = new Array[Boolean](gN)
    for (a <- 0 until u; b <- 0 until u if a != b) {
      val (ka, kb) = (keys(a), keys(b))
      var nu = 0L
      var g = 0
      while (g < gN) { in(g) = ka(g) > kb(g); if (in(g)) nu += kap(g); g += 1 }
      for (t <- 0 until u) {
        val kt = keys(t)
        var s = 0L // at most 2^2D keys of at most q 2^D n' + q n' each: far below 2^63 here
        g = 0
        while (g < gN) { if (in(g)) s += kt(g); g += 1 }
        val v = (BigInt(phin) * BigInt(s) - scale * nu).abs
        if (v > best(t)) best(t) = v
      }
    }
    best.map(b => (b, scale * phin))
  }

  test("the union's theta_hat and exact Delta are a brute-force MDE over U on the grid, floors included") {
    for (seed <- 1 to 4) {
      val (train, valid, arms) = instance(seed, Seq((1, 9L), (8, 0L)))
      val phin = valid.length.toLong
      val specs = (for (a <- arms.indices; rule <- Seq(Backtrack.LeastCount, Backtrack.LeastDifference);
                        fl <- Seq(Selection.Floor.Zero, Selection.Floor.pow2(3)))
        yield UnionSearch.PathSpec(a, rule, atomic = true, fl)).toVector
      val (n, dbar, res) = UnionSearch.searchPaths(arms, specs, train.length, phin, D, 4, 0.1, 0.001, fast = false)
      assert(n == specs.map(s => Backtrack.steps(arms(s.arm).stored, s.rule, s.atomic).steps.length + 1L).sum)
      assert(dbar == Selection.dbarFor(n.toInt, phin) && res.forall(_.dbar == dbar), "one Dbar from the total state count")
      val ov = UnionSearch.overlay(Root, arms, 1000000)
      val (cands, qExp) = UnionSearch.candidates(arms, specs, res, train.length)
      assert(cands.length == res.map(_.u.length).sum)
      val sums = UnionSearch.PathSums.of(arms, specs, res, train.length)
      val sc = new UnionSearch.Scoring(ov, overlayKappa(arms, ov, valid), phin, train.length, qExp, cands,
        arms.map(_.comp.length).toArray, sums)
      val (mx, near) = sc.scan(0L, cands.length.toLong * cands.length, sc.epsB)
      val dec = UnionSearch.decide(sc, mx, near)
      assert(UnionSearch.selectLocal(sc, 1) == dec && UnionSearch.selectLocal(sc, 5) == dec,
        s"seed $seed: select's two passes give decide's decision")
      val brute = bruteDeltas(arms, specs, res, cands, qExp, train.length, valid, phin)
      def lt(x: (BigInt, BigInt), y: (BigInt, BigInt)): Boolean = x._1 * y._2 < y._1 * x._2
      val want = cands.indices.foldLeft(0)((m, i) => if (lt(brute(i), brute(m))) i else m) // ties to the first
      assert(dec.thetaHat == want, s"seed $seed: theta_hat")
      for (i <- dec.cand) assert(dec.exact(i) * brute(i)._2 == brute(i)._1 * dec.denom, s"seed $seed: exact Delta of $i")
      for (i <- cands.indices)
        assert(math.abs(dec.floatMax(i) - (BigDecimal(brute(i)._1) / BigDecimal(brute(i)._2)).toDouble) <= dec.epsB,
          s"seed $seed: the float Delta of $i within epsB")
      // without the copies (review): s* and the root recur across the two rules, and the selected function, its
      // first copy and its exact Delta are those of the brute force over all of U
      val d = UnionSearch.distinct(cands)
      assert(d.length < cands.length, s"seed $seed: copies exist")
      val sd = new UnionSearch.Scoring(ov, sc.kap, phin, train.length, qExp, d, arms.map(_.comp.length).toArray, sums)
      val (mxd, neard) = sd.scan(0L, d.length.toLong * d.length, sd.epsB)
      val dd = UnionSearch.decide(sd, mxd, neard)
      assert(UnionSearch.selectLocal(sd, 3) == dd, s"seed $seed: the two passes without copies")
      assert(d(dd.thetaHat) eq cands(want), s"seed $seed: the first copy of the brute-force minimiser")
      assert(dd.exact(dd.thetaHat) * brute(want)._2 == brute(want)._1 * dd.denom, s"seed $seed: its exact Delta")
    }
  }

  test("the overlay's empirical histogram as a candidate (A1): counted in N, each overlay cell's mass its training count, and the union a brute-force MDE on the grid") {
    for (seed <- 1 to 4) {
      val (train, valid, arms) = instance(seed, Seq((1, 9L), (8, 0L)))
      val (phin, nPrime) = (valid.length.toLong, train.length.toLong)
      val specs = (for (a <- arms.indices; rule <- Seq(Backtrack.LeastCount, Backtrack.LeastDifference);
                        fl <- Seq(Selection.Floor.Zero, Selection.Floor.pow2(3)))
        yield UnionSearch.PathSpec(a, rule, atomic = true, fl)).toVector
      val (n, dbar, res) = UnionSearch.searchPaths(arms, specs, nPrime, phin, D, 4, 0.1, 0.001, fast = false, extra = 1L)
      assert(n == specs.map(s => Backtrack.steps(arms(s.arm).stored, s.rule, s.atomic).steps.length + 1L).sum + 1L,
        "the overlay candidate is counted in N")
      assert(dbar == Selection.dbarFor(n.toInt, phin))
      val ov = UnionSearch.overlay(Root, arms, 1000000)
      val (cands, qExp) = UnionSearch.candidates(arms, specs, res, nPrime)
      val trO = overlayKappa(arms, ov, train)
      assert(trO.sum == nPrime, "every training point in an overlay cell")
      val all = cands :+ UnionSearch.overlayCand(ov, trO, qExp, nPrime)
      val sc = new UnionSearch.Scoring(ov, overlayKappa(arms, ov, valid), phin, nPrime, qExp, all,
        arms.map(_.comp.length).toArray, UnionSearch.PathSums.of(arms, specs, res, nPrime))
      val (mx, near) = sc.scan(0L, all.length.toLong * all.length, sc.epsB)
      val dec = UnionSearch.decide(sc, mx, near)
      assert(UnionSearch.selectLocal(sc, 1) == dec && UnionSearch.selectLocal(sc, 5) == dec, s"seed $seed: the two passes")
      // the candidate on each grid cell, independently of overlayCand: q c(o) 2^h(o), o the grid cell's overlay cell
      val (l, c, i) = locators(arms)
      val q = 1L << qExp
      val cellOfGrid = grid.map(x => ov.cellOf(UnionSearch.tupleOf(l, c, i, x).get))
      val ovKeys = cellOfGrid.map(o => (q * trO(o)) << ov.h(o))
      for (o <- 0 until ov.size) // its mass on overlay cell o, over the scale n' q 2^2D, is c(o) / n'
        assert(cellOfGrid.indices.filter(cellOfGrid(_) == o).map(g => BigInt(ovKeys(g))).sum == (BigInt(q * trO(o)) << (2 * D)),
          s"seed $seed: the mass of overlay cell $o")
      val brute = bruteDeltas(arms, specs, res, cands, qExp, nPrime, valid, phin, Seq(ovKeys))
      def lt(x: (BigInt, BigInt), y: (BigInt, BigInt)): Boolean = x._1 * y._2 < y._1 * x._2
      val want = all.indices.foldLeft(0)((m, j) => if (lt(brute(j), brute(m))) j else m) // ties to the first
      assert(dec.thetaHat == want, s"seed $seed: theta_hat")
      for (j <- dec.cand) assert(dec.exact(j) * brute(j)._2 == brute(j)._1 * dec.denom, s"seed $seed: exact Delta of $j")
      for (j <- all.indices)
        assert(math.abs(dec.floatMax(j) - (BigDecimal(brute(j)._1) / BigDecimal(brute(j)._2)).toDouble) <= dec.epsB,
          s"seed $seed: the float Delta of $j within epsB")
      // the overlay candidate's exact Delta over every pair, whether or not it is among the decision's candidates
      val ovI = all.length - 1
      val exOv = (for (a <- all.indices; b <- all.indices if a != b) yield sc.exactValue(ovI, a, b)).max
      assert(exOv * brute(ovI)._2 == brute(ovI)._1 * sc.denom, s"seed $seed: the overlay candidate's exact Delta")
    }
  }

  test("one path alone: the union is Selection.search's own MDE over U, floored or not") {
    for (seed <- 1 to 4; (fl, atomic) <- Seq((Selection.Floor.Zero, true), (Selection.Floor.pow2(2), false),
                                             (Selection.Floor(3L, 4), true))) {
      val (train, valid, arms) = instance(seed, Seq((4, 9L)))
      val phin = valid.length.toLong
      for (a <- arms.indices) {
        val one = Vector(arms(a))
        val specs = Vector(UnionSearch.PathSpec(0, Backtrack.LeastCount, atomic, fl))
        val (_, _, res) = UnionSearch.searchPaths(one, specs, train.length, phin, D, 5, 0.1, 0.001, fast = false)
        val ov = UnionSearch.overlay(Root, one, 1000000)
        assert(ov.size == arms(a).comp.length, "one arm's overlay is its completion")
        val (cands, qExp) = UnionSearch.candidates(one, specs, res, train.length)
        val sc = new UnionSearch.Scoring(ov, overlayKappa(one, ov, valid), phin, train.length, qExp, cands,
          Array(arms(a).comp.length), UnionSearch.PathSums.of(one, specs, res, train.length))
        val (mx, near) = sc.scan(0L, cands.length.toLong * cands.length, sc.epsB)
        val dec = UnionSearch.decide(sc, mx, near)
        assert(UnionSearch.selectLocal(sc, 3) == dec, s"seed $seed, arm $a: the two passes on one path")
        val r0 = res(0)
        assert(cands(dec.thetaHat).t == r0.thetaHat, s"seed $seed, arm $a, floor $fl: theta_hat")
        val num = r0.finalExact.find(_._1 == r0.thetaHat).get._2
        assert(dec.exact(dec.thetaHat) * r0.denom == num * dec.denom, "the same exact Delta")
        assert(r0.arcFactor == fl.oneMinus)
      }
    }
  }

  test("the floor: f_e's log height by log-sum-exp, and e = 0 the height itself") {
    val r = new Random(7)
    for (_ <- 1 to 2000) {
      val lh = if (r.nextInt(10) == 0) Double.NegativeInfinity else (r.nextDouble() - 0.5) * 40
      val e = math.pow(2.0, -(1 + r.nextInt(30)))
      val logV = (r.nextDouble() - 0.5) * 20
      val direct = math.log((1 - e) * math.exp(lh) + e * math.exp(-logV))
      val got = UnionSearch.logFloored(lh, e, logV)
      assert(math.abs(got - direct) <= 1e-12 * math.max(1.0, math.abs(direct)), s"lh $lh, e $e, logV $logV")
      assert(UnionSearch.logFloored(lh, 0.0, logV) == lh)
    }
    assert(Selection.Floor.pow2(3).e == 0.125 && Selection.Floor.pow2(3).oneMinus == 0.875)
    intercept[IllegalArgumentException](Selection.Floor(8L, 3))
  }
}
