/*
 * SPDX-License-Identifier: Apache-2.0
 * Copyright 2026 The SparkDensityTree Authors
 *
 * The Spec of TautString (T1a). Overlaid at src/test/scala/l1mde/refined/TautStringSpec.scala
 * with AxisTransform.scala, ExactLabel.scala and TautString.scala; run with ias.spark submit --build-only --sbt
 * "testOnly l1mde.refined.TautStringSpec". Every check is exact (Rational, Dyadic). The reference: the taut string is the
 * unique minimiser of the integral of every strictly convex function of the slope over the curves in the tube with its end
 * values (Mammen and van de Geer 1997, "Locally adaptive regression splines", Ann. Statist. 25(1):387-413, not yet read
 * at the source nor archived; the tube and the string as in Davies and Kovac 2004, sec. 3.2),
 * and its knots are gate ends, so the polyline through gate ends of least
 * sum (dy)^2 / dx, found by an exact dynamic program over all of them, is the string itself.
 */
package l1mde.refined

import org.scalatest.FunSuite
import scala.util.Random

class TautStringSpec extends FunSuite {

  private val Seed = 20261204L
  private val Unit = BigInt(1) << TautString.EpsBits

  private def sample(r: Random, n: Int): Array[Double] = (r.nextInt(6) match {
    case 0 => Array.fill(n)(r.nextDouble())
    case 1 => Array.fill(n)(r.nextGaussian())
    case 2 => Array.fill(n)(math.tan(math.Pi * (r.nextDouble() - 0.5))) // Cauchy
    case 3 => Array.fill(n)(if (r.nextBoolean()) 0.1 * r.nextGaussian() else 5.0 + r.nextGaussian()) // two clusters
    case 4 => Array.fill(n)(r.nextInt(math.max(2, n)).toDouble) // ties
    case _ => Array.fill(n)(math.pow(r.nextDouble(), 6.0) * (if (r.nextBoolean()) 1 else -1)) // a spike at 0
  }).sorted

  /** A tube half-width in units of 2^-EpsBits between 1/n and 0.35, or the DKW one. */
  private def randomEps(r: Random, n: Int): BigInt =
    if (r.nextInt(4) == 0) TautString.epsUnits(n.toLong)
    else BigInt((java.lang.Math.scalb(1.0 / n + r.nextDouble() * (0.35 - 1.0 / n), TautString.EpsBits)).toLong) + 1

  private def gatesOrNone(xs: Array[Double], e: BigInt): Option[TautString.Gates] =
    try Some(TautString.gates(xs, e)) catch { case _: IllegalArgumentException => None }

  private def q(b: BigInt): Rational = Rational.of(b, BigInt(1))

  /** The heights of a polyline through gate ends (gate indices ks, ordinates ys over den) at every gate, exactly. */
  private def heights(g: TautString.Gates, ks: Seq[Int], ys: Seq[BigInt]): Array[Rational] = {
    val xr = g.xs.map(Rational.of(_: Double))
    val h = new Array[Rational](g.xs.length)
    if (ks.length == 1) h(0) = q(ys.head)
    for (s <- 0 until ks.length - 1; j <- ks(s) to ks(s + 1))
      h(j) = q(ys(s)) + q(ys(s + 1) - ys(s)) * (xr(j) - xr(ks(s))) / (xr(ks(s + 1)) - xr(ks(s)))
    h
  }

  private def energy(g: TautString.Gates, ks: Seq[Int], ys: Seq[BigInt]): Rational =
    (0 until ks.length - 1).foldLeft(Rational.Zero) { (acc, s) =>
      val dy = q(ys(s + 1) - ys(s))
      acc + dy * dy / (Rational.of(g.xs(ks(s + 1))) - Rational.of(g.xs(ks(s))))
    }

  /** The exact least-energy polyline through gate ends from (0, 0) to (k - 1, den), each segment inside every gate it
    * crosses: a dynamic program over all ends in the order of the gates. */
  private def bruteForce(g: TautString.Gates): (Rational, Array[Rational]) = {
    val k = g.xs.length
    val xr = g.xs.map(Rational.of(_: Double))
    val nodes = (0 until k).flatMap(j => Seq(g.lo(j), g.hi(j)).distinct.map(y => (j, y))).toArray
    val best = Array.fill[Option[Rational]](nodes.length)(None)
    val prev = Array.fill(nodes.length)(-1)
    best(0) = Some(Rational.Zero)
    def inside(a: (Int, BigInt), b: (Int, BigInt)): Boolean = (a._1 + 1 until b._1).forall { j =>
      val h = q(a._2) + q(b._2 - a._2) * (xr(j) - xr(a._1)) / (xr(b._1) - xr(a._1))
      h >= q(g.lo(j)) && h <= q(g.hi(j))
    }
    for (v <- nodes.indices; u <- 0 until v if nodes(u)._1 < nodes(v)._1 && best(u).isDefined && inside(nodes(u), nodes(v))) {
      val dy = q(nodes(v)._2 - nodes(u)._2)
      val c = best(u).get + dy * dy / (xr(nodes(v)._1) - xr(nodes(u)._1))
      if (best(v).forall(c < _)) { best(v) = Some(c); prev(v) = u }
    }
    val last = nodes.length - 1
    var path = List(last)
    while (prev(path.head) >= 0) path = prev(path.head) :: path
    (best(last).get, heights(g, path.map(nodes(_)._1), path.map(nodes(_)._2)))
  }

  /** The string's laws on its gates: the ends, the knots at gate ends, non-decreasing, inside every gate. */
  private def checkString(g: TautString.Gates, ks: Array[Int], ys: Array[BigInt]): Unit = {
    val k = g.xs.length
    assert(ks.head == 0 && ys.head.signum == 0 && ks.last == k - 1 && (k == 1 || ys.last == g.den), "the ends")
    assert(ks.indices.tail.forall(s => ks(s - 1) < ks(s) && ys(s - 1) <= ys(s)), "knots in order, non-decreasing")
    assert(ks.indices.forall(s => ys(s) == g.lo(ks(s)) || ys(s) == g.hi(ks(s))), "every knot at a gate end")
    val h = heights(g, ks, ys)
    assert((0 until k).forall(j => h(j) >= q(g.lo(j)) && h(j) <= q(g.hi(j))), "inside every gate")
  }

  test("the gates: E_n's jumps on both sides of each value, ties merged, the ends pinned, an oversized tie refused") {
    val xs = Array(0.0, 1.0, 1.0, 2.0, 3.0)
    val e = Unit / 4 // eps = 1/4, so eps n = 5/4
    val g = TautString.gates(xs, e)
    val den = BigInt(5) * Unit
    assert(g.den == den && g.xs.toSeq == Seq(0.0, 1.0, 2.0, 3.0))
    // at 1.0: N_< = 1, N_<= = 3, so [3/5 - 1/4, 1/5 + 1/4] times den
    assert(g.lo(1) == BigInt(3) * Unit - e * 5 && g.hi(1) == Unit + e * 5)
    assert(g.lo(0).signum == 0 && g.hi(0).signum == 0 && g.lo(3) == den && g.hi(3) == den, "the ends pinned")
    intercept[IllegalArgumentException](TautString.gates(Array(0.0, 1.0, 1.0, 1.0, 2.0), Unit / 5)) // 3 > 2 eps n = 2
    intercept[IllegalArgumentException](TautString.gates(Array(1.0, 0.0), Unit))
    intercept[IllegalArgumentException](TautString.gates(Array(0.0, Double.NaN), Unit))
    val one = TautString.gates(Array(3.0, 3.0, 3.0), Unit / 100)
    assert(one.xs.length == 1 && TautString.string(one)._1.toSeq == Seq(0), "a degenerate axis: one knot")
  }

  test("the tie limits are exact: 2 eps n inside, eps n at an end, both TieRefused; the cut to [0, 1]; -0.0 is 0.0") {
    val e = Unit / 4 // eps = 1/4 and n = 8, so eps n = 2 exactly
    def xs(v: Int*): Array[Double] = v.map(_.toDouble).toArray
    def ok(v: Int*): Boolean = gatesOrNone(xs(v: _*), e).isDefined
    assert(ok(0, 0, 1, 2, 3, 4, 5, 6) && ok(0, 1, 2, 3, 4, 5, 6, 6), "an end group of eps n = 2 is held")
    assert(ok(0, 1, 1, 1, 1, 2, 3, 4), "an inner group of 2 eps n = 4 is held")
    intercept[TautString.TieRefused](TautString.gates(xs(0, 0, 0, 1, 2, 3, 4, 5), e)) // 3 > eps n at x_(1)
    intercept[TautString.TieRefused](TautString.gates(xs(0, 1, 2, 3, 4, 5, 5, 5), e)) // 3 > eps n at x_(n)
    intercept[TautString.TieRefused](TautString.gates(xs(0, 1, 1, 1, 1, 1, 2, 3), e)) // 5 > 2 eps n inside
    val wide = TautString.gates(Array.tabulate(8)(_.toDouble), Unit / 2) // eps n = 4: the gates next to the ends are cut
    assert(wide.lo(1).signum == 0 && wide.hi(6) == wide.den, "lo cut at 0, hi cut at den")
    val z = TautString.gates(Array(-0.0, 0.0, 1.0), Unit)
    assert(z.xs.length == 2, "-0.0 and 0.0 are one value")
  }

  test("mapOrLevels: the string when the tube holds, else the levels builder on that axis, T0 on a degenerate axis") {
    val r = new Random(Seed + 5)
    val n = 1000 // DKW eps n is about 85
    val cap = 32L
    // the order statistic of rank max(1, ceil(p n)) at each level, computed here, not by AxisMap.rankAt
    def levelsRef(xs: Array[Double]): AxisMap = {
      val lv = AxisMap.levels(n, cap)
      AxisMap.fromLevels(lv.map(p => xs(((p.num * n + p.den - 1) / p.den).max(BigInt(1)).toInt - 1)), lv)
    }
    def same(a: AxisMap, b: AxisMap): Boolean = a.xs.toSeq == b.xs.toSeq && a.ys.toSeq == b.ys.toSeq && a.eta == b.eta
    val clean = Array.fill(n)(r.nextGaussian()).sorted
    val (mc, kc, bc) = TautString.mapOrLevels(clean, cap)
    assert(bc == "taut" && same(mc, TautString.map(clean)._1) && kc == TautString.map(clean)._2)
    val atoms = Seq(
      (Array.fill(800)(r.nextGaussian()) ++ Array.fill(200)(0.0)).sorted, // 200 > 2 eps n inside
      (Array.fill(900)(1.0 + r.nextDouble()) ++ Array.fill(100)(1.0)).sorted, // 100 > eps n at x_(1)
      (Array.fill(900)(r.nextDouble()) ++ Array.fill(100)(1.0)).sorted) // 100 > eps n at x_(n)
    for (withAtom <- atoms) {
      intercept[TautString.TieRefused](TautString.map(withAtom))
      val (m, k, b) = TautString.mapOrLevels(withAtom, cap)
      assert(b == "levels" && k == AxisMap.levels(n, cap).length && same(m, levelsRef(withAtom)), "the levels builder's map")
      val t = withAtom.distinct.map(m(_))
      assert(t.indices.tail.forall(j => t(j - 1) < t(j)) && t.forall(v => v.signum > 0 && v < Rational.One))
    }
    val (md, kd, bd) = TautString.mapOrLevels(Array.fill(50)(3.0), cap)
    assert(bd == "T0" && kd == 1 && same(md, AxisMap.t0Map), "a degenerate axis: T0 alone, eta = 1")
    // bad input is no tie: it still errors out of mapOrLevels, never falls back (DR3)
    for (bad <- Seq(Array.empty[Double], Array(0.0, Double.NaN, 1.0), Array(2.0, 1.0, 3.0))) {
      val e = intercept[IllegalArgumentException](TautString.mapOrLevels(bad, cap))
      assert(!e.isInstanceOf[TautString.TieRefused], s"${bad.toSeq}: ${e.getMessage}")
    }
  }

  test("epsUnits never narrows the DKW eps and exceeds it by at most two units") {
    for (n <- Seq(1L, 2L, 3L, 10L, 1000L, 70000L, 700000L, 10000000L)) {
      val eps = math.sqrt(math.log(2.0 * n * n) / (2.0 * n))
      val u = TautString.epsUnits(n)
      assert(u.toDouble >= java.lang.Math.scalb(eps, TautString.EpsBits) && u.toDouble <= java.lang.Math.scalb(eps, TautString.EpsBits) + 2.0)
    }
  }

  test("the string stays in the tube, is non-decreasing, runs from (x_(1), 0) to (x_(n), 1) and bends at gate ends") {
    val r = new Random(Seed)
    var checked = 0
    for (_ <- 1 to 3000) {
      val n = 2 + r.nextInt(300)
      val xs = sample(r, n)
      for (g <- gatesOrNone(xs, randomEps(r, n))) {
        val (ks, ys) = TautString.string(g)
        checkString(g, ks, ys)
        checked += 1
      }
    }
    assert(checked > 2000, s"only $checked samples had a tube")
  }

  test("the string is the exact least-energy polyline through the gate ends (brute force)") {
    val r = new Random(Seed + 1)
    var checked = 0
    var bent = 0
    for (_ <- 1 to 4000) {
      val n = 2 + r.nextInt(13)
      val xs = sample(r, n)
      for (g <- gatesOrNone(xs, randomEps(r, n)) if g.xs.length >= 2) {
        val (ks, ys) = TautString.string(g)
        val (eb, hb) = bruteForce(g)
        assert(energy(g, ks, ys) == eb, s"energy, xs = ${xs.toSeq}")
        assert(heights(g, ks, ys).toSeq == hb.toSeq, s"the same curve, xs = ${xs.toSeq}")
        checked += 1
        if (ks.length > 2) bent += 1
      }
    }
    assert(checked > 2500 && bent > 500, s"checked $checked, with a bend $bent")
  }

  test("a uniform grid gives the straight line; two clusters give a flat piece across the gap") {
    val n = 1000
    val grid = Array.tabulate(n)(i => (i + 1).toDouble / n)
    val (gx, gy) = TautString.knots(grid, TautString.epsUnits(n))
    assert(gx.toSeq == Seq(grid.head, grid.last) && gy.toSeq == Seq(Rational.Zero, Rational.One))
    val r = new Random(Seed + 2)
    val two = (Array.fill(500)(r.nextDouble()) ++ Array.fill(500)(10.0 + r.nextDouble())).sorted
    val (tx, ty) = TautString.knots(two, TautString.epsUnits(n))
    val gap = tx.indices.tail.find(s => tx(s - 1) <= 1.0 && tx(s) >= 10.0)
    assert(gap.isDefined, "a knot on each side of the gap")
    val s = gap.get
    val slope = (ty(s) - ty(s - 1)) / (Rational.of(tx(s)) - Rational.of(tx(s - 1)))
    assert(slope < Rational.of(BigInt(1), BigInt(20)), s"the slope across the gap is $slope") // inside the clusters ~1/2
  }

  test("large n: 20000 points, the laws hold and the string has far fewer knots than points") {
    val r = new Random(Seed + 3)
    for (kind <- 0 until 3) {
      val n = 20000
      val xs = (kind match {
        case 0 => Array.fill(n)(r.nextGaussian())
        case 1 => Array.fill(n)(math.tan(math.Pi * (r.nextDouble() - 0.5)))
        case _ => Array.fill(n)(if (r.nextInt(3) == 0) 4.0 + 0.2 * r.nextGaussian() else r.nextGaussian())
      }).sorted
      val g = TautString.gates(xs, TautString.epsUnits(n))
      val (ks, ys) = TautString.string(g)
      checkString(g, ks, ys)
      assert(ks.length < 200, s"kind $kind: ${ks.length} knots")
    }
  }

  test("the map: (1 - eta) times the string plus eta T0 is strictly increasing on the sample and within the tube plus eta") {
    val r = new Random(Seed + 4)
    for (_ <- 1 to 50) {
      val n = 50 + r.nextInt(2000)
      val xs = sample(r, n)
      for (g <- gatesOrNone(xs, TautString.epsUnits(n)) if g.xs.length >= 2) {
        val (m, knots) = TautString.map(xs)
        assert(knots == TautString.string(g)._1.length)
        val t = g.xs.map(x => m(x))
        assert(t.indices.tail.forall(j => t(j - 1) < t(j)), "strictly increasing")
        assert(t.forall(v => v.signum > 0 && v < Rational.One), "inside (0, 1)")
        val eta = AxisMap.DefaultEta
        for (j <- g.xs.indices) // T = (1 - eta) S + eta T0 with S in the gate and T0 in (0, 1)
          assert(t(j) >= (Rational.One - eta) * Rational.of(g.lo(j), g.den) &&
            t(j) <= (Rational.One - eta) * Rational.of(g.hi(j), g.den) + eta, s"gate $j")
      }
    }
  }
}
