/*
 * SPDX-License-Identifier: Apache-2.0
 * Copyright 2026 The SparkDensityTree Authors
 *
 * The Spec of the pair screen: PairScreen against a brute-force empirical copula on the grid
 * and its exact extremes; sec. 2's tube numbers; the permutation test's p-value; AxisMap.ecdf and fromCdf; fromFit's
 * merge pass against the per-knot scan it replaced; the special functions against closed forms; and each truth's
 * marginal CDF against its own draws (DKW). Overlaid at src/test/scala/l1mde/refined/PairScreenSpec.scala.
 */
package l1mde.refined

import org.scalatest.FunSuite
import scala.util.Random

class PairScreenSpec extends FunSuite {

  private val Seed = 20261204L

  /** max over a, b = 1..2^m of |#{R_u 2^m <= a n, R_v 2^m <= b n} 4^m - a b n|, every comparison an integer one. */
  private def bruteSup(ru: Array[Long], rv: Array[Long], m: Int): Long = {
    val n = ru.length.toLong
    val g = 1 << m
    (for (a <- 1 to g; b <- 1 to g) yield {
      val c = ru.indices.count(i => (ru(i) << m) <= a * n && (rv(i) << m) <= b * n).toLong
      math.abs(c * (1L << (2 * m)) - a.toLong * b * n)
    }).max
  }

  test("the corner statistic equals a brute-force empirical copula, with ties broken by index") {
    val r = new Random(Seed)
    for (_ <- 1 to 300) {
      val n = 1 + r.nextInt(120)
      val m = 1 + r.nextInt(4)
      val ties = r.nextBoolean()
      val u = Array.fill(n)(if (ties) r.nextInt(5).toDouble else r.nextGaussian())
      val v = Array.tabulate(n)(i => if (r.nextBoolean()) u(i) + r.nextGaussian() else r.nextGaussian())
      val (ru, rv) = (PairScreen.ranks(u, r.nextLong()), PairScreen.ranks(v, r.nextLong()))
      assert(ru.sorted.sameElements(Array.tabulate(n)(i => i + 1L)), "ranks are a permutation of 1..n")
      for (i <- 0 until n) // a tied value's rank lies in its block N_<(v) + 1 .. N_<=(v)
        assert(ru(i) > u.count(_ < u(i)) && ru(i) <= u.count(_ <= u(i)), "ranks are ordinal")
      val s = PairScreen.sup(PairScreen.cells(ru, m), PairScreen.cells(rv, m), m)
      assert(s.num == bruteSup(ru, rv, m), s"n $n m $m")
    }
  }

  test("comonotone and countermonotone samples: S = 1/4 at the centre with the sign of the dependence, rho = +-1") {
    for (m <- 1 to 6; k <- Seq(1, 3)) {
      val n = k << m
      val x = Array.tabulate(n)(_.toDouble)
      val (rx, ry, rz) = (PairScreen.ranks(x, 1L), PairScreen.ranks(x.map(_ * 2), 2L), PairScreen.ranks(x.map(-_), 3L))
      val (cx, cy, cz) = (PairScreen.cells(rx, m), PairScreen.cells(ry, m), PairScreen.cells(rz, m))
      val den = n.toLong << (2 * m)
      val co = PairScreen.sup(cx, cy, m)
      val anti = PairScreen.sup(cx, cz, m)
      assert(co.num * 4 == den && co.sign == 1 && co.a == 1 << (m - 1) && co.b == 1 << (m - 1), s"m $m")
      assert(anti.num * 4 == den && anti.sign == -1, s"m $m")
      assert(PairScreen.spearman(rx, ry) == 1.0 && PairScreen.spearman(rx, rz) == -1.0)
      if (n >= 32) { // a permutation reaches 1/4 only by putting the lower half on the lower half: 1 / C(n, n/2) each
        val (ge, p, _) = PairScreen.permutation(cx, cy, m, co.num, 99, 0.01, Seed)
        assert(ge == 0 && p == 0.01, "no permutation of a comonotone sample reaches S")
      }
    }
  }

  test("the explicit tube reproduces sec. 2's numbers at n = 1e5, m = 9, delta = 1e-10") {
    val (epsZ, eps1, eps) = PairScreen.tubeEps(100000L, 9, 1e-10)
    assert(math.abs(epsZ - 0.01366) < 1e-5 && math.abs(eps1 - 0.01114) < 1e-5 && math.abs(eps - 0.03596) < 1e-4)
  }

  test("under independence the permutation p-value is valid: few rejections, and p in (0, 1]") {
    val r = new Random(Seed + 1)
    val reps = 200
    var rejected = 0
    for (rep <- 1 to reps) {
      val n = 300
      val pts = Array.fill(n)(Array(r.nextGaussian(), math.tan(math.Pi * (r.nextDouble() - 0.5))))
      val res = PairScreen.screen(pts, 3, 99, 0.05, 1e-6, Seed + rep)
      assert(res.length == 1 && res.head.pValue > 0 && res.head.pValue <= 1)
      if (res.head.permUnadjusted) rejected += 1
      assert(!res.head.tubeDependent, "the tube certifies no dependence of an independent sample at this level")
    }
    assert(rejected <= 25, s"$rejected of $reps rejected at alpha 0.05")
    // the tube is loose (sec. 2): at n = 4000, m = 4, delta 1e-6 / 3 it is about 0.145, below S ~ 0.20 of this pair
    val dep = Array.tabulate(4000)(_ => { val z = r.nextGaussian(); Array(z, z + 0.3 * r.nextGaussian(), r.nextGaussian()) })
    val res = PairScreen.screen(dep, 4, 99, 0.01, 1e-6, Seed)
    assert(res.map(p => (p.j, p.k)) == Seq((0, 1), (0, 2), (1, 2)) && res.head.permUnadjusted && res.head.tubeDependent)
    assert(res.forall(_.delta == 1e-6 / 3), "delta split over the three pairs")
    // Holm : R + 1 = 100 < 3 / 0.01, so it can never reject; at alpha 0.05 (100 >= 60) it rejects (0, 1)
    assert(res.forall(_.permHolm.toString.startsWith("underpowered")))
    val res5 = PairScreen.screen(dep, 4, 99, 0.05, 1e-6, Seed)
    assert(res5.head.permHolm == true && res5.head.pValue == 0.01)
  }

  test("atoms on both axes: independent ties do not fake a dependence; the tube verdict is void") {
    val r = new Random(Seed + 5)
    val reps = 60
    var rejected = 0
    for (rep <- 1 to reps) {
      val pts = Array.fill(2000)(Array(if (r.nextBoolean()) 0.0 else r.nextGaussian(), if (r.nextBoolean()) 0.0 else r.nextGaussian()))
      val p = PairScreen.screen(pts, 3, 99, 0.05, 1e-6, Seed + rep).head
      if (p.permUnadjusted) rejected += 1
      assert(p.tiesJ > 900 && p.tiesK > 900 && p.fields.toMap.apply("tubeDependent") == "void: ties")
    }
    assert(rejected <= 10, s"$rejected of $reps rejected at alpha 0.05 (index tie-breaks rejected every one)")
  }

  /** fromFit's ordinates by the per-knot scan it replaced: T_fit scanned from the first fit knot, T0 by t0Fixed. */
  private def oldYs(fitX: Array[Double], fitY: Array[Rational], eta: Rational): (Array[Dyadic], Array[Rational]) = {
    val fx = scala.collection.mutable.ArrayBuffer.empty[Dyadic]
    val fy = scala.collection.mutable.ArrayBuffer.empty[Rational]
    for (i <- fitX.indices) {
      val d = Dyadic.of(fitX(i))
      if (fx.nonEmpty && Dyadic.compare(fx.last, d) == 0) fy(fy.length - 1) = fitY(i) else { fx += d; fy += fitY(i) }
    }
    val useFit = fx.length >= 2
    val e = if (useFit) eta else Rational.One
    if (useFit) { fy(0) = Rational.Zero; fy(fy.length - 1) = Rational.One }
    val fxr = fx.map(Rational.of(_: Dyadic))
    def tFit(u: Rational): Rational =
      if (!useFit || u <= fxr.head) Rational.Zero
      else if (u >= fxr.last) Rational.One
      else { var k = 0; while (fxr(k + 1) < u) k += 1; fy(k) + (u - fxr(k)) * (fy(k + 1) - fy(k)) / (fxr(k + 1) - fxr(k)) }
    val union = (AxisMap.Grid ++ (if (useFit) fx else Nil)).sortWith((a, b) => Dyadic.compare(a, b) < 0)
      .foldLeft(List.empty[Dyadic])((acc, d) => if (acc.nonEmpty && Dyadic.compare(acc.head, d) == 0) acc else d :: acc)
      .reverse.toArray
    (union, union.map { d => val u = Rational.of(d); (Rational.One - e) * tFit(u) + e * AxisMap.t0Fixed(u) })
  }

  private def sample(r: Random, n: Int): Array[Double] = Array.fill(n)(r.nextInt(4) match {
    case 0 => r.nextGaussian() * 1000
    case 1 => math.tan(math.Pi * (r.nextDouble() - 0.5))
    case 2 => r.nextInt(7).toDouble // ties, and knots on T0's grid
    case _ => math.pow(2.0, r.nextInt(90) - 20) * (if (r.nextBoolean()) 1 else -1) // on and beyond the grid's 2^62
  }).sorted

  test("fromFit's merge pass gives the ordinates of the per-knot scan, knot for knot") {
    val r = new Random(Seed + 2)
    for (_ <- 1 to 200) {
      val xs = sample(r, r.nextInt(60))
      val ys = { var run = 0.0; xs.map { _ => run = math.min(1.0, run + r.nextDouble() / xs.length); Rational.of(run) } }
      val eta = Rational.dyadic(BigInt(1), 1 + r.nextInt(8))
      val m = AxisMap.fromFit(xs, ys, eta)
      val (ux, uy) = oldYs(xs, ys, eta)
      assert(m.xs.length == ux.length && m.xs.indices.forall(i => Dyadic.compare(m.xs(i), ux(i)) == 0))
      assert(m.ys.sameElements(uy))
    }
  }

  test("ecdf: T at each sample value is (1 - eta) N_<=(x) / n + eta T0(x), ends pinned; strictly increasing; inverse") {
    val r = new Random(Seed + 3)
    val eta = AxisMap.DefaultEta
    for (_ <- 1 to 100) {
      val xs = sample(r, 2 + r.nextInt(80))
      val m = AxisMap.ecdf(xs)
      val vs = xs.distinct
      if (vs.length >= 2) for ((v, i) <- vs.zipWithIndex) {
        val fit = if (i == 0) Rational.Zero else if (i == vs.length - 1) Rational.One
          else Rational.of(BigInt(xs.count(_ <= v)), BigInt(xs.length))
        assert(m(v) == (Rational.One - eta) * fit + eta * AxisMap.t0Fixed(Rational.of(v)), s"at $v")
        assert(m.inverse(m(v)).contains(Rational.of(v)))
      }
      assert(m.ys.indices.drop(1).forall(i => m.ys(i - 1) < m.ys(i)), "strictly increasing")
    }
  }

  test("fromCdf: the CDF's values made monotone at the same abscissae; the uniform CDF gives the exact linear fit") {
    val xs = Array(0.0, 0.25, 0.25, 0.5, 0.75, 1.0)
    val m = AxisMap.fromCdf(xs, x => x)
    val eta = AxisMap.DefaultEta
    for (v <- Seq(0.25, 0.5, 0.75)) assert(m(v) == (Rational.One - eta) * Rational.of(v) + eta * AxisMap.t0Fixed(Rational.of(v)))
    val bumpy = AxisMap.fromCdf(xs, x => if (x == 0.5) 0.1 else x) // a dip is flattened by the running maximum
    assert(bumpy(0.5) == (Rational.One - eta) * Rational.of(0.25) + eta * AxisMap.t0Fixed(Rational.of(0.5)))
  }

  test("the special functions against closed forms") {
    def close(a: Double, b: Double, tol: Double) = math.abs(a - b) <= tol * math.max(1.0, math.abs(b))
    assert(Special.normalCdf(0.0) == 0.5)
    assert(close(Special.normalCdf(1.959963984540054), 0.975, 1e-13))
    assert(close(Special.normalCdf(-1.0), 0.15865525393145707, 1e-13))
    assert(close(Special.normalCdf(3.0), 0.9986501019683699, 1e-13))
    assert(math.abs(Special.normalCdf(-5.0) / 2.866515718791939e-7 - 1) < 1e-10, "the far tail keeps its relative accuracy")
    for (t <- Seq(-1e6, -30.0, -2.5, -1.0, -0.1, 0.0, 0.3, 1.0, 4.0, 1e3)) {
      assert(close(Special.studentTCdf(1, t), 0.5 + math.atan(t) / math.Pi, 1e-12), s"nu 1 at $t")
      assert(close(Special.studentTCdf(2, t), 0.5 + t / (2 * math.sqrt(2 + t * t)), 1e-12), s"nu 2 at $t")
      val s3 = math.sqrt(3.0)
      assert(close(Special.studentTCdf(3, t), 0.5 + (t / (s3 * (1 + t * t / 3)) + math.atan(t / s3)) / math.Pi, 1e-12),
        s"nu 3 at $t")
    }
    def binom(nn: Int, k: Int): Double = (1 to k).map(i => (nn - k + i).toDouble / i).product
    for (u <- Seq(0.0, 0.01, 0.2, 0.5, 0.77, 0.999, 1.0); s <- Seq(1, 2, 4)) {
      val exact = (s to 2 * s - 1).map(j => binom(2 * s - 1, j) * math.pow(u, j) * math.pow(1 - u, 2 * s - 1 - j)).sum
      assert(close(Special.regIncBeta(s, s, u), exact, 1e-13), s"I_$u($s, $s)")
    }
    val (p, q) = Special.regIncGamma(2.0, 3.0) // P(2, x) = 1 - (1 + x) e^-x
    assert(close(p, 1 - 4 * math.exp(-3.0), 1e-14) && close(q, 4 * math.exp(-3.0), 1e-13))
  }

  test("each truth's marginal CDF matches its own draws (DKW at delta 1e-6), and the truths without one say so") {
    val n = 20000
    val eps = math.sqrt(math.log(2e6) / (2.0 * n))
    for (spec <- Seq("ell:t1:0,0:1000,1", "ell:gauss:3,-2:5,0.5", "ell:t2:0,0:1,1", "cross2d:gauss", "cross2d:t1",
      "cross2d:t1:gauss", "ck:2:2:0.05", "ck:2:-1:0.03", "boundary:2:2:0.05:0.2", "uniform:2")) {
      val f = EBTruths.truth(spec)
      val pts = Array.tabulate(n)(id => EBTruths.point(f, Seed, id.toLong))
      for (j <- 0 until f.dim) {
        val cdf = f.marginalCdf(j).getOrElse(fail(s"$spec has no marginal CDF on axis $j"))
        val xs = pts.map(_(j)).sorted
        val gap = xs.indices.map(i => math.max(math.abs((i + 1.0) / n - cdf(xs(i))), math.abs(i.toDouble / n - cdf(xs(i))))).max
        assert(gap <= eps, s"$spec axis $j: sup |F_n - F| = $gap > $eps")
      }
    }
    for (spec <- Seq("shell:2:0.7:1.3", "cantor:2:10:irr", "radial:2:1.5:1"))
      assert(EBTruths.truth(spec).marginalCdf(0).isEmpty, spec)
  }

  test("a correlated Sigma: the marginal scale is the Cholesky row's norm sqrt(Sigma_jj), not its diagonal entry") {
    val n = 20000
    val eps = math.sqrt(math.log(2e6) / (2.0 * n))
    val sigma = Array(Array(4.0, 1.8), Array(1.8, 1.0)) // L = [[2, 0], [0.9, 0.436]]: row 1's diagonal is not sqrt(1)
    for (k <- Seq[Kernel](GaussianKernel, StudentTKernel(1.0))) {
      val f = new Elliptical(k, Array(1.0, -3.0), sigma)
      val pts = Array.tabulate(n)(id => EBTruths.point(f, Seed + 7, id.toLong))
      for (j <- 0 until 2) {
        val cdf = f.marginalCdf(j).get
        val xs = pts.map(_(j)).sorted
        val gap = xs.indices.map(i => math.max(math.abs((i + 1.0) / n - cdf(xs(i))), math.abs(i.toDouble / n - cdf(xs(i))))).max
        assert(gap <= eps, s"$k axis $j: sup |F_n - F| = $gap > $eps")
      }
    }
  }

  test("the Student t CDF near 0 without cancellation") {
    for (nu <- Seq(1.0, 2.0, 5.0); t <- Seq(1e-9, -1e-9, 1e-15) ++ (if (nu < 3) Seq(3e-5) else Nil)) { // nu 5: f(0) t to O(t^3)
      val exact = nu match {
        case 1.0 => 0.5 + math.atan(t) / math.Pi
        case 2.0 => 0.5 + t / (2 * math.sqrt(2 + t * t))
        case _ => 0.5 + t * math.exp(Special.logGamma(3.0) - Special.logGamma(2.5)) / math.sqrt(5 * math.Pi) // f(0) t
      }
      assert(math.abs(Special.studentTCdf(nu, t) - exact) <= 2e-16, s"nu $nu, t $t")
    }
  }
}
