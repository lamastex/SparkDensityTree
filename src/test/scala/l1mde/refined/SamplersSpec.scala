/*
 * SPDX-License-Identifier: Apache-2.0
 * Copyright 2026 The SparkDensityTree Authors
 *
 * The samplers of the harness against their closed forms .
 * Overlaid at src/test/scala/l1mde/refined/SamplersSpec.scala; run with ias.spark submit --build-only --sbt
 * "testOnly l1mde.refined.SamplersSpec". Each kernel's radius |Y| on fixed bins against the integral of its closed form
 * (a wrong normalising constant or a wrong sampler fails it), directions, the affine map, the crosses on a box against
 * 2-D quadrature, and no non-finite draw under the heaviest tails.
 */
package l1mde.refined

import org.scalatest.FunSuite

class SamplersSpec extends FunSuite {

  private val N = 200000

  /** Composite Simpson on [a, b] with an even number n of panels. */
  private def simpson(g: Double => Double, a: Double, b: Double, n: Int): Double = {
    val h = (b - a) / n
    var s = g(a) + g(b)
    var i = 1
    while (i < n) { s += (if (i % 2 == 1) 4 else 2) * g(a + i * h); i += 1 }
    s * h / 3
  }

  /** P(r1 <= |Y| < r2) for a standard kernel: the integral of S_{d-1} r^(d-1) f(r), S_{d-1} = 2 pi^(d/2) / Gamma(d/2). */
  private def radialMass(k: Kernel, d: Int, r1: Double, r2: Double): Double = {
    val logS = math.log(2) + 0.5 * d * math.log(math.Pi) - Special.logGamma(0.5 * d)
    simpson(r => math.exp(logS + (d - 1) * math.log(r) + k.logAtRadius(r, d)), r1, r2, 4000)
  }

  private def within(freq: Double, p: Double, n: Int): Boolean =
    math.abs(freq - p) <= 5 * math.sqrt(p * (1 - p) / n) + 1e-5

  test("logGamma: known values and the recursion Gamma(x + 1) = x Gamma(x)") {
    assert(math.abs(Special.logGamma(1.0)) < 1e-14)
    assert(math.abs(Special.logGamma(2.0)) < 1e-14)
    assert(math.abs(Special.logGamma(5.0) - math.log(24)) < 1e-13)
    assert(math.abs(Special.logGamma(0.5) - 0.5 * math.log(math.Pi)) < 1e-14)
    assert(math.abs(Special.logGamma(0.25) - math.log(3.6256099082219083119)) < 1e-13)
    val r = new Rng(3)
    for (_ <- 1 to 10000) {
      val x = 1e-3 + 60 * r.uniform()
      val lhs = Special.logGamma(x + 1) - Special.logGamma(x)
      assert(math.abs(lhs - math.log(x)) < 1e-12 * math.max(1.0, math.abs(Special.logGamma(x + 1))), s"x = $x")
    }
  }

  test("each kernel's sampler matches its closed form: |Y| on bins against quadrature, d = 1, 2, 10") {
    val edges = Array(0.01, 0.1, 0.5, 1.0, 2.0, 4.0, 8.0, 32.0, 256.0)
    val cases = Seq[(Kernel, Int)](
      GaussianKernel -> 1, GaussianKernel -> 2, GaussianKernel -> 10,
      StudentTKernel(1) -> 2, StudentTKernel(1.5) -> 2, StudentTKernel(2) -> 2, StudentTKernel(5) -> 10,
      StudentTKernel(1) -> 10, StudentTKernel(1.5) -> 10,
      ExplodingRadialKernel(1.5, 1) -> 2, ExplodingRadialKernel(0.5, 1) -> 1, ExplodingRadialKernel(5, 6) -> 10)
    for (((k, d), c) <- cases.zipWithIndex) {
      val f = new Elliptical(k, Array.fill(d)(0.0), Linalg.scaledIdentity(d, 1.0))
      val r = new Rng(100 + c)
      val radii = Array.fill(N)(Special.norm(f.draw(r)))
      for (b <- 0 until edges.length - 1) {
        val freq = radii.count(x => x >= edges(b) && x < edges(b + 1)).toDouble / N
        val p = radialMass(k, d, edges(b), edges(b + 1))
        assert(within(freq, p, N), s"$k in d = $d on [${edges(b)}, ${edges(b + 1)}): frequency $freq, closed form $p")
      }
    }
  }

  test("directions are uniform, and the affine map gives the stated density, mean and covariance") {
    val r = new Rng(7)
    val g = new Elliptical(StudentTKernel(1), Array(0.0, 0.0), Linalg.scaledIdentity(2, 1.0))
    val ys = Array.fill(N)(g.draw(r))
    for (sx <- Seq(true, false); sy <- Seq(true, false)) {
      val freq = ys.count(y => (y(0) >= 0) == sx && (y(1) >= 0) == sy).toDouble / N
      assert(within(freq, 0.25, N), s"quadrant ($sx, $sy): $freq")
    }
    val mu = Array(1.0, -2.0)
    val f = new Elliptical(GaussianKernel, mu, Array(Array(2.0, 0.6), Array(0.6, 1.0)))
    val det = 2.0 * 1.0 - 0.6 * 0.6
    for (_ <- 1 to 100) {
      val x = Array(10 * r.uniform() - 4, 10 * r.uniform() - 7)
      val (d0, d1) = (x(0) - mu(0), x(1) - mu(1))
      val q = (1.0 * d0 * d0 - 2 * 0.6 * d0 * d1 + 2.0 * d1 * d1) / det
      val expected = -math.log(2 * math.Pi) - 0.5 * math.log(det) - 0.5 * q
      assert(math.abs(f.logDensity(x) - expected) < 1e-12, s"at (${x(0)}, ${x(1)})")
    }
    val xs = Array.fill(N)(f.draw(r))
    val m0 = xs.map(_(0)).sum / N
    val m1 = xs.map(_(1)).sum / N
    assert(math.abs(m0 - 1) < 0.02 && math.abs(m1 + 2) < 0.02, s"mean ($m0, $m1)")
    val c00 = xs.map(x => (x(0) - m0) * (x(0) - m0)).sum / N
    val c01 = xs.map(x => (x(0) - m0) * (x(1) - m1)).sum / N
    val c11 = xs.map(x => (x(1) - m1) * (x(1) - m1)).sum / N
    assert(math.abs(c00 - 2) < 0.04 && math.abs(c01 - 0.6) < 0.03 && math.abs(c11 - 1) < 0.03, s"cov $c00 $c01 $c11")
  }

  test("the crosses: Dfn-BetaLineMixture's locations and weights, and the sampler on a box against 2-D quadrature") {
    val c = Crosses.cross2D(GaussianKernel)
    assert(c.dim == 2 && c.components.length == 20)
    assert(math.abs(c.weights.sum - 1) < 1e-12)
    for (j <- 0 until 2; k <- 0 until 10)
      assert(math.abs(c.weights(10 * j + k) - c.weights(10 * j + 9 - k)) < 1e-14, "Beta(0.25, 0.25) is symmetric")
    val mu = c.components(3).asInstanceOf[Elliptical].mu
    assert(math.abs(mu(0) - (-5 + 10.0 * 4 / 11)) < 1e-12 && mu(1) == mu(0), "t_k = k / (K + 1) on (-5,-5) -> (5,5)")
    // [0.2, 0.8) x [-0.3, 0.3) holds no location (they lie on |x| = |y|, at least 0.15 from it)
    val crosses = Seq(c, Crosses.cross2D(StudentTKernel(1)), Crosses.cross2D(StudentTKernel(1.5), ExplodingRadialKernel(1.5, 1)))
    for ((m, s) <- crosses.zipWithIndex) {
      val r = new Rng(200 + s)
      val freq = Array.fill(N)(m.draw(r)).count(x => x(0) >= 0.2 && x(0) < 0.8 && x(1) >= -0.3 && x(1) < 0.3).toDouble / N
      val p = simpson(x0 => simpson(x1 => math.exp(m.logDensity(Array(x0, x1))), -0.3, 0.3, 200), 0.2, 0.8, 200)
      assert(within(freq, p, N), s"cross $s: frequency $freq, closed form $p")
    }
    val c10 = Crosses.cross10D(StudentTKernel(5), ExplodingRadialKernel(5, 6))
    assert(c10.dim == 10 && c10.components.length == 20 && math.abs(c10.weights.sum - 1) < 1e-12)
  }

  test("no draw has a non-finite coordinate or a zero density, under the heaviest tails and sharpest explosions") {
    val r = new Rng(9)
    val fs = Seq[TestDensity](
      new Elliptical(StudentTKernel(1), Array.fill(10)(0.0), Linalg.scaledIdentity(10, 1.0)),
      Crosses.radial(2, 1.9, 0.15), Crosses.radial(1, 0.95, 0.1), Crosses.uniformCube(3))
    for (f <- fs; _ <- 1 to 100000) {
      val x = f.draw(r)
      assert(x.forall(v => !v.isNaN && !v.isInfinite))
      val lf = f.logDensity(x)
      assert(lf > Double.NegativeInfinity && !lf.isNaN)
    }
  }
}
