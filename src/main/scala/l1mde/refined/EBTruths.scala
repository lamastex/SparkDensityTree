/*
 * SPDX-License-Identifier: Apache-2.0
 * Copyright 2026 The SparkDensityTree Authors
 *
 * What the two harness apps share : EBHarness (the L1 error of s*_n
 * against n) and EBSelect (the gap search on P and on P_c). Kept apart so each app's overlays stay under the harness's cap
 * (about 88.7 KB of source per build step until lifts it).
 *
 * The truths with jumps and zero mass inside the hull (the team, 2026-12-03 ~22:55: "lots of real world densities will
 * have jumps and zero masses inside the support region/hull"), beside Samplers' smooth ones: the C^k box line mixture
 * (harness extension 2; k = -1 its uniform-box member), the boundary variant (harness extension 3), the spherical shell and
 * the fat Cantor product. Each draw is redrawn until the closed form is positive at it, so a boundary point rounded
 * across a face never reaches L1Evaluator.term with f = 0.
 */
package l1mde.refined

import org.apache.spark.SparkContext
import org.apache.spark.rdd.RDD

/** prod_j of the Beta(s, s) density rescaled to [lo_j, hi_j), s > 1: exactly C^(s-2) on R^d for integer s, 0 on the
  * faces. The uniform box (s = 1) is Samplers' UniformBox. */
final class BetaBox(val lo: Array[Double], val hi: Array[Double], val shape: Double) extends TestDensity {
  require(lo.nonEmpty && hi.length == lo.length && lo.indices.forall(j => lo(j) < hi(j)) && shape > 1,
    "BetaBox: lo < hi and shape > 1")
  val dim: Int = lo.length
  private val logNorm = -dim * Special.logBeta(shape, shape) - lo.indices.map(j => math.log(hi(j) - lo(j))).sum

  def draw(r: Rng): Array[Double] = {
    var x: Array[Double] = null
    while (x == null) {
      val c = Array.tabulate(dim) { j =>
        val g1 = Draw.gamma(r, shape)
        lo(j) + (hi(j) - lo(j)) * (g1 / (g1 + Draw.gamma(r, shape)))
      }
      if (logDensity(c) > Double.NegativeInfinity) x = c
    }
    x
  }

  def logDensity(x: Array[Double]): Double = {
    var s = logNorm
    var j = 0
    while (j < dim && s > Double.NegativeInfinity) {
      val u = (x(j) - lo(j)) / (hi(j) - lo(j))
      s = if (u > 0 && u < 1) s + (shape - 1) * (math.log(u) + java.lang.Math.log1p(-u)) else Double.NegativeInfinity
      j += 1
    }
    s
  }

  val positiveEverywhere: Boolean = false

  /** I_u(s, s) at u = (x - lo_j) / (hi_j - lo_j): the axes are independent Beta(s, s). */
  override def marginalCdf(j: Int): Option[Double => Double] = {
    val (a, b, s) = (lo(j), hi(j), shape)
    Some(x => Special.regIncBeta(s, s, (x - a) / (b - a)))
  }
}

/** The uniform density on the shell {r1 <= |x| < r2} of R^d: a uniform direction times the radius by inversion of
  * r^(d-1) on [r1, r2). Zero mass in the hole, inside the hull. */
final class SphericalShell(val dim: Int, val r1: Double, val r2: Double) extends TestDensity {
  require(dim >= 1 && r1 >= 0 && r1 < r2 && !r2.isInfinite, "SphericalShell: d >= 1 and 0 <= r1 < r2 finite")
  private val p1 = math.pow(r1, dim)
  private val p2 = math.pow(r2, dim)
  val logVolume: Double = 0.5 * dim * math.log(math.Pi) - Special.logGamma(0.5 * dim + 1) + math.log(p2 - p1)

  def inside(x: Array[Double]): Boolean = { val rho = Special.norm(x); rho >= r1 && rho < r2 }

  def draw(r: Rng): Array[Double] = {
    var x: Array[Double] = null
    while (x == null) {
      val rho = math.pow(p1 + r.uniform() * (p2 - p1), 1.0 / dim)
      val c = Draw.sphere(r, dim).map(_ * rho)
      if (inside(c)) x = c
    }
    x
  }

  def logDensity(x: Array[Double]): Double = if (inside(x)) -logVolume else Double.NegativeInfinity

  val positiveEverywhere: Boolean = false
}

/** The product over d axes of the fat (Smith-Volterra) Cantor set C_N at depth N, shifted by `offset` on every axis:
  * from [0, 1), step n = 1..N removes the open middle of length 4^-n from each of its 2^(n-1) intervals, leaving measure
  * 1/2 + 2^-(N+1); the density is its inverse on the set, per axis. The ends are dyadic with at most 2N + 2 bits, so
  * the descent is exact for N <= 24; offset 0 aligns C_N with the dyadic grid, an irrational one never does. */
final class FatCantor(val dim: Int, val depth: Int, val offset: Double) extends TestDensity {
  require(dim >= 1 && depth >= 0 && depth <= 24 && !offset.isNaN && !offset.isInfinite,
    "FatCantor: d >= 1, 0 <= N <= 24 and a finite offset")
  val measure: Double = 0.5 + java.lang.Math.scalb(1.0, -depth - 1)
  private val logInside = -dim * math.log(measure)

  /** y in C_N, unshifted. */
  def inSet(y: Double): Boolean = y >= 0.0 && y < 1.0 && {
    var a = 0.0
    var b = 1.0
    var n = 1
    var in = true
    while (in && n <= depth) {
      val m = 0.5 * (a + b)
      val h = java.lang.Math.scalb(1.0, -2 * n - 1)
      if (y > m - h && y < m + h) in = false else if (y < m) b = m - h else a = m + h
      n += 1
    }
    in
  }

  /** Each of the 2^N intervals carries the same mass: a uniform path, then a uniform point of its interval. */
  def draw(r: Rng): Array[Double] = {
    var x: Array[Double] = null
    while (x == null) {
      val c = Array.fill(dim) {
        var a = 0.0
        var b = 1.0
        for (n <- 1 to depth) {
          val m = 0.5 * (a + b)
          val h = java.lang.Math.scalb(1.0, -2 * n - 1)
          if (r.nextInt(2) == 0) b = m - h else a = m + h
        }
        var v = b
        while (v >= b) v = a + (b - a) * r.uniform()
        v + offset
      }
      if (logDensity(c) > Double.NegativeInfinity) x = c
    }
    x
  }

  def logDensity(x: Array[Double]): Double = if (x.forall(v => inSet(v - offset))) logInside else Double.NegativeInfinity

  val positiveEverywhere: Boolean = false
}

object EBTruths {

  /** SplitMix64's finaliser, as Selection.mix64. */
  def mix64(z0: Long): Long = {
    var z = z0 + 0x9e3779b97f4a7c15L
    z = (z ^ (z >>> 30)) * 0xbf58476d1ce4e5b9L
    z = (z ^ (z >>> 27)) * 0x94d049bb133111ebL
    z ^ (z >>> 31)
  }

  def kernel(s: String): Kernel = s match {
    case "gauss" => GaussianKernel
    case k if k.startsWith("t") => StudentTKernel(k.drop(1).toDouble)
    case other => throw new IllegalArgumentException(s"EBHarness: unknown kernel $other (gauss, t<nu>)")
  }

  /** The truths by name: cross2d:K, cross2d:K1:K2 (a kernel per segment), cross10d:K (K = gauss or t<nu>), uniform:d,
    * radial:d:a:b, ell:K:mu:s (mu and s comma-separated, scale matrix diag(s^2)); with jumps: ck:d:k:sigma,
    * boundary:d:k:sigma:lambda, shell:d:r1:r2, cantor:d:N:offset (offset a number, or irr for sqrt(2) - 1). */
  def truth(spec: String): TestDensity = spec.split(":") match {
    case Array("cross2d", k) => Crosses.cross2D(kernel(k))
    case Array("cross2d", k1, k2) => Crosses.cross2D(kernel(k1), kernel(k2))
    case Array("cross10d", k) => Crosses.cross10D(kernel(k))
    case Array("uniform", d) => Crosses.uniformCube(d.toInt)
    case Array("radial", d, a, b) => Crosses.radial(d.toInt, a.toDouble, b.toDouble)
    case Array("ck", d, k, s) => ckLine(d.toInt, k.toInt, s.toDouble)
    case Array("boundary", d, k, s, l) =>
      require(l.toDouble > 0 && l.toDouble < 1, s"EBHarness: lambda in (0, 1), got $l")
      new Mixture(Array(l.toDouble, 1 - l.toDouble), Array(Crosses.uniformCube(d.toInt), ckLine(d.toInt, k.toInt, s.toDouble)))
    case Array("shell", d, r1, r2) => new SphericalShell(d.toInt, r1.toDouble, r2.toDouble)
    case Array("cantor", d, n, o) => new FatCantor(d.toInt, n.toInt, if (o == "irr") math.sqrt(2.0) - 1 else o.toDouble)
    case Array("ell", k, mu, s) => // anisotropic: a kernel at mu with scale matrix diag(s^2), as EBBurstsApp's stress truth
      val (m, sd) = (mu.split(",").map(_.toDouble), s.split(",").map(_.toDouble))
      require(m.length == sd.length && sd.forall(v => v > 0 && !v.isInfinite) && m.forall(v => !v.isNaN && !v.isInfinite),
        s"EBHarness: ell needs a finite centre and one finite positive scale per coordinate, got $spec")
      new Elliptical(kernel(k), m, Array.tabulate(m.length, m.length)((i, j) => if (i == j) sd(i) * sd(i) else 0.0))
    case _ => throw new IllegalArgumentException(s"EBHarness: unknown truth $spec")
  }

  /** The C^k line mixture (harness extension 2): Dfn-BetaLineMixture's positions t_i = i / 11, i = 1..10, and Beta(1/4, 1/4)
    * weights, as Ex-Cross10D, on the diagonal (s, ..., s) -> (1 - s, ..., 1 - s) and (for d >= 2) the alternating one
    * (1 - s, s, ...) -> (s, 1 - s, ...), each component a box of half-width s = sigma at mu_i: Beta(k + 2, k + 2) per axis
    * (C^k), or for k = -1 the uniform box (a jump at every face; zero-mass gaps along a diagonal when sigma < 1/24).
    * Supported in [0, 1]^d; the positions are not dyadic. */
  def ckLine(d: Int, k: Int, sigma: Double): Mixture = {
    require(d >= 1 && k >= -1 && sigma > 0 && sigma < 0.5, s"ckLine: d >= 1, k >= -1 and 0 < sigma < 1/2, got $d, $k, $sigma")
    val lo = Array.fill(d)(sigma)
    val hi = Array.fill(d)(1 - sigma)
    val alt = Array.tabulate(d)(j => if (j % 2 == 0) 1 - sigma else sigma)
    val segments = if (d == 1) Seq((lo, hi)) else Seq((lo, hi), (alt, alt.map(1 - _)))
    val ts = Array.tabulate(10)(i => (i + 1) / 11.0)
    val g = ts.map(t => math.pow(t * (1 - t), -0.75))
    val parts = for ((a, b) <- segments; i <- ts.indices) yield {
      val mu = Array.tabulate(d)(j => a(j) + ts(i) * (b(j) - a(j)))
      val (boxLo, boxHi) = (mu.map(_ - sigma), mu.map(_ + sigma))
      (g(i) / g.sum / segments.length,
        (if (k == -1) new UniformBox(boxLo, boxHi) else new BetaBox(boxLo, boxHi, k + 2.0)): TestDensity)
    }
    new Mixture(parts.map(_._1).toArray, parts.map(_._2).toArray)
  }

  /** The point with this id, a function of (seed, id) alone, so no partitioning changes the sample. */
  def point(f: TestDensity, seed: Long, id: Long): Array[Double] = f.draw(new Rng(mix64(seed ^ mix64(id))))

  def finite(x: Array[Double]): Boolean = x.forall(v => !v.isNaN && !v.isInfinite)

  /** Cor-Transform's map per coordinate, into (-1, 1), and log of its Jacobian. */
  def transform(x: Array[Double]): Array[Double] = x.map(v => v / (1 + math.abs(v)))
  def logJacobian(x: Array[Double]): Double = x.map(v => -2 * java.lang.Math.log1p(math.abs(v))).sum

  /** Count, mean and sum of squared deviations, merged by Chan's rule. */
  final case class Moments(n: Long, mean: Double, m2: Double) {
    def add(t: Double): Moments = {
      val n1 = n + 1
      val delta = t - mean
      val mean1 = mean + delta / n1
      Moments(n1, mean1, m2 + delta * (t - mean1))
    }
    def merge(o: Moments): Moments =
      if (n == 0) o else if (o.n == 0) this
      else {
        val nn = n + o.n
        val delta = o.mean - mean
        Moments(nn, mean + delta * o.n / nn, m2 + o.m2 + delta * delta * n.toDouble * o.n / nn)
      }
    def stdErr: Double = math.sqrt(m2 / (n - 1) / n)
  }

  /** The finite points' count, the non-finite ones' count, and the box hull of the finite ones. */
  def hull(points: RDD[Array[Double]], d: Int): (Long, Long, Array[Double], Array[Double]) = {
    type Hull = (Long, Long, Array[Double], Array[Double])
    val zero: Hull = (0L, 0L, Array.fill(d)(Double.PositiveInfinity), Array.fill(d)(Double.NegativeInfinity))
    points.treeAggregate(zero)(
      (acc, x) =>
        if (!finite(x)) (acc._1, acc._2 + 1, acc._3, acc._4)
        else {
          var j = 0
          while (j < d) { acc._3(j) = math.min(acc._3(j), x(j)); acc._4(j) = math.max(acc._4(j), x(j)); j += 1 }
          (acc._1 + 1, acc._2, acc._3, acc._4)
        },
      (a, b) => (a._1 + b._1, a._2 + b._2, Array.tabulate(d)(j => math.min(a._3(j), b._3(j))),
        Array.tabulate(d)(j => math.max(a._4(j), b._4(j)))))
  }

  /** The L1 error of hist against the truth f by Monte Carlo (L1Evaluator.term), draws (mcSeed, id) spread over
    * `parts` partitions; with `transformed`, hist lives on Cor-Transform's image and f_n is its pull-back. Also the
    * number of draws outside hist's root box. */
  def monteCarloL1(sc: SparkContext, f: TestDensity, hist: LeafHistogram, transformed: Boolean, mcSeed: Long,
                   draws: Long, parts: Int): (Moments, Long) = {
    val massN = hist.mass
    val hB = sc.broadcast(hist)
    val res = sc.range(0L, draws, 1L, parts).mapPartitions { ids =>
      val h = hB.value
      var m = Moments(0L, 0.0, 0.0)
      var o = 0L
      ids.foreach { id =>
        val y = f.draw(new Rng(mix64(mcSeed ^ mix64(id))))
        val z = if (transformed) transform(y) else y
        if (!h.root.contains(z)) o += 1
        val hz = h.heightAt(z)
        val lh = if (hz == 0.0) Double.NegativeInfinity else math.log(hz) + (if (transformed) logJacobian(y) else 0.0)
        m = m.add(L1Evaluator.term(f.logDensity(y), lh, massN))
      }
      Iterator((m, o))
    }.treeReduce((x, y) => (x._1.merge(y._1), x._2 + y._2))
    hB.destroy()
    res
  }

  def json(fields: (String, Any)*): String =
    fields.map { case (k, v) =>
      val vs = v match {
        case s: String => "\"" + s.replace("\"", "'") + "\""
        case x => x.toString
      }
      "\"" + k + "\":" + vs
    }.mkString("{", ",", "}")

  /** key=value arguments; numbers may be written 1e5. */
  def longs(kv: Map[String, String], k: String, dflt: String): Vector[Long] =
    kv.getOrElse(k, dflt).split(",").map(_.trim).filter(_.nonEmpty).map(s => BigDecimal(s).toLongExact).toVector
}
