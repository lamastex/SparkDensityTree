/*
 * SPDX-License-Identifier: Apache-2.0
 * Copyright 2026 The SparkDensityTree Authors
 *
 * The test densities of the harness runs (the plan
 * the L1MDE monograph, Sec. 4), each with an exact sampler and its closed form.
 * Overlaid by ias.spark --overlay at src/main/scala/l1mde/refined/Samplers.scala.
 *
 * Every kernel is spherical in standard form (location 0, scale I): its density depends on |y| only, and a draw is |Y|
 * times a uniform direction.
 * - Gaussian.
 * - Student t with nu degrees of freedom: Y = Z / sqrt(W / nu), W ~ chi-square(nu); nu = 1 is the Cauchy case.
 * - The exploding heavy-tailed radial kernel C |y|^-a (1 + |y|)^-b, 0 < a < d < a + b: unbounded at 0, with tail
 *   index a + b - d. |Y| = G1 / G2 with G1 ~ Gamma(d - a) and G2 ~ Gamma(a + b - d), which is B / (1 - B) for
 *   B ~ Beta(d - a, a + b - d), and C = Gamma(d/2) / (2 pi^(d/2) Beta(d - a, a + b - d)).
 * An Elliptical density puts a kernel at a location mu with a scale matrix Sigma = L L^T: X = mu + L Y. The Beta line
 * mixtures of the book (Dfn-BetaLineMixture, Ex-Cross2D, Ex-Cross10D) take a kernel per segment, so heavy-tailed and
 * exploding components can sit on different lines of one mixture. The uniform on a box is the bounded control.
 * No sampler emits a non-finite coordinate: a draw whose radius is 0 or overflows is redrawn, an event of probability
 * 0 in exact arithmetic (ExactLabel's label throws on a non-finite coordinate). The heavy-tailed radii are ratios of
 * Gamma draws taken in logs, so a small shape does not underflow a factor to 0 and truncate its tail.
 */
package l1mde.refined

/** The random source: SplitMix64 (java.util.SplittableRandom), with independent streams by split, one per task. */
final class Rng private (s: java.util.SplittableRandom) {
  def this(seed: Long) = this(new java.util.SplittableRandom(seed))

  private var spare: Double = Double.NaN

  /** Uniform on [0, 1). */
  def uniform(): Double = s.nextDouble()

  /** Uniform on (0, 1). */
  def uniformOpen(): Double = {
    var u = s.nextDouble()
    while (u == 0.0) u = s.nextDouble()
    u
  }

  def nextInt(bound: Int): Int = s.nextInt(bound)

  /** Standard normal, by Marsaglia's polar method (two per round; the second is kept for the next call). */
  def gaussian(): Double =
    if (!spare.isNaN) { val g = spare; spare = Double.NaN; g }
    else {
      var u = 0.0
      var v = 0.0
      var q = 0.0
      do {
        u = 2 * s.nextDouble() - 1
        v = 2 * s.nextDouble() - 1
        q = u * u + v * v
      } while (q >= 1 || q == 0)
      val m = math.sqrt(-2 * math.log(q) / q)
      spare = v * m
      u * m
    }

  /** An independent stream. */
  def split(): Rng = new Rng(s.split())
}

object Special {
  private val LanczosG = 7.0
  private val LanczosC = Array(
    0.99999999999980993, 676.5203681218851, -1259.1392167224028, 771.32342877765313, -176.61502916214059,
    12.507343278686905, -0.13857109526572012, 9.9843695780195716e-6, 1.5056327351493116e-7)

  /** log Gamma(x) for x > 0: Lanczos's approximation (g = 7, nine terms) from 1/2 up, the reflection formula below. */
  def logGamma(x: Double): Double = {
    require(x > 0 && !x.isInfinite, s"logGamma: x must be positive and finite, got $x")
    if (x < 0.5) math.log(math.Pi / math.sin(math.Pi * x)) - logGamma(1 - x)
    else {
      val z = x - 1
      var a = LanczosC(0)
      var i = 1
      while (i < LanczosC.length) { a += LanczosC(i) / (z + i); i += 1 }
      val t = z + LanczosG + 0.5
      0.5 * math.log(2 * math.Pi) + (z + 0.5) * math.log(t) - t + math.log(a)
    }
  }

  def logBeta(a: Double, b: Double): Double = logGamma(a) + logGamma(b) - logGamma(a + b)

  /** log(1 + t^2), without overflow for large t. */
  def log1pSq(t: Double): Double = if (t > 1e150) 2 * math.log(t) else java.lang.Math.log1p(t * t)

  /** The Euclidean norm, scaled so that no square overflows or underflows. */
  def norm(y: Array[Double]): Double = {
    var m = 0.0
    y.foreach(v => m = math.max(m, math.abs(v)))
    if (m == 0.0 || m.isInfinite) m
    else {
      var s = 0.0
      y.foreach { v => val t = v / m; s += t * t }
      m * math.sqrt(s)
    }
  }

  /** log of sum_k exp(xs_k), stably; -infinity for an empty array or one of -infinities. */
  def logSumExp(xs: Array[Double]): Double = {
    val m = if (xs.isEmpty) Double.NegativeInfinity else xs.max
    if (m.isInfinite) m else m + math.log(xs.map(v => math.exp(v - m)).sum)
  }

  private val Tiny = 1e-300

  /** The regularised incomplete gamma (P(a, x), Q(a, x) = 1 - P), a > 0, x >= 0: the series below a + 1, the continued
    * fraction (modified Lentz) above, each giving the side that does not cancel (the marginal CDFs of t1=true). */
  def regIncGamma(a: Double, x: Double): (Double, Double) = {
    require(a > 0 && x >= 0 && !x.isNaN, s"regIncGamma: a > 0 and x >= 0, got $a, $x")
    if (x == 0.0) (0.0, 1.0)
    else if (x.isInfinite) (1.0, 0.0)
    else {
      val pre = math.exp(a * math.log(x) - x - logGamma(a))
      if (x < a + 1) {
        var ap = a
        var del = 1.0 / a
        var sum = del
        var i = 0
        while (i < 100000 && math.abs(del) > math.abs(sum) * 1e-17) { ap += 1; del *= x / ap; sum += del; i += 1 }
        val p = sum * pre
        (p, 1 - p)
      } else {
        var b = x + 1 - a
        var c = 1 / Tiny
        var d = 1 / b
        var h = d
        var i = 1
        var done = false
        while (!done && i < 100000) {
          val an = -i * (i - a)
          b += 2
          d = an * d + b; if (math.abs(d) < Tiny) d = Tiny
          c = b + an / c; if (math.abs(c) < Tiny) c = Tiny
          d = 1 / d
          val del = d * c
          h *= del
          done = math.abs(del - 1) < 5e-16 // within 2 ulp of 1
          i += 1
        }
        val q = pre * h
        (1 - q, q)
      }
    }
  }

  /** The continued fraction of the incomplete beta (modified Lentz). */
  private def betaCf(a: Double, b: Double, x: Double): Double = {
    val (qab, qap, qam) = (a + b, a + 1, a - 1)
    var c = 1.0
    var d = 1 - qab * x / qap
    if (math.abs(d) < Tiny) d = Tiny
    d = 1 / d
    var h = d
    var m = 1
    var done = false
    while (!done && m < 100000) {
      val m2 = 2 * m
      var aa = m * (b - m) * x / ((qam + m2) * (a + m2))
      d = 1 + aa * d; if (math.abs(d) < Tiny) d = Tiny
      c = 1 + aa / c; if (math.abs(c) < Tiny) c = Tiny
      d = 1 / d
      h *= d * c
      aa = -(a + m) * (qab + m) * x / ((a + m2) * (qap + m2))
      d = 1 + aa * d; if (math.abs(d) < Tiny) d = Tiny
      c = 1 + aa / c; if (math.abs(c) < Tiny) c = Tiny
      d = 1 / d
      val del = d * c
      h *= del
      done = math.abs(del - 1) < 5e-16 // within 2 ulp of 1
      m += 1
    }
    h
  }

  /** The regularised incomplete beta I_x(a, b), a, b > 0: the continued fraction on the side where it converges fast. */
  def regIncBeta(a: Double, b: Double, x: Double): Double = {
    require(a > 0 && b > 0 && !x.isNaN, s"regIncBeta: a, b > 0 and x a number, got $a, $b, $x")
    if (x <= 0.0) 0.0
    else if (x >= 1.0) 1.0
    else {
      val bt = math.exp(logGamma(a + b) - logGamma(a) - logGamma(b) + a * math.log(x) + b * java.lang.Math.log1p(-x))
      if (x < (a + 1) / (a + b + 2)) bt * betaCf(a, b, x) / a else 1 - bt * betaCf(b, a, 1 - x) / b
    }
  }

  /** The standard normal CDF: (1 + P(1/2, z^2 / 2)) / 2 at and above 0, Q(1/2, z^2 / 2) / 2 below (no cancellation). */
  def normalCdf(z: Double): Double = {
    require(!z.isNaN, "normalCdf: z is NaN")
    val (p, q) = regIncGamma(0.5, 0.5 * z * z)
    if (z >= 0) 0.5 + 0.5 * p else 0.5 * q
  }

  /** The Student t CDF with nu degrees of freedom: the tail I_{nu / (nu + t^2)}(nu / 2, 1 / 2) / 2; below t^2 = nu as
    * 1/2 - I_{t^2 / (nu + t^2)}(1 / 2, nu / 2) / 2, so 1 - x is never formed by cancellation (the review of S1, NIT). */
  def studentTCdf(nu: Double, t: Double): Double = {
    require(nu > 0 && !t.isNaN, s"studentTCdf: nu > 0 and t a number, got $nu, $t")
    val t2 = t * t
    val tail = if (t2 < nu) 0.5 - 0.5 * regIncBeta(0.5, 0.5 * nu, t2 / (nu + t2)) else 0.5 * regIncBeta(0.5 * nu, 0.5, nu / (nu + t2))
    if (t >= 0) 1 - tail else tail
  }
}

object Draw {
  /** Gamma(shape, 1), by Marsaglia and Tsang (2000); below shape 1, Gamma(shape + 1) U^(1/shape). */
  def gamma(r: Rng, shape: Double): Double = {
    require(shape > 0, s"gamma: the shape must be positive, got $shape")
    if (shape < 1) gamma(r, shape + 1) * math.pow(r.uniformOpen(), 1 / shape)
    else {
      val d = shape - 1.0 / 3
      val c = 1 / math.sqrt(9 * d)
      var out = Double.NaN
      while (out.isNaN) {
        var x = 0.0
        var v = 0.0
        do { x = r.gaussian(); v = 1 + c * x } while (v <= 0)
        v = v * v * v
        val u = r.uniformOpen()
        if (u < 1 - 0.0331 * x * x * x * x || math.log(u) < 0.5 * x * x + d * (1 - v + math.log(v))) out = d * v
      }
      out
    }
  }

  /** log of a Gamma(shape, 1) draw, from the same uniforms as gamma: below shape 1, log Gamma(shape + 1) + log(U) / shape,
    * finite where U^(1/shape) underflows to 0 (shape below about 0.05). */
  def logGammaVariate(r: Rng, shape: Double): Double = {
    require(shape > 0, s"logGammaVariate: the shape must be positive, got $shape")
    if (shape < 1) logGammaVariate(r, shape + 1) + math.log(r.uniformOpen()) / shape
    else math.log(gamma(r, shape))
  }

  def chiSquare(r: Rng, nu: Double): Double = 2 * gamma(r, nu / 2)

  /** A uniform direction on the unit sphere of R^d (a normalised Gaussian vector). */
  def sphere(r: Rng, d: Int): Array[Double] = {
    var y: Array[Double] = null
    var n = 0.0
    while (n == 0.0) { y = Array.fill(d)(r.gaussian()); n = Special.norm(y) }
    y.map(_ / n)
  }
}

/** A spherical kernel on R^d in standard form. */
sealed trait Kernel extends Serializable {
  /** log of the standard density at a point of norm rho. */
  def logAtRadius(rho: Double, d: Int): Double

  /** The norm of one standard draw. */
  def drawRadius(r: Rng, d: Int): Double

  def validFor(d: Int): Boolean = d >= 1

  /** The CDF of one coordinate of a standard draw (the same in every d by spherical symmetry), when it has a closed form. */
  def marginalCdf: Option[Double => Double] = None
}

case object GaussianKernel extends Kernel {
  def logAtRadius(rho: Double, d: Int): Double = -0.5 * rho * rho - 0.5 * d * math.log(2 * math.Pi)
  def drawRadius(r: Rng, d: Int): Double = math.sqrt(Draw.chiSquare(r, d))
  override def marginalCdf: Option[Double => Double] = Some((z: Double) => Special.normalCdf(z))
}

final case class StudentTKernel(nu: Double) extends Kernel {
  require(nu > 0, s"StudentTKernel: nu must be positive, got $nu")

  def logAtRadius(rho: Double, d: Int): Double =
    Special.logGamma((nu + d) / 2) - Special.logGamma(nu / 2) - 0.5 * d * math.log(nu * math.Pi) -
      0.5 * (nu + d) * Special.log1pSq(rho / math.sqrt(nu))

  /** sqrt(chi2_d / (chi2_nu / nu)) = sqrt(nu G_{d/2} / G_{nu/2}), the ratio taken in logs. */
  def drawRadius(r: Rng, d: Int): Double =
    math.exp(0.5 * (Draw.logGammaVariate(r, 0.5 * d) - Draw.logGammaVariate(r, 0.5 * nu) + math.log(nu)))

  /** One coordinate of the multivariate t_nu is t_nu. */
  override def marginalCdf: Option[Double => Double] = Some(t => Special.studentTCdf(nu, t))
}

final case class ExplodingRadialKernel(a: Double, b: Double) extends Kernel {
  override def validFor(d: Int): Boolean = d >= 1 && a > 0 && a < d && a + b > d

  def logAtRadius(rho: Double, d: Int): Double =
    Special.logGamma(0.5 * d) - math.log(2) - 0.5 * d * math.log(math.Pi) - Special.logBeta(d - a, a + b - d) -
      a * math.log(rho) - b * java.lang.Math.log1p(rho)

  /** G1 / G2, the ratio taken in logs. */
  def drawRadius(r: Rng, d: Int): Double =
    math.exp(Draw.logGammaVariate(r, d - a) - Draw.logGammaVariate(r, a + b - d))
}

/** A density on R^d with an exact sampler and its closed form. */
trait TestDensity extends Serializable {
  def dim: Int

  /** One draw; never a non-finite coordinate. */
  def draw(r: Rng): Array[Double]

  def logDensity(x: Array[Double]): Double

  /** True when the density is positive on all of R^d: then E_f |1 - f_n / f| is the whole L1 error. */
  def positiveEverywhere: Boolean

  /** The CDF of coordinate j, when it has a closed form (t1=true, an ORACLE map: never an estimator). */
  def marginalCdf(j: Int): Option[Double => Double] = None
}

/** A kernel at the location mu with the scale matrix sigma = L L^T: X = mu + L Y. */
final class Elliptical(val kernel: Kernel, val mu: Array[Double], sigma: Array[Array[Double]]) extends TestDensity {
  val dim: Int = mu.length
  require(kernel.validFor(dim), s"Elliptical: $kernel is not a density on R^$dim")
  private val l = Linalg.cholesky(sigma)
  private val logDetL = (0 until dim).map(i => math.log(l(i)(i))).sum

  def draw(r: Rng): Array[Double] = {
    var x: Array[Double] = null
    while (x == null) {
      val rho = kernel.drawRadius(r, dim)
      if (rho > 0 && !rho.isInfinite && !rho.isNaN) {
        val y = Draw.sphere(r, dim).map(_ * rho)
        val c = Linalg.affine(mu, l, y)
        if (c.forall(v => !v.isNaN && !v.isInfinite)) x = c
      }
    }
    x
  }

  def logDensity(x: Array[Double]): Double = {
    require(x.length == dim, "Elliptical: dimension of the point")
    val y = Linalg.solveLower(l, Array.tabulate(dim)(i => x(i) - mu(i)))
    kernel.logAtRadius(Special.norm(y), dim) - logDetL
  }

  val positiveEverywhere: Boolean = true

  /** X_j = mu_j + (row j of L) . Y, which by spherical symmetry is mu_j + sqrt(Sigma_jj) Y_1 in law. */
  override def marginalCdf(j: Int): Option[Double => Double] = {
    val s = math.sqrt((0 to j).map(k => l(j)(k) * l(j)(k)).sum)
    val m = mu(j)
    kernel.marginalCdf.map(f => (x: Double) => f((x - m) / s))
  }
}

/** The uniform density on the box prod_j [lo_j, hi_j). */
final class UniformBox(val lo: Array[Double], val hi: Array[Double]) extends TestDensity {
  require(lo.nonEmpty && hi.length == lo.length && lo.indices.forall(j => lo(j) < hi(j)), "UniformBox: lo < hi")
  val dim: Int = lo.length
  val volume: Double = lo.indices.map(j => hi(j) - lo(j)).product
  private val logVolume = math.log(volume)

  def contains(x: Array[Double]): Boolean = x.indices.forall(j => x(j) >= lo(j) && x(j) < hi(j))

  def draw(r: Rng): Array[Double] = Array.tabulate(dim) { j =>
    var v = hi(j)
    while (v >= hi(j)) v = lo(j) + (hi(j) - lo(j)) * r.uniform()
    v
  }

  def logDensity(x: Array[Double]): Double = if (contains(x)) -logVolume else Double.NegativeInfinity

  val positiveEverywhere: Boolean = false

  override def marginalCdf(j: Int): Option[Double => Double] = {
    val (a, b) = (lo(j), hi(j))
    Some(x => if (x <= a) 0.0 else if (x >= b) 1.0 else (x - a) / (b - a))
  }
}

/** A finite mixture; the weights are normalised to sum to 1. */
final class Mixture(rawWeights: Array[Double], val components: Array[TestDensity]) extends TestDensity {
  require(components.nonEmpty && rawWeights.length == components.length, "Mixture: one weight per component")
  require(rawWeights.forall(w => w > 0 && !w.isInfinite), "Mixture: the weights are positive and finite")
  val dim: Int = components(0).dim
  require(components.forall(_.dim == dim), "Mixture: the components share one dimension")
  val weights: Array[Double] = { val s = rawWeights.sum; rawWeights.map(_ / s) }
  private val logWeights = weights.map(math.log)
  private val cumulative = weights.scanLeft(0.0)(_ + _).tail

  def draw(r: Rng): Array[Double] = {
    val u = r.uniform()
    var k = 0
    while (k < cumulative.length - 1 && u >= cumulative(k)) k += 1
    components(k).draw(r)
  }

  def logDensity(x: Array[Double]): Double =
    Special.logSumExp(Array.tabulate(components.length)(k => logWeights(k) + components(k).logDensity(x)))

  val positiveEverywhere: Boolean = components.exists(_.positiveEverywhere)

  /** The weighted sum of the components' marginal CDFs, when every component has one. */
  override def marginalCdf(j: Int): Option[Double => Double] = {
    val fs = components.map(_.marginalCdf(j))
    if (fs.exists(_.isEmpty)) None
    else {
      val (w, g) = (weights, fs.map(_.get))
      Some(x => { var s = 0.0; var k = 0; while (k < g.length) { s += w(k) * g(k)(x); k += 1 }; math.min(1.0, s) })
    }
  }
}

/** Dfn-BetaLineMixture, with any kernel in place of the Gaussian, chosen per segment; and the other harness truths. */
object Crosses {
  final case class Segment(from: Array[Double], to: Array[Double], alpha: Double, beta: Double, kernel: Kernel)

  /** J segments a_j -> b_j and K locations mu_{j,k} = a_j + t_k (b_j - a_j) on each, t_k = k / (K + 1); the component
    * j,k is segment j's kernel at mu_{j,k} with the scale matrix sigma, with weight (1/J) g(t_k) / sum_k' g(t_k'), g the
    * Beta(alpha_j, beta_j) density. */
  def betaLineMixture(segments: Seq[Segment], k: Int, sigma: Array[Array[Double]]): Mixture = {
    require(segments.nonEmpty && k >= 1, "betaLineMixture: at least one segment and one location")
    val ts = Array.tabulate(k)(i => (i + 1).toDouble / (k + 1))
    val parts = segments.flatMap { s =>
      val g = ts.map(t => math.exp((s.alpha - 1) * math.log(t) + (s.beta - 1) * java.lang.Math.log1p(-t)))
      val gs = g.sum
      ts.indices.map { i =>
        val mu = Array.tabulate(s.from.length)(j => s.from(j) + ts(i) * (s.to(j) - s.from(j)))
        (g(i) / gs / segments.length, new Elliptical(s.kernel, mu, sigma): TestDensity)
      }
    }
    new Mixture(parts.map(_._1).toArray, parts.map(_._2).toArray)
  }

  /** Ex-Cross2D: segments (-5,-5) to (5,5) and (-5,5) to (5,-5), K = 10, sigma = I, alpha = beta = 0.25. */
  def cross2D(first: Kernel, second: Kernel): Mixture = betaLineMixture(Seq(
    Segment(Array(-5.0, -5.0), Array(5.0, 5.0), 0.25, 0.25, first),
    Segment(Array(-5.0, 5.0), Array(5.0, -5.0), 0.25, 0.25, second)), 10, Linalg.scaledIdentity(2, 1.0))

  def cross2D(kernel: Kernel): Mixture = cross2D(kernel, kernel)

  /** Ex-Cross10D: segments 0 to (1,...,1) and (1,0,...,1,0) to (0,1,...,0,1), sigma = 0.16 I; K = 10 and
    * alpha = beta = 0.25 as for the 2D cross (the book's source caveat: its source gives neither). */
  def cross10D(first: Kernel, second: Kernel): Mixture = betaLineMixture(Seq(
    Segment(Array.fill(10)(0.0), Array.fill(10)(1.0), 0.25, 0.25, first),
    Segment(Array.tabulate(10)(j => if (j % 2 == 0) 1.0 else 0.0), Array.tabulate(10)(j => if (j % 2 == 0) 0.0 else 1.0),
      0.25, 0.25, second)), 10, Linalg.scaledIdentity(10, 0.16))

  def cross10D(kernel: Kernel): Mixture = cross10D(kernel, kernel)

  /** The uniform on [0, 1)^d. */
  def uniformCube(d: Int): UniformBox = new UniformBox(Array.fill(d)(0.0), Array.fill(d)(1.0))

  /** The exploding heavy-tailed radial density at the origin with scale I (the plan's example: d = 2, a = 1.5, b = 1). */
  def radial(d: Int, a: Double, b: Double): Elliptical =
    new Elliptical(ExplodingRadialKernel(a, b), Array.fill(d)(0.0), Linalg.scaledIdentity(d, 1.0))
}

private[refined] object Linalg {
  def scaledIdentity(d: Int, s: Double): Array[Array[Double]] = Array.tabulate(d, d)((i, j) => if (i == j) s else 0.0)

  /** The lower Cholesky factor of a symmetric positive definite matrix. */
  def cholesky(a: Array[Array[Double]]): Array[Array[Double]] = {
    val d = a.length
    require(d >= 1 && a.forall(_.length == d), "cholesky: a square matrix")
    val l = Array.ofDim[Double](d, d)
    for (i <- 0 until d; j <- 0 to i) {
      var s = a(i)(j)
      var k = 0
      while (k < j) { s -= l(i)(k) * l(j)(k); k += 1 }
      if (i == j) {
        require(s > 0, "cholesky: the matrix is not positive definite")
        l(i)(i) = math.sqrt(s)
      } else l(i)(j) = s / l(j)(j)
    }
    l
  }

  /** mu + L y. */
  def affine(mu: Array[Double], l: Array[Array[Double]], y: Array[Double]): Array[Double] =
    Array.tabulate(mu.length) { i =>
      var s = mu(i)
      var k = 0
      while (k <= i) { s += l(i)(k) * y(k); k += 1 }
      s
    }

  /** L^{-1} v, by forward substitution. */
  def solveLower(l: Array[Array[Double]], v: Array[Double]): Array[Double] = {
    val y = new Array[Double](v.length)
    for (i <- v.indices) {
      var s = v(i)
      var k = 0
      while (k < i) { s -= l(i)(k) * y(k); k += 1 }
      y(i) = s / l(i)(i)
    }
    y
  }
}
