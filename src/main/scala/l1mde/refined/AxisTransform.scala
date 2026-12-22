/*
 * SPDX-License-Identifier: Apache-2.0
 * Copyright 2026 The SparkDensityTree Authors
 *
 * Tier 1 of the L1MDE monograph (the code lives under
 * ): per-axis maps T_j: R -> (0, 1), strictly increasing; the pipeline runs on y = T(x) in the
 * fixed root [0, 1)^d, and the estimate is read back in x with the X-SPACE heights mu_n(A) / vol_x(A) on the pulled-back
 * cells cut by a box B holding the sample (sec. 2 item 4, the default; the book's Cor-FittedMap).
 * - T_j = (1 - eta) T_fit + eta T0 (sec. 3). T_fit passes through knots (fromFit). The stand-in builder,
 *   AxisMap.levels + fromLevels: the dyadic probability levels k / 2^m with 2^m >= n / cap and the dyadic tail levels
 *   2^-j and 1 - 2^-j, at the order statistics of rank max(1, ceil(p n)), exact and partition-invariant (a distributed
 *   sort), nesting across bursts (sec. 7 (i)); T1a, the taut string in the DKW tube, is TautString. T0 is FIXED: the
 *   Cauchy-shaped t0(x) = (1 + x / (1 + |x|)) / 2, tabulated on the grid {0, +-2^k: k = -10..62} and itself beyond it,
 *   so every slope of T is at least eta times T0's on a window: the floor (U2) needs.
 * - Exact: abscissae are doubles (Dyadic), ordinates rationals; T is piecewise linear on the union of the knots and a
 *   Moebius map beyond them, so T(x), floor(T(x) 2^p), T^-1(y) and vol_x are exact rationals; no float decides a label.
 * T1b (sec. 3 (b)): fromLeaves, the CDF of a one-dimensional histogram (EBSelect's t1=mde: each axis's own s* on the
 * training points), knots at its leaves' dyadic edges, exact at any depth (fromFitDyadic). Two more builders: ecdf, the
 * empirical CDF at every distinct value, and fromCdf, a closed-form CDF at the same abscissae (with the truth's
 * marginal: t1=true, an ORACLE, never an estimator); fromFit is one merge pass, so a knot per point costs O(n log n).
 */
package l1mde.refined

/** An exact rational num / den, den > 0, in lowest terms; build with Rational.of. */
final class Rational private (val num: BigInt, val den: BigInt) extends Ordered[Rational] with Serializable {
  def +(o: Rational): Rational = Rational.of(num * o.den + o.num * den, den * o.den)
  def -(o: Rational): Rational = Rational.of(num * o.den - o.num * den, den * o.den)
  def *(o: Rational): Rational = Rational.of(num * o.num, den * o.den)
  def /(o: Rational): Rational = Rational.of(num * o.den, den * o.num)
  def compare(o: Rational): Int = (num * o.den).compare(o.num * den)
  def signum: Int = num.signum

  /** floor(this * 2^p), p >= 0, exactly. */
  def floorScaled(p: Int): BigInt = Rational.floorDiv(num << p, den)

  def toDouble: Double =
    new java.math.BigDecimal(num.bigInteger).divide(new java.math.BigDecimal(den.bigInteger), java.math.MathContext.DECIMAL64)
      .doubleValue

  override def equals(o: Any): Boolean = o match {
    case r: Rational => num == r.num && den == r.den
    case _ => false
  }
  override def hashCode: Int = (num, den).hashCode
  override def toString: String = s"$num/$den"
}

object Rational {
  def of(n: BigInt, d: BigInt): Rational = {
    require(d != 0, "Rational: a zero denominator")
    val g = n.gcd(d)
    if (d.signum < 0) new Rational(-n / g, -d / g) else new Rational(n / g, d / g)
  }
  def of(n: Long): Rational = of(BigInt(n), BigInt(1))
  def of(d: Dyadic): Rational = if (d.e >= 0) of(d.c << d.e, BigInt(1)) else of(d.c, BigInt(1) << -d.e)
  def of(x: Double): Rational = of(Dyadic.of(x))
  /** c / 2^p. */
  def dyadic(c: BigInt, p: Int): Rational = of(c, BigInt(1) << p)

  val Zero: Rational = of(0L)
  val One: Rational = of(1L)
  val Half: Rational = of(BigInt(1), BigInt(2))

  /** floor(n / d), d > 0 (BigInt's / truncates toward 0). */
  def floorDiv(n: BigInt, d: BigInt): BigInt = {
    val q = n / d
    if (n.signum < 0 && q * d != n) q - 1 else q
  }
}

/** One axis's map: knots xs strictly increasing, ordinates ys strictly increasing in (0, 1), and beyond the knots
  * T(x) = eta t0(x) on the left and (1 - eta) + eta t0(x) on the right, which ys(0) and ys.last continue. */
final class AxisMap private (val xs: Array[Dyadic], val ys: Array[Rational], val eta: Rational) extends Serializable {
  private val xr: Array[Rational] = xs.map(Rational.of(_: Dyadic))
  private val oneMinusEta = Rational.One - eta

  /** The last knot index k with xs(k) <= x, or -1 left of every knot. */
  private def knotBelow(xd: Dyadic): Int = {
    var lo = -1
    var hi = xs.length - 1
    while (lo < hi) {
      val mid = (lo + hi + 1) >>> 1
      if (Dyadic.compare(xs(mid), xd) <= 0) lo = mid else hi = mid - 1
    }
    lo
  }

  /** T(x), exactly; in (0, 1) for every finite x. */
  def apply(x: Double): Rational = {
    val xd = Dyadic.of(x)
    piece(knotBelow(xd), Rational.of(xd))
  }

  /** T at a rational x, exactly (the same map; for checks of T(T^-1(y)) = y). */
  def at(xq: Rational): Rational = {
    var lo = -1
    var hi = xr.length - 1
    while (lo < hi) { val mid = (lo + hi + 1) >>> 1; if (xr(mid) <= xq) lo = mid else hi = mid - 1 }
    piece(lo, xq)
  }

  private def piece(k: Int, xq: Rational): Rational =
    if (k < 0) eta * AxisMap.t0(xq)
    else if (k == xs.length - 1) oneMinusEta + eta * AxisMap.t0(xq)
    else ys(k) + (xq - xr(k)) * (ys(k + 1) - ys(k)) / (xr(k + 1) - xr(k))

  /** floor(T(x) 2^p): x's cell index along this axis after p bisections of [0, 1). */
  def index(x: Double, p: Int): BigInt = apply(x).floorScaled(p)

  /** T^-1(y) for 0 < y < 1, exactly; None at y = 0 and y = 1 (-infinity and +infinity). */
  def inverse(y: Rational): Option[Rational] =
    if (y.signum <= 0 || y >= Rational.One) None
    else if (y < ys(0)) Some(AxisMap.t0inv(y / eta))
    else if (y > ys.last) Some(AxisMap.t0inv((y - oneMinusEta) / eta))
    else {
      var lo = 0
      var hi = ys.length - 1
      while (hi - lo > 1) { val mid = (lo + hi) >>> 1; if (ys(mid) <= y) lo = mid else hi = mid }
      Some(xr(lo) + (y - ys(lo)) * (xr(hi) - xr(lo)) / (ys(hi) - ys(lo)))
    }
}

object AxisMap {
  /** t0(x) = (1 + x / (1 + |x|)) / 2: 1 / (2 (1 - x)) below 0, (1 + 2x) / (2 (1 + x)) at and above 0. */
  def t0(x: Rational): Rational =
    if (x.signum < 0) Rational.One / (Rational.of(2L) * (Rational.One - x))
    else (Rational.One + Rational.of(2L) * x) / (Rational.of(2L) * (Rational.One + x))

  /** The inverse of t0 on (0, 1). */
  def t0inv(z: Rational): Rational =
    if (z < Rational.Half) Rational.One - Rational.One / (Rational.of(2L) * z)
    else (Rational.of(2L) * z - Rational.One) / (Rational.of(2L) - Rational.of(2L) * z)

  /** T0's fixed grid: 0 and +-2^k, k = -10..62. */
  val Grid: Array[Dyadic] = {
    val pos = (-10 to 62).map(k => Dyadic(BigInt(1), k))
    (pos.reverse.map(p => Dyadic(-p.c, p.e)) ++ Seq(Dyadic(BigInt(0), 0)) ++ pos).toArray
  }
  private val gridR: Array[Rational] = Grid.map(Rational.of(_: Dyadic))

  /** T0, a FIXED function: t0 interpolated linearly on the grid inside [-2^62, 2^62], t0 itself beyond. */
  def t0Fixed(u: Rational): Rational =
    if (u <= gridR.head || u >= gridR.last) t0(u)
    else {
      var k = 0
      while (gridR(k + 1) < u) k += 1
      val (a, b) = (gridR(k), gridR(k + 1))
      t0(a) + (u - a) * (t0(b) - t0(a)) / (b - a)
    }

  /** The default eta, a small dyadic. */
  val DefaultEta: Rational = Rational.dyadic(BigInt(1), 6)

  /** The DKW eps for delta = n^-2 with Massart's constant, sqrt(log(2 n^2) / (2 n)), and the level m: the least with
    * 2^-m <= 2 eps, clipped to [1, maxM]. */
  def level(n: Long, maxM: Int = 20): Int = {
    val eps = math.sqrt(math.log(2.0 * n * n) / (2.0 * n))
    math.min(maxM, math.max(1, math.ceil(-math.log(2 * eps) / math.log(2)).toInt))
  }

  /** The ranks of the order statistics at the levels k / 2^m, k = 0..2^m: max(1, ceil(k n / 2^m)). */
  def ranks(n: Long, m: Int): Array[Long] =
    Array.tabulate((1 << m) + 1)(k => math.max(1L, ((BigInt(k) * n + (BigInt(1) << m) - 1) >> m).toLong))

  /** The map through the fit knots (abscissa, ordinate in [0, 1], non-decreasing in both, the first ordinate 0 and the
    * last 1), mixed with T0 at weight eta. Fewer than two distinct abscissae: T0 alone (a degenerate axis). */
  def fromFit(fitX: Array[Double], fitY: Array[Rational], eta: Rational = DefaultEta): AxisMap =
    fromFitDyadic(fitX.map(Dyadic.of), fitY, eta)

  /** fromFit on exact dyadic abscissae: a histogram's leaf edges (fromLeaves) can need more than a double's 53 bits. */
  def fromFitDyadic(fitX: Array[Dyadic], fitY: Array[Rational], eta: Rational = DefaultEta): AxisMap = {
    require(fitX.length == fitY.length, "AxisMap: one ordinate per abscissa")
    require(eta.signum > 0 && eta <= Rational.One, "AxisMap: 0 < eta <= 1")
    // distinct abscissae, the last ordinate of a tie kept; the ends pinned to 0 and 1
    val fx = scala.collection.mutable.ArrayBuffer.empty[Dyadic]
    val fy = scala.collection.mutable.ArrayBuffer.empty[Rational]
    for (i <- fitX.indices) {
      val d = fitX(i)
      if (fx.nonEmpty && Dyadic.compare(fx.last, d) == 0) fy(fy.length - 1) = fitY(i)
      else { require(fx.isEmpty || Dyadic.compare(fx.last, d) < 0, "AxisMap: abscissae sorted"); fx += d; fy += fitY(i) }
    }
    val useFit = fx.length >= 2
    val e = if (useFit) eta else Rational.One
    if (useFit) { fy(0) = Rational.Zero; fy(fy.length - 1) = Rational.One }
    val fxr = fx.map(Rational.of(_: Dyadic))
    val union = (Grid ++ (if (useFit) fx else Nil)).sortWith((a, b) => Dyadic.compare(a, b) < 0)
      .foldLeft(List.empty[Dyadic])((acc, d) => if (acc.nonEmpty && Dyadic.compare(acc.head, d) == 0) acc else d :: acc)
      .reverse.toArray
    // T0 at every union knot is the fixed T0 (the grid interpolation inside the grid): T is then (1 - e) T_fit + e T0
    // on the whole grid range, so its increments there are at least e times T0's (the floor), whatever the data.
    // ONE merge pass (t1=ecdf has a knot per point): the union increases, so the fit interval and the grid
    // interval holding u only move right; each is the least k with knot(k + 1) >= u, as a scan from 0 finds it
    var kf = 0
    var kg = 0
    val ys = union.map { d =>
      val u = Rational.of(d)
      val tFit =
        if (!useFit || u <= fxr.head) Rational.Zero
        else if (u >= fxr.last) Rational.One
        else {
          while (fxr(kf + 1) < u) kf += 1
          fy(kf) + (u - fxr(kf)) * (fy(kf + 1) - fy(kf)) / (fxr(kf + 1) - fxr(kf))
        }
      val t0u =
        if (u <= gridR.head || u >= gridR.last) t0(u)
        else {
          while (gridR(kg + 1) < u) kg += 1
          val (a, b) = (gridR(kg), gridR(kg + 1))
          t0(a) + (u - a) * (t0(b) - t0(a)) / (b - a)
        }
      (Rational.One - e) * tFit + e * t0u
    }
    new AxisMap(union, ys, e)
  }

  /** t1=ecdf: T_fit the empirical CDF at full resolution, through (x_(i), N_<=(x_(i)) / n) at every distinct
    * value of the sorted sample (fromFit keeps a tie's last ordinate and pins the ends), with the eta floor. */
  def ecdf(sorted: Array[Double], eta: Rational = DefaultEta): AxisMap = {
    val n = BigInt(sorted.length)
    fromFit(sorted, Array.tabulate(sorted.length)(i => Rational.of(BigInt(i + 1), n)), eta)
  }

  /** t1=true (the YES to proposal (c)): T_fit a closed-form CDF at the same abscissae as ecdf, its values
    * cut to [0, 1] and made non-decreasing (a running maximum), exact as doubles; the eta floor and the pinned ends as
    * every builder. An ORACLE map when cdf is the truth's marginal: never an estimator, never in the union. */
  def fromCdf(sorted: Array[Double], cdf: Double => Double, eta: Rational = DefaultEta): AxisMap = {
    var run = 0.0
    val ys = sorted.map { x => run = math.max(run, math.min(1.0, math.max(0.0, cdf(x)))); Rational.of(run) }
    fromFit(sorted, ys, eta)
  }

  /** T_fit through the quantile knots: order statistics xAtRank(k) at the levels k / 2^m. */
  def fromQuantiles(xAtLevel: Array[Double], m: Int, eta: Rational = DefaultEta): AxisMap = {
    require(xAtLevel.length == (1 << m) + 1, "AxisMap: one order statistic per level")
    fromFit(xAtLevel, Array.tabulate(xAtLevel.length)(k => Rational.dyadic(BigInt(k), m)), eta)
  }

  /** The probability levels of the tier-1 default (the first field run, ebsel-tiers-d2, 2026-12-04: with 2^m near
    * 1 / (2 eps) knots and linear interpolation, one tail interval of a Cauchy marginal spans x from about 6 to 3000,
    * so most of its points land in one y-cell, over the count limit at the finest depth): k / 2^m with 2^m >= n / cap,
    * so an interval holds about one count limit of points, and the dyadic tail levels 2^-j and 1 - 2^-j,
    * j = m + 1..ceil(log2 n), so the outer intervals halve toward each end with their counts. Every level is dyadic,
    * so the levels of a larger n refine those of a smaller one (the bursts' nesting). */
  def levels(n: Long, cap: Long, maxM: Int = 20): Array[Rational] = {
    require(n >= 1 && cap >= 1, "AxisMap: n and cap at least 1")
    val m = math.min(maxM, math.max(1, (BigInt(n - 1) / cap + 1).bitLength))
    val bigJ = math.min(62, BigInt(n - 1).bitLength)
    val tails = (m + 1 to bigJ).flatMap(j => Seq(Rational.dyadic(BigInt(1), j), Rational.One - Rational.dyadic(BigInt(1), j)))
    (Array.tabulate((1 << m) + 1)(k => Rational.dyadic(BigInt(k), m)) ++ tails).distinct.sorted
  }

  /** The rank of the order statistic at level p: max(1, ceil(p n)). */
  def rankAt(p: Rational, n: Long): Long = {
    val q = p * Rational.of(n)
    math.max(1L, (if (q.num % q.den == 0) q.num / q.den else Rational.floorDiv(q.num, q.den) + 1).toLong)
  }

  /** T_fit through the order statistics xAtLevel(i) at the levels levels(i) (non-decreasing, from 0 to 1). */
  def fromLevels(xAtLevel: Array[Double], lv: Array[Rational], eta: Rational = DefaultEta): AxisMap = {
    require(xAtLevel.length == lv.length && lv.head.signum == 0 && lv.last == Rational.One, "AxisMap: levels from 0 to 1")
    fromFit(xAtLevel, lv, eta)
  }

  /** T1b's knots (sec. 3 (b)): the CDF of a one-dimensional histogram on the root interval, its stored leaves (heap
    * codes of root's paving, disjoint, any order) with their counts out of N, their sum: 0 at root's lower end, rising
    * linearly by c / N across a leaf of count c, flat across the rest of the root, 1 at its upper end. Abscissae the
    * leaves' exact dyadic edges, strictly increasing (a shared edge once); ordinates cumulative counts over N. */
  def cdfKnots(root: ExactRootBox, leaves: Seq[(BigInt, Long)]): (Array[Dyadic], Array[Rational]) = {
    require(root.dim == 1, "AxisMap: cdfKnots needs a root interval")
    require(leaves.forall(_._2 >= 0L) && leaves.map(_._2).sum > 0L, "AxisMap: cdfKnots needs counts >= 0 with a positive sum")
    val total = BigInt(leaves.map(_._2).sum)
    val cells = leaves.map { case (v, c) => val b = root.subBox(v).box; (b.corner(0), b.upper(0), c) }
      .sortWith((a, b) => Dyadic.compare(a._1, b._1) < 0)
    val xs = scala.collection.mutable.ArrayBuffer(root.corner(0))
    val ys = scala.collection.mutable.ArrayBuffer(Rational.Zero)
    def add(x: Dyadic, y: Rational): Unit = {
      val s = Dyadic.compare(xs.last, x)
      require(s < 0 || (s == 0 && ys.last == y), "AxisMap: cdfKnots needs disjoint leaves")
      if (s < 0) { xs += x; ys += y }
    }
    var cum = BigInt(0)
    for ((lo, hi, c) <- cells) {
      add(lo, Rational.of(cum, total))
      cum += c
      add(hi, Rational.of(cum, total))
    }
    add(root.upper(0), Rational.One)
    (xs.toArray, ys.toArray)
  }

  /** T1b: T_fit the CDF of a one-dimensional histogram (cdfKnots), with the eta floor as every builder. */
  def fromLeaves(root: ExactRootBox, leaves: Seq[(BigInt, Long)], eta: Rational = DefaultEta): AxisMap = {
    val (x, y) = cdfKnots(root, leaves)
    fromFitDyadic(x, y, eta)
  }

  /** T0 alone. */
  val t0Map: AxisMap = fromFit(Array.empty, Array.empty, Rational.One)
}

/** The box B that cuts the pulled-back cells (sec. 2 item 4): prod_j [lo_j, hi_j), exact. XBox.hull is the tightest box
  * holding the sample, hi_j = nextUp(max_j); XBox.of(R) a root box. Cut by R, a cell at y's edge spreads its count over
  * the empty x-volume between the hull and R, since T maps all of (-inf, min) into (0, eta t0(min)) (ebsel-tiers-d2b). */
final case class XBox(lo: Vector[Rational], hi: Vector[Rational]) {
  require(lo.length == hi.length && lo.nonEmpty && lo.indices.forall(j => lo(j) < hi(j)), "XBox: lo < hi on every axis")
  val dim: Int = lo.length
  def volume: Rational = lo.indices.map(j => hi(j) - lo(j)).foldLeft(Rational.One)(_ * _)

  /** Every coordinate in its half-open side, exactly. */
  def contains(x: Array[Double]): Boolean = {
    require(x.length == dim, "XBox: dimension of the point")
    (0 until dim).forall { j => val r = Rational.of(x(j)); r >= lo(j) && r < hi(j) }
  }
}

object XBox {
  def of(box: ExactRootBox): XBox =
    XBox(Vector.tabulate(box.dim)(j => Rational.of(box.corner(j))), Vector.tabulate(box.dim)(j => Rational.of(box.upper(j))))

  /** prod_j [mins_j, nextUp(maxs_j)): every point of the sample, a constant axis included. */
  def hull(mins: Array[Double], maxs: Array[Double]): XBox = {
    require(mins.length == maxs.length, "XBox: the hull's dimensions disagree")
    XBox(mins.map(Rational.of(_: Double)).toVector, maxs.map(m => Rational.of(java.lang.Math.nextUp(m))).toVector)
  }
}

/** The per-axis maps of R^d and the labels of y = T(x) in a paving of the cube [0, 1)^d: the regular one, or a split
  * rule fitted on the y-points (t1ar, AxisRule.scala), which yCell and the labeller read. */
final class AxisMaps(val maps: Array[AxisMap], val paving: Paving) extends Serializable {
  def this(maps: Array[AxisMap]) = this(maps, AxisMaps.cube(maps.length))
  val dim: Int = maps.length
  val cube: ExactRootBox = AxisMaps.cube(dim)
  require(paving.box == cube, "AxisMaps: the paving is not on the cube [0, 1)^d")

  def labeller(depth: Int): AxisLabeller = new AxisLabeller(this, depth)

  /** Per axis the y-interval [a_j, b_j) of the cell with heap code v (exact dyadics). */
  def yCell(v: BigInt): Array[(Rational, Rational)] = {
    val b = paving.subBox(v).box
    Array.tabulate(dim)(j => (Rational.of(b.corner(j)), Rational.of(b.upper(j))))
  }

  /** The x-widths of cell v's pull-back cut by the box: per axis min(T^-1(b), hi) - max(T^-1(a), lo), at least 0. */
  def xWidths(v: BigInt, box: XBox): Array[Rational] = yCell(v).zipWithIndex.map { case ((a, b), j) =>
    val lo = box.lo(j)
    val hi = box.hi(j)
    val l = maps(j).inverse(a).map(x => if (x > lo) x else lo).getOrElse(lo)
    val u = maps(j).inverse(b).map(x => if (x < hi) x else hi).getOrElse(hi)
    if (u > l) u - l else Rational.Zero
  }
  def xWidths(v: BigInt, box: ExactRootBox): Array[Rational] = xWidths(v, XBox.of(box))

  /** vol_x of cell v's pull-back cut by the box, exactly. */
  def xVolume(v: BigInt, box: XBox): Rational = xWidths(v, box).foldLeft(Rational.One)(_ * _)
  def xVolume(v: BigInt, box: ExactRootBox): Rational = xVolume(v, XBox.of(box))

  /** log vol_x, from the widths as doubles (finite for every cell holding a point of the box). */
  def logXVolume(v: BigInt, box: XBox): Double = xWidths(v, box).map(w => math.log(w.toDouble)).sum
  def logXVolume(v: BigInt, box: ExactRootBox): Double = logXVolume(v, XBox.of(box))
}

/** y = T(x)'s heap code at one depth in the maps' paving; every finite x has one, since T maps R^d into (0, 1)^d. */
final class AxisLabeller(val maps: AxisMaps, val depth: Int) extends Serializable {
  private val lab = maps.paving.labeller(depth)
  /** y's cell index along every axis at the bisections the paving's labeller reads. */
  def indices(x: Array[Double]): Array[BigInt] = {
    require(x.length == maps.dim, "AxisLabeller: dimension of the point")
    Array.tabulate(maps.dim)(j => maps.maps(j).index(x(j), lab.indexBits(j)))
  }
  def apply(x: Array[Double]): BigInt = lab.labelOfIndices(indices(x))
}

object AxisMaps {
  /** The cube [0, 1)^d. */
  def cube(d: Int): ExactRootBox = ExactRootBox(Vector.fill(d)(BigInt(0)), Vector.fill(d)(0), Vector.fill(d)(0))
}

/** A histogram with X-SPACE heights: leaves (heap codes of the y-paving) with their training counts out of n, each
  * height count / (n vol_x(leaf cut by the box)); 0 outside the box. */
final class XHistogram(val maps: AxisMaps, val box: XBox, val counts: Map[BigInt, Long], val n: Long)
    extends Serializable {
  def this(maps: AxisMaps, box: ExactRootBox, counts: Map[BigInt, Long], n: Long) = this(maps, XBox.of(box), counts, n)
  require(n >= 1 && counts.values.forall(_ >= 0), "XHistogram: n >= 1 and counts >= 0")
  val depths: Array[Int] = counts.keys.map(_.bitLength - 1).toArray.distinct.sorted
  val maxDepth: Int = if (depths.isEmpty) 0 else depths.last
  private val labeller = maps.labeller(maxDepth)
  /** log height per leaf; -infinity for an empty leaf. */
  val logHeights: Map[BigInt, Double] = counts.map { case (v, c) =>
    v -> (if (c == 0L) Double.NegativeInfinity else math.log(c.toDouble / n) - maps.logXVolume(v, box))
  }
  /** The integral: the counts over n (every leaf holding a point meets the box in positive volume). */
  def mass: Double = counts.values.sum.toDouble / n

  /** log f^(x); -infinity outside the box or outside every leaf. */
  def logHeightAt(x: Array[Double]): Double =
    if (counts.isEmpty || !box.contains(x)) Double.NegativeInfinity
    else {
      val lab = labeller(x)
      var i = 0
      var h = Double.NegativeInfinity
      var found = false
      while (!found && i < depths.length) {
        logHeights.get(lab >> (maxDepth - depths(i))) match {
          case Some(v) => h = v; found = true
          case None =>
        }
        i += 1
      }
      h
    }
}
