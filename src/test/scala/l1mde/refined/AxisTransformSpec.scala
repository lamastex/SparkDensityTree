/*
 * SPDX-License-Identifier: Apache-2.0
 * Copyright 2026 The SparkDensityTree Authors
 *
 * The Spec of AxisTransform (tier 1 of the L1MDE monograph;, code
 * under ). Overlaid at src/test/scala/l1mde/refined/AxisTransformSpec.scala. Every quantity
 * against an independent reference: java.math.BigDecimal for the rationals, the defining inequalities of the index,
 * the inverse composed with the map both ways, the order statistics of a sorted sample for the fit, the exact sum
 * of the cells' x-volumes for the pull-back, and for T1b (fromLeaves) a one-dimensional s*'s CDF by brute force.
 */
package l1mde.refined

import java.math.{ BigDecimal => JBD, MathContext, RoundingMode }
import org.scalatest.FunSuite
import scala.util.Random

class AxisTransformSpec extends FunSuite {

  private val Seed = 20261204L

  private def bd(r: Rational): JBD = new JBD(r.num.bigInteger).divide(new JBD(r.den.bigInteger), MathContext.DECIMAL128)

  private def randomDouble(r: Random): Double = r.nextInt(5) match {
    case 0 => (r.nextDouble() - 0.5) * 4
    case 1 => math.tan(math.Pi * (r.nextDouble() - 0.5)) // Cauchy
    case 2 => (r.nextDouble() - 0.5) * math.pow(10.0, (r.nextInt(40) - 20).toDouble)
    case 3 => r.nextGaussian() * 1e3 + 1e6
    case _ => (r.nextDouble() - 0.5) * math.pow(2.0, 70) // beyond T0's grid
  }

  /** A sample on one axis: Gaussian, Cauchy, uniform, far from 0, with ties, or constant. */
  private def axisSample(r: Random, n: Int): Array[Double] = r.nextInt(6) match {
    case 0 => Array.fill(n)(r.nextGaussian())
    case 1 => Array.fill(n)(math.tan(math.Pi * (r.nextDouble() - 0.5)))
    case 2 => Array.fill(n)(r.nextDouble())
    case 3 => Array.fill(n)(r.nextGaussian() * 1e-3 + 1e6)
    case 4 => Array.fill(n)(r.nextInt(5).toDouble) // ties
    case _ => Array.fill(n)(2.5) // constant
  }

  private def fitOf(xs: Array[Double], m: Int, eta: Rational = AxisMap.DefaultEta): AxisMap = {
    val s = xs.sorted
    AxisMap.fromQuantiles(AxisMap.ranks(s.length.toLong, m).map(k => s((k - 1).toInt)), m, eta)
  }

  test("Rational: exact arithmetic, lowest terms, floorScaled and the values of doubles") {
    val r = new Random(Seed)
    for (_ <- 1 to 5000) {
      val a = Rational.of(BigInt(r.nextLong()), BigInt(r.nextInt(1000000) + 1) * (if (r.nextBoolean()) 1 else -1))
      val b = Rational.of(BigInt(r.nextLong()), BigInt(r.nextInt(1000000) + 1))
      assert(a.den > 0 && a.num.gcd(a.den) == 1)
      assert((a + b) - a == b && (a - b) + b == a && (a * b) / b == a && a.compare(b).signum == bd(a).compareTo(bd(b)).signum)
      val p = r.nextInt(80)
      val want = new JBD(a.num.bigInteger).multiply(new JBD(java.math.BigInteger.ONE.shiftLeft(p)))
        .divide(new JBD(a.den.bigInteger), 0, RoundingMode.FLOOR).toBigInteger
      assert(a.floorScaled(p).bigInteger == want, s"$a, p = $p")
    }
    for (x <- Seq(0.0, -0.0, 1.0, -0.1, java.lang.Double.MIN_VALUE, Double.MaxValue) ++ Seq.fill(2000)(randomDouble(r)))
      assert(new JBD(Rational.of(x).num.bigInteger).divide(new JBD(Rational.of(x).den.bigInteger)).compareTo(new JBD(x)) == 0)
  }

  test("t0 maps R onto (0, 1), strictly increasing, and t0inv inverts it exactly") {
    val r = new Random(Seed + 1)
    for (_ <- 1 to 5000) {
      val (a, b) = (Rational.of(randomDouble(r)), Rational.of(randomDouble(r)))
      val (ta, tb) = (AxisMap.t0(a), AxisMap.t0(b))
      assert(ta.signum > 0 && ta < Rational.One)
      assert(a.compare(b).signum == ta.compare(tb).signum)
      assert(AxisMap.t0inv(ta) == a)
    }
  }

  test("every map is strictly increasing into (0, 1), continuous at its outer knots, and inverts exactly both ways") {
    val r = new Random(Seed + 2)
    for (_ <- 1 to 200) {
      val xs = axisSample(r, 2 + r.nextInt(3000))
      val m = 1 + r.nextInt(8)
      val t = fitOf(xs, m)
      assert(t.xs.indices.tail.forall(i => Dyadic.compare(t.xs(i - 1), t.xs(i)) < 0) && t.ys.indices.tail.forall(i => t.ys(i - 1) < t.ys(i)))
      assert(t.ys.head.signum > 0 && t.ys.last < Rational.One)
      assert(t.ys.head == t.eta * AxisMap.t0(Rational.of(t.xs.head)), "the left tail meets the first knot")
      assert(t.ys.last == (Rational.One - t.eta) + t.eta * AxisMap.t0(Rational.of(t.xs.last)), "the right tail meets the last knot")
      val probes = (xs.take(50) ++ Seq.fill(50)(randomDouble(r)) ++ t.xs.take(20).map(d => java.lang.Math.scalb(d.c.toDouble, d.e)))
        .filter(v => !v.isInfinite).sorted
      for (i <- probes.indices) {
        val y = t(probes(i))
        assert(y.signum > 0 && y < Rational.One && y == t.at(Rational.of(probes(i))))
        assert(t.inverse(y).contains(Rational.of(probes(i))), s"x = ${probes(i)}")
        if (i > 0 && probes(i - 1) < probes(i)) assert(t(probes(i - 1)) < y, "strictly increasing")
      }
      for (_ <- 1 to 50) {
        val p = 1 + r.nextInt(60)
        val y = Rational.dyadic(BigInt(p, r).max(BigInt(1)), p)
        if (y < Rational.One) assert(t.inverse(y).exists(x => t.at(x) == y), s"T(T^-1($y))")
      }
      assert(t.inverse(Rational.Zero).isEmpty && t.inverse(Rational.One).isEmpty)
    }
  }

  test("the index is floor(T(x) 2^p): T^-1(i / 2^p) <= x < T^-1((i + 1) / 2^p)") {
    val r = new Random(Seed + 3)
    for (_ <- 1 to 100) {
      val xs = axisSample(r, 2 + r.nextInt(2000))
      val t = fitOf(xs, 1 + r.nextInt(8))
      for (_ <- 1 to 100) {
        val x = if (r.nextBoolean()) xs(r.nextInt(xs.length)) else randomDouble(r)
        val p = r.nextInt(64)
        val i = t.index(x, p)
        assert(i >= 0 && i < (BigInt(1) << p))
        val xq = Rational.of(x)
        assert(t.inverse(Rational.dyadic(i, p)).forall(_ <= xq) && t.inverse(Rational.dyadic(i + 1, p)).forall(xq < _), s"x = $x, p = $p")
      }
    }
  }

  test("the fit: T is within (1 - eta)(2^-m + 1/n) of (1 - eta) F_n + eta T0 at every order statistic; eta T0's floor") {
    val r = new Random(Seed + 4)
    for (_ <- 1 to 60) {
      val xs = Array.fill(200 + r.nextInt(3000))(if (r.nextBoolean()) r.nextGaussian() else math.tan(math.Pi * (r.nextDouble() - 0.5)))
      val n = xs.length
      val m = 1 + r.nextInt(7)
      val eta = AxisMap.DefaultEta
      val t = fitOf(xs, m, eta)
      val s = xs.sorted
      val tol = bd((Rational.One - eta) * (Rational.dyadic(BigInt(1), m) + Rational.of(BigInt(1), BigInt(n))))
      for (i <- s.indices if i == s.length - 1 || s(i) < s(i + 1)) {
        val fn = Rational.of(BigInt(i + 1), BigInt(n)) // F_n at s(i), ties counted
        val ref = (Rational.One - eta) * fn + eta * AxisMap.t0Map(s(i))
        assert(bd(t(s(i)) - ref).abs.compareTo(tol) <= 0, s"i = $i of $n, m = $m")
      }
      // T - eta T0 is non-decreasing: every increment of T is at least eta times T0's
      val probes = Seq.fill(200)((r.nextDouble() - 0.5) * 20).sorted
      for (Seq(a, b) <- probes.sliding(2) if a < b)
        assert(t(b) - t(a) >= eta * (AxisMap.t0Map(b) - AxisMap.t0Map(a)))
    }
    assert(AxisMap.level(100000L) == 6 && AxisMap.ranks(10L, 2).toSeq == Seq(1L, 3L, 5L, 8L, 10L))
  }

  test("the default levels: dyadic, 2^m >= n / cap plus the halving tails, and no y-cell crushes a tail") {
    val r = new Random(Seed + 7)
    for (_ <- 1 to 40) {
      val n = 50 + r.nextInt(20000)
      val cap = math.max(1L, math.ceil(math.sqrt(n.toDouble)).toLong)
      val lv = AxisMap.levels(n.toLong, cap)
      assert(lv.head == Rational.Zero && lv.last == Rational.One && lv.indices.tail.forall(i => lv(i - 1) < lv(i)))
      assert(lv.forall(p => p.den.bitCount == 1), "dyadic levels")
      val m = math.max(1, (BigInt(n - 1) / cap + 1).bitLength)
      val lvSet = lv.toSet
      assert((1L << m) * cap >= n && (0 to (1 << m)).forall(k => lvSet(Rational.dyadic(BigInt(k), m))), "k / 2^m, 2^m >= n / cap")
      assert((m + 1 to BigInt(n - 1).bitLength).forall(j => lvSet(Rational.dyadic(BigInt(1), j)) && lvSet(Rational.One - Rational.dyadic(BigInt(1), j))))
      val xs = Array.fill(n)(math.tan(math.Pi * (r.nextDouble() - 0.5))) // Cauchy
      val s = xs.sorted
      val rks = lv.map(p => AxisMap.rankAt(p, n.toLong))
      assert(rks.indices.forall(i => rks(i) == math.max(1L, math.ceil(bd(lv(i)).doubleValue * n - 1e-9).toLong)))
      val t = AxisMap.fromLevels(rks.map(k => s((k - 1).toInt)), lv)
      val maxGap = rks.indices.tail.map(i => rks(i) - rks(i - 1)).max
      for (p <- Seq(8, 12, 16)) {
        val most = xs.groupBy(x => t.index(x, p)).values.map(_.length).max
        assert(most <= n * math.pow(2.0, -p) / (1 - bd(t.eta).doubleValue) + 2 * maxGap + lv.length, s"n $n, p $p: $most points in one y-cell")
      }
    }
  }

  test("labels of y = T(x) nest across depths, survive serialization, and the x-volumes of the cells sum to vol(B)") {
    val r = new Random(Seed + 5)
    for (_ <- 1 to 40) {
      val d = 1 + r.nextInt(3)
      val n = 50 + r.nextInt(500)
      val pts = Array.fill(n)(Array.fill(d)(if (r.nextBoolean()) r.nextGaussian() * 3 else math.tan(math.Pi * (r.nextDouble() - 0.5))))
      val maps = new AxisMaps(Array.tabulate(d)(j => fitOf(pts.map(_(j)), 1 + r.nextInt(6))))
      val (mins, maxs) = (Array.tabulate(d)(j => pts.map(_(j)).min), Array.tabulate(d)(j => pts.map(_(j)).max))
      val box = r.nextInt(4) match {
        case 3 => XBox.hull(mins, maxs)
        case k => XBox.of(ExactRootBox.rootOf(Seq("centred", "Rplus", "R")(k), mins, maxs)._1)
      }
      assert(pts.forall(box.contains), "the box holds the sample")
      val deep = 4 + r.nextInt(80)
      val lab = maps.labeller(deep)
      val shipped = new java.io.ObjectInputStream(new java.io.ByteArrayInputStream({
        val b = new java.io.ByteArrayOutputStream(); val o = new java.io.ObjectOutputStream(b); o.writeObject(lab); o.close(); b.toByteArray
      })) { override def resolveClass(c: java.io.ObjectStreamClass): Class[_] = Class.forName(c.getName, false, getClass.getClassLoader) }
        .readObject().asInstanceOf[AxisLabeller]
      for (x <- pts) {
        val v = lab(x)
        assert(v.bitLength - 1 == deep && shipped(x) == v)
        for (t <- Seq(0, 1, deep / 2)) assert(maps.labeller(t)(x) == (v >> (deep - t)))
        assert(maps.xVolume(v, box).signum > 0, "a point's cell meets the box in positive volume")
      }
      val t = r.nextInt(math.min(9, deep) + 1)
      val cells = (BigInt(1) << t) until (BigInt(1) << (t + 1))
      assert(cells.map(v => maps.xVolume(v, box)).foldLeft(Rational.Zero)(_ + _) == box.volume, s"depth $t: the pull-backs tile B")
    }
  }

  test("XHistogram: x-heights integrate the counts, a point's height times its leaf's x-volume is count / n, 0 outside B") {
    val r = new Random(Seed + 6)
    for (_ <- 1 to 30) {
      val d = 1 + r.nextInt(3)
      val n = 100 + r.nextInt(400)
      val pts = Array.fill(n)(Array.fill(d)(r.nextGaussian() * math.pow(10.0, r.nextInt(4).toDouble)))
      val maps = new AxisMaps(Array.tabulate(d)(j => fitOf(pts.map(_(j)), 3)))
      val (mins, maxs) = (Array.tabulate(d)(j => pts.map(_(j)).min), Array.tabulate(d)(j => pts.map(_(j)).max))
      val isHull = r.nextBoolean()
      val box = if (isHull) XBox.hull(mins, maxs) else XBox.of(ExactRootBox.rootOf("centred", mins, maxs)._1)
      val depth = 6 + r.nextInt(6)
      val lab = maps.labeller(depth)
      val atoms = pts.map(lab(_)).groupBy(identity).map { case (v, a) => (v, a.length.toLong) }.toVector.sortBy(_._1)
      val leaves = MergeWalk.walk(atoms.iterator, math.ceil(math.sqrt(n.toDouble)).toLong, 0).outputs.toMap
      val h = new XHistogram(maps, box, leaves, n)
      assert(math.abs(h.mass - 1.0) < 1e-12)
      for (x <- pts.take(50)) {
        val v = leaves.keys.find(u => (lab(x) >> (depth - (u.bitLength - 1))) == u).get
        val want = math.log(leaves(v).toDouble / n) - maps.logXVolume(v, box)
        assert(math.abs(h.logHeightAt(x) - want) < 1e-12)
      }
      val outside = Array.tabulate(d)(j => 2 * math.abs(box.hi(j).toDouble) + 1.0)
      assert(h.logHeightAt(outside) == Double.NegativeInfinity)
      if (isHull) { // just below the sample's least first coordinate: outside the hull, height 0
        val below = Array.tabulate(d)(j => if (j == 0) java.lang.Math.nextDown(mins(0)) else mins(j))
        assert(h.logHeightAt(below) == Double.NegativeInfinity)
      }
    }
  }

  // T1b: the CDF of a one-dimensional s* (AxisMap.cdfKnots, fromLeaves; EBSelect's t1=mde).

  /** A one-dimensional histogram's leaves as their intervals [lo, hi) with their counts. */
  private def cellsOf(root: ExactRootBox, leaves: Seq[(BigInt, Long)]): Vector[(Rational, Rational, Long)] =
    leaves.map { case (v, c) => val b = root.subBox(v).box; (Rational.of(b.corner(0)), Rational.of(b.upper(0)), c) }.toVector

  /** Its CDF by brute force: the leaves' mass left of x plus c (x - lo) / (hi - lo) in the leaf holding x. */
  private def cdfRef(cells: Seq[(Rational, Rational, Long)], x: Rational): Rational = {
    var below = 0L
    var part = Rational.Zero
    for ((lo, hi, c) <- cells) if (x >= hi) below += c else if (x > lo) part = Rational.of(c) * (x - lo) / (hi - lo)
    (Rational.of(below) + part) / Rational.of(cells.map(_._3).sum)
  }

  /** The one-dimensional s* of a sample: its labels at `depth` in root, then the walk W(0) at the count limit. */
  private def sStar1(root: ExactRootBox, xs: Array[Double], depth: Int, cap: Long): Vector[(BigInt, Long)] = {
    val lab = root.labeller(depth)
    val atoms = xs.map(x => lab(Array(x)).get).groupBy(identity).map { case (v, a) => (v, a.length.toLong) }.toVector.sortBy(_._1)
    MergeWalk.walk(atoms.iterator, cap, 0).outputs
  }

  /** T = (1 - eta) cdfRef + eta T0 at x, exactly (both are linear between the union of the knots and T0's grid). */
  private def checkT1b(t: AxisMap, cells: Seq[(Rational, Rational, Long)], x: Rational): Unit =
    assert(t.at(x) == (Rational.One - t.eta) * cdfRef(cells, x) + t.eta * AxisMap.t0Fixed(x), s"x = $x")

  test("T1b: fromLeaves is (1 - eta) times a one-dimensional s*'s CDF plus eta T0, exactly, and within max c / n of F_n") {
    val r = new Random(Seed + 9)
    for (_ <- 1 to 60) {
      val xs = axisSample(r, 2 + r.nextInt(2000))
      val n = xs.length
      val cap = math.ceil(math.sqrt(n.toDouble)).toLong
      val root = ExactRootBox.rootOf(if (r.nextBoolean()) "centred" else "R", Array(xs.min), Array(xs.max))._1
      val leaves = sStar1(root, xs, root.unitDepth + 1 + r.nextInt(16), cap)
      val t = AxisMap.fromLeaves(root, leaves)
      val (kx, ky) = AxisMap.cdfKnots(root, leaves)
      assert(kx.indices.tail.forall(i => Dyadic.compare(kx(i - 1), kx(i)) < 0) && ky.indices.tail.forall(i => ky(i - 1) <= ky(i)))
      assert(ky.head == Rational.Zero && ky.last == Rational.One && Dyadic.compare(kx.head, root.corner(0)) == 0 &&
        Dyadic.compare(kx.last, root.upper(0)) == 0, "from 0 at the root's lower end to 1 at its upper end")
      assert(t.ys.indices.tail.forall(i => t.ys(i - 1) < t.ys(i)), "strictly increasing: the eta floor")
      // every leaf's edges and midpoint, the sample, and probes anywhere (beyond T0's grid included)
      val cells = cellsOf(root, leaves)
      val edges = cells.flatMap { case (lo, hi, _) => Seq(lo, hi, (lo + hi) * Rational.Half) }
      for (x <- edges ++ xs.take(100).map(Rational.of(_: Double)) ++ Seq.fill(50)(Rational.of(randomDouble(r))))
        checkT1b(t, cells, x)
      // Kolmogorov: inside a leaf of count c both T_fit and F_n move by c / n, so they differ by at most max c / n
      val s = xs.sorted
      val tol = (Rational.One - t.eta) * Rational.of(BigInt(leaves.map(_._2).max), BigInt(n))
      var i = 0
      while (i < n) {
        var j = i
        while (j + 1 < n && s(j + 1) == s(i)) j += 1
        val base = t.eta * AxisMap.t0Fixed(Rational.of(s(i)))
        for (fn <- Seq(Rational.of(BigInt(i), BigInt(n)), Rational.of(BigInt(j + 1), BigInt(n)))) { // F_n just below and at s(i)
          val dev = t(s(i)) - ((Rational.One - t.eta) * fn + base)
          assert((if (dev.signum < 0) Rational.Zero - dev else dev) <= tol, s"x = ${s(i)}, n = $n")
        }
        i = j + 1
      }
    }
    intercept[IllegalArgumentException](AxisMap.cdfKnots(ExactRootBox.centred(2, 1), Seq((BigInt(1), 1L))))
    intercept[IllegalArgumentException](AxisMap.cdfKnots(ExactRootBox.centred(1, 1), Seq((BigInt(2), 1L), (BigInt(4), 1L))))
  }

  // s*'s leaves are raised (the walk cuts a lone subtree to 1 + its deeper join with its neighbours), so they separate
  // distinct doubles at no finer than their spacing and their edges stay doubles; an unraised histogram's need not.
  test("T1b: a leaf edge beyond a double's 53 bits stays exact (the depth-50 cells of a sample far from the origin)") {
    val a = math.pow(2.0, 40) + math.pow(2.0, -12) // exact; 2^-12 is the ulp at 2^40
    val xs = Array.fill(500)(a) ++ Array.tabulate(101)(j => math.pow(2.0, 40) + j)
    val root = ExactRootBox.rootOf("R", Array(xs.min), Array(xs.max))._1
    val lab = root.labeller(50)
    val leaves = xs.map(x => lab(Array(x)).get).groupBy(identity).map { case (v, p) => (v, p.length.toLong) }.toVector
    val t = AxisMap.fromLeaves(root, leaves)
    assert(t.xs.exists { d => val tz = math.max(d.c.lowestSetBit, 0); (d.c >> tz).abs.bitLength > 53 }, "a knot needs more than 53 bits")
    val cells = cellsOf(root, leaves)
    for ((lo, hi, _) <- cells; x <- Seq(lo, hi)) checkT1b(t, cells, x)
    checkT1b(t, cells, Rational.of(a))
  }
}
