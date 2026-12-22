/*
 * SPDX-License-Identifier: Apache-2.0
 * Copyright 2026 The SparkDensityTree Authors
 *
 * The Spec of ExactLabel . Overlaid at
 * src/test/scala/l1mde/refined/ExactLabelSpec.scala; run with ias.spark submit --build-only --sbt "testOnly l1mde.refined.*".
 * It is the [SIM] of Lem-CellIndex and of the exact labels of Dfn-RootBoxR: every quantity against an independent exact
 * reference, java.math.BigDecimal arithmetic on the doubles' exact values and a descent that halves the box at exact
 * midpoints, on seeded points that include heavy-tailed (Cauchy), subnormal, near-zero and far-from-the-origin ones,
 * and depths beyond the 62 levels of Label64.
 */
package l1mde.refined

import java.math.{ BigDecimal => JBD, RoundingMode }
import org.scalatest.FunSuite
import scala.util.Random
import co.wiklund.disthist.NodeLabel

class ExactLabelSpec extends FunSuite {

  private val Seed = 20261202L

  /** The exact decimal value of c 2^e: c 5^(-e) 10^e when e < 0. */
  private def bd(d: Dyadic): JBD =
    if (d.e >= 0) new JBD((d.c << d.e).bigInteger) else new JBD((d.c * BigInt(5).pow(-d.e)).bigInteger, -d.e)
  private def pow2(k: Int): JBD = bd(Dyadic(BigInt(1), k))
  private val Two = new JBD(2)

  private def randomDouble(r: Random): Double = r.nextInt(6) match {
    case 0 => (r.nextDouble() - 0.5) * 2.0
    case 1 => math.tan(math.Pi * (r.nextDouble() - 0.5)) // Cauchy
    case 2 => (r.nextDouble() - 0.5) * math.pow(10.0, (r.nextInt(600) - 300).toDouble) // any scale
    case 3 => java.lang.Double.MIN_VALUE * (1 + r.nextInt(1000)) * (if (r.nextBoolean()) 1 else -1) // subnormal
    case 4 => math.pow(r.nextDouble(), 40.0) * (if (r.nextBoolean()) 1 else -1) // near zero
    case _ => r.nextGaussian() * 1e6 + 1e9 // far from the origin, narrow relative spread
  }

  /** A sample of points in d dimensions, each axis a centre plus a spread (sometimes none: a constant axis). */
  private def randomSample(r: Random, d: Int, n: Int): Array[Array[Double]] = {
    val centre = Array.fill(d)(randomDouble(r))
    val spread = Array.fill(d)(if (r.nextInt(10) == 0) 0.0 else math.abs(randomDouble(r)))
    Array.fill(n)(Array.tabulate(d) { j =>
      val v = centre(j) + (r.nextDouble() - 0.5) * spread(j)
      if (v.isNaN || v.isInfinite) centre(j) else v
    })
  }

  private def hull(pts: Array[Array[Double]]): (Array[Double], Array[Double]) = {
    val d = pts.head.length
    (Array.tabulate(d)(j => pts.map(_(j)).min), Array.tabulate(d)(j => pts.map(_(j)).max))
  }

  /** The label by an exact descent: halve the widest side (lowest index on ties) at its exact midpoint; go right when the
    * coordinate is at least the midpoint. Independent of ExactRootBox.splitAxes and of the bit reading in label. */
  private def refLabel(box: ExactRootBox, x: Array[Double], depth: Int): BigInt = {
    val lo = Array.tabulate(box.dim)(j => bd(box.corner(j)))
    val hi = Array.tabulate(box.dim)(j => lo(j).add(pow2(box.sideExp(j))))
    val xs = x.map(v => bd(Dyadic.of(v)))
    var lab = BigInt(1)
    for (_ <- 1 to depth) {
      var j = 0
      for (i <- 1 until box.dim) if (hi(i).subtract(lo(i)).compareTo(hi(j).subtract(lo(j))) > 0) j = i
      val mid = lo(j).add(hi(j)).divide(Two)
      if (xs(j).compareTo(mid) >= 0) { lab = (lab << 1) + 1; lo(j) = mid } else { lab = lab << 1; hi(j) = mid }
    }
    lab
  }

  /** Lem-CellIndex: the cell index along axis j after p bisections, floor((x_j - a_j) 2^(p - sideExp_j)), exactly. */
  private def cellIndex(box: ExactRootBox, x: Double, j: Int, p: Int): BigInt =
    Dyadic.floorScaled(Dyadic.sub(Dyadic.of(x), box.corner(j)), p - box.sideExp(j))

  /** Lem-CellIndex's signed 64-bit route (1 <= p <= 62, x in the side): (floor(x 2^(p-k)) - a 2^(p-k)) mod 2^p by shifts
    * of x's mantissa, the second term from a / 2^cornerExp's parity; right shifts clamped at 63 (the JVM takes them mod 64). */
  private def cellIndexLong(box: ExactRootBox, x: Double, j: Int, p: Int): Long = {
    require(p >= 1 && p <= 62, s"cellIndexLong needs 1 <= p <= 62, got $p")
    val xd = Dyadic.of(x)
    val c = xd.c.toLong // at most 53 bits and a sign
    val mask = (1L << p) - 1L
    val r = xd.e + p - box.sideExp(j)
    val fx =
      if (r >= p) 0L
      else if (r >= 0) ((c & ((1L << (p - r)) - 1L)) << r) & mask
      else (c >> math.min(-r, 63)) & mask
    val aTerm = if (box.sideExp(j) == box.cornerExp(j) || !box.q(j).testBit(0)) 0L else 1L << (p - 1)
    (fx - aTerm) & mask
  }

  private def refIndex(box: ExactRootBox, x: Double, j: Int, p: Int): BigInt = {
    val scaled = bd(Dyadic.of(x)).subtract(bd(box.corner(j))).multiply(pow2(p - box.sideExp(j)))
    BigInt(scaled.setScale(0, RoundingMode.FLOOR).toBigIntegerExact)
  }

  /** Java serialization there and back, as a Spark closure ships a value; classes resolved by this suite's loader. */
  private def roundTrip[T](t: T): T = {
    val bytes = new java.io.ByteArrayOutputStream()
    val out = new java.io.ObjectOutputStream(bytes)
    out.writeObject(t)
    out.close()
    val in = new java.io.ObjectInputStream(new java.io.ByteArrayInputStream(bytes.toByteArray)) {
      override def resolveClass(d: java.io.ObjectStreamClass): Class[_] =
        Class.forName(d.getName, false, getClass.getClassLoader)
    }
    in.readObject().asInstanceOf[T]
  }

  test("Dyadic.of is the exact value of every double") {
    val r = new Random(Seed)
    val special = Seq(0.0, -0.0, java.lang.Double.MIN_VALUE, -java.lang.Double.MIN_VALUE, java.lang.Double.MIN_NORMAL,
      Double.MaxValue, -Double.MaxValue, 1.0, -1.0, 0.1, 1e-300)
    for (x <- special ++ Seq.fill(20000)(randomDouble(r)))
      assert(bd(Dyadic.of(x)).compareTo(new JBD(x)) == 0, s"x = $x")
  }

  test("the root box follows Dfn-RootBoxR (and R+), contains the hull, and its sides are bounded") {
    val r = new Random(Seed + 1)
    for (_ <- 1 to 2000; unitFloor <- Seq(false, true)) {
      val pts = randomSample(r, 1 + r.nextInt(5), 2 + r.nextInt(30))
      val (mins, maxs) = hull(pts)
      val box = ExactRootBox.fromHull(mins, maxs, unitFloor)
      assert(pts.forall(box.contains) && box.contains(mins) && box.contains(maxs))
      for (j <- 0 until box.dim) {
        val m = bd(Dyadic.of(mins(j)))
        val w = bd(Dyadic.of(maxs(j))).subtract(m)
        val a = bd(box.corner(j))
        val side = pow2(box.sideExp(j))
        assert(a.compareTo(m) <= 0 && m.subtract(a).compareTo(pow2(box.cornerExp(j))) < 0, "corner a <= m < a + 2^K")
        assert(box.sideExp(j) == box.cornerExp(j) || box.sideExp(j) == box.cornerExp(j) + 1, "at most one doubling")
        if (w.signum == 0) {
          val ulpExp = Dyadic.log2OfPowerOfTwo(Dyadic.of(java.lang.Math.ulp(mins(j))))
          assert(box.cornerExp(j) == (if (unitFloor) math.max(ulpExp, 0) else ulpExp), "a constant axis: the ulp of m")
        } else {
          val k0 = box.cornerExp(j)
          if (!unitFloor) {
            assert(pow2(k0).compareTo(w) > 0 && pow2(k0 - 1).compareTo(w) <= 0, "K is the least with 2^K > w")
            assert(side.compareTo(w.multiply(new JBD(4))) <= 0, "every side at most 4 w")
          } else {
            val four = w.multiply(new JBD(4))
            assert(side.compareTo(if (four.compareTo(Two) > 0) four else Two) <= 0, "every side at most max(4 w, 2)")
          }
        }
        if (unitFloor) assert(box.sideExp(j) >= 0, "R+: every side at least the unit")
      }
    }
  }

  test("the exact cell index equals rational arithmetic, at every number of bisections") {
    val r = new Random(Seed + 2)
    for (_ <- 1 to 1000) {
      val pts = randomSample(r, 1 + r.nextInt(4), 2 + r.nextInt(20))
      val (mins, maxs) = hull(pts)
      val box = ExactRootBox.fromHull(mins, maxs, r.nextBoolean())
      for (x <- pts; j <- 0 until box.dim) {
        val p = r.nextInt(201)
        val i = cellIndex(box, x(j), j, p)
        assert(i == refIndex(box, x(j), j, p))
        assert(i >= 0 && i < (BigInt(1) << p), "a point of the box has an index in [0, 2^p)")
      }
    }
  }

  test("Lem-CellIndex's signed 64-bit route equals the exact index for p <= 62") {
    val r = new Random(Seed + 3)
    for (_ <- 1 to 1000) {
      val pts = randomSample(r, 1 + r.nextInt(4), 2 + r.nextInt(20))
      val (mins, maxs) = hull(pts)
      val box = ExactRootBox.fromHull(mins, maxs, r.nextBoolean())
      for (x <- pts; j <- 0 until box.dim; p <- Seq(1, 2, 31, 52, 53, 61, 62, 1 + r.nextInt(62)))
        assert(cellIndexLong(box, x(j), j, p) == cellIndex(box, x(j), j, p).toLong, s"x = ${x(j)}, p = $p")
    }
  }

  test("the label equals an exact midpoint descent, beyond depth 62 and from the unit scale") {
    val r = new Random(Seed + 4)
    for (_ <- 1 to 150) {
      val pts = randomSample(r, 1 + r.nextInt(4), 2 + r.nextInt(10))
      val (mins, maxs) = hull(pts)
      val box = ExactRootBox.fromHull(mins, maxs, r.nextBoolean())
      for (x <- pts; depth <- Seq(0, 1, 62, 63, 1 + r.nextInt(300), box.unitDepth + r.nextInt(40)))
        assert(box.label(x, depth).contains(refLabel(box, x, depth)), s"depth $depth")
    }
  }

  test("labels nest across depths and agree with Label64 up to depth 62, which refuses deeper ones") {
    val r = new Random(Seed + 5)
    for (_ <- 1 to 300) {
      val pts = randomSample(r, 1 + r.nextInt(4), 2 + r.nextInt(10))
      val (mins, maxs) = hull(pts)
      val box = ExactRootBox.fromHull(mins, maxs)
      for (x <- pts) {
        val deep = box.label(x, 120).get
        for (t <- Seq(0, 1, 30, 62, 119)) assert(box.label(x, t).get == (deep >> (120 - t)), "the ancestor at depth t")
        val at62 = box.label(x, 62).get
        assert(Label64.fromNodeLabel(NodeLabel(at62)).depth == 62)
        intercept[IllegalArgumentException](Label64.fromNodeLabel(NodeLabel(deep)))
      }
    }
  }

  test("the unit depth L is the least at which every width is at most 1") {
    val r = new Random(Seed + 6)
    for (_ <- 1 to 1000) {
      val pts = randomSample(r, 1 + r.nextInt(5), 2 + r.nextInt(10))
      val (mins, maxs) = hull(pts)
      val box = ExactRootBox.fromHull(mins, maxs, r.nextBoolean())
      val big = box.unitDepth
      val splits = Array.fill(box.dim)(0)
      box.splitAxes(big).foreach(j => splits(j) += 1)
      assert((0 until box.dim).forall(j => box.sideExp(j) - splits(j) <= 0), "all widths at most 1 at depth L")
      if (big > 0) {
        val before = Array.fill(box.dim)(0)
        box.splitAxes(big - 1).foreach(j => before(j) += 1)
        assert((0 until box.dim).exists(j => box.sideExp(j) - before(j) > 0), "some width above 1 at depth L - 1")
      }
    }
  }

  test("one labeller per depth, reused across points inside and outside the box, equals the exact descent; also after serialization") {
    val r = new Random(Seed + 7)
    for (_ <- 1 to 100) {
      val pts = randomSample(r, 1 + r.nextInt(4), 2 + r.nextInt(10))
      val (mins, maxs) = hull(pts)
      val box = ExactRootBox.fromHull(mins, maxs, r.nextBoolean())
      val probes = pts ++ Array.fill(10)(pts(r.nextInt(pts.length)).map(v => if (r.nextInt(3) == 0) randomDouble(r) else v))
      for (depth <- Seq(0, 1, 62, 63, 1 + r.nextInt(300), box.unitDepth + r.nextInt(40))) {
        val lab = box.labeller(depth)
        val shipped = roundTrip(lab)
        for (x <- probes) {
          val want = if (box.contains(x)) Some(refLabel(box, x, depth)) else None
          assert(lab(x) == want && shipped(x) == want, s"depth $depth")
        }
      }
    }
  }

  test("a non-finite coordinate throws wherever it sits, in label and in the labeller") {
    val box = ExactRootBox.fromHull(Array(0.0, 0.0), Array(0.75, 0.75)) // R = [0, 1)^2
    val lab = box.labeller(4)
    for (bad <- Seq(Double.NaN, Double.PositiveInfinity, Double.NegativeInfinity);
         x <- Seq(Array(bad, 0.5), Array(0.5, bad), Array(2.0, bad))) { // the last: axis 0 already outside
      intercept[IllegalArgumentException](box.label(x, 4))
      intercept[IllegalArgumentException](lab(x))
    }
  }

  test("boundaries go right, points outside get no label, and the book's example of an inexact subtraction") {
    val unit = ExactRootBox.fromHull(Array(0.0), Array(0.75)) // R = [0, 1)
    assert(unit.label(Array(0.5), 1).contains(BigInt(3)) && unit.label(Array(0.25), 2).contains(BigInt(5)))
    val neg = ExactRootBox.fromHull(Array(-1.0), Array(-0.25)) // R = [-1, 0)
    assert(neg.label(Array(-0.5), 1).contains(BigInt(3)))
    assert(unit.label(Array(java.lang.Math.nextDown(0.0)), 3).isEmpty && unit.label(Array(1.0), 3).isEmpty)
    // Lem-CellIndex's example: m = -1, x = -2^-60. In floating point x - a rounds to 1 and would place x outside R.
    val x = -math.pow(2.0, -60.0)
    val book = ExactRootBox.fromHull(Array(-1.0), Array(x))
    assert(x - (-1.0) == 1.0, "the floating-point subtraction is inexact")
    assert(cellIndex(book, x, 0, 60) == (BigInt(1) << 60) - 1, "the exact index is the last cell")
    assert(cellIndexLong(book, x, 0, 60) == (1L << 60) - 1L)
  }

  // The centred cube and the common-ancestor encoding (the ruling of 2026-12-03).

  /** A coordinate on either side of 0: unit scale, Cauchy, any scale up to 2^59, subnormal. */
  private def centredCoord(r: Random): Double = {
    val v = r.nextInt(4) match {
      case 0 => (r.nextDouble() - 0.5) * 4.0
      case 1 => math.tan(math.Pi * (r.nextDouble() - 0.5))
      case 2 => (r.nextDouble() - 0.5) * math.pow(2.0, r.nextInt(60).toDouble)
      case _ => java.lang.Double.MIN_VALUE * (1 + r.nextInt(1000)) * (if (r.nextBoolean()) 1 else -1)
    }
    if (math.abs(v) >= math.pow(2.0, 59)) math.signum(v) * math.pow(2.0, 58) else v
  }

  /** Points spread around 0, or (half the time) a cluster off the centre, so the common ancestor is often deep. */
  private def centredSample(r: Random, d: Int, n: Int): Array[Array[Double]] =
    if (r.nextBoolean()) Array.fill(n)(Array.fill(d)(centredCoord(r)))
    else {
      val c = Array.fill(d)((r.nextDouble() + 0.5) * math.pow(2.0, r.nextInt(40).toDouble) * (if (r.nextBoolean()) 1 else -1))
      val w = math.pow(2.0, r.nextInt(10).toDouble)
      Array.fill(n)(Array.tabulate(d)(j => c(j) + (r.nextDouble() - 0.5) * w))
    }

  private def centredOf(pts: Array[Array[Double]]): ExactRootBox = {
    val d = pts.head.length
    val lo = (0 until d).map(j => pts.map(p => ExactRootBox.unitIndex(p(j))).min)
    val hi = (0 until d).map(j => pts.map(p => ExactRootBox.unitIndex(p(j))).max)
    ExactRootBox.centred(d, ExactRootBox.centredK(lo, hi))
  }

  private def sameBox(a: ExactRootBox, b: ExactRootBox): Boolean =
    a.dim == b.dim && (0 until a.dim).forall(j => Dyadic.compare(a.corner(j), b.corner(j)) == 0 && a.sideExp(j) == b.sideExp(j))

  /** The path from node a to its descendant v, a at 1: v's label in subBox(a). */
  private def relative(a: BigInt, v: BigInt): BigInt = {
    val t = v.bitLength - a.bitLength
    require(t >= 0 && (v >> t) == a, s"$v is not below $a")
    v - (a << t) + (BigInt(1) << t)
  }

  /** The inverse of relative. */
  private def absolute(a: BigInt, rel: BigInt): BigInt = {
    val t = rel.bitLength - 1
    (a << t) + rel - (BigInt(1) << t)
  }

  /** The nesting law under growing K, as a map: a cell of the centred cube of exponent K below the orthant cuts (depth >=
    * dim) as a cell of the cube of exponent K + 1, where the old orthant cube is the half next to 0 of the new one (left
    * where the orthant bit is 1, x >= 0; right where it is 0): the leading 1, the orthant bits o, their complement, then
    * the old code below the orthants. An implementation that grows K in place relabels by it (a prefix change only). */
  private def growCentred(dim: Int, v: BigInt): BigInt = {
    val t = v.bitLength - 1
    require(t >= dim, s"growCentred needs a cell below the orthant cuts (depth >= $dim), got depth $t")
    val mask = (BigInt(1) << dim) - 1
    val o = (v >> (t - dim)) & mask
    val rest = v & ((BigInt(1) << (t - dim)) - 1)
    (((((BigInt(1) << dim) | o) << dim) | (~o & mask)) << (t - dim)) | rest
  }

  test("the centred cube: K from the unit indices is the least that holds them, and its labels are the exact descent") {
    val r = new Random(Seed + 8)
    for (_ <- 1 to 150) {
      val d = 1 + r.nextInt(3)
      val pts = centredSample(r, d, 2 + r.nextInt(10))
      val box = centredOf(pts)
      val k = box.cornerExp(0)
      assert(pts.forall(box.contains), "the cube holds every point")
      if (k > 0) assert(!pts.forall(ExactRootBox.centred(d, k - 1).contains), "K is the least")
      assert(box.unitDepth == d * (k + 1), "the units at depth d (K + 1)")
      for (x <- pts; depth <- Seq(0, 1, d, box.unitDepth, box.unitDepth + r.nextInt(30)))
        assert(box.label(x, depth).contains(refLabel(box, x, depth)), s"depth $depth")
    }
  }

  test("subBox: the subtree below any node is its box's own paving; relative and absolute are inverse") {
    val r = new Random(Seed + 9)
    for (_ <- 1 to 300) {
      val d = 1 + r.nextInt(3)
      val pts = centredSample(r, d, 2 + r.nextInt(8))
      val isCentred = r.nextBoolean()
      val box = if (isCentred) centredOf(pts) else { val (mins, maxs) = hull(pts); ExactRootBox.fromHull(mins, maxs, r.nextBoolean()) }
      for (x <- pts) {
        val deep = box.unitDepth + r.nextInt(40)
        val t = r.nextInt(deep + 1)
        val v = box.label(x, t).get
        val sub = box.subBox(v)
        val full = box.label(x, deep).get
        val rel = sub.label(x, deep - t)
        assert(sub.contains(x), "the node's box holds the point")
        assert(rel.contains(relative(v, full)), s"the path below the node at depth $t")
        assert(absolute(v, rel.get) == full)
        if (isCentred && t >= d)
          assert((0 until d).forall(j => sub.sideExp(j) == sub.cornerExp(j)), "below the orthants, a cell of the grid of R^d")
      }
    }
  }

  test("the common ancestor of the least and greatest unit codes is that of all, and labels below it are R's labels") {
    val r = new Random(Seed + 10)
    for (_ <- 1 to 300) {
      val d = 1 + r.nextInt(3)
      val pts = centredSample(r, d, 2 + r.nextInt(12))
      val box = centredOf(pts)
      val lu = box.unitDepth
      val codes = pts.map(x => box.label(x, lu).get)
      val a = ExactRootBox.commonAncestor(codes.min, codes.max)
      var t = lu
      while (codes.map(_ >> (lu - t)).distinct.length > 1) t -= 1
      assert(a == codes.head >> (lu - t), "the deepest prefix shared by every unit code")
      val sub = box.subBox(a)
      val depth = lu + r.nextInt(30)
      for (x <- pts) {
        val rel = sub.label(x, depth - (a.bitLength - 1))
        assert(rel.map(absolute(a, _)) == box.label(x, depth), "the same cell, |A| bits shorter")
      }
    }
  }

  test("rootOf(centred): A from the hull's two corner units is the common ancestor of every point's unit") {
    val r = new Random(Seed + 13)
    for (_ <- 1 to 300) {
      val d = 1 + r.nextInt(3)
      val pts = centredSample(r, d, 2 + r.nextInt(12))
      val (mins, maxs) = hull(pts)
      val (root, k, aDepth) = ExactRootBox.rootOf("centred", mins, maxs)
      val c = ExactRootBox.centred(d, k)
      assert(c == centredOf(pts), "K from the hull's units")
      val codes = pts.map(x => c.label(x, c.unitDepth).get)
      val a = ExactRootBox.commonAncestor(codes.min, codes.max)
      assert(aDepth == a.bitLength - 1 && sameBox(root, c.subBox(a)), "the box of every point's common ancestor")
      assert(pts.forall(root.contains) && root.unitDepth == c.unitDepth - aDepth, "the units |A| levels nearer")
      assert((0 until d).forall(j => root.sideExp(j) >= 0 && root.cornerExp(j) >= 0), "sides at least the unit, integer corner")
    }
    intercept[IllegalArgumentException](ExactRootBox.rootOf("Rminus", Array(0.0), Array(1.0)))
  }

  test("growing K keeps the tree: growCentred's cell at K + 1, and paths below a deep common ancestor unchanged") {
    val r = new Random(Seed + 11)
    for (_ <- 1 to 200) {
      val d = 1 + r.nextInt(3)
      val pts = centredSample(r, d, 2 + r.nextInt(10))
      val box = centredOf(pts)
      val k = box.cornerExp(0)
      val g = 1 + r.nextInt(3)
      val big = ExactRootBox.centred(d, k + g)
      for (x <- pts; depth <- Seq(d, box.unitDepth, box.unitDepth + r.nextInt(30))) {
        var v = box.label(x, depth).get
        for (_ <- 1 to g) v = growCentred(d, v)
        assert(big.label(x, depth + g * d).contains(v), s"depth $depth, K $k grown by $g")
      }
      val codes = pts.map(x => box.label(x, box.unitDepth).get)
      val a = ExactRootBox.commonAncestor(codes.min, codes.max)
      if (a.bitLength - 1 >= d) {
        var a2 = a
        for (_ <- 1 to g) a2 = growCentred(d, a2)
        for (x <- pts) {
          val deep = box.unitDepth + 5
          assert(relative(a, box.label(x, deep).get) == relative(a2, big.label(x, deep + g * d).get),
            "a path below the ancestor does not change")
        }
      }
    }
    // 5 = 1|01: orthant bits 01 at d = 2 (axis 0 below 0, axis 1 at or above); K + 1 inserts their complement 10
    assert(growCentred(2, BigInt(5)) == BigInt(22))
    intercept[IllegalArgumentException](growCentred(2, BigInt(2))) // depth 1: above the orthant cuts
    intercept[IllegalArgumentException](growCentred(3, BigInt(5)))
  }

  test("below the unit the centred cube and R+ have the same cells (the cost claim's identical part)") {
    val r = new Random(Seed + 12)
    for (_ <- 1 to 300) {
      val d = 1 + r.nextInt(3)
      val pts = centredSample(r, d, 2 + r.nextInt(10))
      val c = centredOf(pts)
      val (mins, maxs) = hull(pts)
      val plus = ExactRootBox.fromHull(mins, maxs, unitFloor = true)
      for (x <- pts) {
        val e = r.nextInt(30)
        val cellC = c.subBox(c.label(x, c.unitDepth + e).get)
        val cellP = plus.subBox(plus.label(x, plus.unitDepth + e).get)
        assert(sameBox(cellC, cellP), s"the same cell $e levels below the unit")
      }
    }
  }
}
