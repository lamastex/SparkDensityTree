/*
 * SPDX-License-Identifier: Apache-2.0
 * Copyright 2026 The SparkDensityTree Authors
 *
 * The Spec of AxisRule (rung (i), the data-chosen split axis; the L1MDE monograph sec.
 * 6, tests (i)-(vii) and (v')). Overlaid at src/test/scala/l1mde/refined/AxisRuleSpec.scala. Every label against an
 * independent exact descent (java.math.BigDecimal midpoints, the rule read by heap code, rho_0 as the widest side of
 * the node's own box); every Paving site against its rho_0 numbers; the fit against the threshold leaves, the walk and
 * the guard; the cluster fit against the driver fit on a local SparkContext.
 */
package l1mde.refined

import java.math.{ BigDecimal => JBD }
import org.apache.spark.{ SparkConf, SparkContext }
import org.scalatest.FunSuite
import scala.collection.mutable
import scala.util.Random

class AxisRuleSpec extends FunSuite {

  private val Seed = 20261204L
  private val ops = LabelOps.bigInt

  private def bd(d: Dyadic): JBD =
    if (d.e >= 0) new JBD((d.c << d.e).bigInteger) else new JBD((d.c * BigInt(5).pow(-d.e)).bigInteger, -d.e)
  private def pow2(k: Int): JBD = bd(Dyadic(BigInt(1), k))
  private val Two = new JBD(2)

  private def randomDouble(r: Random): Double = r.nextInt(5) match {
    case 0 => (r.nextDouble() - 0.5) * 2.0
    case 1 => math.tan(math.Pi * (r.nextDouble() - 0.5)) // Cauchy
    case 2 => (r.nextDouble() - 0.5) * math.pow(10.0, (r.nextInt(40) - 20).toDouble)
    case 3 => math.pow(r.nextDouble(), 40.0) * (if (r.nextBoolean()) 1 else -1) // near zero
    case _ => r.nextGaussian() * 1e3 + 1e9 // far from the origin
  }

  /** Points in d dimensions, each axis a centre plus a spread (sometimes none: a constant axis). */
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

  /** One of the three roots over the sample: R, R+ or the centred C_K.subBox(A). */
  private def rootOver(r: Random, pts: Array[Array[Double]]): ExactRootBox = {
    val (mins, maxs) = hull(pts)
    ExactRootBox.rootOf(Seq("R", "Rplus", "centred")(r.nextInt(3)), mins, maxs)._1
  }

  /** A random admissible rule under g: a rooted subtree of entries to depth maxD, each a random admissible axis. */
  private def randomRule(r: Random, box: ExactRootBox, g: Int, maxD: Int, p: Double): Map[BigInt, Int] = {
    val out = mutable.HashMap.empty[BigInt, Int]
    def go(v: BigInt, s: Array[Int], t: Int): Unit =
      if (t < maxD && (t == 0 || r.nextDouble() < p)) {
        val adm = s.indices.filter(j => s(j) - 1 >= s.max - g)
        val j = adm(r.nextInt(adm.length))
        out(v) = j
        val c = s.clone
        c(j) -= 1
        go(v << 1, c, t + 1)
        go((v << 1) + 1, c, t + 1)
      }
    go(BigInt(1), box.sideExp.toArray, 0)
    out.toMap
  }

  /** The label by an exact descent that reads the rule by heap code, else halves the widest side of the node's own box
    * (lowest index on ties), at its exact midpoint, right when the coordinate is at least the midpoint. */
  private def refLabel(box: ExactRootBox, rule: Map[BigInt, Int], x: Array[Double], depth: Int): BigInt = {
    val lo = Array.tabulate(box.dim)(j => bd(box.corner(j)))
    val hi = Array.tabulate(box.dim)(j => lo(j).add(pow2(box.sideExp(j))))
    val xs = x.map(v => bd(Dyadic.of(v)))
    var lab = BigInt(1)
    for (_ <- 1 to depth) {
      val j = rule.getOrElse(lab, {
        var w = 0
        for (i <- 1 until box.dim) if (hi(i).subtract(lo(i)).compareTo(hi(w).subtract(lo(w))) > 0) w = i
        w
      })
      val mid = lo(j).add(hi(j)).divide(Two)
      if (xs(j).compareTo(mid) >= 0) { lab = (lab << 1) + 1; lo(j) = mid } else { lab = lab << 1; hi(j) = mid }
    }
    lab
  }

  /** The side exponents at node v under a rule (its entries hold every ancestor of an entry). */
  private def sidesAt(box: ExactRootBox, rule: Map[BigInt, Int], v: BigInt): Array[Int] = {
    val s = box.sideExp.toArray
    val t = v.bitLength - 1
    for (h <- 0 until t) {
      val j = rule.getOrElse(v >> (t - h), AxisRule.rho0(s))
      s(j) -= 1
    }
    s
  }

  /** Node v's box [lo, hi) by an exact descent that reads the rule by heap code, else halves the widest side of the
    * node's own box (lowest index on ties), at its exact midpoint. */
  private def exactBox(box: ExactRootBox, rule: Map[BigInt, Int], v: BigInt): (Array[JBD], Array[JBD]) = {
    val lo = Array.tabulate(box.dim)(j => bd(box.corner(j)))
    val hi = Array.tabulate(box.dim)(j => lo(j).add(pow2(box.sideExp(j))))
    val t = v.bitLength - 1
    for (h <- 0 until t) {
      val j = rule.getOrElse(v >> (t - h), {
        var w = 0
        for (i <- 1 until box.dim) if (hi(i).subtract(lo(i)).compareTo(hi(w).subtract(lo(w))) > 0) w = i
        w
      })
      val mid = lo(j).add(hi(j)).divide(Two)
      if (v.testBit(t - 1 - h)) lo(j) = mid else hi(j) = mid
    }
    (lo, hi)
  }

  private def relative(a: BigInt, v: BigInt): BigInt = {
    val t = v.bitLength - a.bitLength
    require(t >= 0 && (v >> t) == a, s"$v is not below $a")
    v - (a << t) + (BigInt(1) << t)
  }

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

  private def capOf(n: Int): Long = math.ceil(math.sqrt(n.toDouble)).toLong

  /** The training points' cell indices at depthD bisections of the box. */
  private def indicesOf(box: ExactRootBox, depthD: Int, pts: Seq[Array[Double]]): Seq[Array[BigInt]] = {
    val lab = RuleTree.empty(box).labeller(depthD)
    pts.flatMap(x => lab.indices(x))
  }

  /** The fit's leaves holding points, with their counts: a point's leaf is the first node on its path that the fit did
    * not split (not an entry), or its depth-D cell. */
  private def fitLeaves(rule: RuleTree, depthD: Int, pts: Seq[Array[Double]]): Vector[(BigInt, Long)] = {
    val ent = rule.entries
    val lab = rule.labeller(depthD)
    pts.flatMap(x => lab(x)).map { v =>
      var t = 0
      while (t < depthD && ent.contains(v >> (depthD - t))) t += 1
      v >> (depthD - t)
    }.groupBy(identity).map { case (u, us) => (u, us.size.toLong) }.toVector.sortBy(_._1)(ops.order)
  }

  private def atomsOf(rule: Paving, depthD: Int, pts: Seq[Array[Double]]): Vector[(BigInt, Long)] = {
    val lab = rule.labeller(depthD)
    pts.flatMap(x => lab(x)).groupBy(identity).map { case (u, us) => (u, us.size.toLong) }.toVector.sortBy(_._1)
  }

  private def fitOf(xs: Array[Double], m: Int): AxisMap = {
    val s = xs.sorted
    AxisMap.fromQuantiles(AxisMap.ranks(s.length.toLong, m).map(k => s((k - 1).toInt)), m, AxisMap.DefaultEta)
  }

  test("(i) the empty rule is rho_0: the same labels, axes, sub-boxes, and every Paving site's numbers") {
    val r = new Random(Seed)
    for (_ <- 1 to 150) {
      val d = 1 + r.nextInt(4)
      val pts = randomSample(r, d, 2 + r.nextInt(20))
      val box = rootOver(r, pts)
      val rule = RuleTree.empty(box)
      val probes = pts ++ Array.fill(5)(Array.fill(d)(randomDouble(r)))
      for (depth <- Seq(0, 1, 62, 63, 1 + r.nextInt(200), box.unitDepth + r.nextInt(30))) {
        val (a, b) = (box.labeller(depth), rule.labeller(depth))
        for (x <- probes) assert(a(x) == b(x), s"depth $depth")
      }
      for (x <- pts; t <- Seq(0, 1, d, 1 + r.nextInt(80))) {
        val v = box.label(x, t).get
        assert(rule.axisOf(v) == box.axisOf(v) && rule.subBox(v).box == box.subBox(v), s"node $v")
      }
      // LeafHistogram, Cells, CutHistogram and tier0Log2 on both pavings
      val depth = box.unitDepth + 1 + r.nextInt(8)
      val counts = atomsOf(box, depth, pts).toMap
      val (h0, h1) = (LeafHistogram.fromCounts(box, counts, pts.length), LeafHistogram.fromCounts(rule, counts, pts.length))
      assert(h0.mass == h1.mass)
      for (x <- probes) assert(h0.heightAt(x) == h1.heightAt(x))
      for (v <- counts.keys) assert(Cells.bounds(box, v).toSeq == Cells.bounds(rule, v).toSeq)
      val (mins, maxs) = hull(pts)
      val (c0, c1) = (new EBSelect.CutHistogram(box, XBox.hull(mins, maxs), counts, pts.length),
        new EBSelect.CutHistogram(rule, XBox.hull(mins, maxs), counts, pts.length))
      for (v <- counts.keys) assert(c0.widths(v).zip(c1.widths(v)).forall { case (p, q) => p.compare(q) == 0 })
      for (x <- probes) assert(c0.logHeightAt(x) == c1.logHeightAt(x))
      val l0 = EBSelect.tier0Log2(box, counts.toSeq)
      val l1 = EBSelect.tier0Log2(rule, counts.toSeq)
      assert(l0.map(p => (p._1.toSeq, p._2)) == l1.map(p => (p._1.toSeq, p._2)))
    }
  }

  test("(i) the maps' paving: the cube's rho_0 by default and as the empty rule give the same labels and cells") {
    val r = new Random(Seed + 1)
    for (_ <- 1 to 40) {
      val d = 1 + r.nextInt(3)
      val pts = Array.fill(200)(Array.fill(d)(randomDouble(r)))
      val ms = Array.tabulate(d)(j => fitOf(pts.map(_(j)), 2 + r.nextInt(4)))
      val (m0, m1) = (new AxisMaps(ms), new AxisMaps(ms, RuleTree.empty(AxisMaps.cube(d))))
      val depth = 1 + r.nextInt(70)
      val (a, b) = (m0.labeller(depth), m1.labeller(depth))
      val (mins, maxs) = hull(pts)
      for (x <- pts) {
        val v = a(x)
        assert(v == b(x))
        assert(m0.yCell(v).zip(m1.yCell(v)).forall { case (p, q) => p._1.compare(q._1) == 0 && p._2.compare(q._2) == 0 })
        val box = XBox.hull(mins, maxs)
        assert(m0.xWidths(v, box).zip(m1.xWidths(v, box)).forall { case (p, q) => p.compare(q) == 0 })
      }
    }
  }

  test("(ii) labels equal an exact midpoint descent that reads the rule, beyond depth 62, and nest") {
    val r = new Random(Seed + 2)
    for (_ <- 1 to 150) {
      val d = 1 + r.nextInt(4)
      val pts = randomSample(r, d, 2 + r.nextInt(10))
      val box = rootOver(r, pts)
      val g = 1 + r.nextInt(6)
      val ent = randomRule(r, box, g, 1 + r.nextInt(12), 0.8)
      val rule = RuleTree(box, ent, g)
      assert(rule.entries == ent)
      for (x <- pts; depth <- Seq(0, 1, 7, 62, 63, 1 + r.nextInt(300))) {
        val got = rule.labeller(depth)(x)
        assert(got.contains(refLabel(box, ent, x, depth)), s"depth $depth")
        for (t <- Seq(0, depth / 2)) assert(rule.labeller(t)(x).contains(got.get >> (depth - t)), "the ancestor at depth t")
        assert(rule.axisOf(got.get) == ent.getOrElse(got.get, AxisRule.rho0(sidesAt(box, ent, got.get))))
      }
      val outside = Array.tabulate(d)(j => bd(box.upper(j)).doubleValue + math.abs(bd(box.upper(j)).doubleValue) + 1.0)
      assert(rule.labeller(10)(outside).isEmpty)
    }
  }

  test("(iii) subBox tiles the root at volume vol(R) 2^-h, and re-rooting at v keeps the rule below v") {
    val r = new Random(Seed + 3)
    for (_ <- 1 to 80) {
      val d = 1 + r.nextInt(3)
      val pts = randomSample(r, d, 2 + r.nextInt(10))
      val box = rootOver(r, pts)
      val g = 1 + r.nextInt(5)
      val ent = randomRule(r, box, g, 1 + r.nextInt(8), 0.8)
      val rule = RuleTree(box, ent, g)
      val t = r.nextInt(7)
      val nodes = (BigInt(1) << t) until (BigInt(1) << (t + 1))
      val subs = nodes.map(v => v -> rule.subBox(v)).toMap
      for ((v, s) <- subs) {
        assert(s.box.sideExp.sum == box.sideExp.sum - t, "volume vol(R) 2^-h")
        assert(s.dim == d && sidesAt(box, ent, v).toSeq == s.box.sideExp, "the node's own sides")
      }
      for (x <- pts) {
        val holders = subs.filter(_._2.contains(x)).keys
        assert(holders.toSeq == Seq(rule.labeller(t)(x).get), "exactly one cell of the depth holds the point")
        val v = holders.head
        val deep = t + r.nextInt(80)
        val full = rule.labeller(deep)(x).get
        assert(subs(v).labeller(deep - t)(x).contains(relative(v, full)), "the paving below v, re-rooted")
      }
      val below = subs.map { case (v, s) => v -> (s match { case rt: RuleTree => rt.entries; case _ => Map.empty[BigInt, Int] }) }
      for ((v, e) <- below) {
        val want = ent.filter { case (u, _) => u.bitLength >= v.bitLength && (u >> (u.bitLength - v.bitLength)) == v }
          .map { case (u, j) => relative(v, u) -> j }
        assert(e == want, s"the entries below $v")
      }
      val counts = atomsOf(rule, t + 3, pts).toMap
      assert(math.abs(LeafHistogram.fromCounts(rule, counts, pts.length).mass - 1.0) < 1e-12, "heights integrate to 1")
    }
  }

  test("(iv) and (vi): the guard holds on every node of a fitted rule; the threshold leaves and the walk agree with the fit") {
    val r = new Random(Seed + 4)
    var withoutG = 0
    for (it <- 1 to 120) {
      val d = 1 + r.nextInt(3)
      val n = 50 + r.nextInt(600)
      val base = randomSample(r, d, n)
      // without (G): a tied atom of more than cap points
      val pts = if (it % 2 == 0) base ++ Array.fill(capOf(n).toInt + 1 + r.nextInt(5))(base(r.nextInt(n))) else base
      val box = rootOver(r, pts)
      val cap = capOf(pts.length)
      val depthD = math.min(box.unitDepth + 1 + r.nextInt(14), 200)
      val g = 1 + r.nextInt(10)
      val z2 = Seq(0L, 9L)(r.nextInt(2))
      val rule = AxisRule.fitLocal(indicesOf(box, depthD, pts), box, cap, depthD, g, z2)
      val ent = rule.entries
      for ((v, j) <- ent) {
        val s = sidesAt(box, ent, v)
        assert(s(j) - 1 >= s.max - g, s"entry $v on axis $j with sides ${s.toSeq} under g = $g")
        assert(v.bitLength - 1 < depthD, "no split at depth D")
      }
      val atoms = atomsOf(rule, depthD, pts)
      val leaves = fitLeaves(rule, depthD, pts)
      if (atoms.exists(_._2 > cap)) withoutG += 1
      assert(MergeWalk.thresholdLeaves(atoms, cap) == leaves, "thresholdLeaves are the fit's leaves")
      assert(MergeWalk.walk(atoms.iterator, cap, 0).outputs == MergeWalk.walk(leaves.iterator, cap, 0).outputs,
        "the walk's output is the fit's leaves after the same raise")
      // a fit's split nodes are exactly the nodes above D holding more than cap points
      for ((u, c) <- MergeWalk.thresholdLeaves(atoms, cap)) assert(!ent.contains(u) && (c <= cap || u.bitLength - 1 == depthD))
    }
    assert(withoutG > 0, "some samples lack (G)")
    // the regression of sec. 3: root [0, 1), cap 1, D = 2, two equal points at 0.1
    val unit = ExactRootBox(Vector(BigInt(0)), Vector(0), Vector(0))
    val two = Seq(Array(0.1), Array(0.1))
    val rule = AxisRule.fitLocal(indicesOf(unit, 2, two), unit, 1L, 2, 1, 9L)
    assert(rule.entries == Map(BigInt(1) -> 0, BigInt(2) -> 0))
    assert(fitLeaves(rule, 2, two) == Vector((BigInt(4), 2L)))
    assert(MergeWalk.thresholdLeaves(atomsOf(rule, 2, two), 1L) == Vector((BigInt(4), 2L)))
    assert(MergeWalk.walk(atomsOf(rule, 2, two).iterator, 1L, 0).outputs == Vector((BigInt(1), 2L)), "raised to the root")
  }

  test("(v) the gain cuts y on a thin y-band and x on a thin x-band, each off the node's midpoint; the guard can refuse") {
    val r = new Random(Seed + 5)
    val sq = ExactRootBox(Vector(BigInt(0), BigInt(0)), Vector(0, 0), Vector(0, 0)) // [0, 1)^2: rho_0 cuts x first
    val yBand = Seq.fill(2000)(Array(r.nextDouble(), 0.6 + 0.05 * r.nextDouble()))
    val ry = AxisRule.fitLocal(indicesOf(sq, 14, yBand), sq, capOf(2000), 14, 4, 9L)
    assert(ry.entries(BigInt(1)) == 1 && ry.offDefault > 0, "the y-band: y first")
    val wide = ExactRootBox(Vector(BigInt(0), BigInt(0)), Vector(0, 1), Vector(0, 1)) // [0, 1) x [0, 2): rho_0 cuts y
    val xBand = Seq.fill(2000)(Array(0.6 + 0.05 * r.nextDouble(), 2 * r.nextDouble()))
    val rx = AxisRule.fitLocal(indicesOf(wide, 14, xBand), wide, capOf(2000), 14, 4, 9L)
    assert(rx.entries(BigInt(1)) == 0, "the x-band: x first, against rho_0")
    val rg = AxisRule.fitLocal(indicesOf(wide, 14, xBand), wide, capOf(2000), 14, 1, 9L)
    assert(rg.entries(BigInt(1)) == 1, "g = 1 admits only the widest side")
  }

  test("(v') the noise gate: a flat lattice and a checkerboard fit rho_0 at z2 = 9; the integer gate at its boundary") {
    val lattice = for (i <- 0 until 64; j <- 0 until 64) yield Array((i + 0.5) / 64, (j + 0.5) / 64)
    val sq = ExactRootBox(Vector(BigInt(0), BigInt(0)), Vector(0, 0), Vector(0, 0))
    for (z2 <- Seq(0L, 9L)) {
      val f = AxisRule.fitLocal(indicesOf(sq, 16, lattice), sq, capOf(lattice.length), 16, 10, z2)
      assert(f.entries.nonEmpty && f.offDefault == 0, s"the flat lattice at z2 = $z2")
    }
    val checker = for (ci <- 0 until 8; cj <- 0 until 8 if (ci + cj) % 2 == 0; i <- 0 until 4; j <- 0 until 4)
      yield Array((ci + (i + 0.5) / 4) / 8, (cj + (j + 0.5) / 4) / 8)
    val fc = AxisRule.fitLocal(indicesOf(sq, 16, checker), sq, capOf(checker.length), 16, 10, 9L)
    assert(fc.entries.nonEmpty && fc.offDefault == 0, "the checkerboard")
    // c = 100, z2 c = 900: a gap of 30 stays on rho_0, 32 moves; ties go to rho_0 (the widest, then the lowest index)
    assert(AxisRule.choose(100, Array(45L, 70L), Array(0, 0), 4, 9L) == 0)
    assert(AxisRule.choose(100, Array(45L, 71L), Array(0, 0), 4, 9L) == 1)
    assert(AxisRule.choose(100, Array(45L, 44L), Array(0, 0), 4, 0L) == 1)
    assert(AxisRule.choose(100, Array(30L, 70L), Array(0, 0), 4, 0L) == 0)
    assert(AxisRule.choose(100, Array(30L, 70L), Array(0, 1), 4, 0L) == 1)
    assert(AxisRule.choose(100, Array(0L, 50L), Array(0, 1), 1, 0L) == 1, "axis 0 inadmissible under g = 1")
    // on a random flat sample the gate rarely fires at z2 = 9, often at z2 = 0
    val r = new Random(Seed + 6)
    val flat = Seq.fill(20000)(Array(r.nextDouble(), r.nextDouble()))
    val f0 = AxisRule.fitLocal(indicesOf(sq, 20, flat), sq, capOf(20000), 20, 10, 0L)
    val f9 = AxisRule.fitLocal(indicesOf(sq, 20, flat), sq, capOf(20000), 20, 10, 9L)
    assert(f0.offDefault > f0.entries.size / 10, "z2 = 0 follows the noise")
    assert(f9.offDefault <= math.max(1, f9.entries.size / 50), s"z2 = 9: ${f9.offDefault} of ${f9.entries.size}")
  }

  test("(v') the gate, not the tie rule, decides on a jittered checkerboard: z2 = 0 moves the root, z2 = 9 keeps rho_0") {
    // The checkerboard above with one duplicated point in each occupied cell of the upper half: 16 duplicates, 8 in each
    // x-half, so c = 528, cap = 23. At the root diff_x = 0 and diff_y = 16: the gap 16 passes z2 = 0 and fails z2 = 9
    // (256 <= 9 * 528). Every node split under rho_0 holds 2 x 2 cells or more, where the lattice part splits evenly on
    // both axes, so its gap is at most its e duplicates, e <= c / 16, and e^2 <= 9 c while c <= 2304: no cut moves.
    val sq = ExactRootBox(Vector(BigInt(0), BigInt(0)), Vector(0, 0), Vector(0, 0))
    val checker = for (ci <- 0 until 8; cj <- 0 until 8 if (ci + cj) % 2 == 0; i <- 0 until 4; j <- 0 until 4)
      yield Array((ci + (i + 0.5) / 4) / 8, (cj + (j + 0.5) / 4) / 8)
    val dups = for (ci <- 0 until 8; cj <- 4 until 8 if (ci + cj) % 2 == 0) yield Array((ci + 0.125) / 8, (cj + 0.125) / 8)
    val pts = checker ++ dups
    assert(pts.length == 528 && capOf(pts.length) == 23L)
    val f0 = AxisRule.fitLocal(indicesOf(sq, 16, pts), sq, 23L, 16, 10, 0L)
    val f9 = AxisRule.fitLocal(indicesOf(sq, 16, pts), sq, 23L, 16, 10, 9L)
    assert(f0.entries(BigInt(1)) == 1 && f0.offDefault > 0, "z2 = 0: the root cuts y, off rho_0")
    assert(f9.entries(BigInt(1)) == 0 && f9.offDefault == 0, s"z2 = 9: rho_0 everywhere, ${f9.offDefault} moved")
    // the root's counts by hand: upper x-half 256 + 8, upper y-half 256 + 16
    assert(AxisRule.choose(528, Array(264L, 272L), Array(0, 0), 10, 0L) == 1)
    assert(AxisRule.choose(528, Array(264L, 272L), Array(0, 0), 10, 9L) == 0)
  }

  test("countAll below the root: each node's count and its upper half along every axis against an exact count") {
    val r = new Random(Seed + 9)
    for (_ <- 1 to 80) {
      val d = 1 + r.nextInt(3)
      val pts = randomSample(r, d, 20 + r.nextInt(200))
      val box = rootOver(r, pts)
      val g = 1 + r.nextInt(5)
      val ent = randomRule(r, box, g, 1 + r.nextInt(8), 0.8)
      val rule = RuleTree(box, ent, g)
      val t = r.nextInt(12)
      val depthD = t + 1 + r.nextInt(80)
      val (at, idxOf) = (rule.labeller(t), RuleTree.empty(box).labeller(depthD))
      val input = pts.map(x => (at(x).get, idxOf.indices(x).get))
      val cutsOf = input.map(_._1).distinct.map { v =>
        val s = sidesAt(box, ent, v)
        v -> Array.tabulate(d)(j => box.sideExp(j) - s(j))
      }.toMap
      val got = AxisRule.countAll(input.iterator, cutsOf, depthD, d).map { case (v, a) => (v, a.toSeq) }.toMap
      val want = pts.groupBy(x => refLabel(box, ent, x, t)).map { case (v, xs) =>
        val (lo, hi) = exactBox(box, ent, v)
        val xds = xs.map(_.map(c => bd(Dyadic.of(c))))
        val uppers = Seq.tabulate(d) { j =>
          val mid = lo(j).add(hi(j)).divide(Two)
          xds.count(xd => xd(j).compareTo(mid) >= 0).toLong
        }
        (v, xs.length.toLong +: uppers)
      }
      assert(got == want, s"depth $t of $depthD")
    }
  }

  test("(vii) the rule and its labeller after a serialization round trip give the same labels") {
    val r = new Random(Seed + 7)
    for (_ <- 1 to 60) {
      val d = 1 + r.nextInt(3)
      val pts = randomSample(r, d, 2 + r.nextInt(10))
      val box = rootOver(r, pts)
      val g = 1 + r.nextInt(5)
      val rule = RuleTree(box, randomRule(r, box, g, 1 + r.nextInt(8), 0.8), g)
      val depth = 1 + r.nextInt(120)
      val (lab, rt, lt) = (rule.labeller(depth), roundTrip(rule), roundTrip(rule.labeller(depth)))
      for (x <- pts) assert(lab(x) == rt.labeller(depth)(x) && lab(x) == lt(x))
      assert(rt.entries == rule.entries)
    }
  }

  test("the cluster fit equals the driver fit at 1, 3 and 7 partitions, on the cluster to the end or finished on the driver") {
    val sc = SparkContext.getOrCreate(new SparkConf().setMaster("local[2]").setAppName("AxisRuleSpec"))
    try {
      val r = new Random(Seed + 8)
      for (it <- 1 to 6) {
        val d = 1 + r.nextInt(3)
        val n = 300 + r.nextInt(700)
        val pts = randomSample(r, d, n) ++ (if (it % 2 == 0) Array.fill(40)(Array.fill(d)(0.0)) else Array.empty[Array[Double]])
        val box = rootOver(r, pts)
        val depthD = math.min(box.unitDepth + 4 + r.nextInt(10), 200)
        val (g, z2) = (1 + r.nextInt(10), Seq(0L, 9L)(r.nextInt(2)))
        val idx = indicesOf(box, depthD, pts)
        val local = AxisRule.fitLocal(idx, box, capOf(pts.length), depthD, g, z2).entries
        for (p <- Seq(1, 3, 7); localMax <- Seq(0L, 100L, Long.MaxValue)) {
          val got = AxisRule.fit(sc.parallelize(idx, p), box, capOf(pts.length), depthD, g, z2, localMax).entries
          assert(got == local, s"p = $p, localMax = $localMax")
        }
      }
    } finally sc.stop()
  }
}
