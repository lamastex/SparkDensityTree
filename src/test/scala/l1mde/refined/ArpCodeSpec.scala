/*
 * SPDX-License-Identifier: Apache-2.0
 * Copyright 2026 The SparkDensityTree Authors
 *
 * The Spec of ArpCode (the L1MDE monograph, Sec. 10). Overlaid at
 * src/test/scala/l1mde/refined/ArpCodeSpec.scala. E1's operations against the finest grid of [0, 1)^2 and [0, 1)^3 (cell
 * sets of index vectors); E2's round trips on the regular paving, random rules and fitted rules over the cube, R, R+ and
 * the centred root, the key's box against the paving's own subBox, the key at a point's levels against fromIndices, and
 * the Morton de-interleave; E3's sums against the key sets of every state of a path, and a forced collision; E4 against
 * Lem-CanonicalTree (ii), the fit's labels, the two quadrant trees, the example after Lem-CanonicalTree, every ARP
 * partition of [0, 1)^3 with levels <= 1 (decoded back from its code), the pinwheel, gaps and overlaps.
 */
package l1mde.refined

import org.scalatest.FunSuite
import scala.collection.mutable
import scala.util.Random

class ArpCodeSpec extends FunSuite {

  private val Seed = 20261205L

  private def cube(d: Int): ExactRootBox = AxisMaps.cube(d)

  private def key(codes: Int*): ArpKey = ArpKey(codes.map(BigInt(_)))

  private def randomKey(r: Random, d: Int, maxL: Int): ArpKey =
    ArpKey(Seq.fill(d) { val l = r.nextInt(maxL + 1); (BigInt(1) << l) + BigInt(r.nextInt(1 << l)) })

  /** The cells of the finest grid (index vectors at level L on every axis) inside a key. */
  private def cellsOf(k: ArpKey, L: Int): Set[Seq[Int]] =
    (0 until k.dim).foldLeft(Seq(Seq.empty[Int])) { (acc, j) =>
      val sh = L - k.level(j)
      val m = k.index(j).toInt
      for (a <- acc; x <- (m << sh) until ((m + 1) << sh)) yield a :+ x
    }.toSet

  private def sameBox(a: ExactRootBox, b: ExactRootBox): Boolean =
    a.dim == b.dim && (0 until a.dim).forall(j => Dyadic.compare(a.corner(j), b.corner(j)) == 0 && a.sideExp(j) == b.sideExp(j))

  /** A root over a sample: the cube [0, 1)^d with anisotropic points in it, or R, R+ or the centred root over a spread. */
  private def randomRoot(r: Random, d: Int, n: Int): (ExactRootBox, Array[Array[Double]]) =
    if (r.nextBoolean()) {
      val sc = Array.fill(d)(math.pow(2.0, -r.nextInt(4).toDouble))
      (cube(d), Array.fill(n)(Array.tabulate(d)(j => r.nextDouble() * sc(j))))
    } else {
      val centre = Array.fill(d)((r.nextDouble() - 0.5) * math.pow(10.0, r.nextInt(6).toDouble))
      val spread = Array.fill(d)(math.pow(2.0, (r.nextInt(12) - 4).toDouble))
      val pts = Array.fill(n)(Array.tabulate(d)(j => centre(j) + (r.nextDouble() - 0.5) * spread(j)))
      val mins = Array.tabulate(d)(j => pts.map(_(j)).min)
      val maxs = Array.tabulate(d)(j => pts.map(_(j)).max)
      (ExactRootBox.rootOf(Seq("R", "Rplus", "centred")(r.nextInt(3)), mins, maxs)._1, pts)
    }

  /** A random admissible rule under g: a rooted subtree of entries to depth maxD (AxisRuleSpec's). */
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

  /** A rule fitted on the points (AxisRule.fitLocal), z2 = 0 or 9. */
  private def fitted(r: Random, box: ExactRootBox, pts: Array[Array[Double]], g: Int, depth: Int): RuleTree = {
    val lab = RuleTree.empty(box).labeller(depth)
    AxisRule.fitLocal(pts.toSeq.map(x => lab.indices(x).get), box, 1L + r.nextInt(4), depth, g, if (r.nextBoolean()) 0L else 9L)
  }

  /** The regular paving, a random rule or a fitted rule on the root, with its guard (1 for the RP). */
  private def somePaving(r: Random, box: ExactRootBox, pts: Array[Array[Double]], depth: Int): (Paving, Int) = {
    val g = 1 + r.nextInt(4)
    r.nextInt(3) match {
      case 0 => (box, 1)
      case 1 => (RuleTree(box, randomRule(r, box, g, depth, 0.7), g), g)
      case _ => (fitted(r, box, pts, g, depth), g)
    }
  }

  /** s* of the points under a paving: the labels at `depth`, the walk W(0) at the count limit. */
  private def sStar(pav: Paving, pts: Seq[Array[Double]], depth: Int, cap: Long): Vector[(BigInt, Long)] = {
    val lab = pav.labeller(depth)
    val atoms = pts.flatMap(x => lab(x)).groupBy(identity).map { case (v, a) => (v, a.length.toLong) }.toVector.sortBy(_._1)
    MergeWalk.walk(atoms.iterator, cap, 0).outputs
  }

  /** Lem-CanonicalTree (iv)'s decoder: the symbols in preorder from the root box. */
  private def decode(d: Int, code: Vector[Byte]): Set[ArpKey] = {
    var i = 0
    val out = mutable.HashSet.empty[ArpKey]
    def go(k: ArpKey): Unit = {
      val s = code(i)
      i += 1
      if (s == 0) out += k else { val (a, b) = k.halves(s - 1); go(a); go(b) }
    }
    go(ArpKey.root(d))
    assert(i == code.length, "the code is read whole")
    out.toSet
  }

  test("E1: contains, meet, halves, box, equality and bytes against the finest grid of [0,1)^2 and [0,1)^3") {
    val r = new Random(Seed)
    for ((d, maxL) <- Seq((2, 3), (3, 2)); _ <- 1 to 3000) {
      val (a, b) = (randomKey(r, d, maxL), randomKey(r, d, maxL))
      val (ca, cb) = (cellsOf(a, maxL), cellsOf(b, maxL))
      assert(a.depth == a.levels.sum && ca.size == 1 << (d * maxL - a.depth))
      assert(a.contains(b) == cb.subsetOf(ca))
      val m = a.meet(b)
      assert(m.map(cellsOf(_, maxL)).getOrElse(Set.empty[Seq[Int]]) == (ca intersect cb) && m == b.meet(a))
      for (j <- 0 until d if a.level(j) < maxL) {
        val (lo, hi) = a.halves(j)
        val (cl, ch) = (cellsOf(lo, maxL), cellsOf(hi, maxL))
        assert(cl ++ ch == ca && (cl intersect ch).isEmpty && a.contains(lo) && a.contains(hi) && !lo.contains(a))
        assert(ch.forall(c => c(j) >= ((2 * a.index(j).toInt + 1) << (maxL - a.level(j) - 1))), "the upper half")
      }
      val bx = a.box(cube(d))
      assert((0 until d).forall(j => Dyadic.compare(bx.corner(j), Dyadic(a.index(j), -a.level(j))) == 0 && bx.sideExp(j) == -a.level(j)))
      assert((a == b) == (ca == cb) && (a == b) == (ArpKey.ordering.compare(a, b) == 0))
      assert(a != b || a.hashCode == b.hashCode)
      assert(java.util.Arrays.equals(a.bytes, b.bytes) == (a == b))
    }
    assert(ArpKey.fromIndices(Array(BigInt(5), BigInt(2)), 3, Array(2, 0)) == key(6, 1)) // 5 = 101: level 2 index 2
  }

  test("E2: keyOf and nodeOf are inverse on the RP, random and fitted rules; the key's box is the paving's own") {
    val r = new Random(Seed + 1)
    val nodes = (1 until 128).map(BigInt(_)) // every node to depth 6
    for (_ <- 1 to 120) {
      val d = 2 + r.nextInt(2)
      val (box, pts) = randomRoot(r, d, 300)
      val (pav, _) = somePaving(r, box, pts, 6)
      val keys = ArpCode.keysOf(pav, nodes)
      assert(keys.values.toSet.size == nodes.size, "distinct nodes have distinct keys")
      for (v <- nodes) {
        assert(ArpCode.nodeOf(pav, keys(v)).contains(v))
        assert(keys(v).depth == v.bitLength - 1 && keys(v).box(box).dim == d)
        assert(sameBox(keys(v).box(box), pav.subBox(v).box), s"the box of node $v")
      }
      assert(ArpCode.keyOf(pav, BigInt(77)) == keys(BigInt(77)))
      for (_ <- 1 to 60) {
        val k = randomKey(r, d, 3)
        if (k.depth <= 6) assert(ArpCode.nodeOf(pav, k) == nodes.find(v => keys(v) == k), s"$k")
      }
      // the key at a point's levels from its per-axis cell indices at D bisections (RuleLabeller.indices)
      val depthD = 6 + r.nextInt(40)
      val lab = pav.labeller(depthD)
      val idx = RuleTree.empty(box).labeller(depthD)
      for (x <- pts.take(40)) {
        val u = lab(x).get >> r.nextInt(depthD + 1)
        val k = ArpCode.keyOf(pav, u)
        assert(ArpKey.fromIndices(idx.indices(x).get, depthD, k.levels) == k)
      }
    }
  }

  test("E2 under rho_0 on a cube: keyOf is the Morton de-interleave") {
    for (d <- 1 to 3) {
      val nodes = (1 until (1 << 10)).map(BigInt(_))
      val keys = ArpCode.keysOf(cube(d), nodes)
      for (v <- nodes) {
        val t = v.bitLength - 1
        val want = Array.fill(d)(BigInt(1))
        for (n <- 0 until t) { val j = n % d; want(j) = (want(j) << 1) + (if (v.testBit(t - 1 - n)) 1 else 0) }
        assert(keys(v) == ArpKey(want.toSeq), s"d = $d, v = $v")
      }
    }
  }

  test("E3: a path's sums are its states' key-set sums; states are told apart, also under a forced collision") {
    val r = new Random(Seed + 3)
    val zero = (_: ArpKey) => BigInt(0)
    for (_ <- 1 to 16) {
      val d = 2 + r.nextInt(2)
      val (box, pts) = randomRoot(r, d, 100 + r.nextInt(100))
      val depth = 8
      val (pav, _) = somePaving(r, box, pts, depth)
      val stored = sStar(pav, pts, depth, 2L + r.nextInt(5))
      if (stored.length >= 2) {
        val keys = ArpCode.pathKeys(pav, stored)
        val all = mutable.ArrayBuffer.empty[(Unit, BigInt, BigInt, Vector[ArpKey])] // (class, sum, zero sum, keys)
        for (rule <- Seq(Backtrack.LeastCount, Backtrack.LeastDifference); atomic <- Seq(false, true)) {
          val path = Backtrack.steps(stored, rule, atomic)
          val sums = ArpCode.pathSums(keys, stored, path)
          val zs = ArpCode.pathSums(keys, stored, path, zero)
          val sets = (0 to path.steps.length).map(t => ArpCode.stateCells(stored, path, t).map(keys))
          for (t <- sets.indices) {
            assert(sums(t) == ArpCode.sumOf(if (t % 5 == 0) r.shuffle(sets(t)) else sets(t)), s"state $t")
            assert(sets(t).map(k => BigInt(1) << (depth - k.depth)).sum == (BigInt(1) << depth), "the state's cells tile the root")
            assert(zs(t) == 0)
            all += (((), sums(t), zs(t), sets(t)))
          }
          assert(sets.last == Vector(ArpKey.root(d)), "the path ends at the root")
          assert(sums.distinct.length == sums.length && sets.map(_.toSet).distinct.length == sets.length, "every step a new state")
        }
        val want = all.map(_._4.toSet).distinct.length
        assert(ArpCode.distinctStates(all.map(s => (s._1, s._2, () => s._4))) == want)
        assert(ArpCode.distinctStates(all.map(s => (s._1, s._3, () => s._4))) == want, "a forced collision is told apart")
        assert(want < all.length, "the paths share states (s* and the root at least)")
        val (a, b) = (all(r.nextInt(all.length))._4, all(r.nextInt(all.length))._4)
        assert(ArpCode.sameSet(a, r.shuffle(a)) && ArpCode.sameSet(a, b) == (a.toSet == b.toSet))
      }
    }
  }

  test("E4: Lem-CanonicalTree (ii) on RPs; on fitted ARPs the canonical tree's leaves, labels, guard and code") {
    val r = new Random(Seed + 4)
    for (_ <- 1 to 80) {
      val d = 2 + r.nextInt(2)
      val (box, pts) = randomRoot(r, d, 400)
      val depth = 8
      val (pav, g) = somePaving(r, box, pts, depth)
      val stored = sStar(pav, pts, depth, 2L + r.nextInt(6))
      val comp = Selection.completionOf(stored)
      val keys = ArpCode.keysOf(pav, comp)
      val can = ArpCode.canonical(box, comp.map(keys))
      assert(can.cells == comp.length && can.symbols == 2 * comp.length - 1)
      assert(can.leafCode.keySet == comp.map(keys).toSet && decode(d, can.code) == can.leafCode.keySet)
      for (c <- comp) assert(ArpCode.keyOf(can.rule, can.leafCode(keys(c))) == keys(c))
      assert(can.keyBits == comp.map(keys(_).depth.toLong).sum && can.bits <= can.symbols * math.log(d + 1) / math.log(2) + 1e-9)
      pav match {
        case _: ExactRootBox => // (ii): the RP's own tree
          for (c <- comp) assert(can.leafCode(keys(c)) == c)
          for (v <- Backtrack.internalNodes(stored)) assert(can.rule.axisOf(v) == box.axisOf(v))
          assert(can.guard == 1)
        case _ =>
      }
      // the guard holds and is the least; on a root of aspect <= 2^g it is at most the fit's g (Lem-CanonicalTree (iii))
      assert(can.rule.guardHolds(can.guard) && (can.guard == 1 || !can.rule.guardHolds(can.guard - 1)))
      if (box.sideExp.max - box.sideExp.min <= g) assert(can.guard <= g, s"guard ${can.guard} above g = $g")
      // every point's canonical label at its leaf's depth is the canonical code of the fit's leaf holding it
      val labF = pav.labeller(depth)
      val labC = can.rule.labeller(depth)
      val compSet = comp.toSet
      for (x <- pts) {
        val f = labF(x).get
        val c = (0 to depth).map(t => f >> (depth - t)).find(compSet).get
        val w = can.leafCode(keys(c))
        assert((labC(x).get >> (depth - (w.bitLength - 1))) == w)
      }
      // a function of the partition: any order of the cells, and through canonicalOf
      val again = ArpCode.canonical(box, r.shuffle(comp.map(keys)))
      assert(again.code == can.code && again.leafCode == can.leafCode && again.guard == can.guard)
      assert(ArpCode.canonicalOf(pav, comp).code == can.code)
    }
  }

  test("E4: the two quadrant trees give one code, and the example after Lem-CanonicalTree") {
    val sq = cube(2)
    val xFirst = RuleTree(sq, Map(BigInt(1) -> 0, BigInt(2) -> 1, BigInt(3) -> 1), 1)
    val yFirst = RuleTree(sq, Map(BigInt(1) -> 1, BigInt(2) -> 0, BigInt(3) -> 0), 1)
    val leaves = (4 until 8).map(BigInt(_))
    val (kx, ky) = (leaves.map(ArpCode.keyOf(xFirst, _)), leaves.map(ArpCode.keyOf(yFirst, _)))
    assert(kx.toSet == ky.toSet && kx != ky, "one partition, two trees")
    val quad = ArpCode.canonical(sq, kx)
    assert(quad.code == Vector[Byte](1, 2, 0, 0, 2, 0, 0) && ArpCode.canonical(sq, ky).code == quad.code)
    // the upper half along axis 2 of the book (index 1) and the two lower quarters: axis 2 at the root
    val upper = key(1, 3)
    val lows = Seq(key(2, 2), key(3, 2))
    val ex = ArpCode.canonical(sq, upper +: lows)
    assert(ex.code == Vector[Byte](2, 1, 0, 0, 0) && ex.rule.axisOf(BigInt(1)) == 1 && ex.leafCode(upper) == BigInt(3))
    // splitting the upper half along axis 1 gives the four quadrants: the root keeps its box and changes its axis
    val (ul, ur) = upper.halves(0)
    val split = ArpCode.canonical(sq, Seq(ul, ur) ++ lows)
    assert(split.code == quad.code && split.rule.axisOf(BigInt(1)) == 0)
  }

  test("E4: every ARP partition of [0,1)^3 with levels <= 1 is coded and decoded; the pinwheel, gaps and overlaps refused") {
    val r = new Random(Seed + 5)
    def parts(k: ArpKey): Seq[Set[ArpKey]] =
      Set(k) +: (for (j <- 0 until 3 if k.level(j) == 0; a <- parts(k.half(j, upper = false)); b <- parts(k.half(j, upper = true)))
        yield a ++ b)
    val trees = parts(ArpKey.root(3))
    val all = trees.distinct
    assert(trees.length == 244 && all.length < trees.length, s"${trees.length} trees, ${all.length} partitions")
    for (p <- all) {
      val c = ArpCode.canonical(cube(3), r.shuffle(p.toVector))
      assert(c.leafCode.keySet == p && decode(3, c.code) == p && c.symbols == 2 * p.size - 1 && c.guard == 1)
      assert(c.bits <= c.symbols * 2.0 + 1e-9)
    }
    // Prop-ARPGuillotine (iii): B1, B2, B3 and the octants O101, O010; and its product with a whole fourth side
    val pin = Seq(key(1, 2, 2), key(2, 1, 3), key(3, 3, 1), key(3, 2, 3), key(2, 3, 2))
    assert(pin.map(k => 1.0 / (1 << k.depth)).sum == 1.0)
    intercept[ArpCode.NotHierarchical](ArpCode.canonical(cube(3), pin))
    intercept[ArpCode.NotHierarchical](ArpCode.canonical(cube(4), pin.map(k => ArpKey(k.codes :+ BigInt(1)))))
    intercept[ArpCode.NotAPartition](ArpCode.canonical(cube(2), Seq(key(1, 3), key(2, 2)))) // a gap
    intercept[ArpCode.NotAPartition](ArpCode.canonical(cube(2), Seq(key(1, 1), key(1, 3)))) // an overlap
    intercept[ArpCode.NotAPartition](ArpCode.canonical(cube(2), Seq(key(1, 3), key(1, 3), key(1, 2)))) // twice
  }

  // ---- E5, the index map; E6, the sparse arithmetic with a background (laws, 2026-12-05 11:07:59) ----

  /** A random ARP partition of the root: a leaf is split along a random axis, to depth maxD. */
  private def randomPartition(r: Random, d: Int, maxD: Int): Vector[ArpKey] = {
    def go(k: ArpKey): Vector[ArpKey] =
      if (k.depth >= maxD || r.nextInt(3) == 0) Vector(k)
      else { val (a, b) = k.halves(r.nextInt(d)); go(a) ++ go(b) }
    go(ArpKey.root(d))
  }

  private def randomRational(r: Random, positive: Boolean): Rational =
    if (positive) Rational.of(BigInt(1 + r.nextInt(20)), BigInt(1 + r.nextInt(8)))
    else Rational.of(BigInt(r.nextInt(41) - 20), BigInt(1 + r.nextInt(8)))

  /** Some leaves of a random partition stored, a few at the default value (so not canonical), the default nonzero. */
  private def randomSparse(r: Random, root: ExactRootBox, maxD: Int, positive: Boolean = false): SparseHist = {
    var dflt = randomRational(r, positive)
    while (dflt.signum == 0) dflt = randomRational(r, positive)
    val cells = randomPartition(r, root.dim, maxD).filter(_ => r.nextBoolean())
      .map(k => k -> (if (r.nextInt(5) == 0) dflt else randomRational(r, positive))).toMap
    SparseHist(root, dflt, cells)
  }

  /** Every cell of the finest grid, level L on every axis. */
  private def grid(d: Int, L: Int): Vector[ArpKey] =
    (0 until d).foldLeft(Vector(Vector.empty[BigInt])) { (acc, _) =>
      for (a <- acc; m <- 0 until (1 << L)) yield a :+ (BigInt(1 << L) + m)
    }.map(c => ArpKey(c))

  /** The cube or [0, 1) x [0, 2) x ...: a root of unequal sides. */
  private def someRoot(r: Random, d: Int): ExactRootBox =
    if (r.nextBoolean()) cube(d)
    else ExactRootBox(Vector.fill(d)(BigInt(0)), Vector.tabulate(d)(j => j % 2), Vector.tabulate(d)(j => j % 2))

  test("E6: + - x / against the finest grid, both backgrounds nonzero; canonical; a common refinement; identities; the integral") {
    val r = new Random(Seed + 6)
    for ((d, ll) <- Seq((2, 4), (3, 3)); _ <- 1 to 120) {
      val root = someRoot(r, d)
      val g = grid(d, ll)
      val (a, b, pos) = (randomSparse(r, root, ll), randomSparse(r, root, ll), randomSparse(r, root, ll, positive = true))
      def check(res: SparseHist, x: SparseHist, y: SparseHist, f: (Rational, Rational) => Rational): Unit = {
        assert(res.default == f(x.default, y.default))
        for (k <- g) assert(res.valueAt(k) == f(x.valueAt(k), y.valueAt(k)), s"at $k")
        assert(res.cells.values.forall(_ != res.default), "canonical: no stored value equals the default")
        val cs = res.cells.keys.toVector
        for (i <- cs.indices; j <- i + 1 until cs.length) assert(cs(i).meet(cs(j)).isEmpty, "disjoint cells")
        for (c <- cs; s <- Seq(x, y); k <- s.cells.keys) assert(c.meet(k).forall(_ == c), "each cell inside one cell or off it")
        for (c <- cs) assert(x.cells.keys.exists(_.contains(c)) || y.cells.keys.exists(_.contains(c)), "inside the supports")
      }
      check(a + b, a, b, _ + _)
      check(a - b, a, b, _ - _)
      check(a * b, a, b, _ * _)
      check(a / pos, a, pos, _ / _)
      intercept[IllegalArgumentException](a / pos.copy(default = Rational.Zero))
      intercept[IllegalArgumentException](a / SparseHist(root, Rational.One, Map(ArpKey.root(d).halves(0)._1 -> Rational.of(-1L))))
      // stored cells must be disjoint : a cell and its own half are refused
      intercept[IllegalArgumentException](SparseHist(root, Rational.One,
        Map(ArpKey.root(d) -> Rational.of(2L), ArpKey.root(d).halves(0)._1 -> Rational.of(3L))))
      for (s <- Seq(a, b)) {
        assert(s + SparseHist.zero(root) == s.canonical && SparseHist.zero(root) + s == s.canonical, "the additive identity")
        assert(s * SparseHist.one(root) == s.canonical && SparseHist.one(root) * s == s.canonical, "the multiplicative identity")
        val cellVol = ArpCode.volume(root) * ArpCode.pow2(-d * ll)
        assert(s.integral == g.foldLeft(Rational.Zero)((acc, k) => acc + s.valueAt(k) * cellVol), "the integral")
      }
    }
  }

  test("E6: a slice and a marginal, each with its default, against the finest grid") {
    val r = new Random(Seed + 7)
    for ((d, ll) <- Seq((2, 4), (3, 3)); _ <- 1 to 100) {
      val root = someRoot(r, d)
      val a = randomSparse(r, root, ll).canonical
      val axes = r.shuffle((0 until d).toList).take(1 + r.nextInt(d - 1))
      val kept = (0 until d).filterNot(axes.contains)
      def full(kk: ArpKey, ka: ArpKey): ArpKey =
        ArpKey((0 until d).map(j => if (axes.contains(j)) ka.code(axes.indexOf(j)) else kk.code(kept.indexOf(j))))
      val m = axes.map(_ => r.nextInt(1 << ll))
      val at = ArpKey(m.map(x => BigInt(1 << ll) + x))
      val sl = a.slice(axes, axes.indices.map(i => Dyadic(BigInt(2 * m(i) + 1), root.sideExp(axes(i)) - ll - 1)))
      assert(sl.default == a.default && sl.root == SparseHist.project(root, kept))
      for (k <- grid(kept.length, ll)) assert(sl.valueAt(k) == a.valueAt(full(k, at)), s"slice at $k")
      val mg = a.marginal(axes)
      assert(mg.default == a.default * ArpCode.pow2(axes.map(root.sideExp).sum), "the marginal's default: c times the sides")
      val volA = ArpCode.pow2(axes.map(j => root.sideExp(j) - ll).sum)
      for (k <- grid(kept.length, ll))
        assert(mg.valueAt(k) == grid(axes.length, ll).foldLeft(Rational.Zero)((acc, ka) => acc + a.valueAt(full(k, ka)) * volA),
          s"marginal at $k")
    }
  }

  test("E6: a Yatracos set holds on the background whole or nowhere; its count is the points in the root minus the pieces'") {
    val r = new Random(Seed + 9)
    for ((d, ll) <- Seq((2, 4), (3, 3)); _ <- 1 to 120) {
      val root = someRoot(r, d)
      val g = grid(d, ll)
      val (a, b) = (randomSparse(r, root, ll), randomSparse(r, root, ll))
      val (in, bg, all) = SparseHist.greater(a, b)
      for (k <- g) {
        val onPiece = all.exists(_.contains(k))
        assert((in.exists(_.contains(k)) || (!onPiece && bg)) == (a.valueAt(k) > b.valueAt(k)), s"at $k")
        if (!onPiece) assert(a.valueAt(k) == a.default && b.valueAt(k) == b.default, "off the pieces: both defaults")
      }
      val pts = Vector.fill(300)(g(r.nextInt(g.length)))
      assert(SparseHist.countGreater(a, b, pts) == pts.count(k => a.valueAt(k) > b.valueAt(k)))
    }
  }

  test("E5: the index map's counts, its sum over bursts, the fit from the map, and the caps") {
    val r = new Random(Seed + 8)
    for (_ <- 1 to 60) {
      val d = 2 + r.nextInt(2)
      val (box, pts) = randomRoot(r, d, 200 + r.nextInt(300))
      val depthD = 6 + r.nextInt(6)
      val g = 1 + r.nextInt(4)
      val caps = IndexMap.caps(box, depthD, g)
      val s = box.sideExp
      if (s.max - s.min > g) assert(caps.forall(_ == depthD), "a root of aspect above 2^g: the caps are D")
      else assert(caps.forall(_ <= depthD) && caps.sum <= depthD + d * g, "at most D + d g bits a key")
      val idx = RuleTree.empty(box).labeller(depthD)
      val ix: Seq[Array[BigInt]] = pts.toSeq.map(x => idx.indices(x).get)
      val map = IndexMap.of(box, caps, depthD, ix)
      assert(map.total == pts.length && map == IndexMap.ofPoints(box, caps, depthD, pts.toSeq))
      // (i): a cell of levels at most the caps holds the counts of the keys below it
      val finest = ix.map(p => ArpKey.fromIndices(p, depthD, Array.fill(d)(depthD)))
      for (_ <- 1 to 40) {
        val lv = caps.map(c => r.nextInt(c + 1)).toArray
        val holding = ArpKey.fromIndices(ix(r.nextInt(ix.length)), depthD, lv)
        val anyCell = ArpKey(lv.toSeq.map(l => (BigInt(1) << l) + BigInt(l, r)))
        for (c <- Seq(holding, anyCell)) assert(map.count(c) == finest.count(c.contains).toLong, s"$c")
      }
      // (iii): the maps of two bursts add to the pooled map
      val (b1, b2) = ix.partition(_ => r.nextBoolean())
      assert(IndexMap.of(box, caps, depthD, b1) + IndexMap.of(box, caps, depthD, b2) == map)
      // (ii): the fit from the map (IndexMap.fit, its weighted records) equals the fit from the points
      val cap = 1L + r.nextInt(8)
      val z2 = if (r.nextBoolean()) 0L else 9L
      val fromPts = AxisRule.fitLocal(ix, box, cap, depthD, g, z2)
      assert(map.fit(box, cap, depthD, g, z2).entries == fromPts.entries)
      // IndexMap.fit refuses a guard whose caps exceed the map's (caps of D serve any g), and another root
      if (caps.exists(_ < depthD)) intercept[IllegalArgumentException](map.fit(box, cap, depthD, g + depthD, z2))
      else assert(map.fit(box, cap, depthD, g + depthD, z2).guard == g + depthD)
      intercept[IllegalArgumentException](map.fit(ExactRootBox.centred(d, 70), cap, depthD, g, z2))
      // (v): every node box of the fitted ARP has its levels at most the caps
      val nodes = fromPts.entries.keys.flatMap(v => Seq(v, v << 1, (v << 1) + 1))
      ArpCode.keysOf(fromPts, nodes).values.foreach(k => assert((0 until d).forall(j => k.level(j) <= caps(j)), s"$k above $caps"))
    }
  }
}
