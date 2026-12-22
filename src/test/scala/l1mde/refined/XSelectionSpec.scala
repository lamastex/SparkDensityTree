/*
 * SPDX-License-Identifier: Apache-2.0
 * Copyright 2026 The SparkDensityTree Authors
 *
 * The Spec of XSelection (T1), at one machine. Overlaid at
 * src/test/scala/l1mde/refined/XSelectionSpec.scala with XSelection, UnionSearch, Selection, Backtrack, ExactLabel,
 * AxisTransform, AxisRule, LabelOps, MergeWalk and Label64; run with ias.spark submit --build-only --sbt
 * "testOnly l1mde.refined.XSelectionSpec". Every law is checked against the PRODUCT GRID of every boundary coordinate of
 * every arm : per axis the dyadic edges at depth D, each tier-1 map's pull-backs of its y-edges, the
 * hull's ends; each grid cell lies in one completion leaf of every arm, found from its lower corner (its y-image for a
 * tier 1 arm) independently of XSelection. The training points lie in [0.1, 0.85)^2 inside the root [0, 1)^2, and one
 * validation point in six is uniform on the root, so tier-0 states carry mass beyond the hull, where every tier-1 state
 * is 0, and validation points lie there (MUST, its spec case). t0h (XSelection.RootGeom; on
 * the T1 tables, 2026-12-05): t0's s* with its heights cut by the hull, an x-space arm whose cuts are the root's own.
 * Floors on the x-space arms (ruled order item 3; U): u_B uniform on the hull, brute-forced
 * on the grid, and the Monte Carlo errors on fixed draws on a local SparkContext; that last law needs EBSelect, so the
 * overlay set is EBSelect's run set (README) with XSelectionSpec.
 */
package l1mde.refined

import org.apache.spark.{ SparkConf, SparkContext }
import org.scalatest.FunSuite
import scala.collection.mutable
import scala.util.Random

class XSelectionSpec extends FunSuite {

  private val Root = ExactRootBox.fromHull(Array(0.0, 0.0), Array(0.75, 0.75)) // [0, 1)^2: vol(R) = 1
  // D = 4 keeps the brute force's exact sums small: each pulled-back y-edge T_j^-1(k / 2^D) brings its own denominator,
  // and at D = 6 (63 of them per axis) the summed volumes' denominators ran to thousands of bits (t1-spec-2, an hour)
  private val D = 4
  private val Cap = 12L

  /** A point of the training law in [0.1, 0.85)^2: a horizontal strip, a vertical strip and a uniform background. */
  private def law(r: Random): Array[Double] = {
    val p = r.nextInt(3) match {
      case 0 => Array(r.nextDouble(), 0.3 + 0.03 * r.nextDouble())
      case 1 => Array(0.6 + 0.03 * r.nextDouble(), r.nextDouble())
      case _ => Array(r.nextDouble(), r.nextDouble())
    }
    p.map(v => 0.1 + 0.75 * v)
  }

  final case class Inst(train: Array[Array[Double]], valid: Array[Array[Double]], box: XBox,
                        arms: Vector[UnionSearch.Arm], xg: Map[Int, XSelection.XVol])

  private def walk(labels: Seq[BigInt]): Vector[(BigInt, Long)] =
    MergeWalk.walk(labels.groupBy(identity).map { case (l, v) => (l, v.length.toLong) }.toVector.sortBy(_._1).iterator, Cap, 0)
      .outputs

  /** EBSelect's t1=levels map of each axis. */
  private def mapsOf(train: Array[Array[Double]]): AxisMaps = {
    val n = train.length.toLong
    val lv = AxisMap.levels(n, Cap)
    new AxisMaps(Array.tabulate(2) { j =>
      val col = train.map(_(j)).sorted
      AxisMap.fromLevels(lv.map(p => col((AxisMap.rankAt(p, n) - 1).toInt)), lv)
    })
  }

  /** t0 and the tier-0 rules (g, z2) on the root; with t1, the levels map's tier-1 estimate and its rules on the cube,
    * cut by the training hull (their validation counts: the points inside the hull). */
  private def instance(seed: Int, rules0: Seq[(Int, Long)], t1: Boolean, rules1: Seq[(Int, Long)], t0m: Boolean = false,
                       t0h: Boolean = false, hole: Boolean = false): Inst = {
    val r = new Random(seed)
    // hole: no training point in [0.5, 1)^2, a depth-2 cell of the root whose sibling [0.5, 1) x [0, 0.5) holds points to
    // split, so t0h's s* keeps it as an EMPTY leaf of positive volume inside B (the floors' spec case: u_B's height there).
    // s*'s raised leaves absorb an empty cell whose sibling is a leaf: a hole at [0.5, 0.75)^2 was absorbed (xfloor-spec-2)
    def inHole(p: Array[Double]): Boolean = p.forall(_ >= 0.5)
    val train = if (!hole) Array.fill(300)(law(r)) else Iterator.continually(law(r)).filterNot(inHole).take(300).toArray
    // four validation points outside R (review): in phin only, in no cell
    val valid = Array.fill(160)(if (r.nextInt(6) == 0) Array(r.nextDouble(), r.nextDouble()) else law(r)) ++
      Array(Array(1.5, 0.5), Array(0.5, -0.25), Array(-2.0, 3.0), Array(1.0, 0.2))
    val box = XBox.hull(Array.tabulate(2)(j => train.map(_(j)).min), Array.tabulate(2)(j => train.map(_(j)).max))
    def counted(ls: Seq[BigInt]): Map[BigInt, Long] = ls.groupBy(identity).map { case (l, v) => (l, v.length.toLong) }
    def arm0(name: String, pav: Paving, g: Int, z2: Long): UnionSearch.Arm = {
      val lab = pav.labeller(D)
      val s = walk(train.flatMap(lab(_)))
      val loc = new Selection.LabelLocator(s.map(_._1))
      UnionSearch.Arm(name, pav, s, counted(valid.flatMap(lab(_)).map(loc.locate)), g, z2)
    }
    val idx0 = RuleTree.empty(Root).labeller(D)
    val tier0 = arm0("t0", Root, 0, -1L) +: rules0.toVector.map { case (g, z2) =>
      arm0(s"t0r${g}z$z2", AxisRule.fitLocal(train.flatMap(x => idx0.indices(x)).toSeq, Root, Cap, D, g, z2), g, z2)
    }
    val tier1 = if (!t1) Vector.empty[(UnionSearch.Arm, XSelection.XVol)] else {
      val maps = mapsOf(train)
      val idxY = new AxisMaps(maps.maps, RuleTree.empty(maps.cube)).labeller(D)
      def arm1(name: String, m: AxisMaps, g: Int, z2: Long): (UnionSearch.Arm, XSelection.XVol) = {
        val lab = m.labeller(D)
        val s = walk(train.map(lab(_)))
        val loc = new Selection.LabelLocator(s.map(_._1))
        (UnionSearch.Arm(name, m.paving, s, counted(valid.filter(box.contains).map(x => loc.locate(lab(x)))), g, z2),
          new XSelection.XVol(m, box))
      }
      (arm1("t1", maps, 0, -1L) +: rules1.toVector.map { case (g, z2) =>
        val rule = AxisRule.fitLocal(train.map(x => idxY.indices(x)).toSeq, maps.cube, Cap, D, g, z2)
        arm1(s"t1r${g}z$z2", new AxisMaps(maps.maps, rule), g, z2)
      }) ++ (if (!t0m) Vector.empty else {
        // T0 alone on axis 0, t1's map on axis 1 (review): different maps from t1's; T_0(B) is near
        // [0.545, 0.73), so the root's child y_0 < 1/2 is an empty leaf of zero x-volume (T0 on BOTH axes put every point
        // in one depth-D cell, so s* was the root alone: Lem-MergeNoG (iii), t1-spec-5)
        Vector(arm1("t1z", new AxisMaps(Array(AxisMap.t0Map, maps.maps(1))), 0, -1L))
      })
    }
    // t0h: t0's s* on the root, an x-space arm cut by the hull (its validation counts: the points inside the hull)
    val armH = if (!t0h) Vector.empty[(UnionSearch.Arm, XSelection.XVol)] else {
      val lab = Root.labeller(D)
      val s = walk(train.flatMap(lab(_)))
      val loc = new Selection.LabelLocator(s.map(_._1))
      Vector((UnionSearch.Arm("t0h", Root, s, counted(valid.filter(box.contains).flatMap(lab(_)).map(loc.locate)), 0, -1L),
        new XSelection.XVol(new XSelection.RootGeom(Root), box)))
    }
    val xs = tier1 ++ armH
    Inst(train, valid, box, tier0 ++ xs.map(_._1), xs.indices.map(i => (tier0.length + i) -> xs(i)._2).toMap)
  }

  // ---- the brute force on the product grid ----

  /** An x-space arm's coordinate along axis j at x: T_j(x) for a tier-1 arm, x itself for t0h (RootGeom). */
  private def yOf(in: Inst, a: Int, j: Int, x: Rational): Rational = in.xg.get(a).map(_.geom) match {
    case Some(m: XSelection.MapGeom) => m.maps.maps(j).at(x)
    case _ => x
  }

  /** Per axis every boundary coordinate in [0, 1]: the dyadic edges at depth D (t0h's among them), each tier-1 map's
    * pull-backs of the y-edges at depth D, the hull's ends. */
  private def coords(in: Inst): Array[Vector[Rational]] = Array.tabulate(2) { j =>
    val dy = (0 to (1 << D)).map(k => Rational.dyadic(BigInt(k), D))
    val pulled = in.xg.values.toSeq.flatMap(_.geom match {
      case m: XSelection.MapGeom => (1 until (1 << D)).map(k => m.maps.maps(j).inverse(Rational.dyadic(BigInt(k), D)).get)
      case _ => Nil
    })
    (dy ++ pulled ++ Seq(in.box.lo(j), in.box.hi(j))).filter(c => c.signum >= 0 && c <= Rational.One).distinct.sorted.toVector
  }

  /** The grid's cells, row by row: each cell's tuple of completion leaf indices (-1 outside a tier-1 arm's box) and its
    * volume. A cell's leaf: the index of its lower corner (of T of it, for tier 1) at the labeller's bits, then the
    * completion leaf that is an ancestor of that label. */
  private def grid(in: Inst, cs: Array[Vector[Rational]]): Vector[(List[Int], Rational)] = {
    val labs = in.arms.map(_.pav.labeller(D))
    (for (i0 <- 0 until cs(0).length - 1; i1 <- 0 until cs(1).length - 1) yield {
      val lo = Array(cs(0)(i0), cs(1)(i1))
      val hi = Array(cs(0)(i0 + 1), cs(1)(i1 + 1))
      val t = in.arms.indices.map { a =>
        val inside = !in.xg.contains(a) || (0 until 2).forall(j => lo(j) >= in.box.lo(j) && hi(j) <= in.box.hi(j))
        if (!inside) -1
        else {
          val idx = Array.tabulate(2)(j => yOf(in, a, j, lo(j)).floorScaled(labs(a).indexBits(j)))
          val v = labs(a).labelOfIndices(idx)
          val i = in.arms(a).comp.indexWhere(c => (v >> (D - (c.bitLength - 1))) == c)
          assert(i >= 0, "a grid cell in no completion leaf")
          i
        }
      }.toList
      (t, (hi(0) - lo(0)) * (hi(1) - lo(1)))
    }).toVector
  }

  private def cellOf(cs: Vector[Rational], x: Double): Int = {
    val q = Rational.of(x)
    var lo = 0
    var hi = cs.length - 1
    while (hi - lo > 1) { val m = (lo + hi) >>> 1; if (cs(m) <= q) lo = m else hi = m }
    lo
  }

  private def insideR(y: Array[Double]): Boolean = y.forall(c => c >= 0.0 && c < 1.0)

  /** The validation counts per tuple, each point of R located in the grid. */
  private def gridKappa(in: Inst, cs: Array[Vector[Rational]], g: Vector[(List[Int], Rational)]): Map[List[Int], Long] =
    in.valid.filter(insideR).map(y => g(cellOf(cs(0), y(0)) * (cs(1).length - 1) + cellOf(cs(1), y(1)))._1)
      .groupBy(identity).map { case (t, v) => (t, v.length.toLong) }

  /** s = n' vol(R) f of a state on each tuple, from Backtrack.stateLeaves: key / q on a tier-0 arm ((q - p) c 2^|L| + p n'),
    * c / V_L on a tier-1 arm (V_L the grid volume of its leaf inside the box), floored ((q - p) / q) c / V_L + (p / q) n' / V_B
    * (u_B, V_B the grid volume of the box, so an empty leaf of the box gets (p / q) n' / V_B), 0 on its background. */
  private def sOf(in: Inst, arm: Int, path: Backtrack.Path[BigInt], t: Int, floor: Selection.Floor, qExp: Int,
                  vol: Map[List[Int], Rational], vL: mutable.HashMap[(Int, BigInt), Rational]): Map[List[Int], Rational] = {
    val a = in.arms(arm)
    val st = Backtrack.stateLeaves(a.stored, path, t)
    val internal = Backtrack.internalNodes(st.toSeq)
    val q = BigInt(1) << qExp
    val p = BigInt(floor.p) << (qExp - floor.exp)
    val nPrime = in.train.length.toLong
    lazy val vB = vol.collect { case (u, v) if u(arm) >= 0 => v }.foldLeft(Rational.Zero)(_ + _)
    def leafOf(x: BigInt): BigInt = {
      val dx = x.bitLength - 1
      var i = 0
      while (internal.contains(x >> (dx - i))) i += 1
      x >> (dx - i)
    }
    vol.keys.map { tu =>
      val j = tu(arm)
      tu -> (if (j < 0) Rational.Zero else {
        val l = leafOf(a.comp(j))
        val c = st.getOrElse(l, 0L)
        if (!in.xg.contains(arm)) Rational.of(((q - p) * c << (l.bitLength - 1)) + p * nPrime, q)
        else {
          val base = if (c == 0L) Rational.Zero else Rational.of(c) / vL.getOrElseUpdate((arm, l), vol.collect {
            case (u, v) if u(arm) >= 0 && { val x = a.comp(u(arm)); (x >> (x.bitLength - l.bitLength)) == l } => v
          }.foldLeft(Rational.Zero)(_ + _))
          if (p == 0) base else Rational.of(q - p, q) * base + Rational.of(p * nPrime, q) / vB
        }
      })
    }.toMap
  }

  /** The brute force's float tolerance: each float Delta below sums a few thousand terms each rounded once from its exact
    * value, so it is within about 1e-12 of the exact Delta, far below Tol. */
  private val Tol = 1e-9

  /** Delta of every candidate over all ordered pairs on the grid's tuples (vol(R) = 1), the sets {s_a > s_b} decided
    * exactly: every Delta in floating point from the exact terms, then exactly for the candidates within Tol of the least
    * float Delta, each over its pairs within Tol of its float maximum (None for the other candidates). */
  private def bruteDeltas(s: IndexedSeq[Map[List[Int], Rational]], vol: Map[List[Int], Rational], kap: Map[List[Int], Long],
                          nPrime: Long, phin: Long): (Array[Option[Rational]], Array[Double]) = {
    val ts = vol.keys.toArray
    val u = s.length
    val m = s.map(st => ts.map(t => st(t) * vol(t)))
    val md = m.map(_.map(_.toDouble))
    val k = ts.map(kap.getOrElse(_, 0L))
    val fl = Array.fill(u)(0.0)
    val pairs = Array.fill(u)(List.empty[(Int, Int, Double)])
    val sets = mutable.HashMap.empty[(Int, Int), Array[Int]]
    for (a <- 0 until u; b <- 0 until u if a != b) {
      val in = ts.indices.filter(o => s(a)(ts(o)) > s(b)(ts(o))).toArray
      sets((a, b)) = in
      val nu = in.map(k(_)).sum.toDouble / phin
      for (t <- 0 until u) {
        var acc = 0.0
        for (o <- in) acc += md(t)(o)
        val v = math.abs(acc / nPrime - nu)
        pairs(t) = (a, b, v) :: pairs(t)
        if (v > fl(t)) fl(t) = v
      }
    }
    val fmin = fl.min
    val ex = Array.tabulate(u) { t =>
      if (fl(t) > fmin + Tol) None
      else Some(pairs(t).filter(_._3 >= fl(t) - Tol).map { case (a, b, _) =>
        val in = sets((a, b))
        val v = in.foldLeft(Rational.Zero)((acc, o) => acc + m(t)(o)) / Rational.of(nPrime) -
          Rational.of(BigInt(in.map(k(_)).sum), BigInt(phin))
        if (v.signum < 0) Rational.Zero - v else v
      }.foldLeft(Rational.Zero)((x, y) => if (y > x) y else x))
    }
    (ex, fl)
  }

  /** The grid's volumes and counts on arm a's completion leaves inside its box, keyed by tuples whose other coordinates
    * are 0 (a tier-1 state is 0 outside the box, so those cells never enter its sets or masses). */
  private def project(a: Int, n: Int, vol: Map[List[Int], Rational],
                      kap: Map[List[Int], Long]): (Map[List[Int], Rational], Map[List[Int], Long]) = {
    def key(j: Int): List[Int] = List.fill(n)(0).updated(a, j)
    (vol.toSeq.filter(_._1(a) >= 0).groupBy(p => key(p._1(a))).map { case (k, v) => k -> v.map(_._2).foldLeft(Rational.Zero)(_ + _) },
      kap.toSeq.filter(_._1(a) >= 0).groupBy(p => key(p._1(a))).map { case (k, v) => k -> v.map(_._2).sum })
  }

  private def byTuple(g: Vector[(List[Int], Rational)]): Map[List[Int], Rational] =
    g.groupBy(_._1).map { case (t, v) => t -> v.map(_._2).foldLeft(Rational.Zero)(_ + _) }

  /** The least exact Delta among the candidates that have one; ties to the first. */
  private def argMin(d: Array[Option[Rational]]): Int = {
    val ix = d.indices.filter(d(_).isDefined)
    ix.foldLeft(ix.head)((m, i) => if (d(i).get < d(m).get) i else m)
  }

  // ---- the laws ----

  test("the arcs: at equal halves Backtrack's, a merge of two empty cells 0, and a chain's 2 c (1 - V0 / Vm)") {
    val half = Rational.Half
    for ((a, b) <- Seq((0L, 0L), (3L, 0L), (0L, 5L), (4L, 9L)))
      assert(XSelection.mergeArc(a, b, half, half) == Rational.of(math.abs(a - b)), s"a $a, b $b")
    assert(XSelection.mergeArc(0L, 0L, Rational.Zero, Rational.Zero) == Rational.Zero)
    assert(XSelection.mergeArc(7L, 0L, Rational.of(1L), Rational.Zero) == Rational.Zero, "an empty cell of no volume")
    for (m <- 1 to 5)
      assert(XSelection.chainArc(6L, Rational.dyadic(BigInt(1), m), Rational.One) ==
        Rational.of(12L) * (Rational.One - Rational.dyadic(BigInt(1), m)), s"m $m")
    assert(XSelection.chainArc(6L, Rational.Zero, Rational.Zero) == Rational.Zero)
  }

  test("tier 1's volumes and x-arcs are the grid's: each step's arc is the L1 distance of the two states, exactly") {
    for (seed <- 1 to 2) {
      val in = instance(seed, Nil, t1 = true, Seq((10, 9L)))
      val cs = coords(in)
      val vol = byTuple(grid(in, cs))
      val vL = mutable.HashMap.empty[(Int, BigInt), Rational]
      for ((a, xv) <- in.xg) {
        val arm = in.arms(a)
        val vj = vol.toSeq.filter(_._1(a) >= 0).groupBy(_._1(a)).map { case (j, v) => j -> v.map(_._2).foldLeft(Rational.Zero)(_ + _) }
        for (j <- arm.comp.indices) assert(xv(arm.comp(j)) == vj.getOrElse(j, Rational.Zero), s"seed $seed, ${arm.name}: V of leaf $j")
        val (volA, _) = project(a, in.arms.length, vol, Map.empty)
        for (rule <- Seq(Backtrack.LeastCount, Backtrack.LeastDifference); atomic <- Seq(false, true)) {
          val path = Backtrack.steps(arm.stored, rule, atomic)
          val arcs = XSelection.xArcs(path, xv(_))
          val states = (0 to path.steps.length).map(t => sOf(in, a, path, t, Selection.Floor.Zero, 0, volA, vL))
          for (t <- 0 until path.steps.length) {
            val l1 = volA.foldLeft(Rational.Zero) { case (acc, (tu, v)) =>
              val dlt = states(t)(tu) - states(t + 1)(tu)
              acc + (if (dlt.signum < 0) Rational.Zero - dlt else dlt) * v
            }
            assert(arcs(t + 1) - arcs(t) == l1, s"seed $seed, ${arm.name}, $rule, atomic $atomic: step $t")
          }
        }
      }
    }
  }

  test("tier 1 alone: XSelection.search's theta_hat and exact Delta are a brute-force MDE over its U") {
    for (seed <- 1 to 2) {
      val in = instance(seed, Nil, t1 = true, Seq((10, 9L)))
      val cs = coords(in)
      val g = grid(in, cs)
      val vol = byTuple(g)
      val kap = gridKappa(in, cs, g)
      val vL = mutable.HashMap.empty[(Int, BigInt), Rational]
      val (nPrime, phin) = (in.train.length.toLong, in.valid.length.toLong)
      for ((a, xv) <- in.xg; rule <- Seq(Backtrack.LeastCount, Backtrack.LeastDifference); atomic <- Seq(false, true)) {
        val arm = in.arms(a)
        val dbar = Selection.dbarFor(Backtrack.steps(arm.stored, rule, atomic).steps.length + 1, phin)
        val xs = XSelection.search(arm.stored, arm.kappa, xv, nPrime, phin, rule, 4, 0.1, 0.001, dbar, atomic)
        val res = xs.res
        val u = res.u
        val (volA, kapA) = project(a, in.arms.length, vol, kap)
        val (bex, bfl) = bruteDeltas(u.map(t => sOf(in, a, res.path, t, Selection.Floor.Zero, 0, volA, vL)), volA, kapA, nPrime, phin)
        val tag = s"seed $seed, ${arm.name}, $rule, atomic $atomic"
        assert(res.thetaHat == u(argMin(bex)), s"$tag: theta_hat")
        for ((t, num) <- res.finalExact) assert(bex(u.indexOf(t)).contains(Rational.of(num, res.denom)), s"$tag: exact Delta of $t")
        for ((t, f) <- res.finalFloat) assert(math.abs(f - bfl(u.indexOf(t))) <= Tol, s"$tag: float Delta of $t")
        assert(res.dbar == dbar && xs.arcs.length == res.path.steps.length + 1)
      }
    }
  }

  /** The union over the instance's arms with the given specs: (searchPaths' results, the overlay, its counts, the
    * candidates, qExp, the decision). */
  private def unionOf(in: Inst, specs: Vector[UnionSearch.PathSpec], k: Int) = {
    val (nPrime, phin) = (in.train.length.toLong, in.valid.length.toLong)
    val (_, _, res) = XSelection.searchPaths(in.arms, in.xg, specs, nPrime, phin, D, k, 0.1, 0.001, fast = false)
    val ov = XSelection.overlay(Root, in.arms, in.xg, 1000000)
    val loc = XSelection.locate(in.arms, in.xg, D)
    val kapO = XSelection.countsOn(ov, in.valid.flatMap(loc.tuple).groupBy(identity).map { case (t, v) => (t, v.length.toLong) }.toSeq)
    val (cands, qExp) = UnionSearch.candidates(in.arms, specs, res, nPrime)
    val sc = XSelection.scoring(Root, in.arms, in.xg, ov, kapO, phin, nPrime, qExp, cands,
      UnionSearch.PathSums.of(in.arms, specs, res, nPrime))
    val (mx, near) = sc.scan(0L, cands.length.toLong * cands.length, sc.epsB)
    val dec = XSelection.decide(sc, mx, near)
    assert(XSelection.selectLocal(sc, 1) == dec && XSelection.selectLocal(sc, 4) == dec,
      "select's two passes give decide's decision")
    (res, ov, kapO, cands, qExp, dec)
  }

  test("tier 1 through the union alone is XSelection.search's own MDE (the tier-0 arm only refines the overlay)") {
    for (seed <- 1 to 2; atomic <- Seq(true, false)) {
      val in = instance(seed, Nil, t1 = true, Nil)
      val specs = Vector(UnionSearch.PathSpec(1, Backtrack.LeastCount, atomic, Selection.Floor.Zero))
      val (res, _, _, cands, _, dec) = unionOf(in, specs, 5)
      val arm = in.arms(1)
      val own = XSelection.search(arm.stored, arm.kappa, in.xg(1), in.train.length, in.valid.length, Backtrack.LeastCount, 5,
        0.1, 0.001, res(0).dbar, atomic).res
      assert(res(0).u == own.u && res(0).thetaHat == own.thetaHat, s"seed $seed: searchPaths runs XSelection.search")
      assert(cands(dec.thetaHat).t == own.thetaHat, s"seed $seed, atomic $atomic: theta_hat")
      val num = own.finalExact.find(_._1 == own.thetaHat).get._2
      assert(Rational.of(dec.exact(dec.thetaHat), dec.denom) == Rational.of(num, own.denom), "the same exact Delta")
    }
  }

  test("the mixed union: the overlay over R with the background, its counts, theta_hat and every exact Delta, by brute force") {
    for (seed <- 1 to 2) {
      val in = instance(seed, Seq((4, 9L)), t1 = true, Seq((10, 9L)), t0m = true)
      val cs = coords(in)
      val g = grid(in, cs)
      val vol = byTuple(g)
      val kap = gridKappa(in, cs, g)
      val t1z = in.arms.indexWhere(_.name == "t1z")
      assert(in.arms(t1z).comp.exists(l => in.xg(t1z)(l).signum == 0), "a zero-volume leaf")
      val specs = (for (a <- in.arms.indices;
                        fl <- if (in.xg.contains(a)) Seq(Selection.Floor.Zero) else Seq(Selection.Floor.Zero, Selection.Floor.pow2(3)))
        yield UnionSearch.PathSpec(a, Backtrack.LeastCount, atomic = true, fl)).toVector
      val (res, ov, kapO, cands, qExp, dec) = unionOf(in, specs, 3)
      // the overlay: the nonempty intersections of one leaf per arm, the background included, with their volumes
      assert(ov.cellOf.keySet == vol.keySet, s"seed $seed: the cells")
      for ((t, v) <- vol) assert(ov.vol(ov.cellOf(t)) == v, s"seed $seed: the volume of $t")
      assert(ov.vol.foldLeft(Rational.Zero)(_ + _) == Rational.One, "the cells tile R")
      val bg = vol.keys.filter(_.exists(_ < 0))
      assert(bg.nonEmpty && bg.exists(t => kap.getOrElse(t, 0L) > 0L), s"seed $seed: validation points beyond the hull")
      for ((t, c) <- kap) assert(kapO(ov.cellOf(t)) == c, s"seed $seed: the counts of $t")
      assert(kapO.sum == in.valid.count(insideR) && kapO.sum < in.valid.length, "the points of R in cells, the others in none")
      // the decision against the brute force over U, cross-tier pairs included
      val vL = mutable.HashMap.empty[(Int, BigInt), Rational]
      val s = cands.toIndexedSeq.map(c => sOf(in, c.arm, res(c.path).path, c.t, specs(c.path).floor, qExp, vol, vL))
      val (bex, bfl) = bruteDeltas(s, vol, kap, in.train.length, in.valid.length)
      assert(dec.thetaHat == argMin(bex), s"seed $seed: theta_hat")
      for (i <- dec.cand) assert(bex(i).contains(Rational.of(dec.exact(i), dec.denom)), s"seed $seed: exact Delta of $i")
      for (i <- cands.indices) assert(math.abs(dec.floatMax(i) - bfl(i)) <= Tol, s"seed $seed: float Delta of $i")
      assert(cands.exists(c => in.xg.contains(c.arm)) && cands.exists(c => !in.xg.contains(c.arm)), "both tiers are candidates")
    }
  }

  test("the overlay's empirical histogram as a candidate (A1): in the mixed union with t0h, counted in N, by brute force") {
    for (seed <- 1 to 2) {
      val in = instance(seed, Seq((4, 9L)), t1 = true, Seq((10, 9L)), t0h = true)
      val (nPrime, phin) = (in.train.length.toLong, in.valid.length.toLong)
      val cs = coords(in)
      val g = grid(in, cs)
      val vol = byTuple(g)
      val kap = gridKappa(in, cs, g)
      val specs = in.arms.indices.map(a => UnionSearch.PathSpec(a, Backtrack.LeastCount, atomic = true, Selection.Floor.Zero)).toVector
      val (n, dbar, res) = XSelection.searchPaths(in.arms, in.xg, specs, nPrime, phin, D, 3, 0.1, 0.001, fast = false, extra = 1L)
      assert(n == specs.map(s => Backtrack.steps(in.arms(s.arm).stored, s.rule, s.atomic).steps.length + 1L).sum + 1L &&
        dbar == Selection.dbarFor(n.toInt, phin), "the overlay candidate is counted in N")
      val ov = XSelection.overlay(Root, in.arms, in.xg, 1000000)
      val loc = XSelection.locate(in.arms, in.xg, D)
      def countsOf(pts: Array[Array[Double]]): Array[Long] =
        XSelection.countsOn(ov, pts.flatMap(loc.tuple).groupBy(identity).map { case (t, v) => (t, v.length.toLong) }.toSeq)
      val trO = countsOf(in.train)
      assert(trO.sum == nPrime, "every training point in an overlay cell")
      val (cands, qExp) = UnionSearch.candidates(in.arms, specs, res, nPrime)
      val all = cands :+ XSelection.overlayCand(ov, trO, nPrime)
      val sc = XSelection.scoring(Root, in.arms, in.xg, ov, countsOf(in.valid), phin, nPrime, qExp, all,
        UnionSearch.PathSums.of(in.arms, specs, res, nPrime))
      val (mx, near) = sc.scan(0L, all.length.toLong * all.length, sc.epsB)
      val dec = XSelection.decide(sc, mx, near)
      assert(XSelection.selectLocal(sc, 1) == dec && XSelection.selectLocal(sc, 4) == dec, s"seed $seed: the two passes")
      // the candidate on the grid's tuples (the overlay's cells, vol(R) = 1): s = c(o) / vol(o), so its mass on a cell is
      // the cell's training count over n'
      val ovI = all.length - 1
      val sOv: Map[List[Int], Rational] = vol.map { case (t, v) =>
        val c = trO(ov.cellOf(t)); t -> (if (c == 0L) Rational.Zero else Rational.of(c) / v) }
      for (t <- vol.keys) assert(sc.sEx(ovI, ov.cellOf(t)) == sOv(t), s"seed $seed: the overlay candidate on $t")
      val vL = mutable.HashMap.empty[(Int, BigInt), Rational]
      val s = cands.toIndexedSeq.map(c => sOf(in, c.arm, res(c.path).path, c.t, specs(c.path).floor, qExp, vol, vL)) :+ sOv
      val (bex, bfl) = bruteDeltas(s, vol, kap, nPrime, phin)
      assert(dec.thetaHat == argMin(bex), s"seed $seed: theta_hat")
      for (i <- dec.cand) assert(bex(i).contains(Rational.of(dec.exact(i), dec.denom)), s"seed $seed: exact Delta of $i")
      for (i <- all.indices) assert(math.abs(dec.floatMax(i) - bfl(i)) <= Tol, s"seed $seed: float Delta of $i")
      // the overlay candidate's exact Delta over every pair, against the brute force's float (and exact, when it has one)
      val exOv = (for (a <- all.indices; b <- all.indices if a != b) yield sc.exactValue(ovI, a, b)).max
      assert(math.abs(exOv.toDouble - bfl(ovI)) <= Tol, s"seed $seed: the overlay candidate's exact Delta")
      bex(ovI).foreach(b => assert(exOv == b, s"seed $seed: the overlay candidate's exact Delta, exactly"))
    }
  }

  test("with tier-0 arms only, XSelection's union selects as UnionSearch's") {
    for (seed <- 1 to 3) {
      val in = instance(seed, Seq((1, 9L), (8, 0L)), t1 = false, Nil)
      val (nPrime, phin) = (in.train.length.toLong, in.valid.length.toLong)
      val specs = (for (a <- in.arms.indices; fl <- Seq(Selection.Floor.Zero, Selection.Floor.pow2(2)))
        yield UnionSearch.PathSpec(a, Backtrack.LeastCount, atomic = true, fl)).toVector
      val (res, _, _, cands, qExp, dec) = unionOf(in, specs, 4)
      val ovU = UnionSearch.overlay(Root, in.arms, 1000000)
      val (l, c, i) = (in.arms.map(_.pav.labeller(D)).toArray, in.arms.map(a => new Selection.LabelLocator(a.stored.map(_._1))).toArray,
        in.arms.map(_.compIndex).toArray)
      val kapU = UnionSearch.countsOn(ovU, in.valid.flatMap(y => UnionSearch.tupleOf(l, c, i, y)).groupBy(identity)
        .map { case (t, v) => (t, v.length.toLong) }.toSeq)
      val scU = new UnionSearch.Scoring(ovU, kapU, phin, nPrime, qExp, cands, in.arms.map(_.comp.length).toArray,
        UnionSearch.PathSums.of(in.arms, specs, res, nPrime))
      val (mx, near) = scU.scan(0L, cands.length.toLong * cands.length, scU.epsB)
      val decU = UnionSearch.decide(scU, mx, near)
      assert(UnionSearch.selectLocal(scU, 3) == decU, s"seed $seed: UnionSearch's two passes")
      assert(dec.thetaHat == decU.thetaHat, s"seed $seed: theta_hat")
      assert(Rational.of(dec.exact(dec.thetaHat), dec.denom) == Rational.of(decU.exact(decU.thetaHat), decU.denom), "its exact Delta")
      for (t <- cands.indices) assert(math.abs(dec.floatMax(t) - decU.floatMax(t)) <= dec.epsB + decU.epsB, s"seed $seed: float $t")
    }
  }

  test("t0h (RootGeom): its volumes, its own search, and the union of t0, t0r, t1 and t0h, by brute force") {
    for (seed <- 1 to 2) {
      val in = instance(seed, Seq((4, 9L)), t1 = true, Nil, t0h = true)
      val h = in.arms.indexWhere(_.name == "t0h")
      val arm = in.arms(h)
      assert(arm.stored == in.arms(0).stored && arm.pav == Root, s"seed $seed: t0h is t0's s* on the root")
      val cs = coords(in)
      val g = grid(in, cs)
      val vol = byTuple(g)
      val kap = gridKappa(in, cs, g)
      val xv = in.xg(h)
      // V_L of every completion leaf: the grid's volume of the leaf inside the hull; some leaf is cut by it
      val vj = vol.toSeq.filter(_._1(h) >= 0).groupBy(_._1(h)).map { case (j, v) => j -> v.map(_._2).foldLeft(Rational.Zero)(_ + _) }
      for (j <- arm.comp.indices) assert(xv(arm.comp(j)) == vj.getOrElse(j, Rational.Zero), s"seed $seed: V of leaf $j")
      assert(arm.comp.exists(l => xv(l) < Root.subBox(l).box.sideExp.foldLeft(Rational.One)((v, e) => v * Rational.dyadic(BigInt(1), -e))),
        s"seed $seed: a leaf cut by the hull")
      // its own search: a brute-force MDE over its U
      val (nPrime, phin) = (in.train.length.toLong, in.valid.length.toLong)
      val vL = mutable.HashMap.empty[(Int, BigInt), Rational]
      val (volA, kapA) = project(h, in.arms.length, vol, kap)
      for (rule <- Seq(Backtrack.LeastCount, Backtrack.LeastDifference); atomic <- Seq(false, true)) {
        val dbar = Selection.dbarFor(Backtrack.steps(arm.stored, rule, atomic).steps.length + 1, phin)
        val res = XSelection.search(arm.stored, arm.kappa, xv, nPrime, phin, rule, 4, 0.1, 0.001, dbar, atomic).res
        val (bex, bfl) = bruteDeltas(res.u.map(t => sOf(in, h, res.path, t, Selection.Floor.Zero, 0, volA, vL)), volA, kapA, nPrime, phin)
        val tag = s"seed $seed, t0h, $rule, atomic $atomic"
        assert(res.thetaHat == res.u(argMin(bex)), s"$tag: theta_hat")
        for ((t, num) <- res.finalExact) assert(bex(res.u.indexOf(t)).contains(Rational.of(num, res.denom)), s"$tag: exact Delta of $t")
        for ((t, f) <- res.finalFloat) assert(math.abs(f - bfl(res.u.indexOf(t))) <= Tol, s"$tag: float Delta of $t")
      }
      // the union with t0h: the overlay with the background, its counts, theta_hat and every exact Delta
      val specs = (for (a <- in.arms.indices;
                        fl <- if (in.xg.contains(a)) Seq(Selection.Floor.Zero) else Seq(Selection.Floor.Zero, Selection.Floor.pow2(3)))
        yield UnionSearch.PathSpec(a, Backtrack.LeastCount, atomic = true, fl)).toVector
      val (res, ov, kapO, cands, qExp, dec) = unionOf(in, specs, 3)
      assert(ov.cellOf.keySet == vol.keySet, s"seed $seed: the cells")
      for ((t, v) <- vol) assert(ov.vol(ov.cellOf(t)) == v, s"seed $seed: the volume of $t")
      for ((t, c) <- kap) assert(kapO(ov.cellOf(t)) == c, s"seed $seed: the counts of $t")
      val s = cands.toIndexedSeq.map(c => sOf(in, c.arm, res(c.path).path, c.t, specs(c.path).floor, qExp, vol, vL))
      val (bex, bfl) = bruteDeltas(s, vol, kap, nPrime, phin)
      assert(dec.thetaHat == argMin(bex), s"seed $seed: theta_hat")
      for (i <- dec.cand) assert(bex(i).contains(Rational.of(dec.exact(i), dec.denom)), s"seed $seed: exact Delta of $i")
      for (i <- cands.indices) assert(math.abs(dec.floatMax(i) - bfl(i)) <= Tol, s"seed $seed: float Delta of $i")
      assert(cands.exists(_.arm == h), s"seed $seed: t0h's states are candidates")
      assert(cands.exists(c => c.arm == h && c.t == 0), s"seed $seed: t0h-s* (state 0) is scored")
    }
  }

  // ---- floors on the x-space arms (ruled order item 3): u_B, uniform on the box (U) ----

  test("x-space floors: a floored path alone is a brute-force MDE over its U, its arcs 1 - e times the unfloored path's") {
    val fl = Selection.Floor.pow2(2)
    for (seed <- 1 to 2) {
      val in = instance(seed, Nil, t1 = true, Seq((10, 9L)), t0h = true)
      val cs = coords(in)
      val g = grid(in, cs)
      val vol = byTuple(g)
      val kap = gridKappa(in, cs, g)
      val vL = mutable.HashMap.empty[(Int, BigInt), Rational]
      val (nPrime, phin) = (in.train.length.toLong, in.valid.length.toLong)
      for ((a, xv) <- in.xg; rule <- Seq(Backtrack.LeastCount, Backtrack.LeastDifference); atomic <- Seq(false, true)) {
        val arm = in.arms(a)
        val dbar = Selection.dbarFor(Backtrack.steps(arm.stored, rule, atomic).steps.length + 1, phin)
        val xs = XSelection.search(arm.stored, arm.kappa, xv, nPrime, phin, rule, 4, 0.1, 0.001, dbar, atomic, fl)
        val xs0 = XSelection.search(arm.stored, arm.kappa, xv, nPrime, phin, rule, 4, 0.1, 0.001, dbar, atomic)
        val res = xs.res
        val (volA, kapA) = project(a, in.arms.length, vol, kap)
        val (bex, bfl) = bruteDeltas(res.u.map(t => sOf(in, a, res.path, t, fl, fl.exp, volA, vL)), volA, kapA, nPrime, phin)
        val tag = s"seed $seed, ${arm.name}, $rule, atomic $atomic, e = 1/4"
        assert(xv(BigInt(1)) == in.box.volume, s"$tag: V_B is the root node's x-volume")
        assert(res.thetaHat == res.u(argMin(bex)), s"$tag: theta_hat")
        for ((t, num) <- res.finalExact) assert(bex(res.u.indexOf(t)).contains(Rational.of(num, res.denom)), s"$tag: exact Delta of $t")
        for ((t, f) <- res.finalFloat) assert(math.abs(f - bfl(res.u.indexOf(t))) <= Tol, s"$tag: float Delta of $t")
        assert(xs.arcs == xs0.arcs && math.abs(xs.totalArc(nPrime) - 0.75 * xs0.totalArc(nPrime)) <= 1e-12, s"$tag: the arcs")
      }
    }
  }

  test("x-space floors in the union, every arm floored (tier 0 on R, x-space on B): brute force; an empty leaf of B gets e n' / V_B") {
    var emptyInB = 0
    for (seed <- 1 to 2) {
      val in = instance(seed, Seq((4, 9L)), t1 = true, Seq((10, 9L)), t0h = true, hole = true)
      val cs = coords(in)
      val g = grid(in, cs)
      val vol = byTuple(g)
      val kap = gridKappa(in, cs, g)
      val (nPrime, phin) = (in.train.length.toLong, in.valid.length.toLong)
      val specs = (for (a <- in.arms.indices; fl <- Seq(Selection.Floor.Zero, Selection.Floor.pow2(3)))
        yield UnionSearch.PathSpec(a, Backtrack.LeastCount, atomic = true, fl)).toVector
      val (res, ov, kapO, cands, qExp, dec) = unionOf(in, specs, 3)
      val vL = mutable.HashMap.empty[(Int, BigInt), Rational]
      val s = cands.toIndexedSeq.map(c => sOf(in, c.arm, res(c.path).path, c.t, specs(c.path).floor, qExp, vol, vL))
      val (bex, bfl) = bruteDeltas(s, vol, kap, nPrime, phin)
      assert(dec.thetaHat == argMin(bex), s"seed $seed: theta_hat")
      for (i <- dec.cand) assert(bex(i).contains(Rational.of(dec.exact(i), dec.denom)), s"seed $seed: exact Delta of $i")
      for (i <- cands.indices) assert(math.abs(dec.floatMax(i) - bfl(i)) <= Tol, s"seed $seed: float Delta of $i")
      assert(cands.exists(c => in.xg.contains(c.arm) && c.p > 0L), s"seed $seed: floored x-space candidates")
      assert(vol.keys.exists(_.exists(_ < 0)) && kap.exists { case (t, c) => t.exists(_ < 0) && c > 0 }, s"seed $seed: validation points beyond the hull")
      // (a): the code's own height of a floored x-space candidate on an empty leaf of the box, vol(R) = 1
      val sc = XSelection.scoring(Root, in.arms, in.xg, ov, kapO, phin, nPrime, qExp, cands, UnionSearch.PathSums.of(in.arms, specs, res, nPrime))
      for (t <- cands.indices; c = cands(t) if in.xg.contains(c.arm) && c.p > 0L;
           j <- c.c.indices if c.c(j) == 0L && in.xg(c.arm)(in.arms(c.arm).comp(j)).signum > 0) {
        emptyInB += 1
        assert(sc.sEx(t, j) == Rational.of(BigInt(c.p) * nPrime, BigInt(1) << qExp) / in.box.volume, s"seed $seed: u_B's height")
      }
    }
    assert(emptyInB > 0, "a floored x-space candidate with an empty leaf inside B")
  }

  test("x-space floors in the Monte Carlo: xPathErrorsFloors and a floored hat's paired dT0 on fixed draws") {
    val sc = SparkContext.getOrCreate(new SparkConf().setMaster("local[2]").setAppName("XSelectionSpec"))
    try {
      val in = instance(1, Nil, t1 = true, Nil, t0h = true, hole = true)
      val f = EBTruths.truth("uniform:2")
      val nPrime = in.train.length.toLong
      val (mcSeed, draws, e) = (77L, 4000L, 0.25)
      var emptyAll = 0
      for ((a, xv) <- in.xg) {
        val arm = in.arms(a)
        val (geom, box) = (xv.geom, xv.box)
        val path = Backtrack.steps(arm.stored, Backtrack.LeastCount, true)
        val all = EBSelect.xPathErrorsFloors(sc, f, geom, box, D, arm.stored, path, nPrime, mcSeed, draws, 3, Array(0.0, e))
        val vB = xv(BigInt(1)).toDouble
        val mass = arm.stored.map(_._2).sum.toDouble / nPrime
        val lab = geom.labeller(D)
        // (b): one machine, (1 - e) f_t + e u_B inside B and 0 outside it, on the same draws
        for (t <- Seq(0, path.steps.length / 2)) {
          val st = Backtrack.stateLeaves(arm.stored, path, t)
          var acc = 0.0
          var (outside, emptyIn) = (0, 0)
          for (id <- 0L until draws) {
            val y = f.draw(new Rng(EBTruths.mix64(mcSeed ^ EBTruths.mix64(id))))
            val lh = if (!box.contains(y)) { outside += 1; Double.NegativeInfinity } else {
              val x = lab(y)
              st.collectFirst { case (v, c) if (x >> (D - (v.bitLength - 1))) == v => (1 - e) * c / (nPrime * xv(v).toDouble) }
                .map(h => math.log(h + e / vB)).getOrElse { emptyIn += 1; math.log(e / vB) }
            }
            acc += L1Evaluator.term(f.logDensity(y), lh, (1 - e) * mass + e)
          }
          assert(math.abs(all(1)._1(t) - acc / draws) <= 1e-9, s"${arm.name}, state $t: the floored error")
          if (t == 0) { assert(outside > 0, s"${arm.name}: draws outside B"); emptyAll += emptyIn }
        }
        // (c): the floored hat's paired dT0 is its floored error minus t0-s*'s, on the same draws
        val t = path.steps.length / 2
        val hat = new EBSelect.XStateHistogram(geom, box, Backtrack.stateLeaves(arm.stored, path, t), nPrime, e)
        val t0H = new EBSelect.StateHistogram(Root, in.arms(0).stored.toMap, nPrime, 0.0)
        val dT0 = EBSelect.pairedLogL1(sc, f, hat.logHeightAt _, hat.mass, t0H.logHeightAt _, t0H.mass, mcSeed, draws, 3)
        val base = EBSelect.monteCarloLogL1(sc, f, t0H.logHeightAt _, t0H.mass, mcSeed, draws, 3)
        assert(math.abs(dT0.mean - (all(1)._1(t) - base.mean)) <= 1e-9, "dT0 of a floored x-space hat")
        assert(hat.logHeightAt(Array(-1.0, -1.0)) == Double.NegativeInfinity, "0 outside B whatever e")
        assert(math.abs(hat.mass - ((1 - e) * mass + e)) <= 1e-15)
        assert(all(0)._1.sameElements(EBSelect.xPathErrors(sc, f, geom, box, D, arm.stored, path, nPrime, mcSeed, draws, 3)._1),
          s"${arm.name}: e = 0 is xPathErrors")
      }
      assert(emptyAll > 0, "draws in an empty leaf of B (t0h's hole)")
    } finally sc.stop()
  }
}
