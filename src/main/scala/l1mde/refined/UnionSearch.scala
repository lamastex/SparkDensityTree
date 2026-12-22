/*
 * SPDX-License-Identifier: Apache-2.0
 * Copyright 2026 The SparkDensityTree Authors
 *
 * UG, the selection over a union of paths (the book's Cor-UnionSearch, Cor-AdaptiveGuard
 * and Prop-ARPOverlay, sec-arp). Arms: pavings of ONE root box at one depth and count limit, each with its s* and kappa*:
 * t0 (rho_0, the RP: always in, apart from t0r at g = 1, which may cut any widest side) and t0r, a rule fitted on the
 * training points per (g, z2). Paths: per arm, rule, P or P_c and floor e (f_e = (1 - e) f + e u, u uniform on the root
 * box; ARP note sec. 3d). Each path is searched along its own arc with ONE Dbar from N, the total number of states of all
 * the paths, fixed before the validation points are read; theta_hat is the MDE over U, the union of the paths' scored
 * states, with the Yatracos class of U.
 *   overlay  the arms' completions as one partition, the nonempty intersections of one leaf per arm, by restriction
 *            (Prop-ARPOverlay (i), (ii)): an arm's tree is descended with a dyadic box, cut where the node's side along
 *            its axis is the box's. Each cell is a dyadic box of volume vol(R) 2^-h; every candidate is constant on it.
 *   scan     per ordered pair (a, b) of U, A = {f_a > f_b} is a union of overlay cells (keys compared exactly); per arm
 *            the fraction rho(y) = vol(A cap x_y) / vol(x_y) of every node (exact halvings up the tree) and one float mass
 *            per node, then int_A f_t for EVERY state of each path in one pass along its steps (PathSums), a floor from the
 *            same sum: |U|^2 (|O| (arms + 2) + 2 nodes + sum of path lengths + |U|) operations in floating point, the
 *            pairs spread over the executors (the first form, |U|^3 nc, skipped every n >= 1e4 of ebsel-union-d2).
 *   exact    (Cor-Transfer) every float pair value is within epsB of the exact one (Scoring.epsB; the node masses
 *            telescope along a path), so the exact minimiser lies among the states within 2 epsB of the float minimum,
 *            and the exact Delta of such a state is the largest exact value over its pairs within 2 epsB of its float
 *            maximum: both recomputed in BigInt.
 * Tier 1 is not an arm here: its cells are pulled-back boxes, not dyadic, and its selection waits on x-volumes (T1).
 *   A1       (the L1MDE monograph, Sec. 2, the union precision of Thm-Cellwise) the
 *            overlay's empirical histogram, training count over n' vol(o) on overlay cell o, as one more candidate with no
 *            arm and no path (overlayCand, arm -1), counted in N (searchPaths' extra); the scan adds its count in A.
 */
package l1mde.refined

import org.apache.spark.SparkContext
import org.apache.spark.rdd.RDD
import scala.collection.mutable

object UnionSearch {

  /** An arm: a paving of the common root box (guard 0 and z2 -1 for rho_0) with its s* and kappa*. */
  final case class Arm(name: String, pav: Paving, stored: Vector[(BigInt, Long)], kappa: Map[BigInt, Long],
                       guard: Int = 0, z2: Long = -1L) {
    lazy val comp: Vector[BigInt] = Selection.completionOf(stored)
    lazy val compIndex: Map[BigInt, Int] = comp.zipWithIndex.toMap
  }

  /** A path of the union: an arm's backtrack path under a rule, P or P_c, with a floor. */
  final case class PathSpec(arm: Int, rule: Backtrack.Rule, atomic: Boolean, floor: Selection.Floor) {
    def name(arms: IndexedSeq[Arm]): String =
      s"${arms(arm).name}:${rule.toString.take(6)}-${if (atomic) "Pc" else "P"}" +
        (if (floor.p > 0L) s":e=${floor.p}/2^${floor.exp}" else "")
  }

  // ---- the paths ----

  /** Every path's gap search under one Dbar from the total state count N (Cor-UnionSearch), before any validation point
    * is read but phin. Returns N, Dbar and the results in the order of specs. nDbar, when given, takes N's place in Dbar:
    * an upper bound on the number of distinct candidate functions among the N states (EBSelect's distinctN under
    * unionDedup; Prop-OneDelta's union bound over them needs no more), fixed from the training points. extra: candidates
    * beside the paths' states, counted in N (the overlay's empirical histogram: 1). */
  def searchPaths(arms: IndexedSeq[Arm], specs: IndexedSeq[PathSpec], nPrime: Long, phin: Long, depth: Int, k: Int,
                  xi: Double, eps0: Double, fast: Boolean, nDbar: Option[Long] = None,
                  extra: Long = 0L): (Long, Double, Vector[Selection.SearchResult[BigInt]]) = {
    require(extra >= 0L, s"UnionSearch: extra $extra < 0")
    val states = specs.map(s => Backtrack.steps(arms(s.arm).stored, s.rule, s.atomic).steps.length.toLong + 1L)
    val n = states.sum + extra
    require(n <= Int.MaxValue, s"UnionSearch: $n states")
    require(nDbar.forall(m => m >= 1L && m <= n), s"UnionSearch: nDbar $nDbar outside 1..$n")
    val dbar = Selection.dbarFor(nDbar.getOrElse(n).toInt, phin)
    val res = specs.map { s =>
      val a = arms(s.arm)
      Selection.search(a.stored, a.kappa, nPrime, phin, depth, s.rule, k, xi, eps0, dbar, s.atomic, fast, s.floor)
    }.toVector
    (n, dbar, res)
  }

  // ---- the overlay ----

  final class OverlayTooLarge(msg: String) extends RuntimeException(msg)

  /** Cell i of the overlay lies in the completion leaf idx(a)(i) of each arm a and has volume vol(R) 2^-h(i). */
  final class Overlay(val idx: Array[Array[Int]], val h: Array[Int]) extends Serializable {
    def size: Int = h.length
    def arms: Int = idx.length
    /** The cell of a tuple of completion leaves, one per arm (the driver's map for the validation counts). */
    @transient lazy val cellOf: Map[List[Int], Int] = (0 until size).map(i => idx.map(_(i)).toList -> i).toMap
  }

  /** b's lower and upper halves along axis j. */
  def halves(b: ExactRootBox, j: Int): (ExactRootBox, ExactRootBox) = {
    val s = b.sideExp.toArray
    s(j) -= 1
    val lo = Array.tabulate(b.dim)(b.corner)
    val up = lo.clone
    up(j) = Dyadic.sub(lo(j), Dyadic(BigInt(-1), s(j))) // lo + 2^(s_j - 1)
    (ExactRootBox.cellOf(lo, s), ExactRootBox.cellOf(up, s.clone))
  }

  /** An arm's internal nodes, each with its axis, its side exponent along it, its midpoint and its children's pavings,
    * filled as the descents reach them (a node's paving is reached only through its parent). */
  private final class Nodes(arm: Arm) {
    private val cache = mutable.HashMap.empty[BigInt, (Int, Int, Dyadic, Paving, Paving)]
    val maxDepth: Int = arm.comp.map(_.bitLength - 1).max
    def at(v: BigInt, pv: Paving): (Int, Int, Dyadic, Paving, Paving) = cache.getOrElseUpdate(v, {
      val j = pv.axisOf(BigInt(1))
      val right = pv.subBox(BigInt(3))
      (j, pv.box.sideExp(j), right.box.corner(j), pv.subBox(BigInt(2)), right)
    })
  }

  /** Prop-ARPOverlay (i): the leaves of an arm's completion inside the dyadic box b (b inside the root box), as their
    * indices with b's piece in each: descend the arm's tree with b, cut b where it has the node's side along the node's
    * axis, else follow the half that holds it. */
  private def restrict(arm: Arm, nodes: Nodes, b: ExactRootBox, out: (Int, ExactRootBox) => Unit): Unit = {
    val ci = arm.compIndex
    def go(v: BigInt, pv: Paving, bb: ExactRootBox): Unit = ci.get(v) match {
      case Some(i) => out(i, bb)
      case None =>
        require(v.bitLength - 1 < nodes.maxDepth, s"UnionSearch: node $v below every completion leaf of ${arm.name}")
        val (j, sj, mid, left, right) = nodes.at(v, pv)
        require(bb.sideExp(j) <= sj, "UnionSearch: a box wider than the node it descends")
        if (bb.sideExp(j) == sj) {
          val (lo, hi) = halves(bb, j)
          go(v << 1, left, lo)
          go((v << 1) + 1, right, hi)
        } else if (Dyadic.compare(bb.corner(j), mid) >= 0) go((v << 1) + 1, right, bb)
        else go(v << 1, left, bb)
    }
    go(BigInt(1), arm.pav, b)
  }

  /** The overlay of the arms' completions (Prop-ARPOverlay (ii)), arm by arm; refused past maxCells cells. */
  def overlay(root: ExactRootBox, arms: IndexedSeq[Arm], maxCells: Int): Overlay = {
    require(arms.nonEmpty, "UnionSearch: no arm")
    var cells = mutable.ArrayBuffer.empty[(ExactRootBox, List[Int])] // the tuple of leaf indices, last arm first
    for (a <- arms.indices) {
      val nodes = new Nodes(arms(a))
      val next = mutable.ArrayBuffer.empty[(ExactRootBox, List[Int])]
      val add = (t: List[Int]) => (i: Int, bb: ExactRootBox) => {
        next += ((bb, i :: t))
        if (next.length > maxCells)
          throw new OverlayTooLarge(s"the overlay passed $maxCells cells at arm ${arms(a).name}")
      }
      if (a == 0) restrict(arms(0), nodes, root, add(Nil))
      else cells.foreach { case (b, t) => restrict(arms(a), nodes, b, add(t)) }
      cells = next
    }
    val logR = root.sideExp.sum
    val idx = Array.ofDim[Int](arms.length, cells.length)
    val h = new Array[Int](cells.length)
    cells.indices.foreach { i =>
      val (b, t) = cells(i)
      t.reverse.zipWithIndex.foreach { case (li, a) => idx(a)(i) = li }
      h(i) = logR - b.sideExp.sum
    }
    new Overlay(idx, h)
  }

  /** A point's tuple of completion leaves, one per arm, or None outside the root box. */
  def tupleOf(labs: Array[PavingLabeller], locs: Array[Selection.LabelLocator[BigInt]], cis: Array[Map[BigInt, Int]],
              y: Array[Double]): Option[List[Int]] = {
    val t = new Array[Int](labs.length)
    var a = 0
    var inside = true
    while (inside && a < labs.length) {
      labs(a)(y) match {
        case None => inside = false
        case Some(l) => t(a) = cis(a)(locs(a).locate(l))
      }
      a += 1
    }
    if (inside) Some(t.toList) else None
  }

  /** The validation counts per overlay cell; points outside the root box are in no cell (counted in phin only). */
  def kappaOf(sc: SparkContext, valid: RDD[Array[Double]], arms: IndexedSeq[Arm], depth: Int, ov: Overlay): Array[Long] = {
    val b = sc.broadcast((arms.map(_.pav.labeller(depth)).toArray,
      arms.map(a => new Selection.LabelLocator(a.stored.map(_._1))).toArray, arms.map(_.compIndex).toArray))
    val got = valid.flatMap { y => val (l, c, i) = b.value; tupleOf(l, c, i, y).map(t => (t, 1L)) }
      .reduceByKey(_ + _).collect
    b.destroy()
    countsOn(ov, got)
  }

  def countsOn(ov: Overlay, got: Seq[(List[Int], Long)]): Array[Long] = {
    val k = new Array[Long](ov.size)
    got.foreach { case (t, c) =>
      val i = ov.cellOf.getOrElse(t, throw new IllegalStateException(s"UnionSearch: the leaves $t meet in no overlay cell"))
      k(i) += c
    }
    k
  }

  // ---- the candidates ----

  /** n' q vol(R) times f_e's height on a leaf of count c and depth ld: (q - p) c 2^ld + p n'. */
  def keyOf(q: BigInt, p: Long, nPrime: Long, c: Long, ld: Int): BigInt = (((q - p) * c) << ld) + BigInt(p) * nPrime

  /** Candidate: path m's state t on arm `arm`, its floor numerator p over the common q; per completion leaf j of the arm,
    * the count c(j) and depth ld(j) of the state's leaf holding it and its key as a double. */
  final class Cand(val path: Int, val t: Int, val arm: Int, val p: Long, val c: Array[Long], val ld: Array[Int],
                   val keyD: Array[Double]) extends Serializable

  /** The incremental sums of the scan (UGR's cost fix, after ebsel-union-d2 skipped every n >= 1e4; check of
    * 17:03:59: memoised node masses fractions). Per arm, its tree (every internal node of s* and every
    * completion leaf) deepest first, with rho(y) = vol(A cap x_y) / vol(x_y) in [0, 1]: a completion leaf's from the
    * overlay cells in it, an internal node's the exact halving (rho(yL) + rho(yR)) / 2 (no powers of two, any depth, any
    * root volume); and ONE float mass per node, m(y) = c(y) rho(y) / n' = int_A of y's leaf. Per base path (an arm, a rule,
    * P or P_c: the floors share it), its steps as three nodes: int_A f_0 = sum of m over the completion leaves, and a step
    * merging x (children xL, xR) up to u (x, or a P_c chain's top) adds m(u) - m(xL) - m(xR), empty leaves having m = 0;
    * each node enters and leaves with the same float m, so the errors telescope to the current leaves. specBase maps a
    * path spec to its base path. */
  final class PathSums(val armOrder: Array[Array[Int]], val armParent: Array[Array[Int]], val armLeafNode: Array[Array[Int]],
                       val armLeafDepth: Array[Array[Int]], val armRoot: Array[Int], val armCoef: Array[Array[Double]],
                       val baseArm: Array[Int], val stepTop: Array[Array[Int]], val stepL: Array[Array[Int]],
                       val stepR: Array[Array[Int]], val specBase: Array[Int], val maxDepth: Int) extends Serializable {
    def maxH: Int = stepTop.map(_.length).max
    /** The subtree and path sums' operations per pair. */
    def work: Double = 2 * armOrder.map(_.length.toDouble).sum + stepTop.map(_.length.toDouble).sum
  }

  object PathSums {
    def of(arms: IndexedSeq[Arm], specs: IndexedSeq[PathSpec], results: IndexedSeq[Selection.SearchResult[BigInt]],
           nPrime: Long): PathSums = {
      val idxs = arms.map { a => val nodes = (Backtrack.internalNodes(a.stored).toVector ++ a.comp).distinct; (nodes, nodes.zipWithIndex.toMap) }
      val armOrder = idxs.map { case (nodes, _) => nodes.indices.sortBy(i => -nodes(i).bitLength).toArray }.toArray
      val armParent = idxs.map { case (nodes, ix) => nodes.map(v => if (v == BigInt(1)) -1 else ix(v >> 1)).toArray }.toArray
      val armLeafNode = arms.indices.map(r => arms(r).comp.map(idxs(r)._2).toArray).toArray
      val armLeafDepth = arms.map(_.comp.map(_.bitLength - 1).toArray).toArray
      val armRoot = idxs.map(_._2(BigInt(1))).toArray
      // c(y) / n', c(y) the training count of y's subtree (0 for an empty leaf)
      val armCoef = arms.indices.map { r =>
        val cnt = Backtrack.counts(arms(r).stored)
        idxs(r)._1.map(v => cnt.getOrElse(v, 0L).toDouble / nPrime.toDouble).toArray
      }.toArray
      val bases = specs.map(s => (s.arm, s.rule, s.atomic)).distinct
      val specBase = specs.map(s => bases.indexOf((s.arm, s.rule, s.atomic))).toArray
      val paths = bases.indices.map(b => results(specBase.indexOf(b)).path)
      def per(f: Backtrack.Step[BigInt] => BigInt): Array[Array[Int]] =
        bases.indices.map(b => paths(b).steps.map(st => idxs(bases(b)._1)._2(f(st))).toArray).toArray
      new PathSums(armOrder, armParent, armLeafNode, armLeafDepth, armRoot, armCoef, bases.map(_._1).toArray,
        per(_.nodes.last), per(_.node << 1), per(st => (st.node << 1) + 1), specBase,
        idxs.map(_._1.map(_.bitLength - 1).max).max)
    }
  }

  /** The candidates of U, path by path, each path's scored states in order; and qExp, the common floor exponent. */
  def candidates(arms: IndexedSeq[Arm], specs: IndexedSeq[PathSpec], results: IndexedSeq[Selection.SearchResult[BigInt]],
                 nPrime: Long): (Array[Cand], Int) = {
    val qExp = specs.map(_.floor.exp).max
    val q = BigInt(1) << qExp
    val out = mutable.ArrayBuffer.empty[Cand]
    for (m <- specs.indices) {
      val s = specs(m)
      val arm = arms(s.arm)
      val counts = Backtrack.counts(arm.stored)
      val tau = mutable.HashMap.empty[BigInt, Int] // the step at which each internal node of s* is merged
      results(m).path.steps.zipWithIndex.foreach { case (st, i) => st.nodes.foreach(x => tau(x) = i) }
      val p = s.floor.p << (qExp - s.floor.exp)
      val nc = arm.comp.length
      for (t <- results(m).u) {
        val c = new Array[Long](nc)
        val ld = new Array[Int](nc)
        val kd = new Array[Double](nc)
        for (j <- 0 until nc) {
          val x = arm.comp(j)
          val dx = x.bitLength - 1
          var i = 0 // the leaf of state t holding x: its shallowest ancestor not internal at t
          while (i < dx && tau.getOrElse(x >> (dx - i), -1) >= t) i += 1
          c(j) = counts.getOrElse(x >> (dx - i), 0L)
          ld(j) = i
          kd(j) = keyOf(q, p, nPrime, c(j), i).toDouble
        }
        out += new Cand(m, t, s.arm, p, c, ld, kd)
      }
    }
    (out.toArray, qExp)
  }

  /** The overlay's empirical histogram as a candidate (A1 of the L1MDE monograph, Sec. 2,
    * the union precision of Thm-Cellwise): on overlay cell o its training count c(o) over n' vol(o), so it gives every
    * overlay cell its empirical mass. No arm and no path (arm and path -1, state 0, no floor); per overlay cell its count,
    * h(o) and its key q c(o) 2^h(o) as a double (exact: a power of two times an integer below 2^53). */
  def overlayCand(ov: Overlay, counts: Array[Long], qExp: Int, nPrime: Long): Cand = {
    require(counts.length == ov.size && counts.forall(_ >= 0L) && counts.sum == nPrime,
      "UnionSearch: the overlay candidate needs one training count per overlay cell, summing to n'")
    val q = BigInt(1) << qExp
    new Cand(-1, 0, -1, 0L, counts, ov.h.clone, counts.indices.map(o => keyOf(q, 0L, nPrime, counts(o), ov.h(o)).toDouble).toArray)
  }

  /** The candidates with every later copy of one function on one arm dropped (the same floor and, at every completion
    * leaf, the same count and depth of the state's leaf): the Yatracos class of U and every Delta are unchanged, and ties
    * still go to the first copy. The root and s* are in every path, so without this the exact decision holds every copy
    * of a selected root and every copy-pair (review of c3780f414). */
  def distinct(cands: Array[Cand]): Array[Cand] = {
    val seen = mutable.HashSet.empty[(Int, Long, Seq[Long], Seq[Int])]
    cands.filter(c => seen.add((c.arm, c.p, c.c.toSeq, c.ld.toSeq)))
  }

  // ---- the scan and the exact decision ----

  /** Everything a pair's values read, shipped to the executors. */
  final class Scoring(val ov: Overlay, val kap: Array[Long], val phin: Long, val nPrime: Long, val qExp: Int,
                      val cands: Array[Cand], val ncs: Array[Int], val ps: PathSums) extends Serializable {
    require(cands.count(_.arm < 0) <= 1 && cands.forall(c => c.arm >= 0 || c.c.length == ov.size),
      "UnionSearch: at most one overlay candidate, with one count per overlay cell")
    private val candBase: Array[Int] = cands.map(c => if (c.path < 0) -1 else ps.specBase(c.path))
    private val candE: Array[Double] = cands.map(c => c.p.toDouble / java.lang.Math.scalb(1.0, qExp)) // exact: p a power of two
    /** The overlay candidate's training counts per overlay cell (overlayCand), or null. */
    private val ovC: Array[Long] = cands.find(_.arm < 0).map(_.c).orNull
    /** The index of cell o in candidate c's arrays: its arm's completion leaf, or o itself for the overlay candidate. */
    private def leafOf(c: Cand, o: Int): Int = if (c.arm < 0) o else ov.idx(c.arm)(o)
    /** frac(r)(o) = vol(o) / vol(arm r's completion leaf holding o) = 2^-(h(o) - its depth), exact at any depth */
    val frac: Array[Array[Double]] = Array.tabulate(ov.arms) { r =>
      Array.tabulate(ov.size)(o => java.lang.Math.scalb(1.0, -(ov.h(o) - ps.armLeafDepth(r)(ov.idx(r)(o)))))
    }
    val hMax: Int = if (ov.size == 0) 0 else ov.h.max
    private val q: BigInt = BigInt(1) << qExp
    def keyB(a: Cand, j: Int): BigInt = keyOf(q, a.p, nPrime, a.c(j), a.ld(j))
    /** f_a > f_b on cell o, exactly: rounding is monotone, so unequal doubles order the keys, and equal doubles are
      * equal keys unless a floor rounded one of them. */
    def gt(a: Cand, b: Cand, o: Int): Boolean = {
      val ja = leafOf(a, o)
      val jb = leafOf(b, o)
      val x = a.keyD(ja)
      val y = b.keyD(jb)
      if (x != y) x > y else if (a.p == 0L && b.p == 0L) false else keyB(a, ja) > keyB(b, jb)
    }

    /** out(t) = |int_A f_t - nu_n(A)| for every candidate t, A = {f_a > f_b}: w, each arm's rho on its completion leaves;
      * rho, every node's by halving; m, every node's float mass c(y) rho(y) / n'; s, every state's int_A f along each base
      * path (PathSums); the overlay candidate's int_A f, its training count in A over n' (one exact integer, one rounding).
      * It must stay a pure function of (a, b): select's 2 epsB threshold compares pass 2's values with pass 1's maxima,
      * and the specs compare whole Decisions across range cuts. */
    def pairValues(a: Int, b: Int, w: Array[Array[Double]], rho: Array[Array[Double]], m: Array[Array[Double]],
                   s: Array[Array[Double]], out: Array[Double]): Unit = {
      w.foreach(java.util.Arrays.fill(_, 0.0))
      val ca = cands(a)
      val cb = cands(b)
      var nuA = 0L
      var ovA = 0L
      var o = 0
      while (o < ov.size) {
        if (gt(ca, cb, o)) {
          nuA += kap(o)
          if (ovC != null) ovA += ovC(o)
          var r = 0
          while (r < w.length) { w(r)(ov.idx(r)(o)) += frac(r)(o); r += 1 }
        }
        o += 1
      }
      var r = 0
      while (r < w.length) { // rho deepest first (a parent's is half its children's sum), then one mass per node
        val wr = w(r)
        val tr = rho(r)
        java.util.Arrays.fill(tr, 0.0)
        val ln = ps.armLeafNode(r)
        var j = 0
        while (j < ln.length) { tr(ln(j)) = wr(j); j += 1 }
        val ord = ps.armOrder(r)
        val par = ps.armParent(r)
        var k = 0
        while (k < ord.length) { val i = ord(k); if (par(i) >= 0) tr(par(i)) += 0.5 * tr(i); k += 1 }
        val coef = ps.armCoef(r)
        val mr = m(r)
        k = 0
        while (k < mr.length) { mr(k) = coef(k) * tr(k); k += 1 }
        r += 1
      }
      var bi = 0
      while (bi < s.length) { // int_A f_t for every state t of base path bi, from state 0 by its steps
        val ar = ps.baseArm(bi)
        val mr = m(ar)
        val ln = ps.armLeafNode(ar)
        val sb = s(bi)
        var acc = 0.0
        var j = 0
        while (j < ln.length) { acc += mr(ln(j)); j += 1 }
        sb(0) = acc
        val (tp, lI, rI) = (ps.stepTop(bi), ps.stepL(bi), ps.stepR(bi))
        var i = 0
        while (i < tp.length) { acc += mr(tp(i)) - mr(lI(i)) - mr(rI(i)); sb(i + 1) = acc; i += 1 }
        bi += 1
      }
      val nu = nuA.toDouble / phin.toDouble
      var t = 0
      while (t < cands.length) {
        val ct = cands(t)
        if (ct.arm < 0) out(t) = math.abs(ovA.toDouble / nPrime.toDouble - nu)
        else {
          val e = candE(t)
          val st = s(candBase(t))(ct.t)
          val v = if (e == 0.0) st else (1 - e) * st + e * rho(ct.arm)(ps.armRoot(ct.arm)) // f_e = (1 - e) f + e u, u on R
          out(t) = math.abs(v - nu)
        }
        t += 1
      }
    }

    /** f(pair index, every candidate's value) over the pairs with index in [from, until), pair (a, b) = a |U| + b, a != b. */
    private def eachPair(from: Long, until: Long)(f: (Long, Array[Double]) => Unit): Unit = {
      val u = cands.length
      val w = ncs.map(n => new Array[Double](n))
      val rho = ps.armOrder.map(o => new Array[Double](o.length))
      val m = ps.armOrder.map(o => new Array[Double](o.length))
      val s = ps.stepTop.map(st => new Array[Double](st.length + 1))
      val v = new Array[Double](u)
      var pi = from
      while (pi < until) {
        val a = (pi / u).toInt
        val b = (pi % u).toInt
        if (a != b) { pairValues(a, b, w, rho, m, s, v); f(pi, v) }
        pi += 1
      }
    }

    /** Over the pairs with index in [from, until): per candidate its largest value and the pairs within 2 epsB of it.
      * The one-machine reference of select's two passes (the near lists grow like |U|^3 under tied Yatracos sets). */
    def scan(from: Long, until: Long, epsB: Double): (Array[Double], Array[List[(Long, Double)]]) = {
      val u = cands.length
      val mx = Array.fill(u)(Double.NegativeInfinity)
      val near = Array.fill(u)(List.empty[(Long, Double)])
      eachPair(from, until) { (pi, v) =>
        var t = 0
        while (t < u) {
          val x = v(t)
          if (x > mx(t)) { mx(t) = x; near(t) = (pi, x) :: near(t).filter(_._2 >= x - 2 * epsB) }
          else if (x >= mx(t) - 2 * epsB) near(t) = (pi, x) :: near(t)
          t += 1
        }
      }
      (mx, near)
    }

    /** select's pass 1: per candidate its largest float value over the pairs in [from, until); O(|U|) per task. */
    def scanMax(from: Long, until: Long): Array[Double] = {
      val mx = Array.fill(cands.length)(Double.NegativeInfinity)
      eachPair(from, until) { (_, v) => var t = 0; while (t < v.length) { if (v(t) > mx(t)) mx(t) = v(t); t += 1 } }
      mx
    }

    /** select's pass 2: per candidate cand(i), its largest exact numerator over its pairs in [from, until) within 2 epsB
      * of its float maximum mx (pass 1's, over ALL pairs: so exactly scan's merged near list), and how many such pairs. */
    def scanExact(from: Long, until: Long, cand: Array[Int], mx: Array[Double], epsB: Double): (Array[BigInt], Long) = {
      val u = cands.length
      val best = Array.fill(cand.length)(BigInt(0))
      var count = 0L
      eachPair(from, until) { (pi, v) =>
        var i = 0
        while (i < cand.length) {
          val t = cand(i)
          if (v(t) >= mx(t) - 2 * epsB) {
            val x = exactValue(t, (pi / u).toInt, (pi % u).toInt)
            if (x > best(i)) best(i) = x
            count += 1
          }
          i += 1
        }
      }
      (best, count)
    }

    /** The exact numerator of pair (a, b)'s value for candidate t, over denom: |phin sum_A m_t - n' q 2^H sum_A kap|, m_t(o)
      * = n' q 2^H int_o f_t = key 2^(H - h(o)). */
    def exactValue(t: Int, a: Int, b: Int): BigInt = {
      val ct = cands(t)
      val ca = cands(a)
      val cb = cands(b)
      var s = BigInt(0)
      var nuA = 0L
      var o = 0
      while (o < ov.size) {
        if (gt(ca, cb, o)) { nuA += kap(o); s += keyB(ct, leafOf(ct, o)) << (hMax - ov.h(o)) }
        o += 1
      }
      (BigInt(phin) * s - BigInt(nPrime) * q * (BigInt(1) << hMax) * BigInt(nuA)).abs
    }
    def denom: BigInt = BigInt(nPrime) * q * (BigInt(1) << hMax) * BigInt(phin)
    /** A bound on |float - exact| of every pair value (check (a)), D the deepest node, H the longest
      * path: rho(j) sums at most |O| exact fractions and the halvings add at most D levels, and m(y) two roundings, so
      * each node's float mass is within (|O| + D + 3) u of its own; each node enters and leaves a path's running sum with
      * ONE float mass, so those errors telescope to the current leaves, of total mass at most 1: (|O| + D + 5) u; state
      * 0's sum over nc leaves; the running sum's roundings, gamma_H times the sum of the step terms, at most 2 (D + 1);
      * a floor and nu. epsB = (|O| + nc + D + 8 + 2 (H + 6)(D + 2)) 2^-52 covers it with room. */
    def epsB: Double = {
      val d = ps.maxDepth.toDouble
      (ov.size + (if (ncs.isEmpty) 0 else ncs.max) + d + 8 + 2 * (ps.maxH + 6) * (d + 2)) * math.ulp(1.0)
    }
    /** The scan's operations: pairs times (cells (arms + 2) + the subtree and path sums + candidates). */
    def cost: Double = {
      val u = cands.length.toDouble
      u * (u - 1) * (ov.size.toDouble * (ov.arms + 2) + ps.work + ncs.map(_.toDouble).sum + u)
    }
  }

  def mergeScans(epsB: Double)(x: (Array[Double], Array[List[(Long, Double)]]),
                               y: (Array[Double], Array[List[(Long, Double)]])): (Array[Double], Array[List[(Long, Double)]]) = {
    val mx = x._1.indices.map(t => math.max(x._1(t), y._1(t))).toArray
    (mx, x._2.indices.map(t => (x._2(t) ++ y._2(t)).filter(_._2 >= mx(t) - 2 * epsB)).toArray)
  }

  /** theta_hat over U: the float minimum, the states within 2 epsB of it, their exact Delta from their near pairs, the
    * least exact Delta (ties to the first candidate); exactOps, the BigInt cell visits the exact decision made. */
  final case class Decision(floatMax: Vector[Double], floatWinner: Int, cand: Vector[Int], exact: Map[Int, BigInt],
                            denom: BigInt, thetaHat: Int, epsB: Double, exactOps: Long)

  def decide(s: Scoring, floatMax: Array[Double], near: Array[List[(Long, Double)]]): Decision = {
    val u = s.cands.length
    val fm = floatMax.map(x => if (x == Double.NegativeInfinity) 0.0 else x) // no pair: Delta 0
    val fmin = fm.min
    val epsB = s.epsB
    val cand = (0 until u).filter(i => fm(i) <= fmin + 2 * epsB).toVector
    val exact = cand.map(i => i -> near(i).map { case (pi, _) => s.exactValue(i, (pi / u).toInt, (pi % u).toInt) }
      .foldLeft(BigInt(0))((m, x) => if (x > m) x else m)).toMap
    Decision(fm.toVector, (0 until u).minBy(i => (fm(i), i)), cand, exact, s.denom, cand.minBy(i => (exact(i), i)), epsB,
      cand.map(i => near(i).length.toLong).sum * s.ov.size)
  }

  /** The pairs [0, u^2) cut into at most `parts` ranges. */
  def pairRanges(u: Int, parts: Int): Vector[(Long, Long)] = {
    val pairs = u.toLong * u
    (0 until parts).map(i => (pairs * i / parts, pairs * (i + 1) / parts)).filter(r => r._1 < r._2).toVector
  }

  def maxMerge(p: Array[Double], q: Array[Double]): Array[Double] = p.indices.map(t => math.max(p(t), q(t))).toArray

  def exactMerge(p: (Array[BigInt], Long), q: (Array[BigInt], Long)): (Array[BigInt], Long) =
    (p._1.indices.map(i => if (p._1(i) > q._1(i)) p._1(i) else q._1(i)).toArray, p._2 + q._2)

  /** select's driver step, from pass 1's maxima mx (over every pair): decide's float minimum and its candidates, then
    * pass 2 (exactPass) for their exact Delta; the same Decision as decide on scan's near lists. */
  def decision(s: Scoring, mx: Array[Double], exactPass: Array[Int] => (Array[BigInt], Long)): Decision = {
    val u = s.cands.length
    val fm = mx.map(x => if (x == Double.NegativeInfinity) 0.0 else x) // no pair: Delta 0
    val fmin = fm.min
    val epsB = s.epsB
    val cand = (0 until u).filter(i => fm(i) <= fmin + 2 * epsB).toArray
    val (best, count) = exactPass(cand)
    val exact = cand.indices.map(i => cand(i) -> best(i)).toMap
    Decision(fm.toVector, (0 until u).minBy(i => (fm(i), i)), cand.toVector, exact, s.denom,
      cand.minBy(i => (exact(i), i)), epsB, count * s.ov.size)
  }

  /** select's two passes on one machine over the same ranges (the specs' check against scan and decide). */
  def selectLocal(s: Scoring, parts: Int): Decision = {
    val u = s.cands.length
    val rs = pairRanges(u, parts)
    val mx = rs.map { case (x, y) => s.scanMax(x, y) }.reduceOption(maxMerge).getOrElse(Array.fill(u)(Double.NegativeInfinity))
    decision(s, mx, cand => rs.map { case (x, y) => s.scanExact(x, y, cand, mx, s.epsB) }.reduceOption(exactMerge)
      .getOrElse((Array.fill(cand.length)(BigInt(0)), 0L)))
  }

  /** The scan spread over the executors by ranges of pairs in TWO passes, so a task never ships a near list (they grew to
    * 73 MiB per task at n = 1e3 under tied Yatracos sets: ebsel-s2-oom-repro): pass 1 the float maxima, O(|U|) per
    * task; the driver's float minimum and candidates; pass 2 their exact Delta on the executors, O(|cand|) per task. */
  def select(sc: SparkContext, s: Scoring, parts: Int): Decision = {
    val u = s.cands.length
    val epsB = s.epsB
    val b = sc.broadcast(s)
    val rs = pairRanges(u, parts)
    val mx =
      if (rs.isEmpty) Array.fill(u)(Double.NegativeInfinity)
      else sc.parallelize(rs, rs.length).map { case (x, y) => b.value.scanMax(x, y) }.treeReduce(maxMerge)
    val dec = decision(s, mx, cand =>
      if (rs.isEmpty) (Array.fill(cand.length)(BigInt(0)), 0L)
      else sc.parallelize(rs, rs.length).map { case (x, y) => b.value.scanExact(x, y, cand, mx, epsB) }.treeReduce(exactMerge))
    b.destroy()
    dec
  }

  /** log of f_e's height from log of f's (-infinity where it is 0): log((1 - e) e^lh + e / vol(R)), by log-sum-exp. */
  def logFloored(lh: Double, e: Double, logVol: Double): Double =
    if (e == 0.0) lh
    else {
      val a = if (lh == Double.NegativeInfinity) Double.NegativeInfinity else math.log1p(-e) + lh
      val b = math.log(e) - logVol
      if (a == Double.NegativeInfinity) b else { val m = math.max(a, b); m + math.log1p(math.exp(-math.abs(a - b))) }
    }
}
