/*
 * SPDX-License-Identifier: Apache-2.0
 * Copyright 2026 The SparkDensityTree Authors
 *
 * The [SIM] marks of L0 that no spec ran before . Overlaid at
 * src/test/scala/l1mde/refined/L0SimSpec.scala beside ExactLabel and L0Exact (src/main/scala/l1mde/refined/); run with
 * ias.spark submit --build-only --sbt "testOnly l1mde.refined.ExactLabelSpec l1mde.refined.L0SimSpec".
 * - Prop-NeighbourLabels (iii) and (iv), the book's mark: "random points at depths j <= 12 and d <= 4: the at most 3^d
 *   lookups against a brute-force ball query, every true neighbour among the candidates and no candidate outside those
 *   cells"; and (iv)'s general radius r > h_j. The neighbour labels are L0.neighbourLabels, (ii) is L0.labelCoords and
 *   L0.coordsLabel, the labels ExactRootBox.label; the lookups are (iv)'s runs of the sorted occupied labels.
 * - Lem-RootBoxC's third part with its counts: at and below the unit scale, C_K and R+ have the same count map.
 * The other L0 marks run in ExactLabelSpec: Lem-CellIndex (the exact index against rational arithmetic; the signed
 * 64-bit route), Lem-RootBoxC (labels on C_K against the exact descent, unit cubes on both sides of 0; the nesting of
 * (iii) as K grows; the same cells as R+ below the unit).
 * The reference shares no code with the implementation (C16): a cell is its bounds in java.math.BigDecimal on the
 * doubles' exact values, found by halving the first widest side (lowest index on ties) at its exact midpoint; distances
 * are exact. A ball in the Euclidean norm lies in the sup-norm ball of the same radius, so (iv)'s Euclidean case is the
 * sup-norm one checked here.
 */
package l1mde.refined

import java.math.{ BigDecimal => JBD, RoundingMode }
import org.scalatest.FunSuite
import scala.util.Random

/** The reference's cell, outside the suite so its pattern needs no outer reference. */
object L0SimSpec {

  private val Half = new JBD("0.5")

  /** A cell [lo, hi) as exact bounds per axis. */
  final case class Cell(lo: Vector[JBD], hi: Vector[JBD]) {
    def width(i: Int): JBD = hi(i).subtract(lo(i))
    def minWidth: JBD = lo.indices.map(width).reduce((a, b) => if (a.compareTo(b) <= 0) a else b)

    /** Equal cells give equal keys whatever the decimal scales. */
    def key: Vector[JBD] = (lo ++ hi).map(_.stripTrailingZeros)

    /** The first widest side and its exact midpoint. */
    def split: (Int, JBD) = {
      val a = lo.indices.foldLeft(0)((w, i) => if (width(i).compareTo(width(w)) > 0) i else w)
      (a, lo(a).add(hi(a)).multiply(Half))
    }

    def child(right: Boolean): Cell = {
      val (a, mid) = split
      if (right) Cell(lo.updated(a, mid), hi) else Cell(lo, hi.updated(a, mid))
    }
  }
}

class L0SimSpec extends FunSuite {
  import L0SimSpec.Cell

  private val Seed = 20261209L

  /** The exact decimal value of c 2^e. */
  private def bd(d: Dyadic): JBD =
    if (d.e >= 0) new JBD((d.c << d.e).bigInteger) else new JBD((d.c * BigInt(5).pow(-d.e)).bigInteger, -d.e)
  private def pow2(k: Int): JBD = bd(Dyadic(BigInt(1), k))
  private def bdPoint(x: Array[Double]): Vector[JBD] = x.toVector.map(v => new JBD(v))
  private def pow3(d: Int): Int = (1 to d).foldLeft(1)((a, _) => a * 3)
  private def ceilLog2(n: Int): Int = 32 - Integer.numberOfLeadingZeros(n - 1)

  private def rootCell(box: ExactRootBox): Cell = {
    val lo = Vector.tabulate(box.dim)(i => bd(box.corner(i)))
    Cell(lo, Vector.tabulate(box.dim)(i => lo(i).add(pow2(box.sideExp(i)))))
  }

  /** The cell of a heap code: its turns read from the top. */
  private def refCellOf(box: ExactRootBox, v: BigInt): Cell =
    (v.bitLength - 2 to 0 by -1).foldLeft(rootCell(box))((c, t) => c.child(v.testBit(t)))

  /** The heap code of x's depth-`depth` cell: right when the coordinate is at least the midpoint. */
  private def refLabel(box: ExactRootBox, x: Array[Double], depth: Int): BigInt = {
    val xs = bdPoint(x)
    (1 to depth).foldLeft((rootCell(box), BigInt(1))) { case ((c, lab), _) =>
      val right = xs(c.split._1).compareTo(c.split._2) >= 0
      (c.child(right), lab * 2 + (if (right) 1 else 0))
    }._2
  }

  /** Every cell of depth j, in heap-code order. */
  private def allCells(box: ExactRootBox, j: Int): Vector[(BigInt, Cell)] =
    (1 to j).foldLeft(Vector((BigInt(1), rootCell(box)))) { (level, _) =>
      level.flatMap { case (v, c) => Vector((v * 2, c.child(false)), (v * 2 + 1, c.child(true))) }
    }

  /** The closures of two cells meet. */
  private def meets(a: Cell, b: Cell): Boolean =
    a.lo.indices.forall(i => a.lo(i).compareTo(b.hi(i)) <= 0 && b.lo(i).compareTo(a.hi(i)) <= 0)

  /** The half-open cell meets the closed sup-norm ball of radius r about x. */
  private def meetsBall(c: Cell, x: Vector[JBD], r: JBD): Boolean =
    c.lo.indices.forall(i => c.lo(i).compareTo(x(i).add(r)) <= 0 && c.hi(i).compareTo(x(i).subtract(r)) > 0)

  private def supDist(x: Vector[JBD], y: Vector[JBD]): JBD =
    x.indices.map(i => x(i).subtract(y(i)).abs).reduce((a, b) => if (a.compareTo(b) >= 0) a else b)

  /** The least index in [0, n) whose label is at least t, else n, and the number of comparisons made. */
  private def lowerBound(labels: Vector[BigInt], t: BigInt): (Int, Int) = {
    @annotation.tailrec
    def go(lo: Int, hi: Int, k: Int): (Int, Int) =
      if (lo >= hi) (lo, k)
      else {
        val mid = (lo + hi) >>> 1
        if (labels(mid) < t) go(mid + 1, hi, k + 1) else go(lo, mid, k + 1)
      }
    go(0, labels.length, 0)
  }

  /** (iv)'s lookups: for each depth-j candidate c, the run of the sorted depth-D labels below it, [c 2^s, (c+1) 2^s)
    * with s = D - j; the leaves found and the label predicates spent. */
  private def runs(leaves: Vector[BigInt], cands: Seq[BigInt], s: Int): (Set[BigInt], Int) =
    cands.foldLeft((Set.empty[BigInt], 0)) { case ((found, preds), c) =>
      val (a, ka) = lowerBound(leaves, c << s)
      val (b, kb) = lowerBound(leaves, (c + 1) << s)
      (found ++ leaves.slice(a, b), preds + ka + kb)
    }

  /** n points in d dimensions: per axis a centre (near zero, moderate, far from the origin, heavy-tailed; either sign)
    * and a spread 2^s, s in [-20, 20], or none (a constant axis). */
  private def randomPoints(r: Random, d: Int, n: Int): Vector[Array[Double]] = {
    val centre = Array.fill(d)(r.nextInt(4) match {
      case 0 => (r.nextDouble() - 0.5) * 1e-6
      case 1 => (r.nextDouble() - 0.5) * 100.0
      case 2 => (r.nextDouble() - 0.5) * 2e9
      case _ => math.tan(math.Pi * (r.nextDouble() - 0.5)) // Cauchy
    })
    val spread = Array.fill(d)(if (r.nextInt(8) == 0) 0.0 else math.pow(2.0, (r.nextInt(41) - 20).toDouble))
    Vector.fill(n)(Array.tabulate(d)(i => centre(i) + (r.nextDouble() - 0.5) * spread(i)))
  }

  private def hull(pts: Vector[Array[Double]]): (Array[Double], Array[Double]) = {
    val d = pts.head.length
    (Array.tabulate(d)(i => pts.map(_(i)).min), Array.tabulate(d)(i => pts.map(_(i)).max))
  }

  private def centredOf(pts: Vector[Array[Double]]): ExactRootBox = {
    val (mins, maxs) = hull(pts)
    ExactRootBox.centred(mins.length, ExactRootBox.centredK(mins.map(ExactRootBox.unitIndex).toSeq, maxs.map(ExactRootBox.unitIndex).toSeq))
  }

  /** A sample and its root box: the centred cube, R or R+. */
  private def randomSetting(r: Random, d: Int, n: Int): (ExactRootBox, Vector[Array[Double]]) = {
    val pts = randomPoints(r, d, n)
    val (mins, maxs) = hull(pts)
    val box = if (r.nextInt(3) == 0) centredOf(pts) else ExactRootBox.fromHull(mins, maxs, unitFloor = r.nextBoolean())
    (box, pts)
  }

  /** Points on the cuts: a sample point with one coordinate moved to its depth-j cell's lower or upper bound, kept when
    * that bound is a double and the point stays in the box. */
  private def onCuts(r: Random, box: ExactRootBox, pts: Vector[Array[Double]], j: Int): Vector[Array[Double]] =
    Vector.fill(10) {
      val y = pts(r.nextInt(pts.length))
      val c = refCellOf(box, refLabel(box, y, j))
      val i = r.nextInt(box.dim)
      val b = if (r.nextBoolean()) c.lo(i) else c.hi(i)
      val z = y.clone()
      z(i) = b.doubleValue
      if (new JBD(z(i)).compareTo(b) == 0 && box.contains(z)) Some(z) else None
    }.flatten

  test("Prop-NeighbourLabels (iii): the neighbour labels are exactly the other cells whose closures meet, at most 3^d - 1") {
    val r = new Random(Seed)
    for (trial <- 1 to 80) {
      val d = 1 + r.nextInt(4)
      val j = r.nextInt(13)
      val (box, _) = randomSetting(r, d, 2 + r.nextInt(20))
      val b = Box.fromExact(box)
      val cells = allCells(box, j)
      for (_ <- 1 to 4) {
        val (u, cu) = cells(r.nextInt(cells.length))
        val got = L0.neighbourLabels(b, Heap.of(u).toOption.get)
        val want = cells.collect { case (v, cv) if v != u && meets(cu, cv) => v }.toSet
        val ctx = s"seed $Seed trial $trial: d $d, j $j, u $u, box $box"
        assert(got.toSet == want, s"the closed neighbourhood; $ctx")
        assert(got.length == want.size && got.length <= pow3(d) - 1, s"distinct, at most 3^d - 1; $ctx")
      }
    }
  }

  test("Prop-NeighbourLabels (iv), r <= h_j: the ball meets only the 3^d cells, its leaves found by their runs") {
    val r = new Random(Seed + 1)
    for (trial <- 1 to 120) {
      val d = 1 + r.nextInt(4)
      val j = r.nextInt(13)
      val (box, sample) = randomSetting(r, d, 20 + r.nextInt(80))
      val pts = sample ++ onCuts(r, box, sample, j)
      val bigD = j + r.nextInt(6)
      val leaves = pts.map(y => box.label(y, bigD).get).distinct.sorted
      val leafCells = leaves.map(l => (l, refCellOf(box, l)))
      val b = Box.fromExact(box)
      for (_ <- 1 to 5) {
        val x = pts(r.nextInt(pts.length))
        val xs = bdPoint(x)
        val u = box.label(x, j).get
        val cu = refCellOf(box, u)
        val rad = cu.minWidth.multiply(new JBD(1 + r.nextInt(256))).multiply(pow2(-8)) // 0 < r <= h_j
        val cands = u +: L0.neighbourLabels(b, Heap.of(u).toOption.get)
        val ctx = s"seed ${Seed + 1} trial $trial: d $d, j $j, D $bigD, x ${x.mkString(",")}, r $rad, box $box"
        assert(u == refLabel(box, x, j), s"x's cell; $ctx")
        assert(cands.length <= pow3(d) && cands.tail.forall(c => meets(cu, refCellOf(box, c))), s"3^d cells; $ctx")
        for (y <- pts if supDist(xs, bdPoint(y)).compareTo(rad) <= 0)
          assert(cands.contains(refLabel(box, y, j)), s"y ${y.mkString(",")} within r in no candidate; $ctx")
        val (found, preds) = runs(leaves, cands, bigD - j)
        assert(preds <= 2 * pow3(d) * (ceilLog2(leaves.length) + 1), s"$preds predicates; $ctx")
        for ((l, c) <- leafCells if meetsBall(c, xs, rad))
          assert(found.contains(l), s"leaf $l meets the ball and no run holds it; $ctx")
      }
    }
  }

  test("Prop-NeighbourLabels (iv), r > h_j: the cells c(u) + e, |e_i| <= ceil(r / h_{j,i}), hold the ball") {
    val r = new Random(Seed + 2)
    for (trial <- 1 to 80) {
      val d = 1 + r.nextInt(4)
      val j = r.nextInt(13)
      val (box, sample) = randomSetting(r, d, 20 + r.nextInt(80))
      val pts = sample ++ onCuts(r, box, sample, j)
      val bigD = j + r.nextInt(6)
      val leaves = pts.map(y => box.label(y, bigD).get).distinct.sorted
      val leafCells = leaves.map(l => (l, refCellOf(box, l)))
      val b = Box.fromExact(box)
      for (_ <- 1 to 3) {
        val x = pts(r.nextInt(pts.length))
        val xs = bdPoint(x)
        val u = box.label(x, j).get
        val cu = refCellOf(box, u)
        val rad = cu.minWidth.multiply(new JBD(17 + r.nextInt(48))).multiply(pow2(-4)) // h_j < r <= 4 h_j
        val reach = (0 until d).map(i => rad.divide(cu.width(i)).setScale(0, RoundingMode.CEILING).intValueExact)
        val c = L0.labelCoords(b, Heap.of(u).toOption.get)
        val offsets = reach.foldRight(Vector(Vector.empty[Int]))((k, rest) => for (e <- (-k to k).toVector; es <- rest) yield e +: es)
        val cands = offsets.flatMap(e => L0.coordsLabel(b, j, c.indices.map(i => c(i) + e(i)).toVector).toOption)
        val candSet = cands.toSet
        val ctx = s"seed ${Seed + 2} trial $trial: d $d, j $j, D $bigD, x ${x.mkString(",")}, r $rad, reach $reach, box $box"
        assert(cands.length == candSet.size && cands.length <= reach.map(k => 2 * k + 1).product, s"the count; $ctx")
        for (y <- pts if supDist(xs, bdPoint(y)).compareTo(rad) <= 0)
          assert(candSet.contains(refLabel(box, y, j)), s"y ${y.mkString(",")} within r in no candidate; $ctx")
        val (found, _) = runs(leaves, cands, bigD - j)
        for ((l, lc) <- leafCells if meetsBall(lc, xs, rad))
          assert(found.contains(l), s"leaf $l meets the ball and no run holds it; $ctx")
      }
    }
  }

  test("Lem-RootBoxC: at and below the unit scale, C_K and R+ have the same cells with the same counts") {
    val r = new Random(Seed + 3)
    for (trial <- 1 to 100) {
      val d = 1 + r.nextInt(4)
      val pts = randomPoints(r, d, 10 + r.nextInt(60))
      val (mins, maxs) = hull(pts)
      val centred = centredOf(pts)
      val plus = ExactRootBox.fromHull(mins, maxs, unitFloor = true)
      val e = r.nextInt(24)
      def counts(box: ExactRootBox): Map[Vector[JBD], Int] =
        pts.groupBy(x => refCellOf(box, box.label(x, box.unitDepth + e).get).key).map { case (k, v) => k -> v.length }
      assert(counts(centred) == counts(plus), s"seed ${Seed + 3} trial $trial: d $d, $e levels below the unit")
    }
  }
}
