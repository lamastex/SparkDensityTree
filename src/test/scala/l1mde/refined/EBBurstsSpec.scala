/*
 * SPDX-License-Identifier: Apache-2.0
 * Copyright 2026 The SparkDensityTree Authors
 *
 * The Spec of EBBursts (the design
 * the L1MDE monograph, Sec. 3-4), at one machine. Overlaid at
 * src/test/scala/l1mde/refined/EBBurstsSpec.scala; run with ias.spark submit --build-only --sbt "testOnly
 * l1mde.refined.EBBurstsSpec". Each law against an independent reference: the keys against exact BigInt arithmetic, the
 * store's order and paths against ExactLabel's labels of R+, the tree against W(0) of one batch (MergeWalk), on samples
 * of many scales with repeated points, so (G) fails and pi* is checked too; the merge in unit order (F1) against the
 * whole-partition merge it replaced, and the splits counted by above and below against the tree's internal nodes.
 */
package l1mde.refined

import org.scalatest.FunSuite
import scala.collection.mutable
import scala.util.Random

class EBBurstsSpec extends FunSuite {

  private val Seed = 20261203L

  /** n points around a centre at random scales, some repeated (tied atoms), as (id, x). */
  private def sample(r: Random, d: Int, n: Int): Vector[(Long, Array[Double])] = {
    val centre = Array.fill(d)((r.nextDouble() - 0.5) * math.pow(2.0, r.nextInt(12) - 2))
    val scale = Array.fill(d)(math.pow(2.0, r.nextInt(10) - 4))
    val pts = Vector.fill(n)(Array.tabulate(d)(j => centre(j) + r.nextGaussian() * scale(j)))
    val dup = if (r.nextBoolean()) Vector.fill(r.nextInt(n / 2 + 1))(pts(r.nextInt(n)).clone) else Vector.empty
    r.shuffle(pts ++ dup).zipWithIndex.map { case (x, i) => (i.toLong, x) }
  }

  private def plusOf(pts: Seq[(Long, Array[Double])], d: Int): ExactRootBox =
    ExactRootBox.fromHull(Array.tabulate(d)(j => pts.map(_._2(j)).min), Array.tabulate(d)(j => pts.map(_._2(j)).max),
      unitFloor = true)

  /** One batch: the exact labels of R+ at depth L + D', counted, in order, walked by W(0). */
  private def walkZero(pts: Seq[(Long, Array[Double])], plus: ExactRootBox, dPrime: Int, cap: Long) = {
    val lab = plus.labeller(plus.unitDepth + dPrime)
    val atoms = pts.map(p => lab(p._2).get).groupBy(identity).map { case (k, v) => (k, v.length.toLong) }.toVector.sortBy(_._1)
    MergeWalk.walk(atoms.iterator, cap, 0).outputs
  }

  // The one-machine references, moved here from the core so the run set fits the harness's cap (K2).

  /** above: the levels above the units on the whole list. units: (code, depth, count, all its points in one depth-D
    * cell), an antichain in left-right order. Returns the leaves above the units holding points, the indices of the units
    * whose parent is split, and the number of splits. The production path, aboveLocal on ranges and assemble, must equal it. */
  private def above(units: IndexedSeq[(BigInt, Int, Long, Boolean)], cap: Long): (Vector[(BigInt, Long)], Vector[Int], Int) = {
    val pre = units.scanLeft(0L)(_ + _._3)
    val leaves = Vector.newBuilder[(BigInt, Long)]
    val frontier = Vector.newBuilder[Int]
    var splits = 0
    val st = mutable.ArrayBuffer((BigInt(1), 0, 0, units.length)) // (code, depth, lo, hi)
    while (st.nonEmpty) {
      val (v, h, lo, hi) = st.remove(st.length - 1)
      val c = pre(hi) - pre(lo)
      if (hi - lo == 1 && h == units(lo)._2) frontier += lo // the unit itself
      else if (c > cap && !(hi - lo == 1 && units(lo)._4)) {
        splits += 1
        val r = (v << 1) + 1
        var a = lo
        var b = hi
        while (a < b) {
          val m = (a + b) >>> 1
          if ((units(m)._1 >> (units(m)._2 - h - 1)) < r) a = m + 1 else b = m
        }
        if (a < hi) st += ((r, h + 1, a, hi))
        if (lo < a) st += ((v << 1, h + 1, lo, a))
      } else leaves += ((v, c))
    }
    (leaves.result(), frontier.result(), splits)
  }

  /** The store after these bursts of (id, x), the cubes in `split` cut s levels below; kept in unit order between bursts
    * and each burst sorted by unit, as on the cluster. */
  private def storeOf(d: Int, bursts: Seq[Seq[(Long, Array[Double])]], split: Map[Vector[BigInt], Int] = Map.empty)
    : Map[UnitKey, Run] =
    bursts.foldLeft(Vector.empty[(UnitKey, Run)]) { (st, pts) =>
      val keyed = pts.map { case (id, x) =>
        val (u, k) = EBBursts.keyOf(x)
        (EBBursts.unitOf(d, u, k, split), (id, k, x))
      }.sortBy(_._1)
      EBBursts.mergeAll(d, st.iterator, EBBursts.groupSorted(d, keyed.iterator)).toVector
    }.toMap

  /** The store's tree on one machine: above on the whole sorted list of unit summaries, then each descended unit's
    * below; with the splits made above the units and below them. */
  private def treeCounted(d: Int, plus: ExactRootBox, store: Map[UnitKey, Run], dPrime: Int, cap: Long)
    : (Vector[(BigInt, Long)], Int, Int) = {
    val labL = plus.labeller(plus.unitDepth)
    val units = store.toVector.map { case (u, r) =>
      val (k, one) = EBBursts.summary(d, r, dPrime)
      val (code, dep, cube) = EBBursts.unitCodes(plus, labL, u)
      ((code, dep, k, one), (u, cube))
    }.sortBy(_._1._1)(LabelOps.bigInt.order)
    val (upper, frontier, splitsUp) = above(units.map(_._1), cap)
    val lower = frontier.map { i => val (u, cube) = units(i)._2; EBBursts.below(d, store(u), cube, u.s, dPrime, cap) }
    ((upper ++ lower.flatMap(_._1)).sortBy(_._1)(LabelOps.bigInt.order), splitsUp, lower.map(_._2).sum)
  }

  /** The internal nodes of the tree (the strict ancestors of its stored leaves), above depth L and at or below it: the
    * reference for the splits counted in above and below. */
  private def internalCounts(leaves: Seq[(BigInt, Long)], L: Int): (Int, Int) = {
    val seen = mutable.HashSet.empty[BigInt]
    for ((l, _) <- leaves) { var x = l; while (x > 1 && seen.add(x >> 1)) x = x >> 1 }
    val up = seen.count(_.bitLength - 1 < L)
    (up, seen.size - up)
  }

  /** The whole-partition merge that F1 replaced: every old run in a map, the new runs merged in. */
  private def mergeWhole(d: Int, old: Iterator[(UnitKey, Run)], fresh: Iterator[(UnitKey, Run)]): Map[UnitKey, Run] = {
    val m = mutable.HashMap.empty[UnitKey, Run] ++= old
    fresh.foreach { case (u, r) => m(u) = m.get(u).fold(r)(o => EBBursts.merge(d, o, r)) }
    m.toMap
  }

  /** An iterator that counts the elements it has handed out. */
  private final class Counted[T](it: Iterator[T]) extends Iterator[T] {
    var taken = 0
    def hasNext: Boolean = it.hasNext
    def next(): T = { taken += 1; it.next() }
  }

  private def sameRun(a: Run, b: Run): Boolean =
    a.ids.toSeq == b.ids.toSeq && a.keys.toSeq == b.keys.toSeq && a.xs.toSeq == b.xs.toSeq

  test("keyOf is floor(x 2^62) split exactly into the unit and the fraction") {
    val r = new Random(Seed)
    val xs = Seq(0.0, -0.0, 1.0, -1.0, 0.5, -0.5, java.lang.Double.MIN_VALUE, -java.lang.Double.MIN_VALUE, 1e300, -1e300,
      -math.pow(2.0, -60.0)) ++ Seq.fill(20000)((r.nextDouble() - 0.5) * math.pow(2.0, r.nextInt(200) - 100))
    for (x <- xs) {
      val (u, k) = EBBursts.keyOf(Array(x))
      assert(k(0) >= 0L && k(0) < (1L << 62), s"x = $x")
      assert((u.c(0) << 62) + k(0) == Dyadic.floorScaled(Dyadic.of(x), 62), s"x = $x")
    }
  }

  test("the store's order is the left-right order at every depth below the unit, and a label is the unit's code and the path") {
    val r = new Random(Seed + 1)
    for (_ <- 1 to 200) {
      val d = 1 + r.nextInt(4)
      val pts = sample(r, d, 2 + r.nextInt(40))
      val plus = plusOf(pts, d)
      val store = storeOf(d, Seq(pts))
      val labL = plus.labeller(plus.unitDepth)
      val ordered = store.toVector.map { case (u, run) => (EBBursts.unitCode(plus, labL, u), run) }.sortBy(_._1)
      for (s <- Seq(0, 1, d, 2 * d + 1, r.nextInt(62 * d + 1), 62 * d)) {
        val lab = plus.labeller(plus.unitDepth + s)
        val labels = ordered.flatMap { case (code, run) =>
          (0 until run.size).map { p =>
            val x = run.xs.slice(p * d, p * d + d)
            assert(lab(x).contains((code << s) | EBBursts.path(d, run, p, s)), s"s = $s")
            lab(x).get
          }
        }
        assert(labels == labels.sorted, s"s = $s: the order is the left-right order")
      }
    }
  }

  test("a store built burst by burst equals the store of the pooled points, and every unit's run is sorted once") {
    val r = new Random(Seed + 2)
    for (_ <- 1 to 300) {
      val d = 1 + r.nextInt(4)
      val pts = sample(r, d, 2 + r.nextInt(60))
      val cuts = (Seq(0, pts.length) ++ Seq.fill(r.nextInt(4))(r.nextInt(pts.length))).distinct.sorted
      val bursts = cuts.sliding(2).map { case Seq(a, b) => pts.slice(a, b) }.toSeq
      val one = storeOf(d, Seq(pts))
      val many = storeOf(d, bursts)
      assert(one.keySet == many.keySet)
      for ((u, run) <- one) {
        val m = many(u)
        assert(run.ids.toSeq == m.ids.toSeq && run.keys.toSeq == m.keys.toSeq && run.xs.toSeq == m.xs.toSeq)
        assert((1 until run.size).forall(p => EBBursts.compare(d, run.keys, p - 1, run.ids(p - 1), run.keys, p, run.ids(p)) < 0))
      }
    }
  }

  test("a cube is split at the least depth where no cell holds more than the limit, and its units are its cells") {
    val r = new Random(Seed + 4)
    for (_ <- 1 to 200) {
      val d = 1 + r.nextInt(3)
      val pts = sample(r, d, 2 + r.nextInt(80))
      val sMax = 1 + r.nextInt(12)
      val most = 1L + r.nextInt(20)
      val keyed = pts.map(p => EBBursts.keyOf(p._2))
      val cells = keyed.groupBy(_._1.c).map { case (cv, ks) =>
        cv -> ks.groupBy(k => EBBursts.prefixOf(d, k._2, sMax)).map { case (p, v) => p -> v.length.toLong } }
      val split = EBBursts.chooseSplits(cells, sMax, most)
      for ((cv, s) <- split) {
        val ks = keyed.filter(_._1.c == cv)
        val at = (t: Int) => ks.groupBy(k => EBBursts.prefixOf(d, k._2, t)).values.map(_.length).max
        assert(s == sMax || at(s) <= most, "no cell over the limit at the chosen depth")
        assert(s == 1 || at(s - 1) > most, "the least such depth")
        for ((u, k) <- ks) assert(EBBursts.unitOf(d, u, k, split) == UnitKey(cv, s, EBBursts.prefixOf(d, k, s)))
      }
    }
  }

  test("the tree top-down by range counts equals W(0) of one batch, s* and pi* (tied atoms), after bursts; its splits are its internal nodes") {
    val r = new Random(Seed + 3)
    var failsG = 0
    for (_ <- 1 to 600) {
      val d = 1 + r.nextInt(4)
      val pts = sample(r, d, 2 + r.nextInt(80))
      val plus = plusOf(pts, d)
      val dPrime = 1 + r.nextInt(4 * d + 6)
      val cap = 1L + r.nextInt(pts.length / 3 + 1)
      val cut = r.nextInt(pts.length + 1)
      val cubes = pts.map(p => EBBursts.keyOf(p._2)._1.c).distinct
      val split = // half the samples cut some cubes below the unit scale, at depths up to D'
        if (r.nextBoolean()) cubes.filter(_ => r.nextBoolean()).map(cv => cv -> (1 + r.nextInt(dPrime))).toMap
        else Map.empty[Vector[BigInt], Int]
      val store = storeOf(d, Seq(pts.take(cut), pts.drop(cut)), split)
      val want = walkZero(pts, plus, dPrime, cap)
      val lab = plus.labeller(plus.unitDepth + dPrime)
      if (pts.groupBy(p => lab(p._2).get).values.exists(_.length > cap)) failsG += 1
      val (tree, up, down) = treeCounted(d, plus, store, dPrime, cap)
      assert(tree == want, s"d = $d, D' = $dPrime, cap = $cap, n = ${pts.length}")
      val (iUp, iDown) = internalCounts(tree, plus.unitDepth)
      assert(up + down == iUp + iDown, "every split is one internal node of the tree")
      if (split.isEmpty) assert(up == iUp && down == iDown, "no cube cut: the driver splits above L, the partitions below")
      else assert(up >= iUp, "a cut cube's levels between L and its units are the driver's")
    }
    assert(failsG >= 20, s"(G) failed in only $failsG samples: pi* is not exercised")
  }

  test("the unit order is total and consistent with equality") {
    val r = new Random(Seed + 6)
    val us = Vector.fill(400)(UnitKey(Vector.fill(1 + r.nextInt(2))(BigInt(r.nextInt(5) - 2)), r.nextInt(3), r.nextInt(4).toLong))
    for (a <- us; b <- us) {
      val c = UnitKey.order.compare(a, b)
      assert((c == 0) == (a == b) && Integer.signum(c) == -Integer.signum(UnitKey.order.compare(b, a)))
    }
    val sorted = us.sorted
    assert((1 until sorted.length).forall(i => UnitKey.order.lteq(sorted(i - 1), sorted(i))))
  }

  test("the merge in unit order equals the whole-partition merge on every partition, in unit order, one unit ahead (F1)") {
    val r = new Random(Seed + 5)
    var wide = 0
    for (_ <- 1 to 300) {
      val d = 1 + r.nextInt(4)
      val pts = sample(r, d, 2 + r.nextInt(120))
      val p = 1 + r.nextInt(7)
      val cubes = pts.map(q => EBBursts.keyOf(q._2)._1.c).distinct
      val split =
        if (r.nextBoolean()) cubes.filter(_ => r.nextBoolean()).map(cv => cv -> (1 + r.nextInt(8))).toMap
        else Map.empty[Vector[BigInt], Int]
      val keyed = pts.map { case (id, x) => val (u, k) = EBBursts.keyOf(x); (EBBursts.unitOf(d, u, k, split), (id, k, x)) }
      val cut = r.nextInt(keyed.length + 1)
      // routed by a hash of the unit as UnitPartitioner routes, each partition sorted by unit as the shuffle sorts
      val part = new UnitPartitioner(p, Map.empty)
      def routed(ps: Seq[(UnitKey, EBBursts.Pt)]): IndexedSeq[Seq[(UnitKey, EBBursts.Pt)]] = {
        val by = ps.groupBy(t => part.getPartition(t._1))
        (0 until p).map(i => by.getOrElse(i, Seq.empty).sortBy(_._1))
      }
      val (oldParts, newParts) = (routed(keyed.take(cut)), routed(keyed.drop(cut)))
      for (i <- 0 until p) {
        val old = EBBursts.groupSorted(d, oldParts(i).iterator).toVector
        val fresh = EBBursts.groupSorted(d, newParts(i).iterator).toVector
        if (old.length >= 5) wide += 1
        val a = new Counted(old.iterator)
        val b = new Counted(fresh.iterator)
        val it = EBBursts.mergeAll(d, a, b)
        val got = Vector.newBuilder[(UnitKey, Run)]
        var k = 0
        while (it.hasNext) {
          got += it.next()
          k += 1
          assert(a.taken + b.taken <= 2 * k + 2, "the merge reads at most one unit ahead on each side")
        }
        val out = got.result()
        val units = out.map(_._1)
        assert((1 until units.length).forall(j => UnitKey.order.lt(units(j - 1), units(j))), "strictly in unit order")
        val want = mergeWhole(d, old.iterator, fresh.iterator)
        assert(units.toSet == want.keySet && out.forall { case (u, run) => sameRun(run, want(u)) })
      }
    }
    assert(wide >= 20, s"only $wide partitions held 5 or more old units: the look-ahead bound is not exercised")
  }

  test("the levels above the units built in ranges of the sorted units equal above(), with at most 2 |S| + p (4 D + 1) records") {
    val r = new Random(Seed + 7)
    var boundaryCases = 0
    for (_ <- 1 to 400) {
      val d = 1 + r.nextInt(4)
      val pts = sample(r, d, 2 + r.nextInt(120))
      val plus = plusOf(pts, d)
      val dPrime = 1 + r.nextInt(4 * d + 6)
      val cap = 1L + r.nextInt(pts.length / 3 + 1)
      val cubes = pts.map(q => EBBursts.keyOf(q._2)._1.c).distinct
      val split =
        if (r.nextBoolean()) cubes.filter(_ => r.nextBoolean()).map(cv => cv -> (1 + r.nextInt(dPrime))).toMap
        else Map.empty[Vector[BigInt], Int]
      val store = storeOf(d, Seq(pts), split)
      val labL = plus.labeller(plus.unitDepth)
      val units = store.toVector.map { case (u, run) =>
        val (k, one) = EBBursts.summary(d, run, dPrime)
        val (code, dep, _) = EBBursts.unitCodes(plus, labL, u)
        (code, dep, k, one)
      }.sortBy(_._1)(LabelOps.bigInt.order)
      val (wantLeaves, wantFrontier, wantSplits) = above(units, cap)
      val p = 1 + r.nextInt(8)
      val cuts = (Seq(0, units.length) ++ Seq.fill(p - 1)(r.nextInt(units.length + 1))).sorted
      val ranges = cuts.sliding(2).map { case Seq(a, b) => units.slice(a, b) }.toVector // empty ranges included
      val nb = EBBursts.neighbours(ranges.zipWithIndex.collect { case (us, i) if us.nonEmpty => (i, us.head._1, us.last._1) })
      val parts = ranges.zipWithIndex.flatMap { case (us, i) =>
        if (us.isEmpty) Vector.empty else { val (pv, nx) = nb(i); EBBursts.aboveLocal(us, pv, nx, cap) }
      }
      if (ranges.count(_.nonEmpty) > 1) boundaryCases += 1
      val (leaves, s) = EBBursts.assemble(parts, cap)
      assert(leaves == wantLeaves.sortBy(_._1)(LabelOps.bigInt.order), s"d = $d, p = $p, cap = $cap")
      assert(s.size == wantSplits, "S is above()'s splits")
      assert(units.indices.filter(i => units(i)._2 == 0 || s(units(i)._1 >> 1)) == wantFrontier.sorted,
        "a unit is descended iff its parent is in S")
      val maxDepth = units.map(_._2).max
      assert(parts.length <= 2 * s.size + ranges.count(_.nonEmpty) * (4 * maxDepth + 1), "node parts to the driver")
    }
    assert(boundaryCases >= 40, s"only $boundaryCases samples had two or more nonempty ranges")
  }

  test("the grouping and the merge refuse inputs out of unit order") {
    val u1 = UnitKey(Vector(BigInt(1)))
    val u2 = UnitKey(Vector(BigInt(2)))
    val run = EBBursts.sortRun(1, Seq((0L, Array(0L), Array(1.5))))
    intercept[IllegalArgumentException](EBBursts.mergeAll(1, Iterator((u2, run), (u1, run)), Iterator.empty).toVector)
    intercept[IllegalArgumentException](EBBursts.mergeAll(1, Iterator.empty, Iterator((u2, run), (u1, run))).toVector)
    intercept[IllegalArgumentException](
      EBBursts.groupSorted(1, Iterator((u2, (0L, Array(0L), Array(2.5))), (u1, (1L, Array(0L), Array(1.5))))).toVector)
  }

  test("LPT puts the heaviest unit first and every unit on the least-loaded partition") {
    val us = (1 to 7).map(i => (UnitKey(Vector(BigInt(i))), (8 - i).toLong))
    val m = EBBursts.lpt(us, 3)
    val load = Array.fill(3)(0L)
    us.foreach { case (u, k) => load(m(u)) += k }
    assert(m(us.head._1) == 0 && load.max - load.min <= us.map(_._2).max)
  }
}
