/*
 * SPDX-License-Identifier: Apache-2.0
 * Copyright 2026 The SparkDensityTree Authors
 *
 * EBBursts (design the L1MDE monograph
 * sec. 2-4, 9 step 2): the core of the streaming sorted store (the store, the tree, the counters' listener), no truths;
 * the Spark main is EBBurstsApp.scala; the one-machine references (above, storeOf, treeCounted, internalCounts) live in
 * EBBurstsSpec.scala. What it computes and reports, and the overlay sets under the harness's 122880-byte cap: the README
 * row of README.md, the canonical description (kept short here so the run set fits the cap).
 */
package l1mde.refined

import java.util.concurrent.ConcurrentHashMap
import org.apache.spark.Partitioner
import org.apache.spark.scheduler.{ SparkListener, SparkListenerJobStart, SparkListenerTaskEnd }
import scala.collection.mutable

/** A unit of the store: the unit cube with integer coordinates floor(x_j), or, for a cube split after burst 1, its
  * cell s levels below the cube, prefix the first s Morton bits of the points' keys (s <= 62). Root-free either way. */
final case class UnitKey(c: Vector[BigInt], s: Int = 0, prefix: Long = 0L)

object UnitKey {
  /** A total order on units, consistent with equality: the cube's coordinates lexicographically, then s, then the
    * prefix. Each routed burst is sorted in it by the shuffle and each partition of the store is kept in it, so mergeAll
    * joins them one unit at a time. Any such order serves; this one needs no root. */
  implicit val order: Ordering[UnitKey] = new Ordering[UnitKey] {
    def compare(a: UnitKey, b: UnitKey): Int = {
      var r = Integer.compare(a.c.length, b.c.length)
      var j = 0
      while (r == 0 && j < a.c.length) { r = a.c(j).compare(b.c(j)); j += 1 }
      if (r != 0) r else if (a.s != b.s) Integer.compare(a.s, b.s) else java.lang.Long.compare(a.prefix, b.prefix)
    }
  }
}

/** A node above the units as one range of the sorted units sees it (the driver-in remedy, second step): its code and
  * depth, the count and the number of units (capped at 2) of its part in that range, and, for one unit, whether all its
  * points lie in one depth-D cell. A node whose units all lie in the range is exact; a boundary node, which also holds a
  * unit of a neighbouring range, is a part, summed on the driver. */
final case class NodePart(code: BigInt, depth: Int, count: Long, units: Int, oneCell: Boolean)

/** A unit cube's points in the store's order: ids, keys (62 fraction bits per axis, d per point) and coordinates. */
final case class Run(ids: Array[Long], keys: Array[Long], xs: Array[Double]) {
  def size: Int = ids.length
}

/** The measured side of the cost (Prop-BurstCost's counts): shuffle records and bytes written, and task-result bytes
  * sent to the driver, summed per job group (one group per phase and burst). Read after the listener bus drains. */
final class PhaseMetrics extends SparkListener {
  private val stageGroup = new ConcurrentHashMap[Int, String]()
  val sums = new ConcurrentHashMap[String, Array[Long]]()
  override def onJobStart(e: SparkListenerJobStart): Unit = {
    val g = Option(e.properties).flatMap(p => Option(p.getProperty("spark.jobGroup.id"))).getOrElse("none")
    e.stageIds.foreach(s => stageGroup.put(s, g))
  }
  override def onTaskEnd(e: SparkListenerTaskEnd): Unit = Option(e.taskMetrics).foreach { m =>
    val a = sums.computeIfAbsent(stageGroup.getOrDefault(e.stageId, "none"), (_: String) => new Array[Long](3))
    a.synchronized {
      a(0) += m.shuffleWriteMetrics.recordsWritten
      a(1) += m.shuffleWriteMetrics.bytesWritten
      a(2) += m.resultSize
    }
  }
}

/** Units holding more than cap_1 points at burst 1 by LPT, every other unit by a hash: fixed after burst 1. */
final class UnitPartitioner(val numPartitions: Int, heavy: Map[UnitKey, Int]) extends Partitioner {
  def getPartition(key: Any): Int = {
    val u = key.asInstanceOf[UnitKey]
    heavy.getOrElse(u, Math.floorMod(u.hashCode, numPartitions))
  }
}

object EBBursts {

  type Pt = (Long, Array[Long], Array[Double])

  val Bits = 62
  private val Mask = (BigInt(1) << Bits) - 1

  /** The unit cube of x and its 62-bit fractions, exactly: t = floor(x_j 2^62), the unit floor(t / 2^62), the fraction
    * t mod 2^62. */
  def keyOf(x: Array[Double]): (UnitKey, Array[Long]) = {
    val t = x.map(v => Dyadic.floorScaled(Dyadic.of(v), Bits))
    (UnitKey(t.map(_ >> Bits).toVector), t.map(v => (v & Mask).toLong))
  }

  /** The first s Morton bits of a key (s <= 62): the path of its cell s levels below the unit cube. */
  def prefixOf(d: Int, key: Array[Long], s: Int): Long = {
    var b = 0L
    var t = 0
    while (t < s) { b = (b << 1) | ((key(t % d) >>> (Bits - 1 - t / d)) & 1L); t += 1 }
    b
  }

  /** The unit of a point: its cube, split s levels below when the frozen split map says so. */
  def unitOf(d: Int, cube: UnitKey, key: Array[Long], split: Map[Vector[BigInt], Int]): UnitKey =
    split.get(cube.c) match {
      case Some(s) if s > 0 => UnitKey(cube.c, s, prefixOf(d, key, s))
      case _ => cube
    }

  /** The split depth of each cube that burst 1 fills past `most` points: the least s <= sMax at which no cell s levels
    * below the cube holds more than `most` (sMax if none). counts: per cube, the counts of its cells sMax levels below. */
  def chooseSplits(counts: Map[Vector[BigInt], Map[Long, Long]], sMax: Int, most: Long): Map[Vector[BigInt], Int] =
    counts.map { case (c, cells) =>
      val s = (1 to sMax).find { s =>
        cells.groupBy { case (p, _) => p >>> (sMax - s) }.values.forall(_.values.sum <= most)
      }.getOrElse(sMax)
      c -> s
    }

  /** The store's order of point i of keys a and point k of keys b: the most significant differing fraction bit over all
    * axes (the lowest axis on a tie) decides, which is the Morton order of the paving below the unit; then the id. */
  def compare(d: Int, a: Array[Long], i: Int, ida: Long, b: Array[Long], k: Int, idb: Long): Int = {
    var best = -1
    var bestNlz = 64
    var j = 0
    while (j < d) {
      val x = a(i * d + j) ^ b(k * d + j)
      if (x != 0L) {
        val z = java.lang.Long.numberOfLeadingZeros(x)
        if (z < bestNlz) { bestNlz = z; best = j }
      }
      j += 1
    }
    if (best < 0) java.lang.Long.compare(ida, idb)
    else if (((a(i * d + best) >>> (63 - bestNlz)) & 1L) == 0L) -1 else 1
  }

  def sortRun(d: Int, ps: Seq[Pt]): Run = {
    val s = ps.sortWith((p, q) => compare(d, p._2, 0, p._1, q._2, 0, q._1) < 0)
    Run(s.map(_._1).toArray, s.flatMap(_._2).toArray, s.flatMap(_._3).toArray)
  }

  /** Two sorted runs of one unit into one, in one linear pass. */
  def merge(d: Int, a: Run, b: Run): Run = {
    val n = a.size + b.size
    val ids = new Array[Long](n)
    val keys = new Array[Long](n * d)
    val xs = new Array[Double](n * d)
    var i = 0
    var k = 0
    var o = 0
    while (o < n) {
      val fromA = k >= b.size || (i < a.size && compare(d, a.keys, i, a.ids(i), b.keys, k, b.ids(k)) < 0)
      val (r, p) = if (fromA) (a, i) else (b, k)
      ids(o) = r.ids(p)
      System.arraycopy(r.keys, p * d, keys, o * d, d)
      System.arraycopy(r.xs, p * d, xs, o * d, d)
      if (fromA) i += 1 else k += 1
      o += 1
    }
    Run(ids, keys, xs)
  }

  /** A partition's new points, sorted by unit (the shuffle's sort, repartitionAndSortWithinPartitions), grouped by unit
    * as they stream past, each group sorted into its run: one unit's points in memory at a time. A unit that comes back
    * after a greater one is refused. */
  def groupSorted(d: Int, it: Iterator[(UnitKey, Pt)]): Iterator[(UnitKey, Run)] = new Iterator[(UnitKey, Run)] {
    private val in = it.buffered
    private var last: Option[UnitKey] = None
    def hasNext: Boolean = in.hasNext
    def next(): (UnitKey, Run) = {
      val u = in.head._1
      require(last.forall(UnitKey.order.lt(_, u)), s"EBBursts.groupSorted: unit $u after ${last.get}: not sorted by unit")
      val ps = mutable.ArrayBuffer.empty[Pt]
      while (in.hasNext && in.head._1 == u) ps += in.next()._2
      last = Some(u)
      (u, sortRun(d, ps))
    }
  }

  /** A partition's old runs with its new ones merged in, both sorted by unit, joined one unit at a time: a unit's old run
    * and new run are merged in one linear pass and handed on, so a task holds at most one unit's two runs and their merge
    * (plus one unit read ahead on each side), never the whole partition. The output is in the same order, so the next
    * burst's join holds too. Inputs out of unit order are refused. */
  def mergeAll(d: Int, old: Iterator[(UnitKey, Run)], fresh: Iterator[(UnitKey, Run)]): Iterator[(UnitKey, Run)] =
    new Iterator[(UnitKey, Run)] {
      private val a = old.buffered
      private val b = fresh.buffered
      private var last: Option[UnitKey] = None
      def hasNext: Boolean = a.hasNext || b.hasNext
      def next(): (UnitKey, Run) = {
        val c = if (!a.hasNext) 1 else if (!b.hasNext) -1 else UnitKey.order.compare(a.head._1, b.head._1)
        val out = if (c < 0) a.next() else if (c > 0) b.next() else { val (u, o) = a.next(); (u, merge(d, o, b.next()._2)) }
        require(last.forall(UnitKey.order.lt(_, out._1)), s"EBBursts.mergeAll: unit ${out._1} after ${last.get}: an input is not sorted by unit")
        last = Some(out._1)
        out
      }
    }

  /** Points p and q of the run lie in one cell s levels below the unit (the axes cycle from 0). */
  def sameCell(d: Int, r: Run, p: Int, q: Int, s: Int): Boolean =
    (0 until d).forall { j =>
      val m = s / d + (if (j < s % d) 1 else 0)
      ((r.keys(p * d + j) ^ r.keys(q * d + j)) >>> (Bits - m)) == 0L
    }

  /** The path of point p, s levels below the unit: the low s bits of its heap code. */
  def path(d: Int, r: Run, p: Int, s: Int): BigInt = {
    var b = BigInt(0)
    var t = 0
    while (t < s) {
      b = (b << 1) + ((r.keys(p * d + t % d) >>> (Bits - 1 - t / d)) & 1L)
      t += 1
    }
    b
  }

  /** The leaves holding points below a unit whose parent is split, the unit s0 levels below its cube (code `cube` at
    * depth L): top-down by range counts on its sorted run, one binary search a split; and the number of splits. */
  def below(d: Int, r: Run, cube: BigInt, s0: Int, dPrime: Int, cap: Long): (Vector[(BigInt, Long)], Int) = {
    val out = Vector.newBuilder[(BigInt, Long)]
    var splits = 0
    val st = mutable.ArrayBuffer((s0, 0, r.size)) // (s, lo, hi)
    while (st.nonEmpty) {
      val (s, lo, hi) = st.remove(st.length - 1)
      if (s < dPrime && hi - lo > cap && !sameCell(d, r, lo, hi - 1, dPrime)) {
        splits += 1
        val j = s % d
        val sh = Bits - 1 - s / d
        var a = lo
        var b = hi
        while (a < b) { val m = (a + b) >>> 1; if (((r.keys(m * d + j) >>> sh) & 1L) == 0L) a = m + 1 else b = m }
        if (a < hi) st += ((s + 1, a, hi))
        if (lo < a) st += ((s + 1, lo, a))
      } else out += (((cube << s) | path(d, r, lo, s), (hi - lo).toLong))
    }
    (out.result(), splits)
  }

  /** above (the one-machine reference, in EBBurstsSpec) on one contiguous range of the units in left-right order (the units sorted by LabelOps.bigInt.order and cut
    * into ranges; the driver-in remedy, second step). Top-down from the root as above, except that a node holding the
    * last unit before the range (prev) or the first after it (next) is a boundary node: its count here is a part, so it
    * is always descended. Returns the visited nodes that are not units: each complete node that splits, each boundary
    * node, and their children; at most 1 + 2 (splits here) + 4 D per range, D the deepest unit's depth (L + s_max, the
    * cut cubes' s at most 16), never one record per unit. The range is held whole in the task: O(U_b / p) summaries. */
  def aboveLocal(units: IndexedSeq[(BigInt, Int, Long, Boolean)], prev: Option[BigInt], next: Option[BigInt], cap: Long)
    : Vector[NodePart] = {
    val ends = Seq(prev, next).flatten.map(c => (c, c.bitLength - 1)) // the neighbours and their depths, once per range
    def holdsEnd(v: BigInt, h: Int): Boolean = ends.exists { case (c, du) => du >= h && (c >> (du - h)) == v }
    val pre = units.scanLeft(0L)(_ + _._3)
    val out = Vector.newBuilder[NodePart]
    val st = mutable.ArrayBuffer.empty[(BigInt, Int, Int, Int)] // (code, depth, lo, hi)
    if (units.nonEmpty) st += ((BigInt(1), 0, 0, units.length))
    while (st.nonEmpty) {
      val (v, h, lo, hi) = st.remove(st.length - 1)
      if (!(hi - lo == 1 && h == units(lo)._2)) { // a unit is not a node above the units
        val c = pre(hi) - pre(lo)
        val one = hi - lo == 1 && units(lo)._4
        out += NodePart(v, h, c, math.min(2, hi - lo), one)
        if (holdsEnd(v, h) || (c > cap && !one)) {
          val r = (v << 1) + 1
          var a = lo
          var b = hi
          while (a < b) {
            val m = (a + b) >>> 1
            if ((units(m)._1 >> (units(m)._2 - h - 1)) < r) a = m + 1 else b = m
          }
          if (a < hi) st += ((r, h + 1, a, hi))
          if (lo < a) st += ((v << 1, h + 1, lo, a))
        }
      }
    }
    out.result()
  }

  /** For each nonempty range (index, its first unit's code, its last unit's code): the last unit before it and the first
    * after it, over the nonempty ranges. */
  def neighbours(ends: Seq[(Int, BigInt, BigInt)]): Map[Int, (Option[BigInt], Option[BigInt])] = {
    val e = ends.sortBy(_._1).toVector
    e.indices.map { k =>
      e(k)._1 -> ((if (k > 0) Some(e(k - 1)._3) else None), (if (k + 1 < e.length) Some(e(k + 1)._2) else None))
    }.toMap
  }

  /** The driver's part of the second step: the ranges' parts summed by node; S, the nodes with count over the cap and not
    * one unit all in one depth-D cell (the rule depends on the node alone and S is closed under ancestors, so no order
    * is needed); the leaves above the units, the nodes not in S whose parent is in S, or the root. A unit is descended
    * iff it is the root or its parent is in S. Equal to above on the whole sorted list. */
  def assemble(parts: Seq[NodePart], cap: Long): (Vector[(BigInt, Long)], Set[BigInt]) = {
    val merged = parts.groupBy(_.code).values.map { ps =>
      val n = ps.map(_.units).sum
      NodePart(ps.head.code, ps.head.depth, ps.map(_.count).sum, math.min(2, n), n == 1 && ps.head.oneCell)
    }.toVector
    val s = merged.filter(p => p.count > cap && !(p.units == 1 && p.oneCell)).map(_.code).toSet
    val leaves = merged.filter(p => !s(p.code) && (p.depth == 0 || s(p.code >> 1))).map(p => (p.code, p.count))
    (leaves.sortBy(_._1)(LabelOps.bigInt.order), s)
  }

  /** A unit's depth-L code in R+: along axis j its index floor(x_j) - a_j after sideExp_j bisections. */
  def unitCode(plus: ExactRootBox, labL: ExactLabeller, u: UnitKey): BigInt =
    labL.labelOfIndices(Array.tabulate(plus.dim)(j => u.c(j) - (plus.q(j) << plus.cornerExp(j))))

  /** A unit's code and depth in R+ (its cube's code, extended by the split prefix), and its cube's depth-L code. */
  def unitCodes(plus: ExactRootBox, labL: ExactLabeller, u: UnitKey): (BigInt, Int, BigInt) = {
    val cube = unitCode(plus, labL, u)
    ((cube << u.s) | BigInt(u.prefix), plus.unitDepth + u.s, cube)
  }

  def summary(d: Int, r: Run, dPrime: Int): (Long, Boolean) = (r.size.toLong, sameCell(d, r, 0, r.size - 1, dPrime))

  /** ceil(n^alpha); exact for alpha = 1/2 (the least k with k^2 >= n), where pow may be an ulp off a perfect square. */
  def capOf(n: Long, alpha: Double): Long =
    if (alpha == 0.5) { var k = math.max(0L, math.sqrt(n.toDouble).toLong - 1); while (k * k < n) k += 1; k }
    else math.ceil(math.pow(n.toDouble, alpha)).toLong

  /** LPT: each unit, heaviest first, to the least-loaded partition. */
  def lpt(counts: Seq[(UnitKey, Long)], p: Int): Map[UnitKey, Int] = {
    val load = Array.fill(p)(0L)
    counts.sortBy { case (u, k) => (-k, u.c.mkString(",")) }.map { case (u, k) =>
      val i = load.indices.minBy(load(_))
      load(i) += k
      u -> i
    }.toMap
  }
}
