/*
 * SPDX-License-Identifier: Apache-2.0
 * Copyright 2026 The SparkDensityTree Authors
 *
 * Tests of B3's partitioners , step 2 of the E1 plan.
 * Overlaid at src/test/scala/l1mde/refined/PartitionersSpec.scala. In the monograph's labels:
 *   the record-rank range cut: p contiguous runs, in order, covering the labels, each of floor(L/p) or ceil(L/p)
 *     records; the generic exact-rank cut on the counts (the point rank) within one label's count of N/p.
 *   Cor-Safe (b): range partitioning is safe (Safe-1, by brute force) at cutDepth = 1 + max |c_i|, and is not at
 *     cutDepth - 1 whenever two runs are nonempty: the least safe depth limit. The Spark partitioner sends each label
 *     to its run.
 *   Cor-Safe (a), (c): the snapped subtree partitioner is safe at its root depth delta0; its LPT on the roots' records
 *     holds at most L/p + (1 - 1/p) r_max records a partition.
 *   Thm-LPT: the LPT makespan is within (4/3 - 1/(3p)) of the best, against brute force at up to 8 roots and 3
 *     partitions.
 *   Lem-Merge (ii) through both partitioners: the local streaming walks at their depth limits, then the driver walk,
 *     return s*, for p = 1, 2, 7 and 64, empty partitions included.
 */
package l1mde.refined

import org.scalatest.FunSuite
import scala.util.Random
import MergeWalk.{ Atom, byLeftEnd }

class PartitionersSpec extends FunSuite {

  /** Distinct depth-d cells with counts in [1, cap], in left-right order: stored labels under (G). */
  private def randomCells(r: Random, d: Int, maxCells: Int, cap: Long): Vector[Atom] = {
    val m = 1 + r.nextInt(maxCells)
    val codes = Iterator.continually((1L << d) + (r.nextLong() & Long.MaxValue) % (1L << d)).take(4 * m)
      .toVector.distinct.take(m)
    codes.map(Label64(_)).sortBy(identity)(byLeftEnd).map(l => (l, 1L + (r.nextLong() & Long.MaxValue) % cap))
  }

  private def bucket(atoms: Vector[Atom], part: Label64 => Int, p: Int): Vector[Vector[Atom]] = {
    val b = Vector.fill(p)(Vector.newBuilder[Atom])
    atoms.foreach(a => b(part(a._1)) += a)
    b.map(_.result().sortBy(_._1)(byLeftEnd))
  }

  test("the record-rank range cut: p contiguous runs in order, each of floor(L / p) or ceil(L / p) records") {
    val r = new Random(51)
    for (_ <- 1 to 600) {
      val cells = randomCells(r, 10, 200, 30L)
      val p = 1 + r.nextInt(8)
      val runs = Partitioners.rangeRuns(cells, p)
      assert(runs.length == p)
      assert(runs.flatten == cells)
      val l = cells.length
      runs.foreach { run => assert(run.length == l / p || run.length == (l + p - 1) / p, s"run of ${run.length} at L $l, p $p") }
      // the generic cut on the counts is the point rank: each run within one label's count of N / p
      val pts = 0 +: Partitioners.rangeCuts(cells.map(_._2), p) :+ l
      val total = cells.map(_._2).sum
      val maxc = cells.map(_._2).max
      pts.sliding(2).foreach { case Seq(a, b) =>
        assert(math.abs(cells.slice(a, b).map(_._2).sum * p - total) <= p * maxc, s"unbalanced point-rank run at p $p")
      }
    }
  }

  test("Cor-Safe (b): range is safe at cutDepth and not at cutDepth - 1 when two runs are nonempty") {
    val r = new Random(52)
    var unsafeSeen = 0
    for (_ <- 1 to 600) {
      val cells = randomCells(r, 10, 200, 30L)
      val p = 1 + r.nextInt(8)
      val (part, delta) = Partitioners.range(cells, p)
      val runs = Partitioners.rangeRuns(cells, p)
      runs.zipWithIndex.foreach { case (run, k) => run.foreach(a => assert(part.getPartition(a._1) == k)) }
      assert(part.numPartitions == p)
      assert(Partitioners.isSafe(cells, l => part.getPartition(l), delta), s"unsafe at cutDepth $delta, p $p")
      if (runs.count(_.nonEmpty) >= 2) {
        assert(!Partitioners.isSafe(cells, l => part.getPartition(l), delta - 1), s"safe below cutDepth $delta")
        unsafeSeen += 1
      } else assert(delta == 0)
    }
    assert(unsafeSeen > 100)
  }

  test("the range partitioner has no sentinel: the rightmost depth-62 cell (left end 2^63 - 1) goes to its own run") {
    val cells = Vector((Label64(Long.MaxValue - 1L), 1L), (Label64(Long.MaxValue), 1L))
    assert(cells.forall(_._1.depth == 62) && MergeWalk.leftEnd(cells(1)._1) == Long.MaxValue)
    val (part, _) = Partitioners.range(cells, 4)
    val runs = Partitioners.rangeRuns(cells, 4)
    assert(runs.map(_.length) == Vector(1, 0, 1, 0))
    assert(part.getPartition(cells(0)._1) == 0 && part.getPartition(cells(1)._1) == 2)
  }

  test("Cor-Safe (c): snapped range runs keep every depth-delta0 block whole, balance records within a block, safe at cutDepth <= delta0") {
    val r = new Random(56)
    for (_ <- 1 to 600) {
      val cells = randomCells(r, 10, 200, 30L)
      val p = 1 + r.nextInt(8)
      val (runs, delta0) = Partitioners.rangeSnappedRuns(cells, p)
      val (part, delta) = Partitioners.rangeSnapped(cells, p)
      assert(runs.length == p && runs.flatten == cells)
      assert(delta <= delta0, s"cutDepth $delta above the snap depth $delta0")
      val blockOf = runs.zipWithIndex.flatMap { case (run, k) => run.map(a => (a._1.truncate(delta0).code, k)) }
      assert(blockOf.groupBy(_._1).values.forall(_.map(_._2).distinct.length == 1), "a depth-delta0 block split")
      val l = cells.length
      val maxBlock = cells.groupBy(_._1.truncate(delta0).code).values.map(_.length).max
      runs.foreach { run => assert(math.abs(run.length * p - l) <= p * maxBlock, s"unbalanced snapped run at p $p") }
      runs.zipWithIndex.foreach { case (run, k) => run.foreach(a => assert(part.getPartition(a._1) == k)) }
      assert(Partitioners.isSafe(cells, l => part.getPartition(l), delta))
    }
  }

  test("Cor-Safe (a), (c): the snapped subtree partitioner is safe at its root depth, and LPT on records holds at most L / p + (1 - 1/p) r_max records a partition") {
    val r = new Random(53)
    for (_ <- 1 to 600) {
      val cells = randomCells(r, 10, 200, 30L)
      val p = 1 + r.nextInt(8)
      val (part, delta0) = Partitioners.subtree(cells, p)
      assert(delta0 <= 10)
      assert(part.numPartitions == p)
      cells.foreach(a => assert(part.getPartition(a._1) == part.assign(a._1.truncate(delta0).code)))
      assert(Partitioners.isSafe(cells, l => part.getPartition(l), delta0))
      val load = Array.fill(p)(0L)
      cells.foreach(a => load(part.getPartition(a._1)) += 1L)
      val rMax = cells.groupBy(_._1.truncate(delta0).code).values.map(_.length).max
      assert(load.max * p <= cells.length + (p - 1) * rMax, s"records ${load.mkString(",")} at p $p, r_max $rMax")
    }
  }

  test("Thm-LPT: the LPT makespan is within (4/3 - 1/(3p)) of the best, against brute force") {
    val r = new Random(54)
    for (_ <- 1 to 300) {
      val k = 1 + r.nextInt(8)
      val p = 1 + r.nextInt(3)
      val weights = (0 until k).map(i => (i.toLong, 1L + r.nextInt(50).toLong))
      def best(i: Int, load: Vector[Long]): Long =
        if (i == k) load.max else (0 until p).map(j => best(i + 1, load.updated(j, load(j) + weights(i)._2))).min
      val opt = best(0, Vector.fill(p)(0L))
      val got = Partitioners.makespan(weights, Partitioners.lpt(weights, p), p)
      assert(got * 3 * p <= (4 * p - 1) * opt, s"LPT $got against best $opt at p $p on $weights")
    }
  }

  test("Lem-Merge (ii) through range, snapped range and subtree: local walks then the driver walk return s*, p = 1, 2, 7, 64") {
    val r = new Random(55)
    for (_ <- 1 to 300; p <- Seq(1, 2, 7, 64)) {
      val cap = 1L + r.nextInt(30)
      val cells = randomCells(r, 12, 300, cap)
      val expected = Right(MergeWalk.thresholdLeaves(cells, cap))
      val (rp, rDelta) = Partitioners.range(cells, p)
      val rParts = bucket(cells, l => rp.getPartition(l), p)
      assert(MergeWalk.driver(rParts.flatMap(x => MergeWalk.walk(x.iterator, cap, rDelta).outputs), cap) == expected,
        s"range, p $p, delta $rDelta")
      val (np, nDelta) = Partitioners.rangeSnapped(cells, p)
      val nParts = bucket(cells, l => np.getPartition(l), p)
      assert(MergeWalk.driver(nParts.flatMap(x => MergeWalk.walk(x.iterator, cap, nDelta).outputs), cap) == expected,
        s"snapped range, p $p, delta $nDelta")
      val (sp, sDelta) = Partitioners.subtree(cells, p)
      val sParts = bucket(cells, l => sp.getPartition(l), p)
      assert(MergeWalk.driver(sParts.flatMap(x => MergeWalk.walk(x.iterator, cap, sDelta).outputs), cap) == expected,
        s"subtree, p $p, delta $sDelta")
    }
  }
}
