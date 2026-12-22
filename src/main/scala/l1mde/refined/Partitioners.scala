/*
 * SPDX-License-Identifier: Apache-2.0
 * Copyright 2026 The SparkDensityTree Authors
 *
 * B3 of the refined SparkDensityTree : the two partitioners
 * of E1a, each with the depth limit that makes it safe (Dfn-Safe, Cor-Safe). Overlaid by ias.spark --overlay at
 * src/main/scala/l1mde/refined/Partitioners.scala, beside MergeWalk.scala.
 *
 *   range     the stored labels in left-right order cut into p contiguous runs balanced by the exact rank of the
 *             RECORDS (the record rank, beta = 1): run k starts at index ceil(k L / p), L the number of stored labels,
 *             so each run holds floor(L / p) or ceil(L / p) records; the merge's work is per record, so the record
 *             rank balances it (the point rank, a cut on the counts' prefix sums, left a run of many light records
 *             beside one of few heavy ones); empty runs only when L < p. Its depth limit is
 *             cutDepth = 1 + max |c_i| over the boundaries between consecutive nonempty runs, c_i the join of the
 *             labels on either side, and 0 with one nonempty run: the least safe depth limit (Cor-Safe (b)).
 *   subtree   roots at one depth delta0 (snapped, Cor-Safe (c)): the shallowest depth, at most the stored labels'
 *             least depth, with at least 4p nonempty nodes; the roots are assigned to partitions by LPT on their
 *             RECORDS, the stored labels below each (heaviest first, each to the least loaded partition, ties by heap
 *             code and partition index), as the range cut balances records: whose makespan is within (4/3 - 1/(3p))
 *             of the best (Graham 1969; the monograph's Thm-LPT, weight-generic) and at most L / p + (1 - 1/p) r_max
 *             records, r_max the most records below one root. The partition of a label is a function of its
 *             depth-delta0 ancestor, so delta0 is safe (Cor-Safe (a)).
 *
 * The full SubtreePartition of A.9 (weighted roots of several depths, FindSubtree's probes) is later work with U4;
 * the snapped form is the one the E1 plan names for the first E1a run.
 */
package l1mde.refined

import org.apache.spark.Partitioner
import MergeWalk.{ Atom, leftEnd }

object Partitioners {

  /** The first index of each run k = 1..p-1 of the exact-rank cut of any weights: the least i with
    * p * (weights(0) + ... + weights(i-1)) >= k * W, W their sum. Non-decreasing; equal entries are empty runs. With unit
    * weights (one per record) it is ceil(k L / p), the record rank; with the counts, the point rank. */
  def rangeCuts(weights: IndexedSeq[Long], p: Int): Vector[Int] = {
    require(p >= 1, s"Partitioners: $p partitions")
    val total = weights.sum
    val cum = weights.scanLeft(0L)(_ + _) // cum(i) = weights(0) + ... + weights(i-1)
    (1 until p).map { k =>
      val target = BigInt(k) * BigInt(total)
      cum.indexWhere(c => BigInt(c) * BigInt(p) >= target) match {
        case -1 => weights.length
        case i => i
      }
    }.toVector
  }

  /** The runs of the record-rank cut, p of them, empty ones included. */
  def rangeRuns(atoms: IndexedSeq[Atom], p: Int): Vector[Vector[Atom]] = {
    val cuts = 0 +: rangeCuts(atoms.map(_ => 1L), p) :+ atoms.length
    cuts.sliding(2).map { case Seq(a, b) => atoms.slice(a, b).toVector }.toVector
  }

  /** Cor-Safe (b): the least safe depth limit of contiguous runs. Any label type: the harness cuts BigInt runs. */
  def cutDepth[L](runs: Seq[Seq[(L, Long)]])(implicit ops: LabelOps[L]): Int = {
    val nonEmpty = runs.filter(_.nonEmpty)
    if (nonEmpty.length <= 1) 0
    else 1 + nonEmpty.sliding(2).map { case Seq(x, y) => ops.depth(ops.join(x.last._1, y.head._1)) }.max
  }

  /** Spark's view of a range cut: the left end of the first label of each run k >= 1 that starts at a label (runs that
    * start past the last label are empty and come last, so they need no bound). A label goes to the number of bounds
    * at or below its left end, so empty runs receive nothing. No sentinel value: every left end, including the
    * rightmost depth-62 cell's 2^63 - 1, is a possible label. */
  final class RangeLabelPartitioner(val bounds: Array[Long], val parts: Int) extends Partitioner {
    require(bounds.length < parts, s"Partitioners: ${bounds.length} bounds for $parts partitions")
    def numPartitions: Int = parts
    def getPartition(key: Any): Int = {
      val x = leftEnd(key.asInstanceOf[Label64])
      var lo = 0
      var hi = bounds.length // the answer is the number of bounds <= x, found by binary search
      while (lo < hi) { val mid = (lo + hi) >>> 1; if (bounds(mid) <= x) lo = mid + 1 else hi = mid }
      lo
    }
    override def equals(o: Any): Boolean = o match {
      case r: RangeLabelPartitioner => r.parts == parts && java.util.Arrays.equals(r.bounds, bounds)
      case _ => false
    }
    override def hashCode: Int = 31 * java.util.Arrays.hashCode(bounds) + parts
  }

  /** The record-rank range partitioner of a left-right sorted count map with its depth limit. */
  def range(atoms: IndexedSeq[Atom], p: Int): (RangeLabelPartitioner, Int) = {
    val cuts = rangeCuts(atoms.map(_ => 1L), p)
    val bounds = cuts.filter(_ < atoms.length).map(i => leftEnd(atoms(i)._1)).toArray
    (new RangeLabelPartitioner(bounds, p), cutDepth(rangeRuns(atoms, p)))
  }

  /** Snapped range runs (Cor-Safe (c)): the labels grouped into the blocks of their depth-delta0 ancestors (consecutive
    * in left-right order, Prop-Block (vi)), and the record-rank cut made on the blocks weighted by their records, so
    * every boundary falls between two depth-delta0 blocks and each run is within one block's records of L / p. delta0
    * as for subtree. */
  def rangeSnappedRuns(atoms: IndexedSeq[Atom], p: Int): (Vector[Vector[Atom]], Int) = {
    val delta0 = snapDepth(atoms, p)
    val blocks = Vector.newBuilder[Vector[Atom]]
    var cur = Vector.newBuilder[Atom]
    var curKey = -1L
    atoms.foreach { a =>
      val key = a._1.truncate(delta0).code
      if (key != curKey && curKey != -1L) { blocks += cur.result(); cur = Vector.newBuilder[Atom] }
      cur += a
      curKey = key
    }
    if (curKey != -1L) blocks += cur.result()
    val bs = blocks.result()
    val cuts = 0 +: rangeCuts(bs.map(_.length.toLong), p) :+ bs.length
    (cuts.sliding(2).map { case Seq(i, j) => bs.slice(i, j).flatten }.toVector, delta0)
  }

  /** The snapped range partitioner with its depth limit: the least safe one of its runs, cutDepth, which is at most
    * delta0 (Cor-Safe (c)). */
  def rangeSnapped(atoms: IndexedSeq[Atom], p: Int): (RangeLabelPartitioner, Int) = {
    val (runs, _) = rangeSnappedRuns(atoms, p)
    val starts = runs.scanLeft(0)(_ + _.length).tail.dropRight(1) // the first index of runs 1..p-1
    val bounds = starts.filter(_ < atoms.length).map(i => leftEnd(atoms(i)._1)).toArray
    (new RangeLabelPartitioner(bounds, p), cutDepth(runs))
  }

  /** LPT: weights sorted heaviest first (ties by the key given), each to the least loaded partition (ties by index). */
  def lpt(weights: IndexedSeq[(Long, Long)], p: Int): Map[Long, Int] = {
    require(p >= 1, s"Partitioners: $p partitions")
    val load = Array.fill(p)(0L)
    weights.sortBy { case (key, w) => (-w, key) }.map { case (key, w) =>
      val j = load.indices.minBy(i => (load(i), i))
      load(j) += w
      key -> j
    }.toMap
  }

  /** The makespan of an assignment. */
  def makespan(weights: IndexedSeq[(Long, Long)], assign: Map[Long, Int], p: Int): Long = {
    val load = Array.fill(p)(0L)
    weights.foreach { case (key, w) => load(assign(key)) += w }
    load.max
  }

  /** The shallowest depth, at most the least stored depth, with at least 4p nonempty nodes. */
  def snapDepth(atoms: Seq[Atom], p: Int): Int = {
    val minDepth = atoms.map(_._1.depth).min
    (0 to minDepth).find(h => atoms.map(_._1.truncate(h).code).distinct.length >= 4 * p).getOrElse(minDepth)
  }

  /** Spark's view of the snapped subtree partitioner: a label goes where its depth-delta0 ancestor was assigned. */
  final class SubtreeLabelPartitioner(val delta0: Int, val assign: Map[Long, Int], val parts: Int) extends Partitioner {
    def numPartitions: Int = parts
    def getPartition(key: Any): Int = {
      val root = key.asInstanceOf[Label64].truncate(delta0).code
      assign.getOrElse(root, sys.error(s"Partitioners: no root assigned for $key at depth $delta0"))
    }
    override def equals(o: Any): Boolean = o match {
      case s: SubtreeLabelPartitioner => s.delta0 == delta0 && s.assign == assign && s.parts == parts
      case _ => false
    }
    override def hashCode: Int = (delta0, assign, parts).hashCode
  }

  /** The snapped subtree partitioner with its depth limit delta0: the roots weighted by their records. */
  def subtree(atoms: Seq[Atom], p: Int): (SubtreeLabelPartitioner, Int) = {
    val delta0 = snapDepth(atoms, p)
    val roots = atoms.groupBy(_._1.truncate(delta0).code).map { case (c, xs) => (c, xs.length.toLong) }.toVector
    (new SubtreeLabelPartitioner(delta0, lpt(roots, p), p), delta0)
  }

  /** (Safe-1) by brute force: for every node u of depth at least delta, all stored labels below u go to one partition.
    * It suffices to check the nodes of depth exactly delta, since a deeper u's labels lie below u's depth-delta
    * ancestor, and a node strictly below a stored label holds no other one. */
  def isSafe(atoms: Seq[Atom], part: Label64 => Int, delta: Int): Boolean =
    atoms.groupBy(_._1.truncate(delta).code).values.forall(xs => xs.map(a => part(a._1)).distinct.length == 1)
}
