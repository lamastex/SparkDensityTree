/*
 * SPDX-License-Identifier: Apache-2.0
 * Copyright 2026 The SparkDensityTree Authors
 *
 * The Spark app of EBBursts : main, apart from the core
 * (EBBursts.scala: the store, the tree, the counters' listener) so the Spec's build overlays the core alone. Overlaid at
 * src/main/scala/l1mde/refined/EBBurstsApp.scala, beside EBBursts, EBTruths, ExactLabel, Samplers, L1Evaluator, LabelOps,
 * MergeWalk and Label64; run with --class l1mde.refined.EBBurstsApp. What it runs and reports: EBBursts.scala's header.
 */
package l1mde.refined

import org.apache.spark.rdd.RDD
import org.apache.spark.sql.SparkSession
import org.apache.spark.storage.StorageLevel
import scala.reflect.classTag
import EBBursts._
import EBTruths._

object EBBurstsApp {

  /** The root-cost study's stress truth (bank 38's plan) box:lo:hi, a uniform box (one across a high dyadic boundary);
    * ell:K:mu:s is EBTruths.truth's (checked there), the one parser of it. */
  def stressTruth(spec: String): Option[TestDensity] = spec.split(":") match {
    case Array("box", lo, hi) => Some(new UniformBox(lo.split(",").map(_.toDouble), hi.split(",").map(_.toDouble)))
    case _ => None
  }

  def main(args: Array[String]): Unit = {
    val kv = args.flatMap(a => a.split("=", 2) match { case Array(k, v) => Some(k -> v); case _ => None }).toMap
    val spec = kv.getOrElse("truth", "cross2d:t1")
    val seed = longs(kv, "seed", "20261203").head
    val n0 = longs(kv, "n0", "10000").head
    val steps = kv.getOrElse("steps", "4").toInt
    val c = kv.getOrElse("c", "1").toDouble
    val alpha = kv.getOrElse("alpha", "0.5").toDouble
    val parts = kv.getOrElse("parts", "8").toInt
    val genParts = kv.getOrElse("genParts", "16").toInt
    val draws = longs(kv, "M", "100000").head
    val mcParts = kv.getOrElse("mcParts", "16").toInt
    val atomEvery = longs(kv, "atomEvery", "0").head
    val equal = kv.getOrElse("equal", "false").toBoolean // bursts of n0 each, else N_b = n0 2^b
    val unitMax = longs(kv, "unitMax", "0").head // a cube past this at burst 1 is split; 0: max(cap_1, n_1 / 4p)
    // the root over the units: centred (the centred cube in the common-ancestor encoding, the ruling of
    // 2026-12-03) or Rplus; ExactRootBox.rootOf. The keys below the units do not depend on it. R is refused: the units'
    // codes (EBBursts.unitCode) need sides of at least the unit and an integer corner, which R does not keep
    // (a hull [0.9, 1.1] gives R = [0.75, 1.25); review (3)).
    val root = kv.getOrElse("root", "centred")
    require(root == "centred" || root == "Rplus", s"EBBursts: root=$root (centred or Rplus; R has sub-unit sides)")

    val spark = SparkSession.builder.appName("EBBursts").getOrCreate()
    val sc = spark.sparkContext
    sc.setLogLevel("WARN")
    val pm = new PhaseMetrics
    sc.addSparkListener(pm)
    def phase(name: String): Unit = sc.setJobGroup(name, name)
    val t0 = System.nanoTime
    def secs: String = f"${(System.nanoTime - t0) / 1e9}%.1f"
    def timed[T](body: => T): (T, Double) = { val s = System.nanoTime; val r = body; (r, (System.nanoTime - s) / 1e9) }
    def out(fields: (String, Any)*): Unit = println(json(fields: _*))
    val rows = Vector.newBuilder[String]
    var allPass = true
    val f = stressTruth(spec).getOrElse(truth(spec))
    val d = f.dim
    val atom = Array.fill(d)(0.3)
    def pointOf(id: Long): Array[Double] = if (atomEvery > 0 && id % atomEvery == 0) atom.clone else point(f, seed, id)
    val mcSeed = mix64(seed + 0x5eedL)

    var store: RDD[(UnitKey, Run)] = null
    var part: UnitPartitioner = null
    var split = Map.empty[Vector[BigInt], Int] // frozen after burst 1
    var nOk = 0L
    var nBad = 0L
    var mins = Array.fill(d)(Double.PositiveInfinity)
    var maxs = Array.fill(d)(Double.NegativeInfinity)

    for (b <- 0 to steps) {
      val from = if (equal) b * n0 else if (b == 0) 0L else n0 << (b - 1)
      val to = if (equal) (b + 1) * n0 else n0 << b
      // the store's step: key the new points where they are made, route them, merge them into their units' runs
      phase(s"store-$b")
      val (moved, tStore) = timed {
        val raw = sc.range(from, to, 1L, genParts).map(id => (id, pointOf(id))).persist(StorageLevel.MEMORY_AND_DISK_SER)
        val (ok, bad, lo, hi) = hull(raw.map(_._2), d)
        nOk += ok
        nBad += bad
        mins = Array.tabulate(d)(j => math.min(mins(j), lo(j)))
        maxs = Array.tabulate(d)(j => math.max(maxs(j), hi(j)))
        val fresh = raw.filter(p => finite(p._2)).map { case (id, x) => val (u, k) = keyOf(x); (u, (id, k, x)) }
        if (part == null) {
          // burst 1 fixes the units: a cube past `most` points is cut at the least depth s <= sMax (root-free, at
          // most D'_1) where no cell holds more; then units over cap_1 go by LPT, the rest by a hash. Frozen after.
          val cap1 = capOf(nOk, alpha)
          val most = if (unitMax > 0) unitMax else math.max(cap1, (nOk + 4L * parts - 1) / (4L * parts))
          val sMax = math.min(16, math.ceil(c * math.log(nOk.toDouble) / math.log(2)).toInt)
          val hot = fresh.map(p => (p._1, 1L)).reduceByKey(_ + _).filter(_._2 > most).keys.collect.toSet
          if (hot.nonEmpty) {
            val bHot = sc.broadcast(hot)
            val cells = fresh.filter(p => bHot.value.contains(p._1)) // keyed by UnitKey: no Ordering search
              .map { case (u, (_, k, _)) => (UnitKey(u.c, sMax, prefixOf(d, k, sMax)), 1L) }.reduceByKey(_ + _).collect
            bHot.destroy()
            split = chooseSplits(cells.groupBy(_._1.c).map { case (cv, xs) => cv -> xs.map(t => t._1.prefix -> t._2).toMap },
              sMax, most)
          }
          val sp = split
          val heavy = fresh.map { case (u, (_, k, _)) => (unitOf(d, u, k, sp), 1L) }.reduceByKey(_ + _)
            .filter(_._2 > cap1).collect
          part = new UnitPartitioner(parts, lpt(heavy, parts))
        }
        val sp = split
        // the shuffle sorts each partition's burst by unit (it spills, never holding the partition), so the grouping
        // and the merge into the store, kept in the same order, go one unit at a time (F1)
        val runs = fresh.map { case (u, p) => (unitOf(d, u, p._2, sp), p) }.repartitionAndSortWithinPartitions(part)
          .mapPartitions(it => groupSorted(d, it), preservesPartitioning = true)
        val next =
          if (store == null) runs
          else store.zipPartitions(runs, preservesPartitioning = true)((a, n) => mergeAll(d, a, n))
        next.persist(StorageLevel.MEMORY_AND_DISK_SER)
        next.count()
        if (store != null) store.unpersist()
        raw.unpersist()
        store = next
        ok
      }

      val n = nOk
      val (plus, kK, aDepth) = ExactRootBox.rootOf(root, mins, maxs) // every side at least the unit, as R+
      val cap = capOf(n, alpha)
      val dPrime = math.ceil(c * math.log(n.toDouble) / math.log(2)).toInt
      require(dPrime <= Bits * d, s"EBBursts: D' = $dPrime is past the key's ${Bits * d} levels")
      // the tree: the driver's levels from the unit counts, then each partition's descent below its units
      phase(s"tree-$b")
      // toDriver counts the node parts only; the driver also gets the rangeEnds records and the sort's RangePartitioner
      // sketch (a separate sampling pass over the summaries, about 20 codes per range), all inside tree-b's result bytes
      val ((tree, nUnits, nFrontier, maxRun, inUp, inDown, toDriver, rangeEnds), tTree) = timed {
        // the executors label the units under the current root (the driver-in remedy, first step) and sort the compact
        // summaries by the left-right order into ranges; each range builds its part of the levels above the units, and
        // the driver sums the boundary nodes' parts (second step): O(|I_b| + p D) records reach it, never one per unit
        val bPlus = sc.broadcast(plus)
        val summ = store.mapPartitions { it =>
          val p = bPlus.value
          val labL = p.labeller(p.unitDepth)
          it.map { case (u, r) =>
            val (k, one) = summary(d, r, dPrime)
            val (code, dep, _) = unitCodes(p, labL, u)
            (code, dep, k, one)
          }
        }.sortBy(_._1, ascending = true, numPartitions = parts)(LabelOps.bigInt.order, classTag[BigInt])
          .persist(StorageLevel.MEMORY_AND_DISK)
        val ends = summ.mapPartitionsWithIndex { (i, it) =>
          if (!it.hasNext) Iterator.empty
          else {
            val first = it.next()
            var last = first
            var units = 1L
            var most = first._3
            it.foreach { t => last = t; units += 1; most = math.max(most, t._3) }
            Iterator((i, first._1, last._1, units, most))
          }
        }.collect
        require(ends.nonEmpty, "EBBursts: an empty store has no tree") // N = 0; a lone root unit gives no node parts
        val bNb = sc.broadcast(neighbours(ends.map(e => (e._1, e._2, e._3))))
        val nodeParts = summ.mapPartitionsWithIndex { (i, it) =>
          val us = it.toVector
          if (us.isEmpty) Iterator.empty else { val (pv, nx) = bNb.value(i); aboveLocal(us, pv, nx, cap).iterator }
        }.collect
        summ.unpersist()
        val (upper, splitNodes) = assemble(nodeParts, cap)
        val bS = sc.broadcast(splitNodes)
        val lower = store.mapPartitions { it =>
          val p = bPlus.value
          val labL = p.labeller(p.unitDepth)
          val s = bS.value
          it.flatMap { case (u, r) =>
            val (code, dep, cube) = unitCodes(p, labL, u)
            if (dep == 0 || s.contains(code >> 1)) Iterator(below(d, r, cube, u.s, dPrime, cap)) else Iterator.empty
          }
        }.collect
        bS.destroy()
        bNb.destroy()
        bPlus.destroy()
        ((upper ++ lower.flatMap(_._1)).sortBy(_._1)(LabelOps.bigInt.order), ends.map(_._4).sum, lower.length,
          ends.map(_._5).max, splitNodes.size, lower.map(_._2).sum, nodeParts.length, ends.length)
      }
      // the reference: one batch on the pooled sample, from scratch
      phase(s"batch-$b")
      val ((ref, maxAtom, sameBox), tBatch) = timed {
        val batch = sc.range(0L, to, 1L, genParts).map(pointOf)
        val (ok2, _, lo2, hi2) = hull(batch, d)
        val plus2 = ExactRootBox.rootOf(root, lo2, hi2)._1
        val lab = plus2.labeller(plus2.unitDepth + dPrime)
        val atoms = batch.filter(finite).flatMap(x => lab(x).map(l => (l, 1L))).reduceByKey(_ + _)
          .persist(StorageLevel.MEMORY_AND_DISK_SER)
        val mx = atoms.map(_._2).fold(0L)(math.max)
        val w = atoms.sortByKey(ascending = true, numPartitions = 1)
          .mapPartitions(it => MergeWalk.walk(it, cap, 0).outputs.iterator).collect.toVector
        atoms.unpersist()
        (w, mx, plus2 == plus && ok2 == n)
      }
      val same = sameBox && tree == ref
      allPass &&= same
      phase(s"mc-$b")
      val l1 =
        if (atomEvery > 0) None
        else Some(monteCarloL1(sc, f, LeafHistogram.fromCounts(plus, tree.toMap, n), false, mcSeed, draws, mcParts)._1)
      // the counts Prop-BurstCost predicts (after the timings, so they cost no timed work)
      phase(s"stats-$b")
      val maxPart = store.mapPartitions(it => Iterator(it.map(_._2.size.toLong).sum)).collect.max
      val storeBytes = sc.getRDDStorageInfo.find(_.id == store.id).map(i => i.memSize + i.diskSize).getOrElse(-1L)
      // the occupied unit cubes' extremes per axis and the root's side exponents: Prop-RootCost's g_j and sigma_j
      val kmin = mins.map(ExactRootBox.unitIndex).mkString(",")
      val kmax = maxs.map(ExactRootBox.unitIndex).mkString(",")
      out("check" -> "burst", "truth" -> spec, "seed" -> seed, "b" -> b, "N" -> n, "moved" -> moved, "nonFinite" -> nBad,
        "root" -> root, "K" -> kK, "aDepth" -> aDepth, "L" -> plus.unitDepth, "kmin" -> kmin, "kmax" -> kmax,
        "sideExp" -> plus.sideExp.mkString(","), "dPrime" -> dPrime, "cap" -> cap, "units" -> nUnits, "descended" -> nFrontier,
        "internalAbove" -> inUp, "internalBelow" -> inDown, "toDriver" -> toDriver, "rangeEnds" -> rangeEnds, "maxRun" -> maxRun,
        "maxPartition" -> maxPart,
        "splitCubes" -> split.size, "splitDepthMax" -> (if (split.isEmpty) 0 else split.values.max),
        "storeBytes" -> storeBytes, "leaves" -> tree.length, "G" -> (maxAtom <= cap), "sameAsOneBatch" -> same,
        "L1" -> l1.map(_.mean).getOrElse(-1.0), "se" -> l1.map(_.stdErr).getOrElse(-1.0),
        "storeSecs" -> tStore, "treeSecs" -> tTree, "batchSecs" -> tBatch, "secs" -> secs)
      rows += f"$spec%-14s $root%-7s b=$b%2d N=$n%9d K=$kK%3d |A|=$aDepth%3d L=${plus.unitDepth}%3d D'=$dPrime%3d cap=$cap%6d units=$nUnits%8d " +
        f"I=${inUp + inDown}%7d toDriver=$toDriver%7d leaves=${tree.length}%7d maxRun=$maxRun%8d G=${maxAtom <= cap}%-5s " +
        f"same=${if (same) "PASS" else "FAIL"} store=$tStore%.1fs tree=$tTree%.1fs batch=$tBatch%.1fs " +
        f"L1=${l1.map(_.mean).getOrElse(-1.0)}%.5f Iup=$inUp kmin=$kmin kmax=$kmax"
    }

    sc.clearJobGroup()
    Thread.sleep(5000) // let the listener bus drain the last task-end events
    val groups = pm.sums.keySet.toArray(new Array[String](0)).sorted
    for (g <- groups) {
      val a = pm.sums.get(g)
      out("check" -> "phase", "phase" -> g, "shuffleRecords" -> a(0), "shuffleBytes" -> a(1), "resultBytes" -> a(2))
      rows += f"phase $g%-10s shuffle records=${a(0)}%10d bytes=${a(1)}%12d  to driver bytes=${a(2)}%10d"
    }
    out("check" -> "EBBursts", "verdict" -> (if (allPass) "PASS" else "FAIL"), "secs" -> secs)
    println("EB-RESULTS-BEGIN")
    rows.result().foreach(println)
    println(s"EBBursts ${if (allPass) "PASS" else "FAIL"} in $secs s")
    println("EB-RESULTS-END")
    spark.stop()
    if (!allPass) System.exit(1)
  }
}
