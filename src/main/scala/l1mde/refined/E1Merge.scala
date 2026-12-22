/*
 * SPDX-License-Identifier: Apache-2.0
 * Copyright 2026 The SparkDensityTree Authors
 *
 * E1a and E1b of the simulation plan (step 3 of the E1 plan
 * on the node): the distributed merge of the refined SparkDensityTree, bit for bit, on the cluster. Overlaid by
 * ias.spark --overlay at src/main/scala/l1mde/refined/E1Merge.scala, beside MergeWalk, Partitioners, Backtrack,
 * Label64 and T4PathStudy (whose leafIndex labels a point).
 *
 * What it does, in the monograph's labels:
 *   points   n points of a 2-d Gaussian mixture (unit Gaussians at (0,0) and (4,4), equal weights), generated ONCE in
 *            genParts partitions, each with its own seeded generator, so the multiset of points does not depend on
 *            the partitioning under test; the root box is [-10,10)^2, fixed (the box from the training points is
 *            B8's, for E1c), points outside it dropped and counted.
 *   labels   the depth-d0 cell of each point under the first-widest scheme (x at odd depths), the count map by
 *            reduceByKey.
 *   depth    B2, light: (G) at depth h iff the count map coarsened to h has no cell above cap = ceil(sqrt n); the least
 *            such h, D^G, by binary search (Lem-Depth: s*_D is the same at every D >= D^G, Rmk-GDepth). The run stops
 *            if (G) fails at d0. The merge runs at D^G and at each extra depth asked for (E3's D^G + 5).
 *   merge    E1a, Lem-Merge (ii) and Thm-Exact's merge part: for each partitioner (range at cutDepth, Cor-Safe (b);
 *            snapped range, the exact-rank cut made on whole depth-delta0 blocks, at its cutDepth <= delta0,
 *            Cor-Safe (c); snapped subtree at its root depth, Cor-Safe (a)) and each number of partitions, the count map is
 *            partitioned with it, sorted within each partition (Safe-2), walked by the streaming W(delta) of
 *            Lem-Merge (iii), collected, and walked again on the driver by W(0), always. The result must equal, bit
 *            for bit, the one-list W(0) on the whole count map and s* read off the counts (Lem-Threshold).
 *   path     E1b: the backtrack path from the merged s* under both rules (BacktrackL64.path), as a hash of its merges;
 *            a function of s*, so equal across runs once E1a is.
 * Output: one JSON line per check, and a compact block between E1A-RESULTS-BEGIN and E1A-RESULTS-END.
 */
package l1mde.refined

import java.security.MessageDigest
import org.apache.spark.sql.SparkSession
import MergeWalk.{ Atom, byLeftEnd }

object E1Merge {

  private def json(fields: (String, Any)*): String =
    fields.map { case (k, v) =>
      val vs = v match {
        case s: String => "\"" + s.replace("\"", "'") + "\""
        case b: Boolean => b.toString
        case x => x.toString
      }
      "\"" + k + "\":" + vs
    }.mkString("{", ",", "}")

  /** SHA-256 of a list of (code, a, b) triples as big-endian longs: a fingerprint for bit-for-bit comparison. */
  def sha256(xs: Iterator[(Long, Long, Long)]): String = {
    val md = MessageDigest.getInstance("SHA-256")
    val buf = java.nio.ByteBuffer.allocate(24)
    xs.foreach { case (a, b, c) => buf.clear(); buf.putLong(a); buf.putLong(b); buf.putLong(c); md.update(buf.array()) }
    md.digest().map(x => "%02x".format(x & 0xff)).mkString
  }
  def atomsHash(xs: Seq[Atom]): String = sha256(xs.iterator.map { case (l, c) => (l.code, c, 0L) })

  def main(args: Array[String]): Unit = {
    val kv = args.flatMap(a => a.split("=", 2) match { case Array(k, v) => Some(k -> v); case _ => None }).toMap
    val n = kv.getOrElse("n", "10000000").toLong
    val seed = kv.getOrElse("seed", "20261111").toLong
    val genParts = kv.getOrElse("genParts", "64").toInt
    val d0 = kv.getOrElse("d0", "40").toInt
    val partsList = kv.getOrElse("parts", "1,2,7,64").split(",").map(_.trim.toInt).toVector
    val partitioners = kv.getOrElse("partitioners", "range,snapped,subtree").split(",").map(_.trim).toVector
    val extra = kv.getOrElse("extra", "5").split(",").map(_.trim).filter(_.nonEmpty).map(_.toInt).toVector
    val maxAtoms = kv.getOrElse("maxAtoms", "3000000").toLong
    require(d0 >= 1 && d0 <= Label64.MaxDepth, s"E1Merge: d0 = $d0 outside 1..${Label64.MaxDepth}")
    val (lo, hi) = (-10.0, 10.0)
    val cap = math.ceil(math.sqrt(n.toDouble)).toLong
    val common = Seq[(String, Any)]("n" -> n, "seed" -> seed, "genParts" -> genParts, "d0" -> d0, "cap" -> cap,
      "box" -> "[-10,10)^2 fixed", "density" -> "gaussmix2 (0,0),(4,4)")

    val spark = SparkSession.builder.appName("E1Merge").getOrCreate()
    val sc = spark.sparkContext
    sc.setLogLevel("WARN")
    val lines = Vector.newBuilder[String]
    def out(fields: (String, Any)*): Unit = { val s = json(fields: _*); println(s); lines += s }
    val t0 = System.nanoTime
    def secs: String = f"${(System.nanoTime - t0) / 1e9}%.1f"

    // points, once; then their depth-d0 codes
    val counts0 = sc.range(0L, n, 1L, genParts).mapPartitionsWithIndex { (idx, it) =>
      val r = new scala.util.Random(seed + 7919L * idx)
      it.flatMap { _ =>
        val shift = if (r.nextBoolean()) 4.0 else 0.0
        val x = r.nextGaussian() + shift
        val y = r.nextGaussian() + shift
        if (x >= lo && x < hi && y >= lo && y < hi)
          Iterator(((1L << d0) | T4PathStudy.leafIndex((x - lo) / (hi - lo), (y - lo) / (hi - lo), 2, d0), 1L))
        else Iterator.empty
      }
    }.reduceByKey(_ + _).cache()
    val kept = counts0.values.fold(0L)(_ + _)
    def maxAt(h: Int): Long = counts0.map { case (c, k) => (c >>> (d0 - h), k) }.reduceByKey(_ + _).values.fold(0L)((x, y) => math.max(x, y))
    val maxD0 = maxAt(d0)
    out((Seq[(String, Any)]("check" -> "points", "kept" -> kept, "dropped" -> (n - kept), "cellsAtD0" -> counts0.count,
      "maxCellAtD0" -> maxD0, "G_at_d0" -> (maxD0 <= cap), "secs" -> secs) ++ common): _*)
    if (maxD0 > cap) {
      out("check" -> "stop", "verdict" -> "SKIP", "reason" -> "(G) fails at d0; raise d0 (B2's relabelling is later work)")
      spark.stop(); return
    }
    var (a, b) = (0, d0) // binary search for the least h with (G)
    while (a < b) { val m = (a + b) / 2; if (maxAt(m) <= cap) b = m else a = m + 1 }
    val dG = a
    out("check" -> "depth", "DG" -> dG, "maxCellAtDG" -> maxAt(dG), "maxCellAtDGminus1" -> (if (dG > 0) maxAt(dG - 1) else -1L),
      "secs" -> secs)

    var allPass = true
    val summary = Vector.newBuilder[String]
    for (depth <- (dG +: extra.map(dG + _)).distinct.filter(_ <= d0)) {
      val atRDD = counts0.map { case (c, k) => (c >>> (d0 - depth), k) }.reduceByKey(_ + _)
        .map { case (c, k) => (Label64(c), k) }.cache()
      val size = atRDD.count
      if (size > maxAtoms) {
        out("check" -> "merge", "depth" -> depth, "verdict" -> "SKIP", "reason" -> s"$size stored labels > maxAtoms $maxAtoms")
      } else {
        val atoms = atRDD.collect.sortBy(_._1)(byLeftEnd).toVector
        val sStar = MergeWalk.thresholdLeaves(atoms, cap)
        val oneList = MergeWalk.walk(atoms.iterator, cap, 0).outputs
        val refOk = oneList == sStar
        val refHash = atomsHash(sStar)
        allPass &&= refOk
        out("check" -> "reference", "depth" -> depth, "storedLabels" -> size, "sStarLeaves" -> sStar.length,
          "oneListEqualsSStar" -> refOk, "sStarTotal" -> sStar.map(_._2).sum, "sha256" -> refHash, "secs" -> secs)

        for (kind <- partitioners; p <- partsList) {
          val (part, delta) = kind match {
            case "range" => Partitioners.range(atoms, p)
            case "snapped" => Partitioners.rangeSnapped(atoms, p)
            case "subtree" => Partitioners.subtree(atoms, p)
            case other => sys.error(s"E1Merge: unknown partitioner $other")
          }
          val cap0 = cap
          val delta0 = delta
          val local = atRDD.partitionBy(part).mapPartitions { it =>
            val xs = it.toVector.sortBy(_._1)(byLeftEnd)
            val r = MergeWalk.walk(xs.iterator, cap0, delta0)
            Iterator((r.outputs, r.highWater, xs.length))
          }.collect
          val collected = local.flatMap(_._1).toVector
          val result = MergeWalk.driver(collected, cap)
          val same = result == Right(sStar)
          val total = result.fold(_ => -1L, _.map(_._2).sum)
          val hash = result.fold(_ => "none", atomsHash)
          val highWater = if (local.isEmpty) 0 else local.map(_._2).max
          val nonEmptyParts = local.count(_._3 > 0)
          val atDelta = collected.exists(_._1.depth == delta)
          val verdict = if (same && total == kept) "PASS" else "FAIL"
          allPass &&= verdict == "PASS"
          out("check" -> "merge", "depth" -> depth, "partitioner" -> kind, "partitions" -> p, "delta" -> delta,
            "nonEmptyPartitions" -> nonEmptyParts, "collectedOutputs" -> collected.length,
            "leaves" -> result.fold(_ => -1, _.length), "total" -> total, "sha256" -> hash, "highWater" -> highWater,
            "outputAtDelta" -> atDelta, "driverRefused" -> result.isLeft, "verdict" -> verdict, "secs" -> secs)
          summary += f"depth $depth%2d $kind%-7s p=$p%2d delta=$delta%2d leaves=${result.fold(_ => -1, _.length)}%6d total=$total%9d hw=$highWater%5d $verdict"
        }

        // E1b: the backtrack path from s*, both rules, as a hash of its merges
        for (rule <- Seq(Backtrack.LeastCount, Backtrack.LeastDifference)) {
          val path = BacktrackL64.path(sStar, rule)
          val h = sha256(path.iterator.map(m => (m.node.code, m.left, m.right)))
          out("check" -> "path", "depth" -> depth, "rule" -> rule.toString, "merges" -> path.length, "sha256" -> h)
          summary += f"depth $depth%2d path ${rule.toString}%-15s merges=${path.length}%6d sha256=${h.take(16)}"
        }
      }
      atRDD.unpersist()
    }

    out("check" -> "E1a", "verdict" -> (if (allPass) "PASS" else "FAIL"), "secs" -> secs)
    println("E1A-RESULTS-BEGIN")
    println(s"n=$n kept=$kept cap=$cap d0=$d0 DG=$dG seed=$seed")
    summary.result().foreach(println)
    println(s"E1a ${if (allPass) "PASS" else "FAIL"} in $secs s")
    println("E1A-RESULTS-END")
    spark.stop()
  }
}
