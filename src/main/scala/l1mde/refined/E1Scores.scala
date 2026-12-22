/*
 * SPDX-License-Identifier: Apache-2.0
 * Copyright 2026 The SparkDensityTree Authors
 *
 * E1c of the simulation plan (the E1c plan on the node): the
 * whole pipeline of A.7 on the cluster, the selection included, bit for bit across partitionings. Overlaid by ias.spark
 * --overlay at src/main/scala/l1mde/refined/E1Scores.scala, beside Selection, MergeWalk, Partitioners, Backtrack,
 * Label64 and T4PathStudy.
 *
 *   Phase 0  n points of the 2-d Gaussian mixture, each a function of (seed, its id) alone (SplitMix64 and Box-Muller),
 *            so neither the points nor the split depend on any partitioning; the side by Selection.isValidation (B8).
 *   Phase 1  the root box from the TRAINING points only: the square on the longer side of their hull, so the
 *            first-widest scheme is the x-first interleave; validation points outside it are counted in phin only.
 *   Phase 2  depth-d0 labels of the training points, the count map, D^G by binary search (cap = ceil(sqrt n')).
 *   Phase 3  the merge at D^G under each partitioner and number of partitions, each checked against s* off the counts.
 *   Phase 4  kappa*: the validation labels at D^G, spread over q partitions by a hash of their id (shuffled), located
 *            in s* (Thm-DSSC (iv)), counted per partition and combined by treeAggregate, each partition's map once
 *            (Thm-DSSC (E)); then the gap search on the driver for both backtrack rules (SelectionL64.gapSearch), with
 *            Dbar fixed from |P| and phin. E1c PASS when every merge gives the same s*, every q the same kappa*, and
 *            every q the same search: the same rounds, the same exact score of every scored state, the same theta_hat.
 */
package l1mde.refined

import java.security.MessageDigest
import org.apache.spark.sql.SparkSession
import org.apache.spark.HashPartitioner
import MergeWalk.{ Atom, byLeftEnd }

object E1Scores {

  private def json(fields: (String, Any)*): String =
    fields.map { case (k, v) =>
      val vs = v match {
        case s: String => "\"" + s.replace("\"", "'") + "\""
        case b: Boolean => b.toString
        case x => x.toString
      }
      "\"" + k + "\":" + vs
    }.mkString("{", ",", "}")

  def sha(s: String): String =
    MessageDigest.getInstance("SHA-256").digest(s.getBytes("UTF-8")).map(x => "%02x".format(x & 0xff)).mkString

  private def unit(z: Long): Double = (z >>> 11) * (1.0 / (1L << 53))

  /** The point with this id: (x, y) of the mixture of unit Gaussians at (0,0) and (4,4), from (seed, id) alone. */
  def point(seed: Long, id: Long): (Double, Double) = {
    val base = Selection.mix64(seed ^ Selection.mix64(id))
    val u1 = 1.0 - unit(Selection.mix64(base + 1)); val u2 = unit(Selection.mix64(base + 2))
    val r = math.sqrt(-2.0 * math.log(u1))
    val shift = if ((Selection.mix64(base + 3) & 1L) == 1L) 4.0 else 0.0
    (r * math.cos(2 * math.Pi * u2) + shift, r * math.sin(2 * math.Pi * u2) + shift)
  }

  def main(args: Array[String]): Unit = {
    val kv = args.flatMap(a => a.split("=", 2) match { case Array(k, v) => Some(k -> v); case _ => None }).toMap
    val n = kv.getOrElse("n", "10000000").toLong
    val seed = kv.getOrElse("seed", "20261111").toLong
    val genParts = kv.getOrElse("genParts", "64").toInt
    val d0 = kv.getOrElse("d0", "40").toInt
    val phi = kv.getOrElse("phi", "300").toInt
    val partsList = kv.getOrElse("parts", "1,2,7,64").split(",").map(_.trim.toInt).toVector
    val partitioners = kv.getOrElse("partitioners", "snapped,subtree").split(",").map(_.trim).toVector
    val qs = kv.getOrElse("qs", "1,2,7,64").split(",").map(_.trim.toInt).toVector
    val k = kv.getOrElse("k", "16").toInt
    val xi = kv.getOrElse("xi", "0.1").toDouble
    val eps0 = kv.getOrElse("eps0", "0.001").toDouble

    val spark = SparkSession.builder.appName("E1Scores").getOrCreate()
    val sc = spark.sparkContext
    sc.setLogLevel("WARN")
    val t0 = System.nanoTime
    def secs: String = f"${(System.nanoTime - t0) / 1e9}%.1f"
    val summary = Vector.newBuilder[String]
    def out(fields: (String, Any)*): Unit = println(json(fields: _*))

    // Phase 0: points by id, the side by a hash of the id
    val pts = sc.range(0L, n, 1L, genParts).map { id =>
      val (x, y) = point(seed, id); (id, x, y, Selection.isValidation(seed, id, phi))
    }.cache()
    val train = pts.filter(!_._4)
    val nPrime = train.count
    val phin = n - nPrime
    // Phase 1: the box from the training points only, squared on its longer side
    val (xlo, xhi, ylo, yhi) = train.map(p => (p._2, p._2, p._3, p._3))
      .reduce((a, b) => (math.min(a._1, b._1), math.max(a._2, b._2), math.min(a._3, b._3), math.max(a._4, b._4)))
    val side = math.max(xhi - xlo, yhi - ylo)
    val (bx, by) = (xlo, ylo)
    def inBox(x: Double, y: Double): Boolean = x >= bx && x <= bx + side && y >= by && y <= by + side
    def label(x: Double, y: Double): Long = (1L << d0) | T4PathStudy.leafIndex((x - bx) / side, (y - by) / side, 2, d0)
    val cap = math.ceil(math.sqrt(nPrime.toDouble)).toLong
    out("check" -> "split", "n" -> n, "nPrime" -> nPrime, "phin" -> phin, "phiPermille" -> phi, "seed" -> seed,
      "box" -> f"[$bx%.6f, ${bx + side}%.6f] x [$by%.6f, ${by + side}%.6f]", "cap" -> cap, "secs" -> secs)

    // Phase 2: labels, counts, D^G
    val counts0 = train.map(p => (label(p._2, p._3), 1L)).reduceByKey(_ + _).cache()
    def maxAt(h: Int): Long = counts0.map { case (c, m) => (c >>> (d0 - h), m) }.reduceByKey(_ + _).values
      .fold(0L)((a, b) => math.max(a, b))
    require(maxAt(d0) <= cap, s"E1Scores: (G) fails at d0 = $d0")
    var (a, b) = (0, d0)
    while (a < b) { val m = (a + b) / 2; if (maxAt(m) <= cap) b = m else a = m + 1 }
    val dG = a
    val atRDD = counts0.map { case (c, m) => (c >>> (d0 - dG), m) }.reduceByKey(_ + _).map { case (c, m) => (Label64(c), m) }.cache()
    val atoms = atRDD.collect.sortBy(_._1)(byLeftEnd).toVector
    val sStar = MergeWalk.thresholdLeaves(atoms, cap)
    val sHash = E1Merge.atomsHash(sStar)
    out("check" -> "depth", "DG" -> dG, "storedLabels" -> atoms.length, "sStarLeaves" -> sStar.length,
      "sStarTotal" -> sStar.map(_._2).sum, "sha256" -> sHash, "secs" -> secs)

    // Phase 3: the merge under each partitioning
    var allPass = sStar.map(_._2).sum == nPrime
    for (kind <- partitioners; p <- partsList) {
      val (part, delta) = if (kind == "snapped") Partitioners.rangeSnapped(atoms, p) else Partitioners.subtree(atoms, p)
      val (cap0, delta0) = (cap, delta)
      val local = atRDD.partitionBy(part).mapPartitions { it =>
        Iterator(MergeWalk.walk(it.toVector.sortBy(_._1)(byLeftEnd).iterator, cap0, delta0).outputs)
      }.collect.flatten.toVector
      val same = MergeWalk.driver(local, cap) == Right(sStar)
      allPass &&= same
      out("check" -> "merge", "partitioner" -> kind, "partitions" -> p, "delta" -> delta, "sameSStar" -> same, "secs" -> secs)
      summary += f"merge $kind%-7s p=$p%2d delta=$delta%2d ${if (same) "same s*" else "DIFFERENT s*"}"
    }

    // Phase 4: kappa* under each validation partitioning, then the gap search
    val locator = sc.broadcast(new SelectionL64.Locator(sStar.map(_._1)))
    val valLabels = pts.filter(p => p._4 && inBox(p._2, p._3)).map(p => (p._1, label(p._2, p._3) >>> (d0 - dG))).cache()
    val inBoxVal = valLabels.count
    val searches = scala.collection.mutable.LinkedHashMap.empty[(Int, String), String]
    var kappaRef: Option[Map[Long, Long]] = None
    for (q <- qs) {
      val seed2 = seed
      val kappa = valLabels.map { case (id, lab) => ((Selection.mix64(seed2 + 17L * id) >>> 1) % q, lab) }
        .partitionBy(new HashPartitioner(q))
        .mapPartitions { it =>
          val m = scala.collection.mutable.HashMap.empty[Long, Long]
          it.foreach { case (_, lab) => val c = locator.value.locate(Label64(lab)).code; m(c) = m.getOrElse(c, 0L) + 1L }
          Iterator(m.toMap)
        }
        .treeAggregate(Map.empty[Long, Long])(
          (acc, m) => m.foldLeft(acc) { case (z, (c, v)) => z.updated(c, z.getOrElse(c, 0L) + v) },
          (x, y) => y.foldLeft(x) { case (z, (c, v)) => z.updated(c, z.getOrElse(c, 0L) + v) })
      val kHash = sha(kappa.toVector.sorted.map { case (c, v) => s"$c:$v" }.mkString(","))
      val sameKappa = kappaRef.forall(_ == kappa)
      if (kappaRef.isEmpty) kappaRef = Some(kappa)
      allPass &&= sameKappa && kappa.values.sum == inBoxVal
      out("check" -> "kappa", "q" -> q, "leaves" -> kappa.size, "total" -> kappa.values.sum, "inBox" -> inBoxVal,
        "sha256" -> kHash, "sameAsFirst" -> sameKappa, "secs" -> secs)
      summary += f"kappa q=$q%2d leaves=${kappa.size}%6d total=${kappa.values.sum}%8d sha=${kHash.take(16)} ${if (sameKappa) "same" else "DIFFERENT"}"
      for (rule <- Seq(Backtrack.LeastCount, Backtrack.LeastDifference)) {
        val h = BacktrackL64.path(sStar, rule).length
        val dbar = Selection.dbarFor(h + 1, phin)
        val res = SelectionL64.gapSearch(sStar, kappa, nPrime, phin, dG, rule, k, xi, eps0, dbar)
        val fp = sha(res.scored.map(s => s"${s.state}:${s.round}:${s.exactNum}").mkString(",") + "|" +
          res.finalExact.map { case (t, v) => s"$t:$v" }.mkString(",") + "|" + res.thetaHat)
        val prev = searches.collectFirst { case ((_, r), f) if r == rule.toString => f }
        val sameSearch = prev.forall(_ == fp)
        searches((q, rule.toString)) = fp
        allPass &&= sameSearch && res.settled
        val tail = 2.0 * (h + 1).toDouble * (h + 1) * math.exp(-2.0 * phin * dbar * dbar)
        out("check" -> "search", "q" -> q, "rule" -> rule.toString, "pathStates" -> (h + 1), "u" -> res.u.length,
          "rounds" -> res.rounds, "thetaHat" -> res.thetaHat, "thetaHatLeaves" -> (h - res.thetaHat + 1),
          "dbar" -> dbar, "tailBound" -> tail, "epsFp" -> res.epsFp, "floatWinnerSame" -> (res.floatWinner == res.thetaHat),
          "settled" -> res.settled, "sha256" -> fp, "sameAsFirstQ" -> sameSearch, "secs" -> secs)
        summary += f"search q=$q%2d ${rule.toString}%-15s |P|=${h + 1}%6d |U|=${res.u.length}%3d rounds=${res.rounds}%2d theta_hat=${res.thetaHat}%6d leaves=${h - res.thetaHat + 1}%6d epsFp=${res.epsFp}%.2e sha=${fp.take(16)} ${if (sameSearch) "same" else "DIFFERENT"}"
      }
    }

    out("check" -> "E1c", "verdict" -> (if (allPass) "PASS" else "FAIL"), "secs" -> secs)
    println("E1C-RESULTS-BEGIN")
    println(s"n=$n nPrime=$nPrime phin=$phin inBoxVal=$inBoxVal cap=$cap DG=$dG sStar=${sStar.length} sha=${sHash.take(16)}")
    summary.result().foreach(println)
    println(s"E1c ${if (allPass) "PASS" else "FAIL"} in $secs s")
    println("E1C-RESULTS-END")
    spark.stop()
  }
}
