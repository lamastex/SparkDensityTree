/*
 * SPDX-License-Identifier: Apache-2.0
 * Copyright 2026 The SparkDensityTree Authors
 *
 * T4 of the simulation plan (the design notes), the backtrack-rule study the
 * op ruled first on Hetzner (2026-11-11 ~03:00). Overlaid at src/main/scala/l1mde/refined/T4PathStudy.scala; run with
 *   ias.spark submit --name t4-... --class l1mde.refined.T4PathStudy --line repro --profile nbg ... --sbt package \
 *     -- density=threeleaf,uniform,fivestep,latertie ns=1000,10000,100000,1000000 seed=20261111 depth=20 partitions=4
 * Read the results with ias.spark log <run> --tail 40: a block T4-RESULTS-BEGIN ... T4-RESULTS-END of compact lines.
 *
 * For each n: n points from a density f on [0,1) that is piecewise constant on dyadic intervals (so every L1 error
 * below is exact up to floating point: f and every histogram are constant on known intervals). The points are labelled
 * at depth D on the fixed root box [0,1) and counted on the cluster (reduceByKey); the driver builds the threshold
 * paving s* under (G) with count limit cap = ceil(sqrt n) (cap/n -> 0, as Thm-ArcPath asks), runs BacktrackL64.path under
 * both rules, and walks each path keeping the exact L1 error of every state, updated at each merge on the cherry alone
 * (Lem-Arc (i)). One JSON line per (n, rule):
 *   piFOnPath  whether some state of the path is pi_f, the coarsest paving on which f is constant (Thm-ArcPath (i),
 *              Ex-PathInflation);
 *   mBest      the leaves of the path's L1-best state, m_n of Dfn-LeafComplexity's study (Ex-PathInflation's plateau);
 *   errBest    its L1 error; errPiF the L1 error at pi_f when it is on the path (Thm-ArcPath (ii): the estimation
 *              term sum_l |mu_n'(l) - mu(l)|, expectation at most sqrt(m/n')).
 * No gap search and no validation split here: the study is of the path alone, the state the gap search can at best pick.
 */
package l1mde.refined

import org.apache.spark.sql.SparkSession
import java.util.SplittableRandom
import scala.collection.mutable

object T4PathStudy {

  /** A piece of a step density: the rectangle [x0,x1) x [y0,y1) of [0,1)^2 with its mass; dyadic ends. */
  final case class Piece(x0: Double, x1: Double, y0: Double, y1: Double, m: Double) {
    def area: Double = (x1 - x0) * (y1 - y0)
    def dens: Double = m / area
  }
  private def p1(a: Double, b: Double, m: Double): Piece = Piece(a, b, 0.0, 1.0, m)

  /** The densities, each with its dimension d. In d = 1 a piece spans all of y; the root box is [0,1) (d = 1) or
    * [0,1)^2 (d = 2), and the first-widest scheme on the unit square cuts x at odd depths and y at even ones. */
  val densities: Map[String, (Int, Seq[Piece])] = Map(
    // Ex-PathInflation: densities 0.08, 0.12 and 1.9; pi_f has the leaves rho LL, rho LR, rho R
    "threeleaf" -> (1, Seq(p1(0.0, 0.25, 0.02), p1(0.25, 0.5, 0.03), p1(0.5, 1.0, 0.95))),
    // pi_f is the root
    "uniform" -> (1, Seq(p1(0.0, 1.0, 1.0))),
    // five pieces at three depths, densities 0.4, 0.8, 0.6, 1.2, 1.6
    "fivestep" -> (1, Seq(p1(0.0, 0.125, 0.05), p1(0.125, 0.25, 0.10), p1(0.25, 0.5, 0.15), p1(0.5, 0.75, 0.30),
      p1(0.75, 1.0, 0.40))),
    // a tie at a later cross merge: the left half has density 1, the right half densities 1.5 and 0.5, so the two halves
    // hold mass 1/2 each and tie at the root, after pi_f (rho L, rho RL, rho RR) has been passed
    "latertie" -> (1, Seq(p1(0.0, 0.5, 0.5), p1(0.5, 0.75, 0.375), p1(0.75, 1.0, 0.125))),
    // d = 2, three leaves: the left half (x < 1/2) mass 0.3; the right half split in y, masses 0.5 below and 0.2 above;
    // pi_f's internal nodes: the root (x cut) and rho R (y cut)
    "threeleaf2d" -> (2, Seq(Piece(0.0, 0.5, 0.0, 1.0, 0.3), Piece(0.5, 1.0, 0.0, 0.5, 0.5),
      Piece(0.5, 1.0, 0.5, 1.0, 0.2))),
    // d = 2, five leaves: four quadrants with masses 0.1, 0.2, 0.3 and the top-right one cut once more in x (depth 3)
    // into 0.25 and 0.15; pi_f's internal nodes: the root, rho L, rho R, rho RR
    "fiveleaf2d" -> (2, Seq(Piece(0.0, 0.5, 0.0, 0.5, 0.1), Piece(0.0, 0.5, 0.5, 1.0, 0.2),
      Piece(0.5, 1.0, 0.0, 0.5, 0.3), Piece(0.5, 0.75, 0.5, 1.0, 0.25), Piece(0.75, 1.0, 0.5, 1.0, 0.15)))
  )

  /** The cell of the node with heap code `code` in dimension d: (x0, x1, y0, y1). */
  def cell(code: Long, d: Int): (Double, Double, Double, Double) = {
    val j = 63 - java.lang.Long.numberOfLeadingZeros(code)
    var kx = 0L; var nx = 0; var ky = 0L; var ny = 0
    for (t <- 1 to j) {
      val bit = (code >>> (j - t)) & 1L
      if (d == 1 || t % 2 == 1) { kx = (kx << 1) | bit; nx += 1 } else { ky = (ky << 1) | bit; ny += 1 }
    }
    val wx = 1.0 / (1L << nx); val wy = 1.0 / (1L << ny)
    (kx * wx, (kx + 1) * wx, ky * wy, (ky + 1) * wy)
  }

  /** The depth-D cell index (the D path bits) of the point (x, y): in d = 2 the x and y digits interleaved, x first. */
  def leafIndex(x: Double, y: Double, d: Int, depth: Int): Long =
    if (d == 1) math.min((x * (1L << depth)).toLong, (1L << depth) - 1)
    else {
      val nx = (depth + 1) / 2; val ny = depth / 2
      val kx = math.min((x * (1L << nx)).toLong, (1L << nx) - 1); val ky = math.min((y * (1L << ny)).toLong, (1L << ny) - 1)
      var k = 0L; var ix = nx; var iy = ny
      for (t <- 1 to depth) {
        if (t % 2 == 1) { ix -= 1; k = (k << 1) | ((kx >>> ix) & 1L) } else { iy -= 1; k = (k << 1) | ((ky >>> iy) & 1L) }
      }
      k
    }

  private def overlap(p: Piece, c: (Double, Double, Double, Double)): Double = {
    val ox = math.min(c._2, p.x1) - math.max(c._1, p.x0); val oy = math.min(c._4, p.y1) - math.max(c._3, p.y0)
    if (ox <= 0 || oy <= 0) 0.0 else ox * oy
  }

  private def json(fields: (String, Any)*): String =
    fields.map { case (k, v) =>
      val vs = v match {
        case s: String => "\"" + s + "\""
        case d: Double => if (d.isNaN || d.isInfinite) "null" else f"$d%.9g"
        case x => x.toString
      }
      "\"" + k + "\":" + vs
    }.mkString("{", ",", "}")

  /** The L1 error of the constant h on a cell: the integral of |h - f| over it (the pieces cover the root box). */
  private def l1OnCell(pieces: Seq[Piece], c: (Double, Double, Double, Double), h: Double): Double =
    pieces.foldLeft(0.0) { (acc, p) => val o = overlap(p, c); if (o <= 0) acc else acc + o * math.abs(h - p.dens) }

  /** Whether f is non-constant on a cell: the internal nodes of pi_f. */
  private def nonConstant(pieces: Seq[Piece], c: (Double, Double, Double, Double)): Boolean =
    pieces.filter(p => overlap(p, c) > 0).map(_.dens).distinct.size > 1

  def main(args: Array[String]): Unit = {
    val kv = args.flatMap(a => a.split("=", 2) match { case Array(k, v) => Some(k -> v); case _ => None }).toMap
    val densityNames = kv.getOrElse("density", "threeleaf").split(",").map(_.trim)
    val ns = kv.getOrElse("ns", "1000,10000,100000").split(",").map(_.trim.toLong)
    val seed = kv.getOrElse("seed", "20261111").toLong
    val depth = kv.getOrElse("depth", "20").toInt
    val parts = kv.getOrElse("partitions", "4").toInt
    val reps = kv.getOrElse("reps", "1").toInt // replicates per (density, n): seed + 7919 * rep
    require(depth >= 1 && depth <= 24, "T4PathStudy: depth in 1..24 (the per-level count arrays hold 2^depth longs)")

    val spark = SparkSession.builder.appName(s"T4PathStudy-${densityNames.mkString("-")}").getOrCreate()
    val sc = spark.sparkContext
    sc.setLogLevel("WARN") // the JSON lines are the output; the harness keeps the head and the tail of a log
    val results = mutable.ArrayBuffer.empty[String]

    for (densityName <- densityNames) {
    val (dim, pieces) = densities(densityName)
    val cum = pieces.scanLeft(0.0)(_ + _.m).tail

    // pi_f's internal nodes, as heap codes, to depth `depth`
    val piInternal: Set[Long] =
      (for (j <- 0 until depth; k <- 0L until (1L << j) if nonConstant(pieces, cell((1L << j) + k, dim)))
        yield (1L << j) + k).toSet

    for (n <- ns) {
      val agg = mutable.LinkedHashMap.empty[String, mutable.ArrayBuffer[(Boolean, Int, Double)]]
      for (rep <- 0 until reps) {
      val seedRep = seed + 7919L * rep
      val cap = math.ceil(math.sqrt(n.toDouble)).toLong
      val bcPieces = sc.broadcast(pieces); val bcCum = sc.broadcast(cum)
      // 1. sample and count at depth D on the cluster
      val cells: Array[(Long, Long)] = sc.parallelize(0 until parts, parts).flatMap { p =>
        val rng = new SplittableRandom(seedRep * 1000003L + n * 31L + p)
        val count = n / parts + (if (p < n % parts) 1 else 0)
        val ps = bcPieces.value; val cs = bcCum.value
        Iterator.fill(count.toInt) {
          val u = rng.nextDouble()
          val i = math.min(cs.indexWhere(u < _) match { case -1 => ps.size - 1; case x => x }, ps.size - 1)
          val pc = ps(i)
          val x = pc.x0 + rng.nextDouble() * (pc.x1 - pc.x0)
          val y = if (dim == 1) 0.0 else pc.y0 + rng.nextDouble() * (pc.y1 - pc.y0)
          (leafIndex(x, y, dim, depth), 1L)
        }
      }.reduceByKey(_ + _).collect()

      // 2. counts at every level, in arrays: level j holds 2^j counts
      val levels = Array.tabulate(depth + 1)(j => new Array[Long](1 << j))
      cells.foreach { case (k, c) => levels(depth)(k.toInt) += c }
      for (j <- depth - 1 to 0 by -1; k <- 0 until (1 << j))
        levels(j)(k) = levels(j + 1)(2 * k) + levels(j + 1)(2 * k + 1)
      def cnt(code: Long): Long = { val j = 63 - java.lang.Long.numberOfLeadingZeros(code); levels(j)((code - (1L << j)).toInt) }
      val nPrime = levels(0)(0)
      val condG = levels(depth).forall(_ <= cap)

      // 3. s*: the internal nodes are the nodes of depth below D holding more than cap points
      val internal = mutable.HashSet.empty[Long]
      for (j <- 0 until depth; k <- 0 until (1 << j) if levels(j)(k) > cap) internal += (1L << j) + k
      val leavesAll = mutable.ArrayBuffer.empty[Long] // every leaf of s*, empty ones included
      if (!internal.contains(1L)) leavesAll += 1L
      internal.foreach { u => Seq(u << 1, (u << 1) | 1L).foreach(c => if (!internal.contains(c)) leavesAll += c) }
      val stored = leavesAll.filter(cnt(_) > 0L).map(c => (Label64(c), cnt(c)))
      def err(code: Long): Double = {
        val c = cell(code, dim); val area = (c._2 - c._1) * (c._4 - c._3)
        l1OnCell(pieces, c, cnt(code).toDouble / nPrime / area)
      }
      val err0 = leavesAll.map(err).sum
      val piRefined = piInternal.subsetOf(internal)

      for (rule <- Seq(Backtrack.LeastCount, Backtrack.LeastDifference)) {
        val merges = BacktrackL64.path(stored, rule)
        var e = err0; var best = err0; var bestT = 0
        var notInPi = internal.count(x => !piInternal.contains(x)); var piMerged = 0
        var piOn = piRefined && notInPi == 0; var errPi = if (piOn) err0 else Double.NaN
        merges.zipWithIndex.foreach { case (m, i) =>
          val u = m.node.code
          e = e - err(u << 1) - err((u << 1) | 1L) + err(u)
          if (piInternal.contains(u)) piMerged += 1 else notInPi -= 1
          if (e < best) { best = e; bestT = i + 1 }
          if (piRefined && notInPi == 0 && piMerged == 0) { piOn = true; errPi = e }
        }
        val leaves0 = internal.size + 1
        val line = json("study" -> "T4", "density" -> densityName, "n" -> n, "nPrime" -> nPrime, "depth" -> depth,
          "cap" -> cap, "condG" -> condG, "rule" -> rule.toString, "pathLength" -> merges.size,
          "leavesSStar" -> leaves0, "piFLeaves" -> (piInternal.size + 1), "sStarRefinesPiF" -> piRefined,
          "piFOnPath" -> piOn, "mBest" -> (leaves0 - bestT), "errBest" -> best, "errPiF" -> errPi, "errSStar" -> err0,
          "seed" -> seedRep, "rep" -> rep, "partitions" -> parts)
        println(line)
        if (reps == 1)
          results += f"T4 $densityName%-9s n=$n%-8d $rule%-15s piF=$piOn%-5s m=${leaves0 - bestT}%-5d " +
            f"err=$best%.3e errPiF=${if (errPi.isNaN) "-" else f"$errPi%.3e"} sStar=$leaves0 condG=$condG"
        agg.getOrElseUpdate(rule.toString, mutable.ArrayBuffer.empty) += ((piOn, leaves0 - bestT, best))
      }
      bcPieces.destroy(); bcCum.destroy()
      }
      // over the replicates: the frequency of pi_f on the path, the leaves of the best state (mean, min-max), the mean error
      if (reps > 1) agg.foreach { case (rule, xs) =>
        val freq = xs.count(_._1).toDouble / xs.size
        val ms = xs.map(_._2); val es = xs.map(_._3)
        results += f"T4 $densityName%-9s n=$n%-8d $rule%-15s R=${xs.size}%-3d piF=$freq%.2f " +
          f"m=${ms.sum.toDouble / ms.size}%.1f [${ms.min}-${ms.max}] err=${es.sum / es.size}%.3e"
      }
    }
    }
    // one compact line per (density, n, rule), together at the very end of the log (the full JSON lines are above)
    println("T4-RESULTS-BEGIN")
    results.foreach(println)
    println("T4-RESULTS-END")
    spark.stop()
  }
}
