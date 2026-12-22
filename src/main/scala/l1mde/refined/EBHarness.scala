/*
 * SPDX-License-Identifier: Apache-2.0
 * Copyright 2026 The SparkDensityTree Authors
 *
 * The harness on the cluster (the design
 * the L1MDE monograph, Sec. 2, 5, 6): the L1 error of the merged histogram s*_n
 * against n, on truths known in closed form, heavy tails included. Overlaid by ias.spark --overlay at
 * src/main/scala/l1mde/refined/EBHarness.scala, beside EBTruths, ExactLabel, Samplers, L1Evaluator, LabelOps, MergeWalk,
 * Label64, Partitioners, Selection and Backtrack.
 *
 * Per (n, seed), one sample of the truth, each point a function of (seed, its id) alone; a point with a non-finite
 * coordinate is counted and dropped (the samplers emit none). R is the root box of Dfn-RootBoxR on the sample's hull
 * (the arg's default); roots=centred adds C_K, the DEFAULT configuration of the ruling; R+ (Rmk-Bursts) only in the
 * bursts check. Three arms on the same sample:
 *   A  the root, depth L_n + D'_n, L_n its unit depth (Cor-CoarsenEvery: the depth counted from the unit scale);
 *   B  the root, depth D'_n (Cor-CoarsenHull's rule: counted from the root; the contrast);
 *   C  t(x) = x / (1 + |x|) per coordinate, root [-1, 1)^d, depth d + D'_n (Cor-Transform; f_n is the histogram's
 *      image, its height times the Jacobian prod_j (1 + |x_j|)^-2); root-free, so under the first root only.
 * D'_n = ceil(c log2 n), the count limit ceil(n^alpha). Labels are exact BigInt heap codes (ExactLabeller), counted by
 * reduceByKey; s*_n is the walk W(0) of the counts in one partition (Lem-Merge (i)), and again under each partitioner
 * and number of partitions (mergeUnder): local walks at the partitioner's safe depth, then the driver walk, bit for bit
 * (Thm-Exact's merge). On one depth the left-right order is the numeric order of the codes, so Spark's sort is that order.
 * The L1 error: Monte Carlo from the truth through Scheffe's identity (EBTruths.monteCarloL1), the draws spread over
 * executors, the same draws for every arm. Checks, each a PASS or FAIL in the verdict:
 *   (i)   every partitioner and p give the one-partition s*_n;
 *   (ii)  bursts: the counts at depth L + D' of R+ summed burst by burst from root-free keys (the cell index at the
 *         scale below the unit, floor(x_j 2^q_j)), then mapped to the pooled R+, equal the one-batch counts;
 *   (iii) up to n = checkMaxN, the published quickToLabeled (floating-point descent, exact here: the box's corner and
 *         sides are dyadic and the cells' midpoints representable) gives the exact labeller's counts, arms A and B.
 *
 * The exactness simulation (the overnight order of 2026-12-06; design check of 2026-12-07,
 * S1-S4). Args whose defaults keep every earlier run's numbers:
 *   roots=R,centred   arms A and B per root; each record names its rootRole (C_K the default configuration).
 *   partitioners=sort,subtree,hash   sort: Spark's sort cuts at cutDepthOfEnds (Cor-Safe (b)); a range partitioning, so
 *                     the record-rank range cut is not run (S1). subtree: the snapped subtree partitioner on BigInt
 *                     labels at its root depth (Cor-Safe (a), (c)), LPT on the roots' records. hash: Spark's hash of the
 *                     code at leastSafeDepth of that assignment (near D: the local walks merge little and the driver
 *                     walk does the rest; exact by Lem-Merge (ii) all the same).
 *   select=true       the (X1) split by Selection.isValidation(seed, id, phi), id the point's GENERATION index, never a
 *                     zipWithIndex (S2); the root from the training points only (B8); kappa* on the driver (driverKappa,
 *                     the reference) and under each q of qs (kappaOf), every q's equal to the driver's (review S2); the gap
 *                     search per rule and path on the driver's kappa* and on each q's, fingerprinted (searchSha), every
 *                     q's equal to the driver's. Its record's claim: P by Thm-Exact (ii); P_c observed equal (: the
 *                     theorem names P only). Arm C's box holds every point, so its kappa* must count all phin.
 *   failAt=k          the local walk's partition k mod the partitions made (Spark's sort can make fewer than p: review
 *                     S1) and the kappa* task of partition k mod q throw on attempt 0 (maybeFail), so Spark retries it;
 *                     FailureCount, a listener (no accumulator: S3), counts the failed attempts over the run and the
 *                     verdict needs observed >= injected. replay=true: each partitioning recounts the labels from the
 *                     points (a new count RDD from the points; a retried task re-reads its own stage's shuffle input).
 *   memory (F1/F2 of 2026-12-07, after plana-exact-nbg's OOMs on ell:t1 at n = 2e6, ~1.4e6 stored records):
 *                     subtree and hash order each partition by Spark's external sorter (sortedWithin), not in memory;
 *                     hashMaxStored=N (default 500000): above N stored records the hash merge is SKIPPED, decided before
 *                     the merge from the driver's own count, its record naming the count, N and the driver's memory
 *                     (fixed by the harness's envelope); a skipped cell is reported as not run, never in a mean.
 *   grid=g            every coordinate floored to the 2^-g grid, g any integer (g <= 0: cells of side 2^|g|; absent: no
 *                     grid) (S4): tied points, so over-full finest cells, (G) fails and s* is pi*_D, with a "warning"
 *                     record; the Monte Carlo L1 is skipped (f is not the snapped law).
 */
package l1mde.refined

import java.security.MessageDigest
import org.apache.spark.{ ExceptionFailure, HashPartitioner, Partitioner, SparkContext, TaskContext }
import org.apache.spark.rdd.RDD
import org.apache.spark.scheduler.{ SparkListener, SparkListenerTaskEnd }
import org.apache.spark.sql.SparkSession
import org.apache.spark.storage.StorageLevel
import org.apache.spark.mllib.linalg.Vectors
import co.wiklund.disthist.Rectangle
import co.wiklund.disthist.SpatialTreeFunctions.widestSideTreeRootedAt
import co.wiklund.disthist.MergeEstimatorFunctions.quickToLabeled
import EBTruths._

/** The failure count: the failed task attempts whose exception carries EBHarness.Injected. A listener, so a retried
  * task's replayed work never counts twice (S3). */
final class FailureCount extends SparkListener {
  private val n = new java.util.concurrent.atomic.AtomicLong(0L)
  def count: Long = n.get
  override def onTaskEnd(e: SparkListenerTaskEnd): Unit = e.reason match {
    case f: ExceptionFailure if f.description != null && f.description.contains(EBHarness.Injected) => n.incrementAndGet()
    case _ =>
  }
}

/** Cor-Safe (a) on BigInt codes of one depth: a code goes where its depth-delta0 ancestor was assigned. */
final class SubtreeCodePartitioner(val depth: Int, val delta0: Int, val assign: Map[BigInt, Int], val parts: Int)
    extends Partitioner {
  def numPartitions: Int = parts
  def getPartition(key: Any): Int = {
    val root = key.asInstanceOf[BigInt] >> (depth - delta0)
    assign.getOrElse(root, sys.error(s"EBHarness: no partition for the root $root of $key at depth $delta0"))
  }
  override def equals(o: Any): Boolean = o match {
    case s: SubtreeCodePartitioner => s.depth == depth && s.delta0 == delta0 && s.assign == assign && s.parts == parts
    case _ => false
  }
  override def hashCode: Int = (depth, delta0, assign, parts).hashCode
}

object EBHarness {

  private val B = LabelOps.bigInt

  /** [-1, 1)^d: corner -1, side 2. */
  def unitCube(d: Int): ExactRootBox = ExactRootBox(Vector.fill(d)(BigInt(-1)), Vector.fill(d)(0), Vector.fill(d)(1))

  final case class Arm(name: String, box: ExactRootBox, depth: Int, transformed: Boolean)

  def arm(name: String, r: ExactRootBox, dPrime: Int): Arm = name match {
    case "A" => Arm("A", r, r.unitDepth + dPrime, transformed = false)
    case "B" => Arm("B", r, dPrime, transformed = false)
    case "C" => val c = unitCube(r.dim); Arm("C", c, c.unitDepth + dPrime, transformed = true)
    case other => throw new IllegalArgumentException(s"EBHarness: unknown arm $other (A, B, C)")
  }

  /** The bisections of each axis in dPrime levels below the unit depth of R+: there every side is 1, so the split order
    * cycles the axes from 0. */
  def belowUnit(d: Int, dPrime: Int): Array[Int] = Array.tabulate(d)(j => dPrime / d + (if (j < dPrime % d) 1 else 0))

  /** Rmk-Bursts' root-free key: floor(x_j 2^q_j) per axis. A case class, so Spark's reduceByKey looks for no ordering of
    * it (the search for one on Vector[BigInt] diverges). */
  final case class BurstKey(idx: Vector[BigInt])

  def burstKey(x: Array[Double], q: Array[Int]): BurstKey =
    BurstKey(Vector.tabulate(x.length)(j => Dyadic.floorScaled(Dyadic.of(x(j)), q(j))))

  /** The heap code in R+ (every corner exponent >= 0) at depth unitDepth + dPrime of the cell with this key: the index
    * along axis j is floor((x_j - a_j) 2^q_j) = key_j - a_j 2^q_j, a_j = q_j' 2^cornerExp_j an integer. */
  def codeOfKey(plus: ExactRootBox, lab: ExactLabeller, key: BurstKey, q: Array[Int]): BigInt =
    lab.labelOfIndices(Array.tabulate(key.idx.length)(j => key.idx(j) - (plus.q(j) << (plus.cornerExp(j) + q(j)))))

  /** Cor-Safe (b) from the first and last label of each nonempty run, in order (Partitioners.cutDepth without the runs). */
  def cutDepthOfEnds(ends: Seq[(BigInt, BigInt)]): Int =
    if (ends.length <= 1) 0 else 1 + ends.sliding(2).map { case Seq(x, y) => B.depth(B.join(x._2, y._1)) }.max

  private def toDouble(x: Dyadic): Double = java.lang.Math.scalb(x.c.toDouble, x.e)

  // ---- the exactness simulation ----

  val Injected = "EBHarness: injected failure (failAt)"

  /** The task failure: partition failAt mod parts throws on its first attempt, so Spark retries it; off when failAt < 0. */
  def maybeFail(failAt: Int, parts: Int): Unit = if (failAt >= 0) {
    val tc = TaskContext.get
    if (tc != null && tc.partitionId == failAt % parts && tc.attemptNumber == 0) throw new RuntimeException(Injected)
  }

  /** grid=g: every coordinate floored to the 2^-g grid, exactly, g any integer (scalb is exact; a coordinate past
    * 2^(1023 - g) becomes infinite and is dropped as non-finite). */
  def snap(x: Array[Double], g: Int): Array[Double] =
    x.map(v => java.lang.Math.scalb(math.floor(java.lang.Math.scalb(v, g)), -g))

  /** Partitioners.snapDepth's rule on codes of one depth: the least h <= depth with at least 4p distinct depth-h
    * ancestors, else depth. That count does not decrease with h, so a binary search over distinctAt finds it. */
  def snapDepth(distinctAt: Int => Long, depth: Int, p: Int): Int =
    if (distinctAt(depth) < 4L * p) depth
    else {
      var (a, b) = (0, depth)
      while (a < b) { val m = (a + b) / 2; if (distinctAt(m) >= 4L * p) b = m else a = m + 1 }
      a
    }

  /** The subtree partitioner's assignment: LPT on the roots' records (Partitioners.lpt; ties by heap code). */
  def subtreeAssign(roots: Seq[(BigInt, Long)], p: Int): Map[BigInt, Int] = {
    val rs = roots.sortBy(_._1).toVector
    val a = Partitioners.lpt(rs.indices.map(i => (i.toLong, rs(i)._2)), p)
    rs.indices.map(i => rs(i)._1 -> a(i.toLong)).toMap
  }

  /** The least safe depth limit (Safe-1) of ANY assignment of codes of one depth, given in left-right order: a node
    * holding codes of two partitions holds two consecutive ones in different partitions, and their join is such a node,
    * so it is 1 + the deepest join of two consecutive codes in different partitions, and 0 when there is none. */
  def leastSafeDepth(sorted: Seq[BigInt], part: BigInt => Int): Int =
    1 + sorted.iterator.sliding(2).collect { case Seq(x, y) if part(x) != part(y) => B.depth(B.join(x, y)) }
      .foldLeft(-1)(math.max)

  /** leastSafeDepth over a count map: Spark sorts its codes into sortParts runs, each run's joins in one pass, then the
    * joins across the runs' ends on the driver. */
  def leastSafeDepthOf(atoms: RDD[(BigInt, Long)], part: Partitioner, sortParts: Int): Int = {
    val runs = atoms.sortByKey(ascending = true, numPartitions = sortParts).mapPartitions { it =>
      if (!it.hasNext) Iterator.empty
      else {
        val first = it.next()._1
        var prev = first
        var prevP = part.getPartition(first)
        var mx = -1
        while (it.hasNext) {
          val x = it.next()._1
          val xp = part.getPartition(x)
          if (xp != prevP) mx = math.max(mx, B.depth(B.join(prev, x)))
          prev = x
          prevP = xp
        }
        Iterator((first, prev, mx))
      }
    }.collect.sortBy(_._1)
    val across = runs.sliding(2).collect {
      case Array(a, b) if part.getPartition(a._2) != part.getPartition(b._1) => B.depth(B.join(a._2, b._1))
    }
    1 + (runs.map(_._3).iterator ++ across).foldLeft(-1)(math.max)
  }

  /** The merge under one partitioner (Lem-Merge (ii)): the count map partitioned, each partition in left-right order
    * (Safe-2), walked by W(delta) at the partitioner's safe depth, collected, and walked by W(0) on the driver. Returns
    * the driver's result, delta, the local walks' largest buffer and the number of partitions made: Spark's sort can
    * make fewer than p (a RangePartitioner on few or tied keys), so the failure and the record use that number (S1). */
  /** A partitioning in left-right order within each partition (Safe-2) by Spark's external sorter, which spills to the
    * executor's local disk instead of holding a partition in memory (F1, after the nbg run's executor OOMs on
    * ell:t1 at n = 2e6); the same sequences as sorting each partition's records in memory (EBHarnessSpec checks it). */
  def sortedWithin(atoms: RDD[(BigInt, Long)], part: Partitioner): RDD[(BigInt, Long)] =
    atoms.repartitionAndSortWithinPartitions(part)

  /** The snapped subtree partitioner of a count map at depth `depth` for p partitions, its root depth delta0 its delta. */
  def subtreePartitionerOf(atoms: RDD[(BigInt, Long)], p: Int, depth: Int): SubtreeCodePartitioner = {
    val keys = atoms.keys
    val d0 = snapDepth(h => keys.map(_ >> (depth - h)).distinct.count, depth, p)
    val roots = atoms.map { case (l, _) => (l >> (depth - d0), 1L) }.reduceByKey(_ + _).collect.toVector
    new SubtreeCodePartitioner(depth, d0, subtreeAssign(roots, p), p)
  }

  def mergeUnder(atoms: RDD[(BigInt, Long)], kind: String, p: Int, cap: Long, depth: Int, failAt: Int,
                 sortParts: Int): (Either[String, Vector[(BigInt, Long)]], Int, Int, Int) = {
    val (parted, delta) = kind match {
      case "sort" =>
        val sorted = atoms.sortByKey(ascending = true, numPartitions = p)
        val ends = sorted.mapPartitions { it =>
          if (!it.hasNext) Iterator.empty
          else { val first = it.next()._1; var last = first; while (it.hasNext) last = it.next()._1; Iterator((first, last)) }
        }.collect.toVector
        (sorted, cutDepthOfEnds(ends))
      case "subtree" =>
        val part = subtreePartitionerOf(atoms, p, depth)
        (sortedWithin(atoms, part), part.delta0)
      case "hash" =>
        val part = new HashPartitioner(p)
        (sortedWithin(atoms, part), leastSafeDepthOf(atoms, part, sortParts))
      case other => throw new IllegalArgumentException(s"EBHarness: unknown partitioner $other (sort, subtree, hash)")
    }
    val np = parted.getNumPartitions
    val local = parted.mapPartitions { it =>
      maybeFail(failAt, np)
      val r = MergeWalk.walk(it, cap, delta)
      Iterator((r.outputs, r.highWater))
    }.collect
    (MergeWalk.driver(local.flatMap(_._1).toVector, cap), delta, if (local.isEmpty) 0 else local.map(_._2).max, np)
  }

  /** kappa* on the driver, the reference every q is compared with (review S2): the validation points streamed
    * one partition at a time, labelled and located in s* on the driver, counted there. */
  def driverKappa(valid: RDD[(Long, Array[Double])], lab: ExactLabeller, transformed: Boolean,
                  loc: Selection.LabelLocator[BigInt]): Map[BigInt, Long] = {
    val m = scala.collection.mutable.HashMap.empty[BigInt, Long]
    valid.map(_._2).toLocalIterator.foreach { x =>
      lab(if (transformed) transform(x) else x).foreach { l => val c = loc.locate(l); m(c) = m.getOrElse(c, 0L) + 1L }
    }
    m.toMap
  }

  private def addCounts(z: Map[BigInt, Long], m: Map[BigInt, Long]): Map[BigInt, Long] =
    m.foldLeft(z) { case (acc, (c, v)) => acc.updated(c, acc.getOrElse(c, 0L) + v) }

  /** kappa*: the validation points (id, x) spread over q partitions by a hash of their id, labelled at the arm's depth
    * (through Cor-Transform's map when transformed), located in s* (Thm-DSSC (iv)), counted per partition and combined
    * by treeAggregate (an action: each partition's map counted once). A point outside the box has no label: in phin only. */
  def kappaOf(sc: SparkContext, valid: RDD[(Long, Array[Double])], lab: ExactLabeller, transformed: Boolean,
              loc: Selection.LabelLocator[BigInt], q: Int, seed: Long, failAt: Int): Map[BigInt, Long] = {
    val b = sc.broadcast((lab, loc))
    val k = valid.map { case (id, x) => ((Selection.mix64(seed + 17L * id) >>> 1) % q, x) }
      .partitionBy(new HashPartitioner(q))
      .mapPartitions { it =>
        maybeFail(failAt, q)
        val (lb, lc) = b.value
        val m = scala.collection.mutable.HashMap.empty[BigInt, Long]
        it.foreach { case (_, x) =>
          lb(if (transformed) transform(x) else x).foreach { l => val c = lc.locate(l); m(c) = m.getOrElse(c, 0L) + 1L }
        }
        Iterator(m.toMap)
      }.treeAggregate(Map.empty[BigInt, Long])(addCounts, addCounts)
    b.destroy()
    k
  }

  def sha(s: String): String =
    MessageDigest.getInstance("SHA-256").digest(s.getBytes("UTF-8")).map(x => "%02x".format(x & 0xff)).mkString

  def countsSha(m: Map[BigInt, Long]): String = sha(m.toVector.sortBy(_._1).map { case (c, v) => s"$c:$v" }.mkString(","))

  /** A search's fingerprint: its path's arcs, every scored state (state, round, exact numerator, the bits of its two
    * doubles), the final exact and float values, theta_hat. */
  def searchSha(r: Selection.SearchResult[BigInt]): String = {
    def bits(x: Double): Long = java.lang.Double.doubleToRawLongBits(x)
    sha(r.path.arcs.mkString(",") + "|" +
      r.scored.map(s => s"${s.state}:${s.round}:${s.exactNum}:${bits(s.asDouble)}:${bits(s.floatDelta)}").mkString(",") + "|" +
      r.finalExact.map { case (t, v) => s"$t:$v" }.mkString(",") + "|" +
      r.finalFloat.map { case (t, v) => s"$t:${bits(v)}" }.mkString(",") + "|" + r.thetaHat)
  }

  def main(args: Array[String]): Unit = {
    val kv = args.flatMap(a => a.split("=", 2) match { case Array(k, v) => Some(k -> v); case _ => None }).toMap
    val spec = kv.getOrElse("truth", "cross2d:t1")
    val ns = longs(kv, "ns", "10000")
    val seeds = longs(kv, "seeds", "20261202")
    val armNames = kv.getOrElse("arms", "A,B,C").split(",").map(_.trim).toVector
    val c = kv.getOrElse("c", "1").toDouble
    val alpha = kv.getOrElse("alpha", "0.5").toDouble
    val genParts = kv.getOrElse("genParts", "16").toInt
    val parts = longs(kv, "parts", "7,64").map(_.toInt)
    val draws = longs(kv, "M", "100000").head
    val mcParts = kv.getOrElse("mcParts", "16").toInt
    val checkMaxN = longs(kv, "checkMaxN", "100000").head
    val bursts = longs(kv, "bursts", "")
    // per the header, every default keeping the runs before it
    val roots = kv.getOrElse("roots", "R").split(",").map(_.trim).toVector
    val partitioners = kv.getOrElse("partitioners", "sort").split(",").map(_.trim).toVector
    val select = kv.getOrElse("select", "false").toBoolean
    val phi = kv.getOrElse("phi", "300").toInt
    val qs = longs(kv, "qs", "1,2,7,64").map(_.toInt)
    val paths = kv.getOrElse("paths", "Pc,P").split(",").map(_.trim).toVector
    val rules = kv.getOrElse("rules", "LeastCount,LeastDifference").split(",").map(_.trim).toVector.map {
      case "LeastCount" => Backtrack.LeastCount
      case "LeastDifference" => Backtrack.LeastDifference
      case other => throw new IllegalArgumentException(s"EBHarness: unknown rule $other")
    }
    val k = kv.getOrElse("k", "16").toInt
    val xi = kv.getOrElse("xi", "0.1").toDouble
    val eps0 = kv.getOrElse("eps0", "0.001").toDouble
    val fast = kv.getOrElse("fast", "false").toBoolean // Selection.search's float rounds, exact final candidates
    val failAt = kv.getOrElse("failAt", "-1").toInt
    val replay = kv.getOrElse("replay", "false").toBoolean
    val grid: Option[Int] = kv.get("grid").map(_.trim.toInt)
    // F2: above this many stored records the hash merge is SKIPPED (its driver walk holds almost every record)
    val hashMaxStored = longs(kv, "hashMaxStored", "500000").head
    // validated before any work
    roots.foreach(x => ExactRootBox.rootOf(x, Array(0.0), Array(1.0)))
    partitioners.foreach(x => require(Set("sort", "subtree", "hash")(x), s"EBHarness: unknown partitioner $x (sort, subtree, hash)"))
    paths.foreach(x => require(x == "Pc" || x == "P", s"EBHarness: unknown path $x (Pc, P)"))
    require(grid.forall(g => g >= -60 && g <= 60), s"EBHarness: grid ${grid.getOrElse("")} outside -60..60")
    require(!select || (k >= 2 && phi > 0 && phi < 1000 && qs.forall(_ >= 1)), "EBHarness: select needs k >= 2, 0 < phi < 1000, q >= 1")
    require(bursts.isEmpty || (!select && grid.isEmpty), "EBHarness: bursts compare the whole unsnapped sample: no select, no grid")

    val spark = SparkSession.builder.appName("EBHarness").getOrCreate()
    val sc = spark.sparkContext
    sc.setLogLevel("WARN")
    val fails = new FailureCount
    sc.addSparkListener(fails)
    // the driver's memory, named in a skipped hash record (F2-a); the harness's envelope fixes it (F2-c: no larger driver)
    val driverMem = s"spark.driver.memory ${sc.getConf.getOption("spark.driver.memory").getOrElse("unset")}, " +
      s"max heap ${Runtime.getRuntime.maxMemory} B, the fixed argument envelope"
    var injected = 0L
    var skippedCells = 0 // hash merges not run (F2): in the summary, so 'all pass' never reads as 'all ran' 
    val t0 = System.nanoTime
    def secs: String = f"${(System.nanoTime - t0) / 1e9}%.1f"
    def out(fields: (String, Any)*): Unit = println(json(fields: _*))
    val rows = Vector.newBuilder[String]
    var allPass = true
    val f = truth(spec)
    val d = f.dim

    for (n <- ns; seed <- seeds) {
      // each point and its side of the split a function of (seed, its generation id) alone (S2)
      val raw = sc.range(0L, n, 1L, genParts).map { id => val x = point(f, seed, id); (id, grid.fold(x)(g => snap(x, g))) }
      val trainRaw = raw.filter(p => !(select && Selection.isValidation(seed, p._1, phi))).map(_._2)
      val pts = trainRaw.filter(finite)
      val valid = raw.filter(p => select && Selection.isValidation(seed, p._1, phi) && finite(p._2))
      val (nOk, nBad, mins, maxs) = hull(trainRaw, d)
      val phin = if (select) valid.count else 0L
      val plus = ExactRootBox.fromHull(mins, maxs, unitFloor = true)
      val cap = math.ceil(math.pow(nOk.toDouble, alpha)).toLong
      val dPrime = math.ceil(c * math.log(nOk.toDouble) / math.log(2)).toInt
      val mcSeed = mix64(seed + 0x5eedL)

      for ((root, ri) <- roots.zipWithIndex) {
        val r = ExactRootBox.rootOf(root, mins, maxs)._1
        val role = if (root == "centred") "default (C_K)" else "alternative"
        out("check" -> "sample", "truth" -> spec, "n" -> n, "seed" -> seed, "root" -> root, "rootRole" -> role, "used" -> nOk,
          "nonFinite" -> nBad, "phin" -> phin, "grid" -> grid.map(_.toString).getOrElse("none"), "L" -> r.unitDepth, "dPrime" -> dPrime, "cap" -> cap,
          "sideExp" -> r.sideExp.mkString(" "), "RequalsRplus" -> (r == plus), "secs" -> secs)

        for (name <- armNames if name != "C" || ri == 0) {
          val a = arm(name, r, dPrime)
          val lab = a.box.labeller(a.depth)
          val tr = a.transformed
          def countsOf(): RDD[(BigInt, Long)] =
            pts.flatMap(x => lab(if (tr) transform(x) else x).map(l => (l, 1L))).reduceByKey(_ + _)
          val atoms = countsOf().persist(StorageLevel.MEMORY_AND_DISK_SER)
          val (stored, inBox, maxAtom, overFull) = atoms.map(p => (1L, p._2, p._2, if (p._2 > cap) 1L else 0L))
            .fold((0L, 0L, 0L, 0L))((x, y) => (x._1 + y._1, x._2 + y._2, math.max(x._3, y._3), x._4 + y._4))
          if (overFull > 0) out("check" -> "warning", "truth" -> spec, "n" -> n, "seed" -> seed, "root" -> root, "arm" -> name,
            "depth" -> a.depth, "overFull" -> overFull, "maxAtom" -> maxAtom, "cap" -> cap,
            "warning" -> s"(G) fails: $overFull finest cells hold more than the count limit, so s* is pi*_D (Lem-MergeNoG)")
          val sStar = atoms.sortByKey(ascending = true, numPartitions = 1)
            .mapPartitions(it => MergeWalk.walk(it, cap, 0).outputs.iterator).collect.toVector
          var same = sStar.map(_._2).sum == inBox
          for (kind <- partitioners; p <- parts) {
            if (kind == "hash" && stored > hashMaxStored) {
              // F2: decided BEFORE the merge from the driver's own count: hash at its least safe depth (near D) passes
              // almost every record to the driver walk, which the driver cannot hold at this size; SKIPPED, never a mean
              out("check" -> "merge", "arm" -> name, "root" -> root, "partitioner" -> kind, "partitions" -> p,
                "skipped" -> s"hash not run: $stored stored records > hashMaxStored $hashMaxStored ($driverMem)", "secs" -> secs)
              rows += f"$spec%-14s n=$n%9d root=$root%-7s arm=$name merge hash p=$p%2d SKIPPED ($stored stored > $hashMaxStored)"
              skippedCells += 1
            } else {
              val (res, delta, hw, np) = mergeUnder(if (replay) countsOf() else atoms, kind, p, cap, a.depth, failAt, genParts)
              if (failAt >= 0) injected += 1
              val ok = res == Right(sStar)
              same &&= ok
              out("check" -> "merge", "arm" -> name, "root" -> root, "partitioner" -> kind, "partitions" -> p,
                "actualPartitions" -> np, "delta" -> delta, "highWater" -> hw, "replay" -> replay, "sameAsOne" -> ok, "secs" -> secs)
            }
          }
          allPass &&= same

          val published =
            if (tr || nOk > checkMaxN) "skipped"
            else scala.util.Try {
              val box = a.box
              val rect = Rectangle((0 until d).map(j => toDouble(box.corner(j))).toVector,
                (0 until d).map(j => toDouble(box.upper(j))).toVector)
              val theirs = quickToLabeled(widestSideTreeRootedAt(rect), a.depth, pts.map(x => Vectors.dense(x)))
                .map { case (l, k) => (l.lab, k) }
              if (theirs.subtract(atoms).isEmpty && atoms.subtract(theirs).isEmpty) "PASS" else "FAIL"
            }.recover { case e: Throwable => "ERROR " + e.getClass.getSimpleName + ": " + e.getMessage }.get
          if (published != "skipped") allPass &&= published == "PASS"

          val hist = LeafHistogram.fromCounts(a.box, sStar.toMap, nOk)
          // f is not the snapped law: no L1 under grid
          val mc = if (grid.isDefined) None else Some(monteCarloL1(sc, f, hist, tr, mcSeed, draws, mcParts))
          val l1Fields: Seq[(String, Any)] = mc match {
            case Some((mom, outside)) => Seq("L1" -> mom.mean, "se" -> mom.stdErr, "draws" -> mom.n,
              "outside" -> outside.toDouble / draws)
            case None => Seq("L1" -> "skipped (grid: f is not the snapped law)")
          }
          val inCube =
            if (tr) -1
            else sStar.count { case (l, _) => Cells.bounds(a.box, l).forall { case (lo, hi) => lo <= 1.0 && hi > -1.0 } }
          out(Seq[(String, Any)]("check" -> "arm", "truth" -> spec, "n" -> n, "seed" -> seed, "root" -> root,
            "rootRole" -> role, "arm" -> name, "depth" -> a.depth, "stored" -> stored, "inBox" -> inBox, "maxAtom" -> maxAtom,
            "G" -> (maxAtom <= cap), "leaves" -> sStar.length, "leavesInCube" -> inCube, "mass" -> hist.mass) ++ l1Fields ++
            Seq[(String, Any)]("empBox" -> 2.0 * d / (nOk + 1), "merge" -> (if (same) "PASS" else "FAIL"),
              "published" -> published, "secs" -> secs): _*)
          val l1Text = mc.map { case (mom, outside) =>
            f"L1=${mom.mean}%.5f se=${mom.stdErr}%.5f outside=${outside.toDouble / draws}%.2e"
          }.getOrElse("L1=skipped(grid)")
          rows += f"$spec%-14s n=$n%9d seed=$seed%-9d root=$root%-7s arm=$name L=${r.unitDepth}%3d D=${a.depth}%3d " +
            f"leaves=${sStar.length}%7d G=${maxAtom <= cap}%-5s $l1Text merge=${if (same) "PASS" else "FAIL"} " +
            f"published=$published"

          if (select) {
            // kappa* on the driver (the reference, S2) and under every q; the gap search per rule and path on the driver's
            // kappa* and on each q's, fingerprinted, every q's compared with the driver's
            val loc = new Selection.LabelLocator(sStar.map(_._1))
            val kRef = driverKappa(valid, lab, tr, loc)
            // arm C's box [-1, 1)^d holds every transformed point: no validation point may fall outside it
            val outsideOk = !tr || kRef.values.sum == phin
            allPass &&= outsideOk
            out("check" -> "kappa-driver", "truth" -> spec, "n" -> n, "seed" -> seed, "root" -> root, "arm" -> name,
              "cells" -> kRef.size, "total" -> kRef.values.sum, "outsideBox" -> (phin - kRef.values.sum),
              "outsideOk" -> outsideOk, "sha256" -> countsSha(kRef),
              "scope" -> "the driver reference checks partitioning, aggregation and retries, not the labeller (ExactLabelSpec's job)",
              "secs" -> secs)
            val kaps = qs.map { q =>
              val kp = kappaOf(sc, valid, lab, tr, loc, q, seed, failAt)
              if (failAt >= 0) injected += 1
              (q, kp)
            }
            val kSame = kaps.forall(_._2 == kRef)
            allPass &&= kSame
            kaps.foreach { case (q, kp) =>
              out("check" -> "kappa", "truth" -> spec, "n" -> n, "seed" -> seed, "root" -> root, "arm" -> name, "q" -> q,
                "cells" -> kp.size, "total" -> kp.values.sum, "outsideBox" -> (phin - kp.values.sum), "sha256" -> countsSha(kp),
                "sameAsDriver" -> (kp == kRef), "secs" -> secs)
            }
            rows += f"$spec%-14s n=$n%9d root=$root%-7s arm=$name kappa* q=${qs.mkString(",")} against the driver's: " +
              f"${if (kSame) "same" else "DIFFERENT"}${if (outsideOk) "" else " OUTSIDE ARM C'S BOX"}"
            for (rule <- rules; pth <- paths) {
              val atomic = pth == "Pc"
              val states = Backtrack.steps(sStar, rule, atomic).steps.length + 1
              val dbar = Selection.dbarFor(states, phin)
              val ts = System.nanoTime
              val r0 = Selection.search(sStar, kRef, nOk, phin, a.depth, rule, k, xi, eps0, dbar, atomic, fast)
              val f0 = searchSha(r0)
              val got = kaps.map { case (_, kp) =>
                val res = Selection.search(sStar, kp, nOk, phin, a.depth, rule, k, xi, eps0, dbar, atomic, fast)
                (res, searchSha(res))
              }
              val sameSearch = got.forall(_._2 == f0)
              val settled = r0.settled && got.forall(_._1.settled)
              allPass &&= sameSearch && settled
              val claim = (if (atomic) "observed equal (Thm-Exact (ii) names P only)" else "Thm-Exact (ii)") +
                "; against the driver reference, which checks partitioning, aggregation and retries, not the labeller"
              out("check" -> "search", "truth" -> spec, "n" -> n, "seed" -> seed, "root" -> root, "arm" -> name,
                "rule" -> rule.toString, "path" -> pth, "states" -> states, "dbar" -> dbar, "u" -> r0.u.length,
                "rounds" -> r0.rounds, "thetaHat" -> r0.thetaHat, "epsFp" -> r0.epsFp, "settled" -> settled,
                "sha256" -> f0, "sameAsDriverForEveryQ" -> sameSearch, "claim" -> claim,
                "searchSecs" -> (System.nanoTime - ts) / 1e9, "secs" -> secs)
              rows += f"$spec%-14s n=$n%9d root=$root%-7s arm=$name search ${rule.toString}%-15s $pth%-2s |P|=$states%6d " +
                f"|U|=${r0.u.length}%3d theta_hat=${r0.thetaHat}%6d sha=${f0.take(16)} " +
                f"${if (sameSearch && settled) "same" else "DIFFERENT or UNSETTLED"} ($claim)"
            }
          }
          atoms.unpersist()
        }
      }

      if (bursts.exists(_ < nOk)) {
        val q = belowUnit(d, dPrime)
        val plusLab = plus.labeller(plus.unitDepth + dPrime)
        val batch = pts.flatMap(x => plusLab(x).map(l => (l, 1L))).reduceByKey(_ + _).persist(StorageLevel.MEMORY_AND_DISK_SER)
        for (b <- bursts if b < nOk) {
          val keyed = (0L until (n + b - 1) / b).map { i =>
            sc.range(i * b, math.min(n, (i + 1) * b), 1L, genParts).map(id => point(f, seed, id)).filter(finite)
              .map(x => (burstKey(x, q), 1L)).reduceByKey(_ + _)
          }
          val pooled = sc.union(keyed).reduceByKey(_ + _).map { case (k, m) => (codeOfKey(plus, plusLab, k, q), m) }
          val ok = batch.subtract(pooled).isEmpty && pooled.subtract(batch).isEmpty
          allPass &&= ok
          out("check" -> "bursts", "n" -> n, "seed" -> seed, "burst" -> b, "bursts" -> keyed.length,
            "sameAsOneBatch" -> ok, "secs" -> secs)
          rows += f"$spec%-14s n=$n%9d seed=$seed%-9d bursts of $b%d (${keyed.length}%d): ${if (ok) "PASS" else "FAIL"}"
        }
        batch.unpersist()
      }
    }

    if (failAt >= 0) {
      var w = 0 // the listener bus is asynchronous: wait for its events, at most a minute
      while (fails.count < injected && w < 600) { Thread.sleep(100); w += 1 }
      val ok = fails.count >= injected
      allPass &&= ok
      out("check" -> "failures", "failAt" -> failAt, "injected" -> injected, "observed" -> fails.count,
        "verdict" -> (if (ok) "PASS" else "FAIL"), "secs" -> secs)
      rows += s"failures: failAt=$failAt injected=$injected observed=${fails.count} ${if (ok) "PASS" else "FAIL"}"
    }

    out("check" -> "EB", "verdict" -> (if (allPass) "PASS" else "FAIL"), "skippedCells" -> skippedCells, "secs" -> secs)
    println("EB-RESULTS-BEGIN")
    rows.result().foreach(println)
    println(s"EB ${if (allPass) "PASS" else "FAIL"} in $secs s (cells not run: $skippedCells)")
    println("EB-RESULTS-END")
    spark.stop()
    if (!allPass) System.exit(1)
  }
}
