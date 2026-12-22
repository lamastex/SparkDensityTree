/*
 * SPDX-License-Identifier: Apache-2.0
 * Copyright 2026 The SparkDensityTree Authors
 *
 * The one-machine checks of the harness . Overlaid at
 * src/test/scala/l1mde/refined/EBHarnessSpec.scala; run with ias.spark submit --build-only --sbt "testOnly l1mde.refined.*".
 * Every piece of EBHarness that is not Spark: the truths and their points; Rmk-Bursts' root-free keys against the
 * exact labeller of R+; the transform arm; Cor-Safe (b) from the runs' ends; the merge of every arm on a sample cut
 * into contiguous runs as Spark's sort cuts it, against the one-partition walk; the Monte Carlo's pieces.
 * EBHarness's header: the BigInt subtree partitioner, safe at its root depth by brute force, its LPT bound and
 * its merge past depth 62 on R and C_K; leastSafeDepth against the brute-force least safe depth of hash and random
 * assignments; and on a local SparkContext the split by generation id across genParts 1 and 7 (S2), mergeUnder under
 * sort, subtree and hash at p = 1, 2, 7, leastSafeDepthOf against leastSafeDepth, driverKappa and kappaOf at q = 1, 2, 7,
 * on the truth and on its grid of side 8 (over-full finest cells: pi*), every result the one-machine one, and arm C's
 * kappa* counting every validation point; then the same laws with injected failures on local[2,4] (a failed task is
 * retried), CANCELED when another suite's context does not retry, and the listener counting every injected failure.
 */
package l1mde.refined

import org.apache.spark.{ HashPartitioner, SparkConf, SparkContext }
import org.scalatest.FunSuite
import scala.util.Random

class EBHarnessSpec extends FunSuite {
  import EBHarness._
  import EBTruths._

  private val Specs = Seq("cross2d:gauss", "cross2d:t1", "cross2d:t1.5", "cross10d:t2", "cross10d:gauss", "uniform:3",
    "radial:2:1.5:1", "ck:2:-1:0.03", "ck:5:2:0.05", "boundary:2:2:0.05:0.2", "shell:2:0.7:1.3", "shell:5:0.7:1.3",
    "cantor:2:10:irr", "cantor:1:12:0", "ell:t1:0,0:1000,1", "ell:gauss:1e6,0,5:1,1e-3,7")

  private def wantDim(s: String): Int = s.split(":") match {
    case Array("cross10d", _*) => 10
    case Array("cross2d", _*) => 2
    case Array("ell", _, mu, _) => mu.split(",").length
    case a => a(1).toInt // uniform:d, radial:d, ck:d, boundary:d, shell:d, cantor:d
  }

  private def hull(pts: Array[Array[Double]]): (Array[Double], Array[Double]) = {
    val d = pts.head.length
    (Array.tabulate(d)(j => pts.map(_(j)).min), Array.tabulate(d)(j => pts.map(_(j)).max))
  }

  /** Contiguous runs of a sorted list, empty ones included, as Spark's sort into p partitions may cut it. */
  private def randomRuns[T](r: Random, xs: Vector[T], p: Int): Vector[Vector[T]] = {
    val cuts = (Vector(0, xs.length) ++ Vector.fill(p - 1)(r.nextInt(xs.length + 1))).sorted
    cuts.sliding(2).map { case Vector(a, b) => xs.slice(a, b) }.toVector
  }

  test("every truth parses to a density of its dimension; its points are finite and a function of (seed, id)") {
    for (s <- Specs) {
      val f = truth(s)
      assert(f.dim == wantDim(s), s)
      for (id <- 0L until 500L) {
        val x = point(f, 7L, id)
        assert(finite(x) && x.sameElements(point(f, 7L, id)), s"$s id $id")
      }
    }
    assert(!finite(Array(0.0, Double.NaN)) && !finite(Array(Double.NegativeInfinity)))
    intercept[IllegalArgumentException](truth("cross3d:gauss"))
    intercept[IllegalArgumentException](kernel("cauchy"))
  }

  test("Rmk-Bursts: a point's root-free key maps to its label at depth L + D' of R+, whatever R+ holds it") {
    val r = new Random(1202)
    for (_ <- 1 to 300) {
      val f = truth(Specs(r.nextInt(Specs.length)))
      val scale = math.pow(10.0, (r.nextInt(13) - 6).toDouble)
      val seed = r.nextLong()
      val pts = Array.tabulate(2 + r.nextInt(40))(i => point(f, seed, i.toLong).map(_ * scale))
      val d = f.dim
      val dPrime = r.nextInt(60)
      val q = belowUnit(d, dPrime)
      assert(q.sum == dPrime && q.max - q.min <= 1)
      // the pooled box, and the box of a first burst alone: the keys do not change, only their map to codes
      for (k <- Seq(pts.length, 1 + r.nextInt(pts.length))) {
        val (mins, maxs) = hull(pts.take(k))
        val plus = ExactRootBox.fromHull(mins, maxs, unitFloor = true)
        val lab = plus.labeller(plus.unitDepth + dPrime)
        assert((0 until d).forall(j => lab.bisections(j) == plus.sideExp(j) + q(j)), "q_j bisections below the unit")
        for (x <- pts.take(k)) assert(lab(x).contains(codeOfKey(plus, lab, burstKey(x, q), q)), s"scale $scale, D' $dPrime")
      }
    }
  }

  test("Cor-Transform's arm: t maps R^d into [-1, 1)^d, of unit depth d, with the Jacobian prod_j (1 + |x_j|)^-2") {
    val r = new Random(1203)
    for (d <- 1 to 10) {
      val cube = unitCube(d)
      assert(cube.unitDepth == d && cube.contains(Array.fill(d)(-1.0)) && !cube.contains(Array.fill(d)(1.0)))
      for (_ <- 1 to 1000) {
        val x = Array.fill(d)((r.nextDouble() - 0.5) * 2 * math.pow(10.0, r.nextInt(13).toDouble))
        assert(cube.contains(transform(x)), x.mkString(","))
      }
    }
    for (_ <- 1 to 1000) {
      val x = (r.nextDouble() - 0.5) * 200
      val h = 1e-5
      val numeric = (transform(Array(x + h))(0) - transform(Array(x - h))(0)) / (2 * h)
      assert(math.abs(numeric / math.exp(logJacobian(Array(x))) - 1) < 1e-6, s"x = $x")
    }
    val a = arm("C", ExactRootBox.fromHull(Array(0.0, 0.0), Array(1.0, 1.0)), 7)
    assert(a.transformed && a.box == unitCube(2) && a.depth == 9)
  }

  test("cutDepthOfEnds is Partitioners.cutDepth of the runs whose ends it reads") {
    val r = new Random(1204)
    for (_ <- 1 to 600) {
      val depth = 1 + r.nextInt(300)
      val codes = Vector.fill(1 + r.nextInt(50))((BigInt(1) << depth) + BigInt(depth, r)).distinct.sorted
      val runs = randomRuns(r, codes.map(c => (c, 1L)), 1 + r.nextInt(6))
      assert(cutDepthOfEnds(runs.filter(_.nonEmpty).map(run => (run.head._1, run.last._1))) == Partitioners.cutDepth(runs))
    }
  }

  test("the harness's merge on one machine, every arm: contiguous runs at cutDepthOfEnds, local walks and the driver give W(0)") {
    val r = new Random(1205)
    for (s <- Seq("cross2d:t1", "cross2d:gauss", "uniform:2", "radial:2:1.5:1", "cross10d:t1"); n <- Seq(500, 3000)) {
      val f = truth(s)
      val pts = Array.tabulate(n)(i => point(f, 99L, i.toLong))
      val (mins, maxs) = hull(pts)
      val box = ExactRootBox.fromHull(mins, maxs)
      val cap = math.ceil(math.sqrt(n.toDouble)).toLong
      val dPrime = math.ceil(math.log(n.toDouble) / math.log(2)).toInt
      for (name <- Seq("A", "B", "C")) {
        val a = arm(name, box, dPrime)
        val lab = a.box.labeller(a.depth)
        val atoms = pts.flatMap(x => lab(if (a.transformed) transform(x) else x)).groupBy(identity)
          .map { case (l, v) => (l, v.length.toLong) }.toVector.sortBy(_._1)
        if (!a.transformed) assert(atoms.map(_._2).sum == n, "R holds the sample")
        val one = MergeWalk.walk(atoms.iterator, cap, 0).outputs
        for (p <- Seq(2, 7, 64)) {
          val runs = randomRuns(r, atoms, p)
          val delta = cutDepthOfEnds(runs.filter(_.nonEmpty).map(run => (run.head._1, run.last._1)))
          val local = runs.flatMap(run => MergeWalk.walk(run.iterator, cap, delta).outputs)
          assert(MergeWalk.driver(local, cap) == Right(one), s"$s n $n arm $name p $p")
        }
        if (atoms.forall(_._2 <= cap)) assert(one == MergeWalk.thresholdLeaves(atoms, cap), s"$s n $n arm $name")
        val hist = LeafHistogram.fromCounts(a.box, one.toMap, n)
        assert(hist.isAntichain && math.abs(hist.mass - atoms.map(_._2).sum.toDouble / n) < 1e-9)
      }
    }
  }

  // The jump truths (the team, 2026-12-03 ~22:55): f > 0 at every draw, f integrates to 1, the draws follow f.

  private val Jumps1 = Seq("ck:1:-1:0.03", "ck:1:2:0.05", "ck:1:10:0.05", "boundary:1:2:0.05:0.3", "shell:1:0.7:1.3",
    "cantor:1:12:irr", "cantor:1:12:0")

  /** The interval holding f's support in d = 1, for the quadrature. */
  private def support1(s: String): (Double, Double) = s.split(":") match {
    case Array("shell", _, _, r2) => (-r2.toDouble, r2.toDouble)
    case Array("cantor", _, _, o) => val t = if (o == "irr") math.sqrt(2.0) - 1 else o.toDouble; (t, t + 1)
    case _ => (0.0, 1.0)
  }

  test("the jump truths: f > 0 at every draw; in d = 1 f integrates to 1 and the draws follow its CDF; refusals") {
    for (s <- Specs.filter(x => Set("ck", "boundary", "shell", "cantor")(x.split(":")(0)))) {
      val f = truth(s)
      assert(!f.positiveEverywhere, s)
      for (id <- 0L until 5000L) {
        val x = point(f, 11L, id)
        assert(finite(x) && f.logDensity(x) > Double.NegativeInfinity, s"$s id $id")
      }
    }
    for (s <- Jumps1) {
      val f = truth(s)
      val (a, b) = support1(s)
      val g = if (s.startsWith("cantor")) 1 << 22 else 1 << 20 // the midpoint rule; its error at a jump is below w f
      val w = (b - a) / g
      val cdf = new Array[Double](g + 1)
      for (i <- 0 until g) cdf(i + 1) = cdf(i) + w * math.exp(f.logDensity(Array(a + (i + 0.5) * w)))
      assert(math.abs(cdf(g) - 1) < 5e-3, s"$s integrates to ${cdf(g)}")
      val n = 20000
      val xs = Array.tabulate(n)(i => point(f, 12L, i.toLong)(0)).sorted
      val ks = (1 to 49).map { q =>
        val i = q * (g / 50)
        val below = java.util.Arrays.binarySearch(xs, a + i * w) match { case k if k >= 0 => k; case k => -k - 1 }
        math.abs(below.toDouble / n - cdf(i))
      }.max
      assert(ks < 0.02, s"$s: the draws' CDF is $ks from f's")
    }
    for (bad <- Seq("ck:2:-2:0.1", "ck:2:1:0.5", "ck:2:1.5:0.1", "boundary:2:2:0.05:1", "shell:2:1.3:0.7", "cantor:1:25:0"))
      intercept[IllegalArgumentException](truth(bad))
  }

  test("the shell: its volume against a Monte Carlo count in the cube, and the radius of its draws") {
    val r = new Random(1208)
    for (d <- Seq(2, 5)) {
      val f = new SphericalShell(d, 0.7, 1.3)
      val m = 400000
      val p = (1 to m).count(_ => f.inside(Array.fill(d)((r.nextDouble() * 2 - 1) * 1.3))).toDouble / m
      val (vol, se) = (p * math.pow(2.6, d), math.sqrt(p * (1 - p) / m) * math.pow(2.6, d))
      assert(math.abs(vol - math.exp(f.logVolume)) < 4 * se, s"d $d: $vol against ${math.exp(f.logVolume)}")
      val n = 20000
      val below = (0 until n).count(i => Special.norm(point(f, 13L, i.toLong)) < 1.0).toDouble / n
      val want = (1 - math.pow(0.7, d)) / (math.pow(1.3, d) - math.pow(0.7, d))
      assert(math.abs(below - want) < 4 * math.sqrt(want * (1 - want) / n), s"d $d: P(|X| < 1) = $below against $want")
    }
  }

  test("the fat Cantor set: 2^N intervals of measure 1/2 + 2^-(N+1), f = 1/measure on them and 0 on the gaps") {
    for (n <- Seq(0, 1, 2, 7, 12); o <- Seq(0.0, math.sqrt(2.0) - 1)) {
      val f1 = new FatCantor(1, n, o)
      val f2 = new FatCantor(2, n, o)
      var iv = Vector((0.0, 1.0))
      var gaps = Vector.empty[(Double, Double)]
      for (k <- 1 to n) iv = iv.flatMap { case (a, b) =>
        val (m, h) = ((a + b) / 2, math.pow(4.0, -k) / 2)
        gaps :+= ((m - h, m + h))
        Vector((a, m - h), (m + h, b))
      }
      assert(iv.length == 1 << n && iv.map { case (a, b) => b - a }.sum == f1.measure, s"N $n: the measure, exactly")
      val inMid = iv.map { case (a, b) => (a + b) / 2 + o }
      val gapMid = gaps.map { case (a, b) => (a + b) / 2 + o }
      assert(inMid.forall(x => f1.logDensity(Array(x)) == -math.log(f1.measure)), s"N $n offset $o")
      assert(gapMid.forall(x => f1.logDensity(Array(x)) == Double.NegativeInfinity), s"N $n offset $o")
      for (x <- inMid.take(50); y <- gapMid.take(50)) {
        assert(f2.logDensity(Array(x, x)) == -2 * math.log(f2.measure))
        assert(f2.logDensity(Array(x, y)) == Double.NegativeInfinity && f2.logDensity(Array(y, x)) == Double.NegativeInfinity)
      }
    }
    assert(new FatCantor(1, 24, 0.0).measure == 0.5 + math.pow(2.0, -25))
  }

  test("Moments: merged over any split, the count, mean and squared deviations of one pass") {
    val r = new Random(1206)
    for (_ <- 1 to 200) {
      val ts = Vector.fill(2 + r.nextInt(300))(r.nextGaussian() * 3 + 1)
      val whole = ts.foldLeft(Moments(0L, 0.0, 0.0))(_ add _)
      val merged = randomRuns(r, ts, 1 + r.nextInt(8)).map(_.foldLeft(Moments(0L, 0.0, 0.0))(_ add _))
        .reduce(_ merge _)
      val mean = ts.sum / ts.length
      assert(whole.n == ts.length && merged.n == ts.length)
      assert(math.abs(whole.mean - mean) < 1e-12 && math.abs(merged.mean - mean) < 1e-12)
      val m2 = ts.map(t => (t - mean) * (t - mean)).sum
      assert(math.abs(whole.m2 - m2) < 1e-9 * (1 + m2) && math.abs(merged.m2 - m2) < 1e-9 * (1 + m2))
    }
  }

  test("L1Evaluator.term is 1 + m - 2 min(1, f_n / f), with f_n = 0 at log -infinity and f = 0 refused") {
    val r = new Random(1207)
    for (_ <- 1 to 1000) {
      val (lf, lh, m) = (r.nextGaussian() * 5, r.nextGaussian() * 5, r.nextDouble() * 2)
      assert(math.abs(L1Evaluator.term(lf, lh, m) - (1 + m - 2 * math.min(1.0, math.exp(lh - lf)))) < 1e-12)
      assert(L1Evaluator.term(lf, Double.NegativeInfinity, m) == 1 + m)
    }
    assert(L1Evaluator.term(Double.PositiveInfinity, 0.0, 1.0) == 2.0, "an explosion point of f")
    intercept[IllegalArgumentException](L1Evaluator.term(Double.NegativeInfinity, 0.0, 1.0))
  }

  // the exactness simulation (EBHarness's header).

  /** The count map of a sample at one depth of a root box, in left-right order. */
  private def countMap(pts: Array[Array[Double]], lab: ExactLabeller): Vector[(BigInt, Long)] =
    pts.flatMap(lab(_)).groupBy(identity).map { case (l, v) => (l, v.length.toLong) }.toVector.sortBy(_._1)

  test("the BigInt subtree partitioner is safe at its root depth, holds LPT's bound, and merges to W(0) past depth 62") {
    for (s <- Seq("cross2d:t1", "ell:t1:0,0:1000,1"); root <- Seq("R", "centred"); n <- Seq(400, 3000)) {
      val pts = Array.tabulate(n)(i => point(truth(s), 41L, i.toLong))
      val (mins, maxs) = hull(pts)
      val box = ExactRootBox.rootOf(root, mins, maxs)._1
      val depth = box.unitDepth + 70
      val cap = math.ceil(math.sqrt(n.toDouble)).toLong
      val atoms = countMap(pts, box.labeller(depth))
      assert(atoms.map(_._2).sum == n && atoms.forall(_._1.bitLength - 1 == depth) && depth > 62)
      val codes = atoms.map(_._1)
      val one = MergeWalk.walk(atoms.iterator, cap, 0).outputs
      for (p <- Seq(1, 2, 7, 64)) {
        def distinctAt(h: Int): Int = codes.map(_ >> (depth - h)).distinct.length
        val d0 = snapDepth(h => distinctAt(h).toLong, depth, p)
        assert(d0 == (0 to depth).find(h => distinctAt(h) >= 4 * p).getOrElse(depth), "Partitioners.snapDepth's rule")
        val roots = atoms.groupBy(_._1 >> (depth - d0)).map { case (c, v) => (c, v.length.toLong) }.toVector
        val part = new SubtreeCodePartitioner(depth, d0, subtreeAssign(roots, p), p)
        assert(atoms.groupBy(_._1 >> (depth - d0)).values.forall(_.map(a => part.getPartition(a._1)).distinct.length == 1),
          s"(Safe-1) at d0 = $d0, $s $root n $n p $p")
        assert(leastSafeDepth(codes, l => part.getPartition(l)) <= d0)
        val load = Array.fill(p)(0L)
        atoms.foreach(a => load(part.getPartition(a._1)) += 1L)
        val rMax = roots.map(_._2).max
        assert(load.max * p <= atoms.length + (p - 1) * rMax, s"LPT's bound at p $p")
        val local = (0 until p).flatMap(k => MergeWalk.walk(atoms.filter(a => part.getPartition(a._1) == k).iterator, cap, d0).outputs)
        assert(MergeWalk.driver(local, cap) == Right(one), s"$s $root n $n p $p")
      }
    }
  }

  test("leastSafeDepth is the brute-force least safe depth of hash and random assignments; the merge at it gives W(0)") {
    val r = new Random(1210)
    for (_ <- 1 to 300) {
      val depth = 1 + r.nextInt(200)
      val codes = Vector.fill(1 + r.nextInt(80))((BigInt(1) << depth) + BigInt(depth, r)).distinct.sorted
      val p = 1 + r.nextInt(7)
      val cap = 1L + r.nextInt(20)
      val atoms = codes.map(c => (c, 1L + r.nextInt(2 * cap.toInt))) // over-full cells too (Lem-MergeNoG)
      val one = MergeWalk.walk(atoms.iterator, cap, 0).outputs
      val hp = new HashPartitioner(p)
      val random = codes.map(c => c -> r.nextInt(p)).toMap
      for (assign <- Seq[BigInt => Int](l => hp.getPartition(l), random)) {
        val delta = leastSafeDepth(codes, assign)
        val brute = (0 to depth).find(dl => codes.groupBy(_ >> (depth - dl)).values.forall(_.map(assign).distinct.length == 1)).get
        assert(delta == brute, s"depth $depth, p $p")
        val local = (0 until p).flatMap(k => MergeWalk.walk(atoms.filter(a => assign(a._1) == k).iterator, cap, delta).outputs)
        assert(MergeWalk.driver(local, cap) == Right(one))
      }
    }
  }

  /** The laws on a local SparkContext under the failures `fails` (-1: none); returns the injections made. */
  private def planALaws(sc: SparkContext, fails: Seq[Int]): Long = {
    var injected = 0L
    locally {
      val f = truth("cross2d:t1")
      val (n, seed, phi) = (3000L, 77L, 300)
      def sample(gp: Int) = sc.range(0L, n, 1L, gp).map(id => (id, point(f, seed, id)))
      // S2: the split is a function of the generation id, the same for 1 and 7 generating partitions
      val v1 = sample(1).filter(p => Selection.isValidation(seed, p._1, phi)).keys.collect.toSet
      val v7 = sample(7).filter(p => Selection.isValidation(seed, p._1, phi)).keys.collect.toSet
      assert(v1 == v7 && v1.nonEmpty && v1.size < n)
      val raw = sample(3)
      // the grid of side 8 (g = -3) ties most points: a smaller cell can stay under the count limit at this n
      for (grid <- Seq(Option.empty[Int], Some(-3)); root <- Seq("R", "centred")) {
        val g = grid.getOrElse(0)
        val train = raw.filter(p => !Selection.isValidation(seed, p._1, phi)).map(p => grid.fold(p._2)(gg => snap(p._2, gg)))
        val valid = raw.filter(p => Selection.isValidation(seed, p._1, phi)).mapValues(x => grid.fold(x)(gg => snap(x, gg)))
        val trA = train.collect
        val (mins, maxs) = hull(trA)
        val box = ExactRootBox.rootOf(root, mins, maxs)._1
        val depth = box.unitDepth + 12
        val lab = box.labeller(depth)
        val cap = math.ceil(math.sqrt(trA.length.toDouble)).toLong
        val atoms = train.flatMap(x => lab(x).map(l => (l, 1L))).reduceByKey(_ + _)
        val sorted = countMap(trA, lab)
        val one = MergeWalk.walk(sorted.iterator, cap, 0).outputs
        if (grid.isDefined)
          assert(sorted.exists(_._2 > cap) && one.exists(_._2 > cap), "the grid makes over-full finest cells, leaves of pi*")
        for (kind <- Seq("sort", "subtree", "hash"); p <- Seq(1, 2, 7); fa <- fails) {
          val (res, _, _, np) = mergeUnder(atoms, kind, p, cap, depth, fa, 3)
          if (fa >= 0) injected += 1
          assert(res == Right(one) && np >= 1 && np <= p, s"grid $g root $root $kind p $p failAt $fa")
        }
        // F1-a: Spark's external sorter gives every partition the in-memory sort's sequence (a pure memory change)
        for (p <- Seq(1, 2, 7); part <- Seq[org.apache.spark.Partitioner](subtreePartitionerOf(atoms, p, depth), new HashPartitioner(p))) {
          val inMemory = atoms.partitionBy(part).mapPartitions(it => Iterator(it.toVector.sortBy(_._1))).collect.toVector
          val external = sortedWithin(atoms, part).mapPartitions(it => Iterator(it.toVector)).collect.toVector
          assert(external == inMemory, s"grid $g root $root p $p ${part.getClass.getSimpleName}")
        }
        // review S4: the distributed least safe depth is the driver's
        for (p <- Seq(1, 2, 7)) {
          val hp = new HashPartitioner(p)
          assert(leastSafeDepthOf(atoms, hp, 3) == leastSafeDepth(sorted.map(_._1), l => hp.getPartition(l)), s"grid $g root $root p $p")
        }
        val loc = new Selection.LabelLocator(one.map(_._1))
        val want = valid.collect.flatMap(p => lab(p._2)).map(loc.locate).groupBy(identity).map { case (c, v) => (c, v.length.toLong) }
        assert(driverKappa(valid, lab, false, loc) == want, s"grid $g root $root: the driver's kappa*")
        for (q <- Seq(1, 2, 7); fa <- fails) {
          assert(kappaOf(sc, valid, lab, false, loc, q, seed, fa) == want, s"grid $g root $root q $q failAt $fa")
          if (fa >= 0) injected += 1
        }
      }
      // arm C (transformed onto [-1, 1)^d, root-free): its box holds every point, so kappa* counts every validation point
      val trC = raw.filter(p => !Selection.isValidation(seed, p._1, phi)).map(_._2).collect
      val validC = raw.filter(p => Selection.isValidation(seed, p._1, phi))
      val cube = unitCube(2)
      val labC = cube.labeller(cube.unitDepth + 12)
      val oneC = MergeWalk.walk(countMap(trC.map(transform), labC).iterator, math.ceil(math.sqrt(trC.length.toDouble)).toLong, 0).outputs
      val locC = new Selection.LabelLocator(oneC.map(_._1))
      val wantC = driverKappa(validC, labC, true, locC)
      assert(wantC.values.sum == validC.count, "arm C: no validation point outside [-1, 1)^d")
      for (q <- Seq(1, 7); fa <- fails) {
        assert(kappaOf(sc, validC, labC, true, locC, q, seed, fa) == wantC, s"arm C q $q failAt $fa")
        if (fa >= 0) injected += 1
      }
      // review N1: on three keys Spark's sort makes fewer than the 7 partitions asked; the merge is still W(0) and the
      // injected failure goes to a partition that exists (failAt mod the partitions made)
      val few = sc.parallelize(Seq((BigInt(1024 + 3), 5L), (BigInt(1024 + 700), 2L), (BigInt(1024 + 1000), 9L)), 2)
      val oneFew = MergeWalk.walk(few.collect.toVector.sortBy(_._1).iterator, 20L, 0).outputs
      for (fa <- fails) {
        val (res, _, _, np) = mergeUnder(few, "sort", 7, 20L, 10, fa, 2)
        if (fa >= 0) injected += 1
        assert(np < 7 && res == Right(oneFew), s"few keys under sort: np $np, failAt $fa")
      }
    }
    injected
  }

  /** Stops the context only if this suite made it (another suite's, from getOrCreate, is that suite's to stop). */
  private def stopOwn(sc: SparkContext): Unit = if (sc.appName == "EBHarnessSpec") sc.stop()

  test("a local SparkContext: the split by id, every partitioner and p give s*, kappa* for every q and on the driver") {
    val sc = SparkContext.getOrCreate(new SparkConf().setMaster("local[2,4]").setAppName("EBHarnessSpec"))
    try planALaws(sc, Seq(-1)) finally stopOwn(sc)
  }

  test("local[2,4]: the same laws with injected failures, each retried and counted by the listener") {
    val sc = SparkContext.getOrCreate(new SparkConf().setMaster("local[2,4]").setAppName("EBHarnessSpec"))
    try {
      // review S3: a context made by another suite may not retry a failed task; then this law is CANCELED, never skipped silently
      assume(sc.master == "local[2,4]", s"the active context is ${sc.master}, which does not retry a failed task")
      val fc = new FailureCount
      sc.addSparkListener(fc)
      val injected = planALaws(sc, Seq(0, 5))
      var w = 0 // the listener bus is asynchronous
      while (fc.count < injected && w < 300) { Thread.sleep(100); w += 1 }
      assert(injected > 0 && fc.count >= injected, s"${fc.count} failed attempts observed, $injected injected")
    } finally stopOwn(sc)
  }

  test("snap floors every coordinate to the 2^-g grid exactly") {
    val r = new Random(1211)
    for (_ <- 1 to 2000) {
      val g = r.nextInt(30)
      val x = Array.fill(3)((r.nextDouble() - 0.5) * math.pow(10.0, (r.nextInt(12) - 4).toDouble))
      val y = snap(x, g)
      for (j <- 0 until 3) {
        val k = java.lang.Math.scalb(y(j), g)
        assert(k == math.floor(k) && y(j) <= x(j) && x(j) - y(j) < java.lang.Math.scalb(1.0, -g), s"x ${x(j)}, g $g")
      }
    }
  }
}
