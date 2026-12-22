/*
 * SPDX-License-Identifier: Apache-2.0
 * Copyright 2026 The SparkDensityTree Authors
 *
 * Tests of the selection (the E1c plan): B8's split, point
 * location, the completion, and the gap search with exact scores. Overlaid at
 * src/test/scala/l1mde/refined/SelectionSpec.scala. In the monograph's labels:
 *   Dfn-Exec (X1): the split is a function of (seed, id) alone, with the asked fraction.
 *   Thm-DSSC (iv): locate equals the brute-force walk down the internal nodes of s*.
 *   the completion of s* tiles the root box.
 *   Thm-DSSC (i), (ii), (iv): with every state of P scored, the gap search's exact Delta (from kappa*) equals a brute
 *     force over all depth-D cells and every validation point, which shares no code with it.
 *   A.10: the search ends with every gap settled, U holds s* and the root, theta_hat is the first exact minimiser,
 *     and the result is a function of the counts (a shuffled input gives the same result).
 *   A.10's targets (Dfn-Pipeline (4), Lem-Rounds (b)): round 1 has at most k states, for j = 0..k-2 the first state
 *     whose arc length reaches arc(P) j / (k - 1) and the root; each bisection state is the first reaching its gap's
 *     midpoint; both exactly (no floor).
 *   Thm-Certified: on a known density, whenever the event E = {Delta(A_P) <= Dbar} holds, the error of theta_hat is at
 *     most 3 (1 + xi) min over P + 3 eps0 + 4 Dbar.
 */
package l1mde.refined

import org.scalatest.FunSuite
import scala.util.Random
import MergeWalk.Atom

class SelectionSpec extends FunSuite {

  private val D = 10

  /** n points of a 1-d piecewise-constant density with breakpoints at multiples of 1/4, as depth-D labels. */
  private def sample(r: Random, n: Int, masses: Seq[Double]): Vector[Long] = {
    val cum = masses.scanLeft(0.0)(_ + _).tail
    Vector.fill(n) {
      val u = r.nextDouble() * cum.last
      val piece = cum.indexWhere(_ > u)
      val x = (piece + r.nextDouble()) / masses.length
      (1L << D) | math.min((x * (1L << D)).toLong, (1L << D) - 1)
    }
  }

  private def sStar(train: Vector[Long], cap: Long): Vector[Atom] = {
    val cells = train.groupBy(identity).map { case (c, xs) => (Label64(c), xs.length.toLong) }.toVector
      .sortBy(_._1)(MergeWalk.byLeftEnd)
    MergeWalk.thresholdLeaves(cells, cap)
  }

  /** The leaf of state t containing the depth-D cell x, by walking down from the root (shares no code with gapSearch). */
  private def leafAt(x: Long, internalAt: Long => Boolean): Long = {
    var h = 0
    while (h < D && internalAt(x >>> (D - h))) h += 1
    x >>> (D - h)
  }

  test("Dfn-Exec (X1): the split depends on (seed, id) alone and takes the asked fraction") {
    val ids = 0L until 100000L
    val first = ids.count(i => Selection.isValidation(7L, i, 300))
    assert(ids.count(i => Selection.isValidation(7L, i, 300)) == first)
    assert(math.abs(first - 30000) < 3 * math.sqrt(100000 * 0.3 * 0.7), s"$first validation points of 100000")
    assert(ids.count(i => Selection.isValidation(8L, i, 300)) != first || first == 30000)
  }

  test("Thm-DSSC (iv): locate equals the walk down the internal nodes of s*; the completion tiles the box") {
    val r = new Random(61)
    for (_ <- 1 to 300) {
      val train = sample(r, 50 + r.nextInt(2000), Seq.fill(4)(0.1 + r.nextDouble()))
      val cap = 1L + r.nextInt(60)
      val stored = sStar(train, cap)
      val internal = BacktrackL64.internalCodes(stored)
      val loc = new SelectionL64.Locator(stored.map(_._1))
      for (_ <- 1 to 200) {
        val x = (1L << D) | r.nextInt(1 << D).toLong
        assert(loc.locate(Label64(x)).code == leafAt(x, internal.contains), s"locate($x)")
      }
      val comp = SelectionL64.completion(stored)
      assert(comp.map(l => 1L << (D - l.depth)).sum == (1L << D))
      assert(MergeWalk.isAntichainSorted(comp))
    }
  }

  test("Thm-DSSC (i), (ii), (iv): with every state scored, the exact Delta from kappa* equals a per-point brute force") {
    val r = new Random(62)
    for (_ <- 1 to 15) {
      val train = sample(r, 200 + r.nextInt(300), Seq.fill(4)(0.1 + r.nextDouble()))
      val cap = 20L + r.nextInt(40)
      val stored = sStar(train, cap)
      val nPrime = train.length.toLong
      val vals = sample(r, 100 + r.nextInt(400), Seq.fill(4)(0.1 + r.nextDouble()))
      val outside = r.nextInt(20).toLong
      val phin = vals.length + outside
      val loc = new SelectionL64.Locator(stored.map(_._1))
      val kappa = vals.groupBy(v => loc.locate(Label64(v)).code).map { case (c, xs) => (c, xs.length.toLong) }
      for (rule <- Seq(Backtrack.LeastCount, Backtrack.LeastDifference)) {
        val merges = BacktrackL64.path(stored, rule)
        val h = merges.length
        val res = SelectionL64.gapSearch(stored, kappa, nPrime, phin, D, rule, h + 1, 0.1, 1e-3, 0.05)
        assert(res.u == (0 to h).toVector, "k = |P| scores every state")
        // brute force
        val tau = merges.zipWithIndex.map { case (m, i) => (m.node.code, i) }.toMap
        val counts = BacktrackL64.nodeCounts(stored)
        val cellsAll = (0L until (1L << D)).map(i => (1L << D) | i).toArray
        // n' 2^D times the mass of f_t on each depth-D cell, which is also n' f_t there: count(L) 2^|L|
        val dens = (0 to h).map { t =>
          cellsAll.map { x => val l = leafAt(x, c => tau.getOrElse(c, -1) >= t); counts.getOrElse(l, 0L) << Label64(l).depth }
        }.toArray
        val valIdx = vals.map(x => (x - (1L << D)).toInt)
        val nd = BigInt(nPrime) * BigInt(1L << D)
        val best = Array.fill(h + 1)(BigInt(0))
        for (a <- 0 to h; b <- 0 to h if a != b) {
          val inA = cellsAll.indices.filter(i => dens(a)(i) > dens(b)(i))
          val inASet = inA.toSet
          val nA = valIdx.count(inASet.contains).toLong
          for (t <- 0 to h) {
            val s = inA.map(i => dens(t)(i)).sum
            val num = (BigInt(phin) * BigInt(s) - nd * BigInt(nA)).abs
            if (num > best(t)) best(t) = num
          }
        }
        for (t <- 0 to h) assert(res.finalExact.find(_._1 == t).get._2 == best(t), s"Delta of state $t, rule $rule")
      }
    }
  }

  test("A.10: every gap settled, s* and the root in U, theta_hat the first exact minimiser, a function of the counts") {
    val r = new Random(63)
    for (_ <- 1 to 100) {
      val train = sample(r, 500 + r.nextInt(3000), Seq.fill(4)(0.1 + r.nextDouble()))
      val stored = sStar(train, 4L + r.nextInt(40))
      val vals = sample(r, 300 + r.nextInt(1000), Seq.fill(4)(0.1 + r.nextDouble()))
      val loc = new SelectionL64.Locator(stored.map(_._1))
      val kappa = vals.groupBy(v => loc.locate(Label64(v)).code).map { case (c, xs) => (c, xs.length.toLong) }
      for (rule <- Seq(Backtrack.LeastCount, Backtrack.LeastDifference)) {
        val k = 2 + r.nextInt(8)
        val res = SelectionL64.gapSearch(stored, kappa, train.length, vals.length, D, rule, k, 0.1, 1e-3, 0.02)
        assert(res.settled && res.u.head == 0 && res.u.last == res.pathLength)
        val minNum = res.finalExact.map(_._2).min
        assert(res.thetaHat == res.finalExact.filter(_._2 == minNum).map(_._1).min)
        val again = SelectionL64.gapSearch(r.shuffle(stored), kappa, train.length, vals.length, D, rule, k, 0.1, 1e-3, 0.02)
        assert(again == res, "the search is a function of the counts")
      }
    }
  }

  test("fast (Cor-Transfer): float rounds and exact final candidates give the exact search's U and theta_hat") {
    val r = new Random(66)
    for (_ <- 1 to 60) {
      val train = sample(r, 500 + r.nextInt(3000), Seq.fill(4)(0.1 + r.nextDouble()))
      val stored = sStar(train, 4L + r.nextInt(40))
      val vals = sample(r, 300 + r.nextInt(1000), Seq.fill(4)(0.1 + r.nextDouble()))
      val loc = new SelectionL64.Locator(stored.map(_._1))
      val kappa = vals.groupBy(v => loc.locate(Label64(v))).map { case (c, xs) => (c, xs.length.toLong) }
      for (rule <- Seq(Backtrack.LeastCount, Backtrack.LeastDifference); atomic <- Seq(false, true)) {
        val k = 2 + r.nextInt(8)
        def run(fast: Boolean) =
          Selection.search(stored, kappa, train.length, vals.length, D, rule, k, 0.1, 1e-3, 0.02, atomic, fast)
        val (ex, fa) = (run(false), run(true))
        assert(fa.settled && fa.u == ex.u && fa.rounds == ex.rounds, s"rule $rule, atomic $atomic")
        assert(fa.thetaHat == ex.thetaHat, "theta_hat as exact")
        val cand = fa.finalExact.map(_._1)
        assert(cand.contains(fa.thetaHat) && cand.forall(fa.u.contains))
        assert(cand.forall(t => fa.finalExact.find(_._1 == t) == ex.finalExact.find(_._1 == t)), "exact scores")
        assert(fa.epsFp < 1e-12 && fa.finalFloat.map(_._1) == fa.u)
      }
    }
  }

  test("A.10's targets: every start and bisection state is the first state whose arc length reaches its exact target") {
    val r = new Random(65)
    for (_ <- 1 to 60) {
      val train = sample(r, 500 + r.nextInt(3000), Seq.fill(4)(0.1 + r.nextDouble()))
      val stored = sStar(train, 4L + r.nextInt(40))
      val vals = sample(r, 300 + r.nextInt(1000), Seq.fill(4)(0.1 + r.nextDouble()))
      val loc = new SelectionL64.Locator(stored.map(_._1))
      val kappa = vals.groupBy(v => loc.locate(Label64(v)).code).map { case (c, xs) => (c, xs.length.toLong) }
      for (rule <- Seq(Backtrack.LeastCount, Backtrack.LeastDifference)) {
        val k = 2 + r.nextInt(8)
        val res = SelectionL64.gapSearch(stored, kappa, train.length, vals.length, D, rule, k, 0.1, 1e-3, 0.02)
        val arcs = res.arcs.map(BigInt(_))
        val h = res.pathLength
        /** The first state along P (from s*, index 0) whose arc length satisfies `reaches`, by a plain loop. */
        def first(reaches: BigInt => Boolean): Int = { var t = 0; while (!reaches(arcs(t))) t += 1; t }
        val byRound = res.scored.groupBy(_.round).map { case (rd, ss) => (rd, ss.map(_.state).sorted) }
        assert(byRound(1).length <= k, s"at most k states in round 1 (Lem-Rounds (b)), k = $k")
        if (k <= h && arcs(h) > 0) {
          // round 1: for j = 0..k-2 the first state reaching arc(P) j / (k - 1) exactly (j = 0 is s*), and the root
          val start = ((0 until k - 1).map(j => first(a => a * (k - 1) >= arcs(h) * j)) ++ Seq(0, h)).distinct.sorted
          assert(byRound(1) == start.toVector, s"start states, k = $k")
        }
        // later rounds: in its gap (a, b) of the U before that round, the first state reaching the midpoint exactly
        for (rd <- byRound.keys.toSeq.sorted if rd >= 2; t <- byRound(rd)) {
          val before = res.scored.filter(_.round < rd).map(_.state).sorted
          val a = before.filter(_ < t).max
          val b = before.filter(_ > t).min
          val want = math.min(math.max(first(x => (x - arcs(a)) * 2 >= arcs(b) - arcs(a)), a + 1), b - 1)
          assert(t == want, s"round $rd, gap ($a, $b)")
        }
      }
    }
  }

  test("Thm-Certified: on E, the error of theta_hat is within 3 (1 + xi) min over P + 3 eps0 + 4 Dbar") {
    val r = new Random(64)
    val masses = Seq(0.02, 0.03, 0.475, 0.475) // the three-leaf density of Ex-PathInflation on quarters
    val fOn = masses.map(_ * 4) // its value on each quarter
    var onE = 0
    for (_ <- 1 to 10; rule <- Seq(Backtrack.LeastCount, Backtrack.LeastDifference)) {
      val train = sample(r, 4000, masses)
      val vals = sample(r, 2000, masses)
      val stored = sStar(train, 64L)
      val loc = new SelectionL64.Locator(stored.map(_._1))
      val kappa = vals.groupBy(v => loc.locate(Label64(v)).code).map { case (c, xs) => (c, xs.length.toLong) }
      val merges = BacktrackL64.path(stored, rule)
      val h = merges.length
      val dbar = Selection.dbarFor(h + 1, vals.length.toLong)
      val (xi, eps0) = (0.1, 1e-3)
      val res = SelectionL64.gapSearch(stored, kappa, train.length, vals.length, D, rule, 6, xi, eps0, dbar)
      val tau = merges.zipWithIndex.map { case (m, i) => (m.node.code, i) }.toMap
      val counts = BacktrackL64.nodeCounts(stored)
      val cellsAll = (0L until (1L << D)).map(i => (1L << D) | i)
      val vol = 1.0 / (1L << D)
      def f(x: Long): Double = fOn(((x - (1L << D)) >>> (D - 2)).toInt)
      def ft(t: Int, x: Long): Double = {
        val l = leafAt(x, c => tau.getOrElse(c, -1) >= t)
        counts.getOrElse(l, 0L).toDouble / train.length * (1L << Label64(l).depth)
      }
      val dens = (0 to h).map(t => cellsAll.map(x => ft(t, x)).toArray).toArray
      val err = dens.map(row => cellsAll.indices.map(i => math.abs(row(i) - f(cellsAll(i))) * vol).sum)
      val valCount = vals.groupBy(identity).map { case (c, xs) => (c, xs.length) }
      var devMax = 0.0
      for (a <- 0 to h; b <- 0 to h if a != b) {
        val inA = cellsAll.indices.filter(i => dens(a)(i) > dens(b)(i))
        val mu = inA.map(i => f(cellsAll(i)) * vol).sum
        val emp = inA.map(i => valCount.getOrElse(cellsAll(i), 0)).sum.toDouble / vals.length
        devMax = math.max(devMax, math.abs(emp - mu))
      }
      if (devMax <= dbar) {
        onE += 1
        assert(err(res.thetaHat) <= 3 * (1 + xi) * err.min + 3 * eps0 + 4 * dbar + 1e-12,
          s"err ${err(res.thetaHat)} against min ${err.min}, Dbar $dbar")
      }
    }
    assert(onE >= 15, s"E held in only $onE of 20 runs")
  }
}
