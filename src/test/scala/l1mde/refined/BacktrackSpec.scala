/*
 * SPDX-License-Identifier: Apache-2.0
 * Copyright 2026 The SparkDensityTree Authors
 *
 * Tests of B5's backtrack . Overlaid at
 * src/test/scala/l1mde/refined/BacktrackSpec.scala. What each test checks, in the monograph's labels:
 *   Lem-Backtrack (i): under the least-count rule the merged counts are non-decreasing, and each node is merged as a
 *     cherry, after every internal node below it; every internal node of s* is merged once, the root last.
 *   (T), Rmk-Ties: the path is a function of the counts: shuffling the stored leaves gives the same path, both rules.
 *   Lem-Arc (ii): the total arc times n' is at most D n' (each point counts in |a - b| at most once per ancestor).
 *   Ex-PathInflation and Thm-ArcPath: on a three-leaf density with exact counts, the least-|a-b| path passes through the
 *     coarsest constant paving pi_f and the least-count path does not.
 */
package l1mde.refined

import org.scalatest.FunSuite
import scala.util.Random
import Backtrack.{ LeastCount, LeastDifference }
import BacktrackL64.Merge

class BacktrackSpec extends FunSuite {

  /** A random antichain of stored leaves below the root, depth at most `maxDepth`, some leaves left empty. */
  private def randomLeaves(r: Random, maxDepth: Int): Seq[(Label64, Long)] = {
    def grow(u: Label64): Seq[Label64] =
      if (u.depth < maxDepth && r.nextDouble() < 0.7) grow(u.left) ++ grow(u.right) else Seq(u)
    val all = grow(Label64.root)
    val kept = all.filter(_ => r.nextDouble() < 0.8)
    val stored = if (kept.isEmpty) Seq(all.head) else kept
    stored.map(l => (l, 1L + r.nextInt(100).toLong))
  }

  private def checkStructure(leaves: Seq[(Label64, Long)], merges: Vector[Merge]): Unit = {
    val internal = scala.collection.mutable.HashSet.empty[Long] ++= BacktrackL64.internalCodes(leaves)
    assert(merges.size == internal.size)
    for (m <- merges) {
      val x = m.node.code
      assert(internal.contains(x), s"merged ${m.node} twice or not internal")
      assert(!internal.contains(x << 1) && !internal.contains((x << 1) | 1L), s"${m.node} merged before a node below it")
      internal -= x
    }
    if (merges.nonEmpty) assert(merges.last.node == Label64.root)
  }

  test("Lem-Backtrack (i): least count merges cherries in non-decreasing count, each internal node once, the root last") {
    val r = new Random(31)
    for (_ <- 1 to 500) {
      val leaves = randomLeaves(r, 10)
      val merges = BacktrackL64.path(leaves, LeastCount)
      checkStructure(leaves, merges)
      merges.sliding(2).foreach {
        case Vector(m1, m2) => assert(m1.count <= m2.count, s"counts decrease: $m1 then $m2")
        case _ =>
      }
    }
  }

  test("the least-difference rule also merges each internal node once, as a cherry, the root last") {
    val r = new Random(32)
    for (_ <- 1 to 500) {
      val leaves = randomLeaves(r, 10)
      checkStructure(leaves, BacktrackL64.path(leaves, LeastDifference))
    }
  }

  test("(T): the path is a function of the counts; a shuffled input gives the same path, both rules") {
    val r = new Random(33)
    for (_ <- 1 to 300) {
      val leaves = randomLeaves(r, 10)
      for (rule <- Seq(LeastCount, LeastDifference))
        assert(BacktrackL64.path(r.shuffle(leaves), rule) == BacktrackL64.path(leaves, rule))
    }
  }

  test("Lem-Arc (ii): the total arc times n' is at most D n'") {
    val r = new Random(34)
    for (_ <- 1 to 300; rule <- Seq(LeastCount, LeastDifference)) {
      val leaves = randomLeaves(r, 10)
      val nPrime = leaves.map(_._2).sum
      val d = leaves.map(_._1.depth).max
      assert(BacktrackL64.arcs(BacktrackL64.path(leaves, rule)).last <= d.toLong * nPrime)
    }
  }

  /**
   * Ex-PathInflation's three-leaf density on [0,1), with exact counts at depth 8: the cells of [0,1/4) (heap codes
   * 256-319) hold 300 points each, those of [1/4,1/2) (320-383) 450 each, those of [1/2,1) (384-511) 7400 each. The
   * coarsest constant paving pi_f has the leaves rho LL, rho LR and rho R, so its internal nodes are the root and rho L.
   */
  private val threeLeaf: Seq[(Label64, Long)] =
    (256L to 319L).map(c => (Label64(c), 300L)) ++
      (320L to 383L).map(c => (Label64(c), 450L)) ++
      (384L to 511L).map(c => (Label64(c), 7400L))

  /** Whether some state of the path has exactly the internal nodes of pi_f: the root (1) and rho L (2). */
  private def passesThroughPiF(merges: Vector[Merge]): Boolean = {
    val internal = scala.collection.mutable.HashSet.empty[Long] ++= BacktrackL64.internalCodes(threeLeaf)
    var hit = internal == Set(1L, 2L)
    for (m <- merges) { internal -= m.node.code; if (internal == Set(1L, 2L)) hit = true }
    hit
  }

  test("Thm-ArcPath: on the three-leaf density the least-|a-b| path passes through pi_f") {
    val merges = BacktrackL64.path(threeLeaf, LeastDifference)
    assert(passesThroughPiF(merges))
    // every merge inside a leaf of pi_f (|a-b| = 0 here) comes before the two cross merges
    val firstCross = merges.indexWhere(m => m.node.code == 2L || m.node.code == 1L)
    assert(merges.take(firstCross).forall(_.diff == 0L))
    assert(merges.drop(firstCross).map(_.node.code) == Vector(2L, 1L))
  }

  test("Ex-PathInflation: on the same density the least-count path does not pass through pi_f") {
    val merges = BacktrackL64.path(threeLeaf, LeastCount)
    assert(!passesThroughPiF(merges))
    // rho L (count 48000) is merged before rho R's cherries of depth 5 (count 59200) are
    val iL = merges.indexWhere(_.node.code == 2L)
    val iDepth5InR = merges.indexWhere(m => m.node.depth == 5 && m.node.truncate(1).code == 3L)
    assert(iL < iDepth5InR)
  }

  // ---- the compressed path P_c (Backtrack.steps with chainsAtomic) ----

  /** n' 2^dm times the L1 distance between two states on [0, 1), by the 2^dm finest cells: on a cell, n' times a state's
    * height is c 2^|leaf|, its leaf the stored ancestor of the cell (0 when none). */
  private def scaledL1(a: Map[Label64, Long], b: Map[Label64, Long], dm: Int): BigInt = {
    def value(m: Map[Label64, Long], cell: Long): BigInt = {
      var x = cell
      var dd = dm
      var v = BigInt(0)
      var found = false
      while (!found && x >= 1L) {
        m.get(Label64(x)).foreach { c => v = BigInt(c) << dd; found = true }
        x >>>= 1; dd -= 1
      }
      v
    }
    (0L until (1L << dm)).map(i => (value(a, (1L << dm) + i) - value(b, (1L << dm) + i)).abs).sum
  }

  private def lone(cnt: Map[Long, Long], x: Long): Boolean =
    cnt.getOrElse(x << 1, 0L) == 0L || cnt.getOrElse((x << 1) | 1L, 0L) == 0L

  test("every step's arc, on P and on P_c, is n' 2^S times the L1 distance between its states, exactly; a chain step is 2c(1 - 2^-m)") {
    val r = new Random(35)
    for (_ <- 1 to 200; rule <- Seq(LeastCount, LeastDifference); atomic <- Seq(false, true)) {
      val leaves = randomLeaves(r, 7)
      val dm = leaves.map(_._1.depth).max
      val p = Backtrack.steps(leaves, rule, atomic)
      for (t <- p.steps.indices) {
        val l1 = scaledL1(Backtrack.stateLeaves(leaves, p, t), Backtrack.stateLeaves(leaves, p, t + 1), dm)
        assert(p.steps(t).arc << dm == l1 << p.scaleExp, s"step $t of ${p.steps.length}, atomic $atomic")
        val s = p.steps(t)
        if (s.nodes.length > 1) {
          val m = s.nodes.length
          assert(s.arc == (BigInt(s.count) * ((BigInt(1) << m) - 1) << (p.scaleExp - m + 1)))
        }
      }
    }
  }

  test("P_c: no state ends inside a lone-child chain; |P_c| <= 3 (stored leaves) - 1; counts non-decreasing under least count") {
    val r = new Random(36)
    for (_ <- 1 to 500; rule <- Seq(LeastCount, LeastDifference)) {
      val leaves = randomLeaves(r, 10)
      val cnt = BacktrackL64.nodeCounts(leaves)
      val p = Backtrack.steps(leaves, rule, chainsAtomic = true)
      val merged = scala.collection.mutable.HashSet.empty[Long]
      for (s <- p.steps) {
        val codes = s.nodes.map(_.code)
        assert(codes.zipWithIndex.forall { case (c, i) => i == 0 || c == codes(i - 1) >>> 1 }, "a step climbs parent by parent")
        assert(codes.drop(1).forall(c => lone(cnt, c)), "a chain step's upper nodes are lone-child nodes")
        merged ++= codes
        // inside a chain: a merged lone-child node whose parent is a lone-child node not yet merged
        assert(!merged.exists(y => y > 1L && lone(cnt, y) && lone(cnt, y >>> 1) && !merged.contains(y >>> 1)),
          "a state ends inside a lone-child chain")
      }
      assert(merged == BacktrackL64.internalCodes(leaves) && (p.steps.isEmpty || p.steps.last.nodes.last == Label64.root))
      assert(p.steps.length + 1 <= 3 * leaves.length - 1 || leaves.length == 1)
      if (rule == LeastCount) p.steps.sliding(2).foreach {
        case Vector(a, b) => assert(a.count <= b.count)
        case _ =>
      }
    }
  }

  test("P_c holds every threshold paving (least count): after the steps of count <= t, the internal nodes are those holding more than t") {
    val r = new Random(37)
    for (_ <- 1 to 300) {
      val leaves = randomLeaves(r, 9)
      val cnt = BacktrackL64.nodeCounts(leaves)
      val internal = BacktrackL64.internalCodes(leaves)
      val p = Backtrack.steps(leaves, LeastCount, chainsAtomic = true)
      val states = p.steps.scanLeft(internal) { case (s, st) => s -- st.nodes.map(_.code) }.toSet
      for (t <- internal.map(cnt).toSeq :+ 0L)
        assert(states.contains(internal.filter(x => cnt(x) > t)), s"the threshold paving at $t is not on P_c")
    }
  }

  test("P_c is P when no internal node has an empty child; the BigInt instance gives Label64's steps") {
    val r = new Random(38)
    for (_ <- 1 to 300; rule <- Seq(LeastCount, LeastDifference)) {
      val full = {
        def grow(u: Label64): Seq[Label64] = if (u.depth < 8 && r.nextDouble() < 0.7) grow(u.left) ++ grow(u.right) else Seq(u)
        grow(Label64.root).map(l => (l, 1L + r.nextInt(50).toLong))
      }
      val pc = Backtrack.steps(full, rule, chainsAtomic = true)
      assert(pc.steps.map(s => Merge(s.node, s.left, s.right)) == BacktrackL64.path(full, rule))
      assert(pc.steps.forall(s => s.arc == (BigInt(math.abs(s.left - s.right)) << pc.scaleExp)))
      val leaves = randomLeaves(r, 10)
      for (atomic <- Seq(false, true)) {
        val a = Backtrack.steps(leaves, rule, atomic)
        val b = Backtrack.steps(leaves.map { case (l, c) => (BigInt(l.code), c) }, rule, atomic)
        assert(b.scaleExp == a.scaleExp && b.steps.map(s => (s.nodes.map(_.toLong), s.left, s.right, s.arc)) ==
          a.steps.map(s => (s.nodes.map(_.code), s.left, s.right, s.arc)))
      }
    }
  }

  test("P on deep BigInt labels: below a random node of depth up to 300, the shallow path grafted, then the chain to the root") {
    val r = new Random(39)
    for (_ <- 1 to 200; rule <- Seq(LeastCount, LeastDifference)) {
      val leaves = randomLeaves(r, 8)
      val b = 1 + r.nextInt(300)
      val top = (BigInt(1) << b) + BigInt(b, r)
      def graft(l: Label64): BigInt = (top << l.depth) + (BigInt(l.code) - (BigInt(1) << l.depth))
      val deep = Backtrack.steps(leaves.map { case (l, c) => (graft(l), c) }, rule, chainsAtomic = false)
      val shallow = BacktrackL64.path(leaves, rule)
      val nPrime = leaves.map(_._2).sum
      assert(deep.steps.take(shallow.length).map(s => (s.node, s.left, s.right)) ==
        shallow.map(m => (graft(m.node), m.left, m.right)))
      assert(deep.steps.drop(shallow.length).map(_.node) == (b - 1 to 0 by -1).map(h => top >> (b - h)).toVector)
      assert(deep.steps.drop(shallow.length).forall(s => s.count == nPrime && s.arc == BigInt(nPrime)))
      val pc = Backtrack.steps(leaves.map { case (l, c) => (graft(l), c) }, rule, chainsAtomic = true)
      assert(pc.steps.length <= shallow.length + 1 && pc.steps.last.nodes.last == BigInt(1))
    }
  }

  test("stateLeaves: an antichain holding every point; s* at t = 0, the root at t = H") {
    val r = new Random(40)
    for (_ <- 1 to 200; atomic <- Seq(false, true)) {
      val leaves = randomLeaves(r, 10)
      val p = Backtrack.steps(leaves, LeastCount, atomic)
      val h = p.steps.length
      assert(Backtrack.stateLeaves(leaves, p, 0) == leaves.toMap)
      assert(Backtrack.stateLeaves(leaves, p, h) == Map(Label64.root -> leaves.map(_._2).sum))
      val s = Backtrack.stateLeaves(leaves, p, r.nextInt(h + 1))
      assert(s.values.sum == leaves.map(_._2).sum && MergeWalk.isAntichainSorted(s.keys.toVector.sorted(MergeWalk.byLeftEnd)))
    }
  }
}
