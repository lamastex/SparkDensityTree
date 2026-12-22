/*
 * SPDX-License-Identifier: Apache-2.0
 * Copyright 2026 The SparkDensityTree Authors
 *
 * Rung (i) of the frame-forest programme, the data-chosen split axis (the design
 * the L1MDE monograph, Sec. 3 and 6, with code-batch NITs (a)-(h)).
 *
 * A split rule rho maps a node (its heap code, root 1) to the axis its box is cut along, always at the midpoint. The
 * default rho_0 is the first widest side of the node's OWN box, ties to the lowest index (ExactRootBox's paving).
 * RuleTree keeps rho's entries as a rooted subtree and applies rho_0 beyond them; it is a Paving, so every site that
 * reads geometry reads the rule, and subBox(v) keeps the rule below v. RuleLabeller is exact (Lem-CellIndex): one cell
 * index per axis at `depth` bisections of the box, then one bit per level from the axis the rule names there.
 *
 * fit builds the rule top-down from the TRAINING points and freezes it. A node is split iff it holds more than cap
 * points and lies above depth D, as s* splits. Its axis (choose): among the admissible axes, the one whose halves
 * differ most in count (the likelihood gain a log(2a/c) + b log(2b/c) strictly increases in |a - b| at fixed c, so
 * |a - b| is compared exactly, in integers); ties to the longest side, then the lowest index, so a tie goes to rho_0's
 * axis whenever it is among the tied. The noise gate keeps rho_0's axis unless (|a - b|_j* - |a - b|_rho0)^2 > z2 c, in
 * integers: z2 = 9 is three standard deviations (sqrt c) of ONE a - b at a flat node, not of the difference. The aspect
 * guard g >= 1 admits axis j iff after the cut no side is more than 2^g times another, sideExp_j - 1 >= max_k sideExp_k
 * - g; rho_0's axis is always admissible, so the fallback is always legal. On the centred root C_K.subBox(A) (aspect
 * <= 2) the guard holds from the root; on R and R+ the root's own aspect can exceed 2^g, and only rho_0's cut and the
 * cuts that keep within the guard are admitted, harmless through (F3)'s min(r, .).
 *
 * The fit is a function of the integer counts per (node, axis, half) and of a fixed tie order, so it does not depend
 * on how the points are partitioned. A rule fitted on one batch makes every later estimate under it depend on that
 * batch's points: rung (i) is one batch on one root ; bursts key the rule by absolute grid cell, later.
 */
package l1mde.refined

import org.apache.spark.broadcast.Broadcast
import org.apache.spark.rdd.RDD
import org.apache.spark.storage.StorageLevel
import scala.collection.mutable

/** A rule's entries as arrays: node i's axis and its children's indices, -1 where no entry (rho_0 from there on). */
final class RuleNodes private (val axis: Array[Int], val left: Array[Int], val right: Array[Int]) extends Serializable

object RuleNodes {
  /** From entries keyed by heap code (root 1), a rooted subtree: every entry's parent is an entry. Index 0 is the root. */
  def of(entries: Map[BigInt, Int]): RuleNodes = {
    require(entries.keys.forall(_ >= 1), "RuleNodes: a heap code is at least 1")
    require(entries.isEmpty || entries.contains(BigInt(1)), "RuleNodes: the entries do not hold the root")
    require(entries.keys.forall(v => v == 1 || entries.contains(v >> 1)), "RuleNodes: an entry whose parent has none")
    val codes = entries.keys.toArray.sorted
    val index = codes.zipWithIndex.toMap
    def at(v: BigInt): Int = index.getOrElse(v, -1)
    new RuleNodes(codes.map(entries), codes.map(v => at(v << 1)), codes.map(v => at((v << 1) + 1)))
  }
}

/** A split rule on a root box: its entries, rooted at index `start` (-1: none), and rho_0 of the node's own box beyond
  * them. Every entry is admissible under the guard. */
final class RuleTree private (val box: ExactRootBox, private[refined] val nodes: RuleNodes,
                              private[refined] val start: Int, val guard: Int) extends Paving {
  require(guard >= 1, s"RuleTree: the guard g is at least 1, got $guard")
  val dim: Int = box.dim

  def contains(x: Array[Double]): Boolean = box.contains(x)

  /** The rule's index at v (-1 beyond the entries), v's side exponents and, when asked, v's lower corner. */
  private def descend(v: BigInt, withLo: Boolean): (Int, Array[Int], Array[Dyadic]) = {
    require(v >= 1, "RuleTree: a heap code is at least 1")
    val t = v.bitLength - 1
    var node = start
    val s = box.sideExp.toArray
    val lo = if (withLo) Array.tabulate(dim)(box.corner) else null
    var n = 0
    while (n < t) {
      val j = if (node >= 0) nodes.axis(node) else AxisRule.rho0(s)
      val up = v.testBit(t - 1 - n)
      s(j) -= 1
      if (withLo && up) lo(j) = Dyadic.sub(lo(j), Dyadic(BigInt(-1), s(j))) // the upper half: lo + 2^s
      if (node >= 0) node = if (up) nodes.right(node) else nodes.left(node)
      n += 1
    }
    (node, s, lo)
  }

  def axisOf(v: BigInt): Int = {
    val (node, s, _) = descend(v, withLo = false)
    if (node >= 0) nodes.axis(node) else AxisRule.rho0(s)
  }

  /** v's box with the rule below v; past the entries, the box alone (rho_0 is its own paving). */
  def subBox(v: BigInt): Paving = {
    val (node, s, lo) = descend(v, withLo = true)
    val cell = ExactRootBox.cellOf(lo, s)
    if (node < 0) cell else new RuleTree(cell, nodes, node, guard)
  }

  def labeller(depth: Int): RuleLabeller = new RuleLabeller(this, depth)

  /** The entries, keyed by heap code relative to this box (root 1). */
  def entries: Map[BigInt, Int] = {
    val out = mutable.HashMap.empty[BigInt, Int]
    def go(i: Int, v: BigInt): Unit = if (i >= 0) {
      out(v) = nodes.axis(i)
      go(nodes.left(i), v << 1)
      go(nodes.right(i), (v << 1) + 1)
    }
    go(start, BigInt(1))
    out.toMap
  }

  /** Visits every entry with its node's side exponents: f(axis, s) over the subtree, all must hold. */
  private def everyEntry(f: (Int, Array[Int]) => Boolean): Boolean = {
    def go(i: Int, s: Array[Int]): Boolean = i < 0 || {
      val j = nodes.axis(i)
      f(j, s) && { val c = s.clone; c(j) -= 1; go(nodes.left(i), c) && go(nodes.right(i), c) }
    }
    go(start, box.sideExp.toArray)
  }

  /** Every entry admissible under g. */
  def guardHolds(g: Int): Boolean = everyEntry((j, s) => j >= 0 && j < dim && AxisRule.admissible(s, j, g))

  /** The entries whose axis is not rho_0's at their node: the cuts the data moved. */
  def offDefault: Int = {
    var k = 0
    everyEntry { (j, s) => if (j != AxisRule.rho0(s)) k += 1; true }
    k
  }
}

object RuleTree {
  def apply(box: ExactRootBox, entries: Map[BigInt, Int], guard: Int): RuleTree = {
    val t = new RuleTree(box, RuleNodes.of(entries), if (entries.isEmpty) -1 else 0, guard)
    require(t.guardHolds(guard), s"RuleTree: an entry is not admissible under the guard g = $guard")
    t
  }

  /** No entries: rho_0 everywhere, the same paving as the box. */
  def empty(box: ExactRootBox, guard: Int = 1): RuleTree = apply(box, Map.empty, guard)
}

/** A rule's labels at one depth: per point one exact cell index per axis at `depth` bisections, then `depth` turns, each
  * reading the bit of the axis the rule names at that node (rho_0 of the node's own box beyond the entries). The heap
  * code is assembled in one byte array, as ExactLabeller does. Stateless and serializable for Spark closures. */
final class RuleLabeller(val rule: RuleTree, val depth: Int) extends PavingLabeller {
  require(depth >= 0, "RuleLabeller: a depth is at least 0")
  private val dim = rule.dim
  private val nodes = rule.nodes
  private val start = rule.start
  private val lo: Array[Dyadic] = Array.tabulate(dim)(rule.box.corner)
  private val hi: Array[Dyadic] = Array.tabulate(dim)(rule.box.upper)
  private val side0: Array[Int] = rule.box.sideExp.toArray

  def indexBits(j: Int): Int = depth

  /** x's cell index along every axis at `depth` bisections of the box, None outside it. Every coordinate is converted
    * first, so a non-finite one throws wherever it sits. */
  def indices(x: Array[Double]): Option[Array[BigInt]] = {
    require(x.length == dim, "RuleLabeller: dimension of the point")
    val xd = Array.tabulate(dim)(j => Dyadic.of(x(j)))
    val idx = new Array[BigInt](dim)
    var j = 0
    var inside = true
    while (inside && j < dim) {
      if (Dyadic.compare(xd(j), lo(j)) < 0 || Dyadic.compare(xd(j), hi(j)) >= 0) inside = false
      else idx(j) = Dyadic.floorScaled(Dyadic.sub(xd(j), lo(j)), depth - side0(j))
      j += 1
    }
    if (inside) Some(idx) else None
  }

  def apply(x: Array[Double]): Option[BigInt] = indices(x).map(labelOfIndices)

  /** The p-th cut along axis j reads bit depth - p of j's index (the index at p bisections is idx >> (depth - p)). */
  def labelOfIndices(idx: Array[BigInt]): BigInt = {
    require(idx.length == dim, "RuleLabeller: one index per axis")
    val len = depth / 8 + 2
    val b = new Array[Byte](len)
    def set(p: Int): Unit = { val i = len - 1 - (p >>> 3); b(i) = (b(i) | (1 << (p & 7))).toByte }
    set(depth)
    val s = side0.clone
    val cuts = new Array[Int](dim)
    var node = start
    var n = 0
    while (n < depth) {
      val j = if (node >= 0) nodes.axis(node) else AxisRule.rho0(s)
      val up = idx(j).testBit(depth - 1 - cuts(j))
      if (up) set(depth - 1 - n)
      cuts(j) += 1
      s(j) -= 1
      if (node >= 0) node = if (up) nodes.right(node) else nodes.left(node)
      n += 1
    }
    BigInt(new java.math.BigInteger(b))
  }
}

object AxisRule {

  /** rho_0's axis at a node of side exponents s: the first widest side. */
  def rho0(s: Array[Int]): Int = {
    var best = 0
    var j = 1
    while (j < s.length) { if (s(j) > s(best)) best = j; j += 1 }
    best
  }

  /** Axis j may be cut under the guard g: afterwards no side is more than 2^g times another. In Long, so a g near
    * Int.MaxValue does not wrap. */
  def admissible(s: Array[Int], j: Int, g: Int): Boolean = s(j).toLong - 1 >= s.max.toLong - g

  /** The axis of a node to be split: c its count, rights(j) the count of its upper half along axis j, s its side
    * exponents. The admissible axis of largest |a - b|, ties to the longest side then the lowest index, taken over
    * rho_0's only past the noise gate. */
  def choose(c: Long, rights: Array[Long], s: Array[Int], g: Int, z2: Long): Int = {
    require(g >= 1 && z2 >= 0 && rights.length == s.length, "AxisRule.choose: g >= 1, z2 >= 0, one count per axis")
    val j0 = rho0(s)
    def diff(j: Int): Long = math.abs(c - 2 * rights(j))
    var best = j0
    var j = 0
    while (j < s.length) {
      if (admissible(s, j, g)) {
        val (dj, db) = (diff(j), diff(best))
        if (dj > db || (dj == db && (s(j) > s(best) || (s(j) == s(best) && j < best)))) best = j
      }
      j += 1
    }
    val gap = BigInt(diff(best) - diff(j0))
    if (gap * gap > BigInt(z2) * BigInt(c)) best else j0
  }

  /** The counts of one level: per node [c, rights_0, ..., rights_{d-1}], the half of axis j read at the node's next cut
    * along j, bit depthD - 1 - cuts_j of the index at depthD bisections. Each point counts 1. */
  def countAll(it: Iterator[(BigInt, Array[BigInt])], cutsOf: Map[BigInt, Array[Int]], depthD: Int,
               dim: Int): Iterator[(BigInt, Array[Long])] =
    countAllW(it.map { case (v, idx) => (v, idx, 1L) }, cutsOf, depthD, dim)

  /** countAll with a weight per record (E5: one record per key of the index map, its weight the key's count; a
    * point is weight 1, so every number of a fit from points is unchanged). */
  def countAllW(it: Iterator[(BigInt, Array[BigInt], Long)], cutsOf: Map[BigInt, Array[Int]], depthD: Int,
                dim: Int): Iterator[(BigInt, Array[Long])] = {
    val acc = mutable.HashMap.empty[BigInt, Array[Long]]
    it.foreach { case (v, idx, w) =>
      val cuts = cutsOf(v)
      val a = acc.getOrElseUpdate(v, new Array[Long](dim + 1))
      a(0) += w
      var j = 0
      while (j < dim) {
        val bit = depthD - 1 - cuts(j) // < 0 only at D = 0 (the root a leaf): a node split lies above D, so cuts_j < D
        if (bit >= 0 && idx(j).testBit(bit)) a(j + 1) += w
        j += 1
      }
    }
    acc.iterator
  }

  /** A point of a split node moves to its child; a point of a node not split leaves the fit. */
  def step(p: (BigInt, Array[BigInt]), split: Map[BigInt, (Int, Int)]): Option[(BigInt, Array[BigInt])] =
    split.get(p._1).map { case (j, bit) => ((p._1 << 1) + (if (p._2(j).testBit(bit)) 1 else 0), p._2) }

  /** step for a weighted record. */
  def stepW(p: (BigInt, Array[BigInt], Long), split: Map[BigInt, (Int, Int)]): Option[(BigInt, Array[BigInt], Long)] =
    step((p._1, p._2), split).map { case (v, idx) => (v, idx, p._3) }

  private def add(a: Array[Long], b: Array[Long]): Array[Long] = Array.tabulate(a.length)(i => a(i) + b(i))

  /** The fit's active points, (node, cell indices at depthD bisections), on the cluster or on the driver. */
  private sealed trait Active {
    def counts(cutsOf: Map[BigInt, Array[Int]], depthD: Int, dim: Int): Map[BigInt, Array[Long]]
    /** The next level's points and their counts, in one pass; toDriver collects them. */
    def advance(split: Map[BigInt, (Int, Int)], cutsOf: Map[BigInt, Array[Int]], depthD: Int, dim: Int,
                toDriver: Boolean): (Active, Map[BigInt, Array[Long]])
    def release(): Unit = ()
  }

  /** On the driver: weighted records (node, cell indices, weight); a point has weight 1. */
  private final case class LocalActive(pts: Vector[(BigInt, Array[BigInt], Long)]) extends Active {
    def counts(cutsOf: Map[BigInt, Array[Int]], depthD: Int, dim: Int): Map[BigInt, Array[Long]] =
      countAllW(pts.iterator, cutsOf, depthD, dim).toMap
    def advance(split: Map[BigInt, (Int, Int)], cutsOf: Map[BigInt, Array[Int]], depthD: Int, dim: Int,
                toDriver: Boolean): (Active, Map[BigInt, Array[Long]]) = {
      val next = LocalActive(pts.flatMap(p => stepW(p, split)))
      (next, next.counts(cutsOf, depthD, dim))
    }
  }

  /** On the cluster: each level is one job (the map-side-combined counts per node), persisted MEMORY_AND_DISK with its
    * lineage KEPT, the previous level's blocks released. No local checkpoint: a local checkpoint cuts the lineage, so a
    * block lost from it cannot be recomputed and fails the job (ebsel-axr-d2, 2026-12-04: "Checkpoint block rdd_6449_12
    * not found" with both executors alive); with the lineage kept, a lost block is recomputed from the points, through
    * the split broadcasts every level's closure reads, which live in `held` until the fit leaves the cluster (the driver
    * finish or release). On a failure the broadcasts and the blocks are released all the same (fitFrom's finally,
    * advance's catch, counts' finally). */
  private final class RddActive(rdd: RDD[(BigInt, Array[BigInt])],
                                held: mutable.ArrayBuffer[Broadcast[Map[BigInt, (Int, Int)]]]) extends Active {
    def counts(cutsOf: Map[BigInt, Array[Int]], depthD: Int, dim: Int): Map[BigInt, Array[Long]] = {
      val b = rdd.sparkContext.broadcast(cutsOf)
      try rdd.mapPartitions(it => countAll(it, b.value, depthD, dim)).reduceByKey(add).collect.toMap
      finally b.destroy() // the counts' RDD is no later level's parent
    }
    def advance(split: Map[BigInt, (Int, Int)], cutsOf: Map[BigInt, Array[Int]], depthD: Int, dim: Int,
                toDriver: Boolean): (Active, Map[BigInt, Array[Long]]) = {
      val sb = rdd.sparkContext.broadcast(split)
      held += sb
      val nx = rdd.flatMap(p => step(p, sb.value))
      if (toDriver) {
        val local = LocalActive(nx.collect.toVector.map { case (v, idx) => (v, idx, 1L) })
        release()
        (local, local.counts(cutsOf, depthD, dim))
      } else {
        nx.persist(StorageLevel.MEMORY_AND_DISK)
        val next = new RddActive(nx, held)
        val c =
          try next.counts(cutsOf, depthD, dim) // materialises nx
          catch { case e: Throwable => nx.unpersist(blocking = false); throw e } // the caller releases rdd and held
        rdd.unpersist(blocking = false)
        (next, c)
      }
    }
    override def release(): Unit = {
      rdd.unpersist(blocking = false)
      held.foreach(_.destroy())
      held.clear()
    }
  }

  /** The rule fitted on the cluster: `points` are the training points' cell indices at depthD bisections of `box`
    * (RuleTree.empty(box).labeller(depthD).indices for x-space; the maps' indices on [0, 1)^d for y-space). COST: one
    * pass over the still-active points per level, the per-axis indices computed once per point and read one bit per
    * level; points of nodes at or below cap drop out; the driver finishes once at most localMax points are active. */
  def fit(points: RDD[Array[BigInt]], box: ExactRootBox, cap: Long, depthD: Int, g: Int, z2: Long,
          localMax: Long = 200000L): RuleTree = {
    val r0 = points.map(idx => (BigInt(1), idx))
    r0.persist(StorageLevel.MEMORY_AND_DISK)
    fitFrom(new RddActive(r0, mutable.ArrayBuffer.empty), box, cap, depthD, g, z2, localMax)
  }

  /** The same fit on the driver. */
  def fitLocal(points: Seq[Array[BigInt]], box: ExactRootBox, cap: Long, depthD: Int, g: Int, z2: Long): RuleTree =
    fitFrom(LocalActive(points.map(idx => (BigInt(1), idx, 1L)).toVector), box, cap, depthD, g, z2, Long.MaxValue)

  /** The same fit from weighted records (E5: IndexMap.records, one per key of the index map at depthD
    * bisections, its weight the key's count): every count is the weighted sum, so it equals fitLocal on the points
    * whenever no node reads a bit below the map's caps (Lem-ARPStatistic (ii), (v)). It cannot see the caps: call it
    * only through IndexMap.fit, which checks them. */
  private[refined] def fitLocalWeighted(records: Seq[(Array[BigInt], Long)], box: ExactRootBox, cap: Long, depthD: Int,
                                        g: Int, z2: Long): RuleTree =
    fitFrom(LocalActive(records.map { case (idx, w) => (BigInt(1), idx, w) }.toVector), box, cap, depthD, g, z2,
      Long.MaxValue)

  /** Top-down, one level at a time: every node of the level holding more than cap points, above depthD, is split along
    * choose's axis. */
  private def fitFrom(first: Active, box: ExactRootBox, cap: Long, depthD: Int, g: Int, z2: Long,
                      localMax: Long): RuleTree = {
    require(g >= 1 && z2 >= 0 && cap >= 0 && depthD >= 0, "AxisRule.fit: g >= 1, z2 >= 0, cap >= 0, depth >= 0")
    val dim = box.dim
    val s0 = box.sideExp.toArray
    val entries = mutable.HashMap.empty[BigInt, Int]
    var cutsOf: Map[BigInt, Array[Int]] = Map(BigInt(1) -> new Array[Int](dim))
    var active = first
    try {
      var counts = first.counts(cutsOf, depthD, dim)
      var t = 0
      while (cutsOf.nonEmpty) {
        val split = mutable.HashMap.empty[BigInt, (Int, Int)]
        val next = mutable.HashMap.empty[BigInt, Array[Int]]
        var moving = 0L // the points that move to the next level
        for ((v, cs) <- counts if cs(0) > cap && t < depthD) {
          val cuts = cutsOf(v)
          val j = choose(cs(0), cs.slice(1, dim + 1), Array.tabulate(dim)(k => s0(k) - cuts(k)), g, z2)
          entries(v) = j
          if (t + 1 < depthD) { // children at depth D are leaves: no point moves into them
            split(v) = (j, depthD - 1 - cuts(j))
            val c2 = cuts.clone
            c2(j) += 1
            next(v << 1) = c2
            next((v << 1) + 1) = c2
            moving += cs(0)
          }
        }
        cutsOf = next.toMap
        if (cutsOf.nonEmpty) {
          val (a, c) = active.advance(split.toMap, cutsOf, depthD, dim, moving <= localMax)
          active = a
          counts = c
        }
        t += 1
      }
    } finally active.release() // on the last level and on a failed job alike: the held broadcasts and the blocks
    RuleTree(box, entries.toMap, g)
  }
}
