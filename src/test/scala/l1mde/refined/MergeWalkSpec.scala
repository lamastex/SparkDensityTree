/*
 * SPDX-License-Identifier: Apache-2.0
 * Copyright 2026 The SparkDensityTree Authors
 *
 * Tests of B4's merge walk : U3 of the simulation plan and
 * the one-machine half of E1a. Overlaid at src/test/scala/l1mde/refined/MergeWalkSpec.scala. In the monograph's labels:
 *   Lem-Merge (iii): the streaming walk emits and outputs exactly what Dfn-Walk does on the materialised list, and its
 *     buffer (head included) never holds more than max(cap, 1) records.
 *   Lem-CountWalk (a), (c): the outputs are disjoint, in left-right order, of depth at least delta, and each holds the
 *     atoms of its emitted subtree.
 *   Lem-Merge (i): W(0) on the stored labels under (G) returns the leaves of s* that hold points, with their counts.
 *   Lem-Merge (ii) with Cor-Safe (b): range partitioning (contiguous runs, empty ones included) at delta = 1 + max |c_i|,
 *     the local walks, then the driver walk always, return s*.
 *   Lem-Merge (ii) with Cor-Safe (a): partitioning by any map of the depth-delta ancestor, at that delta, returns s*.
 *   sec-pipeline's four cells: the case the code at c0a1837 gets wrong (the root with count 2, not 4).
 *   The sharp example after Cor-Safe: at delta = |c| the driver receives a non-antichain; at 1 + |c| it returns s*.
 *   The checked twins (MergeRefusal): each refusal a value, MergeRun.walk's first failing test winning over the whole
 *     list whichever atom fails it, every atom still read, nothing raised after a failure; the driver's antichain test
 *     before its walk's; localThenDriver's first refusing partition; the unchecked walk and driver as before; on valid
 *     lists walkChecked is walk. Every case of merge.json is L1MergeVectorsSpec's.
 * The distributed merge on one machine is MergeWalk.localThenDriver (library code; a private copy here until
 * 2026-12-11).
 */
package l1mde.refined

import org.scalatest.FunSuite
import scala.util.Random
import MergeWalk.{ Atom, byLeftEnd }

class MergeWalkSpec extends FunSuite {

  private def L(code: Long): Label64 = Label64(code)

  /** A random antichain of mixed depth (at most maxDepth), in left-right order, with counts in [1, maxCount]. */
  private def randomAntichain(r: Random, maxDepth: Int, maxCount: Int): Vector[Atom] = {
    def grow(u: Label64): Seq[Label64] =
      if (u.depth < maxDepth && r.nextDouble() < 0.7) grow(u.left) ++ grow(u.right) else Seq(u)
    val all = grow(Label64.root)
    val kept = all.filter(_ => r.nextDouble() < 0.8)
    val chosen = if (kept.isEmpty) Seq(all(r.nextInt(all.length))) else kept
    chosen.sortBy(identity)(byLeftEnd).map(l => (l, 1L + r.nextInt(maxCount).toLong)).toVector
  }

  /** Distinct depth-d cells with counts in [1, cap]: stored labels under (G). */
  private def randomCells(r: Random, d: Int, cap: Long): Vector[Atom] = {
    val m = 1 + r.nextInt(60)
    val codes = Iterator.continually((1L << d) + r.nextInt(1 << d).toLong).take(4 * m).toVector.distinct.take(m)
    codes.map(L).sortBy(identity)(byLeftEnd).map(l => (l, 1L + (r.nextLong() & Long.MaxValue) % cap))
  }

  /** Dfn-Walk W(delta), literally: the count #_W(A) by a scan of all atoms, the raising by its definition (the least
    * k >= delta such that e_j|_k contains no other emitted subtree). Quadratic; the reference for the streaming walk. */
  private def walkMaterialised[L](atoms: IndexedSeq[(L, Long)], cap: Long, delta: Int)(
    implicit ops: LabelOps[L]): MergeWalk.Result[L] = {
    import MergeWalk.contains
    require(delta >= 0 && atoms.forall { case (a, k) => k >= 1L && ops.depth(a) >= delta })
    require((1 until atoms.length).forall { i =>
      val (p, x) = (atoms(i - 1)._1, atoms(i)._1)
      !contains(p, x) && !contains(x, p) && ops.order.lt(p, x)
    }, "walkMaterialised: not an antichain in left-right order")
    if (atoms.isEmpty) MergeWalk.Result[L](Vector.empty, Vector.empty, 0)
    else {
      def countW(u: L): Long = atoms.iterator.filter(a => contains(u, a._1)).map(_._2).sum
      val emitted = Vector.newBuilder[L]
      var t = atoms(0)._1
      var eo: Option[L] = None
      for (i <- 1 until atoms.length) {
        val a = atoms(i)._1
        val big = ops.join(t, a)
        if (ops.depth(big) >= delta && countW(big) <= cap && !eo.exists(e => contains(big, e))) t = big
        else { emitted += t; eo = Some(t); t = a }
      }
      emitted += t
      val es = emitted.result()
      val outs = es.indices.map { j =>
        val e = es(j)
        val others = es.indices.filter(_ != j).map(es)
        val k = (delta to ops.depth(e)).find(k => !others.exists(o => contains(ops.truncate(e, k), o)))
          .getOrElse(sys.error(s"walkMaterialised: no raising for $e (the emitted subtrees are not disjoint)"))
        ops.truncate(e, k)
      }.toVector
      MergeWalk.Result(outs.map(r => (r, countW(r))), es.map(e => (e, countW(e))), atoms.length)
    }
  }

  test("Lem-Merge (iii), U3: the streaming walk equals Dfn-Walk on 600 random antichains; buffer <= max(cap, 1)") {
    val r = new Random(41)
    for (_ <- 1 to 600) {
      val atoms = randomAntichain(r, 8, 20)
      val cap = 1L + r.nextInt(40)
      val delta = r.nextInt(atoms.map(_._1.depth).min + 1)
      val mat = walkMaterialised(atoms, cap, delta)
      val str = MergeWalk.walk(atoms.iterator, cap, delta, keepEmitted = true)
      assert(str.emitted == mat.emitted, s"emitted differ at cap $cap, delta $delta on $atoms")
      assert(str.outputs == mat.outputs, s"outputs differ at cap $cap, delta $delta on $atoms")
      assert(str.highWater <= math.max(cap, 1L), s"buffer high-water ${str.highWater} > max(cap, 1) = $cap")
    }
  }

  test("Lem-CountWalk (a), (c): outputs disjoint, in left-right order, depth >= delta, counts of their emitted subtrees") {
    val r = new Random(42)
    for (_ <- 1 to 600) {
      val atoms = randomAntichain(r, 8, 20)
      val cap = 1L + r.nextInt(40)
      val delta = r.nextInt(atoms.map(_._1.depth).min + 1)
      val res = MergeWalk.walk(atoms.iterator, cap, delta, keepEmitted = true)
      val outs = res.outputs.map(_._1)
      assert(MergeWalk.isAntichainSorted(outs) && outs == outs.sortBy(identity)(byLeftEnd))
      assert(outs.forall(_.depth >= delta))
      assert(res.outputs.map(_._2) == res.emitted.map(_._2))
      res.emitted.zip(res.outputs).foreach { case ((e, _), (o, _)) => assert(MergeWalk.contains(o, e)) }
      assert(res.outputs.map(_._2).sum == atoms.map(_._2).sum)
      if (delta > 0) assert(!outs.contains(Label64.root), "a partition relabelled its output as the root")
    }
  }

  test("Lem-Merge (i): W(0) on the stored labels under (G) returns the leaves of s* that hold points") {
    val r = new Random(43)
    for (_ <- 1 to 600) {
      val cap = 1L + r.nextInt(30)
      val cells = randomCells(r, 8, cap)
      assert(MergeWalk.walk(cells.iterator, cap, 0).outputs == MergeWalk.thresholdLeaves(cells, cap))
      assert(MergeWalk.driver(r.shuffle(cells), cap) == Right(MergeWalk.thresholdLeaves(cells, cap)))
    }
  }

  test("Lem-Merge (ii), Cor-Safe (b): range partitioning at delta = 1 + max |c_i|, empty runs included, returns s*") {
    val r = new Random(44)
    for (_ <- 1 to 600) {
      val cap = 1L + r.nextInt(30)
      val cells = randomCells(r, 8, cap)
      val p = 1 + r.nextInt(6)
      val cuts = (Vector(0, cells.length) ++ Vector.fill(p - 1)(r.nextInt(cells.length + 1))).sorted
      val runs = cuts.sliding(2).map { case Vector(a, b) => cells.slice(a, b) }.toVector
      val nonEmpty = runs.filter(_.nonEmpty)
      val boundaries = nonEmpty.sliding(2).collect { case Vector(x, y) => Label64.join(x.last._1, y.head._1) }.toVector
      val delta = if (boundaries.isEmpty) 0 else 1 + boundaries.map(_.depth).max
      assert(MergeWalk.localThenDriver(runs, cap, delta) == Right(MergeWalk.thresholdLeaves(cells, cap)),
        s"p $p, delta $delta, cap $cap")
    }
  }

  test("Lem-Merge (ii), Cor-Safe (a): partitioning by any map of the depth-delta ancestor returns s*") {
    val r = new Random(45)
    for (_ <- 1 to 600) {
      val cap = 1L + r.nextInt(30)
      val cells = randomCells(r, 8, cap)
      val delta = r.nextInt(9)
      val p = 1 + r.nextInt(6)
      val g = scala.collection.mutable.HashMap.empty[Long, Int]
      val parts = cells.groupBy { case (l, _) => g.getOrElseUpdate(l.truncate(delta).code, r.nextInt(p)) }
        .values.map(_.sortBy(_._1)(byLeftEnd)).toVector
      assert(MergeWalk.localThenDriver(parts, cap, delta) == Right(MergeWalk.thresholdLeaves(cells, cap)),
        s"p $p, delta $delta")
    }
  }

  test("sec-pipeline's four cells: each partition emits its half with count 2, the driver returns the root with 4") {
    val cells = Vector(4L, 5L, 6L, 7L).map(c => (L(c), 1L))
    val left = MergeWalk.walk(cells.take(2).iterator, 10L, 1).outputs
    val right = MergeWalk.walk(cells.drop(2).iterator, 10L, 1).outputs
    assert(left == Vector((L(2L), 2L)) && right == Vector((L(3L), 2L)), "a partition relabelled its output as the root")
    assert(MergeWalk.driver(left ++ right, 10L) == Right(Vector((Label64.root, 4L))))
    assert(MergeWalk.thresholdLeaves(cells, 10L) == Vector((Label64.root, 4L)))
  }

  test("Cor-Safe's sharp example: delta = |c| = 2 gives the driver two copies of rho LR; 1 + |c| = 3 returns s*") {
    val cells = (8L to 15L).map(c => (L(c), 1L)).toVector
    val runs = Vector(cells.take(3), cells.drop(3))
    assert(Label64.join(L(10L), L(11L)) == L(5L))
    val first = MergeWalk.walk(runs(0).iterator, 1L, 2).outputs
    val second = MergeWalk.walk(runs(1).iterator, 1L, 2).outputs
    assert(first.last == ((L(5L), 1L)), "the first run raises 10 to (9 join 10)R = rho LR")
    assert(second.head == ((L(5L), 1L)), "the second run raises 11 to 11|_2 = rho LR")
    assert(MergeWalk.driver(first ++ second, 1L).isLeft)
    assert(MergeWalk.localThenDriver(runs, 1L, 3) == Right(cells))
    assert(MergeWalk.thresholdLeaves(cells, 1L) == cells)
  }

  test("the checked twins: refusals are values; MergeRun.walk's first failing test wins over the whole list") {
    import MergeRefusal._
    val a = (code: Long, k: Long) => (L(code), k)
    // each test alone (merge.json's walk-edge-9, -10 and -11)
    assert(MergeWalk.walkChecked(Iterator(a(4L, 1L), a(5L, 0L)), 3L, 0) == Left(CountBelowOne))
    assert(MergeWalk.walkChecked(Iterator(a(2L, 1L)), 3L, 2) == Left(AboveDepthLimit))
    assert(MergeWalk.walkChecked(Iterator(a(5L, 1L), a(4L, 1L)), 3L, 0) == Left(NotInOrder))
    // the order of the tests, not of the atoms: a later count 0 beats an earlier disorder, and so does a later
    // shallow atom
    assert(MergeWalk.walkChecked(Iterator(a(5L, 1L), a(4L, 1L), a(8L, 0L)), 3L, 0) == Left(CountBelowOne))
    assert(MergeWalk.walkChecked(Iterator(a(5L, 1L), a(4L, 1L), a(3L, 1L)), 3L, 2) == Left(AboveDepthLimit))
    // after a failure every atom is still read, and nothing is raised: a repeated depth-62 label (no child) is refused,
    // not thrown on
    val rest = Iterator(a(5L, 1L), a(4L, 1L), a(6L, 1L), a(7L, 1L))
    assert(MergeWalk.walkChecked(rest, 3L, 0) == Left(NotInOrder) && !rest.hasNext, "the atoms read to the end")
    val deepest = L(1L << 62)
    assert(MergeWalk.walkChecked(Iterator((deepest, 1L), (deepest, 1L)), 0L, 0) == Left(NotInOrder))
    // the driver: its antichain test first, then its walk's
    assert(MergeWalk.driverChecked(Vector(a(5L, 0L), a(5L, 1L)), 3L) == Left(NotAntichain))
    assert(MergeWalk.driverChecked(Vector(a(4L, 0L)), 3L) == Left(CountBelowOne))
    // localThenDriver: the first partition whose walk refuses
    assert(MergeWalk.localThenDriver(Vector(Vector(a(5L, 1L), a(4L, 1L)), Vector(a(2L, 0L))), 3L, 0) == Left(NotInOrder))
    // the unchecked forms as before: walk requires a valid list; driver renders its refusal
    intercept[IllegalArgumentException](MergeWalk.walk(Iterator(a(5L, 1L), a(4L, 1L)), 3L, 0))
    assert(MergeWalk.driver(Vector(a(5L, 1L), a(10L, 1L)), 3L) == Left(NotAntichain.render))
    // on valid lists the checked walk is the walk
    val r = new Random(50)
    for (_ <- 1 to 600) {
      val atoms = randomAntichain(r, 8, 20)
      val cap = 1L + r.nextInt(40)
      val delta = r.nextInt(atoms.map(_._1.depth).min + 1)
      assert(MergeWalk.walkChecked(atoms.iterator, cap, delta, keepEmitted = true) ==
        Right(MergeWalk.walk(atoms.iterator, cap, delta, keepEmitted = true)), s"cap $cap, delta $delta on $atoms")
    }
  }

  // BigInt heap codes (LabelOps.bigInt): the same walk at any depth, for the harness runs.

  private val B = LabelOps.bigInt

  /** A random node of depth b: the root's code 1 followed by b random turns. */
  private def randomNode(r: Random, b: Int): BigInt = (BigInt(1) << b) + BigInt(b, r)

  /** l grafted below p: the node reached from p by l's turns. */
  private def graft(p: BigInt, l: Label64): BigInt = (p << l.depth) + (BigInt(l.code) - (BigInt(1) << l.depth))

  test("LabelOps.bigInt agrees with Label64 on every operation up to depth 62") {
    val r = new Random(46)
    for (_ <- 1 to 20000) {
      val (a, b) = (Label64(randomNode(r, r.nextInt(63)).toLong), Label64(randomNode(r, r.nextInt(63)).toLong))
      val (x, y) = (BigInt(a.code), BigInt(b.code))
      val t = r.nextInt(64)
      assert(B.depth(x) == a.depth && B.truncate(x, t) == BigInt(a.truncate(t).code))
      assert(B.join(x, y) == BigInt(Label64.join(a, b).code))
      assert(B.isAncestorOf(x, y) == Label64.isAncestorOf(a, b))
      assert(Integer.signum(B.order.compare(x, y)) == Integer.signum(MergeWalk.byLeftEnd.compare(a, b)))
      if (a.depth < Label64.MaxDepth) assert(B.left(x) == BigInt(a.left.code) && B.right(x) == BigInt(a.right.code))
    }
  }

  test("the walk on BigInt codes returns the Label64 walk's nodes, at every cap and depth limit") {
    val r = new Random(47)
    for (_ <- 1 to 600) {
      val atoms = randomAntichain(r, 8, 20)
      val cap = 1L + r.nextInt(40)
      val delta = r.nextInt(atoms.map(_._1.depth).min + 1)
      val big = atoms.map { case (l, k) => (BigInt(l.code), k) }
      val res = MergeWalk.walk(big.iterator, cap, delta, keepEmitted = true)
      val ref = MergeWalk.walk(atoms.iterator, cap, delta, keepEmitted = true)
      assert(res.outputs == ref.outputs.map { case (l, k) => (BigInt(l.code), k) })
      assert(res.emitted == ref.emitted.map { case (l, k) => (BigInt(l.code), k) } && res.highWater == ref.highWater)
    }
  }

  test("deep labels (past depth 62): grafted below a random node, the walk is the graft of the shallow walk") {
    val r = new Random(48)
    for (_ <- 1 to 600) {
      val atoms = randomAntichain(r, 8, 20)
      val cap = 1L + r.nextInt(40)
      val delta = r.nextInt(atoms.map(_._1.depth).min + 1)
      val p = randomNode(r, 55 + r.nextInt(250))
      val deep = atoms.map { case (l, k) => (graft(p, l), k) }
      val g = (v: Vector[Atom]) => v.map { case (l, k) => (graft(p, l), k) }
      val str = MergeWalk.walk(deep.iterator, cap, B.depth(p) + delta, keepEmitted = true)
      val mat = walkMaterialised(deep, cap, B.depth(p) + delta)
      val ref = MergeWalk.walk(atoms.iterator, cap, delta, keepEmitted = true)
      assert(str.outputs == g(ref.outputs) && str.emitted == g(ref.emitted), s"depth ${B.depth(p)}, delta $delta")
      assert(str.outputs == mat.outputs && str.emitted == mat.emitted)
    }
  }

  test("deep labels: range partitioning at Partitioners.cutDepth, the local walks and the driver return s*") {
    val r = new Random(49)
    for (_ <- 1 to 600) {
      val cap = 1L + r.nextInt(30)
      val p = randomNode(r, 55 + r.nextInt(250))
      val cells = randomCells(r, 8, cap).map { case (l, k) => (graft(p, l), k) }
      val parts = 1 + r.nextInt(6)
      val cuts = (Vector(0, cells.length) ++ Vector.fill(parts - 1)(r.nextInt(cells.length + 1))).sorted
      val runs = cuts.sliding(2).map { case Vector(a, b) => cells.slice(a, b) }.toVector
      val delta = Partitioners.cutDepth(runs)
      val local = runs.flatMap(run => MergeWalk.walk(run.iterator, cap, delta).outputs)
      assert(MergeWalk.driver(local, cap) == Right(MergeWalk.thresholdLeaves(cells, cap)), s"parts $parts, delta $delta")
    }
  }
}
