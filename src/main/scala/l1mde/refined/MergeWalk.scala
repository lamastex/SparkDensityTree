/*
 * SPDX-License-Identifier: Apache-2.0
 * Copyright 2026 The SparkDensityTree Authors
 *
 * B4 of the refined SparkDensityTree : the merge walk.
 *
 * The monograph's merge (sec-pipeline, sec-exact), in its labels:
 *   walkMaterialised  Dfn-Walk W(delta) literally (the count #_W(A) by a scan of all atoms, the raising by its
 *                     definition): the reference the tests compare against, quadratic, kept in MergeWalkSpec.
 *   walkChecked       the streaming walk of Lem-Merge (iii): atoms arrive one at a time in left-right order; a
 *                     first-in first-out look-ahead decides #_W(A) <= cap by reading the run of records below A and
 *                     stopping at the first record outside A or as soon as the running sum exceeds cap; the raising
 *                     by Lem-CountWalk (d), r_j the deepest of (e_{j-1} join e_j)R, (e_j join e_{j+1})L and
 *                     e_j|_delta, done when e_{j+1} is emitted or at the end. Never the root unless delta = 0.
 *                     Reports the buffer's high-water mark (head included), which Lem-Merge (iii) bounds by
 *                     max(cap, 1). A list that is not the walk's input is refused as a value (below).
 *   walk              walkChecked's unchecked form, for callers whose atoms are valid by construction (a sorted count
 *                     table, the local walks' outputs): a refusal is the caller's broken precondition, raised by
 *                     require, as before the checked form existed.
 *   driverChecked     the driver walk W(0) on the collected outputs of all partitions, sorted, ALWAYS (Lem-Merge
 *                     (ii); the code at c0a1837 ran it only when a partition had refused a join). It refuses a
 *                     collection that is not an antichain, which is what an unsafe depth limit produces (the sharp
 *                     example after Cor-Safe), then whatever its walk refuses.
 *   driver            driverChecked with its refusal rendered, Either[String, _], as its callers read it.
 *   localThenDriver   Lem-Merge (ii) on one machine: the local walk W(delta) of each partition, in order, then the
 *                     driver on all their outputs; refused at the first partition whose walk refuses
 *                     (MergeRun.localThenDriver; until 2026-12-11 a private copy in MergeWalkSpec).
 *   thresholdLeaves   the leaves of the threshold paving s* that hold points, read off the counts (Lem-Threshold:
 *                     the internal nodes are those holding more than cap points), the answer Lem-Merge (i) names.
 *
 * The refusals are values (the Scala standard's C11): MergeRefusal, one case object per refusal of the Lean C's
 * MergeRun (L1VectorSpec's L1Refusal on the merge): CountBelowOne, AboveDepthLimit and NotInOrder, the walk's three
 * tests, and NotAntichain, the driver's. Its kind is the vector's refusal.kind and its render the vector's detail, word
 * for word. The walk decides as MergeRun.walk does: each test over EVERY atom, the first failing TEST wins (a count
 * below 1 anywhere before an atom above the depth limit anywhere, before a pair out of order), whichever atom fails it;
 * so after a failure the walk stops emitting and reads the remaining atoms to the end, still one pass, nothing buffered.
 * A depth limit below 0 is no refusal (MergeRun's is a natural number): it stays a require.
 *
 * Each reads labels through LabelOps, so one walk serves Label64 (the E1 runs) and BigInt heap codes at any depth (the
 * harness runs and the L1 vectors); Atom, leftEnd and byLeftEnd are the Label64 forms the E1 code names. The walk's locals
 * are vars in one method (the standard's OPEN-1), as before.
 */
package l1mde.refined

import scala.annotation.tailrec
import scala.collection.mutable

/** The merge's refusals (L1VectorSpec.L1Refusal on MergeRun): `kind` its constructor's name, the vector's refusal.kind;
  * `render` MergeRun's refusal string, the vector's refusal.detail. */
sealed trait MergeRefusal extends Product with Serializable {
  def render: String
  final def kind: String = productPrefix
}

object MergeRefusal {
  case object CountBelowOne extends MergeRefusal { def render: String = "an atom with count below 1" }
  case object AboveDepthLimit extends MergeRefusal { def render: String = "an atom above the depth limit" }
  case object NotInOrder extends MergeRefusal {
    def render: String = "the atoms are not an antichain in left-right order"
  }
  case object NotAntichain extends MergeRefusal {
    def render: String = "the collected outputs are not an antichain (an unsafe depth limit)"
  }
}

object MergeWalk {

  type Atom = (Label64, Long)

  /** outputs: the raised subtrees with their counts; emitted: the emitted subtrees (kept only when asked);
    * highWater: the most records held at once, the current atom included. */
  final case class Result[L](outputs: Vector[(L, Long)], emitted: Vector[(L, Long)], highWater: Int)

  /** u contains x: x is u or lies below it. */
  def contains[L](u: L, x: L)(implicit ops: LabelOps[L]): Boolean = u == x || ops.isAncestorOf(u, x)

  /** The left end of a node's cell at the deepest representable depth. Ordering by it, then by depth, is a total order
    * on all labels, and on an antichain it is the left-right order of Dfn-LeftRight (disjoint cells have disjoint
    * intervals of left ends). Safe to sort any collection with, unlike leftRightOrd, which is lawful on antichains only. */
  def leftEnd(l: Label64): Long = l.code << (Label64.MaxDepth - l.depth)
  val byLeftEnd: Ordering[Label64] = LabelOps.label64.order

  /** A list sorted by byLeftEnd is an antichain exactly when no element contains the next one: if u contains v, every
    * label sorted between them lies in u's cell, so the element right after u lies below u. */
  def isAntichainSorted[L](sorted: IndexedSeq[L])(implicit ops: LabelOps[L]): Boolean =
    (1 until sorted.length).forall(i => !contains(sorted(i - 1), sorted(i)))

  /** Lem-CountWalk (d): the raised form of e from its emitted neighbours. Every candidate contains e (e lies in the
    * right subtree of e_{j-1} join e_j and in the left subtree of e_j join e_{j+1}, Prop-Block (iv)). */
  def raise[L](e: L, left: Option[L], right: Option[L], delta: Int)(implicit ops: LabelOps[L]): L = {
    val cands = Seq(ops.truncate(e, delta)) ++ left.map(l => ops.right(ops.join(l, e))) ++
      right.map(r => ops.left(ops.join(e, r)))
    cands.maxBy(ops.depth)
  }

  /** Consecutive records of a left-right sorted antichain: neither contains the other, and the first lies left (their
    * cells are disjoint, so their left ends differ and the order compares them; MergeRun's inOrder compares the left
    * ends alone, the same test on disjoint cells). */
  private def inOrder[L](p: L, x: L)(implicit ops: LabelOps[L]): Boolean =
    !contains(p, x) && !contains(x, p) && ops.order.lt(p, x)

  /** The streaming walk of Lem-Merge (iii), checked. The atoms must arrive in left-right order, an antichain, counts
    * >= 1, depths >= delta; each record is tested as it is read, and a list that breaks this is refused as MergeRun.walk
    * refuses it: CountBelowOne if any count is below 1, else AboveDepthLimit if any atom lies above the depth limit,
    * else NotInOrder if two consecutive atoms are not in left-right order (the first failing test wins over the whole
    * list). A depth limit below 0 is a broken precondition (require). */
  def walkChecked[L](atoms: Iterator[(L, Long)], cap: Long, delta: Int, keepEmitted: Boolean = false)(
    implicit ops: LabelOps[L]): Either[MergeRefusal, Result[L]] = {
    require(delta >= 0, s"MergeWalk: depth limit $delta < 0")
    // MergeRun.walk's three tests, each over every atom read
    var countBad = false
    var depthBad = false
    var orderBad = false
    def bad: Boolean = countBad || depthBad || orderBad
    var lastRead: Option[L] = None
    def check(x: L, k: Long): Unit = {
      if (k < 1L) countBad = true
      if (ops.depth(x) < delta) depthBad = true
      lastRead.foreach { p => if (!inOrder(p, x)) orderBad = true }
      lastRead = Some(x)
    }
    // the look-ahead buffer: records read (and tested) but not yet consumed, from index `head` on
    val buf = mutable.ArrayBuffer.empty[(L, Long)]
    var head = 0
    def size: Int = buf.length - head
    def read(): Unit = {
      val (x, k) = atoms.next()
      check(x, k)
      buf += ((x, k))
    }
    def peek(k: Int): Option[(L, Long)] = {
      while (size <= k && atoms.hasNext) read()
      if (size > k) Some(buf(head + k)) else None
    }
    def drop(k: Int): Unit = {
      head += k
      if (head >= 4096 && 2 * head >= buf.length) { buf.remove(0, head); head = 0 }
    }
    def take(): Option[(L, Long)] = { val r = peek(0); if (r.isDefined) drop(1); r }

    val outs = Vector.newBuilder[(L, Long)]
    val ems = Vector.newBuilder[(L, Long)]
    var highWater = 0
    var prevE: Option[L] = None // e_{j-1}
    var pend: Option[(L, Long)] = None // e_j, waiting for e_{j+1} to be raised
    def emit(e: (L, Long)): Unit = {
      if (keepEmitted) ems += e
      pend.foreach { p => outs += ((raise(p._1, prevE, Some(e._1), delta), p._2)); prevE = Some(p._1) }
      pend = Some(e)
    }

    // The walk from its first atom. It emits (and so raises) only while every atom read has passed the tests: after a
    // failure its state is no walk's (a raising could ask for a child below Label64's depth 62). The extension test,
    // run before the check, reads only depths, joins and containment, total on any labels.
    def walkFrom(a1: L, k1: Long): Unit = {
      var t = a1
      var ct = k1
      var eo: Option[L] = None
      highWater = 1
      @tailrec def step(): Unit = take() match {
        case None => ()
        case Some((a, ka)) =>
          val big = ops.join(t, a)
          var extended = false
          if (ops.depth(big) >= delta && !eo.exists(e => contains(big, e))) {
            // #_W(big) = #_W(t) + the counts of the run of records from a on that lie below big
            var sum = ct + ka
            var k = 0
            var over = sum > cap
            var runEnded = false
            while (!over && !runEnded) {
              peek(k) match {
                case Some((b, kb)) if contains(big, b) =>
                  sum += kb; k += 1
                  if (sum > cap) over = true
                case Some(_) => runEnded = true
                case None => runEnded = true
              }
            }
            if (!over) { drop(k); t = big; ct = sum; extended = true }
          }
          highWater = math.max(highWater, size + 1)
          if (!bad) {
            if (!extended) { emit((t, ct)); eo = Some(t); t = a; ct = ka }
            step()
          }
      }
      if (!bad) step()
      if (!bad) {
        emit((t, ct))
        pend.foreach { p => outs += ((raise(p._1, prevE, None, delta), p._2)) }
      }
    }

    take().foreach { case (a1, k1) => walkFrom(a1, k1) }
    // after a failure the atoms not yet read are tested to the end (on a valid list the walk has read them all)
    atoms.foreach { case (x, k) => check(x, k) }
    val refusal: Option[MergeRefusal] =
      if (countBad) Some(MergeRefusal.CountBelowOne)
      else if (depthBad) Some(MergeRefusal.AboveDepthLimit)
      else if (orderBad) Some(MergeRefusal.NotInOrder)
      else None
    refusal.toLeft(Result(outs.result(), ems.result(), highWater))
  }

  /** walkChecked's unchecked form, for callers whose atoms are valid by construction: a refusal is the caller's broken
    * precondition (the standard's C11, "cannot happen"), raised by require after the atoms have been read. */
  def walk[L](atoms: Iterator[(L, Long)], cap: Long, delta: Int, keepEmitted: Boolean = false)(
    implicit ops: LabelOps[L]): Result[L] = {
    val checked = walkChecked(atoms, cap, delta, keepEmitted)
    require(checked.isRight, s"MergeWalk: ${checked.fold(_.render, _ => "")}")
    checked.getOrElse(Result[L](Vector.empty, Vector.empty, 0)) // the default is never taken: the require held
  }

  /** The driver walk of Lem-Merge (ii), checked (MergeRun.driver): W(0) on the collected outputs, sorted, always.
    * NotAntichain when the collection is not an antichain (an unsafe depth limit), where the code at c0a1837 threw or
    * returned a wrong paving; else its walk's refusal (on a sorted antichain at delta 0, only CountBelowOne). */
  def driverChecked[L](collected: Seq[(L, Long)], cap: Long)(
    implicit ops: LabelOps[L]): Either[MergeRefusal, Vector[(L, Long)]] = {
    val sorted = collected.sortBy(_._1)(ops.order).toVector
    if (!isAntichainSorted(sorted.map(_._1))) Left(MergeRefusal.NotAntichain)
    else walkChecked(sorted.iterator, cap, 0).map(_.outputs)
  }

  /** driverChecked with its refusal rendered, as the E1 and harness callers read it (the NotAntichain rendering is the
    * string this function returned before the checked form). */
  def driver[L](collected: Seq[(L, Long)], cap: Long)(implicit ops: LabelOps[L]): Either[String, Vector[(L, Long)]] =
    driverChecked(collected, cap).left.map(_.render)

  /** Lem-Merge (ii) on one machine (MergeRun.localThenDriver): the local walk W(delta) of each partition, in order,
    * their outputs concatenated, then the driver walk. Refused at the first partition whose walk refuses (MergeRun's
    * localOutputs), else as the driver refuses. */
  def localThenDriver[L](parts: Seq[Seq[(L, Long)]], cap: Long, delta: Int)(
    implicit ops: LabelOps[L]): Either[MergeRefusal, Vector[(L, Long)]] =
    parts
      .foldLeft[Either[MergeRefusal, Vector[(L, Long)]]](Right(Vector.empty)) { (acc, part) =>
        acc.flatMap(outs => walkChecked(part.iterator, cap, delta).map(r => outs ++ r.outputs))
      }
      .flatMap(outs => driverChecked(outs, cap))

  /** The leaves of s* that hold points, with their counts, from the counts alone: the leaf holding an atom is its
    * shallowest ancestor (or itself) holding at most cap points (counts do not increase downwards, Lem-Threshold).
    * Under (G) every atom qualifies, so the leaf exists; an over-full atom is returned as its own leaf. */
  def thresholdLeaves[L](atoms: Seq[(L, Long)], cap: Long)(implicit ops: LabelOps[L]): Vector[(L, Long)] = {
    val cnt = mutable.HashMap.empty[L, Long]
    for ((a, k) <- atoms; h <- 0 to ops.depth(a)) {
      val u = ops.truncate(a, h)
      cnt(u) = cnt.getOrElse(u, 0L) + k
    }
    atoms.map { case (a, _) =>
      val h = (0 to ops.depth(a)).find(h => cnt(ops.truncate(a, h)) <= cap).getOrElse(ops.depth(a))
      ops.truncate(a, h)
    }.distinct.map(u => (u, cnt(u))).sortBy(_._1)(ops.order).toVector
  }
}
