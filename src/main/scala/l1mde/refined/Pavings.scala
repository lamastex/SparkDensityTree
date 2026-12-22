/*
 * SPDX-License-Identifier: Apache-2.0
 * Copyright 2026 The SparkDensityTree Authors
 *
 * The Scala leg of L1, its pavings part : the library that
 * L1PavingsVectorsSpec.scala reproduces every case of vectors/L1/pavings.json against (written
 * by Lean C, ProveDog.RegularPaving.Pavings, through the exe vectorwriter). Each Scala definition below is its Lean C
 * twin of the same name, one to one, at the BigInt instance of LabelOps (heap codes at any depth, as CountTables.scala
 * and L1CountTablesVectorsSpec/L1MergeVectorsSpec already work): CountTables.truncateTo is reused unchanged for
 * strictLeftOf, exactly as the Lean reuses it, and LabelOps.bigInt's depth/truncate/left/right/isAncestorOf are reused
 * unchanged for the Numbers-level primitives this module needs (codeDepth, childCode, isAncestorOrSelf); codeTurns is
 * built from codeDepth and BigInt.testBit, the same bits L0Exact.codeTurns reads at its Heap wrapper, not re-derived,
 * only carried over to the raw BigInt this module (like CountTables.scala) works at.
 *
 * Mapping (Scala name = its Lean C twin, ProveDog.RegularPaving.Pavings unless marked Numbers):
 *   rootCode (Numbers) = Numbers.rootCode; codeDepth (Numbers) = Numbers.codeDepth; codeTurns (Numbers) =
 *   Numbers.codeTurns; childCode (Numbers) = Numbers.childCode; isAncestorOrSelf (Numbers) = Numbers.isAncestorOrSelf;
 *   lrKey = lrKey; sortLR = sortLR; turnsCmp = the three-way form of turnsLe (see its doc); turnsLe = turnsLe; preLe =
 *   preLe; strictLeftOf = strictLeftOf; strictAncestors = strictAncestors (strictAncestorsGo's loop inlined);
 *   codeSetInsert = codeSetInsert; codeSet = codeSet; memCodes = memCodes; internalOf = internalOf; Antichain =
 *   Antichain; Antichain.canonical = Antichain.Canonical; antichainCells = antichainCells; firstNested = firstNested;
 *   sortAntichain = sortAntichain; Paving = Paving; Paving.canonical = Paving.Canonical; internalOk = internalOk;
 *   mkPaving = mkPaving; internalNodes = internalNodes; rootPaving = rootPaving; pavingOf = pavingOf; pavingLeaves =
 *   pavingLeaves; pavingUnion = pavingUnion; rpUnion = rpUnion; rpUnionNested = rpUnionNested; valueAt = valueAt;
 *   mrpOperate = mrpOperate; minimalCompletion = minimalCompletion; refines = refines; searchWithin = searchWithin;
 *   subtreeAtLower = subtreeAtLower; subtreeAtUpper = subtreeAtUpper; subtreeAt = subtreeAt; subtreeAtEvals =
 *   subtreeAtEvals; PavingRefusal.NestedPair = L1Refusal.NestedPair; PavingRefusal.NotClosed = L1Refusal.NotClosed.
 *
 * mrpOperate's vectors call it at base type Nat (the Lean's unbounded natural number) with op = addition (the Lean's
 * pvRun: "fun x y => x + y"); this module keeps mrpOperate generic (op: (A, A) => B, as the Lean's {alpha beta :
 * Type}), and the spec instantiates it at
 * A = B = BigInt with op = (_ + _), the same unbounded-count choice CountTables.scala makes for its own counts (C8: no
 * stated bound, so BigInt, not Long).
 *
 * Overlaid at src/main/scala/l1mde/refined/Pavings.scala (beside CountTables.scala, L0Exact.scala and LabelOps.scala),
 * the spec at src/test/scala/l1mde/refined/L1PavingsVectorsSpec.scala, the vector at
 * src/test/resources/l1mde/vectors/L1/pavings.json; the file missing from the classpath FAILS (never skipped).
 */
package l1mde.refined

import scala.annotation.tailrec

/** The refusals of `Pavings.sortAntichain` and `Pavings.mkPaving` (the vectors' `L1Refusal.NestedPair` and
  * `L1Refusal.NotClosed`; C11): a sealed trait with a render, `kind` its constructor's name, as `NumRefusal` and
  * `MergeRefusal` already do. */
sealed trait PavingRefusal extends Product with Serializable {
  def render: String
  final def kind: String = productPrefix
}

object PavingRefusal {

  /** `sortAntichain`'s first nested adjacent pair (outer, inner): `a` is at or above `b` (Lean `L1Refusal.NestedPair`,
    * `l1RefusalDetail`'s rendering, word for word). */
  final case class NestedPair(a: BigInt, b: BigInt) extends PavingRefusal {
    def render: String = s"sortAntichain: the cell $a is at or above the cell $b (a repeated cell is nested in itself)"
  }

  /** `mkPaving`'s `none`: the nodes are not closed under taking parents (Lean `L1Refusal.NotClosed`, rendering word
    * for word). */
  case object NotClosed extends PavingRefusal {
    def render: String = "mkPaving: the nodes are not closed under taking parents, so no paving has them as its internal nodes"
  }
}

/** The Lean C namespace `ProveDog.RegularPaving.Pavings`'s functions (plus the Numbers-level primitives it calls
  * through `Numbers.*`), one to one, at BigInt heap codes -- the instance of `LabelOps` CountTables.scala already
  * works at. */
object Pavings {

  /** An antichain of cells in left-right order (Lean `newtype Antichain = Antichain [Code]`, built only by
    * `sortAntichain`; Prop-Block (iv)).
    *
    * Departs from C10 (identities are private-constructor types with an Either-returning smart constructor), exactly as
    * CountTables.scala's `CountTable` does and for the same reason: the Lean's `structure Antichain where cells : List
    * HeapCode` has a PUBLIC constructor, and canonicity (`Antichain.Canonical`) is a PREDICATE on it, never an invariant
    * of construction; the vectors need the same freedom (`pavingLeaves`, `minimalCompletion` and `mrpOperate`'s cases
    * build an `Antichain` from an arbitrary cell list read off the vector, not only through `sortAntichain`). So
    * `Antichain` here is a public-constructor case class over the cells, as listed; `canonical` is an exposed predicate,
    * mirroring `Antichain.Canonical`, not an enforced invariant. `Pavings.sortAntichain` is the one way to reach an
    * antichain known `canonical`. */
  final case class Antichain(cells: List[BigInt]) {

    /** The canonical form (Lean `Antichain.Canonical`): every cell a valid heap code (at least 1), and no two of them
      * nested (one at or above the other) when the list is already in the preorder order. Checked on adjacent pairs
      * only: the preorder order `Pavings.preLe` is transitive, and in it a node's descendants follow it contiguously
      * (the Lean's own note on `sortAntichain`, "a node's descendants follow it contiguously, so adjacent pairs
      * suffice"), the same adjacent-pairs-suffice argument CountTable.canonical makes for its own strictly-ascending
      * check. */
    def canonical: Boolean =
      cells.forall(_ >= 1) &&
        cells.zip(cells.drop(1)).forall {
          case (x, y) => Pavings.preLe(x, y) && !Pavings.isAncestorOrSelf(x, y) && !Pavings.isAncestorOrSelf(y, x)
        }
  }

  /** A regular paving by its set of internal nodes, the root alone being the empty set (Lean `newtype Paving = Paving
    * (S.Set Code)`; Lem-Internal (i): the set determines the paving).
    *
    * Departs from C10 for the same reason as `Antichain` and `CountTable`: the Lean's `structure Paving where splits :
    * List HeapCode` has a PUBLIC constructor, canonicity (`Paving.Canonical`) a PREDICATE; `pavingLeaves`'s and
    * `pavingUnion`'s vector cases build a `Paving` from a raw split list read off the vector, not only through
    * `mkPaving`. `Pavings.mkPaving` is the one way to reach a paving known `canonical`. Nested in `object Pavings`, as
    * the Lean's `Pavings.Paving` is in its namespace, so it never meets ExactLabel.scala's package-level `trait Paving`
    * (the root box's paving, a different object: build sdt-l1pv-1 refused the top-level name). */
  final case class Paving(splits: List[BigInt]) {

    /** The canonical form (Lean `Paving.Canonical`): the codes ascend strictly, and each is the root or a child of a
      * node of the set (`Pavings.internalOk`). The ascent is checked on adjacent pairs only, as CountTable.canonical
      * checks its own ascending codes (`<` on BigInt is a strict total order, transitive). */
    def canonical: Boolean =
      splits.zip(splits.drop(1)).forall { case (x, y) => x < y } && splits.forall(c => Pavings.internalOk(splits, c))
  }

  // ### Numbers' primitives this module calls (Numbers.HeapCode, codeDepth, codeTurns, childCode, rootCode,
  // isAncestorOrSelf), reused from LabelOps.bigInt (depth, truncate, left, right, isAncestorOf) wherever its types
  // fit the raw BigInt heap code, never re-deriving the bit arithmetic.

  /** The root (Lean `Numbers.rootCode`). */
  val rootCode: BigInt = BigInt(1)

  /** The depth of a heap code (Lean `Numbers.codeDepth`): LabelOps.bigInt.depth, reused unchanged. */
  def codeDepth(v: BigInt): Int = LabelOps.bigInt.depth(v)

  /** `v`'s turns from the root, the first turn first (`true`: right, the upper half) (Lean `Numbers.codeTurns`): the
    * bits of `v` below its leading one, most significant first, read through `BigInt.testBit` as
    * L0Exact.codeTurns reads them at its Heap wrapper -- the same operation, carried over to the raw BigInt this
    * module works at (no bit arithmetic re-derived). `List.tabulate` builds the list iteratively (no recursion over
    * the depth grows a call stack). */
  def codeTurns(v: BigInt): List[Boolean] = {
    val d = codeDepth(v)
    List.tabulate(d)(t => v.testBit(d - 1 - t))
  }

  /** The left (`false`) or right (`true`) child, `2v` and `2v + 1` (Lean `Numbers.childCode`): LabelOps.bigInt's
    * `left` and `right`, reused unchanged. */
  def childCode(v: BigInt, right: Boolean): BigInt = if (right) LabelOps.bigInt.right(v) else LabelOps.bigInt.left(v)

  /** `a` is `b` or one of its ancestors (Lean `Numbers.isAncestorOrSelf`): the reflexive case handled explicitly
    * (`a == b`), the strict case LabelOps.bigInt.isAncestorOf, reused unchanged -- the same composition
    * CountTables.collapse already uses for its own ancestor-or-self test. */
  def isAncestorOrSelf(a: BigInt, b: BigInt): Boolean = a == b || LabelOps.bigInt.isAncestorOf(a, b)

  // ### The left-right order (Lem-Order)

  /** The lower end of a node's cell in `[0, 1)`, `(c - 2^k) / 2^k` at depth `k` (Lean `lrKey`): an exact rational, as
    * (numerator, denominator) with denominator `2^codeDepth(c) > 0` (no Scala `Rational` type is introduced here;
    * `L0.rationalToDyadic` below reduces it to the canonical dyadic the vectors write, exactly as the Lean's
    * `pvRun` does through `Numbers.rationalToDyadic`). */
  def lrKey(c: BigInt): (BigInt, BigInt) = {
    val d = codeDepth(c)
    val den = BigInt(1) << d
    (c - den, den)
  }

  /** The sign of `lrKey(a) - lrKey(b)`, by cross multiplication (both denominators positive): no float ever decides,
    * and ties (equal keys, e.g. codes 2 and 4, whose cells share a left end) compare as `0` from BOTH sides, so a
    * stable sort built on it (below) never meets an inconsistent comparator. */
  private def lrKeyCmp(a: BigInt, b: BigInt): Int = {
    val (na, da) = lrKey(a)
    val (nb, db) = lrKey(b)
    (na * db - nb * da).signum
  }

  /** An antichain in left-right order (Lean `sortLR = sortOn lrKey`, Lean core's `List.mergeSort`, stable): the
    * stable sort by `lrKey` alone, so equal keys keep their input order. `List.sortWith` is the JDK's stable
    * TimSort over an array (through `Ordering.fromLessThan`, a consistent three-way comparator here), not a recursion
    * this module writes, so no call stack grows with the input (C12); the spec's long-input test runs it at 100000
    * codes. */
  def sortLR(cs: List[BigInt]): List[BigInt] = cs.sortWith((a, b) => lrKeyCmp(a, b) < 0)

  /** The three-way form of `turnsLe` (Lean `turnsLe`'s cases, returning the sign of the comparison instead of a
    * `Bool`): a strict prefix is smaller (an empty list at most anything, a nonempty list never below an empty one),
    * else the first differing turn decides (`false` before `true`); tail-recursive (C12), so no call stack grows with
    * the turn lists' length (bounded by a code's depth). `turnsLe` below is exactly `turnsCmp(xs, ys) <= 0`: the same
    * cases, the same answer, computed once so that `sortAntichain`'s comparator (which needs the strict, antisymmetric
    * form to stay a well-behaved sort key on literal duplicate codes) never diverges from it. */
  @tailrec
  def turnsCmp(xs: List[Boolean], ys: List[Boolean]): Int = (xs, ys) match {
    case (Nil, Nil) => 0
    case (Nil, _ :: _) => -1
    case (_ :: _, Nil) => 1
    case (x :: xt, y :: yt) => if (x == y) turnsCmp(xt, yt) else if (x) 1 else -1
  }

  /** The lexicographic order `<=` of two turn lists, root first, a left turn (`false`) before a right one (Lean
    * `turnsLe`): a prefix comes first; at the first difference, the right turn is the larger. */
  def turnsLe(xs: List[Boolean], ys: List[Boolean]): Boolean = turnsCmp(xs, ys) <= 0

  /** The preorder order (Lean `preLe`): lexicographic on the turns from the root, left before right. Every ancestor
    * comes before its descendants, and on an antichain it is the left-right order. */
  def preLe(a: BigInt, b: BigInt): Boolean = turnsLe(codeTurns(a), codeTurns(b))

  /** The three-way form of `preLe` (`turnsCmp` on the two codes' turns): `sortAntichain`'s sort key, strict and
    * antisymmetric even on literal duplicate codes (distinct codes always have distinct turn lists, so a tie here
    * means the two codes are equal). */
  private def preCmp(a: BigInt, b: BigInt): Int = turnsCmp(codeTurns(a), codeTurns(b))

  /** The code's `isStrictLeftOf(a, b) = a.truncate(b.depth).lab < b.truncate(a.depth).lab` (Lean `strictLeftOf`;
    * Lem-Order (a): `a prec b`). `CountTables.truncateTo` is reused unchanged -- the Lean reuses it too, not
    * redefining the ancestor-at-a-depth operation here. */
  def strictLeftOf(a: BigInt, b: BigInt): Boolean =
    CountTables.truncateTo(codeDepth(b), a) < CountTables.truncateTo(codeDepth(a), b)

  // ### Strict ancestors and sets of codes

  /** The strict ancestors of a node, its parent first and the root last (Lean `strictAncestors`,
    * `strictAncestorsGo`'s `x / 2, x / 4, ..., 1`): tail-recursive (C12), the halvings carried in `acc` and reversed
    * once the root is passed. */
  def strictAncestors(c: BigInt): List[BigInt] = {
    @tailrec def go(x: BigInt, acc: List[BigInt]): List[BigInt] = if (x <= 1) acc.reverse else go(x / 2, (x / 2) :: acc)
    go(c, Nil)
  }

  /** `S.insert` into a set kept as a list of codes strictly ascending (Lean `codeSetInsert`): tail-recursive (C12),
    * the same shape as CountTables.insertAdd -- the codes passed over wait reversed in `acc` and go back in front, in
    * their order, where `c` lands (inserted, or the list unchanged when `c` is already present). */
  def codeSetInsert(c: BigInt, l: List[BigInt]): List[BigInt] = {
    @tailrec def go(acc: List[BigInt], rest: List[BigInt]): List[BigInt] = rest match {
      case Nil => acc.reverse ::: List(c)
      case d :: ds =>
        if (c < d) acc.reverse ::: (c :: rest)
        else if (c == d) acc.reverse ::: rest
        else go(d :: acc, ds)
    }
    go(Nil, l)
  }

  /** `S.fromList`: the codes of the list, strictly ascending, each once (Lean `codeSet`, `c :: cs => codeSetInsert c
    * (codeSet cs)`): that recursion is a right fold, and as CountTables.sumByKey's own doc notes, Scala 2.12's
    * `List.foldRight` folds the reversed list from the left, so no call stack grows with the input (C12); the
    * long-input test below runs it at 100000 codes. */
  def codeSet(l: List[BigInt]): List[BigInt] = l.foldRight(List.empty[BigInt])((c, acc) => codeSetInsert(c, acc))

  /** `S.member` (Lean `memCodes`). */
  def memCodes(c: BigInt, s: List[BigInt]): Boolean = s.exists(_ == c)

  /** The internal nodes of the sparse paving with the given stored leaves: their strict ancestors, as a set (Lean
    * `internalOf`; Lem-Internal (v)). */
  def internalOf(ls: List[BigInt]): List[BigInt] = codeSet(ls.flatMap(strictAncestors))

  // ### Antichains

  /** Lean `antichainCells`. */
  def antichainCells(a: Antichain): List[BigInt] = a.cells

  /** `sortAntichain`'s `[(a, b) | (a, b) <- zip s (drop 1 s), isAncOrSelf a b]`, its first entry (Lean `firstNested`):
    * tail-recursive (C12), exhaustive over an empty, a one-element and a longer list. */
  def firstNested(cs: List[BigInt]): Option[(BigInt, BigInt)] = {
    @tailrec def go(xs: List[BigInt]): Option[(BigInt, BigInt)] = xs match {
      case Nil => None
      case a :: rest =>
        rest match {
          case Nil => None
          case b :: _ => if (isAncestorOrSelf(a, b)) Some((a, b)) else go(rest)
        }
    }
    go(cs)
  }

  /** The smart constructor (Lean `sortAntichain`): sort by the preorder order and refuse the first nested adjacent
    * pair (a repeated cell is nested in itself). In the preorder a node's descendants follow it contiguously, so
    * adjacent pairs suffice (the Lean's own note, reused at Antichain.canonical above). The sort is stable
    * (`preCmp`'s strict, antisymmetric comparator), so equal keys -- which can only mean equal codes -- keep their
    * input order, as the Lean's `List.mergeSort` does. */
  def sortAntichain(cs: List[BigInt]): Either[PavingRefusal, Antichain] = {
    val sorted = cs.sortWith((a, b) => preCmp(a, b) < 0)
    firstNested(sorted) match {
      case Some((a, b)) => Left(PavingRefusal.NestedPair(a, b))
      case None => Right(Antichain(sorted))
    }
  }

  // ### Regular pavings by their internal nodes

  /** `mkPaving`'s `ok c = c == 1 || (c > 1 && S.member (c div 2) i)` (Lean `internalOk`): the root, or a child of a
    * node of `s`. */
  def internalOk(s: List[BigInt], c: BigInt): Boolean = c == rootCode || (c > 1 && memCodes(c / 2, s))

  /** The smart constructor (Lean `mkPaving`, whose argument is a set, here `codeSet(i)`): the paving with internal
    * nodes `i` when `i` is closed under taking parents, else the refusal `NotClosed`. */
  def mkPaving(i: List[BigInt]): Either[PavingRefusal, Paving] = {
    val s = codeSet(i)
    if (s.exists(c => !internalOk(s, c))) Left(PavingRefusal.NotClosed) else Right(Paving(s))
  }

  /** Lean `internalNodes`. */
  def internalNodes(p: Paving): List[BigInt] = p.splits

  /** `s_0`, the root alone: the identity of the union of pavings (Lean `rootPaving`). */
  val rootPaving: Paving = Paving(Nil)

  /** The paving whose internal nodes are the strict ancestors of the given cells (Lean `pavingOf`). */
  def pavingOf(ls: List[BigInt]): Paving = Paving(internalOf(ls))

  /** The leaves of a paving, in left-right order, a covering antichain (Lean `pavingLeaves`): the root alone, or the
    * children of the internal nodes that are not themselves internal. */
  def pavingLeaves(p: Paving): List[BigInt] =
    if (p.splits.isEmpty) List(rootCode)
    else
      sortLR(
        p.splits.flatMap(u => List(childCode(u, right = false), childCode(u, right = true)))
          .filterNot(c => memCodes(c, p.splits))
      )

  /** The union of pavings (Lean `pavingUnion`, `S.union`; Prop-Union): the union of the internal-node sets. */
  def pavingUnion(p: Paving, q: Paving): Paving = Paving(codeSet(p.splits ++ q.splits))

  // ### The sparse union, the pointwise operation, the completion

  /** The sparse union (Lean `rpUnion`; Prop-SparseUnion, `U(A, B) = cl(A u B)`): the leaves of the paving with
    * internal nodes `I(t1) u I(t2)` that lie at or below a stored leaf of `t1` or `t2`, in left-right order. */
  def rpUnion(t1: List[BigInt], t2: List[BigInt]): List[BigInt] =
    pavingLeaves(pavingUnion(pavingOf(t1), pavingOf(t2))).filter(l => (t1 ++ t2).exists(a => isAncestorOrSelf(a, l)))

  /** The nested union (Lean `rpUnionNested`, the finer operand first): the sparse union, which is what the published
    * Scala computes when its guess of the finer operand is right; the Scala's swap defect is not reproduced here
    * (the Lean's own note). */
  def rpUnionNested(t1: List[BigInt], t2: List[BigInt]): List[BigInt] = rpUnion(t1, t2)

  /** The value of an MRP (stored leaves with values) at a node: the value of its first stored leaf at or above the
    * node, if any (Lean `valueAt`; Dfn-Operate's `f-up`, before the background). Tail-recursive (C12). */
  def valueAt[A](m: List[(BigInt, A)], l: BigInt): Option[A] = {
    @tailrec def go(xs: List[(BigInt, A)]): Option[A] = xs match {
      case Nil => None
      case (c, v) :: rest => if (isAncestorOrSelf(c, l)) Some(v) else go(rest)
    }
    go(m)
  }

  /** The two MRPs combined leafwise on their sparse union, each read at `base` where it has no stored leaf at or
    * above the union's leaf (Lean `mrpOperate`, the oracle's one-background form: one `base` for both operands, no
    * cell dropped; Dfn-Operate). `Option.getOrElse` is the Lean's `Option.getD`. */
  def mrpOperate[A, B](op: (A, A) => B, base: A, m1: List[(BigInt, A)], m2: List[(BigInt, A)]): List[(BigInt, B)] =
    rpUnion(m1.map(_._1), m2.map(_._1)).map(l => (l, op(valueAt(m1, l).getOrElse(base), valueAt(m2, l).getOrElse(base))))

  /** A sparse truncation's covering antichain: its cells and the gap cells of the paving with the same internal nodes
    * (Lean `minimalCompletion`). */
  def minimalCompletion(a: Antichain): Antichain = Antichain(pavingLeaves(pavingOf(a.cells)))

  /** The precondition of `rpUnionNested`: every cell of `finer` lies at or below a cell of `coarser` (Lean `refines`,
    * `all (\f -> any (isAncOrSelf . f) coarser) finer`, its `all` written with `any`). */
  def refines(finer: List[BigInt], coarser: List[BigInt]): Boolean =
    !finer.exists(f => !coarser.exists(c => isAncestorOrSelf(c, f)))

  // ### Lem-Order (c): subtreeAt

  /** The code's `binarySearchWithin`, probe for probe (Lean `searchWithin`): on `[lo, hi)` with at least two indices
    * it tests `p` at `mid = (lo + hi) / 2` and keeps `[lo, mid)` where `p` holds and `[mid, hi)` where it fails; on
    * one index it tests `p` once more; on an empty range it returns `hi`. For a predicate false and then true this is
    * the first index of `[lo, hi)` at which `p` holds, or `hi`; `evals` counts the evaluations of `p`. Tail-recursive
    * (C12). */
  @tailrec
  def searchWithin(p: Int => Boolean, lo: Int, hi: Int, evals: Int): (Int, Int) =
    if (lo + 1 < hi) {
      val mid = (lo + hi) / 2
      if (p(mid)) searchWithin(p, lo, mid, evals + 1) else searchWithin(p, mid, hi, evals + 1)
    } else if (lo < hi) {
      if (p(lo)) (lo, evals + 1) else (hi, evals + 1)
    } else (hi, evals)

  /** A safe indexed read of a code list, `rootCode` past its end (Lean `ls.getD i rootCode`). */
  private def atOrRoot(ls: List[BigInt], i: Int): BigInt = ls.lift(i).getOrElse(rootCode)

  /** `subtreeAt`'s first search, on `[0, N)`: the first index whose cell is not strictly left of `u`, with its count
    * (Lean `subtreeAtLower`). */
  def subtreeAtLower(ls: List[BigInt], u: BigInt): (Int, Int) =
    searchWithin(i => !strictLeftOf(atOrRoot(ls, i), u), 0, ls.length, 0)

  /** `subtreeAt`'s second search, from the first's index: the first index whose cell is not at or below `u`, with its
    * count (Lean `subtreeAtUpper`). */
  def subtreeAtUpper(ls: List[BigInt], u: BigInt): (Int, Int) =
    searchWithin(i => !isAncestorOrSelf(u, atOrRoot(ls, i)), subtreeAtLower(ls, u)._1, ls.length, 0)

  /** The code's `subtreeAt(u)` (Lem-Order (c)): the index interval `[lo, up)` of the cells of `ls` at or below `u`, an
    * empty one as `(0, 0)` (Lean `subtreeAt`, the code's `Subset(low, high).normalise`). */
  def subtreeAt(ls: List[BigInt], u: BigInt): (Int, Int) = {
    val lo = subtreeAtLower(ls, u)._1
    val up = subtreeAtUpper(ls, u)._1
    if (up == lo) (0, 0) else (lo, up)
  }

  /** The evaluations of label predicates `subtreeAt` makes, its two searches together (Lean `subtreeAtEvals`;
    * Lem-Order (c)'s count). */
  def subtreeAtEvals(ls: List[BigInt], u: BigInt): Int = subtreeAtLower(ls, u)._2 + subtreeAtUpper(ls, u)._2
}
