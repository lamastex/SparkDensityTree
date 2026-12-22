/*
 * SPDX-License-Identifier: Apache-2.0
 * Copyright 2026 The SparkDensityTree Authors
 *
 * Exact integer labels in the power-of-two root box (a child of ).
 *
 * Dfn-RootBoxR: around the hull prod_j [m_j, M_j], K_j the least integer with 2^K_j > M_j - m_j (a constant axis: the
 * exponent of m_j's ulp), corner a_j = 2^K_j floor(m_j / 2^K_j), side 2^K_j doubled once if M_j >= a_j + 2^K_j; R+
 * (Rmk-Bursts) takes max(K_j, 0). Every double is c 2^e (Dyadic), so the box, the split order (first widest side, ties
 * to the lowest index), the cell indices (Lem-CellIndex: no float midpoint, no float x_j - a_j) and the heap code at ANY
 * depth are exact in BigInt (Label64 stops at 62); Lem-CellIndex's 64-bit route is ExactLabelSpec's cellIndexLong.
 * Heap codes as NodeLabel: root 1, children 2v and 2v + 1, right when x >= the midpoint. ExactLabeller does the
 * per-depth work once for many points.
 *
 * The centred cube [-2^K, 2^K)^d (the team, 2026-12-03): below its first d splits (at 0) every cell is on R^d's dyadic
 * grid; rootOf's common-ancestor encoding drops the label bits above A. Nesting: ExactLabelSpec's growCentred.
 *
 * Paving (the L1MDE monograph, Sec. 2): the geometry every site reads, so a
 * split rule (AxisRule.scala's RuleTree) and the default rho_0 (ExactRootBox itself) are read through one trait. It lives
 * here, not in AxisRule.scala, so every overlay set that carries ExactLabel compiles without AxisRule.
 */
package l1mde.refined

/** A paving of a root box by midpoint cuts: the box of node 1 and the axis each node is cut along. Under any rule a cell
  * of depth h has volume vol(box) 2^-h, and heap codes (root 1, children 2v and 2v + 1, right at or above the midpoint)
  * keep their left-right order and ancestry, so the walk, the paths and the selection read labels and counts only. */
trait Paving extends Serializable {
  /** The box of node 1. */
  def box: ExactRootBox
  def dim: Int
  /** Every coordinate in its half-open side of the box, exactly. */
  def contains(x: Array[Double]): Boolean
  /** The labels at one depth, with the per-depth work done once. */
  def labeller(depth: Int): PavingLabeller
  /** Node v's box with the paving below v, re-rooted (v at 1). */
  def subBox(v: BigInt): Paving
  /** The axis node v is cut along. */
  def axisOf(v: BigInt): Int
}

trait PavingLabeller extends Serializable {
  def depth: Int
  /** The heap code of x's depth-`depth` cell, None outside the box; a non-finite coordinate throws. */
  def apply(x: Array[Double]): Option[BigInt]
  /** The number of bisections of the box that axis j's index carries in labelOfIndices. */
  def indexBits(j: Int): Int
  /** The heap code of the cell whose index along each axis j, at indexBits(j) bisections of the box, is idx(j). */
  def labelOfIndices(idx: Array[BigInt]): BigInt
}

/** The exact value c * 2^e. Every finite double is one. */
final case class Dyadic(c: BigInt, e: Int) {
  def signum: Int = c.signum
}

object Dyadic {
  /** The exact dyadic value of a finite double. */
  def of(x: Double): Dyadic = {
    require(!x.isNaN && !x.isInfinite, s"Dyadic: $x is not finite")
    if (x == 0.0) Dyadic(BigInt(0), 0)
    else {
      val bits = java.lang.Double.doubleToRawLongBits(x)
      val expField = ((bits >>> 52) & 0x7ffL).toInt
      val frac = bits & 0xfffffffffffffL
      val (m, e) = if (expField == 0) (frac, -1074) else (frac | (1L << 52), expField - 1075)
      Dyadic(if (bits < 0) -BigInt(m) else BigInt(m), e)
    }
  }

  /** a - b, exactly. */
  def sub(a: Dyadic, b: Dyadic): Dyadic = {
    val e = math.min(a.e, b.e)
    Dyadic((a.c << (a.e - e)) - (b.c << (b.e - e)), e)
  }

  def compare(a: Dyadic, b: Dyadic): Int = sub(a, b).signum

  /** floor(d * 2^s), exactly (BigInt's right shift is a floor division by a power of two). */
  def floorScaled(d: Dyadic, s: Int): BigInt = {
    val t = d.e + s
    if (t >= 0) d.c << t else d.c >> (-t)
  }

  /** The exponent of a positive power of two given as a dyadic. */
  def log2OfPowerOfTwo(d: Dyadic): Int = {
    require(d.c > 0 && d.c.bitCount == 1, s"Dyadic: $d is not a power of two")
    d.e + d.c.bitLength - 1
  }
}

/** The root box prod_j [q_j 2^cornerExp_j, q_j 2^cornerExp_j + 2^sideExp_j), with its regular paving rho_0. */
final case class ExactRootBox(q: Vector[BigInt], cornerExp: Vector[Int], sideExp: Vector[Int]) extends Paving {
  require(q.length == cornerExp.length && q.length == sideExp.length && q.nonEmpty, "ExactRootBox: dimensions disagree")
  val dim: Int = q.length
  def box: ExactRootBox = this

  /** rho_0's axis at node v: the split order at v's depth. */
  def axisOf(v: BigInt): Int = {
    require(v >= 1, "ExactRootBox: a heap code is at least 1")
    splitAxes(v.bitLength)(v.bitLength - 1)
  }

  def corner(j: Int): Dyadic = Dyadic(q(j), cornerExp(j))
  def upper(j: Int): Dyadic = Dyadic.sub(corner(j), Dyadic(-(BigInt(1) << (sideExp(j) - cornerExp(j))), cornerExp(j)))

  /** Every coordinate in its half-open side, exactly. */
  def contains(x: Array[Double]): Boolean = {
    require(x.length == dim, "ExactRootBox: dimension of the point")
    (0 until dim).forall { j =>
      val xd = Dyadic.of(x(j))
      Dyadic.compare(xd, corner(j)) >= 0 && Dyadic.compare(xd, upper(j)) < 0
    }
  }

  /** The axes split at depths 1..depth: the first widest side each time (ties to the lowest index), as the regular paving
    * bisects. With power-of-two sides the widths are 2^(sideExp_j - splits_j), so integer exponents decide exactly. */
  def splitAxes(depth: Int): Array[Int] = {
    require(depth >= 0, "ExactRootBox: a depth is at least 0")
    val w = sideExp.toArray
    Array.tabulate(depth) { _ =>
      var best = 0
      var j = 1
      while (j < dim) { if (w(j) > w(best)) best = j; j += 1 }
      w(best) -= 1
      best
    }
  }

  /** L_n of Cor-CoarsenEvery: the least depth at which every width is at most 1 (the unit scale). */
  def unitDepth: Int = sideExp.map(k => math.max(k, 0)).sum

  /** The heap code of x's depth-`depth` cell, None outside the box: the n-th turn on axis j is bit P_j - n of x's index
    * after all P_j bisections of j. A non-finite coordinate throws (filter first); for many points use labeller(depth). */
  def label(x: Array[Double], depth: Int): Option[BigInt] = labeller(depth)(x)

  /** label(_, depth) with the per-depth work done once: the split order, each axis's number of bisections and the bit
    * each turn reads. */
  def labeller(depth: Int): ExactLabeller = new ExactLabeller(this, depth)

  /** The box of node v as a root box of its own: its paving is this one's subtree below v (the widths at v decide every
    * later split in both), so re-rooting keeps rho_0; a rule's own subBox (RuleTree) keeps the rule. The corner is q 2^e,
    * e the side's exponent, or one less on a centred axis not yet cut at 0. */
  def subBox(v: BigInt): ExactRootBox = {
    require(v >= 1, "ExactRootBox: a heap code is at least 1")
    val t = v.bitLength - 1
    val lo = Array.tabulate(dim)(corner)
    val s = sideExp.toArray
    val axes = splitAxes(t)
    var n = 0
    while (n < t) {
      val j = axes(n)
      s(j) -= 1
      if (v.testBit(t - 1 - n)) lo(j) = Dyadic.sub(lo(j), Dyadic(BigInt(-1), s(j))) // the upper half: lo + 2^s
      n += 1
    }
    ExactRootBox.cellOf(lo, s)
  }
}

object ExactRootBox {
  /** The box prod_j [lo_j, lo_j + 2^s_j) of a node, its corner on the grid of its side or of its half side. */
  def cellOf(lo: Array[Dyadic], s: Array[Int]): ExactRootBox = {
    val parts = lo.indices.map { j =>
      val q = Dyadic.floorScaled(lo(j), -s(j))
      if (Dyadic.compare(Dyadic(q, s(j)), lo(j)) == 0) (q, s(j), s(j))
      else {
        val qh = Dyadic.floorScaled(lo(j), 1 - s(j))
        require(Dyadic.compare(Dyadic(qh, s(j) - 1), lo(j)) == 0, s"ExactRootBox: corner of axis $j off the half-side grid")
        (qh, s(j) - 1, s(j))
      }
    }
    ExactRootBox(parts.map(_._1).toVector, parts.map(_._2).toVector, parts.map(_._3).toVector)
  }

  /** Dfn-RootBoxR around the hull prod_j [mins(j), maxs(j)]; with unitFloor the variant R+ of Rmk-Bursts. */
  def fromHull(mins: Array[Double], maxs: Array[Double], unitFloor: Boolean = false): ExactRootBox = {
    require(mins.length == maxs.length && mins.nonEmpty, "ExactRootBox: the hull's dimensions disagree")
    val axes = mins.indices.map { j =>
      val m = Dyadic.of(mins(j))
      val mx = Dyadic.of(maxs(j))
      val w = Dyadic.sub(mx, m)
      require(w.signum >= 0, s"ExactRootBox: max below min on axis $j")
      val k0 =
        if (w.signum == 0) Dyadic.log2OfPowerOfTwo(Dyadic.of(java.lang.Math.ulp(mins(j)))) // a constant axis: the data's resolution
        else w.e + w.c.bitLength // the least K with 2^K > w, for w = c 2^e, c > 0
      val kc = if (unitFloor) math.max(k0, 0) else k0
      val q = Dyadic.floorScaled(m, -kc) // floor(m / 2^kc)
      val doubled = Dyadic.compare(mx, Dyadic(q + 1, kc)) >= 0 // M >= a + 2^kc
      (q, kc, if (doubled) kc + 1 else kc)
    }
    ExactRootBox(axes.map(_._1).toVector, axes.map(_._2).toVector, axes.map(_._3).toVector)
  }

  /** The centred cube [-2^k, 2^k)^dim. */
  def centred(dim: Int, k: Int): ExactRootBox = {
    require(dim >= 1 && k >= 0, s"ExactRootBox: centred needs dim >= 1 and K >= 0, got $dim, $k")
    ExactRootBox(Vector.fill(dim)(BigInt(-1)), Vector.fill(dim)(k), Vector.fill(dim)(k + 1))
  }

  /** The root box over the hull prod_j [mins_j, maxs_j], with K and |A| (-1 unless centred): "centred", subBox(A) of the
    * centred cube, A the common ancestor of the hull's two corner units, so of every unit (sides >= 1, integer corner);
    * "Rplus", R+; "R", Dfn-RootBoxR. */
  def rootOf(kind: String, mins: Array[Double], maxs: Array[Double]): (ExactRootBox, Int, Int) = kind match {
    case "centred" =>
      val k = centredK(mins.map(unitIndex).toSeq, maxs.map(unitIndex).toSeq)
      val c = centred(mins.length, k)
      val a = commonAncestor(c.label(mins, c.unitDepth).get, c.label(maxs, c.unitDepth).get)
      (c.subBox(a), k, a.bitLength - 1)
    case "Rplus" => (fromHull(mins, maxs, unitFloor = true), -1, -1)
    case "R" => (fromHull(mins, maxs), -1, -1)
    case other => throw new IllegalArgumentException(s"ExactRootBox: unknown root $other (centred, Rplus or R)")
  }

  /** The unit cube's index floor(x) of a finite coordinate, exactly. */
  def unitIndex(x: Double): BigInt = Dyadic.floorScaled(Dyadic.of(x), 0)

  /** The least K >= 0 with -2^K <= k <= 2^K - 1 for every unit index k in [lo(j), hi(j)]: for one k it is k.bitLength,
    * largest at an end of an interval. */
  def centredK(lo: Seq[BigInt], hi: Seq[BigInt]): Int = {
    require(lo.length == hi.length && lo.nonEmpty, "ExactRootBox: centredK needs one least and one greatest index per axis")
    lo.indices.map(j => math.max(lo(j).bitLength, hi(j).bitLength)).max
  }

  /** The deepest common ancestor of two cells of one depth (their common prefix): of a set, that of its least and greatest
    * codes (left-right order); of a box of cells, that of two opposite corners (a node is a box). */
  def commonAncestor(a: BigInt, b: BigInt): BigInt = {
    require(a >= 1 && a.bitLength == b.bitLength, "ExactRootBox: commonAncestor needs two codes of one depth")
    a >> (a ^ b).bitLength
  }
}

/** box.label(_, depth) with the per-depth work done once (split order, bisections, the bit each turn reads, the box's
  * ends): per point one exact conversion and one cell index per axis, then `depth` turns. Stateless and serializable. */
final class ExactLabeller(val box: ExactRootBox, val depth: Int) extends PavingLabeller {
  private val dim = box.dim
  private val axes: Array[Int] = box.splitAxes(depth)
  private val total: Array[Int] = {
    val t = Array.fill(dim)(0)
    axes.foreach(j => t(j) += 1)
    t
  }
  /** bit(n): the bit of axis axes(n)'s index that the n-th turn reads, total - (bisections of that axis so far). */
  private val bit: Array[Int] = {
    val seen = Array.fill(dim)(0)
    axes.map { j => seen(j) += 1; total(j) - seen(j) }
  }
  private val lo: Array[Dyadic] = Array.tabulate(dim)(box.corner)
  private val hi: Array[Dyadic] = Array.tabulate(dim)(box.upper)

  /** The number of bisections of axis j at this depth. */
  def bisections(j: Int): Int = total(j)
  def indexBits(j: Int): Int = total(j)

  /** The heap code of x's depth-`depth` cell, or None when x is outside the box. Every coordinate is converted first, so
    * a non-finite one throws wherever it sits. */
  def apply(x: Array[Double]): Option[BigInt] = {
    require(x.length == dim, "ExactLabeller: dimension of the point")
    val xd = Array.tabulate(dim)(j => Dyadic.of(x(j)))
    val idx = new Array[BigInt](dim)
    var j = 0
    var inside = true
    while (inside && j < dim) {
      if (Dyadic.compare(xd(j), lo(j)) < 0 || Dyadic.compare(xd(j), hi(j)) >= 0) inside = false
      else idx(j) = Dyadic.floorScaled(Dyadic.sub(xd(j), lo(j)), total(j) - box.sideExp(j))
      j += 1
    }
    if (!inside) None else Some(labelOfIndices(idx))
  }

  /** The heap code of the cell whose index along each axis j is idx(j), in [0, 2^bisections(j)): the bits of the indices
    * read in the split order. The code is assembled in one big-endian byte array, the leading 1 at bit `depth` and turn
    * n's bit at bit depth - 1 - n, so a point costs one integer allocation at any depth, not one per level (Prop-OpCost
    * (i)); the first byte stays 0, so the integer is positive. */
  def labelOfIndices(idx: Array[BigInt]): BigInt = {
    require(idx.length == dim, "ExactLabeller: one index per axis")
    val len = depth / 8 + 2
    val b = new Array[Byte](len)
    def set(p: Int): Unit = { val i = len - 1 - (p >>> 3); b(i) = (b(i) | (1 << (p & 7))).toByte }
    set(depth)
    var n = 0
    while (n < depth) {
      if (idx(axes(n)).testBit(bit(n))) set(depth - 1 - n)
      n += 1
    }
    BigInt(new java.math.BigInteger(b))
  }
}
