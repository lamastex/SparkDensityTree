/*
 * SPDX-License-Identifier: Apache-2.0
 * Copyright 2026 The SparkDensityTree Authors
 *
 * The encoding of axis-rule pavings in code (the ruled order's item 4;
 * the L1MDE monograph, Sec. 10; the book's Dfn-AxisRulePaving, Prop-ARPOverlay,
 * Prop-ARPGuillotine, Dfn-CanonicalTree, Lem-CanonicalTree, Rmk-Codes, Rmk-CutRules).
 *   ArpKey     E1, a cell's order-free key (l, m) as one heap code per axis, h_j = 2^l_j + m_j, relative to ONE root box
 *              kept beside the keys (as the guard g is): contains, meet, halves and the box, by exact shifts. Cells of two
 *              arms are compared only by their keys or by restriction, never by path codes (two rules give one path code
 *              to different cells: Rmk-CutRules).
 *   keyOf      E2, a node's key under any Paving, one walk down its path (keysOf: many nodes, each from its parent's);
 *              nodeOf, the inverse, None when the key is no node of that paving. Under rho_0 on a cube keyOf is the
 *              Morton de-interleave (Rmk-Codes).
 *   StateId    E3, a state is the SET of its leaves' keys: its sum mod 2^128 of a fixed 128-bit hash per key (the first 16
 *              bytes of SHA-256 over the key's bytes), kept along a backtrack path (a merge removes two keys, adds one);
 *              equal sums are confirmed on the sorted key sets before two states are called one.
 *   canonical  E4, the canonical tree T(pi) and code (Dfn-CanonicalTree): a box that is a cell is a leaf; else the cut
 *              along rho_0 of the box if it separates (every cell inside has a larger level there), else along the least
 *              axis that does, else refused (not hierarchical: the pinwheel of Prop-ARPGuillotine (iii)). Out: a
 *              RuleTree with the leaves' path codes (Backtrack and Selection read it unchanged), its least guard
 *              (computed: Lem-CanonicalTree (iii) holds on a root of aspect <= 2^g, OPEN on R and R+), the preorder code
 *              (0 a leaf, j + 1 the axis j) and its mixed-radix bits (Lem-CanonicalTree (iv)).
 *   IndexMap   E5 (Lem-ARPStatistic): the per-axis index map at the caps (C_K's A: min(D, floor((D + sum_i (s_j -
 *              s_i)) / d) + g); a root of aspect above 2^g: D), a cell's count from it, maps adding over bursts, and its
 *              weighted records for AxisRule.fitLocalWeighted (the fit from the map = the fit from the points).
 *   SparseHist E6 (Dfn-Sparse with a background, Prop-Operate, Prop-Algebra; the OP16): (default, exceptions)
 *              in Rational on a finite root; + - x, and / when every divisor value is positive, on the common refinement
 *              of the two supports (pieces, ArpCode.minus), canonical; the integral; slice and marginal with defaults;
 *              the Yatracos set {a > b} with its background and its count. A library: no consumer is wired yet.
 * The path of a fitted arm still walks the fit's tree (Prop-ARPRuleTree (iv)); the canonical tree identifies and stores.
 * Nothing here moves a number of the selection unless EBSelect's unionDedup is on ( rule: same args,
 * same union).
 */
package l1mde.refined

import scala.collection.mutable

/** A dyadic box of a root box: per axis j its side's heap code h_j = 2^l_j + m_j, level l_j and index m_j. */
final class ArpKey(private val h: Array[BigInt]) extends Serializable {
  require(h.nonEmpty && h.forall(_ >= 1), "ArpKey: one heap code per axis, each at least 1")
  def dim: Int = h.length
  def code(j: Int): BigInt = h(j)
  def codes: Vector[BigInt] = h.toVector
  def level(j: Int): Int = h(j).bitLength - 1
  def levels: Array[Int] = Array.tabulate(dim)(level)
  def index(j: Int): BigInt = h(j).clearBit(level(j))
  /** |l|: the depth of this cell in every ARP that has it; its volume is vol(root) 2^-depth. */
  lazy val depth: Int = (0 until dim).map(level).sum

  /** This box holds o: on every axis o's code has this one as a prefix. */
  def contains(o: ArpKey): Boolean = {
    require(o.dim == dim, "ArpKey: dimensions disagree")
    (0 until dim).forall { j => val s = o.level(j) - level(j); s >= 0 && (o.h(j) >> s) == h(j) }
  }

  /** The intersection: axis by axis the deeper code when one is a prefix of the other (Prop-ARPOverlay's first
    * paragraph), else None (disjoint). */
  def meet(o: ArpKey): Option[ArpKey] = {
    require(o.dim == dim, "ArpKey: dimensions disagree")
    val out = new Array[BigInt](dim)
    var j = 0
    var ok = true
    while (ok && j < dim) {
      val (a, b) = if (level(j) <= o.level(j)) (h(j), o.h(j)) else (o.h(j), h(j))
      if ((b >> (b.bitLength - a.bitLength)) == a) out(j) = b else ok = false
      j += 1
    }
    if (ok) Some(new ArpKey(out)) else None
  }

  /** The lower (2 h_j) or upper (2 h_j + 1) half along axis j. */
  def half(j: Int, upper: Boolean): ArpKey = {
    val c = h.clone
    c(j) = (h(j) << 1) + (if (upper) 1 else 0)
    new ArpKey(c)
  }
  def halves(j: Int): (ArpKey, ArpKey) = (half(j, upper = false), half(j, upper = true))

  /** The box in the root: corner_j + m_j 2^(s_j - l_j), side 2^(s_j - l_j) (ExactRootBox.cellOf's corner rule). */
  def box(root: ExactRootBox): ExactRootBox = {
    require(root.dim == dim, "ArpKey: the root's dimension")
    val s = Array.tabulate(dim)(j => root.sideExp(j) - level(j))
    val lo = Array.tabulate(dim)(j => Dyadic.sub(root.corner(j), Dyadic(-index(j), s(j))))
    ExactRootBox.cellOf(lo, s)
  }

  /** The fixed bytes E3 hashes: the dimension, then per axis its code's length and big-endian bytes. */
  def bytes: Array[Byte] = {
    val out = new java.io.ByteArrayOutputStream()
    val w = new java.io.DataOutputStream(out)
    w.writeInt(dim)
    h.foreach { c => val b = c.toByteArray; w.writeInt(b.length); w.write(b) }
    w.flush()
    out.toByteArray
  }

  override def equals(o: Any): Boolean = o match {
    case k: ArpKey => h.sameElements(k.h)
    case _ => false
  }
  override def hashCode: Int = scala.util.hashing.MurmurHash3.arrayHash(h)
  override def toString: String = h.mkString("ArpKey(", ",", ")")
}

object ArpKey {
  def apply(codes: Seq[BigInt]): ArpKey = new ArpKey(codes.toArray)

  /** The root box itself. */
  def root(dim: Int): ArpKey = new ArpKey(Array.fill(dim)(BigInt(1)))

  /** The key at levels l of a point whose cell indices at D bisections of the root are idx (RuleLabeller.indices):
    * h_j = 2^l_j + (idx_j >> (D - l_j)). */
  def fromIndices(idx: Array[BigInt], depthD: Int, levels: Array[Int]): ArpKey = {
    require(idx.length == levels.length && levels.forall(l => l >= 0 && l <= depthD), "ArpKey: levels in 0..D, one per axis")
    new ArpKey(Array.tabulate(idx.length)(j => (BigInt(1) << levels(j)) | (idx(j) >> (depthD - levels(j)))))
  }

  /** Lexicographic on the codes: the order of a sorted key set. */
  implicit val ordering: Ordering[ArpKey] = new Ordering[ArpKey] {
    def compare(a: ArpKey, b: ArpKey): Int = {
      require(a.dim == b.dim, "ArpKey: dimensions disagree")
      var j = 0
      var c = 0
      while (c == 0 && j < a.dim) { c = a.code(j).compare(b.code(j)); j += 1 }
      c
    }
  }
}

object ArpCode {

  // ---- E2: path codes and keys ----

  /** The keys of the given nodes of a paving (heap codes, root 1), each from its parent's key by one cut along the axis
    * the paving names at the parent; every ancestor is reached once. */
  def keysOf(pav: Paving, nodes: Iterable[BigInt]): Map[BigInt, ArpKey] = {
    val memo = mutable.HashMap[BigInt, (ArpKey, Paving)](BigInt(1) -> ((ArpKey.root(pav.dim), pav)))
    def at(v: BigInt): (ArpKey, Paving) = memo.get(v) match {
      case Some(e) => e
      case None =>
        require(v >= 1, "ArpCode: a heap code is at least 1")
        val (k, p) = at(v >> 1)
        val up = v.testBit(0)
        val e = (k.half(p.axisOf(BigInt(1)), up), p.subBox(if (up) BigInt(3) else BigInt(2)))
        memo(v) = e
        e
    }
    nodes.map(v => v -> at(v)._1).toMap
  }

  /** E2: node v's key under the paving. */
  def keyOf(pav: Paving, v: BigInt): ArpKey = keysOf(pav, Seq(v))(v)

  /** E2: the node of the paving whose box is K, or None: at a node u cut along j, follow K's next bit on j while K is
    * finer there; where K holds u's whole side j, K is a node exactly when it is u's own key. */
  def nodeOf(pav: Paving, k: ArpKey): Option[BigInt] = {
    require(k.dim == pav.dim, "ArpCode: the key's dimension")
    val lv = k.levels
    val cuts = new Array[Int](pav.dim)
    var u = BigInt(1)
    var p = pav
    var out: Option[Option[BigInt]] = None
    while (out.isEmpty) {
      if (java.util.Arrays.equals(cuts, lv)) out = Some(Some(u))
      else {
        val j = p.axisOf(BigInt(1))
        if (cuts(j) >= lv(j)) out = Some(None)
        else {
          val up = k.code(j).testBit(lv(j) - 1 - cuts(j))
          cuts(j) += 1
          u = (u << 1) + (if (up) 1 else 0)
          p = p.subBox(if (up) BigInt(3) else BigInt(2))
        }
      }
    }
    out.get
  }

  // ---- E3: a state's identity ----

  val Mod128: BigInt = BigInt(1) << 128

  /** The first 16 bytes of SHA-256 over the key's bytes, as an integer in [0, 2^128). */
  def hash128(k: ArpKey): BigInt = {
    val d = java.security.MessageDigest.getInstance("SHA-256").digest(k.bytes)
    BigInt(new java.math.BigInteger(1, java.util.Arrays.copyOf(d, 16)))
  }

  /** A key set's sum mod 2^128. */
  def sumOf(keys: Iterable[ArpKey], hash: ArpKey => BigInt = hash128): BigInt =
    keys.foldLeft(BigInt(0))((s, k) => (s + hash(k)).mod(Mod128))

  /** Two key sets are one state: compared exactly, sorted. */
  def sameSet(a: Iterable[ArpKey], b: Iterable[ArpKey]): Boolean = {
    val (x, y) = (a.toVector.sorted, b.toVector.sorted)
    x == y
  }

  /** The leaves of state t of a path (its completion: stored and empty leaves): each completion leaf of s* goes to its
    * shallowest ancestor merged in the first t steps, itself if none. */
  def stateCells(stored: Seq[(BigInt, Long)], path: Backtrack.Path[BigInt], t: Int): Vector[BigInt] = {
    val merged = mutable.HashSet.empty[BigInt]
    path.steps.take(t).foreach(s => merged ++= s.nodes)
    Selection.completionOf(stored).map { c =>
      var top = c
      var x = c
      while (x > 1) { x = x >> 1; if (merged.contains(x)) top = x }
      top
    }.distinct
  }

  /** The keys of every node a path reads: the completion leaves of s* and its internal nodes. */
  def pathKeys(pav: Paving, stored: Seq[(BigInt, Long)]): Map[BigInt, ArpKey] =
    keysOf(pav, Selection.completionOf(stored) ++ Backtrack.internalNodes(stored))

  /** E3 along a path: the sum of every state t = 0..H. State 0 is s*'s completion; a step merging node x (its two
    * children leaves then) removes their keys and adds x's, a P_c step so for each node of its chain, bottom first. */
  def pathSums(keys: Map[BigInt, ArpKey], stored: Seq[(BigInt, Long)], path: Backtrack.Path[BigInt],
               hash: ArpKey => BigInt = hash128): Array[BigInt] = {
    val hs = mutable.HashMap.empty[BigInt, BigInt]
    def hv(v: BigInt): BigInt = hs.getOrElseUpdate(v, hash(keys(v)))
    val out = new Array[BigInt](path.steps.length + 1)
    var s = Selection.completionOf(stored).foldLeft(BigInt(0))((a, c) => a + hv(c)).mod(Mod128)
    out(0) = s
    path.steps.zipWithIndex.foreach { case (st, i) =>
      st.nodes.foreach(x => s = (s + hv(x) - hv(x << 1) - hv((x << 1) + 1)).mod(Mod128))
      out(i + 1) = s
    }
    out
  }

  /** The number of distinct states among (class, sum, keys on demand): one class and one sum are confirmed on the sorted
    * key sets, so a forced collision of sums counts apart. */
  def distinctStates[C](states: Seq[(C, BigInt, () => Seq[ArpKey])]): Int =
    states.groupBy(s => (s._1, s._2)).values.toSeq.map { g =>
      if (g.length == 1) 1
      else {
        val reps = mutable.ArrayBuffer.empty[Vector[ArpKey]]
        g.foreach { s => val k = s._3().toVector.sorted; if (!reps.contains(k)) reps += k }
        reps.length
      }
    }.sum

  // ---- E4: the canonical tree and code ----

  /** Refused: the cells are not the partition of an ARP of the root. */
  final class NotHierarchical(msg: String) extends IllegalArgumentException(msg)
  /** Refused: the cells do not partition the root (a gap or an overlap). */
  final class NotAPartition(msg: String) extends IllegalArgumentException(msg)

  /** T(pi): the rule (its entries the internal nodes, so its paving is T(pi) above the leaves), each cell's path code,
    * the code (preorder, 0 a leaf, j + 1 the axis j), the least guard g every cut is admitted under, and the code's
    * bits sum_v log2(1 + a_g(x_v)) over the 2 |pi| - 1 nodes (Lem-CanonicalTree (iv)). */
  final case class Canonical(rule: RuleTree, leafCode: Map[ArpKey, BigInt], code: Vector[Byte], guard: Int, bits: Double) {
    def cells: Int = leafCode.size
    def symbols: Int = code.length
    /** sum over the cells of |l|: the bits of their keys' indices. */
    def keyBits: Long = leafCode.keysIterator.map(_.depth.toLong).sum // an iterator: keys.map would collapse equal depths
  }

  /** Dfn-CanonicalTree on a root box and the cells of a partition of it. */
  def canonical(root: ExactRootBox, cells: Seq[ArpKey]): Canonical = {
    val d = root.dim
    require(cells.nonEmpty && cells.forall(_.dim == d), "ArpCode: canonical needs cells of the root's dimension")
    if (cells.distinct.length != cells.length) throw new NotAPartition("ArpCode: a cell is given twice")
    val s0 = root.sideExp.toArray
    val entries = mutable.HashMap.empty[BigInt, Int]
    val leafCode = mutable.HashMap.empty[ArpKey, BigInt]
    val code = Vector.newBuilder[Byte]
    val sides = mutable.ArrayBuffer.empty[Array[Int]] // every node's side exponents, in preorder
    var guard = 1
    def go(v: BigInt, box: ArpKey, cs: Vector[ArpKey]): Unit = {
      val lb = box.levels
      val s = Array.tabulate(d)(j => s0(j) - lb(j))
      sides += s
      if (cs.contains(box)) {
        if (cs.length > 1) throw new NotAPartition(s"ArpCode: the cell $box overlaps another")
        leafCode(box) = v
        code += 0.toByte
      } else if (cs.length == 1) throw new NotAPartition(s"ArpCode: ${cs.head} leaves part of the box $box uncovered")
      else {
        def separates(j: Int): Boolean = cs.forall(_.level(j) > lb(j))
        val j0 = AxisRule.rho0(s)
        val j = if (separates(j0)) j0 else (0 until d).find(separates).getOrElse(
          throw new NotHierarchical(s"ArpCode: no midpoint cut of the box $box separates its ${cs.length} cells"))
        entries(v) = j
        code += (j + 1).toByte
        guard = math.max(guard, s.max - s(j) + 1)
        val (lo, hi) = cs.partition(c => !c.code(j).testBit(c.level(j) - 1 - lb(j)))
        if (lo.isEmpty || hi.isEmpty) throw new NotAPartition(s"ArpCode: a half of the box $box holds no cell")
        val (bl, bh) = box.halves(j)
        go(v << 1, bl, lo)
        go((v << 1) + 1, bh, hi)
      }
    }
    go(BigInt(1), ArpKey.root(d), cells.toVector)
    val g = guard
    val bits = sides.map(s => math.log(1 + (0 until d).count(j => AxisRule.admissible(s, j, g)).toDouble) / math.log(2)).sum
    Canonical(RuleTree(root, entries.toMap, g), leafCode.toMap, code.result(), g, bits)
  }

  /** The canonical tree of a state given by its leaves' path codes under the paving that made it. */
  def canonicalOf(pav: Paving, leaves: Seq[BigInt]): Canonical = {
    val keys = keysOf(pav, leaves)
    canonical(pav.box, leaves.map(keys))
  }

  // ---- shared by E5 and E6 ----

  /** 2^e, exactly. */
  def pow2(e: Int): Rational = if (e >= 0) Rational.of(BigInt(1) << e, BigInt(1)) else Rational.dyadic(BigInt(1), -e)

  /** vol of the root box, exactly. */
  def volume(root: ExactRootBox): Rational = pow2(root.sideExp.sum)

  /** The dyadic box b minus the disjoint dyadic boxes subs (each inside b), as disjoint dyadic boxes: at a box holding a
    * sub finer than it, cut along the least axis on which one is finer; a sub that holds the whole side there is cut too,
    * so both halves carry their parts. */
  def minus(b: ArpKey, subs: Iterable[ArpKey]): Vector[ArpKey] = {
    val out = Vector.newBuilder[ArpKey]
    def go(box: ArpKey, s: List[ArpKey]): Unit =
      if (s.isEmpty) out += box
      else if (!s.contains(box)) {
        val lb = box.levels
        val j = (0 until box.dim).find(j => s.exists(_.level(j) > lb(j))).get
        val (lo, hi) = box.halves(j)
        val (sl, sh) = (List.newBuilder[ArpKey], List.newBuilder[ArpKey])
        s.foreach { c =>
          if (c.level(j) > lb(j)) { if (c.code(j).testBit(c.level(j) - 1 - lb(j))) sh += c else sl += c }
          else { val (cl, ch) = c.halves(j); sl += cl; sh += ch }
        }
        go(lo, sl.result())
        go(hi, sh.result())
      }
    go(b, subs.toList)
    out.result()
  }
}

/** E5 (Lem-ARPStatistic): the per-axis index map of a sample, its keys at the caps (one level vector) relative to one
  * root box, each with its count. A cell of levels at most the caps holds the sum of the counts of the keys below it
  * ((i)); maps of disjoint samples add ((iii)); its records feed AxisRule.fitLocalWeighted ((ii)). */
final class IndexMap(val root: ExactRootBox, val caps: Vector[Int], val counts: Map[ArpKey, Long]) extends Serializable {
  require(caps.length == root.dim && caps.forall(_ >= 0), "IndexMap: one cap per axis, each at least 0")
  require(counts.forall { case (k, c) => c > 0L && k.dim == root.dim && k.levels.toVector == caps },
    "IndexMap: every key at the caps, every count positive")
  def total: Long = counts.values.sum

  /** The points in the cell k (levels at most the caps): the counts of the keys below it. */
  def count(k: ArpKey): Long = {
    require(k.dim == root.dim && (0 until k.dim).forall(j => k.level(j) <= caps(j)), "IndexMap: a cell finer than the caps")
    counts.iterator.filter(e => k.contains(e._1)).map(_._2).sum
  }

  /** The map of the pooled sample: one root, one set of caps. */
  def +(o: IndexMap): IndexMap = {
    require(o.root == root && o.caps == caps, "IndexMap: maps of two roots or two caps")
    new IndexMap(root, caps, (counts.keySet ++ o.counts.keySet).map(k => k -> (counts.getOrElse(k, 0L) + o.counts.getOrElse(k, 0L))).toMap)
  }

  /** One record per key: its cell indices at depthD bisections of the root (m_j shifted up to depthD) and its count. A
    * fit reads bit depthD - 1 - cuts_j, which is m_j's bit caps_j - 1 - cuts_j while cuts_j < caps_j. */
  def records(depthD: Int): Seq[(Array[BigInt], Long)] = {
    require(caps.forall(_ <= depthD), "IndexMap: caps above the depth")
    counts.toSeq.map { case (k, c) => (Array.tabulate(root.dim)(j => k.index(j) << (depthD - caps(j))), c) }
  }

  /** The rule fitted from the map: THE entry to AxisRule.fitLocalWeighted. Refused unless
    * box is the map's root, the caps are within D, and the caps the fit at (D, g) needs are within this map's on every
    * axis (caps of D serve any g): else the fit would read padding bits below the caps and return a wrong rule. */
  def fit(box: ExactRootBox, cap: Long, depthD: Int, g: Int, z2: Long): RuleTree = {
    require(box == root, "IndexMap.fit: a box other than the map's root")
    require(caps.forall(_ <= depthD), "IndexMap.fit: caps above the depth")
    val need = IndexMap.caps(root, depthD, g)
    require(need.indices.forall(j => need(j) <= caps(j)), s"IndexMap.fit: the fit at D = $depthD, g = $g needs caps $need, the map has $caps")
    AxisRule.fitLocalWeighted(records(depthD), root, cap, depthD, g, z2)
  }

  override def equals(o: Any): Boolean = o match {
    case m: IndexMap => m.root == root && m.caps == caps && m.counts == counts
    case _ => false
  }
  override def hashCode: Int = (root, caps, counts).hashCode
}

object IndexMap {
  /** The caps of Lem-ARPStatistic (v) and the paragraph after it, for the ARPs of ARP_g of depth at most D: on a root of
    * aspect at most 2^g (C_K's A, aspect <= 2), lbar_j = min(D, floor((D + sum_i (s_j - s_i)) / d) + g), at most D + d g
    * bits a key; on a root of larger aspect (R, R+ in general) the node boxes' aspect is not bounded by the guard, so D.
    * The rule is the root's aspect, not its kind (a reviewer agreed, 2026-12-05 11:19:33). g must be the LARGEST guard
    * among every ARP that reads the map, overlays and canonical trees included (an overlay lies in ARP_max(g1, g2),
    * Prop-ARPOverlay (iii)); rho_0 arms lie in ARP_1. */
  def caps(root: ExactRootBox, depthD: Int, g: Int): Vector[Int] = {
    require(depthD >= 0 && g >= 1, "IndexMap: D >= 0 and g >= 1")
    val s = root.sideExp
    val d = root.dim
    if (s.max - s.min > g) Vector.fill(d)(depthD)
    else Vector.tabulate(d)(j => math.min(depthD, Math.floorDiv(depthD + d * s(j) - s.sum, d) + g))
  }

  /** The map of points given by their cell indices at depthD bisections of the root on every axis (RuleLabeller.indices). */
  def of(root: ExactRootBox, caps: Vector[Int], depthD: Int, indices: Seq[Array[BigInt]]): IndexMap = {
    require(caps.forall(_ <= depthD), "IndexMap: caps above the depth")
    val lv = caps.toArray
    new IndexMap(root, caps, indices.groupBy(idx => ArpKey.fromIndices(idx, depthD, lv)).map { case (k, v) => k -> v.length.toLong })
  }

  /** The map of points of the root (outside points refused). */
  def ofPoints(root: ExactRootBox, caps: Vector[Int], depthD: Int, pts: Seq[Array[Double]]): IndexMap = {
    val lab = RuleTree.empty(root).labeller(depthD)
    of(root, caps, depthD, pts.map(x => lab.indices(x).getOrElse(throw new IllegalArgumentException("IndexMap: a point outside the root"))))
  }
}

/** E6 (Dfn-Sparse with a background; Dfn-Operate, Prop-Operate, Prop-Algebra; the OP16): a function on a finite
  * root box, `default` off the stored cells and cells(K) on the stored cell K (disjoint dyadic boxes of the root, from any
  * ARP), exact in Rational. Canonical: no stored value equals the default. Operations run on the common refinement of
  * the two supports (pieces), never on the whole grid. */
final case class SparseHist(root: ExactRootBox, default: Rational, cells: Map[ArpKey, Rational]) {
  require(cells.keys.forall(_.dim == root.dim), "SparseHist: a cell of another dimension")
  // valueAt, integral and pieces read the stored cells as disjoint: checked, O(n^2)
  require({ val ks = cells.keys.toVector; ks.indices.forall(i => (i + 1 until ks.length).forall(j => ks(i).meet(ks(j)).isEmpty)) },
    "SparseHist: two stored cells overlap")
  def dim: Int = root.dim
  def canonical: SparseHist = copy(cells = cells.filter(_._2 != default))

  /** The value on a cell k inside one stored cell or off them all (a finest-grid cell, say). */
  def valueAt(k: ArpKey): Rational = cells.collectFirst { case (c, v) if c.contains(k) => v }.getOrElse(default)

  /** c vol(root) + sum over the stored cells of (v - c) vol(cell). */
  def integral: Rational = {
    val vr = ArpCode.volume(root)
    cells.foldLeft(default * vr) { case (acc, (k, v)) => acc + (v - default) * vr * ArpCode.pow2(-k.depth) }
  }

  def +(o: SparseHist): SparseHist = SparseHist.combine(this, o)(_ + _)
  def -(o: SparseHist): SparseHist = SparseHist.combine(this, o)(_ - _)
  def *(o: SparseHist): SparseHist = SparseHist.combine(this, o)(_ * _)
  /** Defined only when every value of the divisor, its default included, is positive (refused otherwise). */
  def /(o: SparseHist): SparseHist = {
    if (!(o.default.signum > 0 && o.cells.values.forall(_.signum > 0)))
      throw new IllegalArgumentException("SparseHist: a divisor with a value <= 0 (its default included)")
    SparseHist.combine(this, o)(_ / _)
  }

  /** The slice at the point xa (one exact coordinate per axis of `axes`, inside the root): a function of the other
    * axes, on the root's projection, with the same default. */
  def slice(axes: Seq[Int], xa: Seq[Dyadic]): SparseHist = {
    require(axes.distinct.length == axes.length && axes.length == xa.length && axes.length < dim && axes.forall(j => j >= 0 && j < dim),
      "SparseHist: slice axes")
    val kept = (0 until dim).filterNot(axes.contains)
    def holds(k: ArpKey): Boolean = axes.indices.forall { i =>
      val j = axes(i)
      Dyadic.floorScaled(Dyadic.sub(xa(i), root.corner(j)), k.level(j) - root.sideExp(j)) == k.index(j)
    }
    require(holds(ArpKey.root(dim)), "SparseHist: a slice point outside the root")
    SparseHist(SparseHist.project(root, kept), default,
      cells.collect { case (k, v) if holds(k) => ArpKey(kept.map(k.code)) -> v }).canonical
  }

  /** The marginal over `axes`: on the root's projection to the other axes, the default c vol_axes(root), and each stored
    * cell adding (v - c) vol_axes(cell) on its projection (a sum on the common refinement of the projections). */
  def marginal(axes: Seq[Int]): SparseHist = {
    require(axes.distinct.length == axes.length && axes.nonEmpty && axes.length < dim && axes.forall(j => j >= 0 && j < dim),
      "SparseHist: marginal axes")
    val kept = (0 until dim).filterNot(axes.contains)
    val pr = SparseHist.project(root, kept)
    def volA(k: ArpKey): Rational = ArpCode.pow2(axes.map(j => root.sideExp(j) - k.level(j)).sum)
    cells.foldLeft(SparseHist(pr, default * volA(ArpKey.root(dim)), Map.empty)) { case (acc, (k, v)) =>
      acc + SparseHist(pr, Rational.Zero, Map(ArpKey(kept.map(k.code)) -> (v - default) * volA(k)))
    }
  }
}

object SparseHist {
  def zero(root: ExactRootBox): SparseHist = SparseHist(root, Rational.Zero, Map.empty)
  def one(root: ExactRootBox): SparseHist = SparseHist(root, Rational.One, Map.empty)

  /** The root's projection to the axes `kept`. */
  def project(root: ExactRootBox, kept: Seq[Int]): ExactRootBox =
    ExactRootBox(kept.map(root.q).toVector, kept.map(root.cornerExp).toVector, kept.map(root.sideExp).toVector)

  /** The common refinement of the two supports, as pieces with both values: every nonempty K cap L (K stored in a, L in
    * b), each a-cell minus the b-cells (b's default there) and each b-cell minus the a-cells (a's default there). Off the
    * pieces both are at their defaults. */
  def pieces(a: SparseHist, b: SparseHist): Vector[(ArpKey, Rational, Rational)] = {
    require(a.root == b.root, "SparseHist: two roots")
    val out = Vector.newBuilder[(ArpKey, Rational, Rational)]
    for ((k, va) <- a.cells) {
      val meets = b.cells.toSeq.flatMap { case (l, vb) => k.meet(l).map(m => (m, vb)) }
      meets.foreach { case (m, vb) => out += ((m, va, vb)) }
      ArpCode.minus(k, meets.map(_._1)).foreach(p => out += ((p, va, b.default)))
    }
    for ((l, vb) <- b.cells)
      ArpCode.minus(l, a.cells.keys.flatMap(k => l.meet(k))).foreach(p => out += ((p, a.default, vb)))
    out.result()
  }

  /** f(a, b) pointwise, canonical: the default f(ca, cb), the pieces whose value differs from it. */
  def combine(a: SparseHist, b: SparseHist)(f: (Rational, Rational) => Rational): SparseHist = {
    val dflt = f(a.default, b.default)
    SparseHist(a.root, dflt, pieces(a, b).map { case (k, x, y) => k -> f(x, y) }.filter(_._2 != dflt).toMap)
  }

  /** The Yatracos set {a > b}: the pieces where it holds, and whether it holds on the background (off every piece), where
    * it holds whole or nowhere. */
  def greater(a: SparseHist, b: SparseHist): (Vector[ArpKey], Boolean, Vector[ArpKey]) = {
    val ps = pieces(a, b)
    (ps.collect { case (k, x, y) if x > y => k }, a.default > b.default, ps.map(_._1))
  }

  /** The points (each a cell inside the root at least as fine as every piece, a finest-grid cell say) in {a > b}: on the
    * pieces where it holds, plus, when it holds on the background, the points in the root minus those on any piece. */
  def countGreater(a: SparseHist, b: SparseHist, points: Seq[ArpKey]): Long = {
    val (in, bg, all) = greater(a, b)
    val onIn = points.count(p => in.exists(_.contains(p))).toLong
    if (!bg) onIn else onIn + (points.length - points.count(p => all.exists(_.contains(p)))).toLong
  }
}
