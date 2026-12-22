/*
 * SPDX-License-Identifier: Apache-2.0
 * Copyright 2026 The SparkDensityTree Authors
 *
 * The Scala leg of L1, its pavings part : every case of
 * vectors/L1/pavings.json (written by Lean C, ProveDog.RegularPaving.Pavings, through the exe
 * vectorwriter; pinned below by sha256 and case count, vectors/README.md's committed set) reproduced EXACTLY by
 * Pavings at the BigInt instance of LabelOps (heap codes at any depth). Each input names its function in `kind`:
 *   lrKey              {code}                 Pavings.lrKey(code), reduced by L0.rationalToDyadic: {key}
 *   sortLR             {codes}                Pavings.sortLR(codes): {sorted}
 *   sortAntichain      {codes}                Pavings.sortAntichain(codes): {cells} or refusal NestedPair
 *   mkPaving           {nodes}                Pavings.mkPaving(nodes): {splits} or refusal NotClosed
 *   pavingLeaves       {splits}               Pavings.pavingLeaves(Pavings.Paving(splits)): {leaves}
 *   pavingUnion        {p, q}                 Pavings.pavingUnion(Pavings.Paving(p), Pavings.Paving(q)): {splits}
 *   rpUnion            {a, b}                 Pavings.rpUnion(a, b): {union}
 *   mrpOperate         {base, m1, m2}         Pavings.mrpOperate[BigInt, BigInt]((x, y) => x + y, base, m1, m2): {values}
 *   minimalCompletion  {cells}                Pavings.minimalCompletion(Pavings.Antichain(cells)): {cells}
 *   refines            {finer, coarser}       Pavings.refines(finer, coarser): {refines}
 *   subtreeAt          {cells, node}          Pavings.subtreeAt(cells, node): {lo, up}
 * Every function called is library code (Pavings.scala, CountTables.scala, L0Exact.scala, LabelOps.scala): the spec
 * carries no private copy of a definition. The exact list is output.cells, output.key, output.leaves, output.lo,
 * output.refines, output.sorted, output.splits, output.union, output.up, output.values and refusal.kind: an output is
 * compared as a whole value, a refusal by its kind (the exact list) and, separately, by its rendering against the
 * vector's `detail` (as L0VectorsSpec's checkOutcomes does). pavings.json has no CLOSE field. The reader is
 * L0Vectors.scala's, unchanged (VectorFile.read takes the level as a string; the header check here asks for L1). Heap
 * codes are decimal strings read as BigInt (VecRead.heap); counts (mrpOperate's base, m1, m2) are decimal strings read
 * as BigInt, at least 0 (no stated bound: Nat, as CountTables.scala's own counts, C8); `lo` and `up` are decimal
 * integers, not heap codes (plain indices). No float anywhere. Overlaid at
 * src/test/scala/l1mde/refined/L1PavingsVectorsSpec.scala with Pavings, CountTables, L0Exact and LabelOps, the vector
 * at src/test/resources/l1mde/vectors/L1/pavings.json; the file missing from the classpath FAILS (never skipped).
 */
package l1mde.refined

import java.nio.charset.StandardCharsets
import java.security.MessageDigest
import org.scalatest.FunSuite

class L1PavingsVectorsSpec extends FunSuite {
  import JV._

  private val R = VecRead

  /** The committed file (vectors/README.md, L1's row): name, sha256, cases. */
  private val Name = "pavings"
  private val Sha256 = "454e0909b6b69555a121172e162e1ba518d112697144923f4229c6eb0999918e"
  private val Cases = 152

  private def bytesOf(name: String): Array[Byte] = {
    val res = s"/l1mde/vectors/L1/$name.json"
    Option(getClass.getResourceAsStream(res)) match {
      case Some(in) => try in.readAllBytes() finally in.close()
      case None =>
        fail(s"$res is not on the test classpath: expected at src/test/resources$res")
    }
  }

  private def sha256(b: Array[Byte]): String = MessageDigest.getInstance("SHA-256").digest(b).map(x => f"$x%02x").mkString

  private def load(): VectorFile = {
    val b = bytesOf(Name)
    assert(sha256(b) == Sha256, s"$Name.json: sha256 ${sha256(b)}, pinned $Sha256")
    assert(b.forall(x => x >= 0), s"$Name.json: a byte outside ASCII")
    val vf = VectorFile.read(new String(b, StandardCharsets.US_ASCII)) match {
      case Right(v) => v
      case Left(r) => fail(s"$Name.json: ${r.render}")
    }
    assert(vf.format == "l1mde-vectors/1" && vf.level == "L1" && vf.name == Name, s"$Name.json: its header")
    assert(vf.cases.length == Cases, s"$Name.json: ${vf.cases.length} cases, pinned $Cases")
    assert(vf.close.isEmpty, s"$Name.json: pavings has no CLOSE field")
    assert(
      vf.exact.toSet == Set(
        "output.cells",
        "output.key",
        "output.leaves",
        "output.lo",
        "output.refines",
        "output.sorted",
        "output.splits",
        "output.union",
        "output.up",
        "output.values",
        "refusal.kind"
      ),
      s"$Name.json: exact ${vf.exact}"
    )
    assert(vf.cases.map(_.id).distinct.length == vf.cases.length, s"$Name.json: case ids repeat")
    val exactOut = vf.exact.filter(_.startsWith("output.")).map(_.stripPrefix("output.")).toSet
    vf.cases.foreach { c =>
      c.outcome.foreach(o => assert(o.keys.toSet.subsetOf(exactOut), s"$Name.json ${c.id}: an output field outside exact"))
    }
    vf
  }

  private def show(o: Either[RefusalOut, JObj]): String = o match {
    case Right(j) => CanonicalJson.render(j)
    case Left(RefusalOut(k, d)) => s"refusal $k: $d"
  }

  /** An output against the vector's as a whole value; a refusal by its kind alone (the exact list; its rendering is
    * checked separately below, as L0VectorsSpec's checkOutcomes does). */
  private def differs(got: Either[RefusalOut, JObj], want: Either[RefusalOut, JObj]): Boolean = (got, want) match {
    case (Right(o), Right(w)) => o != w
    case (Left(r), Left(w)) => r.kind != w.kind
    case (Right(_), Left(_)) => true
    case (Left(_), Right(_)) => true
  }

  private def in(c: VecCase, k: String): Either[VecRefusal, JV] = R.field(c.input, s"${c.id}.input", k)
  private def p(c: VecCase, k: String): String = s"${c.id}.input.$k"

  /** A heap code read as BigInt (VecRead.heap, at least 1). */
  private def codeOf(v: JV, path: String): Either[VecRefusal, BigInt] = R.heap(v, path).map(_.v)

  /** A list of heap codes, in their order. */
  private def codesOf(v: JV, path: String): Either[VecRefusal, List[BigInt]] =
    R.arr(v, path).flatMap(xs => R.traverse(xs.zipWithIndex) { case (x, i) => codeOf(x, s"$path[$i]") }).map(_.toList)

  /** A count: a decimal string read as BigInt, at least 0 (mrpOperate's Nat, unbounded, as CountTables.scala's own
    * counts). */
  private def countOf(v: JV, path: String): Either[VecRefusal, BigInt] =
    R.decimal(v, path).flatMap(n => if (n.signum >= 0) Right(n) else Left(VecRefusal.WrongType(path, "a natural number")))

  /** A (heap code, count) pair [code, count]. */
  private def pairOf(v: JV, path: String): Either[VecRefusal, (BigInt, BigInt)] =
    R.arr(v, path).flatMap {
      case Vector(cv, nv) =>
        for {
          code <- codeOf(cv, s"$path[0]")
          n <- countOf(nv, s"$path[1]")
        } yield (code, n)
      case _ => Left(VecRefusal.WrongType(path, "a pair [code, count]"))
    }

  /** A list of (heap code, count) pairs, in their order: an MRP's support, raw, as listed. */
  private def pairsOf(v: JV, path: String): Either[VecRefusal, List[(BigInt, BigInt)]] =
    R.arr(v, path).flatMap(xs => R.traverse(xs.zipWithIndex) { case (x, i) => pairOf(x, s"$path[$i]") }).map(_.toList)

  /** A list of heap codes as the vectors write it: [code, ...], decimal strings. */
  private def codesJ(cs: List[BigInt]): JArr = JArr(cs.map(dec).toVector)

  /** A list of (heap code, count) pairs as the vectors write it: [[code, count], ...], both decimal strings. */
  private def pairsJ(xs: List[(BigInt, BigInt)]): JArr = JArr(xs.map { case (c, n) => JArr(Vector(dec(c), dec(n))) }.toVector)

  /** One case's input read at the boundary (a reader's refusal is a Left), then its function from Pavings.scala, the
    * refusal a value (PavingRefusal) where the function can refuse. */
  private def call(c: VecCase, kind: String): Either[VecRefusal, Either[PavingRefusal, JObj]] = kind match {
    case "lrKey" =>
      in(c, "code").flatMap(codeOf(_, p(c, "code"))).map { code =>
        val (num, den) = Pavings.lrKey(code)
        Right(obj("key" -> L0.rationalToDyadic(num, den).fold[JV](JNull)(d => dyadic(d))))
      }
    case "sortLR" =>
      in(c, "codes").flatMap(codesOf(_, p(c, "codes"))).map(cs => Right(obj("sorted" -> codesJ(Pavings.sortLR(cs)))))
    case "sortAntichain" =>
      in(c, "codes").flatMap(codesOf(_, p(c, "codes")))
        .map(cs => Pavings.sortAntichain(cs).map(a => obj("cells" -> codesJ(a.cells))))
    case "mkPaving" =>
      in(c, "nodes").flatMap(codesOf(_, p(c, "nodes")))
        .map(ns => Pavings.mkPaving(ns).map(pv => obj("splits" -> codesJ(pv.splits))))
    case "pavingLeaves" =>
      in(c, "splits").flatMap(codesOf(_, p(c, "splits")))
        .map(sp => Right(obj("leaves" -> codesJ(Pavings.pavingLeaves(Pavings.Paving(sp))))))
    case "pavingUnion" =>
      for {
        ps <- in(c, "p").flatMap(codesOf(_, p(c, "p")))
        qs <- in(c, "q").flatMap(codesOf(_, p(c, "q")))
      } yield Right(obj("splits" -> codesJ(Pavings.pavingUnion(Pavings.Paving(ps), Pavings.Paving(qs)).splits)))
    case "rpUnion" =>
      for {
        a <- in(c, "a").flatMap(codesOf(_, p(c, "a")))
        b <- in(c, "b").flatMap(codesOf(_, p(c, "b")))
      } yield Right(obj("union" -> codesJ(Pavings.rpUnion(a, b))))
    case "mrpOperate" =>
      for {
        base <- in(c, "base").flatMap(countOf(_, p(c, "base")))
        m1 <- in(c, "m1").flatMap(pairsOf(_, p(c, "m1")))
        m2 <- in(c, "m2").flatMap(pairsOf(_, p(c, "m2")))
      } yield Right(obj("values" -> pairsJ(Pavings.mrpOperate[BigInt, BigInt]((x, y) => x + y, base, m1, m2))))
    case "minimalCompletion" =>
      in(c, "cells").flatMap(codesOf(_, p(c, "cells")))
        .map(cs => Right(obj("cells" -> codesJ(Pavings.minimalCompletion(Pavings.Antichain(cs)).cells))))
    case "refines" =>
      for {
        finer <- in(c, "finer").flatMap(codesOf(_, p(c, "finer")))
        coarser <- in(c, "coarser").flatMap(codesOf(_, p(c, "coarser")))
      } yield Right(obj("refines" -> JBool(Pavings.refines(finer, coarser))))
    case "subtreeAt" =>
      for {
        cells <- in(c, "cells").flatMap(codesOf(_, p(c, "cells")))
        node <- in(c, "node").flatMap(codeOf(_, p(c, "node")))
      } yield {
        val (lo, up) = Pavings.subtreeAt(cells, node)
        Right(obj("lo" -> dec(BigInt(lo)), "up" -> dec(BigInt(up))))
      }
    case k => Left(VecRefusal.WrongType(p(c, "kind"), s"a pavings function, not $k"))
  }

  private def run(c: VecCase): Either[VecRefusal, Either[PavingRefusal, JObj]] =
    in(c, "kind").flatMap(R.str(_, p(c, "kind"))).flatMap(k => call(c, k))

  test(
    "pavings: every case EXACT through Pavings at the BigInt instance of LabelOps "
      + "(lrKey, sortLR, sortAntichain, mkPaving, pavingLeaves, pavingUnion, rpUnion, mrpOperate, minimalCompletion, "
      + "refines, subtreeAt); refusals by kind and rendering"
  ) {
    val vf = load()
    val results = vf.cases.map(c => (c, run(c)))
    val unread = results.collect { case (c, Left(r)) => s"${c.id}: input refused by the reader: ${r.render}" }
    assert(unread.isEmpty, s"$Name: ${unread.length} inputs unread; first: ${unread.take(5).mkString("; ")}")
    val outcomes = results.collect { case (c, Right(got)) => (c, got.left.map(r => RefusalOut(r.kind, r.render))) }
    val differ = outcomes.collect {
      case (c, got) if differs(got, c.outcome) => s"${c.id}: got ${show(got)}; want ${show(c.outcome)}"
    }
    assert(differ.isEmpty, s"$Name: ${differ.length} of ${vf.cases.length} cases differ; first: ${differ.take(5).mkString(" | ")}")
    val renders = outcomes.collect {
      case (c, Left(r)) if c.outcome.left.exists(_.detail != r.detail) => s"${c.id}: '${r.detail}'"
    }
    assert(renders.isEmpty, s"$Name: ${renders.length} refusal renderings differ; first: ${renders.take(3).mkString("; ")}")
    // Counted from pavings.json itself (by its input.kind, edge + off + seed tags together): lrKey 13, sortLR 14,
    // sortAntichain 16, mkPaving 14, pavingLeaves 13, pavingUnion 11, rpUnion 14, mrpOperate 13, minimalCompletion 13,
    // refines 14, subtreeAt 17 (152).
    val perKind = vf.cases.flatMap(c => c.input.field("kind").collect { case JStr(k) => k }).groupBy(identity)
      .map { case (k, v) => (k, v.length) }
    assert(
      perKind == Map(
        "lrKey" -> 13,
        "sortLR" -> 14,
        "sortAntichain" -> 16,
        "mkPaving" -> 14,
        "pavingLeaves" -> 13,
        "pavingUnion" -> 11,
        "rpUnion" -> 14,
        "mrpOperate" -> 13,
        "minimalCompletion" -> 13,
        "refines" -> 14,
        "subtreeAt" -> 17
      ),
      s"$Name: cases per function $perKind"
    )
  }

  test("pavings: PavingRefusal's kinds are exactly the vector's refusal kinds") {
    val vf = load()
    val inVector = vf.cases.flatMap(_.outcome.left.toOption).map(_.kind).toSet
    val ours = Vector[PavingRefusal](PavingRefusal.NestedPair(BigInt(1), BigInt(1)), PavingRefusal.NotClosed).map(_.kind)
    assert(ours.distinct.length == ours.length && ours.toSet == inVector, s"PavingRefusal ${ours.mkString(",")}; the vector $inVector")
  }

  /** A genuine covering antichain of random codes, in left-right order: the strict ancestors of n random codes
    * (always closed under taking parents, Lem-Internal (v)), the paving they build (always accepted by mkPaving),
    * and that paving's leaves (always accepted, unchanged, by sortAntichain -- the property the next test checks). */
  private def randomLeaves(rng: scala.util.Random, maxDepth: Int, n: Int): List[BigInt] = {
    def randomCode(): BigInt = {
      val d = rng.nextInt(maxDepth + 1)
      val span = 1 << d
      BigInt(span) + rng.nextInt(span)
    }
    val codes = List.fill(n)(randomCode())
    val ns = Pavings.internalOf(codes)
    Pavings.mkPaving(ns) match {
      case Right(pv) => Pavings.pavingLeaves(pv)
      case Left(r) => fail(s"internalOf is not closed under taking parents (never expected): ${r.render}")
    }
  }

  test(
    "pavings: a seeded property test (fixed seed, seed and input in each failure message): "
      + "pavingLeaves of mkPaving's result is a covering antichain in left-right order (sortAntichain accepts it, "
      + "unchanged); pavingUnion commutative, associative and idempotent; refines(x, x); subtreeAt agrees with a "
      + "brute-force index scan on sorted antichains"
  ) {
    val seed = 20261211L
    val rng = new scala.util.Random(seed)
    val maxDepth = 6
    val trials = 300

    for (trial <- 0 until trials) {
      val leaves = randomLeaves(rng, maxDepth, rng.nextInt(10) + 1)
      Pavings.sortAntichain(leaves) match {
        case Right(a) =>
          assert(a.cells == leaves, s"seed=$seed trial=$trial leaves=$leaves: sortAntichain changed a covering antichain")
        case Left(r) => fail(s"seed=$seed trial=$trial leaves=$leaves: pavingLeaves not accepted as an antichain: ${r.render}")
      }

      def randomCode(): BigInt = {
        val d = rng.nextInt(maxDepth + 1)
        val span = 1 << d
        BigInt(span) + rng.nextInt(span)
      }
      val codesA = List.fill(rng.nextInt(8) + 1)(randomCode())
      val codesB = List.fill(rng.nextInt(8) + 1)(randomCode())
      val codesC = List.fill(rng.nextInt(8) + 1)(randomCode())
      val pa = Pavings.pavingOf(codesA)
      val pb = Pavings.pavingOf(codesB)
      val pc = Pavings.pavingOf(codesC)
      assert(
        Pavings.pavingUnion(pa, pb) == Pavings.pavingUnion(pb, pa),
        s"seed=$seed trial=$trial a=$codesA b=$codesB: pavingUnion not commutative"
      )
      assert(
        Pavings.pavingUnion(Pavings.pavingUnion(pa, pb), pc) == Pavings.pavingUnion(pa, Pavings.pavingUnion(pb, pc)),
        s"seed=$seed trial=$trial a=$codesA b=$codesB c=$codesC: pavingUnion not associative"
      )
      assert(Pavings.pavingUnion(pa, pa) == pa, s"seed=$seed trial=$trial a=$codesA: pavingUnion not idempotent")

      val x = List.fill(rng.nextInt(8))(randomCode())
      assert(Pavings.refines(x, x), s"seed=$seed trial=$trial x=$x: refines(x, x) failed")

      val probe = randomCode()
      val (lo, up) = Pavings.subtreeAt(leaves, probe)
      val idx = leaves.zipWithIndex.collect { case (cell, i) if Pavings.isAncestorOrSelf(probe, cell) => i }
      val want = if (idx.isEmpty) (0, 0) else (idx.min, idx.max + 1)
      assert(
        (lo, up) == want,
        s"seed=$seed trial=$trial leaves=$leaves probe=$probe: subtreeAt ($lo, $up) vs brute force $want"
      )
    }
  }

  test("pavings: a long input grows no call stack (codeSet and sortLR on 100000 codes; C12)") {
    // 64 distinct depth-6 codes (64..127), each repeated ~1562 times: codeSet's foldRight runs 100000 steps,
    // codeSetInsert at most 64 each; sortLR sorts the same 100000-element list by lrKey.
    val codes = List.tabulate(100000)(i => BigInt(64 + i % 64))
    val s = Pavings.codeSet(codes)
    assert(s.length == 64 && s == s.sorted, s"codeSet: ${s.length} distinct codes, sorted $s")

    val sorted = Pavings.sortLR(codes)
    assert(sorted.length == 100000, s"sortLR: ${sorted.length} codes, length not preserved")
    def leAtMost(a: BigInt, b: BigInt): Boolean = {
      val (na, da) = Pavings.lrKey(a)
      val (nb, db) = Pavings.lrKey(b)
      na * db <= nb * da
    }
    assert(sorted.sliding(2).forall { case Seq(x, y) => leAtMost(x, y) }, "sortLR: not sorted by lrKey")
  }
}
