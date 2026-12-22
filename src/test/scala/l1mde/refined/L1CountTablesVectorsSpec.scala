/*
 * SPDX-License-Identifier: Apache-2.0
 * Copyright 2026 The SparkDensityTree Authors
 *
 * The Scala leg of L1, its count-tables part : every case of
 * vectors/L1/count-tables.json (written by Lean C, ProveDog.RegularPaving.CountTables, through
 * the exe vectorwriter; pinned below by sha256 and case count, vectors/README.md's committed set) reproduced EXACTLY
 * by CountTables at the BigInt instance of LabelOps (heap codes at any depth). Each input names its function in
 * `kind`:
 *   normalize      {pairs}          CountTables.normalize(pairs): {table}
 *   countOf        {codes}          CountTables.countOf(codes): {table}
 *   merge          {a, b}           CountTables.merge(a, b): {table}
 *   coarsen        {depth, table}   CountTables.coarsen(depth, table): {table}
 *   mergeSubtree   {at, table}      CountTables.mergeSubtree(at, table): {table}
 *   truncateTo     {code, depth}    CountTables.truncateTo(depth, code): {code}
 *   mass           {node, table}    CountTables.mass(table, node): {count}
 *   total          {table}          CountTables.total(table): {count}
 *   maxCnt         {table}          CountTables.maxCnt(table): {count}
 *   countAt        {code, table}    CountTables.countAt(table, code): {count}
 * Every function called is library code (CountTables.scala): the spec carries no private copy of a definition. The
 * exact list is output.code, output.count and output.table: an output is compared as a whole value. count-tables.json
 * has no CLOSE field and no refusal case (every CountTables function is total). The reader is L0Vectors.scala's,
 * unchanged (VectorFile.read takes the level as a string; the header check here asks for L1). Heap codes are decimal
 * strings read as BigInt (VecRead.heap); counts are decimal strings read as BigInt (CountTables' counts are Lean's
 * `Nat`, unbounded, unlike merge.json's counts, which are cast into a Long there); the depth is a JSON number, natural
 * (VecRead.small, as L1MergeVectorsSpec's depthOf). No float anywhere. Overlaid at
 * src/test/scala/l1mde/refined/L1CountTablesVectorsSpec.scala with CountTables and LabelOps (src/main/scala/l1mde/
 * refined, beside L0Vectors.scala and L0Exact.scala, as L1MergeVectorsSpec.scala's header overlays MergeWalk and
 * LabelOps), the vector at src/test/resources/l1mde/vectors/L1/count-tables.json; the file missing from the
 * classpath FAILS (never skipped).
 */
package l1mde.refined

import java.nio.charset.StandardCharsets
import java.security.MessageDigest
import org.scalatest.FunSuite

class L1CountTablesVectorsSpec extends FunSuite {
  import JV._

  private val R = VecRead

  /** The committed file (vectors/README.md, L1's row): name, sha256, cases. */
  private val Name = "count-tables"
  private val Sha256 = "c3bbc055e9910ea3f6bd3fd839f7b2cf94e57cdec782e351011cdf2f6836e2a4"
  private val Cases = 108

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
    assert(vf.close.isEmpty, s"$Name.json: count-tables has no CLOSE field")
    assert(vf.exact.toSet == Set("output.code", "output.count", "output.table"), s"$Name.json: exact ${vf.exact}")
    assert(vf.cases.map(_.id).distinct.length == vf.cases.length, s"$Name.json: case ids repeat")
    assert(vf.cases.forall(_.outcome.isRight), s"$Name.json: count-tables has no refusal case")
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

  /** The got output (always a value: no case-tables kind refuses) against the vector's outcome, as a whole value. */
  private def differs(got: JObj, want: Either[RefusalOut, JObj]): Boolean = want match {
    case Right(w) => got != w
    case Left(_) => true
  }

  private def in(c: VecCase, k: String): Either[VecRefusal, JV] = R.field(c.input, s"${c.id}.input", k)
  private def p(c: VecCase, k: String): String = s"${c.id}.input.$k"

  /** A depth: a JSON number, natural, as an Int (CountTables.truncateTo's and .coarsen's k). */
  private def depthOf(v: JV, path: String): Either[VecRefusal, Int] = R.small(v, path, 0, Int.MaxValue)

  /** A count: a decimal string read as BigInt, at least 0 (CountTables' counts are Lean's Nat, unbounded). */
  private def countOf(v: JV, path: String): Either[VecRefusal, BigInt] =
    R.decimal(v, path).flatMap(n => if (n.signum >= 0) Right(n) else Left(VecRefusal.WrongType(path, "a natural number")))

  /** A heap code read as BigInt (VecRead.heap, at least 1). */
  private def codeOf(v: JV, path: String): Either[VecRefusal, BigInt] = R.heap(v, path).map(_.v)

  /** A list of heap codes, in their order. */
  private def codesOf(v: JV, path: String): Either[VecRefusal, List[BigInt]] =
    R.arr(v, path).flatMap(xs => R.traverse(xs.zipWithIndex) { case (x, i) => codeOf(x, s"$path[$i]") }).map(_.toList)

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

  /** A list of (heap code, count) pairs, in their order: a count table's entries, raw, as listed. */
  private def pairsOf(v: JV, path: String): Either[VecRefusal, List[(BigInt, BigInt)]] =
    R.arr(v, path).flatMap(xs => R.traverse(xs.zipWithIndex) { case (x, i) => pairOf(x, s"$path[$i]") }).map(_.toList)

  /** A count table from its entries, as listed: canonical or not (CountTables.scala's class doc). */
  private def tableOf(v: JV, path: String): Either[VecRefusal, CountTable] = pairsOf(v, path).map(CountTable(_))

  /** A list of (heap code, count) pairs as the vectors write it: [[code, count], ...], both decimal strings. */
  private def pairsJ(xs: List[(BigInt, BigInt)]): JArr = JArr(xs.map { case (c, n) => JArr(Vector(dec(c), dec(n))) }.toVector)

  private def tableJ(t: CountTable): JArr = pairsJ(t.entries)

  /** One case's input read at the boundary (a reader's refusal is a Left), then its function from CountTables.scala,
    * which is total: no refusal here, unlike merge.json's walk. */
  private def call(c: VecCase, kind: String): Either[VecRefusal, JObj] = kind match {
    case "normalize" =>
      in(c, "pairs").flatMap(pairsOf(_, p(c, "pairs"))).map(ps => obj("table" -> tableJ(CountTables.normalize(ps))))
    case "countOf" =>
      in(c, "codes").flatMap(codesOf(_, p(c, "codes"))).map(cs => obj("table" -> tableJ(CountTables.countOf(cs))))
    case "merge" =>
      for {
        a <- in(c, "a").flatMap(tableOf(_, p(c, "a")))
        b <- in(c, "b").flatMap(tableOf(_, p(c, "b")))
      } yield obj("table" -> tableJ(CountTables.merge(a, b)))
    case "coarsen" =>
      for {
        k <- in(c, "depth").flatMap(depthOf(_, p(c, "depth")))
        t <- in(c, "table").flatMap(tableOf(_, p(c, "table")))
      } yield obj("table" -> tableJ(CountTables.coarsen(k, t)))
    case "mergeSubtree" =>
      for {
        a <- in(c, "at").flatMap(codeOf(_, p(c, "at")))
        t <- in(c, "table").flatMap(tableOf(_, p(c, "table")))
      } yield obj("table" -> tableJ(CountTables.mergeSubtree(a, t)))
    case "truncateTo" =>
      for {
        v <- in(c, "code").flatMap(codeOf(_, p(c, "code")))
        k <- in(c, "depth").flatMap(depthOf(_, p(c, "depth")))
      } yield obj("code" -> dec(CountTables.truncateTo(k, v)))
    case "mass" =>
      for {
        t <- in(c, "table").flatMap(tableOf(_, p(c, "table")))
        u <- in(c, "node").flatMap(codeOf(_, p(c, "node")))
      } yield obj("count" -> dec(CountTables.mass(t, u)))
    case "total" =>
      in(c, "table").flatMap(tableOf(_, p(c, "table"))).map(t => obj("count" -> dec(CountTables.total(t))))
    case "maxCnt" =>
      in(c, "table").flatMap(tableOf(_, p(c, "table"))).map(t => obj("count" -> dec(CountTables.maxCnt(t))))
    case "countAt" =>
      for {
        t <- in(c, "table").flatMap(tableOf(_, p(c, "table")))
        v <- in(c, "code").flatMap(codeOf(_, p(c, "code")))
      } yield obj("count" -> dec(CountTables.countAt(t, v)))
    case k => Left(VecRefusal.WrongType(p(c, "kind"), s"a count-tables function, not $k"))
  }

  private def run(c: VecCase): Either[VecRefusal, JObj] =
    in(c, "kind").flatMap(R.str(_, p(c, "kind"))).flatMap(k => call(c, k))

  test("count-tables: every case EXACT through CountTables at the BigInt instance of LabelOps "
    + "(normalize, countOf, merge, coarsen, mergeSubtree, truncateTo, mass, total, maxCnt, countAt)") {
    val vf = load()
    val results = vf.cases.map(c => (c, run(c)))
    val unread = results.collect { case (c, Left(r)) => s"${c.id}: input refused by the reader: ${r.render}" }
    assert(unread.isEmpty, s"$Name: ${unread.length} inputs unread; first: ${unread.take(5).mkString("; ")}")
    val outcomes = results.collect { case (c, Right(got)) => (c, got) }
    val differ = outcomes.collect {
      case (c, got) if differs(got, c.outcome) => s"${c.id}: got ${CanonicalJson.render(got)}; want ${show(c.outcome)}"
    }
    assert(differ.isEmpty, s"$Name: ${differ.length} of ${vf.cases.length} cases differ; first: ${differ.take(5).mkString(" | ")}")
    // Counted from count-tables.json itself (by its input.kind, edge + off + seed tags together): normalize 11,
    // countOf 11, merge 11, coarsen 12, mergeSubtree 11, truncateTo 11, mass 12, total 9, maxCnt 9, countAt 11 (108).
    val perKind = vf.cases.flatMap(c => c.input.field("kind").collect { case JStr(k) => k }).groupBy(identity)
      .map { case (k, v) => (k, v.length) }
    assert(
      perKind == Map(
        "normalize" -> 11,
        "countOf" -> 11,
        "merge" -> 11,
        "coarsen" -> 12,
        "mergeSubtree" -> 11,
        "truncateTo" -> 11,
        "mass" -> 12,
        "total" -> 9,
        "maxCnt" -> 9,
        "countAt" -> 11
      ),
      s"$Name: cases per function $perKind"
    )
  }

  test("count-tables: a seeded property test over raw pair lists with repeats and zeros "
    + "(normalize canonical and idempotent; merge commutative, associative and additive on total; "
    + "coarsen and mergeSubtree preserve total; mass t 1 = total t; total(countOf ls) = ls.length)") {
    val seed = 1211L
    val rng = new scala.util.Random(seed)
    val maxDepth = 8
    val trials = 300

    /** A heap code of a uniform depth at most maxDepth, uniform among that depth's codes (as the Lean's drawCodeAt,
      * ProveDog.Vectors.L1VectorSpec). */
    def randomCode(): BigInt = {
      val d = rng.nextInt(maxDepth + 1)
      val span = 1 << d
      BigInt(span) + rng.nextInt(span)
    }

    /** A count in [0, 4]: zeros included, as the off-setting and seeded cases of count-tables.json carry. */
    def randomCount(): BigInt = BigInt(rng.nextInt(5))

    def randomPairs(n: Int): List[(BigInt, BigInt)] = List.fill(n)((randomCode(), randomCount()))

    for (trial <- 0 until trials) {
      val pairs = randomPairs(rng.nextInt(12))
      val norm = CountTables.normalize(pairs)
      assert(norm.canonical, s"seed=$seed trial=$trial pairs=$pairs: normalize not canonical: ${norm.entries}")
      assert(
        CountTables.normalize(norm.entries) == norm,
        s"seed=$seed trial=$trial pairs=$pairs: normalize not idempotent: ${norm.entries}"
      )

      val pairsA = randomPairs(rng.nextInt(10))
      val pairsB = randomPairs(rng.nextInt(10))
      val pairsC = randomPairs(rng.nextInt(10))
      val a = CountTable(pairsA)
      val b = CountTable(pairsB)
      val c = CountTable(pairsC)
      assert(
        CountTables.merge(a, b) == CountTables.merge(b, a),
        s"seed=$seed trial=$trial a=$pairsA b=$pairsB: merge not commutative"
      )
      assert(
        CountTables.merge(CountTables.merge(a, b), c) == CountTables.merge(a, CountTables.merge(b, c)),
        s"seed=$seed trial=$trial a=$pairsA b=$pairsB c=$pairsC: merge not associative"
      )
      assert(
        CountTables.total(CountTables.merge(a, b)) == CountTables.total(a) + CountTables.total(b),
        s"seed=$seed trial=$trial a=$pairsA b=$pairsB: total(merge a b) != total a + total b"
      )

      val raw = CountTable(pairs)
      val k = rng.nextInt(maxDepth + 1)
      assert(
        CountTables.total(CountTables.coarsen(k, raw)) == CountTables.total(raw),
        s"seed=$seed trial=$trial k=$k pairs=$pairs: coarsen changed total"
      )

      val at = randomCode()
      assert(
        CountTables.total(CountTables.mergeSubtree(at, raw)) == CountTables.total(raw),
        s"seed=$seed trial=$trial at=$at pairs=$pairs: mergeSubtree changed total"
      )

      assert(
        CountTables.mass(raw, BigInt(1)) == CountTables.total(raw),
        s"seed=$seed trial=$trial pairs=$pairs: mass raw 1 != total raw"
      )

      val codes = List.fill(rng.nextInt(12))(randomCode())
      assert(
        CountTables.total(CountTables.countOf(codes)) == BigInt(codes.length),
        s"seed=$seed trial=$trial codes=$codes: total(countOf codes) != codes.length"
      )
    }
  }

  test("count-tables: a long input grows no call stack (countOf on 200000 codes of 16 cells; C12)") {
    // The depth-4 codes 16..31, each 12500 times: sumByKey's fold runs 200000 steps, insertAdd at most 16 each.
    val codes = List.tabulate(200000)(i => BigInt(16 + i % 16))
    val t = CountTables.countOf(codes)
    assert(t.canonical && t.entries.length == 16, s"countOf: ${t.entries.length} entries")
    assert(t.entries.forall(_._2 == BigInt(12500)) && CountTables.total(t) == BigInt(200000), "countOf: the counts")
    assert(CountTables.mass(t, BigInt(1)) == BigInt(200000), "mass at the root")
  }
}
