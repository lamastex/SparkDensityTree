/*
 * SPDX-License-Identifier: Apache-2.0
 * Copyright 2026 The SparkDensityTree Authors
 *
 * The Scala leg of L1, its thresholds part : every case of
 * vectors/L1/thresholds.json (written by Lean C, ProveDog.RegularPaving.Thresholds, through
 * the exe vectorwriter; pinned below by sha256 and case count, vectors/README.md's committed set) reproduced
 * EXACTLY by Thresholds at the BigInt instance of LabelOps (heap codes at any depth) and BigInt counts. Each input
 * names its function in `kind`:
 *   nodeCounts          {depth, table}        Thresholds.nodeCounts(depth, table): {table}
 *   thresholdInternal   {cap, depth, table}   Thresholds.thresholdInternal(depth, cap, table): {internal}
 *   condG               {cap, table}          Thresholds.condG(cap, table): {condG}
 *   thresholdPaving     {cap, depth, table}   Thresholds.thresholdPaving(depth, cap, table).splits: {splits}
 *   sStar               {cap, depth, table}   Thresholds.sStar(depth, cap, table): {leaves}
 * Every function called is library code (Thresholds.scala, CountTables.scala, Pavings.scala): the spec carries no
 * private copy of a definition. The exact list is output.condG, output.internal, output.leaves, output.splits and
 * output.table: an output is compared as a whole value. thresholds.json has no CLOSE field and no refusal case
 * (every Thresholds function is total). The reader is L0Vectors.scala's, unchanged (VectorFile.read takes the level
 * as a string; the header check here asks for L1). Heap codes and a table's counts are decimal strings read as
 * BigInt (VecRead.heap, VecRead.decimal); `depth` and `cap` are JSON numbers (thInEnc's `numJ`, not decimal strings,
 * unlike a table's counts), `depth` read as an Int (a level count) and `cap` read as an Int then widened to BigInt
 * (it decides against a count, also BigInt: C6, C8). No float anywhere. Overlaid at
 * src/test/scala/l1mde/refined/L1ThresholdsVectorsSpec.scala with Thresholds, CountTables, Pavings and LabelOps
 * (src/main/scala/l1mde/refined, beside L0Vectors.scala), the vector at
 * src/test/resources/l1mde/vectors/L1/thresholds.json; the file missing from the classpath FAILS (never skipped).
 */
package l1mde.refined

import java.nio.charset.StandardCharsets
import java.security.MessageDigest
import org.scalatest.FunSuite

class L1ThresholdsVectorsSpec extends FunSuite {
  import JV._

  private val R = VecRead

  /** The committed file (vectors/README.md, L1's row): name, sha256, cases. */
  private val Name = "thresholds"
  private val Sha256 = "f38cf21330637a0d3e5030735dd904b9c0a012e990330acbeb24fd3caf90078d"
  private val Cases = 92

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
    assert(vf.close.isEmpty, s"$Name.json: thresholds has no CLOSE field")
    assert(
      vf.exact.toSet == Set("output.condG", "output.internal", "output.leaves", "output.splits", "output.table"),
      s"$Name.json: exact ${vf.exact}"
    )
    assert(vf.cases.map(_.id).distinct.length == vf.cases.length, s"$Name.json: case ids repeat")
    assert(vf.cases.forall(_.outcome.isRight), s"$Name.json: thresholds has no refusal case")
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

  /** The got output (always a value: no thresholds kind refuses) against the vector's outcome, as a whole value. */
  private def differs(got: JObj, want: Either[RefusalOut, JObj]): Boolean = want match {
    case Right(w) => got != w
    case Left(_) => true
  }

  private def in(c: VecCase, k: String): Either[VecRefusal, JV] = R.field(c.input, s"${c.id}.input", k)
  private def p(c: VecCase, k: String): String = s"${c.id}.input.$k"

  /** A depth: a JSON number, natural, as an Int (Thresholds' `dD`, a level count). */
  private def depthOf(v: JV, path: String): Either[VecRefusal, Int] = R.small(v, path, 0, Int.MaxValue)

  /** A count limit: a JSON number, natural (thInEnc's `numJ`, not a decimal string, unlike a table's own counts),
    * widened to BigInt -- `cap` decides against a count (also BigInt), so it is BigInt in every call (C6, C8). */
  private def capOf(v: JV, path: String): Either[VecRefusal, BigInt] = R.small(v, path, 0, Int.MaxValue).map(BigInt(_))

  /** A count: a decimal string read as BigInt, at least 0 (CountTables' counts are Lean's Nat, unbounded). */
  private def countOf(v: JV, path: String): Either[VecRefusal, BigInt] =
    R.decimal(v, path).flatMap(n => if (n.signum >= 0) Right(n) else Left(VecRefusal.WrongType(path, "a natural number")))

  /** A heap code read as BigInt (VecRead.heap, at least 1). */
  private def codeOf(v: JV, path: String): Either[VecRefusal, BigInt] = R.heap(v, path).map(_.v)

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

  /** A count table from its entries, as listed: canonical or not (CountTables.scala's class doc; thresholds.json's
    * edge cases feed raw, non-normalized tables on purpose). */
  private def tableOf(v: JV, path: String): Either[VecRefusal, CountTable] = pairsOf(v, path).map(CountTable(_))

  /** A list of heap codes as the vectors write it: [code, ...], decimal strings. */
  private def codesJ(cs: List[BigInt]): JArr = JArr(cs.map(dec).toVector)

  /** A list of (heap code, count) pairs as the vectors write it: [[code, count], ...], both decimal strings. */
  private def pairsJ(xs: List[(BigInt, BigInt)]): JArr = JArr(xs.map { case (c, n) => JArr(Vector(dec(c), dec(n))) }.toVector)

  private def tableJ(t: CountTable): JArr = pairsJ(t.entries)

  /** One case's input read at the boundary (a reader's refusal is a Left), then its function from Thresholds.scala,
    * which is total: no refusal here, as thresholds.json has none. */
  private def call(c: VecCase, kind: String): Either[VecRefusal, JObj] = kind match {
    case "nodeCounts" =>
      for {
        dD <- in(c, "depth").flatMap(depthOf(_, p(c, "depth")))
        t <- in(c, "table").flatMap(tableOf(_, p(c, "table")))
      } yield obj("table" -> tableJ(Thresholds.nodeCounts(dD, t)))
    case "thresholdInternal" =>
      for {
        cap <- in(c, "cap").flatMap(capOf(_, p(c, "cap")))
        dD <- in(c, "depth").flatMap(depthOf(_, p(c, "depth")))
        cs <- in(c, "table").flatMap(tableOf(_, p(c, "table")))
      } yield obj("internal" -> codesJ(Thresholds.thresholdInternal(dD, cap, cs)))
    case "condG" =>
      for {
        cap <- in(c, "cap").flatMap(capOf(_, p(c, "cap")))
        t <- in(c, "table").flatMap(tableOf(_, p(c, "table")))
      } yield obj("condG" -> JBool(Thresholds.condG(cap, t)))
    case "thresholdPaving" =>
      for {
        cap <- in(c, "cap").flatMap(capOf(_, p(c, "cap")))
        dD <- in(c, "depth").flatMap(depthOf(_, p(c, "depth")))
        t <- in(c, "table").flatMap(tableOf(_, p(c, "table")))
      } yield obj("splits" -> codesJ(Thresholds.thresholdPaving(dD, cap, t).splits))
    case "sStar" =>
      for {
        cap <- in(c, "cap").flatMap(capOf(_, p(c, "cap")))
        dD <- in(c, "depth").flatMap(depthOf(_, p(c, "depth")))
        t <- in(c, "table").flatMap(tableOf(_, p(c, "table")))
      } yield obj("leaves" -> codesJ(Thresholds.sStar(dD, cap, t)))
    case k => Left(VecRefusal.WrongType(p(c, "kind"), s"a thresholds function, not $k"))
  }

  private def run(c: VecCase): Either[VecRefusal, JObj] =
    in(c, "kind").flatMap(R.str(_, p(c, "kind"))).flatMap(k => call(c, k))

  test(
    "thresholds: every case EXACT through Thresholds at the BigInt instance of LabelOps / CountTables / Pavings "
      + "(nodeCounts, thresholdInternal, condG, thresholdPaving, sStar)"
  ) {
    val vf = load()
    val results = vf.cases.map(c => (c, run(c)))
    val unread = results.collect { case (c, Left(r)) => s"${c.id}: input refused by the reader: ${r.render}" }
    assert(unread.isEmpty, s"$Name: ${unread.length} inputs unread; first: ${unread.take(5).mkString("; ")}")
    val outcomes = results.collect { case (c, Right(got)) => (c, got) }
    val differ = outcomes.collect {
      case (c, got) if differs(got, c.outcome) => s"${c.id}: got ${CanonicalJson.render(got)}; want ${show(c.outcome)}"
    }
    assert(differ.isEmpty, s"$Name: ${differ.length} of ${vf.cases.length} cases differ; first: ${differ.take(5).mkString(" | ")}")
    // Counted from thresholds.json itself (by its input.kind, edge + off + seed tags together): nodeCounts 21,
    // thresholdInternal 17, condG 18, thresholdPaving 17, sStar 19 (92).
    val perKind = vf.cases.flatMap(c => c.input.field("kind").collect { case JStr(k) => k }).groupBy(identity)
      .map { case (k, v) => (k, v.length) }
    assert(
      perKind == Map(
        "nodeCounts" -> 21,
        "thresholdInternal" -> 17,
        "condG" -> 18,
        "thresholdPaving" -> 17,
        "sStar" -> 19
      ),
      s"$Name: cases per function $perKind"
    )
  }

  /** A sample's depth-`d` labels, repeats kept (the setting thresholds.json's cases need, the Defs' setting
    * paragraph): `n` codes, each drawn uniformly among the depth-`d` codes. */
  private def randomCode(rng: scala.util.Random, d: Int): BigInt = {
    val span = 1 << d
    BigInt(span) + rng.nextInt(span)
  }

  test(
    "thresholds: a seeded property test (fixed seed, seed and input in each failure message): "
      + "condG cap t = (maxCnt t <= cap); every leaf of thresholdPaving/sStar has count (under nodeCounts) <= cap "
      + "or is at depth dD (Dfn-Threshold's complement -- not internal means count <= cap or depth >= dD); "
      + "thresholdPaving is a canonical paving and its leaves (sStar) are a genuine covering antichain that "
      + "sortAntichain keeps unchanged"
  ) {
    val seed = 1211L
    val rng = new scala.util.Random(seed)
    val maxDepth = 6
    val trials = 300

    for (trial <- 0 until trials) {
      val d = rng.nextInt(maxDepth + 1)
      val n = rng.nextInt(24) + 1
      val codes = List.fill(n)(randomCode(rng, d))
      val t = CountTables.countOf(codes)
      val cap = BigInt(rng.nextInt(6))

      assert(
        Thresholds.condG(cap, t) == (CountTables.maxCnt(t) <= cap),
        s"seed=$seed trial=$trial cap=$cap t=${t.entries}: condG != (maxCnt <= cap)"
      )

      val nc = Thresholds.nodeCounts(d, t)
      val paving = Thresholds.thresholdPaving(d, cap, t)
      val leaves = Thresholds.sStar(d, cap, t)

      leaves.foreach { u =>
        val massU = CountTables.countAt(nc, u)
        assert(
          massU <= cap || LabelOps.bigInt.depth(u) >= d,
          s"seed=$seed trial=$trial d=$d cap=$cap t=${t.entries}: leaf $u has count $massU > cap and depth < $d"
        )
      }

      assert(paving.canonical, s"seed=$seed trial=$trial d=$d cap=$cap t=${t.entries}: thresholdPaving not canonical")
      // sStar lists the leaves in ascending code, sortAntichain in the preorder: the same cells, compared as a set.
      Pavings.sortAntichain(leaves) match {
        case Right(a) =>
          assert(
            Pavings.codeSet(a.cells) == leaves,
            s"seed=$seed trial=$trial d=$d cap=$cap leaves=$leaves: sortAntichain changed sStar's leaves"
          )
        case Left(r) =>
          fail(s"seed=$seed trial=$trial d=$d cap=$cap leaves=$leaves: sStar's leaves not an antichain: ${r.render}")
      }
    }
  }

  test(
    "thresholds: a long input grows no call stack (nodeCounts, thresholdInternal, thresholdPaving, sStar on a "
      + "depth-17 sample of 100000 distinct codes; C12)"
  ) {
    // 100000 distinct depth-17 codes, ascending (2^17 .. 2^17 + 99999, within [2^17, 2^18)): nodeCountsLevels walks
    // 17 levels (its own recursion bounded by the depth, not the code count); at each level CountTables.relabel's
    // map and .normalize's fold run over the (ascending, so cheap) entries; Pavings.codeSet's foldRight and
    // codeSetInsert's tailrec walk run over the up-to-100000-long leaf lists inside thresholdInternal/leavesOf.
    val d = 17
    val codes = List.tabulate(100000)(i => BigInt((1 << d) + i))
    val t = CountTables.countOf(codes)
    assert(CountTables.total(t) == BigInt(100000), "countOf: the total")

    val nc = Thresholds.nodeCounts(d, t)
    // Every one of the 100000 depth-17 codes halves to the root after exactly 17 levels, and no other level's
    // table lists code 1 (a depth-17 code halved fewer than 17 times is still deeper than 0): the root's count in
    // nodeCounts is the whole table's total.
    assert(CountTables.countAt(nc, BigInt(1)) == BigInt(100000), "nodeCounts: the root's count is the total")

    // cap 1023: a node holds more than 1023 of these points only at depth 7 or less, so the paving has at most 255
    // internal nodes (Pavings' membership is a linear scan, quadratic in a paving of 10^5 nodes); thresholdInternal
    // still filters the whole node-count table of about 2 * 10^5 entries.
    val cap = BigInt(1023)
    val paving = Thresholds.thresholdPaving(d, cap, t)
    val leaves = Thresholds.sStar(d, cap, t)
    assert(paving.splits.nonEmpty && paving.splits.length <= 255, s"thresholdPaving: ${paving.splits.length} internal nodes")
    assert(paving.canonical, "thresholdPaving: not canonical at 100000 codes")
    Pavings.sortAntichain(leaves) match {
      case Right(a) => assert(Pavings.codeSet(a.cells) == leaves, "sortAntichain changed sStar's leaves at 100000 codes")
      case Left(r) => fail(s"sStar's leaves not an antichain at 100000 codes: ${r.render}")
    }
  }
}
