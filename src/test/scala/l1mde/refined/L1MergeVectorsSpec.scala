/*
 * SPDX-License-Identifier: Apache-2.0
 * Copyright 2026 The SparkDensityTree Authors
 *
 * The Scala leg of L1, its merge part : every case of
 * vectors/L1/merge.json (written by Lean C, ProveDog.DecisionTheory.L1MDE.MergeRun, through the
 * exe vectorwriter; pinned below by sha256 and case count, vectors/README.md's committed set) reproduced EXACTLY by
 * MergeWalk at the BigInt instance of LabelOps (heap codes at any depth). Each input names its function in `kind`:
 *   walk             {atoms, cap, delta}  MergeWalk.walkChecked(atoms, cap, delta, keepEmitted = true): {emitted, outputs}
 *   driver           {atoms, cap}         MergeWalk.driverChecked(atoms, cap): {outputs}
 *   localThenDriver  {cap, delta, parts}  MergeWalk.localThenDriver(parts, cap, delta): {outputs}
 *   thresholdLeaves  {atoms, cap}         MergeWalk.thresholdLeaves(atoms, cap): {leaves} (no refusal)
 * Every function called is library code (MergeWalk): the spec carries no private copy of a definition. The exact list
 * is output.emitted, output.leaves, output.outputs and refusal.kind: an output is compared as a whole value, a refusal
 * by its kind alone (MergeRefusal.kind). merge.json has no CLOSE field. The reader is L0Vectors.scala's, unchanged
 * (VectorFile.read takes the level as a string; the header check here asks for L1). Heap codes and counts are decimal
 * strings read as BigInt (VecRead.heap, VecRead.decimal), a count then into the walk's Long (a natural number below
 * 2^63, as MergeRun's counts are natural); the count limit and the depth limit are JSON numbers, natural. No float
 * anywhere. Overlaid at src/test/scala/l1mde/refined/L1MergeVectorsSpec.scala with ExactLabel, L0Exact, L0Vectors,
 * Label64, LabelOps and MergeWalk, the vector at src/test/resources/l1mde/vectors/L1/merge.json; the file missing from
 * the classpath FAILS (never skipped).
 */
package l1mde.refined

import java.nio.charset.StandardCharsets
import java.security.MessageDigest
import org.scalatest.FunSuite

class L1MergeVectorsSpec extends FunSuite {
  import JV._

  private val R = VecRead

  /** The BigInt instance: the vectors' heap codes at any depth. */
  private val B: LabelOps[BigInt] = LabelOps.bigInt

  /** The committed file (vectors/README.md, L1's row): name, sha256, cases. */
  private val Name = "merge"
  private val Sha256 = "ee017095f4079040b40a323c9e0577429e63235de53ae9c23c2b99060d95b866"
  private val Cases = 116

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
    assert(vf.close.isEmpty, s"$Name.json: the merge has no CLOSE field")
    assert(vf.cases.map(_.id).distinct.length == vf.cases.length, s"$Name.json: case ids repeat")
    assert(vf.exact.contains("refusal.kind"), s"$Name.json: refusal.kind is exact")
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

  /** An output against the vector's as a whole value; a refusal by its kind alone (the exact list). */
  private def differs(got: Either[RefusalOut, JObj], want: Either[RefusalOut, JObj]): Boolean = (got, want) match {
    case (Right(o), Right(w)) => o != w
    case (Left(r), Left(w)) => r.kind != w.kind
    case (Right(_), Left(_)) => true
    case (Left(_), Right(_)) => true
  }

  private def in(c: VecCase, k: String): Either[VecRefusal, JV] = R.field(c.input, s"${c.id}.input", k)
  private def p(c: VecCase, k: String): String = s"${c.id}.input.$k"

  /** A count limit: a JSON number, natural (MergeRun's cap is in N). */
  private def natOf(v: JV, path: String): Either[VecRefusal, Long] = v match {
    case JNum(n) if n >= 0L => Right(n)
    case JNum(_) => Left(VecRefusal.WrongType(path, "a natural number"))
    case _ => Left(VecRefusal.WrongType(path, "a number"))
  }

  /** A depth limit: a JSON number, natural, as an Int (the walk's delta). */
  private def depthOf(v: JV, path: String): Either[VecRefusal, Int] = R.small(v, path, 0, Int.MaxValue)

  /** A count: a decimal string read as BigInt, then a natural number below 2^63, the walk's Long. */
  private def countOf(v: JV, path: String): Either[VecRefusal, Long] =
    R.decimal(v, path).flatMap { n =>
      if (n.signum >= 0 && n.isValidLong) Right(n.toLong) else Left(VecRefusal.WrongType(path, "a count in [0, 2^63 - 1]"))
    }

  /** An atom [code, count]: a heap code at least 1 (VecRead.heap, a BigInt) and a count. */
  private def atomOf(v: JV, path: String): Either[VecRefusal, (BigInt, Long)] =
    R.arr(v, path).flatMap {
      case Vector(cv, nv) =>
        for {
          code <- R.heap(cv, s"$path[0]")
          k <- countOf(nv, s"$path[1]")
        } yield (code.v, k)
      case _ => Left(VecRefusal.WrongType(path, "a pair [code, count]"))
    }

  /** An atom list, in its order. */
  private def atomsOf(v: JV, path: String): Either[VecRefusal, Vector[(BigInt, Long)]] =
    R.arr(v, path).flatMap(xs => R.traverse(xs.zipWithIndex) { case (x, i) => atomOf(x, s"$path[$i]") })

  /** A grouping into partitions, each an atom list, in their order. */
  private def partsOf(v: JV, path: String): Either[VecRefusal, Vector[Vector[(BigInt, Long)]]] =
    R.arr(v, path).flatMap(xs => R.traverse(xs.zipWithIndex) { case (x, i) => atomsOf(x, s"$path[$i]") })

  /** A list of (heap code, count) pairs as the vectors write it: [[code, count], ...], both decimal strings. */
  private def pairs(xs: Vector[(BigInt, Long)]): JArr =
    JArr(xs.map { case (u, k) => JArr(Vector(dec(u), dec(BigInt(k)))) })

  /** One case's input read at the boundary (a reader's refusal is a Left), then its function at the BigInt instance,
    * the merge's refusal a value. */
  private def call(c: VecCase, kind: String): Either[VecRefusal, Either[MergeRefusal, JObj]] = kind match {
    case "walk" =>
      for {
        cap <- in(c, "cap").flatMap(natOf(_, p(c, "cap")))
        delta <- in(c, "delta").flatMap(depthOf(_, p(c, "delta")))
        xs <- in(c, "atoms").flatMap(atomsOf(_, p(c, "atoms")))
      } yield MergeWalk.walkChecked(xs.iterator, cap, delta, keepEmitted = true)(B)
        .map(r => obj("emitted" -> pairs(r.emitted), "outputs" -> pairs(r.outputs)))
    case "driver" =>
      for {
        cap <- in(c, "cap").flatMap(natOf(_, p(c, "cap")))
        xs <- in(c, "atoms").flatMap(atomsOf(_, p(c, "atoms")))
      } yield MergeWalk.driverChecked(xs, cap)(B).map(os => obj("outputs" -> pairs(os)))
    case "localThenDriver" =>
      for {
        cap <- in(c, "cap").flatMap(natOf(_, p(c, "cap")))
        delta <- in(c, "delta").flatMap(depthOf(_, p(c, "delta")))
        ps <- in(c, "parts").flatMap(partsOf(_, p(c, "parts")))
      } yield MergeWalk.localThenDriver(ps, cap, delta)(B).map(os => obj("outputs" -> pairs(os)))
    case "thresholdLeaves" =>
      for {
        cap <- in(c, "cap").flatMap(natOf(_, p(c, "cap")))
        xs <- in(c, "atoms").flatMap(atomsOf(_, p(c, "atoms")))
      } yield Right(obj("leaves" -> pairs(MergeWalk.thresholdLeaves(xs, cap)(B))))
    case k => Left(VecRefusal.WrongType(p(c, "kind"), s"walk, driver, localThenDriver or thresholdLeaves, not $k"))
  }

  private def run(c: VecCase): Either[VecRefusal, Either[MergeRefusal, JObj]] =
    in(c, "kind").flatMap(R.str(_, p(c, "kind"))).flatMap(k => call(c, k))

  test("merge: every case EXACT through MergeWalk at the BigInt instance (walk, driver, localThenDriver, thresholdLeaves); refusals by kind") {
    val vf = load()
    val results = vf.cases.map(c => (c, run(c)))
    val unread = results.collect { case (c, Left(r)) => s"${c.id}: input refused by the reader: ${r.render}" }
    assert(unread.isEmpty, s"$Name: ${unread.length} inputs unread; first: ${unread.take(5).mkString("; ")}")
    val outcomes = results.collect { case (c, Right(got)) => (c, got.left.map(r => RefusalOut(r.kind, r.render))) }
    val differ = outcomes.collect {
      case (c, got) if differs(got, c.outcome) => s"${c.id}: got ${show(got)}; want ${show(c.outcome)}"
    }
    assert(differ.isEmpty, s"$Name: ${differ.length} of ${vf.cases.length} cases differ; first: ${differ.take(5).mkString(" | ")}")
    val perKind = vf.cases.flatMap(c => c.input.field("kind").collect { case JStr(k) => k }).groupBy(identity)
      .map { case (k, v) => (k, v.length) }
    assert(perKind == Map("walk" -> 36, "driver" -> 25, "localThenDriver" -> 27, "thresholdLeaves" -> 28),
      s"$Name: cases per function $perKind")
  }

  test("merge: MergeRefusal's kinds are exactly the vector's refusal kinds") {
    val vf = load()
    val inVector = vf.cases.flatMap(_.outcome.left.toOption).map(_.kind).toSet
    val ours = Vector[MergeRefusal](MergeRefusal.CountBelowOne, MergeRefusal.AboveDepthLimit, MergeRefusal.NotInOrder,
      MergeRefusal.NotAntichain).map(_.kind)
    assert(ours.distinct.length == ours.length && ours.toSet == inVector, s"MergeRefusal ${ours.mkString(",")}; the vector $inVector")
  }
}
