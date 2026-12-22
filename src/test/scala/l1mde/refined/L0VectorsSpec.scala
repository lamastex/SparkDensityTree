/*
 * SPDX-License-Identifier: Apache-2.0
 * Copyright 2026 The SparkDensityTree Authors
 *
 * The Scala leg of L0 (nodes , ,
 *  and : cell-index's cellIndex-alone cases; :
 * cell-index's reference.scala names L0.cellIndex and L0.cellIndexMod, the pin follows): every case of the seven L0 vector sets of vectors/L0/ (written by
 * the Haskell reference, L1mdeNumbers; pinned below by sha256 and case count, vectors/README.md's committed set)
 * reproduced EXACTLY by the Scala, ExactLabel itself where the file's reference.scala names it (L0Exact's header).
 * Every function checked is library code (L0Exact), doubleFromBits, codeTurns and isAncestorOrSelf included: the spec
 * carries no private copy of a definition (the L0 Fable's). L0 has no CLOSE field:
 * every output field is exact, compared whole; a refusal by its kind (the exact list) and its rendering. Overlaid at
 * src/test/scala/l1mde/refined/L0VectorsSpec.scala, each vector at src/test/resources/l1mde/vectors/L0/<name>.json; a
 * file missing from the classpath FAILS (never skipped).
 */
package l1mde.refined

import java.nio.charset.StandardCharsets
import java.security.MessageDigest
import org.scalatest.FunSuite

class L0VectorsSpec extends FunSuite {
  import JV._

  private val R = VecRead

  /** The committed set (vectors/README.md): name, sha256, cases. */
  private val Pins: Vector[(String, String, Int)] = Vector(
    ("root-box", "4d1be8c2aab4e9797717d040941231e690026bce21ac85bee3e87ca66e2144c2", 84),
    ("cell-index", "68aedd38103ae884d9bb358e489d44219046360afd926a97cd420a2d100bd7ab", 413),
    ("label", "d0c062fb48d5cca80b8d8f180b96dfb0d36848329c1656f5b3eb690a16fefc50", 273),
    ("numbers", "b89de52b59e32f8f3771ec4301f4f626f331870764cc45fe5d9bc79852ba65dc", 76),
    ("neighbour", "7e6da597eed57f502be41542e7f5c6df4b86b6592ceba274c795fb200e0a1e04", 36),
    ("double", "4d2ebbdaa25c5dc7ab4c6210184385b7de23513ce1a1b3606da9cab0fa146fe7", 34),
    ("cell", "2df9c8abc386c0f03afda664af818ba900364df84a63758599aa56cccec61880", 128)
  )

  private def bytesOf(name: String): Array[Byte] = {
    val res = s"/l1mde/vectors/L0/$name.json"
    Option(getClass.getResourceAsStream(res)) match {
      case Some(in) => try in.readAllBytes() finally in.close()
      case None =>
        fail(s"$res is not on the test classpath: expected at src/test/resources$res")
    }
  }

  private def sha256(b: Array[Byte]): String = MessageDigest.getInstance("SHA-256").digest(b).map(x => f"$x%02x").mkString

  private def load(name: String): VectorFile = {
    val pin = Pins.find(_._1 == name).get
    val b = bytesOf(name)
    assert(sha256(b) == pin._2, s"$name.json: sha256 ${sha256(b)}, pinned ${pin._2}")
    assert(b.forall(x => x >= 0), s"$name.json: a byte outside ASCII")
    val vf = VectorFile.read(new String(b, StandardCharsets.US_ASCII)) match {
      case Right(v) => v
      case Left(r) => fail(s"$name.json: ${r.render}")
    }
    assert(vf.format == "l1mde-vectors/1" && vf.level == "L0" && vf.name == name, s"$name.json: its header")
    assert(vf.cases.length == pin._3, s"$name.json: ${vf.cases.length} cases, pinned ${pin._3}")
    assert(vf.close.isEmpty, s"$name.json: L0 has no CLOSE field")
    assert(vf.cases.map(_.id).distinct.length == vf.cases.length, s"$name.json: case ids repeat")
    val exactOut = vf.exact.filter(_.startsWith("output.")).map(_.stripPrefix("output.")).toSet
    // A file that holds a refusal lists refusal.kind as exact; cell.json holds none, and its exact list omits it.
    assert(vf.exact.contains("refusal.kind") || vf.cases.forall(_.outcome.isRight), s"$name.json: refusal.kind is exact")
    vf.cases.foreach { c =>
      c.outcome.foreach(o => assert(o.keys.toSet.subsetOf(exactOut), s"$name.json ${c.id}: an output field outside exact"))
    }
    vf
  }

  private def show(o: Either[RefusalOut, JObj]): String = o match {
    case Right(j) => CanonicalJson.render(j)
    case Left(RefusalOut(k, d)) => s"refusal $k: $d"
  }

  private def differs(got: Either[RefusalOut, JObj], want: Either[RefusalOut, JObj]): Boolean = (got, want) match {
    case (Right(o), Right(w)) => o != w
    case (Left(r), Left(w)) => r.kind != w.kind
    case _ => true
  }

  /** Every case's outcome against the vector's: an output equal as a whole value, a refusal by kind (the exact list),
    * then by rendering (L1mdeNumbers.renderNumRefusal, a separate count). A refusal is computed as its kind and its
    * rendering (RefusalOut), whichever sealed type made it. */
  private def checkOutcomes(vf: VectorFile)(run: VecCase => Either[VecRefusal, Either[RefusalOut, JObj]]): Unit = {
    val results = vf.cases.map(c => (c, run(c)))
    val unread = results.collect { case (c, Left(r)) => s"${c.id}: input refused by the reader: ${r.render}" }
    assert(unread.isEmpty, s"${vf.name}: ${unread.length} inputs unread; first: ${unread.take(5).mkString("; ")}")
    val outcomes = results.collect { case (c, Right(got)) => (c, got) }
    val differ = outcomes.collect {
      case (c, got) if differs(got, c.outcome) => s"${c.id}: got ${show(got)}; want ${show(c.outcome)}"
    }
    assert(differ.isEmpty, s"${vf.name}: ${differ.length} of ${vf.cases.length} cases differ; first: ${differ.take(5).mkString(" | ")}")
    val renders = outcomes.collect {
      case (c, Left(r)) if c.outcome.left.exists(_.detail != r.detail) => s"${c.id}: '${r.detail}'"
    }
    assert(renders.isEmpty, s"${vf.name}: ${renders.length} refusal renderings differ; first: ${renders.take(3).mkString("; ")}")
  }

  /** checkOutcomes on L0Exact's refusals (NumRefusal: kind its constructor, render its renderNumRefusal). */
  private def checkAll(vf: VectorFile)(run: VecCase => Either[VecRefusal, Either[NumRefusal, JObj]]): Unit =
    checkOutcomes(vf)(c => run(c).map(_.left.map(r => RefusalOut(r.kind, r.render))))

  private def in(c: VecCase, k: String): Either[VecRefusal, JV] = R.field(c.input, s"${c.id}.input", k)
  private def p(c: VecCase, k: String): String = s"${c.id}.input.$k"

  private def hullOf(c: VecCase): Either[VecRefusal, Vector[(Dy, Dy)]] =
    in(c, "hull").flatMap(R.arr(_, p(c, "hull"))).flatMap { axes =>
      R.traverse(axes.zipWithIndex) {
        case (a, j) =>
          R.dyadics(a, s"${p(c, "hull")}[$j]").flatMap {
            case Vector(lo, hi) => Right((lo, hi))
            case _ => Left(VecRefusal.WrongType(s"${p(c, "hull")}[$j]", "a pair [lo, hi]"))
          }
      }
    }

  private val Bound = Dy.MaxExp

  test("root-box: Dfn-RootBoxR, R+ and the centred root, EXACT (ExactRootBox.fromHull; centred from its parts)") {
    val vf = load("root-box")
    checkAll(vf) { c =>
      for {
        kindS <- in(c, "kind").flatMap(R.str(_, p(c, "kind")))
        kind <- RootKind.parse(kindS).toRight(VecRefusal.WrongType(p(c, "kind"), "R, Rplus or centred"))
        hull <- hullOf(c)
      } yield kind match {
        case RootKind.R => L0.rootBoxHull(unitFloor = false, hull).map(b => obj("box" -> box(b)))
        case RootKind.RPlus => L0.rootBoxHull(unitFloor = true, hull).map(b => obj("box" -> box(b)))
        case RootKind.Centred =>
          L0.rootCentred(hull).map(r => obj("A" -> dec(r.a.v), "K" -> dec(BigInt(r.k)), "box" -> box(r.box), "cube" -> box(r.cube)))
      }
    }
  }

  test("root-box: the centred root from ExactLabel's parts equals ExactRootBox.rootOf(centred) on every double hull") {
    val vf = load("root-box")
    val checked = vf.cases.filter(_.input.field("kind").contains(JStr("centred"))).flatMap { c =>
      (for {
        hull <- hullOf(c).toOption
        r <- L0.rootCentred(hull).toOption
        mins <- L0.traverse(hull.map(_._1))(L0.toDouble).toOption
        maxs <- L0.traverse(hull.map(_._2))(L0.toDouble).toOption
      } yield (c.id, r, ExactRootBox.rootOf("centred", mins.toArray, maxs.toArray))).toList
    }
    assert(checked.length >= 18, s"only ${checked.length} centred double hulls")
    checked.foreach {
      case (id, r, (rb, k, depthA)) =>
        assert(Box.fromExact(rb) == r.box && k == r.k && depthA == r.a.depth, s"$id: rootOf differs from the parts")
    }
  }

  test("cell-index: Lem-CellIndex's index (ExactLabeller's floorScaled) and its display, EXACT; the index alone where the input says only") {
    val vf = load("cell-index")
    checkAll(vf) { c =>
      for {
        a <- in(c, "a").flatMap(R.dyadic(_, p(c, "a")))
        k <- in(c, "k").flatMap(R.int(_, p(c, "k"), -Bound, Bound))
        pp <- in(c, "p").flatMap(R.small(_, p(c, "p"), 0, Bound))
        x <- in(c, "x").flatMap(R.dyadic(_, p(c, "x")))
        // only = "index": cellIndex alone (its own answer at p = 0, where the display refuses; the L0 Fable's).
        alone <- c.input.field("only") match {
          case None => Right(false)
          case Some(j) =>
            R.str(j, p(c, "only")).flatMap {
              case "index" => Right(true)
              case _ => Left(VecRefusal.WrongType(p(c, "only"), "index"))
            }
        }
      } yield
        if (alone) L0.cellIndex(a, k, pp, x).map(i => obj("index" -> dec(i)))
        else
          for {
            i <- L0.cellIndex(a, k, pp, x)
            d <- L0.cellIndexMod(a, k, pp, x)
          } yield obj("display" -> dec(d), "index" -> dec(i))
    }
  }

  test("label: the heap code of a point's depth-D cell (ExactRootBox.labeller), EXACT") {
    val vf = load("label")
    checkAll(vf) { c =>
      for {
        b <- in(c, "box").flatMap(R.box(_, p(c, "box")))
        depth <- in(c, "depth").flatMap(R.small(_, p(c, "depth"), 0, Bound))
        pt <- in(c, "point").flatMap(R.dyadics(_, p(c, "point")))
      } yield L0.labelAt(b, depth, pt).map(v => obj("label" -> dec(v)))
    }
  }

  test("numbers: ulp, the dyadic operations, rationalToDyadic, commonAncestor, EXACT") {
    val vf = load("numbers")
    def cmp(a: Dy, b: Dy): String = L0.compare(a, b) match {
      case n if n < 0 => "LT"
      case 0 => "EQ"
      case _ => "GT"
    }
    checkAll(vf) { c =>
      c.input.keys match {
        case Vector("x") =>
          in(c, "x").flatMap(R.dyadic(_, p(c, "x"))).map(x => L0.ulpExp(x).map(e => obj("ulpExp" -> dec(BigInt(e)))))
        case Vector("x", "y") =>
          for {
            x <- in(c, "x").flatMap(R.dyadic(_, p(c, "x")))
            y <- in(c, "y").flatMap(R.dyadic(_, p(c, "y")))
          } yield Right(
            obj(
              "add" -> dyadic(L0.add(x, y)),
              "cmp" -> JStr(cmp(x, y)),
              "floorX" -> dec(L0.floor(x)),
              "mul" -> dyadic(L0.mul(x, y)),
              "mulPow2X3" -> dyadic(L0.mulPow2(x, 3)),
              "sub" -> dyadic(L0.sub(x, y))
            )
          )
        case Vector("den", "num") =>
          for {
            den <- in(c, "den").flatMap(R.decimal(_, p(c, "den")))
            _ <- if (den.signum > 0) Right(()) else Left(VecRefusal.OutOfRange(p(c, "den"), den, 1, Int.MaxValue))
            num <- in(c, "num").flatMap(R.decimal(_, p(c, "num")))
          } yield Right(obj("dyadic" -> L0.rationalToDyadic(num, den).fold[JV](JNull)(d => dyadic(d))))
        case Vector("a", "b") =>
          for {
            a <- in(c, "a").flatMap(R.heap(_, p(c, "a")))
            b <- in(c, "b").flatMap(R.heap(_, p(c, "b")))
          } yield L0.commonAncestor(a, b).map(h => obj("ancestor" -> dec(h.v)))
        case ks => Left(VecRefusal.WrongType(s"${c.id}.input", s"a numbers input, not ${ks.mkString(",")}"))
      }
    }
  }

  test("neighbour: Prop-NeighbourLabels (ii), (iii) on the split order and labelOfIndices, EXACT") {
    val vf = load("neighbour")
    checkAll(vf) { c =>
      c.input.keys match {
        case Vector("box", "label") =>
          for {
            b <- in(c, "box").flatMap(R.box(_, p(c, "box")))
            u <- in(c, "label").flatMap(R.heap(_, p(c, "label")))
          } yield Right(
            obj(
              "axisCounts" -> JArr(L0.axisCounts(b, u.depth).map(n => dec(BigInt(n)))),
              "coords" -> JArr(L0.labelCoords(b, u).map(dec)),
              "neighbours" -> JArr(L0.neighbourLabels(b, u).map(dec))
            )
          )
        case Vector("box", "coords", "depth") =>
          for {
            b <- in(c, "box").flatMap(R.box(_, p(c, "box")))
            cs <- in(c, "coords").flatMap(R.decimals(_, p(c, "coords")))
            j <- in(c, "depth").flatMap(R.small(_, p(c, "depth"), 0, Bound))
          } yield L0.coordsLabel(b, j, cs).map(v => obj("label" -> dec(v)))
        case ks => Left(VecRefusal.WrongType(s"${c.id}.input", s"a neighbour input, not ${ks.mkString(",")}"))
      }
    }
  }

  test("neighbour: coordsLabel inverts labelCoords on every label of depth <= 8 of each box") {
    val vf = load("neighbour")
    val boxes = vf.cases.flatMap(c => in(c, "box").flatMap(R.box(_, p(c, "box"))).toOption).distinct
    assert(boxes.nonEmpty)
    for (b <- boxes; j <- 0 to 8; v <- (BigInt(1) << j) until (BigInt(1) << (j + 1))) {
      val u = Heap.of(v).toOption.get
      assert(L0.coordsLabel(b, j, L0.labelCoords(b, u)) == Right(v), s"$v on ${CanonicalJson.render(box(b))}")
    }
  }

  test("double: a double's bit pattern as its dyadic (ExactLabel's Dyadic.of on longBitsToDouble), EXACT") {
    val vf = load("double")
    checkAll(vf) { c =>
      for {
        b <- in(c, "bits").flatMap(R.decimal(_, p(c, "bits")))
        _ <- if (b.signum >= 0) Right(()) else Left(VecRefusal.WrongType(p(c, "bits"), "a natural number (a bit pattern)"))
      } yield L0.doubleFromBits(b).map(d => obj("dyadic" -> dyadic(d)))
    }
  }

  test("cell: a cell's box (ExactRootBox.subBox), depth (Heap.depth) and turns; L0.inRoot, half-open; ancestry, EXACT") {
    val vf = load("cell")
    checkAll(vf) { c =>
      c.input.keys match {
        case Vector("box", "label") =>
          for {
            b <- in(c, "box").flatMap(R.box(_, p(c, "box")))
            u <- in(c, "label").flatMap(R.heap(_, p(c, "label")))
          } yield Right(
            obj(
              "cell" -> box(Box.fromExact(b.exact.subBox(u.v))),
              "depth" -> dec(BigInt(u.depth)),
              "turns" -> JArr(L0.codeTurns(u).map(t => JBool(t)))
            )
          )
        case Vector("box", "point") =>
          for {
            b <- in(c, "box").flatMap(R.box(_, p(c, "box")))
            pt <- in(c, "point").flatMap(R.dyadics(_, p(c, "point")))
          } yield Right(obj("inRoot" -> JBool(L0.inRoot(b, pt))))
        case Vector("a", "b") =>
          for {
            a <- in(c, "a").flatMap(R.heap(_, p(c, "a")))
            b <- in(c, "b").flatMap(R.heap(_, p(c, "b")))
          } yield Right(obj("ancestorOrSelf" -> JBool(L0.isAncestorOrSelf(a, b))))
        case ks => Left(VecRefusal.WrongType(s"${c.id}.input", s"a cell input, not ${ks.mkString(",")}"))
      }
    }
  }

  test("the canonical reader: each file renders back to its bytes; non-canonical texts refused") {
    Pins.foreach {
      case (name, _, _) =>
        val text = new String(bytesOf(name), StandardCharsets.US_ASCII)
        val v = CanonicalJson.parseFile(text)
        assert(v.map(x => CanonicalJson.render(x) + "\n") == Right(text), s"$name.json: no round trip")
    }
    // Ordinary string literals, two backslashes before each u: scalac 2.12 expands a unicode escape even in a
    // triple-quoted string.
    val good = "{\"a\":[1,-2,\"x\\u00e9\\\"\\\\\"],\"b\":null,\"c\":true}\n"
    assert(CanonicalJson.parseFile(good).isRight, "the canonical example")
    val bad = Vector(
      "{\"a\":1}", // no newline
      "{\"a\": 1}\n", // whitespace
      "{\"b\":1,\"a\":2}\n", // keys out of order
      "{\"a\":1,\"a\":2}\n", // a duplicate key
      "{\"a\":1.5}\n", // a fraction
      "{\"a\":1e3}\n", // an exponent
      "{\"a\":01}\n", // a leading zero
      "{\"a\":-0}\n", // -0
      "{\"a\":\"\\u00E9\"}\n", // an uppercase hex escape
      "{\"a\":\"\\/\"}\n", // an escape outside the three
      "{\"a\":9007199254740992}\n" // beyond 2^53 - 1
    )
    bad.foreach(t => assert(CanonicalJson.parseFile(t).isLeft, s"accepted: $t"))
    assert(R.dyadic(obj("k" -> JStr("0"), "m" -> JStr("4")), "d").isLeft, "a dyadic not in canonical form")
    assert(R.decimal(JStr("007"), "n").isLeft && R.decimal(JStr("-0"), "n").isLeft, "non-canonical decimals")
    assert(Dy.of(BigInt(4), 0) == Dy.of(BigInt(1), 2) && Dy.of(BigInt(0), 7) == Dy.Zero, "Dy's one canonical form")
  }
}
