/*
 * SPDX-License-Identifier: Apache-2.0
 * Copyright 2026 The SparkDensityTree Authors
 *
 * The boundary reader of the L1MDE spines' shared vectors (the
 * format is vectors/README.md, the writer L1mdeVector.renderFile). CanonicalJson.parseFile
 * accepts exactly the canonical form: one value and one newline, keys strictly increasing by code point, and the text
 * equal to the rendering of its value, so whitespace, a duplicate key, a fraction, a leading zero, -0 or a
 * non-canonical escape is refused. Behind it every field is typed (C13): decimal strings into BigInt, dyadics into the
 * canonical Dy, heap codes into Heap; refusals are values (C11). No dependency beyond the JDK.
 */
package l1mde.refined

import scala.annotation.tailrec

/** A JSON value (L1mdeVector.JValue). An object's fields are kept in key order. */
sealed trait JV extends Product with Serializable
object JV {
  case object JNull extends JV
  final case class JBool(b: Boolean) extends JV
  final case class JNum(n: Long) extends JV
  final case class JStr(s: String) extends JV
  final case class JArr(xs: Vector[JV]) extends JV
  final case class JObj(fields: Vector[(String, JV)]) extends JV {
    def field(k: String): Option[JV] = fields.collectFirst { case (`k`, v) => v }
    def keys: Vector[String] = fields.map(_._1)
  }

  /** An object with its fields sorted by key, as the writer sorts them, so that equal values are equal objects. */
  def obj(kvs: (String, JV)*): JObj = JObj(kvs.toVector.sortWith((a, b) => CanonicalJson.cmpCodePoints(a._1, b._1) < 0))
  def dec(n: BigInt): JStr = JStr(n.toString)
  def dyadic(d: Dy): JObj = obj("k" -> dec(BigInt(d.k)), "m" -> dec(d.m))
  def box(b: Box): JObj = obj("corners" -> JArr(b.corners.map(dyadic)), "exponents" -> JArr(b.exponents.map(e => dec(BigInt(e)))))
}

/** The reader's refusals. */
sealed trait VecRefusal extends Product with Serializable { def render: String }
object VecRefusal {
  final case class Syntax(pos: Int, why: String) extends VecRefusal { def render: String = s"at character $pos: $why" }
  case object NotCanonical extends VecRefusal {
    def render: String = "the text is not the canonical rendering of its value (vectors/README.md)"
  }
  final case class Missing(path: String) extends VecRefusal { def render: String = s"$path: missing" }
  final case class WrongType(path: String, want: String) extends VecRefusal { def render: String = s"$path: not $want" }
  final case class BadDecimal(path: String, s: String) extends VecRefusal {
    def render: String = s"$path: '$s' is no canonical decimal"
  }
  final case class OutOfRange(path: String, n: BigInt, lo: Int, hi: Int) extends VecRefusal {
    def render: String = s"$path: $n outside [$lo, $hi]"
  }
  final case class NonCanonicalDyadic(path: String, m: BigInt, k: BigInt) extends VecRefusal {
    def render: String = s"$path: ($m, $k) is not the canonical form (m odd, or (0, 0))"
  }
  final case class BadInput(path: String, r: NumRefusal) extends VecRefusal {
    def render: String = s"$path: ${r.render}"
  }
  final case class BadOutcome(id: String) extends VecRefusal {
    def render: String = s"case $id: exactly one of output and refusal"
  }
}

object CanonicalJson {
  import JV.{ JArr, JBool, JNull, JNum, JObj, JStr }
  import VecRefusal._

  val MaxSafe: Long = (1L << 53) - 1

  /** Code-point order (the writer's key order; String.compareTo is UTF-16 order, which differs above U+FFFF). */
  def cmpCodePoints(a: String, b: String): Int = {
    val x = a.codePoints.toArray
    val y = b.codePoints.toArray
    @tailrec def go(i: Int): Int =
      if (i == x.length || i == y.length) Integer.compare(x.length, y.length)
      else if (x(i) != y(i)) Integer.compare(x(i), y(i))
      else go(i + 1)
    go(0)
  }

  /** The canonical rendering (L1mdeVector.renderFile without its newline). */
  def render(v: JV): String = {
    val sb = new StringBuilder
    def go(x: JV): Unit = x match {
      case JNull => sb ++= "null"
      case JBool(b) => sb ++= (if (b) "true" else "false")
      case JNum(n) => sb ++= n.toString
      case JStr(s) => quote(s, sb)
      case JArr(xs) =>
        sb += '['
        xs.zipWithIndex.foreach { case (e, i) => if (i > 0) sb += ','; go(e) }
        sb += ']'
      case JObj(fs) =>
        sb += '{'
        fs.zipWithIndex.foreach { case ((k, e), i) => if (i > 0) sb += ','; quote(k, sb); sb += ':'; go(e) }
        sb += '}'
    }
    go(v)
    sb.toString
  }

  /** ASCII 0x20-0x7E as itself but the quote and the backslash (each escaped by a backslash); every other UTF-16 unit as
    * a backslash, the letter u and four lowercase hex digits (no literal escape here: scalac 2.12 reads one in a comment). */
  private def quote(s: String, sb: StringBuilder): Unit = {
    sb += '"'
    s.foreach {
      case '"' => sb ++= "\\\""
      case '\\' => sb ++= "\\\\"
      case c if c >= 0x20 && c <= 0x7e => sb += c
      case c => sb ++= f"\\u${c.toInt}%04x"
    }
    sb += '"'
  }

  /** One file: one value and one newline, in the canonical form. */
  def parseFile(text: String): Either[VecRefusal, JV] =
    if (!text.endsWith("\n")) Left(Syntax(text.length, "a file is one value and one newline"))
    else {
      val body = text.substring(0, text.length - 1)
      new Parser(body).value(0).flatMap {
        case (v, i) =>
          if (i != body.length) Left(Syntax(i, "one value per file"))
          else if (render(v) != body) Left(NotCanonical)
          else Right(v)
      }
    }

  /** A recursive-descent parser of strict JSON over s; each step returns the value and the next position. */
  private final class Parser(s: String) {
    private def at(i: Int): Option[Char] = if (i < s.length) Some(s.charAt(i)) else None

    private def expect(i: Int, c: Char): Either[VecRefusal, Int] =
      if (at(i).contains(c)) Right(i + 1) else Left(Syntax(i, s"'$c' expected"))

    def value(i: Int): Either[VecRefusal, (JV, Int)] = at(i) match {
      case Some('{') => obj(i + 1)
      case Some('[') => arr(i + 1)
      case Some('"') => str(i + 1).map { case (t, j) => (JStr(t), j) }
      case Some('n') => literal(i, "null", JNull)
      case Some('t') => literal(i, "true", JBool(true))
      case Some('f') => literal(i, "false", JBool(false))
      case Some(c) if c == '-' || (c >= '0' && c <= '9') => num(i)
      case Some(c) => Left(Syntax(i, s"no value starts with '$c'"))
      case None => Left(Syntax(i, "a value expected"))
    }

    private def literal(i: Int, word: String, v: JV): Either[VecRefusal, (JV, Int)] =
      if (s.startsWith(word, i)) Right((v, i + word.length)) else Left(Syntax(i, s"'$word' expected"))

    private def num(i: Int): Either[VecRefusal, (JV, Int)] = {
      val start = i
      val digitsFrom = if (at(i).contains('-')) i + 1 else i
      @tailrec def end(j: Int): Int = at(j) match {
        case Some(c) if c >= '0' && c <= '9' => end(j + 1)
        case _ => j
      }
      val j = end(digitsFrom)
      if (j == digitsFrom) Left(Syntax(j, "a digit expected"))
      else if (at(j).exists(c => c == '.' || c == 'e' || c == 'E')) Left(Syntax(j, "no fraction or exponent in a number"))
      else {
        val n = BigInt(s.substring(start, j))
        if (n.abs > MaxSafe) Left(Syntax(start, s"the number $n is beyond 2^53 - 1"))
        else Right((JNum(n.toLong), j))
      }
    }

    /** A string's text after its opening quote, and the position after its closing quote. */
    private def str(i: Int): Either[VecRefusal, (String, Int)] = {
      val sb = new StringBuilder
      @tailrec def go(j: Int): Either[VecRefusal, (String, Int)] = at(j) match {
        case None => Left(Syntax(j, "an unterminated string"))
        case Some('"') => Right((sb.toString, j + 1))
        case Some('\\') =>
          at(j + 1) match {
            case Some('"') => sb += '"'; go(j + 2)
            case Some('\\') => sb += '\\'; go(j + 2)
            case Some('u') if j + 6 <= s.length && s.substring(j + 2, j + 6).forall(c => Character.digit(c, 16) >= 0) =>
              sb += Integer.parseInt(s.substring(j + 2, j + 6), 16).toChar; go(j + 6)
            case _ => Left(Syntax(j, "only \\\", \\\\ and \\u with four hex digits are escapes"))
          }
        case Some(c) if c < 0x20 => Left(Syntax(j, "a control character in a string"))
        case Some(c) => sb += c; go(j + 1)
      }
      go(i)
    }

    private def arr(i: Int): Either[VecRefusal, (JV, Int)] =
      if (at(i).contains(']')) Right((JArr(Vector.empty), i + 1))
      else {
        @tailrec def go(j: Int, acc: Vector[JV]): Either[VecRefusal, (JV, Int)] = value(j) match {
          case Left(r) => Left(r)
          case Right((v, k)) =>
            at(k) match {
              case Some(',') => go(k + 1, acc :+ v)
              case Some(']') => Right((JArr(acc :+ v), k + 1))
              case _ => Left(Syntax(k, "',' or ']' expected"))
            }
        }
        go(i, Vector.empty)
      }

    private def obj(i: Int): Either[VecRefusal, (JV, Int)] =
      if (at(i).contains('}')) Right((JObj(Vector.empty), i + 1))
      else {
        @tailrec def go(j: Int, acc: Vector[(String, JV)]): Either[VecRefusal, (JV, Int)] = {
          val field = for {
            k0 <- expect(j, '"')
            kv <- str(k0)
            v0 <- expect(kv._2, ':')
            vv <- value(v0)
          } yield (kv._1, vv._1, vv._2)
          field match {
            case Left(r) => Left(r)
            case Right((key, v, k)) =>
              acc.lastOption match {
                case Some((prev, _)) if cmpCodePoints(prev, key) >= 0 =>
                  Left(Syntax(j, s"the key '$key' after '$prev': keys strictly increasing"))
                case _ =>
                  at(k) match {
                    case Some(',') => go(k + 1, acc :+ (key -> v))
                    case Some('}') => Right((JObj(acc :+ (key -> v)), k + 1))
                    case _ => Left(Syntax(k, "',' or '}' expected"))
                  }
              }
          }
        }
        go(i, Vector.empty)
      }
  }
}

/** Typed reads of the canonical values, each naming the path it read. */
object VecRead {
  import JV.{ JArr, JNum, JObj, JStr }
  import VecRefusal._

  def traverse[A, B](xs: Vector[A])(f: A => Either[VecRefusal, B]): Either[VecRefusal, Vector[B]] =
    xs.foldLeft[Either[VecRefusal, Vector[B]]](Right(Vector.empty)) { (acc, x) => acc.flatMap(bs => f(x).map(bs :+ _)) }

  def obj(v: JV, path: String): Either[VecRefusal, JObj] = v match {
    case o: JObj => Right(o)
    case _ => Left(WrongType(path, "an object"))
  }

  def field(o: JObj, path: String, k: String): Either[VecRefusal, JV] = o.field(k).toRight(Missing(s"$path.$k"))

  def arr(v: JV, path: String): Either[VecRefusal, Vector[JV]] = v match {
    case JArr(xs) => Right(xs)
    case _ => Left(WrongType(path, "an array"))
  }

  def str(v: JV, path: String): Either[VecRefusal, String] = v match {
    case JStr(s) => Right(s)
    case _ => Left(WrongType(path, "a string"))
  }

  /** A JSON number within [lo, hi]. */
  def small(v: JV, path: String, lo: Int, hi: Int): Either[VecRefusal, Int] = v match {
    case JNum(n) if n >= lo && n <= hi => Right(n.toInt)
    case JNum(n) => Left(OutOfRange(path, BigInt(n), lo, hi))
    case _ => Left(WrongType(path, "a number"))
  }

  private val Decimal = "-?(0|[1-9][0-9]*)".r

  /** A canonical decimal string: '-' only for negatives, no leading zero, no -0. */
  def decimal(v: JV, path: String): Either[VecRefusal, BigInt] = str(v, path).flatMap {
    case s @ Decimal(_*) if s != "-0" => Right(BigInt(s))
    case s => Left(BadDecimal(path, s))
  }

  /** A decimal string within [lo, hi], as an Int. */
  def int(v: JV, path: String, lo: Int, hi: Int): Either[VecRefusal, Int] = decimal(v, path).flatMap { n =>
    if (n >= lo && n <= hi) Right(n.toInt) else Left(OutOfRange(path, n, lo, hi))
  }

  /** {"k": "<decimal>", "m": "<decimal>"} in the canonical form, |k| <= Dy.MaxExp. */
  def dyadic(v: JV, path: String): Either[VecRefusal, Dy] =
    for {
      o <- obj(v, path)
      _ <- if (o.keys == Vector("k", "m")) Right(()) else Left(WrongType(path, "a dyadic {k, m}"))
      kv <- field(o, path, "k")
      mv <- field(o, path, "m")
      k <- decimal(kv, s"$path.k")
      m <- decimal(mv, s"$path.m")
      _ <- if (k.abs <= Dy.MaxExp) Right(()) else Left(OutOfRange(s"$path.k", k, -Dy.MaxExp, Dy.MaxExp))
      d = Dy.of(m, k.toInt)
      _ <- if (d.m == m && BigInt(d.k) == k) Right(()) else Left(NonCanonicalDyadic(path, m, k))
    } yield d

  def heap(v: JV, path: String): Either[VecRefusal, Heap] =
    decimal(v, path).flatMap(n => Heap.of(n).left.map(r => BadInput(path, r)))

  /** {"corners": [dyadic...], "exponents": ["<decimal>"...]}, a valid box (L1mdeNumbers.mkRootBox). */
  def box(v: JV, path: String): Either[VecRefusal, Box] =
    for {
      o <- obj(v, path)
      cv <- field(o, path, "corners")
      ev <- field(o, path, "exponents")
      cs <- arr(cv, s"$path.corners")
      es <- arr(ev, s"$path.exponents")
      corners <- traverse(cs.zipWithIndex) { case (c, i) => dyadic(c, s"$path.corners[$i]") }
      exps <- traverse(es.zipWithIndex) { case (e, i) => int(e, s"$path.exponents[$i]", -Dy.MaxExp, Dy.MaxExp) }
      b <- Box.of(corners, exps).left.map(r => BadInput(path, r))
    } yield b

  def dyadics(v: JV, path: String): Either[VecRefusal, Vector[Dy]] =
    arr(v, path).flatMap(xs => traverse(xs.zipWithIndex) { case (x, i) => dyadic(x, s"$path[$i]") })

  def decimals(v: JV, path: String): Either[VecRefusal, Vector[BigInt]] =
    arr(v, path).flatMap(xs => traverse(xs.zipWithIndex) { case (x, i) => decimal(x, s"$path[$i]") })
}

/** A refusal as a vector's output: its kind and its rendering. */
final case class RefusalOut(kind: String, detail: String)

/** One case: its id, its input, and its output or its refusal. */
final case class VecCase(id: String, input: JV.JObj, outcome: Either[RefusalOut, JV.JObj])

/** A vector file (vectors/README.md, "A vector file"). */
final case class VectorFile(
    format: String,
    level: String,
    name: String,
    exact: Vector[String],
    close: Vector[JV],
    reference: JV.JObj,
    provenance: JV.JObj,
    cases: Vector[VecCase]
)

object VectorFile {
  import VecRead._
  import VecRefusal._

  private def readOutcome(o: JV.JObj, path: String, id: String): Either[VecRefusal, Either[RefusalOut, JV.JObj]] =
    (o.field("output"), o.field("refusal")) match {
      case (Some(out), None) => obj(out, s"$path.output").map(Right(_))
      case (None, Some(rv)) =>
        for {
          r <- obj(rv, s"$path.refusal")
          kv <- field(r, s"$path.refusal", "kind")
          dv <- field(r, s"$path.refusal", "detail")
          kind <- str(kv, s"$path.refusal.kind")
          detail <- str(dv, s"$path.refusal.detail")
        } yield Left(RefusalOut(kind, detail))
      case _ => Left(BadOutcome(id))
    }

  private def readCase(v: JV, path: String): Either[VecRefusal, VecCase] =
    for {
      o <- obj(v, path)
      idv <- field(o, path, "id")
      id <- str(idv, s"$path.id")
      inv <- field(o, path, "input")
      input <- obj(inv, s"$path.input")
      outcome <- readOutcome(o, path, id)
    } yield VecCase(id, input, outcome)

  /** The whole file, through CanonicalJson.parseFile. */
  def read(text: String): Either[VecRefusal, VectorFile] =
    for {
      v <- CanonicalJson.parseFile(text)
      o <- obj(v, "$")
      format <- field(o, "$", "format").flatMap(str(_, "$.format"))
      level <- field(o, "$", "level").flatMap(str(_, "$.level"))
      name <- field(o, "$", "name").flatMap(str(_, "$.name"))
      exactV <- field(o, "$", "exact").flatMap(arr(_, "$.exact"))
      exact <- traverse(exactV.zipWithIndex) { case (e, i) => str(e, s"$$.exact[$i]") }
      close <- field(o, "$", "close").flatMap(arr(_, "$.close"))
      reference <- field(o, "$", "reference").flatMap(obj(_, "$.reference"))
      provenance <- field(o, "$", "provenance").flatMap(obj(_, "$.provenance"))
      casesV <- field(o, "$", "cases").flatMap(arr(_, "$.cases"))
      cases <- traverse(casesV.zipWithIndex) { case (c, i) => readCase(c, s"$$.cases[$i]") }
    } yield VectorFile(format, level, name, exact, close, reference, provenance, cases)
}
