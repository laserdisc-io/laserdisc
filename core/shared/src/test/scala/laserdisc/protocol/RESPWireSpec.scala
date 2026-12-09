/*
 * Copyright (c) 2018-2026 LaserDisc
 *
 * Permission is hereby granted, free of charge, to any person obtaining a copy of
 * this software and associated documentation files (the "Software"), to deal in
 * the Software without restriction, including without limitation the rights to
 * use, copy, modify, merge, publish, distribute, sublicense, and/or sell copies of
 * the Software, and to permit persons to whom the Software is furnished to do so,
 * subject to the following conditions:
 *
 * The above copyright notice and this permission notice shall be included in all
 * copies or substantial portions of the Software.
 *
 * THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
 * IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY, FITNESS
 * FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE AUTHORS OR
 * COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER LIABILITY, WHETHER
 * IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM, OUT OF OR IN
 * CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE SOFTWARE.
 */

package laserdisc
package protocol

import java.nio.charset.StandardCharsets.UTF_8

import org.scalacheck.Arbitrary.arbitrary
import org.scalacheck.Gen.*
import org.scalacheck.Prop.forAll
import org.scalacheck.{Arbitrary, Gen}
import scodec.bits.*

object RESPWireSpec {

  // the bytes values are written as, one after the other
  def written(resps: RESP*): ByteVector = {
    val writer = RESPWriter(resps.iterator)
    ByteVector(java.util.Arrays.copyOf(writer.array, writer.length))
  }

  // the replies read from bytes, or the error reading them
  def read(bytes: ByteVector): Either[String, List[RESP]] = {
    val replies = List.newBuilder[RESP]
    try {
      new RESPReader().read(bytes.toArray, 0, bytes.size.toInt)(replies += _)
      Right(replies.result())
    } catch { case e: UnknownBufferState => Left(e.getMessage) }
  }

  implicit final class RichString(private val underlying: String) extends AnyVal {
    def bytesLength: Int = underlying.getBytes(UTF_8).length
    // the one reply read from the text, or the error reading it
    def RESP: Either[String, RESP] = read(ByteVector(underlying.getBytes(UTF_8))).flatMap {
      case List(one) => Right(one)
      case other     => Left(s"Expected one reply but read $other")
    }
  }

  implicit final class RichRESP(private val underlying: RESP) extends AnyVal {
    def wireFormat: String = written(underlying).decodeUtf8.fold(_.getMessage, identity)
    def roundTrip: RESP    = read(written(underlying)).fold(e => throw new IllegalStateException(e), _.head)
  }

  implicit final class RichSeqRESP(private val underlying: Seq[RESP]) extends AnyVal {
    def wireFormat: String = underlying.map(_.wireFormat).mkString
  }
}

final class RESPWireSpec extends BaseSpec {
  import RESPWireSpec.*

  private val smallNumGen: Gen[Int]         = chooseNum(0, 20)
  private val invalidProtocolGen: Gen[Char] = {
    val exclusions = List('+', '-', ':', '$', '*', '%', '~', '>', '|', ',', '#', '(', '_', '!', '=')
    choose[Char](0, 127).suchThat(!exclusions.contains(_))
  } :| "invalid protocol discriminator"
  private val stringGen: Gen[String]   = listOf(utf8BMPCharGen).map(_.mkString) :| "string"
  private val strGen: Gen[Str]         = stringGen.map(Str.apply) :| "simple string RESP"
  private val errGen: Gen[Err]         = stringGen.map(Err.apply) :| "error RESP"
  private val numGen: Gen[Num]         = arbitrary[Long].map(Num.apply) :| "integer RESP"
  private val genBulkGen: Gen[GenBulk] = option(stringGen).map {
    case None    => NullBulk
    case Some(s) => Bulk(s)
  } :| "bulk string RESP"
  // replies nest no deeper than this: an array, a map, a set or a push holds more than one reply of its kind on average, so without a limit
  // one of them now and then grows without end
  private val maxDepth = 3

  private def genArrGen: Gen[GenArr]             = genArrGen(0)
  private def genArrGen(depth: Int): Gen[GenArr] =
    smallNumGen.flatMap { size =>
      option(listOfN(size, respGen(depth + 1))).map {
        case None    => NilArr
        case Some(v) => Arr(v)
      }
    } :| "array RESP"
  // protocol 3, with no NaN, as it isn't equal to itself
  private def resp3Gen: Gen[RESP]             = resp3Gen(0)
  private def resp3Gen(depth: Int): Gen[RESP] =
    lzy {
      oneOf(
        smallNumGen.flatMap(n => listOfN(n, zip(respGen(depth + 1), respGen(depth + 1)))).map(Dict.apply),
        smallNumGen.flatMap(n => listOfN(n, respGen(depth + 1))).map(Uniq.apply),
        smallNumGen.flatMap(n => listOfN(n, respGen(depth + 1))).map(Push.apply),
        oneOf(arbitrary[Double].suchThat(!_.isNaN), const(Double.PositiveInfinity), const(Double.NegativeInfinity)).map(Dbl.apply),
        arbitrary[Boolean].map(Bool.apply),
        arbitrary[BigInt].map(BigNum.apply),
        const(NullReply),
        zip(oneOf("txt", "mkd"), stringGen).map { case (f, t) => Verbatim(f, t) }
      )
    } :| "protocol 3 RESP"
  private def respGen: Gen[RESP]             = respGen(0)
  private def respGen(depth: Int): Gen[RESP] =
    lzy {
      if (depth >= maxDepth) frequency(2 -> strGen, 1 -> errGen, 2 -> numGen, 4 -> genBulkGen)
      else frequency(2                   -> strGen, 1 -> errGen, 2 -> numGen, 4 -> genBulkGen, 1 -> genArrGen(depth), 1 -> resp3Gen(depth))
    } :| "RESP"
  private def respListGen: Gen[List[RESP]] = smallNumGen.flatMap(listOfN(_, respGen)) :| "list of RESPs"

  private implicit val stringArb: Arbitrary[String]        = Arbitrary(stringGen)
  private implicit val invalidProtocolArb: Arbitrary[Char] = Arbitrary(invalidProtocolGen)
  private implicit val strArb: Arbitrary[Str]              = Arbitrary(strGen)
  private implicit val errArb: Arbitrary[Err]              = Arbitrary(errGen)
  private implicit val numArb: Arbitrary[Num]              = Arbitrary(numGen)
  private implicit val genBulkArb: Arbitrary[GenBulk]      = Arbitrary(genBulkGen)
  private implicit val genArrArb: Arbitrary[GenArr]        = Arbitrary(genArrGen)
  private implicit val respListArb: Arbitrary[List[RESP]]  = Arbitrary(respListGen)

  // the message of what fails to be read, as the reader gives it
  private def failing(reply: String): String = reply.RESP.left.getOrElse(s"read $reply")
  private def error(message: String): String = s"Err building the frame from buffer: $message"

  property("Reading an unknown type fails") {
    forAll((c: Char) => assert(failing(s"$c$CRLF").startsWith("Err building the frame from buffer"), c.toInt))
  }

  property("Simple strings are read") {
    forAll((s: String) => assertEquals(s"+$s$CRLF".RESP, Str(s)))
  }

  property("Simple strings are written") {
    forAll((s: Str) => assertEquals(s.wireFormat, s"+${s.value}$CRLF"))
  }

  property("Simple strings are read back as written") {
    forAll((s: Str) => assertEquals(s.roundTrip, s))
  }

  property("Errors are read") {
    forAll((s: String) => assertEquals(s"-$s$CRLF".RESP, Err(s)))
  }

  property("Errors are written") {
    forAll((e: Err) => assertEquals(e.wireFormat, s"-${e.message}$CRLF"))
  }

  property("Errors are read back as written") {
    forAll((e: Err) => assertEquals(e.roundTrip, e))
  }

  property("Integers are read") {
    forAll((l: Long) => assertEquals(s":$l$CRLF".RESP, Num(l)))
  }

  property("Integers are written") {
    forAll((n: Num) => assertEquals(n.wireFormat, s":${n.value}$CRLF"))
  }

  property("Integers are read back as written") {
    forAll((n: Num) => assertEquals(n.roundTrip, n))
  }

  test("A bulk string of a size below -1 fails to be read") {
    assertEquals(failing(s"$$-2${CRLF}bla$CRLF"), error("Expected a size of at least -1 but found -2"))
  }

  property("Bulk strings are read") {
    forAll { (os: Option[String]) =>
      os match {
        case None    => assertEquals(s"$$-1$CRLF".RESP, NullBulk)
        case Some(s) => assertEquals(s"$$${s.bytesLength}$CRLF$s$CRLF".RESP, Bulk(s))
      }
    }
  }

  property("Bulk strings are written") {
    forAll { (b: GenBulk) =>
      b match {
        case NullBulk => assertEquals(b.wireFormat, s"$$-1$CRLF")
        case Bulk(bs) => assertEquals(b.wireFormat, s"$$${bs.bytesLength}$CRLF$bs$CRLF")
      }
    }
  }

  property("Bulk strings are read back as written") {
    forAll((b: GenBulk) => assertEquals(b.roundTrip, b))
  }

  test("An array of a size below -1 fails to be read") {
    assertEquals(failing(s"*-2${CRLF}bla$CRLF"), error("Expected a size of at least -1 but found -2"))
  }

  property("Arrays are read") {
    forAll { (ors: Option[List[RESP]]) =>
      ors match {
        case None     => assertEquals(s"*-1$CRLF".RESP, NilArr)
        case Some(xs) => assertEquals(s"*${xs.length}$CRLF${xs.wireFormat}".RESP, Arr(xs))
      }
    }
  }

  property("Arrays are written") {
    forAll { (a: GenArr) =>
      a match {
        case NilArr  => assertEquals(a.wireFormat, s"*-1$CRLF")
        case Arr(xs) => assertEquals(a.wireFormat, s"*${xs.length}$CRLF${xs.wireFormat}")
      }
    }
  }

  property("Arrays are read back as written") {
    forAll((a: GenArr) => assertEquals(a.roundTrip, a))
  }

  property("Protocol 3 values are read back as written") {
    forAll(resp3Gen)(r => assertEquals(r.roundTrip, r))
  }

  property("Values are written one after the other") {
    forAll((resps: List[RESP]) => assertEquals(written(resps*), resps.foldLeft(ByteVector.empty)(_ ++ written(_))))
  }

  test("The numbers at either end, a double that isn't a number and bytes that aren't text are written") {
    assertEquals(Num(Long.MinValue).wireFormat, s":-9223372036854775808$CRLF")
    assertEquals(Num(Long.MaxValue).wireFormat, s":9223372036854775807$CRLF")
    assertEquals(Num(0L).wireFormat, s":0$CRLF")
    assertEquals(Dbl(Double.NaN).wireFormat, s",nan$CRLF")
    assertEquals(written(Bulk(hex"ff00fe")), hex"24330d0a" ++ hex"ff00fe" ++ hex"0d0a")
    assertEquals(Bulk("").wireFormat, s"$$0$CRLF$CRLF")
    assertEquals(Arr(Nil).wireFormat, s"*0$CRLF")
  }

  test("A writer grows past its first 512 bytes") {
    val big = Bulk(ByteVector.fill(100000L)(7))
    val all = written(Str("a"), big, Num(1L))
    assertEquals(all.size, 4L + 9L + 100000L + 2L + 4L)
    assertEquals(read(all), List(Str("a"), big, Num(1L)))
  }

  test("A map's keys and values are read in order") {
    assertEquals(
      s"%2$CRLF+a$CRLF:1$CRLF$$1${CRLF}b$CRLF*1${CRLF}_$CRLF".RESP,
      Dict(List(Str("a") -> Num(1), Bulk("b") -> Arr(NullReply)))
    )
    assertEquals(s"%0$CRLF".RESP, Dict(Nil))
  }

  test("Sets and pushes are read") {
    assertEquals(s"~2$CRLF$$1${CRLF}x$CRLF$$1${CRLF}y$CRLF".RESP, Uniq(List(Bulk("x"), Bulk("y"))))
    assertEquals(s">2$CRLF$$10${CRLF}invalidate${CRLF}_$CRLF".RESP, Push(List(Bulk("invalidate"), NullReply)))
  }

  test("Doubles are read, infinite ones and ones that aren't numbers too") {
    assertEquals(s",1.5$CRLF".RESP, Dbl(1.5))
    assertEquals(s",3$CRLF".RESP, Dbl(3d))
    assertEquals(s",1.23e+300$CRLF".RESP, Dbl(1.23e300))
    assertEquals(s",inf$CRLF".RESP, Dbl(Double.PositiveInfinity))
    assertEquals(s",-inf$CRLF".RESP, Dbl(Double.NegativeInfinity))
    assert(s",nan$CRLF".RESP.exists {
      case Dbl(d) => d.isNaN
      case _      => false
    })
    assertEquals(failing(s",one$CRLF"), error("Expected double but found one"))
  }

  test("Booleans, big numbers and the null are read") {
    assertEquals(s"#t$CRLF".RESP, Bool(true))
    assertEquals(s"#f$CRLF".RESP, Bool(false))
    assertEquals(failing(s"#x$CRLF"), error("Expected t or f but found x"))
    assertEquals(
      s"(3492890328409238509324850943850943825024385$CRLF".RESP,
      BigNum(BigInt("3492890328409238509324850943850943825024385"))
    )
    assertEquals(s"(-1$CRLF".RESP, BigNum(BigInt(-1)))
    assertEquals(s"_$CRLF".RESP, NullReply)
    assertEquals(failing(s"(12a$CRLF"), error("Expected big number but found 12a"))
    assertEquals(failing(s"_x$CRLF"), error("Expected nothing after _ but found x"))
  }

  test("A map with fewer entries than its size isn't read until the rest comes") {
    assertEquals(read(ByteVector(s"%2$CRLF+a$CRLF:1$CRLF".getBytes(UTF_8))), Nil)
  }

  test("A blob error is read as an error, and a verbatim string with its format") {
    assertEquals(s"!22${CRLF}SYNTAX invalid${CRLF}syntax$CRLF".RESP, Err(s"SYNTAX invalid${CRLF}syntax"))
    assertEquals(s"=15${CRLF}txt:Some string$CRLF".RESP, Verbatim("txt", "Some string"))
    assertEquals(
      failing(s"=4${CRLF}text$CRLF"),
      error("Expected a verbatim string to start with its format, like txt:, but found text")
    )
  }

  test("The attributes of a value are left out, and the value is read") {
    assertEquals(s"|1$CRLF+ttl$CRLF:3600$CRLF$$5${CRLF}value$CRLF".RESP, Bulk("value"))
    assertEquals(s"*2$CRLF|1$CRLF+a$CRLF#f$CRLF:1$CRLF:2$CRLF".RESP, Arr(Num(1), Num(2)))
  }

  test("Maps, sets and pushes of a negative size fail to be read") {
    assertEquals(failing(s"%-1$CRLF"), error("Expected a size of at least 0 but found -1"))
    assertEquals(failing(s"~-1$CRLF"), error("Expected a size of at least 0 but found -1"))
    assertEquals(failing(s">-1$CRLF"), error("Expected a size of at least 0 but found -1"))
  }

  test("A Bulk keeps bytes that aren't text as they are, on the way in and out") {
    val binary = hex"00ff0d0afe"
    val wire   = hex"24350d0a" ++ binary ++ hex"0d0a"
    val bulk   = Bulk(binary)

    assertEquals(read(wire), List(bulk))
    assertEquals(written(bulk), wire)
  }
  test("A Bulk compares by its bytes and reads them as text") {
    val text = Bulk("héllo")

    assertEquals(Bulk(text.bytes), text)
    assertEquals(Bulk(text.bytes).hashCode, text.hashCode)
    assertEquals(Bulk(text.bytes).value, "héllo")
    assertEquals(text.toString, "Bulk(héllo)")
    assert(Bulk(hex"ff") != Bulk(hex"fe"))
    assertEquals(Bulk(hex"ff").value, "\ufffd")
    Bulk("x") match { case Bulk(value) => assertEquals(value, "x") }
  }
}
