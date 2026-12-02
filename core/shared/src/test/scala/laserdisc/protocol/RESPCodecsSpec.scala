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
import scodec.{Attempt, Codec, Err as SErr}

object RESPCodecsSpec {
  private object functions {
    private final val attemptDecode = (bits: BitVector) => Codec[RESP].decodeValue(bits)
    private final val requireEncode = (resp: RESP) => Codec[RESP].encode(resp).require
    private final val stringToBytes = (s: String) => s.getBytes(UTF_8)

    final val stringToBytesLength: String => Int = stringToBytes andThen (bytes => bytes.length)

    final val stringToRESPAttempt: String => Attempt[RESP] = {
      val bitVectorFromString = (s: String) => BitVector(stringToBytes(s))
      bitVectorFromString andThen attemptDecode
    }

    val respToString: RESP => String = {
      val stringify = (bits: BitVector) => bits.bytes.decodeUtf8.fold(_.getMessage, identity)
      requireEncode andThen stringify
    }

    final val respSeqToString: Seq[RESP] => String = (xs: Seq[RESP]) => xs.map(respToString).mkString

    final val roundTripAttempt: RESP => Attempt[RESP] = requireEncode andThen attemptDecode
  }

  private implicit final class RichChar(private val underlying: Char) extends AnyVal {
    def toHex: String = BitVector.fromByte(underlying.toByte).toHex
  }

  private implicit final class RichString(private val underlying: String) extends AnyVal {
    def RESP: Either[SErr, RESP] = functions.stringToRESPAttempt(underlying).toEither
    def bytesLength: Int         = functions.stringToBytesLength(underlying)
  }

  private implicit final class RichRESP(private val underlying: RESP) extends AnyVal {
    def wireFormat: String = functions.respToString(underlying)
    def roundTrip: RESP    = functions.roundTripAttempt(underlying).require
  }

  private implicit final class RichSeqRESP(private val underlying: Seq[RESP]) extends AnyVal {
    def wireFormat: String = functions.respSeqToString(underlying)
  }
}

final class RESPCodecsSpec extends BaseSpec {
  import RESPCodecsSpec.*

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

  property("A RESP codec handling unknown protocol type fails with correct error message") {
    forAll { (c: Char) =>
      assertLeftEquals(
        s"$c".RESP.leftMap(_.messageWithContext),
        s"unidentified RESP type (Hex: ${c.toHex})"
      )
    }
  }

  property("A RESP codec handling simple strings decodes them correctly") {
    forAll((s: String) => assertEquals(s"+$s$CRLF".RESP, Str(s)))
  }

  property("A RESP codec handling simple strings decodes them correctly") {
    forAll((s: Str) => assertEquals(s.wireFormat, s"+${s.value}$CRLF"))
  }

  property("A RESP codec handling simple strings roundtrips with no errors") {
    forAll((s: Str) => assertEquals(s.roundTrip, s))
  }

  property("A RESP codec handling errors decodes them correctly") {
    forAll((s: String) => assertEquals(s"-$s$CRLF".RESP, Err(s)))
  }

  property("A RESP codec handling errors encodes them correctly") {
    forAll((e: Err) => assertEquals(e.wireFormat, s"-${e.message}$CRLF"))
  }

  property("A RESP codec handling errors roundtrips with no errors") {
    forAll((e: Err) => assertEquals(e.roundTrip, e))
  }

  property("A RESP codec handling integers decodes them correctly") {
    forAll((l: Long) => assertEquals(s":$l$CRLF".RESP, Num(l)))
  }

  property("A RESP codec handling integers encodes them correctly") {
    forAll((n: Num) => assertEquals(n.wireFormat, s":${n.value}$CRLF"))
  }

  property("A RESP codec handling integers roundtrips with no errors") {
    forAll((n: Num) => assertEquals(n.roundTrip, n))
  }

  property("A RESP codec handling bulk strings fails with correct error message when decoding size < -1") {
    assertLeftEquals(
      s"$$-2${CRLF}bla$CRLF".RESP.leftMap(_.messageWithContext),
      "size: failed to decode bulk-string of size -2"
    )
  }

  property("A RESP codec handling bulk strings decodes them correctly") {
    forAll { (os: Option[String]) =>
      os match {
        case None    => assertEquals(s"$$-1$CRLF".RESP, NullBulk)
        case Some(s) => assertEquals(s"$$${s.bytesLength}$CRLF$s$CRLF".RESP, Bulk(s))
      }
    }
  }

  property("A RESP codec handling bulk strings encodes them correctly") {
    forAll { (b: GenBulk) =>
      b match {
        case NullBulk => assertEquals(b.wireFormat, s"$$-1$CRLF")
        case Bulk(bs) => assertEquals(b.wireFormat, s"$$${bs.bytesLength}$CRLF$bs$CRLF")
      }
    }
  }

  property("A RESP codec handling bulk strings roundtrips with no errors") {
    forAll((b: GenBulk) => assertEquals(b.roundTrip, b))
  }

  property("A RESP codec handling arrays fails with correct error message when decoding size < -1") {
    assertLeftEquals(
      s"*-2${CRLF}bla$CRLF".RESP.leftMap(_.messageWithContext),
      "size: failed to decode array of size -2"
    )
  }

  property("A RESP codec handling bulk strings decodes them correctly") {
    forAll { (ors: Option[List[RESP]]) =>
      ors match {
        case None     => assertEquals(s"*-1$CRLF".RESP, NilArr)
        case Some(xs) => assertEquals(s"*${xs.length}$CRLF${xs.wireFormat}".RESP, Arr(xs))
      }
    }
  }

  property("A RESP codec handling bulk strings encodes them correctly") {
    forAll { (a: GenArr) =>
      a match {
        case NilArr  => assertEquals(a.wireFormat, s"*-1$CRLF")
        case Arr(xs) => assertEquals(a.wireFormat, s"*${xs.length}$CRLF${xs.wireFormat}")
      }
    }
  }

  property("A RESP codec handling bulk strings roundtrips with no errors") {
    forAll((a: GenArr) => assertEquals(a.roundTrip, a))
  }

  property("A RESP codec handling protocol 3 values roundtrips with no errors") {
    forAll(resp3Gen)(r => assertEquals(r.roundTrip, r))
  }

  test("A RESP codec reads a map's keys and values in order") {
    assertEquals(s"%2$CRLF+a$CRLF:1$CRLF$$1${CRLF}b$CRLF*1${CRLF}_$CRLF".RESP, Dict(List(Str("a") -> Num(1), Bulk("b") -> Arr(NullReply))))
    assertEquals(s"%0$CRLF".RESP, Dict(Nil))
  }

  test("A RESP codec reads sets and pushes") {
    assertEquals(s"~2$CRLF$$1${CRLF}x$CRLF$$1${CRLF}y$CRLF".RESP, Uniq(List(Bulk("x"), Bulk("y"))))
    assertEquals(s">2$CRLF$$10${CRLF}invalidate${CRLF}_$CRLF".RESP, Push(List(Bulk("invalidate"), NullReply)))
  }

  test("A RESP codec reads doubles, infinite ones and ones that aren't numbers") {
    assertEquals(s",1.5$CRLF".RESP, Dbl(1.5))
    assertEquals(s",3$CRLF".RESP, Dbl(3d))
    assertEquals(s",1.23e+300$CRLF".RESP, Dbl(1.23e300))
    assertEquals(s",inf$CRLF".RESP, Dbl(Double.PositiveInfinity))
    assertEquals(s",-inf$CRLF".RESP, Dbl(Double.NegativeInfinity))
    assert(s",nan$CRLF".RESP.exists {
      case Dbl(d) => d.isNaN
      case _      => false
    })
    assertLeftEquals(s",one$CRLF".RESP.leftMap(_.messageWithContext), "Expected double but found one")
  }

  test("A RESP codec reads booleans, big numbers and the null") {
    assertEquals(s"#t$CRLF".RESP, Bool(true))
    assertEquals(s"#f$CRLF".RESP, Bool(false))
    assertLeftEquals(s"#x$CRLF".RESP.leftMap(_.messageWithContext), "Expected t or f but found x")
    assertEquals(s"(3492890328409238509324850943850943825024385$CRLF".RESP, BigNum(BigInt("3492890328409238509324850943850943825024385")))
    assertEquals(s"(-1$CRLF".RESP, BigNum(BigInt(-1)))
    assertEquals(s"_$CRLF".RESP, NullReply)
    assertLeftEquals(s"(12a$CRLF".RESP.leftMap(_.messageWithContext), "Expected big number but found 12a")
    assertLeftEquals(s"_x$CRLF".RESP.leftMap(_.messageWithContext), "Expected nothing after _ but found x")
  }

  test("A RESP codec writes a double that isn't a number as nan") {
    assertEquals(Dbl(Double.NaN).wireFormat, s",nan$CRLF")
  }

  test("A RESP codec fails on a map with fewer entries than its size") {
    assertLeftEquals(s"%2$CRLF+a$CRLF:1$CRLF".RESP.leftMap(_.messageWithContext), "Insufficient number of elements: decoded 2 instead of 4")
  }

  test("A RESP codec reads a blob error as an error, and a verbatim string with its format") {
    assertEquals(s"!22${CRLF}SYNTAX invalid${CRLF}syntax$CRLF".RESP, Err(s"SYNTAX invalid${CRLF}syntax"))
    assertEquals(s"=15${CRLF}txt:Some string$CRLF".RESP, Verbatim("txt", "Some string"))
    assertLeftEquals(
      s"=4${CRLF}text$CRLF".RESP.leftMap(_.messageWithContext),
      "Expected a verbatim string to start with its format, like txt:, but found text"
    )
  }

  test("A RESP codec leaves out the attributes of a value, and reads the value") {
    assertEquals(s"|1$CRLF+ttl$CRLF:3600$CRLF$$5${CRLF}value$CRLF".RESP, Bulk("value"))
    assertEquals(s"*2$CRLF|1$CRLF+a$CRLF#f$CRLF:1$CRLF:2$CRLF".RESP, Arr(Num(1), Num(2)))
  }

  test("A RESP codec handling maps, sets and pushes fails when their size is negative") {
    assertLeftEquals(s"%-1$CRLF".RESP.leftMap(_.messageWithContext), "size: failed to decode map of size -1")
    assertLeftEquals(s"~-1$CRLF".RESP.leftMap(_.messageWithContext), "size: failed to decode set of size -1")
    assertLeftEquals(s">-1$CRLF".RESP.leftMap(_.messageWithContext), "size: failed to decode push of size -1")
  }

  test("A Bulk keeps bytes that aren't text as they are, on the way in and out") {
    val binary = hex"00ff0d0afe".bits
    val wire   = hex"24350d0a".bits ++ binary ++ hex"0d0a".bits
    val bulk   = Bulk(binary.bytes)

    assertEquals(Codec[RESP].decode(wire).map(_.value), Attempt.successful(bulk: RESP))
    assertEquals(Codec[RESP].encode(bulk), Attempt.successful(wire))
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
