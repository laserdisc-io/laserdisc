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

import scodec.Err.{General, MatchingDiscriminatorNotFound}
import scodec.bits.*
import scodec.codecs.{bytes, filtered, fixedSizeBytes}
import scodec.{Attempt, Codec, DecodeResult, Decoder, Err as SErr, SizeBound}

import scala.annotation.tailrec

/** A reply from the server, in RESP2, the format Redis replies in ([[https://redis.io/docs/latest/develop/reference/protocol-spec/ its
  * specification]]): a status ([[Str]]), an error ([[Err]]), an integer ([[Num]]), a string ([[Bulk]]) or an array ([[Arr]]), or nil
  * ([[NullBulk]] or [[NilArr]])
  */
sealed trait RESP extends AnyRef with Serializable

/** A status, a short line of text such as `OK`
  *
  * {{{
  * val s: Str = Str("OK")
  * }}}
  */
final case class Str(value: String) extends RESP
object Str {
  final def apply[A](a: A)(implicit A: Show[A]): Str = new Str(A.show(a))
}

/** An error the server replied with, such as `WRONGTYPE Operation against a key holding the wrong kind of value`. It's also an exception,
  * without a stack trace, so that a failed command can give it as its `Left`
  *
  * {{{
  * val e: Err = Err("ERR unknown command")
  * }}}
  */
final case class Err(message: String) extends RuntimeException(message, null, true, false) with RESP

/** An integer. Some commands reply 1 or 0 for yes or no
  *
  * {{{
  * val n: Num = Num(42)
  * }}}
  */
final case class Num(value: Long) extends RESP

/** A string, or nil: a [[Bulk]], or [[NullBulk]], as a missing key's value is
  *
  * {{{
  * val b: Bulk      = Bulk("some string")
  * val nb: NullBulk = NullBulk
  * }}}
  */
sealed trait GenBulk extends RESP
case object NullBulk extends GenBulk

/** A string, as the bytes the server sent, which may not be text, as with what DUMP replies. `value` reads them as UTF-8, replacing any
  * bytes that aren't valid UTF-8, so it doesn't always say what `bytes` does
  */
final class Bulk private (val bytes: ByteVector, text: =>String) extends GenBulk {
  lazy val value: String = text

  override def equals(other: Any): Boolean = other match {
    case that: Bulk => bytes == that.bytes
    case _          => false
  }
  override def hashCode: Int    = bytes.hashCode
  override def toString: String = s"Bulk($value)"
}
object Bulk {
  final def apply(bytes: ByteVector): Bulk            = new Bulk(bytes, new String(bytes.toArray, UTF_8))
  final def apply(value: String): Bulk                = new Bulk(ByteVector.view(value.getBytes(UTF_8)), value)
  final def apply[A](a: A)(implicit A: Show[A]): Bulk = A.bulk(a)

  final def unapply(bulk: Bulk): Some[String] = Some(bulk.value)

  implicit final val bulkShow: Show[Bulk] = Show.bulkShow
}

/** An array, or nil: an [[Arr]], or [[NilArr]]
  *
  * {{{
  * val arr: Arr      = Arr(List(Str("hello"), Str("world")))
  * val nonEmpty: Arr = Arr(Str("hello"), Str("world"))
  * val empty: Arr    = Arr(List.empty)
  * val nil: NilArr   = NilArr
  * }}}
  */
sealed trait GenArr extends RESP
case object NilArr  extends GenArr

/** An array of replies, which may be empty. `Arr(one, rest*)` makes one with at least one element */
final case class Arr(elements: List[RESP]) extends GenArr {
  override def toString: String = s"Arr(${elements.mkString(COMMA)})"
}
object Arr {
  final def apply(one: RESP, rest: RESP*): Arr = new Arr(one +: rest.toList)

  /** An array whose elements are all `A`s, to say how to read a reply whose elements are all of one RESP type, like a script's table of
    * numbers: `Arr.Of[Num]`. With `Arr.Of[OrNullBulk[Bulk]]`, an element may also be missing (see [[OneOf]])
    */
  final class Of[A] private[protocol] (private[protocol] val elements: List[RESP])

  /** An array of pairs laid out flat, `[a, b, a, b…]`, to say how to read a reply like ZRANGE's members and scores:
    * `Arr.OfPairs[Bulk, Bulk]`, or one made of names and values: `Arr.OfPairs[Bulk, RESP]`
    */
  final class OfPairs[A, B] private[protocol] (private[protocol] val elements: List[RESP])

  /** An array of a fixed number of elements, each with a type of its own, to say how to read a reply like SCAN's cursor and keys:
    * `Arr.AsTuple[Bulk *: Arr.Of[Bulk] *: EmptyTuple]`. With a [[OneOf]] at a position, like `OrNilArr[Arr.Of[Bulk]]`, that element may
    * also be missing
    */
  final class AsTuple[T <: Tuple] private[protocol] (private[protocol] val elements: List[RESP])

  /** An array that starts like an [[AsTuple]] and goes on with any number of `E`s, to say how to read a reply like CLUSTER SLOTS' ranges,
    * with a first and last slot and a primary, then the replicas: `Arr.AsTupleThen[Num *: Num *: Node *: EmptyTuple, Node]`. It's read as
    * what's at the positions and a `Seq` of the rest. With `RESP` as `E`, it can also be read as what's at the positions alone, leaving out
    * what follows, for replies that newer versions add to, like SLOWLOG's entries
    */
  final class AsTupleThen[T <: Tuple, E] private[protocol] (private[protocol] val elements: List[RESP])
}

/** RESP3 [[https://redis.io/docs/latest/develop/reference/protocol-spec/#maps Maps]]: pairs of keys and values, in the order the server
  * sent them. Protocol 2 sends the same as an [[Arr]] of keys and values one after the other
  */
final case class Dict(entries: List[(RESP, RESP)]) extends RESP

object Dict {

  /** A map whose keys are `K`s and whose values are `V`s, as for HGETALL under RESP3: `Dict.Of[Bulk, Bulk]`. It's read into what
    * [[Arr.OfPairs]] of the same is, which is how RESP2 sends it
    */
  final class Of[K, V] private[protocol] (private[protocol] val entries: List[(RESP, RESP)])
}

/** RESP3 [[https://redis.io/docs/latest/develop/reference/protocol-spec/#sets Sets]]: elements that are all different, in the order the
  * server sent them. Protocol 2 sends the same as an [[Arr]]
  */
final case class Uniq(elements: List[RESP]) extends RESP

object Uniq {

  /** A set whose elements are all `A`s, as for SMEMBERS under RESP3: `Uniq.Of[Bulk]`. It's read into a `Seq`, as [[Arr.Of]] is, which is
    * how RESP2 sends it
    */
  final class Of[A] private[protocol] (private[protocol] val elements: List[RESP])
}

/** RESP3 [[https://redis.io/docs/latest/develop/reference/protocol-spec/#pushes Pushes]]: what the server sends without being asked, like a
  * message of a channel subscribed to or a notice that a tracked key changed. It isn't the reply to any command
  */
final case class Push(elements: List[RESP]) extends RESP

/** RESP3 [[https://redis.io/docs/latest/develop/reference/protocol-spec/#doubles Doubles]], which can be infinite or not a number. Protocol
  * 2 sends a [[Bulk]] of its text instead
  */
final case class Dbl(value: Double) extends RESP
object Dbl {

  /** A double as Redis writes it: infinite ones as inf and -inf, and whole ones without a fraction, the same on every platform */
  private[laserdisc] final def text(d: Double): String =
    if (d.isNaN) "nan"
    else if (d.isPosInfinity) "inf"
    else if (d.isNegInfinity) "-inf"
    else Numbers.show(d)
}

/** RESP3 [[https://redis.io/docs/latest/develop/reference/protocol-spec/#booleans Booleans]] */
final case class Bool(value: Boolean) extends RESP

/** RESP3 [[https://redis.io/docs/latest/develop/reference/protocol-spec/#big-numbers Big numbers]], for integers that don't fit in a
  * [[Num]]
  */
final case class BigNum(value: BigInt) extends RESP

/** RESP3 [[https://redis.io/docs/latest/develop/reference/protocol-spec/#nulls Null]], the one null of protocol 3, where protocol 2 sends a
  * [[NullBulk]] or a [[NilArr]]
  */
case object NullReply extends RESP

/** RESP3 [[https://redis.io/docs/latest/develop/reference/protocol-spec/#verbatim-strings Verbatim strings]]: text, with what kind of text
  * it is, like `txt` or `mkd`. Protocol 2 sends a [[Bulk]] of the text instead
  */
final case class Verbatim(format: String, value: String) extends RESP

sealed trait RESPCodecs extends BitVectorSyntax {
  protected final val utf8Codec           = new LenientStringCodec(UTF_8)
  protected final val BitsInByte          = 8L
  protected final val plus: BitVector     = hex"2b".bits
  protected final val minus: BitVector    = hex"2d".bits
  protected final val colon: BitVector    = hex"3a".bits
  protected final val dollar: BitVector   = hex"24".bits
  protected final val star: BitVector     = hex"2a".bits
  protected final val percent: BitVector  = hex"25".bits
  protected final val tilde: BitVector    = hex"7e".bits
  protected final val greater: BitVector  = hex"3e".bits
  protected final val pipe: BitVector     = hex"7c".bits
  protected final val comma: BitVector    = hex"2c".bits
  protected final val hash: BitVector     = hex"23".bits
  protected final val paren: BitVector    = hex"28".bits
  protected final val under: BitVector    = hex"5f".bits
  protected final val bang: BitVector     = hex"21".bits
  protected final val equal: BitVector    = hex"3d".bits
  protected final val crlf: BitVector     = ByteVector(CR_CH.toByte, LF_CH.toByte).bits
  protected final val minusOne: BitVector = hex"2d31".bits
  protected final val zero: BitVector     = hex"30".bits
  private final val crlfSize              = crlf.size
  private[protocol] final val crlfBytes   = crlf.bytes
  private final val crlfBytesSize         = crlfBytes.size

  private final def crlfTerminatedFrom(from: Long) =
    new Codec[BitVector] {
      override final val sizeBound: SizeBound                                      = SizeBound.unknown
      override final def encode(bits: BitVector): Attempt[BitVector]               = Attempt.successful(bits ++ crlf)
      override final def decode(bits: BitVector): Attempt[DecodeResult[BitVector]] = {
        val i = Crlf.indexIn(bits.bytes, from)
        if (i == -1)
          Attempt.failure(new MatchingDiscriminatorNotFound("Does not contain 'CRLF' termination bytes"))
        else Attempt.successful(DecodeResult(bits.take(i * BitsInByte), bits.drop(i * BitsInByte + crlfSize)))
      }
    }

  private final def crlfTerminatedCodec[A](baseCodec: Codec[A], from: Long = 0L): Codec[A] =
    filtered(baseCodec, crlfTerminatedFrom(from))

  // the most bytes a bulk string, or elements an array, can declare: a reply that big can't be held in memory, and a bigger size would
  // overflow the arithmetic that finds where the reply ends
  private[protocol] final val MaxSize: Long = Int.MaxValue.toLong

  // the most bytes a line can have, from the byte that starts it: a size or a number has at most 20 digits and a sign, and a double, a
  // boolean or a null fewer characters still, while a status, an error or a big number can be as long as the server makes it, so it has a
  // bulk string's limit
  private[protocol] final val MaxNumberLine: Long = 32L
  private final val numberLines: Set[Byte]        =
    List(dollar, star, colon, percent, tilde, greater, pipe, bang, equal, comma, hash, under).map(_.toByte()).toSet
  private[protocol] final def maxLine(first: Byte): Long = if (numberLines(first)) MaxNumberLine else MaxSize

  // the most arrays a reply can nest: decoding goes one level deeper on the stack for each, and no reply nests more than a handful
  private[protocol] final val MaxDepth: Int = 128

  private final val crlfTerminatedStringCodec: Codec[String] = crlfTerminatedCodec(utf8Codec)
  private final val crlfTerminatedLongCodec: Codec[Long]     = {
    @inline def parseLong(s: String) =
      Numbers.toLong(s).fold[Attempt[Long]](Attempt.failure(SErr(s"Expected long but found $s")))(Attempt.successful)
    crlfTerminatedStringCodec.narrow(parseLong(_), Show[Long].show)
  }
  private final val strCodec: Codec[Str]      = crlfTerminatedStringCodec.xmap[Str](Str.apply, _.value)
  private final val errCodec: Codec[Err]      = crlfTerminatedStringCodec.xmap[Err](Err.apply, _.message)
  private final val numCodec: Codec[Num]      = crlfTerminatedLongCodec.xmap[Num](Num.apply, _.value)
  private final val bulkCodec: Codec[GenBulk] = new Codec[GenBulk] {
    private final val nullBulkBits = minusOne ++ crlf
    private final val decoder      = crlfTerminatedLongCodec.flatMap {
      case -1                                   => Decoder.liftAttempt(Attempt.successful(NullBulk))
      case size if size >= 0 && size <= MaxSize =>
        fixedSizeBytes(size + crlfBytesSize, crlfTerminatedCodec(bytes, size)).map(Bulk(_))
      case badSize => Decoder.liftAttempt(Attempt.failure(failDec(badSize)))
    }
    private final def failDec(badSize: Long)            = General(s"failed to decode bulk-string of size $badSize", List("size"))
    private final def failEnc(bulk: GenBulk, err: SErr) =
      General(s"failed to encode size of [$bulk]: ${err.messageWithContext}", List("size"))

    override final def sizeBound: SizeBound                      = SizeBound.unknown
    override final def encode(bulk: GenBulk): Attempt[BitVector] =
      bulk match {
        case NullBulk => Attempt.successful(nullBulkBits)
        case b: Bulk  =>
          crlfTerminatedLongCodec.encode(b.bytes.size).mapErr(failEnc(bulk, _)).map(_ ++ b.bytes.bits ++ crlf)
      }
    override final def decode(buffer: BitVector): Attempt[DecodeResult[GenBulk]] = decoder.decode(buffer)
  }
  private final val arrCodec: Codec[GenArr] = new Codec[GenArr] {
    private final val nilArrBits                                                        = minusOne ++ crlf
    private final val emptyArrBits                                                      = zero ++ crlf
    private final def checkSize(v: List[RESP], expectedSize: Long): Attempt[List[RESP]] =
      if (v.size == expectedSize) Attempt.successful(v)
      else Attempt.failure(SErr(s"Insufficient number of elements: decoded ${v.size} instead of $expectedSize"))
    private final val decoder = crlfTerminatedLongCodec.flatMap {
      case -1                                  => Decoder.liftAttempt(Attempt.successful(NilArr))
      case 0                                   => Decoder.liftAttempt(Attempt.successful(Arr(List.empty)))
      case size if size > 0 && size <= MaxSize =>
        Decoder(ScodecCompat.decodeList(respCodec, Some(size.toInt))(_)).emap(checkSize(_, size)).map(Arr.apply)
      case badSize => Decoder.liftAttempt(Attempt.failure(failDec(badSize)))
    }
    private final def failDec(badSize: Long)          = General(s"failed to decode array of size $badSize", List("size"))
    private final def failEnc(arr: GenArr, err: SErr) =
      General(s"failed to encode size of [$arr]: ${err.messageWithContext}", List("size"))

    override final val sizeBound: SizeBound                    = SizeBound.unknown
    override final def encode(arr: GenArr): Attempt[BitVector] =
      arr match {
        case NilArr              => Attempt.successful(nilArrBits)
        case Arr(v) if v.isEmpty => Attempt.successful(emptyArrBits)
        case Arr(v)              =>
          crlfTerminatedLongCodec
            .encode(v.size.toLong)
            .mapErr(failEnc(arr, _))
            .flatMap(size => ScodecCompat.encodeList(respCodec)(v).map(size ++ _))
      }
    override final def decode(bits: BitVector): Attempt[DecodeResult[GenArr]] = decoder.decode(bits)
  }

  // protocol 3: the size of what follows, which is never missing, or the bytes of a blob error or of a verbatim string
  private final def sizeOf(what: String): Codec[Long] =
    crlfTerminatedLongCodec.exmap(
      size => if (size >= 0) Attempt.successful(size) else Attempt.failure(General(s"failed to decode $what of size $size", List("size"))),
      size => Attempt.successful(size)
    )
  private final def sizedBytesCodec(what: String): Codec[ByteVector] = new Codec[ByteVector] {
    private final val size                                                        = sizeOf(what)
    override final def sizeBound: SizeBound                                       = SizeBound.unknown
    override final def encode(bytes: ByteVector): Attempt[BitVector]              = size.encode(bytes.size).map(_ ++ bytes.bits ++ crlf)
    override final def decode(bits: BitVector): Attempt[DecodeResult[ByteVector]] =
      size.decode(bits).flatMap(r => fixedSizeBytes(r.value + crlfBytesSize, crlfTerminatedCodec(bytes, r.value)).decode(r.remainder))
  }
  private final def elementsCodec(what: String, perElement: Int): Codec[List[RESP]] = new Codec[List[RESP]] {
    private final val size                                       = sizeOf(what)
    override final def sizeBound: SizeBound                      = SizeBound.unknown
    override final def encode(v: List[RESP]): Attempt[BitVector] =
      size.encode(v.size.toLong / perElement).flatMap(s => ScodecCompat.encodeList(respCodec)(v).map(s ++ _))
    override final def decode(bits: BitVector): Attempt[DecodeResult[List[RESP]]] =
      size.decode(bits).flatMap { r =>
        val count = r.value * perElement
        if (count == 0L) Attempt.successful(DecodeResult(Nil, r.remainder))
        else
          ScodecCompat.decodeList(respCodec, Some(count.toInt))(r.remainder).flatMap { decoded =>
            if (decoded.value.size == count) Attempt.successful(decoded)
            else Attempt.failure(SErr(s"Insufficient number of elements: decoded ${decoded.value.size} instead of $count"))
          }
      }
  }
  private final val dictCodec: Codec[Dict] = elementsCodec("map", 2).xmap[Dict](
    elements => Dict(elements.grouped(2).collect { case k :: v :: Nil => k -> v }.toList),
    _.entries.flatMap { case (k, v) => List(k, v) }
  )
  private final val uniqCodec: Codec[Uniq] = elementsCodec("set", 1).xmap[Uniq](Uniq.apply, _.elements)
  private final val pushCodec: Codec[Push] = elementsCodec("push", 1).xmap[Push](Push.apply, _.elements)
  private final val dblCodec: Codec[Dbl]   = crlfTerminatedStringCodec.narrow(
    s => Numbers.toDouble(s).fold[Attempt[Dbl]](Attempt.failure(SErr(s"Expected double but found $s")))(d => Attempt.successful(Dbl(d))),
    dbl => Dbl.text(dbl.value)
  )
  private final val boolCodec: Codec[Bool] = crlfTerminatedStringCodec.narrow(
    {
      case "t"   => Attempt.successful(Bool(true))
      case "f"   => Attempt.successful(Bool(false))
      case other => Attempt.failure(SErr(s"Expected t or f but found $other"))
    },
    b => if (b.value) "t" else "f"
  )
  private final val bigNumCodec: Codec[BigNum] = {
    def parseBigNum(s: String): Attempt[BigNum] =
      try Attempt.successful(BigNum(BigInt(s)))
      catch { case _: NumberFormatException => Attempt.failure(SErr(s"Expected big number but found $s")) }
    crlfTerminatedStringCodec.narrow(parseBigNum(_), n => Show[BigInt].show(n.value))
  }
  private final val nullCodec: Codec[NullReply.type] = crlfTerminatedStringCodec.narrow(
    s => if (s.isEmpty) Attempt.successful(NullReply) else Attempt.failure(SErr(s"Expected nothing after _ but found $s")),
    _ => ""
  )
  private final val blobErrCodec: Codec[Err] =
    sizedBytesCodec("blob error").xmap[Err](b => Err(new String(b.toArray, UTF_8)), e => ByteVector.view(e.message.getBytes(UTF_8)))
  private final val verbatimCodec: Codec[Verbatim] = sizedBytesCodec("verbatim string").exmap[Verbatim](
    b => {
      val text = new String(b.toArray, UTF_8)
      if (text.length >= 4 && text.charAt(3) == ':') Attempt.successful(Verbatim(text.take(3), text.drop(4)))
      else Attempt.failure(SErr(s"Expected a verbatim string to start with its format, like txt:, but found $text"))
    },
    v => Attempt.successful(ByteVector.view(s"${v.format}:${v.value}".getBytes(UTF_8)))
  )
  // attributes describe the value that follows them: they're read and left out, as no server sends them yet
  private final val attributedCodec: Codec[RESP] = new Codec[RESP] {
    private final val attributes                                            = elementsCodec("attribute", 2)
    override final def sizeBound: SizeBound                                 = SizeBound.unknown
    override final def encode(value: RESP): Attempt[BitVector]              = respCodec.encode(value)
    override final def decode(bits: BitVector): Attempt[DecodeResult[RESP]] =
      attributes.decode(bits).flatMap(r => respCodec.decode(r.remainder))
  }

  implicit final val respCodec: Codec[RESP] = new Codec[RESP] {
    override final val sizeBound: SizeBound                    = SizeBound.unknown
    override final def encode(value: RESP): Attempt[BitVector] =
      value match {
        case str: Str      => strCodec.encode(str).map(plus ++ _)
        case err: Err      => errCodec.encode(err).map(minus ++ _)
        case num: Num      => numCodec.encode(num).map(colon ++ _)
        case bulk: GenBulk => bulkCodec.encode(bulk).map(dollar ++ _)
        case arr: GenArr   => arrCodec.encode(arr).map(star ++ _)
        case dict: Dict    => dictCodec.encode(dict).map(percent ++ _)
        case uniq: Uniq    => uniqCodec.encode(uniq).map(tilde ++ _)
        case push: Push    => pushCodec.encode(push).map(greater ++ _)
        case dbl: Dbl      => dblCodec.encode(dbl).map(comma ++ _)
        case bool: Bool    => boolCodec.encode(bool).map(hash ++ _)
        case big: BigNum   => bigNumCodec.encode(big).map(paren ++ _)
        case NullReply     => nullCodec.encode(NullReply).map(under ++ _)
        case v: Verbatim   => verbatimCodec.encode(v).map(equal ++ _)
      }
    override final def decode(bits: BitVector): Attempt[DecodeResult[RESP]] =
      bits.consumeThen(BitsInByte)(
        s => Attempt.failure(SErr(s)),
        {
          case (`plus`, remainder)    => strCodec.decode(remainder)
          case (`minus`, remainder)   => errCodec.decode(remainder)
          case (`colon`, remainder)   => numCodec.decode(remainder)
          case (`dollar`, remainder)  => bulkCodec.decode(remainder)
          case (`star`, remainder)    => arrCodec.decode(remainder)
          case (`percent`, remainder) => dictCodec.decode(remainder)
          case (`tilde`, remainder)   => uniqCodec.decode(remainder)
          case (`greater`, remainder) => pushCodec.decode(remainder)
          case (`comma`, remainder)   => dblCodec.decode(remainder)
          case (`hash`, remainder)    => boolCodec.decode(remainder)
          case (`paren`, remainder)   => bigNumCodec.decode(remainder)
          case (`under`, remainder)   => nullCodec.decode(remainder)
          case (`bang`, remainder)    => blobErrCodec.decode(remainder)
          case (`equal`, remainder)   => verbatimCodec.decode(remainder)
          case (`pipe`, remainder)    => attributedCodec.decode(remainder)
          case (other, _)             => Attempt.failure(SErr(s"unidentified RESP type (Hex: ${other.toHex})"))
        }
      )
    override final val toString: String = "RESP"
  }
}

final case class RESPDecErr(message: String) extends RuntimeException(message, null, true, false)

object RESPDecErr {
  private[laserdisc] final val MaxLength = 1000

  /** A reply in a message can be as long as the reply itself: what's past 1000 characters is cut, saying how much was left out */
  private[laserdisc] final def capped(message: String): String =
    if (message.length <= MaxLength) message else s"${message.take(MaxLength)}… (${message.length - MaxLength} more characters)"

  def apply(message: String): RESPDecErr = new RESPDecErr(capped(message))

  /** A reply, or a value read from one, as an error shows it: up to [[MaxLength]] characters, with … when there's more, without writing out
    * the rest, however big the reply is
    */
  private[laserdisc] final def shown(a: Any): String = {
    val out                  = new java.lang.StringBuilder
    def full: Boolean        = out.length > MaxLength
    def add(s: String): Unit =
      if (!full) {
        out.append(s, 0, math.min(s.length, MaxLength + 1 - out.length))
        ()
      }
    def wrapped(name: String, inner: =>Unit): Unit = {
      add(s"$name(")
      inner
      add(")")
    }
    def all[A](elements: List[A])(one: A => Unit): Unit = {
      val each = elements.iterator
      if (each.hasNext) one(each.next())
      while (!full && each.hasNext) {
        add(COMMA)
        one(each.next())
      }
    }
    def entry(pair: (RESP, RESP)): Unit = {
      val (key, value) = pair
      go(key)
      add(" -> ")
      go(value)
    }
    def go(a: Any): Unit =
      if (!full) a match {
        case bulk: Bulk             => wrapped("Bulk", add(new String(bulk.bytes.take(MaxLength.toLong + 1L).toArray, UTF_8)))
        case Arr(elements)          => wrapped("Arr", all(elements)(go))
        case Uniq(elements)         => wrapped("Uniq", all(elements)(go))
        case Push(elements)         => wrapped("Push", all(elements)(go))
        case Dict(pairs)            => wrapped("Dict", all(pairs)(entry))
        case Verbatim(format, text) => wrapped("Verbatim", all(List(format, text))(add))
        case Str(value)             => wrapped("Str", add(value))
        case Err(message)           => wrapped("Err", add(message))
        case one: OneOf[?]          => go(one.value)
        case text: String           => add(text)
        case other                  => add(other.toString)
      }
    go(a)
    if (full) {
      out.setLength(MaxLength)
      out.append('…')
      ()
    }
    out.toString
  }
}

sealed trait RESPFunctions { this: RESPCodecs =>

  import BitVectorDecoding.*

  private final val readDiscriminator: BitVector => ((BitVector, BitVector) => Either[String, State]) => Either[String, State] =
    bits => f => bits.consumeThen(BitsInByte)(_.asLeft, f)

  private final val plusByte   = plus.toByte()
  private final val minusByte  = minus.toByte()
  private final val colonByte  = colon.toByte()
  private final val dollarByte = dollar.toByte()
  private final val starByte   = star.toByte()
  // protocol 3
  private final val percentByte = percent.toByte()
  private final val tildeByte   = tilde.toByte()
  private final val greaterByte = greater.toByte()
  private final val pipeByte    = pipe.toByte()
  private final val commaByte   = comma.toByte()
  private final val hashByte    = hash.toByte()
  private final val parenByte   = paren.toByte()
  private final val underByte   = under.toByte()
  private final val bangByte    = bang.toByte()
  private final val equalByte   = equal.toByte()

  final val stateOf: BitVector => Either[String, State] = bits =>
    readDiscriminator(bits) { (_, _) =>
      scan(bits.bytes.compact, 0L, Nil).map {
        case Scanned(end) if end * BitsInByte == bits.size => Complete
        case Scanned(end)           => CompleteWithRemainder(bits.take(end * BitsInByte), bits.drop(end * BitsInByte))
        case Stopped(_, _, 0L)      => Incomplete
        case Stopped(_, _, missing) => MissingBits(missing)
      }
    }

  /** Looks for the end of a frame from the start of an element, knowing how many more elements each of the arrays it's in is waiting for: a
    * frame arriving in pieces is only looked at once, however many pieces it comes in
    */
  @tailrec
  private[protocol] final def scan(buffer: ByteVector, from: Long, open: List[Long]): Either[String, Scan] =
    if (from >= buffer.size) Right(Stopped(from, open, 0L))
    else
      element(buffer, from) match {
        case Left(e)                => Left(e)
        case Right(Short(missing))  => Right(Stopped(from, open, missing))
        case Right(Opened(next, n)) =>
          if (open.lengthCompare(MaxDepth) >= 0) Left(s"Expected arrays nested at most $MaxDepth deep")
          else scan(buffer, next, n :: open)
        case Right(Finished(next)) =>
          closing(open) match {
            case Nil       => Right(Scanned(next))
            case stillOpen => scan(buffer, next, stillOpen)
          }
      }

  // an element ends the arrays it's the last element of
  @tailrec
  private final def closing(open: List[Long]): List[Long] =
    open match {
      case 1L :: outer => closing(outer)
      case n :: outer  => (n - 1L) :: outer
      case Nil         => Nil
    }

  private final def element(buffer: ByteVector, from: Long): Either[String, Element] = {
    val eol = Crlf.indexIn(buffer, from)
    buffer(from) match {
      case _ if eol == -1L && isDiscriminator(buffer(from))                       => Right(Short(0L))
      case first if eol - from > MaxNumberLine && maxLine(first) == MaxNumberLine =>
        Left(s"Expected a line of at most $MaxNumberLine bytes")
      case `plusByte` | `minusByte` | `colonByte` | `commaByte` | `hashByte` | `parenByte` | `underByte` =>
        Right(Finished(eol + crlfBytes.size))
      case `dollarByte` | `bangByte` | `equalByte` =>
        sizeBetween(buffer, from + 1L, eol).flatMap {
          case -1L if buffer(from) == dollarByte => Right(Finished(eol + crlfBytes.size))
          case n if n < 0L      => Left(s"Expected a size of at least ${if (buffer(from) == dollarByte) -1 else 0} but found $n")
          case n if n > MaxSize => Left(s"Expected a size of at most $MaxSize but found $n")
          case n                =>
            val end = eol + crlfBytes.size + n + crlfBytes.size
            Right(if (end <= buffer.size) Finished(end) else Short((end - buffer.size) * BitsInByte))
        }
      case `starByte` =>
        sizeBetween(buffer, from + 1L, eol).flatMap {
          case -1L | 0L         => Right(Finished(eol + crlfBytes.size))
          case n if n < -1L     => Left(s"Expected a size of at least -1 but found $n")
          case n if n > MaxSize => Left(s"Expected a size of at most $MaxSize but found $n")
          case n                => Right(Opened(eol + crlfBytes.size, n))
        }
      // a map has a key and a value for each of its entries, and attributes come before the value they describe
      case `tildeByte` | `greaterByte` | `percentByte` | `pipeByte` =>
        sizeBetween(buffer, from + 1L, eol).flatMap {
          case n if n < 0L      => Left(s"Expected a size of at least 0 but found $n")
          case n if n > MaxSize => Left(s"Expected a size of at most $MaxSize but found $n")
          case n                =>
            val elements = buffer(from) match {
              case `percentByte` => n * 2L
              case `pipeByte`    => n * 2L + 1L
              case _             => n
            }
            Right(if (elements == 0L) Finished(eol + crlfBytes.size) else Opened(eol + crlfBytes.size, elements))
        }
      case _ =>
        val other = buffer.slice(from, from + 1L).bits
        Left(s"unidentified RESP type when checking the state: ${other.toUtf8} (${other.toHex})")
    }
  }

  private final def isDiscriminator(byte: Byte): Boolean =
    byte match {
      case `plusByte` | `minusByte` | `colonByte` | `dollarByte` | `starByte` => true
      case `percentByte` | `tildeByte` | `greaterByte` | `pipeByte` | `commaByte` | `hashByte` | `parenByte` | `underByte` | `bangByte` |
          `equalByte` =>
        true
      case _ => false
    }

  private final def sizeBetween(buffer: ByteVector, from: Long, until: Long): Either[String, Long] = {
    val size = buffer.slice(from, until).decodeUtf8.fold(_ => "", identity)
    if (size == "?") Left("Found a streamed aggregate or string, of a size not given in advance, which LaserDisc doesn't read")
    else Numbers.toLong(size).toRight(s"Expected long but found $size")
  }
}

object BitVectorDecoding {
  type Incomplete = Incomplete.type
  type Complete   = Complete.type

  sealed trait State                                                                extends Product with Serializable
  final case class MissingBits(stillToReceive: Long)                                extends State
  final case class CompleteWithRemainder(complete: BitVector, remainder: BitVector) extends State
  case object Incomplete                                                            extends State
  case object Complete                                                              extends State

  private[protocol] sealed trait Scan
  private[protocol] final case class Scanned(end: Long)                                 extends Scan
  private[protocol] final case class Stopped(at: Long, open: List[Long], missing: Long) extends Scan

  private[protocol] sealed trait Element
  private[protocol] final case class Finished(next: Long)           extends Element
  private[protocol] final case class Opened(next: Long, size: Long) extends Element
  private[protocol] final case class Short(missing: Long)           extends Element
}

object RESP extends RESPCodecs with RESPFunctions

private[protocol] object Crlf {
  private final val CR = CR_CH.toByte
  private final val LF = LF_CH.toByte

  /* Where the first CRLF at or after `from` starts, or -1. It looks at each byte in turn, as indexOfSlice looks at a view of the bytes at
   * each one, which on Scala Native took over a second for each MB of a long line */
  final def indexIn(bytes: ByteVector, from: Long): Long = {
    val last = bytes.size - 1L
    var i    = math.max(from, 0L)
    while (i < last && !(bytes(i) == CR && bytes(i + 1L) == LF)) i += 1L
    if (i < last) i else -1L
  }
}
