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

import scodec.bits.ByteVector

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
  final def apply(bytes: ByteVector): Bulk = new Bulk(bytes, new String(bytes.toArray, UTF_8))
  // of bytes no one else has, as read from a reply, without copying them again
  private[protocol] final def copied(bytes: Array[Byte], from: Int, length: Int): Bulk =
    new Bulk(ByteVector.view(bytes, from, length), new String(bytes, from, length, UTF_8))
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

object RESP {

  // the most bytes a bulk string, or elements an array, can declare: a reply that big can't be held in memory, and a bigger size would
  // overflow the arithmetic that finds where the reply ends
  private[protocol] final val MaxSize: Long = Int.MaxValue.toLong

  // the most bytes a line can have, from the byte that starts it: a size or a number has at most 20 digits and a sign, and a double, a
  // boolean or a null fewer characters still, while a status, an error or a big number can be as long as the server makes it, so it has a
  // bulk string's limit
  private[protocol] final val MaxNumberLine: Long        = 32L
  private final val numberLines: Set[Byte]               = "$*:%~>|!=,#_".getBytes(UTF_8).toSet
  private[protocol] final def maxLine(first: Byte): Long = if (numberLines(first)) MaxNumberLine else MaxSize

  // the most arrays a reply can nest: reading goes one level deeper on the stack for each, and no reply nests more than a handful
  private[protocol] final val MaxDepth: Int = 128
}
