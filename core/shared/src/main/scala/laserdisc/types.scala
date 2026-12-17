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

final case class KV[A](key: Key, value: A)
final case class ScanKV(cursor: Cursor, maybeValues: Option[Seq[KV[String]]])
final case class Scan[A](cursor: Cursor, values: Option[Seq[A]])

/** Where a scan, as SCAN, HSCAN, SSCAN or ZSCAN, is up to: an unsigned 64-bit number, which the server gives with each page. Start with
  * `Cursor.start`, and carry on with the cursor of the page before, until it's back at the start. To keep one for later, store its `value`,
  * and read it back with `Cursor.from`
  */
final class Cursor private (private val bits: Long) {
  def value: String                        = java.lang.Long.toUnsignedString(bits)
  def isStart: Boolean                     = bits == 0L
  override def equals(other: Any): Boolean = other match {
    case that: Cursor => bits == that.bits
    case _            => false
  }
  override def hashCode: Int    = java.lang.Long.hashCode(bits)
  override def toString: String = s"Cursor($value)"
}
object Cursor {
  final val start: Cursor = new Cursor(0L)

  /** A cursor written as its `value`: digits, up to 18446744073709551615 */
  def from(value: String): Either[String, Cursor] =
    Numbers.toUnsignedLong(value).map(new Cursor(_)).toRight(s"a cursor is a number from 0 to 18446744073709551615, not $value")
}

final case class Time(timestamp: NonNegLong, elapsedMicroseconds: NonNegLong)

sealed trait Direction
object Direction {
  object asc  extends Direction
  object desc extends Direction

  implicit val directionShow: Show[Direction] = Show.instance {
    case `asc`  => "ASC"
    case `desc` => "DESC"
  }
}
