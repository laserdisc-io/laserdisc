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
import java.util.Arrays

import scala.annotation.tailrec

import scodec.bits.ByteVector

/** Writes RESP as the codec does, straight into arrays of bytes, without building a [[scodec.bits.BitVector]] for each value: what a client
  * sends goes through here. What's written goes in pieces of up to pieceSize bytes, as an array can't hold more than about 2 GiB: [[full]]
  * are the pieces filled before the last, in order, and the last is [[array]], which can be longer than what was written in it: [[length]]
  * says how much of it was. Most of the time there's only the last
  */
private[laserdisc] final class RESPWriter private (initialSize: Int, pieceSize: Int) {
  private var buffer: Array[Byte]              = new Array[Byte](initialSize.min(pieceSize))
  private var written: Int                     = 0
  private var filled: List[(Array[Byte], Int)] = Nil

  def array: Array[Byte]             = buffer
  def length: Int                    = written
  def full: List[(Array[Byte], Int)] = filled.reverse

  // the piece is set aside, and the next begun, with room for at least the bytes that go there next, up to a piece's size
  private def next(coming: Long): Unit = {
    filled = (buffer, written) :: filled
    buffer = new Array[Byte](coming.max(initialSize.toLong).min(pieceSize.toLong).toInt)
    written = 0
  }

  // room for more bytes in the piece, which they fit in
  private def grow(more: Int): Unit =
    if (written + more > buffer.length)
      buffer = Arrays.copyOf(buffer, (buffer.length.toLong * 2).max(written.toLong + more).min(pieceSize.toLong).toInt)

  // room for a few bytes together, as a number's digits, in this piece or the next
  private def ensure(more: Int): Unit = {
    if (written.toLong + more > pieceSize) next(more.toLong)
    grow(more)
  }

  private def byte(b: Byte): Unit = {
    ensure(1)
    buffer(written) = b
    written += 1
  }

  private def bytes(array: Array[Byte]): Unit =
    if (written.toLong + array.length <= pieceSize) {
      grow(array.length)
      System.arraycopy(array, 0, buffer, written, array.length)
      written += array.length
    } else spread(ByteVector.view(array))

  private def bytes(vector: ByteVector): Unit =
    if (written.toLong + vector.size <= pieceSize) {
      val size = vector.size.toInt
      grow(size)
      vector.copyToArray(buffer, written)
      written += size
    } else spread(vector)

  // bytes that don't fit in this piece: as many as fit go in it, and the rest in the next ones
  @tailrec private def spread(vector: ByteVector): Unit =
    if (vector.nonEmpty) {
      if (written == pieceSize) next(vector.size)
      val n = vector.size.min((pieceSize - written).toLong).toInt
      grow(n)
      vector.take(n.toLong).copyToArray(buffer, written)
      written += n
      spread(vector.drop(n.toLong))
    }

  private def crlf(): Unit = {
    ensure(2)
    buffer(written) = '\r'
    buffer(written + 1) = '\n'
    written += 2
  }

  // the digits are written last first, then turned around
  private def long(n: Long): Unit =
    if (n == Long.MinValue) bytes(RESPWriter.MinLong)
    else {
      ensure(20)
      var value = n
      if (value < 0) {
        buffer(written) = '-'
        written += 1
        value = -value
      }
      val start = written
      var more  = true
      while (more) {
        buffer(written) = ('0' + (value % 10)).toByte
        written += 1
        value /= 10
        more = value != 0
      }
      var i = start
      var j = written - 1
      while (i < j) {
        val digit = buffer(i)
        buffer(i) = buffer(j)
        buffer(j) = digit
        i += 1
        j -= 1
      }
    }

  private def line(kind: Char, text: String): Unit = {
    byte(kind.toByte)
    bytes(text.getBytes(UTF_8))
    crlf()
  }

  private def size(kind: Char, n: Long): Unit = {
    byte(kind.toByte)
    long(n)
    crlf()
  }

  def write(resp: RESP): Unit = resp match {
    case Str(value)   => line('+', value)
    case Err(message) => line('-', message)
    case Num(value)   => size(':', value)
    case bulk: Bulk   =>
      size('$', bulk.bytes.size)
      bytes(bulk.bytes)
      crlf()
    case NullBulk      => bytes(RESPWriter.NullBulk)
    case NilArr        => bytes(RESPWriter.NilArr)
    case Arr(elements) =>
      size('*', elements.size.toLong)
      elements.foreach(write)
    case Dict(entries) =>
      size('%', entries.size.toLong)
      entries.foreach { case (key, value) =>
        write(key)
        write(value)
      }
    case Uniq(elements) =>
      size('~', elements.size.toLong)
      elements.foreach(write)
    case Push(elements) =>
      size('>', elements.size.toLong)
      elements.foreach(write)
    case Dbl(value)             => line(',', Dbl.text(value))
    case Bool(value)            => line('#', if (value) "t" else "f")
    case BigNum(value)          => line('(', value.toString)
    case NullReply              => bytes(RESPWriter.NullReply)
    case Verbatim(format, text) =>
      val content = s"$format:$text".getBytes(UTF_8)
      size('=', content.length.toLong)
      bytes(content)
      crlf()
  }
}

private[laserdisc] object RESPWriter {
  // an array's largest size the platforms all allow
  private[laserdisc] final val PieceSize = Int.MaxValue - 8

  private final val MinLong   = Long.MinValue.toString.getBytes(UTF_8)
  private final val NullBulk  = "$-1\r\n".getBytes(UTF_8)
  private final val NilArr    = "*-1\r\n".getBytes(UTF_8)
  private final val NullReply = "_\r\n".getBytes(UTF_8)

  /** The values, one after the other, as they go on the wire, in pieces of up to pieceSize bytes, which is at least 20 */
  final def apply(resps: Iterator[RESP], pieceSize: Int = PieceSize): RESPWriter = {
    val writer = new RESPWriter(512, pieceSize)
    resps.foreach(writer.write)
    writer
  }
}
