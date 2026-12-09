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

import scodec.bits.ByteVector

/** Writes RESP as the codec does, straight into an array of bytes, without building a [[scodec.bits.BitVector]] for each value: what a
  * client sends goes through here. The array can be longer than what was written: [[length]] says how much of it was
  */
private[laserdisc] final class RESPWriter private (initialSize: Int) {
  private var buffer: Array[Byte] = new Array[Byte](initialSize)
  private var written: Int        = 0

  def array: Array[Byte] = buffer
  def length: Int        = written

  private def ensure(more: Int): Unit =
    if (written.toLong + more > buffer.length) {
      val needed = written.toLong + more
      if (needed > RESPWriter.MaxSize) throw new IllegalArgumentException(s"Can't send more than ${RESPWriter.MaxSize} bytes at once")
      buffer = Arrays.copyOf(buffer, (buffer.length.toLong * 2).max(needed).min(RESPWriter.MaxSize.toLong).toInt)
    }

  private def byte(b: Byte): Unit = {
    ensure(1)
    buffer(written) = b
    written += 1
  }

  private def bytes(array: Array[Byte]): Unit = {
    ensure(array.length)
    System.arraycopy(array, 0, buffer, written, array.length)
    written += array.length
  }

  private def bytes(vector: ByteVector): Unit = {
    val size = vector.size.toInt
    ensure(size)
    vector.copyToArray(buffer, written)
    written += size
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
  private final val MaxSize   = Int.MaxValue - 8
  private final val MinLong   = Long.MinValue.toString.getBytes(UTF_8)
  private final val NullBulk  = "$-1\r\n".getBytes(UTF_8)
  private final val NilArr    = "*-1\r\n".getBytes(UTF_8)
  private final val NullReply = "_\r\n".getBytes(UTF_8)

  /** The values, one after the other, as they go on the wire */
  final def apply(resps: Iterator[RESP]): RESPWriter = {
    val writer = new RESPWriter(512)
    resps.foreach(writer.write)
    writer
  }
}
