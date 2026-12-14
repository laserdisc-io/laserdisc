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

import scala.collection.mutable.ListBuffer

// reads the replies of a connection from its bytes as they come. Where a reply ends is looked for once, however many pieces it comes in,
// knowing how many more elements each array it's in is waiting for, and the reply is read once it's all come, from the bytes themselves.
// The bytes that came are read where they are when nothing was left over before them: only what's left over after the replies complete
// in them is kept, in a buffer that grows to hold the biggest reply, and shrinks back once it's read. What isn't a reply fails with
// UnknownBufferState, and a reply bigger than limit bytes with ReplyBiggerThan, once the replies before it are given
private[laserdisc] final class RESPReader(limit: Int = RESPReader.MaxBuffer) {
  import RESPReader.*

  // the biggest reply read, in bytes: no more than an array can hold
  private val biggest: Int = math.min(limit, MaxBuffer)

  // the reader's own buffer, which holds what's left over between the bytes that come
  private var own: Array[Byte] = new Array[Byte](InitialSize)
  // where the bytes being read are: the reader's own buffer, or the bytes that came
  private var buffer: Array[Byte] = own
  // where the next reply starts, and where what's come ends
  private var start: Int = 0
  private var end: Int   = 0
  // where to go on looking for the end of the reply from, and how many more elements each array it's in is waiting for
  private var scanned: Int      = 0
  private var open: Array[Long] = new Array[Long](8)
  private var depth: Int        = 0
  // how far what's come must reach before looking on can find more, as for a bulk string that hasn't all come
  private var wanted: Long = 0L
  // the line that hasn't ended yet, and where to go on looking for its end from, so that a long line is looked through once
  private var lineAt: Int   = -1
  private var lineFrom: Int = 0

  /** Reads the replies complete once these bytes have come, giving each in turn, and keeps what's after them for the next bytes */
  def read(bytes: Array[Byte], offset: Int, length: Int)(each: RESP => Unit): Unit =
    if (length > 0) {
      if (start == end) {
        buffer = bytes
        start = offset
        end = offset + length
        scanned = start
        wanted = 0L
        lineAt = -1
      } else append(bytes, offset, length)
      var reply = next()
      while (reply ne null) {
        each(reply)
        reply = next()
      }
      keep()
    }

  // what's left over is moved into the reader's own buffer, at its start, as the bytes it's in can be used again once they've been read
  private def keep(): Unit =
    if (start == end) {
      if (own.length > ShrinkAbove) own = new Array[Byte](InitialSize)
      buffer = own
      start = 0
      end = 0
    } else if ((buffer ne own) || start > 0) {
      val left   = end - start
      val needed = ahead(left.toLong)
      val target = if (own.length >= needed) own else new Array[Byte](roomFor(needed))
      System.arraycopy(buffer, start, target, 0, left)
      own = target
      moved(-start)
      buffer = own
      end = left
    }

  private def append(bytes: Array[Byte], offset: Int, length: Int): Unit = {
    val come = (end - start).toLong + length
    if (math.max(come, wanted - start) > MaxBuffer) throw tooBig
    val needed = ahead(come)
    if (end + length > buffer.length) {
      val left   = end - start
      val target = if (needed <= own.length) own else new Array[Byte](roomFor(needed))
      System.arraycopy(buffer, start, target, 0, left)
      own = target
      moved(-start)
      buffer = own
      end = left
    }
    System.arraycopy(bytes, offset, buffer, end, length)
    end += length
  }

  // the positions kept, once what's left over moves by delta
  private def moved(delta: Int): Unit = {
    scanned += delta
    if (wanted > 0L) wanted += delta
    if (lineAt >= 0) {
      lineAt += delta
      lineFrom += delta
    }
    start += delta
  }

  // how many bytes the reader's own buffer holds, for tests
  private[protocol] def room: Int = own.length

  // the room for what's come, and for what a reply that hasn't all come says is still to come, up to Ahead more or Grows times what's come,
  // so that a big reply is moved few times: the size a reply declares takes memory only as its bytes come
  private def ahead(come: Long): Long = math.max(come, math.min(wanted - start, math.max(come + Ahead, come * Grows)))

  private def roomFor(needed: Long): Int = math.min(MaxBuffer.toLong, math.max(needed, own.length.toLong * 2L)).toInt

  // the next reply, or null when it hasn't all come
  private def next(): RESP =
    if (start == end || wanted > end) null
    else {
      val replyEnd = scan()
      if (replyEnd < 0) null
      else {
        position = start
        val reply = value()
        if (position != replyEnd) throw UnknownBufferState(s"Err building the frame from buffer: expected the reply to end at $replyEnd")
        start = replyEnd
        scanned = start
        wanted = 0L
        lineAt = -1
        reply
      }
    }

  // where the reply ends, or -1 when it hasn't all come
  private def scan(): Int = {
    var found   = -1
    var waiting = false
    while (found < 0 && !waiting && scanned < end) {
      element(scanned)
      // how far the reply reaches, as far as it's known
      if ((if (stepped == Waiting) wanted else stepEnd.toLong) - start > biggest) throw ReplyBiggerThan(biggest)
      if (stepped == Waiting) waiting = true
      else if (stepped == Nested) {
        if (depth >= RESP.MaxDepth) fail(s"Expected arrays nested at most ${RESP.MaxDepth} deep")
        if (depth == open.length) open = java.util.Arrays.copyOf(open, depth * 2)
        open(depth) = size
        depth += 1
        scanned = stepEnd
      } else {
        // an element ends the arrays it's the last element of
        while (depth > 0 && open(depth - 1) == 1L) depth -= 1
        if (depth > 0) open(depth - 1) -= 1L
        scanned = stepEnd
        if (depth == 0) found = stepEnd
      }
    }
    found
  }

  // what looking at the element at a position found, and where it ends, or what it opens and how many elements, kept apart from the
  // reader's state so that each element is looked at without allocating
  private var stepped: Int = 0
  private var stepEnd: Int = 0
  private var size: Long   = 0L

  private def element(at: Int): Unit = {
    val first = buffer(at)
    val from  = if (at == lineAt) lineFrom else at
    val eol   = crlf(from)
    if (eol < 0) {
      if (!isDiscriminator(first)) unidentified(first)
      val limit = RESP.maxLine(first)
      if ((end - at).toLong > limit) fail(s"Expected a line of at most $limit bytes, but it hasn't ended")
      lineAt = at
      lineFrom = math.max(at, end - 1)
      wanted = end.toLong + 1L
      stepped = Waiting
    } else {
      if ((eol - at).toLong > RESP.MaxNumberLine && RESP.maxLine(first) == RESP.MaxNumberLine)
        fail(s"Expected a line of at most ${RESP.MaxNumberLine} bytes")
      first match {
        case Plus | Minus | Colon | Comma | Hash | Paren | Under => finished(eol + 2)
        case Dollar | Bang | Equal                               =>
          val n = sizeOf(at + 1, eol)
          if (n == -1L && first == Dollar) finished(eol + 2)
          else if (n < 0L) fail(s"Expected a size of at least ${if (first == Dollar) -1 else 0} but found $n")
          else if (n > RESP.MaxSize) fail(s"Expected a size of at most ${RESP.MaxSize} but found $n")
          else {
            val ends = eol.toLong + 2L + n + 2L
            if (ends - start > biggest) throw ReplyBiggerThan(biggest)
            if (ends <= end) finished(ends.toInt)
            else {
              wanted = ends
              stepped = Waiting
            }
          }
        case Star =>
          val n = sizeOf(at + 1, eol)
          if (n == -1L || n == 0L) finished(eol + 2)
          else if (n < -1L) fail(s"Expected a size of at least -1 but found $n")
          else if (n > RESP.MaxSize) fail(s"Expected a size of at most ${RESP.MaxSize} but found $n")
          else opened(eol + 2, n)
        // a map has a key and a value for each of its entries, and attributes come before the value they describe
        case Tilde | Greater | Percent | Pipe =>
          val n = sizeOf(at + 1, eol)
          if (n < 0L) fail(s"Expected a size of at least 0 but found $n")
          else if (n > RESP.MaxSize) fail(s"Expected a size of at most ${RESP.MaxSize} but found $n")
          else {
            val elements = first match {
              case Percent => n * 2L
              case Pipe    => n * 2L + 1L
              case _       => n
            }
            if (elements == 0L) finished(eol + 2) else opened(eol + 2, elements)
          }
        case other => unidentified(other)
      }
    }
  }

  private def finished(next: Int): Unit = {
    stepped = Done
    stepEnd = next
  }

  private def opened(next: Int, elements: Long): Unit = {
    stepped = Nested
    stepEnd = next
    size = elements
  }

  // where the first CRLF at or after a position starts, before what's come ends, or -1
  private def crlf(from: Int): Int = {
    val last = end - 1
    var i    = from
    while (i < last && !(buffer(i) == CR && buffer(i + 1) == LF)) i += 1
    if (i < last) i else -1
  }

  // a size, or a number, between two positions: -, then digits, of a long
  private def sizeOf(from: Int, until: Int): Long = {
    val negative = from < until && buffer(from) == Minus
    var i        = if (negative) from + 1 else from
    // counted below zero, as Long.MinValue has no positive of its own
    var n  = 0L
    var ok = i < until
    while (ok && i < until) {
      val digit = buffer(i) - '0'
      if (digit < 0 || digit > 9 || n < (Long.MinValue + digit) / 10L) ok = false
      else {
        n = n * 10L - digit
        i += 1
      }
    }
    if (ok && (negative || n != Long.MinValue)) {
      if (negative) n else -n
    } else if (until - from == 1 && buffer(from) == Question)
      fail("Found a streamed aggregate or string, of a size not given in advance, which LaserDisc doesn't read")
    else fail(s"Expected long but found ${text(from, until)}")
  }

  private def text(from: Int, until: Int): String = new String(buffer, from, until - from, UTF_8)

  // where the reply being read is up to: what's read is all there, as its end was found first
  private var position: Int = 0

  private def value(): RESP = {
    val at    = position
    val first = buffer(at)
    val eol   = crlf(at + 1)
    position = eol + 2
    first match {
      case Plus   => Str(text(at + 1, eol))
      case Minus  => Err(text(at + 1, eol))
      case Colon  => Num(sizeOf(at + 1, eol))
      case Dollar =>
        val n = sizeOf(at + 1, eol)
        if (n == -1L) NullBulk else bulk(eol + 2, n.toInt)
      case Star =>
        val n = sizeOf(at + 1, eol)
        if (n == -1L) NilArr else Arr(elements(n.toInt))
      case Percent =>
        val all     = elements(sizeOf(at + 1, eol).toInt * 2)
        val entries = ListBuffer.empty[(RESP, RESP)]
        var left    = all
        while (left.nonEmpty) {
          entries += left.head -> left.tail.head
          left = left.tail.tail
        }
        Dict(entries.toList)
      case Tilde   => Uniq(elements(sizeOf(at + 1, eol).toInt))
      case Greater => Push(elements(sizeOf(at + 1, eol).toInt))
      case Comma   =>
        val s = text(at + 1, eol)
        Numbers.toDouble(s).fold[RESP](fail(s"Expected double but found $s"))(Dbl(_))
      case Hash =>
        text(at + 1, eol) match {
          case "t"   => Bool(true)
          case "f"   => Bool(false)
          case other => fail(s"Expected t or f but found $other")
        }
      case Paren =>
        val s = text(at + 1, eol)
        try BigNum(BigInt(s))
        catch { case _: NumberFormatException => fail(s"Expected big number but found $s") }
      case Under =>
        if (eol == at + 1) NullReply else fail(s"Expected nothing after _ but found ${text(at + 1, eol)}")
      case Bang =>
        val bytes = bytesOf(eol + 2, sizeOf(at + 1, eol).toInt)
        Err(new String(bytes, UTF_8))
      case Equal =>
        val verbatim = new String(bytesOf(eol + 2, sizeOf(at + 1, eol).toInt), UTF_8)
        if (verbatim.length >= 4 && verbatim.charAt(3) == ':') Verbatim(verbatim.take(3), verbatim.drop(4))
        else fail(s"Expected a verbatim string to start with its format, like txt:, but found $verbatim")
      // attributes describe the value that follows them: they're read and left out, as no server sends them yet
      case Pipe =>
        elements(sizeOf(at + 1, eol).toInt * 2)
        value()
      case other => unidentified(other)
    }
  }

  private def elements(count: Int): List[RESP] = {
    val all = ListBuffer.empty[RESP]
    var i   = 0
    while (i < count) {
      all += value()
      i += 1
    }
    all.toList
  }

  // the bytes of a bulk string, a blob error or a verbatim string, which end with CRLF
  private def bytesOf(from: Int, length: Int): Array[Byte] = {
    val until = from + length
    if (buffer(until) != CR || buffer(until + 1) != LF) fail("Does not contain 'CRLF' termination bytes")
    position = until + 2
    java.util.Arrays.copyOfRange(buffer, from, until)
  }

  // a bulk string that came in the reader's own buffer and fills most of it, as a big one does, is given the buffer itself instead of a
  // copy, and the reader takes a new buffer: what's left over after it is moved there
  private def bulk(from: Int, length: Int): Bulk = {
    val until = from + length
    if (buffer(until) != CR || buffer(until + 1) != LF) fail("Does not contain 'CRLF' termination bytes")
    position = until + 2
    if ((buffer eq own) && length >= GivenFrom && length.toLong * 2L >= own.length) {
      own = new Array[Byte](InitialSize)
      Bulk.copied(buffer, from, length)
    } else Bulk.copied(java.util.Arrays.copyOfRange(buffer, from, until), 0, length)
  }

  private def unidentified(first: Byte): Nothing =
    fail(f"unidentified RESP type when checking the state: ${first.toChar} (${first & 0xff}%02x)")

  private def fail(message: String): Nothing = throw UnknownBufferState(s"Err building the frame from buffer: $message")
}

private[laserdisc] object RESPReader {
  // what the buffer starts with, and what it's brought back to once it's held a reply bigger than this
  private final val InitialSize = 16 * 1024
  private final val ShrinkAbove = 1024 * 1024
  // the size from which a bulk string can be given the reader's buffer
  private final val GivenFrom = 64 * 1024
  // the most room made ahead of the bytes that came, for the rest of a reply
  private final val Ahead = 1024 * 1024
  // how many times what's come the room made for a reply can be, once that's more than Ahead
  private final val Grows = 4L
  // the most an array can hold, and so the biggest reply that can be read
  private[laserdisc] final val MaxBuffer = Int.MaxValue - 8

  private final val Done    = 0
  private final val Nested  = 1
  private final val Waiting = 2

  private final val CR       = '\r'.toByte
  private final val LF       = '\n'.toByte
  private final val Plus     = '+'.toByte
  private final val Minus    = '-'.toByte
  private final val Colon    = ':'.toByte
  private final val Dollar   = '$'.toByte
  private final val Star     = '*'.toByte
  private final val Percent  = '%'.toByte
  private final val Tilde    = '~'.toByte
  private final val Greater  = '>'.toByte
  private final val Pipe     = '|'.toByte
  private final val Comma    = ','.toByte
  private final val Hash     = '#'.toByte
  private final val Paren    = '('.toByte
  private final val Under    = '_'.toByte
  private final val Bang     = '!'.toByte
  private final val Equal    = '='.toByte
  private final val Question = '?'.toByte

  private def tooBig: UnknownBufferState = UnknownBufferState(s"Expected a reply of at most ${RESP.MaxSize} bytes")

  private def isDiscriminator(byte: Byte): Boolean =
    byte match {
      case Plus | Minus | Colon | Dollar | Star | Percent | Tilde | Greater | Pipe | Comma | Hash | Paren | Under | Bang | Equal => true
      case _                                                                                                                     => false
    }
}

private[laserdisc] final case class UnknownBufferState(message: String) extends RuntimeException(message, null, true, false)

private[laserdisc] final case class ReplyBiggerThan(limit: Int)
    extends RuntimeException(s"Expected a reply of at most $limit bytes", null, true, false)
