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

import scala.concurrent.duration.*

import org.scalacheck.Arbitrary.arbitrary
import org.scalacheck.Gen
import org.scalacheck.Gen.*
import org.scalacheck.Prop.forAll

final class RESPReaderSpec extends BaseSpec {
  // the tests of how the time grows with the size check a ratio, which a slow machine doesn't change, so they get the time one needs: Native
  // on Scala 2.12 took over 30 seconds on CI
  override val munitTimeout: FiniteDuration = 90.seconds

  private def bytes(s: String): Array[Byte] = s.getBytes(UTF_8)

  // the replies read from bytes arriving in chunks of a size, and the error after them, if any
  private def read(all: Array[Byte], chunkSize: Int, limit: Int = RESPReader.MaxBuffer): (Vector[RESP], Option[String]) = {
    val reader  = new RESPReader(limit)
    val replies = Vector.newBuilder[RESP]
    val error   =
      try {
        all.grouped(chunkSize).foreach(chunk => reader.read(chunk, 0, chunk.length)(replies += _))
        None
      } catch {
        case e: UnknownBufferState => Some(e.getMessage)
        case e: ReplyBiggerThan    => Some(e.getMessage)
      }
    replies.result() -> error
  }
  private def read(reply: String): (Vector[RESP], Option[String]) = read(bytes(reply), math.max(1, bytes(reply).length))

  // each reply, and what it's read as
  private val replies = List[(String, RESP)](
    "+OK\r\n"                              -> Str("OK"),
    "-ERR nope\r\n"                        -> Err("ERR nope"),
    ":42\r\n"                              -> Num(42L),
    ":-9223372036854775808\r\n"            -> Num(Long.MinValue),
    "$5\r\nhello\r\n"                      -> Bulk("hello"),
    "$0\r\n\r\n"                           -> Bulk(""),
    "$-1\r\n"                              -> NullBulk,
    "$4\r\n\r\n\r\n\r\n"                   -> Bulk("\r\n\r\n"),
    "*-1\r\n"                              -> NilArr,
    "*0\r\n"                               -> Arr(Nil),
    "*2\r\n$3\r\nfoo\r\n$3\r\nbar\r\n"     -> Arr(Bulk("foo"), Bulk("bar")),
    "*3\r\n:1\r\n$-1\r\n+OK\r\n"           -> Arr(Num(1L), NullBulk, Str("OK")),
    "*2\r\n*2\r\n:1\r\n:2\r\n*0\r\n"       -> Arr(Arr(Num(1L), Num(2L)), Arr(Nil)),
    "*2\r\n*1\r\n*1\r\n$1\r\na\r\n*-1\r\n" -> Arr(Arr(Arr(Bulk("a"))), NilArr),
    "*1\r\n*1\r\n*1\r\n*1\r\n:1\r\n"       -> Arr(Arr(Arr(Arr(Num(1L))))),
    "$6\r\nhéllo\r\n"                      -> Bulk("héllo"),
    // protocol 3
    ",1.5\r\n"                                            -> Dbl(1.5),
    ",-inf\r\n"                                           -> Dbl(Double.NegativeInfinity),
    "#t\r\n"                                              -> Bool(true),
    "(3492890328409238509324850943850943825024385\r\n"    -> BigNum(BigInt("3492890328409238509324850943850943825024385")),
    "_\r\n"                                               -> NullReply,
    "!10\r\nERR broken\r\n"                               -> Err("ERR broken"),
    "=15\r\ntxt:Some string\r\n"                          -> Verbatim("txt", "Some string"),
    "%0\r\n"                                              -> Dict(Nil),
    "%2\r\n+a\r\n:1\r\n$1\r\nb\r\n*2\r\n,2\r\n_\r\n"      -> Dict(List(Str("a") -> Num(1L), Bulk("b") -> Arr(Dbl(2d), NullReply))),
    "~2\r\n$1\r\nx\r\n$1\r\ny\r\n"                        -> Uniq(List(Bulk("x"), Bulk("y"))),
    ">3\r\n$10\r\ninvalidate\r\n*1\r\n$3\r\nkey\r\n_\r\n" -> Push(List(Bulk("invalidate"), Arr(Bulk("key")), NullReply)),
    // the attributes of a value are left out
    "|1\r\n+ttl\r\n:3600\r\n$5\r\nvalue\r\n"           -> Bulk("value"),
    "*2\r\n|1\r\n+a\r\n#f\r\n:1\r\n%1\r\n~0\r\n>0\r\n" -> Arr(Num(1L), Dict(List(Uniq(Nil) -> Push(Nil))))
  )

  test("a reply is read whatever size of chunks it arrives in") {
    replies.foreach { case (reply, resp) =>
      (1 to bytes(reply).length).foreach(size => assertEquals(read(bytes(reply), size), Vector(resp) -> None, s"$reply in chunks of $size"))
    }
  }

  test("replies one after the other are told apart whatever size of chunks they arrive in") {
    val all = bytes(replies.map(_._1).mkString)
    (1 to all.length).foreach(size => assertEquals(read(all, size), replies.map(_._2).toVector -> None, s"in chunks of $size"))
  }

  // replies nest no deeper than this, as an array holds more than one reply on average
  private val maxDepth                       = 3
  private def respGen(depth: Int): Gen[RESP] = lzy {
    val small   = chooseNum(0, 8)
    val text    = listOf(utf8BMPCharGen).map(_.mkString)
    val singles = List[Gen[RESP]](
      text.map(Str(_)),
      text.map(Err(_)),
      arbitrary[Long].map(Num(_)),
      option(text).map(_.fold[RESP](NullBulk)(Bulk(_))),
      oneOf(arbitrary[Double].suchThat(!_.isNaN), const(Double.PositiveInfinity)).map(Dbl(_)),
      arbitrary[Boolean].map(Bool(_)),
      arbitrary[BigInt].map(BigNum(_)),
      const(NullReply),
      zip(oneOf("txt", "mkd"), text).map { case (f, t) => Verbatim(f, t) }
    )
    val nested = List[Gen[RESP]](
      option(small.flatMap(listOfN(_, respGen(depth + 1)))).map(_.fold[RESP](NilArr)(Arr(_))),
      small.flatMap(n => listOfN(n, zip(respGen(depth + 1), respGen(depth + 1)))).map(Dict(_)),
      small.flatMap(listOfN(_, respGen(depth + 1))).map(Uniq(_)),
      small.flatMap(listOfN(_, respGen(depth + 1))).map(Push(_))
    )
    val all = if (depth >= maxDepth) singles else singles ++ nested
    choose(0, all.size - 1).flatMap(all(_))
  }

  property("any replies, as they're written, are read back whatever size of chunks they arrive in") {
    forAll(chooseNum(0, 10).flatMap(listOfN(_, respGen(0))), chooseNum(1, 64)) { (all: List[RESP], size: Int) =>
      val writer = RESPWriter(all.iterator)
      assertEquals(read(java.util.Arrays.copyOf(writer.array, writer.length), size), all.toVector -> None)
    }
  }

  property("any replies written in pieces, of any size, are the same bytes as written in one") {
    forAll(chooseNum(0, 10).flatMap(listOfN(_, respGen(0))), chooseNum(20, 64)) { (all: List[RESP], size: Int) =>
      val once   = RESPWriter(all.iterator)
      val pieces = RESPWriter(all.iterator, size)
      val parts  = pieces.full :+ (pieces.array -> pieces.length)
      assert(parts.forall { case (_, length) => length <= size })
      assert(pieces.full.forall { case (_, length) => length > 0 })
      assertEquals(parts.flatMap { case (array, length) => array.take(length).toList }, once.array.take(once.length).toList)
    }
  }

  property("the bytes given aren't kept once read, as they can be used again for the next ones") {
    forAll(chooseNum(1, 8)) { (size: Int) =>
      val reader  = new RESPReader
      val replies = Vector.newBuilder[RESP]
      bytes("*2\r\n$5\r\nhello\r\n+world\r\n").grouped(size).foreach { chunk =>
        reader.read(chunk, 0, chunk.length)(replies += _)
        java.util.Arrays.fill(chunk, 'x'.toByte)
      }
      assertEquals(replies.result(), Vector[RESP](Arr(Bulk("hello"), Str("world"))))
    }
  }

  test("the replies before what isn't a reply are given, before it fails") {
    val (gave, error) = read("+a\r\n+b\r\n?\r\n")
    assertEquals(gave, Vector[RESP](Str("a"), Str("b")))
    assert(error.exists(_.contains("unidentified RESP type")), error)
  }

  test("a streamed aggregate or string, whose size isn't given in advance, isn't read") {
    List("*?\r\n:1\r\n.\r\n", "$?\r\n;3\r\nabc\r\n;0\r\n", "%?\r\n.\r\n").foreach { reply =>
      assert(read(reply)._2.exists(_.contains("streamed aggregate or string")), reply)
    }
  }

  test("a map, a set or a push can't have a negative size, nor can a blob error or a verbatim string") {
    List("%-1\r\n", "~-1\r\n", ">-1\r\n", "|-1\r\n", "!-1\r\n", "=-1\r\n").foreach { reply =>
      assert(read(reply)._2.exists(_.contains("at least 0")), reply)
    }
  }

  test("a size that isn't a number, or that's below -1, is an error, in an array as well") {
    List("$a\r\n", "*a\r\n", "$-2\r\n", "*-2\r\n", "*1\r\n$a\r\n", "*1\r\n*-2\r\n").foreach(reply =>
      assert(read(reply)._2.isDefined, reply)
    )
  }

  test("what's read once a reply has all come is checked too: a number, a double, a boolean, a null and a string's end") {
    List(":abc\r\n", ",x\r\n", "#x\r\n", "_x\r\n", "(1x\r\n", "$3\r\nabcd\r\n", "=5\r\nhello\r\n").foreach { reply =>
      assert(read(reply)._2.isDefined, reply)
    }
  }

  test("an unknown type is an error, in an array as well, and before its line has ended") {
    List("?\r\n", "*1\r\n?\r\n", "?", "*1\r\n?").foreach(reply => assert(read(reply)._2.isDefined, reply))
  }

  test("a map, a set or a push that would be more than 2 GiB is an error as soon as its size says so") {
    List("%2147483648\r\n", "~2147483648\r\n", ">2147483648\r\n").foreach { reply =>
      assert(read(reply)._2.exists(_.contains("at most")), reply)
    }
  }

  test("a size or number line can't be longer than any real one, whether it has ended or not, while a status or error line can") {
    val digits = "1" * 40
    List(s":$digits", s"$$$digits", s"*$digits", s":$digits\r\n", s"$$$digits\r\n", s"*1\r\n:$digits\r\n").foreach { reply =>
      assert(read(reply)._2.exists(_.contains("Expected a line of at most 32 bytes")), reply)
    }
    val longError           = s"-${"x" * 100000}\r\n"
    assertEquals(read(longError), Vector[RESP](Err("x" * 100000))           -> None)
    assertEquals(read(bytes(s"+${"y" * 100000}"), 1000), Vector.empty[RESP] -> None)
  }

  test("arrays nested deeper than any reply are an error") {
    assert(read("*1\r\n" * 200 + ":1\r\n")._2.exists(_.contains("nested at most")))
    assertEquals(read("*1\r\n" * 100 + ":1\r\n")._2, None)
  }

  test("an error reading a reply doesn't hold what the server sent before it") {
    assert(read("*2\r\n+secret\r\n?\r\n")._2.exists(!_.contains("secret")))
  }

  test("a reply that would be more than 2 GiB is an error as soon as a size says so, rather than failing to be held once it's all come") {
    assert(read("$2147483647\r\nabc")._2.exists(_.contains("Expected a reply of at most 2147483639 bytes")))
    assert(read("*2\r\n$1\r\na\r\n$2147483640\r\n")._2.isDefined)
    assertEquals(read("$1000000\r\nabc")._2, None)
  }

  // how long reading in chunks of 8 KB takes, at best of three runs, for a reply of one size and one of four times as much: a reader keeping up takes about four times as long for the second, one looking back over what it read for each chunk at
  // least sixteen times. A busy machine slows both runs alike, so the ratio holds where a limit in seconds wouldn't. A pause, as for the
  // garbage collector, is taken off by the best of three, and by allowing 50 ms more, as a run on the JVM takes a few. Each reply is made
  // once, and what the first runs read is checked, which slows only them
  private def scaling(reply: Int => Array[Byte], gives: Int => RESP): (Long, Long) = {
    val one                                                            = reply(1)
    val four                                                           = reply(4)
    def once(all: Array[Byte]): (Long, (Vector[RESP], Option[String])) = {
      val start = System.nanoTime()
      val got   = read(all, 8192)
      System.nanoTime() - start -> got
    }
    val (firstOne, readOne)    = once(one)
    val (firstFour, readFour)  = once(four)
    assertEquals(readOne, Vector(gives(1))  -> None)
    assertEquals(readFour, Vector(gives(4)) -> None)
    val runs                   = (firstOne -> firstFour) :: List.fill(2)(once(one)._1 -> once(four)._1)
    runs.map(_._1).min -> runs.map(_._2).min
  }

  // looking at all of it again for each chunk took minutes for a fraction of this size
  test("a reply of 1.25 MB, or 5 MB, arriving in chunks of 8 KB is read in time in proportion to its size") {
    val element     = s"$$200\r\n${"x" * 200}\r\n"
    val (one, four) = scaling(
      times => bytes(s"*${6250 * times}\r\n${element * (6250 * times)}"),
      times => Arr(List.fill(6250 * times)(Bulk("x" * 200)))
    )
    assert(four < one * 8 + 50000000L, s"one took ${one / 1000000} ms, four times as much ${four / 1000000} ms")
  }

  // looking for the end of the line again from its start for each chunk took seconds for a fraction of this size. The line is made a String
  // at once, which takes over ten times as long for four times the size on Scala.js, so the time that takes for the bigger line is allowed
  test("a status line of 512 KB, or 2 MB, arriving in chunks of 8 KB is read in time in proportion to its size") {
    val (one, four) = scaling(times => bytes(s"+${"x" * (512 * 1024 * times)}\r\n"), times => Str("x" * (512 * 1024 * times)))
    val line        = bytes("x" * (2 * 1024 * 1024))
    val decoding    = List
      .fill(3) {
        val start = System.nanoTime()
        assertEquals(new String(line, UTF_8).length, line.length)
        System.nanoTime() - start
      }
      .min
    assert(
      four < one * 8 + decoding + 50000000L,
      s"one took ${one / 1000000} ms, four times as much ${four / 1000000} ms, making a String of it ${decoding / 1000000} ms"
    )
  }

  // a big bulk string is given the bytes the reader gathered it in, so what the reader reads after it mustn't go there
  test("big bulk strings arriving in chunks, with replies after them in the same chunks, keep their bytes once more replies are read") {
    val big           = (c: Char) => s"$$${200 * 1024}\r\n${c.toString * (200 * 1024)}\r\n"
    val all           = bytes(big('a') + "$3\r\nxyz\r\n" + big('b') + "+OK\r\n" + big('c'))
    val (gave, error) = read(all, 8000)
    assertEquals(error, None)
    assertEquals(
      gave.map {
        case bulk: Bulk => bulk.value.headOption.fold("")(_.toString) + bulk.value.length + ":" + bulk.bytes.toArray.distinct.length
        case other      => other.toString
      },
      Vector(s"a${200 * 1024}:1", "x3:3", s"b${200 * 1024}:1", "Str(OK)", s"c${200 * 1024}:1")
    )
  }

  test("the size a bulk string declares takes memory only as its bytes come") {
    val reader = new RESPReader
    val header = bytes(s"$$${Int.MaxValue - 100}\r\nabc")
    reader.read(header, 0, header.length)(reply => fail(s"unexpected reply $reply"))
    assert(reader.room <= 2 * 1024 * 1024, s"the reader made room for ${reader.room} bytes")
  }

  test("a big bulk string arriving in chunks is moved at most twice, and takes at most 1 MiB more, or 4 times, the bytes that came") {
    val size   = 4 * 1024 * 1024
    val reader = new RESPReader
    val header = bytes(s"$$${Int.MaxValue - 100}\r\n")
    val body   = new Array[Byte](64 * 1024)
    reader.read(header, 0, header.length)(reply => fail(s"unexpected reply $reply"))
    val rooms = (1 to size / body.length).map { n =>
      reader.read(body, 0, body.length)(reply => fail(s"unexpected reply $reply"))
      val came = header.length.toLong + n.toLong * body.length
      assert(reader.room <= math.max(came + 1024 * 1024, 4L * came), s"the reader made room for ${reader.room} bytes after $came came")
      reader.room
    }
    assertEquals(rooms.distinct.size, 2, s"the reader's room went through ${rooms.distinct.mkString(", ")}")
  }

  test("a reply bigger than the limit is an error as soon as it's known, after the replies before it") {
    val before = "+OK\r\n"
    val atMost = (r: String, chunk: Int) => read(bytes(before + r), chunk, limit = 100)
    // a size that says so
    assertEquals(atMost("$200\r\nabc", 1000), Vector(Str("OK")) -> Some("Expected a reply of at most 100 bytes"))
    // an array whose elements, small each, add up to more
    assertEquals(atMost("*50\r\n" + ":1\r\n" * 50, 7), Vector(Str("OK")) -> Some("Expected a reply of at most 100 bytes"))
    // a line that hasn't ended
    assertEquals(atMost("+" + "a" * 150, 1000), Vector(Str("OK")) -> Some("Expected a reply of at most 100 bytes"))
    // up to the limit, a reply is read
    val exactly = "$" + "93" + "\r\n" + "a" * 93 + "\r\n"
    assertEquals(exactly.length, 100)
    assertEquals(atMost(exactly + before, 9), Vector(Str("OK"), Bulk("a" * 93), Str("OK")) -> None)
  }

  test("a bulk string bigger than the room made ahead, arriving in chunks, is read whole") {
    val size          = 3 * 1024 * 1024 + 7
    val (gave, error) = read(bytes(s"$$$size\r\n${"v" * size}\r\n+OK\r\n"), 50000)
    assertEquals(error, None)
    assertEquals(gave.size, 2)
    assertEquals(gave.collect { case bulk: Bulk => bulk.value.length }, Vector(size))
    assertEquals(gave.last, Str("OK"))
  }
}
