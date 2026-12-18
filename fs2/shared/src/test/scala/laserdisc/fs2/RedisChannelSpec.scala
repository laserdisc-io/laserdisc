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
package fs2

import _root_.fs2.{Chunk, Stream}
import cats.effect.IO
import log.effect.{LogLevel, LogWriter}
import log.effect.internal.Show
import munit.CatsEffectSuite

import java.nio.charset.StandardCharsets.UTF_8
import scala.concurrent.duration.*

final class RedisChannelSpec extends CatsEffectSuite {
  // what's read from the socket, chunk by chunk
  private def received(chunks: String*): IO[List[RESP]] =
    Stream
      .emits(chunks.toList)
      .flatMap(chunk => Stream.chunk(Chunk.array(chunk.getBytes(UTF_8))))
      .covary[IO]
      .through(RedisChannel.impl.receiveResp[IO])
      .compile
      .toList

  test("a chunk with one reply") {
    received("+a\r\n").assertEquals(List(Str("a")))
  }

  test("a chunk with several replies") {
    received("+a\r\n+b\r\n").assertEquals(List(Str("a"), Str("b")))
  }

  test("a chunk with a reply and part of the next") {
    received("+a\r\n+b", "\r\n").assertEquals(List(Str("a"), Str("b")))
  }

  test("a reply over several chunks") {
    received("$5\r\nhe", "llo", "\r\n").assertEquals(List(Bulk("hello")))
  }

  test("what's sent goes in as many writes as it has pieces, the same bytes as in one") {
    val commands                                   = Chunk[RESP](Arr(Bulk("SET"), Bulk("k"), Bulk("a" * 50)), Arr(Bulk("GET"), Bulk("k")))
    def writes(pieceSize: Int): IO[Vector[String]] =
      IO.ref(Vector.empty[String]).flatMap { done =>
        val write = (bytes: Chunk[Byte]) => done.update(_ :+ new String(bytes.toArray, UTF_8))
        RedisChannel.impl.writeInPieces[IO](write, pieceSize)(commands) >> done.get
      }
    for {
      once   <- writes(protocol.RESPWriter.PieceSize)
      pieces <- writes(20)
    } yield {
      assertEquals(once, Vector(s"*3\r\n$$3\r\nSET\r\n$$1\r\nk\r\n$$50\r\n${"a" * 50}\r\n*2\r\n$$3\r\nGET\r\n$$1\r\nk\r\n"))
      assert(pieces.size > 1, pieces)
      assert(pieces.forall(piece => piece.nonEmpty && piece.length <= 20), pieces)
      assertEquals(pieces.mkString, once.mkString)
    }
  }

  test("the trace log says what's sent and received, never the values") {
    IO.ref(Vector.empty[String]).flatMap { logged =>
      implicit val logWriter: LogWriter[IO] = new LogWriter[IO] {
        override def write[A: Show](level: LogLevel, a: =>A): IO[Unit] = logged.update(_ :+ implicitly[Show[A]].show(a))
      }
      val sending = Stream
        .emit(Arr(Bulk("AUTH"), Bulk("secret")))
        .covary[IO]
        .through(RedisChannel.impl.send[IO](_ => IO.unit))
      val receiving = Stream
        .chunk(Chunk.array("$6\r\nsecret\r\n-ERR wrong\r\n".getBytes(UTF_8)))
        .covary[IO]
        .through(RedisChannel.impl.receiveResp[IO])

      (sending.compile.drain >> receiving.compile.drain >> logged.get).map { lines =>
        assertEquals(
          lines,
          Vector("sending AUTH with 1 argument(s)", "receiving a bulk string of 6 bytes", "receiving the error ERR")
        )
      }
    }
  }

  test("the trace log says what kind of reply each is, and its size, without its values") {
    val described = List[RESP](
      Arr(Num(1L), Num(2L)),
      Arr(Bulk("secret"), Bulk("secret")),
      Err("ERR unknown command 'secret', with args beginning with: 'secret'"),
      NullBulk,
      NilArr,
      Num(1L),
      Str("secret"),
      Dict(List(Bulk("secret") -> Num(1L))),
      Uniq(List(Bulk("secret"))),
      Push(List(Bulk("secret"), Bulk("secret"))),
      Dbl(1.5),
      Bool(true),
      BigNum(BigInt(1)),
      NullReply,
      Verbatim("txt", "secret")
    ).map(RedisChannel.impl.described)
    assertEquals(
      described,
      List(
        "an array of 2",
        "an array of 2",
        "the error ERR",
        "a null bulk string",
        "a null array",
        "an integer",
        "a simple string",
        "a map of 1",
        "a set of 1",
        "a push of 2",
        "a double",
        "a boolean",
        "a big number",
        "a null",
        "a verbatim string of 6 characters"
      )
    )
  }

  test("what isn't a reply fails") {
    received("?\r\n").attempt.map(outcome => assert(outcome.isLeft, outcome.toString))
  }

  test("the replies before what isn't a reply in the same chunk are read, before it fails") {
    Stream
      .chunk(Chunk.array("+a\r\n+b\r\n?\r\n".getBytes(UTF_8)))
      .covary[IO]
      .through(RedisChannel.impl.receiveResp[IO])
      .attempt
      .compile
      .toList
      .map { outcome =>
        assertEquals(outcome.take(2), List(Right(Str("a")), Right(Str("b"))))
        assert(outcome.drop(2).headOption.exists(_.isLeft), outcome.toString)
      }
  }

  test("connecting fails once its time is up, instead of waiting for as long as the system allows") {
    val boom = new Exception("timed out")
    RedisChannel
      .withTimeout(cats.effect.Resource.eval(IO.never[Int]), 100.millis, boom)
      .use(IO.pure)
      .attempt
      .assertEquals(Left(boom))
  }

  test("a connection made in time is closed when it's done with") {
    IO.ref(false).flatMap { closed =>
      RedisChannel
        .withTimeout(cats.effect.Resource.make(IO.pure(1))(_ => closed.set(true)), 1.second, new Exception("timed out"))
        .use(IO.pure)
        .product(closed.get)
        .assertEquals(1 -> true)
    }
  }
}
