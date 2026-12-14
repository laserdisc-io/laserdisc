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
package bench

import _root_.fs2.{Chunk, Stream}
import _root_.fs2.io.net.Socket
import cats.effect.IO
import cats.effect.std.Queue
import cats.effect.unsafe.implicits.global
import cats.syntax.all.*
import com.comcast.ip4s.{GenSocketAddress, SocketAddress}
import laserdisc.redis_8_10 as cmd
import org.openjdk.jmh.annotations.*

import java.net.SocketOption
import java.nio.charset.StandardCharsets.UTF_8

/** GETs per second through the whole client, its connection writing and reading RESP, with callers sharing it as in `CallersBench`, but
  * with a socket in memory that answers each write at once, with a reply for each command: what the client costs, without the network
  */
@State(Scope.Benchmark)
@BenchmarkMode(Array(Mode.Throughput))
@Fork(1)
@Warmup(iterations = 3, time = 2)
@Measurement(iterations = 5, time = 2)
class WireBench {
  import WireBench.*

  @Param(Array("1", "16", "256"))
  var callers: Int = 0

  private var client: RedisClient[IO] = null
  private var close: IO[Unit]         = null

  @Setup
  def setup(): Unit = {
    val wire: RedisClient.impl.Wire[IO] =
      (_, onConnected) =>
        (sending, answer) =>
          Queue.unbounded[IO, Chunk[Byte]].flatMap { replies =>
            val socket = new Answering(replies)
            onConnected >> IO
              .race(
                sending(RedisChannel.impl.write(socket.write)),
                RedisChannel.impl.readReplies(socket, RedisClient.DefaultMaxReplySize.value)(answer)
              )
              .void
          }
    val (opened, closing) =
      RedisClient.impl
        .connection[IO](wire, List(RedisAddress(Host.unsafeFrom("127.0.0.1"), Port.unsafeFrom(6400))))
        .flatMap(RedisClient.impl.mkClient[IO, RESPVersion.RESP2](_))
        .allocated
        .unsafeRunSync()
    client = opened
    close = closing
  }

  @TearDown
  def tearDown(): Unit = close.unsafeRunSync()

  @Benchmark
  @OperationsPerInvocation(WireBench.Gets)
  def gets(): Unit =
    List.fill(callers)(client.send(cmd.get[String](key)).rethrow.replicateA_(Gets / callers)).parSequence_.unsafeRunSync()
}

object WireBench {

  // how many GETs each run of the benchmark sends, split between the callers
  final val Gets = 2048

  private val key: Key = Key.unsafeFrom("bench:key")

  // a GET's reply, as the server sends it
  private val Reply: Array[Byte] = "$5\r\nvalue\r\n".getBytes(UTF_8)

  // a socket standing for a server that answers each command written with Reply: every command starts with an array's *, as no GET's key
  // here holds one
  private final class Answering(replies: Queue[IO, Chunk[Byte]]) extends Socket[IO] {
    override def read(maxBytes: Int): IO[Option[Chunk[Byte]]] = replies.take.map(Some(_))
    override def write(bytes: Chunk[Byte]): IO[Unit]          = {
      val commands = bytes.foldLeft(0)((n, byte) => if (byte == '*') n + 1 else n)
      val answer   = new Array[Byte](commands * Reply.length)
      var n        = 0
      while (n < commands) {
        System.arraycopy(Reply, 0, answer, n * Reply.length, Reply.length)
        n += 1
      }
      replies.offer(Chunk.array(answer))
    }
    override def endOfOutput: IO[Unit] = IO.unit
    override def isOpen: IO[Boolean]   = IO.pure(true)

    // the client doesn't use these
    override def readN(numBytes: Int): IO[Chunk[Byte]]                       = IO.raiseError(new UnsupportedOperationException)
    override def reads: Stream[IO, Byte]                                     = Stream.raiseError[IO](new UnsupportedOperationException)
    override def endOfInput: IO[Unit]                                        = IO.unit
    override def writes: _root_.fs2.Pipe[IO, Byte, Nothing]                  = _ => Stream.raiseError[IO](new UnsupportedOperationException)
    override def localAddress: IO[SocketAddress[com.comcast.ip4s.IpAddress]] = IO.raiseError(new UnsupportedOperationException)
    override def remoteAddress: IO[SocketAddress[com.comcast.ip4s.IpAddress]] = IO.raiseError(new UnsupportedOperationException)
    override def peerAddress: GenSocketAddress                                = throw new UnsupportedOperationException
    override def address: GenSocketAddress                                    = throw new UnsupportedOperationException
    override def supportedOptions: IO[Set[SocketOption[?]]]                   = IO.pure(Set.empty)
    override def getOption[A](key: SocketOption[A]): IO[Option[A]]            = IO.pure(None)
    override def setOption[A](key: SocketOption[A], value: A): IO[Unit]       = IO.unit
  }
}
