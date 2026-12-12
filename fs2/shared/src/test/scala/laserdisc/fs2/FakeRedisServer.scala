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

import _root_.fs2.io.net.Network
import _root_.fs2.{Chunk, Stream}
import _root_.fs2.io.net.ServerSocket
import cats.effect.{Deferred, IO, Resource}
import cats.syntax.all.*
import com.comcast.ip4s
import laserdisc.fs2.literals.*

import java.nio.charset.StandardCharsets.UTF_8
import scala.concurrent.duration.*

// a stand-in for a Redis server, to test how the client behaves when the server does
object FakeRedisServer {
  def bulk(s: String): String = s"$$${s.length}\r\n$s\r\n"

  private val bindInRange: Resource[IO, (ServerSocket[IO], Port)] =
    Resource.eval(IO(20000 + scala.util.Random.nextInt(20000))).flatMap { p =>
      Network[IO]
        .bind(ip4s.SocketAddress(ip4s.Ipv4Address.fromString("127.0.0.1").get, ip4s.Port.fromInt(p).get))
        .map(_ -> Port.unsafeFrom(p))
    }

  private def withRetries[A](r: Resource[IO, A], attempts: Int = 10): Resource[IO, A] =
    r.handleErrorWith { (e: Throwable) =>
      if (attempts > 1) withRetries(r, attempts - 1) else Resource.raiseError[IO, A, Throwable](e)
    }

  // a server that answers the commands of its n-th connection (from 1) with the replies of `handle`
  def apply(handle: (Int, Stream[IO, RESP]) => Stream[IO, String]): Resource[IO, Port] = serving(withRetries(bindInRange))(handle)

  // the same, on the port given, as for a server that comes back where the client is trying to connect
  def on(port: Port)(handle: (Int, Stream[IO, RESP]) => Stream[IO, String]): Resource[IO, Port] =
    serving(
      Network[IO]
        .bind(ip4s.SocketAddress(ip4s.Ipv4Address.fromString("127.0.0.1").get, ip4s.Port.fromInt(port.value).get))
        .map(_ -> port)
    )(handle)

  // on Node.js, closing a server waits for all its connections to end, those it accepted while it stopped serving too, which nothing closes:
  // wait for those only a little
  private def closingSoon[A](bound: Resource[IO, A]): Resource[IO, A] =
    Resource.make(bound.allocated)(_._2.start.flatMap(_.join.void.timeoutTo(1.second, IO.unit))).map(_._1)

  private def serving(
      bound: Resource[IO, (ServerSocket[IO], Port)]
  )(handle: (Int, Stream[IO, RESP]) => Stream[IO, String]): Resource[IO, Port] =
    closingSoon(bound).flatMap { case (server, port) =>
      Resource.eval(IO.ref(0)).flatMap { connections =>
        server.accept
          .map { socket =>
            Stream
              .eval(connections.updateAndGet(_ + 1))
              .flatMap { n =>
                handle(n, socket.reads.through(RedisChannel.impl.receiveResp[IO]))
                  .flatMap(reply => Stream.chunk(Chunk.array(reply.getBytes(UTF_8))))
                  .through(socket.writes) ++ Stream.exec(socket.endOfOutput)
              }
              // a client closing its connection with replies unread resets it, which ends only that connection, as with a real server:
              // otherwise the error would stop the server, closing the client's other connections
              // whatever the socket fails with: on Node.js some of its errors, like a write cancelled by the reset, aren't IOExceptions
              .handleErrorWith(_ => Stream.empty)
          }
          .parJoinUnbounded
          .compile
          .drain
          .background
          .as(port)
      }
    }

  // a server on a port of its own that answers as it's told once told, for servers whose replies name each other's ports: binding a port
  // found free earlier could find it taken by then
  val toldLater: Resource[IO, (Port, ((Int, Stream[IO, RESP]) => Stream[IO, String]) => IO[Unit])] =
    Resource.eval(Deferred[IO, (Int, Stream[IO, RESP]) => Stream[IO, String]]).flatMap { told =>
      FakeRedisServer((n, requests) => Stream.eval(told.get).flatMap(_(n, requests))).map(_ -> (told.complete(_).void))
    }

  val unusedPort: Resource[IO, Port] =
    Resource.eval(withRetries(bindInRange).use(bound => IO.pure(bound._2)))

  def address(port: Port): RedisAddress = RedisAddress("127.0.0.1", port)

  // retries until the server replies, as the client fails commands while it is disconnected
  def untilReplied[A](send: IO[Maybe[A]]): IO[A] =
    IO.monotonic.flatMap { start =>
      def loop: IO[A] =
        send.timeout(5.seconds).attempt.flatMap {
          case Right(Right(a)) => IO.pure(a)
          case other           =>
            IO.monotonic.flatMap { now =>
              if (now - start < 15.seconds) IO.sleep(200.millis) >> loop
              else IO.raiseError(new RuntimeException(s"no reply in time, last: $other"))
            }
        }
      loop
    }

  // the key of a command like GET key
  def keyOf(command: RESP): String =
    command match {
      case Arr(_ :: Bulk(key) :: _) => key
      case other                    => sys.error(s"unexpected command $other")
    }
}
