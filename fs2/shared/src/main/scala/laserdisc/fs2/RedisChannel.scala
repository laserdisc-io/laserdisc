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

import _root_.fs2.{Chunk, Pipe, Stream}
import _root_.fs2.io.net.{Network, Socket}
import cats.MonadThrow
import cats.effect.{Resource, Temporal}
import cats.effect.syntax.all.*
import cats.syntax.all.*
import com.comcast.ip4s.{Host, SocketAddress}
import laserdisc.protocol.*
import log.effect.fs2.LogSelector

import scala.concurrent.duration.*

object RedisChannel {
  // the commands are sent and the replies read by two loops, until the server closes the connection or either fails, which stops the
  // other. sending is given how to write the commands that go together, and writes them in turn, and the replies complete in each read
  // are answered as they're read
  private[fs2] final def apply[F[_]: Network: LogSelector: Temporal](
      address: SocketAddress[Host],
      receiveBufferSizeBytes: Int,
      maxReplySize: Int,
      connectTimeout: FiniteDuration,
      onConnected: F[Unit],
      secure: Socket[F] => Resource[F, Socket[F]] = (socket: Socket[F]) => Resource.pure[F, Socket[F]](socket)
  )(sending: (Chunk[RESP] => F[Unit]) => F[Unit], answer: Chunk[RESP] => F[Unit]): F[Unit] =
    connectedSocket(address, receiveBufferSizeBytes, connectTimeout, secure).use { socket =>
      val writing = sending(impl.write(socket.write))
      val reading = impl.readReplies(socket, maxReplySize)(answer)

      (onConnected >> Temporal[F].race(writing, reading).void).guarantee(socket.endOfOutput)
    }

  /** How long connecting waits, unless told otherwise: an address that drops what's sent to it is otherwise waited on for as long as the
    * system allows, which can be minutes
    */
  final val DefaultConnectTimeout: FiniteDuration = 10.seconds

  // secure, as with TLS, is within the time connecting has, as a server can accept the connection and then not answer
  private[fs2] final def connectedSocket[F[_]: Network: Temporal](
      address: SocketAddress[Host],
      receiveBufferSizeBytes: Int,
      connectTimeout: FiniteDuration = DefaultConnectTimeout,
      secure: Socket[F] => Resource[F, Socket[F]] = (socket: Socket[F]) => Resource.pure[F, Socket[F]](socket)
  ): Resource[F, Socket[F]] =
    withTimeout(
      Network[F].connect(address, PlatformDependent.socketOptions(receiveBufferSizeBytes)).flatMap(secure),
      connectTimeout,
      ConnectTimedOut(address, connectTimeout)
    )

  // acquiring the resource fails with the error once the time is up, and what it acquired by then is released
  private[fs2] final def withTimeout[F[_]: Temporal, A](
      resource: Resource[F, A],
      after: FiniteDuration,
      error: =>Throwable
  ): Resource[F, A] =
    Resource.applyFull { poll =>
      poll(RedisClient.impl.within(resource.allocated, after, Temporal[F].raiseError[(A, F[Unit])](error))).map { case (a, release) =>
        a -> ((_: Resource.ExitCase) => release)
      }
    }

  private[fs2] object impl {
    // what the trace log says of a command: its name, never its arguments, which can be passwords or the application's data
    def command(resp: RESP): String = resp match {
      case Arr(Bulk(name) :: arguments) => s"$name with ${arguments.size} argument(s)"
      case other                        => described(other)
    }

    // what the trace log says of a reply: never its values, nor an error's message, which can repeat a command's arguments
    def described(resp: RESP): String = resp match {
      case Arr(elements)     => s"an array of ${elements.size}"
      case bulk: Bulk        => s"a bulk string of ${bulk.bytes.size} bytes"
      case NullBulk          => "a null bulk string"
      case NilArr            => "a null array"
      case Num(_)            => "an integer"
      case Str(_)            => "a simple string"
      case Err(message)      => s"the error ${message.takeWhile(_ != ' ')}"
      case Dict(entries)     => s"a map of ${entries.size}"
      case Uniq(elements)    => s"a set of ${elements.size}"
      case Push(elements)    => s"a push of ${elements.size}"
      case Dbl(_)            => "a double"
      case Bool(_)           => "a boolean"
      case BigNum(_)         => "a big number"
      case NullReply         => "a null"
      case Verbatim(_, text) => s"a verbatim string of ${text.length} characters"
    }

    // what comes together, as a batch's commands, is written at once
    def write[F[_]: MonadThrow](socketWrite: Chunk[Byte] => F[Unit])(resps: Chunk[RESP])(implicit logSelector: LogSelector[F]): F[Unit] =
      writeInPieces(socketWrite, RESPWriter.PieceSize)(resps)

    // in as many writes as there are pieces, as an array holds about 2 GiB at most
    def writeInPieces[F[_]: MonadThrow](socketWrite: Chunk[Byte] => F[Unit], pieceSize: Int)(resps: Chunk[RESP])(
        implicit logSelector: LogSelector[F]
    ): F[Unit] =
      resps.traverse_(resp => logSelector.log.trace(s"sending ${command(resp)}")) >>
        MonadThrow[F].unit.map(_ => RESPWriter(resps.iterator, pieceSize)).flatMap { written =>
          written.full.traverse_ { case (array, length) => socketWrite(Chunk.array(array, 0, length)) } >>
            socketWrite(Chunk.array(written.array, 0, written.length))
        }

    def send[F[_]: MonadThrow](socketWrite: Chunk[Byte] => F[Unit])(
        implicit logSelector: LogSelector[F]
    ): Pipe[F, RESP, Unit] =
      _.chunks.evalMap(write(socketWrite))

    // what the server sends, up to ReadSize bytes at a time, as a big reply would otherwise take a step of the stream for each 8 KiB
    def reads[F[_]](socket: Socket[F]): Stream[F, Byte] = Stream.repeatEval(socket.read(ReadSize)).unNoneTerminate.unchunks

    private[fs2] final val ReadSize = 64 * 1024

    // reads the socket until the server closes it, giving the replies complete in each read together, as they're read, without a stream's
    // steps between a read and its replies. Those before what isn't a reply are given before it fails
    def readReplies[F[_]: MonadThrow](socket: Socket[F], maxReplySize: Int)(each: Chunk[RESP] => F[Unit])(
        implicit logSelector: LogSelector[F]
    ): F[Unit] =
      MonadThrow[F].unit.map(_ => new RESPReader(maxReplySize)).flatMap { reader =>
        def loop: F[Unit] =
          socket.read(ReadSize).flatMap {
            case None        => MonadThrow[F].unit
            case Some(bytes) =>
              val slice   = bytes.toArraySlice
              val replies = Vector.newBuilder[RESP]
              val failed  =
                try {
                  reader.read(slice.values, slice.offset, slice.length)(replies += _)
                  None
                } catch {
                  case unreadable: UnknownBufferState => Some(unreadable)
                  case tooBig: ReplyBiggerThan        => Some(tooBig)
                }
              val read     = Chunk.from(replies.result())
              val answered =
                if (read.isEmpty) MonadThrow[F].unit
                else read.traverse_(resp => logSelector.log.trace(s"receiving ${described(resp)}")) >> each(read)
              answered >> failed.fold(loop)(MonadThrow[F].raiseError[Unit](_))
          }
        loop
      }

    // the replies in the bytes read, each read as soon as it's all come, and those complete in the same bytes going on together, as a
    // chunk. Those before what isn't a reply go on before the stream fails
    def receiveResp[F[_]: MonadThrow](implicit logSelector: LogSelector[F]): Pipe[F, Byte, RESP] = receiveRespUpTo(RESPReader.MaxBuffer)

    // the same, failing with a reply bigger than maxReplySize
    def receiveRespUpTo[F[_]: MonadThrow](maxReplySize: Int)(implicit logSelector: LogSelector[F]): Pipe[F, Byte, RESP] =
      bytes =>
        Stream
          .suspend {
            val reader = new RESPReader(maxReplySize)
            bytes.chunks.flatMap { chunk =>
              val slice   = chunk.toArraySlice
              val replies = Vector.newBuilder[RESP]
              val failed  =
                try {
                  reader.read(slice.values, slice.offset, slice.length)(replies += _)
                  None
                } catch {
                  case unreadable: UnknownBufferState => Some(unreadable)
                  case tooBig: ReplyBiggerThan        => Some(tooBig)
                }
              Stream.chunk(Chunk.from(replies.result())) ++ failed.fold(Stream.empty.covaryAll[F, RESP])(Stream.raiseError[F](_))
            }
          }
          .evalTapChunk(resp => logSelector.log.trace(s"receiving ${described(resp)}"))
  }
}
