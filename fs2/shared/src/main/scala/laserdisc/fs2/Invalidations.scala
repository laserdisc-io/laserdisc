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

import _root_.fs2.Stream
import cats.effect.kernel.{Concurrent, Deferred, Ref, Resource, Unique}
import cats.effect.std.Queue
import cats.syntax.all.*
import laserdisc.protocol.Feed.{Invalidation, Unreadable}

// the tracking notices a client gets as pushes, for each stream reading them, from the moment it starts: a stream whose notices pile up
// gets Everything instead of those that didn't fit, as it would otherwise hold up the replies the connection reads. Once a server refuses
// to turn tracking on again, each stream gets Everything and fails, and so does one started after, until tracking is turned on again on
// that connection, or it's closed for good: each of a cluster's connections says for itself, as tracking turned on on another node
// doesn't track what's read on this one.
// Once the client is released, each stream gets Everything and fails with ClientTerminated, and so does one started after
private[fs2] final class Invalidations[F[_]: Concurrent] private (
    state: Ref[F, Invalidations.State[F]],
    ids: Ref[F, Long],
    stops: Ref[F, Map[Long, Queue[F, TrackingRefused]]],
    closed: Deferred[F, Unit]
) {
  def offer(notice: Either[Unreadable, Invalidation]): F[Unit] = state.get.flatMap(_.readers.values.toList.traverse_(_.offer(notice)))

  // what was tracked may have changed while there was no connection to say so
  def everything: F[Unit] = offer(Right(Invalidation.Everything))

  // the server refused to turn tracking on again on the connection, so what's read on it isn't tracked any more
  def refused(connection: Unique.Token, error: Throwable): F[Unit] =
    state
      .modify(now => (if (now.released) now else now.copy(refused = now.refused + (connection -> error))) -> now.readers.values.toList)
      .flatMap(_.traverse_(_.end(error)))

  // tracking was turned on again on the connection, so the streams started from now on get its notices, unless another connection's
  // tracking was refused too, or the client was released
  def restored(connection: Unique.Token): F[Unit] = state.update(now => now.copy(refused = now.refused - connection))

  // the connection was closed for good, as its node left the cluster: what was refused on it says nothing of what's read from now on
  def forget(connection: Unique.Token): F[Unit] = restored(connection)

  // the client was released, so no notice comes any more: for good, as nothing turns tracking on again
  def close: F[Unit] =
    state
      .modify(now => Invalidations.State[F](Map.empty, Map.empty, released = true) -> now.readers.values.toList)
      .flatMap(_.traverse_(_.end(ClientTerminated))) >> closed.complete(()).void

  // tracking that sent its notices to another connection wasn't turned on again on a new connection, as that id may be another's by then.
  // It never waits for a stream, as the connection says so as it's set up: a stream with no room left misses this one, after those it
  // hasn't taken yet, which say the same
  def stopped(error: TrackingRefused): F[Unit] = stops.get.flatMap(_.values.toList.traverse_(_.tryOffer(error)))

  // each time tracking that sent its notices to another connection stops, from when the stream starts
  def stopping: Stream[F, TrackingRefused] =
    Stream
      .resource(
        Resource.make((ids.getAndUpdate(_ + 1), Queue.bounded[F, TrackingRefused](Invalidations.stopsQueued)).tupled.flatTap {
          case (id, queue) => stops.update(_ + (id -> queue))
        }) { case (id, _) => stops.update(_ - id) }
      )
      .flatMap { case (_, queue) => Stream.fromQueueUnterminated(queue) }
      .interruptWhen(closed.get.as(Either.left[Throwable, Unit](ClientTerminated)))

  def stream: Stream[F, Either[Unreadable, Invalidation]] =
    Stream
      .resource(
        Resource.make(
          (ids.getAndUpdate(_ + 1), Invalidations.Reader[F]).flatMapN { (id, reader) =>
            state
              .modify { now =>
                now.failure
                  .fold(now.copy(readers = now.readers + (id -> reader)) -> Either.right[Throwable, Long](id))(error => now -> Left(error))
              }
              .map(_.map(_ -> reader))
          }
        )(_.traverse_ { case (id, _) => state.update(now => now.copy(readers = now.readers - id)) })
      )
      .flatMap(_.fold(Stream.emit(Right(Invalidation.Everything)) ++ Stream.raiseError[F](_), _._2.stream))
}

private[fs2] object Invalidations {
  private final val queueSize   = 1024
  private final val stopsQueued = 16

  // the streams reading the notices, each connection's refusal to turn tracking on again, and whether the client was released
  final case class State[F[_]](readers: Map[Long, Reader[F]], refused: Map[Unique.Token, Throwable], released: Boolean) {
    // what a stream started now fails with: the client's release, or else a connection's refusal
    def failure: Option[Throwable] = if (released) Some(ClientTerminated) else refused.values.headOption
  }

  def apply[F[_]: Concurrent]: F[Invalidations[F]] =
    (
      Ref.of[F, State[F]](State(Map.empty, Map.empty, released = false)),
      Ref.of[F, Long](0L),
      Ref.of[F, Map[Long, Queue[F, TrackingRefused]]](Map.empty),
      Deferred[F, Unit]
    )
      .mapN(new Invalidations(_, _, _, _))

  // notices for a client, until it's released
  def resource[F[_]: Concurrent]: Resource[F, Invalidations[F]] = Resource.make(apply[F])(_.close)

  final class Reader[F[_]: Concurrent] private[fs2] (
      queue: Queue[F, Either[Unreadable, Invalidation]],
      behind: Ref[F, Boolean],
      ended: Deferred[F, Throwable]
  ) {
    // a notice with no room is dropped, and Everything follows the next one read. The stream may have read all there was meanwhile, and
    // wait for a notice: Everything is queued too, when there's room for it now, which wakes it
    def offer(notice: Either[Unreadable, Invalidation]): F[Unit] =
      queue.tryOffer(notice).flatMap(queued => (behind.set(true) >> queue.tryOffer(Right(Invalidation.Everything)).void).unlessA(queued))

    // the stream ends with Everything and the error
    def end(error: Throwable): F[Unit] = ended.complete(error).void

    // the notices dropped for want of room came after those queued, so Everything follows the next one read
    def stream: Stream[F, Either[Unreadable, Invalidation]] =
      Stream.repeatEval(Concurrent[F].race(ended.get, queue.take)).flatMap {
        case Left(error)   => Stream.emit(Right(Invalidation.Everything)) ++ Stream.raiseError[F](error)
        case Right(notice) =>
          Stream
            .eval(behind.getAndSet(false))
            .flatMap(dropped => if (dropped) Stream(notice, Right(Invalidation.Everything)) else Stream(notice))
      }
  }
  object Reader {
    def apply[F[_]: Concurrent]: F[Reader[F]] =
      (Queue.bounded[F, Either[Unreadable, Invalidation]](queueSize), Ref.of[F, Boolean](false), Deferred[F, Throwable])
        .mapN(new Reader(_, _, _))
  }
}
