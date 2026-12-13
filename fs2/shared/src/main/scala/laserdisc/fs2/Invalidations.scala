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
import cats.effect.kernel.{Concurrent, Ref, Resource}
import cats.effect.std.Queue
import cats.syntax.all.*
import laserdisc.protocol.Feed.{Invalidation, Unreadable}

// the tracking notices a client gets as pushes, for each stream reading them, from the moment it starts: a stream whose notices pile up
// gets Everything instead of those that didn't fit, as it would otherwise hold up the replies the connection reads
private[fs2] final class Invalidations[F[_]: Concurrent] private (readers: Ref[F, Map[Long, Invalidations.Reader[F]]], ids: Ref[F, Long]) {
  def offer(notice: Either[Unreadable, Invalidation]): F[Unit] = readers.get.flatMap(_.values.toList.traverse_(_.offer(notice)))

  // what was tracked may have changed while there was no connection to say so
  def everything: F[Unit] = offer(Right(Invalidation.Everything))

  def stream: Stream[F, Either[Unreadable, Invalidation]] =
    Stream
      .resource(
        Resource.make(
          (ids.getAndUpdate(_ + 1), Invalidations.Reader[F]).flatMapN((id, reader) => readers.update(_ + (id -> reader)).as(id -> reader))
        ) { case (id, _) => readers.update(_ - id) }
      )
      .flatMap(_._2.stream)
}

private[fs2] object Invalidations {
  private final val queueSize = 1024

  def apply[F[_]: Concurrent]: F[Invalidations[F]] =
    (Ref.of[F, Map[Long, Reader[F]]](Map.empty), Ref.of[F, Long](0L)).mapN(new Invalidations(_, _))

  final class Reader[F[_]: Concurrent] private[fs2] (queue: Queue[F, Either[Unreadable, Invalidation]], behind: Ref[F, Boolean]) {
    // a notice with no room is dropped, and Everything follows the next one read. The stream may have read all there was meanwhile, and
    // wait for a notice: Everything is queued too, when there's room for it now, which wakes it
    def offer(notice: Either[Unreadable, Invalidation]): F[Unit] =
      queue.tryOffer(notice).flatMap(queued => (behind.set(true) >> queue.tryOffer(Right(Invalidation.Everything)).void).unlessA(queued))

    // the notices dropped for want of room came after those queued, so Everything follows the next one read
    def stream: Stream[F, Either[Unreadable, Invalidation]] =
      Stream.repeatEval(queue.take).flatMap { notice =>
        Stream
          .eval(behind.getAndSet(false))
          .flatMap(dropped => if (dropped) Stream(notice, Right(Invalidation.Everything)) else Stream(notice))
      }
  }
  object Reader {
    def apply[F[_]: Concurrent]: F[Reader[F]] =
      (Queue.bounded[F, Either[Unreadable, Invalidation]](queueSize), Ref.of[F, Boolean](false)).mapN(new Reader(_, _))
  }
}
