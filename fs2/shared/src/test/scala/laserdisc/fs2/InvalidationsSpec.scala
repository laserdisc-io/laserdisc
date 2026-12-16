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

import cats.effect.std.Queue
import cats.effect.{IO, Ref}
import cats.syntax.all.*
import laserdisc.protocol.Feed.{Invalidation, Unreadable}
import munit.CatsEffectSuite

import scala.concurrent.duration.*

final class InvalidationsSpec extends CatsEffectSuite {

  private type Notice = Either[Unreadable, Invalidation]

  private val a: Notice = Right(Invalidation.Keys(List(Key("a"))))
  private val b: Notice = Right(Invalidation.Keys(List(Key("b"))))

  // a queue that, when a notice doesn't fit, runs read before saying so, as a stream reading all there is at that moment would
  private def emptiedAsItsFull(queue: Queue[IO, Notice], read: IO[Unit]): Queue[IO, Notice] =
    new Queue[IO, Notice] {
      override def offer(a: Notice): IO[Unit]       = queue.offer(a)
      override def tryOffer(a: Notice): IO[Boolean] = queue.tryOffer(a).flatTap(queued => read.unlessA(queued))
      override def take: IO[Notice]                 = queue.take
      override def tryTake: IO[Option[Notice]]      = queue.tryTake
      override def size: IO[Int]                    = queue.size
    }

  test("a notice dropped as the stream reads all there was is followed by Everything, though no other notice comes") {
    (Queue.bounded[IO, Notice](1), Ref.of[IO, List[Notice]](Nil), Ref.of[IO, Boolean](false), IO.deferred[Throwable]).flatMapN {
      (queue, read, behind, ended) =>
        val emptied = emptiedAsItsFull(queue, queue.tryTake.flatMap(_.traverse_(notice => read.update(_ :+ notice))))
        val reader  = new Invalidations.Reader[IO](emptied, behind, ended)
        reader.offer(a) >> reader.offer(b) >>
          (read.get, reader.stream.take(1).compile.toList.timeout(2.seconds)).tupled.map { case (before, after) =>
            assertEquals(before, List(a))
            assertEquals(after, List(Right(Invalidation.Everything)))
          }
    }
  }
}
