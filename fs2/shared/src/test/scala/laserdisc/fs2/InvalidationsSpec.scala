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
import laserdisc.fs2.literals.*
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

  test(
    "once closed, each stream gets Everything and fails with ClientTerminated, and so does one started after, though tracking is restored"
  ) {
    (Invalidations[IO], IO.unique).flatMapN { (notices, connection) =>
      (notices.stream.attempt.compile.toList.start, notices.stream.attempt.compile.toList.start).tupled.flatMap { case (first, second) =>
        for {
          _       <- IO.sleep(100.millis)
          _       <- notices.offer(a)
          _       <- notices.close
          one     <- first.joinWithNever.timeout(2.seconds)
          other   <- second.joinWithNever.timeout(2.seconds)
          _       <- notices.restored(connection)
          _       <- notices.refused(connection, new RuntimeException("refused"))
          started <- notices.stream.attempt.compile.toList.timeout(2.seconds)
        } yield {
          // a notice not taken yet may be left for Everything, which covers it
          val ending = List(Right(Right(Invalidation.Everything)), Left(ClientTerminated))
          assertEquals(one.takeRight(2), ending)
          assertEquals(other.takeRight(2), ending)
          assertEquals(started, ending)
        }
      }
    }
  }

  test("tracking refused on one connection fails the streams started after until it's turned on again on that one, or it's closed") {
    (Invalidations[IO], IO.unique, IO.unique).flatMapN { (notices, refusing, other) =>
      val refusal = TrackingRefused(RedisAddress("127.0.0.1", 7102), "NOPERM")
      // whether a stream started now fails with the refusal, or else waits for notices
      val fails = notices.stream.compile.drain.attempt.timeout(300.millis).attempt.map(_ == Right(Left(refusal)))
      for {
        _             <- notices.refused(refusing, refusal)
        refused       <- fails
        _             <- notices.restored(other)
        elsewhere     <- fails
        _             <- notices.restored(refusing)
        there         <- fails
        _             <- notices.refused(refusing, refusal)
        _             <- notices.forget(refusing)
        closedForGood <- fails
      } yield {
        assert(refused, "a stream started after the refusal didn't fail")
        assert(elsewhere, "tracking turned on on another connection let a stream start")
        assert(!there, "tracking turned on again on the connection that refused it didn't let a stream start")
        assert(!closedForGood, "the connection that refused it, closed for good, still failed a stream")
      }
    }
  }

  test("a tracking stop never waits for a stream that doesn't take it, which gets those it had room for, then those after") {
    Invalidations[IO].flatMap { notices =>
      def stop(n: Int) = TrackingRefused(RedisAddress("127.0.0.1", 6379), s"stopped $n")
      val stops        = (1 to 40).toList.map(stop)
      // the stream is held at its first stop
      (IO.deferred[Unit], IO.ref(List.empty[TrackingRefused])).flatMapN { (held, taken) =>
        val late = stop(41)
        notices.stopping.evalTap(stop => taken.update(_ :+ stop) >> held.get).takeThrough(_ != late).compile.drain.start.flatMap { reading =>
          for {
            _       <- IO.sleep(100.millis)
            stopped <- stops.traverse_(notices.stopped).timeout(1.second).attempt
            _       <- held.complete(())
            _       <- IO.sleep(100.millis)
            _       <- notices.stopped(late)
            _       <- reading.joinWithNever.timeout(2.seconds)
            got     <- taken.get
          } yield {
            assertEquals(stopped, Right(()))
            // in order, from the first, at least the 16 its queue holds, then the one after it took them. Which others it gets depends on
            // when it takes them: it can take those queued while they're published, which makes room for later ones after some were dropped
            val first = got.dropRight(1)
            assertEquals(first.headOption, stops.headOption)
            assertEquals(first, stops.filter(first.contains))
            assertEquals(first.distinct, first)
            assert(first.size >= 16, s"got ${first.size}")
            assertEquals(got.lastOption, Some(late))
          }
        }
      }
    }
  }

  test("once closed, the tracking stops end with ClientTerminated, and so does a stream of them started after") {
    Invalidations[IO].flatMap { notices =>
      val stop = TrackingRefused(RedisAddress("127.0.0.1", 6379), "stopped")
      notices.stopping.attempt.compile.toList.start.flatMap { reading =>
        for {
          _       <- IO.sleep(100.millis)
          _       <- notices.stopped(stop)
          _       <- IO.sleep(100.millis)
          _       <- notices.close
          before  <- reading.joinWithNever.timeout(2.seconds)
          started <- notices.stopping.attempt.compile.toList.timeout(2.seconds)
        } yield {
          assertEquals(before, List(Right(stop), Left(ClientTerminated)))
          assertEquals(started, List(Left(ClientTerminated)))
        }
      }
    }
  }
}
