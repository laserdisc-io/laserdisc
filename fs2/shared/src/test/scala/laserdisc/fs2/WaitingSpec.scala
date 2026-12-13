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

import cats.effect.IO
import cats.effect.kernel.Outcome
import cats.syntax.all.*
import munit.CatsEffectSuite

import scala.concurrent.duration.*

// a batch the connection takes is never lost: one the timer can't see, and nothing fails, would leave its caller waiting forever
final class WaitingSpec extends CatsEffectSuite {

  private val batch: IO[Batch[IO]] = Claim[IO].map(Batch[IO](Vector.empty, _, 1.second, 1.second))

  // a taker waits, a batch comes, and the taker is cancelled a few steps later, as the connection's wait between servers ends: the batch is
  // then either the taker's or still queued, whichever step the cancel came at
  private def cancelledAsItComes[A](take: Waiting[IO] => IO[A])(had: A => List[Batch[IO]]): IO[Unit] =
    (0 until 1000).toList.traverse_ { round =>
      (Waiting[IO](16), batch).flatMapN { (waiting, offered) =>
        take(waiting).start.flatMap { taker =>
          IO.cede.replicateA_(round % 4) >> waiting.offer(offered) >> IO.cede.replicateA_(round % 3) >> taker.cancel >>
            taker.join
              .flatMap {
                case Outcome.Succeeded(took) => took.map(had)
                case _                       => IO.pure(List.empty[Batch[IO]])
              }
              .flatMap { took =>
                waiting.dropAll.map(left => assertEquals((took ++ left.toList).map(_ eq offered), List(true), s"round $round"))
              }
        }
      }
    }

  test("a take cancelled as a batch comes either takes it or leaves it queued") {
    cancelledAsItComes(_.takeOne)(List(_))
  }

  test("taking all that's queued, cancelled as a batch comes, either takes it or leaves it queued") {
    cancelledAsItComes(_.takeQueued)(_.toList)
  }

  test("offers that stop waiting for room, cancelled or timed out, are no longer kept, and one still waiting gets in once there's room") {
    (Waiting[IO](1), batch, batch, batch).flatMapN { (waiting, first, second, last) =>
      waiting.offer(first) >>
        (1 to 100).toList.traverse_(_ => waiting.offer(second).timeout(1.milli).attempt) >>
        waiting.waitingForRoom.flatMap { before =>
          waiting.offer(second).start.flatMap(offering => waiting.waitingForRoom.iterateUntil(_ > before) >> offering.cancel)
        } >>
        waiting.waitingForRoom.assertEquals(0) >>
        waiting.offer(last).start.flatMap { offering =>
          waiting.waitingForRoom.iterateUntil(_ == 1) >> waiting.waitingForRoom.assertEquals(1) >>
            waiting.takeOne.map(taken => assert(taken eq first)) >> offering.joinWithNever >>
            waiting.takeOne.map(taken => assert(taken eq last)) >> waiting.waitingForRoom.assertEquals(0)
        }
    }
  }
}
