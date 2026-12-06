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

import cats.effect.kernel.{Deferred, Ref, Resource, Temporal}
import cats.syntax.all.*

import scala.collection.immutable.TreeMap
import scala.concurrent.duration.*

// a client's sends' timeouts, kept by one fiber, which sleeps until the earliest deadline, runs what's overdue, and sleeps until the next
// one: a send registers its deadline instead of racing its wait against a sleep of its own, which would take two fibers each time. A new
// deadline usually comes after the others, as most sends have the same timeout, so the fiber is woken only for one that comes before
private[fs2] final class Timeouts[F[_]] private (state: Ref[F, Timeouts.State[F]])(implicit F: Temporal[F]) {

  // runs action at due, a time of the monotonic clock, unless what's given is run first, which takes it back
  def at(due: FiniteDuration, action: F[Unit]): F[F[Unit]] =
    state
      .modify { s =>
        // a deadline already taken is moved on a nanosecond, so that each has its own
        var key = due.toNanos
        while (s.entries.contains(key)) key += 1
        val first = s.armed.forall(key < _)
        val armed = if (first) Some(key) else s.armed
        val wake  = if (first) Some(s.wake) else None
        s.copy(entries = s.entries.updated(key, action), armed = armed) -> (key -> wake)
      }
      .flatMap { case (key, wake) =>
        val takeBack = state.update(s => s.copy(entries = s.entries - key))
        wake.fold(F.pure(takeBack))(_.complete(()).as(takeBack))
      }

  // what's overdue is taken off and run, then the fiber waits for the earliest deadline left, or to be woken for one that comes before
  private[fs2] def run: F[Unit] =
    (F.monotonic, Deferred[F, Unit]).flatMapN { (now, wake) =>
      state
        .modify { s =>
          val (overdue, left) = s.entries.span(_._1 <= now.toNanos)
          val earliest        = left.headOption.map(_._1)
          s.copy(entries = left, armed = earliest, wake = wake) -> (overdue.values.toList -> earliest)
        }
        .flatMap { case (overdue, earliest) =>
          overdue.traverse_(_.attempt.void) >>
            earliest.fold(wake.get)(at => F.race(F.sleep((at - now.toNanos).nanos), wake.get).void)
        }
    }.foreverM
}

private[fs2] object Timeouts {
  // the deadlines, in nanoseconds of the monotonic clock, with what's run then; the deadline the fiber sleeps until, if any, and what wakes
  // it
  final case class State[F[_]](entries: TreeMap[Long, F[Unit]], armed: Option[Long], wake: Deferred[F, Unit])

  def apply[F[_]](implicit F: Temporal[F]): Resource[F, Timeouts[F]] =
    Resource
      .eval(Deferred[F, Unit].flatMap(wake => Ref.of[F, State[F]](State(TreeMap.empty, None, wake))))
      .map(new Timeouts(_))
      .flatTap(timeouts => F.background(timeouts.run))
}
