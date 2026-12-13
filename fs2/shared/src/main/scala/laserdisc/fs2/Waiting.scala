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

import _root_.fs2.Chunk
import cats.effect.kernel.{Concurrent, Deferred, Ref}
import cats.syntax.all.*

import scala.collection.immutable.Queue

// the batches a connection has been given and hasn't sent yet: those queued, in their order, as many as capacity at most; those it has
// taken to send; and those it took and didn't get to send before it went, which go before the queue on the next connection. A batch moves
// from one to the other in one step, so that the connection's timer, which looks at them all at once, always finds it. Only the connection
// takes from the queue, so there's one taker waiting at most
private[fs2] final class Waiting[F[_]] private (state: Ref[F, Waiting.State[F]], capacity: Int)(implicit F: Concurrent[F]) {
  import Waiting.State

  // queues the batch, unless there's no room. One due before the deadline the timer sleeps until wakes it, and one that comes while the timer
  // looks is noted, for it to sleep until if it's the earliest. Once queued, the taker and the timer are told, even if the offer is cancelled
  def tryOffer(batch: Batch[F]): F[Boolean] =
    F.uncancelable(_ =>
      state.modify { s =>
        if (s.size >= capacity) s -> F.pure(false)
        else {
          val due    = batch.due.toNanos
          val queued = s.copy(queued = s.queued.enqueue(batch), size = s.size + 1, taker = None)
          val told   = s.taker.fold(F.unit)(_.complete(()).void)
          if (s.armed == Waiting.Looking) queued.copy(noted = s.noted min due) -> told.as(true)
          else if (due < s.armed) queued.copy(armed = due) -> (told >> s.wake.complete(())).as(true)
          else queued                                      -> told.as(true)
        }
      }.flatten
    )

  // queues the batch, waiting for room. An offer that stops waiting, as when its send times out, is no longer told when there's room
  def offer(batch: Batch[F]): F[Unit] =
    tryOffer(batch).flatMap { queued =>
      if (queued) F.unit
      else
        Deferred[F, Unit].flatMap { room =>
          val gone = state.update(s => s.copy(room = s.room.filterNot(_ eq room)))
          F.uncancelable { poll =>
            state
              .modify(s => if (s.size < capacity) s -> F.unit else s.copy(room = room :: s.room) -> F.onCancel(poll(room.get), gone))
              .flatten
          } >> offer(batch)
        }
    }

  // how many offers wait for room, for tests
  private[fs2] def waitingForRoom: F[Int] = state.get.map(_.room.size)

  // takes the queued batches to send, waiting for one. Their chunk is made after taking them, as making it while taking would make it again
  // each time an offer gets in first
  def takeQueued: F[Chunk[Batch[F]]] =
    whenQueued(s => s.copy(queued = Queue.empty, size = 0, taken = s.queued, room = Nil) -> s.queued)(Chunk.from(_))

  // takes the batches to send again, if any
  def takeAgain: F[Chunk[Batch[F]]] = state.modify(s => s.copy(again = Queue.empty, taken = s.again) -> s.again).map(Chunk.from(_))

  // the batches taken that weren't sent are to be sent again, after those already to be sent again: one that's claimed was sent, or its
  // caller gave up on it
  def giveBack: F[Unit] =
    state.get.flatMap(s => Chunk.from(s.taken).filterA(_.claim.free)).flatMap { free =>
      state.update(s => s.copy(again = s.again ++ free.iterator, taken = Queue.empty))
    }

  // takes the first batch queued, waiting for one, as the connection fails it
  def takeOne: F[Batch[F]] = whenQueued(s => s.copy(queued = s.queued.tail, size = s.size - 1, room = Nil) -> s.queued.head)(identity)

  // takes the batches to send again, as the connection fails them
  def dropAgain: F[Chunk[Batch[F]]] = state.modify(s => s.copy(again = Queue.empty) -> s.again).map(Chunk.from(_))

  // takes the batches to send again and those queued, as the connection fails them
  def dropAll: F[Chunk[Batch[F]]] =
    F.uncancelable(_ =>
      state
        .modify(s => s.copy(queued = Queue.empty, size = 0, again = Queue.empty, room = Nil) -> ((s.again ++ s.queued) -> s.room))
        .flatMap { case (dropped, room) => room.traverse_(_.complete(())).as(Chunk.from(dropped)) }
    )

  // waits for something to send: a batch to send again, or one queued
  def anything: F[Unit] =
    Deferred[F, Unit].flatMap { offered =>
      state
        .modify(s => if (s.again.nonEmpty || s.size > 0) s -> F.unit else s.copy(taker = Some(offered)) -> (offered.get >> anything))
        .flatten
    }

  // what taking leaves, once there's a batch queued, waiting for one, and what's made of what it takes: the offerers waiting for room are
  // told there's some. Only the wait can be cancelled: what's taken is given to the taker, as a batch taken and then dropped would never be
  // answered, nor seen by the timer
  private def whenQueued[A, B](taking: State[F] => (State[F], A))(made: A => B): F[B] =
    F.uncancelable { poll =>
      Deferred[F, Unit].flatMap { offered =>
        state.modify { s =>
          if (s.size == 0) s.copy(taker = Some(offered)) -> poll(offered.get >> whenQueued(taking)(made))
          else {
            val (left, taken) = taking(s)
            left -> s.room.traverse_(_.complete(())).map(_ => made(taken))
          }
        }.flatten
      }
    }

  // by the timer, as it starts to look for what's overdue: every batch not sent yet, and, until it's armed again, what wakes it
  def look(wake: Deferred[F, Unit]): F[State[F]] =
    state.modify(s => s.copy(armed = Waiting.Looking, noted = Long.MaxValue, wake = wake) -> s)

  // by the timer, once it has looked: it sleeps until the earliest deadline it found, or one noted meanwhile, whichever is sooner
  def arm(earliest: Long): F[Long] = state.modify { s =>
    val at = earliest min s.noted
    s.copy(armed = at) -> at
  }
}

private[fs2] object Waiting {
  // the batches queued and how many there are, those taken and those to send again; the taker waiting for a batch, if any, and the offerers
  // waiting for room; the deadline the timer sleeps until, in nanoseconds of the monotonic clock, the earliest one that came while it looked,
  // and what wakes it
  final case class State[F[_]](
      queued: Queue[Batch[F]],
      size: Int,
      taken: Queue[Batch[F]],
      again: Queue[Batch[F]],
      taker: Option[Deferred[F, Unit]],
      room: List[Deferred[F, Unit]],
      armed: Long,
      noted: Long,
      wake: Deferred[F, Unit]
  ) {
    def all: Iterator[Batch[F]] = queued.iterator ++ taken.iterator ++ again.iterator
  }

  // what armed is while the timer looks
  final val Looking = Long.MinValue

  def apply[F[_]](capacity: Int)(implicit F: Concurrent[F]): F[Waiting[F]] =
    Deferred[F, Unit]
      .flatMap(wake => Ref.of[F, State[F]](State(Queue.empty, 0, Queue.empty, Queue.empty, None, Nil, Long.MaxValue, Long.MaxValue, wake)))
      .map(new Waiting(_, capacity))
}
