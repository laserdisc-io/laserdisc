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

import _root_.fs2.Stream
import cats.effect.kernel.{Deferred, Temporal}
import cats.effect.syntax.all.*
import cats.syntax.all.*

import scala.concurrent.TimeoutException
import scala.concurrent.duration.FiniteDuration

package fs2 {
  // a send's requests are queued in one go, so they reach the server together, and then their replies are awaited
  sealed abstract class RedisHandler[F[_], In <: Tuple](implicit F: Temporal[F]) extends Handler[F, Env[F], In] {
    def prepare(in: In): F[Prepared[F, LOut]]

    override final def apply(env: Env[F], in: In): F[LOut] = {
      val (offer, timeout) = env
      prepare(in).flatMap {
        case (requests, replies) if requests.isEmpty => replies
        case (requests, replies)                     =>
          // blocking commands get their wait on the server on top of the timeout
          val duration = RedisClient.impl.upToNever(timeout, protocol.Blocking.waitOf(requests.map(_._1.protocol)))
          Deferred[F, Unit].flatMap { claim =>
            val giveUp = claim.complete(()).void

            // waiting for room in the queue counts towards the timeout: a send that times out before it's queued is never sent
            RedisClient.impl
              .within(offer(Batch(requests.map(_._1), claim, duration)) >> replies, duration, F.raiseError[LOut](new TimeoutException))
              .onCancel(giveUp)
              .recoverWith { case _: TimeoutException =>
                giveUp >> requests.findM(_._2.map(!_)).flatMap { unanswered =>
                  F.raiseError(RequestTimedOut(unanswered.getOrElse(requests.head)._1.protocol))
                }
              }
          }
      }
    }
  }

  object RedisHandler {
    type Aux[F[_], In <: Tuple, LOut0 <: Tuple] = RedisHandler[F, In] { type LOut = LOut0 }
  }
}

package object fs2 {
  // how a send's batch is queued, and how long the send may take
  final type Env[F[_]] = (Batch[F] => F[Unit], FiniteDuration)

  /** A client, opened with `RedisClient[F].to`, `toNodes` or `dedicated`: `send` sends commands and gives each one's result. Whether it
    * speaks RESP2 or RESP3 isn't known from this type, so it sends every command but those that need RESP3
    */
  final type RedisClient[F[_]] = Client[F, Env[F]]

  /** A client that speaks RESP2, from `RedisClient.resp2[F]` or `RedisClient[F]` */
  final type RedisClient2[F[_]] = RedisClient[F] { type Speaks = RESPVersion.RESP2 }

  /** A client that speaks RESP3, from `RedisClient.resp3[F]`: it sends every command, those that need RESP3 included */
  final type RedisClient3[F[_]] = RedisClient[F] { type Speaks = RESPVersion.RESP3 }

  /** What a client that speaks RESP3 can do besides sending commands, shared or dedicated */
  implicit final class RESP3ClientOps[F[_]](private val client: Client[F, Env[F]] { type Speaks = RESPVersion.RESP3 }) extends AnyVal {

    /** The notices of tracking turned on with `client.tracking(servertypes.trackingOptions.here)`, from when the stream starts: the keys
      * that changed, or `Everything` after a command like FLUSHALL, after the client connected again, as notices are lost while it does,
      * and when the stream falls behind, as the notices it didn't keep up with are dropped. A notice that can't be read comes as a `Left`:
      * treat it as `Everything`
      */
    def invalidations: _root_.fs2.Stream[F, Either[protocol.Feed.Unreadable, protocol.Feed.Invalidation]] =
      client match {
        case pushes: RedisClient.impl.Pushes[F @unchecked] => pushes.invalidationsHere
        case _                                             => _root_.fs2.Stream.empty
      }
  }

  // the requests of a send, each with a check for whether its reply arrived, and the action that waits for all the replies
  private[fs2] final type Prepared[F[_], Out] = (Vector[(Request[F], F[Boolean])], F[Out])

  implicit final def emptyRedisHandler[F[_]](implicit F: Temporal[F]): RedisHandler.Aux[F, EmptyTuple, EmptyTuple] =
    new RedisHandler[F, EmptyTuple] {
      override final type LOut = EmptyTuple
      override final def prepare(in: EmptyTuple): F[Prepared[F, EmptyTuple]] = F.pure(Vector.empty -> F.pure(EmptyTuple))
    }

  implicit final def consRedisHandler[F[_], A, T <: Tuple, LT <: Tuple](
      implicit F: Temporal[F],
      T: RedisHandler.Aux[F, T, LT]
  ): RedisHandler.Aux[F, Protocol[A] *: T, Maybe[A] *: LT] =
    new RedisHandler[F, Protocol[A] *: T] {
      override final type LOut = Maybe[A] *: LT
      override final def prepare(in: Protocol[A] *: T): F[Prepared[F, LOut]] =
        in match {
          case protocol *: rest =>
            F.map2(Deferred[F, Maybe[A]], T.prepare(rest)) { case (promise, (requests, replies)) =>
              val request = Request(protocol, (reply: Maybe[A]) => promise.complete(reply).void)
              ((request -> promise.tryGet.map(_.isDefined)) +: requests) -> F.map2(promise.get, replies)(_ *: _)
            }
        }
    }

  implicit final def functorForCats[F[_]](implicit F: cats.Functor[F]): Functor[F] =
    new Functor[F] {
      override final def map[A, B](fa: F[A])(f: A => B): F[B] = F.map(fa)(f)
    }

  // a failed step fails the stream with its error
  implicit final def unfoldForFs2[F[_]](implicit F: cats.MonadThrow[F]): Unfold[F, Stream[F, _]] =
    new Unfold[F, Stream[F, _]] {
      override final def unfold[St, A](start: St)(next: St => F[Maybe[(Seq[A], Option[St])]]): Stream[F, A] =
        Stream.unfoldChunkLoopEval(start)(next(_).rethrow.map { case (as, more) => _root_.fs2.Chunk.from(as) -> more })
    }
}
