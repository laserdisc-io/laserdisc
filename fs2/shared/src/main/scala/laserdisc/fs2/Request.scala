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

import cats.Functor
import cats.effect.kernel.Ref

import scala.concurrent.duration.FiniteDuration

sealed trait Request[F[_]] {
  type A
  def protocol: Protocol[A]
  def callback: Maybe[A] => F[Unit]

  // the command's name, upper-cased, when it's one the client looks out for, found once for the request: none for any other command, and
  // for a transaction
  private[fs2] def special: Option[String]
}

object Request {
  sealed abstract case class Req[F[_], A0](protocol: Protocol[A0], callback: Maybe[A0] => F[Unit])(
      override private[fs2] final val special: Option[String]
  ) extends Request[F] {
    override type A = A0
  }

  private[fs2] def apply[F[_], A](protocol: Protocol[A], callback: Maybe[A] => F[Unit]): Request[F] =
    new Req[F, A](protocol, callback)(special(protocol)) {}

  // the same request, answered with callback instead
  private[fs2] def answering[F[_]](request: Request[F])(callback: Maybe[request.A] => F[Unit]): Request[F] =
    new Req[F, request.A](request.protocol, callback)(request.special) {}

  // the commands that start a feed of messages, which a RedisSubscriber sends, and those that end one
  private[fs2] final val FeedCommands: Set[String] =
    Set("SUBSCRIBE", "PSUBSCRIBE", "SSUBSCRIBE", "UNSUBSCRIBE", "PUNSUBSCRIBE", "SUNSUBSCRIBE", "MONITOR")

  // those that begin or end a transaction typed as plain commands, or watch keys for one
  private[fs2] final val TransactionCommands: Set[String] = Set("MULTI", "EXEC", "DISCARD", "WATCH", "UNWATCH", "RESET")

  // those that can set what a new connection is set to again
  private[fs2] final val KeptCommands: Set[String] = Set("CLIENT", "READONLY", "READWRITE", "HELLO")

  private final val Special: Set[String] = FeedCommands ++ TransactionCommands ++ KeptCommands

  private def special(protocol: Protocol[?]): Option[String] = protocol match {
    case single: Protocol.Single[?] => Special.find(_.equalsIgnoreCase(single.command))
    case _                          => None
  }
}

// the requests of one send, which go to the server together and in order. Whoever takes the claim first has them: the connection, which
// sends them, or the caller, who stops waiting for the replies. due is when the send's time is up, on the monotonic clock: nothing on the
// way to the connection's queue waits past it
sealed abstract case class Batch[F[_]](requests: Vector[Request[F]], claim: Claim[F], timeout: FiniteDuration, due: FiniteDuration)

object Batch {
  private[fs2] def apply[F[_]](requests: Vector[Request[F]], claim: Claim[F], timeout: FiniteDuration, due: FiniteDuration): Batch[F] =
    new Batch[F](requests, claim, timeout, due) {}
}

// a send's claim, or the claim of one part of a send split among a cluster's nodes, each part going to its node's connection: they share
// whether the caller gave up, so that giving up keeps back every part not taken yet. A part taken is sent, even if the caller then gives up
private[fs2] final class Claim[F[_]] private (shared: Ref[F, Claim.State], part: Int) {

  // by a connection: true when it has the part to send, false when the caller gave up first, or another connection took it
  def take: F[Boolean] = shared.modify { state =>
    if (state.givenUp || state.taken(part)) state -> false else state.copy(taken = state.taken + part) -> true
  }

  // whether neither has the part yet
  def free(implicit F: Functor[F]): F[Boolean] = F.map(shared.get)(state => !state.givenUp && !state.taken(part))

  // by the caller: true when the part wasn't taken, so it won't be sent
  def giveUp: F[Boolean] = shared.modify(state => state.copy(givenUp = true) -> !state.taken(part))

  // the claim of another part of the same send
  def another: F[Claim[F]] = shared.modify(state => state.copy(parts = state.parts + 1) -> new Claim(shared, state.parts))
}

private[fs2] object Claim {
  final case class State(givenUp: Boolean, taken: Set[Int], parts: Int)

  def apply[F[_]](implicit F: Ref.Make[F], M: Functor[F]): F[Claim[F]] =
    M.map(Ref.of[F, State](State(givenUp = false, Set.empty, 1)))(new Claim(_, 0))
}

// a request sent to the server: its reply is due by due, and it's answered once all the expected replies have arrived. setup says it's
// one of what the connection is set up with
private[fs2] final case class InFlight[F[_]](
    request: Request[F],
    due: FiniteDuration,
    expected: Int,
    replies: Vector[RESP],
    setup: Boolean = false
)
