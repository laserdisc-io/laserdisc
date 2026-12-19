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

import cats.{Apply, Functor}
import cats.effect.kernel.{Concurrent, Deferred, Ref}

import scala.concurrent.duration.FiniteDuration

sealed trait Request[F[_]] {
  type A
  def protocol: Protocol[A]
  def callback: Maybe[A] => F[Unit]

  // the command's name, upper-cased, when it's one the client looks out for, found once for the request: none for any other command, and
  // for a transaction. CLIENT CACHING is named with its subcommand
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

  // CLIENT CACHING sent alone, which isn't sent, as it would apply to whatever goes next on the connection
  private[fs2] final val Caching: String = "CLIENT CACHING"

  // one of those sent cached, which isn't sent, as the client wouldn't look out for it, and caching only applies to reads: named as
  // "CACHED", then the command's name
  private[fs2] final val CachedPrefix: String = "CACHED "

  private final val Special: Set[String] = FeedCommands ++ TransactionCommands ++ KeptCommands

  private def special(protocol: Protocol[?]): Option[String] = protocol match {
    case single: Protocol.Single[?] =>
      Special.find(_.equalsIgnoreCase(single.command)).map { name =>
        if (name == "CLIENT" && single.parameters.headOption.exists(_.value.equalsIgnoreCase("CACHING"))) Caching else name
      }
    case cached: Protocol.Cached[?] => special(cached.command).map(CachedPrefix + _)
    case _                          => None
  }

  // the command of one sent cached that the client looks out for, if it's one
  private[fs2] def cachedSpecial[F[_]](request: Request[F]): Option[String] =
    request.special.filter(_.startsWith(CachedPrefix)).map(_.drop(CachedPrefix.length))
}

// the requests of one send, which go to the server together and in order. Whoever takes the claim first has them: the connection, which
// sends them, or the caller, who stops waiting for the replies. due is when the send's time is up, on the monotonic clock: nothing on the
// way to the connection's queue waits past it, and then the connection runs expire, which gives the send up and answers its caller
sealed abstract case class Batch[F[_]](
    requests: Vector[Request[F]],
    claim: Claim[F],
    timeout: FiniteDuration,
    due: FiniteDuration,
    expire: F[Unit]
)

object Batch {
  private[fs2] def apply[F[_]](
      requests: Vector[Request[F]],
      claim: Claim[F],
      timeout: FiniteDuration,
      due: FiniteDuration,
      expire: F[Unit]
  ): Batch[F] =
    new Batch[F](requests, claim, timeout, due, expire) {}

  // one whose caller keeps its own time, and only needs it given up
  private[fs2] def apply[F[_]: Functor](
      requests: Vector[Request[F]],
      claim: Claim[F],
      timeout: FiniteDuration,
      due: FiniteDuration
  ): Batch[F] =
    apply(requests, claim, timeout, due, Functor[F].void(claim.giveUp))
}

// a send's claim, or the claim of one part of a send split among a cluster's nodes, each part going to its node's connection: they share
// whether the caller gave up, so that giving up keeps back every part not taken yet. A part taken is sent, even if the caller then gives up.
// They also share the turn of the send's request redirected last, which the next one redirected waits for
private[fs2] final class Claim[F[_]] private (
    shared: Ref[F, Claim.State],
    part: Int,
    redirected: Ref[F, Option[Deferred[F, Unit]]]
) {

  // by a connection: true when it has the part to send, false when the caller gave up first, or another connection took it
  def take: F[Boolean] = shared.modify { state =>
    if (state.givenUp || state.taken(part)) state -> false else state.copy(taken = state.taken + part) -> true
  }

  // whether neither has the part yet
  def free(implicit F: Functor[F]): F[Boolean] = F.map(shared.get)(state => !state.givenUp && !state.taken(part))

  // whether no connection has taken the part, so it wasn't sent
  def untaken(implicit F: Functor[F]): F[Boolean] = F.map(shared.get)(state => !state.taken(part))

  // whether the caller gave up before a connection took the part, which is then never sent
  def dropped(implicit F: Functor[F]): F[Boolean] = F.map(shared.get)(state => state.givenUp && !state.taken(part))

  // by the caller: true when the part wasn't taken, so it won't be sent
  def giveUp: F[Boolean] = shared.modify(state => state.copy(givenUp = true) -> !state.taken(part))

  // whether the caller gave up, as a connection asks before each step of a part it sends in more than one, as after a MULTI's OK
  def givenUp(implicit F: Functor[F]): F[Boolean] = F.map(shared.get)(_.givenUp)

  // the claim of another part of the same send
  def another: F[Claim[F]] = shared.modify(state => state.copy(parts = state.parts + 1) -> new Claim(shared, state.parts, redirected))

  // by a request of the send that's redirected, with what it completes once it's on its way: the turn of the send's request redirected
  // before it, if any, which it waits for
  def redirectedAfter(mine: Deferred[F, Unit]): F[Option[Deferred[F, Unit]]] = redirected.getAndSet(Some(mine))
}

private[fs2] object Claim {
  final case class State(givenUp: Boolean, taken: Set[Int], parts: Int)

  def apply[F[_]](implicit F: Ref.Make[F], M: Apply[F]): F[Claim[F]] =
    M.map2(Ref.of[F, State](State(givenUp = false, Set.empty, 1)), Ref.of[F, Option[Deferred[F, Unit]]](None))(new Claim(_, 0, _))
}

// a request sent to the server: its reply is due by due, and it's answered once all the expected replies have arrived. setup says it's
// one of what the connection is set up with, and of is the batch it's sent for, if any, whose time can run out while it's in flight
private[fs2] final case class InFlight[F[_]](
    request: Request[F],
    due: FiniteDuration,
    expected: Int,
    replies: Vector[RESP],
    setup: Boolean = false,
    of: Option[Batch[F]] = None
)

// the replies of a send's requests, the n-th request's in the n-th place: a request keeps the first reply it's given, and the send has them
// all once the last is in
private[fs2] sealed abstract class Answers[F[_]] {

  // gives the n-th request its reply, unless it has one already
  def answer(n: Int, reply: Maybe[Any]): F[Unit]

  // the first request without a reply, if any
  def unanswered: F[Option[Int]]

  // gives each request without a reply the one given for it
  def expire(reply: Int => Maybe[Any]): F[Unit]

  // waits for every request's reply
  def all: F[Int => Maybe[Any]]
}

private[fs2] object Answers {
  final case class State(left: Int, replies: Vector[Maybe[Any]])

  def apply[F[_]](size: Int)(implicit F: Concurrent[F]): F[Answers[F]] =
    if (size == 1) F.map(F.deferred[Maybe[Any]])(new One(_))
    else F.map2(F.ref(State(size, Vector.fill[Maybe[Any]](size)(null))), F.deferred[Vector[Maybe[Any]]])(new Many(_, _))

  // a send of one request needs only its reply
  private final class One[F[_]](done: Deferred[F, Maybe[Any]])(implicit F: Concurrent[F]) extends Answers[F] {
    override def answer(n: Int, reply: Maybe[Any]): F[Unit] = F.void(done.complete(reply))
    override def unanswered: F[Option[Int]]                 = F.map(done.tryGet)(reply => if (reply.isEmpty) Some(0) else None)
    override def expire(reply: Int => Maybe[Any]): F[Unit]  = F.void(done.complete(reply(0)))
    override def all: F[Int => Maybe[Any]]                  = F.map(done.get)(reply => (_: Int) => reply)
  }

  private final class Many[F[_]](state: Ref[F, State], done: Deferred[F, Vector[Maybe[Any]]])(implicit F: Concurrent[F])
      extends Answers[F] {
    override def answer(n: Int, reply: Maybe[Any]): F[Unit] =
      F.flatten(state.modify { s =>
        if (s.replies(n) ne null) s -> F.unit
        else {
          val replies = s.replies.updated(n, reply)
          val left    = s.left - 1
          State(left, replies) -> (if (left == 0) F.void(done.complete(replies)) else F.unit)
        }
      })

    override def unanswered: F[Option[Int]] = F.map(state.get)(s => Some(s.replies.indexWhere(_ eq null)).filter(_ >= 0))

    override def expire(reply: Int => Maybe[Any]): F[Unit] =
      F.flatten(state.modify { s =>
        if (s.left == 0) s -> F.unit
        else {
          val replies = s.replies.zipWithIndex.map { case (kept, n) => if (kept eq null) reply(n) else kept }
          State(0, replies) -> F.void(done.complete(replies))
        }
      })

    override def all: F[Int => Maybe[Any]] = F.widen(done.get)
  }
}
