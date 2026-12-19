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
import cats.effect.kernel.{Concurrent, Temporal}
import cats.effect.syntax.all.*
import cats.syntax.all.*

import scala.annotation.tailrec
import scala.collection.mutable
import scala.concurrent.TimeoutException
import scala.concurrent.duration.FiniteDuration

package fs2 {
  // a send's requests are queued in one go, so they reach the server together, and then their replies are awaited
  sealed abstract class RedisHandler[F[_], In <: Tuple](implicit F: Temporal[F]) extends Handler[F, Env[F], In] {

    // how many commands a send has
    private[fs2] def size(in: In): Int

    // the send's requests, each answered into answers
    private[fs2] def requests(in: In, answers: Answers[F]): Vector[Request[F]]

    // what the send gives, from the replies
    private[fs2] def results(in: In, replies: Int => Maybe[Any]): LOut

    override final def apply(env: Env[F], in: In): F[LOut] = {
      val commands = size(in)
      if (commands == 0) F.pure(results(in, _ => null))
      else {
        val (offer, timeout) = env
        (Answers[F](commands), Claim[F], F.monotonic).flatMapN { (answers, claim, now) =>
          val requests = this.requests(in, answers)
          // blocking commands get their wait on the server on top of the timeout
          val duration = RedisClient.impl.upToNever(timeout, protocol.Blocking.waitOf(requests.map(_.protocol)))
          val due      = RedisClient.impl.dueBy(now, duration)
          // what gives up and times out the send is built only when it's needed, as most sends are answered in time
          def giveUp   = claim.giveUp.void
          def timedOut = answers.unanswered.map(unanswered => RequestTimedOut(requests(unanswered.getOrElse(0)).protocol))

          offer match {
            // the connections keep the timeout: once it's up, the send is given up, so a batch still queued is never sent, and the
            // requests still waiting are answered, so the caller stops waiting, and hears of it from the first of them
            case _: TimedOffer[F @unchecked] =>
              // what expires the send is built only once the time is up, as most sends are answered in time
              val expire = F.unit.flatMap(_ => giveUp >> answers.expire(n => Left(RequestTimedOut(requests(n).protocol))))
              (offer(Batch(requests, claim, duration, due, expire)) >> answers.all).onCancel(giveUp).flatMap { replies =>
                RedisHandler.timedOut(replies, commands).fold(F.pure(results(in, replies)))(F.raiseError[LOut])
              }
            // waiting for room in the queue counts towards the timeout: a send that times out before it's queued is never sent
            case _ =>
              RedisClient.impl
                .within(
                  offer(Batch(requests, claim, duration, due)) >> F.map(answers.all)(results(in, _)),
                  duration,
                  F.raiseError[LOut](new TimeoutException)
                )
                .onCancel(giveUp)
                .recoverWith { case _: TimeoutException => giveUp >> timedOut.flatMap(F.raiseError[LOut]) }
          }
        }
      }
    }
  }

  object RedisHandler {
    type Aux[F[_], In <: Tuple, LOut0 <: Tuple] = RedisHandler[F, In] { type LOut = LOut0 }

    // the first of the replies that says the send timed out, if any
    @tailrec private[fs2] def timedOut(replies: Int => Maybe[Any], size: Int, n: Int = 0): Option[RequestTimedOut[?]] =
      if (n == size) None
      else
        replies(n) match {
          case Left(timedOut: RequestTimedOut[?]) => Some(timedOut)
          case _                                  => timedOut(replies, size, n + 1)
        }
  }

  // a send of a tuple of commands, its requests and results built an element at a time
  sealed abstract class TupleRedisHandler[F[_], In <: Tuple](implicit F: Temporal[F]) extends RedisHandler[F, In] {

    // how many commands the tuple has
    private[fs2] def count: Int

    // the send's requests from the n-th on, each answered into answers
    private[fs2] def requestsOf(in: In, answers: Answers[F], n: Int, into: mutable.Builder[Request[F], Vector[Request[F]]]): Unit

    // what the send gives, from the n-th reply on
    private[fs2] def resultsFrom(replies: Int => Maybe[Any], n: Int): LOut

    override private[fs2] final def size(in: In): Int                                         = count
    override private[fs2] final def requests(in: In, answers: Answers[F]): Vector[Request[F]] = {
      val into = Vector.newBuilder[Request[F]]
      requestsOf(in, answers, 0, into)
      into.result()
    }
    override private[fs2] final def results(in: In, replies: Int => Maybe[Any]): LOut = resultsFrom(replies, 0)
  }

  object TupleRedisHandler {
    type Aux[F[_], In <: Tuple, LOut0 <: Tuple] = TupleRedisHandler[F, In] { type LOut = LOut0 }
  }

  // what a client offers its sends' batches to: the connections they go to keep their time
  private[fs2] final class TimedOffer[F[_]](offer: Batch[F] => F[Unit]) extends (Batch[F] => F[Unit]) {
    override def apply(batch: Batch[F]): F[Unit] = offer(batch)
  }

  /** A client's primaries and a client of one node, as `NodesClientOps` gives them, for a client whose protocol isn't known from its type
    */
  final class NodesAnyClientOps[F[_]](private val client: Client[F, Env[F]]) extends AnyVal {
    def primaries(implicit F: cats.ApplicativeThrow[F]): F[List[RedisAddress]] = NodesClientOps.primaries(client)

    def node(address: RedisAddress)(implicit F: Concurrent[F]): RedisClient[F] = NodesClientOps.node[F, client.Speaks](client, address)
  }

  // below NodesClientOps, which keeps what a client speaks when its type says it
  trait LowerPriorityClientOps {
    implicit final def nodesAnyClientOps[F[_]](client: Client[F, Env[F]]): NodesAnyClientOps[F] = new NodesAnyClientOps(client)
  }
}

package fs2 {

  /** What a client that speaks RESP3 can do besides sending commands, shared or dedicated */
  final class RESP3ClientOps[F[_]](private val client: Client[F, Env[F]] { type Speaks = RESPVersion.RESP3 }) extends AnyVal {

    /** The notices of tracking turned on with `client.tracking(servertypes.trackingOptions.here)`, from when the stream starts: the keys
      * that changed, or `Everything` after a command like FLUSHALL, after the client connected again, as notices are lost while it does,
      * and when the stream falls behind, as the notices it didn't keep up with are dropped. A notice that can't be read comes as a `Left`:
      * treat it as `Everything`. Once the client is released, the stream gets `Everything` and fails with [[ClientTerminated]]
      */
    def invalidations: _root_.fs2.Stream[F, Either[protocol.Feed.Unreadable, protocol.Feed.Invalidation]] =
      client match {
        case pushes: RedisClient.impl.Pushes[F @unchecked] => pushes.invalidationsHere
        case _                                             => _root_.fs2.Stream.empty
      }
  }

  /** What any client can do with tracking that sends its notices to another connection, shared or dedicated, whatever it speaks */
  final class TrackingClientOps[F[_]](private val client: Client[F, Env[F]]) extends AnyVal {

    /** A [[TrackingRefused]] each time the client connects again while tracking sent its notices to another connection, as a subscriber's,
      * with `client.tracking(servertypes.trackingOptions.redirect(id))`, from when the stream starts: tracking isn't turned on again, as
      * that id may be another connection's by then, so what's read isn't tracked. Empty your cache, and send `client.tracking` again with
      * the id of a subscriber that's still open. If your code reads the stream slowly, up to 16 stops wait for it and any more are dropped.
      * Each one says the same thing, so you still find out tracking stopped. Reconnecting never waits for your stream. Once the client is
      * released, the stream fails with [[ClientTerminated]]
      */
    def trackingStops: _root_.fs2.Stream[F, TrackingRefused] =
      client match {
        case pushes: RedisClient.impl.Pushes[F @unchecked] => pushes.trackingStopsHere
        case _                                             => _root_.fs2.Stream.empty
      }
  }

  /** What a client can do besides sending commands, for a cluster's nodes */
  final class NodesClientOps[F[_], V <: RESPVersion](private val client: Client[F, Env[F]] { type Speaks = V }) extends AnyVal {

    /** The primaries serving the cluster's slots, in the order of their slots, or for a server on its own, the one the client is connected
      * to. The first call finds out which, as the first command does
      */
    def primaries(implicit F: cats.ApplicativeThrow[F]): F[List[RedisAddress]] = NodesClientOps.primaries(client)

    /** A client of the node at `address` alone, as one of the cluster's primaries, or a replica: what's sent to it goes to that node, as it
      * is, without being routed or sent on where the cluster says, as for a command meant for every node. It's connected to the node when
      * first used, with the same credentials, database and TLS, and released with this client. Of a dedicated client, it sends one command
      * at a time with it
      */
    def node(address: RedisAddress)(implicit F: Concurrent[F]): RedisClient[F] { type Speaks = V } =
      NodesClientOps.node[F, V](client, address)
  }

  object NodesClientOps {
    private[fs2] def primaries[F[_]](client: Client[F, Env[F]])(implicit F: cats.ApplicativeThrow[F]): F[List[RedisAddress]] =
      client match {
        case routed: RedisClient.impl.Routed[F @unchecked] => routed.nodes.primaries
        case _ => F.raiseError(new UnsupportedOperationException("a client not opened by RedisClient has no primaries"))
      }

    // a client not opened by RedisClient, as one written for a test, is its own only node
    private[fs2] def node[F[_]: Concurrent, V <: RESPVersion](
        client: Client[F, Env[F]] { type Speaks = V },
        address: RedisAddress
    ): RedisClient[F] { type Speaks = V } =
      client match {
        case routed: RedisClient.impl.Routed[F @unchecked] =>
          RedisClient.impl.client[F, V](
            routed.released,
            routed.nodes,
            routed.nodes.node(address),
            routed.turns,
            Stream.empty,
            Stream.empty
          )
        case _ => client
      }
  }

  /** The client's types and what lets a send find how to handle its commands, as `import laserdisc.fs2.*` gives them, and as a version's
    * import, like `import laserdisc.redis_8_10.*`, gives them on Scala 2
    */
  trait ClientInstances extends LowerPriorityClientOps {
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

    implicit final def resp3ClientOps[F[_]](client: Client[F, Env[F]] { type Speaks = RESPVersion.RESP3 }): RESP3ClientOps[F] =
      new RESP3ClientOps(client)

    implicit final def trackingClientOps[F[_]](client: Client[F, Env[F]]): TrackingClientOps[F] = new TrackingClientOps(client)

    implicit final def nodesClientOps[F[_], V <: RESPVersion](client: Client[F, Env[F]] { type Speaks = V }): NodesClientOps[F, V] =
      new NodesClientOps(client)

    implicit final def emptyRedisHandler[F[_]](implicit F: Temporal[F]): TupleRedisHandler.Aux[F, EmptyTuple, EmptyTuple] =
      new TupleRedisHandler[F, EmptyTuple] {
        override final type LOut = EmptyTuple
        override private[fs2] final val count: Int = 0
        override private[fs2] final def requestsOf(
            in: EmptyTuple,
            answers: Answers[F],
            n: Int,
            into: mutable.Builder[Request[F], Vector[Request[F]]]
        ): Unit =
          ()
        override private[fs2] final def resultsFrom(replies: Int => Maybe[Any], n: Int): EmptyTuple = EmptyTuple
      }

    // any command, typed as a Protocol or as what built it, such as a Protocol.Single, as in a tuple written with *:
    implicit final def consRedisHandler[F[_], P, A, T <: Tuple, LT <: Tuple](
        implicit F: Temporal[F],
        isProtocol: P <:< Protocol[A],
        T: TupleRedisHandler.Aux[F, T, LT]
    ): TupleRedisHandler.Aux[F, P *: T, Maybe[A] *: LT] =
      new TupleRedisHandler[F, P *: T] {
        override final type LOut = Maybe[A] *: LT
        override private[fs2] final val count: Int = T.count + 1
        override private[fs2] final def requestsOf(
            in: P *: T,
            answers: Answers[F],
            n: Int,
            into: mutable.Builder[Request[F], Vector[Request[F]]]
        ): Unit =
          in match {
            case protocol *: rest =>
              into += Request(isProtocol(protocol), (reply: Maybe[A]) => answers.answer(n, reply))
              T.requestsOf(rest, answers, n + 1, into)
          }
        override private[fs2] final def resultsFrom(replies: Int => Maybe[Any], n: Int): LOut =
          replies(n).asInstanceOf[Maybe[A]] *: T.resultsFrom(replies, n + 1)
      }

    // a send of Protocols, its commands known only once it's sent
    implicit final def protocolsRedisHandler[F[_], N, A](
        implicit F: Temporal[F]
    ): RedisHandler.Aux[F, Protocols[N, A] *: EmptyTuple, A *: EmptyTuple] =
      new RedisHandler[F, Protocols[N, A] *: EmptyTuple] {
        override final type LOut = A *: EmptyTuple
        override private[fs2] final def size(in: Protocols[N, A] *: EmptyTuple): Int = in.head.protocols.length
        override private[fs2] final def requests(in: Protocols[N, A] *: EmptyTuple, answers: Answers[F]): Vector[Request[F]] = {
          val protocols = in.head.protocols
          val into      = Vector.newBuilder[Request[F]]
          into.sizeHint(protocols.length)
          var n = 0
          while (n < protocols.length) {
            val answered = n
            into += Request(protocols(n), (reply: Maybe[Any]) => answers.answer(answered, reply))
            n += 1
          }
          into.result()
        }
        override private[fs2] final def results(in: Protocols[N, A] *: EmptyTuple, replies: Int => Maybe[Any]): LOut =
          in.head.results(replies) *: EmptyTuple
      }

    /** Protocols combine as an `Applicative`, so that cats builds them, as in `keys.traverse(key => Protocols(get[String](key)))` */
    implicit final def applicativeForProtocols[N]: cats.Applicative[Protocols[N, _]] =
      new cats.Applicative[Protocols[N, _]] {
        override final def pure[A](a: A): Protocols[N, A]                                                           = Protocols.pure(a)
        override final def ap[A, B](ff: Protocols[N, A => B])(fa: Protocols[N, A]): Protocols[N, B]                 = ff.map2(fa)(_(_))
        override final def map[A, B](fa: Protocols[N, A])(f: A => B): Protocols[N, B]                               = fa.map(f)
        override final def map2[A, B, C](fa: Protocols[N, A], fb: Protocols[N, B])(f: (A, B) => C): Protocols[N, C] = fa.map2(fb)(f)
        override final def product[A, B](fa: Protocols[N, A], fb: Protocols[N, B]): Protocols[N, (A, B)]            = fa.zip(fb)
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
}

package object fs2 extends fs2.ClientInstances
