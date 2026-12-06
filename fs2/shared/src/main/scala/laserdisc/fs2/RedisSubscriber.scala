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

import _root_.fs2.{Chunk, Pull, Stream}
import _root_.fs2.io.net.{Network, Socket}
import cats.effect.std.{Mutex, Queue as CatsQueue}
import cats.effect.syntax.all.*
import cats.effect.{Async, Deferred, Ref, Resource}
import cats.syntax.all.*
import laserdisc.protocol.{Err, Feed, RESP}
import laserdisc.protocol.Feed.Unreadable
import log.effect.fs2.LogSelector

import scala.concurrent.duration.*

/** Opens a connection of its own for a [[protocol.Feed]], like `subscribe` or `monitor` of a version's import. Once the resource is open
  * the server has confirmed it, so what's published from then on arrives. Closing it closes the connection, and with it the subscription.
  * Each message comes as a `Right`, or as a `Left` of [[protocol.Feed.Unreadable]] when it can't be read as asked, and the stream goes on.
  * The stream fails if the connection drops: messages published in the meantime are lost, so whether to open another one is up to you. It
  * also fails if the server says nothing for 30 seconds after being pinged, except for `monitor`, whose connection isn't pinged, and if the
  * server replies with an error
  */
object RedisSubscriber {

  /** Where opening a subscription starts, as in `RedisSubscriber[IO].to("localhost", 6379, subscribe[String](channels))` */
  @inline final def apply[F[_]: Async: Network: LogSelector]: RedisSubscriberConnector[F] = new RedisSubscriberConnector[F](30.seconds)

  private final val receiveBufferSizeBytes = 8 * 1024 * 1024
  private final val confirmationTimeout    = 30.seconds
  private final val queueSize              = 1024

  /** What `RedisSubscriber[F]` gives, to open a subscription with `to` or `identified` */
  // keepAlive: how often a subscribed connection is pinged, and how long the server has to say something before it's taken for gone;
  // resubscribe: whether a shard channel's subscription that a cluster ended, moving its slot, is opened again on the slot's new node
  final class RedisSubscriberConnector[F[_]: Async: Network: LogSelector] private[fs2] (
      keepAlive: FiniteDuration,
      tls: Option[Tls[F]] = None,
      resubscribe: Boolean = false
  ) {

    /** Opens each connection with TLS, checking the server's certificate */
    final def withTls(tls: Tls[F]): RedisSubscriberConnector[F] = new RedisSubscriberConnector[F](keepAlive, Some(tls), resubscribe)

    /** When a cluster moves the slot of a shard channel subscribed to, which ends the subscription, subscribes again on the node it moved
      * to, and the stream goes on, giving [[ShardChannelMoved]] as an `Unreadable` in place of the messages that may have been lost.
      * Without it, the stream fails with [[ShardChannelMoved]]
      */
    final def resubscribing: RedisSubscriberConnector[F] = new RedisSubscriberConnector[F](keepAlive, tls, resubscribe = true)

    /** Opens a connection subscribed to `feed`: the resource is open once the server has confirmed the subscription, and closing it ends
      * the subscription
      */
    final def to[A](host: Host, port: Port, feed: Feed[A]): Resource[F, Stream[F, Either[Unreadable, A]]] =
      subscribed(RedisAddress(host, port), Nil, feed).map(_._2)

    /** Logs in first, as a new connection isn't logged in */
    final def to[A](host: Host, port: Port, credentials: Credentials, feed: Feed[A]): Resource[F, Stream[F, Either[Unreadable, A]]] =
      subscribed(RedisAddress(host, port), List(auth(credentials)), feed).map(_._2)

    /** Like `to`, also giving the connection's id, which CLIENT TRACKING's REDIRECT asks for */
    final def identified[A](host: Host, port: Port, feed: Feed[A]): Resource[F, (NonNegLong, Stream[F, Either[Unreadable, A]])] =
      withId(RedisAddress(host, port), Nil, feed)
    final def identified[A](
        host: Host,
        port: Port,
        credentials: Credentials,
        feed: Feed[A]
    ): Resource[F, (NonNegLong, Stream[F, Either[Unreadable, A]])] =
      withId(RedisAddress(host, port), List(auth(credentials)), feed)

    private def secure(address: RedisAddress)(socket: Socket[F]): Resource[F, Socket[F]] =
      tls.fold(Resource.pure[F, Socket[F]](socket))(_.secure(socket, address.host.value))

    private def auth(credentials: Credentials): RESP =
      protocol.Arr(protocol.Bulk("AUTH") :: (credentials.username.toList :+ credentials.password).map(key => protocol.Bulk(key.value)))

    private def withId[A](
        address: RedisAddress,
        before: List[RESP],
        feed: Feed[A]
    ): Resource[F, (NonNegLong, Stream[F, Either[Unreadable, A]])] =
      subscribed(address, before :+ protocol.Arr(protocol.Bulk("CLIENT"), protocol.Bulk("ID")), feed).evalMap { case (answers, stream) =>
        answers.lastOption match {
          case Some(protocol.Num(NonNegLong(id))) => (id -> stream).pure[F]
          case other                              =>
            Async[F].raiseError[(NonNegLong, Stream[F, Either[Unreadable, A]])](
              protocol.RESPDecErr(s"Expected the connection's id but got: $other")
            )
        }
      }

    // with resubscribe, the subscription's connection is swapped for one where a shard channel's slot went when the cluster moves it: the
    // old one is closed, and a run of the stream started after reads the new one. Closing the subscription closes the one it's on
    private def subscribed[A](
        address: RedisAddress,
        before: List[RESP],
        feed: Feed[A]
    ): Resource[F, (Vector[RESP], Stream[F, Either[Unreadable, A]])] =
      if (!resubscribe) following(address, before, feed, None)
      else
        Resource
          .make(Ref.of[F, (F[Unit], Stream[F, Either[Unreadable, A]])](Async[F].unit -> Stream.empty))(_.get.flatMap(_._1))
          .flatMap { current =>
            def moving(channel: String, reply: RESP): Stream[F, Either[Unreadable, A]] =
              Stream.emit(Left(Unreadable(ShardChannelMoved(channel), reply))) ++ Stream.eval(opening).flatMap(_._2)
            def opening: F[(Vector[RESP], Stream[F, Either[Unreadable, A]])] =
              Async[F].uncancelable { poll =>
                poll(following(address, before, feed, Some(moving(_, _))).allocated).flatMap { case (opened, release) =>
                  current.getAndSet(release -> opened._2).flatMap(_._1).as(opened)
                }
              }
            Resource.eval(opening).map { case (answers, _) => answers -> Stream.eval(current.get).flatMap(_._2) }
          }

    // a shard channel's subscription that a cluster node refuses with MOVED, as its slot is another's, is opened on that one. moving is
    // what the stream goes on with when the cluster ends the subscription, moving the slot: without it, the stream fails
    private def following[A](
        address: RedisAddress,
        before: List[RESP],
        feed: Feed[A],
        moving: Option[(String, RESP) => Stream[F, Either[Unreadable, A]]],
        redirections: Int = 0
    ): Resource[F, (Vector[RESP], Stream[F, Either[Unreadable, A]])] =
      open(address, before, feed, moving).attempt.flatMap {
        case Right(opened) => Resource.pure[F, (Vector[RESP], Stream[F, Either[Unreadable, A]])](opened)
        case Left(moved: Err) if redirections < ClusterRouter.MaxRedirections =>
          ClusterRouter.Redirection.of(moved, address.host) match {
            case Some(ClusterRouter.Redirection.Moved(_, to)) => following(to, before, feed, moving, redirections + 1)
            case _ => Resource.raiseError[F, (Vector[RESP], Stream[F, Either[Unreadable, A]]), Throwable](moved)
          }
        case Left(other) => Resource.raiseError[F, (Vector[RESP], Stream[F, Either[Unreadable, A]]), Throwable](other)
      }

    private def open[A](
        address: RedisAddress,
        before: List[RESP],
        feed: Feed[A],
        moving: Option[(String, RESP) => Stream[F, Either[Unreadable, A]]]
    ): Resource[F, (Vector[RESP], Stream[F, Either[Unreadable, A]])] =
      for {
        socketAddress <- Resource.eval(address.toSocketAddress[F])
        socket        <- RedisChannel.connectedSocket(socketAddress, receiveBufferSizeBytes, secure = secure(address))
        replies       <- Resource.eval(CatsQueue.bounded[F, Either[Throwable, Chunk[RESP]]](queueSize))
        unread        <- Resource.eval(Ref.of[F, Chunk[RESP]](Chunk.empty))
        refilling     <- Resource.eval(Mutex[F])
        heard         <- Resource.eval(Ref.of[F, Boolean](true))
        blocked       <- Resource.eval(Ref.of[F, Boolean](false))
        // what one read brings is queued together. A full queue holds up reading, so while it's full the server isn't expected to be heard
        // the socket failing, as when the server resets the connection, ends it as the server closing it does
        _ <- (RedisChannel.impl
          .reads(socket)
          .through(RedisChannel.impl.receiveResp)
          .chunks
          .attempt
          .map(_.leftMap(RedisClient.impl.terminated(address))) ++ Stream.emit(Left(ServerTerminatedConnection(address))))
          .evalMap {
            case Right(read) =>
              val kept = if (feed.keptAlive) read.filter(reply => !Feed.isPong(reply)) else read
              heard.set(true) >> queue(replies, blocked, Right(kept)).unlessA(kept.isEmpty)
            case failed => heard.set(true) >> queue(replies, blocked, failed)
          }
          .compile
          .drain
          .background
        // one reply: the next of the read taken last, or else the first of the next read, waiting for it with wait. Only one run takes a
        // read at a time, so that the replies keep their order
        reply = (wait: F[Either[Throwable, Chunk[RESP]]]) => {
          def next: F[Either[Throwable, RESP]] =
            unread.modify(left => if (left.isEmpty) left -> None else left.drop(1) -> left.head).flatMap {
              case Some(reply) => Async[F].pure(Right(reply))
              case None        =>
                refilling.lock
                  .surround(unread.get.flatMap { left =>
                    if (left.nonEmpty) Async[F].pure(Option.empty[Throwable])
                    else
                      Async[F].uncancelable { poll =>
                        poll(wait).flatMap {
                          case Right(read)   => unread.set(read).as(Option.empty[Throwable])
                          case Left(failure) => Async[F].pure(Option(failure))
                        }
                      }
                  })
                  .flatMap(_.fold(next)(failure => Async[F].pure(Left(failure))))
            }
          next
        }
        write = (commands: List[RESP]) => Stream.emits(commands).through(RedisChannel.impl.send(socket.write)).compile.drain
        // the feed's command is sent once the server has agreed to what comes before it, so that it never runs as a user it didn't log in
        confirmed <- Resource.eval(
          (write(before) >> confirm(address, reply(replies.take), before.size, Set.empty, feed, Vector.empty, Vector.empty))
            .flatMap { case (answers, _) =>
              write(List(feed.command)) >> confirm(address, reply(replies.take), 0, feed.confirmations, feed, answers, Vector.empty)
            }
            .timeoutTo(
              confirmationTimeout,
              Async[F].raiseError[(Vector[RESP], Vector[Either[Unreadable, A]])](ServerNotResponding(address))
            )
        )
        // nothing heard for a whole round, with nothing holding up reading, means the server is gone, even if the connection isn't closed
        pinging = (heard.set(false) >> write(List(Feed.ping)) >> Async[F]
          .sleep(keepAlive min RedisClient.impl.longestTimer) >> (heard.get, blocked.get).tupled)
          .iterateWhile { case (wasHeard, wasBlocked) =>
            wasHeard || wasBlocked
          } >> replies.offer(Left(ServerNotResponding(address)))
        _     <- (if (feed.keptAlive) pinging else Async[F].unit).background
        early <- Resource.eval(Ref.of[F, Vector[Either[Unreadable, A]]](confirmed._2))
        ended <- Resource.eval(Deferred[F, Throwable])
        // closing the subscriber ends every run, those waiting for a message included, as nothing more will come. It comes first among
        // what's closed, so a run sees it before the connection's end
        _ <- Resource.onFinalize(ended.complete(ClientTerminated).void)
        // the stream may be run more than once: what came during confirmation goes to the first run only, and each message is taken on its
        // own, so that a run stopping early leaves the next ones there. The connection's failure comes after the messages before it; the run
        // that takes it ends the others, and every run after them fails with it, as nothing more will come
        waiting = replies.tryTake.flatMap {
          case Some(read) => Async[F].pure(read)
          case None       => Async[F].race(ended.get, replies.take).map(_.fold(Left(_), identity))
        }
        next = ended.tryGet.flatMap {
          case Some(failure) => Async[F].raiseError[RESP](failure)
          case None          =>
            reply(waiting).flatMap {
              case Right(reply)  => Async[F].pure(reply)
              case Left(failure) => ended.complete(failure) >> ended.get.flatMap(Async[F].raiseError[RESP])
            }
        }
        // a shard channel's subscription the cluster ended, moving its slot, ends every run, unless the stream goes on with moving
        messages = {
          def from: Pull[F, Either[Unreadable, A], Unit] =
            Pull.eval(next).flatMap { reply =>
              (feed.moved(reply), moving) match {
                case (Some(channel), Some(goOn)) => goOn(channel, reply).pull.echo
                case (Some(channel), None)       =>
                  Pull.eval(ended.complete(ShardChannelMoved(channel))) >> Pull.raiseError[F](ShardChannelMoved(channel))
                case (None, _) =>
                  feed.received(reply) match {
                    case Left(failure)   => Pull.raiseError[F](failure)
                    case Right(received) => received.fold(from)(Pull.output1(_) >> from)
                  }
              }
            }
          from.stream
        }
      } yield confirmed._1 -> Stream.eval(ended.tryGet).flatMap {
        case Some(failure) => Stream.raiseError[F](failure)
        case None          => Stream.eval(early.getAndSet(Vector.empty)).flatMap(Stream.emits) ++ messages
      }

    private def queue(
        replies: CatsQueue[F, Either[Throwable, Chunk[RESP]]],
        blocked: Ref[F, Boolean],
        read: Either[Throwable, Chunk[RESP]]
    ): F[Unit] =
      (blocked.set(true) >> replies.offer(read)).guarantee(blocked.set(false))

    // what arrives while the rest is being confirmed is kept for the stream. An error to what's sent before the feed's command, as to
    // AUTH, means the server refused to set up the connection
    private def confirm[A](
        address: RedisAddress,
        nextReply: F[Either[Throwable, RESP]],
        before: Int,
        pending: Set[String],
        feed: Feed[A],
        answers: Vector[RESP],
        early: Vector[Either[Unreadable, A]]
    ): F[(Vector[RESP], Vector[Either[Unreadable, A]])] =
      if (before == 0 && pending.isEmpty) (answers -> early).pure[F]
      else
        nextReply.flatMap {
          case Left(failure)                   => Async[F].raiseError[(Vector[RESP], Vector[Either[Unreadable, A]])](failure)
          case Right(error: Err) if before > 0 =>
            Async[F].raiseError[(Vector[RESP], Vector[Either[Unreadable, A]])](ConnectionSetupRefused(address, error))
          case Right(error: Err)          => Async[F].raiseError[(Vector[RESP], Vector[Either[Unreadable, A]])](error)
          case Right(reply) if before > 0 => confirm(address, nextReply, before - 1, pending, feed, answers :+ reply, early)
          case Right(reply)               =>
            feed.confirmed(reply) match {
              case Some(name) => confirm(address, nextReply, before, pending - name, feed, answers, early)
              case None       =>
                Async[F]
                  .fromEither(feed.received(reply))
                  .flatMap(a => confirm(address, nextReply, before, pending, feed, answers, early ++ a))
            }
        }
  }
}
