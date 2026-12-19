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

import scala.annotation.nowarn

import _root_.fs2.{Chunk, CompositeFailure, Pipe, Stream}
import _root_.fs2.io.net.Network
import cats.data.NonEmptySet
import cats.effect.kernel.{Deferred, Poll, Ref, Temporal}
import cats.effect.syntax.all.*
import cats.effect.std.{Mutex, Queue, Random}
import cats.effect.{Async, Concurrent, Fiber, Outcome, Resource}
import cats.syntax.all.*
import laserdisc.protocol.{Feed, RESPRead}
import laserdisc.protocol.Feed.{Invalidation, Unreadable}
import log.effect.fs2.LogSelector
import log.effect.fs2.syntax.*

import scala.concurrent.duration.*

object RedisClient {

  /** Where opening a client starts, as in `RedisClient[IO].to("localhost", 6379)`: a client that speaks RESP2, as `resp2` gives */
  @inline final def apply[F[_]: Async: Network: LogSelector]: RedisClientConnector[F, RESPVersion.RESP2] = resp2[F]

  /** Where opening a client that speaks RESP2 starts, as in `RedisClient.resp2[IO].to("localhost", 6379)`: it sends every command but those
    * that need RESP3
    */
  @inline final def resp2[F[_]: Async: Network: LogSelector]: RedisClientConnector[F, RESPVersion.RESP2] =
    new RedisClientConnector(RESPVersion.RESP2)

  /** Where opening a client that speaks RESP3 starts, as in `RedisClient.resp3[IO].to("localhost", 6379)`: each connection asks for RESP3
    * with HELLO 3 before anything else, which needs Redis 6 or later, and the client sends every command, those that need RESP3 included
    */
  @inline final def resp3[F[_]: Async: Network: LogSelector]: RedisClientConnector[F, RESPVersion.RESP3] =
    new RedisClientConnector(RESPVersion.RESP3)

  /** The biggest reply a client or a subscriber reads, unless told otherwise: 512 MiB, Redis' own limit for a value, counted as the server
    * sends the reply, so a value that big is a little over it. A bigger one closes the connection, and fails with [[ReplyTooBig]]
    */
  final val DefaultMaxReplySize: PosInt = PosInt.unsafeFrom(512 * 1024 * 1024)

  /** What `RedisClient[F]`, `RedisClient.resp2[F]` or `RedisClient.resp3[F]` gives, to open a client speaking `V` with `to`, `toNodes` or
    * `dedicated`
    */
  final class RedisClientConnector[F[_]: Async: Network: LogSelector, V <: RESPVersion] private[fs2] (speaking: V) {

    /** With credentials, each connection logs in before anything else, and with a database it selects it, so a client that reconnects is
      * logged in and in the same database. A server refusing either stops the client with [[ConnectionSetupRefused]], unless it refuses
      * only for now, as while it loads its data or has too many clients: then the client connects again. With [[Tls]], each connection is
      * encrypted, and the server's certificate checked. A reply bigger than `maxReplySize` bytes, which can be up to about 2 GiB, closes
      * its connection and fails with [[ReplyTooBig]]. With `ClusterMode.Detect()`, the first command finds out whether the server runs as a
      * cluster, and if it does, each command goes to the primary that serves its keys
      */
    @inline final def to(
        host: Host,
        port: Port,
        receiveBufferSizeBytes: Int = 8 * 1024 * 1024,
        maxReplySize: PosInt = DefaultMaxReplySize,
        connectTimeout: FiniteDuration = RedisChannel.DefaultConnectTimeout,
        credentials: Option[Credentials] = None,
        database: Option[DbIndex] = None,
        tls: Option[Tls[F]] = None,
        reconnect: Reconnect = Reconnect.default,
        cluster: ClusterMode = ClusterMode.Detect()
    ): Resource[F, RedisClient[F] { type Speaks = V }] =
      toNodes(
        NonEmptySet.one(RedisAddress(host, port)),
        receiveBufferSizeBytes,
        maxReplySize,
        connectTimeout,
        credentials,
        database,
        tls,
        reconnect,
        cluster
      )

    /** Like `to`, trying each address in turn, in the set's order, with the same credentials, database and TLS for each. For a cluster, the
      * addresses are where the client first asks which primary serves which slots
      */
    @inline final def toNodes(
        addresses: NonEmptySet[RedisAddress],
        receiveBufferSizeBytes: Int = 8 * 1024 * 1024,
        maxReplySize: PosInt = DefaultMaxReplySize,
        connectTimeout: FiniteDuration = RedisChannel.DefaultConnectTimeout,
        credentials: Option[Credentials] = None,
        database: Option[DbIndex] = None,
        tls: Option[Tls[F]] = None,
        reconnect: Reconnect = Reconnect.default,
        cluster: ClusterMode = ClusterMode.Detect()
    ): Resource[F, RedisClient[F] { type Speaks = V }] = {
      val listed = addresses.toSortedSet.toList
      routed(listed, receiveBufferSizeBytes, maxReplySize, connectTimeout, credentials, database, tls, reconnect, cluster)(
        impl.mkClientOf[F, V]
      )
    }

    /** A client of its own, for one caller at a time: it sends one command at a time, each once the one before it has returned, so it can
      * also send the commands under `blocking.forever`, which wait for as long as it takes. Cancelling one of those once it's sent closes
      * the connection, as the server is still waiting on it, and the next command connects again. Otherwise like `to`
      */
    @inline final def dedicated(
        host: Host,
        port: Port,
        receiveBufferSizeBytes: Int = 8 * 1024 * 1024,
        maxReplySize: PosInt = DefaultMaxReplySize,
        connectTimeout: FiniteDuration = RedisChannel.DefaultConnectTimeout,
        credentials: Option[Credentials] = None,
        database: Option[DbIndex] = None,
        tls: Option[Tls[F]] = None,
        reconnect: Reconnect = Reconnect.default,
        cluster: ClusterMode = ClusterMode.Detect()
    ): Resource[F, DedicatedClient[F] { type Speaks = V }] =
      routed(
        List(RedisAddress(host, port)),
        receiveBufferSizeBytes,
        maxReplySize,
        connectTimeout,
        credentials,
        database,
        tls,
        reconnect,
        cluster
      )(impl.mkDedicatedOf[F, V])

    // a client of a connection to one of the addresses, or for a cluster of each node's, which the router sends each command to: the
    // tracking notices of every connection come to the client together
    private def routed[C](
        listed: List[RedisAddress],
        receiveBufferSizeBytes: Int,
        maxReplySize: PosInt,
        connectTimeout: FiniteDuration,
        credentials: Option[Credentials],
        database: Option[DbIndex],
        tls: Option[Tls[F]],
        reconnect: Reconnect,
        cluster: ClusterMode
    )(
        client: (ClusterRouter.Nodes[F], Stream[F, Either[Unreadable, Invalidation]], Stream[F, TrackingRefused]) => Resource[F, C]
    ): Resource[F, C] =
      Invalidations.resource[F].flatMap { notices =>
        def to(addresses: Seq[RedisAddress], kept: impl.Kept) =
          connection(
            addresses,
            receiveBufferSizeBytes,
            maxReplySize,
            connectTimeout,
            credentials,
            database,
            tls,
            reconnect,
            Some(notices),
            kept
          )
        to(listed, impl.Kept.none).flatMap { seed =>
          ClusterRouter(seed, (node: RedisAddress, kept: impl.Kept) => to(Seq(node), kept), cluster, listed.head.host, speaking)
            .flatMap(client(_, notices.stream, notices.stopping))
        }
      }

    private def connection(
        addresses: Seq[RedisAddress],
        receiveBufferSizeBytes: Int,
        maxReplySize: PosInt,
        connectTimeout: FiniteDuration,
        credentials: Option[Credentials],
        database: Option[DbIndex],
        tls: Option[Tls[F]],
        reconnect: Reconnect,
        notices: Option[Invalidations[F]],
        kept: impl.Kept
    ): Resource[F, impl.Connection[F]] = {
      def redisChannel(
          address: RedisAddress,
          onConnected: F[Unit]
      ): ((Chunk[RESP] => F[Unit]) => F[Unit], Chunk[RESP] => F[Unit]) => F[Unit] =
        (sending, answer) =>
          address.toSocketAddress.flatMap { socketAddress =>
            val secure = (socket: _root_.fs2.io.net.Socket[F]) =>
              tls.fold(Resource.pure[F, _root_.fs2.io.net.Socket[F]](socket))(_.secure(socket, address.host.value))
            RedisChannel(socketAddress, receiveBufferSizeBytes, maxReplySize.value, connectTimeout, onConnected, secure)(sending, answer)
          }

      impl.connection(redisChannel, addresses, impl.setup(credentials, database, speaking), reconnect, speaking, notices, kept)
    }
  }

  private[laserdisc] object impl {
    // how far a connection got, each stage after the one before: it's never set back, as a send can be taken before it connects
    private[fs2] sealed abstract class Usage(private val stage: Int) {
      final def max(other: Usage): Usage = if (stage >= other.stage) this else other
    }
    private[fs2] object Usage {
      case object Connecting extends Usage(0)
      case object SettingUp  extends Usage(1)
      case object Idle       extends Usage(2)
      case object Used       extends Usage(3)
      case object Answered   extends Usage(4)
    }

    // how long a request that waits for as long as it takes is given: the watchdog never finds it overdue
    private[fs2] final val never: FiniteDuration = FiniteDuration(Long.MaxValue, NANOSECONDS)

    // the longest a timer is set for, about 34 years: on macOS, Scala Native's threads can't wait 2^31 seconds or more, and one asked to
    // stops, with the connections it reads, and cats-effect keeps its timers in order only while they're within half of Long.MaxValue
    // nanoseconds of each other
    private[fs2] final val longestTimer: FiniteDuration = FiniteDuration(1L << 30, SECONDS)

    // fa, or orElse once it has taken longer than after: a wait at least as long as the longest timer is as good as never, and gets no timer
    private[fs2] def within[F[_]: Temporal, A](fa: F[A], after: FiniteDuration, orElse: F[A]): F[A] =
      if (after >= longestTimer) fa else fa.timeoutTo(after, orElse)

    // a duration added to another, as long as never at most: FiniteDuration fails on a sum past it, as a timeout that long can make
    private[fs2] def upToNever(a: FiniteDuration, b: FiniteDuration): FiniteDuration = if (b >= never - a) never else a + b

    private[fs2] def dueBy(now: FiniteDuration, timeout: FiniteDuration): FiniteDuration = upToNever(now, timeout)

    // fa, or orElse once due, a time of the monotonic clock, has passed
    private[fs2] def until[F[_]: Temporal, A](fa: F[A], due: FiniteDuration, orElse: F[A]): F[A] =
      if (due >= never) fa else Temporal[F].monotonic.flatMap(now => within(fa, (due - now) max Duration.Zero, orElse))

    // what ends a connection closed to stop a command waiting on the server, which isn't a failure of the connection
    private[fs2] object ConnectionReset
        extends RuntimeException("Connection closed to stop a command waiting on the server", null, true, false)

    sealed trait Connection[F[_]] {
      def run: F[Fiber[F, Throwable, Unit]]
      def shutdown: F[Unit]
      // queues a batch, to send in its turn
      def offer(batch: Batch[F]): F[Unit]
      // the address it's connected or connecting to, none before its first connection
      def current: F[Option[RedisAddress]]
      // sends a command that waits for as long as it takes: with no timeout, and closing the connection when cancelled once sent
      def sendForever[A](protocol: Protocol[A]): F[Maybe[A]]
      def send[In <: Tuple, Out <: Tuple](
          in: In,
          timeout: FiniteDuration
      )(implicit handler: Handler.Aux[F, Env[F], In, Out]): F[Out]
      // the tracking notices that come as pushes, from when it's read
      def invalidations: Stream[F, Either[Unreadable, Invalidation]]
      // each time tracking that sent its notices to another connection stops, from when it's read
      def trackingStops: Stream[F, TrackingRefused]
    }

    // what a client is built with, for invalidations, which only a client speaking RESP3 has, and for when tracking that sends its notices
    // to another connection stops
    private[fs2] trait Pushes[F[_]] {
      def invalidationsHere: Stream[F, Either[Unreadable, Invalidation]]
      def trackingStopsHere: Stream[F, TrackingRefused]
    }

    // what a client is built with, for its primaries and a client of one node, which is released with it and takes turns with it
    private[fs2] trait Routed[F[_]] {
      def nodes: ClusterRouter.Nodes[F]
      def released: Ref[F, Boolean]
      def turns: Turns[F]
    }

    // how a client's sends take their turn: a shared client's at once, a dedicated client's one at a time. send is given what to offer
    // the send's batch to, which goes on to offer once it's the send's turn, and keeps its time
    private[fs2] trait Turns[F[_]] {
      def apply[A](offer: TimedOffer[F])(send: TimedOffer[F] => F[A]): F[A]
    }

    private[fs2] object Turns {
      def atOnce[F[_]]: Turns[F] = new Turns[F] {
        override def apply[A](offer: TimedOffer[F])(send: TimedOffer[F] => F[A]): F[A] = send(offer)
      }
    }

    // once released, the client refuses new commands. One made of a connection alone, as for a test, has no nodes but that one
    def mkClient[F[_]: Temporal, V <: RESPVersion](establishedConn: Connection[F]): Resource[F, RedisClient[F] { type Speaks = V }] =
      mkClientOf[F, V](alone(establishedConn), establishedConn.invalidations, establishedConn.trackingStops)

    private def alone[F[_]: Concurrent](establishedConn: Connection[F]): ClusterRouter.Nodes[F] =
      new ClusterRouter.Nodes[F] {
        override def offer(batch: Batch[F]): F[Unit]                  = establishedConn.offer(batch)
        override def primaries: F[List[RedisAddress]]                 = establishedConn.current.map(_.toList)
        override def node(address: RedisAddress): Batch[F] => F[Unit] = establishedConn.offer
        override def forever[A](protocol: Protocol[A]): F[Maybe[A]]   = establishedConn.sendForever(protocol)
        override private[fs2] def toClose: F[Int]                     = Concurrent[F].pure(0)
      }

    // a client whose batches go through nodes: a connection's queue, or a cluster's router
    def mkClientOf[F[_]: Temporal, V <: RESPVersion](
        nodes: ClusterRouter.Nodes[F],
        invalidations: Stream[F, Either[Unreadable, Invalidation]],
        stops: Stream[F, TrackingRefused] = Stream.empty
    ): Resource[F, RedisClient[F] { type Speaks = V }] =
      Resource
        .make(Ref.of[F, Boolean](false))(_.set(true))
        .map(client[F, V](_, nodes, nodes.offer, Turns.atOnce[F], invalidations, stops))

    // a client of the batches offer takes, in turns, until released: of every node, or of one, which has no invalidations
    private[fs2] def client[F[_]: Concurrent, V <: RESPVersion](
        releasedWith: Ref[F, Boolean],
        routed: ClusterRouter.Nodes[F],
        offer: Batch[F] => F[Unit],
        turnsOf: Turns[F],
        invalidations: Stream[F, Either[Unreadable, Invalidation]],
        stops: Stream[F, TrackingRefused]
    ): RedisClient[F] { type Speaks = V } =
      new RedisClient[F] with Pushes[F] with Routed[F] {
        override type Speaks = V
        override final def nodes: ClusterRouter.Nodes[F]                                  = routed
        override final def released: Ref[F, Boolean]                                      = releasedWith
        override final def turns: Turns[F]                                                = turnsOf
        private val timedOffer: TimedOffer[F]                                             = new TimedOffer(offer)
        override final def invalidationsHere: Stream[F, Either[Unreadable, Invalidation]] = invalidations
        override final def trackingStopsHere: Stream[F, TrackingRefused]                  = stops
        override final def send[In <: Tuple, Out <: Tuple](in: In, timeout: FiniteDuration)(
            implicit @nowarn ev0: Supported[V, In],
            ev1: Handler.Aux[F, Env[F], In, Out]
        ): F[Out] =
          released.get.ifM(Concurrent[F].raiseError(ClientTerminated), turns(timedOffer)(timed => ev1(timed -> timeout, in)))
      }

    // a dedicated client takes one command at a time, so a command waiting on the server holds up only its own caller's next one
    def mkDedicated[F[_]: Temporal, V <: RESPVersion](
        establishedConn: Connection[F]
    ): Resource[F, DedicatedClient[F] { type Speaks = V }] =
      mkDedicatedOf[F, V](alone(establishedConn), establishedConn.invalidations, establishedConn.trackingStops)

    // a dedicated client whose commands go through nodes, one at a time, with those of its clients of one node. Waiting for its turn counts
    // towards a command's timeout: one whose time is up before its turn is never sent, and times out
    def mkDedicatedOf[F[_]: Temporal, V <: RESPVersion](
        routed: ClusterRouter.Nodes[F],
        notices: Stream[F, Either[Unreadable, Invalidation]],
        stops: Stream[F, TrackingRefused] = Stream.empty
    ): Resource[F, DedicatedClient[F] { type Speaks = V }] =
      Resource.eval(Mutex[F]).flatMap { mutex =>
        Resource.make(Ref.of[F, Boolean](false))(_.set(true)).map { releasedWith =>
          new DedicatedClient[F] with Pushes[F] with Routed[F] {
            override type Speaks = V
            override final def nodes: ClusterRouter.Nodes[F]                                  = routed
            override final def released: Ref[F, Boolean]                                      = releasedWith
            override final def invalidationsHere: Stream[F, Either[Unreadable, Invalidation]] = notices
            override final def trackingStopsHere: Stream[F, TrackingRefused]                  = stops
            private val timedOffer: TimedOffer[F]                                             = new TimedOffer(routed.offer)
            override final def send[In <: Tuple, Out <: Tuple](in: In, timeout: FiniteDuration)(
                implicit @nowarn ev0: Supported[V, In],
                ev1: Handler.Aux[F, Env[F], In, Out]
            ): F[Out] =
              releasedWith.get.ifM(Concurrent[F].raiseError(ClientTerminated), turns(timedOffer)(timed => ev1(timed -> timeout, in)))

            // a send takes the lock before its batch goes, and gives it back once it has returned
            override final val turns: Turns[F] = new Turns[F] {
              override def apply[A](offer: TimedOffer[F])(send: TimedOffer[F] => F[A]): F[A] =
                Ref.of[F, F[Unit]](Concurrent[F].unit).flatMap { held =>
                  // the batch goes once it's the send's turn, unless it's due first, and is then expired, which times the send out
                  val inTurn: Batch[F] => F[Unit] = batch =>
                    Concurrent[F].uncancelable { poll =>
                      lockUntil(batch.due, poll).flatMap {
                        case Some(unlock) => held.set(unlock) >> poll(offer(batch))
                        case None         => batch.expire
                      }
                    }
                  send(new TimedOffer(inTurn)).guarantee(held.get.flatten)
                }
            }

            // the lock, and what gives it back, once it's free, or none once due has passed. A lock taken as the wait stops is given back
            private def lockUntil(due: FiniteDuration, poll: Poll[F]): F[Option[F[Unit]]] =
              mutex.lock.allocated.start.flatMap { taking =>
                val stop = taking.cancel >> taking.join.flatMap {
                  case Outcome.Succeeded(taken) => taken.flatMap(_._2)
                  case _                        => Concurrent[F].unit
                }
                poll(until(taking.joinWithNever.map(taken => Option(taken._2)), due, stop.as(Option.empty[F[Unit]]))).onCancel(stop)
              }

            override final def send[A](forever: Forever[A]): F[Maybe[A]] =
              releasedWith.get.ifM(Concurrent[F].raiseError(ClientTerminated), mutex.lock.surround(routed.forever(forever.sent)))
          }
        }
      }

    // what each connection sends before anything else: under RESP3, HELLO 3, logging in with it, and under RESP2, AUTH to log in; then
    // SELECT for the database
    def setup(
        credentials: Option[Credentials],
        database: Option[DbIndex],
        speaking: RESPVersion = RESPVersion.RESP2
    ): List[Protocol[RESP]] = {
      val login = speaking match {
        case _: RESPVersion.RESP2 =>
          credentials.toList.map { case Credentials(user, password) =>
            Protocol("AUTH", user.map(_.value).toList :+ password.value).as(using RESPRead.raw)
          }
        case _: RESPVersion.RESP3 =>
          val auth = credentials.toList.flatMap { case Credentials(user, password) =>
            List("AUTH", user.fold("default")(_.value), password.value)
          }
          List(Protocol("HELLO", "3" :: auth).as(using RESPRead.raw))
      }
      login ++ database.toList.map(index => Protocol("SELECT", index).as(using RESPRead.raw))
    }

    private final val setupTimeout = 30.seconds

    // the MULTI that begins a transaction sent with Protocol.multi, told apart from one typed as a plain command
    private final val transactionMulti: Protocol[RESP] = Protocol("MULTI", EmptyTuple).as(using RESPRead.raw)

    // the connection a transaction typed as plain commands is on when it was lost before it began, for want of its watch: none is
    private final val LostBeforeItBegan = -1L

    // what a connection was set to by a command the server agreed to, which each new connection is set to again after its setup: its name,
    // reading from a replica and tracking, each as it was last set. One set back to how a connection starts isn't kept. Tracking that sends
    // its notices to another connection isn't set again, as a server restarted, or another one, can give that connection's id to another
    // client's: redirected is that id, until the next connection says it's no longer tracking
    private[fs2] final case class Kept(
        name: Option[Protocol[RESP]],
        readonly: Option[Protocol[RESP]],
        tracking: Option[Protocol[RESP]],
        redirected: Option[String]
    ) {
      def all: List[Protocol[RESP]] = name.toList ++ readonly ++ tracking

      def without(protocol: Protocol[RESP]): Kept =
        Kept(name.filterNot(_ eq protocol), readonly.filterNot(_ eq protocol), tracking.filterNot(_ eq protocol), redirected)
    }
    private[fs2] object Kept {
      final val none: Kept = Kept(None, None, None, None)

      // what a command sent as words, and its reply, set a connection to. HELLO's name is set again with CLIENT SETNAME
      def after(words: List[String], reply: Option[RESP]): Kept => Kept = {
        val upper                   = words.map(Ascii.upper)
        def again(ws: List[String]) = Some(Protocol(ws.head, ws.tail).as(using RESPRead.raw))
        (upper.take(3), reply) match {
          case ("CLIENT" :: "TRACKING" :: "ON" :: Nil, Some(Str("OK"))) =>
            val at = upper.indexOf("REDIRECT")
            if (at >= 0 && at + 1 < words.size) _.copy(tracking = None, redirected = Some(words(at + 1)))
            else _.copy(tracking = again(words), redirected = None)
          case ("CLIENT" :: "TRACKING" :: "OFF" :: Nil, Some(Str("OK"))) => _.copy(tracking = None, redirected = None)
          case ("READONLY" :: Nil, Some(Str("OK")))                      => _.copy(readonly = again(words))
          case ("READWRITE" :: Nil, Some(Str("OK")))                     => _.copy(readonly = None)
          case ("CLIENT" :: "SETNAME" :: _, Some(Str("OK")))             => _.copy(name = again(words))
          case ("HELLO" :: _, Some(Arr(_) | Dict(_)))                    =>
            val at = upper.indexOf("SETNAME")
            if (at >= 0 && at + 1 < words.size) _.copy(name = again(List("CLIENT", "SETNAME", words(at + 1)))) else identity
          case _ => identity
        }
      }
    }

    // a server loading its data, running a script, cut off from its primary or with too many clients refuses for now only: the client
    // connects again, as to a server it can't reach, instead of stopping
    private final val MaxClients = "ERR max number of clients reached"

    // a connection in use that the server closed or reset fails with an error of the socket's, such as a broken pipe, or with one on
    // each side at once: what was waiting on it fails with ServerTerminatedConnection, with that error as its cause
    private[fs2] def terminated(address: RedisAddress)(failure: Throwable): Throwable =
      failure match {
        case socket if PlatformDependent.socketError(socket)                          => ServerTerminatedConnection(address, Some(socket))
        case both: CompositeFailure if both.all.forall(PlatformDependent.socketError) => ServerTerminatedConnection(address, Some(both))
        case frame: protocol.UnknownBufferState                                       => UnreadableReply(address, frame.getMessage)
        case big: protocol.ReplyBiggerThan                                            => ReplyTooBig(address, big.limit)
        case other                                                                    => other
      }

    def refusedForNow(refused: Err): Boolean =
      refused.message == MaxClients ||
        List("LOADING", "BUSY", "MASTERDOWN", "TRYAGAIN").exists(code => refused.message.startsWith(s"$code "))

    // how a connection reaches the server: given what sends the commands, which it gives how to write those that go together, and what
    // answers each chunk of replies read together, it sends and reads until the server closes the connection, or either fails
    private[fs2] type Wire[F[_]] =
      (RedisAddress, F[Unit]) => ((Chunk[RESP] => F[Unit]) => F[Unit], Chunk[RESP] => F[Unit]) => F[Unit]

    // a wire that's a pipe from the commands to the replies, as a test's: the replies are answered as they come out of it. What sends goes
    // on only once the pipe asks for more commands, so that what the pipe doesn't ask for isn't taken off the queue
    private[fs2] def piped[F[_]: Concurrent](pipe: (RedisAddress, F[Unit]) => Pipe[F, RESP, RESP]): Wire[F] =
      (address, onConnected) =>
        (sending, answer) =>
          (Queue.synchronous[F, Unit], Queue.synchronous[F, Chunk[RESP]]).flatMapN { (asked, written) =>
            val commands = Stream.repeatEval(asked.offer(()) >> written.take).unchunks
            val replies  = commands.through(pipe(address, onConnected)).chunks.foreach(answer).compile.drain
            Concurrent[F].race(asked.take >> sending(chunk => written.offer(chunk) >> asked.take), replies).void
          }

    def connection[F[_]: Async](
        redisNetChannel: Wire[F],
        addresses: Seq[RedisAddress],
        setup: List[Protocol[RESP]] = Nil,
        reconnect: Reconnect = Reconnect.default,
        speaking: RESPVersion = RESPVersion.RESP2,
        sharedNotices: Option[Invalidations[F]] = None,
        keptFirst: Kept = Kept.none
    )(implicit logSelector: LogSelector[F]): Resource[F, Connection[F]] =
      Resource.eval((Deferred[F, Either[Throwable, Unit]], Random.scalaUtilRandom[F]).tupled).flatMap { case (termSignal, random) =>
        // the tracking notices go to those of the client's other connections, for a cluster's, and what a client set its other
        // connections to is what this one is set to first. The connection says for itself whether tracking was refused on it, and once
        // it's closed for good, a refusal on it is forgotten
        val ownNotices = sharedNotices
          .fold(Invalidations.resource[F])(Resource.pure(_))
          .flatMap(notices => Resource.make(Async[F].unique)(notices.forget).tupleLeft(notices))
        (Resource.eval(Waiting[F](1024)), ownNotices).tupled.flatMap { case (queue, (notices, tracked)) =>
          // the requests sent and waiting for their replies, those of a batch the connection went before sending, the address to try
          // next, the number of the current connection, the number of the connection a WATCH last succeeded on, until a transaction or
          // UNWATCH ends it, what each new connection is set to again, and the connection a MULTI typed as a plain command was sent on,
          // until EXEC or DISCARD ends its transaction
          Resource
            .eval(
              (
                Ref.of[F, Vector[InFlight[F]]](Vector.empty),
                Ref.of[F, Vector[Request[F]]](Vector.empty),
                Ref.of[F, Int](0),
                Ref.of[F, Long](0L),
                Ref.of[F, Option[Long]](None),
                Ref.of[F, Option[Throwable]](None),
                Ref.of[F, Option[(Deferred[F, Unit], Deferred[F, Unit])]](None),
                Ref.of[F, Kept](keptFirst),
                Ref.of[F, Option[Long]](None)
              ).tupled
            )
            .flatMap {
              case (
                    inFlight,
                    unsentRequests,
                    nextIndex,
                    connections,
                    watchedOn,
                    stopped,
                    resetting,
                    kept,
                    typedMulti
                  ) =>
                val log = logSelector.log

                def isTransaction(request: Request[F]): Boolean = request.protocol.isInstanceOf[Protocol.Multi[?]]

                // a HELLO asks for the connection's protocol, as one asking for the other would switch the connection to it, and its replies
                // would no longer be read as they come
                def framesOf(request: Request[F]): Seq[RESP] =
                  if (!request.special.contains("HELLO")) request.protocol.frames
                  else
                    request.protocol.frames.map {
                      case Arr(Bulk(name) :: Bulk(_) :: rest) => Arr(Bulk(name) :: Bulk(speaking.number) :: rest)
                      case frame                              => frame
                    }

                // replies come in order, so a request isn't due before those sent ahead of it, like a blocking command still waiting
                def dueAfter(in: Vector[InFlight[F]], due: FiniteDuration): FiniteDuration = in.lastOption.fold(due)(_.due max due)

                def sending(
                    due: FiniteDuration,
                    requests: List[Request[F]],
                    setup: Boolean = false,
                    of: Option[Batch[F]] = None
                ): F[Chunk[RESP]] =
                  if (requests.isEmpty) Chunk.empty[RESP].pure[F]
                  else {
                    val frames = requests.map(framesOf)
                    inFlight.modify { in =>
                      val sent =
                        requests.zip(frames).map { case (request, fs) =>
                          InFlight(request, dueAfter(in, due), fs.size, Vector.empty, setup, of)
                        }
                      (in ++ sent) -> Chunk.from(frames.flatten)
                    }
                  }

                // a transaction's MULTI goes alone, and the rest only once the server has said OK to it, so that nothing runs when it refuses
                // MULTI: until then nothing else is sent, so nothing else gets into the transaction. By then the replies to what was sent
                // before it are in, WATCH's included, so it's then that the client checks the watch: when the keys were watched on a
                // connection that's gone, the server dropped the watch with it, so the client sends DISCARD instead of the commands, and
                // UNWATCH, as a transaction ends the watch whether it runs or not. It's then too that the client checks whether the caller
                // gave up, as when its timeout ran out while MULTI waited: then DISCARD alone is sent
                def transaction(
                    address: RedisAddress,
                    connection: Long,
                    due: FiniteDuration,
                    sent: Ref[F, Int],
                    request: Request[F],
                    of: Option[Batch[F]]
                )(write: Chunk[RESP] => F[Unit]): F[Unit] =
                  Deferred[F, Boolean].flatMap { accepted =>
                    val frames = framesOf(request)
                    val multi  = Request[F, RESP](
                      transactionMulti,
                      {
                        case Right(Str("OK")) => accepted.complete(true).void
                        case Right(other)     =>
                          accepted.complete(false) >> request.callback(Left(RESPDecErr(s"Expected OK to MULTI but got: $other")))
                        case Left(refused: Err) => accepted.complete(false) >> request.callback(Left(refused))
                        // the connection went before MULTI was answered, so none of the transaction's commands were sent. A watch went
                        // with this connection or an earlier one, so the caller hears it was lost, as when it's found out after MULTI's OK
                        case Left(error) =>
                          accepted.complete(false) >> watchedOn.getAndSet(None).flatMap { watched =>
                            request.callback(Left(if (watched.isDefined) WatchLost(address) else error))
                          }
                      }
                    )
                    // a DISCARD or UNWATCH the server doesn't say OK to may leave the connection inside the transaction, where what's sent
                    // next would be queued instead of run, so the connection is closed, and the client connects again. answered is told
                    // of the refusal: UNWATCH's own, or DISCARD's, which closing the connection fails UNWATCH with
                    def ending(command: String)(answered: Option[WatchCleanupRefused] => F[Unit]): Request[F] = {
                      def refusing(reply: String) = {
                        val refusal = WatchCleanupRefused(address, command, reply)
                        answered(Some(refusal)) >> Concurrent[F].raiseError[Unit](refusal)
                      }
                      Request[F, RESP](
                        Protocol(command, EmptyTuple).as(using RESPRead.raw),
                        {
                          case Right(Str("OK"))                   => answered(None)
                          case Right(other)                       => refusing(other.toString)
                          case Left(refused: Err)                 => refusing(refused.message)
                          case Left(refusal: WatchCleanupRefused) => answered(Some(refusal))
                          case Left(_)                            => answered(None)
                        }
                      )
                    }

                    val sendingMulti =
                      inFlight.modify(in => (in :+ InFlight(multi, dueAfter(in, due), 1, Vector.empty, of = of)) -> Chunk(frames.head))

                    // the transaction counts as sent once its commands are, or the DISCARD and UNWATCH sent instead of them, in the same
                    // step: until then, the connection going leaves it to be failed with the batch's unsent requests. When MULTI fails,
                    // its caller has heard already
                    sendingMulti.flatMap(write) >>
                      accepted.get.flatMap {
                        case true =>
                          (gaveUp(of), watchedOn.get).flatMapN {
                            // the caller gave up while MULTI waited for its OK: DISCARD ends the transaction without its commands, and
                            // the watch with it, and the transaction is answered as a send given up on before it was sent
                            case (true, _) =>
                              val timedOut = request.callback(Left(RequestTimedOut(request.protocol)))
                              val discard  = sending(due, List(ending("DISCARD")(_ => watchedOn.set(None) >> timedOut)), of = of)
                              (discard <* sent.update(_ + 1)).uncancelable.flatMap(write)
                            case (false, Some(watched)) if watched != connection =>
                              // the caller hears once the server has ended the watch
                              def lost(refusal: Option[WatchCleanupRefused]) =
                                watchedOn.set(None) >> request.callback(Left(refusal.getOrElse(WatchLost(address))))
                              val cleanup =
                                sending(due, List(ending("DISCARD")(_ => Concurrent[F].unit), ending("UNWATCH")(lost)), of = of)
                              (cleanup <* sent.update(_ + 1)).uncancelable.flatMap(write)
                            case _ =>
                              val commands =
                                inFlight
                                  .modify(in =>
                                    (in :+ InFlight(request, dueAfter(in, due), frames.size, Vector(Str("OK")), of = of)) -> Chunk
                                      .from(frames.tail)
                                  )
                              (commands <* sent.update(_ + 1)).uncancelable.flatMap(write)
                          }
                        case false => sent.update(_ + 1)
                      }
                  }

                // whether the caller of the batch gave up, which a batch with a transaction is asked again once MULTI's OK is in, and
                // before what follows the transaction: what isn't sent by then isn't sent
                def gaveUp(of: Option[Batch[F]]): F[Boolean] = of.fold(false.pure[F])(_.claim.givenUp)

                // what's left of a batch whose caller gave up isn't sent: it's answered as a batch given up on before it was sent, and
                // counted, so that the connection going doesn't fail it again
                def droppedAll(sent: Ref[F, Int], requests: List[Request[F]]): F[Unit] =
                  (requests.traverse_(request => request.callback(Left(RequestTimedOut(request.protocol)))) >>
                    sent.update(_ + requests.size)).uncancelable

                // sent counts the requests of the batch sent so far
                def sendAll(
                    address: RedisAddress,
                    connection: Long,
                    due: FiniteDuration,
                    sent: Ref[F, Int],
                    requests: List[Request[F]],
                    of: Option[Batch[F]]
                )(write: Chunk[RESP] => F[Unit]): F[Unit] = {
                  val (before, rest) = requests.span(request => !isTransaction(request))
                  (guarded(address, connection, before).flatMap(sending(due, _, of = of)) <* sent.update(_ + before.size)).uncancelable
                    .flatMap(write) >>
                    (rest match {
                      case request :: after =>
                        transaction(address, connection, due, sent, request, of)(write) >> gaveUp(of).flatMap { abandoned =>
                          if (abandoned) droppedAll(sent, after) else sendAll(address, connection, due, sent, after, of)(write)
                        }
                      case Nil => Concurrent[F].unit
                    })
                }

                // a transaction typed as plain commands, as at the CLI, is on the connection its MULTI was sent on: once that one's gone, the
                // server has dropped it, so what's typed until EXEC or DISCARD ends it fails without being sent, instead of running outside
                // it. A MULTI typed after a WATCH on a connection that's gone fails too, as its transaction would run without the watch. A
                // command that starts a feed of messages isn't sent either, as its messages would be taken for the replies of others, nor is
                // CLIENT CACHING alone, as it would apply to another's command, unless in such a transaction, which queues it to run right
                // before the next command typed in it. Most of the time there's no such transaction and none of these commands, and the
                // requests go as they are
                def guarded(address: RedisAddress, connection: Long, requests: List[Request[F]]): F[List[Request[F]]] =
                  typedMulti.get.flatMap { multi =>
                    val asTheyAre = multi.forall(_ == connection) &&
                      requests.forall(
                        _.special.forall { name =>
                          !Request.FeedCommands(name) && name != "MULTI" && (name != Request.Caching || multi.isDefined) &&
                          !name.startsWith(Request.CachedPrefix)
                        }
                      )
                    if (asTheyAre) requests.pure[F] else guardedEach(address, connection, requests)
                  }

                def guardedEach(address: RedisAddress, connection: Long, requests: List[Request[F]]): F[List[Request[F]]] =
                  requests.traverseFilter { request =>
                    (typedMulti.get, watchedOn.get).flatMapN { (multi, watched) =>
                      val name = request.special
                      if (name.exists(Request.FeedCommands)) {
                        val asGiven = wordsOf(request.protocol).headOption.getOrElse(name.getOrElse(""))
                        request.callback(Left(FeedCommandRefused(asGiven))).as(Option.empty[Request[F]])
                      } else if (Request.cachedSpecial(request).isDefined)
                        request
                          .callback(Left(CachedCommandRefused(Request.cachedSpecial(request).getOrElse(""))))
                          .as(Option.empty[Request[F]])
                      else
                        multi match {
                          case Some(on) if on != connection =>
                            val ends = name.exists(n => n == "EXEC" || n == "DISCARD")
                            (typedMulti.set(None) >> watchedOn.set(None)).whenA(ends) >>
                              request.callback(Left(TransactionLost(address))).as(Option.empty[Request[F]])
                          case None if name.contains(Request.Caching) =>
                            request.callback(Left(CachingCommandRefused)).as(Option.empty[Request[F]])
                          case _ if name.contains("MULTI") && watched.exists(_ != connection) =>
                            watchedOn.set(None) >> typedMulti.set(Some(LostBeforeItBegan)) >>
                              request.callback(Left(WatchLost(address))).as(Option.empty[Request[F]])
                          case _ => Concurrent[F].pure(Option(request))
                        }
                    }
                  }

                // when the connection goes, the requests of a batch that weren't sent yet, like those after a transaction waiting for
                // MULTI's OK, are failed with those in flight, with the same error. They're sent in order, so they're the ones after those
                // counted as sent, however the batch's stream ended: it can end early without an error, when what reads it stops
                def unsent(batch: Batch[F], sent: Ref[F, Int]): F[Unit] =
                  sent.get.flatMap(n => unsentRequests.update(_ ++ batch.requests.drop(n)).whenA(n < batch.requests.size))

                // a batch no connection took, as its caller gave up first, was never sent: its requests are answered all the same, as the
                // cluster's router waits for those of its own, which count what's on a node's connection. One another connection took
                // is answered there
                def skipped(batch: Batch[F]): F[Unit] =
                  batch.claim.untaken.flatMap(
                    batch.requests.traverse_(request => request.callback(Left(RequestTimedOut(request.protocol)))).whenA(_)
                  )

                // a batch the caller gave up on while it was queued isn't sent. The finalizer covers the claim too, as sending can be
                // cancelled once the batch is claimed and before it's sent. Until the connection claims it, the batch has nothing for
                // the finalizer to fail: one it doesn't claim is sent again or was given up on
                def push(address: RedisAddress, connection: Long, write: Chunk[RESP] => F[Unit])(batch: Batch[F]): F[Unit] =
                  Ref.of[F, Int](batch.requests.size).flatMap { sent =>
                    batch.claim.take
                      .flatTap(sent.set(0).whenA(_))
                      .uncancelable
                      .flatMap { claimed =>
                        if (claimed)
                          Temporal[F].monotonic.flatMap(now =>
                            sendAll(address, connection, dueBy(now, batch.timeout), sent, batch.requests.toList, Some(batch))(write)
                          )
                        else skipped(batch)
                      }
                      .guarantee(unsent(batch, sent))
                  }

                // the batches taken together go to the server together: each run of those without a transaction is claimed and put in
                // flight in one step, which can't be stopped half way, so their commands are written at once and none is left unsent. A
                // batch with a transaction goes on its own, as what follows its MULTI waits for the server's OK
                def pushAll(address: RedisAddress, connection: Long, write: Chunk[RESP] => F[Unit])(taken: List[Batch[F]]): F[Unit] = {
                  val (plain, rest) = taken.span(_.requests.forall(request => !isTransaction(request)))
                  val sentPlain     = if (plain.isEmpty) Concurrent[F].unit else sendPlain(address, connection, plain).flatMap(write)
                  sentPlain >> (rest match {
                    case batch :: after => push(address, connection, write)(batch) >> pushAll(address, connection, write)(after)
                    case Nil            => Concurrent[F].unit
                  })
                }

                def sendPlain(address: RedisAddress, connection: Long, batches: List[Batch[F]]): F[Chunk[RESP]] =
                  Temporal[F].monotonic.flatMap { now =>
                    batches
                      .traverse { batch =>
                        batch.claim.take.flatMap { claimed =>
                          if (claimed)
                            guarded(address, connection, batch.requests.toList).flatMap(
                              sending(dueBy(now, batch.timeout), _, of = Some(batch))
                            )
                          else skipped(batch).as(Chunk.empty[RESP])
                        }
                      }
                      .map(Chunk.concat(_))
                  }.uncancelable

                // what a WATCH that succeeded, an UNWATCH and a transaction that ran say about the watched keys, before the caller hears.
                // WATCH adds keys to those already watched, so the connection the first of them was watched on is kept: watching more
                // keys on a new connection doesn't bring back the watch that went with the old one. A transaction sent as plain commands,
                // as from the CLI, ends the watch with its EXEC or DISCARD, unless the server refuses them for want of a MULTI, and so
                // does RESET
                def watch(connection: Long, request: Request[F], replies: Vector[RESP]): F[Unit] =
                  if (isTransaction(request)) watchedOn.set(None) >> typedMulti.set(None)
                  else
                    (request.special, replies.headOption) match {
                      case (Some("MULTI"), Some(Str("OK"))) if !(request.protocol eq transactionMulti) => typedMulti.set(Some(connection))
                      case (Some("WATCH"), Some(Str("OK")))                              => watchedOn.update(_.orElse(Some(connection)))
                      case (Some("UNWATCH"), Some(Str("OK")))                            => watchedOn.set(None)
                      case (Some("DISCARD"), Some(Str("OK")))                            => watchedOn.set(None) >> typedMulti.set(None)
                      case (Some("EXEC"), Some(Err(m))) if m.startsWith("ERR")           => typedMulti.set(None)
                      case (Some("EXEC"), Some(_)) | (Some("RESET"), Some(Str("RESET"))) => watchedOn.set(None) >> typedMulti.set(None)
                      case _                                                             => Concurrent[F].unit
                    }

                // what a CLIENT TRACKING, READONLY, READWRITE, CLIENT SETNAME and HELLO naming the connection set it to, once the server
                // has agreed, which a new connection is set to again
                def keep(request: Request[F], replies: Vector[RESP]): F[Unit] = {
                  val turnedOn = tracking(request.protocol) && wordsOf(request.protocol).lift(2).exists(Ascii.upper(_) == "ON")
                  (kept.update(Kept.after(wordsOf(request.protocol), replies.headOption)) >>
                    notices.restored(tracked).whenA(turnedOn && replies.headOption.contains(Str("OK"))))
                    .whenA(request.special.exists(Request.KeptCommands))
                }

                // whether it's a CLIENT TRACKING
                def tracking(protocol: Protocol[?]): Boolean = wordsOf(protocol).take(2).map(Ascii.upper) == List("CLIENT", "TRACKING")

                def wordsOf(protocol: Protocol[?]): List[String] =
                  protocol.frames.headOption.toList.flatMap {
                    case Arr(elements) => elements.collect { case Bulk(word) => word }
                    case _             => Nil
                  }

                // a setting as the log names it: its command, with CLIENT's subcommand, as CLIENT TRACKING
                def settingOf(protocol: Protocol[?]): String =
                  wordsOf(protocol).map(Ascii.upper) match {
                    case "CLIENT" :: subcommand :: _ => s"CLIENT $subcommand"
                    case name :: _                   => name
                    case Nil                         => "a setting"
                  }

                // a request is answered once it has a reply for each frame it sent. Taking it off the requests in flight and answering it
                // go together, as nothing else would answer it. The replies read together are taken off together, in order, and those
                // before a reply nothing was sent for are answered before the connection fails. Says whether any reply wasn't to the
                // connection's setup
                def receive(connection: Long)(resps: Chunk[RESP]): F[Boolean] =
                  inFlight
                    .modify { in =>
                      val (left, answered, notSetup, unexpected) =
                        resps.foldLeft((in, Vector.empty[(InFlight[F], Vector[RESP])], false, Option.empty[NoInFlightRequest])) {
                          case ((head +: rest, answered, notSetup, None), resp) =>
                            val received = head.replies :+ resp
                            if (received.size < head.expected)
                              (head.copy(replies = received) +: rest, answered, notSetup || !head.setup, None)
                            else (rest, answered :+ (head -> received), notSetup || !head.setup, None)
                          case ((empty, answered, notSetup, None), resp) => (empty, answered, notSetup, Some(NoInFlightRequest(resp)))
                          case (stopped, _)                              => stopped
                        }
                      left -> ((answered, notSetup, unexpected))
                    }
                    .flatMap { case (answered, notSetup, unexpected) =>
                      // an answer that fails the connection, as a refused DISCARD does, leaves those after it in flight, so that they fail
                      // with the connection, as they would have if their replies had come later
                      def answer(left: List[(InFlight[F], Vector[RESP])]): F[Unit] = left match {
                        case (sent, replies) :: rest =>
                          val request = sent.request
                          // a reader that throws, as one of the caller's own can, fails only its own request
                          val decoded = Either.catchNonFatal(request.protocol.decodeReplies(replies, speaking)).flatten
                          val one     =
                            watch(connection, request, replies) >> keep(request, replies).unlessA(sent.setup) >> request.callback(decoded)
                          one.handleErrorWith(error => inFlight.update(rest.map(_._1) ++: _) >> Concurrent[F].raiseError(error)) >>
                            answer(rest)
                        case Nil => Concurrent[F].unit
                      }
                      answer(answered.toList).as(notSetup) <* unexpected.traverse_(Concurrent[F].raiseError[Unit](_))
                    }
                    .uncancelable

                def isReply(resp: RESP): Boolean = resp match {
                  case _: Push   => false
                  case full: Err => full.message != MaxClients
                  case _         => true
                }

                def received(address: RedisAddress, connection: Long, usage: Ref[F, Usage])(resp: RESP): F[Unit] = resp match {
                  // a push isn't a reply to anything sent: a tracking notice goes to those reading invalidations, and another isn't delivered
                  case push: Push =>
                    Feed
                      .invalidation(push)
                      .fold(
                        log.debug(s"Dropped a push from $address, which a client doesn't deliver: ${RedisChannel.impl.described(push)}")
                      )(notices.offer)
                  // a server with too many clients says so to the first command, without running it, and closes the connection: that's
                  // a connection refused for now, as when it says so to the setup, not one that answered
                  case full: Err if full.message == MaxClients =>
                    usage.get.flatMap { reached =>
                      if (reached == Usage.Answered) receive(connection)(Chunk.singleton(full)).void
                      else Temporal[F].raiseError[Unit](ConnectionSetupRefused(address, full))
                    }
                  case reply => receive(connection)(Chunk.singleton(reply)).flatMap(usage.set(Usage.Answered).whenA(_))
                }

                // the requests sent on a connection that's gone will never get a reply, and those of its batches it didn't get to send fail
                // with them. Like failQueued, it can't be stopped once it has taken them, or those it didn't get to would never be answered
                def failInFlight(error: Throwable): F[Unit] =
                  (inFlight.getAndSet(Vector.empty), unsentRequests.getAndSet(Vector.empty)).flatMapN { (sent, unsent) =>
                    sent.traverse_(_.request.callback(Left(error))) >> unsent.traverse_(_.callback(Left(error)))
                  }.uncancelable

                def failBatch(error: Throwable)(batch: Batch[F]): F[Unit] = batch.requests.traverse_(_.callback(Left(error)))

                def failQueued(error: Throwable): F[Unit] = queue.dropAll.flatMap(_.traverse_(failBatch(error))).uncancelable

                // replies come in order, so when the oldest one is overdue the server has stopped answering. The sends whose time is up
                // expire first, as the timer would have them, so that they time out rather than fail with the connection
                def watchdog(address: RedisAddress): Stream[F, Unit] =
                  Stream.awakeEvery[F](1.second).evalMap { _ =>
                    (inFlight.get, Temporal[F].monotonic).flatMapN {
                      case (in @ (oldest +: _), now) if now > oldest.due =>
                        in.flatMap(_.of).filter(_.due <= now).distinct.traverse_(_.expire.attempt) >>
                          Temporal[F].raiseError[Unit](ServerNotResponding(address))
                      case _ => Temporal[F].unit
                    }
                  }

                // the connection keeps its sends' time: its timer sleeps until the earliest deadline of the batches it hasn't sent and of
                // those in flight, then expires each whose time is up, wherever it is. One offered due before the timer's deadline wakes it.
                // With none, or none before the longest timer, it only waits to be woken
                val timer: F[Unit] =
                  Deferred[F, Unit].flatMap { wake =>
                    (queue.look(wake), inFlight.get, Temporal[F].monotonic).flatMapN { (unsent, sent, now) =>
                      // a batch's requests are in flight one after the other, and it expires once
                      val (overdue, earliest) =
                        (unsent.all ++ sent.iterator.flatMap(_.of)).foldLeft((List.empty[Batch[F]], Long.MaxValue)) {
                          case ((overdue, earliest), batch) =>
                            val due = batch.due.toNanos
                            if (due > now.toNanos) overdue -> (earliest min due)
                            else if (overdue.headOption.exists(_ eq batch)) overdue -> earliest
                            else (batch :: overdue)                                 -> earliest
                        }
                      overdue.reverse.traverse_(_.expire.attempt.void) >> queue.arm(earliest).flatMap { at =>
                        Temporal[F].monotonic.flatMap(later => within(wake.get, (at - later.toNanos).max(0L).nanos, Temporal[F].unit))
                      }
                    }
                  }.foreverM

                // the addresses are tried in turn, starting from the first
                val nextAddress: F[RedisAddress] =
                  nextIndex.getAndUpdate(i => (i + 1) % addresses.size).map(addresses(_))

                // a server refusing to set up a connection would refuse the next ones too, so the client stops, unless it refuses for now
                def stop(error: Throwable): F[Unit] = termSignal.complete(Left(error)).void

                // each connection logs in and selects the database before anything else, and sends nothing more until the server has agreed
                // to all of it, so that no command runs as another user or in another database. Until then, the connection closing counts as
                // a failure
                def settingUp(address: RedisAddress, usage: Ref[F, Usage], again: List[Protocol[RESP]])(
                    write: Chunk[RESP] => F[Unit]
                ): F[Unit] =
                  if (setup.isEmpty && again.isEmpty) Concurrent[F].unit
                  else
                    (Deferred[F, Unit], Ref.of[F, Int](0)).flatMapN { (ready, agreed) =>
                      val done = agreed.updateAndGet(_ + 1).flatMap { n =>
                        (ready.complete(()) >> usage.update(_.max(Usage.Idle))).whenA(n == setup.size + again.size)
                      }
                      val requests = setup.map { protocol =>
                        Request[F, RESP](
                          protocol,
                          {
                            case Right(Str("OK"))                                                          => done
                            case Right(Dict(_) | Arr(_)) if wordsOf(protocol).headOption.contains("HELLO") => done
                            case Right(other) => stop(ConnectionSetupRefused(address, RESPDecErr(s"Expected OK but got: $other")))
                            case Left(refused: Err) if refusedForNow(refused) =>
                              Temporal[F].raiseError(ConnectionSetupRefused(address, refused))
                            case Left(refused: Err) => stop(ConnectionSetupRefused(address, refused))
                            // the connection went, and the next one is set up again
                            case Left(_) => Temporal[F].unit
                          }
                        )
                      }
                      // what the connection is set to again isn't kept when the server refuses it: the connection carries on without it.
                      // Tracking refused ends the streams of notices, as what's read isn't tracked any more. The log names the setting and
                      // says what came back as the trace log does, never with the setting's arguments, as a name or a prefix, nor the
                      // server's message, which can repeat them
                      def dropped(protocol: Protocol[RESP], got: RESP, reason: String): F[Unit] =
                        log.error(
                          s"Connection to $address refused to be set again with ${settingOf(protocol)}, which isn't sent again: got ${RedisChannel.impl.described(got)}"
                        ) >>
                          kept.update(_.without(protocol)) >>
                          notices.refused(tracked, TrackingRefused(address, reason)).whenA(tracking(protocol)) >> done
                      val settingAgain = again.map { protocol =>
                        Request[F, RESP](
                          protocol,
                          {
                            case Right(Str("OK"))                             => done
                            case Right(other)                                 => dropped(protocol, other, s"Expected OK but got: $other")
                            case Left(refused: Err) if refusedForNow(refused) =>
                              Temporal[F].raiseError(ConnectionSetupRefused(address, refused))
                            case Left(refused: Err) => dropped(protocol, refused, refused.message)
                            case Left(_)            => Temporal[F].unit
                          }
                        )
                      }
                      Temporal[F].monotonic
                        .flatMap(now => sending(now + setupTimeout, requests ++ settingAgain, setup = true))
                        .flatMap(write) >>
                        ready.get
                    }

                // the batches are taken all at once, as many as are queued, which the queue's size bounds. They're kept as taken from the
                // moment they're taken, in the same step, so that a connection that goes while they're on their way to being sent leaves them
                // to be sent again: sending them gives them back however it ends, or if the connection went before it started, the end of
                // the connection does. Whichever comes first takes them
                def serverAvailable(address: RedisAddress, connection: Long, usage: Ref[F, Usage]): Stream[F, Unit] = {
                  def pushing(write: Chunk[RESP] => F[Unit])(taking: Poll[F] => F[Chunk[Batch[F]]]): F[Unit] =
                    Concurrent[F].uncancelable { poll =>
                      taking(poll).flatMap { taken =>
                        poll(pushAll(address, connection, write)(taken.toList)).guarantee(queue.giveBack).whenA(taken.nonEmpty)
                      }
                    }
                  val again         = (_: Poll[F]) => queue.takeAgain
                  val queued        = (poll: Poll[F]) => poll(queue.takeQueued)
                  val stopsTracking = kept.getAndUpdate(_.copy(redirected = None)).flatTap {
                    _.redirected.traverse_ { id =>
                      log.warn(
                        s"Tracking, which sent its notices to connection $id, isn't turned on again on the new connection to $address: send client.tracking again to go on tracking"
                      ) >> notices.stopped(
                        TrackingRefused(address, s"its notices went to connection $id, whose id may be another connection's by now")
                      )
                    }
                  }
                  Stream.eval(stopsTracking.map(_.all)).flatMap { setTo =>
                    val connected = if (setup.isEmpty && setTo.isEmpty) Usage.Idle else Usage.SettingUp
                    // a new connection says what was tracked may have changed while there was none
                    val onConnected =
                      log.info(s"Connected to server $address") >> usage
                        .update(_.max(connected)) >> notices.everything.whenA(connection > 1L)
                    // the connection is used once something other than its setup is sent on it: a batch its caller gave up on, or whose
                    // commands all failed without being sent, leaves it as it was
                    val commands = (wire: Chunk[RESP] => F[Unit]) => {
                      val write = (resps: Chunk[RESP]) => (usage.update(_.max(Usage.Used)) >> wire(resps)).unlessA(resps.isEmpty)
                      settingUp(address, usage, setTo)(wire) >> pushing(write)(again) >> pushing(write)(queued).foreverM[Unit]
                    }
                    // the replies read together are answered together, unless there's a push or a server saying it has too many clients
                    // among them: then each is dealt with in turn
                    val answer = (resps: Chunk[RESP]) =>
                      if (resps.forall(isReply)) receive(connection)(resps).flatMap(usage.set(Usage.Answered).whenA(_))
                      else resps.traverse_(received(address, connection, usage))
                    Stream.eval(redisNetChannel(address, onConnected)(commands, answer)).concurrently(watchdog(address))
                  } ++ Stream.raiseError(ServerTerminatedConnection(address))
                }

                // the batches are taken one at a time, each failed in the same step, so that stopping once the wait is over leaves the next
                // ones queued. Each fails with why the last connection failed
                def serverUnavailable(cause: Throwable, wait: FiniteDuration): Stream[F, Unit] = {
                  val unavailable = ServerUnavailable(cause)
                  val again       = queue.dropAgain.flatMap(_.traverse_(failBatch(unavailable))).uncancelable
                  val queued      = Concurrent[F].uncancelable(poll => poll(queue.takeOne).flatMap(failBatch(unavailable)))
                  log.errorS(
                    s"No server could be reached, trying again in ${wait.toMillis} ms: commands fail with ServerUnavailable until then"
                  ) >>
                    (Stream.exec(again) ++ Stream.repeatEval(queued).drain).interruptAfter(wait min longestTimer)
                }

                // a connection that closed with nothing sent on it, as a server closes idle clients, is opened again only once there's
                // something to send: the send waiting for it goes first on the new connection. What it was given to send and didn't is
                // something to send, so then it's opened again at once
                val nextSend: F[Unit] = queue.anything

                // failures counts the addresses that couldn't be reached, or that closed the connection before answering what was sent on
                // it, since the last connection that answered. When that one goes with commands waiting on it, every address is tried again,
                // its own last, before the client gives up: a server that answered may only have dropped the connection, and one that closes each connection at once,
                // as when it has too many clients, isn't tried again and again. last is why the last connection failed, and waits how many
                // times in a row the client has waited for want of a server since one last answered, which makes each wait longer. again is
                // the address to connect to next, when the last connection's server is still fine: it closed a connection nothing was waiting
                // on, as a server closes idle clients, or the client closed it to stop a command
                def runner(failures: Int, last: Option[Throwable], waits: Int, again: Option[RedisAddress] = None): Stream[F, Unit] =
                  if (failures >= addresses.size) {
                    val cause = last.getOrElse(new NoSuchElementException("No address to connect to"))
                    val wait  = random.betweenDouble(0.5d, 1d).map(cut => (reconnect.after(waits).toNanos * cut).toLong.nanos)
                    Stream.eval(wait).flatMap(serverUnavailable(cause, _)) ++ runner(0, last, waits + 1)
                  } else
                    Stream
                      .eval(
                        (
                          again.fold(nextAddress)(Concurrent[F].pure),
                          Ref.of[F, Usage](Usage.Connecting),
                          connections.updateAndGet(_ + 1),
                          Deferred[F, Unit],
                          Deferred[F, Unit]
                        ).tupled
                      )
                      .flatMap { case (address, usage, connection, reset, ended) =>
                        // a connection closed to stop a command waiting on the server isn't a failure: the next send connects again. ended
                        // is completed once what was sent on the connection has failed, so that nothing more is sent on it. What it took and
                        // didn't send is given back however it ends, also when the client is closed, which interrupts it without an error
                        val resettable = (Stream.exec(resetting.set(Some(reset -> ended))) ++
                          serverAvailable(address, connection, usage).concurrently(
                            Stream.exec(reset.get) ++ Stream.raiseError[F](ConnectionReset)
                          )).onFinalize(queue.giveBack)
                        resettable.handleErrorWith { error =>
                          // a socket's error once connected means the server closed or reset the connection; before, it says why connecting
                          // failed, as it's refused or the TLS handshake fails, and is kept as it is
                          Stream
                            .eval(usage.get.map(reached => if (reached == Usage.Connecting) error else terminated(address)(error)))
                            .flatMap { failure =>
                              val idle =
                                log.info(s"Connection to $address ended with nothing waiting on it: ${failure.getMessage}") >> nextSend
                              val waiting = (inFlight.get, unsentRequests.get).mapN(_.nonEmpty || _.nonEmpty)
                              Stream
                                .eval(
                                  waiting
                                    .flatMap(w =>
                                      queue.giveBack.uncancelable >> failInFlight(failure) >> ended.complete(()) >> usage.get.tupleRight(w)
                                    )
                                )
                                .flatMap {
                                  case _ if failure == ConnectionReset =>
                                    Stream.exec(
                                      log.info(s"Connection to $address closed to stop a command waiting on it") >> nextSend
                                    ) ++ runner(failures, last, waits, Some(address))
                                  case (Usage.Idle, _)         => Stream.exec(idle) ++ runner(failures, last, waits, Some(address))
                                  case (Usage.Answered, false) => Stream.exec(idle) ++ runner(0, last, 0, Some(address))
                                  case (reached, _)            =>
                                    log.errorS(s"Connection to $address failed", failure) >>
                                      (if (reached == Usage.Answered) runner(0, Some(failure), 0)
                                       else runner(failures + 1, Some(failure), waits))
                                }
                            }
                        }
                      }

                // once the connection has ended, nothing takes from the queue, so a send queued after it fails at once, whether it came
                // before the queue was emptied or after, with the reason the client stopped. A full queue is waited on until the batch's time
                // is up: then the batch isn't queued, it expires, and its requests are answered
                val queueing: Batch[F] => F[Unit] = { batch =>
                  queue.tryOffer(batch).flatMap { queued =>
                    if (queued) Concurrent[F].unit
                    else
                      until(queue.offer(batch).as(true), batch.due, Concurrent[F].pure(false))
                        .flatMap(queued => (batch.expire >> skipped(batch)).unlessA(queued))
                  } >> stopped.get.flatMap(_.traverse_(failQueued))
                }

                val newConnection: Connection[F] = new Connection[F] {
                  override final def run: F[Fiber[F, Throwable, Unit]] =
                    log.debug("Starting connection") >>
                      runner(0, None, 0)
                        .concurrently(Stream.exec(timer))
                        .interruptWhen(termSignal)
                        .compile
                        .drain
                        .attempt
                        .flatMap { r =>
                          // what the last connection had in flight has failed, so a command cancelled while waiting on it can stop
                          val endLast = resetting.get.flatMap(_.traverse_ { case (_, ended) => ended.complete(()).void })
                          val reason  = r.fold(identity, _ => ClientTerminated)
                          log.info(
                            s"Connection terminated: ${r.fold(err => err.getMessage, _ => "No issues")}"
                          ) >> stopped.set(Some(reason)) >> failInFlight(reason) >> endLast >> failQueued(reason)
                        }
                        .start

                  override final def invalidations: Stream[F, Either[Unreadable, Invalidation]] = notices.stream
                  override final def trackingStops: Stream[F, TrackingRefused]                  = notices.stopping

                  override final def offer(batch: Batch[F]): F[Unit] = queueing(batch)

                  // the address picked last, which a connection made again to the same address doesn't move on from
                  override final def current: F[Option[RedisAddress]] =
                    (connections.get, nextIndex.get).mapN { (made, next) =>
                      if (made == 0L) None else Some(addresses((next - 1 + addresses.size) % addresses.size))
                    }

                  override final def shutdown: F[Unit] =
                    log.debug("Shutting down connection") >>
                      termSignal.complete(().asRight) >>
                      log.debug("Shutdown complete")

                  override final def send[In <: Tuple, Out <: Tuple](
                      in: In,
                      timeout: FiniteDuration
                  )(implicit handler: Handler.Aux[F, Env[F], In, Out]): F[Out] =
                    handler(queueing -> timeout, in)

                  // cancelled once the connection has sent it, the command is still waiting on the server, holding the connection, so the
                  // connection is closed, unless the reply came in the meantime. Cancelling ends once it's closed, so that the next command
                  // doesn't go on it
                  override final def sendForever[A](protocol: Protocol[A]): F[Maybe[A]] =
                    (Deferred[F, Maybe[A]], Claim[F]).flatMapN { (reply, claim) =>
                      val request = Request[F, A](protocol, reply.complete(_).void)
                      (queueing(Batch(Vector(request), claim, never, never)) >> reply.get).onCancel {
                        // the connection is read before the reply: a connection fails what's waiting on it before the next one takes its
                        // place, so if it's already the next one, the reply has come, and that one isn't closed for nothing
                        claim.giveUp.flatMap { unsent =>
                          (resetting.get, reply.tryGet)
                            .flatMapN { (current, replied) =>
                              current.traverse_ { case (reset, ended) => reset.complete(()) >> ended.get }.whenA(replied.isEmpty)
                            }
                            .unlessA(unsent)
                        }
                      }
                    }
                }

                Resource
                  .make(newConnection.run.map(newConnection -> _)) { case (conn, fib) =>
                    conn.shutdown >> fib.joinWith(Temporal[F].unit)
                  }
                  .map { case (conn, _) => conn }
            }
        }
      }
  }
}
