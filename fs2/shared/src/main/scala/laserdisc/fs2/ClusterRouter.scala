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

import cats.effect.Async
import cats.effect.kernel.{Deferred, Ref, Resource}
import cats.effect.std.Supervisor
import cats.effect.syntax.all.*
import cats.syntax.all.*
import laserdisc.fs2.RedisClient.impl.Connection
import laserdisc.protocol.{ClusterP, RESPRead, Routing}
import laserdisc.protocol.Routing.Keys
import log.effect.fs2.LogSelector

import scala.concurrent.duration.*

// what a client sends its batches to: the connection, for a server on its own, or, for a cluster, the router, which sends each request to
// the master that serves its keys' slot, and again where the cluster says when the slot has moved. The first batch finds out which
private[fs2] object ClusterRouter {
  // how many times a command is sent again where the cluster says, before its caller gets the last redirection as its reply
  private final val MaxRedirections = 5

  // how long a command waits to be sent again when the cluster can't run it while its slot moves
  private final val TryAgainAfter = 100.millis

  // the master that serves each slot, by its address, or none, as when the cluster lost a slot's master: any master then gets the command
  // and says what's wrong
  final case class Topology(owners: Vector[Option[RedisAddress]]) {
    def moved(slot: Int, to: RedisAddress): Topology = Topology(owners.updated(slot, Some(to)))
    def any: Option[RedisAddress]                    = owners.collectFirst { case Some(address) => address }
  }

  // the masters of CLUSTER SLOTS by the slots they serve: one announced with no host is on the host the client was given
  def topology(slots: ClusterP.Slots6_2, fallbackHost: Host): Topology = {
    val owners = Array.fill[Option[RedisAddress]](Routing.Slots)(None)
    slots.slots.foreach { case (range, info) =>
      val host = info.master.host.filter(h => h.nonEmpty && h != "?").fold(Option(fallbackHost))(Host.from(_).toOption)
      host.foreach { h =>
        (range.from.value to range.to.value).foreach(owners(_) = Some(RedisAddress(h, info.master.port)))
      }
    }
    Topology(owners.toVector)
  }

  // where the cluster says a command goes instead: the master that now serves its slot, a node to ask once while the slot moves, or the
  // same node again in a moment
  sealed trait Redirection
  object Redirection {
    final case class Moved(slot: Int, to: RedisAddress) extends Redirection
    final case class Ask(to: RedisAddress)              extends Redirection
    case object TryAgain                                extends Redirection

    // MOVED 3999 127.0.0.1:6381 or ASK 3999 127.0.0.1:6381, with no host when it's from, that of the node that replied, and an IPv6 host
    // with colons of its own
    def of(error: Err, from: Host): Option[Redirection] = {
      def number(s: String): Option[Int] =
        if (s.nonEmpty && s.length <= 9 && s.forall(c => c >= '0' && c <= '9')) Some(s.toInt) else None
      def address(endpoint: String): Option[RedisAddress] = {
        val colon = endpoint.lastIndexOf(':')
        for {
          _    <- Option(colon).filter(_ >= 0)
          port <- number(endpoint.substring(colon + 1)).flatMap(Port.from(_).toOption)
          host <- if (colon == 0) Some(from) else Host.from(endpoint.substring(0, colon)).toOption
        } yield RedisAddress(host, port)
      }
      error.message.split(' ').toList match {
        case "MOVED" :: slot :: endpoint :: Nil => (number(slot), address(endpoint)).mapN(Moved(_, _))
        case "ASK" :: _ :: endpoint :: Nil      => address(endpoint).map(Ask(_))
        case "TRYAGAIN" :: _                    => Some(TryAgain)
        case _                                  => None
      }
    }
  }

  private sealed trait Mode
  private object Mode {
    case object Unknown                            extends Mode
    case object Standalone                         extends Mode
    final case class Clustered(topology: Topology) extends Mode
  }

  def apply[F[_]](
      seed: Connection[F],
      open: RedisAddress => Resource[F, Connection[F]],
      mode: ClusterMode,
      fallbackHost: Host,
      speaking: RESPVersion
  )(implicit F: Async[F], logSelector: LogSelector[F]): Resource[F, Batch[F] => F[Unit]] =
    mode match {
      case ClusterMode.Standalone => Resource.pure(seed.offer)
      case _                      =>
        for {
          supervisor <- Supervisor[F]
          releases   <- Resource.make(Ref.of[F, List[F[Unit]]](Nil))(_.get.flatMap(_.sequence_))
          state      <- Resource.eval(
            (
              Ref.of[F, Map[RedisAddress, Deferred[F, Either[Throwable, Connection[F]]]]](Map.empty),
              Ref.of[F, Mode](Mode.Unknown),
              Ref.of[F, Option[Deferred[F, Either[Throwable, Mode]]]](None),
              Ref.of[F, Map[String, Option[Routing.Finder]]](Map.empty),
              Ref.of[F, Boolean](false)
            ).tupled
          )
        } yield {
          val (nodes, known, detecting, finders, refreshing) = state
          new Router(seed, open, mode, fallbackHost, speaking, supervisor, releases, nodes, known, detecting, finders, refreshing).offer
        }
    }

  private final class Router[F[_]](
      seed: Connection[F],
      open: RedisAddress => Resource[F, Connection[F]],
      mode: ClusterMode,
      fallbackHost: Host,
      speaking: RESPVersion,
      supervisor: Supervisor[F],
      releases: Ref[F, List[F[Unit]]],
      nodes: Ref[F, Map[RedisAddress, Deferred[F, Either[Throwable, Connection[F]]]]],
      known: Ref[F, Mode],
      detecting: Ref[F, Option[Deferred[F, Either[Throwable, Mode]]]],
      finders: Ref[F, Map[String, Option[Routing.Finder]]],
      refreshing: Ref[F, Boolean]
  )(implicit F: Async[F], logSelector: LogSelector[F]) {
    private val log = logSelector.log

    def offer(batch: Batch[F]): F[Unit] =
      modeFor(batch.timeout).flatMap {
        case Right(Mode.Clustered(topology)) => route(topology, batch)
        case Right(_)                        => seed.offer(batch)
        case Left(error)                     => batch.requests.traverse_(_.callback(Left(error)))
      }

    // a command for the router itself, sent on the connection the client was opened with, which can be to any node
    private def ask[A](protocol: Protocol[A], timeout: FiniteDuration): F[Maybe[A]] =
      (Deferred[F, Maybe[A]], Claim[F]).flatMapN { (reply, claim) =>
        seed.offer(Batch(Vector(Request[F, A](protocol, reply.complete(_).void)), claim, timeout)) >> reply.get
      }

    // what the server is, found out once: by the batches that come while it's found out too, and again by the next one when it couldn't
    // be, as when no server could be reached. It's found out apart from the batch, so that the batch's caller giving up doesn't stop it
    private def modeFor(timeout: FiniteDuration): F[Either[Throwable, Mode]] =
      known.get.flatMap {
        case Mode.Unknown =>
          Deferred[F, Either[Throwable, Mode]].flatMap { found =>
            detecting.modify {
              case Some(running) => Some(running) -> running.get
              case None          =>
                val finding = detect(timeout).attempt.map(_.flatten).flatMap(found.complete) >> detecting.set(None)
                Some(found) -> (supervisor.supervise(finding) >> found.get)
            }.flatten
          }
        case mode => F.pure(Right(mode))
      }

    private def detect(timeout: FiniteDuration): F[Either[Throwable, Mode]] =
      ask(redis_6_2.cluster.slots, timeout).flatMap {
        case Right(slots) =>
          val clustered = Mode.Clustered(topology(slots, fallbackHost))
          val told      = log.info("The server runs as a cluster: commands go to the masters that serve their keys")
          (known.set(clustered) >> told).as(Right(clustered))
        // a refusal for now, as while the server loads its data, says nothing of what it is: the next batch asks again
        case Left(refused: Err) if RedisClient.impl.refusedForNow(refused) => F.pure(Left(refused))
        case Left(refused: Err) if mode == ClusterMode.Detect              =>
          (known.set(Mode.Standalone) >> log.info(s"The server doesn't run as a cluster: ${refused.message}")).as(Right(Mode.Standalone))
        case Left(refused: Err) => F.pure(Left(NotACluster(refused.message)))
        case Left(other)        => F.pure(Left(other))
      }

    // the slots again, after a command was moved, one refresh at a time
    private def refresh: F[Unit] =
      refreshing.getAndSet(true).flatMap { running =>
        val refreshed = ask(redis_6_2.cluster.slots, 30.seconds).flatMap {
          case Right(slots) => known.set(Mode.Clustered(topology(slots, fallbackHost)))
          case Left(error)  => log.warn(s"The cluster's slots couldn't be read again: ${error.getMessage}")
        }
        supervisor.supervise(refreshed.guarantee(refreshing.set(false))).void.unlessA(running)
      }

    private def moved(slot: Int, to: RedisAddress): F[Unit] =
      known.update {
        case Mode.Clustered(topology) => Mode.Clustered(topology.moved(slot, to))
        case other                    => other
      } >> refresh

    // the connection to a node, opened by the first send to it
    private def node(address: RedisAddress): F[Connection[F]] =
      Deferred[F, Either[Throwable, Connection[F]]].flatMap { opened =>
        nodes
          .modify { all =>
            all.get(address) match {
              case Some(opening) => all -> opening.get
              case None          =>
                val opening = F.uncancelable { _ =>
                  open(address).allocated.attempt.flatMap {
                    case Right((connection, release)) =>
                      releases
                        .update(release :: _) >> opened.complete(Right(connection)).as(Right(connection): Either[Throwable, Connection[F]])
                    case Left(error) =>
                      nodes.update(_ - address) >> opened.complete(Left(error)).as(Left(error): Either[Throwable, Connection[F]])
                  }
                }
                all.updated(address, opened) -> opening
            }
          }
          .flatten
          .rethrow
      }

    // the words of each command a request sends: a transaction's, between its MULTI and its EXEC
    private def commandsOf(request: Request[F]): List[IndexedSeq[Bulk]] = {
      val frames   = request.protocol.frames.toList
      val commands = request.protocol match {
        case _: Protocol.Multi[?] => frames.drop(1).dropRight(1)
        case _                    => frames
      }
      commands.map {
        case Arr(elements) => elements.collect { case word: Bulk => word }.toIndexedSeq
        case _             => IndexedSeq.empty
      }
    }

    private def nameOf(words: IndexedSeq[Bulk]): Option[String] = words.headOption.map(word => Ascii.upper(word.value))

    // what the server says of the commands the client hasn't asked about yet. A server that refuses, as to a user who can't run COMMAND,
    // isn't asked again: those commands go to any master, which sends them on where they belong
    private def lookUp(commands: List[IndexedSeq[Bulk]], timeout: FiniteDuration): F[Unit] =
      finders.get.flatMap { found =>
        val names = commands.flatMap(nameOf).distinct.filterNot(found.contains)
        if (names.isEmpty) F.unit
        else
          ask(Protocol("COMMAND", "INFO" :: names).as(using RESPRead.raw), timeout).flatMap {
            case Right(reply) =>
              Routing.finders(reply, speaking) match {
                case Right(each) => finders.update(_ ++ names.zip(each))
                case Left(error) =>
                  log.warn(s"COMMAND INFO couldn't be read, so these commands go to any master: ${error.getMessage}") >>
                    finders.update(_ ++ names.map(_ -> Option.empty[Routing.Finder]))
              }
            case Left(refused: Err) =>
              log.warn(s"COMMAND INFO was refused, so these commands go to any master: ${refused.message}") >>
                finders.update(_ ++ names.map(_ -> Option.empty[Routing.Finder]))
            case Left(_) => F.unit
          }
      }

    private def keysOf(found: Map[String, Option[Routing.Finder]], words: IndexedSeq[Bulk], timeout: FiniteDuration): F[Keys] =
      nameOf(words).flatMap(found.get).flatten.fold(F.pure[Keys](Keys.Empty)) { finder =>
        finder(words) match {
          case Keys.AskServer =>
            val asked: Seq[Bulk] = Bulk("GETKEYS") +: words
            ask(Protocol("COMMAND", asked).as(using RESPRead.raw), timeout).map {
              case Right(Arr(keys)) =>
                keys.collect { case key: Bulk => key } match {
                  case Nil  => Keys.Empty
                  case some => Keys.All(some)
                }
              case _ => Keys.Empty
            }
          case keys => F.pure(keys)
        }
      }

    // the master serving the slot of the request's keys, or any master for a request with no keys, or the node the client was opened with
    // when none serves a slot yet, as a node that hasn't joined a cluster: a request whose keys are all known and in different slots isn't
    // sent
    private def target(
        topology: Topology,
        found: Map[String, Option[Routing.Finder]],
        request: Request[F],
        timeout: FiniteDuration
    ): F[Either[Throwable, Option[RedisAddress]]] = {
      val commands = commandsOf(request)
      commands.traverse(keysOf(found, _, timeout)).map { each =>
        val complete = each.forall {
          case Keys.All(_) | Keys.Empty => true
          case _                        => false
        }
        val slots = each
          .flatMap {
            case Keys.All(keys)  => keys
            case Keys.First(key) => List(key)
            case _               => Nil
          }
          .map(key => Routing.slot(key.bytes))
          .distinct
        val name = commands.flatMap(_.headOption).headOption.fold("")(_.value)
        if (complete && slots.size > 1) Left(CrossSlotRefused(name, slots))
        else Right(slots.headOption.flatMap(topology.owners(_)).orElse(topology.any))
      }
    }

    // the requests of a batch, each to the master serving its slot, in their order: the batch's claim is shared by its parts
    private def route(topology: Topology, batch: Batch[F]): F[Unit] = {
      val requests = batch.requests.toList
      lookUp(requests.flatMap(commandsOf), batch.timeout) >> finders.get
        .flatMap { found =>
          requests.traverse(request => target(topology, found, request, batch.timeout).map(request -> _))
        }
        .flatMap { targeted =>
          val byNode = targeted.foldLeft(Vector.empty[(Option[RedisAddress], Vector[Request[F]])]) {
            case (parts, (_, Left(_)))              => parts
            case (parts, (request, Right(address))) =>
              parts.indexWhere(_._1 == address) match {
                case -1 => parts :+ (address -> Vector(redirecting(request, address, 0, batch)))
                case at => parts.updated(at, address -> (parts(at)._2 :+ redirecting(request, address, 0, batch)))
              }
          }
          targeted.traverse_ {
            case (request, Left(refused)) => request.callback(Left(refused))
            case _                        => F.unit
          } >> byNode.traverse_ { case (address, part) => send(address, part, batch) }
        }
    }

    // to a master, or to the node the client was opened with
    private def send(address: Option[RedisAddress], requests: Vector[Request[F]], batch: Batch[F]): F[Unit] =
      address.fold(F.pure(seed))(node).attempt.flatMap {
        case Right(connection) => batch.claim.another.flatMap(part => connection.offer(Batch(requests, part, batch.timeout)))
        case Left(error)       => requests.traverse_(_.callback(Left(error)))
      }

    // a request whose reply says it goes elsewhere is sent there, as part of the same send, without its caller hearing of it: after a
    // MOVED, to the master that serves the slot now, which the client goes on using; after an ASK, to the node importing the slot, with
    // ASKING before it; after a TRYAGAIN, to the same node a moment later
    private def redirecting(request: Request[F], at: Option[RedisAddress], redirections: Int, batch: Batch[F]): Request[F] =
      Request[F, request.A](
        request.protocol,
        {
          case Left(error: Err) if redirections < MaxRedirections =>
            def again(to: Option[RedisAddress], asking: Boolean, after: FiniteDuration): F[Unit] = {
              val asked  = Request[F, RESP](Protocol("ASKING", EmptyTuple).as(using RESPRead.raw), _ => F.unit)
              val resend = redirecting(request, to, redirections + 1, batch)
              val sent   =
                F.sleep(after).whenA(after > Duration.Zero) >> send(to, if (asking) Vector(asked, resend) else Vector(resend), batch)
              supervisor.supervise(sent.handleErrorWith(e => request.callback(Left(e)))).void
            }
            Redirection.of(error, at.fold(fallbackHost)(_.host)) match {
              case Some(Redirection.Moved(slot, to)) => moved(slot, to) >> again(Some(to), asking = false, Duration.Zero)
              case Some(Redirection.Ask(to))         => again(Some(to), asking = true, Duration.Zero)
              case Some(Redirection.TryAgain)        => again(at, asking = false, TryAgainAfter)
              case None                              => request.callback(Left(error))
            }
          case reply => request.callback(reply)
        }
      )
  }
}
