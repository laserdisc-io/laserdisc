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
import cats.effect.kernel.{Deferred, Ref, Resource, Unique}
import cats.effect.std.Supervisor
import cats.effect.syntax.all.*
import cats.syntax.all.*
import laserdisc.fs2.RedisClient.impl.Connection
import laserdisc.protocol.{ClusterP, RESPRead, Routing}
import laserdisc.protocol.Routing.Keys
import log.effect.fs2.LogSelector

import java.util.concurrent.TimeoutException
import scala.concurrent.duration.*

// what a client sends its batches to: the connection, for a server on its own, or, for a cluster, the router, which sends each request to
// the primary that serves its keys' slot, and again where the cluster says when the slot has moved. The first batch finds out which
private[fs2] object ClusterRouter {
  // how many times a command is sent again where the cluster says, before its caller gets the last redirection as its reply
  private[fs2] final val MaxRedirections = 5

  // the commands that can set every connection of a client, as CLIENT SETNAME
  private final val SetEveryConnection = Set("CLIENT", "READONLY", "READWRITE")

  // a command's name, upper-cased, and the words it's sent as, its name first
  private final case class Words(name: Option[String], words: IndexedSeq[Bulk])
  private object Words {
    def of(frame: RESP): Words = frame match {
      case Arr(elements) =>
        val words = elements.collect { case word: Bulk => word }.toIndexedSeq
        Words(words.headOption.map(word => Ascii.upper(word.value)), words)
      case _ => Words(None, IndexedSeq.empty)
    }
  }

  // how long a command waits to be sent again when the cluster can't run it while its slot moves
  private final val TryAgainAfter = 100.millis

  // how long after the slots were last read they can be read again: while a primary fails over, every command to it asks for them
  private final val MinBetweenRefreshes = 1.second

  // the primary that serves each slot, by its address, or none, as when the cluster lost a slot's primary: any primary then gets the command
  // and says what's wrong. Each slot's replicas, the replicas of its primary, can run the commands that only read, and every replica is
  // another node to read the slots from
  final case class Topology(
      owners: Vector[Option[RedisAddress]],
      replicasOf: Vector[Vector[RedisAddress]],
      replicas: Vector[RedisAddress]
  ) {
    // the slot's replicas are of its primary before, which the next reading of the slots says again
    def moved(slot: Int, to: RedisAddress): Topology =
      copy(owners = owners.updated(slot, Some(to)), replicasOf = replicasOf.updated(slot, Vector.empty))
    def any: Option[RedisAddress] = owners.collectFirst { case Some(address) => address }
    // every node, the primaries first, in the order of their slots
    def nodes: Vector[RedisAddress] = (owners.flatten ++ replicas).distinct
  }

  // the nodes of CLUSTER SLOTS, the primaries by the slots they serve: one announced with no host is on the host the client was given
  def topology(slots: ClusterP.Slots6_2, fallbackHost: Host): Topology = {
    def addressOf(node: ClusterP.SlotNode6_2): Option[RedisAddress] =
      node.host.filter(h => h.nonEmpty && h != "?").fold(Option(fallbackHost))(Host.from(_).toOption).map(RedisAddress(_, node.port))
    val owners     = Array.fill[Option[RedisAddress]](Routing.Slots)(None)
    val replicasOf = Array.fill[Vector[RedisAddress]](Routing.Slots)(Vector.empty)
    slots.slots.foreach { case (range, info) =>
      addressOf(info.primary).foreach { address =>
        val replicas = info.replicas.flatMap(addressOf).toVector
        (range.from.value to range.to.value).foreach { slot =>
          owners(slot) = Some(address)
          replicasOf(slot) = replicas
        }
      }
    }
    Topology(owners.toVector, replicasOf.toVector, slots.slots.values.toVector.flatMap(_.replicas.flatMap(addressOf)).distinct)
  }

  // where the cluster says a command goes instead: the primary that now serves its slot, a node to ask once while the slot moves, or the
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

  // where a request goes, and whether it's sent on where the cluster says, and the slot of its keys, when it has some
  private final case class Target(address: Option[RedisAddress], follows: Boolean, slot: Option[Int])

  // keys watched for a transaction: their slot, the node the watch went to, none for the one the client was opened with, and once that node
  // has left the cluster, which ended the watch, what the transaction after it fails with
  private final case class Watching(slot: Int, at: Option[RedisAddress], lost: Option[WatchLost])

  // what COMMAND INFO said of the commands asked about, None for one the server doesn't have, and why it couldn't say, when it last failed
  private final case class Described(commands: Map[String, Option[Routing.Command]], failure: Option[String]) {
    // the first of the commands the client knows nothing of, as COMMAND INFO failed when asked about it
    def unknown(names: List[Words]): Option[String] = names.flatMap(_.name).find(!commands.contains(_))
  }

  // what ended a watch, or the transaction a raw MULTI began, before the server replied: the claim of the part it's sent in, and what puts
  // back what it ended, for when it's never sent
  private final case class Ending[F[_]](part: Claim[F], undo: F[Unit])

  // a node's connection, closed once with the client, or before, once the node has left the cluster and the requests on it are answered,
  // and the version of the settings it was opened with
  private final class Opened[F[_]](val connection: Connection[F], val release: F[Unit], val use: Ref[F, Use], val version: Long)

  // what the client's connections are set to, which a connection opened later is set to first, how many times that has changed, and the
  // connections opening: true for one opened with the settings as they are, about to be used
  private final case class Settings[F[_]](
      kept: RedisClient.impl.Kept,
      version: Long,
      opening: Map[Deferred[F, Either[Throwable, Opened[F]]], Boolean]
  )

  // how many requests the router has on a node's connection, and whether it closes once they're answered
  private sealed trait Use
  private object Use {
    final case class Active(requests: Int)  extends Use
    final case class Leaving(requests: Int) extends Use
    case object Closed                      extends Use
  }

  private sealed trait Mode
  private object Mode {
    case object Unknown                            extends Mode
    case object Standalone                         extends Mode
    final case class Clustered(topology: Topology) extends Mode
  }

  // what a client sends its batches through, and asks for the primaries and for a node
  trait Nodes[F[_]] {
    def offer(batch: Batch[F]): F[Unit]
    def primaries: F[List[RedisAddress]]
    def node(address: RedisAddress): Batch[F] => F[Unit]
    // a command that waits for as long as it takes, on the connection to the node it goes to
    def forever[A](protocol: Protocol[A]): F[Maybe[A]]
    // how many nodes' connections are left to close with the client, for tests
    private[fs2] def toClose: F[Int]
  }

  def apply[F[_]](
      seed: Connection[F],
      open: (RedisAddress, RedisClient.impl.Kept) => Resource[F, Connection[F]],
      mode: ClusterMode,
      fallbackHost: Host,
      speaking: RESPVersion
  )(implicit F: Async[F], logSelector: LogSelector[F]): Resource[F, Nodes[F]] = {
    val (every, readFrom) = mode match {
      case ClusterMode.Detect(refreshSlotsEvery, readFrom)  => refreshSlotsEvery -> readFrom
      case ClusterMode.Cluster(refreshSlotsEvery, readFrom) => refreshSlotsEvery -> readFrom
      case ClusterMode.Standalone                           => None              -> ReadFrom.Primary
    }
    for {
      // the connections are closed after the supervisor stops, which waits for those still opening, so that they're closed too
      releases   <- Resource.make(Ref.of[F, Map[Unique.Token, F[Unit]]](Map.empty))(_.get.flatMap(_.values.toList.sequence_))
      supervisor <- Supervisor[F]
      state      <- Resource.eval(
        (
          Ref.of[F, Map[RedisAddress, Deferred[F, Either[Throwable, Opened[F]]]]](Map.empty),
          Ref.of[F, Mode](if (mode == ClusterMode.Standalone) Mode.Standalone else Mode.Unknown),
          Ref.of[F, Option[Deferred[F, Either[Throwable, Mode]]]](None),
          Ref.of[F, Described](Described(Map.empty, None)),
          Ref.of[F, Refreshes[F]](Refreshes(None, None)),
          Ref.of[F, Option[Watching]](None),
          Ref.of[F, Option[Option[RedisAddress]]](None),
          Ref.of[F, Map[Unique.Token, Ending[F]]](Map.empty),
          // a replica runs the commands that only read only on a connection that sent READONLY
          Ref.of[F, Settings[F]](
            Settings(
              if (readFrom == ReadFrom.Replica) RedisClient.impl.Kept.after(List("READONLY"), Some(Str("OK")))(RedisClient.impl.Kept.none)
              else RedisClient.impl.Kept.none,
              0L,
              Map.empty
            )
          ),
          Ref.of[F, Int](0),
          Deferred[F, Unit].flatTap(_.complete(())).flatMap(Ref.of[F, Deferred[F, Unit]](_))
        ).tupled
      )
      router = {
        val (nodes, known, detecting, described, refreshes, watched, typed, endings, settings, turns, lastRedirected) = state
        new Router(
          seed,
          open,
          mode,
          readFrom,
          fallbackHost,
          speaking,
          supervisor,
          releases,
          nodes,
          known,
          detecting,
          described,
          refreshes,
          watched,
          typed,
          endings,
          settings,
          turns,
          lastRedirected
        )
      }
      // the slots read again every refreshSlotsEvery, stopped before the connections close
      _ <- every.fold(Resource.unit[F])(every => (F.sleep(every) >> router.refreshed).foreverM[Unit].background.void)
    } yield router
  }

  // the reading of the slots that's to come or under way, which those who asked for it wait for, and when the last one began
  private final case class Refreshes[F[_]](pending: Option[Deferred[F, Unit]], lastBegan: Option[FiniteDuration])

  private final class Router[F[_]](
      seed: Connection[F],
      open: (RedisAddress, RedisClient.impl.Kept) => Resource[F, Connection[F]],
      mode: ClusterMode,
      readFrom: ReadFrom,
      fallbackHost: Host,
      speaking: RESPVersion,
      supervisor: Supervisor[F],
      releases: Ref[F, Map[Unique.Token, F[Unit]]],
      nodes: Ref[F, Map[RedisAddress, Deferred[F, Either[Throwable, Opened[F]]]]],
      known: Ref[F, Mode],
      detecting: Ref[F, Option[Deferred[F, Either[Throwable, Mode]]]],
      described: Ref[F, Described],
      refreshes: Ref[F, Refreshes[F]],
      // the keys watched, until a transaction, UNWATCH, EXEC, DISCARD or RESET ends the watch
      watched: Ref[F, Option[Watching]],
      // where a MULTI typed as a plain command went, until EXEC, DISCARD or RESET ends its transaction
      typed: Ref[F, Option[Option[RedisAddress]]],
      // what ended a watch or a raw MULTI's transaction and isn't settled yet: it may still be sent
      endings: Ref[F, Map[Unique.Token, Ending[F]]],
      // what the client's connections were set to, as their name or tracking, which a connection opened later is set to first
      settings: Ref[F, Settings[F]],
      // which of a slot's replicas the next command that only reads goes to
      turns: Ref[F, Int],
      // done once the last request redirected is on its way to where it was redirected
      lastRedirected: Ref[F, Deferred[F, Unit]]
  )(implicit F: Async[F], logSelector: LogSelector[F])
      extends Nodes[F] {
    private val log = logSelector.log

    // what a request ended, each with what puts it back
    private type Ends = Vector[(Unique.Token, F[Unit])]
    private val nothingEnded: Ends = Vector.empty

    override private[fs2] def toClose: F[Int] = releases.get.map(_.size)

    // the primaries serving slots, in the order of the slots, or for a server on its own, the one the client is connected to
    override def primaries: F[List[RedisAddress]] =
      dueIn(30.seconds).flatMap(modeFor).flatMap {
        case Right(Mode.Clustered(topology)) => F.pure(topology.owners.flatten.distinct.toList)
        case Right(_)                        => seed.current.map(_.toList)
        case Left(error)                     => F.raiseError(error)
      }

    // only to the node at address, as it is: not routed, nor sent on elsewhere
    override def node(address: RedisAddress): Batch[F] => F[Unit] =
      batch => send(Some(address), batch.requests, batch)

    // a command that waits for as long as it takes goes where any other goes, and again where the cluster says, on that node's connection,
    // which is closed when the command is cancelled once sent. ASKING goes before it in that connection's queue, which a dedicated client
    // sends nothing else to meanwhile
    override def forever[A](protocol: Protocol[A]): F[Maybe[A]] = {
      val routing  = Request[F, A](protocol, _ => F.unit)
      val commands = commandsOf(routing)
      dueIn(30.seconds).flatMap { due =>
        modeFor(due).flatMap {
          case Right(Mode.Clustered(topology)) =>
            lookUp(commands, due) >> described.get.flatMap(target(topology, _, routing, commands, due, replicas = false)).flatMap {
              case Right(Target(address, _, slot)) =>
                uncovered(topology, slot) >> foreverOn(address, slot, protocol, 0, asking = false)
              case Left(refused) => F.pure(Left(refused))
            }
          case Right(_)    => seed.sendForever(protocol)
          case Left(error) => F.pure(Left(error))
        }
      }
    }

    private def foreverOn[A](
        address: Option[RedisAddress],
        slot: Option[Int],
        protocol: Protocol[A],
        redirections: Int,
        asking: Boolean
    ): F[Maybe[A]] = {
      def on(connection: Connection[F]): F[Maybe[A]] = {
        val asked = (Claim[F], dueIn(30.seconds)).flatMapN { (claim, due) =>
          val request = Request[F, RESP](Protocol("ASKING", EmptyTuple).as(using RESPRead.raw), _ => F.unit)
          connection.offer(Batch(Vector(request), claim, 30.seconds, due))
        }
        asked.whenA(asking) >> connection.sendForever(protocol)
      }
      val sent = address match {
        case None     => on(seed)
        case Some(at) => entered(at, 1).flatMap(opened => on(opened.connection).flatTap(noticed).guarantee(exit(opened)))
      }
      sent.attempt.map(_.flatten).flatMap {
        case Left(error: Err) if redirections < MaxRedirections =>
          Redirection.of(error, address.fold(fallbackHost)(_.host)) match {
            case Some(Redirection.Moved(movedSlot, to)) =>
              moved(movedSlot, to) >> foreverOn(Some(to), slot, protocol, redirections + 1, asking = false)
            case Some(Redirection.Ask(to))  => foreverOn(Some(to), slot, protocol, redirections + 1, asking = true)
            case Some(Redirection.TryAgain) =>
              F.sleep(TryAgainAfter) >> foreverOn(address, slot, protocol, redirections + 1, asking = false)
            case None => F.pure(Left(error))
          }
        case Left(unavailable: ServerUnavailable) if redirections < MaxRedirections =>
          servedAfterRefresh(slot, address).flatMap {
            case Some(to) => foreverOn(Some(to), slot, protocol, redirections + 1, asking = false)
            case None     => F.pure(Left(unavailable))
          }
        case reply => F.pure(reply)
      }
    }

    override def offer(batch: Batch[F]): F[Unit] =
      modeFor(batch.due).flatMap {
        case Right(Mode.Clustered(topology)) => route(topology, batch)
        case Right(_)                        => seed.offer(batch)
        case Left(error)                     => batch.requests.traverse_(failed(batch, _, error))
      }

    // a request the router can't send fails, unless the send's time ran out while the router waited: then the send expires, as when
    // a connection finds it overdue
    private def failed(batch: Batch[F], request: Request[F], error: Throwable): F[Unit] = error match {
      case _: RequestTimedOut[?] => batch.expire
      case _                     => request.callback(Left(error))
    }

    // a command for the router itself, sent on the connection the client was opened with, which can be to any node
    private def ask[A](protocol: Protocol[A], due: FiniteDuration): F[Maybe[A]] = askAt(None, protocol, due)

    // a command for the router itself, sent to the node at an address, or on the connection the client was opened with, by due, a time of
    // the monotonic clock: once it's passed, the command times out, and it isn't sent if it hasn't been yet
    private def askAt[A](at: Option[RedisAddress], protocol: Protocol[A], due: FiniteDuration): F[Maybe[A]] =
      (Deferred[F, Maybe[A]], Claim[F], F.monotonic).flatMapN { (reply, claim, now) =>
        val timedOut: Maybe[A] = Left(RequestTimedOut(protocol))
        if (now >= due) F.pure(timedOut)
        else {
          val request                             = Request[F, A](protocol, reply.complete(_).void)
          def batch(requests: Vector[Request[F]]) = Batch(requests, claim, due - now, due)
          val sent                                = at match {
            case None          => seed.offer(batch(Vector(request)))
            case Some(address) =>
              entered(address, 1, due).flatMap(opened => opened.connection.offer(batch(tracked(opened, Vector(request)))))
          }
          sent.attempt.flatMap {
            case Right(_)    => RedisClient.impl.until(reply.get, due, claim.giveUp.as(timedOut))
            case Left(error) => F.pure(Left(error))
          }
        }
      }

    // when a command given timeout from now is due, on the monotonic clock
    private def dueIn(timeout: FiniteDuration): F[FiniteDuration] = F.monotonic.map(RedisClient.impl.dueBy(_, timeout))

    // what d holds, waiting for it until due, a time of the monotonic clock, after which it's orElse: a wait only when it isn't there yet
    private def waitFor[A](d: Deferred[F, A], due: FiniteDuration, orElse: =>A): F[A] =
      d.tryGet.flatMap(_.fold(RedisClient.impl.until(d.get, due, F.delay(orElse)))(F.pure))

    // what the server is, found out once: by the batches that come while it's found out too, and again by the next one when it couldn't
    // be, as when no server could be reached. It's found out apart from the batch, so that the batch's caller giving up doesn't stop it
    private def modeFor(due: FiniteDuration): F[Either[Throwable, Mode]] =
      known.get.flatMap {
        case Mode.Unknown =>
          def waiting(found: Deferred[F, Either[Throwable, Mode]]) = waitFor(found, due, Left(RequestTimedOut(redis_6_2.cluster.slots)))
          // what's found out is started in the step that says it's under way, and only the wait can be cancelled
          Deferred[F, Either[Throwable, Mode]].flatMap { found =>
            F.uncancelable { poll =>
              detecting.modify {
                case Some(running) => Some(running) -> poll(waiting(running))
                case None          =>
                  val finding = detect(due).attempt.map(_.flatten).flatMap(found.complete) >> detecting.set(None)
                  Some(found) -> (supervisor.supervise(finding) >> poll(waiting(found)))
              }.flatten
            }
          }
        case mode => F.pure(Right(mode))
      }

    private def detect(due: FiniteDuration): F[Either[Throwable, Mode]] =
      ask(redis_6_2.cluster.slots, due).flatMap {
        case Right(slots) =>
          val clustered = Mode.Clustered(topology(slots, fallbackHost))
          val told      = log.info("The server runs as a cluster: commands go to the primaries that serve their keys")
          (known.set(clustered) >> told).as(Right(clustered))
        // a refusal for now, as while the server loads its data, says nothing of what it is: the next batch asks again
        case Left(refused: Err) if RedisClient.impl.refusedForNow(refused) => F.pure(Left(refused))
        // a user who can't run CLUSTER SLOTS can't tell: the server is taken as one on its own, and the log says why
        case Left(refused: Err) if mode.isInstanceOf[ClusterMode.Detect] =>
          val told =
            if (refused.message.startsWith("NOPERM "))
              log.warn(
                s"CLUSTER SLOTS was refused, so commands go to the server given, as if it didn't run as a cluster. If it does, let the user run CLUSTER SLOTS: ${refused.message}"
              )
            else log.info(s"The server doesn't run as a cluster: ${refused.message}")
          (known.set(Mode.Standalone) >> told).as(Right(Mode.Standalone))
        case Left(refused: Err) => F.pure(Left(NotACluster(refused.message)))
        case Left(other)        => F.pure(Left(other))
      }

    // the slots read again, as every refreshSlotsEvery: one that fails is in the log, and the next is read as planned
    def refreshed: F[Unit] = refresh.flatten.handleErrorWith(e => log.warn(s"The cluster's slots couldn't be read again: ${e.getMessage}"))

    // the slots read again, at least MinBetweenRefreshes after they last began to be, once for all who ask meanwhile: what's given waits for
    // the reading to end. A server on its own has no slots to read
    private def refresh: F[F[Unit]] =
      known.get.flatMap {
        case Mode.Clustered(_) =>
          (Deferred[F, Unit], F.monotonic).flatMapN { (done, now) =>
            // the reading is started in the step that says it's under way
            F.uncancelable(_ =>
              refreshes.modify {
                case pending @ Refreshes(Some(running), _) => pending -> F.pure(running.get)
                case Refreshes(None, lastBegan)            =>
                  val begins  = lastBegan.fold(now)(_ + MinBetweenRefreshes).max(now)
                  val reading = F.sleep(begins - now) >> readSlots
                  Refreshes(Some(done), Some(begins)) -> {
                    val ended = refreshes.update(_.copy(pending = None)) >> done.complete(()).void
                    supervisor.supervise(reading.guarantee(ended)).as(done.get)
                  }
              }.flatten
            )
          }
        case _ => F.pure(F.unit)
      }

    // CLUSTER SLOTS from the node the client was opened with, or else from each other node the client knows, the primaries first, until
    // one answers
    private def readSlots: F[Unit] =
      (known.get, seed.current).flatMapN { (mode, seedAt) =>
        val others = mode match {
          case Mode.Clustered(topology) => topology.nodes.toList.filterNot(seedAt.contains)
          case _                        => Nil
        }
        def from(left: List[Option[RedisAddress]], last: Option[Throwable]): F[Unit] =
          left match {
            case Nil =>
              log.warn(s"The cluster's slots couldn't be read again: ${last.fold("no node to ask")(_.getMessage)}")
            case at :: rest =>
              dueIn(30.seconds).flatMap(askAt(at, redis_6_2.cluster.slots, _)).flatMap {
                case Right(slots) => updated(topology(slots, fallbackHost))
                case Left(error)  => from(rest, Some(error))
              }
          }
        from(None :: others.map(Some(_)), None)
      }

    // the slots as read, and the nodes no longer in the cluster dropped: a node's connection closes once what's on it is answered, and a
    // send to that node, as with a client of one node, opens another
    private def updated(now: Topology): F[Unit] =
      known.set(Mode.Clustered(now)) >> nodes
        .modify(all => all.partition { case (address, _) => now.nodes.contains(address) })
        .flatMap(_.toList.traverse_ { case (address, opening) =>
          log.info(s"$address is no longer in the cluster, so its connection closes") >>
            watched
              .update(_.map(watching => if (watching.at.contains(address)) watching.copy(lost = Some(WatchLost(address))) else watching)) >>
            opening.get.flatMap(_.fold(_ => F.unit, leave))
        })

    // a slot no primary serves, as when the cluster lost the slot's primary, until it reads the slots again
    private def uncovered(topology: Topology, slot: Option[Int]): F[Unit] =
      refresh.void.whenA(slot.exists(topology.owners(_).isEmpty))

    // where a request goes after the slots were read again, when a node couldn't be reached: the primary serving its slot, or any primary
    // for one with no keys, when that's another node than the one at, which couldn't be
    private def servedAfterRefresh(slot: Option[Int], at: Option[RedisAddress]): F[Option[RedisAddress]] =
      refresh.flatten >> known.get.map {
        case Mode.Clustered(topology) => slot.flatMap(topology.owners(_)).orElse(topology.any).filterNot(at.contains)
        case _                        => None
      }

    private def moved(slot: Int, to: RedisAddress): F[Unit] =
      known.update {
        case Mode.Clustered(topology) => Mode.Clustered(topology.moved(slot, to))
        case other                    => other
      } >> refresh.void

    // a node that couldn't be reached, or closed the connection or stopped replying, may have failed: the slots are read again, as the
    // cluster may have another primary serve its slots
    private def noticed[A](reply: Maybe[A]): F[Unit] =
      reply match {
        case Left(_: ServerUnavailable | _: ServerTerminatedConnection | _: ServerNotResponding) => refresh.void
        case _                                                                                   => F.unit
      }

    // the connection to a node, opened by the first send to it, apart from the send, which waits for it until due, a time of the monotonic
    // clock
    private def connectionTo(address: RedisAddress, due: FiniteDuration): F[Opened[F]] =
      nodes.get.flatMap(_.get(address).fold(F.pure(Option.empty[Either[Throwable, Opened[F]]]))(_.tryGet)).flatMap {
        case Some(Right(opened)) => F.pure(opened)
        case _                   => opening(address, due)
      }

    // the opening is started in the step that says it's under way, and only the wait can be cancelled
    private def opening(address: RedisAddress, due: FiniteDuration): F[Opened[F]] =
      Deferred[F, Either[Throwable, Opened[F]]].flatMap { opened =>
        F.uncancelable { poll =>
          nodes
            .modify { all =>
              all.get(address) match {
                case Some(opening) => all -> (opening -> F.unit)
                case None          =>
                  // the connection, opened with the settings as they are: when they change meanwhile, it's closed and opened again with
                  // them, so that none misses a change
                  def openedAsSet: F[Either[Throwable, ((Connection[F], F[Unit]), Long)]] =
                    settings.modify(now => now.copy(opening = now.opening.updated(opened, false)) -> now).flatMap { set =>
                      open(address, set.kept).allocated.attempt.flatMap {
                        case Right(allocated) =>
                          settings
                            .modify { now =>
                              if (now.version == set.version) now.copy(opening = now.opening.updated(opened, true)) -> true
                              else now                                                                              -> false
                            }
                            .flatMap(asSet => if (asSet) F.pure(Right(allocated -> set.version)) else allocated._2.attempt >> openedAsSet)
                        case Left(error) => F.pure(Left(error))
                      }
                    }
                  val opening = F.uncancelable { _ =>
                    openedAsSet
                      .flatMap {
                        case Right(((connection, release), version)) =>
                          // a connection closed before the client is no longer closed with it
                          (F.memoize(release), Ref.of[F, Use](Use.Active(0)), F.unique).flatMapN { (once, use, token) =>
                            val node = new Opened(connection, once.guarantee(releases.update(_ - token)), use, version)
                            releases
                              .update(_.updated(token, once)) >> opened.complete(Right(node)).as(Right(node): Either[Throwable, Opened[F]])
                          }
                        case Left(error) =>
                          nodes.update(_ - address) >> opened.complete(Left(error)).as(Left(error): Either[Throwable, Opened[F]])
                      }
                      .guarantee(settings.update(now => now.copy(opening = now.opening - opened)))
                  }
                  all.updated(address, opened) -> (opened -> supervisor.supervise(opening).void)
              }
            }
            .flatMap { case (opening, start) =>
              start >> poll(waitFor(opening, due, Left(new TimeoutException(s"The connection to $address wasn't open in time"))))
            }
        }.rethrow
      }

    // the connection to a node, with count more requests on it: one closed as its node left the cluster is opened again
    private def entered(address: RedisAddress, count: Int, due: FiniteDuration = RedisClient.impl.never): F[Opened[F]] =
      connectionTo(address, due).flatMap { opened =>
        opened.use
          .modify {
            case Use.Active(requests)  => Use.Active(requests + count)  -> true
            case Use.Leaving(requests) => Use.Leaving(requests + count) -> true
            case Use.Closed            => Use.Closed                    -> false
          }
          .ifM(F.pure(opened), entered(address, count, due))
      }

    // a request on a node's connection answered: the connection closes when it was the last one and the node has left the cluster, apart
    // from the request, as the connection waits for its reply to be taken before it closes
    private def exit(opened: Opened[F]): F[Unit] =
      opened.use.modify {
        case Use.Active(requests)  => Use.Active(requests - 1)  -> F.unit
        case Use.Leaving(1)        => Use.Closed                -> supervisor.supervise(opened.release).void
        case Use.Leaving(requests) => Use.Leaving(requests - 1) -> F.unit
        case Use.Closed            => Use.Closed                -> F.unit
      }.flatten

    // a node that left the cluster: its connection closes now, or once the requests on it are answered
    private def leave(opened: Opened[F]): F[Unit] =
      opened.use.modify {
        case Use.Active(0)        => Use.Closed            -> opened.release
        case Use.Active(requests) => Use.Leaving(requests) -> F.unit
        case other                => other                 -> F.unit
      }.flatten

    // the requests, counted on a node's connection until each is answered, and their replies noticed for a node that may have failed
    private def tracked(opened: Opened[F], requests: Vector[Request[F]]): Vector[Request[F]] =
      requests.map(request => Request.answering(request)(reply => (noticed(reply) >> request.callback(reply)).guarantee(exit(opened))))

    // each command a request sends, a transaction's between its MULTI and its EXEC, found once for the request
    private def commandsOf(request: Request[F]): List[Words] =
      request.protocol match {
        case single: Protocol.Single[?] =>
          List(Words(Some(Ascii.upper(single.command)), (Bulk(single.command) +: single.parameters).toIndexedSeq))
        case multi: Protocol.Multi[?] => multi.frames.toList.drop(1).dropRight(1).map(Words.of)
      }

    // what the server says of the commands the client hasn't asked about yet. When it can't say, as to a user who can't run COMMAND, the
    // commands fail with CommandInfoUnavailable, as the client can't tell where they go, and the next send of one asks again
    private def lookUp(commands: List[Words], due: FiniteDuration): F[Unit] =
      described.get.flatMap { found =>
        val names = commands.flatMap(_.name).distinct.filterNot(found.commands.contains)
        if (names.isEmpty) F.unit
        else
          ask(Protocol("COMMAND", "INFO" :: names).as(using RESPRead.raw), due).flatMap {
            case Right(reply) =>
              Routing.commands(reply, speaking) match {
                case Right(each) => described.update(known => Described(known.commands ++ names.zip(each), failure = None))
                case Left(error) => unavailable(s"its reply couldn't be read: ${error.getMessage}")
              }
            case Left(refused: Err) => unavailable(refused.message)
            case Left(error)        => unavailable(Reason.of(error))
          }
      }

    // why COMMAND INFO failed, logged when it starts failing
    private def unavailable(reason: String): F[Unit] =
      described.modify(known => known.copy(failure = Some(reason)) -> known.failure.isEmpty).flatMap { first =>
        log
          .warn(s"COMMAND INFO failed, so the commands it wasn't answered for fail with CommandInfoUnavailable until it is: $reason")
          .whenA(first)
      }

    private def keysOf(found: Described, command: Words, due: FiniteDuration): F[Keys] =
      command.name.flatMap(found.commands.get).flatten.fold(F.pure[Keys](Keys.Empty)) { info =>
        info.keys(command.words) match {
          case Keys.AskServer =>
            val asked: Seq[Bulk] = Bulk("GETKEYS") +: command.words
            ask(Protocol("COMMAND", asked).as(using RESPRead.raw), due).map {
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

    // the slots of the keys of a request's commands, and whether they're all known
    private def slotsOf(
        found: Described,
        commands: List[Words],
        due: FiniteDuration
    ): F[(List[Int], Boolean)] =
      commands.traverse(keysOf(found, _, due)).map { each =>
        val complete = each.forall {
          case Keys.All(_) | Keys.Empty => true
          case _                        => false
        }
        val keys = each.flatMap {
          case Keys.All(all)   => all
          case Keys.First(key) => List(key)
          case _               => Nil
        }
        keys.map(key => Routing.slot(key.bytes)).distinct -> complete
      }

    // where a request goes: the primary serving the slot of its keys, any primary for one with no keys, or the node the client was opened
    // with when no primary serves a slot yet, as when it hasn't joined a cluster. A request whose keys are all known and in different slots
    // isn't sent, nor is one the server says is meant for every node, nor one COMMAND INFO wasn't answered for. A WATCH keeps its slot for
    // the transaction after it, which goes there too and must have its keys in it, and a MULTI typed as a plain command takes what's typed
    // after it to its node until EXEC or DISCARD, without the client checking it or sending it on elsewhere: the server says what's wrong,
    // and the transaction is discarded
    private def target(
        topology: Topology,
        found: Described,
        request: Request[F],
        commands: List[Words],
        due: FiniteDuration,
        replicas: Boolean
    ): F[Either[Throwable, Target]] = {
      val name                                       = commands.flatMap(_.name).headOption.getOrElse("")
      def owner(slot: Option[Int])                   = slot.flatMap(topology.owners(_)).orElse(topology.any)
      def inOne(slots: List[Int], complete: Boolean) = !complete || slots.size <= 1
      val everyNode                                  =
        commands.collectFirstSome(command => command.name.flatMap(found.commands.get).flatten.flatMap(_.everyNode(command.words)))
      slotsOf(found, commands, due).flatMap { case (slots, complete) =>
        typed.get.flatMap {
          case Some(at) =>
            val ends = name == "EXEC" || name == "DISCARD" || name == "RESET"
            (typed.set(None) >> watched.set(None)).whenA(ends).as(Right(Target(at, follows = false, slot = None)))
          case None if found.unknown(commands).isDefined =>
            val command = found.unknown(commands).getOrElse(name)
            F.pure(Left(CommandInfoUnavailable(command, found.failure.getOrElse("it wasn't answered"))))
          case None if everyNode.isDefined => F.pure(Left(EveryNodeCommandRefused(everyNode.getOrElse(name))))
          case None                        =>
            request.protocol match {
              // a watched transaction goes where the watch did, and isn't sent on elsewhere: the server refuses it if the slot moved
              case _: Protocol.Multi[?] =>
                watched.modify {
                  case None =>
                    if (inOne(slots, complete)) None -> Right(Target(owner(slots.headOption), follows = true, slots.headOption))
                    else None                        -> Left(CrossSlotRefused("MULTI", slots))
                  case Some(watching) =>
                    val all = (watching.slot :: slots).distinct
                    // a transaction refused leaves the watch as it is, as the server still has it
                    if (!inOne(all, complete)) Some(watching) -> Left(CrossSlotRefused("MULTI", all))
                    else
                      watching.lost match {
                        case Some(lost) => None -> Left(lost)
                        case None       => None -> Right(Target(watching.at, follows = false, Some(watching.slot)))
                      }
                }
              case _ =>
                name match {
                  case "WATCH" =>
                    watched.modify {
                      case None =>
                        val at = owner(slots.headOption)
                        if (!inOne(slots, complete)) None -> Left(CrossSlotRefused(name, slots))
                        else
                          slots.headOption.fold(Option.empty[Watching])(Watching(_, at, lost = None).some) -> Right(
                            Target(at, follows = true, slots.headOption)
                          )
                      case Some(watching) =>
                        val all = (watching.slot :: slots).distinct
                        if (!inOne(all, complete)) Some(watching) -> Left(CrossSlotRefused(name, all))
                        else
                          watching.lost match {
                            case Some(lost) => None           -> Left(lost)
                            case None       => Some(watching) -> Right(Target(watching.at, follows = false, Some(watching.slot)))
                          }
                    }
                  case "MULTI" =>
                    watched.get.flatMap {
                      case Some(Watching(_, _, Some(lost))) => watched.set(None).as(Left(lost))
                      case watching                         =>
                        val at = watching.fold(owner(None))(_.at)
                        typed.set(Some(at)).as(Right(Target(at, follows = false, watching.map(_.slot))))
                    }
                  case "UNWATCH" | "EXEC" | "DISCARD" | "RESET" =>
                    watched.getAndSet(None).map {
                      case Some(watching) => Right(Target(watching.at, follows = false, Some(watching.slot)))
                      case None           => Right(Target(owner(None), follows = false, None))
                    }
                  case _ if inOne(slots, complete) =>
                    val reads = commands match {
                      case List(command) => replicas && command.name.flatMap(found.commands.get).flatten.exists(_.readOnly(command.words))
                      case _             => false
                    }
                    watched.get
                      .flatMap(watching =>
                        if (reads && watching.isEmpty) readAt(topology, slots.headOption) else F.pure(owner(slots.headOption))
                      )
                      .map(at => Right(Target(at, follows = true, slots.headOption)))
                  case _ => F.pure(Left(CrossSlotRefused(name, slots)))
                }
            }
        }
      }
    }

    // what sets a connection, as its name or tracking, which goes to each of the client's connections: tracking that sends its notices to
    // another connection goes to one, as that connection is to one node
    private def setsEveryConnection(request: Request[F], commands: List[Words]): Boolean =
      commands match {
        case _ if request.protocol.isInstanceOf[Protocol.Single[?]] && !request.special.exists(SetEveryConnection) => false
        case List(command)                                                                                         =>
          command.words.map(word => Ascii.upper(word.value)).toList match {
            case "CLIENT" :: "SETNAME" :: _           => true
            case "CLIENT" :: "TRACKING" :: "OFF" :: _ => true
            case "CLIENT" :: "TRACKING" :: rest       => !rest.contains("REDIRECT")
            case List("READONLY") | List("READWRITE") => true
            case _                                    => false
          }
        case _ => false
      }

    // the request to the connection the client was opened with and to each node's: its caller gets the first refusal, or the first reply.
    // The connections opening now are opened again with the change, and those opened from now on with it. When one refuses, the connections
    // opened later aren't set, unless it has changed since
    private def everyConnection(request: Request[F], batch: Batch[F]): F[Unit] = {
      val words  = commandsOf(request).headOption.toList.flatMap(_.words.map(_.value))
      val change = RedisClient.impl.Kept.after(words, Some(Str("OK")))
      settings.modify(now => now.copy(kept = change(now.kept), version = now.version + 1) -> now).flatMap { before =>
        val version = before.version + 1
        everyConnectionOpened(request, batch, version, before.opening).flatMap { replies =>
          val answered = replies.traverse(_.get).flatMap { each =>
            val undone = settings.update(now => if (now.version == version) now.copy(kept = before.kept, version = version + 1) else now)
            undone.unlessA(each.forall(_.isRight)) >> request.callback(each.find(_.isLeft).getOrElse(each.head))
          }
          supervisor.supervise(answered).void
        }
      }
    }

    // the request offered to the connection the client was opened with and to each node's opened before the settings' version: what
    // answers each. Of those opening as the version changed, one about to be used is waited for, and the others are opened again with it
    private def everyConnectionOpened(
        request: Request[F],
        batch: Batch[F],
        version: Long,
        opening: Map[Deferred[F, Either[Throwable, Opened[F]]], Boolean]
    ): F[List[Deferred[F, Maybe[request.A]]]] =
      nodes.get
        .flatMap(_.values.toList.traverseFilter { node =>
          node.tryGet.flatMap[Option[Opened[F]]] {
            case Some(done)                             => F.pure(done.toOption)
            case None if opening.getOrElse(node, false) => node.get.map(_.toOption)
            case None                                   => F.pure(None)
          }
        })
        .map(_.filter(_.version < version))
        .flatMap { opened =>
          // a node's connection that closed meanwhile, as its node left the cluster, isn't set
          val inUse = opened.traverseFilter { node =>
            node.use.modify {
              case Use.Active(requests)  => Use.Active(requests + 1)  -> Option(node)
              case Use.Leaving(requests) => Use.Leaving(requests + 1) -> Option(node)
              case Use.Closed            => Use.Closed                -> None
            }
          }
          inUse.flatMap { counted =>
            def offered(connection: Connection[F], counting: Request[F] => Vector[Request[F]]) =
              (Deferred[F, Maybe[request.A]], batch.claim.another).flatMapN { (reply, part) =>
                val asked = Request.answering(request)(reply.complete(_).void)
                connection.offer(Batch(counting(asked), part, batch.timeout, batch.due, batch.expire)).as(reply)
              }
            (offered(seed, Vector(_)) :: counted.map(node => offered(node.connection, asked => tracked(node, Vector(asked))))).sequence
          }
        }

    // the requests of a batch, each to the primary serving its slot, in their order: the batch's claim is shared by its parts. Those
    // that set every connection go in their turn, after what came before them in the batch, and one sent across slots goes in parts, unless
    // it's typed after a MULTI
    private def route(topology: Topology, batch: Batch[F]): F[Unit] =
      settled >> typed.get
        .flatMap(pinned => if (pinned.isDefined) F.pure(batch.requests) else split(batch.requests))
        .flatMap { sent =>
          val requests = sent.toList.map(request => request -> commandsOf(request))
          lookUp(requests.flatMap(_._2), batch.due) >> (described.get, typed.get, watched.get).flatMapN { (found, pinned, watching) =>
            val plain =
              if (pinned.isDefined) None
              else
                requests.traverse { case (request, commands) =>
                  if (request.special.isDefined || !request.protocol.isInstanceOf[Protocol.Single[?]]) None
                  // keys read while watched are read from the primary, which the transaction runs on
                  else plainly(found, commands).map { case (slot, reads) => (request, slot, reads && watching.isEmpty) }
                }
            plain.fold(routeEach(topology, found, requests, batch))(sendPlain(topology, _, batch))
          }
        }

    // the requests, those sent across slots in parts. A CLIENT CACHING before one goes before each part, as it applies only to the command
    // after it on the connection it's sent on, and each part goes to its own node: its caller hears once each node has replied, of the
    // first that refused it, if any
    private def split(requests: Vector[Request[F]]): F[Vector[Request[F]]] =
      requests.foldLeft(F.pure(Vector.empty[Request[F]])) { (splitting, request) =>
        splitting.flatMap { done =>
          inParts(request).flatMap { parts =>
            done.lastOption.filter(_ => parts.size > 1).filter(caching) match {
              case Some(cached) =>
                everyPart(cached, parts.size).map(each =>
                  done.init ++ each.zip(parts).flatMap { case (cache, part) => Vector(cache, part) }
                )
              case None => F.pure(done ++ parts)
            }
          }
        }
      }

    // a CLIENT CACHING for each of `parts`, whose caller hears once all are answered: the first refusal, or the reply to the last
    private def everyPart(cached: Request[F], parts: Int): F[Vector[Request[F]]] =
      Ref.of[F, (Int, Option[Maybe[cached.A]])]((parts, None)).map { replies =>
        val answered = (reply: Maybe[cached.A]) =>
          replies
            .modify { case (left, kept) =>
              val keeping = if (kept.exists(_.isLeft)) kept else Some(reply)
              (left - 1, keeping) -> keeping.filter(_ => left == 1)
            }
            .flatMap(_.traverse_(cached.callback))
        Vector.fill(parts)(Request.answering(cached)(answered))
      }

    // a request sent across slots, as one request for each slot of its keys, when they're in more than one: its caller is answered once
    // every part is, with what the whole command would have replied, or with the first part that failed
    private def inParts(request: Request[F]): F[Vector[Request[F]]] =
      request.protocol.inParts.filter(_.parts.size > 1) match {
        case None         => F.pure(Vector(request))
        case Some(across) =>
          val parts                                                    = across.parts.toVector
          def answer(replies: Map[Int, Maybe[RESP]]): Maybe[request.A] = {
            val each                      = parts.indices.map(replies(_))
            val failed: Option[Throwable] = each.zip(parts).collectFirst { case (Left(error), (slot, _, _)) =>
              AcrossSlotsFailed(across.command, slot, error)
            }
            failed.toLeft(each.collect { case Right(reply) => reply }).flatMap(across.joined(_, speaking))
          }
          Ref.of[F, Map[Int, Maybe[RESP]]](Map.empty).map { replies =>
            parts.zipWithIndex.map { case ((_, _, part), at) =>
              Request[F, RESP](
                part,
                reply =>
                  replies.modify { all =>
                    val now = all.updated(at, reply)
                    now -> (if (now.size == parts.size) request.callback(answer(now)) else F.unit)
                  }.flatten
              )
            }
          }
      }

    // the slot of a plain command's keys, none when it has none, and whether it only reads, worked out without effects: None when the
    // router must look closer, as for keys only the server can tell, keys in different slots, or a command meant for every node
    private def plainly(found: Described, commands: List[Words]): Option[(Option[Int], Boolean)] =
      commands match {
        // one the client knows nothing of is looked at closer, and fails there
        case List(command) if found.unknown(List(command)).isDefined => None
        case List(command)                                           =>
          command.name.flatMap(found.commands.get).flatten match {
            case None                                                  => Some(None -> false)
            case Some(info) if info.everyNode(command.words).isDefined => None
            case Some(info)                                            =>
              val reads = info.readOnly(command.words)
              info.keys(command.words) match {
                case Keys.Empty      => Some(None -> false)
                case Keys.First(key) => Some(Some(Routing.slot(key.bytes)) -> reads)
                case Keys.All(keys)  =>
                  keys.map(key => Routing.slot(key.bytes)).distinct match {
                    case Nil       => Some(None -> false)
                    case List(one) => Some(Some(one) -> reads)
                    case _         => None
                  }
                case Keys.AskServer => None
              }
          }
        case _ => None
      }

    // plain commands, each to the primary serving its slot, or for one that only reads, where readFrom says, in their order. A batch that
    // goes to one node goes with the caller's claim
    private def sendPlain(topology: Topology, slotted: List[(Request[F], Option[Int], Boolean)], batch: Batch[F]): F[Unit] =
      slotted
        .traverse { case (request, slot, reads) =>
          (if (reads) readAt(topology, slot) else F.pure(slot.flatMap(topology.owners(_)).orElse(topology.any))).map((request, slot, _))
        }
        .flatMap { addressed =>
          val parts = addressed.foldLeft(Vector.empty[(Option[RedisAddress], Vector[Request[F]])]) {
            case (parts, (request, slot, address)) =>
              val sent = redirecting(request, address, slot, 0, batch)
              parts.indexWhere(_._1 == address) match {
                case -1 => parts :+ (address -> Vector(sent))
                case at => parts.updated(at, address -> (parts(at)._2 :+ sent))
              }
          }
          val sending = parts match {
            case Vector((address, part)) => sendPart(address, part, batch, F.pure(batch.claim))
            case _                       => parts.traverse_ { case (address, part) => send(address, part, batch) }
          }
          sending >> refresh.void.whenA(slotted.exists { case (_, slot, _) => slot.exists(topology.owners(_).isEmpty) })
        }

    // where a command that only reads goes: with ReadFrom.Replica, to one of its slot's replicas, each in turn, and otherwise, or when the
    // slot has none, to the primary serving it
    private def readAt(topology: Topology, slot: Option[Int]): F[Option[RedisAddress]] =
      slot.map(topology.replicasOf(_)).filter(_.nonEmpty) match {
        case Some(replicas) if readFrom == ReadFrom.Replica =>
          turns.getAndUpdate(_ + 1).map(turn => Some(replicas(Math.floorMod(turn, replicas.size))))
        case _ => F.pure(slot.flatMap(topology.owners(_)).orElse(topology.any))
      }

    // the requests of a batch one by one, for those the router must look closer at
    private def routeEach(
        topology: Topology,
        found: Described,
        requests: List[(Request[F], List[Words])],
        batch: Batch[F]
    ): F[Unit] =
      requests
        .traverse { case (request, commands) =>
          (typed.get, watched.get).flatMapN { (pinned, watching) =>
            if (pinned.isEmpty && setsEveryConnection(request, commands))
              F.pure((request, Option.empty[Either[Throwable, Target]], nothingEnded))
            else
              target(topology, found, request, commands, batch.due, replicas = true).flatMap { routed =>
                (typed.get, watched.get).flatMapN { (pinnedNow, watchingNow) =>
                  val sent = started(request, pinned, pinnedNow, watching, watchingNow)
                  ended(sent, pinned, pinnedNow, watching, watchingNow).map { case (sent, ends) => (sent, Option(routed), ends) }
                }
              }
          }
        }
        .flatMap { targeted =>
          // each node's requests, and what ends with them
          type Parts = Vector[(Option[RedisAddress], Vector[Request[F]], Ends)]
          // a CLIENT CACHING waiting for the command it applies to, and where it goes when there's none
          type Pending = Option[(Option[RedisAddress], Request[F])]
          val nothing: (Parts, Pending) = (Vector.empty, None)
          // what ends with a part is kept with the part's claim before it's offered
          def sendParts(parts: Parts) = parts.traverse_ { case (address, part, ends) =>
            batch.claim.another.flatMap { claim =>
              val kept = ends.map { case (token, undo) => token -> Ending(claim, undo) }
              endings.update(_ ++ kept) >> sendPart(address, part, batch, F.pure(claim))
            }
          }
          def added(parts: Parts, address: Option[RedisAddress], sent: Request[F], ends: Ends = nothingEnded): Parts =
            parts.indexWhere(_._1 == address) match {
              case -1 => parts :+ ((address, Vector(sent), ends))
              case at => parts.updated(at, (address, parts(at)._2 :+ sent, parts(at)._3 ++ ends))
            }
          def flushed(parts: Parts, pending: Pending): Parts =
            pending.fold(parts) { case (address, cached) => added(parts, address, cached) }
          targeted
            .foldLeft(F.pure(nothing)) { case (sending, (request, routed, ends)) =>
              sending.flatMap { case (parts, pending) =>
                routed match {
                  case None =>
                    sendParts(flushed(parts, pending)) >> everyConnection(request, batch).as(nothing)
                  case Some(Left(refused)) => failed(batch, request, refused).as(flushed(parts, pending) -> None)
                  // a CLIENT CACHING goes with the command after it, which it applies to, and is sent on with it
                  case Some(Right(Target(address, _, _))) if caching(request) => F.pure(flushed(parts, pending) -> Some(address -> request))
                  case Some(Right(Target(address, follows, slot)))            =>
                    val cached = pending.map(_._2)
                    val sent   = if (follows) redirecting(request, address, slot, 0, batch, cached) else request
                    F.pure(added(cached.fold(parts)(added(parts, address, _)), address, sent, ends) -> None)
                }
              }
            }
            .flatMap { case (parts, pending) => sendParts(flushed(parts, pending)) } >> targeted.traverse_ {
            case (_, Some(Right(Target(_, _, slot))), _) => uncovered(topology, slot)
            case _                                       => F.unit
          }
        }

    // a raw MULTI that pins what follows to its node, or a WATCH that starts a watch, which the router counts on before the server replies:
    // one that fails, whether the server refused it, it wasn't sent, or its connection closed as it was overdue, which ends what it started,
    // leaves the router as it was, unless something changed it since
    private def started(
        request: Request[F],
        pinned: Option[Option[RedisAddress]],
        pinnedNow: Option[Option[RedisAddress]],
        watching: Option[Watching],
        watchingNow: Option[Watching]
    ): Request[F] = {
      val pins    = pinned.isEmpty && pinnedNow.isDefined
      val watches = watching.isEmpty && watchingNow.isDefined
      if (!pins && !watches) request
      else
        Request.answering(request) {
          case failed @ Left(_) =>
            val unpinned  = typed.update(now => if (now == pinnedNow) None else now).whenA(pins)
            val unwatched = watched.update(now => if (now == watchingNow) None else now).whenA(watches)
            unpinned >> unwatched >> request.callback(failed)
          case reply => request.callback(reply)
        }
    }

    // a raw EXEC, DISCARD or RESET that ends what a raw MULTI pinned, or what ends a watch, which the router counts on before the server
    // replies: what puts it back, if it's never sent, as when its send is given up while it's queued. The server still has it then. A watch
    // put back after its node left the cluster is lost, as its connection closed. Once it's answered, it's settled
    private def ended(
        request: Request[F],
        pinned: Option[Option[RedisAddress]],
        pinnedNow: Option[Option[RedisAddress]],
        watching: Option[Watching],
        watchingNow: Option[Watching]
    ): F[(Request[F], Ends)] = {
      val unpins    = pinned.isDefined && pinnedNow.isEmpty
      val unwatches = watching.isDefined && watchingNow.isEmpty
      if (!unpins && !unwatches) F.pure(request -> nothingEnded)
      else
        F.unique.map { token =>
          val repinned  = typed.update(now => if (now.isEmpty) pinned else now).whenA(unpins)
          val rewatched = nodes.get.flatMap { open =>
            val back = watching.map { watch =>
              watch.at.filterNot(open.contains).fold(watch)(left => watch.copy(lost = watch.lost.orElse(Some(WatchLost(left)))))
            }
            watched.update(now => if (now.isEmpty) back else now)
          }
          val answered = Request.answering(request) { reply =>
            endings.get.flatMap(_.get(token).traverse_(settle(token, _))) >> endings.update(_ - token) >> request.callback(reply)
          }
          answered -> Vector(token -> (repinned >> rewatched.whenA(unwatches)))
        }
    }

    // what ended something and was given up before a connection took it, which is never sent, is put back before what comes next is
    // routed. One a connection took is forgotten
    private def settled: F[Unit] =
      endings.get.flatMap(_.toList.traverse_ { case (token, ending) => settle(token, ending) })

    private def settle(token: Unique.Token, ending: Ending[F]): F[Unit] =
      ending.part.dropped.flatMap { dropped =>
        if (dropped) endings.modify(all => (all - token) -> all.contains(token)).flatMap(ending.undo.whenA(_))
        else ending.part.untaken.flatMap(untaken => endings.update(_ - token).unlessA(untaken))
      }

    // CLIENT CACHING, which applies to the next command on its connection
    private def caching(request: Request[F]): Boolean =
      request.special.contains("CLIENT") && (request.protocol match {
        case single: Protocol.Single[?] => single.parameters.headOption.exists(word => Ascii.upper(word.value) == "CACHING")
        case _                          => false
      })

    // to a node, counted on its connection, or to the node the client was opened with
    private def send(address: Option[RedisAddress], requests: Vector[Request[F]], batch: Batch[F]): F[Unit] =
      sendPart(address, requests, batch, batch.claim.another)

    // with claim, the part's claim
    private def sendPart(address: Option[RedisAddress], requests: Vector[Request[F]], batch: Batch[F], claim: F[Claim[F]]): F[Unit] =
      address
        .traverse(entered(_, requests.size, batch.due))
        .attempt
        .flatMap {
          case Right(None)         => claim.flatMap(part => seed.offer(Batch(requests, part, batch.timeout, batch.due, batch.expire)))
          case Right(Some(opened)) =>
            claim.flatMap(part => opened.connection.offer(Batch(tracked(opened, requests), part, batch.timeout, batch.due, batch.expire)))
          case Left(error) => requests.traverse_(failed(batch, _, error))
        }

    // a redirected request is sent on in the order the replies came, which a connection answers one by one, so that a send's commands
    // reach the node they're redirected to in the send's order: each waits, along with the others, for what it waits for itself, as the
    // slots read again or TRYAGAIN's moment, then for the request redirected before it to be on its way, before it goes. No connection
    // keeps the send's time meanwhile, so the wait does: once it's up, the send expires, as on a connection, and isn't sent on
    private def inTurn[A](request: Request[F], batch: Batch[F], waiting: F[A])(sending: A => F[Unit]): F[Unit] =
      Deferred[F, Unit].flatMap { mine =>
        lastRedirected.getAndSet(mine).flatMap { before =>
          val going = waiting.flatMap(ready => before.get >> sending(ready)).handleErrorWith(e => request.callback(Left(e)))
          val sent  = RedisClient.impl.until(going, batch.due, batch.expire)
          // the turn is passed on however it ends, even when the supervisor, as the client is released, no longer starts it
          supervisor.supervise(sent.guarantee(mine.complete(()).void)).void.onError { case _ => mine.complete(()).void }
        }
      }

    // a request whose reply says it goes elsewhere is sent there, as part of the same send, without its caller hearing of it: after a
    // MOVED, to the primary that serves the slot now, which the client goes on using; after an ASK, to the node importing the slot, with
    // ASKING before it; after a TRYAGAIN, to the same node a moment later. A transaction refused this way didn't run, so it's sent again too,
    // unless keys were watched for it, as the watch stays where it was, or the reply is an ASK. A request that wasn't sent, as its node
    // couldn't be reached, is sent where the slots, read again, say its slot is served now, if that's another node
    private def redirecting(
        request: Request[F],
        at: Option[RedisAddress],
        slot: Option[Int],
        redirections: Int,
        batch: Batch[F],
        cached: Option[Request[F]] = None
    ): Request[F] = {
      // the CLIENT CACHING before the command, sent again with it, which its caller has heard of already
      def cachedAgain = cached.toVector.map(Request.answering(_)(_ => F.unit))
      Request.answering(request) {
        case Left(unavailable: ServerUnavailable) if redirections < MaxRedirections =>
          inTurn(request, batch, servedAfterRefresh(slot, at)) {
            case Some(to) =>
              send(Some(to), cachedAgain ++ Vector(redirecting(request, Some(to), slot, redirections + 1, batch, cached)), batch)
            case None => request.callback(Left(unavailable))
          }
        case Left(error: Err) if redirections < MaxRedirections =>
          def again(to: Option[RedisAddress], asking: Boolean, after: FiniteDuration): F[Unit] = {
            val asked   = Request[F, RESP](Protocol("ASKING", EmptyTuple).as(using RESPRead.raw), _ => F.unit)
            val resend  = redirecting(request, to, slot, redirections + 1, batch, cached)
            val sending =
              if (!asking) send(to, cachedAgain :+ resend, batch)
              else
                afterAsking(resend).flatMap {
                  case Some(sent) => send(to, asked +: sent, batch)
                  case None       => request.callback(Left(error))
                }
            inTurn(request, batch, F.sleep(after).whenA(after > Duration.Zero))(_ => sending)
          }
          // what goes after ASKING, which lets in only the command after it: the command alone, or with the CLIENT CACHING before it, both
          // in a transaction, as CLIENT CACHING too applies only to the command after it, and a transaction keeps both until EXEC. EXEC ends
          // any watch on the connection, so while keys are watched there's no transaction, and the command fails with the ASK
          def afterAsking(resend: Request[F]): F[Option[Vector[Request[F]]]] =
            cached
              .map(_.protocol)
              .collect { case caching: Protocol.Single[?] => caching }
              .flatMap(caching => resend.protocol.inTransactionAfter(caching)) match {
              case None              => F.pure(Some(Vector(resend)))
              case Some(transaction) =>
                watched.get.map(watching => if (watching.isEmpty) Some(Vector(Request(transaction, resend.callback))) else None)
            }
          Redirection.of(error, at.fold(fallbackHost)(_.host)) match {
            // a WATCH sent on watches its keys where it's sent
            case Some(Redirection.Moved(movedSlot, to)) =>
              val watchedThere = watched.update(_.map(_.copy(at = Some(to)))).whenA(request.special.contains("WATCH"))
              moved(movedSlot, to) >> watchedThere >> again(Some(to), asking = false, Duration.Zero)
            // ASKING lets in only the command after it, and a transaction's commands come after its MULTI
            case Some(Redirection.Ask(_)) if request.protocol.isInstanceOf[Protocol.Multi[?]] => request.callback(Left(error))
            case Some(Redirection.Ask(to))  => again(Some(to), asking = true, Duration.Zero)
            case Some(Redirection.TryAgain) => again(at, asking = false, TryAgainAfter)
            case None                       => request.callback(Left(error))
          }
        case reply => request.callback(reply)
      }
    }
  }
}
