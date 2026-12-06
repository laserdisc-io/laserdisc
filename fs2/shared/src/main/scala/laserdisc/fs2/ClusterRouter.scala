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
// the primary that serves its keys' slot, and again where the cluster says when the slot has moved. The first batch finds out which
private[fs2] object ClusterRouter {
  // how many times a command is sent again where the cluster says, before its caller gets the last redirection as its reply
  private[fs2] final val MaxRedirections = 5

  // how long a command waits to be sent again when the cluster can't run it while its slot moves
  private final val TryAgainAfter = 100.millis

  // how long after the slots were last read they can be read again: while a primary fails over, every command to it asks for them
  private final val MinBetweenRefreshes = 1.second

  // the primary that serves each slot, by its address, or none, as when the cluster lost a slot's primary: any primary then gets the command
  // and says what's wrong. The replicas are other nodes to read the slots from
  final case class Topology(owners: Vector[Option[RedisAddress]], replicas: Vector[RedisAddress]) {
    def moved(slot: Int, to: RedisAddress): Topology = copy(owners = owners.updated(slot, Some(to)))
    def any: Option[RedisAddress]                    = owners.collectFirst { case Some(address) => address }
    // every node, the primaries first, in the order of their slots
    def nodes: Vector[RedisAddress] = (owners.flatten ++ replicas).distinct
  }

  // the nodes of CLUSTER SLOTS, the primaries by the slots they serve: one announced with no host is on the host the client was given
  def topology(slots: ClusterP.Slots6_2, fallbackHost: Host): Topology = {
    def addressOf(node: ClusterP.SlotNode6_2): Option[RedisAddress] =
      node.host.filter(h => h.nonEmpty && h != "?").fold(Option(fallbackHost))(Host.from(_).toOption).map(RedisAddress(_, node.port))
    val owners = Array.fill[Option[RedisAddress]](Routing.Slots)(None)
    slots.slots.foreach { case (range, info) =>
      addressOf(info.primary).foreach { address =>
        (range.from.value to range.to.value).foreach(owners(_) = Some(address))
      }
    }
    Topology(owners.toVector, slots.slots.values.toVector.flatMap(_.replicas.flatMap(addressOf)).distinct)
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

  // a node's connection, closed once with the client, or before, once the node has left the cluster and the requests on it are answered
  private final class Opened[F[_]](val connection: Connection[F], val release: F[Unit], val use: Ref[F, Use])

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
  }

  def apply[F[_]](
      seed: Connection[F],
      open: (RedisAddress, RedisClient.impl.Kept) => Resource[F, Connection[F]],
      mode: ClusterMode,
      fallbackHost: Host,
      speaking: RESPVersion
  )(implicit F: Async[F], logSelector: LogSelector[F]): Resource[F, Nodes[F]] =
    for {
      supervisor <- Supervisor[F]
      releases   <- Resource.make(Ref.of[F, List[F[Unit]]](Nil))(_.get.flatMap(_.sequence_))
      state      <- Resource.eval(
        (
          Ref.of[F, Map[RedisAddress, Deferred[F, Either[Throwable, Opened[F]]]]](Map.empty),
          Ref.of[F, Mode](if (mode == ClusterMode.Standalone) Mode.Standalone else Mode.Unknown),
          Ref.of[F, Option[Deferred[F, Either[Throwable, Mode]]]](None),
          Ref.of[F, Map[String, Option[Routing.Command]]](Map.empty),
          Ref.of[F, Refreshes[F]](Refreshes(None, None)),
          Ref.of[F, Option[Int]](None),
          Ref.of[F, Option[Option[RedisAddress]]](None),
          Ref.of[F, RedisClient.impl.Kept](RedisClient.impl.Kept.none)
        ).tupled
      )
    } yield {
      val (nodes, known, detecting, described, refreshes, watched, typed, settings) = state
      new Router(
        seed,
        open,
        mode,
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
        settings
      )
    }

  // the reading of the slots that's to come or under way, which those who asked for it wait for, and when the last one began
  private final case class Refreshes[F[_]](pending: Option[Deferred[F, Unit]], lastBegan: Option[FiniteDuration])

  private final class Router[F[_]](
      seed: Connection[F],
      open: (RedisAddress, RedisClient.impl.Kept) => Resource[F, Connection[F]],
      mode: ClusterMode,
      fallbackHost: Host,
      speaking: RESPVersion,
      supervisor: Supervisor[F],
      releases: Ref[F, List[F[Unit]]],
      nodes: Ref[F, Map[RedisAddress, Deferred[F, Either[Throwable, Opened[F]]]]],
      known: Ref[F, Mode],
      detecting: Ref[F, Option[Deferred[F, Either[Throwable, Mode]]]],
      described: Ref[F, Map[String, Option[Routing.Command]]],
      refreshes: Ref[F, Refreshes[F]],
      // the slot of the keys watched until a transaction, UNWATCH, EXEC, DISCARD or RESET ends the watch
      watched: Ref[F, Option[Int]],
      // where a MULTI typed as a plain command went, until EXEC, DISCARD or RESET ends its transaction
      typed: Ref[F, Option[Option[RedisAddress]]],
      // what the client's connections were set to, as their name or tracking, which a connection opened later is set to first
      settings: Ref[F, RedisClient.impl.Kept]
  )(implicit F: Async[F], logSelector: LogSelector[F])
      extends Nodes[F] {
    private val log = logSelector.log

    // the primaries serving slots, in the order of the slots, or for a server on its own, the one the client is connected to
    override def primaries: F[List[RedisAddress]] =
      modeFor(30.seconds).flatMap {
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
      val routing = Request[F, A](protocol, _ => F.unit)
      modeFor(30.seconds).flatMap {
        case Right(Mode.Clustered(topology)) =>
          lookUp(commandsOf(routing), 30.seconds) >> described.get.flatMap(target(topology, _, routing, 30.seconds)).flatMap {
            case Right(Target(address, _, slot)) =>
              uncovered(topology, slot) >> foreverOn(address, slot, protocol, 0, asking = false)
            case Left(refused) => F.pure(Left(refused))
          }
        case Right(_)    => seed.sendForever(protocol)
        case Left(error) => F.pure(Left(error))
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
        val asked = Claim[F].flatMap { claim =>
          val request = Request[F, RESP](Protocol("ASKING", EmptyTuple).as(using RESPRead.raw), _ => F.unit)
          connection.offer(Batch(Vector(request), claim, 30.seconds))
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
      modeFor(batch.timeout).flatMap {
        case Right(Mode.Clustered(topology)) => route(topology, batch)
        case Right(_)                        => seed.offer(batch)
        case Left(error)                     => batch.requests.traverse_(_.callback(Left(error)))
      }

    // a command for the router itself, sent on the connection the client was opened with, which can be to any node
    private def ask[A](protocol: Protocol[A], timeout: FiniteDuration): F[Maybe[A]] = askAt(None, protocol, timeout)

    // a command for the router itself, sent to the node at an address, or on the connection the client was opened with
    private def askAt[A](at: Option[RedisAddress], protocol: Protocol[A], timeout: FiniteDuration): F[Maybe[A]] =
      (Deferred[F, Maybe[A]], Claim[F]).flatMapN { (reply, claim) =>
        val request = Request[F, A](protocol, reply.complete(_).void)
        val sent    = at match {
          case None          => seed.offer(Batch(Vector(request), claim, timeout))
          case Some(address) =>
            entered(address, 1).flatMap(opened => opened.connection.offer(Batch(tracked(opened, Vector(request)), claim, timeout)))
        }
        sent.attempt.flatMap {
          case Right(_)    => reply.get
          case Left(error) => F.pure(Left(error))
        }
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
          val told      = log.info("The server runs as a cluster: commands go to the primaries that serve their keys")
          (known.set(clustered) >> told).as(Right(clustered))
        // a refusal for now, as while the server loads its data, says nothing of what it is: the next batch asks again
        case Left(refused: Err) if RedisClient.impl.refusedForNow(refused) => F.pure(Left(refused))
        case Left(refused: Err) if mode == ClusterMode.Detect              =>
          (known.set(Mode.Standalone) >> log.info(s"The server doesn't run as a cluster: ${refused.message}")).as(Right(Mode.Standalone))
        case Left(refused: Err) => F.pure(Left(NotACluster(refused.message)))
        case Left(other)        => F.pure(Left(other))
      }

    // the slots read again, at least MinBetweenRefreshes after they last began to be, once for all who ask meanwhile: what's given waits for
    // the reading to end. A server on its own has no slots to read
    private def refresh: F[F[Unit]] =
      known.get.flatMap {
        case Mode.Clustered(_) =>
          (Deferred[F, Unit], F.monotonic).flatMapN { (done, now) =>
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
              askAt(at, redis_6_2.cluster.slots, 30.seconds).flatMap {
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

    // the connection to a node, opened by the first send to it
    private def connectionTo(address: RedisAddress): F[Opened[F]] =
      Deferred[F, Either[Throwable, Opened[F]]].flatMap { opened =>
        nodes
          .modify { all =>
            all.get(address) match {
              case Some(opening) => all -> opening.get
              case None          =>
                val opening = F.uncancelable { _ =>
                  settings.get.flatMap(open(address, _).allocated.attempt).flatMap {
                    case Right((connection, release)) =>
                      (F.memoize(release), Ref.of[F, Use](Use.Active(0))).flatMapN { (once, use) =>
                        val node = new Opened(connection, once, use)
                        releases.update(once :: _) >> opened.complete(Right(node)).as(Right(node): Either[Throwable, Opened[F]])
                      }
                    case Left(error) =>
                      nodes.update(_ - address) >> opened.complete(Left(error)).as(Left(error): Either[Throwable, Opened[F]])
                  }
                }
                all.updated(address, opened) -> opening
            }
          }
          .flatten
          .rethrow
      }

    // the connection to a node, with count more requests on it: one closed as its node left the cluster is opened again
    private def entered(address: RedisAddress, count: Int): F[Opened[F]] =
      connectionTo(address).flatMap { opened =>
        opened.use
          .modify {
            case Use.Active(requests)  => Use.Active(requests + count)  -> true
            case Use.Leaving(requests) => Use.Leaving(requests + count) -> true
            case Use.Closed            => Use.Closed                    -> false
          }
          .ifM(F.pure(opened), entered(address, count))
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
      requests.map(request =>
        Request[F, request.A](request.protocol, reply => (noticed(reply) >> request.callback(reply)).guarantee(exit(opened)))
      )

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
    // isn't asked again: those commands go to any primary, which sends them on where they belong
    private def lookUp(commands: List[IndexedSeq[Bulk]], timeout: FiniteDuration): F[Unit] =
      described.get.flatMap { found =>
        val names = commands.flatMap(nameOf).distinct.filterNot(found.contains)
        if (names.isEmpty) F.unit
        else
          ask(Protocol("COMMAND", "INFO" :: names).as(using RESPRead.raw), timeout).flatMap {
            case Right(reply) =>
              Routing.commands(reply, speaking) match {
                case Right(each) => described.update(_ ++ names.zip(each))
                case Left(error) =>
                  log.warn(s"COMMAND INFO couldn't be read, so these commands go to any primary: ${error.getMessage}") >>
                    described.update(_ ++ names.map(_ -> Option.empty[Routing.Command]))
              }
            case Left(refused: Err) =>
              log.warn(s"COMMAND INFO was refused, so these commands go to any primary: ${refused.message}") >>
                described.update(_ ++ names.map(_ -> Option.empty[Routing.Command]))
            case Left(_) => F.unit
          }
      }

    private def keysOf(found: Map[String, Option[Routing.Command]], words: IndexedSeq[Bulk], timeout: FiniteDuration): F[Keys] =
      nameOf(words).flatMap(found.get).flatten.fold(F.pure[Keys](Keys.Empty)) { command =>
        command.keys(words) match {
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

    // the slots of the keys of a request's commands, and whether they're all known
    private def slotsOf(
        found: Map[String, Option[Routing.Command]],
        commands: List[IndexedSeq[Bulk]],
        timeout: FiniteDuration
    ): F[(List[Int], Boolean)] =
      commands.traverse(keysOf(found, _, timeout)).map { each =>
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
    // isn't sent, nor is one the server says is meant for every node. A WATCH keeps its slot for the transaction after it, which goes there too and must have its keys in it, and a MULTI typed
    // as a plain command takes what's typed after it to its node until EXEC or DISCARD, without the client checking it or sending it on
    // elsewhere: the server says what's wrong, and the transaction is discarded
    private def target(
        topology: Topology,
        found: Map[String, Option[Routing.Command]],
        request: Request[F],
        timeout: FiniteDuration
    ): F[Either[Throwable, Target]] = {
      val commands                                   = commandsOf(request)
      val name                                       = commands.flatMap(nameOf).headOption.getOrElse("")
      def owner(slot: Option[Int])                   = slot.flatMap(topology.owners(_)).orElse(topology.any)
      def inOne(slots: List[Int], complete: Boolean) = !complete || slots.size <= 1
      val everyNode = commands.collectFirstSome(words => nameOf(words).flatMap(found.get).flatten.flatMap(_.everyNode(words)))
      slotsOf(found, commands, timeout).flatMap { case (slots, complete) =>
        typed.get.flatMap {
          case Some(at) =>
            val ends = name == "EXEC" || name == "DISCARD" || name == "RESET"
            (typed.set(None) >> watched.set(None)).whenA(ends).as(Right(Target(at, follows = false, slot = None)))
          case None if everyNode.isDefined => F.pure(Left(EveryNodeCommandRefused(everyNode.getOrElse(name))))
          case None                        =>
            request.protocol match {
              case _: Protocol.Multi[?] =>
                // a transaction refused leaves the watch as it is, as the server still has it
                watched.modify { slot =>
                  val all = (slot.toList ++ slots).distinct
                  if (inOne(all, complete)) None -> Right(Target(owner(all.headOption), follows = slot.isEmpty, all.headOption))
                  else slot                      -> Left(CrossSlotRefused("MULTI", all))
                }
              case _ =>
                name match {
                  case "WATCH" =>
                    watched.modify { slot =>
                      val all = (slot.toList ++ slots).distinct
                      if (inOne(all, complete)) all.headOption -> Right(Target(owner(all.headOption), follows = true, all.headOption))
                      else slot                                -> Left(CrossSlotRefused(name, all))
                    }
                  case "MULTI" =>
                    watched.get.flatMap { slot =>
                      val at = owner(slot)
                      typed.set(Some(at)).as(Right(Target(at, follows = false, slot)))
                    }
                  case "UNWATCH" | "EXEC" | "DISCARD" | "RESET" =>
                    watched.getAndSet(None).map(slot => Right(Target(owner(slot), follows = false, slot)))
                  case _ =>
                    F.pure(
                      if (inOne(slots, complete)) Right(Target(owner(slots.headOption), follows = true, slots.headOption))
                      else Left(CrossSlotRefused(name, slots))
                    )
                }
            }
        }
      }
    }

    // what sets a connection, as its name or tracking, which goes to each of the client's connections: tracking that sends its notices to
    // another connection goes to one, as that connection is to one node
    private def setsEveryConnection(request: Request[F]): Boolean =
      commandsOf(request) match {
        case List(words) =>
          words.map(word => Ascii.upper(word.value)).toList match {
            case "CLIENT" :: "SETNAME" :: _           => true
            case "CLIENT" :: "TRACKING" :: "OFF" :: _ => true
            case "CLIENT" :: "TRACKING" :: rest       => !rest.contains("REDIRECT")
            case List("READONLY") | List("READWRITE") => true
            case _                                    => false
          }
        case _ => false
      }

    // the request to the connection the client was opened with and to each node's open now: its caller gets the first refusal, or the
    // first reply, and once all agreed, the connections opened later are set the same way
    private def everyConnection(request: Request[F], batch: Batch[F]): F[Unit] =
      nodes.get
        .flatMap(_.values.toList.traverseFilter(_.tryGet.map(_.flatMap(_.toOption))))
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
                val asked = Request[F, request.A](request.protocol, reply.complete(_).void)
                connection.offer(Batch(counting(asked), part, batch.timeout)).as(reply)
              }
            (offered(seed, Vector(_)) :: counted.map(node => offered(node.connection, asked => tracked(node, Vector(asked))))).sequence
          }
        }
        .flatMap { replies =>
          val answered = replies.traverse(_.get).flatMap { each =>
            val words  = commandsOf(request).headOption.toList.flatMap(_.map(_.value))
            val agreed = settings.update(RedisClient.impl.Kept.after(words, Some(Str("OK")))).whenA(each.forall(_.isRight))
            agreed >> request.callback(each.find(_.isLeft).getOrElse(each.head))
          }
          supervisor.supervise(answered).void
        }

    // the requests of a batch, each to the primary serving its slot, in their order: the batch's claim is shared by its parts. Those
    // that set every connection go in their turn, after what came before them in the batch
    private def route(topology: Topology, batch: Batch[F]): F[Unit] = {
      val requests = batch.requests.toList
      lookUp(requests.flatMap(commandsOf), batch.timeout) >> described.get
        .flatMap { found =>
          requests.traverse { request =>
            typed.get.flatMap { pinned =>
              if (pinned.isEmpty && setsEveryConnection(request)) F.pure(request -> Option.empty[Either[Throwable, Target]])
              else target(topology, found, request, batch.timeout).map(request -> Option(_))
            }
          }
        }
        .flatMap { targeted =>
          def sendParts(parts: Vector[(Option[RedisAddress], Vector[Request[F]])]) =
            parts.traverse_ { case (address, part) => send(address, part, batch) }
          targeted
            .foldLeft(F.pure(Vector.empty[(Option[RedisAddress], Vector[Request[F]])])) { case (sending, (request, routed)) =>
              sending.flatMap { parts =>
                routed match {
                  case None                                        => sendParts(parts) >> everyConnection(request, batch).as(Vector.empty)
                  case Some(Left(refused))                         => request.callback(Left(refused)).as(parts)
                  case Some(Right(Target(address, follows, slot))) =>
                    val sent = if (follows) redirecting(request, address, slot, 0, batch) else request
                    F.pure(parts.indexWhere(_._1 == address) match {
                      case -1 => parts :+ (address -> Vector(sent))
                      case at => parts.updated(at, address -> (parts(at)._2 :+ sent))
                    })
                }
              }
            }
            .flatMap(sendParts) >> targeted.traverse_ {
            case (_, Some(Right(Target(_, _, slot)))) => uncovered(topology, slot)
            case _                                    => F.unit
          }
        }
    }

    // to a node, counted on its connection, or to the node the client was opened with
    private def send(address: Option[RedisAddress], requests: Vector[Request[F]], batch: Batch[F]): F[Unit] =
      address
        .traverse(entered(_, requests.size))
        .attempt
        .flatMap {
          case Right(None)         => batch.claim.another.flatMap(part => seed.offer(Batch(requests, part, batch.timeout)))
          case Right(Some(opened)) =>
            batch.claim.another.flatMap(part => opened.connection.offer(Batch(tracked(opened, requests), part, batch.timeout)))
          case Left(error) => requests.traverse_(_.callback(Left(error)))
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
        batch: Batch[F]
    ): Request[F] =
      Request[F, request.A](
        request.protocol,
        {
          case Left(unavailable: ServerUnavailable) if redirections < MaxRedirections =>
            val resent = servedAfterRefresh(slot, at).flatMap {
              case Some(to) => send(Some(to), Vector(redirecting(request, Some(to), slot, redirections + 1, batch)), batch)
              case None     => request.callback(Left(unavailable))
            }
            supervisor.supervise(resent.handleErrorWith(e => request.callback(Left(e)))).void
          case Left(error: Err) if redirections < MaxRedirections =>
            def again(to: Option[RedisAddress], asking: Boolean, after: FiniteDuration): F[Unit] = {
              val asked  = Request[F, RESP](Protocol("ASKING", EmptyTuple).as(using RESPRead.raw), _ => F.unit)
              val resend = redirecting(request, to, slot, redirections + 1, batch)
              val sent   =
                F.sleep(after).whenA(after > Duration.Zero) >> send(to, if (asking) Vector(asked, resend) else Vector(resend), batch)
              supervisor.supervise(sent.handleErrorWith(e => request.callback(Left(e)))).void
            }
            Redirection.of(error, at.fold(fallbackHost)(_.host)) match {
              case Some(Redirection.Moved(movedSlot, to)) => moved(movedSlot, to) >> again(Some(to), asking = false, Duration.Zero)
              // ASKING lets in only the command after it, and a transaction's commands come after its MULTI
              case Some(Redirection.Ask(_)) if request.protocol.isInstanceOf[Protocol.Multi[?]] => request.callback(Left(error))
              case Some(Redirection.Ask(to))  => again(Some(to), asking = true, Duration.Zero)
              case Some(Redirection.TryAgain) => again(at, asking = false, TryAgainAfter)
              case None                       => request.callback(Left(error))
            }
          case reply => request.callback(reply)
        }
      )
  }
}
