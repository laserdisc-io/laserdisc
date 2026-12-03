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

  // the primary that serves each slot, by its address, or none, as when the cluster lost a slot's primary: any primary then gets the command
  // and says what's wrong
  final case class Topology(owners: Vector[Option[RedisAddress]]) {
    def moved(slot: Int, to: RedisAddress): Topology = Topology(owners.updated(slot, Some(to)))
    def any: Option[RedisAddress]                    = owners.collectFirst { case Some(address) => address }
  }

  // the primaries of CLUSTER SLOTS by the slots they serve: one announced with no host is on the host the client was given
  def topology(slots: ClusterP.Slots6_2, fallbackHost: Host): Topology = {
    val owners = Array.fill[Option[RedisAddress]](Routing.Slots)(None)
    slots.slots.foreach { case (range, info) =>
      val host = info.primary.host.filter(h => h.nonEmpty && h != "?").fold(Option(fallbackHost))(Host.from(_).toOption)
      host.foreach { h =>
        (range.from.value to range.to.value).foreach(owners(_) = Some(RedisAddress(h, info.primary.port)))
      }
    }
    Topology(owners.toVector)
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

  // where a request goes, and whether it's sent on where the cluster says
  private final case class Target(address: Option[RedisAddress], follows: Boolean)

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
          Ref.of[F, Map[RedisAddress, Deferred[F, Either[Throwable, Connection[F]]]]](Map.empty),
          Ref.of[F, Mode](if (mode == ClusterMode.Standalone) Mode.Standalone else Mode.Unknown),
          Ref.of[F, Option[Deferred[F, Either[Throwable, Mode]]]](None),
          Ref.of[F, Map[String, Option[Routing.Command]]](Map.empty),
          Ref.of[F, Boolean](false),
          Ref.of[F, Option[Int]](None),
          Ref.of[F, Option[Option[RedisAddress]]](None),
          Ref.of[F, RedisClient.impl.Kept](RedisClient.impl.Kept.none)
        ).tupled
      )
    } yield {
      val (nodes, known, detecting, described, refreshing, watched, typed, settings) = state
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
        refreshing,
        watched,
        typed,
        settings
      )
    }

  private final class Router[F[_]](
      seed: Connection[F],
      open: (RedisAddress, RedisClient.impl.Kept) => Resource[F, Connection[F]],
      mode: ClusterMode,
      fallbackHost: Host,
      speaking: RESPVersion,
      supervisor: Supervisor[F],
      releases: Ref[F, List[F[Unit]]],
      nodes: Ref[F, Map[RedisAddress, Deferred[F, Either[Throwable, Connection[F]]]]],
      known: Ref[F, Mode],
      detecting: Ref[F, Option[Deferred[F, Either[Throwable, Mode]]]],
      described: Ref[F, Map[String, Option[Routing.Command]]],
      refreshing: Ref[F, Boolean],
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
            case Right(Target(address, _)) => foreverOn(address, protocol, 0, asking = false)
            case Left(refused)             => F.pure(Left(refused))
          }
        case Right(_)    => seed.sendForever(protocol)
        case Left(error) => F.pure(Left(error))
      }
    }

    private def foreverOn[A](address: Option[RedisAddress], protocol: Protocol[A], redirections: Int, asking: Boolean): F[Maybe[A]] =
      address.fold(F.pure(seed))(connectionTo).attempt.flatMap {
        case Left(error)       => F.pure(Left(error))
        case Right(connection) =>
          val asked = Claim[F].flatMap { claim =>
            val request = Request[F, RESP](Protocol("ASKING", EmptyTuple).as(using RESPRead.raw), _ => F.unit)
            connection.offer(Batch(Vector(request), claim, 30.seconds))
          }
          (asked.whenA(asking) >> connection.sendForever(protocol)).flatMap {
            case Left(error: Err) if redirections < MaxRedirections =>
              Redirection.of(error, address.fold(fallbackHost)(_.host)) match {
                case Some(Redirection.Moved(slot, to)) => moved(slot, to) >> foreverOn(Some(to), protocol, redirections + 1, asking = false)
                case Some(Redirection.Ask(to))         => foreverOn(Some(to), protocol, redirections + 1, asking = true)
                case Some(Redirection.TryAgain)        =>
                  F.sleep(TryAgainAfter) >> foreverOn(address, protocol, redirections + 1, asking = false)
                case None => F.pure(Left(error))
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
          val told      = log.info("The server runs as a cluster: commands go to the primaries that serve their keys")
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
    private def connectionTo(address: RedisAddress): F[Connection[F]] =
      Deferred[F, Either[Throwable, Connection[F]]].flatMap { opened =>
        nodes
          .modify { all =>
            all.get(address) match {
              case Some(opening) => all -> opening.get
              case None          =>
                val opening = F.uncancelable { _ =>
                  settings.get.flatMap(open(address, _).allocated.attempt).flatMap {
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
            (typed.set(None) >> watched.set(None)).whenA(ends).as(Right(Target(at, follows = false)))
          case None if everyNode.isDefined => F.pure(Left(EveryNodeCommandRefused(everyNode.getOrElse(name))))
          case None                        =>
            request.protocol match {
              case _: Protocol.Multi[?] =>
                // a transaction refused leaves the watch as it is, as the server still has it
                watched.modify { slot =>
                  val all = (slot.toList ++ slots).distinct
                  if (inOne(all, complete)) None -> Right(Target(owner(all.headOption), follows = slot.isEmpty))
                  else slot                      -> Left(CrossSlotRefused("MULTI", all))
                }
              case _ =>
                name match {
                  case "WATCH" =>
                    watched.modify { slot =>
                      val all = (slot.toList ++ slots).distinct
                      if (inOne(all, complete)) all.headOption -> Right(Target(owner(all.headOption), follows = true))
                      else slot                                -> Left(CrossSlotRefused(name, all))
                    }
                  case "MULTI" =>
                    watched.get.flatMap { slot =>
                      val at = owner(slot)
                      typed.set(Some(at)).as(Right(Target(at, follows = false)))
                    }
                  case "UNWATCH" | "EXEC" | "DISCARD" | "RESET" =>
                    watched.getAndSet(None).map(slot => Right(Target(owner(slot), follows = false)))
                  case _ =>
                    F.pure(
                      if (inOne(slots, complete)) Right(Target(owner(slots.headOption), follows = true))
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
          (seed :: opened).traverse { connection =>
            (Deferred[F, Maybe[request.A]], batch.claim.another).flatMapN { (reply, part) =>
              connection
                .offer(Batch(Vector(Request[F, request.A](request.protocol, reply.complete(_).void)), part, batch.timeout))
                .as(reply)
            }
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
                  case None                                  => sendParts(parts) >> everyConnection(request, batch).as(Vector.empty)
                  case Some(Left(refused))                   => request.callback(Left(refused)).as(parts)
                  case Some(Right(Target(address, follows))) =>
                    val sent = if (follows) redirecting(request, address, 0, batch) else request
                    F.pure(parts.indexWhere(_._1 == address) match {
                      case -1 => parts :+ (address -> Vector(sent))
                      case at => parts.updated(at, address -> (parts(at)._2 :+ sent))
                    })
                }
              }
            }
            .flatMap(sendParts)
        }
    }

    // to a primary, or to the node the client was opened with
    private def send(address: Option[RedisAddress], requests: Vector[Request[F]], batch: Batch[F]): F[Unit] =
      address.fold(F.pure(seed))(connectionTo).attempt.flatMap {
        case Right(connection) => batch.claim.another.flatMap(part => connection.offer(Batch(requests, part, batch.timeout)))
        case Left(error)       => requests.traverse_(_.callback(Left(error)))
      }

    // a request whose reply says it goes elsewhere is sent there, as part of the same send, without its caller hearing of it: after a
    // MOVED, to the primary that serves the slot now, which the client goes on using; after an ASK, to the node importing the slot, with
    // ASKING before it; after a TRYAGAIN, to the same node a moment later. A transaction refused this way didn't run, so it's sent again too,
    // unless keys were watched for it, as the watch stays where it was, or the reply is an ASK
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
