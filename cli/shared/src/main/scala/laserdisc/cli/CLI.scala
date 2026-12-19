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
package cli

import java.nio.charset.StandardCharsets.{ISO_8859_1, UTF_8}
import _root_.fs2.{Pipe, Stream, io, text}
import _root_.fs2.io.file.{Files, Path}
import _root_.fs2.io.net.Network
import cats.effect.*
import cats.effect.std.Semaphore
import cats.data.ValidatedNel
import cats.syntax.all.*
import com.monovore.decline.{Command, Help, Opts}
import laserdisc.fs2.*
import laserdisc.protocol.{Feed, Forever, RESPRead}

import scala.concurrent.duration.*

object CLI extends IOApp { self =>

  private final val logo =
    """
      |                                            ,,,,'''''',,,,
      |                                   ./oydmNmmmmmmmmmmmmmmmmmmNmdyo/-
      |                              `/sdNmmmmmmNNNNMMMMMMMMMMMMMMNNNmmmmNNds/`
      |                           -odNmddmNNNNNMMMMMMMMMMMMMMMMMMMMMMMMMMNNmmmNms:
      |                        -smmddmNNNNNNNNNNMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMNmmNNy-
      |                     `+dmddNNNNNNNNNNNNNNNNMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMNmmNmo`
      |                   `oNddmNNNNNNNNNNNNNNNNNNNNNNNMMMMMMMMMMMMMMMMMMMMMMMMMMMMMNmmNs.
      |                  +NddNNNNNNNNNNNNNNNNNNNNNNNNNNNMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMNmmNs`
      |                -mdhNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNMMMMMMMMMMMMMMMMMMMMMMMMMMMMMNdmN/
      |               sNhmNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMNdNh`
      |             `ddhNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMNdNN-
      |            .mhdNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMmmM:
      |           `mymNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNMMMMMMMMMMMMMMMMMMMMMMMMMMMMMmmM:
      |           dhdNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNMMMMMMMMMMMMMMMMMMMMMMMMMMMMmmN-
      |          odhNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNmddddddddmNMMNNNNMMMMMMMMMMMMMMMMMMMMMMMMMMdmh
      |         .NsNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNhyhdmmNNNmmmdhhdNMNNNNMMMMMMMMMMMMMMMMMMMNNNNNNss
      |         symNNNNNNNNNNNNNNNNNNNNNNNNNNNNNyydNNmNNNNmmNNNNmdydMMNNNMMMMMMMMMNNNNNNNNNNNNNNNd.
      |         NsNNNNNNNNNNNNNNNNNNNNNNNNNNNNmohNNNNmmmmmmmmmNNNNmyyNMNNNNNNNNNNNNNNNNNNNNNNNNNNN/
      |        -dhNNNNNNNNNNNNNNNNNNNNNNNNNNNNohNNNNNmy+:--:oyNNNNNNysNNNNNNNNNNNNNNNNNNNNNNNNNNNNs`
      |        +hdNNNNNNNNNNNNNNNNNNNNNNNNNNNysNNNNNd:`      ./dNNNNdodNNNNNNNNNNNNNNNNNNNNNNNNNNNh.
      |        /ymNNNNNNNNNNNNNNNNNNNNNNNNNNNsyNNNNN/`        .+NNNNmshNNNNNNNNNNNNNNNNNNNNNNNNNNNd.
      |        -ymNNNNNNNNNNNNNNNNNNNNNNNNNNNssNNNNNo.        -sNNNNmodNNNNNNNNNNNNNNNNNNNNNNNNNNNd.
      |         shNNNNNNNNNNNNNNNNNNNNNNNNNNNm+dNNNNms-`    `:sNNNNNh+NNNNNNNNNNNNNNNNNNNNNNNNNNNNy`
      |         :sNNNNNNNNNNNNNNNNNNNNNNNNNNNNhodNNNNNmhyssyhNNNNNNh+mNNNNNNNNNNNNNNNNNNNNNNNNNNNNo
      |          /NNNNNNNNNNNNNNNNNNNNNNNNNNNNNdoymNNNNNNNNNNNNNNmssmNNNNNNNNNNNNNNNNNNNNNNNNNNNNm:
      |          .hNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNhssdmNNNNNNNmmhssdNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNy`
      |           :mNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNmhysssssssyydNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNm-
      |           `oNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNm+
      |            `sNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNo`
      |             `sNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNmo`
      |              `omNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNm+`
      |                /dNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNd:
      |                 .smNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNmo`
      |                   -ymNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNmy-
      |                     :ymNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNmy-
      |                       -sdNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNdo.
      |                         `:ydNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNds:`
      |                            `:ohmmmNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNNmmmho-`
      |                                .:oydmmmmmmmmmmmmmmmmmmmmmmmmmmmmdy+:`
      |                                    ``-/+syhddmmmmmmmmmmddhys+/-`
      |                                             ````....````
      |""".stripMargin

  private final val bufSize = 10 * 1024

  // how long a command may take: as long as it takes, as with redis-cli, so that a slow one isn't cut off and its connection dropped
  private[cli] final val timeLimit: FiniteDuration = FiniteDuration(Long.MaxValue, NANOSECONDS)

  // a password can also come from REDISCLI_AUTH, as with redis-cli, so that it isn't shown in the list of running programs
  override final def run(args: List[String]): IO[ExitCode] =
    std.Env[IO].get("REDISCLI_AUTH").flatMap { password =>
      val env = password.filter(_.nonEmpty).map("REDISCLI_AUTH" -> _).toMap
      impl.session(args, env, io.stdin[IO](bufSize), io.stdout[IO], timeLimit)
    }

  private[cli] object impl {
    // what's typed is sent on a connection the prompt shares with the next commands, each taking the next reply: these would leave it
    // out of step, or closed
    def refusal(command: String, args: List[String], resp3: Boolean = false): Option[String] = {
      def is(names: String*)                     = names.exists(_.equalsIgnoreCase(command))
      def refused(typed: String, reason: String) = Some(s"$typed isn't supported here, as $reason")

      if (is("SUBSCRIBE", "PSUBSCRIBE", "SSUBSCRIBE", "MONITOR")) refused(command, "its messages keep coming after the reply")
      else if (is("UNSUBSCRIBE", "PUNSUBSCRIBE", "SUNSUBSCRIBE")) refused(command, "it replies once for each channel")
      else if (is("SYNC", "PSYNC")) refused(command, "it turns the connection over to replication")
      else if (is("REPLCONF")) refused(command, "it's for replicas, and some of its forms get no reply")
      else if (is("CLIENT") && args.size >= 2 && args.head.equalsIgnoreCase("REPLY") && !args(1).equalsIgnoreCase("ON"))
        refused(s"$command ${args.take(2).mkString(" ")}", "the server would stop replying")
      else if (is("CLIENT") && args.headOption.exists(_.equalsIgnoreCase("CACHING")) && cachingOf(args).isEmpty)
        refused((command :: args).mkString(" "), "CLIENT CACHING takes YES or NO")
      else if (is("HELLO") && args.headOption.contains("3") && !resp3)
        refused(s"$command 3", "the prompt speaks RESP2. Start the prompt with -3 to speak RESP3")
      else if (is("HELLO") && args.exists(_.equalsIgnoreCase("AUTH")))
        refused(s"$command AUTH", "a new connection would forget it. Start the prompt with -a, and --user if there's one")
      else if (is("RESET")) refused(command, "it would log out and go back to database 0. Start the prompt again to change them")
      else if (is("QUIT")) refused(command, "the server would close the connection. To leave, press Ctrl-D")
      else if (is("AUTH")) refused(command, "a new connection would forget it. Start the prompt with -a, and --user if there's one")
      else if (is("SELECT")) refused(command, "a new connection would forget it. Start the prompt with -n")
      else None
    }

    // CLIENT CACHING's YES or NO, as typed after CLIENT: whether it caches
    private def cachingOf(args: List[String]): Option[Boolean] =
      args match {
        case sub :: yesNo :: Nil if sub.equalsIgnoreCase("CACHING") && yesNo.equalsIgnoreCase("YES") => Some(true)
        case sub :: yesNo :: Nil if sub.equalsIgnoreCase("CACHING") && yesNo.equalsIgnoreCase("NO")  => Some(false)
        case _                                                                                       => None
      }

    // the commands that change the connection or a transaction typed one command at a time, which CLIENT CACHING isn't sent with
    private final val NotCached: Set[String] =
      Set("CLIENT", "HELLO", "READONLY", "READWRITE", "MULTI", "EXEC", "DISCARD", "WATCH", "UNWATCH")

    // what's sent for a command typed: the command, with the CLIENT CACHING typed before it, if one was
    private[cli] final case class Sending(protocol: Protocol.Single[RESP], cached: Option[Boolean])

    // a CLIENT CACHING typed is held, then sent with the command typed after it, as it applies to that command only: sent alone, it could
    // apply to another. In a transaction typed one command at a time it's sent as typed, as the server queues it right before the command
    // after it. Gives what's held after the command typed, and what to show for it, or what to send
    private[cli] def pairing(
        inTransaction: Boolean,
        held: Option[Boolean],
        typed: Protocol.Single[RESP]
    ): (Option[Boolean], Either[String, Sending]) = {
      val caching = if (typed.command.equalsIgnoreCase("CLIENT")) cachingOf(typed.parameters.map(_.value).toList) else None
      (caching, held) match {
        case (Some(on), Some(_)) if !inTransaction => Some(on) -> Left("(sent with the next command, instead of the CLIENT CACHING before)")
        case (Some(on), None) if !inTransaction    => Some(on) -> Left("(sent with the next command)")
        case (_, Some(_)) if NotCached.exists(_.equalsIgnoreCase(typed.command)) =>
          held -> Left(s"(error) ${typed.command} isn't supported here after CLIENT CACHING, which is sent with the command after it")
        case _ => None -> Right(Sending(typed, held))
      }
    }

    private def forNow(reason: Throwable): Boolean = reason match {
      case refused: Err => RedisClient.impl.refusedForNow(refused)
      case _            => false
    }

    // an error's message, which can hold what the server sent, or the error itself when it has none. A command meant for every node of a
    // cluster is sent to each with a prompt of its own
    private def messageOf(error: Throwable): String = error match {
      case EveryNodeCommandRefused(command) =>
        s"$command is meant for every node of the cluster, so it wasn't sent to one: send it to each, with the prompt started without -c"
      case _ => RESPFormat.printable(Option(error.getLocalizedMessage).getOrElse(error.toString))
    }

    // how the prompt connects with TLS: checking the server's certificate against the authorities the system trusts, or those of a file, or
    // not checking it at all
    sealed trait TlsWith
    object TlsWith {
      case object SystemTrust                    extends TlsWith
      final case class Authorities(file: String) extends TlsWith
      case object NoChecks                       extends TlsWith
    }

    // what the prompt connects to and how: each connection logs in and selects the database first, so a new one does too
    final case class Options(
        host: Host,
        port: Port,
        credentials: Option[Credentials],
        database: Option[DbIndex],
        tls: Option[TlsWith] = None,
        resp3: Boolean = false,
        cluster: Boolean = false
    )

    // what comes after -a or --user can't start with -, as it's more likely the next option than a password or a user. What came isn't
    // shown, as it may be the password
    private def notAnOption(what: String)(value: String): ValidatedNel[String, String] =
      if (value.startsWith("-")) s"please supply $what, which can't start with -".invalidNel else value.validNel

    private def key(what: String)(value: String): ValidatedNel[String, Key] =
      Key.from(value).leftMap(_ => s"please supply $what").toValidatedNel

    private val host = Opts.argument[String]("host").mapValidated(h => Host.from(h).leftMap(_ => s"$h isn't a host").toValidatedNel)
    private val port =
      Opts.argument[Int]("port").mapValidated(p => Port.from(p).leftMap(_ => s"$p isn't a port from 1 to 65535").toValidatedNel)

    // -a is used instead of REDISCLI_AUTH, which can hold a password starting with -
    private val password: Opts[Option[Key]] = (
      Opts.option[String]("password", "The password to log in with.", short = "a", metavar = "password").orNone,
      Opts.env[String]("REDISCLI_AUTH", "The password to log in with, if -a isn't given.", metavar = "password").orNone
    ).tupled.mapValidated {
      case (Some(typed), _)  => notAnOption("a password after -a")(typed).andThen(key("a password after -a")).map(Some(_))
      case (None, Some(env)) => key("a password in REDISCLI_AUTH")(env).map(Some(_))
      case (None, None)      => None.validNel
    }

    private val user = Opts
      .option[String]("user", "The user to log in as, with the password of -a or REDISCLI_AUTH.", metavar = "user")
      .mapValidated(notAnOption("a user after --user")(_).andThen(key("a user after --user")))
      .orNone

    private val database = Opts
      .option[Int]("database", "The database to use, from 0. It's 0 if not given.", short = "n", metavar = "number")
      .mapValidated(n => DbIndex.from(n).leftMap(_ => s"$n isn't a database number from 0").toValidatedNel)
      .orNone

    private val tls: Opts[Option[TlsWith]] = (
      Opts.flag("tls", "Connect with TLS, checking the server's certificate against the authorities the system trusts.").orFalse,
      Opts.option[String]("cacert", "With --tls, trust the certificate authorities in this PEM file instead.", metavar = "file").orNone,
      Opts
        .flag("insecure", "With --tls, don't check the server's certificate, so that anyone in between could pose as the server.")
        .orFalse
    ).tupled.mapValidated {
      case (false, None, false)  => None.validNel
      case (false, Some(_), _)   => "please supply --tls as well as --cacert".invalidNel
      case (false, None, true)   => "please supply --tls as well as --insecure".invalidNel
      case (true, Some(_), true) => "please supply --cacert or --insecure, not both".invalidNel
      case (true, Some(file), _) => Some(TlsWith.Authorities(file)).validNel
      case (true, None, true)    => Some(TlsWith.NoChecks).validNel
      case (true, None, false)   => Some(TlsWith.SystemTrust).validNel
    }

    private val resp3 = Opts
      .flag("resp3", "Speak RESP3, as HELLO 3 does, and show the tracking notices CLIENT TRACKING ON sends as they come.", short = "3")
      .orFalse

    private val cluster = Opts
      .flag(
        "cluster",
        "When the server runs as a cluster, send each command to the node that serves its keys, as redis-cli -c does.",
        short = "c"
      )
      .orFalse

    private val command =
      Command("laserdisc-cli", "An interactive prompt for sending commands to a Redis, Valkey, KeyDB or Dragonfly server.")(
        (host, port, password, user, database, tls, resp3, cluster).tupled.mapValidated {
          case (_, _, None, Some(_), _, _, _, _) => "please supply the password with -a or REDISCLI_AUTH as well as --user".invalidNel
          case (h, p, login, name, database, tls, resp3, cluster) =>
            Options(h, p, login.map(Credentials(name, _)), database, tls, resp3, cluster).validNel
        }
      )

    private final val Certificate = "-----BEGIN CERTIFICATE-----"

    // a character no input has, as it's read a character for each byte, each from 0 to 255
    private final val EndOfInput = "\uffff"

    // the authorities' file is read once, before connecting. Without checks, the name on the certificate isn't checked either
    private def tlsOf(choice: TlsWith): Resource[IO, Tls[IO]] =
      choice match {
        case TlsWith.SystemTrust       => Tls.system[IO]
        case TlsWith.NoChecks          => Network[IO].tlsContext.insecureResource.map(Tls(_, checkServerName = false))
        case TlsWith.Authorities(file) =>
          Resource
            .eval(Files[IO].readUtf8(Path(file)).compile.string)
            // checked here, as each platform otherwise finds out at a different time: Node.js only once it connects
            .evalTap(pem => IO.raiseError(new IllegalArgumentException("there's no certificate in it")).unlessA(pem.contains(Certificate)))
            .flatMap(TrustedAuthorities.context)
            .map(Tls(_))
            .adaptError { case e => new Exception(s"can't read the certificate authorities in $file: ${messageOf(e)}", e) }
      }

    // the host and the port, then -a for the password, or else REDISCLI_AUTH in env, --user for the user, which needs a password too, -n
    // for the database, --tls, with --cacert or --insecure, to connect with TLS, and -3 to speak RESP3. --help, or a mistake, gives what to
    // type
    def options(args: List[String], env: Map[String, String] = Map.empty): Either[Help, Options] = command.parse(args, env)

    def session(
        args: List[String],
        env: Map[String, String],
        in: Stream[IO, Byte],
        out: Pipe[IO, Byte, Nothing],
        timeout: FiniteDuration
    ): IO[ExitCode] = {
      def write(msg: String): IO[Unit] = Stream.emit(msg).through(text.utf8.encode).through(out).compile.drain

      options(args, env) match {
        case Right(chosen) => write(s"$logo$LF") >> mkStream(chosen, in, out, timeout).compile.lastOrError
        case Left(help)    => write(s"$help$LF").as(if (help.errors.isEmpty) ExitCode.Success else ExitCode.Error)
      }
    }

    // one command at a time, on a client of its own, so that a command typed with a wait of 0 can wait for as long as it takes
    def mkStream(options: Options, in: Stream[IO, Byte], out: Pipe[IO, Byte, Nothing], timeout: FiniteDuration): Stream[IO, ExitCode] =
      Stream.resource(options.tls.traverse(tlsOf).attempt).flatMap {
        case Left(error) =>
          Stream.eval(Stream.emit(s"ERROR ${messageOf(error)}$LF").through(text.utf8.encode).through(out).compile.drain.as(ExitCode.Error))
        case Right(tls) => connected(options, tls, in, out, timeout)
      }

    private def connected(
        options: Options,
        tls: Option[Tls[IO]],
        in: Stream[IO, Byte],
        out: Pipe[IO, Byte, Nothing],
        timeout: FiniteDuration
    ): Stream[IO, ExitCode] = {
      // as redis-cli, to the server given, even when it runs as a cluster, unless with -c, and only a client speaking RESP3 gets the
      // tracking notices of its own connection
      val routing = if (options.cluster) ClusterMode.Detect() else ClusterMode.Standalone
      val connecting: Resource[IO, (DedicatedClient[IO], Stream[IO, Either[Feed.Unreadable, Feed.Invalidation]])] =
        if (options.resp3)
          RedisClient
            .resp3[IO]
            .dedicated(
              options.host,
              options.port,
              credentials = options.credentials,
              database = options.database,
              tls = tls,
              cluster = routing
            )
            .map(redis => (redis, redis.invalidations))
        else
          RedisClient
            .resp2[IO]
            .dedicated(
              options.host,
              options.port,
              credentials = options.credentials,
              database = options.database,
              tls = tls,
              cluster = routing
            )
            .map(redis => (redis, Stream.empty))

      Stream
        .resource(connecting)
        .evalMap { case (redisClient, notices) =>
          (Semaphore[IO](1), IO.ref(false), IO.ref(false), IO.ref(Option.empty[Boolean]), IO.ref(false)).flatMapN {
            case (screen, waiting, tracking, held, inTransaction) =>
              val database   = options.database.filter(_.value != 0).fold("")(db => s"[${db.value}]")
              val promptText = s"${options.host}:${options.port}$database> "

              def write(msg: String): IO[Unit] = Stream.emit(msg).through(text.utf8.encode).through(out).compile.drain

              // what's shown goes out whole, as a notice can come at any time; a prompt means no command is waiting for its reply
              val emptyPrompt: IO[Unit]         = screen.permit.surround(waiting.set(false) >> write(promptText))
              def prompt(msg: String): IO[Unit] = screen.permit.surround(waiting.set(false) >> write(msg + promptText))

              // a notice that comes while a command waits for its reply is shown before the reply; one that comes at the prompt ends the
              // line there and prompts again. Only those after CLIENT TRACKING ON at the prompt are shown, as after a new connection the
              // client says everything is invalidated, tracking or not
              def notice(received: Either[Feed.Unreadable, Feed.Invalidation]): IO[Unit] = {
                val shown = received match {
                  case Right(Feed.Invalidation.Keys(keys)) =>
                    s"invalidate: ${keys.map(key => RESPFormat.printable(key.value)).mkString(", ")}"
                  case Right(Feed.Invalidation.Everything) => "invalidate: everything"
                  case Left(unreadable)                    => s"ERROR ${messageOf(unreadable.error)}"
                }
                screen.permit.surround {
                  (tracking.get, waiting.get).flatMapN {
                    case (false, _)    => IO.unit
                    case (true, true)  => write(s"<<< $shown$LF")
                    case (true, false) => write(s"$LF<<< $shown$LF$promptText")
                  }
                }
              }

              // CLIENT TRACKING ON or OFF, typed: whether it turns tracking on
              def turnsTracking(protocol: Protocol.Single[RESP]): Option[Boolean] =
                protocol.parameters.map(_.value).toList match {
                  case sub :: onOff :: _ if protocol.command.equalsIgnoreCase("CLIENT") && sub.equalsIgnoreCase("TRACKING") =>
                    if (onOff.equalsIgnoreCase("ON")) Some(true) else if (onOff.equalsIgnoreCase("OFF")) Some(false) else None
                  case _ => None
                }

              // a send that fails, as when it times out, shows the error like a reply would, and the prompt carries on
              def send(sending: Sending): IO[(Maybe[RESP], Long, Boolean)] = {
                val protocol = sending.protocol
                val cached   = sending.cached.fold[Protocol[RESP]](protocol)(Protocol.cachedNeeding[RESP, RESPVersion](_, protocol))
                val forever  = Forever.from(protocol).map(forever => sending.cached.fold(forever)(forever.cached))
                val name     = Ascii.upper(protocol.command)
                for {
                  _                     <- screen.permit.surround(waiting.set(true))
                  startTime             <- IO(System.nanoTime())
                  maybeProtocolResponse <- forever.fold(redisClient.send(cached, timeout))(redisClient.send(_)).attempt.map(_.flatten)
                  endTime               <- IO(System.nanoTime())
                  _ <- turnsTracking(protocol).traverse_(on => tracking.set(on).whenA(maybeProtocolResponse == Right(Str("OK"))))
                  _ <- inTransaction.set(true).whenA(name == "MULTI" && maybeProtocolResponse == Right(Str("OK")))
                  _ <- inTransaction.set(false).whenA(name == "EXEC" || name == "DISCARD")
                  raw = RESPFormat.isRaw(protocol.command, protocol.parameters.map(_.value).toList)
                } yield (maybeProtocolResponse, endTime - startTime, raw)
              }

              val protocol: Pipe[IO, String, Protocol.Single[RESP]] =
                _.map(CommandLine.parse(_, ISO_8859_1)).flatMap {
                  case Left(error)            => Stream.exec(prompt(s"(error) $error$LF"))
                  case Right(Nil)             => Stream.exec(emptyPrompt)
                  case Right(command :: args) =>
                    val name = new String(command.toArray, UTF_8)
                    refusal(name, args.map(arg => new String(arg.toArray, UTF_8)), options.resp3) match {
                      case Some(reason) => Stream.exec(prompt(s"(error) $reason$LF"))
                      case None         => Stream.emit(Protocol(name, args.map(Bulk(_))).as(using RESPRead.raw))
                    }
                }

              emptyPrompt >>
                in
                  // a character for each byte, so that what isn't UTF-8 is sent as it was typed: a line is split at its ASCII newline
                  .chunks
                  .map(chunk => new String(chunk.toArray, ISO_8859_1))
                  // the end of input is marked, so that each line goes out once it's typed: input ending with a newline, or empty, has only
                  // the mark last, which isn't a line typed, and its prompt would be shown twice
                  .append(Stream.emit(EndOfInput))
                  .through(text.lines)
                  .flatMap {
                    case EndOfInput                        => Stream.empty
                    case last if last.endsWith(EndOfInput) => Stream.emit(last.dropRight(EndOfInput.length))
                    case line                              => Stream.emit(line)
                  }
                  .through(protocol)
                  .evalMap { typed =>
                    (inTransaction.get, held.get).flatMapN { (transaction, before) =>
                      val (after, next) = pairing(transaction, before, typed)
                      held.set(after) >> next.fold(shown => prompt(s"$shown$LF").as(None), send(_).map(Some(_)))
                    }
                  }
                  .unNone
                  // a CLIENT CACHING typed last, with no command after it, isn't sent
                  .append(Stream.exec(held.get.flatMap { last =>
                    screen.permit
                      .surround(write(s"$LF(the last CLIENT CACHING wasn't sent, as no command came after it)"))
                      .whenA(last.isDefined)
                  }))
                  .evalMap {
                    // the server refusing the password or the database would refuse every command, so the prompt stops; one refusing for
                    // now, as with too many clients, is shown like any other error, and the client connects again
                    case (Left(refused @ ConnectionSetupRefused(_, reason)), _, _) if !forNow(reason) =>
                      screen.permit.surround(write(s"ERROR ${messageOf(refused)}$LF")).as(true)
                    case (reply, nanos, raw) =>
                      val ms    = nanos.toDouble / 1000000d
                      val shown = reply match {
                        case Left(err: Err)     => RESPFormat.format(err)
                        case Left(e)            => s"ERROR ${messageOf(e)}"
                        case Right(resp) if raw => RESPFormat.formatRaw(resp)
                        case Right(resp)        => RESPFormat.format(resp)
                      }
                      // a reply of several lines, as an array, has them lined up under the first, after <<<
                      prompt(f"<<< ${shown.replace(LF, s"$LF    ")} - [$ms%.2fms]$LF").as(false)
                  }
                  .concurrently(notices.evalMap(notice))
                  .exists(identity)
                  .compile
                  .lastOrError
                  // at the end of input the last prompt's line is ended, so that what comes next starts on a line of its own; a refusal
                  // ended its own
                  .flatTap(refused => screen.permit.surround(write(LF)).unlessA(refused))
                  .map(refused => if (refused) ExitCode.Error else ExitCode.Success)
          }
        }
    }
  }
}
