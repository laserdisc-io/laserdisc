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

import _root_.fs2.Stream
import cats.effect.{IO, Resource}
import cats.syntax.all.*
import laserdisc.fs2.literals.*
import laserdisc.protocol.{Feed, NullReply}
import laserdisc.protocol.Feed.Message
import munit.CatsEffectSuite

import java.util.concurrent.TimeoutException
import scala.concurrent.duration.*

final class RedisSubscriberBehaviourSpec extends CatsEffectSuite {

  override val munitIOTimeout: Duration = 30.seconds

  // a server that reads this many commands, keeping them, and then sends the reply and closes the connection
  private def serving(commands: Int)(reply: String): Resource[IO, (Port, IO[List[RESP]])] =
    Resource.eval(IO.ref(List.empty[RESP])).flatMap { seen =>
      FakeRedisServer((_, in) => in.take(commands.toLong).evalMap(c => seen.update(_ :+ c)).drain ++ Stream.emit(reply)).map(_ -> seen.get)
    }

  // a server that answers each command as it reads it, by the command's name, keeping them in order
  private def answering(reply: String => String): Resource[IO, (Port, IO[List[RESP]])] =
    Resource.eval(IO.ref(List.empty[RESP])).flatMap { seen =>
      FakeRedisServer { (_, in) =>
        in.evalMap { c =>
          val name = c match {
            case Arr(Bulk(name) :: _) => name
            case _                    => ""
          }
          // the PINGs that keep the connection alive aren't kept
          seen.update(_ :+ c).unlessA(name == "PING").as(reply(name))
        }
      }.map(_ -> seen.get)
    }

  private def command(params: String*): RESP = Arr(params.toList.map(Bulk(_)))

  private val feed: Feed[Message[String]] = laserdisc.redis_6_2.subscribe[String](OneOrMoreKeys.unsafeFrom(List(Key("a"), Key("b"))))
  private val subscribing                 = command("SUBSCRIBE", "a", "b")

  private def confirmation(name: String, count: Int)  = s"*3\r\n$$9\r\nsubscribe\r\n$$${name.length}\r\n$name\r\n:$count\r\n"
  private def message(channel: String, value: String) =
    s"*3\r\n$$7\r\nmessage\r\n$$${channel.length}\r\n$channel\r\n$$${value.length}\r\n$value\r\n"

  private val confirmed = confirmation("a", 1) + confirmation("b", 2)

  private def read(channel: String, value: String): Either[Feed.Unreadable, Message[String]] =
    Right(Message(Key.unsafeFrom(channel), value))

  test("a message that arrives between two confirmations isn't lost") {
    serving(1)(confirmation("a", 1) + message("a", "early") + confirmation("b", 2) + message("b", "late")).use { case (port, _) =>
      RedisSubscriber[IO]
        .to("127.0.0.1", port, feed)
        .use(_.take(2).compile.toList)
        .assertEquals(List(read("a", "early"), read("b", "late")))
    }
  }

  test("a run that stops early leaves the next messages for the next run") {
    serving(1)(confirmed + message("a", "first") + message("b", "second")).use { case (port, _) =>
      RedisSubscriber[IO]
        .to("127.0.0.1", port, feed)
        .use { messages =>
          IO.sleep(200.millis) >> (messages.take(1).compile.toList, messages.take(1).compile.toList).tupled
        }
        .assertEquals(List(read("a", "first")) -> List(read("b", "second")))
    }
  }

  test("a message that can't be read is handed over as it arrived, and the next ones still come, also while confirming") {
    val noChannel = message("", "lost")
    serving(1)(confirmation("a", 1) + noChannel + confirmation("b", 2) + noChannel + message("a", "next")).use { case (port, _) =>
      RedisSubscriber[IO]
        .to("127.0.0.1", port, feed)
        .use(_.take(3).compile.toList)
        .map { received =>
          val unreadable: RESP = Arr(Bulk("message"), Bulk(""), Bulk("lost"))
          assertEquals(received.map(_.left.map(_.message)), List(Left(unreadable), Left(unreadable), read("a", "next")))
        }
    }
  }

  test("a message whose reader throws is handed over as it arrived, and the next ones still come") {
    implicit val throwingOnBad: Read[Bulk, Checked] = Read.instance {
      case Bulk("bad") => throw new IllegalStateException("thrown")
      case Bulk(s)     => Right(Checked(s))
    }
    val checking = laserdisc.redis_6_2.subscribe[Checked](OneOrMoreKeys.unsafeFrom(List(Key("a"), Key("b"))))
    serving(1)(confirmed + message("a", "bad") + message("a", "next")).use { case (port, _) =>
      RedisSubscriber[IO]
        .to("127.0.0.1", port, checking)
        .use(_.take(2).compile.toList)
        .map { received =>
          assertEquals(received.map(_.left.map(_.error.getMessage)), List(Left("thrown"), Right(Message(Key("a"), Checked("next")))))
        }
    }
  }

  test("the stream fails when the server replies with an error") {
    serving(1)(confirmed + "-ERR boom\r\n").use { case (port, _) =>
      RedisSubscriber[IO].to("127.0.0.1", port, feed).use(_.compile.toList).attempt.map { outcome =>
        assertEquals(outcome.left.map(_.getMessage), Left("ERR boom"))
      }
    }
  }

  test("a message bigger than maxReplySize fails the stream with ReplyTooBig, after the messages before it") {
    serving(1)(confirmed + message("a", "small") + message("a", "v" * 2000)).use { case (port, _) =>
      RedisSubscriber[IO]
        .withMaxReplySize(PosInt.unsafeFrom(1000))
        .to("127.0.0.1", port, feed)
        .use(messages => messages.evalTap(m => IO(assertEquals(m, read("a", "small")))).compile.drain)
        .attempt
        .map {
          case Left(ReplyTooBig(_, limit)) => assertEquals(limit, 1000)
          case other                       => fail(s"expected ReplyTooBig, got $other")
        }
    }
  }

  test("a message that arrives between two confirmations comes in the first run only") {
    serving(1)(confirmation("a", 1) + message("a", "early") + confirmation("b", 2) + message("b", "late")).use { case (port, _) =>
      RedisSubscriber[IO]
        .to("127.0.0.1", port, feed)
        .use { messages =>
          (messages.take(1).compile.toList, messages.take(1).compile.toList).tupled
        }
        .assertEquals(List(read("a", "early")) -> List(read("b", "late")))
    }
  }

  test("running the stream after the subscriber is closed fails with ClientTerminated, instead of waiting for messages that won't come") {
    serving(1)(confirmed).use { case (port, _) =>
      RedisSubscriber[IO].to("127.0.0.1", port, feed).use(IO.pure).flatMap { messages =>
        messages.compile.toList.attempt.timeout(5.seconds).map(outcome => assertEquals(outcome, Left(ClientTerminated)))
      }
    }
  }

  test("a stream running when the subscriber is closed fails with ClientTerminated") {
    // a server that confirms, then keeps the connection open with nothing more to say
    val staying = FakeRedisServer((_, in) => in.take(1).drain ++ Stream.emit(confirmed) ++ Stream.never[IO])
    staying.use { port =>
      RedisSubscriber[IO].to("127.0.0.1", port, feed).allocated.flatMap { case (messages, close) =>
        messages.compile.toList.attempt.start.flatMap { running =>
          IO.sleep(200.millis) >> close >> running.joinWithNever
            .timeout(5.seconds)
            .map(outcome => assertEquals(outcome, Left(ClientTerminated)))
        }
      }
    }
  }

  test("a slow stream with a full queue fails with ClientTerminated once the subscriber is closed, instead of waiting forever") {
    // confirms, then sends more messages than the queue holds, and stays connected
    val many    = (1 to 2000).map(i => message("a", s"m$i")).mkString
    val staying = FakeRedisServer((_, in) => in.take(1).as(confirmed + many) ++ Stream.never[IO])
    staying.use { port =>
      RedisSubscriber[IO].to("127.0.0.1", port, feed).allocated.flatMap { case (messages, close) =>
        // takes one message, then waits until the subscriber is closed before taking the rest
        IO.deferred[Unit].flatMap { closed =>
          messages.zipWithIndex.evalTap { case (_, i) => closed.get.whenA(i == 0L) }.compile.drain.attempt.start.flatMap { running =>
            IO.sleep(500.millis) >> close >> closed.complete(()) >> running.joinWithNever
              .timeout(5.seconds)
              .map(outcome => assertEquals(outcome, Left(ClientTerminated)))
          }
        }
      }
    }
  }

  test("two runs of the stream at once both fail when the connection drops, instead of one waiting forever") {
    serving(1)(confirmed).use { case (port, _) =>
      RedisSubscriber[IO].to("127.0.0.1", port, feed).use { messages =>
        (messages.compile.toList.attempt, messages.compile.toList.attempt).parTupled.timeout(5.seconds).map { case (first, second) =>
          // both fail, with the connection's failure: the end of the stream on the JVM, a reset on Node.js 26
          assert(first.isLeft, first.toString)
          assertEquals(second.left.map(_.getMessage), first.left.map(_.getMessage))
        }
      }
    }
  }

  test("logs in before subscribing") {
    answering(name => if (name == "AUTH") "+OK\r\n" else confirmed + message("a", "m")).use { case (port, seen) =>
      RedisSubscriber[IO]
        .to("127.0.0.1", port, Credentials(Key("secret")), feed)
        .use(_.take(1).compile.toList)
        .assertEquals(List(read("a", "m"))) >>
        seen.assertEquals(List(command("AUTH", "secret"), subscribing))
    }
  }

  test("a refused login fails opening with ConnectionSetupRefused, as with the client, without subscribing as another user") {
    answering(name => if (name == "AUTH") "-WRONGPASS invalid username-password pair\r\n" else confirmed).use { case (port, seen) =>
      RedisSubscriber[IO].to("127.0.0.1", port, Credentials(Key("wrong")), feed).use(_ => IO.unit).attempt.flatMap { outcome =>
        val refused = outcome.left.toOption.collect { case ConnectionSetupRefused(address, reason) =>
          address.port.value -> reason.getMessage
        }
        assertEquals(refused, Some(port.value -> "WRONGPASS invalid username-password pair"))
        // a server whose default user needs no password would otherwise subscribe as that user
        IO.sleep(200.millis) >> seen.assertEquals(List(command("AUTH", "wrong")))
      }
    }
  }

  test("identified gives the connection's id, asked for before subscribing") {
    answering(name => if (name == "CLIENT") ":42\r\n" else confirmed).use { case (port, seen) =>
      RedisSubscriber[IO].identified("127.0.0.1", port, feed).use { case (id, _) => IO.pure(id.value) }.assertEquals(42L) >>
        seen.assertEquals(List(command("CLIENT", "ID"), subscribing))
    }
  }

  test("identified logs in first") {
    answering {
      case "AUTH"   => "+OK\r\n"
      case "CLIENT" => ":42\r\n"
      case _        => confirmed
    }.use { case (port, seen) =>
      RedisSubscriber[IO]
        .identified("127.0.0.1", port, Credentials(Key("user"), Key("secret")), feed)
        .use { case (id, _) => IO.pure(id.value) }
        .assertEquals(42L) >>
        seen.assertEquals(List(command("AUTH", "user", "secret"), command("CLIENT", "ID"), subscribing))
    }
  }

  test("identified fails when what comes back isn't an id") {
    answering(name => if (name == "CLIENT") "+OK\r\n" else confirmed).use { case (port, _) =>
      RedisSubscriber[IO].identified("127.0.0.1", port, feed).use(_ => IO.unit).attempt.map { outcome =>
        assert(outcome.left.exists(_.getMessage.contains("Expected the connection's id")), outcome.toString)
      }
    }
  }

  test("the stream fails when the server closes the connection") {
    serving(1)(confirmed).use { case (port, _) =>
      RedisSubscriber[IO].to("127.0.0.1", port, feed).use(_.compile.toList).attempt.map { outcome =>
        assert(outcome.left.exists(_.isInstanceOf[ServerTerminatedConnection]), outcome.toString)
      }
    }
  }

  test("running the stream again after the connection went fails again, instead of waiting for messages that won't come") {
    serving(1)(confirmed).use { case (port, _) =>
      RedisSubscriber[IO]
        .to("127.0.0.1", port, feed)
        .use(messages => (messages.compile.toList.attempt, messages.compile.toList.attempt.timeout(5.seconds)).tupled)
        .map { case (first, second) =>
          assert(first.left.exists(_.isInstanceOf[ServerTerminatedConnection]), first.toString)
          assert(second.left.exists(_.isInstanceOf[ServerTerminatedConnection]), second.toString)
        }
    }
  }

  private def keptAliveEvery(interval: FiniteDuration) = new RedisSubscriber.RedisSubscriberConnector[IO](interval)
  private val pong                                     = "*2\r\n$4\r\npong\r\n$0\r\n\r\n"

  test("the stream fails when the server stops answering, even though the connection is still open") {
    FakeRedisServer((_, in) => in.take(1).as(confirmed) ++ Stream.never[IO]).use { port =>
      keptAliveEvery(200.millis).to("127.0.0.1", port, feed).use(_.compile.toList).attempt.timeout(5.seconds).map { outcome =>
        assert(outcome.left.exists(_.isInstanceOf[ServerNotResponding]), outcome.toString)
      }
    }
  }

  test("a server that answers the pings keeps the stream going, and its answers aren't messages") {
    val answering = FakeRedisServer { (_, in) =>
      in.zipWithIndex.map {
        case (_, 0L) => confirmed
        case (_, 5L) => pong + message("a", "late")
        case _       => pong
      }
    }
    answering.use { port =>
      keptAliveEvery(100.millis).to("127.0.0.1", port, feed).use(_.take(1).compile.toList).assertEquals(List(read("a", "late")))
    }
  }

  test("a stream not taking its messages for a while isn't taken for a server that's gone") {
    val many = (1 to 2000).map(i => message("a", s"m$i")).mkString
    // the server answers each PING, as a real one does, so that only a full queue holding up reading could make it look gone
    FakeRedisServer((_, in) => in.zipWithIndex.map { case (_, i) => if (i == 0) confirmed + many else pong }).use { port =>
      keptAliveEvery(100.millis)
        .to("127.0.0.1", port, feed)
        .use(messages => IO.sleep(1.second) >> messages.take(2000).compile.toList.map(_.size))
        .assertEquals(2000)
    }
  }

  test("a message that takes longer than a round of pings to arrive isn't taken for a server that's gone") {
    val big = message("a", "x" * 15000)
    // the message comes a piece at a time over 1.5 seconds, and the answers to the pings only after it, as a real server sends them
    val slowly = Stream.emits(big.grouped(1000).toList).covary[IO].metered(100.millis)
    FakeRedisServer((_, in) => in.take(1).as(confirmed) ++ slowly ++ in.as(pong)).use { port =>
      keptAliveEvery(200.millis)
        .to("127.0.0.1", port, feed)
        .use(_.take(1).compile.toList)
        .map(read => assertEquals(read.map(_.map(_.value.length)), List(Right(15000))))
    }
  }

  test("the rounds of pings end when a ping can't be written in one, as the server isn't reading, even while it's heard") {
    (IO.ref(true), IO.ref(false)).tupled.flatMap { case (heard, blocked) =>
      val talking = (heard.set(true) >> IO.sleep(10.millis)).foreverM
      val rounds  = (ping: IO[Unit]) => RedisSubscriber.keptAlive(ping, heard, blocked, 100.millis).race(talking).void
      for {
        stuck   <- rounds(IO.never).timeout(2.seconds).attempt
        writing <- rounds(IO.unit).timeout(1.second).attempt
      } yield {
        assertEquals(stuck, Right(()))
        assert(writing.left.exists(_.isInstanceOf[TimeoutException]), writing.toString)
      }
    }
  }

  private val notACluster = "-ERR This instance has cluster support disabled\r\n"

  // a server whose n-th connection is closed at once with None, or else answers CLUSTER SLOTS as a server that isn't a cluster's node does
  // and subscribing with what's given, and is then closed, or stays open with nothing more to say when it stays
  private def resubscribable(connection: Int => Option[(String, Boolean)]): Resource[IO, Port] =
    FakeRedisServer { (n, in) =>
      connection(n).fold(Stream.empty.covaryAll[IO, String]) { case (subscribed, stays) =>
        val answered = in.take(2).map {
          case Arr(Bulk("CLUSTER") :: _) => notACluster
          case _                         => subscribed
        }
        if (stays) answered ++ Stream.never[IO] else answered
      }
    }

  // what's read, a message as its value and an interruption as what caused it, which must be in place of a message that came as nothing
  private def described(read: Either[Feed.Unreadable, Message[String]]): String =
    read.fold(
      {
        case Feed.Unreadable(SubscriptionInterrupted(cause), NullReply) => s"interrupted: ${cause.getClass.getSimpleName}"
        case other                                                      => s"unexpected: $other"
      },
      _.value
    )

  test("a subscriber resubscribing subscribes again when the connection drops, saying so, until the server takes it") {
    // the server closes the first connection after a message, and the second at once, as one that's restarting
    resubscribable {
      case 1 => Some(confirmed + message("a", "before") -> false)
      case 2 => None
      case _ => Some(confirmed + message("b", "after") -> true)
    }.use { port =>
      RedisSubscriber[IO].resubscribing
        .to("127.0.0.1", port, feed)
        .use(_.take(3).compile.toList)
        .map(read => assertEquals(read.map(described), List("before", "interrupted: ServerTerminatedConnection", "after")))
    }
  }

  test("a subscriber resubscribing subscribes again when the server stops answering, even though the connection is still open") {
    resubscribable {
      case 1 => Some(confirmed -> true)
      case _ => Some(confirmed + message("a", "after") -> true)
    }.use { port =>
      keptAliveEvery(200.millis).resubscribing
        .to("127.0.0.1", port, feed)
        .use(_.take(2).compile.toList)
        .map(read => assertEquals(read.map(described), List("interrupted: ServerNotResponding", "after")))
    }
  }

  test("a subscriber resubscribing gives up once the time it was given has passed, failing the stream with the last error") {
    resubscribable(n => if (n == 1) Some(confirmed -> false) else None).use { port =>
      RedisSubscriber[IO]
        .resubscribing(PosDuration.unsafeFrom(1.second))
        .to("127.0.0.1", port, feed)
        .use(_.compile.toList.attempt.timeout(10.seconds))
        .map { outcome =>
          // the last attempt's error: the server closing the connection, or a reset, as it may write to it after
          assert(outcome.left.exists(e => !e.isInstanceOf[TimeoutException] && e != ClientTerminated), outcome.toString)
        }
    }
  }

  test("a subscriber resubscribing that's closed while it waits to try again fails the stream with ClientTerminated") {
    resubscribable(n => if (n == 1) Some(confirmed -> false) else None).use { port =>
      RedisSubscriber[IO].resubscribing.to("127.0.0.1", port, feed).allocated.flatMap { case (messages, close) =>
        messages.compile.toList.attempt.start.flatMap { running =>
          IO.sleep(500.millis) >> close >> running.joinWithNever
            .timeout(10.seconds)
            .map(outcome => assertEquals(outcome, Left(ClientTerminated)))
        }
      }
    }
  }

  test(
    "a subscriber resubscribing that's closed while a server it tries again doesn't answer fails the stream with ClientTerminated at once"
  ) {
    // the second connection is accepted, and nothing is said on it
    resubscribable {
      case 1 => Some(confirmed -> false)
      case _ => Some("" -> true)
    }.use { port =>
      RedisSubscriber[IO].resubscribing.to("127.0.0.1", port, feed).allocated.flatMap { case (messages, close) =>
        messages.compile.toList.attempt.start.flatMap { running =>
          IO.sleep(500.millis) >> close >> running.joinWithNever
            .timeout(5.seconds)
            .map(outcome => assertEquals(outcome, Left(ClientTerminated)))
        }
      }
    }
  }

  test("running the stream of a subscriber resubscribing after it's closed fails with ClientTerminated") {
    resubscribable(_ => Some(confirmed -> true)).use { port =>
      RedisSubscriber[IO].resubscribing.to("127.0.0.1", port, feed).use(IO.pure).flatMap { messages =>
        messages.compile.toList.attempt.timeout(5.seconds).map(outcome => assertEquals(outcome, Left(ClientTerminated)))
      }
    }
  }

  test("a subscription opened with identified isn't kept going when resubscribing, as a new connection would have another id") {
    // the server gives the id, confirms and closes the connection
    val closing = FakeRedisServer { (_, in) =>
      in.take(2).map {
        case Arr(Bulk("CLIENT") :: _) => ":42\r\n"
        case _                        => confirmed
      }
    }
    closing.use { port =>
      RedisSubscriber[IO].resubscribing.identified("127.0.0.1", port, feed).use { case (_, messages) =>
        messages.compile.toList.attempt.timeout(10.seconds).map { outcome =>
          assert(outcome.left.exists(_.isInstanceOf[ServerTerminatedConnection]), outcome.toString)
        }
      }
    }
  }

  test("opening fails when the server closes the connection before confirming") {
    serving(1)(confirmation("a", 1)).use { case (port, _) =>
      RedisSubscriber[IO].to("127.0.0.1", port, feed).use(_ => IO.unit).attempt.map { outcome =>
        assert(outcome.left.exists(_.isInstanceOf[ServerTerminatedConnection]), outcome.toString)
      }
    }
  }

  test("opening fails with the server's error when it refuses the subscription itself") {
    serving(1)("-NOAUTH Authentication required.\r\n").use { case (port, _) =>
      RedisSubscriber[IO].to("127.0.0.1", port, feed).use(_ => IO.unit).attempt.map { outcome =>
        assert(outcome.left.exists(_.getMessage.startsWith("NOAUTH")), outcome.toString)
      }
    }
  }
}

private final case class Checked(value: String)
