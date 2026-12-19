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

import _root_.fs2.{Pipe, Stream}
import cats.effect.{Deferred, IO, Ref}
import cats.syntax.all.*
import commandsOf.redis_6_2.*
import laserdisc.fs2.literals.*
import laserdisc.fs2.FakeRedisServer.*
import munit.CatsEffectSuite

import scala.concurrent.duration.*

final class RedisClientSendSpec extends CatsEffectSuite {

  override val munitIOTimeout: Duration = 60.seconds

  test("a send with a timeout too long to add to the time it's sent at still gets its reply, and other sends theirs") {
    val answering = FakeRedisServer((_, requests) => requests.as(bulk("v")))
    answering.use { port =>
      RedisClient[IO].to("127.0.0.1", port, cluster = ClusterMode.Standalone).use { client =>
        val longest = FiniteDuration(Long.MaxValue - 1, NANOSECONDS)
        (client.send(get[String]("a"), longest), client.send(get[String]("b"))).parTupled
          .assertEquals((Right(Some("v")), Right(Some("v"))))
      }
    }
  }

  test("a command that starts a feed of messages fails without being sent, as a client's connection can't carry the feed") {
    IO.ref(Vector.empty[String]).flatMap { received =>
      FakeRedisServer((_, requests) => requests.evalTap(c => received.update(_ :+ name(c))).as(bulk("v"))).use { port =>
        RedisClient[IO].to("127.0.0.1", port, cluster = ClusterMode.Standalone).use { client =>
          val feeds = List("subscribe", "PSUBSCRIBE", "SSUBSCRIBE", "MONITOR", "UNSUBSCRIBE")
          for {
            refused <- feeds.traverse(f => client.send(Protocol(f, List("c")).as(using protocol.RESPRead.raw)))
            after   <- client.send(get[String]("k"))
            sent    <- received.get
          } yield {
            refused.zip(feeds).foreach {
              case (Left(FeedCommandRefused(command)), f) => assertEquals(command, f)
              case (other, f)                             => fail(s"expected $f to be refused, got $other")
            }
            assertEquals(after, Right(Some("v")))
            assertEquals(sent, Vector("GET"))
          }
        }
      }
    }
  }

  test("CLIENT CACHING alone fails without being sent, as it would apply to the next command, but goes in a transaction typed") {
    IO.ref(Vector.empty[List[String]]).flatMap { received =>
      val server = FakeRedisServer { (_, requests) =>
        requests.evalMap {
          case Arr(words) =>
            val typed = words.collect { case Bulk(w) => w }
            received.update(_ :+ typed).as(if (typed.head == "MULTI" || typed.head == "EXEC") "+OK\r\n" else "+QUEUED\r\n")
          case other => IO.raiseError(new Exception(s"unexpected command $other"))
        }
      }
      def typed(words: String*) = Protocol(words.head, words.tail.toList).as(using protocol.RESPRead.raw)
      server.use { port =>
        RedisClient[IO].to("127.0.0.1", port, cluster = ClusterMode.Standalone).use { client =>
          for {
            alone      <- client.send(typed("CLIENT", "CACHING", "YES"))
            lowerCase  <- client.send(typed("client", "caching", "no"))
            _          <- client.send(typed("MULTI"))
            inMulti    <- client.send(typed("CLIENT", "CACHING", "YES"))
            _          <- client.send(typed("EXEC"))
            afterwards <- client.send(typed("CLIENT", "CACHING", "YES"))
            sent       <- received.get
          } yield {
            assertEquals(alone, Left(CachingCommandRefused))
            assertEquals(lowerCase, Left(CachingCommandRefused))
            assertEquals(inMulti, Right(Str("QUEUED")))
            assertEquals(afterwards, Left(CachingCommandRefused))
            assertEquals(sent, Vector(List("MULTI"), List("CLIENT", "CACHING", "YES"), List("EXEC")))
          }
        }
      }
    }
  }

  test("a command the client looks out for, sent cached, fails without being sent, as the client wouldn't look out for it then") {
    IO.ref(Vector.empty[String]).flatMap { received =>
      FakeRedisServer((_, requests) => requests.evalTap(c => received.update(_ :+ name(c))).as(bulk("v"))).use { port =>
        RedisClient[IO].to("127.0.0.1", port, cluster = ClusterMode.Standalone).use { client =>
          def cached[A](command: Protocol.Single[A]) = Protocol.cachedNeeding[A, RESPVersion](on0 = true, command)
          val raw                                    = protocol.RESPRead.raw
          val special                                = List[(String, Protocol[Any])](
            "WATCH"     -> cached(watch("k")),
            "MULTI"     -> cached(Protocol("MULTI", EmptyTuple).as(using raw)),
            "SUBSCRIBE" -> cached(Protocol("SUBSCRIBE", List("c")).as(using raw)),
            "CLIENT"    -> cached(Protocol("CLIENT", List("SETNAME", "me")).as(using raw)),
            "HELLO"     -> cached(Protocol("HELLO", List("2")).as(using raw))
          )
          for {
            refused <- special.traverse { case (_, command) => client.send(command) }
            after   <- client.send(get[String]("k"))
            sent    <- received.get
          } yield {
            assertEquals(refused, special.map { case (command, _) => Left(CachedCommandRefused(command)) })
            assertEquals(after, Right(Some("v")))
            assertEquals(sent, Vector("GET"))
          }
        }
      }
    }
  }

  test("a reply that isn't RESP2 fails the commands waiting for it with UnreadableReply, saying why") {
    // the first isn't a reply, and the second is one that can't be read
    List("?not RESP2\r\n", ":not a number\r\n").traverse_ { reply =>
      FakeRedisServer((_, requests) => requests.as(reply)).use { port =>
        RedisClient[IO].to("127.0.0.1", port, cluster = ClusterMode.Standalone).use { client =>
          client.send(get[String]("a"), 5.seconds).map {
            case Left(UnreadableReply(address, reason)) =>
              assertEquals(address.port.value, port.value)
              assert(reason.nonEmpty)
            case other => fail(s"expected UnreadableReply for $reply, got $other")
          }
        }
      }
    }
  }

  test("a reply bigger than maxReplySize fails the commands waiting for it with ReplyTooBig, and the next send connects again") {
    // the first connection's reply is too big, and the next one's isn't
    val replying = FakeRedisServer((n, requests) => requests.as(if (n == 1) bulk("v" * 2000) else bulk("v")))
    replying.use { port =>
      RedisClient[IO].to("127.0.0.1", port, maxReplySize = PosInt.unsafeFrom(1000), cluster = ClusterMode.Standalone).use { client =>
        client.send(get[String]("a"), 5.seconds).flatMap {
          case Left(ReplyTooBig(address, limit)) =>
            assertEquals(address.port.value, port.value)
            assertEquals(limit, 1000)
            FakeRedisServer.untilReplied(client.send(get[String]("a"), 5.seconds)).assertEquals(Some("v"))
          case other => IO(fail(s"expected ReplyTooBig, got $other"))
        }
      }
    }
  }

  test("sends with timeouts of decades, or none, are answered one after the other, as a timer that long can stop the client reading") {
    val answering = FakeRedisServer((_, requests) => requests.as(bulk("v")))
    answering.use { port =>
      RedisClient[IO].to("127.0.0.1", port, cluster = ClusterMode.Standalone).use { client =>
        val timeouts = List(FiniteDuration(Long.MaxValue, NANOSECONDS), FiniteDuration(Long.MaxValue - 1, NANOSECONDS), (365 * 100).days)
        List
          .fill(20)(timeouts)
          .flatten
          .traverse(client.send(get[String]("a"), _))
          .timeout(20.seconds)
          .assertEquals(List.fill(60)(Right(Some("v"))))
      }
    }
  }

  test("when the connection goes before MULTI's OK, the commands after the transaction fail too, without waiting for their timeout") {
    val closesOnMulti = FakeRedisServer { (n, commands) =>
      if (n == 1) commands.takeWhile(c => name(c) != "MULTI").drain else commands.as(bulk("v"))
    }

    closesOnMulti.use { port =>
      RedisClient[IO].to("127.0.0.1", port, cluster = ClusterMode.Standalone).use { client =>
        client.send(multi(get[String]("a")), get[String]("b"), 30.seconds).attempt.timed.map { case (took, result) =>
          assert(took < 10.seconds, s"took $took")
          result match {
            case Right((transaction, after)) =>
              assert(transaction.isLeft, s"expected the transaction to fail, got $transaction")
              assert(after.isLeft, s"expected the GET after it to fail, got $after")
            case Left(error) => fail(s"expected each command to fail on its own, got $error")
          }
        }
      }
    }
  }

  // takes what it's sent and never answers
  private val silent: (RedisAddress, IO[Unit]) => Pipe[IO, RESP, RESP] =
    (_, onConnected) => commands => Stream.exec(onConnected) ++ commands.drain ++ Stream.never[IO]

  test("when the server stops answering, the commands after a transaction waiting for MULTI's OK fail with the same error as it") {
    RedisClient.impl
      .connection[IO](RedisClient.impl.piped(silent), List(address(6379)))
      .flatMap(RedisClient.impl.mkClient[IO, RESPVersion.RESP2](_))
      .use { client =>
        for {
          // once it's overdue, the client sees the server has stopped answering
          _                    <- client.send(get[String]("x"), 1.second).attempt.start
          _                    <- IO.sleep(100.millis)
          (transaction, after) <- client.send(multi(get[String]("a")), get[String]("b"), 30.seconds)
        } yield {
          assertEquals(transaction.left.toOption, Some(ServerNotResponding(address(6379)): Throwable))
          assertEquals(after.left.toOption, Some(ServerNotResponding(address(6379)): Throwable))
        }
      }
  }

  test("when the connection goes once MULTI's OK is in, before the transaction's commands are sent, the multi fails at once") {
    // takes MULTI, says OK to it, and goes without taking anything else
    val goingAfterMulti: (RedisAddress, IO[Unit]) => Pipe[IO, RESP, RESP] =
      (_, onConnected) =>
        commands => Stream.exec(onConnected) ++ commands.take(1).as(Str("OK"): RESP) ++ Stream.raiseError[IO](new Exception("gone"))

    RedisClient.impl
      .connection[IO](RedisClient.impl.piped(goingAfterMulti), List(address(6379)))
      .flatMap(RedisClient.impl.mkClient[IO, RESPVersion.RESP2](_))
      .use { client =>
        client.send(multi(get[String]("a")), 30.seconds).timeout(10.seconds).map { result =>
          assert(result.left.exists(_.getMessage == "gone"), s"expected the connection's error, got $result")
        }
      }
  }

  test("when the client is closed, the commands after a transaction waiting for MULTI's OK fail with ClientTerminated") {
    RedisClient.impl
      .connection[IO](RedisClient.impl.piped(silent), List(address(6379)))
      .flatMap(RedisClient.impl.mkClient[IO, RESPVersion.RESP2](_))
      .allocated
      .flatMap { case (client, close) =>
        for {
          sending              <- client.send(multi(get[String]("a")), get[String]("b"), 30.seconds).start
          _                    <- IO.sleep(200.millis)
          _                    <- close
          (transaction, after) <- sending.joinWithNever.timeout(2.seconds)
        } yield {
          assertEquals(transaction.left.toOption, Some(ClientTerminated: Throwable))
          assertEquals(after.left.toOption, Some(ClientTerminated: Throwable))
        }
      }
  }

  // holds MULTI's OK until it's let go, and keeps the names of the commands it gets
  private def holdingMulti(atMulti: Deferred[IO, Unit], letGo: Deferred[IO, Unit], seen: Ref[IO, Vector[String]]) =
    FakeRedisServer { (_, commands) =>
      commands.evalMap { command =>
        seen.update(_ :+ name(command)) >> (name(command) match {
          case "MULTI" => atMulti.complete(()) >> letGo.get.as("+OK\r\n")
          case "GET"   => IO.pure(bulk("v"))
          case _       => IO.pure("+OK\r\n")
        })
      }
    }

  test("a send that times out while MULTI waits for its OK sends DISCARD instead of the transaction, and nothing after it") {
    (Deferred[IO, Unit], Deferred[IO, Unit], IO.ref(Vector.empty[String])).tupled.flatMap { case (atMulti, letGo, seen) =>
      holdingMulti(atMulti, letGo, seen).use { port =>
        RedisClient[IO].to("127.0.0.1", port, cluster = ClusterMode.Standalone).use { client =>
          for {
            result <- client.send(multi(set("inside", "one")), set("after", "two"), 300.millis).attempt
            _      <- letGo.complete(())
            // the connection sends in order, so once this is answered, what the batch before it sent is in
            next     <- client.send(get[String]("next"), 5.seconds)
            commands <- seen.get
          } yield {
            assert(result.left.exists(_.isInstanceOf[RequestTimedOut[?]]), s"expected a timeout, got $result")
            assertEquals(next, Right(Some("v")))
            assertEquals(commands, Vector("MULTI", "DISCARD", "GET"))
          }
        }
      }
    }
  }

  test("a send cancelled while MULTI waits for its OK sends DISCARD instead of the transaction, and nothing after it") {
    (Deferred[IO, Unit], Deferred[IO, Unit], IO.ref(Vector.empty[String])).tupled.flatMap { case (atMulti, letGo, seen) =>
      holdingMulti(atMulti, letGo, seen).use { port =>
        RedisClient[IO].to("127.0.0.1", port, cluster = ClusterMode.Standalone).use { client =>
          for {
            sending  <- client.send(multi(set("inside", "one")), set("after", "two"), 30.seconds).start
            _        <- atMulti.get.timeout(5.seconds)
            _        <- sending.cancel
            _        <- letGo.complete(())
            next     <- client.send(get[String]("next"), 5.seconds)
            commands <- seen.get
          } yield {
            assertEquals(next, Right(Some("v")))
            assertEquals(commands, Vector("MULTI", "DISCARD", "GET"))
          }
        }
      }
    }
  }

  // takes each command as it comes, and answers them in order, BLPOP 1.5 seconds after the reply before it and anything else a second
  // after it, counting the connections
  private def slow(connections: Ref[IO, Int]): (RedisAddress, IO[Unit]) => Pipe[IO, RESP, RESP] =
    (_, onConnected) =>
      commands =>
        Stream.exec(connections.update(_ + 1) >> onConnected) ++
          Stream.eval(cats.effect.std.Queue.unbounded[IO, RESP]).flatMap { taken =>
            Stream
              .fromQueueUnterminated(taken)
              .evalMap { command =>
                if (name(command) == "BLPOP") IO.sleep(1500.millis).as(NilArr: RESP) else IO.sleep(1.second).as(Bulk("v"): RESP)
              }
              .concurrently(commands.evalMap(taken.offer))
          }

  test("a blocking command's wait is added to its send's timeout") {
    IO.ref(0).flatMap { connections =>
      RedisClient.impl
        .connection[IO](RedisClient.impl.piped(slow(connections)), List(address(6379)))
        .flatMap(RedisClient.impl.mkClient[IO, RESPVersion.RESP2](_))
        .use { client =>
          client.send(blocking.blpop[String](Key("k"), BlockingSeconds.unsafeFrom(1d)), 1.second).assertEquals(Right(None))
        }
    }
  }

  test("a command sent behind a blocking one, which holds up its reply, isn't taken for a server that stopped answering") {
    IO.ref(0).flatMap { connections =>
      RedisClient.impl
        .connection[IO](RedisClient.impl.piped(slow(connections)), List(address(6379)))
        .flatMap(RedisClient.impl.mkClient[IO, RESPVersion.RESP2](_))
        .use { client =>
          for {
            blpop <- client.send(blocking.blpop[String](Key("k"), BlockingSeconds.unsafeFrom(2d)), 1.second).start
            _     <- IO.sleep(100.millis)
            // its caller gives up after a second, as it's only answered a second after BLPOP is, 1.5 seconds in
            _     <- client.send(get[String]("a"), 1.second).attempt
            _     <- IO.sleep(1.second)
            reply <- blpop.joinWithNever
            // a connection the watchdog closed would be opened again for this one
            next   <- client.send(get[String]("b"), 2.seconds)
            opened <- connections.get
          } yield {
            assertEquals(reply, Right(None))
            assertEquals(next, Right(Some("v")))
            assertEquals(opened, 1)
          }
        }
    }
  }

  test("a send waiting for room in the queue times out, as the time it waits counts towards its timeout") {
    // never takes anything, so the queue fills up
    val stuck: (RedisAddress, IO[Unit]) => Pipe[IO, RESP, RESP] = (_, _) => _ => Stream.never[IO]

    RedisClient.impl
      .connection[IO](RedisClient.impl.piped(stuck), List(address(6379)))
      .flatMap(RedisClient.impl.mkClient[IO, RESPVersion.RESP2](_))
      .use { client =>
        (1 to 1100).toList
          .parTraverse(_ => client.send(get[String]("k"), 500.millis).attempt)
          .timeout(10.seconds)
          .map(results => assert(results.forall(_.left.exists(_.isInstanceOf[RequestTimedOut[?]])), results.distinct.toString))
      }
  }

  test("a send sent to a server that doesn't answer times out at its deadline, before the connection finds the server has stopped") {
    RedisClient.impl
      .connection[IO](RedisClient.impl.piped(silent), List(address(6379)))
      .flatMap(RedisClient.impl.mkClient[IO, RESPVersion.RESP2](_))
      .use { client =>
        client.send(get[String]("k"), 300.millis).attempt.timed.map { case (took, out) =>
          assert(out.left.exists(_.isInstanceOf[RequestTimedOut[?]]), s"expected a timeout, got $out")
          // the connection looks for a server that stopped answering once a second
          assert(took >= 300.millis && took < 900.millis, took.toString)
        }
      }
  }

  test("a send due before those ahead of it times out at its own deadline") {
    RedisClient.impl
      .connection[IO](RedisClient.impl.piped(silent), List(address(6379)))
      .flatMap(RedisClient.impl.mkClient[IO, RESPVersion.RESP2](_))
      .use { client =>
        for {
          longer  <- client.send(get[String]("a"), 10.seconds).attempt.start
          _       <- IO.sleep(100.millis)
          shorter <- client.send(get[String]("b"), 200.millis).attempt.timed
          _       <- longer.cancel
        } yield {
          val (took, out) = shorter
          assert(out.left.exists(_.isInstanceOf[RequestTimedOut[?]]), s"expected a timeout, got $out")
          assert(took >= 200.millis && took < 900.millis, took.toString)
        }
      }
  }

  test("a send once the connection has ended fails with ClientTerminated at once, instead of waiting for its timeout") {
    RedisClient.impl.connection[IO](RedisClient.impl.piped(silent), List(address(6379))).allocated.flatMap { case (connection, end) =>
      RedisClient.impl.mkClient[IO, RESPVersion.RESP2](connection).use { client =>
        end >> client.send(get[String]("k"), 5.seconds).attempt.timed.map { case (took, result) =>
          assertEquals(result.flatMap(identity).left.toOption, Some(ClientTerminated: Throwable))
          assert(took < 2.seconds, s"took $took")
        }
      }
    }
  }

  test("the commands of a send reach the server together, without waiting for each other's replies") {
    // replies only once it has received three commands
    val repliesInThrees =
      FakeRedisServer((_, commands) => commands.chunkN(3).flatMap(cs => Stream.emits(cs.toList.map(c => bulk(keyOf(c))))))

    repliesInThrees.use { port =>
      RedisClient[IO].to("127.0.0.1", port, cluster = ClusterMode.Standalone).use { client =>
        client
          .send(get[String]("a"), get[String]("b"), get[String]("c"), 2.seconds)
          .assertEquals((Right(Some("a")), Right(Some("b")), Right(Some("c"))))
      }
    }
  }

  test("commands written in place and joined with *: are sent together, more than 22 of them and each read as its own type") {
    val echoing = FakeRedisServer((_, commands) => commands.map(c => if (name(c) == "SET") "+OK\r\n" else bulk(keyOf(c))))
    // a GET written in place, and the reply it gets
    def g(key: Key)    = get[String](key)
    def r(key: String) = Right(Some(key))

    echoing.use { port =>
      RedisClient[IO].to("127.0.0.1", port, cluster = ClusterMode.Standalone).use { client =>
        // format: off
        client.send(set("a", 1) *: get[String]("b") *: EmptyTuple).assertEquals(Right(OK) *: Right(Some("b")) *: EmptyTuple) >>
          client.send(
            g("a") *: g("b") *: g("c") *: g("d") *: g("e") *: g("f") *: g("g") *: g("h") *:
            g("i") *: g("j") *: g("k") *: g("l") *: g("m") *: g("n") *: g("o") *: g("p") *:
            g("q") *: g("r") *: g("s") *: g("t") *: g("u") *: g("v") *: g("w") *: EmptyTuple
          ).assertEquals(
            r("a") *: r("b") *: r("c") *: r("d") *: r("e") *: r("f") *: r("g") *: r("h") *:
            r("i") *: r("j") *: r("k") *: r("l") *: r("m") *: r("n") *: r("o") *: r("p") *:
            r("q") *: r("r") *: r("s") *: r("t") *: r("u") *: r("v") *: r("w") *: EmptyTuple
          )
        // format: on
      }
    }
  }

  test("a reader that throws fails only its own command, and the commands sent with it and after it still get their replies") {
    val thrown                                       = new IllegalStateException("thrown")
    implicit val throwing: Read[Bulk, Throwing.type] = Read.instance(_ => throw thrown)
    val echoing                                      = FakeRedisServer((_, commands) => commands.map(c => bulk(keyOf(c))))

    echoing.use { port =>
      RedisClient[IO].to("127.0.0.1", port, cluster = ClusterMode.Standalone).use { client =>
        for {
          (failed, sentWith) <- client.send(get[Throwing.type]("a"), get[String]("b"), 2.seconds)
          after              <- client.send(get[String]("c"), 2.seconds)
        } yield {
          assertEquals(failed, Left(thrown))
          assertEquals(sentWith, Right(Some("b")))
          assertEquals(after, Right(Some("c")))
        }
      }
    }
  }

  test("a multi gets the results of its commands, and the commands around it get their own replies") {
    // answers GET key with key, and keeps the keys of the GETs between MULTI and EXEC to answer EXEC with
    val transactional =
      FakeRedisServer { (_, commands) =>
        commands
          .mapAccumulate(Option.empty[List[String]]) {
            case (None, Arr(Bulk("MULTI") :: Nil))      => Some(Nil)                    -> "+OK\r\n"
            case (Some(keys), Arr(Bulk("EXEC") :: Nil)) => None                         -> s"*${keys.size}\r\n${keys.map(bulk).mkString}"
            case (Some(keys), command)                  => Some(keys :+ keyOf(command)) -> "+QUEUED\r\n"
            case (None, command)                        => None                         -> bulk(keyOf(command))
          }
          .map(_._2)
      }

    transactional.use { port =>
      RedisClient[IO].to("127.0.0.1", port, cluster = ClusterMode.Standalone).use { client =>
        client
          .send(get[String]("a"), multi(get[String]("b"), get[String]("c")), get[String]("d"), 2.seconds)
          .assertEquals((Right(Some("a")), Right(Some((Right(Some("b")), Right(Some("c"))))), Right(Some("d"))))
      }
    }
  }

  private def name(command: RESP): String = command match {
    case Arr(Bulk(name) :: _) => name
    case other                => fail(s"not a command: $other")
  }

  test("a multi whose MULTI the server refuses sends nothing else, so none of its commands run") {
    // refuses MULTI, as for a user an ACL rule doesn't let run it, and keeps the names of the commands it gets
    def refusingMulti(seen: cats.effect.Ref[IO, List[String]]) =
      FakeRedisServer { (_, commands) =>
        commands.evalTap(c => seen.update(_ :+ name(c))).map { c =>
          if (name(c) == "MULTI") "-NOPERM User has no permissions to run the 'multi' command\r\n" else bulk(keyOf(c))
        }
      }

    IO.ref(List.empty[String]).flatMap { seen =>
      refusingMulti(seen).use { port =>
        RedisClient[IO].to("127.0.0.1", port, cluster = ClusterMode.Standalone).use { client =>
          for {
            refused <- client.send(multi(set("a", 1), set("b", 2)), 2.seconds)
            after   <- client.send(get[String]("c"), 2.seconds)
            names   <- seen.get
          } yield {
            assert(refused.isLeft, s"expected the refusal, got $refused")
            assertEquals(after, Right(Some("c")))
            assertEquals(names, List("MULTI", "GET"))
          }
        }
      }
    }
  }

  // the first connection answers WATCH and a GET, then closes; the next ones run transactions, keeping the names of what they get. The
  // connection numbered refusingDiscardOn refuses DISCARD, as for a user an ACL rule doesn't let run it, so it stays in the transaction,
  // and the one numbered refusingUnwatchOn refuses UNWATCH
  private def droppingWatch(seen: cats.effect.Ref[IO, List[String]], refusingDiscardOn: Int = 0, refusingUnwatchOn: Int = 0) =
    FakeRedisServer { (n, commands) =>
      def ok(c: RESP): Boolean = Set("WATCH", "UNWATCH", "DISCARD")(name(c))
      if (n == 1) commands.take(2).map(c => if (ok(c)) "+OK\r\n" else bulk("v"))
      else
        commands
          .evalTap(c => seen.update(_ :+ name(c)))
          .mapAccumulate(false) {
            case (_, c) if name(c) == "MULTI"                             => true  -> "+OK\r\n"
            case (_, c) if name(c) == "EXEC"                              => false -> s"*1\r\n+OK\r\n"
            case (_, c) if name(c) == "DISCARD" && n == refusingDiscardOn =>
              true -> "-NOPERM User has no permissions to run the 'discard' command\r\n"
            case (_, c) if name(c) == "DISCARD"                           => false -> "+OK\r\n"
            case (_, c) if name(c) == "UNWATCH" && n == refusingUnwatchOn =>
              false -> "-NOPERM User has no permissions to run the 'unwatch' command\r\n"
            case (true, _)  => true  -> "+QUEUED\r\n"
            case (false, c) => false -> (if (ok(c)) "+OK\r\n" else bulk("w"))
          }
          .map(_._2)
    }

  // watches k and reads it on the first connection, then waits until the client is on the next one
  private def watchedThenReconnected(client: RedisClient[IO]): IO[Unit] =
    for {
      watched <- client.send(watch("k"), 2.seconds)
      read    <- client.send(get[String]("k"), 2.seconds)
      _       <- untilReplied(
        client
          .send(get[String]("k"), 2.seconds)
          .map(_.flatMap(r => if (r.contains("w")) Right(r) else Left(new Exception(s"still $r"))))
      )
    } yield {
      assertEquals(watched, Right(OK))
      assertEquals(read, Right(Some("v")))
    }

  private def assertNotRun(lost: Maybe[Option[Any]], names: List[String]): Unit = {
    assert(lost.left.exists(_.isInstanceOf[WatchLost]), s"expected WatchLost, got $lost")
    assertEquals(names, List("MULTI", "DISCARD", "UNWATCH"))
  }

  test("a multi doesn't run when its keys were watched on a connection that closed, as the server dropped the watch with it") {
    IO.ref(List.empty[String]).flatMap { seen =>
      droppingWatch(seen).use { port =>
        RedisClient[IO].to("127.0.0.1", port, cluster = ClusterMode.Standalone).use { client =>
          for {
            _     <- watchedThenReconnected(client)
            _     <- seen.set(Nil)
            lost  <- client.send(multi(set("k", 2)), 2.seconds)
            names <- seen.getAndSet(Nil)
            again <- client.send(watch("k"), 2.seconds)
            ran   <- client.send(multi(set("k", 2)), 2.seconds)
          } yield {
            assertNotRun(lost, names)
            assertEquals(again, Right(OK))
            assertEquals(ran, Right(Some(Right(OK))))
          }
        }
      }
    }
  }

  test("watching more keys on the new connection doesn't bring back the watch that closed with the old one") {
    IO.ref(List.empty[String]).flatMap { seen =>
      droppingWatch(seen).use { port =>
        RedisClient[IO].to("127.0.0.1", port, cluster = ClusterMode.Standalone).use { client =>
          for {
            _     <- watchedThenReconnected(client)
            more  <- client.send(watch("other"), 2.seconds)
            _     <- seen.set(Nil)
            lost  <- client.send(multi(set("k", 2)), 2.seconds)
            names <- seen.get
          } yield {
            assertEquals(more, Right(OK))
            assertNotRun(lost, names)
          }
        }
      }
    }
  }

  List("DISCARD", "UNWATCH").foreach { refused =>
    test(s"when the server refuses $refused for the transaction of a lost watch, its caller hears, and the client connects again") {
      IO.ref(List.empty[String]).flatMap { seen =>
        val server =
          if (refused == "DISCARD") droppingWatch(seen, refusingDiscardOn = 2) else droppingWatch(seen, refusingUnwatchOn = 2)
        server.use { port =>
          RedisClient[IO].to("127.0.0.1", port, cluster = ClusterMode.Standalone).use { client =>
            for {
              _    <- watchedThenReconnected(client)
              lost <- client.send(multi(set("k", 2)), 2.seconds)
              // on a connection still inside the transaction, the GET would be queued instead of run
              after <- untilReplied(client.send(get[String]("k"), 2.seconds))
              ran   <- client.send(multi(set("k", 2)), 2.seconds)
            } yield {
              lost match {
                case Left(WatchCleanupRefused(_, command, reply)) =>
                  assertEquals(command, refused)
                  assert(reply.startsWith("NOPERM"), reply)
                case other => fail(s"expected WatchCleanupRefused, got $other")
              }
              assertEquals(after, Some("w"))
              assertEquals(ran, Right(Some(Right(OK))))
            }
          }
        }
      }
    }
  }

  // watches k on the first connection, and answers the next command with ending, then closes it
  private def endingWatchWith(ending: String, seen: cats.effect.Ref[IO, List[String]]) =
    FakeRedisServer { (n, commands) =>
      if (n == 1) commands.take(2).map(c => if (name(c) == "WATCH") "+OK\r\n" else ending)
      else
        commands.evalTap(c => seen.update(_ :+ name(c))).map { c =>
          name(c) match {
            case "MULTI" | "DISCARD" | "UNWATCH" => "+OK\r\n"
            case "SET"                           => "+QUEUED\r\n"
            case "EXEC"                          => "*1\r\n+OK\r\n"
            case _                               => bulk("w")
          }
        }
    }

  List(
    ("EXEC", "*0\r\n", true),
    ("EXEC", "-EXECABORT Transaction discarded because of previous errors.\r\n", true),
    ("DISCARD", "+OK\r\n", true),
    ("RESET", "+RESET\r\n", true),
    ("EXEC", "-ERR EXEC without MULTI\r\n", false),
    ("DISCARD", "-ERR DISCARD without MULTI\r\n", false)
  ).foreach { case (command, reply, ends) =>
    test(s"a $command sent as a plain command, answered ${reply.trim}, ${if (ends) "ends" else "doesn't end"} the watch") {
      IO.ref(List.empty[String]).flatMap { seen =>
        endingWatchWith(reply, seen).use { port =>
          RedisClient[IO].to("127.0.0.1", port, cluster = ClusterMode.Standalone).use { client =>
            for {
              _ <- client.send(watch("k"), 2.seconds)
              _ <- client.send(Protocol(command, EmptyTuple).as(using laserdisc.protocol.RESPRead.raw), 2.seconds)
              _ <- untilReplied(
                client
                  .send(get[String]("k"), 2.seconds)
                  .map(_.flatMap(r => if (r.contains("w")) Right(r) else Left(new Exception(s"still $r"))))
              )
              _     <- seen.set(Nil)
              ran   <- client.send(multi(set("k", 2)), 2.seconds)
              names <- seen.get
            } yield
              if (ends) {
                assert(ran.exists(_.exists(_ == Right(OK))), s"expected the multi to run, got $ran")
                assertEquals(names, List("MULTI", "SET", "EXEC"))
              } else assertNotRun(ran, names)
          }
        }
      }
    }
  }

  // answers like a server that runs transactions, reading k as x
  private def running(c: RESP): String = name(c) match {
    case "WATCH" | "MULTI" | "DISCARD" | "UNWATCH" => "+OK\r\n"
    case "SET"                                     => "+QUEUED\r\n"
    case "EXEC"                                    => "*1\r\n+OK\r\n"
    case _                                         => bulk("x")
  }

  // sends watch k and a multi with it after the reconnection
  private def watchedAgainThenRun(client: RedisClient[IO]): IO[Unit] =
    for {
      _ <- untilReplied(
        client.send(get[String]("k"), 2.seconds).map(_.flatMap(r => if (r.contains("x")) Right(r) else Left(new Exception(s"still $r"))))
      )
      watched <- client.send(watch("k"), 2.seconds)
      ran     <- client.send(multi(set("k", 2)), 2.seconds)
    } yield {
      assertEquals(watched, Right(OK))
      assert(ran.exists(_.exists(_ == Right(OK))), s"expected the multi after watching again to run, got $ran")
    }

  test("when the connection goes before MULTI's OK, with the keys watched on an earlier one, the multi fails with WatchLost") {
    // the first connection watches k and closes, the second closes on MULTI, and the third runs everything
    val closingOnMulti = FakeRedisServer { (n, commands) =>
      n match {
        case 1 => commands.take(2).map(c => if (name(c) == "WATCH") "+OK\r\n" else bulk("v"))
        case 2 => commands.takeWhile(c => name(c) != "MULTI").as(bulk("w"))
        case _ => commands.map(running)
      }
    }

    closingOnMulti.use { port =>
      RedisClient[IO].to("127.0.0.1", port, cluster = ClusterMode.Standalone).use { client =>
        for {
          _    <- watchedThenReconnected(client)
          lost <- client.send(multi(set("k", 2)), 2.seconds)
          _    <- watchedAgainThenRun(client)
        } yield assert(lost.left.exists(_.isInstanceOf[WatchLost]), s"expected WatchLost, got $lost")
      }
    }
  }

  test("when the connection the keys were watched on goes before MULTI's OK, the multi fails with WatchLost") {
    // the first connection watches k and closes on MULTI, and the second runs everything
    val closingOnMulti = FakeRedisServer { (n, commands) =>
      if (n == 1) commands.takeWhile(c => name(c) != "MULTI").as("+OK\r\n") else commands.map(running)
    }

    closingOnMulti.use { port =>
      RedisClient[IO].to("127.0.0.1", port, cluster = ClusterMode.Standalone).use { client =>
        for {
          watched <- client.send(watch("k"), 2.seconds)
          lost    <- client.send(multi(set("k", 2)), 2.seconds)
          _       <- watchedAgainThenRun(client)
        } yield {
          assertEquals(watched, Right(OK))
          assert(lost.left.exists(_.isInstanceOf[WatchLost]), s"expected WatchLost, got $lost")
        }
      }
    }
  }

  test("an UNWATCH and a WATCH sent with the multi count before it's checked") {
    IO.ref(List.empty[String]).flatMap { seen =>
      droppingWatch(seen).use { port =>
        RedisClient[IO].to("127.0.0.1", port, cluster = ClusterMode.Standalone).use { client =>
          for {
            _                            <- watchedThenReconnected(client)
            (unwatched, watched, result) <- client.send(unwatch, watch("k"), multi(set("k", 2)), 2.seconds)
          } yield {
            assertEquals(unwatched, Right(OK))
            assertEquals(watched, Right(OK))
            assertEquals(result, Right(Some(Right(OK))))
          }
        }
      }
    }
  }

  test("commands still waiting to be sent fail when the client is closed") {
    // a connection that never takes commands off the queue
    val neverSends =
      RedisClient.impl.connection[IO](RedisClient.impl.piped[IO]((_, _) => _ => Stream.never[IO]), Seq(address(Port.unsafeFrom(6379))))

    neverSends.flatMap(RedisClient.impl.mkClient[IO, RESPVersion.RESP2]).allocated.flatMap { case (client, close) =>
      for {
        waiting <- client.send(get[String]("k"), 30.seconds).start
        _       <- IO.sleep(200.millis)
        _       <- close
        out     <- waiting.joinWithNever.timeout(2.seconds)
        after   <- client.send(get[String]("k"), 1.second).attempt
      } yield {
        assertEquals(out, Left(ClientTerminated))
        assertEquals(after, Left(ClientTerminated))
      }
    }
  }

  test("sending no commands sends nothing") {
    unusedPort.use { port =>
      RedisClient[IO]
        .to("127.0.0.1", port, cluster = ClusterMode.Standalone)
        .use(client => client.send(EmptyTuple, 1.second).assertEquals(EmptyTuple))
    }
  }

  // the first connection takes the queued sends together, answers the first command, and goes once it has the second: the MULTI of the
  // transaction queued after the first, before answering it. The sends queued behind the transaction wait for MULTI's OK, so they aren't
  // sent
  private def goingAfterTwo(taking: Deferred[IO, Unit], connections: cats.effect.Ref[IO, Int], next: Pipe[IO, RESP, RESP]) =
    RedisClient.impl.connection[IO](
      RedisClient.impl.piped[IO]((_, onConnected) =>
        commands =>
          Stream.eval(connections.updateAndGet(_ + 1)).flatMap { n =>
            if (n == 1)
              Stream.exec(onConnected >> taking.get) ++
                commands.take(2).zipWithIndex.collect { case (_, 0L) => Bulk("v"): RESP } ++
                Stream.raiseError[IO](new Exception("gone"))
            else next(commands)
          }
      ),
      List(address(6379))
    )

  // a send, then a transaction, then sends of the keys, each queued after the one before
  private def queuedBehindTransaction(client: RedisClient[IO], keys: List[Key]) =
    for {
      first       <- client.send(get[String]("f"), 30.seconds).attempt.map(_.flatten).start
      _           <- IO.sleep(100.millis)
      transaction <- client.send(multi(get[String]("t")), 30.seconds).attempt.map(_.flatten).start
      _           <- IO.sleep(100.millis)
      sends       <- keys.parTraverse(k => client.send(get[String](k), 30.seconds).attempt).start
    } yield (first, transaction, sends)

  test("when the connection goes, the sends taken off the queue behind a transaction, which weren't sent, go on the next connection") {
    (Deferred[IO, Unit], IO.ref(0), IO.ref(Vector.empty[RESP])).tupled.flatMap { case (taking, connections, again) =>
      val answering: Pipe[IO, RESP, RESP] = _.evalTap(c => again.update(_ :+ c)).as(Bulk("v"))

      goingAfterTwo(taking, connections, answering).flatMap(RedisClient.impl.mkClient[IO, RESPVersion.RESP2](_)).use { client =>
        for {
          (first, transaction, sends) <- queuedBehindTransaction(client, List(Key("a"), Key("b")))
          _                           <- IO.sleep(200.millis)
          _                           <- taking.complete(())
          answered                    <- first.joinWithNever.timeout(10.seconds)
          ran                         <- transaction.joinWithNever.timeout(10.seconds)
          outcomes                    <- sends.joinWithNever.timeout(10.seconds)
          sent                        <- again.get
        } yield {
          // the transaction's MULTI was sent and not answered, so it may have run, and it isn't sent again
          assertEquals(answered, Right(Some("v")))
          assert(ran.isLeft, s"$ran")
          assertEquals(outcomes, List(Right(Right(Some("v"))), Right(Right(Some("v")))))
          assertEquals(sent.size, 2)
        }
      }
    }
  }

  test("the sends waiting to go on the next connection fail when the client is closed") {
    (Deferred[IO, Unit], IO.ref(0)).tupled.flatMap { case (taking, connections) =>
      goingAfterTwo(taking, connections, _ => Stream.never[IO])
        .flatMap(RedisClient.impl.mkClient[IO, RESPVersion.RESP2](_))
        .allocated
        .flatMap { case (client, close) =>
          for {
            (_, _, sends) <- queuedBehindTransaction(client, List(Key("a"), Key("b")))
            _             <- IO.sleep(200.millis)
            _             <- taking.complete(())
            _             <- IO.sleep(200.millis)
            _             <- close
            outcomes      <- sends.joinWithNever.timeout(2.seconds)
          } yield assert(outcomes.forall(_.fold(_ == ClientTerminated, _.left.exists(_ == ClientTerminated))), s"$outcomes")
        }
    }
  }

  test("the sends taken off the queue together are written at once") {
    (Deferred[IO, Unit], IO.ref(Vector.empty[Int])).tupled.flatMap { case (taking, writes) =>
      // takes nothing from the queue until it's told to, and answers each command, noting how many came in each write
      val channel: (RedisAddress, IO[Unit]) => Pipe[IO, RESP, RESP] = (_, onConnected) =>
        commands =>
          Stream.exec(onConnected >> taking.get) ++
            commands.chunks.evalTap(chunk => writes.update(_ :+ chunk.size)).unchunks.as(Bulk("v"))

      RedisClient.impl
        .connection[IO](RedisClient.impl.piped(channel), List(address(6379)))
        .flatMap(RedisClient.impl.mkClient[IO, RESPVersion.RESP2](_))
        .use { client =>
          for {
            sends    <- List(Key("a"), Key("b"), Key("c")).parTraverse(k => client.send(get[String](k), 30.seconds)).start
            _        <- IO.sleep(200.millis)
            _        <- taking.complete(())
            outcomes <- sends.joinWithNever.timeout(10.seconds)
            written  <- writes.get
          } yield {
            assertEquals(outcomes, List.fill(3)(Right(Some("v"))))
            assertEquals(written, Vector(3))
          }
        }
    }
  }

  test("a command its caller gave up on while it was queued isn't sent") {
    (Deferred[IO, Unit], IO.ref(Vector.empty[RESP])).tupled.flatMap { case (connected, sent) =>
      // takes nothing from the queue until it's told to
      val channel: (RedisAddress, IO[Unit]) => Pipe[IO, RESP, RESP] = (_, onConnected) =>
        commands =>
          Stream.exec(onConnected >> connected.get) ++ commands.evalMap(command => sent.update(_ :+ command).as(Bulk(keyOf(command)): RESP))

      RedisClient.impl
        .connection[IO](RedisClient.impl.piped(channel), List(address(6379)))
        .flatMap(RedisClient.impl.mkClient[IO, RESPVersion.RESP2](_))
        .use { client =>
          for {
            gaveUp   <- client.send(get[String]("late"), 200.millis).attempt
            _        <- connected.complete(())
            answered <- client.send(get[String]("k"), 2.seconds)
            commands <- sent.get
          } yield {
            assert(gaveUp.left.exists(_.isInstanceOf[RequestTimedOut[?]]), s"expected a timeout, got $gaveUp")
            assertEquals(answered, Right(Some("k")))
            assertEquals(commands, Vector[RESP](Arr(Bulk("GET"), Bulk("k"))))
          }
        }
    }
  }

  // queues each of two requests as a send of its own would, without waiting for replies
  private implicit val queuedApart: Handler.Aux[IO, Env[IO], Request[IO] *: Request[IO] *: EmptyTuple, EmptyTuple] =
    new Handler[IO, Env[IO], Request[IO] *: Request[IO] *: EmptyTuple] {
      override type LOut = EmptyTuple
      override def apply(env: Env[IO], in: Request[IO] *: Request[IO] *: EmptyTuple): IO[EmptyTuple] = in match {
        case first *: second *: _ =>
          List(first, second)
            .traverse_(r =>
              Claim[IO].flatMap(claim => IO.monotonic.flatMap(now => env._1(Batch(Vector(r), claim, 30.seconds, now + 30.seconds))))
            )
            .as(EmptyTuple)
      }
    }

  test("when the server is unavailable, a send failed slowly doesn't stop the sends queued with it from failing") {
    // reads nothing for a moment, so that both sends are queued, and goes without connecting
    val unreachable: (RedisAddress, IO[Unit]) => Pipe[IO, RESP, RESP] =
      (_, _) => _ => Stream.sleep_[IO](200.millis) ++ Stream.raiseError[IO](new Exception("unreachable"))

    RedisClient.impl.connection[IO](RedisClient.impl.piped(unreachable), List(address(6379))).use { connection =>
      Deferred[IO, Maybe[Option[String]]].flatMap { answer =>
        val slow = Request[IO, Option[String]](get[String]("a"), _ => IO.sleep(4.seconds))
        val next = Request[IO, Option[String]](get[String]("b"), answer.complete(_).void)
        connection.send(slow *: next *: EmptyTuple, 30.seconds) >>
          answer.get.timeout(10.seconds).map { reply =>
            assertEquals(reply.left.toOption.collect { case ServerUnavailable(cause) => cause.getMessage }, Some("unreachable"))
          }
      }
    }
  }

  test("when answering a reply fails the connection, the requests whose replies came in the same read fail with it") {
    // answers each command, the replies to those sent together coming in one read
    val together: (RedisAddress, IO[Unit]) => Pipe[IO, RESP, RESP] =
      (_, onConnected) => commands => Stream.exec(onConnected) ++ commands.chunks.map(_.map(_ => Bulk("v"): RESP)).unchunks

    RedisClient.impl.connection[IO](RedisClient.impl.piped(together), List(address(6379))).use { connection =>
      (Deferred[IO, Maybe[Option[String]]], Claim[IO], IO.monotonic).flatMapN { (answer, claim, now) =>
        val failing = Request[IO, Option[String]](get[String]("a"), _ => IO.raiseError(new Exception("refused")))
        val next    = Request[IO, Option[String]](get[String]("b"), answer.complete(_).void)
        connection.offer(Batch(Vector(failing, next), claim, 30.seconds, now + 30.seconds)) >>
          answer.get.timeout(10.seconds).map(reply => assertEquals(reply.left.toOption.map(_.getMessage), Some("refused")))
      }
    }
  }

  test("commands on a connection the server closes while they're sent fail with ServerTerminatedConnection, not the socket's error") {
    // each connection takes one command and closes, while the client is still writing the next ones: its writes and reads then fail
    val closing = FakeRedisServer((_, requests) => requests.take(1).as("+OK\r\n"))
    val value   = "v" * 65536
    closing.use { port =>
      RedisClient[IO].to("127.0.0.1", port, cluster = ClusterMode.Standalone).use { client =>
        (1 to 64).toList.parTraverse(i => client.send(set(Key.unsafeFrom(s"k$i"), value), 5.seconds).attempt.map(_.flatten)).map {
          results =>
            val socketErrors = results.collect {
              case Left(e: java.io.IOException)         => e
              case Left(e: _root_.fs2.CompositeFailure) => e
            }
            assertEquals(socketErrors, Nil)
        }
      }
    }
  }
}

private object Throwing
