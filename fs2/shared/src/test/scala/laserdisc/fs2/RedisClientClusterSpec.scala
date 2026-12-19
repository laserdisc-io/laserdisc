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
import cats.effect.{Deferred, IO, Ref, Resource}
import cats.syntax.all.*
import commandsOf.redis_6_2.*
import laserdisc.fs2.literals.*
import laserdisc.protocol.RESPRead
import log.effect.{LogLevel, LogLevels, LogWriter}
import log.effect.internal.Show
import laserdisc.fs2.FakeRedisServer.*
import munit.CatsEffectSuite

import scala.concurrent.duration.*

// two fake primaries, the first serving slots 0 to 8191 and the second the rest: b is in the first's slots (3300) and foo in the second's
// (12182). Each says which slots each serves, where GET, MGET, SET, WATCH and BLPOP keep their keys and that EVAL's keys move, as KeyDB does, and replies
// to the commands it gets as `answer` says, by default with its own name
final class RedisClientClusterSpec extends CatsEffectSuite {

  override val munitIOTimeout: Duration = 60.seconds

  private def words(command: RESP): List[String] =
    command match {
      case Arr(elements) => elements.collect { case Bulk(word) => word }
      case other         => sys.error(s"unexpected command $other")
    }

  private def node(host: String, port: Port, id: Char): String =
    s"*3\r\n${bulk(host)}:${port.value}\r\n${bulk(id.toString * 40)}"
  private def slots(first: Port, second: Port, firstServes: (Int, Int) = 0 -> 8191): String = {
    val (from, to) = firstServes
    val rest       = if (from == 0) (to + 1) -> 16383 else 0 -> (from - 1)
    s"*2\r\n*3\r\n:$from\r\n:$to\r\n${node("127.0.0.1", first, 'a')}*3\r\n:${rest._1}\r\n:${rest._2}\r\n${node("127.0.0.1", second, 'b')}"
  }
  private def info(name: String, first: Int, last: Int, flags: String*): String =
    s"*7\r\n${bulk(name)}:-2\r\n*${flags.size}\r\n${flags.map(f => s"+$f\r\n").mkString}:$first\r\n:$last\r\n:1\r\n*0\r\n"
  private val infos = Map(
    "GET"   -> info("get", 1, 1, "readonly"),
    "MGET"  -> info("mget", 1, -1, "readonly"),
    "SET"   -> info("set", 1, 1, "write"),
    "EVAL"  -> info("eval", 0, 0, "noscript", "movablekeys"),
    "WATCH" -> info("watch", 1, -1, "fast"),
    "DEL"   -> info("del", 1, -1, "write"),
    // a key, then its value
    "MSET"  -> s"*7\r\n${bulk("mset")}:-3\r\n*1\r\n+write\r\n:1\r\n:-1\r\n:2\r\n*0\r\n",
    "BLPOP" -> info("blpop", 1, -2, "write", "blocking"),
    // as Redis 7 says it, with the request policy of a command meant for every primary
    "DBSIZE" -> s"*10\r\n${bulk("dbsize")}:1\r\n*0\r\n:0\r\n:0\r\n:0\r\n*0\r\n*1\r\n${bulk("request_policy:all_shards")}*0\r\n*0\r\n"
  )

  private type Received = Ref[IO, Vector[List[String]]]

  // a fake primary: what it got, in order, and how it answers each command but those every primary answers alike. With `described`, it
  // replies to COMMAND INFO with what it gives
  private def primary(
      slotsReply: IO[String],
      received: Received,
      described: Option[IO[String]] = None
  )(answer: List[String] => IO[String]): (Int, Stream[IO, RESP]) => Stream[IO, String] =
    (_, requests) =>
      requests.map(words).evalMap { ws =>
        received.update(_ :+ ws) >> (ws match {
          case "CLUSTER" :: "SLOTS" :: Nil  => slotsReply
          case "COMMAND" :: "INFO" :: names =>
            described.getOrElse(IO.pure(s"*${names.size}\r\n" + names.map(n => infos.getOrElse(n, "$-1\r\n")).mkString))
          // EVAL script numkeys key...
          case "COMMAND" :: "GETKEYS" :: _ :: _ :: count :: rest =>
            val keys = rest.take(count.toInt)
            IO.pure(s"*${keys.size}\r\n" + keys.map(bulk).mkString)
          case other => answer(other)
        })
      }

  private def named(name: String): List[String] => IO[String] = _ => IO.pure(bulk(name))

  // two fake primaries, each answering as its function says, given both ports and what each got
  private def cluster(
      first: (Port, Port, Received) => List[String] => IO[String],
      second: (Port, Port, Received) => List[String] => IO[String],
      slotsReply: (Port, Port) => IO[String] = (a, b) => IO.pure(slots(a, b)),
      described: Option[IO[String]] = None
  ): Resource[IO, (Port, Received, Received)] =
    (toldLater, toldLater, Resource.eval(IO.ref(Vector.empty[List[String]])), Resource.eval(IO.ref(Vector.empty[List[String]]))).tupled
      .evalMap { case ((a, answerA), (b, answerB), gotA, gotB) =>
        answerA(primary(slotsReply(a, b), gotA, described)(first(a, b, gotA))) >>
          answerB(primary(slotsReply(a, b), gotB, described)(second(a, b, gotB))).as((a, gotA, gotB))
      }

  // the first primary serving every slot, as once the second failed, and only the first's slots, as when the cluster lost the second
  private def onlyFirst(first: Port): String  = s"*1\r\n*3\r\n:0\r\n:16383\r\n${node("127.0.0.1", first, 'a')}"
  private def firstsOnly(first: Port): String = s"*1\r\n*3\r\n:0\r\n:8191\r\n${node("127.0.0.1", first, 'a')}"

  // as cluster, with the second primary stopped by what's given, as a node that failed, and how many connections it has open
  private def failing(
      first: (Port, Port, Received) => List[String] => IO[String],
      second: (Port, Port, Received) => List[String] => IO[String],
      slotsReply: (Port, Port) => IO[String]
  ): Resource[IO, (Port, Port, Received, Received, IO[Unit], IO[Int])] =
    (
      toldLater,
      Resource.make(toldLater.allocated.flatMap { case (second, stop) => stop.memoize.tupleLeft(second) })(_._2),
      Resource.eval(IO.ref(Vector.empty[List[String]])),
      Resource.eval(IO.ref(Vector.empty[List[String]])),
      Resource.eval(IO.ref(0))
    ).tupled
      .evalMap { case ((a, answerA), ((b, answerB), stopB), gotA, gotB, openB) =>
        val secondServing                                          = primary(slotsReply(a, b), gotB)(second(a, b, gotB))
        val counted: (Int, Stream[IO, RESP]) => Stream[IO, String] =
          (n, requests) => Stream.exec(openB.update(_ + 1)) ++ secondServing(n, requests).onFinalize(openB.update(_ - 1))
        answerA(primary(slotsReply(a, b), gotA)(first(a, b, gotA))) >> answerB(counted).as((a, b, gotA, gotB, stopB, openB.get))
      }

  // until what's checked holds, for at most 10 seconds
  private def eventually(check: IO[Boolean], what: String): IO[Unit] =
    IO.monotonic.flatMap { start =>
      def loop: IO[Unit] =
        check.ifM(
          IO.unit,
          IO.monotonic.flatMap(now => if (now - start < 10.seconds) IO.sleep(50.millis) >> loop else IO(fail(s"never $what")))
        )
      loop
    }

  private def slotsAsked(received: Received): IO[Int] = received.get.map(_.count(_.take(2) == List("CLUSTER", "SLOTS")))

  private def commands(received: Received): IO[Vector[String]] =
    received.get.map(_.filterNot(ws => ws.headOption.contains("CLUSTER") || ws.headOption.contains("COMMAND")).map(_.mkString(" ")))

  test("a client sends each command to the primary that serves its key's slot, and a send's replies come in its order") {
    cluster((_, _, _) => named("first"), (_, _, _) => named("second")).use { case (port, gotA, gotB) =>
      RedisClient[IO].to("127.0.0.1", port).use { client =>
        client.send(get[String]("foo"), get[String]("b"), set("foo", "x")).map { case (foo, b, _) =>
          assertEquals(foo, Right(Some("second")))
          assertEquals(b, Right(Some("first")))
        }
      } >> (commands(gotA), commands(gotB)).tupled.map { case (a, b) =>
        assertEquals(a, Vector("GET b"))
        assertEquals(b, Vector("GET foo", "SET foo x"))
      }
    }
  }

  test("a client asks which primary serves which slots once, and where a command's keys are once per command") {
    cluster((_, _, _) => named("first"), (_, _, _) => named("second")).use { case (port, gotA, _) =>
      RedisClient[IO].to("127.0.0.1", port).use { client =>
        client.send(get[String]("b")) >> client.send(get[String]("b")) >> client.send(get[String]("b"), mget[String, String]("b", "{b}c"))
      } >> gotA.get.map { got =>
        assertEquals(got.count(_.take(2) == List("CLUSTER", "SLOTS")), 1)
        assertEquals(
          got.filter(_.take(2) == List("COMMAND", "INFO")),
          Vector(List("COMMAND", "INFO", "GET"), List("COMMAND", "INFO", "MGET"))
        )
      }
    }
  }

  test("a command whose keys are in different slots isn't sent, and fails with the slots") {
    cluster((_, _, _) => named("first"), (_, _, _) => named("second")).use { case (port, gotA, gotB) =>
      RedisClient[IO]
        .to("127.0.0.1", port)
        .use { client =>
          client.send(mget[String, String]("b", "foo"))
        }
        .map(sent => assertEquals(sent, Left(CrossSlotRefused("MGET", List(3300, 12182))))) >>
        (commands(gotA), commands(gotB)).tupled.map(sent => assertEquals(sent, (Vector.empty[String], Vector.empty[String])))
    }
  }

  // each key's value is its name and the primary's: MGET's of each, DEL's count of them, and MSET's OK
  private def keyed(name: String): List[String] => IO[String] = {
    case "MGET" :: keys => IO.pure(s"*${keys.size}\r\n" + keys.map(key => bulk(s"$key $name")).mkString)
    case "DEL" :: keys  => IO.pure(s":${keys.size}\r\n")
    case "MSET" :: _    => IO.pure("+OK\r\n")
    case _              => IO.pure(bulk(name))
  }

  test("a command sent acrossSlots goes in parts, one to the primary of each slot, and their replies are joined into the command's") {
    cluster((_, _, _) => keyed("first"), (_, _, _) => keyed("second")).use { case (port, gotA, gotB) =>
      RedisClient[IO]
        .to("127.0.0.1", port)
        .use { client =>
          client.send(
            mget[String, String, String]("b", "foo", "{b}c").acrossSlots,
            del("foo", "b", "{b}c").acrossSlots,
            mset("b", 1, "foo", 2).acrossSlots,
            mget[String, String]("b", "{b}c").acrossSlots
          )
        }
        .map(replies =>
          assertEquals(
            replies,
            (Right(("b first", "foo second", "{b}c first")), Right(NonNegInt(3)), Right(OK), Right(("b first", "{b}c first")))
          )
        ) >>
        (commands(gotA), commands(gotB)).tupled.map { case (a, b) =>
          assertEquals(a, Vector("MGET b {b}c", "DEL b {b}c", "MSET b 1", "MGET b {b}c"))
          assertEquals(b, Vector("MGET foo", "DEL foo", "MSET foo 2"))
        }
    }
  }

  // OK to CLIENT CACHING, or what's given, and as keyed to anything else
  private def cachingKeyed(name: String, cached: String = "+OK\r\n"): List[String] => IO[String] = {
    case "CLIENT" :: "CACHING" :: _ => IO.pure(cached)
    case other                      => keyed(name)(other)
  }

  test("a cached command sent acrossSlots has CLIENT CACHING before each part, on the part's primary, as it applies only to the next") {
    cluster((_, _, _) => cachingKeyed("first"), (_, _, _) => cachingKeyed("second")).use { case (port, gotA, gotB) =>
      RedisClient[IO]
        .to("127.0.0.1", port)
        .use(_.send(mget[String, String]("b", "foo").acrossSlots.cached))
        .flatMap { got =>
          (commands(gotA), commands(gotB)).tupled.map { case (a, b) =>
            assertEquals(got, Right(("b first", "foo second")))
            assertEquals(a, Vector("CLIENT CACHING YES", "MGET b"))
            assertEquals(b, Vector("CLIENT CACHING YES", "MGET foo"))
          }
        }
    }
  }

  test("a cached command sent acrossSlots fails with the slot of a part whose primary refused CLIENT CACHING, as that part isn't tracked") {
    cluster((_, _, _) => cachingKeyed("first"), (_, _, _) => cachingKeyed("second", "-ERR no\r\n")).use { case (port, _, _) =>
      RedisClient[IO]
        .to("127.0.0.1", port)
        .use(_.send(mget[String, String]("b", "foo").acrossSlots.cached))
        .map(got => assertEquals(got, Left(AcrossSlotsFailed("MGET", 12182, Err("ERR no")))))
    }
  }

  test("a command sent acrossSlots fails with the slot of a part that failed, and a plain one whose keys are in different slots says to") {
    val failing: List[String] => IO[String] = {
      case "MGET" :: _ => IO.pure("-ERR no\r\n")
      case other       => keyed("second")(other)
    }
    cluster((_, _, _) => keyed("first"), (_, _, _) => failing).use { case (port, _, _) =>
      RedisClient[IO].to("127.0.0.1", port).use { client =>
        client.send(mget[String, String]("b", "foo").acrossSlots, mget[String, String]("b", "foo")).map { case (inParts, plain) =>
          assertEquals(inParts, Left(AcrossSlotsFailed("MGET", 12182, Err("ERR no"))))
          assert(plain.left.exists(_.getMessage.endsWith("or send it in parts with acrossSlots")), plain.toString)
        }
      }
    }
  }

  test("a command whose keys move is sent where COMMAND GETKEYS says its keys are") {
    cluster((_, _, _) => named("first"), (_, _, _) => named("second")).use { case (port, _, gotB) =>
      RedisClient[IO]
        .to("127.0.0.1", port)
        .use { client =>
          client.send(eval[Bulk, String]("return 1", OneOrMoreKeys.unsafeFrom(List(Key("foo")))))
        }
        .map(sent => assertEquals(sent, Right("second"))) >> commands(gotB).map(sent => assertEquals(sent, Vector("EVAL return 1 1 foo")))
    }
  }

  test("a command a primary says MOVED for goes to the primary it names, which the client sends that slot's next commands to") {
    IO.ref(false).flatMap { movedYet =>
      val first: (Port, Port, Received) => List[String] => IO[String] = (_, b, _) => {
        case List("GET", "b") => movedYet.set(true).as(s"-MOVED 3300 127.0.0.1:${b.value}\r\n")
        case _                => IO.pure(bulk("first"))
      }
      // once moved, the primaries say the second serves slot 3300
      val slotsNow: (Port, Port) => IO[String] = (a, b) => movedYet.get.map(moved => if (moved) slots(a, b, 3301 -> 16383) else slots(a, b))
      cluster(first, (_, _, _) => named("second"), slotsNow).use { case (port, gotA, gotB) =>
        RedisClient[IO]
          .to("127.0.0.1", port)
          .use { client =>
            (client.send(get[String]("b")), IO.sleep(200.millis) >> client.send(get[String]("b"))).tupled
          }
          .map(replies => assertEquals(replies, (Right(Some("second")), Right(Some("second"))))) >>
          (commands(gotA), commands(gotB)).tupled.map(sent => assertEquals(sent, (Vector("GET b"), Vector("GET b", "GET b"))))
      }
    }
  }

  // the values of a send's SET b commands, and those a primary got, in the order it got them
  private val sets                                            = (1 to 10).toList.map(_.toString)
  private def setsGot(received: Received): IO[Vector[String]] =
    commands(received).map(_.filter(_.startsWith("SET b ")).map(_.stripPrefix("SET b ")))

  test("a send's commands redirected by MOVED, ASK or TRYAGAIN reach the node they're redirected to in the send's order") {
    val second: (Port, Port, Received) => List[String] => IO[String] = (_, _, _) => _ => IO.pure("+OK\r\n")
    // the first primary redirects each SET as the reply says, and answers it when it's sent again, after a TRYAGAIN
    def redirected(reply: Port => String): (Port, Port, Received) => List[String] => IO[String] = (_, b, got) => {
      case "SET" :: "b" :: value :: Nil =>
        got.get.map(all => if (all.count(_ == List("SET", "b", value)) > 1) "+OK\r\n" else reply(b))
      case _ => IO.pure(bulk("first"))
    }
    val replies = List(
      "MOVED"    -> ((b: Port) => s"-MOVED 3300 127.0.0.1:${b.value}\r\n"),
      "ASK"      -> ((b: Port) => s"-ASK 3300 127.0.0.1:${b.value}\r\n"),
      "TRYAGAIN" -> ((_: Port) => "-TRYAGAIN Multiple keys request during rehashing of slot\r\n")
    )
    replies.traverse_ { case (name, reply) =>
      val once = cluster(redirected(reply), second).use { case (port, gotA, gotB) =>
        RedisClient[IO].to("127.0.0.1", port).use(_.send(Protocols.traverse(sets)(value => Protocols(set("b", value))))).map { sent =>
          assertEquals(sent, sets.map(_ => Right(OK)), name)
        } >> (if (name == "TRYAGAIN") setsGot(gotA).map(_.drop(sets.size)) else setsGot(gotB))
      }
      // as often as it takes for a race to show
      once.replicateA(10).map(_.foreach(order => assertEquals(order, sets.toVector, name)))
    }
  }

  test("a command a primary says ASK for goes to the node it names after ASKING, and the slot's next command still to the primary") {
    IO.ref(0).flatMap { asked =>
      val first: (Port, Port, Received) => List[String] => IO[String] = (_, b, _) => {
        case List("GET", "b") => asked.getAndUpdate(_ + 1).map(n => if (n == 0) s"-ASK 3300 127.0.0.1:${b.value}\r\n" else bulk("first"))
        case _                => IO.pure(bulk("first"))
      }
      val second: (Port, Port, Received) => List[String] => IO[String] = (_, _, _) => {
        case List("ASKING") => IO.pure("+OK\r\n")
        case _              => IO.pure(bulk("second"))
      }
      cluster(first, second).use { case (port, gotA, gotB) =>
        RedisClient[IO]
          .to("127.0.0.1", port)
          .use { client =>
            (client.send(get[String]("b")), client.send(get[String]("b"))).tupled
          }
          .map(replies => assertEquals(replies, (Right(Some("second")), Right(Some("first"))))) >>
          (commands(gotA), commands(gotB)).tupled.map(sent => assertEquals(sent, (Vector("GET b", "GET b"), Vector("ASKING", "GET b"))))
      }
    }
  }

  test("a command a primary says TRYAGAIN for is sent to it again a moment later") {
    IO.ref(0).flatMap { tries =>
      val first: (Port, Port, Received) => List[String] => IO[String] = (_, _, _) =>
        _ =>
          tries.getAndUpdate(_ + 1).map(n => if (n == 0) "-TRYAGAIN Multiple keys request during rehashing of slot\r\n" else bulk("first"))
      cluster(first, (_, _, _) => named("second")).use { case (port, gotA, _) =>
        RedisClient[IO].to("127.0.0.1", port).use(_.send(get[String]("b"))).map(reply => assertEquals(reply, Right(Some("first")))) >>
          commands(gotA).map(sent => assertEquals(sent, Vector("GET b", "GET b")))
      }
    }
  }

  test("a command sent back and forth by MOVED fails with the last one after five redirections") {
    val first: (Port, Port, Received) => List[String] => IO[String]  = (_, b, _) => _ => IO.pure(s"-MOVED 3300 127.0.0.1:${b.value}\r\n")
    val second: (Port, Port, Received) => List[String] => IO[String] = (a, _, _) => _ => IO.pure(s"-MOVED 3300 127.0.0.1:${a.value}\r\n")
    cluster(first, second).use { case (port, gotA, gotB) =>
      RedisClient[IO].to("127.0.0.1", port).use(_.send(get[String]("b"))).map {
        case Left(Err(message)) => assert(message.startsWith("MOVED 3300 "), message)
        case other              => fail(s"expected the last MOVED, got $other")
      } >> (commands(gotA), commands(gotB)).tupled.map { case (a, b) => assertEquals(a.size + b.size, 6) }
    }
  }

  test(
    "a client opened for a cluster fails its commands with NotACluster when the server doesn't run as one, and one detecting sends them"
  ) {
    val standalone = FakeRedisServer { (_, requests) =>
      requests.map(words).map {
        case "CLUSTER" :: _ => "-ERR This instance has cluster support disabled\r\n"
        case _              => bulk("alone")
      }
    }
    standalone.use { port =>
      val forced   = RedisClient[IO].to("127.0.0.1", port, cluster = ClusterMode.Cluster()).use(_.send(get[String]("b")))
      val detected = RedisClient[IO].to("127.0.0.1", port).use(client => client.send(get[String]("b")) >> client.send(get[String]("b")))
      (forced, detected).tupled.map { case (refused, sent) =>
        assertEquals(refused, Left(NotACluster("ERR This instance has cluster support disabled")))
        assertEquals(sent, Right(Some("alone")))
      }
    }
  }

  test("a server refusing CLUSTER SLOTS only for now, as while it loads its data, is asked again by the next send") {
    IO.ref(0).flatMap { asked =>
      val loading = FakeRedisServer { (_, requests) =>
        requests.map(words).evalMap {
          case "CLUSTER" :: _ =>
            asked.getAndUpdate(_ + 1).map { n =>
              if (n == 0) "-LOADING Redis is loading the dataset in memory\r\n" else "-ERR This instance has cluster support disabled\r\n"
            }
          case _ => IO.pure(bulk("alone"))
        }
      }
      loading
        .use { port =>
          RedisClient[IO].to("127.0.0.1", port).use(client => (client.send(get[String]("b")), client.send(get[String]("b"))).tupled)
        }
        .map { case (first, second) =>
          assertEquals(first, Left(Err("LOADING Redis is loading the dataset in memory")))
          assertEquals(second, Right(Some("alone")))
        }
    }
  }

  // a primary that queues the commands between MULTI and EXEC, answering EXEC with its name for each, or with EXECABORT once one was
  // refused, which `inside` says of each, given the second primary's port, and WATCH and UNWATCH with OK
  private def transactional(
      name: String,
      inside: Port => List[String] => String = _ => _ => "+QUEUED\r\n"
  ): IO[(Port, Port, Received) => List[String] => IO[String]] =
    IO.ref(Option.empty[(Int, Boolean)]).map { queue => (_, second, _) =>
      {
        case List("MULTI")                  => queue.set(Some(0 -> false)).as("+OK\r\n")
        case "WATCH" :: _ | List("UNWATCH") => IO.pure("+OK\r\n")
        case List("EXEC")                   =>
          queue.getAndSet(None).map {
            case Some((_, true))  => "-EXECABORT Transaction discarded because of previous errors.\r\n"
            case Some((n, false)) => s"*$n\r\n" + bulk(name) * n
            case None             => "-ERR EXEC without MULTI\r\n"
          }
        case command =>
          queue.get.flatMap {
            case Some((n, aborted)) =>
              val reply  = inside(second)(command)
              val queued = reply == "+QUEUED\r\n"
              queue.set(Some((if (queued) n + 1 else n) -> (aborted || !queued))).as(reply)
            case None => IO.pure(bulk(name))
          }
      }
    }

  private def raw(words: String*): Protocol[RESP] = Protocol(words.head, words.toList.tail).as(using protocol.RESPRead.raw)

  test(
    "a transaction goes to the primary of the slot keys were watched in, and one with keys in another slot isn't sent, keeping the watch"
  ) {
    (transactional("first"), transactional("second")).tupled.flatMap { case (first, second) =>
      cluster(first, second).use { case (port, gotA, gotB) =>
        RedisClient[IO].to("127.0.0.1", port).use { client =>
          for {
            _       <- client.send(watch("foo"))
            ran     <- client.send(multi(get[String]("foo")))
            _       <- client.send(watch("foo"))
            refused <- client.send(multi(get[String]("b")))
            _       <- client.send(unwatch)
          } yield {
            assertEquals(ran, Right(Some(Right(Some("second")))))
            assertEquals(refused, Left(CrossSlotRefused("MULTI", List(12182, 3300))))
          }
        } >> (commands(gotA), commands(gotB)).tupled.map { case (a, b) =>
          assertEquals(a, Vector.empty[String])
          assertEquals(b, Vector("WATCH foo", "MULTI", "GET foo", "EXEC", "WATCH foo", "UNWATCH"))
        }
      }
    }
  }

  test("a MULTI typed as a plain command takes what's typed after it to its node until EXEC, which the client sends nowhere else") {
    (transactional("first", second => _ => s"-MOVED 12182 127.0.0.1:${second.value}\r\n"), transactional("second")).tupled.flatMap {
      case (first, second) =>
        cluster(first, second).use { case (port, gotA, gotB) =>
          RedisClient[IO].to("127.0.0.1", port).use { client =>
            List(raw("MULTI"), raw("GET", "foo"), raw("EXEC"), raw("GET", "foo")).traverse(client.send(_)).map { replies =>
              assertEquals(replies.map(_.isRight), List(true, false, false, true))
            }
          } >> (commands(gotA), commands(gotB)).tupled.map { case (a, b) =>
            assertEquals(a, Vector("MULTI", "GET foo", "EXEC"))
            assertEquals(b, Vector("GET foo"))
          }
        }
    }
  }

  test("a transaction a primary says MOVED for is sent to the primary it names, unless keys were watched for it") {
    val movingB: Port => List[String] => String = second => {
      case List("GET", "b") => s"-MOVED 3300 127.0.0.1:${second.value}\r\n"
      case _                => "+QUEUED\r\n"
    }
    def run(watching: Boolean) =
      (transactional("first", movingB), transactional("second")).tupled.flatMap { case (first, second) =>
        cluster(first, second).use { case (port, _, gotB) =>
          RedisClient[IO]
            .to("127.0.0.1", port)
            .use { client =>
              client.send(watch("b")).whenA(watching) >> client.send(multi(get[String]("b")))
            }
            .product(commands(gotB))
        }
      }
    (run(watching = false), run(watching = true)).tupled.map { case ((unwatched, sentOn), (watched, sentOnWatched)) =>
      assertEquals(unwatched, Right(Some(Right(Some("second")))))
      assertEquals(sentOn, Vector("MULTI", "GET b", "EXEC"))
      assert(watched.left.exists(_.getMessage.startsWith("MOVED 3300 ")), watched.toString)
      assertEquals(sentOnWatched, Vector.empty[String])
    }
  }

  test("a watched transaction goes where the keys were watched, even once their slot has moved, and isn't sent on elsewhere") {
    IO.ref(false).flatMap { moved =>
      val slotsNow: (Port, Port) => IO[String] = (a, b) => moved.get.map(m => if (m) slots(a, b, firstServes = 0 -> 13000) else slots(a, b))
      (transactional("first"), transactional("second")).tupled.flatMap { case (first, second) =>
        cluster(first, second, slotsNow).use { case (port, gotA, gotB) =>
          RedisClient[IO]
            .to("127.0.0.1", port, cluster = ClusterMode.Detect(refreshSlotsEvery = Some(200.millis)))
            .use { client =>
              client.send(watch("foo")) >> moved.set(true) >>
                eventually(client.send(get[String]("foo")).map(_ == Right(Some("first"))), "read foo where it's served now") >>
                client.send(multi(get[String]("foo")))
            }
            .flatMap { ran =>
              (commands(gotA), commands(gotB)).tupled.map { case (onA, onB) =>
                assertEquals(ran, Right(Some(Right(Some("second")))))
                assert(!onA.contains("MULTI"), onA)
                assertEquals(onB.headOption, Some("WATCH foo"))
                assertEquals(onB.dropWhile(_ != "MULTI"), Vector("MULTI", "GET foo", "EXEC"))
              }
            }
        }
      }
    }
  }

  test("a watched transaction whose keys were watched on a node that left the cluster fails with WatchLost, and isn't sent") {
    IO.ref(false).flatMap { left =>
      val slotsNow: (Port, Port) => IO[String] = (a, b) => left.get.map(l => if (l) onlyFirst(a) else slots(a, b))
      (transactional("first"), transactional("second")).tupled.flatMap { case (first, second) =>
        failing(first, second, slotsNow).use { case (port, secondPort, gotA, _, _, openOnSecond) =>
          RedisClient[IO]
            .to("127.0.0.1", port, cluster = ClusterMode.Detect(refreshSlotsEvery = Some(200.millis)))
            .use { client =>
              client.send(watch("foo")) >> left.set(true) >>
                eventually(openOnSecond.map(_ == 0), "closed the connection to the node that left") >>
                client.send(multi(get[String]("foo")))
            }
            .flatMap { ran =>
              commands(gotA).map { onA =>
                assertEquals(ran, Left(WatchLost(address(secondPort))))
                assert(!onA.contains("MULTI"), onA)
              }
            }
        }
      }
    }
  }

  // OK to CLIENT CACHING, and its name to anything else
  private def cachingOk(name: String): List[String] => IO[String] = {
    case "CLIENT" :: "CACHING" :: _ => IO.pure("+OK\r\n")
    case _                          => IO.pure(bulk(name))
  }

  test("a cached command refused before it's sent sends nothing, so its CLIENT CACHING doesn't apply to the next command") {
    cluster((_, _, _) => cachingOk("first"), (_, _, _) => cachingOk("second")).use { case (port, gotA, gotB) =>
      RedisClient[IO]
        .to("127.0.0.1", port)
        .use { client =>
          client.send(mget[String, String]("b", "foo").notCached).flatMap { got =>
            assert(got.left.exists(_.isInstanceOf[CrossSlotRefused]), got)
            client.send(get[String]("b")).map(after => assertEquals(after, Right(Some("first"))))
          }
        } >> (commands(gotA), commands(gotB)).tupled.map(sent => assertEquals(sent, (Vector("GET b"), Vector.empty[String])))
    }
  }

  test("CLIENT CACHING alone fails without being sent, as it would apply to the next command on the node it went to") {
    cluster((_, _, _) => cachingOk("first"), (_, _, _) => cachingOk("second")).use { case (port, gotA, gotB) =>
      RedisClient[IO]
        .to("127.0.0.1", port)
        .use(_.send(Protocol("CLIENT", List("CACHING", "YES")).as(using protocol.RESPRead.raw)))
        .flatMap { got =>
          (commands(gotA), commands(gotB)).tupled.map { sent =>
            assertEquals(got, Left(CachingCommandRefused))
            assertEquals(sent, (Vector.empty[String], Vector.empty[String]))
          }
        }
    }
  }

  test("a watch sent cached fails without being sent or watching, so a transaction after it in another slot isn't refused for it") {
    // a transaction of one command
    val one: List[String] => IO[String] = {
      case List("EXEC") => IO.pure("*1\r\n+OK\r\n")
      case other        => transacting(other)
    }
    cluster((_, _, _) => one, (_, _, _) => one).use { case (port, gotA, gotB) =>
      RedisClient[IO]
        .to("127.0.0.1", port)
        .use { client =>
          val watching = Protocol.cachedNeeding[OK, RESPVersion](on0 = true, watch("foo"))
          (client.send(watching), client.send(multi(set("b", "x")))).tupled
        }
        .flatMap { case (watched, ran) =>
          (commands(gotA), commands(gotB)).tupled.map { case (onA, onB) =>
            assertEquals(watched, Left(CachedCommandRefused("WATCH")))
            assertEquals(ran, Right(Some(Right(OK))))
            assertEquals(onA, Vector("MULTI", "SET b x", "EXEC"))
            assertEquals(onB, Vector.empty[String])
          }
        }
    }
  }

  test("a cached command goes with its CLIENT CACHING to the command's node") {
    cluster((_, _, _) => cachingOk("first"), (_, _, _) => cachingOk("second")).use { case (port, gotA, gotB) =>
      RedisClient[IO]
        .to("127.0.0.1", port)
        .use(_.send(get[String]("foo").cached))
        .flatMap { got =>
          (commands(gotA), commands(gotB)).tupled.map { case (onA, onB) =>
            assertEquals(got, Right(Some("second")))
            assertEquals(onA, Vector.empty[String])
            assertEquals(onB, Vector("CLIENT CACHING YES", "GET foo"))
          }
        }
    }
  }

  test("a cached command is sent on with its CLIENT CACHING, when a MOVED sends it elsewhere") {
    val movingFoo: (Port, Port, Received) => List[String] => IO[String] = (a, _, _) => {
      case List("GET", "foo") => IO.pure(s"-MOVED 12182 127.0.0.1:${a.value}\r\n")
      case other              => cachingOk("second")(other)
    }
    cluster((_, _, _) => cachingOk("first"), movingFoo).use { case (port, gotA, gotB) =>
      RedisClient[IO]
        .to("127.0.0.1", port)
        .use(_.send(get[String]("foo").cached))
        .flatMap { got =>
          (commands(gotA), commands(gotB)).tupled.map { case (onA, onB) =>
            assertEquals(got, Right(Some("first")))
            assertEquals(onA, Vector("CLIENT CACHING YES", "GET foo"))
            assertEquals(onB, Vector("CLIENT CACHING YES", "GET foo"))
          }
        }
    }
  }

  // the second node sends GET foo on to the first with ASK, as when foo's slot is moving there, and says OK to WATCH; the first runs a
  // transaction as a server does, with "first" as GET's result
  private def askingFoo(first: Port): List[String] => IO[String] = {
    case List("GET", "foo") => IO.pure(s"-ASK 12182 127.0.0.1:${first.value}\r\n")
    case "WATCH" :: _       => IO.pure("+OK\r\n")
    case other              => cachingOk("second")(other)
  }
  private val transacting: List[String] => IO[String] = {
    case List("ASKING") | List("MULTI") => IO.pure("+OK\r\n")
    case List("EXEC")                   => IO.pure(s"*2\r\n+OK\r\n${bulk("first")}")
    case _                              => IO.pure("+QUEUED\r\n")
  }

  test("after an ASK, a cached command is sent on with its CLIENT CACHING in a transaction after ASKING, as each applies only to the next") {
    cluster((_, _, _) => transacting, (a, _, _) => askingFoo(a)).use { case (port, gotA, _) =>
      RedisClient[IO]
        .to("127.0.0.1", port)
        .use(_.send(get[String]("foo").cached))
        .flatMap { got =>
          commands(gotA).map { onA =>
            assertEquals(got, Right(Some("first")))
            assertEquals(onA, Vector("ASKING", "MULTI", "CLIENT CACHING YES", "GET foo", "EXEC"))
          }
        }
    }
  }

  test("after an ASK, a cached command fails with CLIENT CACHING's refusal, which comes only once EXEC runs it, not with the read") {
    val refusing: List[String] => IO[String] = {
      case List("EXEC") => IO.pure(s"*2\r\n-ERR CLIENT CACHING can be called only when the client is in tracking mode\r\n${bulk("first")}")
      case other        => transacting(other)
    }
    cluster((_, _, _) => refusing, (a, _, _) => askingFoo(a)).use { case (port, _, _) =>
      RedisClient[IO]
        .to("127.0.0.1", port)
        .use(_.send(get[String]("foo").cached))
        .map(got => assert(got.left.exists(_.getMessage.contains("CLIENT CACHING")), s"$got"))
    }
  }

  test("after an ASK, with keys watched, a cached command fails with the ASK, as a transaction would end the watch") {
    cluster((_, _, _) => transacting, (a, _, _) => askingFoo(a)).use { case (port, gotA, _) =>
      RedisClient[IO]
        .to("127.0.0.1", port)
        .use(client => client.send(watch("foo")) >> client.send(get[String]("foo").cached))
        .flatMap { got =>
          commands(gotA).map { onA =>
            assert(got.left.exists(_.getMessage.startsWith("ASK 12182")), s"$got")
            assertEquals(onA, Vector.empty[String])
          }
        }
    }
  }

  test("a watch answered with ASK fails with it, and isn't sent on, so the transaction after it goes where the slot is served, unwatched") {
    val askingWatch: (Port, Port, Received) => List[String] => IO[String] = (a, _, _) => {
      case "WATCH" :: _  => IO.pure(s"-ASK 12182 127.0.0.1:${a.value}\r\n")
      case List("MULTI") => IO.pure("+OK\r\n")
      case List("EXEC")  => IO.pure("*1\r\n+OK\r\n")
      case _             => IO.pure("+QUEUED\r\n")
    }
    cluster((_, _, _) => transacting, askingWatch).use { case (port, gotA, gotB) =>
      RedisClient[IO]
        .to("127.0.0.1", port)
        .use(client => (client.send(watch("foo")), client.send(multi(set("foo", "x")))).tupled)
        .flatMap { case (watching, ran) =>
          (commands(gotA), commands(gotB)).tupled.map { case (onA, onB) =>
            assert(watching.left.exists(_.getMessage.startsWith("ASK 12182")), s"$watching")
            assertEquals(ran, Right(Some(Right(OK))))
            assertEquals(onA, Vector.empty[String])
            assertEquals(onB, Vector("WATCH foo", "MULTI", "SET foo x", "EXEC"))
          }
        }
    }
  }

  test("a setting for every connection, sent as a node's connection opens, is set on that connection too") {
    val (first, second)  = (address(Port.unsafeFrom(17001)), address(Port.unsafeFrom(17002)))
    val slotsReply: RESP = Arr(
      Arr(Num(0), Num(8191), Arr(Bulk("127.0.0.1"), Num(17001), Bulk("a" * 40))),
      Arr(Num(8192), Num(16383), Arr(Bulk("127.0.0.1"), Num(17002), Bulk("b" * 40)))
    )
    (IO.ref(Map.empty[RedisAddress, Vector[String]]), Deferred[IO, Unit], Deferred[IO, Unit]).flatMapN { (received, opening, opened) =>
      // a fake node: it keeps what it gets, and answers CLUSTER SLOTS with both nodes, CLIENT with OK and anything else with its port
      val server: (RedisAddress, IO[Unit]) => _root_.fs2.Pipe[IO, RESP, RESP] = (at, onConnected) =>
        commands =>
          Stream.exec(onConnected) ++ commands.evalMap { command =>
            val ws = words(command)
            received
              .update(all => all.updated(at, all.getOrElse(at, Vector.empty) :+ ws.mkString(" ")))
              .as(ws match {
                case "CLUSTER" :: "SLOTS" :: Nil  => slotsReply
                case "COMMAND" :: "INFO" :: names => decoded(s"*${names.size}\r\n" + names.map(infos.getOrElse(_, "$-1\r\n")).mkString)
                case "CLIENT" :: _                => Str("OK")
                case _                            => Bulk(at.port.value.toString)
              })
          }
      val wire = RedisClient.impl.piped(server)
      // the second node's connection, opened with the settings as they were, waits until let through
      val open: (RedisAddress, RedisClient.impl.Kept) => Resource[IO, RedisClient.impl.Connection[IO]] = (at, kept) =>
        Resource.eval((opening.complete(()) >> opened.get).whenA(at == second)) >>
          RedisClient.impl.connection[IO](wire, List(at), keptFirst = kept)
      val tracking = Protocol("CLIENT", List("TRACKING", "ON")).as(using RESPRead.raw)
      RedisClient.impl
        .connection[IO](wire, List(first))
        .flatMap(seed => ClusterRouter[IO](seed, open, ClusterMode.Detect(), first.host, RESPVersion.RESP2))
        .flatMap(RedisClient.impl.mkClientOf[IO, RESPVersion.RESP2](_, Stream.empty))
        .use { client =>
          for {
            _       <- client.send(get[String]("b"))
            toNode  <- client.node(second).send(get[String]("foo")).start
            _       <- opening.get
            tracked <- client.send(tracking).start
            _       <- IO.sleep(200.millis)
            _       <- opened.complete(())
            _       <- toNode.joinWithNever
            set     <- tracked.joinWithNever
            got     <- received.get
          } yield {
            assertEquals(set, Right(Str("OK")))
            assertEquals(got.getOrElse(second, Vector.empty).count(_ == "CLIENT TRACKING ON"), 1, got)
          }
        }
    }
  }

  test("a setting for every connection reaches a node's connection still opening once the setting's time is up, before its first command") {
    val (first, second)  = (address(Port.unsafeFrom(17001)), address(Port.unsafeFrom(17002)))
    val slotsReply: RESP = Arr(
      Arr(Num(0), Num(8191), Arr(Bulk("127.0.0.1"), Num(17001), Bulk("a" * 40))),
      Arr(Num(8192), Num(16383), Arr(Bulk("127.0.0.1"), Num(17002), Bulk("b" * 40)))
    )
    (IO.ref(Map.empty[RedisAddress, Vector[String]]), Deferred[IO, Unit], Deferred[IO, Unit]).flatMapN { (received, opening, opened) =>
      val server: (RedisAddress, IO[Unit]) => _root_.fs2.Pipe[IO, RESP, RESP] = (at, onConnected) =>
        commands =>
          Stream.exec(onConnected) ++ commands.evalMap { command =>
            val ws = words(command)
            received
              .update(all => all.updated(at, all.getOrElse(at, Vector.empty) :+ ws.mkString(" ")))
              .as(ws match {
                case "CLUSTER" :: "SLOTS" :: Nil  => slotsReply
                case "COMMAND" :: "INFO" :: names => decoded(s"*${names.size}\r\n" + names.map(infos.getOrElse(_, "$-1\r\n")).mkString)
                case "CLIENT" :: _                => Str("OK")
                case _                            => Bulk(at.port.value.toString)
              })
          }
      val wire = RedisClient.impl.piped(server)
      // the second node's connection, opened with the settings as they were, waits until let through, well after the setting's time
      val open: (RedisAddress, RedisClient.impl.Kept) => Resource[IO, RedisClient.impl.Connection[IO]] = (at, kept) =>
        Resource.eval((opening.complete(()) >> opened.get).whenA(at == second)) >>
          RedisClient.impl.connection[IO](wire, List(at), keptFirst = kept)
      val tracking = Protocol("CLIENT", List("TRACKING", "ON")).as(using RESPRead.raw)
      RedisClient.impl
        .connection[IO](wire, List(first))
        .flatMap(seed => ClusterRouter[IO](seed, open, ClusterMode.Detect(), first.host, RESPVersion.RESP2))
        .flatMap(RedisClient.impl.mkClientOf[IO, RESPVersion.RESP2](_, Stream.empty))
        .use { client =>
          for {
            _      <- client.send(get[String]("b"))
            toNode <- client.node(second).send(get[String]("foo")).start
            _      <- opening.get
            set    <- client.send(tracking, 50.millis).attempt
            _      <- IO.sleep(200.millis)
            _      <- opened.complete(())
            _      <- toNode.joinWithNever
            got    <- received.get
          } yield {
            assertEquals(set, Right(Right(Str("OK"))))
            assertEquals(got.getOrElse(second, Vector.empty), Vector("CLIENT TRACKING ON", "GET foo"))
          }
        }
    }
  }

  test("a MULTI typed as a plain command that's refused doesn't take what's typed after it to its node") {
    val refusing: List[String] => IO[String] = {
      case List("MULTI") => IO.pure("-ERR refused\r\n")
      case _             => IO.pure(bulk("first"))
    }
    val refusingToo: List[String] => IO[String] = {
      case List("MULTI") => IO.pure("-ERR refused\r\n")
      case _             => IO.pure(bulk("second"))
    }
    cluster((_, _, _) => refusing, (_, _, _) => refusingToo).use { case (port, _, _) =>
      RedisClient[IO]
        .to("127.0.0.1", port)
        .use { client =>
          client.send(Protocol("MULTI", EmptyTuple).as(using RESPRead.raw)) >> client.send(get[String]("foo"), get[String]("b"))
        }
        .map { case (foo, b) =>
          assertEquals(foo, Right(Some("second")))
          assertEquals(b, Right(Some("first")))
        }
    }
  }

  test("a WATCH that's refused leaves no watch for the transaction after it") {
    (transactional("first"), transactional("second")).tupled.flatMap { case (first, second) =>
      val refusingWatch: (Port, Port, Received) => List[String] => IO[String] = (a, b, got) => {
        case "WATCH" :: _ => IO.pure("-ERR refused\r\n")
        case other        => second(a, b, got)(other)
      }
      cluster(first, refusingWatch).use { case (port, _, _) =>
        RedisClient[IO].to("127.0.0.1", port).use { client =>
          client.send(watch("foo")).flatMap { watched =>
            client.send(multi(get[String]("b"))).map { ran =>
              assert(watched.isLeft, watched.toString)
              assertEquals(ran, Right(Some(Right(Some("first")))))
            }
          }
        }
      }
    }
  }

  test("a node's connection still opening as the client is released is closed with it") {
    val (first, second)  = (address(Port.unsafeFrom(17001)), address(Port.unsafeFrom(17002)))
    val slotsReply: RESP = Arr(
      Arr(Num(0), Num(8191), Arr(Bulk("127.0.0.1"), Num(17001), Bulk("a" * 40))),
      Arr(Num(8192), Num(16383), Arr(Bulk("127.0.0.1"), Num(17002), Bulk("b" * 40)))
    )
    (Deferred[IO, Unit], Deferred[IO, Unit], IO.ref(false)).flatMapN { (opening, opened, closed) =>
      val server: (RedisAddress, IO[Unit]) => _root_.fs2.Pipe[IO, RESP, RESP] = (at, onConnected) =>
        commands =>
          Stream.exec(onConnected) ++ commands.map(command =>
            words(command) match {
              case "CLUSTER" :: "SLOTS" :: Nil  => slotsReply
              case "COMMAND" :: "INFO" :: names => decoded(s"*${names.size}\r\n" + names.map(infos.getOrElse(_, "$-1\r\n")).mkString)
              case _                            => Bulk(at.port.value.toString)
            }
          )
      val wire = RedisClient.impl.piped(server)
      // the second node's connection opens only once let through, and says when it's closed
      val open: (RedisAddress, RedisClient.impl.Kept) => Resource[IO, RedisClient.impl.Connection[IO]] = (at, kept) =>
        if (at == second)
          Resource.eval(opening.complete(()) >> opened.get) >> Resource.onFinalize(closed.set(true)) >>
            RedisClient.impl.connection[IO](wire, List(at), keptFirst = kept)
        else RedisClient.impl.connection[IO](wire, List(at), keptFirst = kept)
      RedisClient.impl
        .connection[IO](wire, List(first))
        .flatMap(seed => ClusterRouter[IO](seed, open, ClusterMode.Detect(), first.host, RESPVersion.RESP2))
        .flatMap(RedisClient.impl.mkClientOf[IO, RESPVersion.RESP2](_, Stream.empty))
        .allocated
        .flatMap { case (client, release) =>
          for {
            _         <- client.send(get[String]("b"))
            toNode    <- client.node(second).send(get[String]("foo")).start
            _         <- opening.get
            releasing <- release.start
            _         <- IO.sleep(200.millis)
            _         <- opened.complete(())
            _         <- releasing.joinWithNever
            _         <- toNode.cancel
            wasClosed <- closed.get
          } yield assert(wasClosed, "the connection opened as the client was released wasn't closed")
        }
    }
  }

  test("a send cancelled as it finds out what the server is, or opens a node's connection, leaves the next send to do it") {
    val (first, second)  = (address(Port.unsafeFrom(17001)), address(Port.unsafeFrom(17002)))
    val slotsReply: RESP = Arr(
      Arr(Num(0), Num(8191), Arr(Bulk("127.0.0.1"), Num(17001), Bulk("a" * 40))),
      Arr(Num(8192), Num(16383), Arr(Bulk("127.0.0.1"), Num(17002), Bulk("b" * 40)))
    )
    val server: (RedisAddress, IO[Unit]) => _root_.fs2.Pipe[IO, RESP, RESP] = (at, onConnected) =>
      commands =>
        Stream.exec(onConnected) ++ commands.map(command =>
          words(command) match {
            case "CLUSTER" :: "SLOTS" :: Nil  => slotsReply
            case "COMMAND" :: "INFO" :: names => decoded(s"*${names.size}\r\n" + names.map(infos.getOrElse(_, "$-1\r\n")).mkString)
            case _                            => Bulk(at.port.value.toString)
          }
        )
    val wire   = RedisClient.impl.piped(server)
    val routed = RedisClient.impl
      .connection[IO](wire, List(first))
      .flatMap(seed =>
        ClusterRouter[IO](
          seed,
          (at, kept) => RedisClient.impl.connection[IO](wire, List(at), keptFirst = kept),
          ClusterMode.Detect(),
          first.host,
          RESPVersion.RESP2
        )
      )
      .flatMap(RedisClient.impl.mkClientOf[IO, RESPVersion.RESP2](_, Stream.empty))
    (0 until 200).toList.traverse_ { round =>
      routed.use { client =>
        val cancelled = (send: IO[Any]) => send.start.flatMap(sending => IO.cede.replicateA_(round % 20) >> sending.cancel)
        cancelled(client.send(get[String]("b"))) >> client.send(get[String]("b"), 2.seconds).attempt.flatMap { mode =>
          cancelled(client.node(second).send(get[String]("foo"))) >>
            client.node(second).send(get[String]("foo"), 2.seconds).attempt.map { node =>
              assertEquals(mode, Right(Right(Some("17001"))), s"round $round")
              assertEquals(node, Right(Right(Some("17002"))), s"round $round")
            }
        }
      }
    }
  }

  test("a user who can't run CLUSTER SLOTS sends every command to the server given, and the log says why") {
    val refused: (Port, Port) => IO[String] =
      (_, _) => IO.pure("-NOPERM User app has no permissions to run the 'cluster|slots' command\r\n")
    IO.ref(Vector.empty[(LogLevel, String)]).flatMap { logged =>
      implicit val logWriter: LogWriter[IO] = new LogWriter[IO] {
        override def write[A: Show](level: LogLevel, a: =>A): IO[Unit] = logged.update(_ :+ (level -> implicitly[Show[A]].show(a)))
      }
      cluster((_, _, _) => named("first"), (_, _, _) => named("second"), refused).use { case (port, _, _) =>
        RedisClient[IO].to("127.0.0.1", port).use(_.send(get[String]("foo"))).flatMap { got =>
          logged.get.map { lines =>
            assertEquals(got, Right(Some("first")))
            assert(lines.exists { case (level, line) => level == LogLevels.Warn && line.startsWith("CLUSTER SLOTS was refused") }, lines)
          }
        }
      }
    }
  }

  test("a client's primaries are the nodes serving the slots, in the order of their slots, and a client of one node sends only to it") {
    cluster((_, _, _) => named("first"), (_, _, _) => named("second")).use { case (port, gotA, gotB) =>
      RedisClient.resp2[IO].to("127.0.0.1", port).use { client =>
        for {
          primaries <- client.primaries
          second = client.node(primaries(1))
          sent <- second.send(get[String]("b"))
        } yield {
          assertEquals(primaries.size, 2)
          assertEquals(primaries.head, address(port))
          assertEquals(sent, Right(Some("second")))
          assert(compileErrors("val typed: RedisClient2[IO] = client.node(primaries(1))").isEmpty)
        }
      } >> (commands(gotA), commands(gotB)).tupled.map(sent => assertEquals(sent, (Vector.empty[String], Vector("GET b"))))
    }
  }

  test("a client of one node is released with the client it's of, and the primaries of a server on its own are the one connected to") {
    val standalone = FakeRedisServer { (_, requests) =>
      requests.map(words).map {
        case "CLUSTER" :: _ => "-ERR This instance has cluster support disabled\r\n"
        case _              => bulk("alone")
      }
    }
    standalone.use { port =>
      RedisClient[IO].to("127.0.0.1", port).allocated.flatMap { case (client, release) =>
        val node = client.node(address(port))
        for {
          primaries <- client.primaries
          before    <- node.send(get[String]("b"))
          _         <- release
          after     <- node.send(get[String]("b")).attempt
        } yield {
          assertEquals(primaries, List(address(port)))
          assertEquals(before, Right(Some("alone")))
          assertEquals(after, Left(ClientTerminated))
        }
      }
    }
  }

  test("a client of one node speaks what the client it's of speaks, as its type says, and one whose type doesn't say has them too") {
    assert(compileErrors("(c: RedisClient3[IO]) => (c.node(address(Port(6379))): RedisClient3[IO])").isEmpty)
    assert(compileErrors("(c: RedisClient2[IO]) => (c.node(address(Port(6379))): RedisClient2[IO])").isEmpty)
    assert(compileErrors("(c: RedisClient[IO]) => (c.node(address(Port(6379))): RedisClient[IO], c.primaries)").isEmpty)
    assert(compileErrors("(c: RedisClient2[IO]) => (c.node(address(Port(6379))): RedisClient3[IO])").nonEmpty)
  }

  test("CLIENT SETNAME names each of the client's connections, and a node's connection opened later is named first") {
    val answering: (Port, Port, Received) => List[String] => IO[String] = (_, _, _) => {
      case "CLIENT" :: _ => IO.pure("+OK\r\n")
      case _             => IO.pure(bulk("v"))
    }
    cluster(answering, answering).use { case (port, gotA, gotB) =>
      RedisClient[IO]
        .to("127.0.0.1", port)
        .use { c =>
          c.send(get[String]("b")) >> c.send(client.setname("app")).flatMap(named => c.send(get[String]("foo")).as(named))
        }
        .map(named => assertEquals(named, Right(OK))) >> (commands(gotA), commands(gotB)).tupled.map { case (a, b) =>
        // the first's connections are the one the client was opened with and its node's
        assertEquals(a, Vector("GET b", "CLIENT SETNAME app", "CLIENT SETNAME app"))
        assertEquals(b, Vector("CLIENT SETNAME app", "GET foo"))
      }
    }
  }

  test("a dedicated client sends a command that waits for as long as it takes to the primary of its key, and again where MOVED says") {
    val first: (Port, Port, Received) => List[String] => IO[String] = (_, b, _) => {
      case "BLPOP" :: _ => IO.pure(s"-MOVED 3300 127.0.0.1:${b.value}\r\n")
      case _            => IO.pure(bulk("first"))
    }
    val second: (Port, Port, Received) => List[String] => IO[String] = (_, _, _) => {
      case "BLPOP" :: key :: _ => IO.pure(s"*2\r\n${bulk(key)}${bulk("x")}")
      case _                   => IO.pure(bulk("second"))
    }
    cluster(first, second).use { case (port, gotA, gotB) =>
      RedisClient[IO]
        .dedicated("127.0.0.1", port)
        .use { dedicated =>
          (
            dedicated.send(blocking.forever.blpop[String](OneOrMoreKeys.unsafeFrom(List(Key("b"))))),
            dedicated.send(get[String]("foo"))
          ).tupled
        }
        .map { case (popped, got) =>
          assertEquals(popped, Right(Some(KV(Key("b"), "x"))))
          assertEquals(got, Right(Some("second")))
        } >> (commands(gotA), commands(gotB)).tupled.map(sent => assertEquals(sent, (Vector("BLPOP b 0"), Vector("BLPOP b 0", "GET foo"))))
    }
  }
  test("a command for a primary that can't be reached goes where the slots, read again, say its slot is served now") {
    IO.ref(false).flatMap { failed =>
      val slotsNow: (Port, Port) => IO[String] = (a, b) => failed.get.map(f => if (f) onlyFirst(a) else slots(a, b))
      failing((_, _, _) => named("first"), (_, _, _) => named("second"), slotsNow).use { case (port, _, gotA, gotB, stopSecond, _) =>
        RedisClient[IO]
          .to("127.0.0.1", port)
          .use { client =>
            // the client hasn't connected to the second when it stops, so its command can't have been sent
            (client.send(get[String]("b")), failed.set(true) >> stopSecond >> client.send(get[String]("foo"))).tupled
          }
          .map(replies => assertEquals(replies, (Right(Some("first")), Right(Some("first"))))) >>
          (commands(gotA), commands(gotB)).tupled.map(sent => assertEquals(sent, (Vector("GET b", "GET foo"), Vector.empty[String])))
      }
    }
  }

  test("a send whose primary can't be reached times out at its deadline while the slots are read again, and isn't sent on once they are") {
    (IO.ref(false), IO.deferred[Unit]).flatMapN { (failed, gate) =>
      // once the second fails, CLUSTER SLOTS is answered only once the gate opens
      val slotsNow: (Port, Port) => IO[String] =
        (a, b) => failed.get.flatMap(f => if (f) gate.get.as(onlyFirst(a)) else IO.pure(slots(a, b)))
      failing((_, _, _) => named("first"), (_, _, _) => named("second"), slotsNow).use { case (port, _, gotA, _, stopSecond, _) =>
        RedisClient[IO].to("127.0.0.1", port).use { client =>
          client.send(get[String]("b")) >> failed.set(true) >> stopSecond >> IO.monotonic.flatMap { start =>
            client.send(get[String]("foo"), 300.millis).attempt.flatMap { reply =>
              IO.monotonic.map { now =>
                assert(reply.left.exists(_.isInstanceOf[RequestTimedOut[?]]), reply)
                assert(now - start < 2.seconds, now - start)
              }
            }
          } >> gate.complete(()) >> eventually(slotsAsked(gotA).map(_ >= 2), "read the slots again") >> IO.sleep(500.millis)
        } >> commands(gotA).map(sent => assertEquals(sent, Vector("GET b")))
      }
    }
  }

  test("a send redirected by ASK isn't held up by another send's redirect waiting for the slots to be read again") {
    (IO.ref(false), IO.deferred[Unit], IO.ref(false)).flatMapN { (failed, gate, asked) =>
      // once the second fails, CLUSTER SLOTS is answered only once the gate opens
      val slotsNow: (Port, Port) => IO[String] =
        (a, b) => failed.get.flatMap(f => if (f) gate.get.as(onlyFirst(a)) else IO.pure(slots(a, b)))
      // the first sends GET b on to itself with ASK, as when b's slot is moving, and answers it after ASKING
      val asking: (Port, Port, Received) => List[String] => IO[String] = (a, _, _) => {
        case List("ASKING")   => asked.set(true).as("+OK\r\n")
        case List("GET", "b") => asked.getAndSet(false).map(after => if (after) bulk("first") else s"-ASK 3300 127.0.0.1:${a.value}\r\n")
        case _                => IO.pure(bulk("first"))
      }
      failing(asking, (_, _, _) => named("second"), slotsNow).use { case (port, _, gotA, _, stopSecond, _) =>
        RedisClient[IO].to("127.0.0.1", port).use { client =>
          client.send(get[String]("c")) >> failed.set(true) >> stopSecond >>
            client.send(get[String]("foo"), 5.seconds).start.flatMap { waiting =>
              IO.sleep(300.millis) >> client.send(get[String]("b"), 2.seconds).attempt.timed.flatMap { case (took, reply) =>
                commands(gotA).flatMap { sent =>
                  gate.complete(()) >> waiting.join.void >> IO {
                    assertEquals(reply, Right(Right(Some("first"))), s"the first got $sent")
                    assert(took < 1.second, took)
                  }
                }
              }
            }
        }
      }
    }
  }

  test("a command sent to a primary that then fails isn't sent again, as it may have run, and the slots are read again") {
    IO.ref(false).flatMap { failed =>
      val slotsNow: (Port, Port) => IO[String] = (a, b) => failed.get.map(f => if (f) onlyFirst(a) else slots(a, b))
      failing((_, _, _) => named("first"), (_, _, _) => _ => IO.never, slotsNow).use { case (port, _, gotA, gotB, stopSecond, _) =>
        RedisClient[IO].to("127.0.0.1", port).use { client =>
          val stopped = eventually(commands(gotB).map(_.contains("GET foo")), "got GET foo") >> failed.set(true) >> stopSecond
          (client.send(get[String]("foo")), stopped).parTupled.flatMap { case (reply, _) =>
            IO(assert(reply.left.exists(_.isInstanceOf[ServerTerminatedConnection]), reply.toString)) >>
              eventually(slotsAsked(gotA).map(_ == 2), "read the slots again") >>
              commands(gotA).map(sent => assertEquals(sent, Vector.empty[String]))
          }
        }
      }
    }
  }

  test("when the node a client was opened with fails, the slots are read from another node the client knows") {
    IO.ref(false).flatMap { failed =>
      val slotsNow: (Port, Port) => IO[String] = (a, b) => failed.get.map(f => if (f) onlyFirst(a) else slots(a, b))
      failing((_, _, _) => named("first"), (_, _, _) => named("second"), slotsNow).use { case (_, second, gotA, _, stopSecond, _) =>
        RedisClient[IO]
          .to("127.0.0.1", second)
          .use { client =>
            (client.send(get[String]("b")), failed.set(true) >> stopSecond >> client.send(get[String]("foo"))).tupled
          }
          .map(replies => assertEquals(replies, (Right(Some("first")), Right(Some("first"))))) >>
          slotsAsked(gotA).map(asked => assertEquals(asked, 1))
      }
    }
  }

  test("the connection to a node that left the cluster closes once the slots, read again, no longer have it") {
    IO.ref(false).flatMap { left =>
      val slotsNow: (Port, Port) => IO[String]                         = (a, b) => left.get.map(l => if (l) onlyFirst(a) else slots(a, b))
      val second: (Port, Port, Received) => List[String] => IO[String] = (a, _, _) => {
        case List("GET", "foo") => left.set(true).as(s"-MOVED 12182 127.0.0.1:${a.value}\r\n")
        case _                  => IO.pure(bulk("second"))
      }
      failing((_, _, _) => named("first"), second, slotsNow).use { case (port, _, _, _, _, openOnSecond) =>
        RedisClient[IO].to("127.0.0.1", port).use { client =>
          client.send(get[String]("foo")).map(reply => assertEquals(reply, Right(Some("first")))) >>
            eventually(openOnSecond.map(_ == 0), "closed the connection to the node that left")
        }
      }
    }
  }

  test("the connection to a node that left the cluster, once closed, is no longer kept to close with the client") {
    IO.ref(false).flatMap { left =>
      val slotsNow: (Port, Port) => IO[String]                         = (a, b) => left.get.map(l => if (l) onlyFirst(a) else slots(a, b))
      val second: (Port, Port, Received) => List[String] => IO[String] = (a, _, _) => {
        case List("GET", "foo") => left.set(true).as(s"-MOVED 12182 127.0.0.1:${a.value}\r\n")
        case _                  => IO.pure(bulk("second"))
      }
      failing((_, _, _) => named("first"), second, slotsNow).use { case (port, _, _, _, _, openOnSecond) =>
        RedisClient[IO].to("127.0.0.1", port).use { client =>
          val toClose = client match {
            case routed: RedisClient.impl.Routed[IO @unchecked] => routed.nodes.toClose
            case other                                          => IO.raiseError(new IllegalStateException(s"not routed: $other"))
          }
          client.send(get[String]("bar")).map(reply => assertEquals(reply, Right(Some("first")))) >>
            toClose.flatMap { before =>
              client.send(get[String]("foo")).map(reply => assertEquals(reply, Right(Some("first")))) >>
                eventually(openOnSecond.map(_ == 0), "closed the connection to the node that left") >>
                eventually(toClose.map(_ == before), "no longer kept the connection to the node that left")
            }
        }
      }
    }
  }

  test(
    "the connection to a node that left the cluster closes once what was sent to it is answered, a send that timed out before it went too"
  ) {
    IO.ref(false).flatMap { left =>
      val slotsNow: (Port, Port) => IO[String]                        = (a, b) => left.get.map(l => if (l) onlyFirst(a) else slots(a, b))
      val first: (Port, Port, Received) => List[String] => IO[String] = (_, _, _) => {
        case "CLIENT" :: _ => IO.pure("+OK\r\n")
        case _             => IO.pure(bulk("first"))
      }
      // the second sets a new connection's name only after a while, so a send to it times out before the connection takes it
      val second: (Port, Port, Received) => List[String] => IO[String] = (_, _, _) => {
        case "CLIENT" :: "SETNAME" :: _ => IO.sleep(2.seconds).as("+OK\r\n")
        case _                          => IO.pure(bulk("second"))
      }
      val named = Protocol("CLIENT", List("SETNAME", "app")).as(using RESPRead.raw)
      failing(first, second, slotsNow).use { case (port, _, _, _, _, openOnSecond) =>
        RedisClient[IO].to("127.0.0.1", port, cluster = ClusterMode.Detect(refreshSlotsEvery = Some(200.millis))).use { client =>
          client.send(named) >> client.send(get[String]("foo"), 300.millis).attempt.flatMap { late =>
            IO(assert(late.left.exists(_.isInstanceOf[RequestTimedOut[?]]), late)) >> left.set(true) >>
              eventually(openOnSecond.map(_ == 0), "closed the connection to the node that left")
          }
        }
      }
    }
  }

  test("a command for a slot no primary serves goes to any, and the slots are read again, which say where the slot's served now") {
    IO.ref(0).flatMap { asked =>
      val slotsNow: (Port, Port) => IO[String] = (a, b) => asked.getAndUpdate(_ + 1).map(n => if (n == 0) firstsOnly(a) else slots(a, b))
      cluster((_, _, _) => named("first"), (_, _, _) => named("second"), slotsNow).use { case (port, _, _) =>
        RedisClient[IO].to("127.0.0.1", port).use { client =>
          client.send(get[String]("foo")).map(reply => assertEquals(reply, Right(Some("first")))) >>
            eventually(client.send(get[String]("foo")).map(_ == Right(Some("second"))), "sent foo where it's served")
        }
      }
    }
  }

  test("a dedicated client's command that waits for as long as it takes goes where its slot is served, once its primary can't be reached") {
    IO.ref(false).flatMap { failed =>
      val slotsNow: (Port, Port) => IO[String]                        = (a, b) => failed.get.map(f => if (f) onlyFirst(a) else slots(a, b))
      val first: (Port, Port, Received) => List[String] => IO[String] = (_, _, _) => {
        case "BLPOP" :: key :: _ => IO.pure(s"*2\r\n${bulk(key)}${bulk("x")}")
        case _                   => IO.pure(bulk("first"))
      }
      failing(first, (_, _, _) => named("second"), slotsNow).use { case (port, _, gotA, _, stopSecond, _) =>
        RedisClient[IO]
          .dedicated("127.0.0.1", port)
          .use { dedicated =>
            dedicated.send(get[String]("b")) >> failed.set(true) >> stopSecond >>
              dedicated.send(blocking.forever.blpop[String](OneOrMoreKeys.unsafeFrom(List(Key("foo")))))
          }
          .map(popped => assertEquals(popped, Right(Some(KV(Key("foo"), "x"))))) >>
          commands(gotA).map(sent => assertEquals(sent, Vector("GET b", "BLPOP foo 0")))
      }
    }
  }
  test("the connection to a node that left the cluster closes only once what was sent to it is answered") {
    IO.ref(false).flatMap { left =>
      val slotsNow: (Port, Port) => IO[String]                         = (a, b) => left.get.map(l => if (l) onlyFirst(a) else slots(a, b))
      val second: (Port, Port, Received) => List[String] => IO[String] = (a, _, _) => {
        case List("GET", "foo") => left.set(true).as(s"-MOVED 12182 127.0.0.1:${a.value}\r\n")
        case _                  => IO.sleep(1500.millis).as(bulk("second"))
      }
      failing((_, _, _) => named("first"), second, slotsNow).use { case (port, _, _, _, _, openOnSecond) =>
        RedisClient[IO].to("127.0.0.1", port).use { client =>
          client
            .send(get[String]("foo"), get[String]("{foo}x"))
            .map(replies => assertEquals(replies, (Right(Some("first")), Right(Some("second"))))) >>
            eventually(openOnSecond.map(_ == 0), "closed the connection to the node that left")
        }
      }
    }
  }

  test("the slots are read again at most once a second, however often a command asks for them") {
    cluster((_, _, _) => named("first"), (_, _, _) => named("second"), (a, _) => IO.pure(firstsOnly(a))).use { case (port, gotA, _) =>
      RedisClient[IO].to("127.0.0.1", port).use { client =>
        val sending = client.send(get[String]("foo")) >> IO.sleep(20.millis)
        (sending.foreverM.timeoutTo(1500.millis, IO.unit) >> slotsAsked(gotA)).map { asked =>
          // once to find out the cluster, then at once and a second later
          assert(asked >= 2 && asked <= 3, s"asked $asked times")
        }
      }
    }
  }

  test("the slots are read again every refreshSlotsEvery, so a command goes where its slot is served now with no redirection") {
    IO.ref(false).flatMap { moved =>
      val slotsNow: (Port, Port) => IO[String] = (a, b) => moved.get.map(m => if (m) onlyFirst(a) else slots(a, b))
      cluster((_, _, _) => named("first"), (_, _, _) => named("second"), slotsNow).use { case (port, _, gotB) =>
        RedisClient[IO].to("127.0.0.1", port, cluster = ClusterMode.Detect(refreshSlotsEvery = Some(200.millis))).use { client =>
          client.send(get[String]("foo")).map(reply => assertEquals(reply, Right(Some("second")))) >> moved.set(true) >>
            eventually(client.send(get[String]("foo")).map(_ == Right(Some("first"))), "sent foo where it's served now") >>
            commands(gotB).map(sent => assert(sent.forall(_ == "GET foo"), sent))
        }
      }
    }
  }

  test("with no refreshSlotsEvery, the slots are read again only when a command needs them to be") {
    cluster((_, _, _) => named("first"), (_, _, _) => named("second")).use { case (port, gotA, _) =>
      RedisClient[IO].to("127.0.0.1", port, cluster = ClusterMode.Detect(refreshSlotsEvery = None)).use { client =>
        (client.send(get[String]("foo")) >> IO.sleep(1500.millis) >> slotsAsked(gotA)).map(asked => assertEquals(asked, 1))
      }
    }
  }

  // as cluster, with the second primary's slots listed with replicas at the ports given, which answer each command with "replica" and
  // the port they're on
  private def replicated(
      replicas: Resource[IO, List[(Port, Received)]]
  ): Resource[IO, (Port, Received, Received, List[(Port, Received)])] = {
    def slotsOf(a: Port, b: Port, at: List[Port]): String =
      s"*2\r\n*3\r\n:0\r\n:8191\r\n${node("127.0.0.1", a, 'a')}*${3 + at.size}\r\n:8192\r\n:16383\r\n${node("127.0.0.1", b, 'b')}" +
        at.zipWithIndex.map { case (port, i) => node("127.0.0.1", port, ('c' + i).toChar) }.mkString
    val settled: String => List[String] => IO[String] = name => {
      case List("READONLY") | "WATCH" :: _ | List("UNWATCH") => IO.pure("+OK\r\n")
      case _                                                 => IO.pure(bulk(name))
    }
    replicas.flatMap { known =>
      val at = known.map(_._1)
      cluster((_, _, _) => settled("first"), (_, _, _) => settled("second"), (a, b) => IO.pure(slotsOf(a, b, at)))
        .map { case (port, gotA, gotB) => (port, gotA, gotB, known) }
    }
  }

  // a replica that answers as replicated says, at a port of its own
  private val replica: Resource[IO, (Port, Received)] =
    (toldLater, Resource.eval(IO.ref(Vector.empty[List[String]]))).tupled.evalMap { case ((port, answer), got) =>
      answer(primary(IO.pure("*0\r\n"), got) {
        case List("READONLY") => IO.pure("+OK\r\n")
        case _                => IO.pure(bulk(s"replica ${port.value}"))
      }).as(port -> got)
    }

  private def readingFromReplicas(port: Port): Resource[IO, RedisClient[IO]] =
    RedisClient[IO].to("127.0.0.1", port, cluster = ClusterMode.Detect(readFrom = ReadFrom.Replica))

  test("with ReadFrom.Replica, a command that only reads goes to a replica of its slot's primary, each in turn, after READONLY") {
    (replica, replica).tupled.flatMap { case (one, two) => replicated(Resource.pure(List(one, two))).tupleRight(one -> two) }.use {
      case ((port, gotA, gotB, _), ((p1, got1), (p2, got2))) =>
        readingFromReplicas(port).use { client =>
          val reads = client.send(get[String]("foo"), get[String]("foo"), get[String]("foo"), get[String]("foo"))
          (reads, client.send(raw("SET", "foo", "x"), get[String]("b"))).tupled.flatMap { case (read, (written, other)) =>
            def answered(port: Port): Maybe[Option[String]] = Right(Some(s"replica ${port.value}"))
            val (r1, r2)                                    = (answered(p1), answered(p2))
            assertEquals(Set(read._1, read._2), Set(r1, r2))
            assertEquals((read._3, read._4), (read._1, read._2))
            assertEquals(written, Right(Bulk("second")))
            assertEquals(other, Right(Some("first")))
            (commands(got1), commands(got2), commands(gotA), commands(gotB)).mapN { (sent1, sent2, sentA, sentB) =>
              assertEquals(sent1, Vector("READONLY", "GET foo", "GET foo"))
              assertEquals(sent2, Vector("READONLY", "GET foo", "GET foo"))
              assertEquals(sentA.filterNot(_ == "READONLY"), Vector("GET b"))
              assertEquals(sentB.filterNot(_ == "READONLY"), Vector("SET foo x"))
            }
          }
        }
    }
  }

  test("with ReadFrom.Replica, keys read while watched are read from the primary, which the transaction runs on") {
    replicated(replica.map(List(_))).use { case (port, _, gotB, replicas) =>
      readingFromReplicas(port).use { client =>
        for {
          watching <- client.send(watch("foo")) >> client.send(get[String]("foo"))
          _        <- client.send(unwatch)
          after    <- client.send(get[String]("foo"))
          sentB    <- commands(gotB)
        } yield {
          assertEquals(watching, Right(Some("second")))
          assertEquals(after, Right(Some(s"replica ${replicas.head._1.value}")))
          assertEquals(sentB.filterNot(_ == "READONLY"), Vector("WATCH foo", "GET foo", "UNWATCH"))
        }
      }
    }
  }

  test("with ReadFrom.Replica, a command that only reads goes to the primary when the replica can't be reached") {
    val unreachable = unusedPort.evalMap(port => IO.ref(Vector.empty[List[String]]).map(got => List(port -> got)))
    replicated(unreachable).use { case (port, _, _, _) =>
      readingFromReplicas(port).use(_.send(get[String]("foo")).map(reply => assertEquals(reply, Right(Some("second")))))
    }
  }

  test("a dedicated client's command that waits for as long as it takes goes where ASK says after ASKING, and again after TRYAGAIN") {
    IO.ref(0).flatMap { tries =>
      val first: (Port, Port, Received) => List[String] => IO[String] = (_, b, _) => {
        case "BLPOP" :: _ => IO.pure(s"-ASK 3300 127.0.0.1:${b.value}\r\n")
        case _            => IO.pure(bulk("first"))
      }
      val second: (Port, Port, Received) => List[String] => IO[String] = (_, _, _) => {
        case List("ASKING")      => IO.pure("+OK\r\n")
        case "BLPOP" :: key :: _ =>
          tries
            .getAndUpdate(_ + 1)
            .map(n => if (n == 0) "-TRYAGAIN Multiple keys request during rehashing of slot\r\n" else s"*2\r\n${bulk(key)}${bulk("x")}")
        case _ => IO.pure(bulk("second"))
      }
      cluster(first, second).use { case (port, gotA, gotB) =>
        RedisClient[IO]
          .dedicated("127.0.0.1", port)
          .use(_.send(blocking.forever.blpop[String](OneOrMoreKeys.unsafeFrom(List(Key("b"))))))
          .map(popped => assertEquals(popped, Right(Some(KV(Key("b"), "x"))))) >>
          (commands(gotA), commands(gotB)).tupled.map { sent =>
            assertEquals(sent, (Vector("BLPOP b 0"), Vector("ASKING", "BLPOP b 0", "BLPOP b 0")))
          }
      }
    }
  }

  test("a dedicated client's command that waits for as long as it takes fails with a node's error, and isn't sent for keys in two slots") {
    val first: (Port, Port, Received) => List[String] => IO[String] = (_, _, _) => {
      case "BLPOP" :: _ => IO.pure("-ERR not now\r\n")
      case _            => IO.pure(bulk("first"))
    }
    cluster(first, (_, _, _) => named("second")).use { case (port, gotA, gotB) =>
      RedisClient[IO]
        .dedicated("127.0.0.1", port)
        .use { dedicated =>
          (
            dedicated.send(blocking.forever.blpop[String](OneOrMoreKeys.unsafeFrom(List(Key("b"))))),
            dedicated.send(blocking.forever.blpop[String](OneOrMoreKeys.unsafeFrom(List(Key("b"), Key("foo")))))
          ).tupled
        }
        .map { case (failed, refused) =>
          assertEquals(failed, Left(Err("ERR not now")))
          assertEquals(refused, Left(CrossSlotRefused("BLPOP", List(3300, 12182))))
        } >> (commands(gotA), commands(gotB)).tupled.map(sent => assertEquals(sent, (Vector("BLPOP b 0"), Vector.empty[String])))
    }
  }

  private val commandInfoRefused = "-NOPERM this user has no permissions to run the 'command|info' command\r\n"

  test("when COMMAND INFO is refused or can't be read, a command fails without being sent, and the next send asks again") {
    def run(failing: String) =
      IO.ref(true).flatMap { fails =>
        val described = fails.get.map(failed => if (failed) failing else s"*1\r\n${infos("GET")}")
        cluster((_, _, _) => named("first"), (_, _, _) => named("second"), described = Some(described)).use { case (port, gotA, gotB) =>
          RedisClient[IO]
            .to("127.0.0.1", port)
            .use(client => client.send(get[String]("foo")).flatTap(_ => fails.set(false)).product(client.send(get[String]("foo"))))
            .map { case (refused, answered) =>
              assert(refused.left.exists(_.isInstanceOf[CommandInfoUnavailable]), s"$refused")
              assertEquals(answered, Right(Some("second")))
            } >> (gotA.get, gotB.get).tupled.map { case (a, b) =>
            assertEquals((a ++ b).count(_.take(2) == List("COMMAND", "INFO")), 2)
            assertEquals((a ++ b).count(_ == List("GET", "foo")), 1)
          }
        }
      }
    run(commandInfoRefused) >> run("+OK\r\n")
  }

  test("when COMMAND INFO is refused, a WATCH, a transaction and a command meant for every node fail without being sent") {
    cluster((_, _, _) => named("first"), (_, _, _) => named("second"), described = Some(IO.pure(commandInfoRefused))).use {
      case (port, gotA, gotB) =>
        RedisClient[IO]
          .to("127.0.0.1", port)
          .use(client => (client.send(watch("foo")), client.send(multi(set("b", "x"))), client.send(dbsize)).tupled)
          .map { case (watched, transaction, flushed) =>
            val reason = "NOPERM this user has no permissions to run the 'command|info' command"
            assertEquals(watched, Left(CommandInfoUnavailable("WATCH", reason)))
            assertEquals(transaction, Left(CommandInfoUnavailable("SET", reason)))
            assertEquals(flushed, Left(CommandInfoUnavailable("DBSIZE", reason)))
          } >> (commands(gotA), commands(gotB)).tupled.map(sent => assertEquals(sent, (Vector.empty[String], Vector.empty[String])))
    }
  }

  test("a command meant for every node isn't sent, and what sets a connection goes to each, but tracking that sends its notices elsewhere") {
    cluster((_, _, _) => named("first"), (_, _, _) => named("second")).use { case (port, gotA, gotB) =>
      RedisClient[IO]
        .to("127.0.0.1", port)
        .use { client =>
          client.send(get[String]("b"), get[String]("foo")) >>
            client.send(dbsize).map(refused => assertEquals(refused, Left(EveryNodeCommandRefused("DBSIZE")))) >>
            client.send(raw("READONLY")) >> client.send(raw("READWRITE")) >> client.send(raw("CLIENT", "TRACKING", "OFF")) >>
            client.send(raw("CLIENT", "TRACKING", "ON", "REDIRECT", "7"))
        } >> (commands(gotA), commands(gotB)).tupled.map { case (a, b) =>
        List("READONLY", "READWRITE", "CLIENT TRACKING OFF").foreach { set =>
          assert(a.contains(set) && b.contains(set), s"$set: $a $b")
        }
        assertEquals((a ++ b).count(_ == "CLIENT TRACKING ON REDIRECT 7"), 1)
        assert(!(a ++ b).exists(_.startsWith("DBSIZE")), s"$a $b")
      }
    }
  }

  private def decoded(text: String): RESP = {
    val bytes = text.getBytes(java.nio.charset.StandardCharsets.UTF_8)
    val read  = Vector.newBuilder[RESP]
    new protocol.RESPReader().read(bytes, 0, bytes.length)(read += _)
    read.result().head
  }

  // two fake nodes on an in-memory wire, the second holding GET foo until let through, so that what's sent to it after waits unsent. Each
  // keeps what it gets, answers CLUSTER SLOTS, COMMAND INFO, WATCH, UNWATCH, MULTI and EXEC, and anything else with its port
  private def holdingFoo[A](
      body: (RedisClient[IO], Ref[IO, Map[RedisAddress, Vector[String]]], Deferred[IO, Unit], Deferred[IO, Unit]) => IO[A]
  ): IO[A] = {
    val first            = address(Port.unsafeFrom(17001))
    val slotsReply: RESP = Arr(
      Arr(Num(0), Num(8191), Arr(Bulk("127.0.0.1"), Num(17001), Bulk("a" * 40))),
      Arr(Num(8192), Num(16383), Arr(Bulk("127.0.0.1"), Num(17002), Bulk("b" * 40)))
    )
    (IO.ref(Map.empty[RedisAddress, Vector[String]]), Deferred[IO, Unit], Deferred[IO, Unit]).flatMapN { (received, held, continue) =>
      val server: (RedisAddress, IO[Unit]) => _root_.fs2.Pipe[IO, RESP, RESP] = (at, onConnected) =>
        commands =>
          Stream.exec(onConnected) ++ commands.evalMap { command =>
            val ws = words(command)
            received.update(all => all.updated(at, all.getOrElse(at, Vector.empty) :+ ws.mkString(" "))) >> (ws match {
              case "CLUSTER" :: "SLOTS" :: Nil  => IO.pure(slotsReply)
              case "COMMAND" :: "INFO" :: names =>
                IO.pure(decoded(s"*${names.size}\r\n" + names.map(infos.getOrElse(_, "$-1\r\n")).mkString))
              case "GET" :: "foo" :: Nil                            => held.complete(()) >> continue.get.as(Bulk("foo"))
              case ("WATCH" | "UNWATCH" | "MULTI" | "DISCARD") :: _ => IO.pure(Str("OK"))
              case "EXEC" :: Nil                                    => IO.pure(Arr(Nil))
              case _                                                => IO.pure(Bulk(at.port.value.toString))
            })
          }
      val wire = RedisClient.impl.piped(server)
      RedisClient.impl
        .connection[IO](wire, List(first))
        .flatMap(seed =>
          ClusterRouter[IO](
            seed,
            (at, kept) => RedisClient.impl.connection[IO](wire, List(at), keptFirst = kept),
            ClusterMode.Detect(),
            first.host,
            RESPVersion.RESP2
          )
        )
        .flatMap(RedisClient.impl.mkClientOf[IO, RESPVersion.RESP2](_, Stream.empty))
        .use(body(_, received, held, continue))
    }
  }

  // what ends a watch, sent with foo's node held: it waits unsent and times out or is cancelled, and the watch stays for the transaction
  // after it, which fails for keys in another slot, and goes nowhere
  private def endedUnsent(end: (RedisClient[IO], FiniteDuration) => IO[Unit]) =
    holdingFoo { (client, received, held, continue) =>
      for {
        watched <- client.send(watch("foo"))
        holding <- client.send(get[String]("foo")).start
        _       <- held.get
        _       <- end(client, 200.millis)
        ran     <- client.send(multi(get[String]("b")))
        got     <- received.get
        _       <- continue.complete(())
        _       <- holding.joinWithNever
      } yield {
        assertEquals(watched, Right(OK))
        assertEquals(ran, Left(CrossSlotRefused("MULTI", List(12182, 3300))))
        assert(!got.values.flatten.exists(sent => sent == "UNWATCH" || sent == "MULTI"), got)
      }
    }

  test("an UNWATCH that times out before it's sent leaves the watch for the transaction after it") {
    endedUnsent((client, timeout) => client.send(unwatch, timeout).attempt.map(ended => assert(ended.isLeft, ended.toString)))
  }

  test("an UNWATCH cancelled before it's sent leaves the watch for the transaction after it") {
    endedUnsent((client, wait) => client.send(unwatch).start.flatMap(ending => IO.sleep(wait) >> ending.cancel))
  }

  test("a watched transaction that times out before it's sent leaves the watch for the transaction after it") {
    endedUnsent((client, timeout) => client.send(multi(get[String]("foo")), timeout).attempt.map(ran => assert(ran.isLeft, ran.toString)))
  }

  test("an EXEC typed as a plain command that times out before it's sent leaves what's typed after it going to MULTI's node") {
    holdingFoo { (client, received, held, continue) =>
      for {
        _       <- client.send(watch("foo"))
        _       <- client.send(raw("MULTI"))
        holding <- client.send(get[String]("foo")).start
        _       <- held.get
        ended   <- client.send(raw("EXEC"), 200.millis).attempt
        after   <- client.send(raw("GET", "b")).start
        _       <- IO.sleep(200.millis)
        _       <- continue.complete(())
        _       <- holding.joinWithNever
        _       <- after.joinWithNever
        got     <- received.get
      } yield {
        assert(ended.isLeft, ended.toString)
        val (a, b) =
          (got.getOrElse(address(Port.unsafeFrom(17001)), Vector.empty), got.getOrElse(address(Port.unsafeFrom(17002)), Vector.empty))
        assert(b.contains("GET b") && !a.contains("GET b"), got)
      }
    }
  }
}
