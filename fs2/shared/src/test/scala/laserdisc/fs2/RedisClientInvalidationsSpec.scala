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

import cats.effect.IO
import cats.syntax.all.*
import commandsOf.redis_6_2.*
import laserdisc.fs2.literals.*
import laserdisc.fs2.FakeRedisServer.*
import laserdisc.protocol.Feed.Invalidation
import munit.CatsEffectSuite

import scala.concurrent.duration.*

final class RedisClientInvalidationsSpec extends CatsEffectSuite {

  override val munitIOTimeout: Duration = 60.seconds

  private def words(command: RESP): List[String] =
    command match {
      case Arr(elements) => elements.collect { case Bulk(word) => word }
      case other         => sys.error(s"unexpected command $other")
    }

  private val helloReply = "%1\r\n+proto\r\n:3\r\n"

  private def notice(keys: String*): String =
    ">2\r\n$10\r\ninvalidate\r\n" + (if (keys.isEmpty) "_\r\n" else s"*${keys.size}\r\n" + keys.map(bulk).mkString)

  // a RESP3 server: GET pushes what `pushes` says for the key it's given, before replying
  private def tracking(pushes: String => String) = FakeRedisServer { (_, requests) =>
    requests.map(words).map {
      case "HELLO" :: _     => helloReply
      case "CLIENT" :: _    => "+OK\r\n"
      case List("GET", key) => pushes(key) + bulk("v")
      case other            => sys.error(s"unexpected command $other")
    }
  }

  test("a client speaking RESP3 gives the tracking notices that come on its own connection, keys and everything") {
    tracking(key => if (key == "all") notice() else notice(key)).use { port =>
      RedisClient
        .resp3[IO]
        .to("127.0.0.1", port, cluster = ClusterMode.Standalone)
        .use { redis =>
          redis.invalidations.take(2).compile.toList.start.flatMap { reading =>
            IO.sleep(200.millis) >>
              redis.send(client.tracking(servertypes.trackingOptions.here)).flatMap(IO.fromEither) >>
              redis.send(get[String]("a")) >> redis.send(get[String]("all")) >>
              reading.joinWithNever
          }
        }
        .assertEquals(List(Right(Invalidation.Keys(List(Key("a")))), Right(Invalidation.Everything)))
    }
  }

  test("a stream that falls behind gets Everything instead of the notices it couldn't keep") {
    tracking(_ => List.fill(1100)(notice("k")).mkString).use { port =>
      RedisClient
        .resp3[IO]
        .to("127.0.0.1", port, cluster = ClusterMode.Standalone)
        .use { redis =>
          // the stream takes the first notice and waits on the gate, while the others come
          IO.deferred[Unit].flatMap { gate =>
            redis.invalidations.evalTap(_ => gate.get).take(1026).compile.toList.start.flatMap { reading =>
              IO.sleep(200.millis) >> redis.send(get[String]("k")) >> IO.sleep(300.millis) >> gate.complete(()) >> reading.joinWithNever
            }
          }
        }
        .map(notices => assert(notices.contains(Right(Invalidation.Everything)), notices.takeRight(3)))
    }
  }

  test("a stream gets Everything when the client has connected again, as notices are lost while it does") {
    val closesFirst = FakeRedisServer { (n, requests) =>
      requests
        .map(words)
        .map {
          case "HELLO" :: _ => helloReply
          case _            => bulk("v")
        }
        .take(if (n == 1) 2L else Long.MaxValue)
    }
    closesFirst.use { port =>
      RedisClient
        .resp3[IO]
        .to("127.0.0.1", port, cluster = ClusterMode.Standalone)
        .use { redis =>
          redis.invalidations.take(1).compile.toList.start.flatMap { reading =>
            IO.sleep(200.millis) >> redis.send(get[String]("a")) >> IO.sleep(300.millis) >>
              untilReplied(redis.send(get[String]("b"), 2.seconds)) >> reading.joinWithNever
          }
        }
        .assertEquals(List(Right(Invalidation.Everything)))
    }
  }

  test("when tracking is refused on a new connection, each stream gets Everything and fails, until tracking is turned on again") {
    val refusal = "NOPERM this user has no permissions to run the 'client|tracking' command"
    IO.ref(0).flatMap { trackings =>
      // the first connection agrees to tracking and closes after a GET; the next refuses to turn it on again, then agrees
      val server = FakeRedisServer { (n, requests) =>
        requests
          .map(words)
          .evalMap {
            case "HELLO" :: _                         => IO.pure(helloReply)
            case "CLIENT" :: "TRACKING" :: _ if n > 1 =>
              trackings.getAndUpdate(_ + 1).map(refused => if (refused == 0) s"-$refusal\r\n" else "+OK\r\n")
            case "CLIENT" :: _    => IO.pure("+OK\r\n")
            case List("GET", key) => IO.pure(notice(key) + bulk("v"))
            case other            => IO.raiseError(new RuntimeException(s"unexpected command $other"))
          }
          .take(if (n == 1) 3L else Long.MaxValue)
      }
      server.use { port =>
        val lost = TrackingRefused(RedisAddress("127.0.0.1", port), refusal)
        RedisClient
          .resp3[IO]
          .to("127.0.0.1", port, cluster = ClusterMode.Standalone)
          .use { redis =>
            redis.invalidations.attempt.compile.toList.start.flatMap { reading =>
              for {
                _       <- IO.sleep(200.millis)
                _       <- redis.send(client.tracking(servertypes.trackingOptions.here)).flatMap(IO.fromEither)
                _       <- redis.send(get[String]("a"))
                _       <- untilReplied(redis.send(get[String]("b"), 2.seconds))
                ended   <- reading.joinWithNever.timeout(5.seconds)
                after   <- redis.invalidations.attempt.compile.toList
                again   <- redis.send(client.tracking(servertypes.trackingOptions.here))
                tracked <- redis.invalidations.take(1).compile.toList.start.flatMap { next =>
                  IO.sleep(200.millis) >> redis.send(get[String]("c")) >> next.joinWithNever.timeout(5.seconds)
                }
              } yield {
                assertEquals(ended.last, Left(lost))
                assert(ended.init.contains(Right(Right(Invalidation.Everything))), ended.toString)
                assertEquals(after, List(Right(Right(Invalidation.Everything)), Left(lost)))
                assertEquals(again, Right(OK))
                assertEquals(tracked, List(Right(Invalidation.Keys(List(Key("c"))))))
              }
            }
          }
      }
    }
  }

  test("releasing a client ends its streams with ClientTerminated, and another client from the same builder gets its own notices") {
    tracking(key => notice(key)).use { port =>
      val opened = RedisClient.resp3[IO].to("127.0.0.1", port, cluster = ClusterMode.Standalone)
      opened
        .use { redis =>
          val reading = redis.invalidations.attempt.compile.toList.start
          (reading, reading, redis.trackingStops.attempt.compile.toList.start).tupled.flatMap { case (one, other, stops) =>
            IO.sleep(200.millis) >>
              redis.send(client.tracking(servertypes.trackingOptions.here)).flatMap(IO.fromEither) >>
              redis.send(get[String]("a")) >>
              IO.pure((one, other, stops, redis))
          }
        }
        .flatMap { case (one, other, stops, released) =>
          for {
            first  <- one.joinWithNever.timeout(5.seconds)
            second <- other.joinWithNever.timeout(5.seconds)
            ended  <- stops.joinWithNever.timeout(5.seconds)
            after  <- released.invalidations.attempt.compile.toList.timeout(5.seconds)
            again  <- opened.use { redis =>
              redis.invalidations.take(1).compile.toList.start.flatMap { next =>
                IO.sleep(200.millis) >>
                  redis.send(client.tracking(servertypes.trackingOptions.here)).flatMap(IO.fromEither) >>
                  redis.send(get[String]("b")) >>
                  next.joinWithNever.timeout(5.seconds)
              }
            }
          } yield {
            // a notice not taken yet may be left for Everything, which covers it
            val ending = List(Right(Right(Invalidation.Everything)), Left(ClientTerminated))
            assertEquals(first.takeRight(2), ending)
            assertEquals(second.takeRight(2), ending)
            assertEquals(ended, List(Left(ClientTerminated)))
            assertEquals(after, ending)
            assertEquals(again, List(Right(Invalidation.Keys(List(Key("b"))))))
          }
        }
    }
  }

  test("only a client speaking RESP3 has invalidations") {
    assert(compileErrors("(c: RedisClient2[IO]) => c.invalidations").nonEmpty)
    assert(compileErrors("(c: RedisClient[IO]) => c.invalidations").nonEmpty)
    assert(compileErrors("(c: RedisClient3[IO]) => c.invalidations").isEmpty)
  }

  test("a client speaking RESP3 that doesn't read pushes, as one written for a test, has no invalidations") {
    val written: RedisClient3[IO] = new Client[IO, Env[IO]] {
      type Speaks = RESPVersion.RESP3
      override def send[In <: Tuple, Out <: Tuple](in: In, timeout: FiniteDuration)(
          implicit ev0: Supported[Speaks, In],
          ev1: Handler.Aux[IO, Env[IO], In, Out]
      ): IO[Out] = IO.raiseError(new UnsupportedOperationException)
    }
    written.invalidations.compile.toList.assertEquals(Nil)
  }
}
