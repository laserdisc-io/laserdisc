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

package example

import cats.effect.{IO, Resource}
import laserdisc.redis_8_10.*
import munit.CatsEffectSuite

// what users write with a version's import alone, outside laserdisc's packages: that it compiles is what's checked
final class OneImportSpec extends CatsEffectSuite {

  private val opening: Resource[IO, RedisClient2[IO]] = RedisClient[IO].to("localhost", 6379)

  // commands with literals checked when this compiles, one or several in a send, and their results
  private def sending(client: RedisClient[IO]): IO[(Maybe[OK], Maybe[Option[PosInt]], Maybe[OK] *: Maybe[Option[String]] *: EmptyTuple)] =
    for {
      written <- client.send(set("a", 23))
      read    <- client.send(get[PosInt]("a"))
      both    <- client.send(set("b", "x") *: get[String]("b") *: EmptyTuple)
    } yield (written, read, both)

  private val keys: Either[String, OneOrMoreKeys] = OneOrMoreKeys.from(List(Key("a"), Key("b")))

  private def listening(messages: _root_.fs2.Stream[IO, Either[Unreadable, Message[String]]]): IO[Unit] =
    messages
      .evalMap {
        case Right(Message(channel, value))                                         => IO.println(s"${channel.value}: $value")
        case Left(Unreadable(SubscriptionInterrupted(_) | ShardChannelMoved(_), _)) => IO.println("some messages were lost")
        case Left(unreadable)                                                       => IO.println(unreadable.error.getMessage)
      }
      .compile
      .drain

  private val subscribing =
    RedisSubscriber[IO].resubscribing.to("localhost", 6379, subscribe[String](OneOrMoreKeys.unsafeFrom(List(Key("a")))))

  private def failed(error: Throwable): String =
    error match {
      case ServerTerminatedConnection(address, _) => address.toString
      case ClientTerminated                       => "closed"
      case other                                  => other.getMessage
    }

  private def tracking(client: RedisClient3[IO]): _root_.fs2.Stream[IO, Either[Unreadable, Invalidation]] = client.invalidations

  private def nodes(client: RedisClient[IO]): IO[List[RedisAddress]] = client.primaries

  private val withPassword =
    RedisClient[IO].to("localhost", 6379, credentials = Some(Credentials("app", "secret")), database = Some(DbIndex(2)))

  // commands built from others, a loop of commands, and a reply that several commands give
  private def getAll(client: RedisClient[IO], keys: List[Key]): IO[List[Maybe[Option[String]]]] =
    client.send(Protocols.traverse(keys)(key => Protocols(get[String](key))))

  private def wholeList(key: Key): Loop[String] =
    Loop(0L)(start => lrange[String](key, Index.unsafeFrom(start), Index.unsafeFrom(start + 99))) { (start, page) =>
      page -> (if (page.size < 100) None else Some(start + 100))
    }

  private def nextJob(client: RedisClient[IO]): IO[Maybe[Option[KV[String]]]] =
    client.send(blocking.blpop[String](OneOrMoreKeys.unsafeFrom(List(Key("jobs"))), 30.0))

  test("code with a version's import alone compiles") {
    assert(keys.isRight)
    assert(List(opening, withPassword).nonEmpty)
    assert(Option(subscribing).nonEmpty)
    assertEquals(failed(ClientTerminated), "closed")
    assert(Option((sending(_), listening(_), tracking(_), nodes(_), getAll(_, Nil), wholeList(_), nextJob(_))).nonEmpty)
  }
}
