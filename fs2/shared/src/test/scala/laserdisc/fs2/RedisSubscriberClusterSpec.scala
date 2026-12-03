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
import laserdisc.auto.*
import laserdisc.fs2.FakeRedisServer.*
import laserdisc.protocol.Feed
import laserdisc.protocol.Feed.ShardMessage
import munit.CatsEffectSuite

import scala.concurrent.duration.*

// cluster nodes that a subscription to the shard channel c, in slot 7365, goes to: one that serves the slot confirms it and publishes x,
// or ends it, moving the slot, and one that doesn't says which does
final class RedisSubscriberClusterSpec extends CatsEffectSuite {

  override val munitIOTimeout: Duration = 30.seconds

  private val feed = laserdisc.redis_7_0.ssubscribe[String](OneOrMoreKeys.unsafeFrom(List(Key("c"))))

  private val confirmed       = "*3\r\n$10\r\nssubscribe\r\n$1\r\nc\r\n:1\r\n"
  private val published       = "*3\r\n$8\r\nsmessage\r\n$1\r\nc\r\n$1\r\nx\r\n"
  private val ended           = "*3\r\n$12\r\nsunsubscribe\r\n$1\r\nc\r\n:0\r\n"
  private val endedRESP       = Arr(Bulk("sunsubscribe"), Bulk("c"), Num(0L))
  private def moved(to: Port) = s"-MOVED 7365 127.0.0.1:${to.value}\r\n"

  // a node answering SSUBSCRIBE on its n-th connection as `answer` says, and leaving the PINGs keeping it alive unanswered
  private def node(port: Port)(answer: Int => String) =
    FakeRedisServer.on(port) { (n, commands) =>
      commands.map {
        case Arr(Bulk("SSUBSCRIBE") :: _) => answer(n)
        case _                            => ""
      }
    }

  test("a shard channel's subscription that a node refuses with MOVED is opened on the node it names") {
    (unusedPort, unusedPort).tupled
      .use { case (first, second) =>
        (node(first)(_ => moved(second)) >> node(second)(_ => confirmed + published)).use { _ =>
          RedisSubscriber[IO].to("127.0.0.1", first, feed).use(_.take(1).compile.toList)
        }
      }
      .map(read => assertEquals(read, List(Right(ShardMessage(Key("c"), "x")))))
  }

  test("a shard channel's subscription that the cluster ends, moving its slot, fails the stream with ShardChannelMoved") {
    unusedPort
      .use { port =>
        node(port)(_ => confirmed + ended).use { _ =>
          RedisSubscriber[IO].to("127.0.0.1", port, feed).use(_.compile.toList.attempt)
        }
      }
      .map(read => assertEquals(read, Left(ShardChannelMoved("c"))))
  }

  test("a subscriber resubscribing opens a shard channel's subscription again where its slot moved, saying so in the stream") {
    (unusedPort, unusedPort).tupled
      .use { case (first, second) =>
        val nodes = node(first)(n => if (n == 1) confirmed + ended else moved(second)) >> node(second)(_ => confirmed + published)
        nodes.use { _ =>
          RedisSubscriber[IO].resubscribing.to("127.0.0.1", first, feed).use(_.take(2).compile.toList)
        }
      }
      .map { read =>
        assertEquals(
          read,
          List[Either[Feed.Unreadable, ShardMessage[String]]](
            Left(Feed.Unreadable(ShardChannelMoved("c"), endedRESP)),
            Right(ShardMessage(Key("c"), "x"))
          )
        )
      }
  }
}
