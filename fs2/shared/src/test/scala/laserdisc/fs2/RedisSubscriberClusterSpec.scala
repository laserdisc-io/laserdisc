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
import cats.effect.{IO, Ref, Resource}
import cats.syntax.all.*
import laserdisc.fs2.literals.*
import laserdisc.fs2.FakeRedisServer.*
import laserdisc.protocol.{Feed, NullReply}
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

  // the nodes of a cluster, as CLUSTER SLOTS lists them, each serving a slot of its own
  private def slots(nodes: Port*): String =
    nodes.zipWithIndex
      .map { case (port, i) =>
        s"*3\r\n:$i\r\n:$i\r\n*3\r\n${bulk("127.0.0.1")}:${port.value}\r\n${bulk(('a' + i).toChar.toString * 40)}"
      }
      .mkString(s"*${nodes.size}\r\n", "", "")

  // a node, told how to answer by `told`, answering SSUBSCRIBE on its n-th connection as `answer` says, CLUSTER SLOTS with `listed`, and
  // leaving the PINGs keeping it alive unanswered, counting the connections open to it in open
  private def node(
      told: ((Int, Stream[IO, RESP]) => Stream[IO, String]) => IO[Unit],
      open: Option[Ref[IO, Int]] = None,
      listed: String = "-ERR This instance has cluster support disabled\r\n"
  )(answer: Int => String): IO[Unit] =
    told { (n, commands) =>
      Stream.exec(open.traverse_(_.update(_ + 1))) ++ commands
        .map {
          case Arr(Bulk("SSUBSCRIBE") :: _) => answer(n)
          case Arr(Bulk("CLUSTER") :: _)    => listed
          case _                            => ""
        }
        .onFinalize(open.traverse_(_.update(_ - 1)))
    }

  test("a shard channel's subscription that a node refuses with MOVED is opened on the node it names") {
    (toldLater, toldLater).tupled
      .use { case ((first, answerFirst), (second, answerSecond)) =>
        node(answerFirst)(_ => moved(second)) >> node(answerSecond)(_ => confirmed + published) >>
          RedisSubscriber[IO].to("127.0.0.1", first, feed).use(_.take(1).compile.toList)
      }
      .map(read => assertEquals(read, List(Right(ShardMessage(Key("c"), "x")))))
  }

  test("a shard channel's subscription that the cluster ends, moving its slot, fails the stream with ShardChannelMoved") {
    toldLater
      .use { case (port, answer) =>
        node(answer)(_ => confirmed + ended) >> RedisSubscriber[IO].to("127.0.0.1", port, feed).use(_.compile.toList.attempt)
      }
      .map(read => assertEquals(read, Left(ShardChannelMoved("c"))))
  }

  // the subscription is opened through the first node, which says the second serves c's slot. The second confirms and then fails, and
  // the first says the third serves it now
  test("a subscriber resubscribing goes on where the shard channel's slot is served once the node it was on fails, saying so") {
    (toldLater, toldLater, toldLater).tupled
      .use { case ((first, answerFirst), (second, answerSecond), (third, answerThird)) =>
        val listed = slots(first, second, third)
        val nodes  =
          node(answerFirst, listed = listed)(n => if (n == 1) moved(second) else moved(third)) >>
            // after its first connection, the second takes them and closes them at once, as a node that has failed is unreachable
            answerSecond((n, commands) =>
              if (n == 1) commands.take(2).map(c => if (keyOf(c) == "SLOTS") listed else confirmed) else Stream.empty
            ) >>
            node(answerThird, listed = listed)(_ => confirmed + published)
        nodes >> RedisSubscriber[IO].resubscribing.to("127.0.0.1", first, feed).use(_.take(2).compile.toList)
      }
      .map { read =>
        val interrupted = read.headOption.collect { case Left(Feed.Unreadable(SubscriptionInterrupted(cause), NullReply)) => cause }
        assert(interrupted.exists(_.isInstanceOf[ServerTerminatedConnection]), read.toString)
        assertEquals(read.drop(1), List(Right(ShardMessage(Key("c"), "x"))))
      }
  }

  // the first node, which the subscription was opened through, fails, and the slot moves from the second to the third
  test("a subscriber resubscribing follows a shard channel's slot that moved even when the node it was opened through has failed") {
    (toldLater, toldLater, toldLater).tupled
      .use { case ((first, answerFirst), (second, answerSecond), (third, answerThird)) =>
        val listed = slots(first, second, third)
        val nodes  =
          answerFirst((n, commands) =>
            if (n == 1) commands.take(2).map(c => if (keyOf(c) == "SLOTS") listed else moved(second)) else Stream.empty
          ) >>
            node(answerSecond, listed = listed)(n => if (n == 1) confirmed + ended else moved(third)) >>
            node(answerThird, listed = listed)(_ => confirmed + published)
        nodes >> RedisSubscriber[IO].resubscribing.to("127.0.0.1", first, feed).use(_.take(2).compile.toList)
      }
      .map(read => assertEquals(read, List(Left(Feed.Unreadable(ShardChannelMoved("c"), endedRESP)), Right(ShardMessage(Key("c"), "x")))))
  }

  test(
    "a subscriber resubscribing opens a shard channel's subscription again where its slot moved, saying so, and closes the one it was on"
  ) {
    (toldLater, toldLater, toldLater, Resource.eval((IO.ref(0), IO.ref(0), IO.ref(0)).tupled)).tupled
      .use { case ((first, answerFirst), (second, answerSecond), (third, answerThird), (openOnFirst, openOnSecond, openOnThird)) =>
        // c's slot moves from the first node to the second, then to the third
        val nodes =
          node(answerFirst, Some(openOnFirst))(n => if (n == 1) confirmed + ended else moved(second)) >>
            node(answerSecond, Some(openOnSecond))(n => if (n == 1) confirmed + ended else moved(third)) >>
            node(answerThird, Some(openOnThird))(_ => confirmed + published)
        def open = (openOnFirst.get, openOnSecond.get, openOnThird.get).tupled
        nodes >> RedisSubscriber[IO].resubscribing.to("127.0.0.1", first, feed).use { messages =>
          messages.take(3).compile.toList.flatMap(read => open.iterateUntil(_ == ((0, 0, 1))).timeout(5.seconds).tupleLeft(read))
        }
      }
      .map { case (read, open) =>
        val movedAway = Left(Feed.Unreadable(ShardChannelMoved("c"), endedRESP))
        assertEquals(read, List[Either[Feed.Unreadable, ShardMessage[String]]](movedAway, movedAway, Right(ShardMessage(Key("c"), "x"))))
        assertEquals(open, (0, 0, 1))
      }
  }
}
