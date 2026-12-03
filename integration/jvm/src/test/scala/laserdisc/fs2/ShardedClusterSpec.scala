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

import laserdisc.auto.*

import scala.annotation.tailrec

final class RedisShardedClusterSpec extends ShardedClusterSpec(LiveServers.port(7200), LiveServers.redis)

final class KeyDbShardedClusterSpec extends ShardedClusterSpec(LiveServers.port(7210), redis_6_2)

final class ValkeyShardedClusterSpec extends ShardedClusterSpec(LiveServers.port(7220), LiveServers.valkey)

// three masters sharing the slots, made a cluster as their container starts, which the tests may begin before it has done
abstract class ShardedClusterSpec(p: Port, server: Base6_2) extends LaserdiscFs2Suite(p) {
  import server.*

  private val ports = List(p, Port.unsafeFrom(p.value + 1), Port.unsafeFrom(p.value + 2))

  private def send[A](protocol: Protocol[A]): Maybe[A] = client.send(protocol).unsafeRunSync()(using runtime)

  private lazy val ready: Unit = {
    @tailrec def retry(attempts: Int): Unit =
      if (!send(cluster.clusterinfo).flatMap(_.get[String]("cluster_state")).contains("ok"))
        if (attempts == 0) fail("the cluster wasn't made")
        else {
          Thread.sleep(100L)
          retry(attempts - 1)
        }
    retry(300)
  }

  test("three masters share the slots, each at the address the tests reach it at") {
    ready
    val slots = send(cluster.slots).fold(e => fail(e.getMessage), _.slots).toList.sortBy(_._1.from.value)

    assertEquals(slots.map(_._1.from.value), List(0, 5461, 10923))
    assertEquals(slots.map(_._1.to.value), List(5460, 10922, 16383))
    assertEquals(slots.map(_._2.master.host), List.fill(3)(Some("127.0.0.1")))
    assertEquals(slots.map(_._2.master.port), ports)
  }

  test("a master is told which other master serves a key's slot") {
    ready
    val moved = send(set("foo", "bar")).fold(_.getMessage, ok => fail(s"the first master stored foo: $ok"))
    assertEquals(moved, s"MOVED 12182 127.0.0.1:${ports(2).value}")
  }
}
