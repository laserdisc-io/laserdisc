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
import laserdisc.fs2.literals.*
import laserdisc.protocol.ClusterP
import laserdisc.protocol.ClusterP.{Flag, LinkState, SlotType}

import scala.annotation.tailrec

final class RedisClusterClientSpec extends ClusterClientSpec(LiveServers.port(7100), "redis", LiveServers.redis.cluster) {
  since[Redis7_0]("a redis cluster client reads the hostname a node announces, with the nodes and the slots") { v =>
    import v.config
    hostname(v.cluster, config.set(OneOrMore.unsafeFrom(List(Key("cluster-announce-hostname") -> "my.host.example"))))
  }
}

final class KeyDbClusterClientSpec extends ClusterClientSpec(LiveServers.port(7110), "keyDb", redis_6_2.cluster)

final class ValkeyClusterClientSpec extends ClusterClientSpec(LiveServers.port(7120), "valkey", LiveServers.valkey.cluster) {
  since[Valkey9_1]("a valkey cluster client walks through the keys") { v =>
    import v.clustertypes.*

    @tailrec def walk(cursor: ClusterScanCursor, options: ClusterScanOptions, found: Seq[Key]): Seq[Key] = {
      val step = send(v.clusterscan(cursor, options))
      if (step.finished) found ++ step.keys else walk(step.cursor, options, found ++ step.keys)
    }

    val keys = List(Key("cs:a"), Key("cs:b"), Key("cs:c"))
    keys.foreach(k => send(v.set(k, "x")))
    val all = ClusterScanOptions.pattern(GlobPattern("cs:*")).count(100)

    assertEquals(walk(ClusterScanCursor.start, all, Nil).toSet, keys.toSet)
    assertEquals(walk(ClusterScanCursor.start, all.ofType(protocol.KeyP.Type.hash), Nil), Nil)
    assert(send(v.clusterscan(ClusterScanCursor.start)).cursor.value.nonEmpty)
    keys.foreach(k => send(v.del(k)))
  }

  since[Valkey7_2]("a valkey cluster client reads the hostname a node announces, with the nodes and the slots") { v =>
    import v.config
    hostname(v.cluster, config.set(OneOrMore.unsafeFrom(List(Key("cluster-announce-hostname") -> "my.host.example"))))
  }
}

// a primary with all the slots, its replica, another primary with no slots, and a node that's on its own: each node is sent its own commands,
// so the clients don't route them
abstract class ClusterClientSpec(p: Port, dest: String, cluster: Cluster6_2) extends LaserdiscFs2Suite(p) {
  import cluster.*

  override protected def clusterMode: ClusterMode = ClusterMode.Standalone

  private val replicaPort = Port.unsafeFrom(p.value + 1)
  private val otherPort   = Port.unsafeFrom(p.value + 2)
  private val freshPort   = Port.unsafeFrom(p.value + 3)
  private val everySlot   = OneOrMore.unsafeFrom((0 to 16383).toList.map(Slot.unsafeFrom))

  private def result[A](on: String, sent: IO[Maybe[A]]): A =
    sent.unsafeRunSync()(using runtime).fold(e => fail(s"$dest $on replied with an error: ${e.getMessage}"), identity)

  protected final def send[A](protocol: Protocol[A]): A       = result("primary", client.send(protocol))
  private def sendTo[A](port: Port)(protocol: Protocol[A]): A =
    result(s"on $port", LiveServers.connector.to("127.0.0.1", port, cluster = ClusterMode.Standalone).use(_.send(protocol)))

  private def waitUntil(what: String)(done: =>Boolean): Unit = {
    @tailrec def retry(attempts: Int): Unit =
      if (!done)
        if (attempts == 0) fail(s"$dest: $what didn't happen")
        else {
          Thread.sleep(100L)
          retry(attempts - 1)
        }
    retry(300)
  }

  private def seenBy(port: Port): Seq[ClusterP.Node6_2] = sendTo(port)(nodes).nodes

  // what's already been done is skipped, as the servers outlive the tests
  private lazy val ids: (NodeId, NodeId, NodeId) = {
    val (primary, replica, other) = (send(myid), sendTo(replicaPort)(myid), sendTo(otherPort)(myid))

    if (send(nodes).nodes.size < 3) {
      assertEquals(send(meet("127.0.0.1", replicaPort)), OK)
      assertEquals(send(meet("127.0.0.1", otherPort)), OK)
    }
    waitUntil("the nodes meeting") {
      List(p, replicaPort, otherPort).forall(seenBy(_).map(_.id).toSet == Set(primary, replica, other))
    }
    if (send(nodes).nodes.find(_.id == primary).exists(_.slots.isEmpty)) assertEquals(send(addslots(everySlot)), OK)
    if (seenBy(replicaPort).find(_.id == replica).exists(!_.flags.contains(Flag.replica))) {
      waitUntil("the replica learning who has the slots") {
        seenBy(replicaPort).find(_.id == primary).exists(_.flags.contains(Flag.master))
      }
      assertEquals(sendTo(replicaPort)(replicate(primary)), OK)
    }
    // pongs are timestamps, which is what's made the replies of real clusters different from a fresh node's
    waitUntil("the nodes hearing from each other") {
      val others = send(nodes).nodes.filter(_.id != primary)
      others.size == 2 && others.forall(n => n.pong.value > 0L && n.link == LinkState.connected) &&
      others.find(_.id == replica).exists(_.flags.contains(Flag.replica))
    }
    waitUntil("the primary seeing its replica") {
      send(slots).infoFor(Slot.unsafeFrom(0)).exists(_.replicas.map(_.nodeId) == Seq(replica))
    }

    (primary, replica, other)
  }

  test(s"a cluster client reads the help of CLUSTER") {
    assert(send(clusterhelp).nonEmpty)
  }

  test(s"a cluster client reads the nodes of a cluster, with when they were last heard from and where they are") {
    val (primary, replica, other) = ids
    val all                       = send(nodes).nodes.map(n => n.id -> n).toMap

    assertEquals(all.keySet, Set(primary, replica, other))
    assertEquals(all(primary).flags.toSet, Set[ClusterP.Flag](Flag.myself, Flag.master))
    assertEquals(all(primary).slots, Seq[SlotType](SlotType.Range(Slot.unsafeFrom(0), Slot.unsafeFrom(16383))))
    assertEquals(all(primary).maybePrimary, None)
    assertEquals(all(replica).flags, Seq[ClusterP.Flag](Flag.replica))
    assertEquals(all(replica).maybePrimary, Some(primary))
    assertEquals(all(other).flags, Seq[ClusterP.Flag](Flag.master))

    val milliseconds2020 = 1577836800000L
    assert(all(replica).pong.value > milliseconds2020, s"pong was ${all(replica).pong}")

    List(primary -> p, replica -> replicaPort, other -> otherPort).foreach { case (id, port) =>
      val address = all(id).address.getOrElse(fail(s"no address for $id"))
      assertEquals(address.host, Some("127.0.0.1"))
      assertEquals(address.port, port)
      assertEquals(address.clusterPort.value, port.value + 10000)
    }
  }

  test("a cluster client reads a node that hasn't met any other as having no host") {
    val fresh   = sendTo(freshPort)(nodes).nodes
    val address = fresh.headOption.flatMap(_.address).getOrElse(fail(s"no address in $fresh"))

    assertEquals(fresh.size, 1)
    assertEquals(address.host, None)
    assertEquals(address.port, freshPort)
  }

  test("a cluster client reads the replicas of a primary") {
    val (primary, replica, other) = ids

    assertEquals(send(replicas(primary)).nodes.map(_.id), Seq(replica))
    assertEquals(send(slaves(primary)).nodes.map(_.id), Seq(replica))
    assertEquals(send(replicas(primary)).nodes.flatMap(_.maybePrimary), Seq(primary))
    assertEquals(send(replicas(other)).nodes, Seq.empty[ClusterP.Node6_2])
  }

  test("a cluster client reads who serves the slots") {
    val (primary, replica, _) = ids
    val info                  = send(slots).infoFor(Slot.unsafeFrom(12345)).getOrElse(fail("no one serves the slot"))

    assertEquals(info.primary.nodeId, primary)
    assertEquals(info.primary.port, p)
    assertEquals(info.primary.host, Some("127.0.0.1"))
    assertEquals(info.replicas.map(_.nodeId), Seq(replica))
    assertEquals(info.replicas.map(_.port), Seq(replicaPort))
  }

  test("a cluster client reads the state of the cluster") {
    ids
    waitUntil("the cluster being ready")(send(clusterinfo).get[String]("cluster_state") == Right("ok"))
    assertEquals(send(clusterinfo).get[String]("cluster_known_nodes"), Right("3"))
    assertEquals(send(clusterinfo).get[String]("cluster_slots_assigned"), Right("16384"))
  }

  // sets the hostname on the primary with the command given, then reads it back with the version's own replies
  protected final def hostname(version: Cluster7_0, set: Protocol[OK]): Unit = {
    val (primary, _, _) = ids
    val name            = "my.host.example"

    assertEquals(send(set), OK)
    assertEquals(send(version.nodes).nodes.find(_.id == primary).flatMap(_.address).flatMap(_.hostname), Some(name))
    assertEquals(send(version.slots).infoFor(Slot.unsafeFrom(0)).map(_.primary.metadata.get("hostname")), Some(Some(name)))
  }
}
