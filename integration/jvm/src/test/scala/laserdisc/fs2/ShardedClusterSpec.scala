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
import laserdisc.fs2.literals.*

import scala.annotation.tailrec
import scala.concurrent.duration.*

// Redis 6.2 doesn't say which commands are meant for every node either, and has no shard channels
final class RedisShardedClusterSpec
    extends ShardedClusterSpec(
      LiveServers.port(7200),
      LiveServers.redis,
      saysEveryNode = LiveServers.redis ne redis_6_2,
      shards = LiveServers.redis ne redis_6_2
    )

// KeyDB doesn't say which commands are meant for every node, and has no shard channels
final class KeyDbShardedClusterSpec extends ShardedClusterSpec(LiveServers.port(7210), redis_6_2, saysEveryNode = false, shards = false)

final class ValkeyShardedClusterSpec
    extends ShardedClusterSpec(LiveServers.port(7220), LiveServers.valkey, saysEveryNode = true, shards = true)

// three primaries sharing the slots, made a cluster as their container starts, which the tests may begin before it has done
abstract class ShardedClusterSpec(p: Port, server: Base6_2, saysEveryNode: Boolean, shards: Boolean) extends LaserdiscFs2Suite(p) {
  import server.*

  // the test of a failover waits for the cluster to fail over, and back
  override val munitTimeout: FiniteDuration = 2.minutes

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

  // the replica of the third primary, which the container adds once the cluster is made, and which the tests may begin before it has done.
  // The container starts the third again 15 seconds after it stops
  private val replica = Port.unsafeFrom(p.value + 3)

  // a command to the node at port alone, or why it couldn't be sent, as when the node is down
  private def at[A](port: Port)(protocol: Protocol[A]): Maybe[A] =
    LiveServers.connector
      .to("127.0.0.1", port, cluster = ClusterMode.Standalone)
      .use(_.send(protocol))
      .attempt
      .map(_.flatten)
      .unsafeRunSync()(using runtime)

  // the id of the node at port, as CLUSTER SETSLOT names it
  private def idOf(port: Port) = at(port)(cluster.myid).fold(e => fail(e.getMessage), identity)

  @tailrec private def until(what: String, attempts: Int = 300)(check: =>Boolean): Unit =
    if (!check)
      if (attempts == 0) fail(s"never $what")
      else {
        Thread.sleep(100L)
        until(what, attempts - 1)(check)
      }

  private def replicating(port: Port, primary: Port): Unit =
    until(s"$port replicating $primary") {
      at(port)(role) match {
        case Right(following: protocol.ServerP.Role.Replica) =>
          following.primaryPort == primary.value && following.primaryViewReplicaStatus == protocol.ServerP.Role.connected
        case _ => false
      }
    }

  // until the first two primaries say the third's slots are served by the node at port
  private def servedBy(port: Port): Unit =
    until(s"the third's slots served by $port") {
      ports.take(2).forall { primary =>
        at(primary)(cluster.slots).exists(_.slots.exists { case (range, info) => range.to.value == 16383 && info.primary.port == port })
      }
    }

  test("three primaries share the slots, each at the address the tests reach it at") {
    ready
    val slots = send(cluster.slots).fold(e => fail(e.getMessage), _.slots).toList.sortBy(_._1.from.value)

    assertEquals(slots.map(_._1.from.value), List(0, 5461, 10923))
    assertEquals(slots.map(_._1.to.value), List(5460, 10922, 16383))
    assertEquals(slots.map(_._2.primary.host), List.fill(3)(Some("127.0.0.1")))
    assertEquals(slots.map(_._2.primary.port), ports)
  }

  // a key in each primary's slots: b in the first's, c in the second's and foo in the third's
  private val spread = List[Key]("b", "c", "foo")

  test("a client routes each command to the primary that serves its key's slot, and a send's replies come in its order") {
    ready
    spread.foreach(key => assertEquals(send(set(key, key.value)), Right(OK)))
    val replies = client.send(get[String]("foo"), get[String]("b"), get[String]("c"), del("foo", "foo")).unsafeRunSync()(using runtime)
    assertEquals(replies, (Right(Some("foo")), Right(Some("b")), Right(Some("c")), Right(NonNegInt(1))))
  }

  test("a client routes each command of Protocols to the primary that serves its key's slot, and makes their result in its order") {
    ready
    spread.foreach(key => assertEquals(send(set(key, key.value)), Right(OK)))
    val gets    = Protocols.traverse(spread.reverse)(key => Protocols(get[String](key)))
    val replies = client.send(gets.map2(Protocols(mget[String, String]("b", "c")))((values, refused) => values -> refused.isLeft))
    assertEquals(
      replies.unsafeRunSync()(using runtime),
      List[Maybe[Option[String]]](Right(Some("foo")), Right(Some("c")), Right(Some("b"))) -> true
    )
  }

  test("a command whose keys are in different slots isn't sent, and one whose keys share a tag is") {
    ready
    val refused = send(mget[String, String]("b", "c")).fold(identity, ok => fail(s"MGET was sent: $ok"))
    assertEquals(refused, CrossSlotRefused("MGET", List(3300, 7365)))
    assertEquals(send(mset(OneOrMore.unsafeFrom(List(Key("{t}a") -> 1, Key("{t}b") -> 2)))), Right(OK))
    assertEquals(send(mget[Int, Int]("{t}a", "{t}b")), Right(1 -> 2))
  }

  test("a command sent acrossSlots runs in parts on the primaries of its keys' slots, and replies as the whole command would have") {
    ready
    assertEquals(send(mset("b", 1, "c", 2, "foo", 3).acrossSlots), Right(OK))
    assertEquals(send(mget[Int, Option[Int], Int, Int]("foo", "missing", "b", "c").acrossSlots), Right((3, None, 1, 2)))
    assertEquals(send(exists("b", "c", "foo", "missing").acrossSlots), Right(Some(PosInt(3))))
    assertEquals(send(touch("b", "c").acrossSlots), Right(NonNegInt(2)))
    assertEquals(send(unlink("b", "c").acrossSlots), Right(NonNegInt(2)))
    assertEquals(send(del("foo", "b", "c").acrossSlots), Right(NonNegInt(1)))
  }

  test("a transaction runs on the primary of the slot keys were watched in, and one with keys in another slot isn't sent") {
    ready
    assertEquals(send(watch("{t}a")), Right(OK))
    assertEquals(send(multi(set("{t}a", 1), get[Int]("{t}a"))), Right(Some((Right(OK), Right(Some(1))))))
    assertEquals(send(watch("foo")), Right(OK))
    assertEquals(send(multi(get[String]("b"))), Left(CrossSlotRefused("MULTI", List(12182, 3300))))
    assertEquals(send(unwatch), Right(OK))
  }

  test("a MULTI typed after a WATCH, as at the CLI, runs what's typed after it on the primary of the watched slot") {
    ready
    def raw(words: String*) = send(Protocol(words.head, words.toList.tail).as(using protocol.RESPRead.raw))
    assertEquals(raw("WATCH", "{t}a"), Right(Str("OK")))
    assertEquals(raw("MULTI"), Right(Str("OK")))
    assertEquals(raw("SET", "{t}b", "2"), Right(Str("QUEUED")))
    assertEquals(raw("EXEC"), Right(Arr(List(Str("OK")))))
    assertEquals(send(get[Int]("{t}b")), Right(Some(2)))
  }

  test("a client's primaries serve the cluster's slots, and a command meant for every node is sent to each with a client of one node") {
    ready
    val primaries = client.primaries.unsafeRunSync()(using runtime)
    assertEquals(primaries, ports.map(RedisAddress("127.0.0.1", _)))
    val each = primaries.traverse(address => client.node(address).send(dbsize)).unsafeRunSync()(using runtime)
    assert(each.forall(_.isRight), each.toString)
    if (saysEveryNode) {
      assertEquals(send(dbsize), Left(EveryNodeCommandRefused("DBSIZE")))
      assertEquals(send(script.load("return 1")).left.map(_.getMessage.take(11)), Left("SCRIPT LOAD"))
    } else assert(send(dbsize).isRight)
    assertEquals(send(ping), Right(PONG))
  }

  test("a client speaking RESP3 gets the tracking notices of every primary, and names its connection to each") {
    ready
    val seen = RedisClient.resp3[IO].to("127.0.0.1", p).use { own =>
      own.invalidations.take(2).compile.toList.start.flatMap { reading =>
        IO.sleep(200.millis) >> own.send(server.client.setname("tracked")).flatMap(IO.fromEither) >>
          own.send(server.client.tracking(server.servertypes.trackingOptions.here)).flatMap(IO.fromEither) >>
          own.send(get[String]("b"), get[String]("foo")) >> IO(send(set("b", 1))) >>
          IO(send(set("foo", 2))) >> reading.joinWithNever
            .timeout(10.seconds)
            .product(own.primaries.flatMap { primaries =>
              primaries.traverse(address => own.node(address).send(server.client.getname))
            })
      }
    }
    val (notices, names) = seen.unsafeRunSync()(using runtime)
    assertEquals(
      notices.toSet,
      Set[Either[protocol.Feed.Unreadable, protocol.Feed.Invalidation]](
        Right(protocol.Feed.Invalidation.Keys(Seq(Key("b")))),
        Right(protocol.Feed.Invalidation.Keys(Seq(Key("foo"))))
      )
    )
    assertEquals(names.map(_.map(_.map(_.value))), List.fill(3)(Right(Some("tracked"))))
  }

  test("a watch whose slot is moving fails with the ASK, instead of watching on another node than the transaction goes to") {
    ready
    val from                                           = idOf(ports(0))
    val to                                             = idOf(ports(1))
    def setslot(port: Port, step: Protocol.Single[OK]) = assertEquals(at(port)(step), Right(OK))
    send(del("b"))
    // b's slot, 3300, moving from the first primary to the second: the first sends a key it doesn't have on with ASK
    setslot(ports(1), cluster.setslot(Slot(3300), cluster.clustertypes.ClusterSetSlotMode.importing, from))
    setslot(ports(0), cluster.setslot(Slot(3300), cluster.clustertypes.ClusterSetSlotMode.migrating, to))
    val outcome = RedisClient[IO]
      .to("127.0.0.1", p)
      .use { own =>
        for {
          watching <- own.send(watch("b"))
          // the move is called off: the first primary serves the slot again, and another writes the key
          _     <- IO(ports.take(2).foreach(port => setslot(port, cluster.setslot(Slot(3300)))))
          _     <- IO(send(set("b", "other")))
          tx    <- own.send(multi(set("b", "mine")))
          after <- IO(send(get[String]("b")))
        } yield (watching, tx, after)
      }
      .unsafeRunSync()(using runtime)
    ports.take(2).foreach(port => at(port)(cluster.setslot(Slot(3300))))
    send(del("b"))
    outcome match {
      case (watching, tx, after) =>
        assert(watching.left.exists(_.getMessage.startsWith("ASK 3300 ")), watching.toString)
        assertEquals(tx, Right(Some(Right(OK))))
        assertEquals(after, Right(Some("mine")))
    }
  }

  test("a key read with tracking opted in, sent on with ASK to the primary its slot is moving to, is tracked there") {
    ready
    val asking                                         = Protocol("ASKING", EmptyTuple).as[Str, OK]
    val from                                           = idOf(ports(0))
    val to                                             = idOf(ports(1))
    def setslot(port: Port, step: Protocol.Single[OK]) = assertEquals(at(port)(step), Right(OK))
    send(del("b"))
    // b's slot, 3300, moving from the first primary to the second: the first sends a key it doesn't have on with ASK
    setslot(ports(1), cluster.setslot(Slot(3300), cluster.clustertypes.ClusterSetSlotMode.importing, from))
    setslot(ports(0), cluster.setslot(Slot(3300), cluster.clustertypes.ClusterSetSlotMode.migrating, to))
    val seen = RedisClient.resp3[IO].to("127.0.0.1", p).use { own =>
      own.invalidations.take(1).compile.toList.start.flatMap { reading =>
        IO.sleep(200.millis) >> own.send(server.client.tracking(server.servertypes.trackingOptions.here.optin)).flatMap(IO.fromEither) >>
          own.send(get[String]("b").cached).flatMap { read =>
            LiveServers.connector.to("127.0.0.1", ports(1), cluster = ClusterMode.Standalone).use(_.send(asking, set("b", 1))) >>
              reading.joinWithNever.timeout(10.seconds).attempt.tupleLeft(read)
          }
      }
    }
    val result = seen.unsafeRunSync()(using runtime)
    LiveServers.connector
      .to("127.0.0.1", ports(1), cluster = ClusterMode.Standalone)
      .use(_.send(asking, del("b")))
      .unsafeRunSync()(using runtime)
    ports.take(2).foreach(port => setslot(port, cluster.setslot(Slot(3300))))
    result match {
      case (read, notices) =>
        assertEquals(read, Right(None))
        assertEquals(notices, Right(List(Right(protocol.Feed.Invalidation.Keys(Seq(Key("b")))))))
    }
  }

  test("a key read with tracking opted in, sent on with ASK to a primary not tracking, fails with its refusal of CLIENT CACHING") {
    ready
    val from                                           = idOf(ports(0))
    val to                                             = idOf(ports(1))
    def setslot(port: Port, step: Protocol.Single[OK]) = assertEquals(at(port)(step), Right(OK))
    send(del("b"))
    // b's slot, 3300, moving from the first primary to the second, whose connection doesn't track
    setslot(ports(1), cluster.setslot(Slot(3300), cluster.clustertypes.ClusterSetSlotMode.importing, from))
    setslot(ports(0), cluster.setslot(Slot(3300), cluster.clustertypes.ClusterSetSlotMode.migrating, to))
    val read = RedisClient
      .resp3[IO]
      .to("127.0.0.1", p)
      .use { own =>
        own.send(server.client.tracking(server.servertypes.trackingOptions.here.optin)).flatMap(IO.fromEither) >>
          own.node(RedisAddress("127.0.0.1", ports(1))).send(server.client.trackingoff).flatMap(IO.fromEither) >>
          own.send(get[String]("b").cached)
      }
      .unsafeRunSync()(using runtime)
    ports.take(2).foreach(port => setslot(port, cluster.setslot(Slot(3300))))
    assert(read.left.exists(_.getMessage.contains("CLIENT CACHING")), s"$read")
  }

  test("tracking refused on one node's new connection keeps failing new streams when it's turned on again on another node") {
    ready
    val denying              = Protocol("ACL", "SETUSER" :: "default" :: "-client|tracking" :: Nil).as[Str, OK]
    val allowing             = Protocol("ACL", "SETUSER" :: "default" :: "+client|tracking" :: Nil).as[Str, OK]
    def kill(id: NonNegLong) = Protocol("CLIENT", "KILL" :: "ID" :: id.value.toString :: Nil).as[Num, Long]
    val third                = RedisAddress("127.0.0.1", ports(2))
    // KeyDB can't deny a subcommand
    val denied = at(ports(2))(denying)
    assume(denied == Right(OK), s"the server can't deny CLIENT TRACKING alone: $denied")
    at(ports(2))(allowing)
    val seen = RedisClient
      .resp3[IO]
      .to("127.0.0.1", p)
      .use { own =>
        for {
          _     <- own.send(server.client.tracking(server.servertypes.trackingOptions.here)).flatMap(IO.fromEither)
          _     <- own.send(get[String]("foo")).flatMap(IO.fromEither)
          id    <- own.node(third).send(server.client.id).flatMap(IO.fromEither)
          first <- own.invalidations.compile.drain.attempt.start
          // foo's primary refuses to turn tracking on again on the new connection
          _     <- IO(at(ports(2))(denying)) >> IO(at(ports(2))(kill(id)))
          _     <- own.send(get[String]("foo")).flatMap(IO.fromEither)
          ended <- first.joinWithNever.timeout(10.seconds)
          // tracking turned on again through another primary
          again   <- own.node(RedisAddress("127.0.0.1", ports(0))).send(server.client.tracking(server.servertypes.trackingOptions.here))
          started <- own.invalidations.compile.drain.attempt.timeout(2.seconds).attempt
        } yield (ended, again, started)
      }
      .guarantee(IO(at(ports(2))(allowing)).void)
      .unsafeRunSync()(using runtime)
    seen match {
      case (ended, again, started) =>
        assert(ended.left.exists(_.isInstanceOf[TrackingRefused]), s"$ended")
        assertEquals(again, Right(OK))
        assert(started.exists(_.left.exists(_.isInstanceOf[TrackingRefused])), s"$started")
    }
  }

  test("keys read across slots with tracking opted in are tracked on the primary of each slot") {
    ready
    val seen = RedisClient.resp3[IO].to("127.0.0.1", p).use { own =>
      own.invalidations.take(2).compile.toList.start.flatMap { reading =>
        IO.sleep(200.millis) >> own.send(server.client.tracking(server.servertypes.trackingOptions.here.optin)).flatMap(IO.fromEither) >>
          own.send(mget[Option[String], Option[String]]("b", "foo").acrossSlots.cached).flatMap { read =>
            IO(send(set("b", 1))) >> IO(send(set("foo", 2))) >> reading.joinWithNever.timeout(10.seconds).attempt.tupleLeft(read)
          }
      }
    }
    val (read, notices) = seen.unsafeRunSync()(using runtime)
    send(del("b"))
    send(del("foo"))
    assert(read.isRight, s"$read")
    assertEquals(
      notices.map(_.toSet),
      Right(
        Set[Either[protocol.Feed.Unreadable, protocol.Feed.Invalidation]](
          Right(protocol.Feed.Invalidation.Keys(Seq(Key("b")))),
          Right(protocol.Feed.Invalidation.Keys(Seq(Key("foo"))))
        )
      )
    )
  }

  test("a dedicated client waits for as long as it takes for an element on the primary of its key") {
    ready
    send(del("foo"))
    val popped = LiveServers.connector
      .dedicated("127.0.0.1", p)
      .use { dedicated =>
        for {
          waiting <- dedicated.send(blocking.forever.blpop[String](OneOrMoreKeys.unsafeFrom(List(Key("foo"))))).start
          _       <- IO.sleep(500.millis)
          _       <- client.send(rpush("foo", OneOrMore.unsafeFrom(List("x"))))
          popped  <- waiting.joinWithNever
        } yield popped
      }
      .timeout(10.seconds)
      .unsafeRunSync()(using runtime)
    assertEquals(popped, Right(Some(KV(Key("foo"), "x"))))
  }

  // the shard channel c is in slot 7365, which the second primary serves
  private val channel                = OneOrMoreKeys.unsafeFrom(List(Key("c")))
  private def publish(value: String) = IO(send(laserdisc.redis_7_0.spublish("c", value)))

  // every primary is told that the third serves c's slot, which has no keys, or the second again. The one that serves it then takes a newer
  // config epoch, so that the replica, which isn't told, learns of it too: otherwise, taking over from the third, it would claim the slot
  private def moveSlotOfC(toThird: Boolean): Unit = {
    val ids  = ports.map(port => LiveServers.connector.to("127.0.0.1", port, cluster = ClusterMode.Standalone).use(_.send(cluster.myid)))
    val all  = ids.sequence.unsafeRunSync()(using runtime).map(_.fold(e => fail(e.getMessage), identity))
    val to   = if (toThird) ports(2) else ports(1)
    val goes = if (toThird) all(2) else all(1)
    ports.reverse.foreach { port =>
      val set = cluster.setslot(Slot(7365), cluster.clustertypes.ClusterSetSlotMode.node, goes)
      assertEquals(client.node(RedisAddress("127.0.0.1", port)).send(set).unsafeRunSync()(using runtime), Right(OK))
    }
    assert(at(to)(cluster.bumpepoch).isRight)
    until(s"the replica seeing c's slot served by $to") {
      at(replica)(cluster.slots).exists(_.slots.exists { case (range, info) =>
        range.from.value <= 7365 && range.to.value >= 7365 && info.primary.port == to
      })
    }
  }

  test("a shard channel's subscription opened on a primary that doesn't serve its slot follows MOVED to the one that does") {
    assume(shards, "no shard channels")
    ready
    val read = RedisSubscriber[IO].to("127.0.0.1", p, laserdisc.redis_7_0.ssubscribe[String](channel)).use { messages =>
      messages.take(1).compile.toList.start.flatMap(reading => IO.sleep(300.millis) >> publish("x") >> reading.joinWithNever)
    }
    assertEquals(read.timeout(10.seconds).unsafeRunSync()(using runtime), List(Right(protocol.Feed.ShardMessage(Key("c"), "x"))))
  }

  test("a subscriber resubscribing follows a shard channel whose slot the cluster moved, saying so in its stream") {
    assume(shards, "no shard channels")
    ready
    send(del("c"))
    val subscribing = RedisSubscriber[IO].resubscribing.to("127.0.0.1", p, laserdisc.redis_7_0.ssubscribe[String](channel))
    val read        = subscribing.use { messages =>
      messages.take(2).compile.toList.start.flatMap { reading =>
        IO.sleep(300.millis) >> IO(moveSlotOfC(toThird = true)) >> IO.sleep(1.second) >> publish("y") >> reading.joinWithNever
      }
    }
    val result = read.timeout(15.seconds).attempt.unsafeRunSync()(using runtime)
    moveSlotOfC(toThird = false)
    result match {
      case Right(List(Left(protocol.Feed.Unreadable(moved, _)), message)) =>
        assertEquals(moved, ShardChannelMoved("c"))
        assertEquals(message, Right(protocol.Feed.ShardMessage(Key("c"), "y")))
      case other => fail(s"expected the move then y, got $other")
    }
  }

  // how many GETs the replica has run, as INFO commandstats says, none before the first
  private def getsOnReplica: Long =
    at(replica)(info(servertypes.info.commandstats)).fold(
      e => fail(e.getMessage),
      _.sections
        .get(protocol.ServerP.InfoSection.commandstats)
        .flatMap(_.get[String]("cmdstat_get").toOption)
        .flatMap(_.split(',').collectFirst { case calls if calls.startsWith("calls=") => calls.drop(6).toLong })
        .getOrElse(0L)
    )

  test("with ReadFrom.Replica, a client reads a key from the replica of the primary that serves its slot") {
    ready
    replicating(replica, ports(2))
    assertEquals(send(set("foo", "replicated")), Right(OK))
    val before = getsOnReplica
    // the replica may not have the key yet, so it's read until it does
    val reads = LiveServers.connector
      .to("127.0.0.1", p, cluster = ClusterMode.Detect(readFrom = ReadFrom.Replica))
      .use { reading =>
        def read(count: Int): IO[Int] =
          reading.send(get[String]("foo")).flatMap {
            case Right(Some("replicated")) => IO.pure(count)
            case _ if count < 50           => IO.sleep(100.millis) >> read(count + 1)
            case other                     => IO(fail(s"never read the key from the replica: $other"))
          }
        read(1)
      }
      .unsafeRunSync()(using runtime)
    assertEquals(getsOnReplica - before, reads.toLong)
  }

  test("a client of one node sends to it as it is, so a primary that doesn't serve a key's slot says where it's served") {
    ready
    val moved = client.node(RedisAddress("127.0.0.1", ports.head)).send(get[String]("foo")).unsafeRunSync()(using runtime)
    assertEquals(moved.left.map(_.getMessage), Left(s"MOVED 12182 127.0.0.1:${ports(2).value}"))
  }

  test("a client opened as on a server on its own sends to the node it's connected to, which says where a key is served") {
    ready
    val moved = LiveServers.connector
      .to("127.0.0.1", p, cluster = ClusterMode.Standalone)
      .use(_.send(set("foo", "bar")))
      .unsafeRunSync()(using runtime)
    assertEquals(moved.fold(_.getMessage, ok => fail(s"the first primary stored foo: $ok")), s"MOVED 12182 127.0.0.1:${ports(2).value}")
  }

  test("the keys found for a command are those COMMAND GETKEYS says, or the first of them") {
    ready
    val samples = List(
      "GET a",
      "MSET a 1 b 2",
      "DEL a b c",
      "EVAL x 2 a b c",
      "ZUNIONSTORE d 2 a b WEIGHTS 1 2",
      "XREAD COUNT 1 STREAMS a b 0 0",
      "OBJECT ENCODING a",
      "SORT a BY w GET g",
      "MIGRATE h 1 k 0 5",
      "GEORADIUS a 0 0 1 km STORE b",
      "BITOP AND d a b",
      "LMPOP 2 a b LEFT",
      "SINTERCARD 2 a b",
      "XINFO STREAM a",
      "MEMORY USAGE a",
      "RENAME a b",
      "PFMERGE d a b"
    )
    def raw(words: List[String]) = send(Protocol(words.head, words.tail).as(using protocol.RESPRead.raw))
    samples.map(_.split(' ').toList).foreach { words =>
      val info = raw(List("COMMAND", "INFO", words.head)).fold(e => fail(e.getMessage), identity)
      protocol.Routing.commands(info, if (LiveServers.resp3) RESPVersion.RESP3 else RESPVersion.RESP2) match {
        case Right(Seq(Some(command))) =>
          val keys = raw("COMMAND" :: "GETKEYS" :: words).toOption.collect { case Arr(ks) => ks.collect { case Bulk(k) => k } }
          command.keys(words.map(Bulk(_)).toIndexedSeq) match {
            case protocol.Routing.Keys.All(found) => assertEquals(Some(found.map(_.value)), keys, words)
            case protocol.Routing.Keys.First(key) => assertEquals(Some(key.value), keys.flatMap(_.headOption), words)
            case protocol.Routing.Keys.Empty      => assert(keys.forall(_.isEmpty), s"$words has keys $keys")
            case protocol.Routing.Keys.AskServer  => ()
          }
        case Right(_)    => () // not a command of this server
        case Left(error) => fail(s"COMMAND INFO ${words.head} wasn't read: ${error.getMessage}")
      }
    }
  }

  test("a client goes on with a key's commands on the replica that took over from its primary, once the primary failed") {
    ready
    replicating(replica, ports(2))
    servedBy(ports(2))
    val (own, close)          = LiveServers.connector.to("127.0.0.1", p).allocated.unsafeRunSync()(using runtime)
    def sent[A](io: IO[A]): A = io.unsafeRunSync()(using runtime)
    try {
      assertEquals(sent(own.send(set("foo", "x"))), Right(OK))
      assertEquals(sent(own.node(RedisAddress("127.0.0.1", ports(2))).send(server.wait(1, 5000L))), Right(NonNegInt(1)))
      // the third stops without answering, and its replica takes over at once, rather than once the cluster finds it failed, and without
      // the primaries' votes, which they don't give again for a while
      at(ports(2))(shutdown(protocol.ServerP.ShutdownFlag.nosave))
      assertEquals(at(replica)(cluster.failover(cluster.clustertypes.ClusterFailoverMode.takeover)), Right(OK))
      // well before the third is back, when it would say MOVED to a client that hadn't read the slots again
      until("read foo on the replica that took over", attempts = 50)(sent(own.send(get[String]("foo"))) == Right(Some("x")))
      assertEquals(sent(own.primaries), ports.take(2).map(RedisAddress("127.0.0.1", _)) :+ RedisAddress("127.0.0.1", replica))
    } finally {
      sent(own.send(del("foo")).attempt >> close)
      // the third, started again, follows the replica that took over, and takes over from it again
      replicating(ports(2), replica)
      assertEquals(at(ports(2))(cluster.failover(cluster.clustertypes.ClusterFailoverMode.takeover)), Right(OK))
      replicating(replica, ports(2))
      servedBy(ports(2))
    }
  }

  test("a subscriber resubscribing goes on with a shard channel on the replica that took over from its primary, once the primary failed") {
    assume(shards, "no shard channels")
    ready
    replicating(replica, ports(2))
    servedBy(ports(2))
    send(del("c"))
    // c's slot goes to the third, whose replica takes it over
    moveSlotOfC(toThird = true)
    val subscribing = RedisSubscriber[IO].resubscribing.to("127.0.0.1", p, laserdisc.redis_7_0.ssubscribe[String](channel))
    // published until a subscriber gets it, as the replica takes the subscription once it has taken over
    lazy val publishing: IO[Unit] =
      IO(send(laserdisc.redis_7_0.spublish("c", "z"))).flatMap {
        case Right(n) if n.value > 0 => IO.unit
        case _                       => IO.sleep(200.millis) >> publishing
      }
    val read = subscribing.use { messages =>
      messages.take(2).compile.toList.start.flatMap { reading =>
        // the third stops without answering, and its replica takes over at once, as in the client's test
        IO.sleep(300.millis) >> IO(at(ports(2))(shutdown(protocol.ServerP.ShutdownFlag.nosave))) >>
          IO(at(replica)(cluster.failover(cluster.clustertypes.ClusterFailoverMode.takeover))) >> publishing >> reading.joinWithNever
      }
    }
    try
      read.timeout(30.seconds).attempt.unsafeRunSync()(using runtime) match {
        case Right(List(Left(protocol.Feed.Unreadable(SubscriptionInterrupted(_), protocol.NullReply)), message)) =>
          assertEquals(message, Right(protocol.Feed.ShardMessage(Key("c"), "z")))
        case other => fail(s"expected the interruption then z, got $other")
      }
    finally {
      // the third, started again, follows the replica that took over, and takes over from it again, giving c's slot back to the second
      replicating(ports(2), replica)
      assertEquals(at(ports(2))(cluster.failover(cluster.clustertypes.ClusterFailoverMode.takeover)), Right(OK))
      replicating(replica, ports(2))
      servedBy(ports(2))
      moveSlotOfC(toThird = false)
    }
  }
}
