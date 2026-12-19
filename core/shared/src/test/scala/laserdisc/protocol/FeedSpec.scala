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
package protocol

import scodec.bits.*

final class FeedSpec extends BaseSpec with PublishShardP with MonitorP {
  import Feed.{Message, MonitorEvent, PatternMessage, ShardMessage}

  private def bulks(ss: String*): Arr = Arr(ss.map(Bulk(_)).toList)
  private val keys                    = OneOrMoreKeys.unsafeFrom(List(Key("a"), Key("b")))

  test("A subscribe feed sends the channels, waits for each, and reads messages as the type asked for") {
    val feed = subscribe[Int](keys)
    assertEquals(feed.command, bulks("SUBSCRIBE", "a", "b"))
    assertEquals(feed.confirmations, Set("a", "b"))
    assertEquals(feed.confirmed(Arr(Bulk("subscribe"), Bulk("a"), Num(1L))), Some("a"))
    assertEquals(feed.confirmed(bulks("message", "a", "1")), None)
    assertEquals(feed.message(bulks("message", "a", "1")), Some(Message(Key("a"), 1)))
    assertEquals(feed.message(Arr(Bulk("subscribe"), Bulk("a"), Num(1L))), None)
    assert(feed.message(bulks("message", "a", "x")).isLeft)
    assert(feed.message(bulks("smessage", "a", "1")).isLeft)
    assertLeftEquals(feed.message(Err("boom")), Err("boom"))
  }

  test("A message that can't be read is handed over with why and as it arrived, and only the server's error is a failure") {
    val feed       = subscribe[Int](keys)
    val notAnInt   = bulks("message", "a", "x")
    val noChannel  = bulks("message", "", "1")
    val unreadable = (resp: RESP) => feed.received(resp).toOption.flatten.flatMap(_.left.toOption).map(_.message)
    assertEquals(feed.received(bulks("message", "a", "1")), Some(Right(Message(Key("a"), 1))))
    assertEquals(feed.received(Arr(Bulk("subscribe"), Bulk("a"), Num(1L))), None)
    assertEquals(unreadable(notAnInt), Some(notAnInt))
    assertEquals(unreadable(noChannel), Some(noChannel))
    assertLeftEquals(feed.received(Err("boom")), Err("boom"))
  }

  test("A subscribe feed keeps the bytes of a message") {
    val payload = Bulk(hex"f5c30301ff")
    assertEquals(subscribe[Bulk](keys).message(Arr(Bulk("message"), Bulk("a"), payload)), Some(Message(Key("a"), payload)))
  }

  test("A psubscribe feed sends the patterns, and reads the pattern and channel of each message") {
    val feed = psubscribe[String](OneOrMore.unsafeFrom(List(GlobPattern("a*"))))
    assertEquals(feed.command, bulks("PSUBSCRIBE", "a*"))
    assertEquals(feed.confirmed(Arr(Bulk("psubscribe"), Bulk("a*"), Num(1L))), Some("a*"))
    assertEquals(feed.message(bulks("pmessage", "a*", "ab", "m")), Some(PatternMessage(GlobPattern("a*"), Key("ab"), "m")))
    assert(feed.message(bulks("pmessage", "z*", "ab", "m")).isLeft)
  }

  test("A psubscribe feed refuses a channel that isn't UTF-8, which another client can publish to, as its text would be another's") {
    val feed    = psubscribe[String](OneOrMore.unsafeFrom(List(GlobPattern("a*"))))
    val channel = Bulk(hex"61ff")
    val read    = feed.message(Arr(Bulk("pmessage"), Bulk("a*"), channel, Bulk("m")))
    assert(read.left.exists(_.getMessage.contains("isn't valid UTF-8")), read.toString)
  }

  test("An ssubscribe feed sends the channels, and reads each message") {
    val feed = ssubscribe[String](keys)
    assertEquals(feed.command, bulks("SSUBSCRIBE", "a", "b"))
    assertEquals(feed.confirmed(Arr(Bulk("ssubscribe"), Bulk("a"), Num(1L))), Some("a"))
    assertEquals(feed.message(bulks("smessage", "a", "m")), Some(ShardMessage(Key("a"), "m")))
  }

  test("The monitor feed reads each server's line, and what's escaped in it") {
    assertEquals(monitor.command, bulks("MONITOR"))
    assertEquals(monitor.confirmed(Str("OK")), Some("OK"))
    assertEquals(
      monitor.message(Str("""1793945914.511813 [0 172.17.0.1:52012] "SET" "k" "1"""")),
      Some(MonitorEvent(BigDecimal("1793945914.511813"), NonNegInt(0), "172.17.0.1:52012", Seq("SET", "k", "1")))
    )
    assertEquals(
      monitor.message(Str("""1794324808.229333 [0 [::1]:35078] "SET" "k6" "v"""")),
      Some(MonitorEvent(BigDecimal("1794324808.229333"), NonNegInt(0), "[::1]:35078", Seq("SET", "k6", "v")))
    )
    assertEquals(
      monitor.message(Str("""1793945915.2341746 [3 lua] "get" "k"""")),
      Some(MonitorEvent(BigDecimal("1793945915.2341746"), NonNegInt(3), "lua", Seq("get", "k")))
    )
    assertEquals(
      Feed.monitorArguments("\"a \\\"b\\\" c\" \"d\\\\e\" \"f\\ng\\r\\t\" \"\\xc3\\xa9\" "),
      Some(List("a \"b\" c", "d\\e", "f\ng\r\t", "\u00e9"))
    )
    assertEquals(Feed.monitorArguments("\"not closed"), None)
    assertEquals(Feed.monitorArguments("not quoted"), None)
    assert(monitor.message(Str("something else")).isLeft)
  }

  test("The invalidations feed reads the keys of a notice, or that all of them changed") {
    val feed = redis_6_2.client.invalidations
    assertEquals(feed.command, bulks("SUBSCRIBE", "__redis__:invalidate"))
    assertEquals(feed.confirmed(Arr(Bulk("subscribe"), Bulk("__redis__:invalidate"), Num(1L))), Some("__redis__:invalidate"))
    assertEquals(
      feed.message(Arr(Bulk("message"), Bulk("__redis__:invalidate"), bulks("a", "b"))),
      Some(Feed.Invalidation.Keys(Seq(Key("a"), Key("b"))): Feed.Invalidation)
    )
    assertEquals(
      feed.message(Arr(Bulk("message"), Bulk("__redis__:invalidate"), NullBulk)),
      Some(Feed.Invalidation.Everything: Feed.Invalidation)
    )
    assert(feed.message(Arr(Bulk("message"), Bulk("other"), NullBulk)).isLeft)
    assert(feed.message(Arr(Bulk("message"), Bulk("__redis__:invalidate"), Arr(Num(1L)))).isLeft)
  }

  test("Each feed skips its own confirmations, and the invalidations feed what's on another channel") {
    assertEquals(
      psubscribe[String](OneOrMore.unsafeFrom(List(GlobPattern("a*")))).message(Arr(Bulk("psubscribe"), Bulk("a*"), Num(1L))),
      None
    )
    val shard = ssubscribe[String](keys)
    assertEquals(shard.message(Arr(Bulk("ssubscribe"), Bulk("a"), Num(1L))), None)
    assert(shard.message(bulks("message", "a", "m")).isLeft)
    val invalidations = redis_6_2.client.invalidations
    assertEquals(invalidations.message(Arr(Bulk("subscribe"), Bulk("__redis__:invalidate"), Num(1L))), None)
    assertEquals(monitor.confirmed(Str("QUEUED")), None)
    assertEquals(monitor.message(Str("OK")), None)
  }

  test("A reader that throws makes the message unreadable, not the stream fail") {
    val boom                               = new IllegalStateException("boom")
    implicit val throwing: Read[Bulk, Int] = Read.infallible(_ => throw boom)
    val message                            = bulks("message", "a", "1")
    assertEquals(subscribe[Int](keys).received(message), Some(Left(Feed.Unreadable(boom, message))))
  }

  test("A PONG on a subscribed connection is told apart from a message") {
    assert(Feed.isPong(bulks("pong", "")))
    assert(!Feed.isPong(bulks("pong", "x")))
    assert(!Feed.isPong(Str("PONG")))
  }

  test("A tracking notice under RESP3 reads its keys, or that all of them changed, and leaves other pushes alone") {
    val everything: Option[Either[Feed.Unreadable, Feed.Invalidation]] = Some(Right(Feed.Invalidation.Everything))
    assertEquals(Feed.invalidation(Push(List(Bulk("invalidate"), NullReply))), everything)
    assertEquals(Feed.invalidation(Push(List(Bulk("invalidate"), NullBulk))), everything)
    assertEquals(Feed.invalidation(Push(List(Bulk("invalidate"), NilArr))), everything)
    assertEquals(
      Feed.invalidation(Push(List(Bulk("invalidate"), bulks("a", "b")))),
      Some(Right(Feed.Invalidation.Keys(Seq(Key("a"), Key("b")))))
    )
    val numberKey = Push(List(Bulk("invalidate"), Arr(Num(1L))))
    assertEquals(Feed.invalidation(numberKey).flatMap(_.left.toOption).map(_.message), Some(numberKey))
    val noKeys = Push(List(Bulk("invalidate"), Num(1L)))
    assertEquals(Feed.invalidation(noKeys).flatMap(_.left.toOption).map(_.message), Some(noKeys))
    assertEquals(Feed.invalidation(Push(List(Bulk("message"), Bulk("c"), Bulk("m")))), None)
  }

  test("The monitor feed reads a bell and a backspace in an argument, and refuses a line whose arguments aren't quoted") {
    assertEquals(Feed.monitorArguments("\"\\a\\b\""), Some(List("\u0007\b")))
    assert(monitor.message(Str("""1793945914.511813 [0 172.17.0.1:52012] SET k 1""")).isLeft)
  }

  test("A cached command sends CLIENT CACHING right before it, and its result is the command's, or CLIENT CACHING's refusal") {
    import laserdisc.redis_6_2.CachedOps
    val read = redis_6_2.get[String](Key("a")).cached
    assertEquals(read.frames, Seq(bulks("CLIENT", "CACHING", "YES"), bulks("GET", "a")))
    assertEquals(redis_6_2.get[String](Key("a")).notCached.frames.head, bulks("CLIENT", "CACHING", "NO"))
    assertEquals(read.decodeReplies(Seq(Str("OK"), Bulk("v"))), Some("v"))
    assertEquals(read.decodeReplies(Seq(Str("OK"), NullBulk)), Option.empty[String])
    assertLeftEquals(read.decodeReplies(Seq(Err("ERR no tracking"), Bulk("v"))), Err("ERR no tracking"))
    assertEquals(read.map(_.map(_.length)).decodeReplies(Seq(Str("OK"), Bulk("abc"))), Some(3))
    // sent across slots, each part has its own CLIENT CACHING, as it applies only to the command after it
    val across = redis_6_2.mget[String, String](Key("b"), Key("foo")).acrossSlots.notCached
    assertEquals(across.inParts.map(_.parts.size), Some(2))
    across.inParts.toList.flatMap(_.parts).foreach { case (_, _, part) =>
      assertEquals(across.asPart(part).frames, Seq(bulks("CLIENT", "CACHING", "NO"), part.encode))
    }
    // after an ASK, both go in a transaction, as ASKING lets in only the command after it
    assertEquals(
      read.cachedInTransaction.map(_.frames),
      Some(Seq(bulks("MULTI"), bulks("CLIENT", "CACHING", "YES"), bulks("GET", "a"), bulks("EXEC")))
    )
  }

  test("A cached command sent in a transaction fails with CLIENT CACHING's refusal, which comes only once EXEC runs it") {
    import laserdisc.redis_6_2.CachedOps
    val queued  = Seq(Str("OK"), Str("QUEUED"), Str("QUEUED"))
    val refusal = Err("ERR CLIENT CACHING can be called only when the client is in tracking mode with OPTIN or OPTOUT mode enabled")
    List(redis_6_2.get[String](Key("a")).cached, redis_6_2.get[String](Key("a")).notCached).foreach { cached =>
      val inTransaction = cached.cachedInTransaction.getOrElse(fail("not in a transaction"))
      assertEquals(inTransaction.decodeReplies(queued :+ Arr(Str("OK"), Bulk("v"))), Some("v"))
      assertLeftEquals(inTransaction.decodeReplies(queued :+ Arr(refusal, Bulk("v"))), refusal)
      assertLeftEquals(inTransaction.decodeReplies(queued :+ Arr(Str("OK"), Err("WRONGTYPE no"))), Err("WRONGTYPE no"))
      assertLeftEquals(inTransaction.decodeReplies(queued :+ Arr(refusal, Err("WRONGTYPE no"))), refusal)
    }
  }

  test("CLIENT TRACKING sends its options, and CLIENT TRACKINGINFO and GETREDIR read where the notices go") {
    val c  = redis_6_2.client
    val o  = redis_6_2.servertypes.trackingOptions
    val id = NonNegLong(5L)
    assertEquals(c.tracking(o.redirect(id)).encode, bulks("CLIENT", "TRACKING", "ON", "REDIRECT", "5"))
    assertEquals(
      c.tracking(o.redirect(id).bcast.prefix(Key("a")).prefix(Key("b")).noloop).encode,
      bulks("CLIENT", "TRACKING", "ON", "REDIRECT", "5", "BCAST", "PREFIX", "a", "PREFIX", "b", "NOLOOP")
    )
    assertEquals(c.tracking(o.redirect(id).optin).encode, bulks("CLIENT", "TRACKING", "ON", "REDIRECT", "5", "OPTIN"))
    assertEquals(c.tracking(o.redirect(id).optout).encode, bulks("CLIENT", "TRACKING", "ON", "REDIRECT", "5", "OPTOUT"))
    assertEquals(c.trackingoff.encode, bulks("CLIENT", "TRACKING", "OFF"))
    assertEquals(c.getredir.decodeRESP2(Num(-1L)), None)
    assertEquals(c.getredir.decodeRESP2(Num(0L)), None)
    assertEquals(c.getredir.decodeRESP2(Num(5L)), Some(id))
    assertEquals(
      c.trackinginfo.decodeRESP2(Arr(Bulk("flags"), bulks("on", "bcast"), Bulk("redirect"), Num(5L), Bulk("prefixes"), bulks("a"))),
      ServerP.TrackingInfo(Seq("on", "bcast"), Some(id), Seq("a"))
    )
    assertEquals(
      c.trackinginfo.decodeRESP2(Arr(Bulk("flags"), bulks("off"), Bulk("redirect"), Num(-1L), Bulk("prefixes"), Arr(Nil))).map(_.redirect),
      None
    )
  }

  test("HELLO asks for protocol 2, naming the connection, and reads what each server sends") {
    val h = redis_6_2
    assertEquals(h.hello.encode, bulks("HELLO", "2"))
    assertEquals(h.hello(ConnectionName("n")).encode, bulks("HELLO", "2", "SETNAME", "n"))
    def fields(extra: RESP*) =
      Arr(
        List[RESP](Bulk("server"), Bulk("redis"), Bulk("version"), Bulk("7.4.0"), Bulk("proto"), Num(2L), Bulk("id"), Num(1L)) ++
          List[RESP](Bulk("mode"), Bulk("standalone"), Bulk("role"), Bulk("master")) ++ extra
      )
    // Dragonfly sends no modules, and Redis and Valkey always do, with each module's path and arguments from Redis 7.0
    assertEquals(
      dragonfly_2_0.hello.decodeRESP2(fields(Bulk("dragonfly_version"), Bulk("df-v2.0.2"))),
      ServerInspection.HelloOfCore("redis", "7.4.0", 2L, NonNegLong(1L), "standalone", "master", Map("dragonfly_version" -> "df-v2.0.2"))
    )
    assert(h.hello.decodeRESP2(fields(Bulk("dragonfly_version"), Bulk("df-v2.0.2"))).isLeft)
    val module = Arr(Bulk("name"), Bulk("m"), Bulk("ver"), Num(1L), Bulk("path"), Bulk("/m"), Bulk("args"), Arr(Nil))
    assertEquals(h.hello.decodeRESP2(fields(Bulk("modules"), Arr(module))).map(_.modules), Seq(ServerInspection.ModuleInfoOf6_2("m", 1L)))
    assertEquals(
      redis_7_0.hello.decodeRESP2(fields(Bulk("modules"), Arr(module))).map(_.modules),
      Seq(ServerInspection.ModuleInfoOf7_0("m", 1L, "/m", Nil))
    )
    assertEquals(redis_7_0.connection.hello.decodeRESP2(fields(Bulk("modules"), Arr(Nil))).map(_.modules), Nil)
    assert(compileErrors("dragonfly_2_0.hello.decodeRESP2(fields()).map(_.modules)").nonEmpty)
  }
}
