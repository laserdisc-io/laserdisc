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

import laserdisc.protocol.Routing.Keys
import laserdisc.protocol.ServerInspection.*
import org.scalacheck.Arbitrary.arbitrary
import org.scalacheck.Gen
import org.scalacheck.Prop.forAll
import scodec.bits.{ByteVector, crc}

// key specifications as Redis 8.10 says them in COMMAND INFO, and first and last keys as KeyDB 6.3 and Dragonfly 2.0 do
final class RoutingSpec extends BaseSpec {
  private def words(ws: String*): IndexedSeq[Bulk] = ws.map(Bulk(_)).toIndexedSeq
  private def bulks(ws: String*): List[Bulk]       = ws.map(Bulk(_)).toList

  private def spec(begin: BeginSearch, find: FindKeys, flags: String*): KeySpecification = KeySpecification(None, flags, begin, find)
  private def at(index: Int): BeginSearch                                                = BeginSearch.Index(index)
  private def range(last: Int, step: Int = 1, limit: Int = 0): FindKeys                  = FindKeys.Range(last, step, limit)

  private def info7(name: String, specs: KeySpecification*): CommandInfo7_0 =
    CommandInfoOf7_0(name, -2, Nil, 0, 0, 0, Nil, Nil, specs, Nil)
  private def info6(name: String, first: Int, last: Int, step: Int, flags: String*): CommandInfo6_2 =
    CommandInfoOf6_2(name, -2, flags, first, last, step, Nil)

  // keys of any bytes, with braces often enough that tags of every kind come up: none, empty, unclosed, several
  private val brace: Gen[Byte]          = Gen.oneOf('{'.toByte, '}'.toByte)
  private val keyBytes: Gen[ByteVector] =
    Gen.listOf(Gen.frequency(6 -> arbitrary[Byte], 1 -> brace)).map(ByteVector(_))
  private def without(c: Char): Gen[ByteVector] = keyBytes.map(_.toArray.filter(_ != c.toByte)).map(ByteVector(_))

  // Redis Cluster's CRC16 as scodec computes it, and the slot as the cluster specification says, step by step
  private val crc16                           = crc(ByteVector(0x10, 0x21).bits, ByteVector(0, 0).bits, false, false, ByteVector(0, 0).bits)
  private def specified(key: ByteVector): Int = {
    val bytes = key.toArray
    val open  = bytes.indexOf('{'.toByte)
    val close = if (open < 0) -1 else bytes.indexOf('}'.toByte, open + 1)
    val tag   = if (open < 0 || close < 0 || close == open + 1) key else key.slice(open.toLong + 1, close.toLong)
    crc16(tag.bits).toInt(signed = false) % Routing.Slots
  }

  property("a key's slot is the one the cluster specification says, with scodec's CRC16, whatever its bytes and braces") {
    forAll(keyBytes)(key => assertEquals(Routing.slot(key), specified(key)))
  }

  property("keys with the same tag share a slot, the tag's own, whatever comes before the first { and after the tag's }") {
    forAll(without('{'), without('}').suchThat(_.nonEmpty), keyBytes) { (before, tag, after) =>
      val open  = ByteVector('{'.toByte)
      val close = ByteVector('}'.toByte)
      assertEquals(Routing.slot(before ++ open ++ tag ++ close ++ after), Routing.slot(tag))
    }
  }

  test("a key's slot is the CRC16 of its bytes, or of its tag, as CLUSTER KEYSLOT says on Redis and Dragonfly") {
    List(
      "123456789"            -> 12739,
      "foo"                  -> 12182,
      "{user1000}.following" -> 3443,
      "user1000"             -> 3443,
      "foo{}{bar}"           -> 8363,
      "foo{{bar}}zap"        -> 4015,
      "{bar"                 -> 4015,
      "foo{bar}{zap}"        -> 5061,
      "{bar}}"               -> 5061,
      "bar"                  -> 5061,
      "ключ"                 -> 10303,
      ""                     -> 0
    ).foreach { case (key, slot) => assertEquals(Routing.slot(Bulk(key).bytes), slot, key) }
  }

  test("a command's keys are found by its key specifications: at a position, up to the end by a step, or by a count") {
    val get   = info7("get", spec(at(1), range(0)))
    val mset  = info7("mset", spec(at(1), range(-1, step = 2)))
    val lmpop = info7("lmpop", spec(at(1), FindKeys.KeyNum(0, 1, 1)))
    val eval  = info7("eval", spec(at(2), FindKeys.KeyNum(0, 1, 1)))
    assertEquals(Routing.keys(get, words("GET", "a")), Keys.All(bulks("a")))
    assertEquals(Routing.keys(mset, words("MSET", "a", "1", "b", "2")), Keys.All(bulks("a", "b")))
    assertEquals(Routing.keys(lmpop, words("LMPOP", "2", "a", "b", "LEFT", "COUNT", "3")), Keys.All(bulks("a", "b")))
    assertEquals(Routing.keys(eval, words("EVAL", "return 1", "2", "a", "b", "c")), Keys.All(bulks("a", "b")))
  }

  test("a command with several key specifications has the keys of all of them, in their order") {
    val zunionstore = info7("zunionstore", spec(at(1), range(0)), spec(at(2), FindKeys.KeyNum(0, 1, 1)))
    assertEquals(Routing.keys(zunionstore, words("ZUNIONSTORE", "d", "2", "a", "b", "WEIGHTS", "1", "2")), Keys.All(bulks("d", "a", "b")))
  }

  test("a key specification after a keyword finds the keyword looking forwards, or backwards from the end") {
    val xread = info7("xread", spec(BeginSearch.Keyword("STREAMS", 1), range(-1, limit = 2)))
    val atEnd = info7("atend", spec(BeginSearch.Keyword("KEYS", -2), range(-1)))
    val read  = words("XREAD", "COUNT", "1", "streams", "a", "b", "0", "0")
    assertEquals(Routing.keys(xread, read), Keys.All(bulks("a", "b")))
    assertEquals(Routing.keys(atEnd, words("ATEND", "KEYS", "x", "KEYS", "a", "b")), Keys.All(bulks("a", "b")))
    assertEquals(Routing.keys(atEnd, words("ATEND", "x", "KEYS")), Keys.Empty)
    assertEquals(Routing.keys(xread, words("XREAD", "COUNT", "1")), Keys.Empty)
  }

  test("a subcommand's keys are found by its own key specifications") {
    val encoding = CommandInfoOf7_0("object|encoding", 3, Nil, 2, 2, 1, Nil, Nil, List(spec(at(2), range(0))), Nil)
    val help     = CommandInfoOf7_0("object|help", 2, Nil, 0, 0, 0, Nil, Nil, Nil, Nil)
    val obj      = CommandInfoOf7_0("object", -2, Nil, 0, 0, 0, Nil, Nil, Nil, List(help, encoding))
    assertEquals(Routing.keys(obj, words("OBJECT", "ENCODING", "a")), Keys.All(bulks("a")))
    assertEquals(Routing.keys(obj, words("OBJECT", "HELP")), Keys.Empty)
    assertEquals(Routing.keys(obj, words("OBJECT")), Keys.Empty)
  }

  test("a command with no keys, or none in this use of it, can go to any node") {
    val eval = info7("eval", spec(at(2), FindKeys.KeyNum(0, 1, 1)))
    assertEquals(Routing.keys(info7("ping"), words("PING")), Keys.Empty)
    assertEquals(Routing.keys(eval, words("EVAL", "return 1", "0")), Keys.Empty)
    assertEquals(Routing.keys(eval, words("EVAL", "return 1", "x")), Keys.Empty)
    assertEquals(Routing.keys(eval, words("EVAL", "return 1", "-1", "a")), Keys.Empty)
    assertEquals(Routing.keys(eval, words("EVAL", "return 1")), Keys.Empty)
  }

  test("an incomplete or unknown key specification gives only the first key found, or asks the server when none is") {
    val georadius = info7(
      "georadius",
      spec(at(1), range(0)),
      spec(BeginSearch.Keyword("STORE", 6), range(0), "OW", "incomplete")
    )
    val migrate = info7("migrate", spec(at(3), range(0)), spec(BeginSearch.Keyword("KEYS", -2), range(-1), "incomplete"))
    val sort    = info7("sort", spec(at(1), range(0)), spec(BeginSearch.Unknown, FindKeys.Unknown))
    val other   = info7("other", spec(at(1), FindKeys.Unknown))
    assertEquals(Routing.keys(georadius, words("GEORADIUS", "a", "0", "0", "1", "km", "STORE", "b")), Keys.First(Bulk("a")))
    assertEquals(Routing.keys(sort, words("SORT", "a", "BY", "w_*")), Keys.First(Bulk("a")))
    assertEquals(Routing.keys(migrate, words("MIGRATE", "h", "1", "k", "0", "5")), Keys.First(Bulk("k")))
    assertEquals(Routing.keys(migrate, words("MIGRATE", "h", "1", "", "0", "5", "KEYS", "a", "b")), Keys.First(Bulk("")))
    assertEquals(Routing.keys(other, words("OTHER", "a")), Keys.AskServer)
  }

  test(
    "without key specifications, as on KeyDB, a command's keys are its first to last key by its step, and its moving keys need the server"
  ) {
    val mset  = info6("mset", 1, -1, 2)
    val xread = info6("xread", 0, 0, 0, "readonly", "movablekeys")
    assertEquals(Routing.keys(mset, words("MSET", "a", "1", "b", "2"), trusted = true), Keys.All(bulks("a", "b")))
    assertEquals(Routing.keys(xread, words("XREAD", "STREAMS", "a", "0"), trusted = true), Keys.AskServer)
    assertEquals(Routing.keys(info6("ping", 0, 0, 0), words("PING"), trusted = true), Keys.Empty)
    val module = CommandInfoOf7_0("module.command", -2, List("movablekeys"), 0, 0, 0, Nil, Nil, Nil, Nil)
    assertEquals(Routing.keys(module, words("MODULE.COMMAND", "a")), Keys.AskServer)
  }

  test("a server whose first and last keys can be wrong, as Dragonfly's, gives only the first key found") {
    val eval = info6("EVAL", 3, 3, 1, "SLOW", "noscript")
    val mset = info6("MSET", 1, -1, 2)
    assertEquals(Routing.keys(eval, words("EVAL", "return 1", "2", "a", "b"), trusted = false), Keys.First(Bulk("a")))
    assertEquals(Routing.keys(eval, words("EVAL", "return 1", "0"), trusted = false), Keys.Empty)
    assertEquals(Routing.keys(mset, words("MSET", "a", "1", "b", "2"), trusted = false), Keys.First(Bulk("a")))
  }

  // COMMAND INFO replies under RESP2, as each server sends them
  private def strs(ws: String*): Arr = Arr(ws.map(Str(_)).toList)
  private val getRedis7              = Arr(
    Bulk("get"),
    Num(2L),
    strs("readonly", "fast"),
    Num(1L),
    Num(1L),
    Num(1L),
    strs("@read"),
    Arr(Nil),
    Arr(
      Arr(
        Bulk("flags"),
        strs("RO"),
        Bulk("begin_search"),
        Arr(Bulk("type"), Bulk("index"), Bulk("spec"), Arr(Bulk("index"), Num(1L))),
        Bulk("find_keys"),
        Arr(Bulk("type"), Bulk("range"), Bulk("spec"), Arr(Bulk("lastkey"), Num(0L), Bulk("keystep"), Num(1L), Bulk("limit"), Num(0L)))
      )
    ),
    Arr(Nil)
  )
  private val msetKeyDb     = Arr(Bulk("mset"), Num(-3L), strs("write"), Num(1L), Num(-1L), Num(2L), strs("@write"))
  private val msetDragonfly = Arr(Str("MSET"), Num(-3L), strs("write"), Num(1L), Num(-1L), Num(2L), strs("@WRITE"))

  test("COMMAND INFO is read as each server sends it, with key specifications, or first and last keys, trusted unless from Dragonfly") {
    def found(reply: RESP, ws: IndexedSeq[Bulk]): List[Option[Keys]] =
      Routing.commands(reply, RESPVersion.RESP2).fold(e => fail(e.getMessage), _.toList.map(_.map(_.keys(ws))))
    val mset = words("MSET", "a", "1", "b", "2")
    assertEquals(found(Arr(getRedis7, NullBulk), words("GET", "a")), List(Some(Keys.All(bulks("a"))), None))
    assertEquals(found(Arr(msetKeyDb), mset), List(Some(Keys.All(bulks("a", "b")))))
    assertEquals(found(Arr(msetDragonfly), mset), List(Some(Keys.First(Bulk("a")))))
  }

  test("a COMMAND INFO reply no server sends, or under the other protocol, isn't read") {
    assert(Routing.commands(Arr(Num(1L) :: Nil), RESPVersion.RESP2).isLeft)
    assert(Routing.commands(Arr(msetKeyDb), RESPVersion.RESP3).isLeft)
    assert(Routing.commands(Err("ERR unknown"), RESPVersion.RESP2).isLeft)
  }

  // a command with no keys as Redis 7 says it, with its tips and subcommands
  private def keyless(name: String, tips: List[String], subcommands: Arr*): Arr =
    Arr(
      Bulk(name),
      Num(-1L),
      strs(),
      Num(0L),
      Num(0L),
      Num(0L),
      strs("@slow"),
      Arr(tips.map(Bulk(_))),
      Arr(Nil),
      Arr(subcommands.toList)
    )

  test("a command is meant for every node when the server's request policy says so, but for PING, INFO and naming the connection") {
    def everyNode(reply: RESP, ws: IndexedSeq[Bulk]): List[Option[Option[String]]] =
      Routing.commands(reply, RESPVersion.RESP2).fold(e => fail(e.getMessage), _.toList.map(_.map(_.everyNode(ws))))
    val allShards = List("request_policy:all_shards", "response_policy:agg_sum")
    val script    = keyless("script", Nil, keyless("script|load", List("request_policy:all_nodes")), keyless("script|exists", Nil))
    val client    = keyless("client", Nil, keyless("client|setname", List("request_policy:all_nodes")))
    assertEquals(everyNode(Arr(keyless("dbsize", allShards)), words("DBSIZE")), List(Some(Some("DBSIZE"))))
    assertEquals(everyNode(Arr(keyless("ping", allShards)), words("PING")), List(Some(None)))
    assertEquals(everyNode(Arr(keyless("info", List("request_policy:all_shards"))), words("INFO")), List(Some(None)))
    assertEquals(everyNode(Arr(script), words("SCRIPT", "LOAD", "return 1")), List(Some(Some("SCRIPT LOAD"))))
    assertEquals(everyNode(Arr(script), words("SCRIPT", "EXISTS", "abc")), List(Some(None)))
    assertEquals(everyNode(Arr(client), words("CLIENT", "SETNAME", "x")), List(Some(None)))
    assertEquals(
      everyNode(Arr(Arr(Bulk("dbsize"), Num(1L), strs("readonly"), Num(0L), Num(0L), Num(0L), strs("@keyspace"))), words("DBSIZE")),
      List(Some(None))
    )
  }

  test("a command only reads when the server flags it readonly, and one with subcommands when its subcommand is flagged so") {
    def reads(reply: RESP, ws: IndexedSeq[Bulk]): List[Option[Boolean]] =
      Routing.commands(reply, RESPVersion.RESP2).fold(e => fail(e.getMessage), _.toList.map(_.map(_.readOnly(ws))))
    val getKeyDb = Arr(Bulk("get"), Num(2L), strs("readonly", "fast"), Num(1L), Num(1L), Num(1L), strs("@read"))
    val getDfly  = Arr(Str("GET"), Num(2L), strs("readonly", "fast"), Num(1L), Num(1L), Num(1L), strs("@READ"))
    def object7(name: String, flags: String*) =
      Arr(Bulk(name), Num(3L), strs(flags*), Num(0L), Num(0L), Num(0L), strs("@keyspace"), Arr(Nil), Arr(Nil), Arr(Nil))
    val objects = Arr(
      Bulk("object"),
      Num(-2L),
      strs(),
      Num(0L),
      Num(0L),
      Num(0L),
      strs("@slow"),
      Arr(Nil),
      Arr(Nil),
      Arr(List(object7("object|encoding", "readonly"), object7("object|help", "loading", "stale")))
    )
    assertEquals(reads(Arr(getRedis7, NullBulk), words("GET", "a")), List(Some(true), None))
    assertEquals(reads(Arr(getKeyDb), words("GET", "a")), List(Some(true)))
    assertEquals(reads(Arr(getDfly), words("GET", "a")), List(Some(true)))
    assertEquals(reads(Arr(msetKeyDb), words("MSET", "a", "1")), List(Some(false)))
    assertEquals(reads(Arr(msetDragonfly), words("MSET", "a", "1")), List(Some(false)))
    assertEquals(reads(Arr(objects), words("OBJECT", "ENCODING", "a")), List(Some(true)))
    assertEquals(reads(Arr(objects), words("OBJECT", "HELP")), List(Some(false)))
  }
}
