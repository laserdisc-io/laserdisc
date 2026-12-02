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

final class DragonflyPSpec extends BaseSpec with DragonflyP {
  import DragonflyP.{FieldExpireResult, FieldTtl, Rm, Throttle}

  private def bulks(ss: String*): Arr = Arr(ss.map(Bulk(_)).toList)
  private val a                       = Key("a")

  test("The Dragonfly protocol using prepend, saddex and stick sends their arguments") {
    assertEquals(prepend(a, "x").encode, bulks("PREPEND", "a", "x"))
    assertEquals(prepend(a, "x").decodeRESP2(Num(3L)), NonNegLong(3L))
    assertEquals(saddex(a, PosLong(5L), OneOrMore.unsafeFrom(List(1, 2))).encode, bulks("SADDEX", "a", "5", "1", "2"))
    assertEquals(
      saddex(a, dragonflytypes.keepTtl, PosLong(5L), OneOrMore.unsafeFrom(List(1))).encode,
      bulks("SADDEX", "a", "KEEPTTL", "5", "1")
    )
    assertEquals(stick(OneOrMoreKeys.unsafeFrom(List(a, Key("b")))).encode, bulks("STICK", "a", "b"))
    assertEquals(repltakeover(PosInt(5)).encode, bulks("REPLTAKEOVER", "5"))
  }

  test("The Dragonfly protocol using fieldexpire and fieldttl reads what the numbers mean") {
    val fields = OneOrMoreKeys.unsafeFrom(List(Key("f"), Key("g"), Key("h")))
    assertEquals(fieldexpire(a, PosLong(5L), fields).encode, bulks("FIELDEXPIRE", "a", "5", "f", "g", "h"))
    assertEquals(
      fieldexpire(a, PosLong(5L), fields).decodeRESP2(Arr(Num(1L), Num(2L), Num(-2L))),
      Seq[FieldExpireResult](FieldExpireResult.Set, FieldExpireResult.Deleted, FieldExpireResult.Missing)
    )
    assert(fieldexpire(a, PosLong(5L), fields).decodeRESP2(Arr(Num(9L))).isLeft)
    // Dragonfly refuses an expiry of 0 seconds
    assert(compileErrors("fieldexpire(a, PosLong(0L), fields)").nonEmpty)
    assertEquals(fieldttl(a, Key("f")).encode, bulks("FIELDTTL", "a", "f"))
    assertEquals(fieldttl(a, Key("f")).decodeRESP2(Num(7L)), FieldTtl.Expires(NonNegLong(7L)): FieldTtl)
    assertEquals(fieldttl(a, Key("f")).decodeRESP2(Num(-1L)), FieldTtl.NoExpiry: FieldTtl)
    assertEquals(fieldttl(a, Key("f")).decodeRESP2(Num(-2L)), FieldTtl.NoKey: FieldTtl)
    assertEquals(fieldttl(a, Key("f")).decodeRESP2(Num(-3L)), FieldTtl.NoField: FieldTtl)
  }

  test("The Dragonfly protocol using clthrottle sends the rate and reads whether it was allowed") {
    assertEquals(clthrottle(a, NonNegLong(0L), PosLong(1L), PosLong(60L)).encode, bulks("CL.THROTTLE", "a", "0", "1", "60"))
    assertEquals(
      clthrottle(a, NonNegLong(0L), PosLong(1L), PosLong(60L), NonNegLong(2L)).encode,
      bulks("CL.THROTTLE", "a", "0", "1", "60", "2")
    )
    assertEquals(
      clthrottle(a, NonNegLong(0L), PosLong(1L), PosLong(60L)).decodeRESP2(Arr(Num(0L), Num(1L), Num(0L), Num(-1L), Num(60L))),
      Throttle(false, NonNegLong(1L), NonNegLong(0L), None, NonNegLong(60L))
    )
    assertEquals(
      clthrottle(a, NonNegLong(0L), PosLong(1L), PosLong(60L)).decodeRESP2(Arr(Num(1L), Num(1L), Num(0L), Num(30L), Num(60L))),
      Throttle(true, NonNegLong(1L), NonNegLong(0L), Some(NonNegLong(30L)), NonNegLong(60L))
    )
  }

  test("The Dragonfly protocol using rm sends the options and reads the next cursor and how many it deleted") {
    assertEquals(rm(NonNegLong(0L)).encode, bulks("RM", "0"))
    val options = dragonflytypes.rmOptions.pattern(GlobPattern("k*")).keyType(KeyP.Type.string).count(PosInt(5))
    assertEquals(rm(NonNegLong(3L), options).encode, bulks("RM", "3", "MATCH", "k*", "TYPE", "string", "COUNT", "5"))
    assertEquals(rm(NonNegLong(0L)).decodeRESP2(Arr(Bulk("3"), Num(10L))), Rm(NonNegLong(3L), NonNegLong(10L)))
  }

  test("The Dragonfly protocol using role reads a primary and its replicas, and a replica and its primaries") {
    import dragonflytypes.role.*
    assertEquals(role.decodeRESP2(Arr(Bulk("master"), Arr(Nil))), Primary(Nil): DragonflyP.Role)
    assertEquals(
      role.decodeRESP2(Arr(Bulk("master"), Arr(bulks("10.0.0.3", "6379", "online")))),
      Primary(Seq(Replica("10.0.0.3", 6379, "online"))): DragonflyP.Role
    )
    assertEquals(
      role.decodeRESP2(bulks("slave", "df-primary", "6379", "online")),
      Follower("df-primary", 6379, "online"): DragonflyP.Role
    )
    assertEquals(
      role.decodeRESP2(bulks("replica", "df-primary", "6379", "online")),
      Follower("df-primary", 6379, "online"): DragonflyP.Role
    )
    assertEquals(
      role.decodeRESP2(bulks("replica", "df-primary", "6379", "stable_sync", "df-other", "6380", "full_sync")),
      Follower("df-primary", 6379, "stable_sync", Seq(Replica("df-other", 6380, "full_sync"))): DragonflyP.Role
    )
    assert(role.decodeRESP2(bulks("replica", "df-primary", "6379", "stable_sync", "df-other", "6380")).isLeft)
    assert(role.decodeRESP2(Arr(Bulk("sentinel"), Arr(Nil))).isLeft)
  }

  test("The replies Dragonfly sends differently are read only on its own import") {
    // TIME's parts as numbers, only on Dragonfly's import, under either protocol
    assertEquals(dragonfly_2_0.time.decodeRESP2(Arr(Num(5L), Num(6L))), Time(NonNegLong(5L), NonNegLong(6L)))
    assertEquals(dragonfly_2_0.time.decode(Arr(Num(5L), Num(6L)), RESPVersion.RESP3), Time(NonNegLong(5L), NonNegLong(6L)))
    assert(redis_8_10.time.decodeRESP2(Arr(Num(5L), Num(6L))).isLeft)
    assertEquals(redis_8_10.time.decodeRESP2(bulks("5", "6")), Time(NonNegLong(5L), NonNegLong(6L)))
    assert(dragonfly_2_0.time.decodeRESP2(bulks("5", "6")).isLeft)
    // ZRANDMEMBER's member in an array of one, only on Dragonfly's import
    assertEquals(dragonfly_2_0.zrandmember[String](a).decodeRESP2(bulks("m")), Some("m"))
    assert(redis_8_10.zrandmember[String](a).decodeRESP2(bulks("m")).isLeft)
    assertEquals(redis_8_10.zrandmember[String](a).decodeRESP2(Bulk("m")), Some("m"))
    assert(dragonfly_2_0.zrandmember[String](a).decodeRESP2(Bulk("m")).isLeft)
    assertEquals(redis_8_10.zrandmember[String](a).decodeRESP2(NullBulk), None)
    // XPENDING's count for each consumer as a number, only on Dragonfly's import, under either protocol
    val countAsNumber = Arr(Num(1L), Bulk("1-1"), Bulk("1-1"), Arr(Arr(Bulk("c"), Num(1L))))
    val countAsText   = Arr(Num(1L), Bulk("1-1"), Bulk("1-1"), Arr(Arr(Bulk("c"), Bulk("1"))))
    assertEquals(dragonfly_2_0.xpending(a, a).decodeRESP2(countAsNumber).map(_.consumers), Seq(Key("c") -> NonNegLong(1L)))
    assertEquals(dragonfly_2_0.xpending(a, a).decode(countAsNumber, RESPVersion.RESP3).map(_.consumers), Seq(Key("c") -> NonNegLong(1L)))
    assert(redis_8_10.xpending(a, a).decodeRESP2(countAsNumber).isLeft)
    assertEquals(redis_8_10.xpending(a, a).decodeRESP2(countAsText).map(_.consumers), Seq(Key("c") -> NonNegLong(1L)))
    assert(dragonfly_2_0.xpending(a, a).decodeRESP2(countAsText).isLeft)
    assertEquals(redis_8_10.info.encode, bulks("INFO"))
    assertEquals(
      dragonfly_2_0.module.list.decodeRESP2(Arr(Arr(Str("name"), Str("search"), Str("ver"), Num(5L)))),
      Seq(ServerInspection.ModuleInfoOf6_2("search", 5L))
    )
    assertEquals(
      redis_8_10.module.list
        .decodeRESP2(Arr(Arr(Bulk("name"), Bulk("m"), Bulk("ver"), Num(5L), Bulk("path"), Bulk("/p"), Bulk("args"), Arr(Nil)))),
      Seq(ServerInspection.ModuleInfoOf7_0("m", 5L, "/p", Nil))
    )
    // MODULE LIST in simple strings, only on Dragonfly's import, as a map under RESP3
    assert(redis_6_2.module.list.decodeRESP2(Arr(Arr(Str("name"), Str("search"), Str("ver"), Num(5L)))).isLeft)
    assertEquals(
      dragonfly_2_0.module.list.decode(Arr(Dict(List(Str("name") -> Str("search"), Str("ver") -> Num(5L)))), RESPVersion.RESP3),
      Seq(ServerInspection.ModuleInfoOf6_2("search", 5L))
    )
    // CLIENT INFO as plain text under RESP3, only on Dragonfly's import
    val line = "id=7 addr=127.0.0.1:1 name=n"
    assertEquals(dragonfly_2_0.client.info.decode(Bulk(line), RESPVersion.RESP3).map(_.parameters.get[String]("id")), Right("7"))
    assert(redis_8_10.client.info.decode(Bulk(line), RESPVersion.RESP3).isLeft)
    assertEquals(redis_8_10.client.info.decode(Verbatim("txt", line), RESPVersion.RESP3).map(_.parameters.get[String]("id")), Right("7"))
  }

  test("The Dragonfly protocol reads ACL GETUSER as Dragonfly replies") {
    val reply = Arr(
      Str("flags"),
      Arr(Str("on")),
      Str("passwords"),
      Str("#abc"),
      Str("commands"),
      Str("-@all +get"),
      Str("keys"),
      Arr(Nil),
      Str("channels"),
      Str("resetchannels &c*")
    )
    val user = dragonfly_2_0.acl.getuser(a).decodeRESP2(reply).getOrElse(fail("expected a user")).getOrElse(fail("expected a user"))
    assertEquals(user.flags, Seq("on"))
    assertEquals(user.passwords, Seq("#abc"))
    assertEquals(user.commands, "-@all +get")
    assertEquals(user.keys, "")
    assertEquals(user.channels, "resetchannels &c*")
    assertEquals(dragonfly_2_0.acl.getuser(a).decodeRESP2(NullBulk), None)
    // the same under RESP3, with RESP3's nil, and only in simple strings
    assertEquals(dragonfly_2_0.acl.getuser(a).decode(reply, RESPVersion.RESP3).map(_.map(_.keys)), Some(""))
    assertEquals(dragonfly_2_0.acl.getuser(a).decode(NullReply, RESPVersion.RESP3), None)
    assert(dragonfly_2_0.acl.getuser(a).decode(NullBulk, RESPVersion.RESP3).isLeft)
    val inBulks = Arr(reply.elements.map {
      case Str(s) => Bulk(s)
      case other  => other
    })
    assert(dragonfly_2_0.acl.getuser(a).decodeRESP2(inBulks).isLeft)
    // a password and keys may be an empty array, the commands and channels are always rules
    val noCommands = Arr(reply.elements.updated(5, Arr(Nil)))
    assert(dragonfly_2_0.acl.getuser(a).decodeRESP2(noCommands).isLeft)
  }
}
