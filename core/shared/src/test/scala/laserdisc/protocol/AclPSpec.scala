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

final class AclPSpec extends BaseSpec with ServerP {
  import Acl.*

  private def bulks(ss: String*): Arr = Arr(ss.map(Bulk(_)).toList)
  private val hash                    = "2bb80d537b1da3e38bd30361aa855686bde0eacd7162fef6a25fe97bf527a25b"

  test("The ACL protocol allows or denies a command, and a category only with its own rules") {
    assertEquals(servertypes.aclRules.allow(AclCommand("client|kill")).deny(AclCommand("get")).params, List("+client|kill", "-get"))
    assertEquals(servertypes.aclRules.allowCategory(AclCategory("all")).params, List("+@all"))
    assert(compileErrors("servertypes.aclRules.allow(AclCommand(\"@all\"))").nonEmpty)
  }

  test("The ACL protocol adds and removes a password by its SHA-256, which must be 64 lowercase hexadecimal characters") {
    assertEquals(servertypes.aclRules.hashedPassword(Sha256.unsafeFrom(hash)).params, List(s"#$hash"))
    assertEquals(servertypes.aclRules.removeHashedPassword(Sha256.unsafeFrom(hash)).params, List(s"!$hash"))
    assert(compileErrors("""servertypes.aclRules.hashedPassword(Key("abc"))""").nonEmpty)
  }

  test("The ACL protocol using setuser sends the rules in order") {
    val rules =
      servertypes.aclRules.reset.on
        .password(Key("secret"))
        .keys(AclPattern("app:*"))
        .allow(AclCommand("get"))
        .denyCategory(AclCategory("dangerous"))
    assertEquals(
      acl.setuser(Key("u"), rules).encode,
      bulks("ACL", "SETUSER", "u", "reset", "on", ">secret", "~app:*", "+get", "-@dangerous")
    )
    assertEquals(acl.setuser(Key("u"), servertypes.aclRules).encode, bulks("ACL", "SETUSER", "u"))
    val withSelectors =
      servertypes.aclSelectorRules.on
        .readKeys(AclPattern("r:*"))
        .selector(servertypes.aclSelector.keys(AclPattern("b:*")).allow(AclCommand("set")))
    assertEquals(acl.setuser(Key("u"), withSelectors).encode, bulks("ACL", "SETUSER", "u", "on", "%R~r:*", "(\"~b:*\" \"+set\")"))
    // the server takes quotes and backslashes out of a selector's rules, so they're quoted and escaped to stay as they are
    val quoting = servertypes.aclSelectorRules.selector(servertypes.aclSelector.keys(AclPattern.unsafeFrom("\"q\\:*\"")))
    assertEquals(acl.setuser(Key("u"), quoting).encode, bulks("ACL", "SETUSER", "u", "(\"~\\\"q\\\\:*\\\"\")"))
    // a selector only holds permissions: the server refuses passwords, on, off and reset in one
    assert(compileErrors("""servertypes.aclSelector.password(Key("secret"))""").nonEmpty)
    assert(compileErrors("""servertypes.aclSelector.on""").nonEmpty)
    assert(compileErrors("""servertypes.aclSelector.reset""").nonEmpty)
    assert(compileErrors("""servertypes.aclSelectorRules.selector(servertypes.aclSelectorRules.on)""").nonEmpty)
    // and refuses spaces in the patterns of keys and channels
    assert(AclPattern.from("a b").isLeft)
    assert(compileErrors("""servertypes.aclSelectorRules.keys(AclPattern("a b"))""").nonEmpty)
    assertEquals(
      acl.setuser(Key("u"), servertypes.aclSelectorRules.readWriteKeys(AclPattern("k:*"))).encode,
      bulks("ACL", "SETUSER", "u", "%RW~k:*")
    )
  }

  test("The ACL protocol using setuser sends the databases a user or selector may use") {
    val rules = servertypes.aclDatabaseRules
    assertEquals(
      acl.setuser(Key("u"), rules.databases(OneOrMore.unsafeFrom(List(DbIndex(0), DbIndex(15))))).encode,
      bulks("ACL", "SETUSER", "u", "db=0,15")
    )
    assertEquals(acl.setuser(Key("u"), rules.allDatabases).encode, bulks("ACL", "SETUSER", "u", "alldbs"))
    assertEquals(acl.setuser(Key("u"), rules.resetDatabases).encode, bulks("ACL", "SETUSER", "u", "resetdbs"))
    assertEquals(
      acl
        .setuser(
          Key("u"),
          rules.selector(servertypes.aclDatabaseSelector.databases(OneOrMore.unsafeFrom(List(DbIndex(1)))).keys(AclPattern("b:*")))
        )
        .encode,
      bulks("ACL", "SETUSER", "u", "(\"db=1\" \"~b:*\")")
    )
  }

  test("The ACL protocol using setuser on Dragonfly sends the keys that may only be read or written") {
    assertEquals(
      dragonfly_2_0.acl
        .setuser(Key("u"), dragonfly_2_0.servertypes.aclDragonflyRules.readKeys(AclPattern("r:*")).readWriteKeys(AclPattern("k:*")))
        .encode,
      bulks("ACL", "SETUSER", "u", "%R~r:*", "%RW~k:*")
    )
  }

  test(
    "The ACL protocol using getuser reads patterns as rules on Redis 6.2's import only, and Redis 7.0's and Valkey's selectors and databases"
  ) {
    val redis62 = Arr(
      Bulk("flags"),
      bulks("on", "allchannels"),
      Bulk("passwords"),
      bulks(hash),
      Bulk("commands"),
      Bulk("-@all +get +set"),
      Bulk("keys"),
      bulks("app:*", "other:*"),
      Bulk("channels"),
      bulks("*")
    )
    redis_6_2.acl.getuser(Key("u")).decodeRESP2(redis62).onRight {
      _ == Some(AclUserOf6_2(Seq("on", "allchannels"), Seq(hash), "-@all +get +set", "~app:* ~other:*", "&*"))
    }
    assert(acl.getuser(Key("u")).decodeRESP2(redis62).isLeft)
    val valkey = Arr(
      Bulk("flags"),
      bulks("on"),
      Bulk("passwords"),
      bulks(hash),
      Bulk("commands"),
      Bulk("-@all +get"),
      Bulk("keys"),
      Bulk("~a:*"),
      Bulk("channels"),
      Bulk("&c:*"),
      Bulk("databases"),
      Bulk("alldbs"),
      Bulk("selectors"),
      Arr(bulks("commands", "-@all +set", "keys", "~b:*", "channels", "", "databases", "db=1"))
    )
    // Valkey 9.1's import reads the databases of the user and of its selectors
    acl.getuser(Key("u")).decodeRESP2(valkey).onRight {
      _ == Some(
        AclUserOfValkey9_1(
          Seq("on"),
          Seq(hash),
          "-@all +get",
          "~a:*",
          "&c:*",
          Seq(AclSelectorOfValkey9_1("-@all +set", "~b:*", "", "db=1")),
          "alldbs"
        )
      )
    }
    // the imports before read the same reply without what they don't have
    redis_7_0.acl.getuser(Key("u")).decodeRESP2(valkey).onRight {
      _ == Some(AclUserOf7_0(Seq("on"), Seq(hash), "-@all +get", "~a:*", "&c:*", Seq(AclSelectorOf7_0("-@all +set", "~b:*", ""))))
    }
    redis_6_2.acl.getuser(Key("u")).decodeRESP2(valkey).onRight {
      _ == Some(AclUserOf6_2(Seq("on"), Seq(hash), "-@all +get", "~a:*", "&c:*"))
    }
    assert(compileErrors("redis_7_0.acl.getuser(Key(\"u\")).decodeRESP2(valkey).map(_.map(_.databases))").nonEmpty)
    assertEquals(acl.getuser(Key("nosuch")).decodeRESP2(NullBulk), None)
    assert(acl.getuser(Key("nosuch")).decodeRESP2(NilArr).isLeft)
  }

  test("The ACL protocol using log reads Redis 6.2's entries and Redis 7.2's, which have an id and timestamps") {
    def entry(extra: List[RESP]) = Arr(
      Bulk("count") :: Num(1L) :: bulks(
        "reason",
        "auth",
        "context",
        "toplevel",
        "object",
        "AUTH",
        "username",
        "u",
        "age-seconds",
        "0.5",
        "client-info",
        "id=1"
      ).elements ::: extra
    )
    val withIds = entry(List(Bulk("entry-id"), Num(0L), Bulk("timestamp-created"), Num(17L), Bulk("timestamp-last-updated"), Num(18L)))
    redis_6_2.acl.log.decodeRESP2(Arr(entry(Nil), withIds)).onRight {
      _ == Seq.fill(2)(AclLogEntryOf6_2(1L, "auth", "toplevel", "AUTH", "u", 0.5, "id=1"))
    }
    acl.log(PosInt(1)).decodeRESP2(Arr(withIds)).onRight(_.map(e => (e.entryId, e.createdAt, e.updatedAt)) == Seq((0L, 17L, 18L)))
    assert(acl.log.decodeRESP2(Arr(entry(Nil))).isLeft)
  }

  test("The ACL protocol using log on Dragonfly reads its entries, in simple strings and with when they were created") {
    def entry(reason: String, created: Long) = Arr(
      List("reason", reason, "object", "AUTH", "username", "nobody", "age-seconds", "0.903047", "client-info", "id=1").map(Str(_)) :::
        List(Str("timestamp-created"), Num(created))
    )
    assertEquals(
      dragonfly_2_0.acl.log.decodeRESP2(Arr(entry("AUTH", 17L), entry("COMMAND", 18L))),
      Seq(
        AclLogEntryOfDragonfly("AUTH", "AUTH", "nobody", 0.903047, "id=1", 17L),
        AclLogEntryOfDragonfly("COMMAND", "AUTH", "nobody", 0.903047, "id=1", 18L)
      )
    )
    assertEquals(dragonfly_2_0.acl.log(PosInt(1)).decodeRESP2(Arr(Nil)), Seq.empty)
    assert(dragonfly_2_0.acl.log.decodeRESP2(Arr(Arr(Str("reason"), Str("AUTH")))).isLeft)
    // the same under RESP3, and only in simple strings
    assertEquals(dragonfly_2_0.acl.log.decode(Arr(entry("AUTH", 17L)), RESPVersion.RESP3).map(_.map(_.createdAt)), Seq(17L))
    val inBulks = Arr(entry("AUTH", 17L).elements.map {
      case Str(s) => Bulk(s)
      case other  => other
    })
    assert(dragonfly_2_0.acl.log.decodeRESP2(Arr(inBulks)).isLeft)
  }

  test("The ACL protocol reads GETUSER and LOG as RESP3 sends them, as maps with sets, doubles and nils") {
    val v = RESPVersion.RESP3
    // as Redis 7.2 replies
    val redis = Dict(
      List(
        Bulk("flags")     -> Uniq(List(Bulk("on"))),
        Bulk("passwords") -> bulks(hash),
        Bulk("commands")  -> Bulk("-@all +get"),
        Bulk("keys")      -> Bulk("~k*"),
        Bulk("channels")  -> Bulk(""),
        Bulk("selectors") -> Arr(
          Dict(List(Bulk("commands") -> Bulk("-@all +set"), Bulk("keys") -> Bulk("~s*"), Bulk("channels") -> Bulk("")))
        )
      )
    )
    assertEquals(
      redis_7_2.acl.getuser(Key("u")).decode(redis, v),
      Some(AclUserOf7_0(Seq("on"), Seq(hash), "-@all +get", "~k*", "", Seq(AclSelectorOf7_0("-@all +set", "~s*", ""))))
    )
    assertEquals(redis_7_2.acl.getuser(Key("u")).decode(NullReply, v), None)
    assert(redis_7_2.acl.getuser(Key("u")).decode(NullBulk, v).isLeft)
    // as KeyDB replies, with bare patterns
    val keydb = Dict(
      List(
        Bulk("flags")     -> Uniq(List(Bulk("on"), Bulk("allchannels"))),
        Bulk("passwords") -> bulks(hash),
        Bulk("commands")  -> Bulk("-@all +get"),
        Bulk("keys")      -> bulks("k*"),
        Bulk("channels")  -> bulks("*")
      )
    )
    assertEquals(
      redis_6_2.acl.getuser(Key("u")).decode(keydb, v),
      Some(AclUserOf6_2(Seq("on", "allchannels"), Seq(hash), "-@all +get", "~k*", "&*"))
    )
    val entry = Dict(
      List[(RESP, RESP)](
        Bulk("count")                  -> Num(2L),
        Bulk("reason")                 -> Bulk("auth"),
        Bulk("context")                -> Bulk("toplevel"),
        Bulk("object")                 -> Bulk("AUTH"),
        Bulk("username")               -> Bulk("u"),
        Bulk("age-seconds")            -> Dbl(0.002),
        Bulk("client-info")            -> Bulk("id=1"),
        Bulk("entry-id")               -> Num(406L),
        Bulk("timestamp-created")      -> Num(17L),
        Bulk("timestamp-last-updated") -> Num(18L)
      )
    )
    assertEquals(
      redis_7_2.acl.log(PosInt(1)).decode(Arr(entry), v),
      Seq(AclLogEntryOf7_2(2L, "auth", "toplevel", "AUTH", "u", 0.002, "id=1", 406L, 17L, 18L))
    )
    assertEquals(redis_6_2.acl.log.decode(Arr(entry), v).map(_.map(_.ageSeconds)), Seq(0.002))
  }

  test("The ACL protocol reads text as each server sends it: bulk strings, or simple strings on Dragonfly under either protocol") {
    for (version <- List(RESPVersion.RESP2, RESPVersion.RESP3)) {
      assertEquals(redis_8_10.acl.cat.decode(bulks("read"), version), Seq("read"))
      assert(redis_8_10.acl.cat.decode(Arr(Str("read")), version).isLeft)
      assertEquals(dragonfly_2_0.acl.cat.decode(Arr(Str("READ")), version), Seq("READ"))
      assert(dragonfly_2_0.acl.cat.decode(bulks("READ"), version).isLeft)
      assertEquals(redis_8_10.acl.genpass.decode(Bulk("ab"), version), "ab")
      assert(redis_8_10.acl.genpass.decode(Str("ab"), version).isLeft)
      assertEquals(dragonfly_2_0.acl.genpass(PosInt(8)).decode(Str("ab"), version), "ab")
      assertEquals(dragonfly_2_0.acl.users.decode(Arr(Str("default")), version), Seq("default"))
      assertEquals(dragonfly_2_0.acl.list.decode(Arr(Str("user default on")), version), Seq("user default on"))
      assert(dragonfly_2_0.acl.list.decode(bulks("user default on"), version).isLeft)
    }
  }

  test("The ACL protocol using dryrun sends the command it is given and reads OK as None and a reason as Some") {
    import laserdisc.literals.*
    val del = redis_8_10.keys.del("app:1")
    assertEquals(acl.dryrun("u", del).encode, bulks("ACL", "DRYRUN", "u", "DEL", "app:1"))
    assertEquals(acl.dryrun("u", del).decodeRESP2(Str("OK")), None)
    assertEquals(
      acl.dryrun("u", del).decodeRESP2(Bulk("User u has no permissions to run the 'del' command")),
      Some("User u has no permissions to run the 'del' command")
    )
  }
}
