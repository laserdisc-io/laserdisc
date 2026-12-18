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

final class ServerInspectionPSpec extends BaseSpec with ServerP {
  import ServerInspection.*

  private def bulks(ss: String*): Arr = Arr(ss.map(Bulk(_)).toList)

  private val withoutTotal = Arr(Num(7L), Num(1793582639L), Num(36L), bulks("SET", "a", "1"), Bulk("172.17.0.1:56480"), Bulk(""))
  private val withTotal    =
    Arr(Num(6L), Num(1793582638L), Num(160L), bulks("CONFIG", "SET", "x", "0"), Bulk("172.17.0.1:56480"), Bulk("me"), Num(4L))

  test("The Server protocol using slowlog.get reads the entries of every version, without what later versions add") {
    val v = laserdisc.redis_6_2
    v.slowlog.get(PosInt(2)).decodeRESP2(Arr(withoutTotal, withTotal)).onRight {
      _.collect { case v.LogEntry(id, _, micros, arguments, _, name) => (id.value, micros.value, arguments, name) } ==
        Seq((7L, 36L, Seq("SET", "a", "1"), ""), (6L, 160L, Seq("CONFIG", "SET", "x", "0"), "me"))
    }
    assert(compileErrors("v.slowlog.get.decodeRESP2(withTotal).map(_.map(_.totalArguments))").nonEmpty)
  }

  test("The Server protocol using slowlog.get of Redis 8.10 reads how many arguments each command had, which it always sends") {
    val v = laserdisc.redis_8_10
    v.slowlog.get(PosInt(1)).decodeRESP2(Arr(withTotal)).onRight {
      _.collect { case v.LogEntry(id, _, _, _, _, _, total) => id.value -> total.value } == Seq(6L -> 4L)
    }
    assert(v.slowlog.get.decodeRESP2(Arr(withoutTotal)).isLeft)
    assertEquals(slowlog.get(PosInt(2)).encode, bulks("SLOWLOG", "GET", "2"))
    assertEquals(commandlog.get(servertypes.commandLogType.largeReply).encode, bulks("COMMANDLOG", "GET", "-1", "large-reply"))
  }

  test("COMMANDLOG GET reads the slow log's entries with their time, and the large-request and large-reply ones' with their size") {
    val v     = laserdisc.valkey_8_1
    val sized = Arr(Num(2L), Num(1793582639L), Num(56L), bulks("COMMANDLOG", "GET", "-1", "large-reply"), Bulk("172.17.0.1:5"), Bulk(""))
    v.commandlog.get(v.servertypes.commandLogType.slow).decodeRESP2(Arr(withoutTotal)).onRight(_.map(_.microseconds.value) == Seq(36L))
    v.commandlog.get(v.servertypes.commandLogType.largeRequest).decodeRESP2(Arr(sized)).onRight(_.map(_.bytes.value) == Seq(56L))
    v.commandlog.get(v.servertypes.commandLogType.largeReply, PosInt(1)).decodeRESP2(Arr(sized)).onRight(_.map(_.bytes.value) == Seq(56L))
    assert(
      compileErrors("v.commandlog.get(v.servertypes.commandLogType.largeReply).decodeRESP2(Arr(sized)).map(_.map(_.microseconds))").nonEmpty
    )
    assertEquals(v.commandlog.len(v.servertypes.commandLogType.largeRequest).encode, bulks("COMMANDLOG", "LEN", "large-request"))
  }

  test("The Server protocol using latency reads events, samples and histograms") {
    latency.latest.decodeRESP2(Arr(Arr(Bulk("command"), Num(1793582671L), Num(90L), Num(95L)))).onRight {
      _ == Seq(LatencyEvent("command", NonNegLong(1793582671L), NonNegLong(90L), NonNegLong(95L)))
    }
    latency.history(Key("command")).decodeRESP2(Arr(Arr(Num(1793582639L), Num(2L)), Arr(Num(1793582671L), Num(90L)))).onRight {
      _.map(_.milliseconds.value) == Seq(2L, 90L)
    }
    val histogram = Arr(Bulk("set"), Arr(Bulk("calls"), Num(10L), Bulk("histogram_usec"), Arr(Num(1L), Num(4L), Num(2L), Num(10L))))
    latency.histogram(OneOrMore.unsafeFrom(List(Key("set")))).decodeRESP2(histogram).onRight {
      _ == Map("set" -> LatencyHistogram(NonNegLong(10L), Seq(NonNegLong(1L) -> NonNegLong(4L), NonNegLong(2L) -> NonNegLong(10L))))
    }
    assertEquals(latency.reset(OneOrMore.unsafeFrom(List(Key("command")))).encode, bulks("LATENCY", "RESET", "command"))
  }

  test("The Server protocol using memory reads usage and stats, with the figures of each database") {
    assertEquals(memory.usage(Key("a"), NonNegInt(0)).encode, bulks("MEMORY", "USAGE", "a", "SAMPLES", "0"))
    assertEquals(memory.usage(Key("a")).decodeRESP2(NullBulk), None)
    val stats = Arr(
      Bulk("peak.allocated"),
      Num(5418656L),
      Bulk("db.0"),
      Arr(Bulk("overhead.hashtable.main"), Num(1896L), Bulk("overhead.hashtable.expires"), Num(328L)),
      Bulk("dataset.percentage"),
      Bulk("98.03681182861328")
    )
    memory.stats.decodeRESP2(stats).onRight { case MemoryStats(values, databases) =>
      values == Map("peak.allocated" -> "5418656", "dataset.percentage" -> "98.03681182861328") &&
      databases == Map(DbIndex(0) -> Map("overhead.hashtable.main" -> "1896", "overhead.hashtable.expires" -> "328"))
    }
    // under RESP3, the stats and each database's figures are maps, and a percentage is a double
    val stats3 = Dict(
      List(
        Bulk("peak.allocated")     -> Num(5418656L),
        Bulk("db.0")               -> Dict(List(Bulk("overhead.hashtable.main") -> Num(1896L))),
        Bulk("dataset.percentage") -> Dbl(98.5)
      )
    )
    memory.stats.decode(stats3, RESPVersion.RESP3).onRight { case MemoryStats(values, databases) =>
      values == Map("peak.allocated" -> "5418656", "dataset.percentage" -> "98.5") &&
      databases == Map(DbIndex(0) -> Map("overhead.hashtable.main" -> "1896"))
    }
    // each protocol's shapes only
    assert(memory.stats.decodeRESP2(stats3).isLeft)
    assert(memory.stats.decode(stats, RESPVersion.RESP3).isLeft)
  }

  test("The Server protocol using memory stats fails a database whose number isn't a database index, instead of throwing") {
    List("db.99999999999", "db.2147483648").foreach { name =>
      val stats   = Arr(Bulk(name), Arr(Bulk("overhead.hashtable.main"), Num(1L)))
      val stats3  = Dict(List(Bulk(name) -> Dict(List(Bulk("overhead.hashtable.main") -> Num(1L)))))
      val refused = memory.stats.decodeRESP2(stats).left.map(_.getMessage)
      assert(refused.left.exists(_.contains(s"field $name: ${name.drop(3)} isn't a database index")), refused)
      assert(memory.stats.decode(stats3, RESPVersion.RESP3).isLeft, name)
    }
    assertEquals(
      memory.stats.decodeRESP2(Arr(Bulk("db.2147483647"), Arr(Bulk("keys"), Num(1L)))).map(_.databases.keySet),
      Set(DbIndex(2147483647))
    )
  }

  test("The Server protocol using command reads the information of commands, as Redis 6.2 and Redis 7.0 send it") {
    val redis62 = Arr(Bulk("get"), Num(2L), Arr(Str("readonly"), Str("fast")), Num(1L), Num(1L), Num(1L), Arr(Str("@read"), Str("@string")))
    val redis70 =
      Arr(Bulk("get"), Num(2L), Arr(Str("readonly")), Num(1L), Num(1L), Num(1L), Arr(Str("@read")), Arr(Nil), Arr(Nil), Arr(Nil))
    val v = laserdisc.redis_6_2
    v.command.info(OneOrMore.unsafeFrom(List(Key("get"), Key("nosuch")))).decodeRESP2(Arr(redis62, NullBulk)).onRight {
      _ == Seq(Some(CommandInfoOf6_2("get", 2, Seq("readonly", "fast"), 1, 1, 1, Seq("@read", "@string"))), None)
    }
    v.command.info(OneOrMore.unsafeFrom(List(Key("get")))).decodeRESP2(Arr(redis70)).onRight {
      _ == Seq(Some(CommandInfoOf6_2("get", 2, Seq("readonly"), 1, 1, 1, Seq("@read"))))
    }
    command.info(OneOrMore.unsafeFrom(List(Key("get")))).decodeRESP2(Arr(redis70)).onRight {
      _ == Seq(Some(CommandInfoOf7_0("get", 2, Seq("readonly"), 1, 1, 1, Seq("@read"), Nil, Nil, Nil)))
    }
    // from Redis 7.0 the tips, key specifications and subcommands are always sent
    assert(command.info(OneOrMore.unsafeFrom(List(Key("get")))).decodeRESP2(Arr(redis62)).isLeft)
    assert(
      compileErrors(
        "v.command.info(OneOrMore.unsafeFrom(List(Key(\"get\")))).decodeRESP2(Arr(redis70)).map(_.flatten.map(_.tips))"
      ).nonEmpty
    )
  }

  test("The Server protocol using command reads tips, key specifications and subcommands") {
    def spec(search: RESP, find: RESP, more: RESP*): RESP =
      Arr(more.toList ++ List(Bulk("flags"), Arr(Str("RO")), Bulk("begin_search"), search, Bulk("find_keys"), find))
    def kind(name: String, spec: RESP*): RESP = Arr(Bulk("type"), Bulk(name), Bulk("spec"), Arr(spec.toList))

    val index   = kind("index", Bulk("index"), Num(1L))
    val keyword = kind("keyword", Bulk("keyword"), Bulk("STREAMS"), Bulk("startfrom"), Num(4L))
    val range   = kind("range", Bulk("lastkey"), Num(-1L), Bulk("keystep"), Num(1L), Bulk("limit"), Num(2L))
    val keyNum  = kind("keynum", Bulk("keynumidx"), Num(0L), Bulk("firstkey"), Num(1L), Bulk("keystep"), Num(1L))
    val specs   = Arr(
      spec(index, range),
      spec(keyword, keyNum, Bulk("notes"), Bulk("a note")),
      spec(kind("unknown"), kind("unknown")),
      spec(kind("newer"), kind("newer"))
    )
    val help  = Arr(Bulk("x|help"), Num(2L), Arr(Str("stale")), Num(0L), Num(0L), Num(0L), Arr(Str("@slow")), Arr(Nil), Arr(Nil), Arr(Nil))
    val reply =
      Arr(
        Bulk("x"),
        Num(-2L),
        Arr(Nil),
        Num(0L),
        Num(0L),
        Num(0L),
        Arr(Str("@slow")),
        Arr(Bulk("request_policy:all_nodes")),
        specs,
        Arr(help)
      )
    val expected = CommandInfoOf7_0(
      "x",
      -2,
      Nil,
      0,
      0,
      0,
      Seq("@slow"),
      Seq("request_policy:all_nodes"),
      Seq(
        KeySpecification(None, Seq("RO"), BeginSearch.Index(1), FindKeys.Range(-1, 1, 2)),
        KeySpecification(Some("a note"), Seq("RO"), BeginSearch.Keyword("STREAMS", 4), FindKeys.KeyNum(0, 1, 1)),
        KeySpecification(None, Seq("RO"), BeginSearch.Unknown, FindKeys.Unknown),
        KeySpecification(None, Seq("RO"), BeginSearch.Unknown, FindKeys.Unknown)
      ),
      Seq(CommandInfoOf7_0("x|help", 2, Seq("stale"), 0, 0, 0, Seq("@slow"), Nil, Nil, Nil))
    )
    assertEquals(command.info(OneOrMore.unsafeFrom(List(Key("x")))).decodeRESP2(Arr(reply)), Seq(Some(expected)))
  }

  test("The Server protocol using command reads COMMAND INFO as RESP3 sends it, as each server sends it") {
    val v    = RESPVersion.RESP3
    val get  = OneOrMore.unsafeFrom(List(Key("get"), Key("nosuch")))
    val spec = Dict(
      List(
        Bulk("flags")        -> Uniq(List(Str("RO"), Str("access"))),
        Bulk("begin_search") -> Dict(List(Bulk("type") -> Bulk("index"), Bulk("spec") -> Dict(List(Bulk("index") -> Num(1L))))),
        Bulk("find_keys")    -> Dict(
          List(
            Bulk("type") -> Bulk("range"),
            Bulk("spec") -> Dict(List(Bulk("lastkey") -> Num(0L), Bulk("keystep") -> Num(1L), Bulk("limit") -> Num(0L)))
          )
        )
      )
    )
    def reply(subcommands: RESP) =
      Arr(
        Bulk("get"),
        Num(2L),
        Uniq(List(Str("readonly"))),
        Num(1L),
        Num(1L),
        Num(1L),
        Uniq(List(Str("@read"))),
        Uniq(Nil),
        Uniq(List(spec)),
        subcommands
      )
    val expected = CommandInfoOf7_0(
      "get",
      2,
      Seq("readonly"),
      1,
      1,
      1,
      Seq("@read"),
      Nil,
      Seq(KeySpecification(None, Seq("RO", "access"), BeginSearch.Index(1), FindKeys.Range(0, 1, 0))),
      Nil
    )
    // Redis sends no subcommands as an empty set, and Valkey as an empty array
    assertEquals(redis_8_10.command.info(get).decode(Arr(reply(Uniq(Nil)), NullReply), v), Seq(Some(expected), None))
    assert(redis_8_10.command.info(get).decode(Arr(reply(Arr(Nil))), v).isRight)
    assertEquals(valkey_9_1.command.info(get).decode(Arr(reply(Arr(Nil)), NullReply), v), Seq(Some(expected), None))
    assert(valkey_9_1.command.info(get).decode(Arr(reply(Uniq(Nil))), v).isLeft)
    // RESP2's arrays and nil aren't RESP3's
    assert(redis_8_10.command.info(get).decode(Arr(NullBulk), v).isLeft)
    val keydb = Arr(Bulk("get"), Num(2L), Uniq(List(Str("readonly"))), Num(1L), Num(1L), Num(1L), Uniq(List(Str("@read"))))
    assertEquals(
      redis_6_2.command.info(get).decode(Arr(keydb, NullReply), v),
      Seq(Some(CommandInfoOf6_2("get", 2, Seq("readonly"), 1, 1, 1, Seq("@read"))), None)
    )
    // Dragonfly sends the name as a simple string, and arrays under either protocol
    val dragonfly     = Arr(Str("GET"), Num(2L), Arr(Str("readonly")), Num(1L), Num(1L), Num(1L), Arr(Str("@READ")))
    val fromDragonfly = Seq(Some(CommandInfoOf6_2("GET", 2, Seq("readonly"), 1, 1, 1, Seq("@READ"))), None)
    assertEquals(dragonfly_2_0.command.info(get).decodeRESP2(Arr(dragonfly, NullBulk)), fromDragonfly)
    assertEquals(dragonfly_2_0.command.info(get).decode(Arr(dragonfly, NullReply), v), fromDragonfly)
    assert(redis_6_2.command.info(get).decodeRESP2(Arr(dragonfly)).isLeft)
    assert(dragonfly_2_0.command.info(get).decode(Arr(keydb), v).isLeft)
  }

  test("The Server protocol using command reads COMMAND DOCS and GETKEYSANDFLAGS as RESP3 sends them") {
    val v      = RESPVersion.RESP3
    val change = Arr(Bulk("2.6.12"), Bulk("Added the `EX` option."))
    val docs   = Dict(
      List(
        Bulk("x") -> Dict(
          List(
            Bulk("summary")   -> Bulk("does x"),
            Bulk("doc_flags") -> Uniq(List(Str("deprecated"))),
            Bulk("history")   -> Uniq(List(change)),
            Bulk("arguments") -> Arr(
              Dict(List(Bulk("name") -> Bulk("key"), Bulk("type") -> Bulk("key"), Bulk("flags") -> Uniq(List(Str("optional")))))
            ),
            Bulk("subcommands") -> Dict(List(Bulk("x|help") -> Dict(List(Bulk("summary") -> Bulk("helps")))))
          )
        )
      )
    )
    command.docs(OneOrMore.unsafeFrom(List(Key("x")))).decode(docs, v).onRight {
      case Seq(doc) =>
        doc.name == "x" && doc.flags == Seq("deprecated") && doc.history == Seq("2.6.12" -> "Added the `EX` option.") &&
        doc.arguments.map(a => a.name -> a.flags) == Seq("key" -> Seq("optional")) && doc.subcommands.map(_.name) == Seq("x|help")
      case _ => false
    }
    assert(command.docs(OneOrMore.unsafeFrom(List(Key("x")))).decodeRESP2(docs).isLeft)
    val lmove = redis_8_10.lists.lmove[String](
      Key("a"),
      Key("b"),
      redis_8_10.lists.listtypes.ListSide.left,
      redis_8_10.lists.listtypes.ListSide.right
    )
    assertEquals(
      command.getkeysandflags(lmove).decode(Arr(Arr(Bulk("a"), Uniq(List(Str("RW"), Str("access"))))), v),
      Seq(KeyAndFlags(Key("a"), Seq("RW", "access")))
    )
    assert(command.getkeysandflags(lmove).decode(Arr(Arr(Bulk("a"), Arr(List(Str("RW"))))), v).isLeft)
  }

  test("The Server protocol using command.getkeys sends the command it is given") {
    import laserdisc.literals.*
    val lmove =
      redis_8_10.lists.lmove[String]("a", "b", redis_8_10.lists.listtypes.ListSide.left, redis_8_10.lists.listtypes.ListSide.right)
    assertEquals(command.getkeys(lmove).encode, bulks("COMMAND", "GETKEYS", "LMOVE", "a", "b", "LEFT", "RIGHT"))
    command.getkeysandflags(lmove).decodeRESP2(Arr(Arr(Bulk("a"), Arr(Str("RW"), Str("access"))), Arr(Bulk("b"), Arr(Str("RW"))))).onRight {
      _ == Seq(KeyAndFlags(Key("a"), Seq("RW", "access")), KeyAndFlags(Key("b"), Seq("RW")))
    }
    assertEquals(
      command.list(servertypes.commandFilter.pattern(GlobPattern("xa*"))).encode,
      bulks("COMMAND", "LIST", "FILTERBY", "PATTERN", "xa*")
    )
  }

  test("The Server protocol using module.list reads modules with a path from Redis 7.0, and Redis 6.2 reads them all without") {
    val search =
      Arr(Bulk("name"), Bulk("search"), Bulk("ver"), Num(81001L), Bulk("path"), Bulk("/modules/redisearch.so"), Bulk("args"), Arr(Nil))
    val old = Arr(Bulk("name"), Bulk("old"), Bulk("ver"), Num(1L))
    laserdisc.redis_6_2.module.list.decodeRESP2(Arr(search, old)).onRight {
      _ == Seq(ModuleInfoOf6_2("search", 81001L), ModuleInfoOf6_2("old", 1L))
    }
    module.list.decodeRESP2(Arr(search)).onRight(_ == Seq(ModuleInfoOf7_0("search", 81001L, "/modules/redisearch.so", Nil)))
    assert(module.list.decodeRESP2(Arr(old)).isLeft)
  }

  test("The Server protocol using hotkeys sends the metrics and options, and reads the report or None") {
    assertEquals(
      hotkeys.start(servertypes.hotKeysMetrics.cpuAndNet, servertypes.hotKeysOptions.count(PosInt(5)).duration(PosInt(10))).encode,
      bulks("HOTKEYS", "START", "METRICS", "2", "CPU", "NET", "COUNT", "5", "DURATION", "10")
    )
    val report = Arr(
      Arr(
        Bulk("tracking-active"),
        Num(1L),
        Bulk("selected-slots"),
        Arr(Arr(Num(0L), Num(16383L))),
        Bulk("by-cpu-time-us"),
        Arr(Bulk("b"), Num(25L), Bulk("a"), Num(12L)),
        Bulk("by-net-bytes"),
        Arr(Bulk("a"), Num(28L))
      )
    )
    hotkeys.get.decodeRESP2(report).onRight {
      _ == Some(
        Seq(
          HotKeys(
            Map("tracking-active" -> "1"),
            Seq(Key("b")          -> NonNegLong(25L), Key("a") -> NonNegLong(12L)),
            Seq(Key("a")          -> NonNegLong(28L))
          )
        )
      )
    }
    assertEquals(hotkeys.get.decodeRESP2(NullBulk), None)
  }

  test("The Server protocol reads the replies RESP3 sends, which only it sends") {
    val v = RESPVersion.RESP3
    assertEquals(memory.usage(Key("a")).decode(NullReply, v), None)
    assertEquals(memory.doctor.decode(Verbatim("txt", "fine"), v), "fine")
    assertEquals(latency.doctor.decode(Verbatim("txt", "fine"), v), "fine")
    assert(memory.doctor.decode(Bulk("fine"), v).isLeft)
    assertEquals(
      latency.histogram.decode(
        Dict(List(Bulk("get") -> Dict(List(Bulk("calls") -> Num(3L), Bulk("histogram_usec") -> Dict(List(Num(1L) -> Num(3L))))))),
        v
      ),
      Map("get" -> LatencyHistogram(NonNegLong(3L), Seq(NonNegLong(1L) -> NonNegLong(3L))))
    )
    assertEquals(hotkeys.get.decode(NullReply, v), None)
  }
}
