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

import Protocol.{Single, SingleRO}

/** The replies and options of the commands that inspect a server: SLOWLOG, LATENCY, MEMORY, COMMAND, MODULE, HOTKEYS and COMMANDLOG */
object ServerInspection {

  /** An entry of SLOWLOG GET or COMMANDLOG GET, as Redis 6.2 and Valkey send it. A long command's `arguments` are cut short */
  sealed trait LogEntry6_2 {
    def id: NonNegLong
    def timestamp: NonNegLong
    def microseconds: NonNegLong
    def arguments: Seq[String]
    def clientAddress: String
    def clientName: String
  }

  /** An entry of SLOWLOG GET from Redis 8.10, which also replies with how many arguments the command had */
  sealed trait LogEntry8_10 extends LogEntry6_2 {
    def totalArguments: NonNegLong
  }

  /** An entry of COMMANDLOG GET's large-request or large-reply log: like a [[LogEntry6_2]], with the size in bytes of the command's request
    * or of its reply where the slow log has the time it took
    */
  sealed trait SizeLogEntry {
    def id: NonNegLong
    def timestamp: NonNegLong
    def bytes: NonNegLong
    def arguments: Seq[String]
    def clientAddress: String
    def clientName: String
  }

  private[laserdisc] final case class SizeEntry(
      id: NonNegLong,
      timestamp: NonNegLong,
      bytes: NonNegLong,
      arguments: Seq[String],
      clientAddress: String,
      clientName: String
  ) extends SizeLogEntry

  private[laserdisc] final case class Entry6_2(
      id: NonNegLong,
      timestamp: NonNegLong,
      microseconds: NonNegLong,
      arguments: Seq[String],
      clientAddress: String,
      clientName: String
  ) extends LogEntry6_2
  private[laserdisc] final case class Entry8_10(
      id: NonNegLong,
      timestamp: NonNegLong,
      microseconds: NonNegLong,
      arguments: Seq[String],
      clientAddress: String,
      clientName: String,
      totalArguments: NonNegLong
  ) extends LogEntry8_10

  private[protocol] final type LogEntryReply = Arr.AsTupleThen[Num *: Num *: Num *: Arr.Of[Bulk] *: Bulk *: Bulk *: EmptyTuple, RESP]
  private final type LogEntryFields          =
    (NonNegLong *: NonNegLong *: NonNegLong *: Seq[String] *: String *: String *: EmptyTuple, Seq[RESP])

  // what follows the fields is left alone, as later versions add to it
  private implicit final val logEntry6_2: Read[LogEntryReply, LogEntry6_2] = Read[LogEntryReply, LogEntryFields].map {
    case (id *: timestamp *: microseconds *: arguments *: address *: name *: _, _) =>
      Entry6_2(id, timestamp, microseconds, arguments, address, name)
  }
  private final val logEntry8_10: Read[LogEntryReply, LogEntry8_10] = Read.instance { reply =>
    Read[LogEntryReply, LogEntryFields].read(reply).flatMap {
      case (id *: timestamp *: microseconds *: arguments *: address *: name *: _, Num(NonNegLong(total)) +: _) =>
        Right(Entry8_10(id, timestamp, microseconds, arguments, address, name, total))
      case (_, rest) => Left(RESPDecErr(s"Expected the total of the arguments after the entry's fields but got: $rest"))
    }
  }
  private implicit final val sizeLogEntry: Read[LogEntryReply, SizeLogEntry] = Read[LogEntryReply, LogEntryFields].map {
    case (id *: timestamp *: bytes *: arguments *: address *: name *: _, _) => SizeEntry(id, timestamp, bytes, arguments, address, name)
  }
  private[protocol] final val logEntries6_2: Read[Arr.Of[LogEntryReply], Seq[LogEntry6_2]]   = Read[Arr.Of[LogEntryReply], Seq[LogEntry6_2]]
  private[protocol] final val sizeLogEntries: Read[Arr.Of[LogEntryReply], Seq[SizeLogEntry]] =
    Read[Arr.Of[LogEntryReply], Seq[SizeLogEntry]]
  private[protocol] final val logEntries8_10: Read[Arr.Of[LogEntryReply], Seq[LogEntry8_10]] =
    Read.arrOf2Seq[LogEntryReply, LogEntry8_10](using implicitly, logEntry8_10)

  /** An event of LATENCY LATEST: when it last happened, how long it took then, and the longest it ever took */
  final case class LatencyEvent(name: String, timestamp: NonNegLong, latestMilliseconds: NonNegLong, maxMilliseconds: NonNegLong)
  private final type LatencyEventReply = Arr.AsTupleThen[Bulk *: Num *: Num *: Num *: EmptyTuple, RESP]
  private implicit final val latencyEvent: Read[LatencyEventReply, LatencyEvent] =
    Read[LatencyEventReply, String *: NonNegLong *: NonNegLong *: NonNegLong *: EmptyTuple].map {
      case name *: timestamp *: latest *: max *: _ =>
        LatencyEvent(name, timestamp, latest, max)
    }
  private[protocol] final val latencyEvents: Read[Arr.Of[LatencyEventReply], Seq[LatencyEvent]] =
    Read[Arr.Of[LatencyEventReply], Seq[LatencyEvent]]

  /** A sample of LATENCY HISTORY */
  final case class LatencySample(timestamp: NonNegLong, milliseconds: NonNegLong)
  private implicit final val latencySample: Read[Arr.AsTuple[Num *: Num *: EmptyTuple], LatencySample] =
    Read[Arr.AsTuple[Num *: Num *: EmptyTuple], NonNegLong *: NonNegLong *: EmptyTuple].map { case timestamp *: milliseconds *: _ =>
      LatencySample(timestamp, milliseconds)
    }
  private[protocol] final val latencySamples: Read[Arr.Of[Arr.AsTuple[Num *: Num *: EmptyTuple]], Seq[LatencySample]] =
    Read[Arr.Of[Arr.AsTuple[Num *: Num *: EmptyTuple]], Seq[LatencySample]]

  /** A command's LATENCY HISTOGRAM: how many calls it had, and for each bucket the number of calls that took at most that many microseconds
    */
  final case class LatencyHistogram(calls: NonNegLong, buckets: Seq[(NonNegLong, NonNegLong)])
  private implicit final val latencyHistogram: RecordRead[LatencyHistogram] = Read.record("latency histogram") { f =>
    for {
      calls   <- f.num[NonNegLong]("calls")
      buckets <- f[Arr.OfPairs[Num, Num], Dict.Of[Num, Num], Seq[(NonNegLong, NonNegLong)]]("histogram_usec")
    } yield LatencyHistogram(calls, buckets)
  }
  private[protocol] final val latencyHistograms: Read[Arr.OfPairs[Bulk, Record], Map[String, LatencyHistogram]] =
    Read[Arr.OfPairs[Bulk, Record], Map[String, LatencyHistogram]]
  private[protocol] final val latencyHistogramsRESP3: Read[Dict.Of[Bulk, Record3], Map[String, LatencyHistogram]] =
    Read[Dict.Of[Bulk, Record3], Map[String, LatencyHistogram]]

  /** MEMORY STATS: the figures for the whole server, and those of each database, as text since they mix whole and decimal numbers */
  final case class MemoryStats(values: Map[String, String], databases: Map[DbIndex, Map[String, String]])
  private[protocol] final val memoryStats: RecordRead[MemoryStats] = {
    // a figure is a number, or a percentage as text, which RESP3 sends as a double; a database's figures, an array of names and figures,
    // which RESP3 sends as a map
    def value(resp3: Boolean): Read[RESP, String] = Read.instancePF("a number") {
      case Num(n)            => Show[Long].show(n)
      case Bulk(s) if !resp3 => s
      case Dbl(d) if resp3   => Dbl.text(d)
    }
    val Db                                                                                       = raw"db\.(\d+)".r
    def database(resp3: Boolean, figures: RESP): Option[Either[RESPDecErr, Map[String, String]]] = {
      implicit val figure: Read[RESP, String] = value(resp3)
      (resp3, figures) match {
        case (false, arr: Arr)     => Some(Read[Record, Map[String, String]].read(new Arr.OfPairs[Bulk, RESP](arr.elements)))
        case (true, Dict(entries)) => Some(Read[Dict.Of[Bulk, RESP], Map[String, String]].read(new Dict.Of[Bulk, RESP](entries)))
        case _                     => None
      }
    }
    Read.record("memory stats") { f =>
      f.others(Set.empty).foldLeft[Either[RESPDecErr, MemoryStats]](Right(MemoryStats(Map.empty, Map.empty))) {
        // a database's number is read as a DbIndex, so that one too big for it fails the reply instead of throwing
        case (Right(stats), (k @ Db(n), fs)) if database(f.isRESP3, fs).isDefined =>
          (n, database(f.isRESP3, fs)) match {
            case (ToInt(DbIndex(db)), Some(Right(d))) => Right(stats.copy(databases = stats.databases + (db -> d)))
            case (_, Some(Left(e)))                   => Left(RESPDecErr(s"field $k: ${e.message}"))
            case (_, Some(Right(_)))                  => Left(RESPDecErr(s"field $k: $n isn't a database index"))
            case (_, None)                            => Right(stats)
          }
        case (Right(stats), (k, v)) =>
          value(f.isRESP3).read(v) match {
            case Right(s) => Right(stats.copy(values = stats.values + (k -> s)))
            case Left(e)  => Left(RESPDecErr(s"field $k: ${e.message}"))
          }
        case (left, _) => left
      }
    }
  }

  /** An argument of COMMAND DOCS: its name, its type (like `key` or `oneof`), what it's shown as, which of the command's key specifications
    * it's for, the word that comes before it, its summary, when it arrived and when it was deprecated, its flags (like `optional`) and the
    * arguments inside it
    */
  final case class CommandArgument(
      name: String,
      argumentType: String,
      displayText: Option[String],
      keySpecIndex: Option[NonNegInt],
      token: Option[String],
      summary: Option[String],
      since: Option[String],
      deprecatedSince: Option[String],
      flags: Seq[String],
      arguments: Seq[CommandArgument]
  )

  /** COMMAND DOCS of a command. Commands of modules leave out much of it
    *
    * @param module
    *   the module the command comes from
    * @param replacedBy
    *   what to use instead of a deprecated command
    * @param history
    *   each version that changed the command, with what changed
    */
  final case class CommandDoc(
      name: String,
      summary: Option[String],
      since: Option[String],
      group: Option[String],
      complexity: Option[String],
      module: Option[String],
      flags: Seq[String],
      deprecatedSince: Option[String],
      replacedBy: Option[String],
      history: Seq[(String, String)],
      arguments: Seq[CommandArgument],
      subcommands: Seq[CommandDoc]
  )

  private implicit lazy val commandArgument: RecordRead[CommandArgument] = Read.record("command argument") { f =>
    for {
      name            <- f.bulk[String]("name")
      argumentType    <- f.bulk[String]("type")
      displayText     <- f.optionalBulk[String]("display_text")
      keySpecIndex    <- f.optionalNum[NonNegInt]("key_spec_index")
      token           <- f.optionalBulk[String]("token")
      summary         <- f.optionalBulk[String]("summary")
      since           <- f.optionalBulk[String]("since")
      deprecatedSince <- f.optionalBulk[String]("deprecated_since")
      flags           <- f.optional[Arr.Of[Str], Uniq.Of[Str], Seq[String]]("flags")
      arguments       <- f.optional[Records, Records3, Seq[CommandArgument]]("arguments")
    } yield CommandArgument(
      name,
      argumentType,
      displayText,
      keySpecIndex,
      token,
      summary,
      since,
      deprecatedSince,
      flags.getOrElse(Nil),
      arguments.getOrElse(Nil)
    )
  }

  // a version and what changed in it
  private type Change = Arr.AsTuple[Bulk *: Bulk *: EmptyTuple]

  // a reply gives the name of a command next to the rest of it
  private implicit lazy val unnamedCommandDoc: RecordRead[String => CommandDoc] = Read.record("command docs") { f =>
    for {
      summary         <- f.optionalBulk[String]("summary")
      since           <- f.optionalBulk[String]("since")
      group           <- f.optionalBulk[String]("group")
      complexity      <- f.optionalBulk[String]("complexity")
      module          <- f.optionalBulk[String]("module")
      flags           <- f.optional[Arr.Of[Str], Uniq.Of[Str], Seq[String]]("doc_flags")
      deprecatedSince <- f.optionalBulk[String]("deprecated_since")
      replacedBy      <- f.optionalBulk[String]("replaced_by")
      history         <- f.optional[Arr.Of[Change], Uniq.Of[Change], Seq[String *: String *: EmptyTuple]]("history")
      arguments       <- f.optional[Records, Records3, Seq[CommandArgument]]("arguments")
      subcommands     <- f.optional[Arr.OfPairs[Bulk, Record], Dict.Of[Bulk, Record3], Seq[(String, String => CommandDoc)]]("subcommands")
    } yield CommandDoc(
      _,
      summary,
      since,
      group,
      complexity,
      module,
      flags.getOrElse(Nil),
      deprecatedSince,
      replacedBy,
      history.getOrElse(Nil).map { case version *: change *: _ => version -> change },
      arguments.getOrElse(Nil),
      subcommands.getOrElse(Nil).map { case (name, doc) => doc(name) }
    )
  }

  private[protocol] final lazy val commandDocs: Read[Arr.OfPairs[Bulk, Record], Seq[CommandDoc]] =
    Read[Arr.OfPairs[Bulk, Record], Seq[(String, String => CommandDoc)]].map(_.map { case (name, doc) => doc(name) })
  // as RESP3 sends them, as maps
  private[protocol] final lazy val commandDocsRESP3: Read[Dict.Of[Bulk, Record3], Seq[CommandDoc]] =
    Read[Dict.Of[Bulk, Record3], Seq[(String, String => CommandDoc)]].map(_.map { case (name, doc) => doc(name) })

  /** Where the search for a command's keys starts: at a position, or after a keyword looked for from a position. `Unknown` is for commands
    * whose keys can't be found this way, and for any other kind a server may add
    */
  sealed trait BeginSearch
  object BeginSearch {
    final case class Index(position: Int)                     extends BeginSearch
    final case class Keyword(keyword: String, startFrom: Int) extends BeginSearch
    case object Unknown                                       extends BeginSearch

    private val index: RecordRead[BeginSearch]   = Read.record("index")(_.num[Int]("index").map(Index(_)))
    private val keyword: RecordRead[BeginSearch] = Read.record("keyword") { f =>
      for {
        keyword   <- f.bulk[String]("keyword")
        startFrom <- f.num[Int]("startfrom")
      } yield Keyword(keyword, startFrom)
    }
    private[ServerInspection] val read: RecordRead[BeginSearch] = Read.record("begin_search") { f =>
      f.bulk[String]("type").flatMap {
        case "index"   => f[Record, Record3, BeginSearch]("spec")(using implicitly, index, implicitly, index.resp3)
        case "keyword" => f[Record, Record3, BeginSearch]("spec")(using implicitly, keyword, implicitly, keyword.resp3)
        case _         => Right(Unknown)
      }
    }
  }

  /** How to find a command's keys once the search has started: up to a last position (negative when counted from the end), or by a count of
    * keys at a position. `Unknown` is for commands whose keys can't be found this way, and for any other kind a server may add
    */
  sealed trait FindKeys
  object FindKeys {
    final case class Range(lastKey: Int, keyStep: Int, limit: Int)           extends FindKeys
    final case class KeyNum(keyCountIndex: Int, firstKey: Int, keyStep: Int) extends FindKeys
    case object Unknown                                                      extends FindKeys

    private val range: RecordRead[FindKeys] = Read.record("range") { f =>
      for {
        lastKey <- f.num[Int]("lastkey")
        keyStep <- f.num[Int]("keystep")
        limit   <- f.num[Int]("limit")
      } yield Range(lastKey, keyStep, limit)
    }
    private val keyNum: RecordRead[FindKeys] = Read.record("keynum") { f =>
      for {
        keyCountIndex <- f.num[Int]("keynumidx")
        firstKey      <- f.num[Int]("firstkey")
        keyStep       <- f.num[Int]("keystep")
      } yield KeyNum(keyCountIndex, firstKey, keyStep)
    }
    private[ServerInspection] val read: RecordRead[FindKeys] = Read.record("find_keys") { f =>
      f.bulk[String]("type").flatMap {
        case "range"  => f[Record, Record3, FindKeys]("spec")(using implicitly, range, implicitly, range.resp3)
        case "keynum" => f[Record, Record3, FindKeys]("spec")(using implicitly, keyNum, implicitly, keyNum.resp3)
        case _        => Right(Unknown)
      }
    }
  }

  /** Where a command's keys are and what it does with them */
  final case class KeySpecification(notes: Option[String], flags: Seq[String], beginSearch: BeginSearch, findKeys: FindKeys)
  private implicit final val keySpecification: RecordRead[KeySpecification] = Read.record("key specification") { f =>
    for {
      notes       <- f.optionalBulk[String]("notes")
      flags       <- f[Arr.Of[Str], Uniq.Of[Str], Seq[String]]("flags")
      beginSearch <- f[Record, Record3, BeginSearch]("begin_search")(using implicitly, BeginSearch.read, implicitly, BeginSearch.read.resp3)
      findKeys    <- f[Record, Record3, FindKeys]("find_keys")(using implicitly, FindKeys.read, implicitly, FindKeys.read.resp3)
    } yield KeySpecification(notes, flags, beginSearch, findKeys)
  }

  /** COMMAND INFO of a command: its arity (negative when it takes at least that many arguments), flags, where its keys are and its ACL
    * categories
    */
  sealed trait CommandInfo6_2 {
    def name: String
    def arity: Int
    def flags: Seq[String]
    def firstKey: Int
    def lastKey: Int
    def step: Int
    def aclCategories: Seq[String]
  }

  /** COMMAND INFO of a command from Redis 7.0: also its tips, key specifications and subcommands */
  sealed trait CommandInfo7_0 extends CommandInfo6_2 {
    def tips: Seq[String]
    def keySpecifications: Seq[KeySpecification]
    def subcommands: Seq[CommandInfo7_0]
  }

  private[laserdisc] final case class CommandInfoOf6_2(
      name: String,
      arity: Int,
      flags: Seq[String],
      firstKey: Int,
      lastKey: Int,
      step: Int,
      aclCategories: Seq[String]
  ) extends CommandInfo6_2
  private[laserdisc] final case class CommandInfoOf7_0(
      name: String,
      arity: Int,
      flags: Seq[String],
      firstKey: Int,
      lastKey: Int,
      step: Int,
      aclCategories: Seq[String],
      tips: Seq[String],
      keySpecifications: Seq[KeySpecification],
      subcommands: Seq[CommandInfo7_0]
  ) extends CommandInfo7_0

  // the first seven fields: the name, arity, flags, first key, last key, step and ACL categories, then what later versions add, which RESP3
  // sends as sets; Dragonfly sends the name as a simple string, and arrays under either protocol
  private type CommandInfoReply  = Arr.AsTupleThen[Bulk *: Num *: Arr.Of[Str] *: Num *: Num *: Num *: Arr.Of[Str] *: EmptyTuple, RESP]
  private type CommandInfoReply3 =
    Arr.AsTupleThen[Bulk *: Num *: Uniq.Of[Str] *: Num *: Num *: Num *: Uniq.Of[Str] *: EmptyTuple, RESP]
  private type CommandInfoReplyDragonfly =
    Arr.AsTupleThen[Str *: Num *: Arr.Of[Str] *: Num *: Num *: Num *: Arr.Of[Str] *: EmptyTuple, RESP]
  private type CommandStart = (String *: Int *: Seq[String] *: Int *: Int *: Int *: Seq[String] *: EmptyTuple, Seq[RESP])

  // what follows the first seven fields is left alone, as later versions add to it
  private final def commandInfo6_2[R](start: Read[R, CommandStart]): Read[R, CommandInfo6_2] = start.map {
    case (name *: arity *: flags *: first *: last *: step *: categories *: _, _) =>
      CommandInfoOf6_2(name, arity, flags, first, last, step, categories)
  }
  private implicit final val commandInfo6_2: Read[CommandInfoReply, CommandInfo6_2] = commandInfo6_2(Read[CommandInfoReply, CommandStart])
  private implicit final val commandInfo6_2RESP3: Read[CommandInfoReply3, CommandInfo6_2] = commandInfo6_2(
    Read[CommandInfoReply3, CommandStart]
  )
  private implicit final val commandInfoDragonfly: Read[CommandInfoReplyDragonfly, CommandInfo6_2] =
    commandInfo6_2(Read[CommandInfoReplyDragonfly, CommandStart])

  private final def commandInfo7_0[R](start: Read[R, CommandStart])(
      rest: Fields => Either[RESPDecErr, (Seq[String], Seq[KeySpecification], Seq[CommandInfo7_0])]
  ): Read[R, CommandInfo7_0] = Read.instance { reply =>
    start.read(reply).flatMap { case (name *: arity *: flags *: first *: last *: step *: categories *: _, fields) =>
      rest(new Fields(List("tips", "key specifications", "subcommands").zip(fields).toMap)).map { case (tips, keySpecs, subcommands) =>
        CommandInfoOf7_0(name, arity, flags, first, last, step, categories, tips, keySpecs, subcommands)
      }
    }
  }
  private implicit final val commandInfo7_0: Read[CommandInfoReply, CommandInfo7_0] =
    commandInfo7_0(Read[CommandInfoReply, CommandStart]) { f =>
      for {
        tips        <- f[Arr.Of[Bulk], Seq[String]]("tips")
        keySpecs    <- f[Records, Seq[KeySpecification]]("key specifications")
        subcommands <- f[Arr.Of[CommandInfoReply], Seq[CommandInfo7_0]]("subcommands")
      } yield (tips, keySpecs, subcommands)
    }
  // under RESP3, Redis sends no subcommands as an empty set, and Valkey as an empty array
  private final def commandInfo7_0RESP3(emptyAsSet: Boolean): Read[CommandInfoReply3, CommandInfo7_0] = {
    lazy val read: Read[CommandInfoReply3, CommandInfo7_0] = commandInfo7_0(Read[CommandInfoReply3, CommandStart]) { f =>
      implicit val subcommand: Read[CommandInfoReply3, CommandInfo7_0] = read
      for {
        tips        <- f[Uniq.Of[Bulk], Seq[String]]("tips")
        keySpecs    <- f[Uniq.Of[Record3], Seq[KeySpecification]]("key specifications")
        subcommands <-
          if (emptyAsSet)
            f[OneOf[Uniq.Of[CommandInfoReply3] *: Arr.Of[CommandInfoReply3] *: EmptyTuple], Seq[CommandInfo7_0]]("subcommands")
          else f[Arr.Of[CommandInfoReply3], Seq[CommandInfo7_0]]("subcommands")
      } yield (tips, keySpecs, subcommands)
    }
    read
  }

  private[protocol] final val commandInfos6_2: Read[Arr.Of[OrNullBulk[CommandInfoReply]], Seq[Option[CommandInfo6_2]]] =
    Read[Arr.Of[OrNullBulk[CommandInfoReply]], Seq[Option[CommandInfo6_2]]]
  private[protocol] final val commandInfos6_2RESP3: Read[Arr.Of[OrNull[CommandInfoReply3]], Seq[Option[CommandInfo6_2]]] =
    Read[Arr.Of[OrNull[CommandInfoReply3]], Seq[Option[CommandInfo6_2]]]
  private[protocol] final val commandInfosDragonfly: Read[Arr.Of[OrNullBulk[CommandInfoReplyDragonfly]], Seq[Option[CommandInfo6_2]]] =
    Read[Arr.Of[OrNullBulk[CommandInfoReplyDragonfly]], Seq[Option[CommandInfo6_2]]]
  private[protocol] final val commandInfosDragonflyRESP3: Read[Arr.Of[OrNull[CommandInfoReplyDragonfly]], Seq[Option[CommandInfo6_2]]] =
    Read[Arr.Of[OrNull[CommandInfoReplyDragonfly]], Seq[Option[CommandInfo6_2]]]
  private[protocol] final val commandInfos7_0: Read[Arr.Of[OrNullBulk[CommandInfoReply]], Seq[Option[CommandInfo7_0]]] =
    Read[Arr.Of[OrNullBulk[CommandInfoReply]], Seq[Option[CommandInfo7_0]]]
  private[protocol] final val commandInfos7_0RESP3: Read[Arr.Of[OrNull[CommandInfoReply3]], Seq[Option[CommandInfo7_0]]] = {
    implicit val info: Read[CommandInfoReply3, CommandInfo7_0] = commandInfo7_0RESP3(emptyAsSet = true)
    Read[Arr.Of[OrNull[CommandInfoReply3]], Seq[Option[CommandInfo7_0]]]
  }
  private[protocol] final val commandInfosValkeyRESP3: Read[Arr.Of[OrNull[CommandInfoReply3]], Seq[Option[CommandInfo7_0]]] = {
    implicit val info: Read[CommandInfoReply3, CommandInfo7_0] = commandInfo7_0RESP3(emptyAsSet = false)
    Read[Arr.Of[OrNull[CommandInfoReply3]], Seq[Option[CommandInfo7_0]]]
  }

  /** A key of COMMAND GETKEYSANDFLAGS, with what the command does to it */
  final case class KeyAndFlags(key: Key, flags: Seq[String])
  private implicit final val keyAndFlags: Read[Arr.AsTuple[Bulk *: Arr.Of[Str] *: EmptyTuple], KeyAndFlags] =
    Read[Arr.AsTuple[Bulk *: Arr.Of[Str] *: EmptyTuple], Key *: Seq[String] *: EmptyTuple].map { case key *: flags *: _ =>
      KeyAndFlags(key, flags)
    }
  private[protocol] final val keysAndFlags: Read[Arr.Of[Arr.AsTuple[Bulk *: Arr.Of[Str] *: EmptyTuple]], Seq[KeyAndFlags]] =
    Read[Arr.Of[Arr.AsTuple[Bulk *: Arr.Of[Str] *: EmptyTuple]], Seq[KeyAndFlags]]
  // as RESP3 sends them, with each key's flags as a set
  private implicit final val keyAndFlags3: Read[Arr.AsTuple[Bulk *: Uniq.Of[Str] *: EmptyTuple], KeyAndFlags] =
    Read[Arr.AsTuple[Bulk *: Uniq.Of[Str] *: EmptyTuple], Key *: Seq[String] *: EmptyTuple].map { case key *: flags *: _ =>
      KeyAndFlags(key, flags)
    }
  private[protocol] final val keysAndFlagsRESP3: Read[Arr.Of[Arr.AsTuple[Bulk *: Uniq.Of[Str] *: EmptyTuple]], Seq[KeyAndFlags]] =
    Read[Arr.Of[Arr.AsTuple[Bulk *: Uniq.Of[Str] *: EmptyTuple]], Seq[KeyAndFlags]]

  /** FILTERBY, for COMMAND LIST: the commands of a module, of an ACL category, or whose names match a pattern */
  sealed trait CommandFilter  { def params: List[String] }
  trait CommandFilterBuilders {
    def module(name: Key): CommandFilter
    def aclCategory(name: Key): CommandFilter
    def pattern(pattern: GlobPattern): CommandFilter
  }
  private[laserdisc] object CommandFilter extends CommandFilterBuilders {
    private final class Of(override final val params: List[String]) extends CommandFilter

    def module(name: Key): CommandFilter             = new Of(List("FILTERBY", "MODULE", name.value))
    def aclCategory(name: Key): CommandFilter        = new Of(List("FILTERBY", "ACLCAT", name.value))
    def pattern(pattern: GlobPattern): CommandFilter = new Of(List("FILTERBY", "PATTERN", pattern.value))
  }

  /** A module of MODULE LIST: its name and version */
  sealed trait ModuleInfo6_2 {
    def name: String
    def version: Long
  }

  /** A module of MODULE LIST from Redis 7.0: also its path and the arguments it was loaded with */
  sealed trait ModuleInfo7_0 extends ModuleInfo6_2 {
    def path: String
    def arguments: Seq[String]
  }

  private[laserdisc] final case class ModuleInfoOf6_2(name: String, version: Long) extends ModuleInfo6_2
  private[laserdisc] final case class ModuleInfoOf7_0(name: String, version: Long, path: String, arguments: Seq[String])
      extends ModuleInfo7_0

  private final def module(f: Fields): Either[RESPDecErr, ModuleInfoOf6_2] =
    for {
      name    <- f.bulk[String]("name")
      version <- f.num[Long]("ver")
    } yield ModuleInfoOf6_2(name, version)
  private implicit final val moduleInfo6_2: RecordRead[ModuleInfo6_2] = Read.record("module")(module)
  private implicit final val moduleInfo7_0: RecordRead[ModuleInfo7_0] = Read.record("module") { f =>
    for {
      m         <- module(f)
      path      <- f.bulk[String]("path")
      arguments <- f[Arr.Of[Bulk], Seq[String]]("args")
    } yield ModuleInfoOf7_0(m.name, m.version, path, arguments)
  }

  // Dragonfly's names are simple strings, and it only sends a module's name and version
  private final type DragonflyModuleReply = Arr.AsTuple[Str *: Str *: Str *: Num *: EmptyTuple]
  private implicit final val dragonflyModuleInfo: Read[DragonflyModuleReply, ModuleInfo6_2] =
    Read[DragonflyModuleReply, String *: String *: String *: Long *: EmptyTuple].map { case _ *: name *: _ *: version *: _ =>
      ModuleInfoOf6_2(name, version)
    }
  private[protocol] final val moduleInfos6_2: Read[Records, Seq[ModuleInfo6_2]]       = Read[Records, Seq[ModuleInfo6_2]]
  private[protocol] final val moduleInfos6_2RESP3: Read[Records3, Seq[ModuleInfo6_2]] = Read[Records3, Seq[ModuleInfo6_2]]
  private[protocol] final val moduleInfos7_0: Read[Records, Seq[ModuleInfo7_0]]       = Read[Records, Seq[ModuleInfo7_0]]
  private[protocol] final val moduleInfos7_0RESP3: Read[Records3, Seq[ModuleInfo7_0]] = Read[Records3, Seq[ModuleInfo7_0]]
  private[protocol] final val moduleInfosDragonfly: Read[Arr.Of[DragonflyModuleReply], Seq[ModuleInfo6_2]] =
    Read[Arr.Of[DragonflyModuleReply], Seq[ModuleInfo6_2]]
  // under RESP3, Dragonfly sends each module as a map of simple strings
  private implicit final val dragonflyModuleInfo3: Read[Dict.Of[Str, RESP], ModuleInfo6_2] = Read.instance { dict =>
    val fields = dict.entries.collect { case (Str(k), v) => k -> v }.toMap
    (fields.get("name"), fields.get("ver")) match {
      case (Some(Str(name)), Some(Num(version))) => Right(ModuleInfoOf6_2(name, version))
      case _ => Left(RESPDecErr(s"Expected a module's name and ver, but was ${fields.keys.mkString(", ")}"))
    }
  }
  private[protocol] final val moduleInfosDragonflyRESP3: Read[Arr.Of[Dict.Of[Str, RESP]], Seq[ModuleInfo6_2]] =
    Read[Arr.Of[Dict.Of[Str, RESP]], Seq[ModuleInfo6_2]]

  /** HELLO's reply as Dragonfly sends it: the server's name and version, the protocol, this connection's id and how the server runs, with
    * anything else the server sends as text
    */
  sealed trait HelloCore {
    def server: String
    def version: String
    def protocol: Long
    def id: NonNegLong
    def mode: String
    def role: String
    def others: Map[String, String]
  }

  /** HELLO's reply from Redis 6.2: also the server's modules */
  sealed trait Hello6_2 extends HelloCore {
    def modules: Seq[ModuleInfo6_2]
  }

  /** HELLO's reply from Redis 7.0: also each module's path and the arguments it was loaded with */
  sealed trait Hello7_0 extends Hello6_2 {
    override def modules: Seq[ModuleInfo7_0]
  }

  private[laserdisc] final case class HelloOfCore(
      server: String,
      version: String,
      protocol: Long,
      id: NonNegLong,
      mode: String,
      role: String,
      others: Map[String, String]
  ) extends HelloCore
  private[laserdisc] final case class HelloOf6_2(
      server: String,
      version: String,
      protocol: Long,
      id: NonNegLong,
      mode: String,
      role: String,
      modules: Seq[ModuleInfo6_2],
      others: Map[String, String]
  ) extends Hello6_2
  private[laserdisc] final case class HelloOf7_0(
      server: String,
      version: String,
      protocol: Long,
      id: NonNegLong,
      mode: String,
      role: String,
      modules: Seq[ModuleInfo7_0],
      others: Map[String, String]
  ) extends Hello7_0

  private final def helloOf(f: Fields): Either[RESPDecErr, HelloOfCore] =
    for {
      server  <- f.bulk[String]("server")
      version <- f.bulk[String]("version")
      proto   <- f.num[Long]("proto")
      id      <- f.num[NonNegLong]("id")
      mode    <- f.bulk[String]("mode")
      role    <- f.bulk[String]("role")
    } yield {
      val typed  = Set("server", "version", "proto", "id", "mode", "role", "modules")
      val others = f.others(typed).collect { case (k, Bulk(v)) => k -> v }
      HelloOfCore(server, version, proto, id, mode, role, others)
    }
  private[protocol] final val helloCore: RecordRead[HelloCore] = Read.record("hello")(helloOf)
  private[protocol] final val hello6_2: RecordRead[Hello6_2]   = Read.record("hello") { f =>
    for {
      h       <- helloOf(f)
      modules <- f[Records, Records3, Seq[ModuleInfo6_2]]("modules")
    } yield HelloOf6_2(h.server, h.version, h.protocol, h.id, h.mode, h.role, modules, h.others)
  }
  private[protocol] final val hello7_0: RecordRead[Hello7_0] = Read.record("hello") { f =>
    for {
      h       <- helloOf(f)
      modules <- f[Records, Records3, Seq[ModuleInfo7_0]]("modules")
    } yield HelloOf7_0(h.server, h.version, h.protocol, h.id, h.mode, h.role, modules, h.others)
  }

  /** SLOW, LARGE-REQUEST and LARGE-REPLY, for COMMANDLOG: Valkey 8.1. Each log's entries are `E`s: the slow log's say how long a command
    * took, the others how big its request or its reply was
    */
  sealed abstract class CommandLogType[E] private[ServerInspection] (
      private[protocol] val name: String,
      private[protocol] val entries: Read[Arr.Of[LogEntryReply], Seq[E]]
  )
  trait CommandLogTypeBuilders {
    val slow: CommandLogType[LogEntry6_2]
    val largeRequest: CommandLogType[SizeLogEntry]
    val largeReply: CommandLogType[SizeLogEntry]
  }
  private[laserdisc] object CommandLogType extends CommandLogTypeBuilders {
    object slow         extends CommandLogType[LogEntry6_2]("slow", logEntries6_2)
    object largeRequest extends CommandLogType[SizeLogEntry]("large-request", sizeLogEntries)
    object largeReply   extends CommandLogType[SizeLogEntry]("large-reply", sizeLogEntries)
  }

  /** What HOTKEYS START tracks: CPU time, network bytes, or both */
  sealed trait HotKeysMetrics  { def params: List[String] }
  trait HotKeysMetricsBuilders {
    val cpu: HotKeysMetrics
    val net: HotKeysMetrics
    val cpuAndNet: HotKeysMetrics
  }
  private[laserdisc] object HotKeysMetrics extends HotKeysMetricsBuilders {
    private final class Of(override final val params: List[String]) extends HotKeysMetrics

    final val cpu: HotKeysMetrics       = new Of(List("METRICS", "1", "CPU"))
    final val net: HotKeysMetrics       = new Of(List("METRICS", "1", "NET"))
    final val cpuAndNet: HotKeysMetrics = new Of(List("METRICS", "2", "CPU", "NET"))
  }

  /** COUNT, DURATION, SAMPLE and SLOTS, for HOTKEYS START: how many keys to report, for how long to track, 1 in how many commands to look
    * at, and which slots to track
    */
  final class HotKeysOptions private (val params: List[String]) {
    def count(keys: PosInt): HotKeysOptions           = new HotKeysOptions(params ++ List("COUNT", Show[PosInt].show(keys)))
    def duration(seconds: PosInt): HotKeysOptions     = new HotKeysOptions(params ++ List("DURATION", Show[PosInt].show(seconds)))
    def sample(ratio: PosInt): HotKeysOptions         = new HotKeysOptions(params ++ List("SAMPLE", Show[PosInt].show(ratio)))
    def slots(slots: OneOrMore[Slot]): HotKeysOptions =
      new HotKeysOptions(params ++ ("SLOTS" :: Show[Int].show(slots.value.length) :: slots.value.map(Show[Slot].show)))
  }
  trait HotKeysOptionsBuilders {
    def count(keys: PosInt): HotKeysOptions
    def duration(seconds: PosInt): HotKeysOptions
    def sample(ratio: PosInt): HotKeysOptions
    def slots(slots: OneOrMore[Slot]): HotKeysOptions
  }
  private[laserdisc] object HotKeysOptions extends HotKeysOptionsBuilders {
    private final val none = new HotKeysOptions(Nil)

    def count(keys: PosInt): HotKeysOptions           = none.count(keys)
    def duration(seconds: PosInt): HotKeysOptions     = none.duration(seconds)
    def sample(ratio: PosInt): HotKeysOptions         = none.sample(ratio)
    def slots(slots: OneOrMore[Slot]): HotKeysOptions = none.slots(slots)
  }

  /** A report of HOTKEYS GET: the busiest keys by CPU time (in microseconds) and by network bytes, for the metrics being tracked, and the
    * other figures as text
    */
  final case class HotKeys(values: Map[String, String], byCpuTime: Seq[(Key, NonNegLong)], byNetBytes: Seq[(Key, NonNegLong)])
  private implicit final val hotKeysReport: RecordRead[HotKeys] = Read.record("hot keys report") { f =>
    val byCpuTime  = "by-cpu-time-us"
    val byNetBytes = "by-net-bytes"
    for {
      cpu    <- f.optional[Arr.OfPairs[Bulk, Num], Seq[(Key, NonNegLong)]](byCpuTime)
      net    <- f.optional[Arr.OfPairs[Bulk, Num], Seq[(Key, NonNegLong)]](byNetBytes)
      values <- f.others(Set(byCpuTime, byNetBytes)).foldLeft[Either[RESPDecErr, Map[String, String]]](Right(Map.empty)) {
        case (Right(vs), (k, Num(n)))  => Right(vs + (k -> n.toString))
        case (Right(vs), (k, Bulk(v))) => Right(vs + (k -> v))
        case (Right(vs), (_, _: Arr))  => Right(vs)
        case (Right(_), (k, other))    => Left(RESPDecErr(s"field $k: Unexpected value. Was ${RESPDecErr.shown(other)}"))
        case (left, _)                 => left
      }
    } yield HotKeys(values, cpu.getOrElse(Nil), net.getOrElse(Nil))
  }
  private[protocol] final val maybeHotKeys: RESPRead.Aux[OrNullBulk[Records], Option[Seq[HotKeys]]] =
    RESPRead[OrNullBulk[Records], Option[Seq[HotKeys]]]
  private[protocol] final val maybeHotKeysRESP3: RESPRead.Aux[OrNull[Records3], Option[Seq[HotKeys]]] =
    RESPRead[OrNull[Records3], Option[Seq[HotKeys]]]

  private[protocol] final def argumentsOf(protocol: Single[Any]): List[String] =
    protocol.command :: protocol.parameters.toList.collect { case Bulk(s) => s }
}

/** SLOWLOG, under `slowlog`: Redis 6.2 */
trait SlowLogCommands {
  import ServerInspection.LogEntry6_2

  val help: Single[Seq[String]] = Protocol.help("SLOWLOG")

  /** The 10 most recent entries */
  val get: Single[Seq[LogEntry6_2]]                = Protocol("SLOWLOG", "GET").as(using RESPRead.instance(ServerInspection.logEntries6_2))
  def get(count: PosInt): Single[Seq[LogEntry6_2]] =
    Protocol("SLOWLOG", "GET" *: count *: EmptyTuple).as(using RESPRead.instance(ServerInspection.logEntries6_2))
  val len: Single[NonNegLong] = Protocol("SLOWLOG", "LEN").as[Num, NonNegLong]
  val reset: Single[OK]       = Protocol("SLOWLOG", "RESET").as[Str, OK]
}

/** SLOWLOG of Redis 8.10, whose entries also have how many arguments their command had */
trait SlowLogCommands8_10 extends SlowLogCommands {
  import ServerInspection.LogEntry8_10

  override val get: Single[Seq[LogEntry8_10]] = Protocol("SLOWLOG", "GET").as(using RESPRead.instance(ServerInspection.logEntries8_10))
  override def get(count: PosInt): Single[Seq[LogEntry8_10]] =
    Protocol("SLOWLOG", "GET" *: count *: EmptyTuple).as(using RESPRead.instance(ServerInspection.logEntries8_10))
}

/** SLOWLOG: Redis 6.2 */
trait ServerInspectionCoreP extends Features {

  override private[laserdisc] def supported: List[String] =
    super.supported ++ List("SLOWLOG GET", "SLOWLOG HELP", "SLOWLOG LEN", "SLOWLOG RESET")

  val slowlog: SlowLogCommands = new SlowLogCommands {}

}

/** MEMORY without DOCTOR and PURGE, under `memory`. Redis 6.2 */
trait MemoryCoreCommands extends Features {
  import ServerInspection.MemoryStats

  override private[laserdisc] def supported: List[String] =
    super.supported ++ List("MEMORY HELP", "MEMORY MALLOC-STATS", "MEMORY STATS", "MEMORY USAGE: SAMPLES")

  val help: Single[Seq[String]] = Protocol.help("MEMORY")

  /** The memory allocator's own statistics, as text */
  val mallocstats: Single[String] = Protocol("MEMORY", "MALLOC-STATS").as[Bulk, String].whenRESP3[Verbatim]

  val stats: Single[MemoryStats] = Protocol("MEMORY", "STATS")
    .as(using RESPRead.instance(ServerInspection.memoryStats))
    .whenRESP3(using RESPRead.instance(ServerInspection.memoryStats.resp3))

  /** How many bytes the key and its value use, or `None` when it doesn't exist */
  def usage(key: Key): SingleRO[Option[NonNegLong]] =
    Protocol("MEMORY", "USAGE" :: key.value :: Nil).asReadOnly[OrNullBulk[Num], Option[NonNegLong]].whenRESP3[OrNull[Num]]

  /** Like `usage`, estimating a collection from `samples` of its elements, or from all of them when 0 */
  def usage(key: Key, samples: NonNegInt): SingleRO[Option[NonNegLong]] =
    Protocol("MEMORY", "USAGE" *: key *: "SAMPLES" *: samples *: EmptyTuple)
      .asReadOnly[OrNullBulk[Num], Option[NonNegLong]]
      .whenRESP3[OrNull[Num]]
}

/** MEMORY, under `memory`. Redis 6.2 */
trait MemoryCommands extends MemoryCoreCommands {
  override private[laserdisc] def supported: List[String] = super.supported ++ List("MEMORY DOCTOR", "MEMORY PURGE")

  /** The server's advice about its memory use, as text */
  val doctor: Single[String] = Protocol("MEMORY", "DOCTOR").as[Bulk, String].whenRESP3[Verbatim]

  val purge: Single[OK] = Protocol("MEMORY", "PURGE").as[Str, OK]
}

/** MEMORY under `memory`, and MODULE under `module`. Redis 6.2 */
trait ServerInspectionBaseP extends ServerInspectionCoreP {
  override private[laserdisc] def supported: List[String] = super.supported ++ memory.supported ++ module.supported

  lazy val memory: MemoryCommands = new MemoryCommands {}

  lazy val module: ModuleCommands = new ModuleCommands {}
}

/** MODULE LIST, under `module`. Redis 6.2 */
trait ModuleListCommands extends Features {
  import ServerInspection.ModuleInfo6_2

  override private[laserdisc] def supported: List[String] = super.supported ++ List("MODULE LIST")

  val list: Single[Seq[ModuleInfo6_2]] =
    Protocol("MODULE", "LIST")
      .as(using RESPRead.instance(ServerInspection.moduleInfos6_2))
      .whenRESP3(using RESPRead.instance(ServerInspection.moduleInfos6_2RESP3))
}

/** MODULE LIST as Dragonfly replies: simple strings, and only a module's name and version */
trait ModuleListDragonflyCommands extends ModuleListCommands {
  override val list: Single[Seq[ServerInspection.ModuleInfo6_2]] =
    Protocol("MODULE", "LIST")
      .as(using RESPRead.instance(ServerInspection.moduleInfosDragonfly))
      .whenRESP3(using RESPRead.instance(ServerInspection.moduleInfosDragonflyRESP3))
}

/** MODULE LIST with each module's path and arguments: Redis 7.0 */
trait ModuleList7_0Commands extends ModuleListCommands {
  override val list: Single[Seq[ServerInspection.ModuleInfo7_0]] =
    Protocol("MODULE", "LIST")
      .as(using RESPRead.instance(ServerInspection.moduleInfos7_0))
      .whenRESP3(using RESPRead.instance(ServerInspection.moduleInfos7_0RESP3))
}

/** MODULE: Redis 6.2. Servers refuse LOAD and UNLOAD unless they were started with `enable-module-command` */
trait ModuleCommands extends ModuleListCommands {
  override private[laserdisc] def supported: List[String] =
    super.supported ++ List("MODULE HELP", "MODULE LOAD", "MODULE UNLOAD")

  val help: Single[Seq[String]] = Protocol.help("MODULE")

  /** Loads the module at that path on the server */
  def load(path: Key): Single[OK]                         = Protocol("MODULE", "LOAD" :: path.value :: Nil).as[Str, OK]
  def load(path: Key, args: OneOrMore[Value]): Single[OK] =
    Protocol("MODULE", Bulk("LOAD") :: Bulk(path.value) :: args.value.map(_.bulk)).as[Str, OK]

  /** Unloads the module of that name */
  def unload(name: Key): Single[OK] = Protocol("MODULE", "UNLOAD" :: name.value :: Nil).as[Str, OK]
}

/** MODULE LOADEX: Redis 7.0 */
trait ModuleLoadExCommands extends Features {
  override private[laserdisc] def supported: List[String] = super.supported ++ List("MODULE LOADEX: ARGS CONFIG")

  private def configs(values: OneOrMore[(Key, Value)]): List[Bulk] =
    values.value.flatMap { case (name, value) => List(Bulk("CONFIG"), Bulk(name.value), value.bulk) }
  private def arguments(values: OneOrMore[Value]): List[Bulk] = Bulk("ARGS") :: values.value.map(_.bulk)

  /** Loads the module at that path on the server, setting its configuration */
  def loadex(path: Key): Single[OK]                                  = Protocol("MODULE", "LOADEX" :: path.value :: Nil).as[Str, OK]
  def loadex(path: Key, config: OneOrMore[(Key, Value)]): Single[OK] =
    Protocol("MODULE", Bulk("LOADEX") :: Bulk(path.value) :: configs(config)).as[Str, OK]
  def loadexargs(path: Key, args: OneOrMore[Value]): Single[OK] =
    Protocol("MODULE", Bulk("LOADEX") :: Bulk(path.value) :: arguments(args)).as[Str, OK]
  def loadex(path: Key, config: OneOrMore[(Key, Value)], args: OneOrMore[Value]): Single[OK] =
    Protocol("MODULE", Bulk("LOADEX") :: Bulk(path.value) :: (configs(config) ++ arguments(args))).as[Str, OK]
}

/** LATENCY LATEST: Redis 6.2 */
trait LatencyLatestCommands extends Features {
  import ServerInspection.LatencyEvent

  override private[laserdisc] def supported: List[String] = super.supported ++ List("LATENCY LATEST")

  val latest: Single[Seq[LatencyEvent]] = Protocol("LATENCY", "LATEST").as(using RESPRead.instance(ServerInspection.latencyEvents))
}

/** LATENCY: Redis 6.2 */
trait LatencyCommands extends LatencyLatestCommands {
  import ServerInspection.LatencySample

  override private[laserdisc] def supported: List[String] =
    super.supported ++ List("LATENCY DOCTOR", "LATENCY GRAPH", "LATENCY HELP", "LATENCY HISTORY", "LATENCY RESET")

  val help: Single[Seq[String]] = Protocol.help("LATENCY")

  /** The server's advice about its latency, as text */
  val doctor: Single[String] = Protocol("LATENCY", "DOCTOR").as[Bulk, String].whenRESP3[Verbatim]

  /** A graph of an event's latency, as text */
  def graph(event: Key): Single[String] = Protocol("LATENCY", "GRAPH" :: event.value :: Nil).as[Bulk, String].whenRESP3[Verbatim]

  def history(event: Key): Single[Seq[LatencySample]] =
    Protocol("LATENCY", "HISTORY" :: event.value :: Nil).as(using RESPRead.instance(ServerInspection.latencySamples))

  /** Forgets every event, or the given ones, and replies how many it forgot */
  val reset: Single[NonNegInt]                         = Protocol("LATENCY", "RESET").as[Num, NonNegInt]
  def reset(events: OneOrMore[Key]): Single[NonNegInt] = Protocol("LATENCY", "RESET" :: events.value.map(_.value)).as[Num, NonNegInt]
}

/** LATENCY HISTOGRAM: Redis 7.0 */
trait LatencyHistogramCommands extends Features {
  import ServerInspection.LatencyHistogram

  override private[laserdisc] def supported: List[String] = super.supported ++ List("LATENCY HISTOGRAM")

  /** The histogram of every command that ran, or of the given ones, by command name */
  val histogram: Single[Map[String, LatencyHistogram]] =
    Protocol("LATENCY", "HISTOGRAM")
      .as(using RESPRead.instance(ServerInspection.latencyHistograms))
      .whenRESP3(using RESPRead.instance(ServerInspection.latencyHistogramsRESP3))
  def histogram(commands: OneOrMore[Key]): Single[Map[String, LatencyHistogram]] =
    Protocol("LATENCY", "HISTOGRAM" :: commands.value.map(_.value))
      .as(using RESPRead.instance(ServerInspection.latencyHistograms))
      .whenRESP3(using RESPRead.instance(ServerInspection.latencyHistogramsRESP3))
}

/** LATENCY HISTOGRAM as Dragonfly replies: an array, under either protocol */
trait LatencyHistogramDragonflyCommands extends LatencyHistogramCommands {
  import ServerInspection.LatencyHistogram

  override val histogram: Single[Map[String, LatencyHistogram]] =
    Protocol("LATENCY", "HISTOGRAM").as(using RESPRead.instance(ServerInspection.latencyHistograms))
  override def histogram(commands: OneOrMore[Key]): Single[Map[String, LatencyHistogram]] =
    Protocol("LATENCY", "HISTOGRAM" :: commands.value.map(_.value)).as(using RESPRead.instance(ServerInspection.latencyHistograms))
}

/** COMMAND without GETKEYS: Redis 6.2 */
trait CommandCoreCommands extends Features {
  import ServerInspection.CommandInfo6_2

  override private[laserdisc] def supported: List[String] =
    super.supported ++ List("COMMAND COUNT", "COMMAND HELP", "COMMAND INFO")

  val help: Single[Seq[String]] = Protocol.help("COMMAND")

  val count: Single[NonNegInt] = Protocol("COMMAND", "COUNT").as[Num, NonNegInt]

  /** The information of each command, or `None` for a name the server doesn't know */
  def info(names: OneOrMore[Key]): Single[Seq[Option[CommandInfo6_2]]] =
    Protocol("COMMAND", "INFO" :: names.value.map(_.value))
      .as(using RESPRead.instance(ServerInspection.commandInfos6_2))
      .whenRESP3(using RESPRead.instance(ServerInspection.commandInfos6_2RESP3))
}

/** COMMAND INFO as Dragonfly replies: the name as a simple string, and arrays under either protocol */
trait CommandInfoDragonflyCommands extends CommandCoreCommands {
  override def info(names: OneOrMore[Key]): Single[Seq[Option[ServerInspection.CommandInfo6_2]]] =
    Protocol("COMMAND", "INFO" :: names.value.map(_.value))
      .as(using RESPRead.instance(ServerInspection.commandInfosDragonfly))
      .whenRESP3(using RESPRead.instance(ServerInspection.commandInfosDragonflyRESP3))
}

/** COMMAND INFO with each command's tips, key specifications and subcommands: Redis 7.0 */
trait CommandInfo7_0Commands extends CommandCoreCommands {
  // under RESP3, Redis sends no subcommands as an empty set, and Valkey as an empty array
  protected def commandInfosRESP3: RESPRead.Aux[RESP, Seq[Option[ServerInspection.CommandInfo7_0]]] =
    RESPRead.anyReply(RESPRead.instance(ServerInspection.commandInfos7_0RESP3))

  override def info(names: OneOrMore[Key]): Single[Seq[Option[ServerInspection.CommandInfo7_0]]] =
    Protocol("COMMAND", "INFO" :: names.value.map(_.value))
      .as(using RESPRead.instance(ServerInspection.commandInfos7_0))
      .whenRESP3(using commandInfosRESP3)
}

/** COMMAND INFO as Valkey replies under RESP3, with no subcommands as an empty array */
trait CommandInfoValkeyCommands extends CommandInfo7_0Commands {
  override protected def commandInfosRESP3: RESPRead.Aux[RESP, Seq[Option[ServerInspection.CommandInfo7_0]]] =
    RESPRead.anyReply(RESPRead.instance(ServerInspection.commandInfosValkeyRESP3))
}

/** COMMAND: Redis 6.2 */
trait CommandCommands extends CommandCoreCommands {
  override private[laserdisc] def supported: List[String] = super.supported ++ List("COMMAND GETKEYS")

  /** The keys a command would use, without running it */
  def getkeys(command: Single[Any]): Single[Seq[Key]] =
    Protocol("COMMAND", "GETKEYS" :: ServerInspection.argumentsOf(command)).as[Arr.Of[Bulk], Seq[Key]]
}

/** COMMAND DOCS, COMMAND LIST and COMMAND GETKEYSANDFLAGS: Redis 7.0 */
trait CommandListCommands extends Features {
  import ServerInspection.{CommandDoc, CommandFilter, KeyAndFlags}

  override private[laserdisc] def supported: List[String] =
    super.supported ++ List("COMMAND DOCS", "COMMAND GETKEYSANDFLAGS", "COMMAND LIST: ACLCAT FILTERBY MODULE PATTERN")

  /** The documentation of every command, or of the given ones, leaving out names the server doesn't know */
  lazy val docs: Single[Seq[CommandDoc]]                   = Protocol("COMMAND", "DOCS").as(using docsRead).whenRESP3(using docsRead3)
  def docs(names: OneOrMore[Key]): Single[Seq[CommandDoc]] =
    Protocol("COMMAND", "DOCS" :: names.value.map(_.value)).as(using docsRead).whenRESP3(using docsRead3)

  private def docsRead  = RESPRead.instance(ServerInspection.commandDocs)
  private def docsRead3 = RESPRead.instance(ServerInspection.commandDocsRESP3)

  /** The keys a command would use, with what it would do to each, without running it */
  def getkeysandflags(command: Single[Any]): Single[Seq[KeyAndFlags]] =
    Protocol("COMMAND", "GETKEYSANDFLAGS" :: ServerInspection.argumentsOf(command))
      .as(using RESPRead.instance(ServerInspection.keysAndFlags))
      .whenRESP3(using RESPRead.instance(ServerInspection.keysAndFlagsRESP3))

  /** The names of every command, or of those the filter keeps */
  val list: Single[Seq[String]]                        = Protocol("COMMAND", "LIST").as[Arr.Of[Bulk], Seq[String]]
  def list(filter: CommandFilter): Single[Seq[String]] = Protocol("COMMAND", "LIST" :: filter.params).as[Arr.Of[Bulk], Seq[String]]
}

/** HOTKEYS: Redis 8.6 */
trait HotKeysCommands extends Features {
  import ServerInspection.{HotKeys, HotKeysMetrics, HotKeysOptions}

  override private[laserdisc] def supported: List[String] =
    super.supported ++ List(
      "HOTKEYS GET",
      "HOTKEYS HELP",
      "HOTKEYS RESET",
      "HOTKEYS START: COUNT CPU DURATION METRICS NET SAMPLE SLOTS",
      "HOTKEYS STOP"
    )

  /** Redis 8.6.1 */
  val help: Single[Seq[String]] = Protocol.help("HOTKEYS")

  def start(metrics: HotKeysMetrics): Single[OK]                          = Protocol("HOTKEYS", "START" :: metrics.params).as[Str, OK]
  def start(metrics: HotKeysMetrics, options: HotKeysOptions): Single[OK] =
    Protocol("HOTKEYS", "START" :: metrics.params ++ options.params).as[Str, OK]

  val stop: Single[OK] = Protocol("HOTKEYS", "STOP").as[Str, OK]

  /** The reports of the tracking, or `None` when there's none to report */
  val get: Single[Option[Seq[HotKeys]]] =
    Protocol("HOTKEYS", "GET").as(using ServerInspection.maybeHotKeys).whenRESP3(using ServerInspection.maybeHotKeysRESP3)

  /** Frees what the tracking used */
  val reset: Single[OK] = Protocol("HOTKEYS", "RESET").as[Str, OK]
}

/** COMMANDLOG: Valkey 8.1 */
trait CommandLogCommands extends Features {
  import ServerInspection.CommandLogType

  override private[laserdisc] def supported: List[String] =
    super.supported ++ List(
      "COMMANDLOG GET: LARGE-REPLY LARGE-REQUEST SLOW",
      "COMMANDLOG HELP",
      "COMMANDLOG LEN: LARGE-REPLY LARGE-REQUEST SLOW",
      "COMMANDLOG RESET: LARGE-REPLY LARGE-REQUEST SLOW"
    )

  val help: Single[Seq[String]] = Protocol.help("COMMANDLOG")

  /** Every entry of the log, as its type says */
  def get[E](log: CommandLogType[E]): Single[Seq[E]] =
    Protocol("COMMANDLOG", "GET" *: -1 *: log.name *: EmptyTuple).as(using RESPRead.instance(log.entries))
  def get[E](log: CommandLogType[E], count: PosInt): Single[Seq[E]] =
    Protocol("COMMANDLOG", "GET" *: count *: log.name *: EmptyTuple).as(using RESPRead.instance(log.entries))

  def len(log: CommandLogType[?]): Single[NonNegLong] = Protocol("COMMANDLOG", "LEN" *: log.name *: EmptyTuple).as[Num, NonNegLong]

  def reset(log: CommandLogType[?]): Single[OK] = Protocol("COMMANDLOG", "RESET" *: log.name *: EmptyTuple).as[Str, OK]
}
