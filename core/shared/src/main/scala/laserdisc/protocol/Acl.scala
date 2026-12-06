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

import Protocol.Single

/** The replies and rules of ACL */
object Acl {

  /** The rules of ACL SETUSER about what a user may use, applied in order: the keys and channels, and the commands. Patterns are globs,
    * commands are names like `get`, and categories names like `string`. A selector holds only these
    */
  sealed trait PermissionRules[Self] {
    def params: List[String]
    protected def next(params: List[String]): Self

    protected final def add(rule: String): Self = next(params :+ rule)

    def keys(pattern: AclPattern): Self            = add(s"~${pattern.value}")
    def allKeys: Self                              = add("allkeys")
    def resetKeys: Self                            = add("resetkeys")
    def channels(pattern: AclPattern): Self        = add(s"&${pattern.value}")
    def allChannels: Self                          = add("allchannels")
    def resetChannels: Self                        = add("resetchannels")
    def allow(command: AclCommand): Self           = add(s"+${command.value}")
    def deny(command: AclCommand): Self            = add(s"-${command.value}")
    def allowCategory(category: AclCategory): Self = add(s"+@${category.value}")
    def denyCategory(category: AclCategory): Self  = add(s"-@${category.value}")
    def allCommands: Self                          = add("allcommands")
    def noCommands: Self                           = add("nocommands")
  }

  /** The rules of ACL SETUSER that every server has: also whether the user is on, and its passwords */
  sealed trait BaseRules[Self] extends PermissionRules[Self] {
    def on: Self                            = add("on")
    def off: Self                           = add("off")
    def nopass: Self                        = add("nopass")
    def resetpass: Self                     = add("resetpass")
    def password(password: Key): Self       = add(s">${password.value}")
    def removePassword(password: Key): Self = add(s"<${password.value}")
  }

  /** The rules of Redis and Valkey: also passwords given by their SHA-256, and `reset` */
  sealed trait Rules[Self] extends BaseRules[Self] {
    def hashedPassword(sha256: Sha256): Self       = add(s"#${sha256.value}")
    def removeHashedPassword(sha256: Sha256): Self = add(s"!${sha256.value}")

    /** Removes every rule, leaving the user off, without passwords, keys, channels or commands */
    def reset: Self = add("reset")
  }

  /** The rules of Redis 6.2 */
  final class AclRules private (val params: List[String]) extends Rules[AclRules] {
    override protected def next(params: List[String]): AclRules = new AclRules(params)
  }
  object AclRules {

    /** No rules, which creates the user as it is: off, without passwords, keys, channels or commands */
    final val none: AclRules = new AclRules(Nil)
  }

  /** Rules that add keys that may only be read or only be written, or both, which is the same as `keys` */
  sealed trait KeyPermissionRules[Self] extends PermissionRules[Self] {
    def readKeys(pattern: AclPattern): Self      = add(s"%R~${pattern.value}")
    def writeKeys(pattern: AclPattern): Self     = add(s"%W~${pattern.value}")
    def readWriteKeys(pattern: AclPattern): Self = add(s"%RW~${pattern.value}")
  }

  /** Rules that limit the databases a user, or a selector, may use: Valkey 9.1 */
  sealed trait DatabaseRules[Self] extends PermissionRules[Self] {
    def allDatabases: Self = add("alldbs")

    /** Only these databases, instead of the ones allowed before */
    def databases(indexes: OneOrMore[DbIndex]): Self = add(indexes.value.map(Show[DbIndex].show).mkString("db=", ",", ""))
    def resetDatabases: Self                         = add("resetdbs")
  }

  /** Rules that add selectors: other sets of permissions a command may match instead. A selector has no passwords, and isn't on or off */
  sealed trait SelectorRules[Self, Selector <: PermissionRules[Selector]] extends KeyPermissionRules[Self] {
    // the server splits a selector into its rules again, taking quotes and backslashes out: each rule is quoted, so it stays as it is
    def selector(rules: Selector): Self = add(rules.params.map(quoted).mkString("(", " ", ")"))

    private def quoted(rule: String): String = "\"" + rule.replace("\\", "\\\\").replace("\"", "\\\"") + "\""
    def clearSelectors: Self                 = add("clearselectors")
  }

  /** The permissions of a selector of Redis 7.0 */
  final class AclSelectorRules private (val params: List[String]) extends KeyPermissionRules[AclSelectorRules] {
    override protected def next(params: List[String]): AclSelectorRules = new AclSelectorRules(params)
  }
  private[laserdisc] object AclSelectorRules {
    final val none: AclSelectorRules = new AclSelectorRules(Nil)
  }

  /** The permissions of a selector of Valkey 9.1, with the databases it may use */
  final class AclSelectorRulesWithDatabases private (val params: List[String])
      extends KeyPermissionRules[AclSelectorRulesWithDatabases]
      with DatabaseRules[AclSelectorRulesWithDatabases] {
    override protected def next(params: List[String]): AclSelectorRulesWithDatabases = new AclSelectorRulesWithDatabases(params)
  }
  private[laserdisc] object AclSelectorRulesWithDatabases {
    final val none: AclSelectorRulesWithDatabases = new AclSelectorRulesWithDatabases(Nil)
  }

  /** The rules of Redis 7.0, with keys that may only be read or only be written, and selectors */
  final class AclRulesWithSelectors private (val params: List[String])
      extends Rules[AclRulesWithSelectors]
      with SelectorRules[AclRulesWithSelectors, AclSelectorRules] {
    override protected def next(params: List[String]): AclRulesWithSelectors = new AclRulesWithSelectors(params)
  }
  private[laserdisc] object AclRulesWithSelectors {
    final val none: AclRulesWithSelectors = new AclRulesWithSelectors(Nil)
  }

  /** The rules of Dragonfly, which add keys that may only be read or only be written, but not selectors. Dragonfly refuses `reset` and
    * passwords given by their SHA-256
    */
  final class AclDragonflyRules private (val params: List[String])
      extends BaseRules[AclDragonflyRules]
      with KeyPermissionRules[AclDragonflyRules] {
    override protected def next(params: List[String]): AclDragonflyRules = new AclDragonflyRules(params)
  }
  private[laserdisc] object AclDragonflyRules {
    final val none: AclDragonflyRules = new AclDragonflyRules(Nil)
  }

  /** The rules of Valkey 9.1, which add the databases a user, or a selector, may use */
  final class AclRulesWithDatabases private (val params: List[String])
      extends Rules[AclRulesWithDatabases]
      with SelectorRules[AclRulesWithDatabases, AclSelectorRulesWithDatabases]
      with DatabaseRules[AclRulesWithDatabases] {
    override protected def next(params: List[String]): AclRulesWithDatabases = new AclRulesWithDatabases(params)
  }
  private[laserdisc] object AclRulesWithDatabases {
    final val none: AclRulesWithDatabases = new AclRulesWithDatabases(Nil)
  }

  /** A set of rules of a user's selectors, from Redis 7.0 */
  sealed trait AclSelector7_0 {
    def commands: String
    def keys: String
    def channels: String
  }

  /** A set of rules of a user's selectors from Valkey 9.1, with the databases it may use, `alldbs` when not limited */
  sealed trait AclSelectorValkey9_1 extends AclSelector7_0 {
    def databases: String
  }

  /** ACL GETUSER: the user's flags (like `on`), the SHA-256 of its passwords, and its command, key and channel rules, as rule text like
    * `~app:*`
    */
  sealed trait AclUser6_2 {
    def flags: Seq[String]
    def passwords: Seq[String]
    def commands: String
    def keys: String
    def channels: String
  }

  /** ACL GETUSER from Redis 7.0, with the user's selectors */
  sealed trait AclUser7_0 extends AclUser6_2 {
    def selectors: Seq[AclSelector7_0]
  }

  /** ACL GETUSER from Valkey 9.1, with the databases the user, and each selector, may use, `alldbs` when not limited */
  sealed trait AclUserValkey9_1 extends AclUser7_0 {
    override def selectors: Seq[AclSelectorValkey9_1]
    def databases: String
  }

  private[laserdisc] final case class AclSelectorOf7_0(commands: String, keys: String, channels: String) extends AclSelector7_0
  private[laserdisc] final case class AclSelectorOfValkey9_1(commands: String, keys: String, channels: String, databases: String)
      extends AclSelectorValkey9_1
  private[laserdisc] final case class AclUserOf6_2(
      flags: Seq[String],
      passwords: Seq[String],
      commands: String,
      keys: String,
      channels: String
  ) extends AclUser6_2
  private[laserdisc] final case class AclUserOf7_0(
      flags: Seq[String],
      passwords: Seq[String],
      commands: String,
      keys: String,
      channels: String,
      selectors: Seq[AclSelector7_0]
  ) extends AclUser7_0
  private[laserdisc] final case class AclUserOfValkey9_1(
      flags: Seq[String],
      passwords: Seq[String],
      commands: String,
      keys: String,
      channels: String,
      selectors: Seq[AclSelectorValkey9_1],
      databases: String
  ) extends AclUserValkey9_1

  // Dragonfly sends the names and text as simple strings, under either protocol
  private final def dragonflyFields(what: String, reply: Arr): Either[RESPDecErr, Map[String, RESP]] =
    reply.elements.grouped(2).foldLeft[Either[RESPDecErr, Map[String, RESP]]](Right(Map.empty)) {
      case (Right(fields), Seq(Str(name), value)) => Right(fields + (name -> value))
      case (Right(_), other)                      =>
        Left(RESPDecErr(s"$what: expected a name as a simple string and its value, but was ${RESPDecErr.shown(other)}"))
      case (left, _) => left
    }
  private final def dragonflyField(what: String, fields: Map[String, RESP], name: String): Either[RESPDecErr, RESP] =
    fields.get(name).toRight(RESPDecErr(s"$what: missing field $name"))
  private final def dragonflyText(what: String, fields: Map[String, RESP], name: String): Either[RESPDecErr, String] =
    dragonflyField(what, fields, name).flatMap {
      case Str(s) => Right(s)
      case other  => Left(RESPDecErr(s"$what: field $name: expected a simple string, but was ${RESPDecErr.shown(other)}"))
    }

  // Dragonfly sends the flags as an array, the passwords and keys as a string of rules or an empty array for none, and the commands and
  // channels as a string of rules
  private implicit final val dragonflyUser: Read[Arr, AclUser6_2] = Read.instance { reply =>
    val what                                                 = "ACL user"
    def rulesOrNone(fields: Map[String, RESP], name: String) = dragonflyField(what, fields, name).flatMap {
      case Str(s)   => Right(s.split(' ').toList.filter(_.nonEmpty))
      case Arr(Nil) => Right(Nil)
      case other => Left(RESPDecErr(s"$what: field $name: expected a simple string or an empty array, but was ${RESPDecErr.shown(other)}"))
    }
    for {
      fields <- dragonflyFields(what, reply)
      flags  <- dragonflyField(what, fields, "flags").flatMap {
        case Arr(elements) if elements.forall(_.isInstanceOf[Str]) => Right(elements.collect { case Str(flag) => flag })
        case other => Left(RESPDecErr(s"$what: field flags: expected an array of simple strings, but was ${RESPDecErr.shown(other)}"))
      }
      passwords <- rulesOrNone(fields, "passwords")
      commands  <- dragonflyText(what, fields, "commands")
      keys      <- rulesOrNone(fields, "keys")
      channels  <- dragonflyText(what, fields, "channels")
    } yield AclUserOf6_2(flags, passwords, commands, keys.mkString(" "), channels)
  }
  private[protocol] final val maybeUserDragonfly: RESPRead.Aux[OrNullBulk[Arr], Option[AclUser6_2]] =
    RESPRead[OrNullBulk[Arr], Option[AclUser6_2]]
  private[protocol] final val maybeUserDragonflyRESP3: RESPRead.Aux[OrNull[Arr], Option[AclUser6_2]] =
    RESPRead[OrNull[Arr], Option[AclUser6_2]]

  // what keys and channels hold: Redis 6.2 lists bare patterns, Redis 7.0 replies with the rules themselves
  private final case class Patterns(withPrefix: String => String)
  private implicit final val bulkPatterns: Read[Bulk, Patterns]         = Read.infallible(bulk => Patterns(_ => bulk.value))
  private implicit final val barePatterns: Read[Arr.Of[Bulk], Patterns] = Read[Arr.Of[Bulk], Seq[String]].map { patterns =>
    Patterns(prefix => patterns.map(p => s"$prefix$p").mkString(" "))
  }

  private final def selector(f: Fields): Either[RESPDecErr, AclSelectorOf7_0] =
    for {
      commands <- f.bulk[String]("commands")
      keys     <- f.bulk[String]("keys")
      channels <- f.bulk[String]("channels")
    } yield AclSelectorOf7_0(commands, keys, channels)
  private implicit final val selector7_0: RecordRead[AclSelector7_0]             = Read.record("ACL selector")(selector)
  private implicit final val selectorValkey9_1: RecordRead[AclSelectorValkey9_1] = Read.record("ACL selector") { f =>
    for {
      sel       <- selector(f)
      databases <- f.bulk[String]("databases")
    } yield AclSelectorOfValkey9_1(sel.commands, sel.keys, sel.channels, databases)
  }
  // no such user is a null bulk string, or RESP3's nil
  private final def maybeUser[U](read: Read[Record, U]): RESPRead.Aux[OrNullBulk[Record], Option[U]] = {
    implicit val user: Read[Record, U] = read
    RESPRead[OrNullBulk[Record], Option[U]]
  }
  private final def maybeUserRESP3[U](read: RecordRead[U]): RESPRead.Aux[OrNull[Record3], Option[U]] = {
    implicit val user: Read[Record3, U] = read.resp3
    RESPRead[OrNull[Record3], Option[U]]
  }

  // what Redis 6.2 replies, which also takes what later versions reply, so that a server can be upgraded before the import moves on
  private final val user6_2: RecordRead[AclUser6_2] = Read.record("ACL user") { f =>
    for {
      flags     <- f[Arr.Of[Bulk], Uniq.Of[Bulk], Seq[String]]("flags")
      passwords <- f[Arr.Of[Bulk], Seq[String]]("passwords")
      commands  <- f.bulk[String]("commands")
      keys      <- f[OneOf[Bulk *: Arr.Of[Bulk] *: EmptyTuple], Patterns]("keys")
      channels  <- f[OneOf[Bulk *: Arr.Of[Bulk] *: EmptyTuple], Patterns]("channels")
    } yield AclUserOf6_2(flags, passwords, commands, keys.withPrefix("~"), channels.withPrefix("&"))
  }
  private[protocol] final val maybeUser6_2: RESPRead.Aux[OrNullBulk[Record], Option[AclUser6_2]]   = maybeUser(user6_2)
  private[protocol] final val maybeUser6_2RESP3: RESPRead.Aux[OrNull[Record3], Option[AclUser6_2]] = maybeUserRESP3(user6_2)

  // Redis 7.0 replies with the rules, and with the selectors
  private final def user7_0(f: Fields): Either[RESPDecErr, AclUserOf6_2] =
    for {
      flags     <- f[Arr.Of[Bulk], Uniq.Of[Bulk], Seq[String]]("flags")
      passwords <- f[Arr.Of[Bulk], Seq[String]]("passwords")
      commands  <- f.bulk[String]("commands")
      keys      <- f.bulk[String]("keys")
      channels  <- f.bulk[String]("channels")
    } yield AclUserOf6_2(flags, passwords, commands, keys, channels)
  private final val userOf7_0: RecordRead[AclUser7_0] = Read.record("ACL user") { f =>
    for {
      u         <- user7_0(f)
      selectors <- f[Records, Records3, Seq[AclSelector7_0]]("selectors")
    } yield AclUserOf7_0(u.flags, u.passwords, u.commands, u.keys, u.channels, selectors)
  }
  private[protocol] final val maybeUser7_0: RESPRead.Aux[OrNullBulk[Record], Option[AclUser7_0]]   = maybeUser(userOf7_0)
  private[protocol] final val maybeUser7_0RESP3: RESPRead.Aux[OrNull[Record3], Option[AclUser7_0]] = maybeUserRESP3(userOf7_0)

  // Valkey 9.1 adds the databases, to the user and to each selector
  private final val userValkey9_1: RecordRead[AclUserValkey9_1] = Read.record("ACL user") { f =>
    for {
      u         <- user7_0(f)
      selectors <- f[Records, Records3, Seq[AclSelectorValkey9_1]]("selectors")
      databases <- f.bulk[String]("databases")
    } yield AclUserOfValkey9_1(u.flags, u.passwords, u.commands, u.keys, u.channels, selectors, databases)
  }
  private[protocol] final val maybeUserValkey9_1: RESPRead.Aux[OrNullBulk[Record], Option[AclUserValkey9_1]]   = maybeUser(userValkey9_1)
  private[protocol] final val maybeUserValkey9_1RESP3: RESPRead.Aux[OrNull[Record3], Option[AclUserValkey9_1]] =
    maybeUserRESP3(userValkey9_1)

  /** An entry of ACL LOG: what was denied (`reason` like `auth` or `command`, `object` the command, key or channel), to whom, how many
    * times and how long ago
    */
  sealed trait AclLogEntry6_2 {
    def count: Long
    def reason: String
    def context: String
    def denied: String
    def username: String
    def ageSeconds: Double
    def clientInfo: String
  }

  /** An entry of ACL LOG from Redis 7.2: also its id, and when it was created and last updated, in milliseconds */
  sealed trait AclLogEntry7_2 extends AclLogEntry6_2 {
    def entryId: Long
    def createdAt: Long
    def updatedAt: Long
  }

  /** An entry of ACL LOG on Dragonfly: what was denied (`reason` `AUTH`, `COMMAND` or `KEY`, `object` the command), to whom, how long ago,
    * and when it was created, in nanoseconds since the epoch
    */
  sealed trait AclLogEntryDragonfly {
    def reason: String
    def denied: String
    def username: String
    def ageSeconds: Double
    def clientInfo: String
    def createdAt: Long
  }

  private[laserdisc] final case class AclLogEntryOf6_2(
      count: Long,
      reason: String,
      context: String,
      denied: String,
      username: String,
      ageSeconds: Double,
      clientInfo: String
  ) extends AclLogEntry6_2
  private[laserdisc] final case class AclLogEntryOf7_2(
      count: Long,
      reason: String,
      context: String,
      denied: String,
      username: String,
      ageSeconds: Double,
      clientInfo: String,
      entryId: Long,
      createdAt: Long,
      updatedAt: Long
  ) extends AclLogEntry7_2

  private final def logEntry(f: Fields): Either[RESPDecErr, AclLogEntryOf6_2] =
    for {
      count    <- f.num[Long]("count")
      reason   <- f.bulk[String]("reason")
      context  <- f.bulk[String]("context")
      denied   <- f.bulk[String]("object")
      username <- f.bulk[String]("username")
      age      <- f[Bulk, Dbl, Double]("age-seconds")
      info     <- f.bulk[String]("client-info")
    } yield AclLogEntryOf6_2(count, reason, context, denied, username, age, info)
  private implicit final val logEntry6_2: RecordRead[AclLogEntry6_2] = Read.record("ACL log entry")(logEntry)
  private implicit final val logEntry7_2: RecordRead[AclLogEntry7_2] = Read.record("ACL log entry") { f =>
    for {
      e         <- logEntry(f)
      entryId   <- f.num[Long]("entry-id")
      createdAt <- f.num[Long]("timestamp-created")
      updatedAt <- f.num[Long]("timestamp-last-updated")
    } yield AclLogEntryOf7_2(e.count, e.reason, e.context, e.denied, e.username, e.ageSeconds, e.clientInfo, entryId, createdAt, updatedAt)
  }
  private[protocol] final val logEntries6_2: Read[Records, Seq[AclLogEntry6_2]]       = Read[Records, Seq[AclLogEntry6_2]]
  private[protocol] final val logEntries6_2RESP3: Read[Records3, Seq[AclLogEntry6_2]] = Read[Records3, Seq[AclLogEntry6_2]]

  private[laserdisc] final case class AclLogEntryOfDragonfly(
      reason: String,
      denied: String,
      username: String,
      ageSeconds: Double,
      clientInfo: String,
      createdAt: Long
  ) extends AclLogEntryDragonfly

  // Dragonfly replies in simple strings, under either protocol, without a count or a context, and with only when the entry was created
  private implicit final val dragonflyLogEntry: Read[Arr, AclLogEntryDragonfly] = Read.instance { reply =>
    val what = "ACL log entry"
    for {
      fields   <- dragonflyFields(what, reply)
      reason   <- dragonflyText(what, fields, "reason")
      denied   <- dragonflyText(what, fields, "object")
      username <- dragonflyText(what, fields, "username")
      age      <- dragonflyText(what, fields, "age-seconds").flatMap { text =>
        ToDouble.unapply(text).toRight(RESPDecErr(s"$what: field age-seconds: expected a number, but was $text"))
      }
      info    <- dragonflyText(what, fields, "client-info")
      created <- dragonflyField(what, fields, "timestamp-created").flatMap {
        case Num(n) => Right(n)
        case other  => Left(RESPDecErr(s"$what: field timestamp-created: expected an integer, but was ${RESPDecErr.shown(other)}"))
      }
    } yield AclLogEntryOfDragonfly(reason, denied, username, age, info, created)
  }
  private[protocol] final val logEntriesDragonfly: RESPRead.Aux[Arr.Of[Arr], Seq[AclLogEntryDragonfly]] =
    RESPRead[Arr.Of[Arr], Seq[AclLogEntryDragonfly]]
  private[protocol] final val logEntries7_2: Read[Records, Seq[AclLogEntry7_2]]       = Read[Records, Seq[AclLogEntry7_2]]
  private[protocol] final val logEntries7_2RESP3: Read[Records3, Seq[AclLogEntry7_2]] = Read[Records3, Seq[AclLogEntry7_2]]
}

/** ACL: Redis 6.2 */
/** ACL without SETUSER, which takes rules that differ between servers */
trait AclCoreCommands extends Features {
  import Acl.AclUser6_2

  override private[laserdisc] def supported: List[String] =
    super.supported ++ List(
      "ACL CAT",
      "ACL DELUSER",
      "ACL GENPASS",
      "ACL GETUSER",
      "ACL HELP",
      "ACL LIST",
      "ACL LOAD",
      "ACL LOG: RESET",
      "ACL SAVE",
      "ACL SETUSER",
      "ACL USERS",
      "ACL WHOAMI"
    )

  val help: Single[Seq[String]] = Protocol.help("ACL")

  /** The ACL categories, or the commands of one */
  val cat: Single[Seq[String]]                = Protocol("ACL", "CAT").as[Arr.Of[Bulk], Seq[String]]
  def cat(category: Key): Single[Seq[String]] = Protocol("ACL", "CAT" :: category.value :: Nil).as[Arr.Of[Bulk], Seq[String]]

  /** Deletes the users, and replies how many it deleted */
  def deluser(users: OneOrMoreKeys): Single[NonNegLong] = Protocol("ACL", "DELUSER" :: users.value.map(_.value)).as[Num, NonNegLong]

  /** A random password, as hex: 256 bits, or `bits` */
  val genpass: Single[String]               = Protocol("ACL", "GENPASS").as[Bulk, String]
  def genpass(bits: PosInt): Single[String] =
    Protocol("ACL", "GENPASS" *: bits *: EmptyTuple).as[Bulk, String]

  /** The user's rules, or `None` when there's no such user */
  def getuser(user: Key): Single[Option[AclUser6_2]] =
    Protocol("ACL", "GETUSER" :: user.value :: Nil).as(using Acl.maybeUser6_2).whenRESP3(using Acl.maybeUser6_2RESP3)

  /** Every user's rules, as the lines of an ACL file */
  val list: Single[Seq[String]] = Protocol("ACL", "LIST").as[Arr.Of[Bulk], Seq[String]]

  val load: Single[OK] = Protocol("ACL", "LOAD").as[Str, OK]

  val logreset: Single[OK] = Protocol("ACL", "LOG" :: "RESET" :: Nil).as[Str, OK]

  val save: Single[OK] = Protocol("ACL", "SAVE").as[Str, OK]

  val users: Single[Seq[String]] = Protocol("ACL", "USERS").as[Arr.Of[Bulk], Seq[String]]

  val whoami: Single[String] = Protocol("ACL", "WHOAMI").as[Bulk, String]
}

/** ACL: Redis 6.2 */
trait AclCommands extends AclCoreCommands {
  import Acl.AclLogEntry6_2

  /** The 10 most recent denials, or `count` of them */
  val log: Single[Seq[AclLogEntry6_2]] =
    Protocol("ACL", "LOG").as(using RESPRead.instance(Acl.logEntries6_2)).whenRESP3(using RESPRead.instance(Acl.logEntries6_2RESP3))
  def log(count: PosInt): Single[Seq[AclLogEntry6_2]] =
    Protocol("ACL", "LOG" *: count *: EmptyTuple)
      .as(using RESPRead.instance(Acl.logEntries6_2))
      .whenRESP3(using RESPRead.instance(Acl.logEntries6_2RESP3))

  /** Creates the user, or changes it, applying the rules in order */
  def setuser(user: Key, rules: Acl.AclRules): Single[OK] = Protocol("ACL", "SETUSER" :: user.value :: rules.params).as[Str, OK]
}

/** ACL DRYRUN: Redis 7.0 */
trait AclDryRunCommands extends Features {
  override private[laserdisc] def supported: List[String] = super.supported ++ List("ACL DRYRUN")

  /** Whether the user may run the command, without running it: `None` when it may, or the reason when it may not */
  def dryrun(user: Key, command: Single[Any]): Single[Option[String]] =
    Protocol("ACL", "DRYRUN" :: user.value :: ServerInspection.argumentsOf(command)).as(using RESPRead.okOrMessage)
}

/** ACL as Dragonfly has it: without selectors, and it refuses the rules `reset`, `hashedPassword` and `removeHashedPassword` */
trait AclDragonflyCommands extends AclCoreCommands with AclDryRunCommands {

  override val cat: Single[Seq[String]]                = Protocol("ACL", "CAT").as[Arr.Of[Str], Seq[String]]
  override def cat(category: Key): Single[Seq[String]] = Protocol("ACL", "CAT" :: category.value :: Nil).as[Arr.Of[Str], Seq[String]]

  override val genpass: Single[String]               = Protocol("ACL", "GENPASS").as[Str, String]
  override def genpass(bits: PosInt): Single[String] = Protocol("ACL", "GENPASS" *: bits *: EmptyTuple).as[Str, String]

  override val list: Single[Seq[String]]  = Protocol("ACL", "LIST").as[Arr.Of[Str], Seq[String]]
  override val users: Single[Seq[String]] = Protocol("ACL", "USERS").as[Arr.Of[Str], Seq[String]]

  /** The user this connection is logged in as, without the "User is " Dragonfly says before it */
  override val whoami: Single[String] = {
    // in two steps, as Scala 2.12 doesn't map the command in the same expression here
    val protocol = Protocol("ACL", "WHOAMI").as[Bulk, String]
    protocol.map(_.stripPrefix("User is "))
  }

  override def getuser(user: Key): Single[Option[Acl.AclUser6_2]] =
    Protocol("ACL", "GETUSER" :: user.value :: Nil).as(using Acl.maybeUserDragonfly).whenRESP3(using Acl.maybeUserDragonflyRESP3)

  /** Every denial Dragonfly keeps, oldest first. It takes `count` but doesn't apply it */
  val log: Single[Seq[Acl.AclLogEntryDragonfly]]                = Protocol("ACL", "LOG").as(using Acl.logEntriesDragonfly)
  def log(count: PosInt): Single[Seq[Acl.AclLogEntryDragonfly]] =
    Protocol("ACL", "LOG" *: count *: EmptyTuple).as(using Acl.logEntriesDragonfly)

  /** Creates the user, or changes it, applying the rules in order */
  def setuser(user: Key, rules: Acl.AclDragonflyRules): Single[OK] =
    Protocol("ACL", "SETUSER" :: user.value :: rules.params).as[Str, OK]
}

/** ACL DRYRUN and ACL SETUSER with selectors: Redis 7.0 */
trait AclSelectorCommands extends AclCommands with AclDryRunCommands {
  import Acl.{AclRulesWithSelectors, AclUser7_0}

  override def getuser(user: Key): Single[Option[AclUser7_0]] =
    Protocol("ACL", "GETUSER" :: user.value :: Nil).as(using Acl.maybeUser7_0).whenRESP3(using Acl.maybeUser7_0RESP3)

  def setuser(user: Key, rules: AclRulesWithSelectors): Single[OK] =
    Protocol("ACL", "SETUSER" :: user.value :: rules.params).as[Str, OK]
}

/** ACL LOG with each entry's id and when it was created and last updated: Redis 7.2 */
trait AclLog7_2Commands extends AclCommands {
  import Acl.AclLogEntry7_2

  override val log: Single[Seq[AclLogEntry7_2]] =
    Protocol("ACL", "LOG").as(using RESPRead.instance(Acl.logEntries7_2)).whenRESP3(using RESPRead.instance(Acl.logEntries7_2RESP3))
  override def log(count: PosInt): Single[Seq[AclLogEntry7_2]] =
    Protocol("ACL", "LOG" *: count *: EmptyTuple)
      .as(using RESPRead.instance(Acl.logEntries7_2))
      .whenRESP3(using RESPRead.instance(Acl.logEntries7_2RESP3))
}

/** ACL SETUSER with the databases a user may use, and ACL GETUSER with them: Valkey 9.1 */
trait AclDatabaseCommands extends AclSelectorCommands {
  override def getuser(user: Key): Single[Option[Acl.AclUserValkey9_1]] =
    Protocol("ACL", "GETUSER" :: user.value :: Nil).as(using Acl.maybeUserValkey9_1).whenRESP3(using Acl.maybeUserValkey9_1RESP3)

  def setuser(user: Key, rules: Acl.AclRulesWithDatabases): Single[OK] =
    Protocol("ACL", "SETUSER" :: user.value :: rules.params).as[Str, OK]
}
