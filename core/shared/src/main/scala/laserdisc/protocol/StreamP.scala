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

object StreamP {

  /** A part of a stream id: a whole number from 0 to 2^64^ - 1, as the server keeps both parts unsigned. It's kept in a `Long`, so the
    * numbers above `Long.MaxValue` come from text or a `BigInt`
    */
  final class IdPart private (private val bits: Long) {
    def toBigInt: BigInt = if (bits >= 0L) BigInt(bits) else BigInt(bits) + IdPart.range

    override def equals(other: Any): Boolean = other match {
      case that: IdPart => bits == that.bits
      case _            => false
    }
    override def hashCode: Int    = java.lang.Long.hashCode(bits)
    override def toString: String = java.lang.Long.toUnsignedString(bits)
  }
  object IdPart {
    private val range = BigInt(1) << 64

    final val zero: IdPart = new IdPart(0L)
    final val max: IdPart  = new IdPart(-1L)

    def apply(n: NonNegLong): IdPart = new IdPart(n.value)

    def from(n: BigInt): Either[String, IdPart] =
      if (n >= 0 && n < range) Right(new IdPart(n.longValue)) else Left(s"A part of a stream id goes from 0 to 2^64 - 1, but was $n")

    /** Only digits, as the server sends them */
    def from(text: String): Either[String, IdPart] =
      if (text.nonEmpty && text.length <= 20 && text.forall(c => c >= '0' && c <= '9')) from(BigInt(text))
      else Left(s"A part of a stream id is up to 20 digits, but was $text")

    implicit final val idPartShow: Show[IdPart]         = Show.instance(p => java.lang.Long.toUnsignedString(p.bits))
    implicit final val idPartOrdering: Ordering[IdPart] =
      Ordering.fromLessThan((a, b) => java.lang.Long.compareUnsigned(a.bits, b.bits) < 0)
  }

  /** The id of a stream entry: the time it was added, in milliseconds, and a sequence number for entries added in the same millisecond */
  final case class Id(milliseconds: IdPart, sequence: IdPart)
  object Id {
    // the largest id a stream can have
    private[protocol] final val largest: Id = Id(IdPart.max, IdPart.max)

    private final val IdRegex = raw"(\d+)-(\d+)".r

    def apply(milliseconds: NonNegLong, sequence: NonNegLong): Id = Id(IdPart(milliseconds), IdPart(sequence))

    implicit final val idShow: Show[Id] =
      Show.instance(id => s"${Show[IdPart].show(id.milliseconds)}-${Show[IdPart].show(id.sequence)}")
    implicit final val bulk2IdRead: Read[Bulk, Id] = Read.instance {
      case Bulk(s @ IdRegex(ms, seq)) =>
        IdPart.from(ms).flatMap(m => IdPart.from(seq).map(Id(m, _))).leftMap(e => RESPDecErr(s"Read[Bulk, Id], $e in $s"))
      case other => Left(RESPDecErr(s"Read[Bulk, Id], expected a stream id but was ${RESPDecErr.shown(other)}"))
    }
  }

  /** The id of an entry to add at the given milliseconds, for XADD: the server picks the sequence */
  final case class IdAt private[laserdisc] (milliseconds: IdPart)
  trait IdAtBuilders {
    def apply(milliseconds: NonNegLong): IdAt
    def apply(milliseconds: IdPart): IdAt
  }
  private[laserdisc] object IdAt extends IdAtBuilders {
    def apply(milliseconds: NonNegLong): IdAt = new IdAt(IdPart(milliseconds))
    def apply(milliseconds: IdPart): IdAt     = new IdAt(milliseconds)

    implicit final val idAtShow: Show[IdAt] = Show.instance(id => s"${Show[IdPart].show(id.milliseconds)}-*")
  }

  /** An entry of a stream: its id and its fields, in the order they were added. An entry has at least one field, so empty fields mean the
    * entry was deleted while still pending, as XREADGROUP shows it when reading a consumer's history
    */
  final case class Entry[A](id: Id, fields: Seq[(Key, A)])

  /** Where XRANGE and XREVRANGE start or end: the smallest or largest id, an id itself, or the first id after or before it */
  sealed trait Bound { def param: String }
  object Bound       {
    private final class Of(override final val param: String) extends Bound

    final val min: Bound         = new Of("-")
    final val max: Bound         = new Of("+")
    def inclusive(id: Id): Bound = new Of(Show[Id].show(id))
    def exclusive(id: Id): Bound = new Of(s"(${Show[Id].show(id)}")
  }

  /** Where XREAD reads a stream from: after an id, or only entries added after the read (`$`) */
  sealed trait From { def param: String }
  object From       {
    private final class Of(override final val param: String) extends From

    def after(id: Id): From = new Of(Show[Id].show(id))
    final val latest: From  = new Of("$")
  }

  /** MAXLEN and MINID, for XADD and XTRIM: keep at most so many entries, or only entries from an id on. The approximate forms (`~`) let the
    * server trim less, which is faster, and LIMIT caps how many entries one trim removes. The exact forms (`=`) trim as the plain ones do,
    * saying so explicitly
    */
  sealed trait Trim { def params: List[String] }
  object Trim       {
    private final class Of(override final val params: List[String]) extends Trim

    def maxLen(count: NonNegLong): Trim                       = new Of(List("MAXLEN", Show[NonNegLong].show(count)))
    def maxLenExact(count: NonNegLong): Trim                  = new Of(List("MAXLEN", "=", Show[NonNegLong].show(count)))
    def maxLenApprox(count: NonNegLong): Trim                 = new Of(List("MAXLEN", "~", Show[NonNegLong].show(count)))
    def maxLenApprox(count: NonNegLong, limit: PosLong): Trim =
      new Of(List("MAXLEN", "~", Show[NonNegLong].show(count), "LIMIT", Show[PosLong].show(limit)))
    def minId(id: Id): Trim                       = new Of(List("MINID", Show[Id].show(id)))
    def minIdExact(id: Id): Trim                  = new Of(List("MINID", "=", Show[Id].show(id)))
    def minIdApprox(id: Id): Trim                 = new Of(List("MINID", "~", Show[Id].show(id)))
    def minIdApprox(id: Id, limit: PosLong): Trim = new Of(List("MINID", "~", Show[Id].show(id), "LIMIT", Show[PosLong].show(limit)))
  }

  /** Where XREADGROUP reads a stream from: entries never delivered to the group yet (`>`), or the consumer's pending entries after an id */
  sealed trait GroupFrom { def param: String }
  object GroupFrom       {
    private final class Of(override final val param: String) extends GroupFrom

    final val newEntries: GroupFrom     = new Of(">")
    def pendingAfter(id: Id): GroupFrom = new Of(Show[Id].show(id))
  }

  /** MKSTREAM, for XGROUP CREATE: create the stream when it doesn't exist */
  sealed trait MkStream
  object MkStream extends MkStream {
    implicit val mkStreamShow: Show[MkStream] = Show.const("MKSTREAM")
  }

  /** NOACK, for XREADGROUP: don't keep the entries read as pending, as if they were acknowledged at once */
  sealed trait NoAck
  object NoAck extends NoAck {
    implicit val noAckShow: Show[NoAck] = Show.const("NOACK")
  }

  /** XPENDING's summary: how many entries are pending, the smallest and largest of their ids, and how many each consumer has */
  final case class PendingSummary(count: NonNegLong, smallest: Option[Id], largest: Option[Id], consumers: Seq[(Key, NonNegLong)])

  /** A pending entry of XPENDING: its id, the consumer it was delivered to, how long ago in milliseconds, and how many times. An entry
    * given back with XNACK, from Redis 8.8, has no consumer or idle time. They're optional with every import, as each import also works
    * with later servers
    */
  final case class PendingEntry(id: Id, consumer: Option[Key], idleMilliseconds: Option[NonNegLong], deliveries: NonNegLong)

  // XPENDING's summary, with how many entries each consumer has as text, or as a number on Dragonfly, and RESP2's or RESP3's nils for an
  // empty group
  private final type SummaryOf[N[_], A[_], C] =
    Arr.AsTuple[Num *: N[Bulk] *: N[Bulk] *: A[Arr.Of[Arr.AsTuple[Bulk *: C *: EmptyTuple]]] *: EmptyTuple]
  private final def summary[R](
      implicit R: Read[R, NonNegLong *: Option[Id] *: Option[Id] *: Option[Seq[(Key, NonNegLong)]] *: EmptyTuple]
  ): Read[R, PendingSummary] =
    R.map { case count *: smallest *: largest *: consumers *: _ => PendingSummary(count, smallest, largest, consumers.getOrElse(Nil)) }
  private[protocol] final val pendingSummary: RESPRead.Aux[SummaryOf[OrNullBulk, OrNilArr, Bulk], PendingSummary] =
    RESPRead.instance(summary[SummaryOf[OrNullBulk, OrNilArr, Bulk]])
  private[protocol] final val pendingSummaryDragonfly: RESPRead.Aux[SummaryOf[OrNullBulk, OrNilArr, Num], PendingSummary] =
    RESPRead.instance(summary[SummaryOf[OrNullBulk, OrNilArr, Num]])
  private[protocol] final val pendingSummaryRESP3: RESPRead.Aux[SummaryOf[OrNull, OrNull, Bulk], PendingSummary] =
    RESPRead.instance(summary[SummaryOf[OrNull, OrNull, Bulk]])
  private[protocol] final val pendingSummaryDragonflyRESP3: RESPRead.Aux[SummaryOf[OrNull, OrNull, Num], PendingSummary] =
    RESPRead.instance(summary[SummaryOf[OrNull, OrNull, Num]])

  private final type PendingEntryReply = Arr.AsTuple[Bulk *: Bulk *: Num *: Num *: EmptyTuple]
  // an entry given back with XNACK has no consumer, sent as an empty name, and no idle time, sent as -1
  private final val pendingConsumer: Read[Bulk, Option[Key]] = Read.instance {
    case Bulk("") => Right(None)
    case other    => Read[Bulk, Key].read(other).map(Some(_))
  }
  private final val pendingIdle: Read[Num, Option[NonNegLong]] = Read.instance {
    case Num(-1L) => Right(None)
    case other    => Read[Num, NonNegLong].read(other).map(Some(_))
  }
  private implicit final val pendingEntry: Read[PendingEntryReply, PendingEntry] = Read.instance { reply =>
    Read[PendingEntryReply, Id *: Bulk *: Num *: NonNegLong *: EmptyTuple].read(reply).flatMap {
      case id *: consumer *: idle *: deliveries *: _ =>
        for {
          consumer <- pendingConsumer.read(consumer)
          idle     <- pendingIdle.read(idle)
        } yield PendingEntry(id, consumer, idle, deliveries)
    }
  }
  private[protocol] final val pendingEntries: Read[Arr.Of[PendingEntryReply], Seq[PendingEntry]] =
    Read[Arr.Of[PendingEntryReply], Seq[PendingEntry]]

  /** IDLE, TIME, RETRYCOUNT, FORCE and LASTID, for XCLAIM: set how long the entries have been idle (or since when), how many times they
    * were delivered, claim them even if they weren't pending, and move the group's last delivered id on
    */
  final class ClaimOptions private (val params: List[String]) {
    def idle(milliseconds: NonNegLong): ClaimOptions = new ClaimOptions(params ++ List("IDLE", Show[NonNegLong].show(milliseconds)))
    def time(millisecondsTimestamp: NonNegLong): ClaimOptions =
      new ClaimOptions(params ++ List("TIME", Show[NonNegLong].show(millisecondsTimestamp)))
    def retryCount(count: NonNegLong): ClaimOptions = new ClaimOptions(params ++ List("RETRYCOUNT", Show[NonNegLong].show(count)))
    def force: ClaimOptions                         = new ClaimOptions(params :+ "FORCE")
    def lastId(id: Id): ClaimOptions                = new ClaimOptions(params ++ List("LASTID", Show[Id].show(id)))
  }
  object ClaimOptions {
    final val none: ClaimOptions = new ClaimOptions(Nil)
  }

  /** XAUTOCLAIM's reply: the id to start the next call from (0-0 when done), and the entries claimed */
  sealed trait AutoClaimed6_2[+A] {
    def next: Id
    def claimed: Seq[A]
  }

  /** XAUTOCLAIM's reply from Redis 7.0, which also lists the ids of the deleted entries it dropped from the pending list */
  sealed trait AutoClaimed7_0[+A] extends AutoClaimed6_2[A] {
    def deleted: Seq[Id]
  }

  private[laserdisc] final case class AutoClaimedOf6_2[+A](next: Id, claimed: Seq[A])                   extends AutoClaimed6_2[A]
  private[laserdisc] final case class AutoClaimedOf7_0[+A](next: Id, claimed: Seq[A], deleted: Seq[Id]) extends AutoClaimed7_0[A]

  /** XINFO STREAM: its length, the radix tree's size, the last id added, how many groups it has, its first and last entries, and the other
    * figures the server reports (like `entries-added` from Redis 7.0), as text
    */
  final case class StreamInfo[A](
      length: NonNegLong,
      radixTreeKeys: NonNegLong,
      radixTreeNodes: NonNegLong,
      lastGeneratedId: Id,
      groups: NonNegLong,
      firstEntry: Option[Entry[A]],
      lastEntry: Option[Entry[A]],
      others: Map[String, String]
  )

  /** XINFO STREAM FULL: its length, the radix tree's size, the last id added, its entries from the first on, its groups, and the other
    * figures the server reports (like `entries-added` from Redis 7.0), as text
    */
  sealed trait StreamInfoFull6_2[A] {
    def length: NonNegLong
    def radixTreeKeys: NonNegLong
    def radixTreeNodes: NonNegLong
    def lastGeneratedId: Id
    def entries: Seq[Entry[A]]
    def groups: Seq[GroupInfoFull6_2]
    def others: Map[String, String]
  }

  /** XINFO STREAM FULL from Redis 7.0, whose groups say how many entries they read and how far behind they are */
  sealed trait StreamInfoFull7_0[A] extends StreamInfoFull6_2[A] {
    override def groups: Seq[GroupInfoFull7_0]
  }

  /** XINFO STREAM FULL from Redis 7.2, whose consumers also say when they last read something */
  sealed trait StreamInfoFull7_2[A] extends StreamInfoFull7_0[A] {
    override def groups: Seq[GroupInfoFull7_2]
  }

  /** A group of XINFO STREAM FULL */
  sealed trait GroupInfoFull6_2 {
    def name: Key
    def lastDeliveredId: Id
    def pendingCount: NonNegLong
    def pending: Seq[GroupPendingFull]
    def consumers: Seq[ConsumerInfoFull6_2]
    def others: Map[String, String]
  }

  /** A group of XINFO STREAM FULL from Redis 7.0: also how many entries it read and how far behind it is, which may be unknown */
  sealed trait GroupInfoFull7_0 extends GroupInfoFull6_2 {
    def entriesRead: Option[NonNegLong]
    def lag: Option[NonNegLong]
  }

  /** A group of XINFO STREAM FULL from Redis 7.2, whose consumers also say when they last read something */
  sealed trait GroupInfoFull7_2 extends GroupInfoFull7_0 {
    override def consumers: Seq[ConsumerInfoFull7_2]
  }

  private[laserdisc] final case class StreamInfoFullOf6_2[A](
      length: NonNegLong,
      radixTreeKeys: NonNegLong,
      radixTreeNodes: NonNegLong,
      lastGeneratedId: Id,
      entries: Seq[Entry[A]],
      groups: Seq[GroupInfoFull6_2],
      others: Map[String, String]
  ) extends StreamInfoFull6_2[A]
  private[laserdisc] final case class StreamInfoFullOf7_0[A](
      length: NonNegLong,
      radixTreeKeys: NonNegLong,
      radixTreeNodes: NonNegLong,
      lastGeneratedId: Id,
      entries: Seq[Entry[A]],
      groups: Seq[GroupInfoFull7_0],
      others: Map[String, String]
  ) extends StreamInfoFull7_0[A]
  private[laserdisc] final case class StreamInfoFullOf7_2[A](
      length: NonNegLong,
      radixTreeKeys: NonNegLong,
      radixTreeNodes: NonNegLong,
      lastGeneratedId: Id,
      entries: Seq[Entry[A]],
      groups: Seq[GroupInfoFull7_2],
      others: Map[String, String]
  ) extends StreamInfoFull7_2[A]

  private[laserdisc] final case class GroupInfoFullOf6_2(
      name: Key,
      lastDeliveredId: Id,
      pendingCount: NonNegLong,
      pending: Seq[GroupPendingFull],
      consumers: Seq[ConsumerInfoFull6_2],
      others: Map[String, String]
  ) extends GroupInfoFull6_2
  private[laserdisc] final case class GroupInfoFullOf7_0(
      name: Key,
      lastDeliveredId: Id,
      entriesRead: Option[NonNegLong],
      lag: Option[NonNegLong],
      pendingCount: NonNegLong,
      pending: Seq[GroupPendingFull],
      consumers: Seq[ConsumerInfoFull6_2],
      others: Map[String, String]
  ) extends GroupInfoFull7_0
  private[laserdisc] final case class GroupInfoFullOf7_2(
      name: Key,
      lastDeliveredId: Id,
      entriesRead: Option[NonNegLong],
      lag: Option[NonNegLong],
      pendingCount: NonNegLong,
      pending: Seq[GroupPendingFull],
      consumers: Seq[ConsumerInfoFull7_2],
      others: Map[String, String]
  ) extends GroupInfoFull7_2

  /** A pending entry of a group in XINFO STREAM FULL: its id, its consumer, when it was last delivered, in milliseconds since the epoch,
    * and how many times. An entry given back with XNACK, from Redis 8.8, has no consumer, and 0 for the time and the deliveries. The
    * consumer is optional with every import, as each import also works with later servers
    */
  final case class GroupPendingFull(id: Id, consumer: Option[Key], deliveredAt: NonNegLong, deliveries: NonNegLong)

  /** A consumer of XINFO STREAM FULL: when it last tried a read, in milliseconds since the epoch, and its pending entries */
  sealed trait ConsumerInfoFull6_2 {
    def name: Key
    def seenAt: NonNegLong
    def pendingCount: NonNegLong
    def pending: Seq[ConsumerPendingFull]
  }

  /** A consumer of XINFO STREAM FULL from Redis 7.2: also when it last read something, if ever, in milliseconds since the epoch */
  sealed trait ConsumerInfoFull7_2 extends ConsumerInfoFull6_2 {
    def activeAt: Option[NonNegLong]
  }

  private[laserdisc] final case class ConsumerInfoFullOf6_2(
      name: Key,
      seenAt: NonNegLong,
      pendingCount: NonNegLong,
      pending: Seq[ConsumerPendingFull]
  ) extends ConsumerInfoFull6_2
  private[laserdisc] final case class ConsumerInfoFullOf7_2(
      name: Key,
      seenAt: NonNegLong,
      activeAt: Option[NonNegLong],
      pendingCount: NonNegLong,
      pending: Seq[ConsumerPendingFull]
  ) extends ConsumerInfoFull7_2

  /** A pending entry of a consumer in XINFO STREAM FULL: its id, when it was last delivered, in milliseconds since the epoch, and how many
    * times
    */
  final case class ConsumerPendingFull(id: Id, deliveredAt: NonNegLong, deliveries: NonNegLong)

  /** A group of XINFO GROUPS */
  sealed trait GroupInfo6_2 {
    def name: Key
    def consumers: NonNegLong
    def pending: NonNegLong
    def lastDeliveredId: Id
  }

  /** A group of XINFO GROUPS from Redis 7.0: also how many entries it read and how far behind it is, which may be unknown */
  sealed trait GroupInfo7_0 extends GroupInfo6_2 {
    def entriesRead: Option[NonNegLong]
    def lag: Option[NonNegLong]
  }

  private[laserdisc] final case class GroupInfoOf6_2(name: Key, consumers: NonNegLong, pending: NonNegLong, lastDeliveredId: Id)
      extends GroupInfo6_2
  private[laserdisc] final case class GroupInfoOf7_0(
      name: Key,
      consumers: NonNegLong,
      pending: NonNegLong,
      lastDeliveredId: Id,
      entriesRead: Option[NonNegLong],
      lag: Option[NonNegLong]
  ) extends GroupInfo7_0

  /** A consumer of XINFO CONSUMERS: its pending entries and how long ago, in milliseconds, it last tried a read */
  sealed trait ConsumerInfo6_2 {
    def name: Key
    def pending: NonNegLong
    def idle: NonNegLong
  }

  /** A consumer of XINFO CONSUMERS from Redis 7.2: also how long ago, in milliseconds, it last read something, as the server sends it */
  sealed trait ConsumerInfo7_2 extends ConsumerInfo6_2 {
    def inactive: Long
  }

  private[laserdisc] final case class ConsumerInfoOf6_2(name: Key, pending: NonNegLong, idle: NonNegLong) extends ConsumerInfo6_2
  private[laserdisc] final case class ConsumerInfoOf7_2(name: Key, pending: NonNegLong, idle: NonNegLong, inactive: Long)
      extends ConsumerInfo7_2

  /** KEEPREF, DELREF and ACKED, for XADD, XTRIM, XDELEX and XACKDEL: when deleting entries, keep the groups' references to them, delete
    * those too, or only delete entries every group has acknowledged. Redis 8.2
    */
  sealed trait RefPolicy
  trait RefPolicyBuilders {
    val keepRef: RefPolicy
    val delRef: RefPolicy
    val acked: RefPolicy
  }
  private[laserdisc] object RefPolicy extends RefPolicyBuilders {
    object keepRef extends RefPolicy
    object delRef  extends RefPolicy
    object acked   extends RefPolicy

    implicit val refPolicyShow: Show[RefPolicy] = Show.instance {
      case `keepRef` => "KEEPREF"
      case `delRef`  => "DELREF"
      case `acked`   => "ACKED"
    }
  }

  /** What XDELEX and XACKDEL did to an entry: deleted it, found no such entry, or kept it because a group still needs it */
  sealed trait DeleteResult
  object DeleteResult {
    case object Deleted    extends DeleteResult
    case object NotFound   extends DeleteResult
    case object Referenced extends DeleteResult

    implicit final val num2DeleteResultRead: Read[Num, DeleteResult] = Read.instance {
      case Num(1)     => Right(Deleted)
      case Num(-1)    => Right(NotFound)
      case Num(2)     => Right(Referenced)
      case Num(other) => Left(RESPDecErr(s"Unexpected stream delete result. Was $other"))
    }
  }

  /** IDMP and IDMPAUTO, for XADD: add the entry only once for a producer and an idempotency id (or one the server derives from the fields),
    * replying with the first entry's id on a repeat. Redis 8.6, with ids the server picks
    */
  sealed trait Idmp  { def params: List[String] }
  trait IdmpBuilders {
    def of(producer: Key, id: Key): Idmp
    def auto(producer: Key): Idmp
  }
  private[laserdisc] object Idmp extends IdmpBuilders {
    private final class Of(override final val params: List[String]) extends Idmp

    def of(producer: Key, id: Key): Idmp = new Of(List("IDMP", producer.value, id.value))
    def auto(producer: Key): Idmp        = new Of(List("IDMPAUTO", producer.value))
  }

  /** IDMP-DURATION and IDMP-MAXSIZE, for XCFGSET: how long, in seconds, and how many idempotency ids a stream remembers per producer */
  final class IdmpConfig private (val params: List[String]) {
    def duration(seconds: PosLong): IdmpConfig = new IdmpConfig(params ++ List("IDMP-DURATION", Show[PosLong].show(seconds)))
    def maxSize(ids: PosLong): IdmpConfig      = new IdmpConfig(params ++ List("IDMP-MAXSIZE", Show[PosLong].show(ids)))
  }
  trait IdmpConfigBuilders {
    def duration(seconds: PosLong): IdmpConfig
    def maxSize(ids: PosLong): IdmpConfig
  }
  private[laserdisc] object IdmpConfig extends IdmpConfigBuilders {
    def duration(seconds: PosLong): IdmpConfig = new IdmpConfig(List("IDMP-DURATION", Show[PosLong].show(seconds)))
    def maxSize(ids: PosLong): IdmpConfig      = new IdmpConfig(List("IDMP-MAXSIZE", Show[PosLong].show(ids)))
  }

  /** SILENT, FAIL and FATAL, for XNACK: the consumer gave the entries back without processing them, failed to process them, or found they
    * can never be processed. Redis 8.8
    */
  sealed trait NackMode
  trait NackModeBuilders {
    val silent: NackMode
    val fail: NackMode
    val fatal: NackMode
  }
  private[laserdisc] object NackMode extends NackModeBuilders {
    object silent extends NackMode
    object fail   extends NackMode
    object fatal  extends NackMode

    implicit val nackModeShow: Show[NackMode] = Show.instance {
      case `silent` => "SILENT"
      case `fail`   => "FAIL"
      case `fatal`  => "FATAL"
    }
  }

  /** RETRYCOUNT and FORCE, for XNACK: set how many times the entries were delivered, and also give back entries the group doesn't have
    * pending, such as acknowledged ones. Redis 8.8
    */
  final class NackOptions private (val params: List[String]) {
    def retryCount(count: NonNegLong): NackOptions = new NackOptions(params ++ List("RETRYCOUNT", Show[NonNegLong].show(count)))
    def force: NackOptions                         = new NackOptions(params :+ "FORCE")
  }
  trait NackOptionsBuilders {
    def retryCount(count: NonNegLong): NackOptions
    def force: NackOptions
  }
  private[laserdisc] object NackOptions extends NackOptionsBuilders {
    def retryCount(count: NonNegLong): NackOptions = new NackOptions(List("RETRYCOUNT", Show[NonNegLong].show(count)))
    def force: NackOptions                         = new NackOptions(List("FORCE"))
  }

  /** An entry read with XREADGROUP's CLAIM: its id and fields, how long it had been idle, in milliseconds, and how many times it had been
    * delivered. Both are 0 for a new entry. Redis 8.4
    */
  final case class ClaimedEntry[A](id: Id, fields: Seq[(Key, A)], idleMilliseconds: NonNegLong, deliveries: NonNegLong)

  /** MAXCOUNT and MAXSIZE, for XREAD and XREADGROUP: end the whole read, across all its streams, after so many entries, or once it has
    * reached about so many bytes, which always lets at least one entry through. COUNT, instead, applies to each stream. Redis 8.10
    */
  final class ReadLimits private (val params: List[String], maxEntries: Option[PosLong]) {
    def maxCount(entries: PosLong): ReadLimits = new ReadLimits(params ++ List("MAXCOUNT", Show[PosLong].show(entries)), Some(entries))
    def maxSize(bytes: PosLong): ReadLimits    = new ReadLimits(params ++ List("MAXSIZE", Show[PosLong].show(bytes)), maxEntries)

    // the server refuses a COUNT above MAXCOUNT, which reads no more than MAXCOUNT does, as the whole read stops there: it's sent as MAXCOUNT
    private[protocol] def withCount(count: PosLong): List[String] = {
      val sent = maxEntries.filter(_.value < count.value).getOrElse(count)
      "COUNT" :: Show[PosLong].show(sent) :: params
    }
  }
  trait ReadLimitsBuilders {
    def maxCount(entries: PosLong): ReadLimits
    def maxSize(bytes: PosLong): ReadLimits
  }
  private[laserdisc] object ReadLimits extends ReadLimitsBuilders {
    def maxCount(entries: PosLong): ReadLimits = new ReadLimits(List("MAXCOUNT", Show[PosLong].show(entries)), Some(entries))
    def maxSize(bytes: PosLong): ReadLimits    = new ReadLimits(List("MAXSIZE", Show[PosLong].show(bytes)), None)
  }

  /** NOMKSTREAM, for XADD: don't create the stream when it doesn't exist */
  sealed trait NoMkStream
  object NoMkStream extends NoMkStream {
    implicit val noMkStreamShow: Show[NoMkStream] = Show.const("NOMKSTREAM")
  }

  // an entry's id and its fields
  private[protocol] final type EntryReply = Arr.AsTuple[Bulk *: OrNilArr[Arr.OfPairs[Bulk, Bulk]] *: EmptyTuple]
  private implicit final def entry[A: Read[Bulk, _]]: Read[EntryReply, Entry[A]] =
    Read[EntryReply, Id *: Option[Seq[(Key, A)]] *: EmptyTuple].map { case id *: fields *: _ => Entry(id, fields.getOrElse(Nil)) }

  private[protocol] final def entries[A: Read[Bulk, _]]: Read[Arr.Of[EntryReply], Seq[Entry[A]]] = Read[Arr.Of[EntryReply], Seq[Entry[A]]]

  private[protocol] final def streams[
      A: Read[Bulk, _]
  ]: Read[Arr.Of[Arr.AsTuple[Bulk *: Arr.Of[EntryReply] *: EmptyTuple]], Seq[KV[Seq[Entry[A]]]]] =
    Read[Arr.Of[Arr.AsTuple[Bulk *: Arr.Of[EntryReply] *: EmptyTuple]], Seq[KV[Seq[Entry[A]]]]]

  // the streams' entries, or nil when there are none
  private[protocol] final def maybeStreams[
      A: Read[Bulk, _]
  ]: RESPRead.Aux[OrNilArr[Arr.Of[Arr.AsTuple[Bulk *: Arr.Of[EntryReply] *: EmptyTuple]]], Option[Seq[KV[Seq[Entry[A]]]]]] =
    RESPRead[OrNilArr[Arr.Of[Arr.AsTuple[Bulk *: Arr.Of[EntryReply] *: EmptyTuple]]], Option[Seq[KV[Seq[Entry[A]]]]]]

  // as RESP3 sends them: the streams by name, in a map, or nil, and an entry whose fields are gone, as for a deleted one XREADGROUP gives
  // back, with RESP3's nil
  private[protocol] final type EntryReply3 = Arr.AsTuple[Bulk *: OrNull[Arr.OfPairs[Bulk, Bulk]] *: EmptyTuple]
  private implicit final def entry3[A: Read[Bulk, _]]: Read[EntryReply3, Entry[A]] =
    Read[EntryReply3, Id *: Option[Seq[(Key, A)]] *: EmptyTuple].map { case id *: fields *: _ => Entry(id, fields.getOrElse(Nil)) }
  private[protocol] final def maybeStreamsRESP3[
      A: Read[Bulk, _]
  ]: RESPRead.Aux[OrNull[Dict.Of[Bulk, Arr.Of[EntryReply3]]], Option[Seq[KV[Seq[Entry[A]]]]]] = {
    implicit val streams: Read[Dict.Of[Bulk, Arr.Of[EntryReply3]], Seq[KV[Seq[Entry[A]]]]] =
      Read[Dict.Of[Bulk, Arr.Of[EntryReply3]], Seq[(Key, Seq[Entry[A]])]].map(_.map { case (k, es) => KV(k, es) })
    RESPRead[OrNull[Dict.Of[Bulk, Arr.Of[EntryReply3]]], Option[Seq[KV[Seq[Entry[A]]]]]]
  }

  // Redis 6.2 replies with nil for each deleted entry it claims; Redis 7.0 leaves them out
  private[protocol] final def claimedOrNil[A: Read[Bulk, _]]: Read[Arr.Of[OrNullBulk[EntryReply]], Seq[Entry[A]]] =
    Read[Arr.Of[OrNullBulk[EntryReply]], Seq[Option[Entry[A]]]].map(_.flatten)

  private[protocol] final def claimedOrNilRESP3[A: Read[Bulk, _]]: Read[Arr.Of[OrNull[EntryReply]], Seq[Entry[A]]] =
    Read[Arr.Of[OrNull[EntryReply]], Seq[Option[Entry[A]]]].map(_.flatten)

  private[protocol] final val ids: Read[Arr.Of[Bulk], Seq[Id]] = Read[Arr.Of[Bulk], Seq[Id]]

  private final type ClaimedEntryReply = Arr.AsTuple[Bulk *: OrNilArr[Arr.OfPairs[Bulk, Bulk]] *: Num *: Num *: EmptyTuple]
  private implicit final def claimedEntry[A: Read[Bulk, _]]: Read[ClaimedEntryReply, ClaimedEntry[A]] =
    Read[ClaimedEntryReply, Id *: Option[Seq[(Key, A)]] *: NonNegLong *: NonNegLong *: EmptyTuple].map {
      case id *: fields *: idle *: deliveries *: _ => ClaimedEntry(id, fields.getOrElse(Nil), idle, deliveries)
    }

  // the entries with XREADGROUP's CLAIM, by stream, or nil when there are none
  private[protocol] final def maybeClaimed[
      A: Read[Bulk, _]
  ]: RESPRead.Aux[OrNilArr[Arr.Of[Arr.AsTuple[Bulk *: Arr.Of[ClaimedEntryReply] *: EmptyTuple]]], Option[Seq[KV[Seq[ClaimedEntry[A]]]]]] =
    RESPRead[OrNilArr[Arr.Of[Arr.AsTuple[Bulk *: Arr.Of[ClaimedEntryReply] *: EmptyTuple]]], Option[Seq[KV[Seq[ClaimedEntry[A]]]]]]

  private final type ClaimedEntryReply3 = Arr.AsTuple[Bulk *: OrNull[Arr.OfPairs[Bulk, Bulk]] *: Num *: Num *: EmptyTuple]
  private implicit final def claimedEntry3[A: Read[Bulk, _]]: Read[ClaimedEntryReply3, ClaimedEntry[A]] =
    Read[ClaimedEntryReply3, Id *: Option[Seq[(Key, A)]] *: NonNegLong *: NonNegLong *: EmptyTuple].map {
      case id *: fields *: idle *: deliveries *: _ => ClaimedEntry(id, fields.getOrElse(Nil), idle, deliveries)
    }
  private[protocol] final def maybeClaimedRESP3[
      A: Read[Bulk, _]
  ]: RESPRead.Aux[OrNull[Dict.Of[Bulk, Arr.Of[ClaimedEntryReply3]]], Option[Seq[KV[Seq[ClaimedEntry[A]]]]]] = {
    implicit val streams: Read[Dict.Of[Bulk, Arr.Of[ClaimedEntryReply3]], Seq[KV[Seq[ClaimedEntry[A]]]]] =
      Read[Dict.Of[Bulk, Arr.Of[ClaimedEntryReply3]], Seq[(Key, Seq[ClaimedEntry[A]])]].map(_.map { case (k, es) => KV(k, es) })
    RESPRead[OrNull[Dict.Of[Bulk, Arr.Of[ClaimedEntryReply3]]], Option[Seq[KV[Seq[ClaimedEntry[A]]]]]]
  }

  private[protocol] final def streamsParams[K](streams: OneOrMore[(Key, K)])(param: K => String): List[String] =
    "STREAMS" :: streams.value.map(_._1.value) ++ streams.value.map(s => param(s._2))

  // CLAIM only applies to reading new entries, so each key is read from `>`
  private[protocol] final def claimParams(
      group: Key,
      consumer: Key,
      minIdleMilliseconds: NonNegLong,
      keys: OneOrMoreKeys,
      before: List[String],
      after: List[String]
  ): List[String] =
    "GROUP" :: group.value :: consumer.value :: before ++ ("CLAIM" :: Show[NonNegLong].show(minIdleMilliseconds) :: after) ++
      ("STREAMS" :: keys.value.map(_.value) ++ keys.value.map(_ => ">"))

  // Redis 7.0 adds the ids of the entries it found deleted
  private[protocol] final def autoClaimedWithDeleted[E: RESPSub, A](
      claims: Read[E, Seq[A]]
  ): Read[Arr.AsTuple[Bulk *: E *: Arr.Of[Bulk] *: EmptyTuple], AutoClaimed7_0[A]] = {
    implicit val read: Read[E, Seq[A]] = claims
    Read[Arr.AsTuple[Bulk *: E *: Arr.Of[Bulk] *: EmptyTuple], Id *: Seq[A] *: Seq[Id] *: EmptyTuple].map {
      case next *: cs *: deleted *: _ => AutoClaimedOf7_0(next, cs, deleted)
    }
  }

  // either reply, for Redis 6.2 and for a newer server that hasn't had its import moved on yet, without the deleted ids
  private[protocol] final def autoClaimed[E: RESPSub, A](
      claims: Read[E, Seq[A]]
  ): Read[OneOf[Arr.AsTuple[Bulk *: E *: EmptyTuple] *: Arr.AsTuple[Bulk *: E *: Arr.Of[Bulk] *: EmptyTuple] *: EmptyTuple], AutoClaimed6_2[A]] = {
    implicit val read: Read[E, Seq[A]]                                                 = claims
    implicit val before: Read[Arr.AsTuple[Bulk *: E *: EmptyTuple], AutoClaimed6_2[A]] =
      Read[Arr.AsTuple[Bulk *: E *: EmptyTuple], Id *: Seq[A] *: EmptyTuple].map { case next *: cs *: _ => AutoClaimedOf6_2(next, cs) }
    implicit val since: Read[Arr.AsTuple[Bulk *: E *: Arr.Of[Bulk] *: EmptyTuple], AutoClaimed6_2[A]] =
      Read[Arr.AsTuple[Bulk *: E *: Arr.Of[Bulk] *: EmptyTuple], Id *: Seq[A] *: Seq[Id] *: EmptyTuple].map { case next *: cs *: _ =>
        AutoClaimedOf6_2(next, cs)
      }
    Read[OneOf[Arr.AsTuple[Bulk *: E *: EmptyTuple] *: Arr.AsTuple[Bulk *: E *: Arr.Of[Bulk] *: EmptyTuple] *: EmptyTuple], AutoClaimed6_2[
      A
    ]]
  }

  private[protocol] final def streamInfo[A: Read[Bulk, _]]: RecordRead[StreamInfo[A]] = {
    val typed = Set("length", "radix-tree-keys", "radix-tree-nodes", "last-generated-id", "groups", "first-entry", "last-entry")
    Read.record("stream info") { f =>
      for {
        length <- f.num[NonNegLong]("length")
        keys   <- f.num[NonNegLong]("radix-tree-keys")
        nodes  <- f.num[NonNegLong]("radix-tree-nodes")
        last   <- f.bulk[Id]("last-generated-id")
        groups <- f.num[NonNegLong]("groups")
        first  <- f[OrNullBulk[EntryReply], OrNull[EntryReply], Option[Entry[A]]]("first-entry")
        lastE  <- f[OrNullBulk[EntryReply], OrNull[EntryReply], Option[Entry[A]]]("last-entry")
      } yield StreamInfo(length, keys, nodes, last, groups, first, lastE, othersAsText(f, typed))
    }
  }

  private final def othersAsText(f: Fields, typed: Set[String]): Map[String, String] = f.others(typed).collect {
    case (k, Bulk(v)) => k -> v
    case (k, Num(v))  => k -> v.toString
  }

  private implicit final val groupPendingFull: Read[PendingEntryReply, GroupPendingFull] = Read.instance { reply =>
    Read[PendingEntryReply, Id *: Bulk *: NonNegLong *: NonNegLong *: EmptyTuple].read(reply).flatMap {
      case id *: consumer *: time *: deliveries *: _ => pendingConsumer.read(consumer).map(GroupPendingFull(id, _, time, deliveries))
    }
  }

  private implicit final val consumerPendingFull: Read[Arr.AsTuple[Bulk *: Num *: Num *: EmptyTuple], ConsumerPendingFull] =
    Read[Arr.AsTuple[Bulk *: Num *: Num *: EmptyTuple], Id *: NonNegLong *: NonNegLong *: EmptyTuple].map {
      case id *: time *: deliveries *: _ => ConsumerPendingFull(id, time, deliveries)
    }

  // what each version reads of a consumer, a group and a stream in full: what a later server adds is left in `others`, or left out
  private final def consumerFull(f: Fields): Either[RESPDecErr, ConsumerInfoFullOf6_2] =
    for {
      name    <- f.bulk[Key]("name")
      seen    <- f.num[NonNegLong]("seen-time")
      count   <- f.num[NonNegLong]("pel-count")
      pending <- f[Arr.Of[Arr.AsTuple[Bulk *: Num *: Num *: EmptyTuple]], Seq[ConsumerPendingFull]]("pending")
    } yield ConsumerInfoFullOf6_2(name, seen, count, pending)
  private implicit final val consumerInfoFull6_2: RecordRead[ConsumerInfoFull6_2] = Read.record("consumer info")(consumerFull)
  private implicit final val consumerInfoFull7_2: RecordRead[ConsumerInfoFull7_2] = Read.record("consumer info") { f =>
    // a consumer that hasn't read anything yet has -1
    implicit val activeAt: Read[Num, Option[NonNegLong]] = Read.numMinusOneIsNone[NonNegLong]
    for {
      c      <- consumerFull(f)
      active <- f[Num, Option[NonNegLong]]("active-time")
    } yield ConsumerInfoFullOf7_2(c.name, c.seenAt, active, c.pendingCount, c.pending)
  }

  private final val groupTyped6_2 = Set("name", "last-delivered-id", "pel-count", "pending", "consumers")
  private final val groupTyped7_0 = groupTyped6_2 ++ Set("entries-read", "lag")
  private final def groupFull[C](f: Fields)(implicit C: RecordRead[C]) =
    for {
      name      <- f.bulk[Key]("name")
      last      <- f.bulk[Id]("last-delivered-id")
      count     <- f.num[NonNegLong]("pel-count")
      pending   <- f[Arr.Of[PendingEntryReply], Seq[GroupPendingFull]]("pending")
      consumers <- f[Records, Records3, Seq[C]]("consumers")
    } yield (name, last, count, pending, consumers)
  // nil when unknown
  private final def readAndLag(f: Fields) =
    for {
      entriesRead <- f[OrNullBulk[Num], OrNull[Num], Option[NonNegLong]]("entries-read")
      lag         <- f[OrNullBulk[Num], OrNull[Num], Option[NonNegLong]]("lag")
    } yield (entriesRead, lag)
  private implicit final val groupInfoFull6_2: RecordRead[GroupInfoFull6_2] = Read.record("group info") { f =>
    groupFull[ConsumerInfoFull6_2](f).map { case (name, last, count, pending, consumers) =>
      GroupInfoFullOf6_2(name, last, count, pending, consumers, othersAsText(f, groupTyped6_2))
    }
  }
  private implicit final val groupInfoFull7_0: RecordRead[GroupInfoFull7_0] = Read.record("group info") { f =>
    groupFull[ConsumerInfoFull6_2](f).flatMap { case (name, last, count, pending, consumers) =>
      readAndLag(f).map { case (entriesRead, lag) =>
        GroupInfoFullOf7_0(name, last, entriesRead, lag, count, pending, consumers, othersAsText(f, groupTyped7_0))
      }
    }
  }
  private implicit final val groupInfoFull7_2: RecordRead[GroupInfoFull7_2] = Read.record("group info") { f =>
    groupFull[ConsumerInfoFull7_2](f).flatMap { case (name, last, count, pending, consumers) =>
      readAndLag(f).map { case (entriesRead, lag) =>
        GroupInfoFullOf7_2(name, last, entriesRead, lag, count, pending, consumers, othersAsText(f, groupTyped7_0))
      }
    }
  }

  private final val streamTyped = Set("length", "radix-tree-keys", "radix-tree-nodes", "last-generated-id", "entries", "groups")
  private final def streamFull[A: Read[Bulk, _], G](f: Fields)(implicit G: RecordRead[G]) =
    for {
      length  <- f.num[NonNegLong]("length")
      keys    <- f.num[NonNegLong]("radix-tree-keys")
      nodes   <- f.num[NonNegLong]("radix-tree-nodes")
      last    <- f.bulk[Id]("last-generated-id")
      entries <- f[Arr.Of[EntryReply], Seq[Entry[A]]]("entries")
      groups  <- f[Records, Records3, Seq[G]]("groups")
    } yield (length, keys, nodes, last, entries, groups, othersAsText(f, streamTyped))
  private[protocol] final def streamInfoFull6_2[A: Read[Bulk, _]]: RecordRead[StreamInfoFull6_2[A]] = Read.record("stream info") { f =>
    streamFull[A, GroupInfoFull6_2](f).map { case (l, k, n, last, e, g, o) => StreamInfoFullOf6_2(l, k, n, last, e, g, o) }
  }
  private[protocol] final def streamInfoFull7_0[A: Read[Bulk, _]]: RecordRead[StreamInfoFull7_0[A]] = Read.record("stream info") { f =>
    streamFull[A, GroupInfoFull7_0](f).map { case (l, k, n, last, e, g, o) => StreamInfoFullOf7_0(l, k, n, last, e, g, o) }
  }
  private[protocol] final def streamInfoFull7_2[A: Read[Bulk, _]]: RecordRead[StreamInfoFull7_2[A]] = Read.record("stream info") { f =>
    streamFull[A, GroupInfoFull7_2](f).map { case (l, k, n, last, e, g, o) => StreamInfoFullOf7_2(l, k, n, last, e, g, o) }
  }

  private final def group(f: Fields): Either[RESPDecErr, GroupInfoOf6_2] =
    for {
      name      <- f.bulk[Key]("name")
      consumers <- f.num[NonNegLong]("consumers")
      pending   <- f.num[NonNegLong]("pending")
      last      <- f.bulk[Id]("last-delivered-id")
    } yield GroupInfoOf6_2(name, consumers, pending, last)
  private implicit final val groupInfo6_2: RecordRead[GroupInfo6_2] = Read.record("group info")(group)
  private implicit final val groupInfo7_0: RecordRead[GroupInfo7_0] = Read.record("group info") { f =>
    group(f).flatMap { g =>
      readAndLag(f).map { case (entriesRead, lag) => GroupInfoOf7_0(g.name, g.consumers, g.pending, g.lastDeliveredId, entriesRead, lag) }
    }
  }
  private[protocol] final val groupInfos6_2: Read[Records, Seq[GroupInfo6_2]]       = Read[Records, Seq[GroupInfo6_2]]
  private[protocol] final val groupInfos6_2RESP3: Read[Records3, Seq[GroupInfo6_2]] = Read[Records3, Seq[GroupInfo6_2]]
  private[protocol] final val groupInfos7_0: Read[Records, Seq[GroupInfo7_0]]       = Read[Records, Seq[GroupInfo7_0]]
  private[protocol] final val groupInfos7_0RESP3: Read[Records3, Seq[GroupInfo7_0]] = Read[Records3, Seq[GroupInfo7_0]]

  private final def consumer(f: Fields): Either[RESPDecErr, ConsumerInfoOf6_2] =
    for {
      name    <- f.bulk[Key]("name")
      pending <- f.num[NonNegLong]("pending")
      idle    <- f.num[NonNegLong]("idle")
    } yield ConsumerInfoOf6_2(name, pending, idle)
  private implicit final val consumerInfo6_2: RecordRead[ConsumerInfo6_2] = Read.record("consumer info")(consumer)
  private implicit final val consumerInfo7_2: RecordRead[ConsumerInfo7_2] = Read.record("consumer info") { f =>
    for {
      c        <- consumer(f)
      inactive <- f.num[Long]("inactive")
    } yield ConsumerInfoOf7_2(c.name, c.pending, c.idle, inactive)
  }
  private[protocol] final val consumerInfos6_2: Read[Records, Seq[ConsumerInfo6_2]]       = Read[Records, Seq[ConsumerInfo6_2]]
  private[protocol] final val consumerInfos6_2RESP3: Read[Records3, Seq[ConsumerInfo6_2]] = Read[Records3, Seq[ConsumerInfo6_2]]
  private[protocol] final val consumerInfos7_2: Read[Records, Seq[ConsumerInfo7_2]]       = Read[Records, Seq[ConsumerInfo7_2]]
  private[protocol] final val consumerInfos7_2RESP3: Read[Records3, Seq[ConsumerInfo7_2]] = Read[Records3, Seq[ConsumerInfo7_2]]

  // the builders each feature's commands take, and the types of their replies
  trait StreamTypes {
    final type StreamBound          = StreamP.Bound
    final type StreamEntry[A]       = StreamP.Entry[A]
    final type StreamFrom           = StreamP.From
    final type StreamGroupFrom      = StreamP.GroupFrom
    final type StreamMkStream       = StreamP.MkStream
    final type StreamNoAck          = StreamP.NoAck
    final type StreamClaimOptions   = StreamP.ClaimOptions
    final type StreamPending        = StreamP.PendingEntry
    final type StreamPendingSummary = StreamP.PendingSummary
    final type StreamId             = StreamP.Id
    final type StreamIdPart         = StreamP.IdPart
    final type StreamNoMkStream     = StreamP.NoMkStream
    final type StreamTrim           = StreamP.Trim
    final val StreamBound          = StreamP.Bound
    final val StreamEntry          = StreamP.Entry
    final val StreamFrom           = StreamP.From
    final val StreamGroupFrom      = StreamP.GroupFrom
    final val StreamMkStream       = StreamP.MkStream
    final val StreamNoAck          = StreamP.NoAck
    final val StreamClaimOptions   = StreamP.ClaimOptions
    final val StreamPending        = StreamP.PendingEntry
    final val StreamPendingSummary = StreamP.PendingSummary
    final val StreamId             = StreamP.Id
    final val StreamIdPart         = StreamP.IdPart
    final val StreamNoMkStream     = StreamP.NoMkStream
    final val StreamTrim           = StreamP.Trim
  }
  trait StreamIdAtTypes {
    final type StreamIdAt = StreamP.IdAt
    final val StreamIdAt: StreamP.IdAtBuilders = StreamP.IdAt
  }
  trait StreamRefPolicyTypes {
    final type StreamRefPolicy    = StreamP.RefPolicy
    final type StreamDeleteResult = StreamP.DeleteResult
    final val StreamRefPolicy: StreamP.RefPolicyBuilders = StreamP.RefPolicy
    final val StreamDeleteResult                         = StreamP.DeleteResult
  }
  trait StreamClaimTypes {
    final type StreamClaimedEntry[A] = StreamP.ClaimedEntry[A]
    final val StreamClaimedEntry = StreamP.ClaimedEntry
  }
  trait StreamIdmpTypes {
    final type StreamIdmp       = StreamP.Idmp
    final type StreamIdmpConfig = StreamP.IdmpConfig
    final val StreamIdmp: StreamP.IdmpBuilders             = StreamP.Idmp
    final val StreamIdmpConfig: StreamP.IdmpConfigBuilders = StreamP.IdmpConfig
  }
  trait StreamNackTypes {
    final type StreamNackMode    = StreamP.NackMode
    final type StreamNackOptions = StreamP.NackOptions
    final val StreamNackMode: StreamP.NackModeBuilders       = StreamP.NackMode
    final val StreamNackOptions: StreamP.NackOptionsBuilders = StreamP.NackOptions
  }
  trait StreamReadLimitsTypes {
    final type StreamReadLimits = StreamP.ReadLimits
    final val StreamReadLimits: StreamP.ReadLimitsBuilders = StreamP.ReadLimits
  }

  // the same names for laserdisc's own code, which can't read the members a version overrides while it's being built
  private[protocol] object internal
      extends StreamTypes
      with StreamIdAtTypes
      with StreamRefPolicyTypes
      with StreamClaimTypes
      with StreamIdmpTypes
      with StreamNackTypes
      with StreamReadLimitsTypes
}

trait StreamBaseP extends Features {
  override private[laserdisc] def supported: List[String] =
    super.supported ++ List(
      "XADD: * = LIMIT MAXLEN MINID NOMKSTREAM ~",
      "XDEL",
      "XLEN",
      "XRANGE: COUNT",
      "XREAD: COUNT STREAMS",
      "XREVRANGE: COUNT",
      "XTRIM: = LIMIT MAXLEN MINID ~"
    )

  import StreamP.{Bound, Entry, From, Id, NoMkStream, Trim}

  /** The builders of this family's commands, and the types of their replies */
  val streamtypes: StreamP.StreamTypes = new StreamP.StreamTypes {}

  private final def entries[A: Read[Bulk, _]] = RESPRead.instance(StreamP.entries[A])

  /** Adds an entry with an id the server picks, and replies with it */
  final def xadd[A: Show](key: Key, fields: OneOrMore[(Key, A)]): Single[Id] =
    Protocol("XADD", key *: "*" *: fields.value *: EmptyTuple).as[Bulk, Id]
  final def xadd[A: Show](key: Key, field: (Key, A), fields: (Key, A)*): Single[Id] =
    xadd(key, OneOrMore.unsafeFrom(field :: fields.toList))
  final def xadd[A: Show](key: Key, id: Id, fields: OneOrMore[(Key, A)]): Single[Id] =
    Protocol("XADD", key *: id *: fields.value *: EmptyTuple).as[Bulk, Id]
  final def xadd[A: Show](key: Key, id: Id, field: (Key, A), fields: (Key, A)*): Single[Id] =
    xadd(key, id, OneOrMore.unsafeFrom(field :: fields.toList))
  final def xadd[A: Show](key: Key, trim: Trim, fields: OneOrMore[(Key, A)]): Single[Id] =
    Protocol("XADD", key *: trim.params *: "*" *: fields.value *: EmptyTuple).as[Bulk, Id]
  final def xadd[A: Show](key: Key, trim: Trim, field: (Key, A), fields: (Key, A)*): Single[Id] =
    xadd(key, trim, OneOrMore.unsafeFrom(field :: fields.toList))
  final def xadd[A: Show](key: Key, id: Id, trim: Trim, fields: OneOrMore[(Key, A)]): Single[Id] =
    Protocol("XADD", key *: trim.params *: id *: fields.value *: EmptyTuple).as[Bulk, Id]
  final def xadd[A: Show](key: Key, id: Id, trim: Trim, field: (Key, A), fields: (Key, A)*): Single[Id] =
    xadd(key, id, trim, OneOrMore.unsafeFrom(field :: fields.toList))

  /** XADD only to an existing stream: `None` when it doesn't exist */
  final def xadd[A: Show](key: Key, noMkStream: NoMkStream, fields: OneOrMore[(Key, A)]): Single[Option[Id]] =
    Protocol("XADD", key *: noMkStream *: "*" *: fields.value *: EmptyTuple).as[OrNullBulk[Bulk], Option[Id]].whenRESP3[OrNull[Bulk]]
  final def xadd[A: Show](key: Key, noMkStream: NoMkStream, field: (Key, A), fields: (Key, A)*): Single[Option[Id]] =
    xadd(key, noMkStream, OneOrMore.unsafeFrom(field :: fields.toList))
  final def xadd[A: Show](key: Key, noMkStream: NoMkStream, id: Id, fields: OneOrMore[(Key, A)]): Single[Option[Id]] =
    Protocol("XADD", key *: noMkStream *: id *: fields.value *: EmptyTuple).as[OrNullBulk[Bulk], Option[Id]].whenRESP3[OrNull[Bulk]]
  final def xadd[A: Show](key: Key, noMkStream: NoMkStream, id: Id, field: (Key, A), fields: (Key, A)*): Single[Option[Id]] =
    xadd(key, noMkStream, id, OneOrMore.unsafeFrom(field :: fields.toList))
  final def xadd[A: Show](key: Key, noMkStream: NoMkStream, trim: Trim, fields: OneOrMore[(Key, A)]): Single[Option[Id]] =
    Protocol("XADD", key *: noMkStream *: trim.params *: "*" *: fields.value *: EmptyTuple)
      .as[OrNullBulk[Bulk], Option[Id]]
      .whenRESP3[OrNull[Bulk]]
  final def xadd[A: Show](key: Key, noMkStream: NoMkStream, trim: Trim, field: (Key, A), fields: (Key, A)*): Single[Option[Id]] =
    xadd(key, noMkStream, trim, OneOrMore.unsafeFrom(field :: fields.toList))
  final def xadd[A: Show](key: Key, noMkStream: NoMkStream, id: Id, trim: Trim, fields: OneOrMore[(Key, A)]): Single[Option[Id]] =
    Protocol("XADD", key *: noMkStream *: trim.params *: id *: fields.value *: EmptyTuple)
      .as[OrNullBulk[Bulk], Option[Id]]
      .whenRESP3[OrNull[Bulk]]
  final def xadd[A: Show](key: Key, noMkStream: NoMkStream, id: Id, trim: Trim, field: (Key, A), fields: (Key, A)*): Single[Option[Id]] =
    xadd(key, noMkStream, id, trim, OneOrMore.unsafeFrom(field :: fields.toList))

  /** Deletes the entries, and replies how many it deleted */
  final def xdel(key: Key, ids: OneOrMore[Id]): Single[NonNegLong] =
    Protocol("XDEL", key *: ids.value *: EmptyTuple).as[Num, NonNegLong]
  final def xdel(key: Key, id: Id, ids: Id*): Single[NonNegLong] =
    xdel(key, OneOrMore.unsafeFrom(id :: ids.toList))

  final def xlen(key: Key): SingleRO[NonNegLong] = Protocol("XLEN", key).asReadOnly[Num, NonNegLong]

  final def xrange[A: Read[Bulk, _]](key: Key, start: Bound, end: Bound): SingleRO[Seq[Entry[A]]] =
    Protocol("XRANGE", key.value :: start.param :: end.param :: Nil).asReadOnly(using entries[A])
  final def xrange[A: Read[Bulk, _]](key: Key, start: Bound, end: Bound, count: PosLong): SingleRO[Seq[Entry[A]]] =
    Protocol("XRANGE", key.value :: start.param :: end.param :: "COUNT" :: Show[PosLong].show(count) :: Nil).asReadOnly(using entries[A])

  /** XRANGE in pages of `count` entries, as a [[Loop]]: each page starts after the last entry of the one before, until a page comes short
    */
  final def xrangeAll[A: Read[Bulk, _]](key: Key, count: PosLong): Loop[Entry[A]] = xrangeAll[A](key, Bound.min, Bound.max, count)
  final def xrangeAll[A: Read[Bulk, _]](key: Key, start: Bound, end: Bound, count: PosLong): Loop[Entry[A]] =
    Loop(start)(xrange[A](key, _, end, count)) { (_, page) =>
      // no id comes after the largest, and the server refuses to start after it
      page -> (if (page.size < count.value || page.last.id == Id.largest) None else Some(Bound.exclusive(page.last.id)))
    }

  /** The streams' entries after the given ids, by stream, or `None` when none of them has any */
  final def xread[A: Read[Bulk, _]](streams: OneOrMore[(Key, From)]): SingleRO[Option[Seq[KV[Seq[Entry[A]]]]]] =
    Protocol("XREAD", "STREAMS" :: streams.value.map(_._1.value) ++ streams.value.map(_._2.param))
      .asReadOnly(using StreamP.maybeStreams[A])
      .whenRESP3(using StreamP.maybeStreamsRESP3[A])
  final def xread[A: Read[Bulk, _]](streams: OneOrMore[(Key, From)], count: PosLong): SingleRO[Option[Seq[KV[Seq[Entry[A]]]]]] =
    Protocol("XREAD", "COUNT" :: Show[PosLong].show(count) :: "STREAMS" :: streams.value.map(_._1.value) ++ streams.value.map(_._2.param))
      .asReadOnly(using StreamP.maybeStreams[A])
      .whenRESP3(using StreamP.maybeStreamsRESP3[A])

  /** XRANGE from the end: `end` is the larger bound */
  final def xrevrange[A: Read[Bulk, _]](key: Key, end: Bound, start: Bound): SingleRO[Seq[Entry[A]]] =
    Protocol("XREVRANGE", key.value :: end.param :: start.param :: Nil).asReadOnly(using entries[A])
  final def xrevrange[A: Read[Bulk, _]](key: Key, end: Bound, start: Bound, count: PosLong): SingleRO[Seq[Entry[A]]] =
    Protocol("XREVRANGE", key.value :: end.param :: start.param :: "COUNT" :: Show[PosLong].show(count) :: Nil).asReadOnly(using entries[A])

  /** XREVRANGE in pages of `count` entries, as a [[Loop]]: each page starts before the last entry of the one before, until a page comes
    * short
    */
  final def xrevrangeAll[A: Read[Bulk, _]](key: Key, count: PosLong): Loop[Entry[A]] = xrevrangeAll[A](key, Bound.max, Bound.min, count)
  final def xrevrangeAll[A: Read[Bulk, _]](key: Key, end: Bound, start: Bound, count: PosLong): Loop[Entry[A]] =
    Loop(end)(xrevrange[A](key, _, start, count)) { (_, page) =>
      page -> (if (page.size < count.value) None else Some(Bound.exclusive(page.last.id)))
    }

  /** Trims the stream, and replies how many entries it deleted */
  final def xtrim(key: Key, trim: Trim): Single[NonNegLong] = Protocol("XTRIM", key.value :: trim.params).as[Num, NonNegLong]
}

/** Consumer groups: XGROUP, XREADGROUP, XACK and XPENDING. Redis 6.2 */
trait StreamGroupBaseP extends Features {
  import StreamP.{Bound, Entry, From, GroupFrom, Id, MkStream, NoAck, PendingEntry, PendingSummary}

  // XPENDING's summary, which Dragonfly sends with how many entries each consumer has as a number
  protected def pendingSummaryRESP2: RESPRead.Aux[RESP, PendingSummary] = RESPRead.anyReply(StreamP.pendingSummary)
  protected def pendingSummaryRESP3: RESPRead.Aux[RESP, PendingSummary] = RESPRead.anyReply(StreamP.pendingSummaryRESP3)

  override private[laserdisc] def supported: List[String] =
    super.supported ++ List(
      "XACK",
      "XGROUP CREATE: $ MKSTREAM",
      "XGROUP CREATECONSUMER",
      "XGROUP DELCONSUMER",
      "XGROUP DESTROY",
      "XGROUP HELP",
      "XGROUP SETID: $",
      "XPENDING: IDLE",
      "XREADGROUP: COUNT GROUP NOACK STREAMS"
    )

  final val xgrouphelp: Single[Seq[String]] = Protocol.help("XGROUP")

  /** Acknowledges the entries, and replies how many were pending */
  final def xack(key: Key, group: Key, ids: OneOrMore[Id]): Single[NonNegLong] =
    Protocol("XACK", key *: group *: ids.value *: EmptyTuple).as[Num, NonNegLong]
  final def xack(key: Key, group: Key, id: Id, ids: Id*): Single[NonNegLong] =
    xack(key, group, OneOrMore.unsafeFrom(id :: ids.toList))

  /** Creates a group that will read the stream after `from` (`StreamFrom.latest` for entries added from now on) */
  final def xgroupcreate(key: Key, group: Key, from: From): Single[OK] =
    Protocol("XGROUP", "CREATE" :: key.value :: group.value :: from.param :: Nil).as[Str, OK]
  final def xgroupcreate(key: Key, group: Key, from: From, mkStream: MkStream): Single[OK] =
    Protocol("XGROUP", "CREATE" *: key *: group *: from.param *: mkStream *: EmptyTuple).as[Str, OK]

  /** Creates a consumer in the group, and replies whether it didn't exist yet */
  final def xgroupcreateconsumer(key: Key, group: Key, consumer: Key): Single[Boolean] =
    Protocol("XGROUP", "CREATECONSUMER" :: key.value :: group.value :: consumer.value :: Nil).as[Num, Boolean]

  /** Deletes a consumer from the group, and replies how many entries it had pending */
  final def xgroupdelconsumer(key: Key, group: Key, consumer: Key): Single[NonNegLong] =
    Protocol("XGROUP", "DELCONSUMER" :: key.value :: group.value :: consumer.value :: Nil).as[Num, NonNegLong]

  /** Deletes the group, and replies whether it existed */
  final def xgroupdestroy(key: Key, group: Key): Single[Boolean] =
    Protocol("XGROUP", "DESTROY" :: key.value :: group.value :: Nil).as[Num, Boolean]

  /** Makes the group read the stream after `from` from now on */
  final def xgroupsetid(key: Key, group: Key, from: From): Single[OK] =
    Protocol("XGROUP", "SETID" :: key.value :: group.value :: from.param :: Nil).as[Str, OK]

  /** How many entries are pending in the group, and for which consumers */
  final def xpending(key: Key, group: Key): SingleRO[PendingSummary] =
    Protocol("XPENDING", key.value :: group.value :: Nil)
      .asReadOnly(using pendingSummaryRESP2)
      .whenRESP3(using pendingSummaryRESP3)

  /** The pending entries from `start` to `end`, at most `count`, for one consumer or all of them, and only those idle for at least
    * `idleMilliseconds`
    */
  final def xpending(key: Key, group: Key, start: Bound, end: Bound, count: PosLong): SingleRO[Seq[PendingEntry]] =
    Protocol("XPENDING", key.value :: group.value :: start.param :: end.param :: Show[PosLong].show(count) :: Nil)
      .asReadOnly(using RESPRead.instance(StreamP.pendingEntries))
  final def xpending(key: Key, group: Key, start: Bound, end: Bound, count: PosLong, consumer: Key): SingleRO[Seq[PendingEntry]] =
    Protocol("XPENDING", key.value :: group.value :: start.param :: end.param :: Show[PosLong].show(count) :: consumer.value :: Nil)
      .asReadOnly(using RESPRead.instance(StreamP.pendingEntries))
  final def xpending(
      key: Key,
      group: Key,
      idleMilliseconds: NonNegLong,
      start: Bound,
      end: Bound,
      count: PosLong
  ): SingleRO[Seq[PendingEntry]] =
    Protocol(
      "XPENDING",
      key.value :: group.value :: "IDLE" :: Show[NonNegLong]
        .show(idleMilliseconds) :: start.param :: end.param :: Show[PosLong].show(count) :: Nil
    )
      .asReadOnly(using RESPRead.instance(StreamP.pendingEntries))
  final def xpending(
      key: Key,
      group: Key,
      idleMilliseconds: NonNegLong,
      start: Bound,
      end: Bound,
      count: PosLong,
      consumer: Key
  ): SingleRO[Seq[PendingEntry]] =
    Protocol(
      "XPENDING",
      key.value :: group.value :: "IDLE" :: Show[NonNegLong]
        .show(idleMilliseconds) :: start.param :: end.param :: Show[PosLong].show(count) :: consumer.value :: Nil
    ).asReadOnly(using RESPRead.instance(StreamP.pendingEntries))

  private final def groupStreams(streams: OneOrMore[(Key, GroupFrom)]): List[String] =
    "STREAMS" :: streams.value.map(_._1.value) ++ streams.value.map(_._2.param)

  /** Reads the streams for a consumer of the group, by stream, or `None` when none of them has entries for it */
  final def xreadgroup[A: Read[Bulk, _]](
      group: Key,
      consumer: Key,
      streams: OneOrMore[(Key, GroupFrom)]
  ): Single[Option[Seq[KV[Seq[Entry[A]]]]]] =
    Protocol("XREADGROUP", "GROUP" :: group.value :: consumer.value :: groupStreams(streams))
      .as(using StreamP.maybeStreams[A])
      .whenRESP3(using StreamP.maybeStreamsRESP3[A])
  final def xreadgroup[A: Read[Bulk, _]](
      group: Key,
      consumer: Key,
      streams: OneOrMore[(Key, GroupFrom)],
      count: PosLong
  ): Single[Option[Seq[KV[Seq[Entry[A]]]]]] =
    Protocol("XREADGROUP", "GROUP" :: group.value :: consumer.value :: "COUNT" :: Show[PosLong].show(count) :: groupStreams(streams))
      .as(using StreamP.maybeStreams[A])
      .whenRESP3(using StreamP.maybeStreamsRESP3[A])
  final def xreadgroup[A: Read[Bulk, _]](
      group: Key,
      consumer: Key,
      streams: OneOrMore[(Key, GroupFrom)],
      noAck: NoAck
  ): Single[Option[Seq[KV[Seq[Entry[A]]]]]] =
    Protocol("XREADGROUP", "GROUP" :: group.value :: consumer.value :: Show[NoAck].show(noAck) :: groupStreams(streams))
      .as(using StreamP.maybeStreams[A])
      .whenRESP3(using StreamP.maybeStreamsRESP3[A])
  final def xreadgroup[A: Read[Bulk, _]](
      group: Key,
      consumer: Key,
      streams: OneOrMore[(Key, GroupFrom)],
      count: PosLong,
      noAck: NoAck
  ): Single[Option[Seq[KV[Seq[Entry[A]]]]]] =
    Protocol(
      "XREADGROUP",
      "GROUP" :: group.value :: consumer.value :: "COUNT" :: Show[PosLong].show(count) :: Show[NoAck].show(noAck) :: groupStreams(streams)
    ).as(using StreamP.maybeStreams[A]).whenRESP3(using StreamP.maybeStreamsRESP3[A])
}

/** XCLAIM, XAUTOCLAIM, XINFO and XSETID: Redis 6.2 */
trait StreamClaimAndInfoBaseP extends Features {
  // what XCLAIM and XAUTOCLAIM reply with on Redis 6.2, which also takes what later versions reply with, so that a server can be upgraded
  // before the import moves on
  protected def claimedEntriesRESP3[A: Read[Bulk, _]]: RESPRead.Aux[RESP, Seq[StreamP.Entry[A]]] =
    RESPRead.anyReply(RESPRead.instance(StreamP.claimedOrNilRESP3[A]))
  protected def claimedEntries[A: Read[Bulk, _]]: RESPRead.Aux[RESP, Seq[StreamP.Entry[A]]] =
    RESPRead.anyReply(RESPRead.instance(StreamP.claimedOrNil[A]))

  import StreamP.{AutoClaimed6_2, ClaimOptions, ConsumerInfo6_2, Entry, GroupInfo6_2, Id, StreamInfo, StreamInfoFull6_2}

  override private[laserdisc] def supported: List[String] =
    super.supported ++ List(
      "XAUTOCLAIM: COUNT JUSTID",
      "XCLAIM: FORCE IDLE JUSTID LASTID RETRYCOUNT TIME",
      "XINFO CONSUMERS",
      "XINFO GROUPS",
      "XINFO HELP",
      "XINFO STREAM: COUNT FULL",
      "XSETID"
    )

  final val xinfohelp: Single[Seq[String]] = Protocol.help("XINFO")

  private final def claim(key: Key, group: Key, consumer: Key, minIdleMilliseconds: NonNegLong, ids: OneOrMore[Id]): List[String] =
    key.value :: group.value :: consumer.value :: Show[NonNegLong].show(minIdleMilliseconds) :: ids.value.map(Show[Id].show)

  /** Gives the consumer the pending entries that have been idle for at least `minIdleMilliseconds`, and replies with them */
  final def xclaim[A: Read[Bulk, _]](
      key: Key,
      group: Key,
      consumer: Key,
      minIdleMilliseconds: NonNegLong,
      ids: OneOrMore[Id]
  ): Single[Seq[Entry[A]]] =
    Protocol("XCLAIM", claim(key, group, consumer, minIdleMilliseconds, ids))
      .as(using claimedEntries[A])
      .whenRESP3(using claimedEntriesRESP3[A])
  final def xclaim[A: Read[Bulk, _]](
      key: Key,
      group: Key,
      consumer: Key,
      minIdleMilliseconds: NonNegLong,
      id: Id,
      ids: Id*
  ): Single[Seq[Entry[A]]] =
    xclaim[A](key, group, consumer, minIdleMilliseconds, OneOrMore.unsafeFrom(id :: ids.toList))
  final def xclaim[A: Read[Bulk, _]](
      key: Key,
      group: Key,
      consumer: Key,
      minIdleMilliseconds: NonNegLong,
      ids: OneOrMore[Id],
      options: ClaimOptions
  ): Single[Seq[Entry[A]]] =
    Protocol("XCLAIM", claim(key, group, consumer, minIdleMilliseconds, ids) ++ options.params)
      .as(using claimedEntries[A])
      .whenRESP3(using claimedEntriesRESP3[A])

  /** XCLAIM that replies with the ids only */
  final def xclaimjustid(key: Key, group: Key, consumer: Key, minIdleMilliseconds: NonNegLong, ids: OneOrMore[Id]): Single[Seq[Id]] =
    Protocol("XCLAIM", claim(key, group, consumer, minIdleMilliseconds, ids) :+ "JUSTID").as(using RESPRead.instance(StreamP.ids))
  final def xclaimjustid(key: Key, group: Key, consumer: Key, minIdleMilliseconds: NonNegLong, id: Id, ids: Id*): Single[Seq[Id]] =
    xclaimjustid(key, group, consumer, minIdleMilliseconds, OneOrMore.unsafeFrom(id :: ids.toList))
  final def xclaimjustid(
      key: Key,
      group: Key,
      consumer: Key,
      minIdleMilliseconds: NonNegLong,
      ids: OneOrMore[Id],
      options: ClaimOptions
  ): Single[Seq[Id]] =
    Protocol("XCLAIM", (claim(key, group, consumer, minIdleMilliseconds, ids) ++ options.params) :+ "JUSTID")
      .as(using RESPRead.instance(StreamP.ids))

  private[protocol] final def autoclaim(key: Key, group: Key, consumer: Key, minIdleMilliseconds: NonNegLong, start: Id): List[String] =
    List(key.value, group.value, consumer.value, Show[NonNegLong].show(minIdleMilliseconds), Show[Id].show(start))

  /** Like XCLAIM for the pending entries from `start` on, 100 at a time or `count`, and replies where to start the next call */
  def xautoclaim[A: Read[Bulk, _]](
      key: Key,
      group: Key,
      consumer: Key,
      minIdleMilliseconds: NonNegLong,
      start: Id
  ): Single[AutoClaimed6_2[Entry[A]]] =
    Protocol("XAUTOCLAIM", autoclaim(key, group, consumer, minIdleMilliseconds, start))
      .as(using RESPRead.instance(StreamP.autoClaimed(StreamP.claimedOrNil[A])))
      .whenRESP3(using RESPRead.instance(StreamP.autoClaimed(StreamP.claimedOrNilRESP3[A])))
  def xautoclaim[A: Read[Bulk, _]](
      key: Key,
      group: Key,
      consumer: Key,
      minIdleMilliseconds: NonNegLong,
      start: Id,
      count: PosLong
  ): Single[AutoClaimed6_2[Entry[A]]] =
    Protocol("XAUTOCLAIM", autoclaim(key, group, consumer, minIdleMilliseconds, start) ++ List("COUNT", Show[PosLong].show(count)))
      .as(using RESPRead.instance(StreamP.autoClaimed(StreamP.claimedOrNil[A])))
      .whenRESP3(using RESPRead.instance(StreamP.autoClaimed(StreamP.claimedOrNilRESP3[A])))

  /** XAUTOCLAIM that replies with the ids only */
  def xautoclaimjustid(key: Key, group: Key, consumer: Key, minIdleMilliseconds: NonNegLong, start: Id): Single[AutoClaimed6_2[Id]] =
    Protocol("XAUTOCLAIM", autoclaim(key, group, consumer, minIdleMilliseconds, start) :+ "JUSTID")
      .as(using RESPRead.instance(StreamP.autoClaimed(StreamP.ids)))
  def xautoclaimjustid(
      key: Key,
      group: Key,
      consumer: Key,
      minIdleMilliseconds: NonNegLong,
      start: Id,
      count: PosLong
  ): Single[AutoClaimed6_2[Id]] =
    Protocol(
      "XAUTOCLAIM",
      autoclaim(key, group, consumer, minIdleMilliseconds, start) ++ List("COUNT", Show[PosLong].show(count), "JUSTID")
    )
      .as(using RESPRead.instance(StreamP.autoClaimed(StreamP.ids)))

  def xinfoconsumers(key: Key, group: Key): SingleRO[Seq[ConsumerInfo6_2]] =
    Protocol("XINFO", "CONSUMERS" :: key.value :: group.value :: Nil)
      .asReadOnly(using RESPRead.instance(StreamP.consumerInfos6_2))
      .whenRESP3(using RESPRead.instance(StreamP.consumerInfos6_2RESP3))

  def xinfogroups(key: Key): SingleRO[Seq[GroupInfo6_2]] =
    Protocol("XINFO", "GROUPS" :: key.value :: Nil)
      .asReadOnly(using RESPRead.instance(StreamP.groupInfos6_2))
      .whenRESP3(using RESPRead.instance(StreamP.groupInfos6_2RESP3))

  final def xinfostream[A: Read[Bulk, _]](key: Key): SingleRO[StreamInfo[A]] =
    Protocol("XINFO", "STREAM" :: key.value :: Nil)
      .asReadOnly(using RESPRead.instance(StreamP.streamInfo[A]))
      .whenRESP3(using RESPRead.instance(StreamP.streamInfo[A].resp3))

  /** The stream with its entries and groups in full: the first 10 entries and pending entries of each group and consumer, or `count` of
    * them (0 for all of them)
    */
  def xinfostreamfull[A: Read[Bulk, _]](key: Key): SingleRO[StreamInfoFull6_2[A]] =
    Protocol("XINFO", "STREAM" :: key.value :: "FULL" :: Nil)
      .asReadOnly(using RESPRead.instance(StreamP.streamInfoFull6_2[A]))
      .whenRESP3(using RESPRead.instance(StreamP.streamInfoFull6_2[A].resp3))
  def xinfostreamfull[A: Read[Bulk, _]](key: Key, count: NonNegLong): SingleRO[StreamInfoFull6_2[A]] =
    Protocol("XINFO", "STREAM" :: key.value :: "FULL" :: "COUNT" :: Show[NonNegLong].show(count) :: Nil)
      .asReadOnly(using RESPRead.instance(StreamP.streamInfoFull6_2[A]))
      .whenRESP3(using RESPRead.instance(StreamP.streamInfoFull6_2[A].resp3))

  /** Sets the stream's last id, which new entries' ids must be after */
  final def xsetid(key: Key, lastId: Id): Single[OK] = Protocol("XSETID", key *: lastId *: EmptyTuple).as[Str, OK]
}

/** XPENDING's summary as Dragonfly replies, with how many entries each consumer has as a number */
trait StreamPendingDragonflyP extends StreamGroupBaseP {
  override protected def pendingSummaryRESP2: RESPRead.Aux[RESP, StreamP.PendingSummary] =
    RESPRead.anyReply(StreamP.pendingSummaryDragonfly)
  override protected def pendingSummaryRESP3: RESPRead.Aux[RESP, StreamP.PendingSummary] =
    RESPRead.anyReply(StreamP.pendingSummaryDragonflyRESP3)
}

/** XSETID with ENTRIESADDED and MAXDELETEDID: Redis 7.0 */
trait StreamSetIdEntriesP extends Features {
  import StreamP.Id

  override private[laserdisc] def supported: List[String] = super.supported ++ List("XSETID: ENTRIESADDED MAXDELETEDID")

  /** Like `xsetid`, also setting how many entries were ever added and the largest id deleted */
  final def xsetid(key: Key, lastId: Id, entriesAdded: NonNegLong, maxDeletedId: Id): Single[OK] =
    Protocol(
      "XSETID",
      key.value :: Show[Id]
        .show(lastId) :: "ENTRIESADDED" :: Show[NonNegLong].show(entriesAdded) :: "MAXDELETEDID" :: Show[Id].show(maxDeletedId) :: Nil
    )
      .as[Str, OK]
}

/** XADD with an id whose sequence the server picks: Redis 7.0 */
trait StreamIdAtP extends Features {
  import StreamP.{Id, IdAt, NoMkStream, Trim}

  final def xadd[A: Show](key: Key, id: IdAt, fields: OneOrMore[(Key, A)]): Single[Id] =
    Protocol("XADD", key *: id *: fields.value *: EmptyTuple).as[Bulk, Id]
  final def xadd[A: Show](key: Key, id: IdAt, field: (Key, A), fields: (Key, A)*): Single[Id] =
    xadd(key, id, OneOrMore.unsafeFrom(field :: fields.toList))
  final def xadd[A: Show](key: Key, id: IdAt, trim: Trim, fields: OneOrMore[(Key, A)]): Single[Id] =
    Protocol("XADD", key *: trim.params *: id *: fields.value *: EmptyTuple).as[Bulk, Id]
  final def xadd[A: Show](key: Key, id: IdAt, trim: Trim, field: (Key, A), fields: (Key, A)*): Single[Id] =
    xadd(key, id, trim, OneOrMore.unsafeFrom(field :: fields.toList))
  final def xadd[A: Show](key: Key, noMkStream: NoMkStream, id: IdAt, fields: OneOrMore[(Key, A)]): Single[Option[Id]] =
    Protocol("XADD", key *: noMkStream *: id *: fields.value *: EmptyTuple).as[OrNullBulk[Bulk], Option[Id]].whenRESP3[OrNull[Bulk]]
  final def xadd[A: Show](key: Key, noMkStream: NoMkStream, id: IdAt, field: (Key, A), fields: (Key, A)*): Single[Option[Id]] =
    xadd(key, noMkStream, id, OneOrMore.unsafeFrom(field :: fields.toList))
  final def xadd[A: Show](key: Key, noMkStream: NoMkStream, id: IdAt, trim: Trim, fields: OneOrMore[(Key, A)]): Single[Option[Id]] =
    Protocol("XADD", key *: noMkStream *: trim.params *: id *: fields.value *: EmptyTuple)
      .as[OrNullBulk[Bulk], Option[Id]]
      .whenRESP3[OrNull[Bulk]]
  final def xadd[A: Show](key: Key, noMkStream: NoMkStream, id: IdAt, trim: Trim, field: (Key, A), fields: (Key, A)*): Single[Option[Id]] =
    xadd(key, noMkStream, id, trim, OneOrMore.unsafeFrom(field :: fields.toList))
}

/** KEEPREF, DELREF and ACKED for XADD and XTRIM, and XDELEX and XACKDEL: Redis 8.2 */
trait StreamRefPolicyP extends Features {
  import StreamP.{DeleteResult, Id, NoMkStream, RefPolicy, Trim}

  override private[laserdisc] def supported: List[String] =
    super.supported ++ List(
      "XACKDEL: ACKED DELREF IDS KEEPREF",
      "XADD: ACKED DELREF KEEPREF",
      "XDELEX: ACKED DELREF IDS KEEPREF",
      "XTRIM: ACKED DELREF KEEPREF"
    )

  private final val results = RESPRead[Arr.Of[Num], Seq[DeleteResult]]

  private final def idsParams(ids: OneOrMore[Id]): List[String] = "IDS" :: Show[Int].show(ids.value.length) :: ids.value.map(Show[Id].show)

  /** XADD trimming with a policy for the groups' references */
  final def xadd[A: Show](key: Key, trim: Trim, policy: RefPolicy, fields: OneOrMore[(Key, A)]): Single[Id] =
    Protocol("XADD", key *: policy *: trim.params *: "*" *: fields.value *: EmptyTuple).as[Bulk, Id]
  final def xadd[A: Show](key: Key, trim: Trim, policy: RefPolicy, field: (Key, A), fields: (Key, A)*): Single[Id] =
    xadd(key, trim, policy, OneOrMore.unsafeFrom(field :: fields.toList))
  final def xadd[A: Show](key: Key, id: Id, trim: Trim, policy: RefPolicy, fields: OneOrMore[(Key, A)]): Single[Id] =
    Protocol("XADD", key *: policy *: trim.params *: id *: fields.value *: EmptyTuple).as[Bulk, Id]
  final def xadd[A: Show](key: Key, id: Id, trim: Trim, policy: RefPolicy, field: (Key, A), fields: (Key, A)*): Single[Id] =
    xadd(key, id, trim, policy, OneOrMore.unsafeFrom(field :: fields.toList))
  final def xadd[A: Show](
      key: Key,
      noMkStream: NoMkStream,
      trim: Trim,
      policy: RefPolicy,
      fields: OneOrMore[(Key, A)]
  ): Single[Option[Id]] =
    Protocol("XADD", key *: noMkStream *: policy *: trim.params *: "*" *: fields.value *: EmptyTuple)
      .as[OrNullBulk[Bulk], Option[Id]]
      .whenRESP3[OrNull[Bulk]]
  final def xadd[A: Show](
      key: Key,
      noMkStream: NoMkStream,
      trim: Trim,
      policy: RefPolicy,
      field: (Key, A),
      fields: (Key, A)*
  ): Single[Option[Id]] =
    xadd(key, noMkStream, trim, policy, OneOrMore.unsafeFrom(field :: fields.toList))
  final def xadd[A: Show](
      key: Key,
      noMkStream: NoMkStream,
      id: Id,
      trim: Trim,
      policy: RefPolicy,
      fields: OneOrMore[(Key, A)]
  ): Single[Option[Id]] =
    Protocol("XADD", key *: noMkStream *: policy *: trim.params *: id *: fields.value *: EmptyTuple)
      .as[OrNullBulk[Bulk], Option[Id]]
      .whenRESP3[OrNull[Bulk]]
  final def xadd[A: Show](
      key: Key,
      noMkStream: NoMkStream,
      id: Id,
      trim: Trim,
      policy: RefPolicy,
      field: (Key, A),
      fields: (Key, A)*
  ): Single[Option[Id]] =
    xadd(key, noMkStream, id, trim, policy, OneOrMore.unsafeFrom(field :: fields.toList))
  final def xadd[A: Show](key: Key, id: StreamP.IdAt, trim: Trim, policy: RefPolicy, fields: OneOrMore[(Key, A)]): Single[Id] =
    Protocol("XADD", key *: policy *: trim.params *: id *: fields.value *: EmptyTuple).as[Bulk, Id]
  final def xadd[A: Show](key: Key, id: StreamP.IdAt, trim: Trim, policy: RefPolicy, field: (Key, A), fields: (Key, A)*): Single[Id] =
    xadd(key, id, trim, policy, OneOrMore.unsafeFrom(field :: fields.toList))
  final def xadd[A: Show](
      key: Key,
      noMkStream: NoMkStream,
      id: StreamP.IdAt,
      trim: Trim,
      policy: RefPolicy,
      fields: OneOrMore[(Key, A)]
  ): Single[Option[Id]] =
    Protocol("XADD", key *: noMkStream *: policy *: trim.params *: id *: fields.value *: EmptyTuple)
      .as[OrNullBulk[Bulk], Option[Id]]
      .whenRESP3[OrNull[Bulk]]
  final def xadd[A: Show](
      key: Key,
      noMkStream: NoMkStream,
      id: StreamP.IdAt,
      trim: Trim,
      policy: RefPolicy,
      field: (Key, A),
      fields: (Key, A)*
  ): Single[Option[Id]] =
    xadd(key, noMkStream, id, trim, policy, OneOrMore.unsafeFrom(field :: fields.toList))

  /** Acknowledges the entries for the group and deletes them, with what it did to each */
  final def xackdel(key: Key, group: Key, ids: OneOrMore[Id]): Single[Seq[DeleteResult]] =
    Protocol("XACKDEL", key.value :: group.value :: idsParams(ids)).as(using results)
  final def xackdel(key: Key, group: Key, id: Id, ids: Id*): Single[Seq[DeleteResult]] =
    xackdel(key, group, OneOrMore.unsafeFrom(id :: ids.toList))
  final def xackdel(key: Key, group: Key, ids: OneOrMore[Id], policy: RefPolicy): Single[Seq[DeleteResult]] =
    Protocol("XACKDEL", key.value :: group.value :: Show[RefPolicy].show(policy) :: idsParams(ids)).as(using results)

  /** Deletes the entries, with what it did to each */
  final def xdelex(key: Key, ids: OneOrMore[Id]): Single[Seq[DeleteResult]] =
    Protocol("XDELEX", key.value :: idsParams(ids)).as(using results)
  final def xdelex(key: Key, id: Id, ids: Id*): Single[Seq[DeleteResult]] =
    xdelex(key, OneOrMore.unsafeFrom(id :: ids.toList))
  final def xdelex(key: Key, ids: OneOrMore[Id], policy: RefPolicy): Single[Seq[DeleteResult]] =
    Protocol("XDELEX", key.value :: Show[RefPolicy].show(policy) :: idsParams(ids)).as(using results)

  final def xtrim(key: Key, trim: Trim, policy: RefPolicy): Single[NonNegLong] =
    Protocol("XTRIM", key.value :: trim.params ++ List(Show[RefPolicy].show(policy))).as[Num, NonNegLong]
}

/** IDMP and IDMPAUTO for XADD, and XCFGSET: Redis 8.6 */
trait StreamIdmpP extends Features {
  import StreamP.{Id, Idmp, IdmpConfig, NoMkStream, RefPolicy, Trim}

  override private[laserdisc] def supported: List[String] =
    super.supported ++ List("XADD: IDMP IDMPAUTO", "XCFGSET: IDMP-DURATION IDMP-MAXSIZE")

  /** XADD that adds the entry only once for the producer and idempotency id, and replies with that entry's id */
  final def xadd[A: Show](key: Key, idmp: Idmp, fields: OneOrMore[(Key, A)]): Single[Id] =
    Protocol("XADD", key *: idmp.params *: "*" *: fields.value *: EmptyTuple).as[Bulk, Id]
  final def xadd[A: Show](key: Key, idmp: Idmp, field: (Key, A), fields: (Key, A)*): Single[Id] =
    xadd(key, idmp, OneOrMore.unsafeFrom(field :: fields.toList))
  final def xadd[A: Show](key: Key, idmp: Idmp, trim: Trim, fields: OneOrMore[(Key, A)]): Single[Id] =
    Protocol("XADD", key *: idmp.params *: trim.params *: "*" *: fields.value *: EmptyTuple).as[Bulk, Id]
  final def xadd[A: Show](key: Key, idmp: Idmp, trim: Trim, field: (Key, A), fields: (Key, A)*): Single[Id] =
    xadd(key, idmp, trim, OneOrMore.unsafeFrom(field :: fields.toList))
  final def xadd[A: Show](key: Key, idmp: Idmp, trim: Trim, policy: RefPolicy, fields: OneOrMore[(Key, A)]): Single[Id] =
    Protocol("XADD", key *: policy *: idmp.params *: trim.params *: "*" *: fields.value *: EmptyTuple).as[Bulk, Id]
  final def xadd[A: Show](key: Key, idmp: Idmp, trim: Trim, policy: RefPolicy, field: (Key, A), fields: (Key, A)*): Single[Id] =
    xadd(key, idmp, trim, policy, OneOrMore.unsafeFrom(field :: fields.toList))

  /** Only to an existing stream: `None` when it doesn't exist */
  final def xadd[A: Show](key: Key, noMkStream: NoMkStream, idmp: Idmp, fields: OneOrMore[(Key, A)]): Single[Option[Id]] =
    Protocol("XADD", key *: noMkStream *: idmp.params *: "*" *: fields.value *: EmptyTuple)
      .as[OrNullBulk[Bulk], Option[Id]]
      .whenRESP3[OrNull[Bulk]]
  final def xadd[A: Show](key: Key, noMkStream: NoMkStream, idmp: Idmp, field: (Key, A), fields: (Key, A)*): Single[Option[Id]] =
    xadd(key, noMkStream, idmp, OneOrMore.unsafeFrom(field :: fields.toList))
  final def xadd[A: Show](key: Key, noMkStream: NoMkStream, idmp: Idmp, trim: Trim, fields: OneOrMore[(Key, A)]): Single[Option[Id]] =
    Protocol("XADD", key *: noMkStream *: idmp.params *: trim.params *: "*" *: fields.value *: EmptyTuple)
      .as[OrNullBulk[Bulk], Option[Id]]
      .whenRESP3[OrNull[Bulk]]
  final def xadd[A: Show](
      key: Key,
      noMkStream: NoMkStream,
      idmp: Idmp,
      trim: Trim,
      field: (Key, A),
      fields: (Key, A)*
  ): Single[Option[Id]] =
    xadd(key, noMkStream, idmp, trim, OneOrMore.unsafeFrom(field :: fields.toList))
  final def xadd[A: Show](
      key: Key,
      noMkStream: NoMkStream,
      idmp: Idmp,
      trim: Trim,
      policy: RefPolicy,
      fields: OneOrMore[(Key, A)]
  ): Single[Option[Id]] =
    Protocol("XADD", key *: noMkStream *: policy *: idmp.params *: trim.params *: "*" *: fields.value *: EmptyTuple)
      .as[OrNullBulk[Bulk], Option[Id]]
      .whenRESP3[OrNull[Bulk]]
  final def xadd[A: Show](
      key: Key,
      noMkStream: NoMkStream,
      idmp: Idmp,
      trim: Trim,
      policy: RefPolicy,
      field: (Key, A),
      fields: (Key, A)*
  ): Single[Option[Id]] =
    xadd(key, noMkStream, idmp, trim, policy, OneOrMore.unsafeFrom(field :: fields.toList))

  final def xcfgset(key: Key, config: IdmpConfig): Single[OK] = Protocol("XCFGSET", key.value :: config.params).as[Str, OK]
}

/** XNACK: Redis 8.8 */
trait StreamNackP extends Features {
  import StreamP.{Id, NackMode, NackOptions}

  override private[laserdisc] def supported: List[String] =
    super.supported ++ List("XNACK: FAIL FATAL FORCE IDS RETRYCOUNT SILENT")

  private final def params(key: Key, group: Key, mode: NackMode, ids: OneOrMore[Id]): List[String] =
    key.value :: group.value :: Show[NackMode].show(mode) :: "IDS" :: Show[Int].show(ids.value.length) :: ids.value.map(Show[Id].show)

  /** Gives the entries back to the group for another consumer to read, with how many it gave back */
  final def xnack(key: Key, group: Key, mode: NackMode, ids: OneOrMore[Id]): Single[NonNegLong] =
    Protocol("XNACK", params(key, group, mode, ids)).as[Num, NonNegLong]
  final def xnack(key: Key, group: Key, mode: NackMode, id: Id, ids: Id*): Single[NonNegLong] =
    xnack(key, group, mode, OneOrMore.unsafeFrom(id :: ids.toList))
  final def xnack(key: Key, group: Key, mode: NackMode, ids: OneOrMore[Id], options: NackOptions): Single[NonNegLong] =
    Protocol("XNACK", params(key, group, mode, ids) ++ options.params).as[Num, NonNegLong]
}

/** XREADGROUP with CLAIM: Redis 8.4 */
trait StreamReadGroupClaimP extends Features {
  import StreamP.{ClaimedEntry, NoAck, claimParams, maybeClaimed}

  override private[laserdisc] def supported: List[String] = super.supported ++ List("XREADGROUP: CLAIM")

  private final def countParams(count: PosLong): List[String] = List("COUNT", Show[PosLong].show(count))

  /** Reads new entries for a consumer of the group, by stream, or `None` when there are none, first taking over other consumers' entries
    * that have been pending for at least `minIdleMilliseconds`
    */
  final def xreadgroupclaim[A: Read[Bulk, _]](
      group: Key,
      consumer: Key,
      keys: OneOrMoreKeys,
      minIdleMilliseconds: NonNegLong
  ): Single[Option[Seq[KV[Seq[ClaimedEntry[A]]]]]] =
    Protocol("XREADGROUP", claimParams(group, consumer, minIdleMilliseconds, keys, Nil, Nil))
      .as(using maybeClaimed[A])
      .whenRESP3(using StreamP.maybeClaimedRESP3[A])
  final def xreadgroupclaim[A: Read[Bulk, _]](
      group: Key,
      consumer: Key,
      keys: OneOrMoreKeys,
      minIdleMilliseconds: NonNegLong,
      count: PosLong
  ): Single[Option[Seq[KV[Seq[ClaimedEntry[A]]]]]] =
    Protocol("XREADGROUP", claimParams(group, consumer, minIdleMilliseconds, keys, countParams(count), Nil))
      .as(using maybeClaimed[A])
      .whenRESP3(using StreamP.maybeClaimedRESP3[A])
  final def xreadgroupclaim[A: Read[Bulk, _]](
      group: Key,
      consumer: Key,
      keys: OneOrMoreKeys,
      minIdleMilliseconds: NonNegLong,
      noAck: NoAck
  ): Single[Option[Seq[KV[Seq[ClaimedEntry[A]]]]]] =
    Protocol("XREADGROUP", claimParams(group, consumer, minIdleMilliseconds, keys, Nil, List(Show[NoAck].show(noAck))))
      .as(using maybeClaimed[A])
      .whenRESP3(using StreamP.maybeClaimedRESP3[A])
  final def xreadgroupclaim[A: Read[Bulk, _]](
      group: Key,
      consumer: Key,
      keys: OneOrMoreKeys,
      minIdleMilliseconds: NonNegLong,
      count: PosLong,
      noAck: NoAck
  ): Single[Option[Seq[KV[Seq[ClaimedEntry[A]]]]]] =
    Protocol("XREADGROUP", claimParams(group, consumer, minIdleMilliseconds, keys, countParams(count), List(Show[NoAck].show(noAck))))
      .as(using maybeClaimed[A])
      .whenRESP3(using StreamP.maybeClaimedRESP3[A])
}

/** XREAD and XREADGROUP with MAXCOUNT and MAXSIZE: Redis 8.10 */
trait StreamReadLimitsP extends Features {
  import StreamP.{ClaimedEntry, Entry, From, GroupFrom, NoAck, ReadLimits, claimParams, maybeClaimed, maybeStreams, streamsParams}

  override private[laserdisc] def supported: List[String] =
    super.supported ++ List("XREAD: MAXCOUNT MAXSIZE", "XREADGROUP: MAXCOUNT MAXSIZE")

  /** The streams' entries after the given ids, by stream, up to the limits for the whole read, or `None` when none of them has any */
  final def xread[A: Read[Bulk, _]](streams: OneOrMore[(Key, From)], limits: ReadLimits): SingleRO[Option[Seq[KV[Seq[Entry[A]]]]]] =
    Protocol("XREAD", limits.params ++ streamsParams(streams)(_.param))
      .asReadOnly(using maybeStreams[A])
      .whenRESP3(using StreamP.maybeStreamsRESP3[A])
  final def xread[A: Read[Bulk, _]](
      streams: OneOrMore[(Key, From)],
      count: PosLong,
      limits: ReadLimits
  ): SingleRO[Option[Seq[KV[Seq[Entry[A]]]]]] =
    Protocol("XREAD", limits.withCount(count) ++ streamsParams(streams)(_.param))
      .asReadOnly(using maybeStreams[A])
      .whenRESP3(using StreamP.maybeStreamsRESP3[A])

  private final def group(group: Key, consumer: Key): List[String] = List("GROUP", group.value, consumer.value)

  /** Reads the streams for a consumer of the group, by stream, up to the limits for the whole read, or `None` when none of them has entries
    * for it
    */
  final def xreadgroup[A: Read[Bulk, _]](
      group: Key,
      consumer: Key,
      streams: OneOrMore[(Key, GroupFrom)],
      limits: ReadLimits
  ): Single[Option[Seq[KV[Seq[Entry[A]]]]]] =
    Protocol("XREADGROUP", this.group(group, consumer) ++ limits.params ++ streamsParams(streams)(_.param))
      .as(using maybeStreams[A])
      .whenRESP3(using StreamP.maybeStreamsRESP3[A])
  final def xreadgroup[A: Read[Bulk, _]](
      group: Key,
      consumer: Key,
      streams: OneOrMore[(Key, GroupFrom)],
      count: PosLong,
      limits: ReadLimits
  ): Single[Option[Seq[KV[Seq[Entry[A]]]]]] =
    Protocol("XREADGROUP", this.group(group, consumer) ++ limits.withCount(count) ++ streamsParams(streams)(_.param))
      .as(using maybeStreams[A])
      .whenRESP3(using StreamP.maybeStreamsRESP3[A])
  final def xreadgroup[A: Read[Bulk, _]](
      group: Key,
      consumer: Key,
      streams: OneOrMore[(Key, GroupFrom)],
      limits: ReadLimits,
      noAck: NoAck
  ): Single[Option[Seq[KV[Seq[Entry[A]]]]]] =
    Protocol("XREADGROUP", this.group(group, consumer) ++ limits.params ++ (Show[NoAck].show(noAck) :: streamsParams(streams)(_.param)))
      .as(using maybeStreams[A])
      .whenRESP3(using StreamP.maybeStreamsRESP3[A])
  final def xreadgroup[A: Read[Bulk, _]](
      group: Key,
      consumer: Key,
      streams: OneOrMore[(Key, GroupFrom)],
      count: PosLong,
      limits: ReadLimits,
      noAck: NoAck
  ): Single[Option[Seq[KV[Seq[Entry[A]]]]]] =
    Protocol(
      "XREADGROUP",
      this.group(group, consumer) ++ limits.withCount(count) ++ (Show[NoAck].show(noAck) :: streamsParams(streams)(_.param))
    ).as(using maybeStreams[A]).whenRESP3(using StreamP.maybeStreamsRESP3[A])

  /** XREADGROUP with CLAIM, up to the limits for the whole read */
  final def xreadgroupclaim[A: Read[Bulk, _]](
      group: Key,
      consumer: Key,
      keys: OneOrMoreKeys,
      minIdleMilliseconds: NonNegLong,
      limits: ReadLimits
  ): Single[Option[Seq[KV[Seq[ClaimedEntry[A]]]]]] =
    Protocol("XREADGROUP", claimParams(group, consumer, minIdleMilliseconds, keys, limits.params, Nil))
      .as(using maybeClaimed[A])
      .whenRESP3(using StreamP.maybeClaimedRESP3[A])
  final def xreadgroupclaim[A: Read[Bulk, _]](
      group: Key,
      consumer: Key,
      keys: OneOrMoreKeys,
      minIdleMilliseconds: NonNegLong,
      count: PosLong,
      limits: ReadLimits
  ): Single[Option[Seq[KV[Seq[ClaimedEntry[A]]]]]] =
    Protocol("XREADGROUP", claimParams(group, consumer, minIdleMilliseconds, keys, limits.withCount(count), Nil))
      .as(using maybeClaimed[A])
      .whenRESP3(using StreamP.maybeClaimedRESP3[A])
  final def xreadgroupclaim[A: Read[Bulk, _]](
      group: Key,
      consumer: Key,
      keys: OneOrMoreKeys,
      minIdleMilliseconds: NonNegLong,
      limits: ReadLimits,
      noAck: NoAck
  ): Single[Option[Seq[KV[Seq[ClaimedEntry[A]]]]]] =
    Protocol("XREADGROUP", claimParams(group, consumer, minIdleMilliseconds, keys, limits.params, List(Show[NoAck].show(noAck))))
      .as(using maybeClaimed[A])
      .whenRESP3(using StreamP.maybeClaimedRESP3[A])
  final def xreadgroupclaim[A: Read[Bulk, _]](
      group: Key,
      consumer: Key,
      keys: OneOrMoreKeys,
      minIdleMilliseconds: NonNegLong,
      count: PosLong,
      limits: ReadLimits,
      noAck: NoAck
  ): Single[Option[Seq[KV[Seq[ClaimedEntry[A]]]]]] =
    Protocol(
      "XREADGROUP",
      claimParams(group, consumer, minIdleMilliseconds, keys, limits.withCount(count), List(Show[NoAck].show(noAck)))
    ).as(using maybeClaimed[A]).whenRESP3(using StreamP.maybeClaimedRESP3[A])
}

/** XGROUP CREATE and XGROUP SETID with ENTRIESREAD: Redis 7.0 */
trait StreamGroupEntriesReadP extends Features {
  import StreamP.{From, MkStream}

  override private[laserdisc] def supported: List[String] =
    super.supported ++ List("XGROUP CREATE: ENTRIESREAD", "XGROUP SETID: ENTRIESREAD")

  /** Like `xgroupcreate`, telling the group how many entries it has already read, so that it can report its lag */
  final def xgroupcreate(key: Key, group: Key, from: From, entriesRead: NonNegLong): Single[OK] =
    Protocol("XGROUP", "CREATE" :: key.value :: group.value :: from.param :: "ENTRIESREAD" :: Show[NonNegLong].show(entriesRead) :: Nil)
      .as[Str, OK]
  final def xgroupcreate(key: Key, group: Key, from: From, mkStream: MkStream, entriesRead: NonNegLong): Single[OK] =
    Protocol("XGROUP", "CREATE" *: key *: group *: from.param *: mkStream *: "ENTRIESREAD" *: entriesRead *: EmptyTuple).as[Str, OK]

  final def xgroupsetid(key: Key, group: Key, from: From, entriesRead: NonNegLong): Single[OK] =
    Protocol("XGROUP", "SETID" :: key.value :: group.value :: from.param :: "ENTRIESREAD" :: Show[NonNegLong].show(entriesRead) :: Nil)
      .as[Str, OK]
}

/** XCLAIM and XAUTOCLAIM as they reply from Redis 7.0: deleted entries are left out, and XAUTOCLAIM also lists their ids */
trait StreamClaimDeletedP extends StreamClaimAndInfoBaseP {
  import StreamP.{AutoClaimed7_0, Entry, Id}

  override protected def claimedEntriesRESP3[A: Read[Bulk, _]]: RESPRead.Aux[RESP, Seq[StreamP.Entry[A]]] = claimedEntries[A]
  override protected def claimedEntries[A: Read[Bulk, _]]: RESPRead.Aux[RESP, Seq[StreamP.Entry[A]]]      =
    RESPRead.anyReply(RESPRead.instance(StreamP.entries[A]))

  override def xautoclaim[A: Read[Bulk, _]](
      key: Key,
      group: Key,
      consumer: Key,
      minIdleMilliseconds: NonNegLong,
      start: Id
  ): Single[AutoClaimed7_0[Entry[A]]] =
    Protocol("XAUTOCLAIM", autoclaim(key, group, consumer, minIdleMilliseconds, start))
      .as(using RESPRead.instance(StreamP.autoClaimedWithDeleted(StreamP.entries[A])))
  override def xautoclaim[A: Read[Bulk, _]](
      key: Key,
      group: Key,
      consumer: Key,
      minIdleMilliseconds: NonNegLong,
      start: Id,
      count: PosLong
  ): Single[AutoClaimed7_0[Entry[A]]] =
    Protocol("XAUTOCLAIM", autoclaim(key, group, consumer, minIdleMilliseconds, start) ++ List("COUNT", Show[PosLong].show(count)))
      .as(using RESPRead.instance(StreamP.autoClaimedWithDeleted(StreamP.entries[A])))
  override def xautoclaimjustid(
      key: Key,
      group: Key,
      consumer: Key,
      minIdleMilliseconds: NonNegLong,
      start: Id
  ): Single[AutoClaimed7_0[Id]] =
    Protocol("XAUTOCLAIM", autoclaim(key, group, consumer, minIdleMilliseconds, start) :+ "JUSTID")
      .as(using RESPRead.instance(StreamP.autoClaimedWithDeleted(StreamP.ids)))
  override def xautoclaimjustid(
      key: Key,
      group: Key,
      consumer: Key,
      minIdleMilliseconds: NonNegLong,
      start: Id,
      count: PosLong
  ): Single[AutoClaimed7_0[Id]] =
    Protocol(
      "XAUTOCLAIM",
      autoclaim(key, group, consumer, minIdleMilliseconds, start) ++ List("COUNT", Show[PosLong].show(count), "JUSTID")
    )
      .as(using RESPRead.instance(StreamP.autoClaimedWithDeleted(StreamP.ids)))
}

/** XINFO GROUPS and XINFO STREAM FULL as they reply from Redis 7.0, with how many entries each group read and how far behind it is */
trait StreamInfo7_0P extends StreamClaimAndInfoBaseP {
  import StreamP.{GroupInfo7_0, StreamInfoFull7_0}

  override def xinfogroups(key: Key): SingleRO[Seq[GroupInfo7_0]] =
    Protocol("XINFO", "GROUPS" :: key.value :: Nil)
      .asReadOnly(using RESPRead.instance(StreamP.groupInfos7_0))
      .whenRESP3(using RESPRead.instance(StreamP.groupInfos7_0RESP3))
  override def xinfostreamfull[A: Read[Bulk, _]](key: Key): SingleRO[StreamInfoFull7_0[A]] =
    Protocol("XINFO", "STREAM" :: key.value :: "FULL" :: Nil)
      .asReadOnly(using RESPRead.instance(StreamP.streamInfoFull7_0[A]))
      .whenRESP3(using RESPRead.instance(StreamP.streamInfoFull7_0[A].resp3))
  override def xinfostreamfull[A: Read[Bulk, _]](key: Key, count: NonNegLong): SingleRO[StreamInfoFull7_0[A]] =
    Protocol("XINFO", "STREAM" :: key.value :: "FULL" :: "COUNT" :: Show[NonNegLong].show(count) :: Nil)
      .asReadOnly(using RESPRead.instance(StreamP.streamInfoFull7_0[A]))
      .whenRESP3(using RESPRead.instance(StreamP.streamInfoFull7_0[A].resp3))
}

/** XINFO CONSUMERS and XINFO STREAM FULL as they reply from Redis 7.2, with when each consumer last read something */
trait StreamInfo7_2P extends StreamInfo7_0P {
  import StreamP.{ConsumerInfo7_2, StreamInfoFull7_2}

  override def xinfoconsumers(key: Key, group: Key): SingleRO[Seq[ConsumerInfo7_2]] =
    Protocol("XINFO", "CONSUMERS" :: key.value :: group.value :: Nil)
      .asReadOnly(using RESPRead.instance(StreamP.consumerInfos7_2))
      .whenRESP3(using RESPRead.instance(StreamP.consumerInfos7_2RESP3))
  override def xinfostreamfull[A: Read[Bulk, _]](key: Key): SingleRO[StreamInfoFull7_2[A]] =
    Protocol("XINFO", "STREAM" :: key.value :: "FULL" :: Nil)
      .asReadOnly(using RESPRead.instance(StreamP.streamInfoFull7_2[A]))
      .whenRESP3(using RESPRead.instance(StreamP.streamInfoFull7_2[A].resp3))
  override def xinfostreamfull[A: Read[Bulk, _]](key: Key, count: NonNegLong): SingleRO[StreamInfoFull7_2[A]] =
    Protocol("XINFO", "STREAM" :: key.value :: "FULL" :: "COUNT" :: Show[NonNegLong].show(count) :: Nil)
      .asReadOnly(using RESPRead.instance(StreamP.streamInfoFull7_2[A]))
      .whenRESP3(using RESPRead.instance(StreamP.streamInfoFull7_2[A].resp3))
}

trait StreamP
    extends StreamBaseP
    with StreamGroupBaseP
    with StreamClaimAndInfoBaseP
    with StreamClaimDeletedP
    with StreamGroupEntriesReadP
    with StreamSetIdEntriesP
    with StreamIdAtP
    with StreamRefPolicyP
    with StreamReadGroupClaimP
    with StreamIdmpP
    with StreamNackP
    with StreamReadLimitsP
    with StreamInfo7_2P {
  override val streamtypes: StreamP.StreamTypes & StreamP.StreamIdAtTypes & StreamP.StreamRefPolicyTypes & StreamP.StreamClaimTypes & StreamP.StreamIdmpTypes & StreamP.StreamNackTypes & StreamP.StreamReadLimitsTypes =
    new StreamP.StreamTypes
      with StreamP.StreamIdAtTypes
      with StreamP.StreamRefPolicyTypes
      with StreamP.StreamClaimTypes
      with StreamP.StreamIdmpTypes
      with StreamP.StreamNackTypes
      with StreamP.StreamReadLimitsTypes {}
}
