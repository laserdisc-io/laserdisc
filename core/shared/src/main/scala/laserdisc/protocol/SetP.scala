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

object SetP {

  /** APPROX, for SUNIONCARD */
  final class Approx private[SetP] ()
  private[laserdisc] object Approx {
    final val approx: Approx = new Approx

    implicit val approxShow: Show[Approx] = Show.const("APPROX")
  }

  // the builders each feature's commands take, and the types of their replies
  trait SetTypes          {}
  trait SetUnionCardTypes {
    final val approx: SetP.Approx = SetP.Approx.approx
  }

  // the same names for laserdisc's own code, which can't read the members a version overrides while it's being built
  private[protocol] object internal extends SetTypes with SetUnionCardTypes
}

trait SetBaseP extends Features {
  override private[laserdisc] def supported: List[String] =
    super.supported ++ List(
      "SADD",
      "SCARD",
      "SDIFF",
      "SDIFFSTORE",
      "SINTER",
      "SINTERSTORE",
      "SISMEMBER",
      "SMEMBERS",
      "SMISMEMBER",
      "SMOVE",
      "SPOP",
      "SRANDMEMBER",
      "SREM",
      "SSCAN: COUNT MATCH",
      "SUNION",
      "SUNIONSTORE"
    )

  private final val zeroIsNone = RESPRead.instance(Read.numZeroIsNone[PosInt])

  /** The builders of this family's commands, and the types of their replies */
  val settypes: SetP.SetTypes = new SetP.SetTypes {}

  final def sadd[A: Show](key: Key, members: OneOrMore[A]): Single[NonNegInt] =
    Protocol("SADD", key *: members.value *: EmptyTuple).as[Num, NonNegInt]

  final def scard(key: Key): SingleRO[Option[PosInt]] = Protocol("SCARD", key).asReadOnly(using zeroIsNone)

  final def sdiff[A: Read[Bulk, _]](keys: TwoOrMoreKeys): SingleRO[Seq[A]] =
    Protocol("SDIFF", keys.value).asReadOnly[Arr.Of[Bulk], Seq[A]].whenRESP3[Uniq.Of[Bulk]]

  final def sdiffstore(keys: TwoOrMoreKeys, destinationKey: Key): Single[NonNegInt] =
    Protocol("SDIFFSTORE", destinationKey :: keys.value).as[Num, NonNegInt]

  final def sinter[A: Read[Bulk, _]](keys: TwoOrMoreKeys): SingleRO[Seq[A]] =
    Protocol("SINTER", keys.value).asReadOnly[Arr.Of[Bulk], Seq[A]].whenRESP3[Uniq.Of[Bulk]]

  final def sinterstore(keys: TwoOrMoreKeys, destinationKey: Key): Single[NonNegInt] =
    Protocol("SINTERSTORE", destinationKey :: keys.value).as[Num, NonNegInt]

  final def sismember[A: Show](key: Key, member: A): SingleRO[Boolean] =
    Protocol("SISMEMBER", key *: member *: EmptyTuple).asReadOnly[Num, Boolean]

  final def smembers[A: Read[Bulk, _]](key: Key): SingleRO[Seq[A]] =
    Protocol("SMEMBERS", key).asReadOnly[Arr.Of[Bulk], Seq[A]].whenRESP3[Uniq.Of[Bulk]]

  final def smismember[A: Show](key: Key, members: OneOrMore[A]): SingleRO[Seq[Boolean]] =
    Protocol("SMISMEMBER", key *: members.value *: EmptyTuple).asReadOnly[Arr.Of[Num], Seq[Boolean]]
  final def smismember[A: Show](key: Key, member: A, members: A*): SingleRO[Seq[Boolean]] =
    smismember(key, OneOrMore.unsafeFrom(member :: members.toList))

  final def smove[A: Show](source: Key, destination: Key, member: A): Single[Boolean] =
    Protocol("SMOVE", source *: destination *: member *: EmptyTuple).as[Num, Boolean]

  final def spop[A: Read[Bulk, _]](key: Key): Single[Option[A]] =
    Protocol("SPOP", key).as[OrNullBulk[Bulk], Option[A]].whenRESP3[OrNull[Bulk]]
  final def spop[A: Read[Bulk, _]](key: Key, count: PosInt): Single[Seq[A]] =
    Protocol("SPOP", key *: count *: EmptyTuple).as[Arr.Of[Bulk], Seq[A]].whenRESP3[Uniq.Of[Bulk]]

  final def srandmember[A: Read[Bulk, _]](key: Key): SingleRO[Option[A]] =
    Protocol("SRANDMEMBER", key).asReadOnly[OrNullBulk[Bulk], Option[A]].whenRESP3[OrNull[Bulk]]
  // an array under RESP3 too, except on Dragonfly
  def srandmembers[A: Read[Bulk, _]](key: Key, count: NonZeroInt): Single[Seq[A]] =
    Protocol("SRANDMEMBER", key *: count *: EmptyTuple).as[Arr.Of[Bulk], Seq[A]]

  final def srem[A: Show](key: Key, members: OneOrMore[A]): Single[NonNegInt] =
    Protocol("SREM", key *: members.value *: EmptyTuple).as[Num, NonNegInt]

  final def sscan[A: Read[Bulk, _]](key: Key, cursor: Cursor): SingleRO[Scan[A]] =
    Protocol("SSCAN", key *: cursor *: EmptyTuple).asReadOnly[ScanOf[Arr.Of[Bulk]], Scan[A]]
  final def sscan[A: Read[Bulk, _]](key: Key, cursor: Cursor, pattern: GlobPattern): SingleRO[Scan[A]] =
    Protocol("SSCAN", key *: cursor *: "MATCH" *: pattern *: EmptyTuple).asReadOnly[ScanOf[Arr.Of[Bulk]], Scan[A]]
  final def sscan[A: Read[Bulk, _]](key: Key, cursor: Cursor, count: PosInt): SingleRO[Scan[A]] =
    Protocol("SSCAN", key *: cursor *: "COUNT" *: count *: EmptyTuple).asReadOnly[ScanOf[Arr.Of[Bulk]], Scan[A]]
  final def sscan[A: Read[Bulk, _]](key: Key, cursor: Cursor, pattern: GlobPattern, count: PosInt): SingleRO[Scan[A]] =
    Protocol("SSCAN", key *: cursor *: "MATCH" *: pattern *: "COUNT" *: count *: EmptyTuple).asReadOnly[ScanOf[Arr.Of[Bulk]], Scan[A]]

  /** SSCAN from cursor 0 until the server is done, as a [[Loop]]. A member may come more than once */
  final def sscanAll[A: Read[Bulk, _]](key: Key): Loop[A]                       = Loop.cursor(sscan[A](key, _))(scanned[A])
  final def sscanAll[A: Read[Bulk, _]](key: Key, pattern: GlobPattern): Loop[A] = Loop.cursor(sscan[A](key, _, pattern))(scanned[A])
  final def sscanAll[A: Read[Bulk, _]](key: Key, count: PosInt): Loop[A]        = Loop.cursor(sscan[A](key, _, count))(scanned[A])
  final def sscanAll[A: Read[Bulk, _]](key: Key, pattern: GlobPattern, count: PosInt): Loop[A] =
    Loop.cursor(sscan[A](key, _, pattern, count))(scanned[A])

  final def sunion[A: Read[Bulk, _]](keys: TwoOrMoreKeys): SingleRO[Seq[A]] =
    Protocol("SUNION", keys.value).asReadOnly[Arr.Of[Bulk], Seq[A]].whenRESP3[Uniq.Of[Bulk]]

  final def sunionstore(keys: TwoOrMoreKeys, destinationKey: Key): Single[NonNegInt] =
    Protocol("SUNIONSTORE", destinationKey :: keys.value).as[Num, NonNegInt]
}

/** SRANDMEMBER with a count as Dragonfly replies under RESP3, with a set, where the others reply with an array */
trait SetRandMembersDragonflyP extends SetBaseP {
  override def srandmembers[A: Read[Bulk, _]](key: Key, count: NonZeroInt): Single[Seq[A]] =
    Protocol("SRANDMEMBER", key *: count *: EmptyTuple).as[Arr.Of[Bulk], Seq[A]].whenRESP3[Uniq.Of[Bulk]]
}

/** SINTERCARD: Redis 7.0 */
trait SetInterCardP extends Features {
  override private[laserdisc] def supported: List[String] = super.supported ++ List("SINTERCARD: LIMIT")

  final def sintercard(keys: TwoOrMoreKeys): SingleRO[NonNegInt] =
    Protocol("SINTERCARD", keys.value.length *: keys.value *: EmptyTuple).asReadOnly[Num, NonNegInt]
  final def sintercard(key1: Key, key2: Key, keys: Key*): SingleRO[NonNegInt] =
    sintercard(TwoOrMoreKeys.unsafeFrom(key1 :: key2 :: keys.toList))
  final def sintercard(keys: TwoOrMoreKeys, limit: PosInt): SingleRO[NonNegInt] =
    Protocol("SINTERCARD", keys.value.length *: keys.value *: "LIMIT" *: limit *: EmptyTuple).asReadOnly[Num, NonNegInt]
}

/** SDIFFCARD: Redis 8.10 */
trait SetDiffCardP extends Features {
  override private[laserdisc] def supported: List[String] = super.supported ++ List("SDIFFCARD: LIMIT")

  final def sdiffcard(keys: TwoOrMoreKeys): SingleRO[NonNegInt] =
    Protocol("SDIFFCARD", keys.value.length *: keys.value *: EmptyTuple).asReadOnly[Num, NonNegInt]
  final def sdiffcard(key1: Key, key2: Key, keys: Key*): SingleRO[NonNegInt] =
    sdiffcard(TwoOrMoreKeys.unsafeFrom(key1 :: key2 :: keys.toList))
  final def sdiffcard(keys: TwoOrMoreKeys, limit: PosInt): SingleRO[NonNegInt] =
    Protocol("SDIFFCARD", keys.value.length *: keys.value *: "LIMIT" *: limit *: EmptyTuple).asReadOnly[Num, NonNegInt]
}

/** SUNIONCARD: Redis 8.10 */
trait SetUnionCardP extends Features {
  import SetP.Approx

  override private[laserdisc] def supported: List[String] = super.supported ++ List("SUNIONCARD: APPROX LIMIT")

  final def sunioncard(keys: TwoOrMoreKeys): SingleRO[NonNegInt] =
    Protocol("SUNIONCARD", keys.value.length *: keys.value *: EmptyTuple).asReadOnly[Num, NonNegInt]
  final def sunioncard(key1: Key, key2: Key, keys: Key*): SingleRO[NonNegInt] =
    sunioncard(TwoOrMoreKeys.unsafeFrom(key1 :: key2 :: keys.toList))
  final def sunioncard(keys: TwoOrMoreKeys, limit: PosInt): SingleRO[NonNegInt] =
    Protocol("SUNIONCARD", keys.value.length *: keys.value *: "LIMIT" *: limit *: EmptyTuple).asReadOnly[Num, NonNegInt]
  final def sunioncard(keys: TwoOrMoreKeys, approx: Approx): SingleRO[NonNegInt] =
    Protocol("SUNIONCARD", keys.value.length *: keys.value *: approx *: EmptyTuple).asReadOnly[Num, NonNegInt]
  final def sunioncard(keys: TwoOrMoreKeys, approx: Approx, limit: PosInt): SingleRO[NonNegInt] =
    Protocol("SUNIONCARD", keys.value.length *: keys.value *: approx *: "LIMIT" *: limit *: EmptyTuple).asReadOnly[Num, NonNegInt]
}

trait SetP extends SetBaseP with SetExtP with SetInterCardP with SetDiffCardP with SetUnionCardP {
  override val settypes: SetP.SetTypes & SetP.SetUnionCardTypes = new SetP.SetTypes with SetP.SetUnionCardTypes {}
}
