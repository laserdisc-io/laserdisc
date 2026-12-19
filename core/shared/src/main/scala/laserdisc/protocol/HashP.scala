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

object HashP {

  /** NX, XX, GT and LT, for HEXPIRE, HPEXPIRE, HEXPIREAT and HPEXPIREAT */
  sealed trait ExpireCondition
  trait ExpireConditionBuilders {
    val nx: ExpireCondition
    val xx: ExpireCondition
    val gt: ExpireCondition
    val lt: ExpireCondition
  }
  private[laserdisc] object ExpireCondition extends ExpireConditionBuilders {
    object nx extends ExpireCondition
    object xx extends ExpireCondition
    object gt extends ExpireCondition
    object lt extends ExpireCondition

    implicit val expireConditionShow: Show[ExpireCondition] = Show.instance {
      case `nx` => "NX"
      case `xx` => "XX"
      case `gt` => "GT"
      case `lt` => "LT"
    }
  }

  /** FNX and FXX, for HSETEX: set the fields only if none of them exist, or only if all of them do */
  sealed trait FieldsCondition
  trait FieldsConditionBuilders {
    val fnx: FieldsCondition
    val fxx: FieldsCondition
  }
  private[laserdisc] object FieldsCondition extends FieldsConditionBuilders {
    object fnx extends FieldsCondition
    object fxx extends FieldsCondition

    implicit val fieldsConditionShow: Show[FieldsCondition] = Show.instance {
      case `fnx` => "FNX"
      case `fxx` => "FXX"
    }
  }

  /** NX and XX, for HSETEX: set the fields only if the hash doesn't exist, or only if it does. Valkey 9.1 */
  sealed trait KeyCondition
  trait KeyConditionBuilders {
    val nx: KeyCondition
    val xx: KeyCondition
  }
  private[laserdisc] object KeyCondition extends KeyConditionBuilders {
    object nx extends KeyCondition
    object xx extends KeyCondition

    implicit val keyConditionShow: Show[KeyCondition] = Show.instance {
      case `nx` => "NX"
      case `xx` => "XX"
    }
  }

  /** What HEXPIRE, HPEXPIRE, HEXPIREAT and HPEXPIREAT did to each field */
  sealed trait FieldExpireResponse

  /** What HTTL and HPTTL reply for each field */
  sealed trait FieldTTLResponse

  /** What HEXPIRETIME and HPEXPIRETIME reply for each field */
  sealed trait FieldExpireTimeResponse

  /** What HPERSIST did to each field */
  sealed trait FieldPersistResponse

  case object NoField  extends FieldExpireResponse with FieldTTLResponse with FieldExpireTimeResponse with FieldPersistResponse
  case object NoExpire extends FieldTTLResponse with FieldExpireTimeResponse with FieldPersistResponse

  object FieldExpireResponse {

    /** Not set, because of the condition */
    case object NotSet extends FieldExpireResponse
    case object Set    extends FieldExpireResponse

    /** Deleted, because the time given has already passed */
    case object Deleted extends FieldExpireResponse

    implicit final val num2FieldExpireResponseRead: Read[Num, FieldExpireResponse] = Read.instance {
      case Num(-2)    => Right(NoField)
      case Num(0)     => Right(NotSet)
      case Num(1)     => Right(Set)
      case Num(2)     => Right(Deleted)
      case Num(other) => Left(RESPDecErr(s"Unexpected hash field expire reply. Was $other"))
    }
  }

  object FieldTTLResponse {
    final case class ExpireAfter(ttl: NonNegLong) extends FieldTTLResponse

    implicit final val num2FieldTTLResponseRead: Read[Num, FieldTTLResponse] = Read.instance {
      case Num(-2)          => Right(NoField)
      case Num(-1)          => Right(NoExpire)
      case Num(l) if l >= 0 => Right(ExpireAfter(NonNegLong.unsafeFrom(l)))
      case Num(other)       => Left(RESPDecErr(s"Unexpected hash field TTL. Was $other"))
    }
  }

  object FieldExpireTimeResponse {
    final case class ExpireAt(timestamp: NonNegLong) extends FieldExpireTimeResponse

    implicit final val num2FieldExpireTimeResponseRead: Read[Num, FieldExpireTimeResponse] = Read.instance {
      case Num(-2)          => Right(NoField)
      case Num(-1)          => Right(NoExpire)
      case Num(l) if l >= 0 => Right(ExpireAt(NonNegLong.unsafeFrom(l)))
      case Num(other)       => Left(RESPDecErr(s"Unexpected hash field expire time. Was $other"))
    }
  }

  object FieldPersistResponse {
    case object Persisted extends FieldPersistResponse

    implicit final val num2FieldPersistResponseRead: Read[Num, FieldPersistResponse] = Read.instance {
      case Num(-2)    => Right(NoField)
      case Num(-1)    => Right(NoExpire)
      case Num(1)     => Right(Persisted)
      case Num(other) => Left(RESPDecErr(s"Unexpected hash field persist reply. Was $other"))
    }
  }

  private[protocol] final def fields(fields: OneOrMoreKeys): List[String] =
    "FIELDS" :: Show[Int].show(fields.value.length) :: fields.value.map(_.value)

  private[protocol] final def fieldsAndValues[A](fieldValues: OneOrMore[(Key, A)]): String *: Int *: List[(Key, A)] *: EmptyTuple =
    "FIELDS" *: fieldValues.value.length *: fieldValues.value *: EmptyTuple

  // the builders each feature's commands take, and the types of their replies
  trait HashTypes       {}
  trait HashExpiryTypes {
    final type HashExpireCondition         = HashP.ExpireCondition
    final type HashFieldExpireResponse     = HashP.FieldExpireResponse
    final type HashFieldTTLResponse        = HashP.FieldTTLResponse
    final type HashFieldExpireTimeResponse = HashP.FieldExpireTimeResponse
    final val HashExpireCondition: HashP.ExpireConditionBuilders = HashP.ExpireCondition
    final val HashNoField                                        = HashP.NoField
    final val HashNoExpire                                       = HashP.NoExpire
    final val HashFieldNotSet                                    = HashP.FieldExpireResponse.NotSet
    final val HashFieldSet                                       = HashP.FieldExpireResponse.Set
    final val HashFieldDeleted                                   = HashP.FieldExpireResponse.Deleted
    final val HashFieldExpireAfter                               = HashP.FieldTTLResponse.ExpireAfter
    final val HashFieldExpireAt                                  = HashP.FieldExpireTimeResponse.ExpireAt
  }
  trait HashPersistTypes {
    final type HashFieldPersistResponse = HashP.FieldPersistResponse
    final val HashFieldPersisted = HashP.FieldPersistResponse.Persisted
  }
  trait HashFieldsConditionTypes {
    final type HashFieldsCondition = HashP.FieldsCondition
    final val HashFieldsCondition: HashP.FieldsConditionBuilders = HashP.FieldsCondition
  }
  trait HashKeyConditionTypes {
    final type HashKeyCondition = HashP.KeyCondition
    final val HashKeyCondition: HashP.KeyConditionBuilders = HashP.KeyCondition
  }

  // the same names for laserdisc's own code, which can't read the members a version overrides while it's being built
  private[protocol] object internal
      extends HashTypes
      with HashExpiryTypes
      with HashPersistTypes
      with HashFieldsConditionTypes
      with HashKeyConditionTypes
}

trait HashBaseP extends Features {
  override private[laserdisc] def supported: List[String] =
    super.supported ++ List(
      "HDEL",
      "HEXISTS",
      "HGET",
      "HGETALL",
      "HINCRBY",
      "HINCRBYFLOAT",
      "HKEYS",
      "HLEN",
      "HMGET",
      "HMSET",
      "HRANDFIELD: WITHVALUES",
      "HSCAN: COUNT MATCH",
      "HSET",
      "HSETNX",
      "HSTRLEN",
      "HVALS"
    )

  /** The builders of this family's commands, and the types of their replies */
  val hashtypes: HashP.HashTypes = new HashP.HashTypes {}

  final def hdel(key: Key, fields: OneOrMoreKeys): Single[NonNegInt] = Protocol("HDEL", key :: fields.value).as[Num, NonNegInt]

  final def hexists(key: Key, field: Key): SingleRO[Boolean] = Protocol("HEXISTS", key :: field :: Nil).asReadOnly[Num, Boolean]

  final def hget[A: Read[Bulk, _]](key: Key, field: Key): SingleRO[Option[A]] =
    Protocol("HGET", key :: field :: Nil).asReadOnly[OrNullBulk[Bulk], Option[A]].whenRESP3[OrNull[Bulk]]

  /** All the fields of a hash, as a `Map`, a `Seq` of pairs, or a case class, whose fields are read by name */
  final def hgetall[A: Read[Arr.OfPairs[Bulk, Bulk], _]: Read[Dict.Of[Bulk, Bulk], _]](key: Key): SingleRO[A] =
    Protocol("HGETALL", key).asReadOnly[Arr.OfPairs[Bulk, Bulk], A].whenRESP3[Dict.Of[Bulk, Bulk]]

  final def hincrby(key: Key, field: Key, increment: Long): Single[Long] =
    Protocol("HINCRBY", key *: field *: increment *: EmptyTuple).as[Num, Long]
  // Dragonfly replies with a double under RESP3
  def hincrby(key: Key, field: Key, increment: FiniteDouble): Single[Double] =
    Protocol("HINCRBYFLOAT", key *: field *: increment *: EmptyTuple).as[Bulk, Double]

  final def hkeys(key: Key): SingleRO[Seq[Key]] = Protocol("HKEYS", key).asReadOnly[Arr.Of[Bulk], Seq[Key]]

  final def hlen(key: Key): SingleRO[NonNegInt] = Protocol("HLEN", key).asReadOnly[Num, NonNegInt]

  /** The values of the fields, as a tuple of as many: a missing field is `None` where the tuple has an `Option`, and an error anywhere else
    */
  final def hmget[L <: Tuple: Read[Arr.Of[OrNullBulk[Bulk]], _]: Read[Arr.Of[OrNull[Bulk]], _]](
      key: Key,
      fields: OneOrMoreKeys
  ): SingleRO[L] =
    Protocol("HMGET", key :: fields.value).asReadOnly[Arr.Of[OrNullBulk[Bulk]], L].whenRESP3[Arr.Of[OrNull[Bulk]]]

  final def hmset[L <: NonEmptyTuple: RESPParamWrite: LUBConstraint[_, (Key, ?)]](key: Key, l: L): Single[OK] =
    Protocol("HMSET", key *: l).as[Str, OK]
  final def hmset[P <: Product: RESPParamWrite: <:!<[EmptyTuple, _]](key: Key, product: P): Single[OK] =
    Protocol("HMSET", key *: product *: EmptyTuple).as[Str, OK]

  final def hrandfield(key: Key): SingleRO[Option[Key]] =
    Protocol("HRANDFIELD", key).asReadOnly[OrNullBulk[Bulk], Option[Key]].whenRESP3[OrNull[Bulk]]
  final def hrandfields(key: Key, count: NonZeroInt): Single[Seq[Key]] =
    Protocol("HRANDFIELD", key *: count *: EmptyTuple).as[Arr.Of[Bulk], Seq[Key]]
  final def hrandfieldswithvalues[A: Read[Bulk, _]](key: Key, count: NonZeroInt): Single[Seq[(Key, A)]] =
    Protocol("HRANDFIELD", key *: count *: "WITHVALUES" *: EmptyTuple)
      .as[Arr.OfPairs[Bulk, Bulk], Seq[(Key, A)]]
      .whenRESP3[Arr.Of[Arr.AsTuple[Bulk *: Bulk *: EmptyTuple]]]

  /** HSCAN: the fields and their values, read as `A`: `hscan[String]` for text, `hscan[Bulk]` for the bytes as they are */
  final def hscan[A: Read[Bulk, _]](key: Key, cursor: Cursor): SingleRO[Scan[KV[A]]] =
    Protocol("HSCAN", key *: cursor *: EmptyTuple).asReadOnly[ScanOf[Arr.OfPairs[Bulk, Bulk]], Scan[KV[A]]]
  final def hscan[A: Read[Bulk, _]](key: Key, cursor: Cursor, pattern: GlobPattern): SingleRO[Scan[KV[A]]] =
    Protocol("HSCAN", key *: cursor *: "MATCH" *: pattern *: EmptyTuple).asReadOnly[ScanOf[Arr.OfPairs[Bulk, Bulk]], Scan[KV[A]]]
  final def hscan[A: Read[Bulk, _]](key: Key, cursor: Cursor, count: PosInt): SingleRO[Scan[KV[A]]] =
    Protocol("HSCAN", key *: cursor *: "COUNT" *: count *: EmptyTuple).asReadOnly[ScanOf[Arr.OfPairs[Bulk, Bulk]], Scan[KV[A]]]
  final def hscan[A: Read[Bulk, _]](key: Key, cursor: Cursor, pattern: GlobPattern, count: PosInt): SingleRO[Scan[KV[A]]] =
    Protocol("HSCAN", key *: cursor *: "MATCH" *: pattern *: "COUNT" *: count *: EmptyTuple)
      .asReadOnly[ScanOf[Arr.OfPairs[Bulk, Bulk]], Scan[KV[A]]]

  /** HSCAN from cursor 0 until the server is done, as a [[Loop]], with the values read as `A`. A field may come more than once */
  final def hscanAll[A: Read[Bulk, _]](key: Key): Loop[KV[A]]                       = Loop.cursor(hscan[A](key, _))(scanned)
  final def hscanAll[A: Read[Bulk, _]](key: Key, pattern: GlobPattern): Loop[KV[A]] = Loop.cursor(hscan[A](key, _, pattern))(scanned)
  final def hscanAll[A: Read[Bulk, _]](key: Key, count: PosInt): Loop[KV[A]]        = Loop.cursor(hscan[A](key, _, count))(scanned)
  final def hscanAll[A: Read[Bulk, _]](key: Key, pattern: GlobPattern, count: PosInt): Loop[KV[A]] =
    Loop.cursor(hscan[A](key, _, pattern, count))(scanned)

  final def hset[A: Show](key: Key, field: Key, value: A): Single[Boolean] =
    Protocol("HSET", key *: field *: value *: EmptyTuple).as[Num, Boolean]
  final def hset[A: Show](key: Key, fieldValues: OneOrMore[(Key, A)]): Single[NonNegInt] =
    Protocol("HSET", key *: fieldValues.value *: EmptyTuple).as[Num, NonNegInt]

  /** Sets the fields of a case class, each under its name, leaving out the `Option` fields that are `None` */
  final def hset[P <: Product: RESPParamWrite: <:!<[EmptyTuple, _]](key: Key, product: P): Single[NonNegInt] =
    Protocol("HSET", key *: product *: EmptyTuple).as[Num, NonNegInt]

  final def hsetnx[A: Show](key: Key, field: Key, value: A): Single[Boolean] =
    Protocol("HSETNX", key *: field *: value *: EmptyTuple).as[Num, Boolean]

  final def hstrlen(key: Key, field: Key): SingleRO[NonNegInt] = Protocol("HSTRLEN", key :: field :: Nil).asReadOnly[Num, NonNegInt]

  /** Every value of the hash, as many as it has, in no set order */
  final def hvals[A: Read[Bulk, _]](key: Key): SingleRO[Seq[A]] = Protocol("HVALS", key).asReadOnly[Arr.Of[Bulk], Seq[A]]
}

/** HSCAN with NOVALUES: Redis 7.4, Valkey 8.0 */
trait HashScanNoValuesP extends Features {
  override private[laserdisc] def supported: List[String] = super.supported ++ List("HSCAN: NOVALUES")

  final def hscannovalues(key: Key, cursor: Cursor): Single[Scan[Key]] =
    Protocol("HSCAN", key *: cursor *: "NOVALUES" *: EmptyTuple).as[ScanOf[Arr.Of[Bulk]], Scan[Key]]
  final def hscannovalues(key: Key, cursor: Cursor, pattern: GlobPattern): Single[Scan[Key]] =
    Protocol("HSCAN", key *: cursor *: "MATCH" *: pattern *: "NOVALUES" *: EmptyTuple).as[ScanOf[Arr.Of[Bulk]], Scan[Key]]
  final def hscannovalues(key: Key, cursor: Cursor, count: PosInt): Single[Scan[Key]] =
    Protocol("HSCAN", key *: cursor *: "COUNT" *: count *: "NOVALUES" *: EmptyTuple).as[ScanOf[Arr.Of[Bulk]], Scan[Key]]
  final def hscannovalues(key: Key, cursor: Cursor, pattern: GlobPattern, count: PosInt): Single[Scan[Key]] =
    Protocol("HSCAN", key *: cursor *: "MATCH" *: pattern *: "COUNT" *: count *: "NOVALUES" *: EmptyTuple)
      .as[ScanOf[Arr.Of[Bulk]], Scan[Key]]

  /** HSCAN with NOVALUES from cursor 0 until the server is done, as a [[Loop]]. A field may come more than once */
  final def hscannovaluesAll(key: Key): Loop[Key]                       = Loop.cursor(hscannovalues(key, _))(scanned)
  final def hscannovaluesAll(key: Key, pattern: GlobPattern): Loop[Key] = Loop.cursor(hscannovalues(key, _, pattern))(scanned)
  final def hscannovaluesAll(key: Key, count: PosInt): Loop[Key]        = Loop.cursor(hscannovalues(key, _, count))(scanned)
  final def hscannovaluesAll(key: Key, pattern: GlobPattern, count: PosInt): Loop[Key] =
    Loop.cursor(hscannovalues(key, _, pattern, count))(scanned)
}

/** Expiry of single fields: Redis 7.4, Valkey 9.0 */
trait HashFieldExpiryCoreP extends Features {
  import HashP.{ExpireCondition, FieldExpireResponse, FieldExpireTimeResponse, FieldTTLResponse}

  override private[laserdisc] def supported: List[String] =
    super.supported ++ List("HEXPIRE: FIELDS GT LT NX XX", "HPEXPIRETIME: FIELDS", "HTTL: FIELDS")

  private final val expireResponses     = RESPRead[Arr.Of[Num], Seq[FieldExpireResponse]]
  private final val ttlResponses        = RESPRead[Arr.Of[Num], Seq[FieldTTLResponse]]
  private final val expireTimeResponses = RESPRead[Arr.Of[Num], Seq[FieldExpireTimeResponse]]

  final def hexpire(key: Key, seconds: NonNegLong, fields: OneOrMoreKeys): Single[Seq[FieldExpireResponse]] =
    Protocol("HEXPIRE", key *: seconds *: HashP.fields(fields) *: EmptyTuple).as(using expireResponses)
  final def hexpire(key: Key, seconds: NonNegLong, field: Key, fields: Key*): Single[Seq[FieldExpireResponse]] =
    hexpire(key, seconds, OneOrMoreKeys.unsafeFrom(field :: fields.toList))
  final def hexpire(
      key: Key,
      seconds: NonNegLong,
      condition: ExpireCondition,
      fields: OneOrMoreKeys
  ): Single[Seq[FieldExpireResponse]] =
    Protocol("HEXPIRE", key *: seconds *: condition *: HashP.fields(fields) *: EmptyTuple).as(using expireResponses)
  final def hexpire(
      key: Key,
      seconds: NonNegLong,
      condition: ExpireCondition,
      field: Key,
      fields: Key*
  ): Single[Seq[FieldExpireResponse]] =
    hexpire(key, seconds, condition, OneOrMoreKeys.unsafeFrom(field :: fields.toList))

  final def hpexpiretime(key: Key, fields: OneOrMoreKeys): SingleRO[Seq[FieldExpireTimeResponse]] =
    Protocol("HPEXPIRETIME", key *: HashP.fields(fields) *: EmptyTuple).asReadOnly(using expireTimeResponses)
  final def hpexpiretime(key: Key, field: Key, fields: Key*): SingleRO[Seq[FieldExpireTimeResponse]] =
    hpexpiretime(key, OneOrMoreKeys.unsafeFrom(field :: fields.toList))

  final def httl(key: Key, fields: OneOrMoreKeys): SingleRO[Seq[FieldTTLResponse]] =
    Protocol("HTTL", key *: HashP.fields(fields) *: EmptyTuple).asReadOnly(using ttlResponses)
  final def httl(key: Key, field: Key, fields: Key*): SingleRO[Seq[FieldTTLResponse]] =
    httl(key, OneOrMoreKeys.unsafeFrom(field :: fields.toList))
}

trait HashFieldExpiryP extends HashFieldExpiryCoreP {
  import HashP.{ExpireCondition, FieldExpireResponse, FieldExpireTimeResponse, FieldPersistResponse, FieldTTLResponse}

  override private[laserdisc] def supported: List[String] =
    super.supported ++ List(
      "HEXPIREAT: FIELDS GT LT NX XX",
      "HEXPIRETIME: FIELDS",
      "HPERSIST: FIELDS",
      "HPEXPIRE: FIELDS GT LT NX XX",
      "HPEXPIREAT: FIELDS GT LT NX XX",
      "HPTTL: FIELDS"
    )

  private final val expireResponses     = RESPRead[Arr.Of[Num], Seq[FieldExpireResponse]]
  private final val ttlResponses        = RESPRead[Arr.Of[Num], Seq[FieldTTLResponse]]
  private final val expireTimeResponses = RESPRead[Arr.Of[Num], Seq[FieldExpireTimeResponse]]
  private final val persistResponses    = RESPRead[Arr.Of[Num], Seq[FieldPersistResponse]]

  final def hexpireat(key: Key, seconds: NonNegLong, fields: OneOrMoreKeys): Single[Seq[FieldExpireResponse]] =
    Protocol("HEXPIREAT", key *: seconds *: HashP.fields(fields) *: EmptyTuple).as(using expireResponses)
  final def hexpireat(key: Key, seconds: NonNegLong, field: Key, fields: Key*): Single[Seq[FieldExpireResponse]] =
    hexpireat(key, seconds, OneOrMoreKeys.unsafeFrom(field :: fields.toList))
  final def hexpireat(
      key: Key,
      seconds: NonNegLong,
      condition: ExpireCondition,
      fields: OneOrMoreKeys
  ): Single[Seq[FieldExpireResponse]] =
    Protocol("HEXPIREAT", key *: seconds *: condition *: HashP.fields(fields) *: EmptyTuple).as(using expireResponses)
  final def hexpireat(
      key: Key,
      seconds: NonNegLong,
      condition: ExpireCondition,
      field: Key,
      fields: Key*
  ): Single[Seq[FieldExpireResponse]] =
    hexpireat(key, seconds, condition, OneOrMoreKeys.unsafeFrom(field :: fields.toList))

  final def hpexpire(key: Key, milliseconds: NonNegLong, fields: OneOrMoreKeys): Single[Seq[FieldExpireResponse]] =
    Protocol("HPEXPIRE", key *: milliseconds *: HashP.fields(fields) *: EmptyTuple).as(using expireResponses)
  final def hpexpire(key: Key, milliseconds: NonNegLong, field: Key, fields: Key*): Single[Seq[FieldExpireResponse]] =
    hpexpire(key, milliseconds, OneOrMoreKeys.unsafeFrom(field :: fields.toList))
  final def hpexpire(
      key: Key,
      milliseconds: NonNegLong,
      condition: ExpireCondition,
      fields: OneOrMoreKeys
  ): Single[Seq[FieldExpireResponse]] =
    Protocol("HPEXPIRE", key *: milliseconds *: condition *: HashP.fields(fields) *: EmptyTuple).as(using expireResponses)
  final def hpexpire(
      key: Key,
      milliseconds: NonNegLong,
      condition: ExpireCondition,
      field: Key,
      fields: Key*
  ): Single[Seq[FieldExpireResponse]] =
    hpexpire(key, milliseconds, condition, OneOrMoreKeys.unsafeFrom(field :: fields.toList))

  final def hpexpireat(key: Key, milliseconds: NonNegLong, fields: OneOrMoreKeys): Single[Seq[FieldExpireResponse]] =
    Protocol("HPEXPIREAT", key *: milliseconds *: HashP.fields(fields) *: EmptyTuple).as(using expireResponses)
  final def hpexpireat(key: Key, milliseconds: NonNegLong, field: Key, fields: Key*): Single[Seq[FieldExpireResponse]] =
    hpexpireat(key, milliseconds, OneOrMoreKeys.unsafeFrom(field :: fields.toList))
  final def hpexpireat(
      key: Key,
      milliseconds: NonNegLong,
      condition: ExpireCondition,
      fields: OneOrMoreKeys
  ): Single[Seq[FieldExpireResponse]] =
    Protocol("HPEXPIREAT", key *: milliseconds *: condition *: HashP.fields(fields) *: EmptyTuple).as(using expireResponses)
  final def hpexpireat(
      key: Key,
      milliseconds: NonNegLong,
      condition: ExpireCondition,
      field: Key,
      fields: Key*
  ): Single[Seq[FieldExpireResponse]] =
    hpexpireat(key, milliseconds, condition, OneOrMoreKeys.unsafeFrom(field :: fields.toList))

  final def hexpiretime(key: Key, fields: OneOrMoreKeys): SingleRO[Seq[FieldExpireTimeResponse]] =
    Protocol("HEXPIRETIME", key *: HashP.fields(fields) *: EmptyTuple).asReadOnly(using expireTimeResponses)
  final def hexpiretime(key: Key, field: Key, fields: Key*): SingleRO[Seq[FieldExpireTimeResponse]] =
    hexpiretime(key, OneOrMoreKeys.unsafeFrom(field :: fields.toList))

  final def hpersist(key: Key, fields: OneOrMoreKeys): Single[Seq[FieldPersistResponse]] =
    Protocol("HPERSIST", key *: HashP.fields(fields) *: EmptyTuple).as(using persistResponses)
  final def hpersist(key: Key, field: Key, fields: Key*): Single[Seq[FieldPersistResponse]] =
    hpersist(key, OneOrMoreKeys.unsafeFrom(field :: fields.toList))

  final def hpttl(key: Key, fields: OneOrMoreKeys): SingleRO[Seq[FieldTTLResponse]] =
    Protocol("HPTTL", key *: HashP.fields(fields) *: EmptyTuple).asReadOnly(using ttlResponses)
  final def hpttl(key: Key, field: Key, fields: Key*): SingleRO[Seq[FieldTTLResponse]] =
    hpttl(key, OneOrMoreKeys.unsafeFrom(field :: fields.toList))

}

/** HGETEX and HSETEX: Redis 8.0, Valkey 9.0 */
trait HashGetSetExpiryP extends Features {
  import HashP.FieldsCondition
  import StringP.{GetExpiry, SetExpiry}

  override private[laserdisc] def supported: List[String] =
    super.supported ++ List("HGETEX: EX EXAT FIELDS PERSIST PX PXAT", "HSETEX: EX EXAT FIELDS FNX FXX KEEPTTL PX PXAT")

  final def hgetex[A: Read[Bulk, _]](key: Key, fields: OneOrMoreKeys): Single[Seq[Option[A]]] =
    Protocol("HGETEX", key *: HashP.fields(fields) *: EmptyTuple)
      .as[Arr.Of[OrNullBulk[Bulk]], Seq[Option[A]]]
      .whenRESP3[Arr.Of[OrNull[Bulk]]]
  final def hgetex[A: Read[Bulk, _]](key: Key, field: Key, fields: Key*): Single[Seq[Option[A]]] =
    hgetex[A](key, OneOrMoreKeys.unsafeFrom(field :: fields.toList))
  final def hgetex[A: Read[Bulk, _]](key: Key, expiry: GetExpiry, fields: OneOrMoreKeys): Single[Seq[Option[A]]] =
    Protocol("HGETEX", key *: expiry.params *: HashP.fields(fields) *: EmptyTuple)
      .as[Arr.Of[OrNullBulk[Bulk]], Seq[Option[A]]]
      .whenRESP3[Arr.Of[OrNull[Bulk]]]
  final def hgetex[A: Read[Bulk, _]](key: Key, expiry: GetExpiry, field: Key, fields: Key*): Single[Seq[Option[A]]] =
    hgetex[A](key, expiry, OneOrMoreKeys.unsafeFrom(field :: fields.toList))

  final def hsetex[A: Show](key: Key, fieldValues: OneOrMore[(Key, A)]): Single[Boolean] =
    Protocol("HSETEX", key *: HashP.fieldsAndValues(fieldValues) *: EmptyTuple).as[Num, Boolean]
  final def hsetex[A: Show](key: Key, fieldValue: (Key, A), fieldValues: (Key, A)*): Single[Boolean] =
    hsetex(key, OneOrMore.unsafeFrom(fieldValue :: fieldValues.toList))
  final def hsetex[A: Show](key: Key, condition: FieldsCondition, fieldValues: OneOrMore[(Key, A)]): Single[Boolean] =
    Protocol("HSETEX", key *: condition *: HashP.fieldsAndValues(fieldValues) *: EmptyTuple).as[Num, Boolean]
  final def hsetex[A: Show](key: Key, condition: FieldsCondition, fieldValue: (Key, A), fieldValues: (Key, A)*): Single[Boolean] =
    hsetex(key, condition, OneOrMore.unsafeFrom(fieldValue :: fieldValues.toList))
  final def hsetex[A: Show](key: Key, expiry: SetExpiry, fieldValues: OneOrMore[(Key, A)]): Single[Boolean] =
    Protocol("HSETEX", key *: expiry.params *: HashP.fieldsAndValues(fieldValues) *: EmptyTuple).as[Num, Boolean]
  final def hsetex[A: Show](key: Key, expiry: SetExpiry, fieldValue: (Key, A), fieldValues: (Key, A)*): Single[Boolean] =
    hsetex(key, expiry, OneOrMore.unsafeFrom(fieldValue :: fieldValues.toList))
  final def hsetex[A: Show](
      key: Key,
      condition: FieldsCondition,
      expiry: SetExpiry,
      fieldValues: OneOrMore[(Key, A)]
  ): Single[Boolean] =
    Protocol("HSETEX", key *: condition *: expiry.params *: HashP.fieldsAndValues(fieldValues) *: EmptyTuple).as[Num, Boolean]
  final def hsetex[A: Show](
      key: Key,
      condition: FieldsCondition,
      expiry: SetExpiry,
      fieldValue: (Key, A),
      fieldValues: (Key, A)*
  ): Single[Boolean] =
    hsetex(key, condition, expiry, OneOrMore.unsafeFrom(fieldValue :: fieldValues.toList))
}

/** HSETEX with NX and XX on the hash itself: Valkey 9.1 */
trait HashSetExKeyConditionP extends Features {
  import HashP.{FieldsCondition, KeyCondition}
  import StringP.SetExpiry

  override private[laserdisc] def supported: List[String] = super.supported ++ List("HSETEX: NX XX")

  final def hsetex[A: Show](key: Key, keyCondition: KeyCondition, fieldValues: OneOrMore[(Key, A)]): Single[Boolean] =
    Protocol("HSETEX", key *: keyCondition *: HashP.fieldsAndValues(fieldValues) *: EmptyTuple).as[Num, Boolean]
  final def hsetex[A: Show](key: Key, keyCondition: KeyCondition, fieldValue: (Key, A), fieldValues: (Key, A)*): Single[Boolean] =
    hsetex(key, keyCondition, OneOrMore.unsafeFrom(fieldValue :: fieldValues.toList))
  final def hsetex[A: Show](
      key: Key,
      keyCondition: KeyCondition,
      condition: FieldsCondition,
      fieldValues: OneOrMore[(Key, A)]
  ): Single[Boolean] =
    Protocol("HSETEX", key *: keyCondition *: condition *: HashP.fieldsAndValues(fieldValues) *: EmptyTuple).as[Num, Boolean]
  final def hsetex[A: Show](
      key: Key,
      keyCondition: KeyCondition,
      condition: FieldsCondition,
      fieldValue: (Key, A),
      fieldValues: (Key, A)*
  ): Single[Boolean] =
    hsetex(key, keyCondition, condition, OneOrMore.unsafeFrom(fieldValue :: fieldValues.toList))
  final def hsetex[A: Show](
      key: Key,
      keyCondition: KeyCondition,
      expiry: SetExpiry,
      fieldValues: OneOrMore[(Key, A)]
  ): Single[Boolean] =
    Protocol("HSETEX", key *: keyCondition *: expiry.params *: HashP.fieldsAndValues(fieldValues) *: EmptyTuple).as[Num, Boolean]
  final def hsetex[A: Show](
      key: Key,
      keyCondition: KeyCondition,
      expiry: SetExpiry,
      fieldValue: (Key, A),
      fieldValues: (Key, A)*
  ): Single[Boolean] =
    hsetex(key, keyCondition, expiry, OneOrMore.unsafeFrom(fieldValue :: fieldValues.toList))
  final def hsetex[A: Show](
      key: Key,
      keyCondition: KeyCondition,
      condition: FieldsCondition,
      expiry: SetExpiry,
      fieldValues: OneOrMore[(Key, A)]
  ): Single[Boolean] =
    Protocol("HSETEX", key *: keyCondition *: condition *: expiry.params *: HashP.fieldsAndValues(fieldValues) *: EmptyTuple)
      .as[Num, Boolean]
  final def hsetex[A: Show](
      key: Key,
      keyCondition: KeyCondition,
      condition: FieldsCondition,
      expiry: SetExpiry,
      fieldValue: (Key, A),
      fieldValues: (Key, A)*
  ): Single[Boolean] =
    hsetex(key, keyCondition, condition, expiry, OneOrMore.unsafeFrom(fieldValue :: fieldValues.toList))
}

/** HINCRBYFLOAT as Dragonfly replies under RESP3, with a double, where the others reply with text */
trait HashIncrByFloatDragonflyP extends HashBaseP {
  override def hincrby(key: Key, field: Key, increment: FiniteDouble): Single[Double] =
    Protocol("HINCRBYFLOAT", key *: field *: increment *: EmptyTuple).as[Bulk, Double].whenRESP3[Dbl]
}

/** HGETDEL: Redis 8.0, Valkey 9.1 */
trait HashGetDelP extends Features {
  override private[laserdisc] def supported: List[String] = super.supported ++ List("HGETDEL: FIELDS")

  final def hgetdel[A: Read[Bulk, _]](key: Key, fields: OneOrMoreKeys): Single[Seq[Option[A]]] =
    Protocol("HGETDEL", key *: HashP.fields(fields) *: EmptyTuple)
      .as[Arr.Of[OrNullBulk[Bulk]], Seq[Option[A]]]
      .whenRESP3[Arr.Of[OrNull[Bulk]]]
  final def hgetdel[A: Read[Bulk, _]](key: Key, field: Key, fields: Key*): Single[Seq[Option[A]]] =
    hgetdel[A](key, OneOrMoreKeys.unsafeFrom(field :: fields.toList))
}

/** HIMPORT: Redis 8.10
  *
  * A fieldset belongs to the connection, and a client shares one connection, so two parts of an app using the same name replace each
  * other's fieldset: use names that are unique to each. It's gone when the client reconnects
  */
trait HashImportP extends Features {
  override private[laserdisc] def supported: List[String] =
    super.supported ++ List("HIMPORT DISCARD", "HIMPORT DISCARDALL", "HIMPORT PREPARE", "HIMPORT SET")

  /** Remembers the fields under a name for `himportset`, replacing any fieldset of that name */
  final def himportprepare(name: Key, fields: OneOrMoreKeys): Single[OK] =
    Protocol("HIMPORT", "PREPARE" :: name.value :: fields.value.map(_.value)).as[Str, OK]
  final def himportprepare(name: Key, field: Key, fields: Key*): Single[OK] =
    himportprepare(name, OneOrMoreKeys.unsafeFrom(field :: fields.toList))

  /** Sets the hash from one value per field of the fieldset, in the order the fields were given to `himportprepare` */
  final def himportset[A: Show](key: Key, name: Key, values: OneOrMore[A]): Single[OK] =
    Protocol("HIMPORT", "SET" *: key *: name *: values.value *: EmptyTuple).as[Str, OK]
  final def himportset[A: Show](key: Key, name: Key, value: A, values: A*): Single[OK] =
    himportset(key, name, OneOrMore.unsafeFrom(value :: values.toList))

  /** Forgets the fieldset, and replies whether there was one */
  final def himportdiscard(name: Key): Single[Boolean] = Protocol("HIMPORT", "DISCARD" :: name.value :: Nil).as[Num, Boolean]

  /** Forgets every fieldset of this connection, and replies how many there were */
  final val himportdiscardall: Single[NonNegInt] = Protocol("HIMPORT", "DISCARDALL").as[Num, NonNegInt]
}

trait HashP
    extends HashBaseP
    with HashImportP
    with HashExtP
    with HashScanNoValuesP
    with HashFieldExpiryP
    with HashGetSetExpiryP
    with HashSetExKeyConditionP
    with HashGetDelP {
  override val hashtypes: HashP.HashTypes & HashP.HashExpiryTypes & HashP.HashPersistTypes & HashP.HashFieldsConditionTypes & HashP.HashKeyConditionTypes =
    new HashP.HashTypes
      with HashP.HashExpiryTypes
      with HashP.HashPersistTypes
      with HashP.HashFieldsConditionTypes
      with HashP.HashKeyConditionTypes {}
}
