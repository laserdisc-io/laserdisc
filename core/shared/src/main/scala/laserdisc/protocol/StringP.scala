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

object StringP {
  sealed trait Bit
  object Bit {
    object set   extends Bit
    object unset extends Bit

    implicit val bitShow: Show[Bit] = Show.instance {
      case `set`   => "1"
      case `unset` => "0"
    }
    implicit val num2BitRead: Read[Num, Bit] = Read[Num, Boolean].map(flag => if (flag) set else unset)
  }

  sealed trait Bitwise
  object Bitwise {
    case object and extends Bitwise
    case object or  extends Bitwise
    case object xor extends Bitwise

    implicit val bitwiseShow: Show[Bitwise] = Show.instance {
      case `and` => "AND"
      case `or`  => "OR"
      case `xor` => "XOR"
    }
  }

  /** DIFF, DIFF1, ANDOR and ONE, for BITOP: Redis 8.2 */
  final class ExtendedBitwise private[StringP] (private[StringP] val name: String)
  object ExtendedBitwise {
    implicit val extendedBitwiseShow: Show[ExtendedBitwise] = Show.instance(_.name)
  }

  /** AND, OR and XOR, for BITOP */
  trait BitwiseBuilders {
    final val and: Bitwise = Bitwise.and
    final val or: Bitwise  = Bitwise.or
    final val xor: Bitwise = Bitwise.xor
  }

  /** AND, OR and XOR, and DIFF, DIFF1, ANDOR and ONE, for BITOP: Redis 8.2 */
  trait ExtendedBitwiseBuilders extends BitwiseBuilders {
    def diff: ExtendedBitwise
    def diff1: ExtendedBitwise
    def andor: ExtendedBitwise
    def one: ExtendedBitwise
  }
  private[laserdisc] object BitwiseOf extends ExtendedBitwiseBuilders {
    final val diff: ExtendedBitwise  = new ExtendedBitwise("DIFF")
    final val diff1: ExtendedBitwise = new ExtendedBitwise("DIFF1")
    final val andor: ExtendedBitwise = new ExtendedBitwise("ANDOR")
    final val one: ExtendedBitwise   = new ExtendedBitwise("ONE")
  }

  /** BYTE and BIT, for BITCOUNT and BITPOS: whether start and end count bytes or bits */
  sealed trait BitUnit
  trait BitUnitBuilders {
    val byte: BitUnit
    val bit: BitUnit
  }
  private[laserdisc] object BitUnit extends BitUnitBuilders {
    object byte extends BitUnit
    object bit  extends BitUnit

    implicit val bitUnitShow: Show[BitUnit] = Show.instance {
      case `byte` => "BYTE"
      case `bit`  => "BIT"
    }
  }

  /** The steps of a BITFIELD, in order: GET, SET and INCRBY read and write numbers of the given type at the given offset, and OVERFLOW sets
    * what the SET and INCRBY after it do when the number doesn't fit
    */
  final class BitField private (val params: List[String]) {
    import BitField.*

    def get(encoding: Encoding, offset: Offset): BitField              = new BitField(params ++ List("GET", encoding.param, offset.param))
    def set(encoding: Encoding, offset: Offset, value: Long): BitField =
      new BitField(params ++ List("SET", encoding.param, offset.param, Show[Long].show(value)))
    def incrBy(encoding: Encoding, offset: Offset, increment: Long): BitField =
      new BitField(params ++ List("INCRBY", encoding.param, offset.param, Show[Long].show(increment)))
    def overflow(overflow: Overflow): BitField = new BitField(params ++ List("OVERFLOW", overflow.param))
  }
  object BitField {

    /** A signed (`i`) or unsigned (`u`) number of the given width in bits */
    final class Encoding private[BitField] (private[protocol] val param: String)

    /** Where a number starts: at a bit, or at the n-th number of the same width */
    final class Offset private[BitField] (private[protocol] val param: String)

    /** WRAP, SAT and FAIL: wrap around, stay at the smallest or largest number, or do nothing and reply nil */
    final class Overflow private[BitField] (private[protocol] val param: String)

    def i(bits: SignedBitWidth): Encoding   = new Encoding(s"i${bits.value}")
    def u(bits: UnsignedBitWidth): Encoding = new Encoding(s"u${bits.value}")

    def bit(offset: NonNegLong): Offset  = new Offset(Show[NonNegLong].show(offset))
    def field(index: NonNegLong): Offset = new Offset(s"#${index.value}")

    final val wrap: Overflow = new Overflow("WRAP")
    final val sat: Overflow  = new Overflow("SAT")
    final val fail: Overflow = new Overflow("FAIL")

    private final val none = new BitField(Nil)

    def get(encoding: Encoding, offset: Offset): BitField                     = none.get(encoding, offset)
    def set(encoding: Encoding, offset: Offset, value: Long): BitField        = none.set(encoding, offset, value)
    def incrBy(encoding: Encoding, offset: Offset, increment: Long): BitField = none.incrBy(encoding, offset, increment)
    def overflow(overflow: Overflow): BitField                                = none.overflow(overflow)
  }

  /** The options of INCREX, for whole numbers (`int`) or decimal numbers (`float`): bounds the result must stay within, whether to stop at
    * a bound instead of refusing the increment (SATURATE), and an expiry, which can be set only when the key has none yet (ENX)
    */
  final class IncrExOptions[A] private (val params: List[String]) {
    def lowerBound(a: A)(implicit A: Show[A]): IncrExOptions[A] = new IncrExOptions(params ++ List("LBOUND", A.show(a)))
    def upperBound(a: A)(implicit A: Show[A]): IncrExOptions[A] = new IncrExOptions(params ++ List("UBOUND", A.show(a)))
    def saturate: IncrExOptions[A]                              = new IncrExOptions(params :+ "SATURATE")
    def expiry(expiry: GetExpiry): IncrExOptions[A]             = new IncrExOptions(params ++ expiry.params)

    /** Sets the expiry only if the key has none yet */
    def expiryIfNone(expiry: Expiry): IncrExOptions[A] = new IncrExOptions(params ++ expiry.params :+ "ENX")
  }
  trait IncrExOptionsBuilders {
    val int: IncrExOptions[Long]
    val float: IncrExOptions[ValidDouble]
  }
  private[laserdisc] object IncrExOptions extends IncrExOptionsBuilders {
    final val int: IncrExOptions[Long]          = new IncrExOptions[Long](Nil)
    final val float: IncrExOptions[ValidDouble] = new IncrExOptions[ValidDouble](Nil)
  }

  /** The reply of INCREX: the value now, and the increment that was applied, which is 0 when a bound refused it */
  final case class Incremented[A](value: A, increment: A)

  private[protocol] final val incrementedLong: Read[Arr.AsTuple[Num *: Num *: EmptyTuple], Incremented[Long]] =
    Read[Arr.AsTuple[Num *: Num *: EmptyTuple], Long *: Long *: EmptyTuple].map { case value *: increment *: _ =>
      Incremented(value, increment)
    }
  private[protocol] final val incrementedDouble: Read[Arr.AsTuple[Bulk *: Bulk *: EmptyTuple], Incremented[Double]] =
    Read[Arr.AsTuple[Bulk *: Bulk *: EmptyTuple], Double *: Double *: EmptyTuple].map { case value *: increment *: _ =>
      Incremented(value, increment)
    }
  // as RESP3 sends them, as doubles
  private[protocol] final val incrementedDoubleRESP3: Read[Arr.AsTuple[Dbl *: Dbl *: EmptyTuple], Incremented[Double]] =
    Read[Arr.AsTuple[Dbl *: Dbl *: EmptyTuple], Double *: Double *: EmptyTuple].map { case value *: increment *: _ =>
      Incremented(value, increment)
    }

  /** What STRALGO LCS compares: the values at two keys, or two values given directly */
  sealed trait StrAlgoInput  { private[protocol] def params: Seq[Bulk] }
  trait StrAlgoInputBuilders {
    def keys(key1: Key, key2: Key): StrAlgoInput
    def strings[A: Show](value1: A, value2: A): StrAlgoInput
  }
  private[laserdisc] object StrAlgoInput extends StrAlgoInputBuilders {
    private final class Of(override private[protocol] final val params: Seq[Bulk]) extends StrAlgoInput

    def keys(key1: Key, key2: Key): StrAlgoInput             = new Of(RESPParamWrite.params("KEYS" *: key1 *: key2 *: EmptyTuple))
    def strings[A: Show](value1: A, value2: A): StrAlgoInput =
      new Of(RESPParamWrite.params("STRINGS" *: value1 *: value2 *: EmptyTuple))
  }

  /** Where a match is, in each of the two strings LCS compares */
  final case class LcsRange(start: NonNegInt, end: NonNegInt)
  final case class LcsMatch(first: LcsRange, second: LcsRange, length: NonNegInt)
  final case class LcsMatches(matches: Seq[LcsMatch], length: NonNegInt)

  private[protocol] final val bitFieldResults: Read[Arr.Of[OrNullBulk[Num]], Seq[Option[Long]]] =
    Read[Arr.Of[OrNullBulk[Num]], Seq[Option[Long]]]
  private[protocol] final val bitFieldResultsRESP3: Read[Arr.Of[OrNull[Num]], Seq[Option[Long]]] =
    Read[Arr.Of[OrNull[Num]], Seq[Option[Long]]]

  private implicit final val lcsRange: Read[Arr.AsTuple[Num *: Num *: EmptyTuple], LcsRange] =
    Read[Arr.AsTuple[Num *: Num *: EmptyTuple], NonNegInt *: NonNegInt *: EmptyTuple].map { case start *: end *: _ => LcsRange(start, end) }
  private implicit final val lcsMatch: Read[Arr.AsTuple[Arr.AsTuple[Num *: Num *: EmptyTuple] *: Arr.AsTuple[Num *: Num *: EmptyTuple] *: Num *: EmptyTuple], LcsMatch] =
    Read[Arr.AsTuple[
      Arr.AsTuple[Num *: Num *: EmptyTuple] *: Arr.AsTuple[Num *: Num *: EmptyTuple] *: Num *: EmptyTuple
    ], LcsRange *: LcsRange *: NonNegInt *: EmptyTuple]
      .map { case first *: second *: length *: _ => LcsMatch(first, second, length) }

  private[protocol] final val lcsMatches: RecordRead[LcsMatches] = Read.record("LCS matches") { f =>
    for {
      matches <- f[Arr.Of[
        Arr.AsTuple[Arr.AsTuple[Num *: Num *: EmptyTuple] *: Arr.AsTuple[Num *: Num *: EmptyTuple] *: Num *: EmptyTuple]
      ], Seq[
        LcsMatch
      ]]("matches")
      length <- f.num[NonNegInt]("len")
    } yield LcsMatches(matches, length)
  }

  /** EX, PX, EXAT, PXAT and KEEPTTL, for SET */
  sealed trait SetExpiry { def params: List[String] }

  /** EX, PX, EXAT, PXAT and PERSIST, for GETEX */
  sealed trait GetExpiry { def params: List[String] }

  sealed trait Expiry extends SetExpiry with GetExpiry
  object Expiry {
    private final class At(override final val params: List[String]) extends Expiry

    def seconds(v: PosLong): Expiry   = new At(List("EX", Show[PosLong].show(v)))
    def millis(v: PosLong): Expiry    = new At(List("PX", Show[PosLong].show(v)))
    def atSeconds(v: PosLong): Expiry = new At(List("EXAT", Show[PosLong].show(v)))
    def atMillis(v: PosLong): Expiry  = new At(List("PXAT", Show[PosLong].show(v)))

    final val keepTtl: SetExpiry = new SetExpiry { override final val params: List[String] = List("KEEPTTL") }
    final val persist: GetExpiry = new GetExpiry { override final val params: List[String] = List("PERSIST") }
  }

  sealed trait Flag
  object Flag {
    object nx extends Flag
    object xx extends Flag

    implicit val flagShow: Show[Flag] = Show.instance {
      case `nx` => "NX"
      case `xx` => "XX"
    }
  }

  /** IFEQ, which Valkey and Redis added separately from IFNE, IFDEQ and IFDNE */
  final class IfEq private (private[protocol] val params: Seq[Bulk])
  private[laserdisc] object IfEq {
    def apply[A: Show](a: A): IfEq = new IfEq(RESPParamWrite.params("IFEQ" *: a *: EmptyTuple))
  }

  sealed trait Compare  { private[protocol] def params: Seq[Bulk] }
  trait CompareBuilders {
    def ifNe[A: Show](a: A): Compare
    def ifDeq(digest: String): Compare
    def ifDne(digest: String): Compare
  }
  private[laserdisc] object Compare extends CompareBuilders {
    private final class Of(override private[protocol] final val params: Seq[Bulk]) extends Compare

    def ifNe[A: Show](a: A): Compare   = new Of(RESPParamWrite.params("IFNE" *: a *: EmptyTuple))
    def ifDeq(digest: String): Compare = new Of(RESPParamWrite.params("IFDEQ" *: digest *: EmptyTuple))
    def ifDne(digest: String): Compare = new Of(RESPParamWrite.params("IFDNE" *: digest *: EmptyTuple))
  }

  // the builders each feature's commands take, and the types of their replies
  trait StringTypes {
    final val bit                        = Bit
    final val bitfield                   = BitField
    val bitwise: StringP.BitwiseBuilders = StringP.BitwiseOf
    final val expiry                     = Expiry
    final val flag                       = Flag
  }
  trait StringBitopTypes extends StringTypes {
    override val bitwise: StringP.ExtendedBitwiseBuilders = StringP.BitwiseOf
  }
  trait StringBitUnitTypes {
    final val bitUnit: StringP.BitUnitBuilders = StringP.BitUnit
  }
  trait StringAlgoTypes {
    final val strAlgoInput: StringP.StrAlgoInputBuilders = StringP.StrAlgoInput
  }
  trait StringCompareTypes {
    final val compare: StringP.CompareBuilders = StringP.Compare
  }
  trait StringIfEqTypes {
    final def ifEq[A: Show](a: A): IfEq = IfEq(a)
  }
  trait StringIncrExTypes {
    final val increx: StringP.IncrExOptionsBuilders = StringP.IncrExOptions
  }

  // the same names for laserdisc's own code, which can't read the members a version overrides while it's being built
  private[protocol] object internal
      extends StringTypes
      with StringBitopTypes
      with StringBitUnitTypes
      with StringAlgoTypes
      with StringCompareTypes
      with StringIfEqTypes
      with StringIncrExTypes
}

trait StringBaseP extends Features {
  import StringP.{Bit, BitField, Bitwise, Flag, GetExpiry, SetExpiry}

  override private[laserdisc] def supported: List[String] =
    super.supported ++ List(
      "APPEND",
      "BITCOUNT",
      "BITFIELD: FAIL GET INCRBY OVERFLOW SAT SET WRAP",
      "BITFIELD_RO: GET",
      "BITOP: AND NOT OR XOR",
      "BITPOS",
      "DECR",
      "DECRBY",
      "GET",
      "GETBIT",
      "GETDEL",
      "GETEX: EX EXAT PERSIST PX PXAT",
      "GETRANGE",
      "GETSET",
      "INCR",
      "INCRBY",
      "INCRBYFLOAT",
      "MGET",
      "MSET",
      "MSETNX",
      "PSETEX",
      "SET: EX EXAT GET KEEPTTL NX PX PXAT XX",
      "SETBIT",
      "SETEX",
      "SETNX",
      "SETRANGE",
      "STRLEN",
      "SUBSTR"
    )

  private final val minusOneIsNone = RESPRead.instance(Read.numMinusOneIsNone[NonNegLong])

  /** The builders of this family's commands, and the types of their replies */
  val stringtypes: StringP.StringTypes = new StringP.StringTypes {}

  final def append[A: Show](key: Key, value: A): Single[NonNegInt] = Protocol("APPEND", key *: value *: EmptyTuple).as[Num, NonNegInt]

  final def bitcount(key: Key): SingleRO[NonNegLong]                           = Protocol("BITCOUNT", key).asReadOnly[Num, NonNegLong]
  final def bitcount(key: Key, start: Index, end: Index): SingleRO[NonNegLong] =
    Protocol("BITCOUNT", key *: start *: end *: EmptyTuple).asReadOnly[Num, NonNegLong]

  final def bitfield(key: Key, steps: BitField): Single[Seq[Option[Long]]] =
    Protocol("BITFIELD", key *: steps.params *: EmptyTuple)
      .as(using RESPRead.instance(StringP.bitFieldResults))
      .whenRESP3(using RESPRead.instance(StringP.bitFieldResultsRESP3))

  final def bitfieldro(key: Key, gets: OneOrMore[(BitField.Encoding, BitField.Offset)]): SingleRO[Seq[Long]] =
    Protocol("BITFIELD_RO", key *: gets.value.flatMap { case (e, o) => List("GET", e.param, o.param) } *: EmptyTuple)
      .asReadOnly[Arr.Of[Num], Seq[Long]]
  final def bitfieldro(
      key: Key,
      get: (BitField.Encoding, BitField.Offset),
      gets: (BitField.Encoding, BitField.Offset)*
  ): SingleRO[Seq[Long]] =
    bitfieldro(key, OneOrMore.unsafeFrom(get :: gets.toList))

  final def bitop(bitwise: Bitwise, keys: TwoOrMoreKeys, destinationKey: Key): Single[NonNegInt] =
    Protocol("BITOP", bitwise *: destinationKey *: keys.value *: EmptyTuple).as[Num, NonNegInt]

  final def bitopnot(key: Key, destinationKey: Key): Single[NonNegInt] =
    Protocol("BITOP", "NOT" :: destinationKey.value :: key.value :: Nil).as[Num, NonNegInt]

  final def bitpos(key: Key, bit: Bit): SingleRO[Option[NonNegLong]] =
    Protocol("BITPOS", key *: bit *: EmptyTuple).asReadOnly(using minusOneIsNone)
  final def bitpos(key: Key, bit: Bit, start: Index): SingleRO[Option[NonNegLong]] =
    Protocol("BITPOS", key *: bit *: start *: EmptyTuple).asReadOnly(using minusOneIsNone)
  final def bitpos(key: Key, bit: Bit, start: Index, end: Index): SingleRO[Option[NonNegLong]] =
    Protocol("BITPOS", key *: bit *: start *: end *: EmptyTuple).asReadOnly(using minusOneIsNone)

  final def decr[A: Read[Num, _]](key: Key): Single[A] = Protocol("DECR", key).as[Num, A]

  final def decrby[A: Read[Num, _]](key: Key, decrement: Decrement): Single[A] =
    Protocol("DECRBY", key *: decrement *: EmptyTuple).as[Num, A]

  final def get[A: Read[Bulk, _]](key: Key): SingleRO[Option[A]] =
    Protocol("GET", key).asReadOnly[OrNullBulk[Bulk], Option[A]].whenRESP3[OrNull[Bulk]]

  final def getbit(key: Key, offset: StringLength): SingleRO[Bit] =
    Protocol("GETBIT", key *: offset *: EmptyTuple).asReadOnly[Num, Bit]

  final def getrange[A: Read[Bulk, _]](key: Key, start: Index, end: Index): SingleRO[A] =
    Protocol("GETRANGE", key *: start *: end *: EmptyTuple).asReadOnly[Bulk, A]

  final def getdel[A: Read[Bulk, _]](key: Key): Single[Option[A]] =
    Protocol("GETDEL", key).as[OrNullBulk[Bulk], Option[A]].whenRESP3[OrNull[Bulk]]

  final def getex[A: Read[Bulk, _]](key: Key): Single[Option[A]] =
    Protocol("GETEX", key).as[OrNullBulk[Bulk], Option[A]].whenRESP3[OrNull[Bulk]]
  final def getex[A: Read[Bulk, _]](key: Key, expiry: GetExpiry): Single[Option[A]] =
    Protocol("GETEX", key *: expiry.params *: EmptyTuple).as[OrNullBulk[Bulk], Option[A]].whenRESP3[OrNull[Bulk]]

  final def getset[A: Read[Bulk, _]](key: Key, value: Value): Single[Option[A]] =
    Protocol("GETSET", key *: value.bulk *: EmptyTuple).as[OrNullBulk[Bulk], Option[A]].whenRESP3[OrNull[Bulk]]

  final def incr[A: Read[Num, _]](key: Key): Single[A] = Protocol("INCR", key).as[Num, A]

  final def incrby[A: Read[Num, _]](key: Key, increment: Long): Single[A] =
    Protocol("INCRBY", key *: increment *: EmptyTuple).as[Num, A]

  // Dragonfly replies with a double under RESP3
  def incrbyfloat(key: Key, increment: FiniteDouble): Single[Double] =
    Protocol("INCRBYFLOAT", key *: increment *: EmptyTuple).as[Bulk, Double]

  /** The values of the keys, as a tuple of as many (a missing key is `None` where the tuple has an `Option`, and an error anywhere else),
    * or as a `Seq` of `Option`s
    */
  final def mget[A: Read[Arr.Of[OrNullBulk[Bulk]], _]: Read[Arr.Of[OrNull[Bulk]], _]](keys: OneOrMoreKeys): SingleRO.Splittable[A] =
    Protocol("MGET", keys.value).asReadOnly[Arr.Of[OrNullBulk[Bulk]], A].whenRESP3[Arr.Of[OrNull[Bulk]]].splitting(1, Single.Join.InOrder)

  final def mset[L <: NonEmptyTuple: RESPParamWrite: LUBConstraint[_, (Key, ?)]](l: L): Single.Splittable[OK] =
    Protocol("MSET", l).as[Str, OK].splitting(2, Single.Join.AllOK)
  final def mset[P <: Product: RESPParamWrite: <:!<[EmptyTuple, _]](product: P): Single.Splittable[OK] =
    Protocol("MSET", product).as[Str, OK].splitting(2, Single.Join.AllOK)
  final def mset[A: Show](values: OneOrMore[(Key, A)]): Single.Splittable[OK] =
    Protocol("MSET", values.value).as[Str, OK].splitting(2, Single.Join.AllOK)

  final def msetnx[L <: NonEmptyTuple: RESPParamWrite: LUBConstraint[_, (Key, ?)]](l: L): Single[Boolean] =
    Protocol("MSETNX", l).as[Num, Boolean]
  final def msetnx[P <: Product: RESPParamWrite: <:!<[EmptyTuple, _]](product: P): Single[Boolean] =
    Protocol("MSETNX", product).as[Num, Boolean]
  final def msetnx[A: Show](values: OneOrMore[(Key, A)]): Single[Boolean] =
    Protocol("MSETNX", values.value).as[Num, Boolean]

  final def psetex[A: Show](key: Key, milliseconds: PosLong, value: A): Single[OK] =
    Protocol("PSETEX", key *: milliseconds *: value *: EmptyTuple).as[Str, OK]

  final def set[A: Show](key: Key, value: A): Single[OK]                    = Protocol("SET", key *: value *: EmptyTuple).as[Str, OK]
  final def set[A: Show](key: Key, value: A, expiry: SetExpiry): Single[OK] =
    Protocol("SET", key *: value *: expiry.params *: EmptyTuple).as[Str, OK]
  final def set[A: Show](key: Key, value: A, flag: Flag): Single[Option[OK]] =
    Protocol("SET", key *: value *: flag *: EmptyTuple).as[OrNullBulk[Str], Option[OK]].whenRESP3[OrNull[Str]]
  final def set[A: Show](key: Key, value: A, expiry: SetExpiry, flag: Flag): Single[Option[OK]] =
    Protocol("SET", key *: value *: flag *: expiry.params *: EmptyTuple).as[OrNullBulk[Str], Option[OK]].whenRESP3[OrNull[Str]]

  /** SET with GET, which replies with the previous value */
  final def setget[A: Read[Bulk, _]](key: Key, value: Value): Single[Option[A]] =
    Protocol("SET", key *: value.bulk *: "GET" *: EmptyTuple).as[OrNullBulk[Bulk], Option[A]].whenRESP3[OrNull[Bulk]]
  final def setget[A: Read[Bulk, _]](key: Key, value: Value, expiry: SetExpiry): Single[Option[A]] =
    Protocol("SET", key *: value.bulk *: "GET" *: expiry.params *: EmptyTuple).as[OrNullBulk[Bulk], Option[A]].whenRESP3[OrNull[Bulk]]

  /** SET with XX and GET: Redis 6.2 takes XX with GET, and NX with it only from Redis 7.0 */
  final def setget[A: Read[Bulk, _]](key: Key, value: Value, flag: Flag.xx.type): Single[Option[A]] =
    Protocol("SET", key *: value.bulk *: (flag: Flag) *: "GET" *: EmptyTuple).as[OrNullBulk[Bulk], Option[A]].whenRESP3[OrNull[Bulk]]
  final def setget[A: Read[Bulk, _]](key: Key, value: Value, expiry: SetExpiry, flag: Flag.xx.type): Single[Option[A]] =
    Protocol("SET", key *: value.bulk *: (flag: Flag) *: "GET" *: expiry.params *: EmptyTuple)
      .as[OrNullBulk[Bulk], Option[A]]
      .whenRESP3[OrNull[Bulk]]

  final def setbit(key: Key, offset: StringLength, bit: Bit): Single[Bit] =
    Protocol("SETBIT", key *: offset *: bit *: EmptyTuple).as[Num, Bit]

  final def setex[A: Show](key: Key, value: A, seconds: PosLong): Single[OK] =
    Protocol("SETEX", key *: seconds *: value *: EmptyTuple).as[Str, OK]

  final def setnx[A: Show](key: Key, value: A): Single[Boolean] = Protocol("SETNX", key *: value *: EmptyTuple).as[Num, Boolean]

  final def setrange[A: Show](key: Key, offset: RangeOffset, value: A): Single[NonNegInt] =
    Protocol("SETRANGE", key *: offset *: value *: EmptyTuple).as[Num, NonNegInt]

  final def strlen(key: Key): SingleRO[NonNegInt] = Protocol("STRLEN", key *: EmptyTuple).asReadOnly[Num, NonNegInt]

  /** The older name of GETRANGE, which servers still have */
  final def substr[A: Read[Bulk, _]](key: Key, start: Index, end: Index): SingleRO[A] =
    Protocol("SUBSTR", key *: start *: end *: EmptyTuple).asReadOnly[Bulk, A]
}

/** Redis 7.0 allowed NX and XX with GET */
/** INCRBYFLOAT as Dragonfly replies under RESP3, with a double, where the others reply with text */
trait StringIncrByFloatDragonflyP extends StringBaseP {
  override def incrbyfloat(key: Key, increment: FiniteDouble): Single[Double] =
    Protocol("INCRBYFLOAT", key *: increment *: EmptyTuple).as[Bulk, Double].whenRESP3[Dbl]
}

trait StringSetGetFlagP extends Features {
  import StringP.{Flag, SetExpiry}

  override private[laserdisc] def supported: List[String] = super.supported ++ List("SET: GET NX XX")

  final def setget[A: Read[Bulk, _]](key: Key, value: Value, flag: Flag): Single[Option[A]] =
    Protocol("SET", key *: value.bulk *: flag *: "GET" *: EmptyTuple).as[OrNullBulk[Bulk], Option[A]].whenRESP3[OrNull[Bulk]]
  final def setget[A: Read[Bulk, _]](key: Key, value: Value, expiry: SetExpiry, flag: Flag): Single[Option[A]] =
    Protocol("SET", key *: value.bulk *: flag *: "GET" *: expiry.params *: EmptyTuple)
      .as[OrNullBulk[Bulk], Option[A]]
      .whenRESP3[OrNull[Bulk]]
}

/** SET with IFEQ: Valkey 8.1, Redis 8.4 */
trait StringSetIfEqP extends Features {
  import StringP.{IfEq, SetExpiry}

  override private[laserdisc] def supported: List[String] = super.supported ++ List("SET: IFEQ")

  final def set[A: Show](key: Key, value: A, ifEq: IfEq): Single[Option[OK]] =
    Protocol("SET", key *: value *: ifEq.params *: EmptyTuple).as[OrNullBulk[Str], Option[OK]].whenRESP3[OrNull[Str]]
  final def set[A: Show](key: Key, value: A, expiry: SetExpiry, ifEq: IfEq): Single[Option[OK]] =
    Protocol("SET", key *: value *: ifEq.params *: expiry.params *: EmptyTuple).as[OrNullBulk[Str], Option[OK]].whenRESP3[OrNull[Str]]
}

/** SET with IFNE, IFDEQ and IFDNE: Redis 8.4 */
trait StringSetCompareP extends Features {
  import StringP.{Compare, SetExpiry}

  override private[laserdisc] def supported: List[String] = super.supported ++ List("SET: IFDEQ IFDNE IFNE")

  final def set[A: Show](key: Key, value: A, compare: Compare): Single[Option[OK]] =
    Protocol("SET", key *: value *: compare.params *: EmptyTuple).as[OrNullBulk[Str], Option[OK]].whenRESP3[OrNull[Str]]
  final def set[A: Show](key: Key, value: A, expiry: SetExpiry, compare: Compare): Single[Option[OK]] =
    Protocol("SET", key *: value *: compare.params *: expiry.params *: EmptyTuple).as[OrNullBulk[Str], Option[OK]].whenRESP3[OrNull[Str]]
}

/** BITCOUNT and BITPOS with BYTE or BIT: Redis 7.0 */
trait StringBitUnitP extends Features {
  import StringP.{Bit, BitUnit}

  override private[laserdisc] def supported: List[String] = super.supported ++ List("BITCOUNT: BIT BYTE", "BITPOS: BIT BYTE")

  final def bitcount(key: Key, start: Index, end: Index, unit: BitUnit): SingleRO[NonNegLong] =
    Protocol("BITCOUNT", key *: start *: end *: unit *: EmptyTuple).asReadOnly[Num, NonNegLong]

  final def bitpos(key: Key, bit: Bit, start: Index, end: Index, unit: BitUnit): SingleRO[Option[NonNegLong]] =
    Protocol("BITPOS", key *: bit *: start *: end *: unit *: EmptyTuple)
      .asReadOnly(using RESPRead.instance(Read.numMinusOneIsNone[NonNegLong]))
}

/** STRALGO LCS: Redis 6.2 and KeyDB. Redis 7.0 replaced it with LCS */
trait StringAlgoP extends Features {
  import StringP.{LcsMatches, StrAlgoInput}

  override private[laserdisc] def supported: List[String] =
    super.supported ++ List("STRALGO: IDX KEYS LCS LEN MINMATCHLEN STRINGS WITHMATCHLEN")

  /** The longest common substring of the two values */
  final def stralgolcs[A: Read[Bulk, _]](input: StrAlgoInput): SingleRO[A] =
    Protocol("STRALGO", "LCS" *: input.params *: EmptyTuple).asReadOnly[Bulk, A]

  /** The length of the longest common substring of the two values */
  final def stralgolcslen(input: StrAlgoInput): SingleRO[NonNegInt] =
    Protocol("STRALGO", "LCS" *: input.params *: "LEN" *: EmptyTuple).asReadOnly[Num, NonNegInt]

  /** Where the matches are in each value, with their lengths */
  final def stralgolcsidx(input: StrAlgoInput): SingleRO[LcsMatches] =
    Protocol("STRALGO", "LCS" *: input.params *: List("IDX", "WITHMATCHLEN") *: EmptyTuple)
      .asReadOnly(using RESPRead.instance(StringP.lcsMatches))
      .whenRESP3(using RESPRead.instance(StringP.lcsMatches.resp3))
  final def stralgolcsidx(input: StrAlgoInput, minMatchLength: PosInt): SingleRO[LcsMatches] =
    Protocol(
      "STRALGO",
      "LCS" *: input.params *: List("IDX", "MINMATCHLEN", Show[PosInt].show(minMatchLength), "WITHMATCHLEN") *: EmptyTuple
    )
      .asReadOnly(using RESPRead.instance(StringP.lcsMatches))
      .whenRESP3(using RESPRead.instance(StringP.lcsMatches.resp3))
}

/** LCS: Redis 7.0 */
trait StringLcsP extends Features {
  import StringP.LcsMatches

  override private[laserdisc] def supported: List[String] = super.supported ++ List("LCS: IDX LEN MINMATCHLEN WITHMATCHLEN")

  /** The longest common substring of the values at the two keys */
  final def lcs[A: Read[Bulk, _]](key1: Key, key2: Key): SingleRO[A] = Protocol("LCS", key1 :: key2 :: Nil).asReadOnly[Bulk, A]

  /** The length of the longest common substring of the values at the two keys */
  final def lcslen(key1: Key, key2: Key): SingleRO[NonNegInt] =
    Protocol("LCS", key1.value :: key2.value :: "LEN" :: Nil).asReadOnly[Num, NonNegInt]

  /** Where the matches are in each value, with their lengths */
  final def lcsidx(key1: Key, key2: Key): SingleRO[LcsMatches] =
    Protocol("LCS", key1.value :: key2.value :: "IDX" :: "WITHMATCHLEN" :: Nil)
      .asReadOnly(using RESPRead.instance(StringP.lcsMatches))
      .whenRESP3(using RESPRead.instance(StringP.lcsMatches.resp3))
  final def lcsidx(key1: Key, key2: Key, minMatchLength: PosInt): SingleRO[LcsMatches] =
    Protocol("LCS", key1 *: key2 *: "IDX" *: "MINMATCHLEN" *: minMatchLength *: "WITHMATCHLEN" *: EmptyTuple)
      .asReadOnly(using RESPRead.instance(StringP.lcsMatches))
      .whenRESP3(using RESPRead.instance(StringP.lcsMatches.resp3))
}

/** BITOP with DIFF, DIFF1, ANDOR and ONE: Redis 8.2 */
trait StringBitopExtendedP extends Features {
  import StringP.ExtendedBitwise

  override private[laserdisc] def supported: List[String] = super.supported ++ List("BITOP: ANDOR DIFF DIFF1 ONE")

  final def bitop(bitwise: ExtendedBitwise, keys: TwoOrMoreKeys, destinationKey: Key): Single[NonNegInt] =
    Protocol("BITOP", bitwise *: destinationKey *: keys.value *: EmptyTuple).as[Num, NonNegInt]

  /** ONE with a single key, which only copies it. DIFF, DIFF1 and ANDOR need at least two */
  final def bitopone(key: Key, destinationKey: Key): Single[NonNegInt] =
    Protocol("BITOP", "ONE" :: destinationKey.value :: key.value :: Nil).as[Num, NonNegInt]
}

/** DIGEST and DELEX: Redis 8.4 */
trait StringDigestAndDelExP extends Features {
  import StringP.{Compare, IfEq}

  override private[laserdisc] def supported: List[String] = super.supported ++ List("DELEX: IFDEQ IFDNE IFEQ IFNE", "DIGEST")

  /** A hash of the value at the key, which IFDEQ and IFDNE compare against */
  final def digest(key: Key): SingleRO[Option[String]] =
    Protocol("DIGEST", key).asReadOnly[OrNullBulk[Bulk], Option[String]].whenRESP3[OrNull[Bulk]]

  /** Deletes the key, like DEL with one key, and replies whether it did */
  final def delex(key: Key): Single[Boolean]                   = Protocol("DELEX", key).as[Num, Boolean]
  final def delex(key: Key, ifEq: IfEq): Single[Boolean]       = Protocol("DELEX", key *: ifEq.params *: EmptyTuple).as[Num, Boolean]
  final def delex(key: Key, compare: Compare): Single[Boolean] = Protocol("DELEX", key *: compare.params *: EmptyTuple).as[Num, Boolean]
}

/** DELIFEQ: Valkey 9.0 */
trait StringDelIfEqP extends Features {
  override private[laserdisc] def supported: List[String] = super.supported ++ List("DELIFEQ")

  /** Deletes the key only if its value is `value`, and replies whether it did */
  final def delifeq[A: Show](key: Key, value: A): Single[Boolean] = Protocol("DELIFEQ", key *: value *: EmptyTuple).as[Num, Boolean]
}

/** MSETEX: Redis 8.4, Valkey 9.1 */
trait StringMSetExP extends Features {
  import StringP.{Flag, SetExpiry}

  override private[laserdisc] def supported: List[String] = super.supported ++ List("MSETEX: EX EXAT KEEPTTL NX PX PXAT XX")

  /** Sets every key, or none of them when NX or XX doesn't hold for all of them, and replies whether it did */
  final def msetex[A: Show](values: OneOrMore[(Key, A)]): Single[Boolean] =
    Protocol("MSETEX", values.value.length *: values.value *: EmptyTuple).as[Num, Boolean]
  final def msetex[A: Show](value: (Key, A), values: (Key, A)*): Single[Boolean] =
    msetex(OneOrMore.unsafeFrom(value :: values.toList))
  final def msetex[A: Show](values: OneOrMore[(Key, A)], flag: Flag): Single[Boolean] =
    Protocol("MSETEX", values.value.length *: values.value *: flag *: EmptyTuple).as[Num, Boolean]
  final def msetex[A: Show](values: OneOrMore[(Key, A)], expiry: SetExpiry): Single[Boolean] =
    Protocol("MSETEX", values.value.length *: values.value *: expiry.params *: EmptyTuple).as[Num, Boolean]
  final def msetex[A: Show](values: OneOrMore[(Key, A)], flag: Flag, expiry: SetExpiry): Single[Boolean] =
    Protocol("MSETEX", values.value.length *: values.value *: flag *: expiry.params *: EmptyTuple).as[Num, Boolean]
}

/** INCREX: Redis 8.8 */
trait StringIncrExP extends Features {
  import StringP.{IncrExOptions, Incremented}

  override private[laserdisc] def supported: List[String] =
    super.supported ++ List("INCREX: BYFLOAT BYINT ENX EX EXAT LBOUND PERSIST PX PXAT SATURATE UBOUND")

  private final val longs        = RESPRead.instance(StringP.incrementedLong)
  private final val doubles      = RESPRead.instance(StringP.incrementedDouble)
  private final val doublesRESP3 = RESPRead.instance(StringP.incrementedDoubleRESP3)

  /** Adds 1, starting from 0 when the key doesn't exist */
  final def increx(key: Key): Single[Incremented[Long]]                  = Protocol("INCREX", key).as(using longs)
  final def increx(key: Key, increment: Long): Single[Incremented[Long]] =
    Protocol("INCREX", key *: "BYINT" *: increment *: EmptyTuple).as(using longs)
  final def increx(key: Key, increment: Long, options: IncrExOptions[Long]): Single[Incremented[Long]] =
    Protocol("INCREX", key *: "BYINT" *: increment *: options.params *: EmptyTuple).as(using longs)
  final def increx(key: Key, increment: FiniteDouble): Single[Incremented[Double]] =
    Protocol("INCREX", key *: "BYFLOAT" *: increment *: EmptyTuple).as(using doubles).whenRESP3(using doublesRESP3)
  final def increx(key: Key, increment: FiniteDouble, options: IncrExOptions[ValidDouble]): Single[Incremented[Double]] =
    Protocol("INCREX", key *: "BYFLOAT" *: increment *: options.params *: EmptyTuple).as(using doubles).whenRESP3(using doublesRESP3)
}

trait StringP
    extends StringBaseP
    with StringExtP
    with StringSetGetFlagP
    with StringSetIfEqP
    with StringSetCompareP
    with StringBitUnitP
    with StringAlgoP
    with StringLcsP
    with StringBitopExtendedP
    with StringDigestAndDelExP
    with StringDelIfEqP
    with StringMSetExP
    with StringIncrExP {
  override val stringtypes: StringP.StringTypes & StringP.StringBitopTypes & StringP.StringBitUnitTypes & StringP.StringAlgoTypes & StringP.StringCompareTypes & StringP.StringIfEqTypes & StringP.StringIncrExTypes =
    new StringP.StringTypes
      with StringP.StringBitopTypes
      with StringP.StringBitUnitTypes
      with StringP.StringAlgoTypes
      with StringP.StringCompareTypes
      with StringP.StringIfEqTypes
      with StringP.StringIncrExTypes {}
}
