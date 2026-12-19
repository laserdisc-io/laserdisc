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

object ListP {
  sealed trait Position
  object Position {
    object before extends Position
    object after  extends Position

    implicit val positionShow: Show[Position] = Show.instance {
      case `before` => "BEFORE"
      case `after`  => "AFTER"
    }
  }

  /** LEFT and RIGHT, for LMOVE, LMPOP, LMOVEM and their blocking versions */
  sealed trait Side
  object Side {
    object left  extends Side
    object right extends Side

    implicit val sideShow: Show[Side] = Show.instance {
      case `left`  => "LEFT"
      case `right` => "RIGHT"
    }
  }

  /** RANK and MAXLEN, for LPOS */
  sealed trait Search { def params: List[String] }
  object Search       {
    private final class Of(override final val params: List[String]) extends Search

    private def rankParams(rank: NonZeroInt) = List("RANK", Show[NonZeroInt].show(rank))
    private def maxLenParams(maxLen: PosInt) = List("MAXLEN", Show[PosInt].show(maxLen))

    def rank(rank: NonZeroInt): Search                          = new Of(rankParams(rank))
    def maxLen(maxLen: PosInt): Search                          = new Of(maxLenParams(maxLen))
    def rankAndMaxLen(rank: NonZeroInt, maxLen: PosInt): Search = new Of(rankParams(rank) ++ maxLenParams(maxLen))
  }

  /** COUNT and EXACTLY, for LMOVEM and BLMOVEM */
  sealed trait Amount  { def params: List[String] }
  trait AmountBuilders {
    def upTo(count: PosInt): Amount
    def exactly(count: PosInt): Amount
  }
  private[laserdisc] object Amount extends AmountBuilders {
    private final class Of(override final val params: List[String]) extends Amount

    def upTo(count: PosInt): Amount    = new Of(List("COUNT", Show[PosInt].show(count)))
    def exactly(count: PosInt): Amount = new Of(List("EXACTLY", Show[PosInt].show(count)))
  }

  /** OBO and BULK, for LMOVEM and BLMOVEM: one element at a time, or all of them as one block keeping their order */
  sealed trait Order
  trait OrderBuilders {
    val oneByOne: Order
    val asBlock: Order
  }
  private[laserdisc] object Order extends OrderBuilders {
    object oneByOne extends Order
    object asBlock  extends Order

    implicit val orderShow: Show[Order] = Show.instance {
      case `oneByOne` => "OBO"
      case `asBlock`  => "BULK"
    }
  }

  private[protocol] final def keyedSeq[
      A: Read[Bulk, _]
  ]: RESPRead.Aux[OrNilArr[Arr.AsTuple[Bulk *: Arr.Of[Bulk] *: EmptyTuple]], Option[KV[Seq[A]]]] =
    RESPRead[OrNilArr[Arr.AsTuple[Bulk *: Arr.Of[Bulk] *: EmptyTuple]], Option[KV[Seq[A]]]]
  private[protocol] final def keyedSeqRESP3[
      A: Read[Bulk, _]
  ]: RESPRead.Aux[OrNull[Arr.AsTuple[Bulk *: Arr.Of[Bulk] *: EmptyTuple]], Option[KV[Seq[A]]]] =
    RESPRead[OrNull[Arr.AsTuple[Bulk *: Arr.Of[Bulk] *: EmptyTuple]], Option[KV[Seq[A]]]]

  // the builders each feature's commands take, and the types of their replies
  trait ListTypes {
    final type ListPosition = ListP.Position
    final type ListSearch   = ListP.Search
    final type ListSide     = ListP.Side
    final val ListPosition = ListP.Position
    final val ListSearch   = ListP.Search
    final val ListSide     = ListP.Side
  }
  trait ListMoveManyTypes {
    final type ListAmount = ListP.Amount
    final type ListOrder  = ListP.Order
    final val ListAmount: ListP.AmountBuilders = ListP.Amount
    final val ListOrder: ListP.OrderBuilders   = ListP.Order
  }

  // the same names for laserdisc's own code, which can't read the members a version overrides while it's being built
  private[protocol] object internal extends ListTypes with ListMoveManyTypes
}

trait ListBaseP extends Features {
  // LPOP and RPOP with a count, when there's nothing to pop: a null array, except on KeyDB, which replies with a null bulk string
  protected def popped[A: Read[Bulk, _]]: RESPRead.Aux[RESP, Option[Seq[A]]] =
    RESPRead.anyReply(RESPRead[OneOf[NilArr *: NullBulk *: Arr.Of[Bulk] *: EmptyTuple], Option[Seq[A]]])
  // under RESP3, the one null, on every server
  protected final def poppedRESP3[A: Read[Bulk, _]]: RESPRead.Aux[OrNull[Arr.Of[Bulk]], Option[Seq[A]]] =
    RESPRead[OrNull[Arr.Of[Bulk]], Option[Seq[A]]]

  override private[laserdisc] def supported: List[String] =
    super.supported ++ List(
      "LINDEX",
      "LINSERT: AFTER BEFORE",
      "LLEN",
      "LMOVE: LEFT RIGHT",
      "LPOP",
      "LPOS: COUNT MAXLEN RANK",
      "LPUSH",
      "LPUSHX",
      "LRANGE",
      "LREM",
      "LSET",
      "LTRIM",
      "RPOP",
      "RPOPLPUSH",
      "RPUSH",
      "RPUSHX"
    )

  /** The builders of this family's commands, and the types of their replies */
  val listtypes: ListP.ListTypes = new ListP.ListTypes {}

  import ListP.internal.*

  private final val minusOneIsNone = RESPRead.instance(Read.numMinusOneIsNone[NonNegInt])
  private final val zeroIsNone     = RESPRead.instance(Read.numZeroIsNone[PosInt])

  final def lindex[A: Read[Bulk, _]](key: Key, index: Index): SingleRO[Option[A]] =
    Protocol("LINDEX", key *: index *: EmptyTuple).asReadOnly[OrNullBulk[Bulk], Option[A]].whenRESP3[OrNull[Bulk]]

  /** The length of the list after the insert, 0 if there's no list, or None if the pivot isn't in it */
  final def linsert[A: Show](key: Key, position: ListPosition, pivot: A, value: A): Single[Option[NonNegInt]] =
    Protocol("LINSERT", key *: position *: pivot *: value *: EmptyTuple).as(using minusOneIsNone)

  final def llen(key: Key): SingleRO[NonNegInt] = Protocol("LLEN", key).asReadOnly[Num, NonNegInt]

  final def lmove[A: Read[Bulk, _]](source: Key, destination: Key, from: ListSide, to: ListSide): Single[Option[A]] =
    Protocol("LMOVE", source *: destination *: from *: to *: EmptyTuple).as[OrNullBulk[Bulk], Option[A]].whenRESP3[OrNull[Bulk]]

  final def lpop[A: Read[Bulk, _]](key: Key): Single[Option[A]] =
    Protocol("LPOP", key).as[OrNullBulk[Bulk], Option[A]].whenRESP3[OrNull[Bulk]]
  final def lpop[A: Read[Bulk, _]](key: Key, count: PosInt): Single[Option[Seq[A]]] =
    Protocol("LPOP", key *: count *: EmptyTuple).as(using popped[A]).whenRESP3(using poppedRESP3[A])

  final def lpos[A: Show](key: Key, element: A): SingleRO[Option[NonNegInt]] =
    Protocol("LPOS", key *: element *: EmptyTuple).asReadOnly[OrNullBulk[Num], Option[NonNegInt]].whenRESP3[OrNull[Num]]
  final def lpos[A: Show](key: Key, element: A, search: ListSearch): SingleRO[Option[NonNegInt]] =
    Protocol("LPOS", key *: element *: search.params *: EmptyTuple).asReadOnly[OrNullBulk[Num], Option[NonNegInt]].whenRESP3[OrNull[Num]]
  final def lpos[A: Show](key: Key, element: A, count: NonNegInt): SingleRO[Seq[NonNegInt]] =
    Protocol("LPOS", key *: element *: "COUNT" *: count *: EmptyTuple).asReadOnly[Arr.Of[Num], Seq[NonNegInt]]
  final def lpos[A: Show](key: Key, element: A, count: NonNegInt, search: ListSearch): SingleRO[Seq[NonNegInt]] =
    Protocol("LPOS", key *: element *: "COUNT" *: count *: search.params *: EmptyTuple)
      .asReadOnly[Arr.Of[Num], Seq[NonNegInt]]

  final def lpush[A: Show](key: Key, values: OneOrMore[A]): Single[PosInt] =
    Protocol("LPUSH", key *: values.value *: EmptyTuple).as[Num, PosInt]

  final def lpushx[A: Show](key: Key, value: A): Single[Option[PosInt]] =
    Protocol("LPUSHX", key *: value *: EmptyTuple).as(using zeroIsNone)
  final def lpushx[A: Show](key: Key, values: OneOrMore[A]): Single[Option[PosInt]] =
    Protocol("LPUSHX", key *: values.value *: EmptyTuple).as(using zeroIsNone)
  final def lpushx[A: Show](key: Key, value1: A, value2: A, values: A*): Single[Option[PosInt]] =
    lpushx(key, OneOrMore.unsafeFrom(value1 :: value2 :: values.toList))

  final def lrange[A: Read[Bulk, _]](key: Key, start: Index, end: Index): SingleRO[Seq[A]] =
    Protocol("LRANGE", key *: start *: end *: EmptyTuple).asReadOnly[Arr.Of[Bulk], Seq[A]]

  final def lrem[A: Show](key: Key, count: Index, value: A): Single[NonNegInt] =
    Protocol("LREM", key *: count *: value *: EmptyTuple).as[Num, NonNegInt]

  final def lset[A: Show](key: Key, index: Index, value: A): Single[OK] =
    Protocol("LSET", key *: index *: value *: EmptyTuple).as[Str, OK]

  final def ltrim(key: Key, start: Index, stop: Index): Single[OK] = Protocol("LTRIM", key *: start *: stop *: EmptyTuple).as[Str, OK]

  final def rpop[A: Read[Bulk, _]](key: Key): Single[Option[A]] =
    Protocol("RPOP", key).as[OrNullBulk[Bulk], Option[A]].whenRESP3[OrNull[Bulk]]
  final def rpop[A: Read[Bulk, _]](key: Key, count: PosInt): Single[Option[Seq[A]]] =
    Protocol("RPOP", key *: count *: EmptyTuple).as(using popped[A]).whenRESP3(using poppedRESP3[A])

  final def rpoplpush[A: Read[Bulk, _]](source: Key, destination: Key): Single[Option[A]] =
    Protocol("RPOPLPUSH", source :: destination :: Nil).as[OrNullBulk[Bulk], Option[A]].whenRESP3[OrNull[Bulk]]

  final def rpush[A: Show](key: Key, values: OneOrMore[A]): Single[PosInt] =
    Protocol("RPUSH", key *: values.value *: EmptyTuple).as[Num, PosInt]

  final def rpushx[A: Show](key: Key, value: A): Single[Option[PosInt]] =
    Protocol("RPUSHX", key *: value *: EmptyTuple).as(using zeroIsNone)
  final def rpushx[A: Show](key: Key, values: OneOrMore[A]): Single[Option[PosInt]] =
    Protocol("RPUSHX", key *: values.value *: EmptyTuple).as(using zeroIsNone)
  final def rpushx[A: Show](key: Key, value1: A, value2: A, values: A*): Single[Option[PosInt]] =
    rpushx(key, OneOrMore.unsafeFrom(value1 :: value2 :: values.toList))
}

/** LMPOP: Redis 7.0 */
trait ListMPopP extends Features {
  import ListP.{Side, keyedSeq, keyedSeqRESP3}

  override private[laserdisc] def supported: List[String] = super.supported ++ List("LMPOP: COUNT LEFT RIGHT")

  final def lmpop[A: Read[Bulk, _]](keys: OneOrMoreKeys, side: Side): Single[Option[KV[Seq[A]]]] =
    Protocol("LMPOP", keys.value.length *: keys.value *: side *: EmptyTuple).as(using keyedSeq[A]).whenRESP3(using keyedSeqRESP3[A])
  final def lmpop[A: Read[Bulk, _]](keys: OneOrMoreKeys, side: Side, count: PosInt): Single[Option[KV[Seq[A]]]] =
    Protocol("LMPOP", keys.value.length *: keys.value *: side *: "COUNT" *: count *: EmptyTuple)
      .as(using keyedSeq[A])
      .whenRESP3(using keyedSeqRESP3[A])
}

/** LMOVEM: Redis 8.10 */
trait ListMoveManyP extends Features {
  import ListP.{Amount, Order, Side}

  override private[laserdisc] def supported: List[String] = super.supported ++ List("LMOVEM: BULK COUNT EXACTLY LEFT OBO RIGHT")

  /** Moves one element like `lmove`, replying with a list */
  final def lmovem[A: Read[Bulk, _]](source: Key, destination: Key, from: Side, to: Side): Single[Option[Seq[A]]] =
    Protocol("LMOVEM", source *: destination *: from *: to *: EmptyTuple)
      .as[OrNilArr[Arr.Of[Bulk]], Option[Seq[A]]]
      .whenRESP3[OrNull[Arr.Of[Bulk]]]
  final def lmovem[A: Read[Bulk, _]](
      source: Key,
      destination: Key,
      from: Side,
      to: Side,
      amount: Amount,
      order: Order
  ): Single[Option[Seq[A]]] =
    Protocol("LMOVEM", source *: destination *: from *: to *: amount.params *: order *: EmptyTuple)
      .as[OrNilArr[Arr.Of[Bulk]], Option[Seq[A]]]
      .whenRESP3[OrNull[Arr.Of[Bulk]]]
}

/** LPOP and RPOP with a count, with only the null array: Redis 7.0 */
trait ListPopNilArrP extends ListBaseP {
  override protected def popped[A: Read[Bulk, _]]: RESPRead.Aux[RESP, Option[Seq[A]]] =
    RESPRead.anyReply(RESPRead[OrNilArr[Arr.Of[Bulk]], Option[Seq[A]]])
}

trait ListP extends ListBaseP with ListExtP with ListPopNilArrP with ListMPopP with ListMoveManyP {
  override val listtypes: ListP.ListTypes & ListP.ListMoveManyTypes = new ListP.ListTypes with ListP.ListMoveManyTypes {}
}
