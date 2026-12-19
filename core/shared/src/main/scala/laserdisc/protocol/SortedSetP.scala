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

object SortedSetP {
  sealed trait Aggregate
  object Aggregate {
    object sum extends Aggregate
    object min extends Aggregate
    object max extends Aggregate

    implicit val aggregateShow: Show[Aggregate] = Show.instance {
      case `sum` => "SUM"
      case `min` => "MIN"
      case `max` => "MAX"
    }
  }

  /** AGGREGATE COUNT, which Redis added in 8.8 */
  final class AggregateCount private[SortedSetP] ()
  object AggregateCount {
    implicit val aggregateCountShow: Show[AggregateCount] = Show.const("COUNT")
  }

  /** SUM, MIN and MAX, for AGGREGATE */
  trait AggregateBuilders {
    final val sum: Aggregate = Aggregate.sum
    final val min: Aggregate = Aggregate.min
    final val max: Aggregate = Aggregate.max
  }

  /** SUM, MIN and MAX, and COUNT, for AGGREGATE: Redis 8.8 */
  trait AggregateCountBuilders extends AggregateBuilders {
    def count: AggregateCount
  }
  private[laserdisc] object AggregateOf extends AggregateCountBuilders {
    final val count: AggregateCount = new AggregateCount
  }

  /** NX, XX, GT and LT, for ZADD */
  sealed trait Flag { def params: List[String] }
  object Flag       {
    private final class Of(override final val params: List[String]) extends Flag

    final val nx: Flag   = new Of(List("NX"))
    final val xx: Flag   = new Of(List("XX"))
    final val gt: Flag   = new Of(List("GT"))
    final val lt: Flag   = new Of(List("LT"))
    final val xxGt: Flag = new Of(List("XX", "GT"))
    final val xxLt: Flag = new Of(List("XX", "LT"))
  }

  /** MIN and MAX, for ZMPOP and BZMPOP */

  sealed trait Pop
  trait PopBuilders {
    val min: Pop
    val max: Pop
  }
  private[laserdisc] object Pop extends PopBuilders {
    object min extends Pop
    object max extends Pop

    implicit val popShow: Show[Pop] = Show.instance {
      case `min` => "MIN"
      case `max` => "MAX"
    }
  }

  sealed trait LexRange { def min: String; def max: String }
  object LexRange       {
    private def open(s: String)  = s"($s"
    private def close(s: String) = s"[$s"
    private final val posInf     = "+"
    private final val negInf     = "-"

    sealed abstract class Open private[LexRange] (private val minimum: String, private val maximum: String) extends LexRange {
      override final val min: String = open(minimum)
      override final val max: String = open(maximum)
    }
    sealed abstract class OpenClosed private[LexRange] (private val minimum: String, private val maximum: String) extends LexRange {
      override final val min: String = open(minimum)
      override final val max: String = close(maximum)
    }
    sealed abstract class ClosedOpen private[LexRange] (private val minimum: String, private val maximum: String) extends LexRange {
      override final val min: String = close(minimum)
      override final val max: String = open(maximum)
    }
    sealed abstract class Closed private[LexRange] (private val minimum: String, private val maximum: String) extends LexRange {
      override final val min: String = close(minimum)
      override final val max: String = close(maximum)
    }
    sealed abstract class OpenInf private[LexRange] (private val minimum: String) extends LexRange {
      override final val min: String = open(minimum)
      override final val max: String = posInf
    }
    sealed abstract class ClosedInf private[LexRange] (private val minimum: String) extends LexRange {
      override final val min: String = close(minimum)
      override final val max: String = posInf
    }
    sealed abstract class InfOpen private[LexRange] (private val maximum: String) extends LexRange {
      override final val min: String = negInf
      override final val max: String = open(maximum)
    }
    sealed abstract class InfClosed private[LexRange] (private val maximum: String) extends LexRange {
      override final val min: String = negInf
      override final val max: String = close(maximum)
    }

    def open(min: Key, max: Key): LexRange       = new Open(min.value, max.value) {}
    def openClosed(min: Key, max: Key): LexRange = new OpenClosed(min.value, max.value) {}
    def closedOpen(min: Key, max: Key): LexRange = new ClosedOpen(min.value, max.value) {}
    def closed(min: Key, max: Key): LexRange     = new Closed(min.value, max.value) {}
    def openInf(min: Key): LexRange              = new OpenInf(min.value) {}
    def closedInf(min: Key): LexRange            = new ClosedInf(min.value) {}
    def infOpen(max: Key): LexRange              = new InfOpen(max.value) {}
    def infClosed(max: Key): LexRange            = new InfClosed(max.value) {}
  }

  sealed trait ScoreRange { def min: String; def max: String }
  object ScoreRange       {
    import Show.validDoubleShow

    private def open(d: ValidDouble)  = s"(${validDoubleShow.show(d)}"
    private def close(d: ValidDouble) = validDoubleShow.show(d)

    sealed abstract class Open private[ScoreRange] (private val minimum: ValidDouble, private val maximum: ValidDouble) extends ScoreRange {
      override final val min: String = open(minimum)
      override final val max: String = open(maximum)
    }
    sealed abstract class OpenClosed private[ScoreRange] (private val minimum: ValidDouble, private val maximum: ValidDouble)
        extends ScoreRange {
      override final val min: String = open(minimum)
      override final val max: String = close(maximum)
    }
    sealed abstract class ClosedOpen private[ScoreRange] (private val minimum: ValidDouble, private val maximum: ValidDouble)
        extends ScoreRange {
      override final val min: String = close(minimum)
      override final val max: String = open(maximum)
    }
    sealed abstract class Closed private[ScoreRange] (private val minimum: ValidDouble, private val maximum: ValidDouble)
        extends ScoreRange {
      override final val min: String = close(minimum)
      override final val max: String = close(maximum)
    }

    def open(min: ValidDouble, max: ValidDouble): ScoreRange       = new Open(min, max) {}
    def openClosed(min: ValidDouble, max: ValidDouble): ScoreRange = new OpenClosed(min, max) {}
    def closedOpen(min: ValidDouble, max: ValidDouble): ScoreRange = new ClosedOpen(min, max) {}
    def closed(min: ValidDouble, max: ValidDouble): ScoreRange     = new Closed(min, max) {}
  }

  private[protocol] final def firstScored[A: Read[Bulk, _]]: RESPRead.Aux[Arr.OfPairs[Bulk, Bulk], Option[(A, Double)]] =
    RESPRead.instance(Read[Arr.OfPairs[Bulk, Bulk], Seq[(A, Double)]].map(_.headOption))

  // ZRANDMEMBER's member as Dragonfly sends it, in an array of one
  private[protocol] final def memberInArray[A: Read[Bulk, _]]: Read[Arr.AsTuple[Bulk *: EmptyTuple], A] =
    Read[Arr.AsTuple[Bulk *: EmptyTuple], A *: EmptyTuple].map(_.head)

  // RESP3 sends each member with its score in an array of its own, the score as a double
  private[protocol] final type Scored3 = Arr.Of[Arr.AsTuple[Bulk *: Dbl *: EmptyTuple]]

  // the same, in one array of members and scores one after the other, as Dragonfly sends ZINTER's and ZUNION's
  private[protocol] final type ScoredFlat3 = Arr.OfPairs[Bulk, Dbl]

  private[protocol] final def keyedScored[
      A: Read[Bulk, _]
  ]: RESPRead.Aux[OrNilArr[Arr.AsTuple[Bulk *: Bulk *: Bulk *: EmptyTuple]], Option[KV[(A, Double)]]] = {
    implicit val scored: Read[Arr.AsTuple[Bulk *: Bulk *: Bulk *: EmptyTuple], KV[(A, Double)]] =
      Read[Arr.AsTuple[Bulk *: Bulk *: Bulk *: EmptyTuple], Key *: A *: Double *: EmptyTuple].map { case k *: a *: score *: _ =>
        KV(k, a -> score)
      }
    RESPRead[OrNilArr[Arr.AsTuple[Bulk *: Bulk *: Bulk *: EmptyTuple]], Option[KV[(A, Double)]]]
  }

  private[protocol] final def keyedScoredSeq[
      A: Read[Bulk, _]
  ]: RESPRead.Aux[OrNilArr[Arr.AsTuple[Bulk *: Arr.Of[Arr.AsTuple[Bulk *: Bulk *: EmptyTuple]] *: EmptyTuple]], Option[KV[Seq[(A, Double)]]]] =
    RESPRead[OrNilArr[Arr.AsTuple[Bulk *: Arr.Of[Arr.AsTuple[Bulk *: Bulk *: EmptyTuple]] *: EmptyTuple]], Option[KV[Seq[(A, Double)]]]]

  private[protocol] final val rankWithScore: RESPRead.Aux[OrNilArr[Arr.AsTuple[Num *: Bulk *: EmptyTuple]], Option[(NonNegInt, Double)]] =
    RESPRead[OrNilArr[Arr.AsTuple[Num *: Bulk *: EmptyTuple]], Option[(NonNegInt, Double)]]

  // as RESP3 sends them
  private[protocol] final def keyedScoredRESP3[
      A: Read[Bulk, _]
  ]: RESPRead.Aux[OrNull[Arr.AsTuple[Bulk *: Bulk *: Dbl *: EmptyTuple]], Option[KV[(A, Double)]]] = {
    implicit val scored: Read[Arr.AsTuple[Bulk *: Bulk *: Dbl *: EmptyTuple], KV[(A, Double)]] =
      Read[Arr.AsTuple[Bulk *: Bulk *: Dbl *: EmptyTuple], Key *: A *: Double *: EmptyTuple].map { case k *: a *: score *: _ =>
        KV(k, a -> score)
      }
    RESPRead[OrNull[Arr.AsTuple[Bulk *: Bulk *: Dbl *: EmptyTuple]], Option[KV[(A, Double)]]]
  }
  private[protocol] final def keyedScoredSeqRESP3[
      A: Read[Bulk, _]
  ]: RESPRead.Aux[OrNull[Arr.AsTuple[Bulk *: Scored3 *: EmptyTuple]], Option[KV[Seq[(A, Double)]]]] =
    RESPRead[OrNull[Arr.AsTuple[Bulk *: Scored3 *: EmptyTuple]], Option[KV[Seq[(A, Double)]]]]
  private[protocol] final val rankWithScoreRESP3: RESPRead.Aux[OrNull[Arr.AsTuple[Num *: Dbl *: EmptyTuple]], Option[(NonNegInt, Double)]] =
    RESPRead[OrNull[Arr.AsTuple[Num *: Dbl *: EmptyTuple]], Option[(NonNegInt, Double)]]

  // the builders each feature's commands take, and the types of their replies
  trait SortedSetTypes {
    val aggregate: SortedSetP.AggregateBuilders = SortedSetP.AggregateOf
    final val flag                              = Flag
    final val lexrange                          = LexRange
    final val scorerange                        = ScoreRange
  }
  trait SortedSetAggregateCountTypes extends SortedSetTypes {
    override val aggregate: SortedSetP.AggregateCountBuilders = SortedSetP.AggregateOf
  }
  trait SortedSetMPopTypes {
    final val pop: SortedSetP.PopBuilders = SortedSetP.Pop
  }

  // the same names for laserdisc's own code, which can't read the members a version overrides while it's being built
  private[protocol] object internal extends SortedSetAggregateCountTypes with SortedSetMPopTypes
}

trait SortedSetBaseP extends Features {
  import SortedSetP.Scored3

  // ZINTER's and ZUNION's members with scores under RESP3, which Dragonfly sends flat
  protected def combinedRESP3[A: Read[Bulk, _]]: RESPRead.Aux[RESP, Seq[(A, Double)]] =
    RESPRead.anyReply(RESPRead[Scored3, Seq[(A, Double)]])

  // ZRANDMEMBER's member, or nil, which Dragonfly sends in an array of one
  protected def randomMemberRESP2[A: Read[Bulk, _]]: RESPRead.Aux[RESP, Option[A]] =
    RESPRead.anyReply(RESPRead[OrNullBulk[Bulk], Option[A]])
  protected def randomMemberRESP3[A: Read[Bulk, _]]: RESPRead.Aux[RESP, Option[A]] = RESPRead.anyReply(RESPRead[OrNull[Bulk], Option[A]])

  // ZPOPMAX's and ZPOPMIN's member with its score under RESP3, which Dragonfly sends in an array of its own
  protected def firstScoredRESP3[A: Read[Bulk, _]]: RESPRead.Aux[RESP, Option[(A, Double)]] =
    RESPRead.anyReply(RESPRead.instance(Read[SortedSetP.ScoredFlat3, Seq[(A, Double)]].map(_.headOption)))

  override private[laserdisc] def supported: List[String] =
    super.supported ++ List(
      "ZADD: CH GT INCR LT NX XX",
      "ZCARD",
      "ZCOUNT",
      "ZDIFF: WITHSCORES",
      "ZDIFFSTORE",
      "ZINCRBY",
      "ZINTER: AGGREGATE MAX MIN SUM WEIGHTS WITHSCORES",
      "ZINTERSTORE: AGGREGATE MAX MIN SUM WEIGHTS",
      "ZLEXCOUNT",
      "ZMSCORE",
      "ZPOPMAX",
      "ZPOPMIN",
      "ZRANDMEMBER: WITHSCORES",
      "ZRANGE: BYLEX BYSCORE LIMIT REV WITHSCORES",
      "ZRANGEBYLEX: LIMIT",
      "ZRANGEBYSCORE: LIMIT WITHSCORES",
      "ZRANGESTORE: BYLEX BYSCORE LIMIT REV",
      "ZRANK",
      "ZREM",
      "ZREMRANGEBYLEX",
      "ZREMRANGEBYRANK",
      "ZREMRANGEBYSCORE",
      "ZREVRANGE: WITHSCORES",
      "ZREVRANGEBYLEX: LIMIT",
      "ZREVRANGEBYSCORE: LIMIT WITHSCORES",
      "ZREVRANK",
      "ZSCAN: COUNT MATCH",
      "ZSCORE",
      "ZUNION: AGGREGATE MAX MIN SUM WEIGHTS WITHSCORES",
      "ZUNIONSTORE: AGGREGATE MAX MIN SUM WEIGHTS"
    )

  import SortedSetP.{Aggregate, Flag, LexRange, ScoreRange, firstScored}

  private final val zeroIsNone = RESPRead.instance(Read.numZeroIsNone[PosInt])

  /** The builders of this family's commands, and the types of their replies */
  val sortedsettypes: SortedSetP.SortedSetTypes = new SortedSetP.SortedSetTypes {}

  final def zadd[A: Show](key: Key, scoredMembers: OneOrMore[(A, ValidDouble)]): Single[NonNegInt] =
    Protocol("ZADD", key *: scoredMembers.value.map(_.swap) *: EmptyTuple).as[Num, NonNegInt]
  final def zadd[A: Show](key: Key, flag: Flag, scoredMembers: OneOrMore[(A, ValidDouble)]): Single[NonNegInt] =
    Protocol("ZADD", key *: flag.params *: scoredMembers.value.map(_.swap) *: EmptyTuple).as[Num, NonNegInt]

  final def zaddch[A: Show](key: Key, scoredMembers: OneOrMore[(A, ValidDouble)]): Single[NonNegInt] =
    Protocol("ZADD", key *: "CH" *: scoredMembers.value.map(_.swap) *: EmptyTuple).as[Num, NonNegInt]
  final def zaddch[A: Show](key: Key, flag: Flag, scoredMembers: OneOrMore[(A, ValidDouble)]): Single[NonNegInt] =
    Protocol("ZADD", key *: flag.params *: "CH" *: scoredMembers.value.map(_.swap) *: EmptyTuple).as[Num, NonNegInt]

  final def zaddincr[A: Show](key: Key, member: A, increment: NonZeroDouble): Single[Double] =
    Protocol("ZADD", key *: "INCR" *: increment *: member *: EmptyTuple).as[Bulk, Double].whenRESP3[Dbl]
  final def zaddincr[A: Show](key: Key, flag: Flag, member: A, increment: NonZeroDouble): Single[Option[Double]] =
    Protocol("ZADD", key *: flag.params *: "INCR" *: increment *: member *: EmptyTuple)
      .as[OrNullBulk[Bulk], Option[Double]]
      .whenRESP3[OrNull[Dbl]]

  final def zaddchincr[A: Show](key: Key, member: A, increment: NonZeroDouble): Single[Double] =
    Protocol("ZADD", key *: "CH" *: "INCR" *: increment *: member *: EmptyTuple).as[Bulk, Double].whenRESP3[Dbl]
  final def zaddchincr[A: Show](key: Key, flag: Flag, member: A, increment: NonZeroDouble): Single[Option[Double]] =
    Protocol("ZADD", key *: flag.params *: "CH" *: "INCR" *: increment *: member *: EmptyTuple)
      .as[OrNullBulk[Bulk], Option[Double]]
      .whenRESP3[OrNull[Dbl]]

  final def zcard(key: Key): SingleRO[Option[PosInt]] = Protocol("ZCARD", key *: EmptyTuple).asReadOnly(using zeroIsNone)

  final def zcount(key: Key, range: ScoreRange): SingleRO[NonNegInt] =
    Protocol("ZCOUNT", key *: range.min *: range.max *: EmptyTuple).asReadOnly[Num, NonNegInt]

  final def zdiff[A: Read[Bulk, _]](keys: TwoOrMoreKeys): SingleRO[Seq[A]] =
    Protocol("ZDIFF", keys.value.length *: keys.value *: EmptyTuple).asReadOnly[Arr.Of[Bulk], Seq[A]]
  final def zdiff[A: Read[Bulk, _]](key1: Key, key2: Key, keys: Key*): SingleRO[Seq[A]] =
    zdiff[A](TwoOrMoreKeys.unsafeFrom(key1 :: key2 :: keys.toList))
  final def zdiffwithscores[A: Read[Bulk, _]](keys: TwoOrMoreKeys): Single[Seq[(A, Double)]] =
    Protocol("ZDIFF", keys.value.length *: keys.value *: "WITHSCORES" *: EmptyTuple)
      .as[Arr.OfPairs[Bulk, Bulk], Seq[(A, Double)]]
      .whenRESP3[Scored3]
  final def zdiffwithscores[A: Read[Bulk, _]](key1: Key, key2: Key, keys: Key*): Single[Seq[(A, Double)]] =
    zdiffwithscores[A](TwoOrMoreKeys.unsafeFrom(key1 :: key2 :: keys.toList))

  final def zdiffstore(keys: TwoOrMoreKeys, destinationKey: Key): Single[NonNegInt] =
    Protocol("ZDIFFSTORE", destinationKey *: keys.value.length *: keys.value *: EmptyTuple).as[Num, NonNegInt]

  final def zincrby[A: Show](key: Key, member: A, increment: ValidDouble): Single[Double] =
    Protocol("ZINCRBY", key *: increment *: member *: EmptyTuple).as[Bulk, Double].whenRESP3[Dbl]

  final def zinter[A: Read[Bulk, _]](keys: TwoOrMoreKeys): SingleRO[Seq[A]] =
    Protocol("ZINTER", keys.value.length *: keys.value *: EmptyTuple).asReadOnly[Arr.Of[Bulk], Seq[A]]
  final def zinter[A: Read[Bulk, _]](key1: Key, key2: Key, keys: Key*): SingleRO[Seq[A]] =
    zinter[A](TwoOrMoreKeys.unsafeFrom(key1 :: key2 :: keys.toList))
  final def zinter[A: Read[Bulk, _]](keys: TwoOrMoreKeys, aggregate: Aggregate): SingleRO[Seq[A]] =
    Protocol("ZINTER", keys.value.length *: keys.value *: "AGGREGATE" *: aggregate *: EmptyTuple).asReadOnly[Arr.Of[Bulk], Seq[A]]

  final def zinterweighted[A: Read[Bulk, _]](weightedKeys: TwoOrMoreWeightedKeys): Single[Seq[A]] = {
    val (keys, weights) = weightedKeys.value.unzip
    Protocol("ZINTER", keys.length *: keys *: "WEIGHTS" *: weights *: EmptyTuple).as[Arr.Of[Bulk], Seq[A]]
  }
  final def zinterweighted[A: Read[Bulk, _]](weightedKeys: TwoOrMoreWeightedKeys, aggregate: Aggregate): Single[Seq[A]] = {
    val (keys, weights) = weightedKeys.value.unzip
    Protocol("ZINTER", keys.length *: keys *: "WEIGHTS" *: weights *: "AGGREGATE" *: aggregate *: EmptyTuple).as[Arr.Of[Bulk], Seq[A]]
  }

  final def zinterwithscores[A: Read[Bulk, _]](keys: TwoOrMoreKeys): Single[Seq[(A, Double)]] =
    Protocol("ZINTER", keys.value.length *: keys.value *: "WITHSCORES" *: EmptyTuple)
      .as[Arr.OfPairs[Bulk, Bulk], Seq[(A, Double)]]
      .whenRESP3(using combinedRESP3[A])
  final def zinterwithscores[A: Read[Bulk, _]](key1: Key, key2: Key, keys: Key*): Single[Seq[(A, Double)]] =
    zinterwithscores[A](TwoOrMoreKeys.unsafeFrom(key1 :: key2 :: keys.toList))
  final def zinterwithscores[A: Read[Bulk, _]](keys: TwoOrMoreKeys, aggregate: Aggregate): Single[Seq[(A, Double)]] =
    Protocol("ZINTER", keys.value.length *: keys.value *: "AGGREGATE" *: aggregate *: "WITHSCORES" *: EmptyTuple)
      .as[Arr.OfPairs[Bulk, Bulk], Seq[(A, Double)]]
      .whenRESP3(using combinedRESP3[A])

  final def zinterweightedwithscores[A: Read[Bulk, _]](weightedKeys: TwoOrMoreWeightedKeys): Single[Seq[(A, Double)]] = {
    val (keys, weights) = weightedKeys.value.unzip
    Protocol("ZINTER", keys.length *: keys *: "WEIGHTS" *: weights *: "WITHSCORES" *: EmptyTuple)
      .as[Arr.OfPairs[Bulk, Bulk], Seq[(A, Double)]]
      .whenRESP3(using combinedRESP3[A])
  }
  final def zinterweightedwithscores[A: Read[Bulk, _]](
      weightedKeys: TwoOrMoreWeightedKeys,
      aggregate: Aggregate
  ): Single[Seq[(A, Double)]] = {
    val (keys, weights) = weightedKeys.value.unzip
    Protocol("ZINTER", keys.length *: keys *: "WEIGHTS" *: weights *: "AGGREGATE" *: aggregate *: "WITHSCORES" *: EmptyTuple)
      .as[Arr.OfPairs[Bulk, Bulk], Seq[(A, Double)]]
      .whenRESP3(using combinedRESP3[A])
  }

  final def zinterstore(keys: TwoOrMoreKeys, destinationKey: Key): Single[NonNegInt] =
    Protocol("ZINTERSTORE", destinationKey *: keys.value.length *: keys.value *: EmptyTuple).as[Num, NonNegInt]

  final def zinterstoreweighted(weightedKeys: TwoOrMoreWeightedKeys, destinationKey: Key): Single[NonNegInt] = {
    val (keys, weights) = weightedKeys.value.unzip
    Protocol("ZINTERSTORE", destinationKey *: keys.length *: keys *: "WEIGHTS" *: weights *: EmptyTuple).as[Num, NonNegInt]
  }

  final def zinterstore(keys: TwoOrMoreKeys, destinationKey: Key, aggregate: Aggregate): Single[NonNegInt] =
    Protocol("ZINTERSTORE", destinationKey *: keys.value.length *: keys.value *: "AGGREGATE" *: aggregate *: EmptyTuple).as[Num, NonNegInt]

  final def zinterstoreweighted(weightedKeys: TwoOrMoreWeightedKeys, destinationKey: Key, aggregate: Aggregate): Single[NonNegInt] = {
    val (keys, weights) = weightedKeys.value.unzip
    Protocol("ZINTERSTORE", destinationKey *: keys.length *: keys *: "WEIGHTS" *: weights *: "AGGREGATE" *: aggregate *: EmptyTuple)
      .as[Num, NonNegInt]
  }

  final def zlexcount(key: Key, range: LexRange): SingleRO[NonNegInt] =
    Protocol("ZLEXCOUNT", key *: range.min *: range.max *: EmptyTuple).asReadOnly[Num, NonNegInt]

  final def zmscore[A: Show](key: Key, members: OneOrMore[A]): SingleRO[Seq[Option[Double]]] =
    Protocol("ZMSCORE", key *: members.value *: EmptyTuple)
      .asReadOnly[Arr.Of[OrNullBulk[Bulk]], Seq[Option[Double]]]
      .whenRESP3[Arr.Of[OrNull[Dbl]]]
  final def zmscore[A: Show](key: Key, member: A, members: A*): SingleRO[Seq[Option[Double]]] =
    zmscore(key, OneOrMore.unsafeFrom(member :: members.toList))

  final def zpopmax[A: Read[Bulk, _]](key: Key): Single[Option[(A, Double)]] =
    Protocol("ZPOPMAX", key).as(using firstScored[A]).whenRESP3(using firstScoredRESP3[A])
  final def zpopmax[A: Read[Bulk, _]](key: Key, count: PosInt): Single[Seq[(A, Double)]] =
    Protocol("ZPOPMAX", key *: count *: EmptyTuple).as[Arr.OfPairs[Bulk, Bulk], Seq[(A, Double)]].whenRESP3[Scored3]

  final def zpopmin[A: Read[Bulk, _]](key: Key): Single[Option[(A, Double)]] =
    Protocol("ZPOPMIN", key).as(using firstScored[A]).whenRESP3(using firstScoredRESP3[A])
  final def zpopmin[A: Read[Bulk, _]](key: Key, count: PosInt): Single[Seq[(A, Double)]] =
    Protocol("ZPOPMIN", key *: count *: EmptyTuple).as[Arr.OfPairs[Bulk, Bulk], Seq[(A, Double)]].whenRESP3[Scored3]

  final def zrandmember[A: Read[Bulk, _]](key: Key): SingleRO[Option[A]] =
    Protocol("ZRANDMEMBER", key).asReadOnly(using randomMemberRESP2[A]).whenRESP3(using randomMemberRESP3[A])
  final def zrandmembers[A: Read[Bulk, _]](key: Key, count: NonZeroInt): Single[Seq[A]] =
    Protocol("ZRANDMEMBER", key *: count *: EmptyTuple).as[Arr.Of[Bulk], Seq[A]]
  final def zrandmemberswithscores[A: Read[Bulk, _]](key: Key, count: NonZeroInt): Single[Seq[(A, Double)]] =
    Protocol("ZRANDMEMBER", key *: count *: "WITHSCORES" *: EmptyTuple).as[Arr.OfPairs[Bulk, Bulk], Seq[(A, Double)]].whenRESP3[Scored3]

  final def zrange[A: Read[Bulk, _]](key: Key, start: Index, stop: Index): SingleRO[Seq[A]] =
    Protocol("ZRANGE", key *: start *: stop *: EmptyTuple).asReadOnly[Arr.Of[Bulk], Seq[A]]
  final def zrangewithscores[A: Read[Bulk, _]](key: Key, start: Index, stop: Index): Single[Seq[(A, Double)]] =
    Protocol("ZRANGE", key *: start *: stop *: "WITHSCORES" *: EmptyTuple).as[Arr.OfPairs[Bulk, Bulk], Seq[(A, Double)]].whenRESP3[Scored3]

  /** The members in a range of scores or of names, in the one command that does what ZRANGEBYSCORE and ZRANGEBYLEX do. Scores of a range of
    * names aren't something a server can reply with
    */
  final def zrange[A: Read[Bulk, _]](key: Key, range: ScoreRange): SingleRO[Seq[A]] =
    Protocol("ZRANGE", key *: range.min *: range.max *: "BYSCORE" *: EmptyTuple).asReadOnly[Arr.Of[Bulk], Seq[A]]
  final def zrange[A: Read[Bulk, _]](key: Key, range: ScoreRange, offset: NonNegLong, count: PosLong): SingleRO[Seq[A]] =
    Protocol("ZRANGE", key *: range.min *: range.max *: "BYSCORE" *: "LIMIT" *: offset *: count *: EmptyTuple)
      .asReadOnly[Arr.Of[Bulk], Seq[A]]
  final def zrange[A: Read[Bulk, _]](key: Key, range: LexRange): SingleRO[Seq[A]] =
    Protocol("ZRANGE", key *: range.min *: range.max *: "BYLEX" *: EmptyTuple).asReadOnly[Arr.Of[Bulk], Seq[A]]
  final def zrange[A: Read[Bulk, _]](key: Key, range: LexRange, offset: NonNegLong, count: PosLong): SingleRO[Seq[A]] =
    Protocol("ZRANGE", key *: range.min *: range.max *: "BYLEX" *: "LIMIT" *: offset *: count *: EmptyTuple)
      .asReadOnly[Arr.Of[Bulk], Seq[A]]
  final def zrangewithscores[A: Read[Bulk, _]](key: Key, range: ScoreRange): Single[Seq[(A, Double)]] =
    Protocol("ZRANGE", key *: range.min *: range.max *: "BYSCORE" *: "WITHSCORES" *: EmptyTuple)
      .as[Arr.OfPairs[Bulk, Bulk], Seq[(A, Double)]]
      .whenRESP3[Scored3]
  final def zrangewithscores[A: Read[Bulk, _]](
      key: Key,
      range: ScoreRange,
      offset: NonNegLong,
      count: PosLong
  ): Single[Seq[(A, Double)]] =
    Protocol("ZRANGE", key *: range.min *: range.max *: "BYSCORE" *: "LIMIT" *: offset *: count *: "WITHSCORES" *: EmptyTuple)
      .as[Arr.OfPairs[Bulk, Bulk], Seq[(A, Double)]]
      .whenRESP3[Scored3]

  /** ZRANGE in reverse order, in the one command that does what ZREVRANGEBYSCORE and ZREVRANGEBYLEX do */
  final def zrevrange[A: Read[Bulk, _]](key: Key, range: ScoreRange): SingleRO[Seq[A]] =
    Protocol("ZRANGE", key *: range.max *: range.min *: "BYSCORE" *: "REV" *: EmptyTuple).asReadOnly[Arr.Of[Bulk], Seq[A]]
  final def zrevrange[A: Read[Bulk, _]](key: Key, range: ScoreRange, offset: NonNegLong, count: PosLong): SingleRO[Seq[A]] =
    Protocol("ZRANGE", key *: range.max *: range.min *: "BYSCORE" *: "REV" *: "LIMIT" *: offset *: count *: EmptyTuple)
      .asReadOnly[Arr.Of[Bulk], Seq[A]]
  final def zrevrange[A: Read[Bulk, _]](key: Key, range: LexRange): SingleRO[Seq[A]] =
    Protocol("ZRANGE", key *: range.max *: range.min *: "BYLEX" *: "REV" *: EmptyTuple).asReadOnly[Arr.Of[Bulk], Seq[A]]
  final def zrevrange[A: Read[Bulk, _]](key: Key, range: LexRange, offset: NonNegLong, count: PosLong): SingleRO[Seq[A]] =
    Protocol("ZRANGE", key *: range.max *: range.min *: "BYLEX" *: "REV" *: "LIMIT" *: offset *: count *: EmptyTuple)
      .asReadOnly[Arr.Of[Bulk], Seq[A]]
  final def zrevrangewithscores[A: Read[Bulk, _]](key: Key, range: ScoreRange): Single[Seq[(A, Double)]] =
    Protocol("ZRANGE", key *: range.max *: range.min *: "BYSCORE" *: "REV" *: "WITHSCORES" *: EmptyTuple)
      .as[Arr.OfPairs[Bulk, Bulk], Seq[(A, Double)]]
      .whenRESP3[Scored3]
  final def zrevrangewithscores[A: Read[Bulk, _]](
      key: Key,
      range: ScoreRange,
      offset: NonNegLong,
      count: PosLong
  ): Single[Seq[(A, Double)]] =
    Protocol("ZRANGE", key *: range.max *: range.min *: "BYSCORE" *: "REV" *: "LIMIT" *: offset *: count *: "WITHSCORES" *: EmptyTuple)
      .as[Arr.OfPairs[Bulk, Bulk], Seq[(A, Double)]]
      .whenRESP3[Scored3]

  final def zrangebylex[A: Read[Bulk, _]](key: Key, range: LexRange): SingleRO[Seq[A]] =
    Protocol("ZRANGEBYLEX", key *: range.min *: range.max *: EmptyTuple).asReadOnly[Arr.Of[Bulk], Seq[A]]

  final def zrangebylex[A: Read[Bulk, _]](key: Key, range: LexRange, offset: NonNegLong, count: PosLong): SingleRO[Seq[A]] =
    Protocol("ZRANGEBYLEX", key *: range.min *: range.max *: "LIMIT" *: offset *: count *: EmptyTuple).asReadOnly[Arr.Of[Bulk], Seq[A]]

  final def zrangebyscore[A: Read[Bulk, _]](key: Key, range: ScoreRange): SingleRO[Seq[A]] =
    Protocol("ZRANGEBYSCORE", key *: range.min *: range.max *: EmptyTuple).asReadOnly[Arr.Of[Bulk], Seq[A]]
  final def zrangebyscore[A: Read[Bulk, _]](key: Key, range: ScoreRange, offset: NonNegLong, count: PosLong): SingleRO[Seq[A]] =
    Protocol("ZRANGEBYSCORE", key *: range.min *: range.max *: "LIMIT" *: offset *: count *: EmptyTuple).asReadOnly[Arr.Of[Bulk], Seq[A]]

  final def zrangebyscorewithscores[A: Read[Bulk, _]](key: Key, range: ScoreRange): Single[Seq[(A, Double)]] =
    Protocol("ZRANGEBYSCORE", key *: range.min *: range.max *: "WITHSCORES" *: EmptyTuple)
      .as[Arr.OfPairs[Bulk, Bulk], Seq[(A, Double)]]
      .whenRESP3[Scored3]
  final def zrangebyscorewithscores[A: Read[Bulk, _]](
      key: Key,
      range: ScoreRange,
      offset: NonNegLong,
      count: PosLong
  ): Single[Seq[(A, Double)]] =
    Protocol("ZRANGEBYSCORE", key *: range.min *: range.max *: "WITHSCORES" *: "LIMIT" *: offset *: count *: EmptyTuple)
      .as[Arr.OfPairs[Bulk, Bulk], Seq[(A, Double)]]
      .whenRESP3[Scored3]

  final def zrangestore(source: Key, destination: Key, start: Index, stop: Index): Single[NonNegInt] =
    Protocol("ZRANGESTORE", destination *: source *: start *: stop *: EmptyTuple).as[Num, NonNegInt]
  final def zrangestore(source: Key, destination: Key, range: ScoreRange): Single[NonNegInt] =
    Protocol("ZRANGESTORE", destination *: source *: range.min *: range.max *: "BYSCORE" *: EmptyTuple).as[Num, NonNegInt]
  final def zrangestore(source: Key, destination: Key, range: ScoreRange, offset: NonNegLong, count: PosLong): Single[NonNegInt] =
    Protocol("ZRANGESTORE", destination *: source *: range.min *: range.max *: "BYSCORE" *: "LIMIT" *: offset *: count *: EmptyTuple)
      .as[Num, NonNegInt]
  final def zrangestore(source: Key, destination: Key, range: LexRange): Single[NonNegInt] =
    Protocol("ZRANGESTORE", destination *: source *: range.min *: range.max *: "BYLEX" *: EmptyTuple).as[Num, NonNegInt]
  final def zrangestore(source: Key, destination: Key, range: LexRange, offset: NonNegLong, count: PosLong): Single[NonNegInt] =
    Protocol("ZRANGESTORE", destination *: source *: range.min *: range.max *: "BYLEX" *: "LIMIT" *: offset *: count *: EmptyTuple)
      .as[Num, NonNegInt]

  final def zrank(key: Key, member: Key): SingleRO[Option[NonNegInt]] =
    Protocol("ZRANK", key :: member :: Nil).asReadOnly[OrNullBulk[Num], Option[NonNegInt]].whenRESP3[OrNull[Num]]

  final def zrem[A: Show](key: Key, members: OneOrMore[A]): Single[NonNegInt] =
    Protocol("ZREM", key *: members.value *: EmptyTuple).as[Num, NonNegInt]

  final def zremrangebylex(key: Key, range: LexRange): Single[NonNegInt] =
    Protocol("ZREMRANGEBYLEX", key *: range.min *: range.max *: EmptyTuple).as[Num, NonNegInt]

  final def zremrangebyrank(key: Key, start: Index, stop: Index): Single[NonNegInt] =
    Protocol("ZREMRANGEBYRANK", key *: start *: stop *: EmptyTuple).as[Num, NonNegInt]

  final def zremrangebyscore(key: Key, range: ScoreRange): Single[NonNegInt] =
    Protocol("ZREMRANGEBYSCORE", key *: range.min *: range.max *: EmptyTuple).as[Num, NonNegInt]

  final def zrevrange[A: Read[Bulk, _]](key: Key, start: Index, stop: Index): SingleRO[Seq[A]] =
    Protocol("ZREVRANGE", key *: start *: stop *: EmptyTuple).asReadOnly[Arr.Of[Bulk], Seq[A]]
  final def zrevrangewithscores[A: Read[Bulk, _]](key: Key, start: Index, stop: Index): Single[Seq[(A, Double)]] =
    Protocol("ZREVRANGE", key *: start *: stop *: "WITHSCORES" *: EmptyTuple)
      .as[Arr.OfPairs[Bulk, Bulk], Seq[(A, Double)]]
      .whenRESP3[Scored3]

  final def zrevrangebylex[A: Read[Bulk, _]](key: Key, range: LexRange): SingleRO[Seq[A]] =
    Protocol("ZREVRANGEBYLEX", key *: range.max *: range.min *: EmptyTuple).asReadOnly[Arr.Of[Bulk], Seq[A]]

  final def zrevrangebylex[A: Read[Bulk, _]](key: Key, range: LexRange, offset: NonNegLong, count: PosLong): SingleRO[Seq[A]] =
    Protocol("ZREVRANGEBYLEX", key *: range.max *: range.min *: "LIMIT" *: offset *: count *: EmptyTuple).asReadOnly[Arr.Of[Bulk], Seq[A]]

  final def zrevrangebyscore[A: Read[Bulk, _]](key: Key, range: ScoreRange): SingleRO[Seq[A]] =
    Protocol("ZREVRANGEBYSCORE", key *: range.max *: range.min *: EmptyTuple).asReadOnly[Arr.Of[Bulk], Seq[A]]
  final def zrevrangebyscore[A: Read[Bulk, _]](key: Key, range: ScoreRange, offset: NonNegLong, count: PosLong): SingleRO[Seq[A]] =
    Protocol("ZREVRANGEBYSCORE", key *: range.max *: range.min *: "LIMIT" *: offset *: count *: EmptyTuple).asReadOnly[Arr.Of[Bulk], Seq[A]]

  final def zrevrangebyscorewithscores[A: Read[Bulk, _]](key: Key, range: ScoreRange): Single[Seq[(A, Double)]] =
    Protocol("ZREVRANGEBYSCORE", key *: range.max *: range.min *: "WITHSCORES" *: EmptyTuple)
      .as[Arr.OfPairs[Bulk, Bulk], Seq[(A, Double)]]
      .whenRESP3[Scored3]
  final def zrevrangebyscorewithscores[A: Read[Bulk, _]](
      key: Key,
      range: ScoreRange,
      offset: NonNegLong,
      count: PosLong
  ): Single[Seq[(A, Double)]] =
    Protocol("ZREVRANGEBYSCORE", key *: range.max *: range.min *: "WITHSCORES" *: "LIMIT" *: offset *: count *: EmptyTuple)
      .as[Arr.OfPairs[Bulk, Bulk], Seq[(A, Double)]]
      .whenRESP3[Scored3]

  final def zrevrangestore(source: Key, destination: Key, start: Index, stop: Index): Single[NonNegInt] =
    Protocol("ZRANGESTORE", destination *: source *: start *: stop *: "REV" *: EmptyTuple).as[Num, NonNegInt]
  final def zrevrangestore(source: Key, destination: Key, range: ScoreRange): Single[NonNegInt] =
    Protocol("ZRANGESTORE", destination *: source *: range.max *: range.min *: "BYSCORE" *: "REV" *: EmptyTuple).as[Num, NonNegInt]
  final def zrevrangestore(source: Key, destination: Key, range: ScoreRange, offset: NonNegLong, count: PosLong): Single[NonNegInt] =
    Protocol(
      "ZRANGESTORE",
      destination *: source *: range.max *: range.min *: "BYSCORE" *: "REV" *: "LIMIT" *: offset *: count *: EmptyTuple
    )
      .as[Num, NonNegInt]
  final def zrevrangestore(source: Key, destination: Key, range: LexRange): Single[NonNegInt] =
    Protocol("ZRANGESTORE", destination *: source *: range.max *: range.min *: "BYLEX" *: "REV" *: EmptyTuple).as[Num, NonNegInt]
  final def zrevrangestore(source: Key, destination: Key, range: LexRange, offset: NonNegLong, count: PosLong): Single[NonNegInt] =
    Protocol("ZRANGESTORE", destination *: source *: range.max *: range.min *: "BYLEX" *: "REV" *: "LIMIT" *: offset *: count *: EmptyTuple)
      .as[Num, NonNegInt]

  final def zrevrank(key: Key, member: Key): SingleRO[Option[NonNegInt]] =
    Protocol("ZREVRANK", key *: member *: EmptyTuple).asReadOnly[OrNullBulk[Num], Option[NonNegInt]].whenRESP3[OrNull[Num]]

  final def zscan[A: Read[Bulk, _]](key: Key, cursor: Cursor): SingleRO[Scan[(A, Double)]] =
    Protocol("ZSCAN", key *: cursor *: EmptyTuple).asReadOnly[ScanOf[Arr.OfPairs[Bulk, Bulk]], Scan[(A, Double)]]
  final def zscan[A: Read[Bulk, _]](key: Key, cursor: Cursor, pattern: GlobPattern): SingleRO[Scan[(A, Double)]] =
    Protocol("ZSCAN", key *: cursor *: "MATCH" *: pattern *: EmptyTuple).asReadOnly[ScanOf[Arr.OfPairs[Bulk, Bulk]], Scan[(A, Double)]]
  final def zscan[A: Read[Bulk, _]](key: Key, cursor: Cursor, count: PosInt): SingleRO[Scan[(A, Double)]] =
    Protocol("ZSCAN", key *: cursor *: "COUNT" *: count *: EmptyTuple).asReadOnly[ScanOf[Arr.OfPairs[Bulk, Bulk]], Scan[(A, Double)]]
  final def zscan[A: Read[Bulk, _]](key: Key, cursor: Cursor, pattern: GlobPattern, count: PosInt): SingleRO[Scan[(A, Double)]] =
    Protocol("ZSCAN", key *: cursor *: "MATCH" *: pattern *: "COUNT" *: count *: EmptyTuple)
      .asReadOnly[ScanOf[Arr.OfPairs[Bulk, Bulk]], Scan[(A, Double)]]

  /** ZSCAN from cursor 0 until the server is done, as a [[Loop]]. A member may come more than once */
  final def zscanAll[A: Read[Bulk, _]](key: Key): Loop[(A, Double)] = Loop.cursor(zscan[A](key, _))(scanned[(A, Double)])
  final def zscanAll[A: Read[Bulk, _]](key: Key, pattern: GlobPattern): Loop[(A, Double)] =
    Loop.cursor(zscan[A](key, _, pattern))(scanned[(A, Double)])
  final def zscanAll[A: Read[Bulk, _]](key: Key, count: PosInt): Loop[(A, Double)] =
    Loop.cursor(zscan[A](key, _, count))(scanned[(A, Double)])
  final def zscanAll[A: Read[Bulk, _]](key: Key, pattern: GlobPattern, count: PosInt): Loop[(A, Double)] =
    Loop.cursor(zscan[A](key, _, pattern, count))(scanned[(A, Double)])

  final def zscore[A: Show](key: Key, member: A): SingleRO[Option[Double]] =
    Protocol("ZSCORE", key *: member *: EmptyTuple).asReadOnly[OrNullBulk[Bulk], Option[Double]].whenRESP3[OrNull[Dbl]]

  final def zunion[A: Read[Bulk, _]](keys: TwoOrMoreKeys): SingleRO[Seq[A]] =
    Protocol("ZUNION", keys.value.length *: keys.value *: EmptyTuple).asReadOnly[Arr.Of[Bulk], Seq[A]]
  final def zunion[A: Read[Bulk, _]](key1: Key, key2: Key, keys: Key*): SingleRO[Seq[A]] =
    zunion[A](TwoOrMoreKeys.unsafeFrom(key1 :: key2 :: keys.toList))
  final def zunion[A: Read[Bulk, _]](keys: TwoOrMoreKeys, aggregate: Aggregate): SingleRO[Seq[A]] =
    Protocol("ZUNION", keys.value.length *: keys.value *: "AGGREGATE" *: aggregate *: EmptyTuple).asReadOnly[Arr.Of[Bulk], Seq[A]]

  final def zunionweighted[A: Read[Bulk, _]](weightedKeys: TwoOrMoreWeightedKeys): Single[Seq[A]] = {
    val (keys, weights) = weightedKeys.value.unzip
    Protocol("ZUNION", keys.length *: keys *: "WEIGHTS" *: weights *: EmptyTuple).as[Arr.Of[Bulk], Seq[A]]
  }
  final def zunionweighted[A: Read[Bulk, _]](weightedKeys: TwoOrMoreWeightedKeys, aggregate: Aggregate): Single[Seq[A]] = {
    val (keys, weights) = weightedKeys.value.unzip
    Protocol("ZUNION", keys.length *: keys *: "WEIGHTS" *: weights *: "AGGREGATE" *: aggregate *: EmptyTuple).as[Arr.Of[Bulk], Seq[A]]
  }

  final def zunionwithscores[A: Read[Bulk, _]](keys: TwoOrMoreKeys): Single[Seq[(A, Double)]] =
    Protocol("ZUNION", keys.value.length *: keys.value *: "WITHSCORES" *: EmptyTuple)
      .as[Arr.OfPairs[Bulk, Bulk], Seq[(A, Double)]]
      .whenRESP3(using combinedRESP3[A])
  final def zunionwithscores[A: Read[Bulk, _]](key1: Key, key2: Key, keys: Key*): Single[Seq[(A, Double)]] =
    zunionwithscores[A](TwoOrMoreKeys.unsafeFrom(key1 :: key2 :: keys.toList))
  final def zunionwithscores[A: Read[Bulk, _]](keys: TwoOrMoreKeys, aggregate: Aggregate): Single[Seq[(A, Double)]] =
    Protocol("ZUNION", keys.value.length *: keys.value *: "AGGREGATE" *: aggregate *: "WITHSCORES" *: EmptyTuple)
      .as[Arr.OfPairs[Bulk, Bulk], Seq[(A, Double)]]
      .whenRESP3(using combinedRESP3[A])

  final def zunionweightedwithscores[A: Read[Bulk, _]](weightedKeys: TwoOrMoreWeightedKeys): Single[Seq[(A, Double)]] = {
    val (keys, weights) = weightedKeys.value.unzip
    Protocol("ZUNION", keys.length *: keys *: "WEIGHTS" *: weights *: "WITHSCORES" *: EmptyTuple)
      .as[Arr.OfPairs[Bulk, Bulk], Seq[(A, Double)]]
      .whenRESP3(using combinedRESP3[A])
  }
  final def zunionweightedwithscores[A: Read[Bulk, _]](
      weightedKeys: TwoOrMoreWeightedKeys,
      aggregate: Aggregate
  ): Single[Seq[(A, Double)]] = {
    val (keys, weights) = weightedKeys.value.unzip
    Protocol("ZUNION", keys.length *: keys *: "WEIGHTS" *: weights *: "AGGREGATE" *: aggregate *: "WITHSCORES" *: EmptyTuple)
      .as[Arr.OfPairs[Bulk, Bulk], Seq[(A, Double)]]
      .whenRESP3(using combinedRESP3[A])
  }

  final def zunionstore(keys: TwoOrMoreKeys, destinationKey: Key): Single[NonNegInt] =
    Protocol("ZUNIONSTORE", destinationKey *: keys.value.length *: keys.value *: EmptyTuple).as[Num, NonNegInt]

  final def zunionstoreweighted(weightedKeys: TwoOrMoreWeightedKeys, destinationKey: Key): Single[NonNegInt] = {
    val (keys, weights) = weightedKeys.value.unzip
    Protocol("ZUNIONSTORE", destinationKey *: keys.length *: keys *: "WEIGHTS" *: weights *: EmptyTuple).as[Num, NonNegInt]
  }

  final def zunionstore(keys: TwoOrMoreKeys, destinationKey: Key, aggregate: Aggregate): Single[NonNegInt] =
    Protocol("ZUNIONSTORE", destinationKey *: keys.value.length *: keys.value *: "AGGREGATE" *: aggregate *: EmptyTuple).as[Num, NonNegInt]

  final def zunionstoreweighted(weightedKeys: TwoOrMoreWeightedKeys, destinationKey: Key, aggregate: Aggregate): Single[NonNegInt] = {
    val (keys, weights) = weightedKeys.value.unzip
    Protocol("ZUNIONSTORE", destinationKey *: keys.length *: keys *: "WEIGHTS" *: weights *: "AGGREGATE" *: aggregate *: EmptyTuple)
      .as[Num, NonNegInt]
  }
}

/** ZINTERCARD: Redis 7.0 */
/** ZRANDMEMBER of one as Dragonfly replies, in an array, and ZINTER and ZUNION with scores, and ZPOPMAX and ZPOPMIN of one, as it replies
  * under RESP3
  */
trait SortedSetDragonflyP extends SortedSetBaseP {
  override protected def randomMemberRESP2[A: Read[Bulk, _]]: RESPRead.Aux[RESP, Option[A]] = {
    implicit val member: Read[Arr.AsTuple[Bulk *: EmptyTuple], A] = SortedSetP.memberInArray[A]
    RESPRead.anyReply(RESPRead[OrNullBulk[Arr.AsTuple[Bulk *: EmptyTuple]], Option[A]])
  }
  override protected def randomMemberRESP3[A: Read[Bulk, _]]: RESPRead.Aux[RESP, Option[A]] = {
    implicit val member: Read[Arr.AsTuple[Bulk *: EmptyTuple], A] = SortedSetP.memberInArray[A]
    RESPRead.anyReply(RESPRead[OrNull[Arr.AsTuple[Bulk *: EmptyTuple]], Option[A]])
  }
  override protected def combinedRESP3[A: Read[Bulk, _]]: RESPRead.Aux[RESP, Seq[(A, Double)]] =
    RESPRead.anyReply(RESPRead[SortedSetP.ScoredFlat3, Seq[(A, Double)]])
  override protected def firstScoredRESP3[A: Read[Bulk, _]]: RESPRead.Aux[RESP, Option[(A, Double)]] =
    RESPRead.anyReply(RESPRead.instance(Read[SortedSetP.Scored3, Seq[(A, Double)]].map(_.headOption)))
}

trait SortedSetInterCardP extends Features {
  override private[laserdisc] def supported: List[String] = super.supported ++ List("ZINTERCARD: LIMIT")

  final def zintercard(keys: TwoOrMoreKeys): SingleRO[NonNegInt] =
    Protocol("ZINTERCARD", keys.value.length *: keys.value *: EmptyTuple).asReadOnly[Num, NonNegInt]
  final def zintercard(key1: Key, key2: Key, keys: Key*): SingleRO[NonNegInt] =
    zintercard(TwoOrMoreKeys.unsafeFrom(key1 :: key2 :: keys.toList))
  final def zintercard(keys: TwoOrMoreKeys, limit: PosInt): SingleRO[NonNegInt] =
    Protocol("ZINTERCARD", keys.value.length *: keys.value *: "LIMIT" *: limit *: EmptyTuple).asReadOnly[Num, NonNegInt]
}

/** ZMPOP: Redis 7.0 */
trait SortedSetMPopP extends Features {
  import SortedSetP.{Pop, keyedScoredSeq, keyedScoredSeqRESP3}

  override private[laserdisc] def supported: List[String] = super.supported ++ List("ZMPOP: COUNT MAX MIN")

  final def zmpop[A: Read[Bulk, _]](keys: OneOrMoreKeys, pop: Pop): Single[Option[KV[Seq[(A, Double)]]]] =
    Protocol("ZMPOP", keys.value.length *: keys.value *: pop *: EmptyTuple)
      .as(using keyedScoredSeq[A])
      .whenRESP3(using keyedScoredSeqRESP3[A])
  final def zmpop[A: Read[Bulk, _]](keys: OneOrMoreKeys, pop: Pop, count: PosInt): Single[Option[KV[Seq[(A, Double)]]]] =
    Protocol("ZMPOP", keys.value.length *: keys.value *: pop *: "COUNT" *: count *: EmptyTuple)
      .as(using keyedScoredSeq[A])
      .whenRESP3(using keyedScoredSeqRESP3[A])
}

/** ZRANK and ZREVRANK with WITHSCORE: Redis 7.2 */
trait SortedSetRankWithScoreP extends Features {
  import SortedSetP.{rankWithScore, rankWithScoreRESP3}

  override private[laserdisc] def supported: List[String] = super.supported ++ List("ZRANK: WITHSCORE", "ZREVRANK: WITHSCORE")

  final def zrankwithscore[A: Show](key: Key, member: A): Single[Option[(NonNegInt, Double)]] =
    Protocol("ZRANK", key *: member *: "WITHSCORE" *: EmptyTuple).as(using rankWithScore).whenRESP3(using rankWithScoreRESP3)

  final def zrevrankwithscore[A: Show](key: Key, member: A): Single[Option[(NonNegInt, Double)]] =
    Protocol("ZREVRANK", key *: member *: "WITHSCORE" *: EmptyTuple).as(using rankWithScore).whenRESP3(using rankWithScoreRESP3)
}

/** ZSCAN with NOSCORES: Valkey 8.0 */
trait SortedSetScanNoScoresP extends Features {
  override private[laserdisc] def supported: List[String] = super.supported ++ List("ZSCAN: NOSCORES")

  final def zscannoscores[A: Read[Bulk, _]](key: Key, cursor: Cursor): Single[Scan[A]] =
    Protocol("ZSCAN", key *: cursor *: "NOSCORES" *: EmptyTuple).as[ScanOf[Arr.Of[Bulk]], Scan[A]]
  final def zscannoscores[A: Read[Bulk, _]](key: Key, cursor: Cursor, pattern: GlobPattern): Single[Scan[A]] =
    Protocol("ZSCAN", key *: cursor *: "MATCH" *: pattern *: "NOSCORES" *: EmptyTuple).as[ScanOf[Arr.Of[Bulk]], Scan[A]]
  final def zscannoscores[A: Read[Bulk, _]](key: Key, cursor: Cursor, count: PosInt): Single[Scan[A]] =
    Protocol("ZSCAN", key *: cursor *: "COUNT" *: count *: "NOSCORES" *: EmptyTuple).as[ScanOf[Arr.Of[Bulk]], Scan[A]]
  final def zscannoscores[A: Read[Bulk, _]](key: Key, cursor: Cursor, pattern: GlobPattern, count: PosInt): Single[Scan[A]] =
    Protocol("ZSCAN", key *: cursor *: "MATCH" *: pattern *: "COUNT" *: count *: "NOSCORES" *: EmptyTuple).as[ScanOf[Arr.Of[Bulk]], Scan[A]]

  /** ZSCAN with NOSCORES from cursor 0 until the server is done, as a [[Loop]]. A member may come more than once */
  final def zscannoscoresAll[A: Read[Bulk, _]](key: Key): Loop[A]                       = Loop.cursor(zscannoscores[A](key, _))(scanned[A])
  final def zscannoscoresAll[A: Read[Bulk, _]](key: Key, pattern: GlobPattern): Loop[A] =
    Loop.cursor(zscannoscores[A](key, _, pattern))(scanned[A])
  final def zscannoscoresAll[A: Read[Bulk, _]](key: Key, count: PosInt): Loop[A] = Loop.cursor(zscannoscores[A](key, _, count))(scanned[A])
  final def zscannoscoresAll[A: Read[Bulk, _]](key: Key, pattern: GlobPattern, count: PosInt): Loop[A] =
    Loop.cursor(zscannoscores[A](key, _, pattern, count))(scanned[A])
}

/** AGGREGATE COUNT for ZINTER, ZINTERSTORE, ZUNION and ZUNIONSTORE: Redis 8.8 */
trait SortedSetAggregateCountP extends Features {
  import SortedSetP.AggregateCount

  override private[laserdisc] def supported: List[String] =
    super.supported ++ List(
      "ZINTER: AGGREGATE COUNT",
      "ZINTERSTORE: AGGREGATE COUNT",
      "ZUNION: AGGREGATE COUNT",
      "ZUNIONSTORE: AGGREGATE COUNT"
    )

  final def zinter[A: Read[Bulk, _]](keys: TwoOrMoreKeys, aggregate: AggregateCount): SingleRO[Seq[A]] =
    Protocol("ZINTER", keys.value.length *: keys.value *: "AGGREGATE" *: aggregate *: EmptyTuple).asReadOnly[Arr.Of[Bulk], Seq[A]]
  final def zinterweighted[A: Read[Bulk, _]](weightedKeys: TwoOrMoreWeightedKeys, aggregate: AggregateCount): Single[Seq[A]] = {
    val (keys, weights) = weightedKeys.value.unzip
    Protocol("ZINTER", keys.length *: keys *: "WEIGHTS" *: weights *: "AGGREGATE" *: aggregate *: EmptyTuple).as[Arr.Of[Bulk], Seq[A]]
  }
  final def zinterwithscores[A: Read[Bulk, _]](keys: TwoOrMoreKeys, aggregate: AggregateCount): Single[Seq[(A, Double)]] =
    Protocol("ZINTER", keys.value.length *: keys.value *: "AGGREGATE" *: aggregate *: "WITHSCORES" *: EmptyTuple)
      .as[Arr.OfPairs[Bulk, Bulk], Seq[(A, Double)]]
      .whenRESP3[SortedSetP.Scored3]
  final def zinterweightedwithscores[A: Read[Bulk, _]](
      weightedKeys: TwoOrMoreWeightedKeys,
      aggregate: AggregateCount
  ): Single[Seq[(A, Double)]] = {
    val (keys, weights) = weightedKeys.value.unzip
    Protocol("ZINTER", keys.length *: keys *: "WEIGHTS" *: weights *: "AGGREGATE" *: aggregate *: "WITHSCORES" *: EmptyTuple)
      .as[Arr.OfPairs[Bulk, Bulk], Seq[(A, Double)]]
      .whenRESP3[SortedSetP.Scored3]
  }

  final def zinterstore(keys: TwoOrMoreKeys, destinationKey: Key, aggregate: AggregateCount): Single[NonNegInt] =
    Protocol("ZINTERSTORE", destinationKey *: keys.value.length *: keys.value *: "AGGREGATE" *: aggregate *: EmptyTuple).as[Num, NonNegInt]
  final def zinterstoreweighted(
      weightedKeys: TwoOrMoreWeightedKeys,
      destinationKey: Key,
      aggregate: AggregateCount
  ): Single[NonNegInt] = {
    val (keys, weights) = weightedKeys.value.unzip
    Protocol("ZINTERSTORE", destinationKey *: keys.length *: keys *: "WEIGHTS" *: weights *: "AGGREGATE" *: aggregate *: EmptyTuple)
      .as[Num, NonNegInt]
  }

  final def zunion[A: Read[Bulk, _]](keys: TwoOrMoreKeys, aggregate: AggregateCount): SingleRO[Seq[A]] =
    Protocol("ZUNION", keys.value.length *: keys.value *: "AGGREGATE" *: aggregate *: EmptyTuple).asReadOnly[Arr.Of[Bulk], Seq[A]]
  final def zunionweighted[A: Read[Bulk, _]](weightedKeys: TwoOrMoreWeightedKeys, aggregate: AggregateCount): Single[Seq[A]] = {
    val (keys, weights) = weightedKeys.value.unzip
    Protocol("ZUNION", keys.length *: keys *: "WEIGHTS" *: weights *: "AGGREGATE" *: aggregate *: EmptyTuple).as[Arr.Of[Bulk], Seq[A]]
  }
  final def zunionwithscores[A: Read[Bulk, _]](keys: TwoOrMoreKeys, aggregate: AggregateCount): Single[Seq[(A, Double)]] =
    Protocol("ZUNION", keys.value.length *: keys.value *: "AGGREGATE" *: aggregate *: "WITHSCORES" *: EmptyTuple)
      .as[Arr.OfPairs[Bulk, Bulk], Seq[(A, Double)]]
      .whenRESP3[SortedSetP.Scored3]
  final def zunionweightedwithscores[A: Read[Bulk, _]](
      weightedKeys: TwoOrMoreWeightedKeys,
      aggregate: AggregateCount
  ): Single[Seq[(A, Double)]] = {
    val (keys, weights) = weightedKeys.value.unzip
    Protocol("ZUNION", keys.length *: keys *: "WEIGHTS" *: weights *: "AGGREGATE" *: aggregate *: "WITHSCORES" *: EmptyTuple)
      .as[Arr.OfPairs[Bulk, Bulk], Seq[(A, Double)]]
      .whenRESP3[SortedSetP.Scored3]
  }

  final def zunionstore(keys: TwoOrMoreKeys, destinationKey: Key, aggregate: AggregateCount): Single[NonNegInt] =
    Protocol("ZUNIONSTORE", destinationKey *: keys.value.length *: keys.value *: "AGGREGATE" *: aggregate *: EmptyTuple).as[Num, NonNegInt]
  final def zunionstoreweighted(
      weightedKeys: TwoOrMoreWeightedKeys,
      destinationKey: Key,
      aggregate: AggregateCount
  ): Single[NonNegInt] = {
    val (keys, weights) = weightedKeys.value.unzip
    Protocol("ZUNIONSTORE", destinationKey *: keys.length *: keys *: "WEIGHTS" *: weights *: "AGGREGATE" *: aggregate *: EmptyTuple)
      .as[Num, NonNegInt]
  }
}

trait SortedSetP
    extends SortedSetBaseP
    with SortedSetExtP
    with SortedSetInterCardP
    with SortedSetMPopP
    with SortedSetRankWithScoreP
    with SortedSetScanNoScoresP
    with SortedSetAggregateCountP {
  override val sortedsettypes: SortedSetP.SortedSetAggregateCountTypes & SortedSetP.SortedSetMPopTypes =
    new SortedSetP.SortedSetAggregateCountTypes with SortedSetP.SortedSetMPopTypes {}
}
