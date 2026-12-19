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

object ArrayP {

  /** The first or last index, or an index, for ARGREP's range */
  sealed trait Bound { def param: String }
  object Bound       {
    private final class Of(override final val param: String) extends Bound

    final val min: Bound             = new Of("-")
    final val max: Bound             = new Of("+")
    def at(index: NonNegLong): Bound = new Of(Show[NonNegLong].show(index))
  }

  /** REV, for ARLASTITEMS: the most recent first */
  sealed trait Rev
  object Rev extends Rev {
    implicit val revShow: Show[Rev] = Show.const("REV")
  }

  /** FULL, for ARINFO: also how the array is stored */
  sealed trait Full
  object Full extends Full {
    implicit val fullShow: Show[Full] = Show.const("FULL")
  }

  /** What ARGREP looks for: a value that's exactly this, contains this, or matches a glob pattern or a regular expression */
  sealed trait Predicate { private[protocol] def params: Seq[Bulk] }
  object Predicate       {
    private final class Of(override private[protocol] final val params: Seq[Bulk]) extends Predicate

    implicit final val predicateRESPParamWrite: RESPParamWrite[Predicate] = RESPParamWrite.instance(_.params)

    def exact[A: Show](value: A): Predicate    = new Of(RESPParamWrite.params("EXACT" *: value *: EmptyTuple))
    def matching[A: Show](value: A): Predicate = new Of(RESPParamWrite.params("MATCH" *: value *: EmptyTuple))
    def glob(pattern: GlobPattern): Predicate  = new Of(RESPParamWrite.params("GLOB" *: pattern.value *: EmptyTuple))
    def re(pattern: String): Predicate         = new Of(RESPParamWrite.params("RE" *: pattern *: EmptyTuple))
  }

  /** AND, OR, LIMIT and NOCASE, for ARGREP: match all the predicates or any of them, stop after some matches, and ignore case */
  final class GrepOptions private (combine: List[String], limit: List[String], noCase: List[String]) {
    def and: GrepOptions                     = new GrepOptions(List("AND"), limit, noCase)
    def or: GrepOptions                      = new GrepOptions(List("OR"), limit, noCase)
    def limit(matches: PosLong): GrepOptions = new GrepOptions(combine, List("LIMIT", Show[PosLong].show(matches)), noCase)
    def nocase: GrepOptions                  = new GrepOptions(combine, limit, List("NOCASE"))

    private[protocol] def params: List[String] = combine ++ limit ++ noCase
  }
  object GrepOptions {
    private final val none: GrepOptions = new GrepOptions(Nil, Nil, Nil)

    def and: GrepOptions                     = none.and
    def or: GrepOptions                      = none.or
    def limit(matches: PosLong): GrepOptions = none.limit(matches)
    def nocase: GrepOptions                  = none.nocase
  }

  /** What AROP works out, by the kind of reply: a number, the bits of whole numbers, or how many elements */
  object Op {
    final class Number private[ArrayP] (private[protocol] val param: String)
    final class Bits private[ArrayP] (private[protocol] val param: String)
    final class Count private[ArrayP] (private[protocol] val params: Seq[Bulk])

    final val sum: Number                  = new Number("SUM")
    final val min: Number                  = new Number("MIN")
    final val max: Number                  = new Number("MAX")
    final val and: Bits                    = new Bits("AND")
    final val or: Bits                     = new Bits("OR")
    final val xor: Bits                    = new Bits("XOR")
    final val used: Count                  = new Count(RESPParamWrite.params("USED"))
    def matching[A: Show](value: A): Count = new Count(RESPParamWrite.params("MATCH" *: value *: EmptyTuple))
  }

  /** ARINFO's reply: how many elements are set, the highest index plus one, the next index of ARINSERT, and how the array is stored */
  final case class Info(
      count: NonNegLong,
      length: NonNegLong,
      nextInsertIndex: NonNegLong,
      slices: NonNegLong,
      directorySize: NonNegLong,
      superDirectoryEntries: NonNegLong,
      sliceSize: NonNegLong
  )

  /** ARINFO FULL's reply: [[Info]], and how many of the slices are dense and sparse, with their averages */
  final case class FullInfo(
      info: Info,
      denseSlices: NonNegLong,
      sparseSlices: NonNegLong,
      averageDenseSize: Double,
      averageDenseFill: Double,
      averageSparseSize: Double
  )

  private final def info(f: Fields): Either[RESPDecErr, Info] =
    for {
      count    <- f.num[NonNegLong]("count")
      length   <- f.num[NonNegLong]("len")
      next     <- f.num[NonNegLong]("next-insert-index")
      slices   <- f.num[NonNegLong]("slices")
      dirSize  <- f.num[NonNegLong]("directory-size")
      superDir <- f.num[NonNegLong]("super-dir-entries")
      slice    <- f.num[NonNegLong]("slice-size")
    } yield Info(count, length, next, slices, dirSize, superDir, slice)

  private[protocol] final val infoRead: RecordRead[Info]         = Read.record("array info")(info)
  private[protocol] final val fullInfoRead: RecordRead[FullInfo] = Read.record("array info") { f =>
    for {
      info       <- info(f)
      dense      <- f.num[NonNegLong]("dense-slices")
      sparse     <- f.num[NonNegLong]("sparse-slices")
      size       <- f[Bulk, Dbl, Double]("avg-dense-size")
      fill       <- f[Bulk, Dbl, Double]("avg-dense-fill")
      sparseSize <- f[Bulk, Dbl, Double]("avg-sparse-size")
    } yield FullInfo(info, dense, sparse, size, fill, sparseSize)
  }
}

/** The arrays of Redis 8.8: values at whole number indexes, with gaps. The highest index to use is one below the largest `Long`: a server
  * takes higher ones, but replies holding one fail to read, and so do ARLEN and ARINFO's length, the highest index plus one, once an
  * element is set at the largest `Long` itself
  */
trait ArrayP extends Features {
  import ArrayP.{Bound, Full, FullInfo, GrepOptions, Info, Op, Predicate, Rev}

  object arraytypes {
    final type ArrayBound       = ArrayP.Bound
    final type ArrayFull        = ArrayP.Full
    final type ArrayFullInfo    = ArrayP.FullInfo
    final type ArrayGrepOptions = ArrayP.GrepOptions
    final type ArrayInfo        = ArrayP.Info
    final type ArrayPredicate   = ArrayP.Predicate
    final type ArrayRev         = ArrayP.Rev

    final val ArrayBound       = ArrayP.Bound
    final val ArrayFull        = ArrayP.Full
    final val ArrayFullInfo    = ArrayP.FullInfo
    final val ArrayGrepOptions = ArrayP.GrepOptions
    final val ArrayInfo        = ArrayP.Info
    final val ArrayOp          = ArrayP.Op
    final val ArrayPredicate   = ArrayP.Predicate
    final val ArrayRev         = ArrayP.Rev
  }

  override private[laserdisc] def supported: List[String] =
    super.supported ++ List(
      "ARCOUNT",
      "ARDEL",
      "ARDELRANGE",
      "ARGET",
      "ARGETRANGE",
      "ARGREP: AND EXACT GLOB LIMIT MATCH NOCASE OR RE WITHVALUES",
      "ARINFO: FULL",
      "ARINSERT",
      "ARLASTITEMS: REV",
      "ARLEN",
      "ARMGET",
      "ARMSET",
      "ARNEXT",
      "AROP: AND MATCH MAX MIN OR SUM USED XOR",
      "ARRING",
      "ARSCAN: LIMIT",
      "ARSEEK",
      "ARSET"
    )

  /** How many elements are set */
  final def arcount(key: Key): SingleRO[NonNegLong] = Protocol("ARCOUNT", key).asReadOnly[Num, NonNegLong]

  /** Deletes the elements at these indexes, with how many there were */
  final def ardel(key: Key, indexes: OneOrMore[NonNegLong]): Single[NonNegLong] =
    Protocol("ARDEL", key.value :: indexes.value.map(Show[NonNegLong].show)).as[Num, NonNegLong]
  final def ardel(key: Key, index: NonNegLong, indexes: NonNegLong*): Single[NonNegLong] =
    ardel(key, OneOrMore.unsafeFrom(index :: indexes.toList))

  /** Deletes the elements in these ranges, with how many there were */
  final def ardelrange(key: Key, ranges: OneOrMore[(NonNegLong, NonNegLong)]): Single[NonNegLong] =
    Protocol(
      "ARDELRANGE",
      key.value :: ranges.value.flatMap { case (start, end) => List(Show[NonNegLong].show(start), Show[NonNegLong].show(end)) }
    )
      .as[Num, NonNegLong]
  final def ardelrange(key: Key, range: (NonNegLong, NonNegLong), ranges: (NonNegLong, NonNegLong)*): Single[NonNegLong] =
    ardelrange(key, OneOrMore.unsafeFrom(range :: ranges.toList))

  final def arget[A: Read[Bulk, _]](key: Key, index: NonNegLong): SingleRO[Option[A]] =
    Protocol("ARGET", key *: index *: EmptyTuple).asReadOnly[OrNullBulk[Bulk], Option[A]].whenRESP3[OrNull[Bulk]]

  /** The elements from `start` to `end`, backwards if `end` is lower, with None for those not set */
  final def argetrange[A: Read[Bulk, _]](key: Key, start: NonNegLong, end: NonNegLong): SingleRO[Seq[Option[A]]] =
    Protocol("ARGETRANGE", key *: start *: end *: EmptyTuple)
      .asReadOnly[Arr.Of[OrNullBulk[Bulk]], Seq[Option[A]]]
      .whenRESP3[Arr.Of[OrNull[Bulk]]]

  private final def grepParams(
      key: Key,
      start: Bound,
      end: Bound,
      predicates: OneOrMore[Predicate]
  ): Key *: String *: String *: List[Predicate] *: EmptyTuple =
    key *: start.param *: end.param *: predicates.value *: EmptyTuple

  /** The indexes of the elements from `start` to `end` that match */
  final def argrep(key: Key, start: Bound, end: Bound, predicates: OneOrMore[Predicate]): SingleRO[Seq[NonNegLong]] =
    Protocol("ARGREP", grepParams(key, start, end, predicates)).asReadOnly[Arr.Of[Num], Seq[NonNegLong]]
  final def argrep(key: Key, start: Bound, end: Bound, predicate: Predicate, predicates: Predicate*): SingleRO[Seq[NonNegLong]] =
    argrep(key, start, end, OneOrMore.unsafeFrom(predicate :: predicates.toList))
  final def argrep(
      key: Key,
      start: Bound,
      end: Bound,
      predicates: OneOrMore[Predicate],
      options: GrepOptions
  ): SingleRO[Seq[NonNegLong]] =
    Protocol("ARGREP", grepParams(key, start, end, predicates) *: options.params *: EmptyTuple).asReadOnly[Arr.Of[Num], Seq[NonNegLong]]

  /** The indexes and values of the elements from `start` to `end` that match */
  final def argrepwithvalues[A: Read[Bulk, _]](
      key: Key,
      start: Bound,
      end: Bound,
      predicates: OneOrMore[Predicate]
  ): Single[Seq[(NonNegLong, A)]] =
    Protocol("ARGREP", grepParams(key, start, end, predicates) *: "WITHVALUES" *: EmptyTuple)
      .as[Arr.Of[Arr.AsTuple[Num *: Bulk *: EmptyTuple]], Seq[(NonNegLong, A)]]
  final def argrepwithvalues[A: Read[Bulk, _]](
      key: Key,
      start: Bound,
      end: Bound,
      predicate: Predicate,
      predicates: Predicate*
  ): Single[Seq[(NonNegLong, A)]] =
    argrepwithvalues[A](key, start, end, OneOrMore.unsafeFrom(predicate :: predicates.toList))
  final def argrepwithvalues[A: Read[Bulk, _]](
      key: Key,
      start: Bound,
      end: Bound,
      predicates: OneOrMore[Predicate],
      options: GrepOptions
  ): Single[Seq[(NonNegLong, A)]] =
    Protocol("ARGREP", grepParams(key, start, end, predicates) *: options.params *: "WITHVALUES" *: EmptyTuple)
      .as[Arr.Of[Arr.AsTuple[Num *: Bulk *: EmptyTuple]], Seq[(NonNegLong, A)]]

  /** Fails with an error when the key doesn't exist */
  final def arinfo(key: Key): SingleRO[Info] =
    Protocol("ARINFO", key).asReadOnly(using RESPRead.instance(ArrayP.infoRead)).whenRESP3(using RESPRead.instance(ArrayP.infoRead.resp3))
  final def arinfo(key: Key, full: Full): SingleRO[FullInfo] =
    Protocol("ARINFO", key *: full *: EmptyTuple)
      .asReadOnly(using RESPRead.instance(ArrayP.fullInfoRead))
      .whenRESP3(using RESPRead.instance(ArrayP.fullInfoRead.resp3))

  /** Sets the values one after the other from the insert position of `arseek`, with the index of the last */
  final def arinsert[A: Show](key: Key, values: OneOrMore[A]): Single[NonNegLong] =
    Protocol("ARINSERT", key *: values.value *: EmptyTuple).as[Num, NonNegLong]
  final def arinsert[A: Show](key: Key, value: A, values: A*): Single[NonNegLong] =
    arinsert(key, OneOrMore.unsafeFrom(value :: values.toList))

  /** The latest elements inserted with `arinsert` or `arring`, oldest first */
  final def arlastitems[A: Read[Bulk, _]](key: Key, count: PosLong): SingleRO[Seq[Option[A]]] =
    Protocol("ARLASTITEMS", key *: count *: EmptyTuple).asReadOnly[Arr.Of[OrNullBulk[Bulk]], Seq[Option[A]]].whenRESP3[Arr.Of[OrNull[Bulk]]]
  final def arlastitems[A: Read[Bulk, _]](key: Key, count: PosLong, rev: Rev): SingleRO[Seq[Option[A]]] =
    Protocol("ARLASTITEMS", key *: count *: rev *: EmptyTuple)
      .asReadOnly[Arr.Of[OrNullBulk[Bulk]], Seq[Option[A]]]
      .whenRESP3[Arr.Of[OrNull[Bulk]]]

  /** The highest index set plus one */
  final def arlen(key: Key): SingleRO[NonNegLong] = Protocol("ARLEN", key).asReadOnly[Num, NonNegLong]

  /** The elements at these indexes, with None for those not set */
  final def armget[A: Read[Bulk, _]](key: Key, indexes: OneOrMore[NonNegLong]): SingleRO[Seq[Option[A]]] =
    Protocol("ARMGET", key.value :: indexes.value.map(Show[NonNegLong].show))
      .asReadOnly[Arr.Of[OrNullBulk[Bulk]], Seq[Option[A]]]
      .whenRESP3[Arr.Of[OrNull[Bulk]]]
  final def armget[A: Read[Bulk, _]](key: Key, index: NonNegLong, indexes: NonNegLong*): SingleRO[Seq[Option[A]]] =
    armget[A](key, OneOrMore.unsafeFrom(index :: indexes.toList))

  /** Sets the values at their indexes, with how many weren't set before */
  final def armset[A: Show](key: Key, values: OneOrMore[(NonNegLong, A)]): Single[NonNegLong] =
    Protocol("ARMSET", key *: values.value *: EmptyTuple).as[Num, NonNegLong]
  final def armset[A: Show](key: Key, value: (NonNegLong, A), values: (NonNegLong, A)*): Single[NonNegLong] =
    armset(key, OneOrMore.unsafeFrom(value :: values.toList))

  /** The index the next `arinsert` will use */
  final def arnext(key: Key): SingleRO[NonNegLong] = Protocol("ARNEXT", key).asReadOnly[Num, NonNegLong]

  /** The sum, lowest or highest of the numbers from `start` to `end`, or None if there are none */
  final def arop(key: Key, start: NonNegLong, end: NonNegLong, op: Op.Number): SingleRO[Option[Double]] =
    Protocol("AROP", key *: start *: end *: op.param *: EmptyTuple).asReadOnly[OrNullBulk[Bulk], Option[Double]].whenRESP3[OrNull[Bulk]]

  /** The AND, OR or XOR of the whole numbers from `start` to `end`, or None if there are none */
  final def arop(key: Key, start: NonNegLong, end: NonNegLong, op: Op.Bits): SingleRO[Option[Long]] =
    Protocol("AROP", key *: start *: end *: op.param *: EmptyTuple).asReadOnly[OrNullBulk[Num], Option[Long]].whenRESP3[OrNull[Num]]

  /** How many elements from `start` to `end` are set, or have a value */
  final def arop(key: Key, start: NonNegLong, end: NonNegLong, op: Op.Count): SingleRO[NonNegLong] =
    Protocol("AROP", key *: start *: end *: op.params *: EmptyTuple).asReadOnly[Num, NonNegLong]

  /** Sets the values one after the other in a ring buffer of `size`, overwriting the oldest when full, with the index of the last */
  final def arring[A: Show](key: Key, size: PosLong, values: OneOrMore[A]): Single[NonNegLong] =
    Protocol("ARRING", key *: size *: values.value *: EmptyTuple).as[Num, NonNegLong]
  final def arring[A: Show](key: Key, size: PosLong, value: A, values: A*): Single[NonNegLong] =
    arring(key, size, OneOrMore.unsafeFrom(value :: values.toList))

  /** The elements set from `start` to `end`, backwards if `end` is lower, with their indexes */
  final def arscan[A: Read[Bulk, _]](key: Key, start: NonNegLong, end: NonNegLong): SingleRO[Seq[(NonNegLong, A)]] =
    Protocol("ARSCAN", key *: start *: end *: EmptyTuple).asReadOnly[Arr.Of[Arr.AsTuple[Num *: Bulk *: EmptyTuple]], Seq[(NonNegLong, A)]]
  final def arscan[A: Read[Bulk, _]](key: Key, start: NonNegLong, end: NonNegLong, limit: PosLong): SingleRO[Seq[(NonNegLong, A)]] =
    Protocol("ARSCAN", key *: start *: end *: "LIMIT" *: limit *: EmptyTuple)
      .asReadOnly[Arr.Of[Arr.AsTuple[Num *: Bulk *: EmptyTuple]], Seq[(NonNegLong, A)]]

  /** Sets where `arinsert` writes next, with false if the key doesn't exist */
  final def arseek(key: Key, index: NonNegLong): Single[Boolean] = Protocol("ARSEEK", key *: index *: EmptyTuple).as[Num, Boolean]

  /** Sets the values one after the other from `index`, with how many weren't set before */
  final def arset[A: Show](key: Key, index: NonNegLong, values: OneOrMore[A]): Single[NonNegLong] =
    Protocol("ARSET", key *: index *: values.value *: EmptyTuple).as[Num, NonNegLong]
  final def arset[A: Show](key: Key, index: NonNegLong, value: A, values: A*): Single[NonNegLong] =
    arset(key, index, OneOrMore.unsafeFrom(value :: values.toList))
}
