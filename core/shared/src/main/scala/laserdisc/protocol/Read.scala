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

import scala.annotation.implicitNotFound

/** How a reply of the kind `A`, such as a [[Bulk]], is read as a `B`, or fails to be with a [[RESPDecErr]] saying why. Build one with the
  * functions of its companion, or from another with `map`, `contramap` or `flatMap`
  */
@implicitNotFound(
  """Implicit not found Read[${A}, ${B}].

Try writing your own, for example:

implicit final val myRead: Read[${A}, ${B}] = Read.instance { (a: ${A}) =>
  ??? // Right(b) when a can be read as ${B}, Left(RESPDecErr(...)) when it can't
}

You may also be able to build it from an existing Read with map, contramap or flatMap.
"""
)
sealed trait Read[A, B] { self =>

  def read(a: A): Either[RESPDecErr, B]

  /** Reads a `B` as this does, then turns it into a `C` */
  final def map[C](f: B => C): Read[A, C] = Read.instance(read(_).map(f))

  /** Reads from a `C` that's turned into the `A` this reads */
  final def contramap[C](f: C => A): Read[C, B] = Read.instance(c => read(f(c)))

  /** Reads a `B` as this does, then reads the same reply again with the `Read` that `B` chooses */
  final def flatMap[C](f: B => Read[A, C]): Read[A, C] = Read.instance(a => read(a).flatMap(f(_).read(a)))

  private final val _extract: Any => Read.Extract[Any]         = new Read.Extract[Any](_)
  final def unapply(a: A): Read.Extract[Either[RESPDecErr, B]] =
    _extract(read(a)).asInstanceOf[Read.Extract[Either[RESPDecErr, B]]]
}

/** How a reply made of names and values, a record, is read field by field: as RESP2 sends it, as a [[Read]] of it, and as RESP3 sends it,
  * as a map, with `resp3`
  */
private[protocol] final class RecordRead[A](name: String, fieldsRead: Fields => Either[RESPDecErr, A]) extends Read[Record, A] {
  override def read(pairs: Record): Either[RESPDecErr, A] =
    Read.fields.read(pairs).flatMap(m => fieldsRead(new Fields(m))).leftMap(e => RESPDecErr(s"$name: ${e.message}"))

  def resp3: Read[Record3, A] = Read.instance { dict =>
    Read.fields3.read(dict).flatMap(m => fieldsRead(new Fields(m, isRESP3 = true))).leftMap(e => RESPDecErr(s"$name: ${e.message}"))
  }
}

object Read extends ReadInstances0 {
  private[Read] final class Extract[T](private val t: T) extends AnyVal {
    def isEmpty: Boolean = false
    def get: T           = t
  }

  @inline final def apply[A, B](implicit instance: Read[A, B]): Read[A, B] = instance

  // the only Read there is: every one is built with the functions below
  private final class Of[A, B](f: A => Either[RESPDecErr, B]) extends Read[A, B] {
    override final def read(a: A): Either[RESPDecErr, B] = f(a)
  }

  /** Reads with `f`, which gives a `Left` with a [[RESPDecErr]] when the reply can't be read */
  @inline final def instance[A, B](f: A => Either[RESPDecErr, B]): Read[A, B] = new Of(f)

  /** Reads with `f`, which reads every reply */
  @inline final def infallible[A, B](f: A => B): Read[A, B] = new Of(a => Right(f(a)))

  /** Reads every reply as `b` */
  @inline final def const[A, B](b: B): Read[A, B] = Read.infallible(_ => b)

  /** Reads the replies `pf` takes, and fails on any other, saying `expectation` was what it expected */
  @inline final def instancePF[A, B](expectation: String)(pf: PartialFunction[A, B]): Read[A, B] =
    new Of(a =>
      if (pf.isDefinedAt(a)) Right(pf(a)) else Left(RESPDecErr(s"Read Error: expected $expectation but was ${RESPDecErr.shown(a)}"))
    )

  /** `None` when `cond` holds, otherwise the value read, as `Some` */
  @inline final def lift2OptionWhen[A, B](cond: A => Boolean)(
      implicit R: Read[A, B]
  ): Read[A, Option[B]] =
    Read.instance(a => if (cond(a)) Right(None) else R.read(a).map(Some(_)))

  /** `None` for -1, which some commands reply when there's nothing, otherwise the number read */
  @inline final def numMinusOneIsNone[A: Read[Num, _]]: Read[Num, Option[A]] =
    lift2OptionWhen(_.value == -1L)

  /** `None` for 0, otherwise the number read */
  @inline final def numZeroIsNone[A: Read[Num, _]]: Read[Num, Option[A]] =
    lift2OptionWhen(_.value == 0L)
}

private[protocol] sealed trait ReadInstances0 extends ReadInstances1 {
  implicit final def identity[A]: Read[A, A] = Read.instance(_.asRight)
}

private[protocol] sealed trait ReadInstances1 extends ReadLabelledInstances {
  import Read.{infallible, instance, instancePF}

  implicit final val str2StringRead: Read[Str, String] = infallible(_.value)
  implicit final val str2OKRead: Read[Str, OK]         = instancePF("Str(OK)") { case Str("OK") => OK }
  implicit final val str2KeyRead: Read[Str, Key]       = instancePF("Str(Key)") { case Str(Key(s)) => s }

  implicit final val num2LongRead: Read[Num, Long] = instance(n => Right(n.value))

  /** Nothing, as a script returning nil replies */
  implicit final val nullBulk2UnitRead: Read[NullBulk, Unit]   = infallible(_ => ())
  implicit final val nullReply2UnitRead: Read[NullReply, Unit] = infallible(_ => ())

  // the first element that fails fails the whole array, naming it
  // each element of an array, or of a set, named `kind` when one fails
  private final def elements[B](kind: String, all: List[RESP])(read: RESP => Option[Either[RESPDecErr, B]]): Either[RESPDecErr, Seq[B]] = {
    @scala.annotation.tailrec
    def go(rest: List[RESP], i: Int, acc: List[B]): Either[RESPDecErr, Seq[B]] = rest match {
      case Nil          => Right(acc.reverse)
      case resp :: tail =>
        read(resp) match {
          case Some(Right(b)) => go(tail, i + 1, b :: acc)
          case Some(Left(e))  => Left(RESPDecErr(s"Read[$kind, Seq] error at element $i: ${e.message}"))
          case None => Left(RESPDecErr(s"Read[$kind, Seq] error at element $i: Unexpected element. Was ${RESPDecErr.shown(resp)}"))
        }
    }
    go(all, 1, Nil)
  }

  implicit final def arrOf2Seq[A, B](implicit S: RESPSub[A], R: Read[A, B]): Read[Arr.Of[A], Seq[B]] = instance { arr =>
    elements("Arr.Of", arr.elements)(resp => S.unapply(resp).map(R.read))
  }

  implicit final def uniqOf2Seq[A, B](implicit S: RESPSub[A], R: Read[A, B]): Read[Uniq.Of[A], Seq[B]] = instance { set =>
    elements("Uniq.Of", set.elements)(resp => S.unapply(resp).map(R.read))
  }

  // one pair, of a flat array's or of a map's, named `kind` when it fails
  private final def pair[A, B, C, D](SA: RESPSub[A], RA: Read[A, C], SB: RESPSub[B], RB: Read[B, D])(
      kind: String,
      a: RESP,
      b: RESP,
      i: Int
  ): Either[RESPDecErr, (C, D)] = {
    def element[X, Y](resp: RESP, which: String)(S: RESPSub[X], R: Read[X, Y]): Either[RESPDecErr, Y] = S.unapply(resp) match {
      case Some(x) => R.read(x).leftMap(e => RESPDecErr(s"Read[$kind, Seq] error in the $which element of pair $i: ${e.message}"))
      case None    =>
        Left(RESPDecErr(s"Read[$kind, Seq] error in the $which element of pair $i: Unexpected element. Was ${RESPDecErr.shown(resp)}"))
    }
    element(a, "first")(SA, RA).flatMap(c => element(b, "second")(SB, RB).map(c -> _))
  }

  // the first pair that fails fails the whole array, naming it
  private final def pairsOf[A, B, C, D](SA: RESPSub[A], RA: Read[A, C], SB: RESPSub[B], RB: Read[B, D])(
      elements: List[RESP]
  ): Either[RESPDecErr, Seq[(C, D)]] = {
    @scala.annotation.tailrec
    def go(rest: List[RESP], i: Int, acc: List[(C, D)]): Either[RESPDecErr, Seq[(C, D)]] = rest match {
      case Nil            => Right(acc.reverse)
      case a :: b :: tail =>
        pair(SA, RA, SB, RB)("Arr.OfPairs", a, b, i) match {
          case Right(cd) => go(tail, i + 1, cd :: acc)
          case Left(e)   => Left(e)
        }
      case last :: Nil =>
        Left(RESPDecErr(s"Read[Arr.OfPairs, Seq] error: odd number of elements, the last being ${RESPDecErr.shown(last)}"))
    }
    go(elements, 1, Nil)
  }

  // the first entry that fails fails the whole map, naming it
  private final def entriesOf[A, B, C, D](SA: RESPSub[A], RA: Read[A, C], SB: RESPSub[B], RB: Read[B, D])(
      entries: List[(RESP, RESP)]
  ): Either[RESPDecErr, Seq[(C, D)]] = {
    @scala.annotation.tailrec
    def go(rest: List[(RESP, RESP)], i: Int, acc: List[(C, D)]): Either[RESPDecErr, Seq[(C, D)]] = rest match {
      case Nil            => Right(acc.reverse)
      case (a, b) :: tail =>
        pair(SA, RA, SB, RB)("Dict.Of", a, b, i) match {
          case Right(cd) => go(tail, i + 1, cd :: acc)
          case Left(e)   => Left(e)
        }
    }
    go(entries, 1, Nil)
  }

  implicit final def arrOfPairs2Seq[A, B, C, D](
      implicit SA: RESPSub[A],
      RA: Read[A, C],
      SB: RESPSub[B],
      RB: Read[B, D]
  ): Read[Arr.OfPairs[A, B], Seq[(C, D)]] = instance(arr => pairsOf(SA, RA, SB, RB)(arr.elements))

  implicit final def arrOfPairs2Map[A, B, C, D](
      implicit SA: RESPSub[A],
      RA: Read[A, C],
      SB: RESPSub[B],
      RB: Read[B, D]
  ): Read[Arr.OfPairs[A, B], Map[C, D]] = instance(arr => pairsOf(SA, RA, SB, RB)(arr.elements).map(_.toMap))

  implicit final def dictOf2Seq[A, B, C, D](
      implicit SA: RESPSub[A],
      RA: Read[A, C],
      SB: RESPSub[B],
      RB: Read[B, D]
  ): Read[Dict.Of[A, B], Seq[(C, D)]] = instance(dict => entriesOf(SA, RA, SB, RB)(dict.entries))

  implicit final def dictOf2Map[A, B, C, D](
      implicit SA: RESPSub[A],
      RA: Read[A, C],
      SB: RESPSub[B],
      RB: Read[B, D]
  ): Read[Dict.Of[A, B], Map[C, D]] = instance(dict => entriesOf(SA, RA, SB, RB)(dict.entries).map(_.toMap))

  // RESP3's doubles, big numbers, verbatim text and booleans, read from their values
  implicit final val dbl2DoubleRead: Read[Dbl, Double]               = infallible(_.value)
  implicit final val dbl2ValidDoubleRead: Read[Dbl, ValidDouble]     = instancePF("Dbl(ValidDouble)") { case Dbl(ValidDouble(d)) => d }
  implicit final val dbl2NonNegDoubleRead: Read[Dbl, NonNegDouble]   = instancePF("Dbl(NonNegDouble)") { case Dbl(NonNegDouble(d)) => d }
  implicit final val dbl2NonZeroDoubleRead: Read[Dbl, NonZeroDouble] = instancePF("Dbl(NonZeroDouble)") { case Dbl(NonZeroDouble(d)) => d }
  implicit final val bigNum2BigIntRead: Read[BigNum, BigInt]         = infallible(_.value)
  implicit final val verbatim2StringRead: Read[Verbatim, String]     = infallible(_.value)
  implicit final val bool2BooleanRead: Read[Bool, Boolean]           = infallible(_.value)

  // the names and values of a reply made of fields, under RESP2 and under RESP3
  private[protocol] final lazy val fields: Read[Record, Map[String, RESP]] = {
    implicit val resp: Read[RESP, RESP] = infallible(r => r)
    arrOfPairs2Map[Bulk, RESP, String, RESP]
  }
  private[protocol] final lazy val fields3: Read[Record3, Map[String, RESP]] = {
    implicit val resp: Read[RESP, RESP] = infallible(r => r)
    dictOf2Map[Bulk, RESP, String, RESP]
  }

  // a reply made of names and values read field by field: a failure says which record, and which field. It reads one as RESP2 sends it,
  // and gives the same as RESP3 sends it, as a map, where some fields may be of another kind
  private[protocol] final def record[A](name: String)(read: Fields => Either[RESPDecErr, A]): RecordRead[A] = new RecordRead(name, read)

  // a record as RESP3 sends it, read as its RESP2 reader says
  implicit final def record3[A](implicit R: RecordRead[A]): Read[Record3, A] = R.resp3

  implicit final val num2BooleanRead: Read[Num, Boolean] = instancePF("0L or 1L") {
    case Num(0L) => false
    case Num(1L) => true
  }
  implicit final val num2AccessFrequencyRead: Read[Num, AccessFrequency] = instancePF("Num(AccessFrequency)") {
    case Num(ToInt(AccessFrequency(i))) => i
  }
  implicit final val num2IntRead: Read[Num, Int]                 = instancePF("Num(Int)") { case Num(ToInt(i)) => i }
  implicit final val num2NonNegIntRead: Read[Num, NonNegInt]     = instancePF("Num(NonNegInt)") { case Num(ToInt(NonNegInt(i))) => i }
  implicit final val num2NonNegLongRead: Read[Num, NonNegLong]   = instancePF("Num(NonNegLong)") { case Num(NonNegLong(l)) => l }
  implicit final val num2NonZeroIntRead: Read[Num, NonZeroInt]   = instancePF("Num(NonZeroInt)") { case Num(ToInt(NonZeroInt(i))) => i }
  implicit final val num2NonZeroLongRead: Read[Num, NonZeroLong] = instancePF("Num(NonZeroLong)") { case Num(NonZeroLong(l)) => l }
  implicit final val num2PosIntRead: Read[Num, PosInt]           = instancePF("Num(PosInt)") { case Num(ToInt(PosInt(i))) => i }
  implicit final val num2PosLongRead: Read[Num, PosLong]         = instancePF("Num(PosLong)") { case Num(PosLong(l)) => l }
  implicit final val num2SlotRead: Read[Num, Slot]               = instancePF("Num(SlotInt)") { case Num(ToInt(Slot(i))) => i }

  implicit final val bulk2StringRead: Read[Bulk, String]           = infallible(_.value)
  implicit final val bulk2DoubleRead: Read[Bulk, Double]           = instancePF("Bulk(Double)") { case Bulk(ToDouble(d)) => d }
  implicit final val bulk2IntRead: Read[Bulk, Int]                 = instancePF("Bulk(Int)") { case Bulk(ToInt(i)) => i }
  implicit final val bulk2LongRead: Read[Bulk, Long]               = instancePF("Bulk(Long)") { case Bulk(ToLong(l)) => l }
  implicit final val bulk2ValidDoubleRead: Read[Bulk, ValidDouble] = instancePF("Bulk(ValidDouble)") {
    case Bulk(ToDouble(ValidDouble(d))) => d
  }
  implicit final val bulk2NonNegIntRead: Read[Bulk, NonNegInt] = instancePF("Bulk(NonNegInt)") { case Bulk(ToInt(NonNegInt(i))) => i }
  implicit final val bulk2CursorRead: Read[Bulk, Cursor]       = instance { bulk =>
    Cursor.from(bulk.value).leftMap(error => RESPDecErr(s"Read Error: $error"))
  }
  implicit final val bulk2NonNegLongRead: Read[Bulk, NonNegLong] = instancePF("Bulk(NonNegLong)") { case Bulk(ToLong(NonNegLong(l))) => l }
  implicit final val bulk2NonNegDoubleRead: Read[Bulk, NonNegDouble] = instancePF("Bulk(NonNegDouble)") {
    case Bulk(ToDouble(NonNegDouble(d))) => d
  }
  implicit final val bulk2NonZeroDoubleRead: Read[Bulk, NonZeroDouble] = instancePF("Bulk(NonZeroDouble)") {
    case Bulk(ToDouble(NonZeroDouble(d))) => d
  }
  implicit final val bulk2NonZeroIntRead: Read[Bulk, NonZeroInt]   = instancePF("Bulk(NonZeroInt)") { case Bulk(ToInt(NonZeroInt(i))) => i }
  implicit final val bulk2NonZeroLongRead: Read[Bulk, NonZeroLong] = instancePF("Bulk(NonZeroLong)") { case Bulk(ToLong(NonZeroLong(l))) =>
    l
  }
  implicit final val bulk2PosIntRead: Read[Bulk, PosInt]   = instancePF("Bulk(PosInt)") { case Bulk(ToInt(PosInt(i))) => i }
  implicit final val bulk2PosLongRead: Read[Bulk, PosLong] = instancePF("Bulk(PosLong)") { case Bulk(ToLong(PosLong(l))) => l }
  implicit final val bulk2ConnectionNameRead: Read[Bulk, ConnectionName] = instancePF("Bulk(ConnectionName)") {
    case Bulk(ConnectionName(cn)) => cn
  }
  // a name that isn't valid UTF-8, as another client can write, is refused rather than read with its bytes replaced, as the text it'd be
  // read as can be another key's name
  implicit final val bulk2KeyRead: Read[Bulk, Key] = instance { bulk =>
    bulk.bytes.decodeUtf8 match {
      case Right(Key(key)) => Right(key)
      case Right(_)        => Left(RESPDecErr(s"Read Error: expected Bulk(Key) but was ${RESPDecErr.shown(bulk)}"))
      case Left(_)         => Left(RESPDecErr(s"Read Error: a name that isn't valid UTF-8 can't be read as a Key: 0x${bulk.bytes.toHex}"))
    }
  }
  implicit final val bulk2GeoHashRead: Read[Bulk, GeoHash] = instancePF("Bulk(GeoHash)") { case Bulk(GeoHash(gh)) => gh }

  // the first alternative that matches and reads, or what the one that matched said, or what each of them said, numbered
  implicit final def oneOf2Read[T <: Tuple, B](implicit R: AlternativesRead[T, B]): Read[OneOf[T], B] = instance { oneOf =>
    R.read(oneOf.value, 1).leftMap {
      case Nil           => RESPDecErr(s"Read[OneOf] error: no alternative matched ${oneOf.value}")
      case (_, e) :: Nil => RESPDecErr(s"Read[OneOf] error: $e")
      case failures      => RESPDecErr(s"Read[OneOf] error: ${failures.map { case (i, e) => s"alternative $i: $e" }.mkString("; ")}")
    }
  }

  implicit final def arrAsTuple2Tuple[T <: Tuple, L](implicit R: TupleRead[T, L]): Read[Arr.AsTuple[T], L] =
    instance(arr => TupleRead.read(R, "Arr.AsTuple")(arr.elements))

  private final def restPositions[T, L](R: TupleRead[T, L])(elements: List[RESP]): Either[RESPDecErr, L] =
    if (elements.size < R.size) Left(RESPDecErr(s"Read[Arr.AsTupleThen] error: expected at least ${R.size} elements, got ${elements.size}"))
    else R.read(elements, 1).leftMap(e => RESPDecErr(s"Read[Arr.AsTupleThen] ${e.message}"))

  implicit final def arrAsTupleThen2Tuple[T <: Tuple, E, L, B](
      implicit R: TupleRead[T, L],
      S: RESPSub[E],
      RE: Read[E, B]
  ): Read[Arr.AsTupleThen[T, E], (L, Seq[B])] = instance { arr =>
    restPositions(R)(arr.elements).flatMap { l =>
      elements("Arr.Of", arr.elements.drop(R.size))(resp => S.unapply(resp).map(RE.read)) match {
        case Right(bs) => Right(l -> bs)
        case Left(e)   => Left(RESPDecErr(s"Read[Arr.AsTupleThen] after the first ${R.size} elements: ${e.message}"))
      }
    }
  }

  // what's at the positions alone, leaving out what follows
  implicit final def arrAsTupleThen2Positions[T <: Tuple, L](implicit R: TupleRead[T, L]): Read[Arr.AsTupleThen[T, RESP], L] =
    instance(arr => restPositions(R)(arr.elements))

  // an array of values of one type, like HMGET's that may be missing, read position by position
  implicit final def arrOf2Tuple[E, L <: Tuple](implicit R: OfTupleRead[E, L]): Read[Arr.Of[E], L] = instance { arr =>
    if (arr.elements.size != R.size) Left(RESPDecErr(s"Read[Arr.Of] error: expected ${R.size} elements, got ${arr.elements.size}"))
    else R.read(arr.elements, 1).leftMap(e => RESPDecErr(s"Read[Arr.Of] ${e.message}"))
  }

  // a cursor, then the values, if any
  implicit final def arrAsTuple2Scan[E, A](
      implicit R: TupleRead[Bulk *: OrNilArr[E] *: EmptyTuple, Cursor *: Option[Seq[A]] *: EmptyTuple]
  ): Read[Arr.AsTuple[Bulk *: OrNilArr[E] *: EmptyTuple], Scan[A]] = instance { arr =>
    TupleRead.read(R, "Arr.AsTuple")(arr.elements).map { case cursor *: values *: _ => Scan(cursor, values) }
  }
  // a cursor, then the fields and their values, if any, as HSCAN replies
  implicit final def arrAsTuple2ScanKV[A](
      implicit R: Read[Arr.AsTuple[Bulk *: OrNilArr[Arr.OfPairs[Bulk, Bulk]] *: EmptyTuple], Scan[(Key, A)]]
  ): Read[Arr.AsTuple[Bulk *: OrNilArr[Arr.OfPairs[Bulk, Bulk]] *: EmptyTuple], Scan[KV[A]]] =
    R.map(scan => Scan(scan.cursor, scan.values.map(_.map { case (k, v) => KV(k, v) })))

  // a key, and what's under it
  implicit final def arrAsTuple2KV[E, A](
      implicit R: TupleRead[Bulk *: E *: EmptyTuple, Key *: A *: EmptyTuple]
  ): Read[Arr.AsTuple[Bulk *: E *: EmptyTuple], KV[A]] =
    instance(arr => TupleRead.read(R, "Arr.AsTuple")(arr.elements).map { case k *: a *: _ => KV(k, a) })

  // Dragonfly sends TIME's parts as numbers
  implicit final val numsAsTuple2Time: Read[Arr.AsTuple[Num *: Num *: EmptyTuple], Time] =
    Read[Arr.AsTuple[Num *: Num *: EmptyTuple], NonNegLong *: NonNegLong *: EmptyTuple].map { case timestamp *: elapsed *: _ =>
      Time(timestamp, elapsed)
    }

  implicit final val arrAsTuple2Time: Read[Arr.AsTuple[Bulk *: Bulk *: EmptyTuple], Time] =
    Read[Arr.AsTuple[Bulk *: Bulk *: EmptyTuple], NonNegLong *: NonNegLong *: EmptyTuple].map { case ts *: em *: _ => Time(ts, em) }
}
