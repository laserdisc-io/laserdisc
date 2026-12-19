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

trait StringExtP { this: StringBaseP =>
  import StringP.Bitwise

  //format: off
  //BITOP
  final def bitop(key1: Key, bitwise: Bitwise, key2: Key, destinationKey: Key): Single[NonNegInt] =
    bitop(bitwise, TwoOrMoreKeys.unsafeFrom(key1 :: key2 :: Nil), destinationKey)
  final def bitop(key1: Key, bitwise: Bitwise, key2: Key, key3: Key, destinationKey: Key): Single[NonNegInt] =
    bitop(bitwise, TwoOrMoreKeys.unsafeFrom(key1 :: key2 :: key3 :: Nil), destinationKey)
  final def bitop(key1: Key, bitwise: Bitwise, key2: Key, key3: Key, key4: Key, destinationKey: Key): Single[NonNegInt] =
    bitop(bitwise, TwoOrMoreKeys.unsafeFrom(key1 :: key2 :: key3 :: key4 :: Nil), destinationKey)
  final def bitop(key1: Key, bitwise: Bitwise, key2: Key, key3: Key, key4: Key, key5: Key, destinationKey: Key): Single[NonNegInt] =
    bitop(bitwise, TwoOrMoreKeys.unsafeFrom(key1 :: key2 :: key3 :: key4 :: key5 :: Nil), destinationKey)
  final def bitop(key1: Key, bitwise: Bitwise, key2: Key, key3: Key, key4: Key, key5: Key, key6: Key, destinationKey: Key): Single[NonNegInt] =
    bitop(bitwise, TwoOrMoreKeys.unsafeFrom(key1 :: key2 :: key3 :: key4 :: key5 :: key6 :: Nil), destinationKey)
  final def bitop(key1: Key, bitwise: Bitwise, key2: Key, key3: Key, key4: Key, key5: Key, key6: Key, key7: Key, destinationKey: Key): Single[NonNegInt] =
    bitop(bitwise, TwoOrMoreKeys.unsafeFrom(key1 :: key2 :: key3 :: key4 :: key5 :: key6 :: key7 :: Nil), destinationKey)
  final def bitop(key1: Key, bitwise: Bitwise, key2: Key, key3: Key, key4: Key, key5: Key, key6: Key, key7: Key, key8: Key, destinationKey: Key): Single[NonNegInt] =
    bitop(bitwise, TwoOrMoreKeys.unsafeFrom(key1 :: key2 :: key3 :: key4 :: key5 :: key6 :: key7 :: key8 :: Nil), destinationKey)
  final def bitop(key1: Key, bitwise: Bitwise, key2: Key, key3: Key, key4: Key, key5: Key, key6: Key, key7: Key, key8: Key, key9: Key, destinationKey: Key): Single[NonNegInt] =
    bitop(bitwise, TwoOrMoreKeys.unsafeFrom(key1 :: key2 :: key3 :: key4 :: key5 :: key6 :: key7 :: key8 :: key9 :: Nil), destinationKey)
  final def bitop(key1: Key, bitwise: Bitwise, key2: Key, key3: Key, key4: Key, key5: Key, key6: Key, key7: Key, key8: Key, key9: Key, key10: Key, destinationKey: Key): Single[NonNegInt] =
    bitop(bitwise, TwoOrMoreKeys.unsafeFrom(key1 :: key2 :: key3 :: key4 :: key5 :: key6 :: key7 :: key8 :: key9 :: key10 :: Nil), destinationKey)
  final def bitop(key1: Key, bitwise: Bitwise, key2: Key, key3: Key, key4: Key, key5: Key, key6: Key, key7: Key, key8: Key, key9: Key, key10: Key, key11: Key, destinationKey: Key): Single[NonNegInt] =
    bitop(bitwise, TwoOrMoreKeys.unsafeFrom(key1 :: key2 :: key3 :: key4 :: key5 :: key6 :: key7 :: key8 :: key9 :: key10 :: key11 :: Nil), destinationKey)
  final def bitop(key1: Key, bitwise: Bitwise, key2: Key, key3: Key, key4: Key, key5: Key, key6: Key, key7: Key, key8: Key, key9: Key, key10: Key, key11: Key, key12: Key, destinationKey: Key): Single[NonNegInt] =
    bitop(bitwise, TwoOrMoreKeys.unsafeFrom(key1 :: key2 :: key3 :: key4 :: key5 :: key6 :: key7 :: key8 :: key9 :: key10 :: key11 :: key12 :: Nil), destinationKey)
  final def bitop(key1: Key, bitwise: Bitwise, key2: Key, key3: Key, key4: Key, key5: Key, key6: Key, key7: Key, key8: Key, key9: Key, key10: Key, key11: Key, key12: Key, key13: Key, destinationKey: Key): Single[NonNegInt] =
    bitop(bitwise, TwoOrMoreKeys.unsafeFrom(key1 :: key2 :: key3 :: key4 :: key5 :: key6 :: key7 :: key8 :: key9 :: key10 :: key11 :: key12 :: key13 :: Nil), destinationKey)
  final def bitop(key1: Key, bitwise: Bitwise, key2: Key, key3: Key, key4: Key, key5: Key, key6: Key, key7: Key, key8: Key, key9: Key, key10: Key, key11: Key, key12: Key, key13: Key, key14: Key, destinationKey: Key): Single[NonNegInt] =
    bitop(bitwise, TwoOrMoreKeys.unsafeFrom(key1 :: key2 :: key3 :: key4 :: key5 :: key6 :: key7 :: key8 :: key9 :: key10 :: key11 :: key12 :: key13 :: key14 :: Nil), destinationKey)
  final def bitop(key1: Key, bitwise: Bitwise, key2: Key, key3: Key, key4: Key, key5: Key, key6: Key, key7: Key, key8: Key, key9: Key, key10: Key, key11: Key, key12: Key, key13: Key, key14: Key, key15: Key, destinationKey: Key): Single[NonNegInt] =
    bitop(bitwise, TwoOrMoreKeys.unsafeFrom(key1 :: key2 :: key3 :: key4 :: key5 :: key6 :: key7 :: key8 :: key9 :: key10 :: key11 :: key12 :: key13 :: key14 :: key15 :: Nil), destinationKey)
  final def bitop(key1: Key, bitwise: Bitwise, key2: Key, key3: Key, key4: Key, key5: Key, key6: Key, key7: Key, key8: Key, key9: Key, key10: Key, key11: Key, key12: Key, key13: Key, key14: Key, key15: Key, key16: Key, destinationKey: Key): Single[NonNegInt] =
    bitop(bitwise, TwoOrMoreKeys.unsafeFrom(key1 :: key2 :: key3 :: key4 :: key5 :: key6 :: key7 :: key8 :: key9 :: key10 :: key11 :: key12 :: key13 :: key14 :: key15 :: key16 :: Nil), destinationKey)
  final def bitop(key1: Key, bitwise: Bitwise, key2: Key, key3: Key, key4: Key, key5: Key, key6: Key, key7: Key, key8: Key, key9: Key, key10: Key, key11: Key, key12: Key, key13: Key, key14: Key, key15: Key, key16: Key, key17: Key, destinationKey: Key): Single[NonNegInt] =
    bitop(bitwise, TwoOrMoreKeys.unsafeFrom(key1 :: key2 :: key3 :: key4 :: key5 :: key6 :: key7 :: key8 :: key9 :: key10 :: key11 :: key12 :: key13 :: key14 :: key15 :: key16 :: key17 :: Nil), destinationKey)
  final def bitop(key1: Key, bitwise: Bitwise, key2: Key, key3: Key, key4: Key, key5: Key, key6: Key, key7: Key, key8: Key, key9: Key, key10: Key, key11: Key, key12: Key, key13: Key, key14: Key, key15: Key, key16: Key, key17: Key, key18: Key, destinationKey: Key): Single[NonNegInt] =
    bitop(bitwise, TwoOrMoreKeys.unsafeFrom(key1 :: key2 :: key3 :: key4 :: key5 :: key6 :: key7 :: key8 :: key9 :: key10 :: key11 :: key12 :: key13 :: key14 :: key15 :: key16 :: key17 :: key18 :: Nil), destinationKey)
  final def bitop(key1: Key, bitwise: Bitwise, key2: Key, key3: Key, key4: Key, key5: Key, key6: Key, key7: Key, key8: Key, key9: Key, key10: Key, key11: Key, key12: Key, key13: Key, key14: Key, key15: Key, key16: Key, key17: Key, key18: Key, key19: Key, destinationKey: Key): Single[NonNegInt] =
    bitop(bitwise, TwoOrMoreKeys.unsafeFrom(key1 :: key2 :: key3 :: key4 :: key5 :: key6 :: key7 :: key8 :: key9 :: key10 :: key11 :: key12 :: key13 :: key14 :: key15 :: key16 :: key17 :: key18 :: key19 :: Nil), destinationKey)
  final def bitop(key1: Key, bitwise: Bitwise, key2: Key, key3: Key, key4: Key, key5: Key, key6: Key, key7: Key, key8: Key, key9: Key, key10: Key, key11: Key, key12: Key, key13: Key, key14: Key, key15: Key, key16: Key, key17: Key, key18: Key, key19: Key, key20: Key, destinationKey: Key): Single[NonNegInt] =
    bitop(bitwise, TwoOrMoreKeys.unsafeFrom(key1 :: key2 :: key3 :: key4 :: key5 :: key6 :: key7 :: key8 :: key9 :: key10 :: key11 :: key12 :: key13 :: key14 :: key15 :: key16 :: key17 :: key18 :: key19 :: key20 :: Nil), destinationKey)

  //MGET
  final def mget[A1](key1: Key)(
      implicit ev: Read[Arr.Of[OrNullBulk[Bulk]], (A1 *: EmptyTuple)],
      evRESP3: Read[Arr.Of[OrNull[Bulk]], (A1 *: EmptyTuple)]
  ): SingleRO.Splittable[A1] =
    mget[A1 *: EmptyTuple](OneOrMoreKeys.unsafeFrom(key1 :: Nil)).map(_.head)
  final def mget[A1, A2](key1: Key, key2: Key)(
      implicit ev0: Read[Arr.Of[OrNullBulk[Bulk]], (A1 *: A2 *: EmptyTuple)],
      evRESP3: Read[Arr.Of[OrNull[Bulk]], (A1 *: A2 *: EmptyTuple)],
      ev1: Tupled[A1 *: A2 *: EmptyTuple, (A1, A2)]
  ): SingleRO.Splittable[(A1, A2)] =
    mget[A1 *: A2 *: EmptyTuple](OneOrMoreKeys.unsafeFrom(key1 :: key2 :: Nil)).map(ev1(_))
  final def mget[A1, A2, A3](key1: Key, key2: Key, key3: Key)(
      implicit ev0: Read[Arr.Of[OrNullBulk[Bulk]], (A1 *: A2 *: A3 *: EmptyTuple)],
      evRESP3: Read[Arr.Of[OrNull[Bulk]], (A1 *: A2 *: A3 *: EmptyTuple)],
      ev1: Tupled[A1 *: A2 *: A3 *: EmptyTuple, (A1, A2, A3)]
  ): SingleRO.Splittable[(A1, A2, A3)] =
    mget[A1 *: A2 *: A3 *: EmptyTuple](OneOrMoreKeys.unsafeFrom(key1 :: key2 :: key3 :: Nil)).map(ev1(_))
  final def mget[A1, A2, A3, A4](key1: Key, key2: Key, key3: Key, key4: Key)(
      implicit ev0: Read[Arr.Of[OrNullBulk[Bulk]], (A1 *: A2 *: A3 *: A4 *: EmptyTuple)],
      evRESP3: Read[Arr.Of[OrNull[Bulk]], (A1 *: A2 *: A3 *: A4 *: EmptyTuple)],
      ev1: Tupled[A1 *: A2 *: A3 *: A4 *: EmptyTuple, (A1, A2, A3, A4)]
  ): SingleRO.Splittable[(A1, A2, A3, A4)] =
    mget[A1 *: A2 *: A3 *: A4 *: EmptyTuple](OneOrMoreKeys.unsafeFrom(key1 :: key2 :: key3 :: key4 :: Nil)).map(ev1(_))
  final def mget[A1, A2, A3, A4, A5](key1: Key, key2: Key, key3: Key, key4: Key, key5: Key)(
      implicit ev0: Read[Arr.Of[OrNullBulk[Bulk]], (A1 *: A2 *: A3 *: A4 *: A5 *: EmptyTuple)],
      evRESP3: Read[Arr.Of[OrNull[Bulk]], (A1 *: A2 *: A3 *: A4 *: A5 *: EmptyTuple)],
      ev1: Tupled[A1 *: A2 *: A3 *: A4 *: A5 *: EmptyTuple, (A1, A2, A3, A4, A5)]
  ): SingleRO.Splittable[(A1, A2, A3, A4, A5)] =
    mget[A1 *: A2 *: A3 *: A4 *: A5 *: EmptyTuple](OneOrMoreKeys.unsafeFrom(key1 :: key2 :: key3 :: key4 :: key5 :: Nil)).map(ev1(_))
  final def mget[A1, A2, A3, A4, A5, A6](key1: Key, key2: Key, key3: Key, key4: Key, key5: Key, key6: Key)(
      implicit ev0: Read[Arr.Of[OrNullBulk[Bulk]], (A1 *: A2 *: A3 *: A4 *: A5 *: A6 *: EmptyTuple)],
      evRESP3: Read[Arr.Of[OrNull[Bulk]], (A1 *: A2 *: A3 *: A4 *: A5 *: A6 *: EmptyTuple)],
      ev1: Tupled[A1 *: A2 *: A3 *: A4 *: A5 *: A6 *: EmptyTuple, (A1, A2, A3, A4, A5, A6)]
  ): SingleRO.Splittable[(A1, A2, A3, A4, A5, A6)] =
    mget[A1 *: A2 *: A3 *: A4 *: A5 *: A6 *: EmptyTuple](OneOrMoreKeys.unsafeFrom(key1 :: key2 :: key3 :: key4 :: key5 :: key6 :: Nil)).map(ev1(_))
  final def mget[A1, A2, A3, A4, A5, A6, A7](key1: Key, key2: Key, key3: Key, key4: Key, key5: Key, key6: Key, key7: Key)(
      implicit ev0: Read[Arr.Of[OrNullBulk[Bulk]], (A1 *: A2 *: A3 *: A4 *: A5 *: A6 *: A7 *: EmptyTuple)],
      evRESP3: Read[Arr.Of[OrNull[Bulk]], (A1 *: A2 *: A3 *: A4 *: A5 *: A6 *: A7 *: EmptyTuple)],
      ev1: Tupled[A1 *: A2 *: A3 *: A4 *: A5 *: A6 *: A7 *: EmptyTuple, (A1, A2, A3, A4, A5, A6, A7)]
  ): SingleRO.Splittable[(A1, A2, A3, A4, A5, A6, A7)] =
    mget[A1 *: A2 *: A3 *: A4 *: A5 *: A6 *: A7 *: EmptyTuple](OneOrMoreKeys.unsafeFrom(key1 :: key2 :: key3 :: key4 :: key5 :: key6 :: key7 :: Nil)).map(ev1(_))
  final def mget[A1, A2, A3, A4, A5, A6, A7, A8](key1: Key, key2: Key, key3: Key, key4: Key, key5: Key, key6: Key, key7: Key, key8: Key)(
      implicit ev0: Read[Arr.Of[OrNullBulk[Bulk]], (A1 *: A2 *: A3 *: A4 *: A5 *: A6 *: A7 *: A8 *: EmptyTuple)],
      evRESP3: Read[Arr.Of[OrNull[Bulk]], (A1 *: A2 *: A3 *: A4 *: A5 *: A6 *: A7 *: A8 *: EmptyTuple)],
      ev1: Tupled[A1 *: A2 *: A3 *: A4 *: A5 *: A6 *: A7 *: A8 *: EmptyTuple, (A1, A2, A3, A4, A5, A6, A7, A8)]
  ): SingleRO.Splittable[(A1, A2, A3, A4, A5, A6, A7, A8)] =
    mget[A1 *: A2 *: A3 *: A4 *: A5 *: A6 *: A7 *: A8 *: EmptyTuple](OneOrMoreKeys.unsafeFrom(key1 :: key2 :: key3 :: key4 :: key5 :: key6 :: key7 :: key8 :: Nil)).map(ev1(_))
  final def mget[A1, A2, A3, A4, A5, A6, A7, A8, A9](key1: Key, key2: Key, key3: Key, key4: Key, key5: Key, key6: Key, key7: Key, key8: Key, key9: Key)(
      implicit ev0: Read[Arr.Of[OrNullBulk[Bulk]], (A1 *: A2 *: A3 *: A4 *: A5 *: A6 *: A7 *: A8 *: A9 *: EmptyTuple)],
      evRESP3: Read[Arr.Of[OrNull[Bulk]], (A1 *: A2 *: A3 *: A4 *: A5 *: A6 *: A7 *: A8 *: A9 *: EmptyTuple)],
      ev1: Tupled[A1 *: A2 *: A3 *: A4 *: A5 *: A6 *: A7 *: A8 *: A9 *: EmptyTuple, (A1, A2, A3, A4, A5, A6, A7, A8, A9)]
  ): SingleRO.Splittable[(A1, A2, A3, A4, A5, A6, A7, A8, A9)] =
    mget[A1 *: A2 *: A3 *: A4 *: A5 *: A6 *: A7 *: A8 *: A9 *: EmptyTuple](OneOrMoreKeys.unsafeFrom(key1 :: key2 :: key3 :: key4 :: key5 :: key6 :: key7 :: key8 :: key9 :: Nil)).map(ev1(_))
  final def mget[A1, A2, A3, A4, A5, A6, A7, A8, A9, A10](key1: Key, key2: Key, key3: Key, key4: Key, key5: Key, key6: Key, key7: Key, key8: Key, key9: Key, key10: Key)(
      implicit ev0: Read[Arr.Of[OrNullBulk[Bulk]], (A1 *: A2 *: A3 *: A4 *: A5 *: A6 *: A7 *: A8 *: A9 *: A10 *: EmptyTuple)],
      evRESP3: Read[Arr.Of[OrNull[Bulk]], (A1 *: A2 *: A3 *: A4 *: A5 *: A6 *: A7 *: A8 *: A9 *: A10 *: EmptyTuple)],
      ev1: Tupled[A1 *: A2 *: A3 *: A4 *: A5 *: A6 *: A7 *: A8 *: A9 *: A10 *: EmptyTuple, (A1, A2, A3, A4, A5, A6, A7, A8, A9, A10)]
  ): SingleRO.Splittable[(A1, A2, A3, A4, A5, A6, A7, A8, A9, A10)] =
    mget[A1 *: A2 *: A3 *: A4 *: A5 *: A6 *: A7 *: A8 *: A9 *: A10 *: EmptyTuple](OneOrMoreKeys.unsafeFrom(key1 :: key2 :: key3 :: key4 :: key5 :: key6 :: key7 :: key8 :: key9 :: key10 :: Nil)).map(ev1(_))
  final def mget[A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11](key1: Key, key2: Key, key3: Key, key4: Key, key5: Key, key6: Key, key7: Key, key8: Key, key9: Key, key10: Key, key11: Key)(
      implicit ev0: Read[Arr.Of[OrNullBulk[Bulk]], (A1 *: A2 *: A3 *: A4 *: A5 *: A6 *: A7 *: A8 *: A9 *: A10 *: A11 *: EmptyTuple)],
      evRESP3: Read[Arr.Of[OrNull[Bulk]], (A1 *: A2 *: A3 *: A4 *: A5 *: A6 *: A7 *: A8 *: A9 *: A10 *: A11 *: EmptyTuple)],
      ev1: Tupled[A1 *: A2 *: A3 *: A4 *: A5 *: A6 *: A7 *: A8 *: A9 *: A10 *: A11 *: EmptyTuple, (A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11)]
  ): SingleRO.Splittable[(A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11)] =
    mget[A1 *: A2 *: A3 *: A4 *: A5 *: A6 *: A7 *: A8 *: A9 *: A10 *: A11 *: EmptyTuple](OneOrMoreKeys.unsafeFrom(key1 :: key2 :: key3 :: key4 :: key5 :: key6 :: key7 :: key8 :: key9 :: key10 :: key11 :: Nil)).map(ev1(_))
  final def mget[A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12](key1: Key, key2: Key, key3: Key, key4: Key, key5: Key, key6: Key, key7: Key, key8: Key, key9: Key, key10: Key, key11: Key, key12: Key)(
      implicit ev0: Read[Arr.Of[OrNullBulk[Bulk]], (A1 *: A2 *: A3 *: A4 *: A5 *: A6 *: A7 *: A8 *: A9 *: A10 *: A11 *: A12 *: EmptyTuple)],
      evRESP3: Read[Arr.Of[OrNull[Bulk]], (A1 *: A2 *: A3 *: A4 *: A5 *: A6 *: A7 *: A8 *: A9 *: A10 *: A11 *: A12 *: EmptyTuple)],
      ev1: Tupled[A1 *: A2 *: A3 *: A4 *: A5 *: A6 *: A7 *: A8 *: A9 *: A10 *: A11 *: A12 *: EmptyTuple, (A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12)]
  ): SingleRO.Splittable[(A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12)] =
    mget[A1 *: A2 *: A3 *: A4 *: A5 *: A6 *: A7 *: A8 *: A9 *: A10 *: A11 *: A12 *: EmptyTuple](OneOrMoreKeys.unsafeFrom(key1 :: key2 :: key3 :: key4 :: key5 :: key6 :: key7 :: key8 :: key9 :: key10 :: key11 :: key12 :: Nil)).map(ev1(_))
  final def mget[A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13](key1: Key, key2: Key, key3: Key, key4: Key, key5: Key, key6: Key, key7: Key, key8: Key, key9: Key, key10: Key, key11: Key, key12: Key, key13: Key)(
      implicit ev0: Read[Arr.Of[OrNullBulk[Bulk]], (A1 *: A2 *: A3 *: A4 *: A5 *: A6 *: A7 *: A8 *: A9 *: A10 *: A11 *: A12 *: A13 *: EmptyTuple)],
      evRESP3: Read[Arr.Of[OrNull[Bulk]], (A1 *: A2 *: A3 *: A4 *: A5 *: A6 *: A7 *: A8 *: A9 *: A10 *: A11 *: A12 *: A13 *: EmptyTuple)],
      ev1: Tupled[A1 *: A2 *: A3 *: A4 *: A5 *: A6 *: A7 *: A8 *: A9 *: A10 *: A11 *: A12 *: A13 *: EmptyTuple, (A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13)]
  ): SingleRO.Splittable[(A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13)] =
    mget[A1 *: A2 *: A3 *: A4 *: A5 *: A6 *: A7 *: A8 *: A9 *: A10 *: A11 *: A12 *: A13 *: EmptyTuple](OneOrMoreKeys.unsafeFrom(key1 :: key2 :: key3 :: key4 :: key5 :: key6 :: key7 :: key8 :: key9 :: key10 :: key11 :: key12 :: key13 :: Nil)).map(ev1(_))
  final def mget[A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14](key1: Key, key2: Key, key3: Key, key4: Key, key5: Key, key6: Key, key7: Key, key8: Key, key9: Key, key10: Key, key11: Key, key12: Key, key13: Key, key14: Key)(
      implicit ev0: Read[Arr.Of[OrNullBulk[Bulk]], (A1 *: A2 *: A3 *: A4 *: A5 *: A6 *: A7 *: A8 *: A9 *: A10 *: A11 *: A12 *: A13 *: A14 *: EmptyTuple)],
      evRESP3: Read[Arr.Of[OrNull[Bulk]], (A1 *: A2 *: A3 *: A4 *: A5 *: A6 *: A7 *: A8 *: A9 *: A10 *: A11 *: A12 *: A13 *: A14 *: EmptyTuple)],
      ev1: Tupled[A1 *: A2 *: A3 *: A4 *: A5 *: A6 *: A7 *: A8 *: A9 *: A10 *: A11 *: A12 *: A13 *: A14 *: EmptyTuple, (A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14)]
  ): SingleRO.Splittable[(A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14)] =
    mget[A1 *: A2 *: A3 *: A4 *: A5 *: A6 *: A7 *: A8 *: A9 *: A10 *: A11 *: A12 *: A13 *: A14 *: EmptyTuple](OneOrMoreKeys.unsafeFrom(key1 :: key2 :: key3 :: key4 :: key5 :: key6 :: key7 :: key8 :: key9 :: key10 :: key11 :: key12 :: key13 :: key14 :: Nil)).map(ev1(_))
  final def mget[A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15](key1: Key, key2: Key, key3: Key, key4: Key, key5: Key, key6: Key, key7: Key, key8: Key, key9: Key, key10: Key, key11: Key, key12: Key, key13: Key, key14: Key, key15: Key)(
      implicit ev0: Read[Arr.Of[OrNullBulk[Bulk]], (A1 *: A2 *: A3 *: A4 *: A5 *: A6 *: A7 *: A8 *: A9 *: A10 *: A11 *: A12 *: A13 *: A14 *: A15 *: EmptyTuple)],
      evRESP3: Read[Arr.Of[OrNull[Bulk]], (A1 *: A2 *: A3 *: A4 *: A5 *: A6 *: A7 *: A8 *: A9 *: A10 *: A11 *: A12 *: A13 *: A14 *: A15 *: EmptyTuple)],
      ev1: Tupled[A1 *: A2 *: A3 *: A4 *: A5 *: A6 *: A7 *: A8 *: A9 *: A10 *: A11 *: A12 *: A13 *: A14 *: A15 *: EmptyTuple, (A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15)]
  ): SingleRO.Splittable[(A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15)] =
    mget[A1 *: A2 *: A3 *: A4 *: A5 *: A6 *: A7 *: A8 *: A9 *: A10 *: A11 *: A12 *: A13 *: A14 *: A15 *: EmptyTuple](OneOrMoreKeys.unsafeFrom(key1 :: key2 :: key3 :: key4 :: key5 :: key6 :: key7 :: key8 :: key9 :: key10 :: key11 :: key12 :: key13 :: key14 :: key15 :: Nil)).map(ev1(_))
  final def mget[A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, A16](key1: Key, key2: Key, key3: Key, key4: Key, key5: Key, key6: Key, key7: Key, key8: Key, key9: Key, key10: Key, key11: Key, key12: Key, key13: Key, key14: Key, key15: Key, key16: Key)(
      implicit ev0: Read[Arr.Of[OrNullBulk[Bulk]], (A1 *: A2 *: A3 *: A4 *: A5 *: A6 *: A7 *: A8 *: A9 *: A10 *: A11 *: A12 *: A13 *: A14 *: A15 *: A16 *: EmptyTuple)],
      evRESP3: Read[Arr.Of[OrNull[Bulk]], (A1 *: A2 *: A3 *: A4 *: A5 *: A6 *: A7 *: A8 *: A9 *: A10 *: A11 *: A12 *: A13 *: A14 *: A15 *: A16 *: EmptyTuple)],
      ev1: Tupled[A1 *: A2 *: A3 *: A4 *: A5 *: A6 *: A7 *: A8 *: A9 *: A10 *: A11 *: A12 *: A13 *: A14 *: A15 *: A16 *: EmptyTuple, (A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, A16)]
  ): SingleRO.Splittable[(A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, A16)] =
    mget[A1 *: A2 *: A3 *: A4 *: A5 *: A6 *: A7 *: A8 *: A9 *: A10 *: A11 *: A12 *: A13 *: A14 *: A15 *: A16 *: EmptyTuple](OneOrMoreKeys.unsafeFrom(key1 :: key2 :: key3 :: key4 :: key5 :: key6 :: key7 :: key8 :: key9 :: key10 :: key11 :: key12 :: key13 :: key14 :: key15 :: key16 :: Nil)).map(ev1(_))
  final def mget[A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, A16, A17](key1: Key, key2: Key, key3: Key, key4: Key, key5: Key, key6: Key, key7: Key, key8: Key, key9: Key, key10: Key, key11: Key, key12: Key, key13: Key, key14: Key, key15: Key, key16: Key, key17: Key)(
      implicit ev0: Read[Arr.Of[OrNullBulk[Bulk]], (A1 *: A2 *: A3 *: A4 *: A5 *: A6 *: A7 *: A8 *: A9 *: A10 *: A11 *: A12 *: A13 *: A14 *: A15 *: A16 *: A17 *: EmptyTuple)],
      evRESP3: Read[Arr.Of[OrNull[Bulk]], (A1 *: A2 *: A3 *: A4 *: A5 *: A6 *: A7 *: A8 *: A9 *: A10 *: A11 *: A12 *: A13 *: A14 *: A15 *: A16 *: A17 *: EmptyTuple)],
      ev1: Tupled[A1 *: A2 *: A3 *: A4 *: A5 *: A6 *: A7 *: A8 *: A9 *: A10 *: A11 *: A12 *: A13 *: A14 *: A15 *: A16 *: A17 *: EmptyTuple, (A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, A16, A17)]
  ): SingleRO.Splittable[(A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, A16, A17)] =
    mget[A1 *: A2 *: A3 *: A4 *: A5 *: A6 *: A7 *: A8 *: A9 *: A10 *: A11 *: A12 *: A13 *: A14 *: A15 *: A16 *: A17 *: EmptyTuple](OneOrMoreKeys.unsafeFrom(key1 :: key2 :: key3 :: key4 :: key5 :: key6 :: key7 :: key8 :: key9 :: key10 :: key11 :: key12 :: key13 :: key14 :: key15 :: key16 :: key17 :: Nil)).map(ev1(_))
  final def mget[A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, A16, A17, A18](key1: Key, key2: Key, key3: Key, key4: Key, key5: Key, key6: Key, key7: Key, key8: Key, key9: Key, key10: Key, key11: Key, key12: Key, key13: Key, key14: Key, key15: Key, key16: Key, key17: Key, key18: Key)(
      implicit ev0: Read[Arr.Of[OrNullBulk[Bulk]], (A1 *: A2 *: A3 *: A4 *: A5 *: A6 *: A7 *: A8 *: A9 *: A10 *: A11 *: A12 *: A13 *: A14 *: A15 *: A16 *: A17 *: A18 *: EmptyTuple)],
      evRESP3: Read[Arr.Of[OrNull[Bulk]], (A1 *: A2 *: A3 *: A4 *: A5 *: A6 *: A7 *: A8 *: A9 *: A10 *: A11 *: A12 *: A13 *: A14 *: A15 *: A16 *: A17 *: A18 *: EmptyTuple)],
      ev1: Tupled[A1 *: A2 *: A3 *: A4 *: A5 *: A6 *: A7 *: A8 *: A9 *: A10 *: A11 *: A12 *: A13 *: A14 *: A15 *: A16 *: A17 *: A18 *: EmptyTuple, (A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, A16, A17, A18)]
  ): SingleRO.Splittable[(A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, A16, A17, A18)] =
    mget[A1 *: A2 *: A3 *: A4 *: A5 *: A6 *: A7 *: A8 *: A9 *: A10 *: A11 *: A12 *: A13 *: A14 *: A15 *: A16 *: A17 *: A18 *: EmptyTuple](OneOrMoreKeys.unsafeFrom(key1 :: key2 :: key3 :: key4 :: key5 :: key6 :: key7 :: key8 :: key9 :: key10 :: key11 :: key12 :: key13 :: key14 :: key15 :: key16 :: key17 :: key18 :: Nil)).map(ev1(_))
  final def mget[A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, A16, A17, A18, A19](key1: Key, key2: Key, key3: Key, key4: Key, key5: Key, key6: Key, key7: Key, key8: Key, key9: Key, key10: Key, key11: Key, key12: Key, key13: Key, key14: Key, key15: Key, key16: Key, key17: Key, key18: Key, key19: Key)(
      implicit ev0: Read[Arr.Of[OrNullBulk[Bulk]], (A1 *: A2 *: A3 *: A4 *: A5 *: A6 *: A7 *: A8 *: A9 *: A10 *: A11 *: A12 *: A13 *: A14 *: A15 *: A16 *: A17 *: A18 *: A19 *: EmptyTuple)],
      evRESP3: Read[Arr.Of[OrNull[Bulk]], (A1 *: A2 *: A3 *: A4 *: A5 *: A6 *: A7 *: A8 *: A9 *: A10 *: A11 *: A12 *: A13 *: A14 *: A15 *: A16 *: A17 *: A18 *: A19 *: EmptyTuple)],
      ev1: Tupled[A1 *: A2 *: A3 *: A4 *: A5 *: A6 *: A7 *: A8 *: A9 *: A10 *: A11 *: A12 *: A13 *: A14 *: A15 *: A16 *: A17 *: A18 *: A19 *: EmptyTuple, (A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, A16, A17, A18, A19)]
  ): SingleRO.Splittable[(A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, A16, A17, A18, A19)] =
    mget[A1 *: A2 *: A3 *: A4 *: A5 *: A6 *: A7 *: A8 *: A9 *: A10 *: A11 *: A12 *: A13 *: A14 *: A15 *: A16 *: A17 *: A18 *: A19 *: EmptyTuple](OneOrMoreKeys.unsafeFrom(key1 :: key2 :: key3 :: key4 :: key5 :: key6 :: key7 :: key8 :: key9 :: key10 :: key11 :: key12 :: key13 :: key14 :: key15 :: key16 :: key17 :: key18 :: key19 :: Nil)).map(ev1(_))
  final def mget[A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, A16, A17, A18, A19, A20](key1: Key, key2: Key, key3: Key, key4: Key, key5: Key, key6: Key, key7: Key, key8: Key, key9: Key, key10: Key, key11: Key, key12: Key, key13: Key, key14: Key, key15: Key, key16: Key, key17: Key, key18: Key, key19: Key, key20: Key)(
      implicit ev0: Read[Arr.Of[OrNullBulk[Bulk]], (A1 *: A2 *: A3 *: A4 *: A5 *: A6 *: A7 *: A8 *: A9 *: A10 *: A11 *: A12 *: A13 *: A14 *: A15 *: A16 *: A17 *: A18 *: A19 *: A20 *: EmptyTuple)],
      evRESP3: Read[Arr.Of[OrNull[Bulk]], (A1 *: A2 *: A3 *: A4 *: A5 *: A6 *: A7 *: A8 *: A9 *: A10 *: A11 *: A12 *: A13 *: A14 *: A15 *: A16 *: A17 *: A18 *: A19 *: A20 *: EmptyTuple)],
      ev1: Tupled[A1 *: A2 *: A3 *: A4 *: A5 *: A6 *: A7 *: A8 *: A9 *: A10 *: A11 *: A12 *: A13 *: A14 *: A15 *: A16 *: A17 *: A18 *: A19 *: A20 *: EmptyTuple, (A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, A16, A17, A18, A19, A20)]
  ): SingleRO.Splittable[(A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, A16, A17, A18, A19, A20)] =
    mget[A1 *: A2 *: A3 *: A4 *: A5 *: A6 *: A7 *: A8 *: A9 *: A10 *: A11 *: A12 *: A13 *: A14 *: A15 *: A16 *: A17 *: A18 *: A19 *: A20 *: EmptyTuple](OneOrMoreKeys.unsafeFrom(key1 :: key2 :: key3 :: key4 :: key5 :: key6 :: key7 :: key8 :: key9 :: key10 :: key11 :: key12 :: key13 :: key14 :: key15 :: key16 :: key17 :: key18 :: key19 :: key20 :: Nil)).map(ev1(_))
  final def mget[A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, A16, A17, A18, A19, A20, A21](key1: Key, key2: Key, key3: Key, key4: Key, key5: Key, key6: Key, key7: Key, key8: Key, key9: Key, key10: Key, key11: Key, key12: Key, key13: Key, key14: Key, key15: Key, key16: Key, key17: Key, key18: Key, key19: Key, key20: Key, key21: Key)(
      implicit ev0: Read[Arr.Of[OrNullBulk[Bulk]], (A1 *: A2 *: A3 *: A4 *: A5 *: A6 *: A7 *: A8 *: A9 *: A10 *: A11 *: A12 *: A13 *: A14 *: A15 *: A16 *: A17 *: A18 *: A19 *: A20 *: A21 *: EmptyTuple)],
      evRESP3: Read[Arr.Of[OrNull[Bulk]], (A1 *: A2 *: A3 *: A4 *: A5 *: A6 *: A7 *: A8 *: A9 *: A10 *: A11 *: A12 *: A13 *: A14 *: A15 *: A16 *: A17 *: A18 *: A19 *: A20 *: A21 *: EmptyTuple)],
      ev1: Tupled[A1 *: A2 *: A3 *: A4 *: A5 *: A6 *: A7 *: A8 *: A9 *: A10 *: A11 *: A12 *: A13 *: A14 *: A15 *: A16 *: A17 *: A18 *: A19 *: A20 *: A21 *: EmptyTuple, (A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, A16, A17, A18, A19, A20, A21)]
  ): SingleRO.Splittable[(A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, A16, A17, A18, A19, A20, A21)] =
    mget[A1 *: A2 *: A3 *: A4 *: A5 *: A6 *: A7 *: A8 *: A9 *: A10 *: A11 *: A12 *: A13 *: A14 *: A15 *: A16 *: A17 *: A18 *: A19 *: A20 *: A21 *: EmptyTuple](OneOrMoreKeys.unsafeFrom(key1 :: key2 :: key3 :: key4 :: key5 :: key6 :: key7 :: key8 :: key9 :: key10 :: key11 :: key12 :: key13 :: key14 :: key15 :: key16 :: key17 :: key18 :: key19 :: key20 :: key21 :: Nil)).map(ev1(_))
  final def mget[A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, A16, A17, A18, A19, A20, A21, A22](key1: Key, key2: Key, key3: Key, key4: Key, key5: Key, key6: Key, key7: Key, key8: Key, key9: Key, key10: Key, key11: Key, key12: Key, key13: Key, key14: Key, key15: Key, key16: Key, key17: Key, key18: Key, key19: Key, key20: Key, key21: Key, key22: Key)(
      implicit ev0: Read[Arr.Of[OrNullBulk[Bulk]], (A1 *: A2 *: A3 *: A4 *: A5 *: A6 *: A7 *: A8 *: A9 *: A10 *: A11 *: A12 *: A13 *: A14 *: A15 *: A16 *: A17 *: A18 *: A19 *: A20 *: A21 *: A22 *: EmptyTuple)],
      evRESP3: Read[Arr.Of[OrNull[Bulk]], (A1 *: A2 *: A3 *: A4 *: A5 *: A6 *: A7 *: A8 *: A9 *: A10 *: A11 *: A12 *: A13 *: A14 *: A15 *: A16 *: A17 *: A18 *: A19 *: A20 *: A21 *: A22 *: EmptyTuple)],
      ev1: Tupled[A1 *: A2 *: A3 *: A4 *: A5 *: A6 *: A7 *: A8 *: A9 *: A10 *: A11 *: A12 *: A13 *: A14 *: A15 *: A16 *: A17 *: A18 *: A19 *: A20 *: A21 *: A22 *: EmptyTuple, (A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, A16, A17, A18, A19, A20, A21, A22)]
  ): SingleRO.Splittable[(A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, A16, A17, A18, A19, A20, A21, A22)] =
    mget[A1 *: A2 *: A3 *: A4 *: A5 *: A6 *: A7 *: A8 *: A9 *: A10 *: A11 *: A12 *: A13 *: A14 *: A15 *: A16 *: A17 *: A18 *: A19 *: A20 *: A21 *: A22 *: EmptyTuple](OneOrMoreKeys.unsafeFrom(key1 :: key2 :: key3 :: key4 :: key5 :: key6 :: key7 :: key8 :: key9 :: key10 :: key11 :: key12 :: key13 :: key14 :: key15 :: key16 :: key17 :: key18 :: key19 :: key20 :: key21 :: key22 :: Nil)).map(ev1(_))

  //MSET
  final def mset[A1: Show](key1: Key, value1: A1): Single.Splittable[OK] =
    mset((key1, value1) *: EmptyTuple)
  final def mset[A1: Show, A2: Show](key1: Key, value1: A1, key2: Key, value2: A2): Single.Splittable[OK] =
    mset((key1, value1) *: (key2, value2) *: EmptyTuple)
  final def mset[A1: Show, A2: Show, A3: Show](key1: Key, value1: A1, key2: Key, value2: A2, key3: Key, value3: A3): Single.Splittable[OK] =
    mset((key1, value1) *: (key2, value2) *: (key3, value3) *: EmptyTuple)
  final def mset[A1: Show, A2: Show, A3: Show, A4: Show](key1: Key, value1: A1, key2: Key, value2: A2, key3: Key, value3: A3, key4: Key, value4: A4): Single.Splittable[OK] =
    mset((key1, value1) *: (key2, value2) *: (key3, value3) *: (key4, value4) *: EmptyTuple)
  final def mset[A1: Show, A2: Show, A3: Show, A4: Show, A5: Show](key1: Key, value1: A1, key2: Key, value2: A2, key3: Key, value3: A3, key4: Key, value4: A4, key5: Key, value5: A5): Single.Splittable[OK] =
    mset((key1, value1) *: (key2, value2) *: (key3, value3) *: (key4, value4) *: (key5, value5) *: EmptyTuple)
  final def mset[A1: Show, A2: Show, A3: Show, A4: Show, A5: Show, A6: Show](key1: Key, value1: A1, key2: Key, value2: A2, key3: Key, value3: A3, key4: Key, value4: A4, key5: Key, value5: A5, key6: Key, value6: A6): Single.Splittable[OK] =
    mset((key1, value1) *: (key2, value2) *: (key3, value3) *: (key4, value4) *: (key5, value5) *: (key6, value6) *: EmptyTuple)
  final def mset[A1: Show, A2: Show, A3: Show, A4: Show, A5: Show, A6: Show, A7: Show](key1: Key, value1: A1, key2: Key, value2: A2, key3: Key, value3: A3, key4: Key, value4: A4, key5: Key, value5: A5, key6: Key, value6: A6, key7: Key, value7: A7): Single.Splittable[OK] =
    mset((key1, value1) *: (key2, value2) *: (key3, value3) *: (key4, value4) *: (key5, value5) *: (key6, value6) *: (key7, value7) *: EmptyTuple)
  final def mset[A1: Show, A2: Show, A3: Show, A4: Show, A5: Show, A6: Show, A7: Show, A8: Show](key1: Key, value1: A1, key2: Key, value2: A2, key3: Key, value3: A3, key4: Key, value4: A4, key5: Key, value5: A5, key6: Key, value6: A6, key7: Key, value7: A7, key8: Key, value8: A8): Single.Splittable[OK] =
    mset((key1, value1) *: (key2, value2) *: (key3, value3) *: (key4, value4) *: (key5, value5) *: (key6, value6) *: (key7, value7) *: (key8, value8) *: EmptyTuple)
  final def mset[A1: Show, A2: Show, A3: Show, A4: Show, A5: Show, A6: Show, A7: Show, A8: Show, A9: Show](key1: Key, value1: A1, key2: Key, value2: A2, key3: Key, value3: A3, key4: Key, value4: A4, key5: Key, value5: A5, key6: Key, value6: A6, key7: Key, value7: A7, key8: Key, value8: A8, key9: Key, value9: A9): Single.Splittable[OK] =
    mset((key1, value1) *: (key2, value2) *: (key3, value3) *: (key4, value4) *: (key5, value5) *: (key6, value6) *: (key7, value7) *: (key8, value8) *: (key9, value9) *: EmptyTuple)
  final def mset[A1: Show, A2: Show, A3: Show, A4: Show, A5: Show, A6: Show, A7: Show, A8: Show, A9: Show, A10: Show](key1: Key, value1: A1, key2: Key, value2: A2, key3: Key, value3: A3, key4: Key, value4: A4, key5: Key, value5: A5, key6: Key, value6: A6, key7: Key, value7: A7, key8: Key, value8: A8, key9: Key, value9: A9, key10: Key, value10: A10): Single.Splittable[OK] =
    mset((key1, value1) *: (key2, value2) *: (key3, value3) *: (key4, value4) *: (key5, value5) *: (key6, value6) *: (key7, value7) *: (key8, value8) *: (key9, value9) *: (key10, value10) *: EmptyTuple)
  final def mset[A1: Show, A2: Show, A3: Show, A4: Show, A5: Show, A6: Show, A7: Show, A8: Show, A9: Show, A10: Show, A11: Show](key1: Key, value1: A1, key2: Key, value2: A2, key3: Key, value3: A3, key4: Key, value4: A4, key5: Key, value5: A5, key6: Key, value6: A6, key7: Key, value7: A7, key8: Key, value8: A8, key9: Key, value9: A9, key10: Key, value10: A10, key11: Key, value11: A11): Single.Splittable[OK] =
    mset((key1, value1) *: (key2, value2) *: (key3, value3) *: (key4, value4) *: (key5, value5) *: (key6, value6) *: (key7, value7) *: (key8, value8) *: (key9, value9) *: (key10, value10) *: (key11, value11) *: EmptyTuple)
  final def mset[A1: Show, A2: Show, A3: Show, A4: Show, A5: Show, A6: Show, A7: Show, A8: Show, A9: Show, A10: Show, A11: Show, A12: Show](key1: Key, value1: A1, key2: Key, value2: A2, key3: Key, value3: A3, key4: Key, value4: A4, key5: Key, value5: A5, key6: Key, value6: A6, key7: Key, value7: A7, key8: Key, value8: A8, key9: Key, value9: A9, key10: Key, value10: A10, key11: Key, value11: A11, key12: Key, value12: A12): Single.Splittable[OK] =
    mset((key1, value1) *: (key2, value2) *: (key3, value3) *: (key4, value4) *: (key5, value5) *: (key6, value6) *: (key7, value7) *: (key8, value8) *: (key9, value9) *: (key10, value10) *: (key11, value11) *: (key12, value12) *: EmptyTuple)
  final def mset[A1: Show, A2: Show, A3: Show, A4: Show, A5: Show, A6: Show, A7: Show, A8: Show, A9: Show, A10: Show, A11: Show, A12: Show, A13: Show](key1: Key, value1: A1, key2: Key, value2: A2, key3: Key, value3: A3, key4: Key, value4: A4, key5: Key, value5: A5, key6: Key, value6: A6, key7: Key, value7: A7, key8: Key, value8: A8, key9: Key, value9: A9, key10: Key, value10: A10, key11: Key, value11: A11, key12: Key, value12: A12, key13: Key, value13: A13): Single.Splittable[OK] =
    mset((key1, value1) *: (key2, value2) *: (key3, value3) *: (key4, value4) *: (key5, value5) *: (key6, value6) *: (key7, value7) *: (key8, value8) *: (key9, value9) *: (key10, value10) *: (key11, value11) *: (key12, value12) *: (key13, value13) *: EmptyTuple)
  final def mset[A1: Show, A2: Show, A3: Show, A4: Show, A5: Show, A6: Show, A7: Show, A8: Show, A9: Show, A10: Show, A11: Show, A12: Show, A13: Show, A14: Show](key1: Key, value1: A1, key2: Key, value2: A2, key3: Key, value3: A3, key4: Key, value4: A4, key5: Key, value5: A5, key6: Key, value6: A6, key7: Key, value7: A7, key8: Key, value8: A8, key9: Key, value9: A9, key10: Key, value10: A10, key11: Key, value11: A11, key12: Key, value12: A12, key13: Key, value13: A13, key14: Key, value14: A14): Single.Splittable[OK] =
    mset((key1, value1) *: (key2, value2) *: (key3, value3) *: (key4, value4) *: (key5, value5) *: (key6, value6) *: (key7, value7) *: (key8, value8) *: (key9, value9) *: (key10, value10) *: (key11, value11) *: (key12, value12) *: (key13, value13) *: (key14, value14) *: EmptyTuple)
  final def mset[A1: Show, A2: Show, A3: Show, A4: Show, A5: Show, A6: Show, A7: Show, A8: Show, A9: Show, A10: Show, A11: Show, A12: Show, A13: Show, A14: Show, A15: Show](key1: Key, value1: A1, key2: Key, value2: A2, key3: Key, value3: A3, key4: Key, value4: A4, key5: Key, value5: A5, key6: Key, value6: A6, key7: Key, value7: A7, key8: Key, value8: A8, key9: Key, value9: A9, key10: Key, value10: A10, key11: Key, value11: A11, key12: Key, value12: A12, key13: Key, value13: A13, key14: Key, value14: A14, key15: Key, value15: A15): Single.Splittable[OK] =
    mset((key1, value1) *: (key2, value2) *: (key3, value3) *: (key4, value4) *: (key5, value5) *: (key6, value6) *: (key7, value7) *: (key8, value8) *: (key9, value9) *: (key10, value10) *: (key11, value11) *: (key12, value12) *: (key13, value13) *: (key14, value14) *: (key15, value15) *: EmptyTuple)
  final def mset[A1: Show, A2: Show, A3: Show, A4: Show, A5: Show, A6: Show, A7: Show, A8: Show, A9: Show, A10: Show, A11: Show, A12: Show, A13: Show, A14: Show, A15: Show, A16: Show](key1: Key, value1: A1, key2: Key, value2: A2, key3: Key, value3: A3, key4: Key, value4: A4, key5: Key, value5: A5, key6: Key, value6: A6, key7: Key, value7: A7, key8: Key, value8: A8, key9: Key, value9: A9, key10: Key, value10: A10, key11: Key, value11: A11, key12: Key, value12: A12, key13: Key, value13: A13, key14: Key, value14: A14, key15: Key, value15: A15, key16: Key, value16: A16): Single.Splittable[OK] =
    mset((key1, value1) *: (key2, value2) *: (key3, value3) *: (key4, value4) *: (key5, value5) *: (key6, value6) *: (key7, value7) *: (key8, value8) *: (key9, value9) *: (key10, value10) *: (key11, value11) *: (key12, value12) *: (key13, value13) *: (key14, value14) *: (key15, value15) *: (key16, value16) *: EmptyTuple)
  final def mset[A1: Show, A2: Show, A3: Show, A4: Show, A5: Show, A6: Show, A7: Show, A8: Show, A9: Show, A10: Show, A11: Show, A12: Show, A13: Show, A14: Show, A15: Show, A16: Show, A17: Show](key1: Key, value1: A1, key2: Key, value2: A2, key3: Key, value3: A3, key4: Key, value4: A4, key5: Key, value5: A5, key6: Key, value6: A6, key7: Key, value7: A7, key8: Key, value8: A8, key9: Key, value9: A9, key10: Key, value10: A10, key11: Key, value11: A11, key12: Key, value12: A12, key13: Key, value13: A13, key14: Key, value14: A14, key15: Key, value15: A15, key16: Key, value16: A16, key17: Key, value17: A17): Single.Splittable[OK] =
    mset((key1, value1) *: (key2, value2) *: (key3, value3) *: (key4, value4) *: (key5, value5) *: (key6, value6) *: (key7, value7) *: (key8, value8) *: (key9, value9) *: (key10, value10) *: (key11, value11) *: (key12, value12) *: (key13, value13) *: (key14, value14) *: (key15, value15) *: (key16, value16) *: (key17, value17) *: EmptyTuple)
  final def mset[A1: Show, A2: Show, A3: Show, A4: Show, A5: Show, A6: Show, A7: Show, A8: Show, A9: Show, A10: Show, A11: Show, A12: Show, A13: Show, A14: Show, A15: Show, A16: Show, A17: Show, A18: Show](key1: Key, value1: A1, key2: Key, value2: A2, key3: Key, value3: A3, key4: Key, value4: A4, key5: Key, value5: A5, key6: Key, value6: A6, key7: Key, value7: A7, key8: Key, value8: A8, key9: Key, value9: A9, key10: Key, value10: A10, key11: Key, value11: A11, key12: Key, value12: A12, key13: Key, value13: A13, key14: Key, value14: A14, key15: Key, value15: A15, key16: Key, value16: A16, key17: Key, value17: A17, key18: Key, value18: A18): Single.Splittable[OK] =
    mset((key1, value1) *: (key2, value2) *: (key3, value3) *: (key4, value4) *: (key5, value5) *: (key6, value6) *: (key7, value7) *: (key8, value8) *: (key9, value9) *: (key10, value10) *: (key11, value11) *: (key12, value12) *: (key13, value13) *: (key14, value14) *: (key15, value15) *: (key16, value16) *: (key17, value17) *: (key18, value18) *: EmptyTuple)
  final def mset[A1: Show, A2: Show, A3: Show, A4: Show, A5: Show, A6: Show, A7: Show, A8: Show, A9: Show, A10: Show, A11: Show, A12: Show, A13: Show, A14: Show, A15: Show, A16: Show, A17: Show, A18: Show, A19: Show](key1: Key, value1: A1, key2: Key, value2: A2, key3: Key, value3: A3, key4: Key, value4: A4, key5: Key, value5: A5, key6: Key, value6: A6, key7: Key, value7: A7, key8: Key, value8: A8, key9: Key, value9: A9, key10: Key, value10: A10, key11: Key, value11: A11, key12: Key, value12: A12, key13: Key, value13: A13, key14: Key, value14: A14, key15: Key, value15: A15, key16: Key, value16: A16, key17: Key, value17: A17, key18: Key, value18: A18, key19: Key, value19: A19): Single.Splittable[OK] =
    mset((key1, value1) *: (key2, value2) *: (key3, value3) *: (key4, value4) *: (key5, value5) *: (key6, value6) *: (key7, value7) *: (key8, value8) *: (key9, value9) *: (key10, value10) *: (key11, value11) *: (key12, value12) *: (key13, value13) *: (key14, value14) *: (key15, value15) *: (key16, value16) *: (key17, value17) *: (key18, value18) *: (key19, value19) *: EmptyTuple)
  final def mset[A1: Show, A2: Show, A3: Show, A4: Show, A5: Show, A6: Show, A7: Show, A8: Show, A9: Show, A10: Show, A11: Show, A12: Show, A13: Show, A14: Show, A15: Show, A16: Show, A17: Show, A18: Show, A19: Show, A20: Show](key1: Key, value1: A1, key2: Key, value2: A2, key3: Key, value3: A3, key4: Key, value4: A4, key5: Key, value5: A5, key6: Key, value6: A6, key7: Key, value7: A7, key8: Key, value8: A8, key9: Key, value9: A9, key10: Key, value10: A10, key11: Key, value11: A11, key12: Key, value12: A12, key13: Key, value13: A13, key14: Key, value14: A14, key15: Key, value15: A15, key16: Key, value16: A16, key17: Key, value17: A17, key18: Key, value18: A18, key19: Key, value19: A19, key20: Key, value20: A20): Single.Splittable[OK] =
    mset((key1, value1) *: (key2, value2) *: (key3, value3) *: (key4, value4) *: (key5, value5) *: (key6, value6) *: (key7, value7) *: (key8, value8) *: (key9, value9) *: (key10, value10) *: (key11, value11) *: (key12, value12) *: (key13, value13) *: (key14, value14) *: (key15, value15) *: (key16, value16) *: (key17, value17) *: (key18, value18) *: (key19, value19) *: (key20, value20) *: EmptyTuple)
  final def mset[A1: Show, A2: Show, A3: Show, A4: Show, A5: Show, A6: Show, A7: Show, A8: Show, A9: Show, A10: Show, A11: Show, A12: Show, A13: Show, A14: Show, A15: Show, A16: Show, A17: Show, A18: Show, A19: Show, A20: Show, A21: Show](key1: Key, value1: A1, key2: Key, value2: A2, key3: Key, value3: A3, key4: Key, value4: A4, key5: Key, value5: A5, key6: Key, value6: A6, key7: Key, value7: A7, key8: Key, value8: A8, key9: Key, value9: A9, key10: Key, value10: A10, key11: Key, value11: A11, key12: Key, value12: A12, key13: Key, value13: A13, key14: Key, value14: A14, key15: Key, value15: A15, key16: Key, value16: A16, key17: Key, value17: A17, key18: Key, value18: A18, key19: Key, value19: A19, key20: Key, value20: A20, key21: Key, value21: A21): Single.Splittable[OK] =
    mset((key1, value1) *: (key2, value2) *: (key3, value3) *: (key4, value4) *: (key5, value5) *: (key6, value6) *: (key7, value7) *: (key8, value8) *: (key9, value9) *: (key10, value10) *: (key11, value11) *: (key12, value12) *: (key13, value13) *: (key14, value14) *: (key15, value15) *: (key16, value16) *: (key17, value17) *: (key18, value18) *: (key19, value19) *: (key20, value20) *: (key21, value21) *: EmptyTuple)
  final def mset[A1: Show, A2: Show, A3: Show, A4: Show, A5: Show, A6: Show, A7: Show, A8: Show, A9: Show, A10: Show, A11: Show, A12: Show, A13: Show, A14: Show, A15: Show, A16: Show, A17: Show, A18: Show, A19: Show, A20: Show, A21: Show, A22: Show](key1: Key, value1: A1, key2: Key, value2: A2, key3: Key, value3: A3, key4: Key, value4: A4, key5: Key, value5: A5, key6: Key, value6: A6, key7: Key, value7: A7, key8: Key, value8: A8, key9: Key, value9: A9, key10: Key, value10: A10, key11: Key, value11: A11, key12: Key, value12: A12, key13: Key, value13: A13, key14: Key, value14: A14, key15: Key, value15: A15, key16: Key, value16: A16, key17: Key, value17: A17, key18: Key, value18: A18, key19: Key, value19: A19, key20: Key, value20: A20, key21: Key, value21: A21, key22: Key, value22: A22): Single.Splittable[OK] =
    mset((key1, value1) *: (key2, value2) *: (key3, value3) *: (key4, value4) *: (key5, value5) *: (key6, value6) *: (key7, value7) *: (key8, value8) *: (key9, value9) *: (key10, value10) *: (key11, value11) *: (key12, value12) *: (key13, value13) *: (key14, value14) *: (key15, value15) *: (key16, value16) *: (key17, value17) *: (key18, value18) *: (key19, value19) *: (key20, value20) *: (key21, value21) *: (key22, value22) *: EmptyTuple)

  //MSETNX
  final def msetnx[A1: Show](key1: Key, value1: A1): Single[Boolean] =
    msetnx((key1, value1) *: EmptyTuple)
  final def msetnx[A1: Show, A2: Show](key1: Key, value1: A1, key2: Key, value2: A2): Single[Boolean] =
    msetnx((key1, value1) *: (key2, value2) *: EmptyTuple)
  final def msetnx[A1: Show, A2: Show, A3: Show](key1: Key, value1: A1, key2: Key, value2: A2, key3: Key, value3: A3): Single[Boolean] =
    msetnx((key1, value1) *: (key2, value2) *: (key3, value3) *: EmptyTuple)
  final def msetnx[A1: Show, A2: Show, A3: Show, A4: Show](key1: Key, value1: A1, key2: Key, value2: A2, key3: Key, value3: A3, key4: Key, value4: A4): Single[Boolean] =
    msetnx((key1, value1) *: (key2, value2) *: (key3, value3) *: (key4, value4) *: EmptyTuple)
  final def msetnx[A1: Show, A2: Show, A3: Show, A4: Show, A5: Show](key1: Key, value1: A1, key2: Key, value2: A2, key3: Key, value3: A3, key4: Key, value4: A4, key5: Key, value5: A5): Single[Boolean] =
    msetnx((key1, value1) *: (key2, value2) *: (key3, value3) *: (key4, value4) *: (key5, value5) *: EmptyTuple)
  final def msetnx[A1: Show, A2: Show, A3: Show, A4: Show, A5: Show, A6: Show](key1: Key, value1: A1, key2: Key, value2: A2, key3: Key, value3: A3, key4: Key, value4: A4, key5: Key, value5: A5, key6: Key, value6: A6): Single[Boolean] =
    msetnx((key1, value1) *: (key2, value2) *: (key3, value3) *: (key4, value4) *: (key5, value5) *: (key6, value6) *: EmptyTuple)
  final def msetnx[A1: Show, A2: Show, A3: Show, A4: Show, A5: Show, A6: Show, A7: Show](key1: Key, value1: A1, key2: Key, value2: A2, key3: Key, value3: A3, key4: Key, value4: A4, key5: Key, value5: A5, key6: Key, value6: A6, key7: Key, value7: A7): Single[Boolean] =
    msetnx((key1, value1) *: (key2, value2) *: (key3, value3) *: (key4, value4) *: (key5, value5) *: (key6, value6) *: (key7, value7) *: EmptyTuple)
  final def msetnx[A1: Show, A2: Show, A3: Show, A4: Show, A5: Show, A6: Show, A7: Show, A8: Show](key1: Key, value1: A1, key2: Key, value2: A2, key3: Key, value3: A3, key4: Key, value4: A4, key5: Key, value5: A5, key6: Key, value6: A6, key7: Key, value7: A7, key8: Key, value8: A8): Single[Boolean] =
    msetnx((key1, value1) *: (key2, value2) *: (key3, value3) *: (key4, value4) *: (key5, value5) *: (key6, value6) *: (key7, value7) *: (key8, value8) *: EmptyTuple)
  final def msetnx[A1: Show, A2: Show, A3: Show, A4: Show, A5: Show, A6: Show, A7: Show, A8: Show, A9: Show](key1: Key, value1: A1, key2: Key, value2: A2, key3: Key, value3: A3, key4: Key, value4: A4, key5: Key, value5: A5, key6: Key, value6: A6, key7: Key, value7: A7, key8: Key, value8: A8, key9: Key, value9: A9): Single[Boolean] =
    msetnx((key1, value1) *: (key2, value2) *: (key3, value3) *: (key4, value4) *: (key5, value5) *: (key6, value6) *: (key7, value7) *: (key8, value8) *: (key9, value9) *: EmptyTuple)
  final def msetnx[A1: Show, A2: Show, A3: Show, A4: Show, A5: Show, A6: Show, A7: Show, A8: Show, A9: Show, A10: Show](key1: Key, value1: A1, key2: Key, value2: A2, key3: Key, value3: A3, key4: Key, value4: A4, key5: Key, value5: A5, key6: Key, value6: A6, key7: Key, value7: A7, key8: Key, value8: A8, key9: Key, value9: A9, key10: Key, value10: A10): Single[Boolean] =
    msetnx((key1, value1) *: (key2, value2) *: (key3, value3) *: (key4, value4) *: (key5, value5) *: (key6, value6) *: (key7, value7) *: (key8, value8) *: (key9, value9) *: (key10, value10) *: EmptyTuple)
  final def msetnx[A1: Show, A2: Show, A3: Show, A4: Show, A5: Show, A6: Show, A7: Show, A8: Show, A9: Show, A10: Show, A11: Show](key1: Key, value1: A1, key2: Key, value2: A2, key3: Key, value3: A3, key4: Key, value4: A4, key5: Key, value5: A5, key6: Key, value6: A6, key7: Key, value7: A7, key8: Key, value8: A8, key9: Key, value9: A9, key10: Key, value10: A10, key11: Key, value11: A11): Single[Boolean] =
    msetnx((key1, value1) *: (key2, value2) *: (key3, value3) *: (key4, value4) *: (key5, value5) *: (key6, value6) *: (key7, value7) *: (key8, value8) *: (key9, value9) *: (key10, value10) *: (key11, value11) *: EmptyTuple)
  final def msetnx[A1: Show, A2: Show, A3: Show, A4: Show, A5: Show, A6: Show, A7: Show, A8: Show, A9: Show, A10: Show, A11: Show, A12: Show](key1: Key, value1: A1, key2: Key, value2: A2, key3: Key, value3: A3, key4: Key, value4: A4, key5: Key, value5: A5, key6: Key, value6: A6, key7: Key, value7: A7, key8: Key, value8: A8, key9: Key, value9: A9, key10: Key, value10: A10, key11: Key, value11: A11, key12: Key, value12: A12): Single[Boolean] =
    msetnx((key1, value1) *: (key2, value2) *: (key3, value3) *: (key4, value4) *: (key5, value5) *: (key6, value6) *: (key7, value7) *: (key8, value8) *: (key9, value9) *: (key10, value10) *: (key11, value11) *: (key12, value12) *: EmptyTuple)
  final def msetnx[A1: Show, A2: Show, A3: Show, A4: Show, A5: Show, A6: Show, A7: Show, A8: Show, A9: Show, A10: Show, A11: Show, A12: Show, A13: Show](key1: Key, value1: A1, key2: Key, value2: A2, key3: Key, value3: A3, key4: Key, value4: A4, key5: Key, value5: A5, key6: Key, value6: A6, key7: Key, value7: A7, key8: Key, value8: A8, key9: Key, value9: A9, key10: Key, value10: A10, key11: Key, value11: A11, key12: Key, value12: A12, key13: Key, value13: A13): Single[Boolean] =
    msetnx((key1, value1) *: (key2, value2) *: (key3, value3) *: (key4, value4) *: (key5, value5) *: (key6, value6) *: (key7, value7) *: (key8, value8) *: (key9, value9) *: (key10, value10) *: (key11, value11) *: (key12, value12) *: (key13, value13) *: EmptyTuple)
  final def msetnx[A1: Show, A2: Show, A3: Show, A4: Show, A5: Show, A6: Show, A7: Show, A8: Show, A9: Show, A10: Show, A11: Show, A12: Show, A13: Show, A14: Show](key1: Key, value1: A1, key2: Key, value2: A2, key3: Key, value3: A3, key4: Key, value4: A4, key5: Key, value5: A5, key6: Key, value6: A6, key7: Key, value7: A7, key8: Key, value8: A8, key9: Key, value9: A9, key10: Key, value10: A10, key11: Key, value11: A11, key12: Key, value12: A12, key13: Key, value13: A13, key14: Key, value14: A14): Single[Boolean] =
    msetnx((key1, value1) *: (key2, value2) *: (key3, value3) *: (key4, value4) *: (key5, value5) *: (key6, value6) *: (key7, value7) *: (key8, value8) *: (key9, value9) *: (key10, value10) *: (key11, value11) *: (key12, value12) *: (key13, value13) *: (key14, value14) *: EmptyTuple)
  final def msetnx[A1: Show, A2: Show, A3: Show, A4: Show, A5: Show, A6: Show, A7: Show, A8: Show, A9: Show, A10: Show, A11: Show, A12: Show, A13: Show, A14: Show, A15: Show](key1: Key, value1: A1, key2: Key, value2: A2, key3: Key, value3: A3, key4: Key, value4: A4, key5: Key, value5: A5, key6: Key, value6: A6, key7: Key, value7: A7, key8: Key, value8: A8, key9: Key, value9: A9, key10: Key, value10: A10, key11: Key, value11: A11, key12: Key, value12: A12, key13: Key, value13: A13, key14: Key, value14: A14, key15: Key, value15: A15): Single[Boolean] =
    msetnx((key1, value1) *: (key2, value2) *: (key3, value3) *: (key4, value4) *: (key5, value5) *: (key6, value6) *: (key7, value7) *: (key8, value8) *: (key9, value9) *: (key10, value10) *: (key11, value11) *: (key12, value12) *: (key13, value13) *: (key14, value14) *: (key15, value15) *: EmptyTuple)
  final def msetnx[A1: Show, A2: Show, A3: Show, A4: Show, A5: Show, A6: Show, A7: Show, A8: Show, A9: Show, A10: Show, A11: Show, A12: Show, A13: Show, A14: Show, A15: Show, A16: Show](key1: Key, value1: A1, key2: Key, value2: A2, key3: Key, value3: A3, key4: Key, value4: A4, key5: Key, value5: A5, key6: Key, value6: A6, key7: Key, value7: A7, key8: Key, value8: A8, key9: Key, value9: A9, key10: Key, value10: A10, key11: Key, value11: A11, key12: Key, value12: A12, key13: Key, value13: A13, key14: Key, value14: A14, key15: Key, value15: A15, key16: Key, value16: A16): Single[Boolean] =
    msetnx((key1, value1) *: (key2, value2) *: (key3, value3) *: (key4, value4) *: (key5, value5) *: (key6, value6) *: (key7, value7) *: (key8, value8) *: (key9, value9) *: (key10, value10) *: (key11, value11) *: (key12, value12) *: (key13, value13) *: (key14, value14) *: (key15, value15) *: (key16, value16) *: EmptyTuple)
  final def msetnx[A1: Show, A2: Show, A3: Show, A4: Show, A5: Show, A6: Show, A7: Show, A8: Show, A9: Show, A10: Show, A11: Show, A12: Show, A13: Show, A14: Show, A15: Show, A16: Show, A17: Show](key1: Key, value1: A1, key2: Key, value2: A2, key3: Key, value3: A3, key4: Key, value4: A4, key5: Key, value5: A5, key6: Key, value6: A6, key7: Key, value7: A7, key8: Key, value8: A8, key9: Key, value9: A9, key10: Key, value10: A10, key11: Key, value11: A11, key12: Key, value12: A12, key13: Key, value13: A13, key14: Key, value14: A14, key15: Key, value15: A15, key16: Key, value16: A16, key17: Key, value17: A17): Single[Boolean] =
    msetnx((key1, value1) *: (key2, value2) *: (key3, value3) *: (key4, value4) *: (key5, value5) *: (key6, value6) *: (key7, value7) *: (key8, value8) *: (key9, value9) *: (key10, value10) *: (key11, value11) *: (key12, value12) *: (key13, value13) *: (key14, value14) *: (key15, value15) *: (key16, value16) *: (key17, value17) *: EmptyTuple)
  final def msetnx[A1: Show, A2: Show, A3: Show, A4: Show, A5: Show, A6: Show, A7: Show, A8: Show, A9: Show, A10: Show, A11: Show, A12: Show, A13: Show, A14: Show, A15: Show, A16: Show, A17: Show, A18: Show](key1: Key, value1: A1, key2: Key, value2: A2, key3: Key, value3: A3, key4: Key, value4: A4, key5: Key, value5: A5, key6: Key, value6: A6, key7: Key, value7: A7, key8: Key, value8: A8, key9: Key, value9: A9, key10: Key, value10: A10, key11: Key, value11: A11, key12: Key, value12: A12, key13: Key, value13: A13, key14: Key, value14: A14, key15: Key, value15: A15, key16: Key, value16: A16, key17: Key, value17: A17, key18: Key, value18: A18): Single[Boolean] =
    msetnx((key1, value1) *: (key2, value2) *: (key3, value3) *: (key4, value4) *: (key5, value5) *: (key6, value6) *: (key7, value7) *: (key8, value8) *: (key9, value9) *: (key10, value10) *: (key11, value11) *: (key12, value12) *: (key13, value13) *: (key14, value14) *: (key15, value15) *: (key16, value16) *: (key17, value17) *: (key18, value18) *: EmptyTuple)
  final def msetnx[A1: Show, A2: Show, A3: Show, A4: Show, A5: Show, A6: Show, A7: Show, A8: Show, A9: Show, A10: Show, A11: Show, A12: Show, A13: Show, A14: Show, A15: Show, A16: Show, A17: Show, A18: Show, A19: Show](key1: Key, value1: A1, key2: Key, value2: A2, key3: Key, value3: A3, key4: Key, value4: A4, key5: Key, value5: A5, key6: Key, value6: A6, key7: Key, value7: A7, key8: Key, value8: A8, key9: Key, value9: A9, key10: Key, value10: A10, key11: Key, value11: A11, key12: Key, value12: A12, key13: Key, value13: A13, key14: Key, value14: A14, key15: Key, value15: A15, key16: Key, value16: A16, key17: Key, value17: A17, key18: Key, value18: A18, key19: Key, value19: A19): Single[Boolean] =
    msetnx((key1, value1) *: (key2, value2) *: (key3, value3) *: (key4, value4) *: (key5, value5) *: (key6, value6) *: (key7, value7) *: (key8, value8) *: (key9, value9) *: (key10, value10) *: (key11, value11) *: (key12, value12) *: (key13, value13) *: (key14, value14) *: (key15, value15) *: (key16, value16) *: (key17, value17) *: (key18, value18) *: (key19, value19) *: EmptyTuple)
  final def msetnx[A1: Show, A2: Show, A3: Show, A4: Show, A5: Show, A6: Show, A7: Show, A8: Show, A9: Show, A10: Show, A11: Show, A12: Show, A13: Show, A14: Show, A15: Show, A16: Show, A17: Show, A18: Show, A19: Show, A20: Show](key1: Key, value1: A1, key2: Key, value2: A2, key3: Key, value3: A3, key4: Key, value4: A4, key5: Key, value5: A5, key6: Key, value6: A6, key7: Key, value7: A7, key8: Key, value8: A8, key9: Key, value9: A9, key10: Key, value10: A10, key11: Key, value11: A11, key12: Key, value12: A12, key13: Key, value13: A13, key14: Key, value14: A14, key15: Key, value15: A15, key16: Key, value16: A16, key17: Key, value17: A17, key18: Key, value18: A18, key19: Key, value19: A19, key20: Key, value20: A20): Single[Boolean] =
    msetnx((key1, value1) *: (key2, value2) *: (key3, value3) *: (key4, value4) *: (key5, value5) *: (key6, value6) *: (key7, value7) *: (key8, value8) *: (key9, value9) *: (key10, value10) *: (key11, value11) *: (key12, value12) *: (key13, value13) *: (key14, value14) *: (key15, value15) *: (key16, value16) *: (key17, value17) *: (key18, value18) *: (key19, value19) *: (key20, value20) *: EmptyTuple)
  final def msetnx[A1: Show, A2: Show, A3: Show, A4: Show, A5: Show, A6: Show, A7: Show, A8: Show, A9: Show, A10: Show, A11: Show, A12: Show, A13: Show, A14: Show, A15: Show, A16: Show, A17: Show, A18: Show, A19: Show, A20: Show, A21: Show](key1: Key, value1: A1, key2: Key, value2: A2, key3: Key, value3: A3, key4: Key, value4: A4, key5: Key, value5: A5, key6: Key, value6: A6, key7: Key, value7: A7, key8: Key, value8: A8, key9: Key, value9: A9, key10: Key, value10: A10, key11: Key, value11: A11, key12: Key, value12: A12, key13: Key, value13: A13, key14: Key, value14: A14, key15: Key, value15: A15, key16: Key, value16: A16, key17: Key, value17: A17, key18: Key, value18: A18, key19: Key, value19: A19, key20: Key, value20: A20, key21: Key, value21: A21): Single[Boolean] =
    msetnx((key1, value1) *: (key2, value2) *: (key3, value3) *: (key4, value4) *: (key5, value5) *: (key6, value6) *: (key7, value7) *: (key8, value8) *: (key9, value9) *: (key10, value10) *: (key11, value11) *: (key12, value12) *: (key13, value13) *: (key14, value14) *: (key15, value15) *: (key16, value16) *: (key17, value17) *: (key18, value18) *: (key19, value19) *: (key20, value20) *: (key21, value21) *: EmptyTuple)
  final def msetnx[A1: Show, A2: Show, A3: Show, A4: Show, A5: Show, A6: Show, A7: Show, A8: Show, A9: Show, A10: Show, A11: Show, A12: Show, A13: Show, A14: Show, A15: Show, A16: Show, A17: Show, A18: Show, A19: Show, A20: Show, A21: Show, A22: Show](key1: Key, value1: A1, key2: Key, value2: A2, key3: Key, value3: A3, key4: Key, value4: A4, key5: Key, value5: A5, key6: Key, value6: A6, key7: Key, value7: A7, key8: Key, value8: A8, key9: Key, value9: A9, key10: Key, value10: A10, key11: Key, value11: A11, key12: Key, value12: A12, key13: Key, value13: A13, key14: Key, value14: A14, key15: Key, value15: A15, key16: Key, value16: A16, key17: Key, value17: A17, key18: Key, value18: A18, key19: Key, value19: A19, key20: Key, value20: A20, key21: Key, value21: A21, key22: Key, value22: A22): Single[Boolean] =
    msetnx((key1, value1) *: (key2, value2) *: (key3, value3) *: (key4, value4) *: (key5, value5) *: (key6, value6) *: (key7, value7) *: (key8, value8) *: (key9, value9) *: (key10, value10) *: (key11, value11) *: (key12, value12) *: (key13, value13) *: (key14, value14) *: (key15, value15) *: (key16, value16) *: (key17, value17) *: (key18, value18) *: (key19, value19) *: (key20, value20) *: (key21, value21) *: (key22, value22) *: EmptyTuple)
  //format: on
}
