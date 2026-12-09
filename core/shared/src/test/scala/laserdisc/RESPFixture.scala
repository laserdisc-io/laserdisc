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

import laserdisc.TestTypes.NonEmptyString
import laserdisc.protocol.RESPReader

// replies of all kinds, nested in arrays up to five deep, to time reading them
private[laserdisc] trait RESPFixture {
  final val shortStr  = " Short string repeated string repeated string repeated"
  final val mediumStr =
    "Medium size string repeated medium size string repeated medium size string repeated medium size string repeated medium size string repeated medium size string repeated medium size string repeated medium size string repeated medium size string"
  final val longStr =
    "Very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very  very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very very long string"

  final val mixedNoArrList: List[ProtocolEncoded] = List(
    StrEncoded(mediumStr),
    NullArrEncoded(),
    NumEncoded(21),
    StrEncoded(longStr),
    StrEncoded("OK"),
    BulkEncoded(NonEmptyString.unsafeFrom(longStr)),
    NumEncoded(150),
    StrEncoded(""),
    ErrEncoded(NonEmptyString.unsafeFrom(mediumStr)),
    BulkEncoded(NonEmptyString.unsafeFrom(shortStr)),
    NullBulkEncoded(),
    StrEncoded(longStr),
    StrEncoded("OK"),
    EmptyArrEncoded(),
    StrEncoded(longStr),
    BulkEncoded(NonEmptyString.unsafeFrom(mediumStr)),
    NumEncoded(200),
    NullBulkEncoded(),
    EmptyBulkEncoded(),
    StrEncoded(""),
    BulkEncoded(NonEmptyString.unsafeFrom(longStr)),
    NumEncoded(Long.MaxValue),
    StrEncoded(shortStr),
    NumEncoded(25),
    BulkEncoded(NonEmptyString.unsafeFrom("PONG")),
    EmptyArrEncoded(),
    StrEncoded(longStr),
    NullArrEncoded(),
    ErrEncoded(NonEmptyString.unsafeFrom(shortStr)),
    EmptyBulkEncoded(),
    StrEncoded("PONG"),
    NullArrEncoded()
  )

  final val arrOneLevelList: List[ProtocolEncoded] = List(
    NullArrEncoded(),
    NumEncoded(21),
    ArrEncoded(mixedNoArrList),
    StrEncoded("OK"),
    StrEncoded(""),
    NumEncoded(Long.MaxValue),
    StrEncoded(shortStr),
    StrEncoded("PONG")
  )

  final val arrTwoLevelsList: List[ProtocolEncoded] = List(
    NullArrEncoded(),
    NumEncoded(21),
    ArrEncoded(mixedNoArrList),
    StrEncoded("OK"),
    StrEncoded(""),
    ArrEncoded(arrOneLevelList),
    NumEncoded(Long.MaxValue),
    StrEncoded(shortStr),
    StrEncoded("PONG")
  )

  final val arrThreeLevelsList: List[ProtocolEncoded] = List(
    NullArrEncoded(),
    NumEncoded(21),
    ArrEncoded(mixedNoArrList),
    StrEncoded("OK"),
    StrEncoded(""),
    ArrEncoded(arrOneLevelList),
    NumEncoded(Long.MaxValue),
    StrEncoded(shortStr),
    ArrEncoded(arrTwoLevelsList),
    StrEncoded("PONG")
  )

  final val arrFourLevelsList: List[ProtocolEncoded] = List(
    NullArrEncoded(),
    ArrEncoded(arrThreeLevelsList),
    NumEncoded(21),
    ArrEncoded(mixedNoArrList),
    StrEncoded("OK"),
    StrEncoded(""),
    ArrEncoded(arrOneLevelList),
    NumEncoded(Long.MaxValue),
    StrEncoded(shortStr),
    ArrEncoded(arrTwoLevelsList),
    StrEncoded("PONG")
  )

  final val arrFiveLevelsList: List[ProtocolEncoded] = List(
    NullArrEncoded(),
    StrEncoded("OK"),
    ArrEncoded(arrThreeLevelsList),
    NumEncoded(21),
    ArrEncoded(mixedNoArrList),
    StrEncoded(""),
    ArrEncoded(arrOneLevelList),
    NumEncoded(Long.MaxValue),
    ArrEncoded(arrFourLevelsList),
    StrEncoded(shortStr),
    ArrEncoded(arrTwoLevelsList),
    StrEncoded("PONG")
  )

  final def bytesOf(l: List[ProtocolEncoded]): Array[Byte] =
    l.map(_.encoded).mkString.getBytes

  final def groupInChunks(bytes: Array[Byte], chunkSize: Int): Vector[Array[Byte]] =
    bytes.grouped(chunkSize).toVector

  final def readChunks(chunks: Vector[Array[Byte]]): Vector[RESP] = {
    val reader  = new RESPReader
    val replies = Vector.newBuilder[RESP]
    chunks.foreach(chunk => reader.read(chunk, 0, chunk.length)(replies += _))
    replies.result()
  }
}
