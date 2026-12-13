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

import org.openjdk.jmh.annotations.{Benchmark, Scope, State}
import org.openjdk.jmh.infra.Blackhole

import laserdisc.RESPFixture

@State(Scope.Benchmark)
class RESPReaderBench {

  private object Fixture extends RESPFixture
  import Fixture.*

  private final val mixedNoArr    = bytesOf(mixedNoArrList)
  private final val arrOneLevel   = bytesOf(arrOneLevelList)
  private final val arrFiveLevels = bytesOf(arrFiveLevelsList)

  private final val mixedNoArrFull    = Vector(mixedNoArr)
  private final val arrOneLevelFull   = Vector(arrOneLevel)
  private final val arrFiveLevelsFull = Vector(arrFiveLevels)

  @Benchmark def readFullBaseline(bh: Blackhole): Unit = {
    val replies = readChunks(Vector.empty)
    bh.consume(replies)
  }
  @Benchmark def readMixedNoArrFull(bh: Blackhole): Unit = {
    val replies = readChunks(mixedNoArrFull)
    bh.consume(replies)
  }
  @Benchmark def readMixedArrOneLevelFull(bh: Blackhole): Unit = {
    val replies = readChunks(arrOneLevelFull)
    bh.consume(replies)
  }
  @Benchmark def readMixedArrFiveLevelsFull(bh: Blackhole): Unit = {
    val replies = readChunks(arrFiveLevelsFull)
    bh.consume(replies)
  }

  private final val mixedNoArrSmallChunks    = groupInChunks(mixedNoArr, 128)
  private final val arrOneLevelSmallChunks   = groupInChunks(arrOneLevel, 128)
  private final val arrFiveLevelsSmallChunks = groupInChunks(arrFiveLevels, 128)

  @Benchmark def readChunkedShortMixedNoArr(bh: Blackhole): Unit = {
    val replies = readChunks(mixedNoArrSmallChunks)
    bh.consume(replies)
  }
  @Benchmark def readChunkedShortArrOneLevel(bh: Blackhole): Unit = {
    val replies = readChunks(arrOneLevelSmallChunks)
    bh.consume(replies)
  }
  @Benchmark def readChunkedShortArrFiveLevels(bh: Blackhole): Unit = {
    val replies = readChunks(arrFiveLevelsSmallChunks)
    bh.consume(replies)
  }

  private final val mixedNoArrBigChunks    = groupInChunks(mixedNoArr, 1024)
  private final val arrOneLevelBigChunks   = groupInChunks(arrOneLevel, 1024)
  private final val arrFiveLevelsBigChunks = groupInChunks(arrFiveLevels, 1024)

  @Benchmark def readChunkedLongMixedNoArr(bh: Blackhole): Unit = {
    val replies = readChunks(mixedNoArrBigChunks)
    bh.consume(replies)
  }
  @Benchmark def readChunkedLongArrOneLevel(bh: Blackhole): Unit = {
    val replies = readChunks(arrOneLevelBigChunks)
    bh.consume(replies)
  }
  @Benchmark def readChunkedLongArrFiveLevels(bh: Blackhole): Unit = {
    val replies = readChunks(arrFiveLevelsBigChunks)
    bh.consume(replies)
  }

  // a bulk string of 4 MiB, as a GET of a big value replies, in chunks of 64 KiB as they come off the network
  private final val largeBulk       = s"$$${4 * 1024 * 1024}\r\n${"x" * (4 * 1024 * 1024)}\r\n".getBytes
  private final val largeBulkChunks = groupInChunks(largeBulk, 65536)

  @Benchmark def readChunkedLargeBulk(bh: Blackhole): Unit = {
    val replies = readChunks(largeBulkChunks)
    bh.consume(replies)
  }
}
