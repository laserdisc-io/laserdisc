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

/** What a version's import, like `import laserdisc.redis_8_10.*`, gives besides its commands: the types and values that laserdisc's own
  * `import laserdisc.*` gives, what a subscription gives, and the [[Literals]]. The version's import is enough: on Scala 2, importing
  * `laserdisc.*` as well makes their names ambiguous
  */
trait CoreExports extends Literals {
  // what a command gives, and what's sent and received
  export laserdisc.{Arr, BigNum, Bool, Bulk, Dbl, Dict, Err, Maybe, NilArr, NullBulk, Num, Push, RESPDecErr, Str, Uniq, Value, Verbatim}
  export laserdisc.{Forever, NullReply, OneOf, OrNilArr, OrNull, OrNullBulk, Protocol, RESP, Read, Show}

  // commands built from others, and replies that several commands give
  export laserdisc.{Cursor, Direction, KV, Loop, Protocols, Scan, ScanKV, Time}

  // values that are checked, and the replies that are always the same
  export laserdisc.{
    AccessFrequency,
    AclCommand,
    AclPattern,
    BlockingSeconds,
    ConnectionName,
    DbIndex,
    Decrement,
    FiniteDouble,
    GeoHash,
    GlobPattern,
    Host,
    Index,
    IpAddress,
    Key,
    Latitude,
    Longitude,
    NodeId,
    NonNegDouble,
    NonNegInt,
    NonNegLong,
    PosDouble
  }
  export laserdisc.{
    AclCategory,
    NonZeroDouble,
    NonZeroInt,
    NonZeroLong,
    OneOrMoreKeys,
    Port,
    PosInt,
    PosLong,
    RangeOffset,
    Sha1,
    Sha256,
    SignedBitWidth,
    Slot,
    StringLength,
    TwoOrMoreKeys,
    TwoOrMoreWeightedKeys,
    UnsignedBitWidth,
    ValidDouble
  }
  export laserdisc.{LoopbackHost, NOKEY, OK, OneOrMore, PONG, value}

  // the commands sent together, joined with *:
  export laserdisc.Tupled

  // the protocol a client speaks, and what a subscription gives
  export laserdisc.RESPVersion
  export laserdisc.protocol.Feed.{Invalidation, Message, MonitorEvent, PatternMessage, ShardMessage, Unreadable}
}
