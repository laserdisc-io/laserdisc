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
  final type Maybe[+A]         = laserdisc.Maybe[A]
  final type Arr               = laserdisc.Arr
  final type Bulk              = laserdisc.Bulk
  final type Err               = laserdisc.Err
  final type Num               = laserdisc.Num
  final type Str               = laserdisc.Str
  final type RESPDecErr        = laserdisc.RESPDecErr
  final type Dict              = laserdisc.Dict
  final type Uniq              = laserdisc.Uniq
  final type Push              = laserdisc.Push
  final type Dbl               = laserdisc.Dbl
  final type Bool              = laserdisc.Bool
  final type BigNum            = laserdisc.BigNum
  final type Verbatim          = laserdisc.Verbatim
  final type Value             = laserdisc.Value
  final type NilArr            = laserdisc.NilArr
  final type NullBulk          = laserdisc.NullBulk
  final type NullReply         = laserdisc.NullReply
  final type RESP              = laserdisc.RESP
  final type Forever[+A]       = laserdisc.Forever[A]
  final type OneOf[T <: Tuple] = laserdisc.OneOf[T]
  final type Protocol[+A]      = laserdisc.Protocol[A]
  final type Read[A, B]        = laserdisc.Read[A, B]
  final type Show[A]           = laserdisc.Show[A]
  final type OrNullBulk[A]     = laserdisc.OrNullBulk[A]
  final type OrNilArr[A]       = laserdisc.OrNilArr[A]
  final type OrNull[A]         = laserdisc.OrNull[A]
  final val Arr: laserdisc.Arr.type               = laserdisc.Arr
  final val Bulk: laserdisc.Bulk.type             = laserdisc.Bulk
  final val Err: laserdisc.Err.type               = laserdisc.Err
  final val Num: laserdisc.Num.type               = laserdisc.Num
  final val Str: laserdisc.Str.type               = laserdisc.Str
  final val RESPDecErr: laserdisc.RESPDecErr.type = laserdisc.RESPDecErr
  final val Dict: laserdisc.Dict.type             = laserdisc.Dict
  final val Uniq: laserdisc.Uniq.type             = laserdisc.Uniq
  final val Push: laserdisc.Push.type             = laserdisc.Push
  final val Dbl: laserdisc.Dbl.type               = laserdisc.Dbl
  final val Bool: laserdisc.Bool.type             = laserdisc.Bool
  final val BigNum: laserdisc.BigNum.type         = laserdisc.BigNum
  final val Verbatim: laserdisc.Verbatim.type     = laserdisc.Verbatim
  final val Value: laserdisc.Value.type           = laserdisc.Value
  final val NilArr: laserdisc.NilArr.type         = laserdisc.NilArr
  final val NullBulk: laserdisc.NullBulk.type     = laserdisc.NullBulk
  final val NullReply: laserdisc.NullReply.type   = laserdisc.NullReply
  final val Protocol: laserdisc.Protocol.type     = laserdisc.Protocol
  final val Read: laserdisc.Read.type             = laserdisc.Read
  final val Show: laserdisc.Show.type             = laserdisc.Show

  // commands built from others, and replies that several commands give
  final type Protocols[-N, +A] = laserdisc.Protocols[N, A]
  final type Loop[A]           = laserdisc.Loop[A]
  final type KV[A]             = laserdisc.KV[A]
  final type Scan[A]           = laserdisc.Scan[A]
  final type ScanKV            = laserdisc.ScanKV
  final type Cursor            = laserdisc.Cursor
  final type Time              = laserdisc.Time
  final type Direction         = laserdisc.Direction
  final val Protocols: laserdisc.Protocols.type = laserdisc.Protocols
  final val Loop: laserdisc.Loop.type           = laserdisc.Loop
  final val KV: laserdisc.KV.type               = laserdisc.KV
  final val Scan: laserdisc.Scan.type           = laserdisc.Scan
  final val ScanKV: laserdisc.ScanKV.type       = laserdisc.ScanKV
  final val Cursor: laserdisc.Cursor.type       = laserdisc.Cursor
  final val Time: laserdisc.Time.type           = laserdisc.Time
  final val Direction: laserdisc.Direction.type = laserdisc.Direction

  // values that are checked, and the replies that are always the same
  final type AccessFrequency       = laserdisc.AccessFrequency
  final type BlockingSeconds       = laserdisc.BlockingSeconds
  final type ConnectionName        = laserdisc.ConnectionName
  final type DbIndex               = laserdisc.DbIndex
  final type Decrement             = laserdisc.Decrement
  final type GeoHash               = laserdisc.GeoHash
  final type GlobPattern           = laserdisc.GlobPattern
  final type AclCommand            = laserdisc.AclCommand
  final type AclPattern            = laserdisc.AclPattern
  final type Host                  = laserdisc.Host
  final type IpAddress             = laserdisc.IpAddress
  final type Index                 = laserdisc.Index
  final type Key                   = laserdisc.Key
  final type FiniteDouble          = laserdisc.FiniteDouble
  final type Latitude              = laserdisc.Latitude
  final type Longitude             = laserdisc.Longitude
  final type NodeId                = laserdisc.NodeId
  final type NonNegDouble          = laserdisc.NonNegDouble
  final type PosDouble             = laserdisc.PosDouble
  final type NonNegInt             = laserdisc.NonNegInt
  final type NonNegLong            = laserdisc.NonNegLong
  final type NonZeroDouble         = laserdisc.NonZeroDouble
  final type NonZeroInt            = laserdisc.NonZeroInt
  final type NonZeroLong           = laserdisc.NonZeroLong
  final type OneOrMoreKeys         = laserdisc.OneOrMoreKeys
  final type Port                  = laserdisc.Port
  final type PosInt                = laserdisc.PosInt
  final type PosLong               = laserdisc.PosLong
  final type RangeOffset           = laserdisc.RangeOffset
  final type Sha1                  = laserdisc.Sha1
  final type Sha256                = laserdisc.Sha256
  final type AclCategory           = laserdisc.AclCategory
  final type SignedBitWidth        = laserdisc.SignedBitWidth
  final type Slot                  = laserdisc.Slot
  final type StringLength          = laserdisc.StringLength
  final type TwoOrMoreKeys         = laserdisc.TwoOrMoreKeys
  final type TwoOrMoreWeightedKeys = laserdisc.TwoOrMoreWeightedKeys
  final type UnsignedBitWidth      = laserdisc.UnsignedBitWidth
  final type ValidDouble           = laserdisc.ValidDouble
  final type OneOrMore[A]          = laserdisc.OneOrMore[A]
  final type NOKEY                 = laserdisc.NOKEY
  final type OK                    = laserdisc.OK
  final type PONG                  = laserdisc.PONG
  final val AccessFrequency: laserdisc.AccessFrequency.type             = laserdisc.AccessFrequency
  final val BlockingSeconds: laserdisc.BlockingSeconds.type             = laserdisc.BlockingSeconds
  final val ConnectionName: laserdisc.ConnectionName.type               = laserdisc.ConnectionName
  final val DbIndex: laserdisc.DbIndex.type                             = laserdisc.DbIndex
  final val Decrement: laserdisc.Decrement.type                         = laserdisc.Decrement
  final val GeoHash: laserdisc.GeoHash.type                             = laserdisc.GeoHash
  final val GlobPattern: laserdisc.GlobPattern.type                     = laserdisc.GlobPattern
  final val AclCommand: laserdisc.AclCommand.type                       = laserdisc.AclCommand
  final val AclPattern: laserdisc.AclPattern.type                       = laserdisc.AclPattern
  final val Host: laserdisc.Host.type                                   = laserdisc.Host
  final val IpAddress: laserdisc.IpAddress.type                         = laserdisc.IpAddress
  final val Index: laserdisc.Index.type                                 = laserdisc.Index
  final val Key: laserdisc.Key.type                                     = laserdisc.Key
  final val FiniteDouble: laserdisc.FiniteDouble.type                   = laserdisc.FiniteDouble
  final val Latitude: laserdisc.Latitude.type                           = laserdisc.Latitude
  final val Longitude: laserdisc.Longitude.type                         = laserdisc.Longitude
  final val NodeId: laserdisc.NodeId.type                               = laserdisc.NodeId
  final val NonNegDouble: laserdisc.NonNegDouble.type                   = laserdisc.NonNegDouble
  final val PosDouble: laserdisc.PosDouble.type                         = laserdisc.PosDouble
  final val NonNegInt: laserdisc.NonNegInt.type                         = laserdisc.NonNegInt
  final val NonNegLong: laserdisc.NonNegLong.type                       = laserdisc.NonNegLong
  final val NonZeroDouble: laserdisc.NonZeroDouble.type                 = laserdisc.NonZeroDouble
  final val NonZeroInt: laserdisc.NonZeroInt.type                       = laserdisc.NonZeroInt
  final val NonZeroLong: laserdisc.NonZeroLong.type                     = laserdisc.NonZeroLong
  final val OneOrMoreKeys: laserdisc.OneOrMoreKeys.type                 = laserdisc.OneOrMoreKeys
  final val Port: laserdisc.Port.type                                   = laserdisc.Port
  final val PosInt: laserdisc.PosInt.type                               = laserdisc.PosInt
  final val PosLong: laserdisc.PosLong.type                             = laserdisc.PosLong
  final val RangeOffset: laserdisc.RangeOffset.type                     = laserdisc.RangeOffset
  final val Sha1: laserdisc.Sha1.type                                   = laserdisc.Sha1
  final val Sha256: laserdisc.Sha256.type                               = laserdisc.Sha256
  final val AclCategory: laserdisc.AclCategory.type                     = laserdisc.AclCategory
  final val SignedBitWidth: laserdisc.SignedBitWidth.type               = laserdisc.SignedBitWidth
  final val Slot: laserdisc.Slot.type                                   = laserdisc.Slot
  final val StringLength: laserdisc.StringLength.type                   = laserdisc.StringLength
  final val TwoOrMoreKeys: laserdisc.TwoOrMoreKeys.type                 = laserdisc.TwoOrMoreKeys
  final val TwoOrMoreWeightedKeys: laserdisc.TwoOrMoreWeightedKeys.type = laserdisc.TwoOrMoreWeightedKeys
  final val UnsignedBitWidth: laserdisc.UnsignedBitWidth.type           = laserdisc.UnsignedBitWidth
  final val ValidDouble: laserdisc.ValidDouble.type                     = laserdisc.ValidDouble
  final val OneOrMore: laserdisc.OneOrMore.type                         = laserdisc.OneOrMore
  final val NOKEY: laserdisc.NOKEY                                      = laserdisc.NOKEY
  final val OK: laserdisc.OK                                            = laserdisc.OK
  final val PONG: laserdisc.PONG                                        = laserdisc.PONG
  final val LoopbackHost: laserdisc.Host                                = laserdisc.LoopbackHost

  // the commands sent together, joined with *:
  final type Tuple                        = laserdisc.Tuple
  final type EmptyTuple                   = laserdisc.EmptyTuple
  final type NonEmptyTuple                = laserdisc.NonEmptyTuple
  final type *:[+A, +B <: Tuple]          = laserdisc.*:[A, B]
  final type Tupled[L <: Tuple, T]        = laserdisc.Tupled[L, T]
  final type LUBConstraint[L <: Tuple, A] = laserdisc.LUBConstraint[L, A]
  final val EmptyTuple: laserdisc.EmptyTuple                                   = laserdisc.EmptyTuple
  final val *: : shapeless.::.type                                             = laserdisc.*:
  @inline implicit final def TupleOps[T <: Tuple](t: T): laserdisc.TupleOps[T] = new laserdisc.TupleOps(t)

  // the protocol a client speaks, and what a subscription gives
  final type RESPVersion       = laserdisc.RESPVersion
  final type Unreadable        = protocol.Feed.Unreadable
  final type Message[A]        = protocol.Feed.Message[A]
  final type PatternMessage[A] = protocol.Feed.PatternMessage[A]
  final type ShardMessage[A]   = protocol.Feed.ShardMessage[A]
  final type MonitorEvent      = protocol.Feed.MonitorEvent
  final type Invalidation      = protocol.Feed.Invalidation
  final val RESPVersion: laserdisc.RESPVersion.type           = laserdisc.RESPVersion
  final val Unreadable: protocol.Feed.Unreadable.type         = protocol.Feed.Unreadable
  final val Message: protocol.Feed.Message.type               = protocol.Feed.Message
  final val PatternMessage: protocol.Feed.PatternMessage.type = protocol.Feed.PatternMessage
  final val ShardMessage: protocol.Feed.ShardMessage.type     = protocol.Feed.ShardMessage
  final val MonitorEvent: protocol.Feed.MonitorEvent.type     = protocol.Feed.MonitorEvent
  final val Invalidation: protocol.Feed.Invalidation.type     = protocol.Feed.Invalidation
}
