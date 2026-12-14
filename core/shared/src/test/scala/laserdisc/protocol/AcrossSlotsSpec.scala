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

import laserdisc.literals.*
import laserdisc.redis_8_10.*

/** A command sent across slots: its parts, one for each slot of its keys, and its reply, joined from theirs. b and {b}c are in slot 3300,
  * foo in 12182
  */
final class AcrossSlotsSpec extends BaseSpec {
  private def keys(each: Key*): OneOrMoreKeys = OneOrMoreKeys.unsafeFrom(each.toList)

  private def partsOf(across: Protocol.Single.AcrossSlots[?]): Seq[(Int, Seq[Int], RESP)] =
    across.parts.map { case (slot, at, part) => (slot, at, part.encode) }

  test("a command's parts are one for each slot of its keys, in the order the slots first come, with the positions of their keys") {
    assertEquals(
      partsOf(mget[Seq[Option[String]]](keys("b", "foo", "{b}c")).acrossSlots),
      Seq(
        (3300, Seq(0, 2), Arr(Bulk("MGET"), Bulk("b"), Bulk("{b}c"))),
        (12182, Seq(1), Arr(Bulk("MGET"), Bulk("foo")))
      )
    )
    assertEquals(
      partsOf(mset("foo", 1, "b", 2, "{b}c", 3).acrossSlots),
      Seq(
        (12182, Seq(0), Arr(Bulk("MSET"), Bulk("foo"), Bulk("1"))),
        (3300, Seq(1, 2), Arr(Bulk("MSET"), Bulk("b"), Bulk("2"), Bulk("{b}c"), Bulk("3")))
      )
    )
    assertEquals(partsOf(del("b", "{b}c").acrossSlots).map(_._1), Seq(3300))
  }

  test("MGET's values are joined in the order of the keys, missing ones too, under RESP2 and RESP3") {
    val across = mget[Seq[Option[String]]](keys("b", "foo", "{b}c")).acrossSlots
    assertEquals(
      across.joined(Seq(Arr(Bulk("1"), NullBulk), Arr(Bulk("2"))), RESPVersion.RESP2),
      Seq(Some("1"), Some("2"), None)
    )
    assertEquals(
      across.joined(Seq(Arr(NullReply, Bulk("3")), Arr(NullReply)), RESPVersion.RESP3),
      Seq(None, None, Some("3"))
    )
    assert(across.joined(Seq(Arr(Bulk("1")), Arr(Bulk("2"))), RESPVersion.RESP2).isLeft)
  }

  test("the counts of DEL, UNLINK, EXISTS and TOUCH are added up, and MSET replies OK once each part does") {
    assertEquals(del("b", "foo").acrossSlots.joined(Seq(Num(1), Num(1)), RESPVersion.RESP2), NonNegInt(2))
    assertEquals(unlink("b", "foo").acrossSlots.joined(Seq(Num(0), Num(1)), RESPVersion.RESP2), NonNegInt(1))
    assertEquals(touch("b", "foo").acrossSlots.joined(Seq(Num(2), Num(1)), RESPVersion.RESP2), NonNegInt(3))
    assertEquals(exists("b", "foo").acrossSlots.joined(Seq(Num(0), Num(0)), RESPVersion.RESP2), None)
    assertEquals(exists("b", "foo").acrossSlots.joined(Seq(Num(0), Num(2)), RESPVersion.RESP2), Some(PosInt(2)))
    assertEquals(mset("b", 1, "foo", 2).acrossSlots.joined(Seq(Str("OK"), Str("OK")), RESPVersion.RESP2), OK)
    assert(mset("b", 1, "foo", 2).acrossSlots.joined(Seq(Str("OK"), Num(1)), RESPVersion.RESP2).isLeft)
  }

  test("a command stays one that can be sent across slots when its reply is read as something else, as MGET's tuples are") {
    val pair: Protocol.Single.AcrossSlots[(String, Option[String])] = mget[String, Option[String]]("b", "foo").acrossSlots
    val sizes: Protocol.Single.AcrossSlots[Int]                     = mget[Seq[Option[String]]](keys("b", "foo")).acrossSlots.map(_.size)
    assertEquals(pair.joined(Seq(Arr(Bulk("1")), Arr(NullBulk)), RESPVersion.RESP2), ("1", None))
    assertEquals(sizes.joined(Seq(Arr(Bulk("1")), Arr(NullBulk)), RESPVersion.RESP2), 2)
    assertEquals(pair.encode, Arr(Bulk("MGET"), Bulk("b"), Bulk("foo")))
    assert(pair.inParts.isDefined)
    assert(mget[String, Option[String]]("b", "foo").inParts.isEmpty)
  }
}
