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

// each command reads what RESP3 sends, under RESP3, as it reads what RESP2 sends for the same, under RESP2, and each only takes its own
// protocol's reply: the replies are as Redis 8.10 sends them
final class RESP3ReadSpec extends BaseSpec {
  private val v = laserdisc.redis_8_10
  import v.*

  private def bulks(ss: String*): List[RESP] = ss.toList.map(Bulk(_))

  private def same[A](protocol: Protocol.Single[A])(resp2: RESP, resp3: RESP): Unit = {
    val two   = protocol.decodeRESP2(resp2)
    val three = protocol.decode(resp3, RESPVersion.RESP3)
    assert(two.isRight, s"RESP2: $two")
    assertEquals(three, two, s"RESP3's $resp3 against RESP2's $resp2")
    assert(protocol.decodeRESP2(resp3).isLeft, s"RESP3's $resp3 under RESP2")
    assert(protocol.decode(resp2, RESPVersion.RESP3).isLeft, s"RESP2's $resp2 under RESP3")
  }

  test("a double is read as RESP2's text of it, infinite ones too") {
    same(zscore("z", "a"))(Bulk("1.5"), Dbl(1.5))
    same(zscore("z", "a"))(Bulk("2"), Dbl(2d))
    same(zscore("z", "a"))(Bulk("inf"), Dbl(Double.PositiveInfinity))
    same(zscore("z", "a"))(Bulk("-inf"), Dbl(Double.NegativeInfinity))
    same(zrankwithscore("z", "a"))(Arr(Num(1L), Bulk("20")), Arr(Num(1L), Dbl(20d)))
  }

  test("the nil is read as RESP2's null bulk string or null array, as each command expects") {
    same(get[String]("k"))(NullBulk, NullReply)
    same(zscore("z", "a"))(NullBulk, NullReply)
    same(zrankwithscore("z", "a"))(NilArr, NullReply)
    same(geopos("g", OneOrMoreKeys.unsafeFrom(List(Key("a"), Key("b")))))(
      Arr(Arr(Bulk("13.36"), Bulk("38.11")), NilArr),
      Arr(Arr(Dbl(13.36), Dbl(38.11)), NullReply)
    )
  }

  test("a map is read as RESP2's keys and values one after the other") {
    same(hgetall[Map[String, String]]("h"))(Arr(bulks("a", "1", "b", "2")), Dict(List(Bulk("a") -> Bulk("1"), Bulk("b") -> Bulk("2"))))
    same(hgetall[Seq[(String, String)]]("h"))(Arr(Nil), Dict(Nil))
  }

  test("pairs sent as arrays of two are read as RESP2's pairs") {
    same(zrangewithscores[String]("z", 0L, -1L))(
      Arr(bulks("x", "1.5", "y", "2")),
      Arr(Arr(Bulk("x"), Dbl(1.5)), Arr(Bulk("y"), Dbl(2d)))
    )
    same(zpopmin[String]("z", 2))(Arr(bulks("x", "1.5", "y", "2")), Arr(Arr(Bulk("x"), Dbl(1.5)), Arr(Bulk("y"), Dbl(2d))))
    same(hrandfieldswithvalues[String]("h", 2))(Arr(bulks("a", "1", "b", "2")), Arr(Arr(bulks("a", "1")), Arr(bulks("b", "2"))))
  }

  test("a set is read as RESP2's array") {
    same(smembers[String]("s"))(Arr(bulks("m", "n")), Uniq(bulks("m", "n")))
  }

  test("a verbatim string is read as text, and a boolean as 1 or 0, by a command that says RESP3 sends them") {
    same(Protocol("INFO", "server").as[Bulk, String].whenRESP3[Verbatim])(
      Bulk("# Server\r\nredis_version:8.10.3"),
      Verbatim("txt", "# Server\r\nredis_version:8.10.3")
    )
    same(eval[Num, Boolean]("return true").whenRESP3[Bool])(Num(1L), Bool(true))
    same(eval[Num, Boolean]("return false").whenRESP3[Bool])(Num(0L), Bool(false))
  }

  test("EXEC's nil, when a watched key changed, is read as nothing having run, only as each protocol sends it") {
    val transaction = Protocol.multi(get[String]("k") *: EmptyTuple)
    val queued      = List(Str("OK"), Str("QUEUED"))
    assertEquals(transaction.decodeReplies(queued :+ NilArr, RESPVersion.RESP2), None)
    assertEquals(transaction.decodeReplies(queued :+ NullReply, RESPVersion.RESP3), None)
    assert(transaction.decodeReplies(queued :+ NullReply, RESPVersion.RESP2).isLeft)
    assert(transaction.decodeReplies(queued :+ NilArr, RESPVersion.RESP3).isLeft)
  }
}
