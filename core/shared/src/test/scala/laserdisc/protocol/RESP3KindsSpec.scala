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

object RESP3KindsSpec {
  private final case class Inner(n: Long)
  private final case class Outer(name: String, inner: Inner)
  private final case class Hash(a: String, b: Int)
}

final class RESP3KindsSpec extends BaseSpec {
  import RESP3KindsSpec.*

  private implicit val inner: RecordRead[Inner] = Read.record("inner")(_.num[Long]("n").map(Inner(_)))
  private val outer: RecordRead[Outer]          = Read.record("outer") { f =>
    for {
      name  <- f.bulk[String]("name")
      inner <- f[Record, Record3, Inner]("inner")
    } yield Outer(name, inner)
  }

  test("a map reads into what RESP2's pairs read into: a Map, pairs, or a case class from a hash") {
    val pairs = List(Bulk("a") -> Bulk("1"), Bulk("b") -> Bulk("2"))
    assertEquals(RESPRead[Dict.Of[Bulk, Bulk], Map[String, Int]].read(Dict(pairs)), Map("a" -> 1, "b" -> 2))
    assertEquals(RESPRead[Dict.Of[Bulk, Bulk], Seq[(String, Int)]].read(Dict(pairs)), Seq("a" -> 1, "b" -> 2))
    assertEquals(RESPRead[Dict.Of[Bulk, Bulk], Hash].read(Dict(pairs)), Hash("1", 2))
    assertLeftEquals(
      RESPRead[Dict.Of[Bulk, Bulk], Map[String, Int]].read(Dict(List(Bulk("a") -> Bulk("x")))),
      RESPDecErr(
        "RESP type(s) matched but failed to deserialize correctly with error Read[Dict.Of, Seq] error in the second element of pair 1: Read Error: expected Bulk(Int) but was Bulk(x), reading Dict(Bulk(a) -> Bulk(x))"
      )
    )
  }

  test("a record reads a field of another kind under RESP3 when it says so, also a record nested in it") {
    val resp2 = Arr(Bulk("name"), Bulk("x"), Bulk("inner"), Arr(Bulk("n"), Num(1L)))
    val resp3 = Dict(List(Bulk("name") -> Bulk("x"), Bulk("inner") -> Dict(List(Bulk("n") -> Num(1L)))))
    assertEquals(RESPRead.instance(outer).read(resp2), Outer("x", Inner(1L)))
    assertEquals(RESPRead.instance(outer.resp3).read(resp3), Outer("x", Inner(1L)))
  }

  test("each of RESP3's kinds reads into the same types as what RESP2 sends instead") {
    assertEquals(RESPRead[Uniq.Of[Bulk], Seq[String]].read(Uniq(List(Bulk("a"), Bulk("b")))), Seq("a", "b"))
    assertEquals(RESPRead[Dbl, Double].read(Dbl(1.5)), 1.5)
    assertEquals(RESPRead[Dbl, Double].read(Dbl(Double.PositiveInfinity)), Double.PositiveInfinity)
    assertEquals(RESPRead[Dbl, NonNegDouble].read(Dbl(2.5)), NonNegDouble.unsafeFrom(2.5))
    assert(RESPRead[Dbl, NonNegDouble].read(Dbl(-1d)).isLeft)
    assertEquals(RESPRead[BigNum, BigInt].read(BigNum(BigInt("123456789012345678901234567890"))), BigInt("123456789012345678901234567890"))
    assertEquals(RESPRead[Verbatim, String].read(Verbatim("txt", "some text")), "some text")
    assertEquals(RESPRead[Bool, Boolean].read(Bool(true)), true)
    assertEquals(RESPRead[OrNull[Bulk], Option[String]].read(NullReply), None)
    assertEquals(RESPRead[OrNull[Bulk], Option[String]].read(Bulk("a")), Some("a"))
  }

  test("each of RESP3's kinds takes only what RESP3 sends, not RESP2's shape of it") {
    assert(RESPRead[Dict.Of[Bulk, Bulk], Map[String, String]].read(Arr(Bulk("a"), Bulk("1"))).isLeft)
    assert(RESPRead[Uniq.Of[Bulk], Seq[String]].read(Arr(Bulk("a"))).isLeft)
    assert(RESPRead[Dbl, Double].read(Bulk("1.5")).isLeft)
    assert(RESPRead[Verbatim, String].read(Bulk("text")).isLeft)
    assert(RESPRead[Bool, Boolean].read(Num(1L)).isLeft)
    assert(RESPRead[OrNull[Bulk], Option[String]].read(NullBulk).isLeft)
  }
}
