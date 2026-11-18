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

final class WhenRESP3Spec extends BaseSpec {
  private val resp2Only = Protocol("TEST", List.empty[String]).as[Num, Long]
  private val both      = resp2Only.whenRESP3[Bulk]
  private val read      = Read.instance[Bulk, Long](b => Right(b.value.length.toLong))
  private val withRead  = resp2Only.whenRESP3(using RESPRead.instance(read))

  test("a command reads its reply as RESP3 has it only when it says how, and otherwise as under RESP2") {
    assertEquals(resp2Only.decode(Num(1L), RESPVersion.RESP3), 1L)
    assertEquals(both.decode(Num(1L), RESPVersion.RESP2), 1L)
    assertEquals(both.decode(Bulk("2"), RESPVersion.RESP3), 2L)
    assertEquals(withRead.decode(Bulk("abc"), RESPVersion.RESP3), 3L)
  }

  test("only a command that works on both protocols is told how to read its reply under RESP3") {
    assert(compileErrors("Protocol(\"TEST\", List.empty[String]).asRESP3[Num, Long].whenRESP3[Bulk]").nonEmpty)
  }

  test("mapping a command, or sending it in a transaction, keeps how it's read under each protocol") {
    val mapped = both.map(_ + 1)
    assertEquals(mapped.decode(Num(1L), RESPVersion.RESP2), 2L)
    assertEquals(mapped.decode(Bulk("2"), RESPVersion.RESP3), 3L)

    val transaction = Protocol.multi(both *: resp2Only *: EmptyTuple)
    val queued      = List(Str("OK"), Str("QUEUED"), Str("QUEUED"))
    assertEquals(transaction.decodeReplies(queued :+ Arr(Num(1L), Num(2L)), RESPVersion.RESP2), Some(Right(1L) *: Right(2L) *: EmptyTuple))
    assertEquals(
      transaction.decodeReplies(queued :+ Arr(Bulk("1"), Num(2L)), RESPVersion.RESP3),
      Some(Right(1L) *: Right(2L) *: EmptyTuple)
    )
  }
}
