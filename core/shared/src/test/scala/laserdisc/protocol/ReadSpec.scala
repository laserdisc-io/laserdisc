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

import org.scalacheck.Prop.forAll

final class ReadSpec extends BaseSpec {
  test("A Read can only be built with Read's own functions, not written by hand") {
    assertCompileErrorsContain(
      compileErrors("new Read[Bulk, String] { override def read(a: Bulk): Either[RESPDecErr, String] = Right(a.value) }"),
      "illegal inheritance from sealed trait Read",
      "Cannot extend sealed trait Read in a different source file"
    )
  }

  test("An error message is cut after 1000 characters, saying how much was left out") {
    val long = RESPDecErr("x" * 1500)
    assertEquals(long.message, ("x" * 1000) + "… (500 more characters)")
    assertEquals(long.getMessage, long.message)
    assertEquals(RESPDecErr("short").message, "short")
  }

  test("Failing to read a long reply says why before the reply, which is cut") {
    val failure = Protocol("GET", "k" *: EmptyTuple).as[Bulk, Int].decodeRESP2(Bulk("a" * 5000))
    failure match {
      case Left(RESPDecErr(message)) =>
        assert(
          message.startsWith("RESP type(s) matched but failed to deserialize correctly with error Read Error: expected Bulk(Int)"),
          message
        )
        assert(message.endsWith(" more characters)"), message)
        assert(message.length < 1100, message.length.toString)
      case other => fail(s"expected a read error, got $other")
    }
  }

  test("A cursor is read over the whole unsigned 64-bit range, and nothing else is") {
    val read = Read[Bulk, Cursor]
    assertEquals(read.read(Bulk("0")), Cursor.start)
    assertEquals(read.read(Bulk("9223372036854775808")).map(_.value), "9223372036854775808")
    assertEquals(read.read(Bulk("18446744073709551615")).map(_.value), "18446744073709551615")
    List("18446744073709551616", "-1", "+1", "", " 1", "1a").foreach { text =>
      assert(read.read(Bulk(text)).isLeft, text)
      assert(Cursor.from(text).isLeft, text)
    }
  }

  test("A cursor is shown and sent unsigned, and the same cursor is equal however it's written") {
    val last = Cursor.from("18446744073709551615").fold(sys.error, identity)
    assertEquals(last.toString, "Cursor(18446744073709551615)")
    assertEquals(Bulk(last), Bulk("18446744073709551615"))
    assertEquals(Cursor.from("007"), cursor(7L))
    assert(Cursor.start.isStart)
    assert(!last.isStart)
  }

  property("A cursor's value reads back as the same cursor") {
    forAll((c: Cursor) => assertEquals(Cursor.from(c.value), c))
  }

  test("A name is read as a Key only when it's valid UTF-8, so that two names can't be read as the same Key") {
    def read(hex: String) = Read[Bulk, Key].read(Bulk(scodec.bits.ByteVector.fromValidHex(hex)))
    // U+FFFD, which a client can write as a key's name, and a byte that isn't UTF-8, which would read as it with its bytes replaced
    assertEquals(read("efbfbd"), Key("\uFFFD"))
    assert(read("ff").left.exists(_.message.endsWith("can't be read as a Key: 0xff")), read("ff").toString)
    // half of a surrogate pair, as Java writes a lone one in Modified UTF-8
    assert(read("eda080").isLeft, read("eda080").toString)
    assertEquals(read("61c3a9"), Key("a\u00e9"))
    assert(read("").left.exists(_.message.contains("expected Bulk(Key)")), read("").toString)
  }
}
