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

final class ConnectionPSpec extends BaseSpec with ConnectionP {
  property("The Connection protocol using echo roundtrips successfully given any String message") {
    forAll { (s: String) =>
      val protocol = echo(s)
      assertEquals(protocol.encode, Arr(Bulk("ECHO"), Bulk(s)))
      assertEquals(protocol.decodeRESP2(Bulk(s)), s)
    }
  }

  property("The Connection protocol using echo roundtrips successfully given any Int message") {
    forAll { (i: Int) =>
      val protocol = echo(i)
      assertEquals(protocol.encode, Arr(Bulk("ECHO"), Bulk(i)))
      assertEquals(protocol.decodeRESP2(Bulk(i)), i)
    }
  }

  property("The Connection protocol using ping roundtrips successfully given any String message") {
    forAll { (s: String) =>
      val protocol = ping(s)
      assertEquals(protocol.encode, Arr(Bulk("PING"), Bulk(s)))
      assertEquals(protocol.decodeRESP2(Bulk(s)), s)
    }
  }

  property("The Connection protocol using ping roundtrips successfully given any Int message") {
    forAll { (i: Int) =>
      val protocol = ping(i)
      assertEquals(protocol.encode, Arr(Bulk("PING"), Bulk(i)))
      assertEquals(protocol.decodeRESP2(Bulk(i)), i)
    }
  }

  property("The Connection protocol using ping roundtrips successfully using val to get back PONG message") {
    val protocol = ping
    assertEquals(protocol.encode, Arr(Bulk("PING")))
    assertEquals(protocol.decodeRESP2(Str(PONG.value)), PONG)
  }

  test("The Connection protocol has no auth, select, quit or hello logging in, as a connection the client opens again wouldn't have them") {
    assert(compileErrors("auth(Key(\"secret\"))").nonEmpty)
    assert(compileErrors("select(DbIndex(1))").nonEmpty)
    assert(compileErrors("quit").nonEmpty)
    assert(compileErrors("hello(Key(\"user\"), Key(\"secret\"))").nonEmpty)
    assert(compileErrors("hello(Key(\"user\"), Key(\"secret\"), ConnectionName(\"name\"))").nonEmpty)
  }

  property("The Connection protocol using swapdb roundtrips successfully given valid DbIndexes") {
    forAll { (dbi1: DbIndex, dbi2: DbIndex) =>
      val protocol = swapdb(dbi1, dbi2)
      assertEquals(protocol.encode, Arr(Bulk("SWAPDB"), Bulk(dbi1), Bulk(dbi2)))
      assertEquals(protocol.decodeRESP2(Str(OK.value)), OK)
    }
  }
}
