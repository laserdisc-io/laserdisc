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

abstract class HyperLogLogPSpec extends BaseSpec with HyperLogLogP {

  property("The HyperLogLog protocol using pfadd roundtrips successfully given key and elements") {
    forAll { (k: Key, es: OneOrMoreKeys, b: Boolean) =>
      val protocol = pfadd(k, es)
      assertEquals(protocol.encode, Arr(Bulk("PFADD") :: Bulk(k) :: es.value.map(Bulk(_))))
      assertEquals(protocol.decodeRESP2(boolToNum(b)), b)
    }
  }

  property("The HyperLogLog protocol using pfcount roundtrips successfully given keys") {
    forAll { (ks: OneOrMoreKeys, nnl: NonNegLong) =>
      val protocol = pfcount(ks)
      assertEquals(protocol.encode, Arr(Bulk("PFCOUNT") :: ks.value.map(Bulk(_))))
      assertEquals(protocol.decodeRESP2(Num(nnl.value)), nnl)
    }
  }

  test("The HyperLogLog protocol reads a pfcount above the largest Int") {
    assertEquals(pfcount(OneOrMoreKeys.unsafeFrom(List(Key("h")))).decodeRESP2(Num(3000000000L)), NonNegLong(3000000000L))
  }

  test("The HyperLogLog protocol using pfadd sends any values, an empty one and bytes included, or none") {
    val bytes = Bulk(scodec.bits.ByteVector(0xff, 0x00))
    assertEquals(pfadd(Key("h"), OneOrMore.unsafeFrom(List("", "e"))).encode, Arr(Bulk("PFADD"), Bulk("h"), Bulk(""), Bulk("e")))
    assertEquals(pfadd(Key("h"), OneOrMore.unsafeFrom(List(bytes))).encode, Arr(Bulk("PFADD"), Bulk("h"), bytes))
    assertEquals(pfadd(Key("h")).encode, Arr(Bulk("PFADD"), Bulk("h")))
    assertEquals(pfadd(Key("h")).decodeRESP2(Num(1L)), true)
  }

  test("The HyperLogLog protocol using pfmerge sends one source, or none") {
    assertEquals(pfmerge(OneOrMoreKeys.unsafeFrom(List(Key("a"))), Key("d")).encode, Arr(Bulk("PFMERGE"), Bulk("d"), Bulk("a")))
    assertEquals(pfmerge(Key("d")).encode, Arr(Bulk("PFMERGE"), Bulk("d")))
    assertEquals(pfmerge(Key("d")).decodeRESP2(Str(OK.value)), OK)
  }

  property("The HyperLogLog protocol using pfmerge roundtrips successfully given source keys and a destination key") {
    forAll { (sks: OneOrMoreKeys, dk: Key) =>
      val protocol = pfmerge(sks, dk)
      assertEquals(protocol.encode, Arr(Bulk("PFMERGE") :: Bulk(dk) :: sks.value.map(Bulk(_))))
      assertEquals(protocol.decodeRESP2(Str(OK.value)), OK)
    }
  }
}
