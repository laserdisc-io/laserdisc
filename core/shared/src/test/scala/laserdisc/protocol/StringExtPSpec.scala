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

final class StringExtPSpec extends BaseSpec with StringP with ExtPArguments {
  private val bitwise = stringtypes.bitwise.xor

  //format: off
  test("The String extended protocol using bitop sends in order from 2 to 20 keys") {
    assertEquals(bitop(k1, bitwise, k2, d).encode, frame("BITOP", "XOR", "d", "k1", "k2"))
    assertEquals(bitop(k1, bitwise, k2, k3, d).encode, frame("BITOP", "XOR", "d", "k1", "k2", "k3"))
    assertEquals(bitop(k1, bitwise, k2, k3, k4, d).encode, frame("BITOP", "XOR", "d", "k1", "k2", "k3", "k4"))
    assertEquals(bitop(k1, bitwise, k2, k3, k4, k5, d).encode, frame("BITOP", "XOR", "d", "k1", "k2", "k3", "k4", "k5"))
    assertEquals(bitop(k1, bitwise, k2, k3, k4, k5, k6, d).encode, frame("BITOP", "XOR", "d", "k1", "k2", "k3", "k4", "k5", "k6"))
    assertEquals(bitop(k1, bitwise, k2, k3, k4, k5, k6, k7, d).encode, frame("BITOP", "XOR", "d", "k1", "k2", "k3", "k4", "k5", "k6", "k7"))
    assertEquals(bitop(k1, bitwise, k2, k3, k4, k5, k6, k7, k8, d).encode, frame("BITOP", "XOR", "d", "k1", "k2", "k3", "k4", "k5", "k6", "k7", "k8"))
    assertEquals(bitop(k1, bitwise, k2, k3, k4, k5, k6, k7, k8, k9, d).encode, frame("BITOP", "XOR", "d", "k1", "k2", "k3", "k4", "k5", "k6", "k7", "k8", "k9"))
    assertEquals(bitop(k1, bitwise, k2, k3, k4, k5, k6, k7, k8, k9, k10, d).encode, frame("BITOP", "XOR", "d", "k1", "k2", "k3", "k4", "k5", "k6", "k7", "k8", "k9", "k10"))
    assertEquals(bitop(k1, bitwise, k2, k3, k4, k5, k6, k7, k8, k9, k10, k11, d).encode, frame("BITOP", "XOR", "d", "k1", "k2", "k3", "k4", "k5", "k6", "k7", "k8", "k9", "k10", "k11"))
    assertEquals(bitop(k1, bitwise, k2, k3, k4, k5, k6, k7, k8, k9, k10, k11, k12, d).encode, frame("BITOP", "XOR", "d", "k1", "k2", "k3", "k4", "k5", "k6", "k7", "k8", "k9", "k10", "k11", "k12"))
    assertEquals(bitop(k1, bitwise, k2, k3, k4, k5, k6, k7, k8, k9, k10, k11, k12, k13, d).encode, frame("BITOP", "XOR", "d", "k1", "k2", "k3", "k4", "k5", "k6", "k7", "k8", "k9", "k10", "k11", "k12", "k13"))
    assertEquals(bitop(k1, bitwise, k2, k3, k4, k5, k6, k7, k8, k9, k10, k11, k12, k13, k14, d).encode, frame("BITOP", "XOR", "d", "k1", "k2", "k3", "k4", "k5", "k6", "k7", "k8", "k9", "k10", "k11", "k12", "k13", "k14"))
    assertEquals(bitop(k1, bitwise, k2, k3, k4, k5, k6, k7, k8, k9, k10, k11, k12, k13, k14, k15, d).encode, frame("BITOP", "XOR", "d", "k1", "k2", "k3", "k4", "k5", "k6", "k7", "k8", "k9", "k10", "k11", "k12", "k13", "k14", "k15"))
    assertEquals(bitop(k1, bitwise, k2, k3, k4, k5, k6, k7, k8, k9, k10, k11, k12, k13, k14, k15, k16, d).encode, frame("BITOP", "XOR", "d", "k1", "k2", "k3", "k4", "k5", "k6", "k7", "k8", "k9", "k10", "k11", "k12", "k13", "k14", "k15", "k16"))
    assertEquals(bitop(k1, bitwise, k2, k3, k4, k5, k6, k7, k8, k9, k10, k11, k12, k13, k14, k15, k16, k17, d).encode, frame("BITOP", "XOR", "d", "k1", "k2", "k3", "k4", "k5", "k6", "k7", "k8", "k9", "k10", "k11", "k12", "k13", "k14", "k15", "k16", "k17"))
    assertEquals(bitop(k1, bitwise, k2, k3, k4, k5, k6, k7, k8, k9, k10, k11, k12, k13, k14, k15, k16, k17, k18, d).encode, frame("BITOP", "XOR", "d", "k1", "k2", "k3", "k4", "k5", "k6", "k7", "k8", "k9", "k10", "k11", "k12", "k13", "k14", "k15", "k16", "k17", "k18"))
    assertEquals(bitop(k1, bitwise, k2, k3, k4, k5, k6, k7, k8, k9, k10, k11, k12, k13, k14, k15, k16, k17, k18, k19, d).encode, frame("BITOP", "XOR", "d", "k1", "k2", "k3", "k4", "k5", "k6", "k7", "k8", "k9", "k10", "k11", "k12", "k13", "k14", "k15", "k16", "k17", "k18", "k19"))
    assertEquals(bitop(k1, bitwise, k2, k3, k4, k5, k6, k7, k8, k9, k10, k11, k12, k13, k14, k15, k16, k17, k18, k19, k20, d).encode, frame("BITOP", "XOR", "d", "k1", "k2", "k3", "k4", "k5", "k6", "k7", "k8", "k9", "k10", "k11", "k12", "k13", "k14", "k15", "k16", "k17", "k18", "k19", "k20"))
  }
  test("The String extended protocol using mget sends and reads in order from 1 to 7 keys") {
    assertEquals(mget[String](k1).encode, frame("MGET", "k1"))
    assertEquals(mget[String](k1).decodeRESP2(Arr(Bulk(m1))), m1)
    assertEquals(mget[String, String](k1, k2).encode, frame("MGET", "k1", "k2"))
    assertEquals(mget[String, String](k1, k2).decodeRESP2(Arr(Bulk(m1), Bulk(m2))), (m1, m2))
    assertEquals(mget[String, String, String](k1, k2, k3).encode, frame("MGET", "k1", "k2", "k3"))
    assertEquals(mget[String, String, String](k1, k2, k3).decodeRESP2(Arr(Bulk(m1), Bulk(m2), Bulk(m3))), (m1, m2, m3))
    assertEquals(mget[String, String, String, String](k1, k2, k3, k4).encode, frame("MGET", "k1", "k2", "k3", "k4"))
    assertEquals(mget[String, String, String, String](k1, k2, k3, k4).decodeRESP2(Arr(Bulk(m1), Bulk(m2), Bulk(m3), Bulk(m4))), (m1, m2, m3, m4))
    assertEquals(mget[String, String, String, String, String](k1, k2, k3, k4, k5).encode, frame("MGET", "k1", "k2", "k3", "k4", "k5"))
    assertEquals(mget[String, String, String, String, String](k1, k2, k3, k4, k5).decodeRESP2(Arr(Bulk(m1), Bulk(m2), Bulk(m3), Bulk(m4), Bulk(m5))), (m1, m2, m3, m4, m5))
    assertEquals(mget[String, String, String, String, String, String](k1, k2, k3, k4, k5, k6).encode, frame("MGET", "k1", "k2", "k3", "k4", "k5", "k6"))
    assertEquals(mget[String, String, String, String, String, String](k1, k2, k3, k4, k5, k6).decodeRESP2(Arr(Bulk(m1), Bulk(m2), Bulk(m3), Bulk(m4), Bulk(m5), Bulk(m6))), (m1, m2, m3, m4, m5, m6))
    assertEquals(mget[String, String, String, String, String, String, String](k1, k2, k3, k4, k5, k6, k7).encode, frame("MGET", "k1", "k2", "k3", "k4", "k5", "k6", "k7"))
    assertEquals(mget[String, String, String, String, String, String, String](k1, k2, k3, k4, k5, k6, k7).decodeRESP2(Arr(Bulk(m1), Bulk(m2), Bulk(m3), Bulk(m4), Bulk(m5), Bulk(m6), Bulk(m7))), (m1, m2, m3, m4, m5, m6, m7))
  }
  test("The String extended protocol using mget sends and reads in order from 8 to 11 keys") {
    assertEquals(mget[String, String, String, String, String, String, String, String](k1, k2, k3, k4, k5, k6, k7, k8).encode, frame("MGET", "k1", "k2", "k3", "k4", "k5", "k6", "k7", "k8"))
    assertEquals(mget[String, String, String, String, String, String, String, String](k1, k2, k3, k4, k5, k6, k7, k8).decodeRESP2(Arr(Bulk(m1), Bulk(m2), Bulk(m3), Bulk(m4), Bulk(m5), Bulk(m6), Bulk(m7), Bulk(m8))), (m1, m2, m3, m4, m5, m6, m7, m8))
    assertEquals(mget[String, String, String, String, String, String, String, String, String](k1, k2, k3, k4, k5, k6, k7, k8, k9).encode, frame("MGET", "k1", "k2", "k3", "k4", "k5", "k6", "k7", "k8", "k9"))
    assertEquals(mget[String, String, String, String, String, String, String, String, String](k1, k2, k3, k4, k5, k6, k7, k8, k9).decodeRESP2(Arr(Bulk(m1), Bulk(m2), Bulk(m3), Bulk(m4), Bulk(m5), Bulk(m6), Bulk(m7), Bulk(m8), Bulk(m9))), (m1, m2, m3, m4, m5, m6, m7, m8, m9))
    assertEquals(mget[String, String, String, String, String, String, String, String, String, String](k1, k2, k3, k4, k5, k6, k7, k8, k9, k10).encode, frame("MGET", "k1", "k2", "k3", "k4", "k5", "k6", "k7", "k8", "k9", "k10"))
    assertEquals(mget[String, String, String, String, String, String, String, String, String, String](k1, k2, k3, k4, k5, k6, k7, k8, k9, k10).decodeRESP2(Arr(Bulk(m1), Bulk(m2), Bulk(m3), Bulk(m4), Bulk(m5), Bulk(m6), Bulk(m7), Bulk(m8), Bulk(m9), Bulk(m10))), (m1, m2, m3, m4, m5, m6, m7, m8, m9, m10))
    assertEquals(mget[String, String, String, String, String, String, String, String, String, String, String](k1, k2, k3, k4, k5, k6, k7, k8, k9, k10, k11).encode, frame("MGET", "k1", "k2", "k3", "k4", "k5", "k6", "k7", "k8", "k9", "k10", "k11"))
    assertEquals(mget[String, String, String, String, String, String, String, String, String, String, String](k1, k2, k3, k4, k5, k6, k7, k8, k9, k10, k11).decodeRESP2(Arr(Bulk(m1), Bulk(m2), Bulk(m3), Bulk(m4), Bulk(m5), Bulk(m6), Bulk(m7), Bulk(m8), Bulk(m9), Bulk(m10), Bulk(m11))), (m1, m2, m3, m4, m5, m6, m7, m8, m9, m10, m11))
  }
  test("The String extended protocol using mget sends and reads in order from 12 to 14 keys") {
    assertEquals(mget[String, String, String, String, String, String, String, String, String, String, String, String](k1, k2, k3, k4, k5, k6, k7, k8, k9, k10, k11, k12).encode, frame("MGET", "k1", "k2", "k3", "k4", "k5", "k6", "k7", "k8", "k9", "k10", "k11", "k12"))
    assertEquals(mget[String, String, String, String, String, String, String, String, String, String, String, String](k1, k2, k3, k4, k5, k6, k7, k8, k9, k10, k11, k12).decodeRESP2(Arr(Bulk(m1), Bulk(m2), Bulk(m3), Bulk(m4), Bulk(m5), Bulk(m6), Bulk(m7), Bulk(m8), Bulk(m9), Bulk(m10), Bulk(m11), Bulk(m12))), (m1, m2, m3, m4, m5, m6, m7, m8, m9, m10, m11, m12))
    assertEquals(mget[String, String, String, String, String, String, String, String, String, String, String, String, String](k1, k2, k3, k4, k5, k6, k7, k8, k9, k10, k11, k12, k13).encode, frame("MGET", "k1", "k2", "k3", "k4", "k5", "k6", "k7", "k8", "k9", "k10", "k11", "k12", "k13"))
    assertEquals(mget[String, String, String, String, String, String, String, String, String, String, String, String, String](k1, k2, k3, k4, k5, k6, k7, k8, k9, k10, k11, k12, k13).decodeRESP2(Arr(Bulk(m1), Bulk(m2), Bulk(m3), Bulk(m4), Bulk(m5), Bulk(m6), Bulk(m7), Bulk(m8), Bulk(m9), Bulk(m10), Bulk(m11), Bulk(m12), Bulk(m13))), (m1, m2, m3, m4, m5, m6, m7, m8, m9, m10, m11, m12, m13))
    assertEquals(mget[String, String, String, String, String, String, String, String, String, String, String, String, String, String](k1, k2, k3, k4, k5, k6, k7, k8, k9, k10, k11, k12, k13, k14).encode, frame("MGET", "k1", "k2", "k3", "k4", "k5", "k6", "k7", "k8", "k9", "k10", "k11", "k12", "k13", "k14"))
    assertEquals(mget[String, String, String, String, String, String, String, String, String, String, String, String, String, String](k1, k2, k3, k4, k5, k6, k7, k8, k9, k10, k11, k12, k13, k14).decodeRESP2(Arr(Bulk(m1), Bulk(m2), Bulk(m3), Bulk(m4), Bulk(m5), Bulk(m6), Bulk(m7), Bulk(m8), Bulk(m9), Bulk(m10), Bulk(m11), Bulk(m12), Bulk(m13), Bulk(m14))), (m1, m2, m3, m4, m5, m6, m7, m8, m9, m10, m11, m12, m13, m14))
  }
  test("The String extended protocol using mget sends and reads in order from 15 to 17 keys") {
    assertEquals(mget[String, String, String, String, String, String, String, String, String, String, String, String, String, String, String](k1, k2, k3, k4, k5, k6, k7, k8, k9, k10, k11, k12, k13, k14, k15).encode, frame("MGET", "k1", "k2", "k3", "k4", "k5", "k6", "k7", "k8", "k9", "k10", "k11", "k12", "k13", "k14", "k15"))
    assertEquals(mget[String, String, String, String, String, String, String, String, String, String, String, String, String, String, String](k1, k2, k3, k4, k5, k6, k7, k8, k9, k10, k11, k12, k13, k14, k15).decodeRESP2(Arr(Bulk(m1), Bulk(m2), Bulk(m3), Bulk(m4), Bulk(m5), Bulk(m6), Bulk(m7), Bulk(m8), Bulk(m9), Bulk(m10), Bulk(m11), Bulk(m12), Bulk(m13), Bulk(m14), Bulk(m15))), (m1, m2, m3, m4, m5, m6, m7, m8, m9, m10, m11, m12, m13, m14, m15))
    assertEquals(mget[String, String, String, String, String, String, String, String, String, String, String, String, String, String, String, String](k1, k2, k3, k4, k5, k6, k7, k8, k9, k10, k11, k12, k13, k14, k15, k16).encode, frame("MGET", "k1", "k2", "k3", "k4", "k5", "k6", "k7", "k8", "k9", "k10", "k11", "k12", "k13", "k14", "k15", "k16"))
    assertEquals(mget[String, String, String, String, String, String, String, String, String, String, String, String, String, String, String, String](k1, k2, k3, k4, k5, k6, k7, k8, k9, k10, k11, k12, k13, k14, k15, k16).decodeRESP2(Arr(Bulk(m1), Bulk(m2), Bulk(m3), Bulk(m4), Bulk(m5), Bulk(m6), Bulk(m7), Bulk(m8), Bulk(m9), Bulk(m10), Bulk(m11), Bulk(m12), Bulk(m13), Bulk(m14), Bulk(m15), Bulk(m16))), (m1, m2, m3, m4, m5, m6, m7, m8, m9, m10, m11, m12, m13, m14, m15, m16))
    assertEquals(mget[String, String, String, String, String, String, String, String, String, String, String, String, String, String, String, String, String](k1, k2, k3, k4, k5, k6, k7, k8, k9, k10, k11, k12, k13, k14, k15, k16, k17).encode, frame("MGET", "k1", "k2", "k3", "k4", "k5", "k6", "k7", "k8", "k9", "k10", "k11", "k12", "k13", "k14", "k15", "k16", "k17"))
    assertEquals(mget[String, String, String, String, String, String, String, String, String, String, String, String, String, String, String, String, String](k1, k2, k3, k4, k5, k6, k7, k8, k9, k10, k11, k12, k13, k14, k15, k16, k17).decodeRESP2(Arr(Bulk(m1), Bulk(m2), Bulk(m3), Bulk(m4), Bulk(m5), Bulk(m6), Bulk(m7), Bulk(m8), Bulk(m9), Bulk(m10), Bulk(m11), Bulk(m12), Bulk(m13), Bulk(m14), Bulk(m15), Bulk(m16), Bulk(m17))), (m1, m2, m3, m4, m5, m6, m7, m8, m9, m10, m11, m12, m13, m14, m15, m16, m17))
  }
  test("The String extended protocol using mget sends and reads in order from 18 to 20 keys") {
    assertEquals(mget[String, String, String, String, String, String, String, String, String, String, String, String, String, String, String, String, String, String](k1, k2, k3, k4, k5, k6, k7, k8, k9, k10, k11, k12, k13, k14, k15, k16, k17, k18).encode, frame("MGET", "k1", "k2", "k3", "k4", "k5", "k6", "k7", "k8", "k9", "k10", "k11", "k12", "k13", "k14", "k15", "k16", "k17", "k18"))
    assertEquals(mget[String, String, String, String, String, String, String, String, String, String, String, String, String, String, String, String, String, String](k1, k2, k3, k4, k5, k6, k7, k8, k9, k10, k11, k12, k13, k14, k15, k16, k17, k18).decodeRESP2(Arr(Bulk(m1), Bulk(m2), Bulk(m3), Bulk(m4), Bulk(m5), Bulk(m6), Bulk(m7), Bulk(m8), Bulk(m9), Bulk(m10), Bulk(m11), Bulk(m12), Bulk(m13), Bulk(m14), Bulk(m15), Bulk(m16), Bulk(m17), Bulk(m18))), (m1, m2, m3, m4, m5, m6, m7, m8, m9, m10, m11, m12, m13, m14, m15, m16, m17, m18))
    assertEquals(mget[String, String, String, String, String, String, String, String, String, String, String, String, String, String, String, String, String, String, String](k1, k2, k3, k4, k5, k6, k7, k8, k9, k10, k11, k12, k13, k14, k15, k16, k17, k18, k19).encode, frame("MGET", "k1", "k2", "k3", "k4", "k5", "k6", "k7", "k8", "k9", "k10", "k11", "k12", "k13", "k14", "k15", "k16", "k17", "k18", "k19"))
    assertEquals(mget[String, String, String, String, String, String, String, String, String, String, String, String, String, String, String, String, String, String, String](k1, k2, k3, k4, k5, k6, k7, k8, k9, k10, k11, k12, k13, k14, k15, k16, k17, k18, k19).decodeRESP2(Arr(Bulk(m1), Bulk(m2), Bulk(m3), Bulk(m4), Bulk(m5), Bulk(m6), Bulk(m7), Bulk(m8), Bulk(m9), Bulk(m10), Bulk(m11), Bulk(m12), Bulk(m13), Bulk(m14), Bulk(m15), Bulk(m16), Bulk(m17), Bulk(m18), Bulk(m19))), (m1, m2, m3, m4, m5, m6, m7, m8, m9, m10, m11, m12, m13, m14, m15, m16, m17, m18, m19))
    assertEquals(mget[String, String, String, String, String, String, String, String, String, String, String, String, String, String, String, String, String, String, String, String](k1, k2, k3, k4, k5, k6, k7, k8, k9, k10, k11, k12, k13, k14, k15, k16, k17, k18, k19, k20).encode, frame("MGET", "k1", "k2", "k3", "k4", "k5", "k6", "k7", "k8", "k9", "k10", "k11", "k12", "k13", "k14", "k15", "k16", "k17", "k18", "k19", "k20"))
    assertEquals(mget[String, String, String, String, String, String, String, String, String, String, String, String, String, String, String, String, String, String, String, String](k1, k2, k3, k4, k5, k6, k7, k8, k9, k10, k11, k12, k13, k14, k15, k16, k17, k18, k19, k20).decodeRESP2(Arr(Bulk(m1), Bulk(m2), Bulk(m3), Bulk(m4), Bulk(m5), Bulk(m6), Bulk(m7), Bulk(m8), Bulk(m9), Bulk(m10), Bulk(m11), Bulk(m12), Bulk(m13), Bulk(m14), Bulk(m15), Bulk(m16), Bulk(m17), Bulk(m18), Bulk(m19), Bulk(m20))), (m1, m2, m3, m4, m5, m6, m7, m8, m9, m10, m11, m12, m13, m14, m15, m16, m17, m18, m19, m20))
  }
  test("The String extended protocol using mget sends and reads in order from 21 to 22 keys") {
    assertEquals(mget[String, String, String, String, String, String, String, String, String, String, String, String, String, String, String, String, String, String, String, String, String](k1, k2, k3, k4, k5, k6, k7, k8, k9, k10, k11, k12, k13, k14, k15, k16, k17, k18, k19, k20, k21).encode, frame("MGET", "k1", "k2", "k3", "k4", "k5", "k6", "k7", "k8", "k9", "k10", "k11", "k12", "k13", "k14", "k15", "k16", "k17", "k18", "k19", "k20", "k21"))
    assertEquals(mget[String, String, String, String, String, String, String, String, String, String, String, String, String, String, String, String, String, String, String, String, String](k1, k2, k3, k4, k5, k6, k7, k8, k9, k10, k11, k12, k13, k14, k15, k16, k17, k18, k19, k20, k21).decodeRESP2(Arr(Bulk(m1), Bulk(m2), Bulk(m3), Bulk(m4), Bulk(m5), Bulk(m6), Bulk(m7), Bulk(m8), Bulk(m9), Bulk(m10), Bulk(m11), Bulk(m12), Bulk(m13), Bulk(m14), Bulk(m15), Bulk(m16), Bulk(m17), Bulk(m18), Bulk(m19), Bulk(m20), Bulk(m21))), (m1, m2, m3, m4, m5, m6, m7, m8, m9, m10, m11, m12, m13, m14, m15, m16, m17, m18, m19, m20, m21))
    assertEquals(mget[String, String, String, String, String, String, String, String, String, String, String, String, String, String, String, String, String, String, String, String, String, String](k1, k2, k3, k4, k5, k6, k7, k8, k9, k10, k11, k12, k13, k14, k15, k16, k17, k18, k19, k20, k21, k22).encode, frame("MGET", "k1", "k2", "k3", "k4", "k5", "k6", "k7", "k8", "k9", "k10", "k11", "k12", "k13", "k14", "k15", "k16", "k17", "k18", "k19", "k20", "k21", "k22"))
    assertEquals(mget[String, String, String, String, String, String, String, String, String, String, String, String, String, String, String, String, String, String, String, String, String, String](k1, k2, k3, k4, k5, k6, k7, k8, k9, k10, k11, k12, k13, k14, k15, k16, k17, k18, k19, k20, k21, k22).decodeRESP2(Arr(Bulk(m1), Bulk(m2), Bulk(m3), Bulk(m4), Bulk(m5), Bulk(m6), Bulk(m7), Bulk(m8), Bulk(m9), Bulk(m10), Bulk(m11), Bulk(m12), Bulk(m13), Bulk(m14), Bulk(m15), Bulk(m16), Bulk(m17), Bulk(m18), Bulk(m19), Bulk(m20), Bulk(m21), Bulk(m22))), (m1, m2, m3, m4, m5, m6, m7, m8, m9, m10, m11, m12, m13, m14, m15, m16, m17, m18, m19, m20, m21, m22))
  }
  test("The String extended protocol using mget reads a missing key as None where the type is an Option") {
    assertEquals(mget[String, Option[String]](k1, k2).decodeRESP2(Arr(Bulk(m1), NullBulk)), (m1, None))
  }
  test("The String extended protocol using mget doesn't compile with a number of types other than the number of keys") {
    assert(compileErrors("mget[Int, Int](k1)").nonEmpty)
    assert(compileErrors("mget[Int](k1, k2)").nonEmpty)
    assert(compileErrors("mget[(Int, Int, Int)](k1, k2)").nonEmpty)
    assert(compileErrors("mget[Seq[Option[Int]]](k1, k2)").nonEmpty)
  }
  test("The String extended protocol using mget reads a Seq given a list of keys") {
    val keys = OneOrMoreKeys.unsafeFrom(List(k1, k2))
    assertEquals(mget[Seq[Option[String]]](keys).encode, frame("MGET", "k1", "k2"))
    assertEquals(mget[Seq[Option[String]]](keys).decodeRESP2(Arr(Bulk(m1), NullBulk)), Seq(Some(m1), None))
  }
  test("The String extended protocol using mset sends in order from 1 to 22 keys") {
    assertEquals(mset(k1, m1).encode, frame("MSET", "k1", "m1"))
    assertEquals(mset(k1, m1, k2, m2).encode, frame("MSET", "k1", "m1", "k2", "m2"))
    assertEquals(mset(k1, m1, k2, m2, k3, m3).encode, frame("MSET", "k1", "m1", "k2", "m2", "k3", "m3"))
    assertEquals(mset(k1, m1, k2, m2, k3, m3, k4, m4).encode, frame("MSET", "k1", "m1", "k2", "m2", "k3", "m3", "k4", "m4"))
    assertEquals(mset(k1, m1, k2, m2, k3, m3, k4, m4, k5, m5).encode, frame("MSET", "k1", "m1", "k2", "m2", "k3", "m3", "k4", "m4", "k5", "m5"))
    assertEquals(mset(k1, m1, k2, m2, k3, m3, k4, m4, k5, m5, k6, m6).encode, frame("MSET", "k1", "m1", "k2", "m2", "k3", "m3", "k4", "m4", "k5", "m5", "k6", "m6"))
    assertEquals(mset(k1, m1, k2, m2, k3, m3, k4, m4, k5, m5, k6, m6, k7, m7).encode, frame("MSET", "k1", "m1", "k2", "m2", "k3", "m3", "k4", "m4", "k5", "m5", "k6", "m6", "k7", "m7"))
    assertEquals(mset(k1, m1, k2, m2, k3, m3, k4, m4, k5, m5, k6, m6, k7, m7, k8, m8).encode, frame("MSET", "k1", "m1", "k2", "m2", "k3", "m3", "k4", "m4", "k5", "m5", "k6", "m6", "k7", "m7", "k8", "m8"))
    assertEquals(mset(k1, m1, k2, m2, k3, m3, k4, m4, k5, m5, k6, m6, k7, m7, k8, m8, k9, m9).encode, frame("MSET", "k1", "m1", "k2", "m2", "k3", "m3", "k4", "m4", "k5", "m5", "k6", "m6", "k7", "m7", "k8", "m8", "k9", "m9"))
    assertEquals(mset(k1, m1, k2, m2, k3, m3, k4, m4, k5, m5, k6, m6, k7, m7, k8, m8, k9, m9, k10, m10).encode, frame("MSET", "k1", "m1", "k2", "m2", "k3", "m3", "k4", "m4", "k5", "m5", "k6", "m6", "k7", "m7", "k8", "m8", "k9", "m9", "k10", "m10"))
    assertEquals(mset(k1, m1, k2, m2, k3, m3, k4, m4, k5, m5, k6, m6, k7, m7, k8, m8, k9, m9, k10, m10, k11, m11).encode, frame("MSET", "k1", "m1", "k2", "m2", "k3", "m3", "k4", "m4", "k5", "m5", "k6", "m6", "k7", "m7", "k8", "m8", "k9", "m9", "k10", "m10", "k11", "m11"))
    assertEquals(mset(k1, m1, k2, m2, k3, m3, k4, m4, k5, m5, k6, m6, k7, m7, k8, m8, k9, m9, k10, m10, k11, m11, k12, m12).encode, frame("MSET", "k1", "m1", "k2", "m2", "k3", "m3", "k4", "m4", "k5", "m5", "k6", "m6", "k7", "m7", "k8", "m8", "k9", "m9", "k10", "m10", "k11", "m11", "k12", "m12"))
    assertEquals(mset(k1, m1, k2, m2, k3, m3, k4, m4, k5, m5, k6, m6, k7, m7, k8, m8, k9, m9, k10, m10, k11, m11, k12, m12, k13, m13).encode, frame("MSET", "k1", "m1", "k2", "m2", "k3", "m3", "k4", "m4", "k5", "m5", "k6", "m6", "k7", "m7", "k8", "m8", "k9", "m9", "k10", "m10", "k11", "m11", "k12", "m12", "k13", "m13"))
    assertEquals(mset(k1, m1, k2, m2, k3, m3, k4, m4, k5, m5, k6, m6, k7, m7, k8, m8, k9, m9, k10, m10, k11, m11, k12, m12, k13, m13, k14, m14).encode, frame("MSET", "k1", "m1", "k2", "m2", "k3", "m3", "k4", "m4", "k5", "m5", "k6", "m6", "k7", "m7", "k8", "m8", "k9", "m9", "k10", "m10", "k11", "m11", "k12", "m12", "k13", "m13", "k14", "m14"))
    assertEquals(mset(k1, m1, k2, m2, k3, m3, k4, m4, k5, m5, k6, m6, k7, m7, k8, m8, k9, m9, k10, m10, k11, m11, k12, m12, k13, m13, k14, m14, k15, m15).encode, frame("MSET", "k1", "m1", "k2", "m2", "k3", "m3", "k4", "m4", "k5", "m5", "k6", "m6", "k7", "m7", "k8", "m8", "k9", "m9", "k10", "m10", "k11", "m11", "k12", "m12", "k13", "m13", "k14", "m14", "k15", "m15"))
    assertEquals(mset(k1, m1, k2, m2, k3, m3, k4, m4, k5, m5, k6, m6, k7, m7, k8, m8, k9, m9, k10, m10, k11, m11, k12, m12, k13, m13, k14, m14, k15, m15, k16, m16).encode, frame("MSET", "k1", "m1", "k2", "m2", "k3", "m3", "k4", "m4", "k5", "m5", "k6", "m6", "k7", "m7", "k8", "m8", "k9", "m9", "k10", "m10", "k11", "m11", "k12", "m12", "k13", "m13", "k14", "m14", "k15", "m15", "k16", "m16"))
    assertEquals(mset(k1, m1, k2, m2, k3, m3, k4, m4, k5, m5, k6, m6, k7, m7, k8, m8, k9, m9, k10, m10, k11, m11, k12, m12, k13, m13, k14, m14, k15, m15, k16, m16, k17, m17).encode, frame("MSET", "k1", "m1", "k2", "m2", "k3", "m3", "k4", "m4", "k5", "m5", "k6", "m6", "k7", "m7", "k8", "m8", "k9", "m9", "k10", "m10", "k11", "m11", "k12", "m12", "k13", "m13", "k14", "m14", "k15", "m15", "k16", "m16", "k17", "m17"))
    assertEquals(mset(k1, m1, k2, m2, k3, m3, k4, m4, k5, m5, k6, m6, k7, m7, k8, m8, k9, m9, k10, m10, k11, m11, k12, m12, k13, m13, k14, m14, k15, m15, k16, m16, k17, m17, k18, m18).encode, frame("MSET", "k1", "m1", "k2", "m2", "k3", "m3", "k4", "m4", "k5", "m5", "k6", "m6", "k7", "m7", "k8", "m8", "k9", "m9", "k10", "m10", "k11", "m11", "k12", "m12", "k13", "m13", "k14", "m14", "k15", "m15", "k16", "m16", "k17", "m17", "k18", "m18"))
    assertEquals(mset(k1, m1, k2, m2, k3, m3, k4, m4, k5, m5, k6, m6, k7, m7, k8, m8, k9, m9, k10, m10, k11, m11, k12, m12, k13, m13, k14, m14, k15, m15, k16, m16, k17, m17, k18, m18, k19, m19).encode, frame("MSET", "k1", "m1", "k2", "m2", "k3", "m3", "k4", "m4", "k5", "m5", "k6", "m6", "k7", "m7", "k8", "m8", "k9", "m9", "k10", "m10", "k11", "m11", "k12", "m12", "k13", "m13", "k14", "m14", "k15", "m15", "k16", "m16", "k17", "m17", "k18", "m18", "k19", "m19"))
    assertEquals(mset(k1, m1, k2, m2, k3, m3, k4, m4, k5, m5, k6, m6, k7, m7, k8, m8, k9, m9, k10, m10, k11, m11, k12, m12, k13, m13, k14, m14, k15, m15, k16, m16, k17, m17, k18, m18, k19, m19, k20, m20).encode, frame("MSET", "k1", "m1", "k2", "m2", "k3", "m3", "k4", "m4", "k5", "m5", "k6", "m6", "k7", "m7", "k8", "m8", "k9", "m9", "k10", "m10", "k11", "m11", "k12", "m12", "k13", "m13", "k14", "m14", "k15", "m15", "k16", "m16", "k17", "m17", "k18", "m18", "k19", "m19", "k20", "m20"))
    assertEquals(mset(k1, m1, k2, m2, k3, m3, k4, m4, k5, m5, k6, m6, k7, m7, k8, m8, k9, m9, k10, m10, k11, m11, k12, m12, k13, m13, k14, m14, k15, m15, k16, m16, k17, m17, k18, m18, k19, m19, k20, m20, k21, m21).encode, frame("MSET", "k1", "m1", "k2", "m2", "k3", "m3", "k4", "m4", "k5", "m5", "k6", "m6", "k7", "m7", "k8", "m8", "k9", "m9", "k10", "m10", "k11", "m11", "k12", "m12", "k13", "m13", "k14", "m14", "k15", "m15", "k16", "m16", "k17", "m17", "k18", "m18", "k19", "m19", "k20", "m20", "k21", "m21"))
    assertEquals(mset(k1, m1, k2, m2, k3, m3, k4, m4, k5, m5, k6, m6, k7, m7, k8, m8, k9, m9, k10, m10, k11, m11, k12, m12, k13, m13, k14, m14, k15, m15, k16, m16, k17, m17, k18, m18, k19, m19, k20, m20, k21, m21, k22, m22).encode, frame("MSET", "k1", "m1", "k2", "m2", "k3", "m3", "k4", "m4", "k5", "m5", "k6", "m6", "k7", "m7", "k8", "m8", "k9", "m9", "k10", "m10", "k11", "m11", "k12", "m12", "k13", "m13", "k14", "m14", "k15", "m15", "k16", "m16", "k17", "m17", "k18", "m18", "k19", "m19", "k20", "m20", "k21", "m21", "k22", "m22"))
  }
  test("The String extended protocol using msetnx sends in order from 1 to 22 keys") {
    assertEquals(msetnx(k1, m1).encode, frame("MSETNX", "k1", "m1"))
    assertEquals(msetnx(k1, m1, k2, m2).encode, frame("MSETNX", "k1", "m1", "k2", "m2"))
    assertEquals(msetnx(k1, m1, k2, m2, k3, m3).encode, frame("MSETNX", "k1", "m1", "k2", "m2", "k3", "m3"))
    assertEquals(msetnx(k1, m1, k2, m2, k3, m3, k4, m4).encode, frame("MSETNX", "k1", "m1", "k2", "m2", "k3", "m3", "k4", "m4"))
    assertEquals(msetnx(k1, m1, k2, m2, k3, m3, k4, m4, k5, m5).encode, frame("MSETNX", "k1", "m1", "k2", "m2", "k3", "m3", "k4", "m4", "k5", "m5"))
    assertEquals(msetnx(k1, m1, k2, m2, k3, m3, k4, m4, k5, m5, k6, m6).encode, frame("MSETNX", "k1", "m1", "k2", "m2", "k3", "m3", "k4", "m4", "k5", "m5", "k6", "m6"))
    assertEquals(msetnx(k1, m1, k2, m2, k3, m3, k4, m4, k5, m5, k6, m6, k7, m7).encode, frame("MSETNX", "k1", "m1", "k2", "m2", "k3", "m3", "k4", "m4", "k5", "m5", "k6", "m6", "k7", "m7"))
    assertEquals(msetnx(k1, m1, k2, m2, k3, m3, k4, m4, k5, m5, k6, m6, k7, m7, k8, m8).encode, frame("MSETNX", "k1", "m1", "k2", "m2", "k3", "m3", "k4", "m4", "k5", "m5", "k6", "m6", "k7", "m7", "k8", "m8"))
    assertEquals(msetnx(k1, m1, k2, m2, k3, m3, k4, m4, k5, m5, k6, m6, k7, m7, k8, m8, k9, m9).encode, frame("MSETNX", "k1", "m1", "k2", "m2", "k3", "m3", "k4", "m4", "k5", "m5", "k6", "m6", "k7", "m7", "k8", "m8", "k9", "m9"))
    assertEquals(msetnx(k1, m1, k2, m2, k3, m3, k4, m4, k5, m5, k6, m6, k7, m7, k8, m8, k9, m9, k10, m10).encode, frame("MSETNX", "k1", "m1", "k2", "m2", "k3", "m3", "k4", "m4", "k5", "m5", "k6", "m6", "k7", "m7", "k8", "m8", "k9", "m9", "k10", "m10"))
    assertEquals(msetnx(k1, m1, k2, m2, k3, m3, k4, m4, k5, m5, k6, m6, k7, m7, k8, m8, k9, m9, k10, m10, k11, m11).encode, frame("MSETNX", "k1", "m1", "k2", "m2", "k3", "m3", "k4", "m4", "k5", "m5", "k6", "m6", "k7", "m7", "k8", "m8", "k9", "m9", "k10", "m10", "k11", "m11"))
    assertEquals(msetnx(k1, m1, k2, m2, k3, m3, k4, m4, k5, m5, k6, m6, k7, m7, k8, m8, k9, m9, k10, m10, k11, m11, k12, m12).encode, frame("MSETNX", "k1", "m1", "k2", "m2", "k3", "m3", "k4", "m4", "k5", "m5", "k6", "m6", "k7", "m7", "k8", "m8", "k9", "m9", "k10", "m10", "k11", "m11", "k12", "m12"))
    assertEquals(msetnx(k1, m1, k2, m2, k3, m3, k4, m4, k5, m5, k6, m6, k7, m7, k8, m8, k9, m9, k10, m10, k11, m11, k12, m12, k13, m13).encode, frame("MSETNX", "k1", "m1", "k2", "m2", "k3", "m3", "k4", "m4", "k5", "m5", "k6", "m6", "k7", "m7", "k8", "m8", "k9", "m9", "k10", "m10", "k11", "m11", "k12", "m12", "k13", "m13"))
    assertEquals(msetnx(k1, m1, k2, m2, k3, m3, k4, m4, k5, m5, k6, m6, k7, m7, k8, m8, k9, m9, k10, m10, k11, m11, k12, m12, k13, m13, k14, m14).encode, frame("MSETNX", "k1", "m1", "k2", "m2", "k3", "m3", "k4", "m4", "k5", "m5", "k6", "m6", "k7", "m7", "k8", "m8", "k9", "m9", "k10", "m10", "k11", "m11", "k12", "m12", "k13", "m13", "k14", "m14"))
    assertEquals(msetnx(k1, m1, k2, m2, k3, m3, k4, m4, k5, m5, k6, m6, k7, m7, k8, m8, k9, m9, k10, m10, k11, m11, k12, m12, k13, m13, k14, m14, k15, m15).encode, frame("MSETNX", "k1", "m1", "k2", "m2", "k3", "m3", "k4", "m4", "k5", "m5", "k6", "m6", "k7", "m7", "k8", "m8", "k9", "m9", "k10", "m10", "k11", "m11", "k12", "m12", "k13", "m13", "k14", "m14", "k15", "m15"))
    assertEquals(msetnx(k1, m1, k2, m2, k3, m3, k4, m4, k5, m5, k6, m6, k7, m7, k8, m8, k9, m9, k10, m10, k11, m11, k12, m12, k13, m13, k14, m14, k15, m15, k16, m16).encode, frame("MSETNX", "k1", "m1", "k2", "m2", "k3", "m3", "k4", "m4", "k5", "m5", "k6", "m6", "k7", "m7", "k8", "m8", "k9", "m9", "k10", "m10", "k11", "m11", "k12", "m12", "k13", "m13", "k14", "m14", "k15", "m15", "k16", "m16"))
    assertEquals(msetnx(k1, m1, k2, m2, k3, m3, k4, m4, k5, m5, k6, m6, k7, m7, k8, m8, k9, m9, k10, m10, k11, m11, k12, m12, k13, m13, k14, m14, k15, m15, k16, m16, k17, m17).encode, frame("MSETNX", "k1", "m1", "k2", "m2", "k3", "m3", "k4", "m4", "k5", "m5", "k6", "m6", "k7", "m7", "k8", "m8", "k9", "m9", "k10", "m10", "k11", "m11", "k12", "m12", "k13", "m13", "k14", "m14", "k15", "m15", "k16", "m16", "k17", "m17"))
    assertEquals(msetnx(k1, m1, k2, m2, k3, m3, k4, m4, k5, m5, k6, m6, k7, m7, k8, m8, k9, m9, k10, m10, k11, m11, k12, m12, k13, m13, k14, m14, k15, m15, k16, m16, k17, m17, k18, m18).encode, frame("MSETNX", "k1", "m1", "k2", "m2", "k3", "m3", "k4", "m4", "k5", "m5", "k6", "m6", "k7", "m7", "k8", "m8", "k9", "m9", "k10", "m10", "k11", "m11", "k12", "m12", "k13", "m13", "k14", "m14", "k15", "m15", "k16", "m16", "k17", "m17", "k18", "m18"))
    assertEquals(msetnx(k1, m1, k2, m2, k3, m3, k4, m4, k5, m5, k6, m6, k7, m7, k8, m8, k9, m9, k10, m10, k11, m11, k12, m12, k13, m13, k14, m14, k15, m15, k16, m16, k17, m17, k18, m18, k19, m19).encode, frame("MSETNX", "k1", "m1", "k2", "m2", "k3", "m3", "k4", "m4", "k5", "m5", "k6", "m6", "k7", "m7", "k8", "m8", "k9", "m9", "k10", "m10", "k11", "m11", "k12", "m12", "k13", "m13", "k14", "m14", "k15", "m15", "k16", "m16", "k17", "m17", "k18", "m18", "k19", "m19"))
    assertEquals(msetnx(k1, m1, k2, m2, k3, m3, k4, m4, k5, m5, k6, m6, k7, m7, k8, m8, k9, m9, k10, m10, k11, m11, k12, m12, k13, m13, k14, m14, k15, m15, k16, m16, k17, m17, k18, m18, k19, m19, k20, m20).encode, frame("MSETNX", "k1", "m1", "k2", "m2", "k3", "m3", "k4", "m4", "k5", "m5", "k6", "m6", "k7", "m7", "k8", "m8", "k9", "m9", "k10", "m10", "k11", "m11", "k12", "m12", "k13", "m13", "k14", "m14", "k15", "m15", "k16", "m16", "k17", "m17", "k18", "m18", "k19", "m19", "k20", "m20"))
    assertEquals(msetnx(k1, m1, k2, m2, k3, m3, k4, m4, k5, m5, k6, m6, k7, m7, k8, m8, k9, m9, k10, m10, k11, m11, k12, m12, k13, m13, k14, m14, k15, m15, k16, m16, k17, m17, k18, m18, k19, m19, k20, m20, k21, m21).encode, frame("MSETNX", "k1", "m1", "k2", "m2", "k3", "m3", "k4", "m4", "k5", "m5", "k6", "m6", "k7", "m7", "k8", "m8", "k9", "m9", "k10", "m10", "k11", "m11", "k12", "m12", "k13", "m13", "k14", "m14", "k15", "m15", "k16", "m16", "k17", "m17", "k18", "m18", "k19", "m19", "k20", "m20", "k21", "m21"))
    assertEquals(msetnx(k1, m1, k2, m2, k3, m3, k4, m4, k5, m5, k6, m6, k7, m7, k8, m8, k9, m9, k10, m10, k11, m11, k12, m12, k13, m13, k14, m14, k15, m15, k16, m16, k17, m17, k18, m18, k19, m19, k20, m20, k21, m21, k22, m22).encode, frame("MSETNX", "k1", "m1", "k2", "m2", "k3", "m3", "k4", "m4", "k5", "m5", "k6", "m6", "k7", "m7", "k8", "m8", "k9", "m9", "k10", "m10", "k11", "m11", "k12", "m12", "k13", "m13", "k14", "m14", "k15", "m15", "k16", "m16", "k17", "m17", "k18", "m18", "k19", "m19", "k20", "m20", "k21", "m21", "k22", "m22"))
  }
}
