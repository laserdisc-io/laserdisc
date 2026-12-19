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
package fs2

import laserdisc.fs2.literals.*

final class RedisHyperLogLogClientSpec extends HyperLogLogClientSpec(LiveServers.port(6379), "redis") {
  test("a redis client creates an empty HyperLogLog with PFADD and no elements")(createsEmpty())
}

final class KeyDbHyperLogLogClientSpec extends HyperLogLogClientSpec(LiveServers.port(6380), "keyDb") {
  test("a keyDb client creates an empty HyperLogLog with PFADD and no elements")(createsEmpty())
}

final class ValkeyHyperLogLogClientSpec extends HyperLogLogClientSpec(LiveServers.port(6381), "valkey") {
  test("a valkey client creates an empty HyperLogLog with PFADD and no elements")(createsEmpty())
}

// Dragonfly refuses PFADD with no elements, so its import doesn't have it
final class DragonflyHyperLogLogClientSpec extends HyperLogLogClientSpec(LiveServers.port(6382), "dragonfly")

abstract class HyperLogLogClientSpec(p: Port, dest: String) extends LaserdiscFs2Suite(p) {
  protected final def send[A](protocol: Protocol[A]): A =
    client.send(protocol).unsafeRunSync()(using runtime).fold(e => fail(s"$dest replied with an error: ${e.getMessage}", e), identity)

  protected final def createsEmpty(): Unit = {
    import commandsOf.redis_6_2.*

    send(del("hll:e"))
    assert(send(pfadd("hll:e")))
    assert(!send(pfadd("hll:e")))
    assertEquals(send(pfcount("hll:e")).value, 0L)
    val _ = send(del("hll:e"))
  }

  test(s"a $dest client adds any values, an empty one and bytes that aren't UTF-8 included, and merges one source or none") {
    import commandsOf.redis_6_2.*

    send(del("hll:a", "hll:b", "hll:d", "hll:n"))
    assert(send(pfadd("hll:a", "", "e")))
    val bytes = List(Bulk(scodec.bits.ByteVector(0xff, 0x00)), Bulk(scodec.bits.ByteVector(0xff, 0x80)))
    assert(send(pfadd("hll:a", OneOrMore.unsafeFrom(bytes))))
    assertEquals(send(pfcount("hll:a")).value, 4L)
    assert(send(pfadd("hll:b", "x")))

    assertEquals(send(pfmerge(OneOrMoreKeys.unsafeFrom(List(Key("hll:a"))), "hll:d")), OK)
    assertEquals(send(pfcount("hll:d")).value, 4L)
    assertEquals(send(pfmerge("hll:b", "hll:d")), OK)
    assertEquals(send(pfcount("hll:d")).value, 5L)
    assertEquals(send(pfmerge("hll:n")), OK)
    assertEquals(send(pfcount("hll:n")).value, 0L)
    send(del("hll:a", "hll:b", "hll:d", "hll:n"))
  }
}
