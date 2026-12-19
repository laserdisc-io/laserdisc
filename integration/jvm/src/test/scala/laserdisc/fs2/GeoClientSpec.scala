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

final class RedisGeoClientSpec extends GeoClientSpec(LiveServers.port(6379), "redis")
final class KeyDbGeoClientSpec extends GeoClientSpec(LiveServers.port(6380), "keyDb")

final class ValkeyGeoClientSpec extends GeoClientSpec(LiveServers.port(6381), "valkey") {
  since[Valkey9_0]("a valkey client searches inside a polygon") { v =>
    import v.*
    import geotypes.*

    send(del("g:p", "g:q"))
    send(
      geoadd("g:p", OneOrMore.unsafeFrom(List(GeoPosition("Palermo", 38.115556, 13.361389), GeoPosition("Catania", 37.502669, 15.087269))))
    )

    val westOfCatania =
      GeoPolygon(GeoCoordinates(37.0, 12.0), GeoCoordinates(37.0, 14.0), GeoCoordinates(39.0, 14.0), GeoCoordinates(39.0, 12.0))
    assertEquals(send(geosearch("g:p", westOfCatania)), Seq(Key("Palermo")))
    assertEquals(send(geosearchstore("g:p", "g:q", westOfCatania, Direction.asc)).value, 1)
  }
}

final class DragonflyGeoClientSpec extends GeoClientSpec(LiveServers.port(6382), "dragonfly", laserdisc.dragonfly_2_0) {
  test("a dragonfly client searches with a radius above 0, and Dragonfly refuses 0, which its import doesn't take") {
    import laserdisc.dragonfly_2_0.geotypes.*
    val dragonfly = laserdisc.dragonfly_2_0
    val at        = GeoCoordinates(Latitude(38.115556), Longitude(13.361389))
    val one       = PosDouble(1.0)

    send(dragonfly.del(OneOrMoreKeys.unsafeFrom(List(Key("g:z")))))
    send(dragonfly.geoadd(Key("g:z"), OneOrMore.unsafeFrom(List(GeoPosition(Key("Palermo"), Latitude(38.115556), Longitude(13.361389))))))
    assertEquals(send(dragonfly.georadius(Key("g:z"), at, one, GeoUnit.kilometers)), Seq(Key("Palermo")))
    assertEquals(
      send(dragonfly.geosearch(Key("g:z"), GeoArea.box(GeoCenter.coordinates(at), one, one, GeoUnit.kilometers))),
      Seq(Key("Palermo"))
    )
    // sent with another server's import, which takes 0
    val zero = commandsOf.redis_6_2.georadius(Key("g:z"), at, NonNegDouble(0.0), GeoUnit.kilometers)
    assert(client.send(zero).unsafeRunSync()(using runtime).isLeft)
    send(dragonfly.del(OneOrMoreKeys.unsafeFrom(List(Key("g:z")))))
  }
}

// geoOf: the import of the server's geo commands, as Dragonfly replies differently to some
abstract class GeoClientSpec(p: Port, dest: String, geoOf: laserdisc.protocol.GeoBaseP = laserdisc.redis_6_2) extends LaserdiscFs2Suite(p) {
  protected final def send[A](protocol: Protocol[A]): A =
    client.send(protocol).unsafeRunSync()(using runtime).fold(e => fail(s"$dest replied with an error: ${e.getMessage}", e), identity)

  test(s"a $dest client stops GEORADIUS at the first matches with ANY") {
    import commandsOf.redis_6_2.*
    import geotypes.*

    send(del("g:a", "g:b"))
    send(
      geoadd("g:a", OneOrMore.unsafeFrom(List(GeoPosition("Palermo", 38.115556, 13.361389), GeoPosition("Catania", 37.502669, 15.087269))))
    )

    val at  = GeoCoordinates(37.5, 15.0)
    val any = GeoCount.any(1)
    assertEquals(send(georadius("g:a", at, 300.0, GeoUnit.kilometers, any)).size, 1)
    assertEquals(send(georadius("g:a", at, 300.0, GeoUnit.kilometers, any, Direction.asc)).size, 1)
    assertEquals(send(georadius("g:a", "Palermo", 300.0, GeoUnit.kilometers, any)).size, 1)
    assertEquals(send(georadius("g:a", at, 300.0, GeoUnit.kilometers, GeoCount.closest(1), Direction.asc)), Seq(Key("Catania")))
    assertEquals(send(ro.georadius("g:a", at, 300.0, GeoUnit.kilometers, any)).size, 1)
    assertEquals(send(ro.georadius("g:a", "Palermo", 300.0, GeoUnit.kilometers, any)).size, 1)
    send(del("g:a", "g:b"))
  }

  test(s"a $dest client adds with NX, XX and CH, and searches by radius and by box") {
    import commandsOf.redis_6_2.*
    import geotypes.*

    send(del("g:s", "g:t"))
    val sicily = OneOrMore.unsafeFrom(List(GeoPosition("Palermo", 38.115556, 13.361389), GeoPosition("Catania", 37.502669, 15.087269)))
    assertEquals(send(geoadd("g:s", sicily)).value, 2)
    assertEquals(send(geoadd("g:s", GeoFlag.nx, OneOrMore.unsafeFrom(List(GeoPosition("Palermo", 38.0, 13.0))))).value, 0)
    assertEquals(send(geoaddch("g:s", GeoFlag.xx, OneOrMore.unsafeFrom(List(GeoPosition("Palermo", 38.1, 13.4))))).value, 1)

    val nearCatania = GeoArea.radius(GeoCenter.coordinates(GeoCoordinates(37.5, 15.0)), 200.0, GeoUnit.kilometers)
    assertEquals(send(geosearch("g:s", nearCatania, Direction.asc)), Seq(Key("Catania"), Key("Palermo")))
    assertEquals(send(geosearch("g:s", nearCatania, Direction.asc, GeoCount.closest(1))), Seq(Key("Catania")))
    assertEquals(send(geosearch("g:s", nearCatania, GeoCount.any(1))).size, 1)
    assertEquals(
      send(geoOf.geosearch("g:s", nearCatania, Direction.asc, GeoCount.closest(1), GeoRadiusMode.distance)).map(_.key),
      Seq(Key("Catania"))
    )

    val aroundPalermo = GeoArea.box(GeoCenter.member("Palermo"), 400.0, 400.0, GeoUnit.kilometers)
    assertEquals(send(geosearchstore("g:s", "g:t", aroundPalermo, GeoStoreDistances)).value, 2)
    assertEquals(send(geosearchstore("g:s", "g:t", aroundPalermo, Direction.desc, GeoCount.closest(1))).value, 1)
  }

  test(s"a $dest client reads the geohash of each member found") {
    import commandsOf.redis_6_2.*
    import geotypes.*

    send(del("g:h"))
    send(geoadd("g:h", OneOrMore.unsafeFrom(List(GeoPosition("Palermo", 38.115556, 13.361389)))))
    val nearPalermo = GeoArea.radius(GeoCenter.coordinates(GeoCoordinates(38.0, 13.0)), 200.0, GeoUnit.kilometers)
    val hash        = NonNegLong(3479099956230698L)
    assertEquals(send(geoOf.geosearch("g:h", nearPalermo, GeoRadiusMode.hash)), Seq(GeoKeyAndHash("Palermo", hash)))
    assertEquals(send(geoOf.geosearch("g:h", nearPalermo, GeoRadiusMode.coordinatesAndHash)).map(_.hash), Seq(hash))
    assertEquals(send(geoOf.geosearch("g:h", nearPalermo, GeoRadiusMode.distanceAndHash)).map(_.hash), Seq(hash))
    assertEquals(send(geoOf.geosearch("g:h", nearPalermo, GeoRadiusMode.all)).map(_.hash), Seq(hash))
  }
}
