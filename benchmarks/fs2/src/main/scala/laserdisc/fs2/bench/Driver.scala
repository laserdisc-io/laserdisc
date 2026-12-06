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

package laserdisc.fs2.bench

/** What the benchmarks need from a client. Each method returns once the server has replied */
abstract class Driver {

  /** A key in the form the client takes, made before the benchmark runs */
  type K

  def key(name: String): K

  def get(key: K): Any

  def set(key: K, value: String): Any

  /** Runs one caller for each key, all at the same time. Each sends `each` GETs of its key, one after the other */
  def callers(keys: IndexedSeq[K], each: Int): Unit

  /** Sends a SET for each key, all at once */
  def batch(keys: IndexedSeq[K], value: String): Unit

  def mget(keys: IndexedSeq[K]): Any

  def lrange(key: K, count: Int): Any

  def hgetall(key: K): Any

  /** Subscribes to `channel`, calling `received` for each message */
  def subscribe(channel: String, received: () => Unit): Unit

  /** Sends `times` PUBLISHes, all at once */
  def publish(channel: K, message: String, times: Int): Unit

  def close(): Unit
}

object Driver {

  val Clients: List[String] = List("laserdisc", "lettuce", "jedis", "glide", "redis4cats", "rediculous")

  /** Opens a client of the server at `node`, or of its cluster, using RESP `protocol` */
  def open(client: String, protocol: String, node: Server.Node, cluster: Boolean): Driver = {
    val resp3 = protocol match {
      case "2"   => false
      case "3"   => true
      case other => sys.error(s"protocol is $other, which isn't 2 or 3")
    }
    client match {
      case "laserdisc"  => LaserdiscDriver(resp3, node)
      case "lettuce"    => LettuceDriver(resp3, node, cluster)
      case "jedis"      => JedisDriver(resp3, node, cluster)
      case "glide"      => GlideDriver(resp3, node, cluster)
      case "redis4cats" => RedisForCatsDriver(resp3, node, cluster)
      case "rediculous" => RediculousDriver(resp3, node, cluster)
      case other        => sys.error(s"client is $other, which isn't one of ${Clients.mkString(", ")}")
    }
  }
}
