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

import redis.clients.jedis.{HostAndPort, RedisClient, RedisClusterClient, UnifiedJedis}

import scala.jdk.CollectionConverters.*

/** Where the benchmarks find Redis, and the data they write before they run */
object Server {

  final case class Node(host: String, port: Int)

  /** Redis at `bench.host` and `bench.port`, or 127.0.0.1 and 6400 */
  val single: Node = Node(sys.props.getOrElse("bench.host", "127.0.0.1"), sys.props.getOrElse("bench.port", "6400").toInt)

  /** A cluster node at `bench.cluster.host` and `bench.cluster.port`, or 127.0.0.1 and 7400 */
  val cluster: Node =
    Node(sys.props.getOrElse("bench.cluster.host", "127.0.0.1"), sys.props.getOrElse("bench.cluster.port", "7400").toInt)

  val Value: String = "v" * 10

  def value(size: Int): String = "v" * size

  /** One key for each caller */
  def callerKeys(count: Int): IndexedSeq[String] = (0 until count).map(i => s"bench:caller:$i")

  def mgetKeys(count: Int): IndexedSeq[String] = (0 until count).map(i => s"bench:mget:$i")

  val RoundTripKey = "bench:k"
  val ListKey      = "bench:list"
  val HashKey      = "bench:hash"
  val Channel      = "bench:channel"

  def valueKey(size: Int): String = s"bench:value:$size"

  /** Writes data on `node`, or on its cluster, with a client that isn't measured */
  def write(node: Node, cluster: Boolean)(writes: UnifiedJedis => Unit): Unit = {
    val address = new HostAndPort(node.host, node.port)
    val jedis   = if (cluster) RedisClusterClient.create(address) else RedisClient.create(address)
    try writes(jedis)
    finally jedis.close()
  }

  def list(jedis: UnifiedJedis, count: Int): Unit = {
    jedis.del(ListKey)
    jedis.rpush(ListKey, List.tabulate(count)(i => s"$Value$i")*)
    ()
  }

  def hash(jedis: UnifiedJedis, count: Int): Unit = {
    jedis.del(HashKey)
    jedis.hset(HashKey, List.tabulate(count)(i => s"field$i" -> Value).toMap.asJava)
    ()
  }
}
