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

import glide.api.models.configuration.*
import glide.api.models.{Batch, GlideString, PubSubMessage}
import glide.api.{BaseClient, GlideClient, GlideClusterClient}

import java.util.concurrent.{CompletableFuture, CompletionStage}

/** One client shared by every caller */
final class GlideDriver private (client: BaseClient, node: Server.Node, protocol: ProtocolVersion) extends Driver {

  override type K = String

  private var subscriber: Option[GlideClient] = None

  override def key(name: String): String = name

  override def get(key: String): Any = client.get(key).get()

  override def set(key: String, value: String): Any = client.set(key, value).get()

  override def callers(keys: IndexedSeq[String], each: Int): Unit = {
    def caller(key: String, left: Int): CompletionStage[Unit] =
      if (left == 0) CompletableFuture.completedFuture(())
      else client.get(key).thenCompose(_ => caller(key, left - 1))
    CompletableFuture.allOf(keys.map(caller(_, each).toCompletableFuture)*).join()
    ()
  }

  override def batch(keys: IndexedSeq[String], value: String): Unit = {
    val batch = new Batch(false)
    keys.foreach(batch.set(_, value))
    standalone.exec(batch, true).get()
    ()
  }

  override def mget(keys: IndexedSeq[String]): Any = client.mget(keys.toArray).get()

  override def lrange(key: String, count: Int): Any = client.lrange(key, 0L, count - 1L).get()

  override def hgetall(key: String): Any = client.hgetall(key).get()

  override def subscribe(channel: String, received: () => Unit): Unit = {
    val subscription = StandaloneSubscriptionConfiguration
      .builder()
      .subscription(StandaloneSubscriptionConfiguration.PubSubChannelMode.EXACT, GlideString.gs(channel))
      .callback((_: PubSubMessage, _: AnyRef) => received())
      .build()
    subscriber = Some(GlideDriver.standalone(node, protocol, Some(subscription)))
  }

  override def publish(channel: String, message: String, times: Int): Unit =
    Vector.fill(times)(client.publish(message, channel)).foreach(_.get())

  override def close(): Unit = {
    subscriber.foreach(_.close())
    client.close()
  }

  private def standalone: GlideClient = client match {
    case client: GlideClient => client
    case _                   => sys.error("the benchmarks batch on a server of its own only")
  }
}

object GlideDriver {

  def apply(resp3: Boolean, node: Server.Node, cluster: Boolean): Driver = {
    val protocol = if (resp3) ProtocolVersion.RESP3 else ProtocolVersion.RESP2
    val client   =
      if (cluster)
        GlideClusterClient
          .createClient(
            GlideClusterClientConfiguration
              .builder()
              .address(address(node))
              .protocol(protocol)
              .build()
              .asInstanceOf[GlideClusterClientConfiguration]
          )
          .get()
      else standalone(node, protocol, None)
    new GlideDriver(client, node, protocol)
  }

  private def address(node: Server.Node): NodeAddress = NodeAddress.builder().host(node.host).port(node.port).build()

  private def standalone(node: Server.Node, protocol: ProtocolVersion, subscription: Option[StandaloneSubscriptionConfiguration]) = {
    // subscriptionConfiguration must come first: the other methods return a type that doesn't have it
    val configuration = subscription match {
      case Some(subscription) =>
        GlideClientConfiguration.builder().subscriptionConfiguration(subscription).address(address(node)).protocol(protocol).build()
      case None =>
        GlideClientConfiguration.builder().address(address(node)).protocol(protocol).build()
    }
    GlideClient.createClient(configuration.asInstanceOf[GlideClientConfiguration]).get()
  }
}
