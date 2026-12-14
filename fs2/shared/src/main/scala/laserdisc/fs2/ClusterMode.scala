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

import scala.concurrent.duration.*

/** Whether a client sends each command to the cluster node that serves its keys, as `to` and `toNodes` take it */
sealed trait ClusterMode

object ClusterMode {

  /** The first command finds out whether the server runs as a cluster: if it does, the client routes the commands to the cluster's nodes.
    * It reads which primary serves which slots again every `refreshSlotsEvery`, at most once a second, as well as when a node redirects a
    * command or can't be reached, and only then with `None`. The commands that only read go where `readFrom` says
    */
  final case class Detect(refreshSlotsEvery: Option[FiniteDuration] = Some(60.seconds), readFrom: ReadFrom = ReadFrom.Primary)
      extends ClusterMode

  /** Every command goes to the server connected to, as to a server on its own, even when it runs as a cluster */
  case object Standalone extends ClusterMode

  /** The client routes the commands to the cluster's nodes, and fails them with [[NotACluster]] when the server doesn't run as one. It
    * reads the slots again, and sends the commands that only read, as with [[Detect]]
    */
  final case class Cluster(refreshSlotsEvery: Option[FiniteDuration] = Some(60.seconds), readFrom: ReadFrom = ReadFrom.Primary)
      extends ClusterMode
}
