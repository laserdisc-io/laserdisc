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

// what the error says when a command needs RESP3 and the client doesn't speak it, the same on Scala 2 and Scala 3
private[laserdisc] object NeedsRESP3 {
  def message(name: Option[String], written: Option[String], index: Int, count: Int): String = {
    val what = (name, written) match {
      case (Some(n), Some(w)) => s"$n ($w)"
      case (Some(n), None)    => n
      case (None, Some(w))    => w
      case (None, None)       => "A command"
    }
    val where = if (count > 1) s", the ${ordinal(index + 1)} command of this send," else ""
    s"$what$where needs RESP3: open the client with RedisClient.resp3, and take a RedisClient3 where you send it"
  }

  private def ordinal(n: Int): String = {
    val suffix = if (n % 100 >= 11 && n % 100 <= 13) "th" else List("th", "st", "nd", "rd").lift(n % 10).getOrElse("th")
    s"$n$suffix"
  }
}
