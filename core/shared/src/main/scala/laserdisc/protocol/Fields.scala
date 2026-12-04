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

/** The fields of a reply made of names and values (a [[Record]]), read one at a time by name, each saying which RESP type it is: `isRESP3`
  * when it came as RESP3 sends it, as a map, where a field may be of another kind
  */
private[protocol] final class Fields(values: Map[String, RESP], val isRESP3: Boolean = false) {

  /** A field that's always there, of the kind `A` under either protocol. One that may be nil says so with a [[OneOf]], like
    * `f[OrNullBulk[Bulk], Option[String]]("description")`
    */
  def apply[A, B](name: String)(implicit S: RESPSub[A], R: Read[A, B]): Either[RESPDecErr, B] = values.get(name) match {
    case Some(resp) => value[A, B](name, resp)
    case None       => Left(RESPDecErr(s"missing field $name"))
  }

  /** A field that's always there, of the kind `A2` under RESP2 and `A3` under RESP3, like `f[Records, Records3, Seq[Group]]("groups")` */
  def apply[A2, A3, B](name: String)(implicit S2: RESPSub[A2], R2: Read[A2, B], S3: RESPSub[A3], R3: Read[A3, B]): Either[RESPDecErr, B] =
    if (isRESP3) apply[A3, B](name) else apply[A2, B](name)

  /** A field that may not be there at all, like one that only newer versions send */
  def optional[A, B](name: String)(implicit S: RESPSub[A], R: Read[A, B]): Either[RESPDecErr, Option[B]] = values.get(name) match {
    case Some(resp) => value[A, B](name, resp).map(Some(_))
    case None       => Right(None)
  }

  /** A field that may not be there at all, of the kind `A2` under RESP2 and `A3` under RESP3 */
  def optional[A2, A3, B](
      name: String
  )(implicit S2: RESPSub[A2], R2: Read[A2, B], S3: RESPSub[A3], R3: Read[A3, B]): Either[RESPDecErr, Option[B]] =
    if (isRESP3) optional[A3, B](name) else optional[A2, B](name)

  // a field that's text, or an integer, under either protocol: one that RESP3 sends as another kind, like a double, names both kinds
  def bulk[B](name: String)(implicit R: Read[Bulk, B]): Either[RESPDecErr, B]                 = apply[Bulk, B](name)
  def num[B](name: String)(implicit R: Read[Num, B]): Either[RESPDecErr, B]                   = apply[Num, B](name)
  def optionalBulk[B](name: String)(implicit R: Read[Bulk, B]): Either[RESPDecErr, Option[B]] = optional[Bulk, B](name)
  def optionalNum[B](name: String)(implicit R: Read[Num, B]): Either[RESPDecErr, Option[B]]   = optional[Num, B](name)

  /** The fields other than these, for records that keep what they don't name */
  def others(known: Set[String]): Map[String, RESP] = values -- known

  private def value[A, B](name: String, resp: RESP)(implicit S: RESPSub[A], R: Read[A, B]): Either[RESPDecErr, B] = S.unapply(resp) match {
    case Some(a) => R.read(a).leftMap(e => RESPDecErr(s"field $name: ${e.message}"))
    case None    => Left(RESPDecErr(s"field $name: Unexpected value. Was ${RESPDecErr.shown(resp)}"))
  }
}
