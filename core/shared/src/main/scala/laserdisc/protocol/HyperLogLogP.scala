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

import Protocol.{Single, SingleRO}

trait HyperLogLogBaseP extends Features {
  override private[laserdisc] def supported: List[String] =
    super.supported ++ List(
      "PFADD",
      "PFCOUNT",
      "PFMERGE"
    )

  /** Adds the elements, any values, as text or bytes, and replies whether the estimate changed */
  final def pfadd[A: Show](key: Key, elements: OneOrMore[A]): Single[Boolean] =
    Protocol("PFADD", key *: elements.value *: EmptyTuple).as[Num, Boolean]

  final def pfcount(keys: OneOrMoreKeys): SingleRO[NonNegLong] = Protocol("PFCOUNT", keys.value).asReadOnly[Num, NonNegLong]

  /** Merges the sources into the destination, which is one of them if it exists */
  final def pfmerge(sourceKeys: OneOrMoreKeys, destinationKey: Key): Single[OK] =
    Protocol("PFMERGE", destinationKey :: sourceKeys.value).as[Str, OK]

  /** Merges no source, which creates the destination, empty, if it doesn't exist */
  final def pfmerge(destinationKey: Key): Single[OK] = Protocol("PFMERGE", destinationKey).as[Str, OK]
}

/** PFADD with no elements, which creates the key, empty, if it doesn't exist: Dragonfly refuses it */
trait HyperLogLogCreateP extends Features { this: HyperLogLogBaseP =>

  /** Creates the key, empty, if it doesn't exist, and replies whether it did */
  final def pfadd(key: Key): Single[Boolean] = Protocol("PFADD", key).as[Num, Boolean]
}

trait HyperLogLogSelfTestP extends Features {
  override private[laserdisc] def supported: List[String] = super.supported ++ List("PFSELFTEST")

  /** Checks the server's own HyperLogLog code, and replies OK or with what's wrong */
  final val pfselftest: Single[OK] = Protocol("PFSELFTEST", EmptyTuple).as[Str, OK]
}

trait HyperLogLogP extends HyperLogLogBaseP with HyperLogLogCreateP with HyperLogLogExtP with HyperLogLogSelfTestP
