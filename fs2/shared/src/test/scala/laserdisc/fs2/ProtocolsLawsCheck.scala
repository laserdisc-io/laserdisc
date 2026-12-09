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

import cats.Eq
import cats.laws.discipline.ApplicativeTests
import munit.DisciplineSuite
import org.scalacheck.{Arbitrary, Gen}

final class ProtocolsLawsCheck extends DisciplineSuite {
  private type P[A] = Protocols[RESPVersion, A]

  // commands named by their parameters, whose results are made into an A
  implicit def arbitraryProtocols[A](implicit A: Arbitrary[List[Long] => A]): Arbitrary[P[A]] =
    Arbitrary(
      for {
        names <- Gen.listOfN(3, Gen.alphaNumStr)
        f     <- A.arbitrary
      } yield Protocols
        .traverse(names)(name => Protocols(Protocol("ECHO", name).as[Num, Long]))
        .map(results => f(results.map(_.getOrElse(-1L))))
    )

  // the same commands, which make the same of the same replies, for a few sets of them
  implicit def eqProtocols[A](implicit A: Eq[A]): Eq[P[A]] =
    (x: P[A], y: P[A]) =>
      x.protocols.map(_.frames) == y.protocols.map(_.frames) &&
        List[Int => Maybe[Any]](n => Right(n.toLong), n => Right(n * 31L + 7L), _ => Left(new Exception("no")))
          .forall(replies => A.eqv(x.results(replies), y.results(replies)))

  checkAll("Protocols[RESPVersion, _]", ApplicativeTests[P].applicative[Int, Long, String])
}
