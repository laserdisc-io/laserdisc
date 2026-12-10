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

import io.github.iltotore.iron.Constraint

import scala.language.implicitConversions
import scala.quoted.{Expr, Quotes, Type}

/** Literals given where checked values are expected, as in `get("a")` for a `Key`, checked when your code compiles. A version's import,
  * like `import laserdisc.redis_8_10.*`, gives them
  */
trait Literals {
  inline implicit final def autoRefine[A, C, T](inline a: A)(
      using m: RefinedTypeOps.Mirror[T] { type BaseType = A; type ConstraintType = C },
      inline c: Constraint[A, C]
  ): T = io.github.iltotore.iron.autoRefine[A, C](a).asInstanceOf[T]

  inline implicit final def autoRefineFirst[A, C, T, B](inline t: (A, B))(
      using m: RefinedTypeOps.Mirror[T] { type BaseType = A; type ConstraintType = C },
      inline c: Constraint[A, C]
  ): (T, B) = ${ LiteralPairs.first[A, C, T, B]('t, 'c) }

  inline implicit final def autoRefineBoth[A1, C1, T1, A2, C2, T2](inline t: (A1, A2))(
      using m1: RefinedTypeOps.Mirror[T1] { type BaseType = A1; type ConstraintType = C1 },
      m2: RefinedTypeOps.Mirror[T2] { type BaseType = A2; type ConstraintType = C2 },
      inline c1: Constraint[A1, C1],
      inline c2: Constraint[A2, C2]
  ): (T1, T2) = ${ LiteralPairs.both[A1, C1, T1, A2, C2, T2]('t, 'c1, 'c2) }
}

// takes apart a pair written as `a -> b` or `(a, b)`, and checks its literal elements as autoRefine does
private[laserdisc] object LiteralPairs {
  def first[A: Type, C: Type, T: Type, B: Type](t: Expr[(A, B)], c: Expr[Constraint[A, C]])(using Quotes): Expr[(T, B)] = {
    val (a, b) = elements(t)
    '{ (${ refined[A, C, T](a, c) }, $b) }
  }

  def both[A1: Type, C1: Type, T1: Type, A2: Type, C2: Type, T2: Type](
      t: Expr[(A1, A2)],
      c1: Expr[Constraint[A1, C1]],
      c2: Expr[Constraint[A2, C2]]
  )(using Quotes): Expr[(T1, T2)] = {
    val (a, b) = elements(t)
    '{ (${ refined[A1, C1, T1](a, c1) }, ${ refined[A2, C2, T2](b, c2) }) }
  }

  private def refined[A: Type, C: Type, T: Type](a: Expr[A], c: Expr[Constraint[A, C]])(using Quotes): Expr[T] =
    '{ io.github.iltotore.iron.autoRefine[A, C]($a)(using $c).asInstanceOf[T] }

  private def elements[A: Type, B: Type](t: Expr[(A, B)])(using q: Quotes): (Expr[A], Expr[B]) = {
    import q.reflect.*
    t.asTerm.underlyingArgument.asExprOf[(A, B)] match {
      case '{ scala.Predef.ArrowAssoc[A]($a: A).->[B]($b: B) } => (a, b)
      case '{ ($a: A, $b: B) }                                 => (a, b)
      case _ => report.errorAndAbort("compile-time refinement only works with a pair written as a -> b or (a, b)")
    }
  }
}
