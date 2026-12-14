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

import eu.timepit.refined.api.{RefType, Refined, Validate}
import eu.timepit.refined.macros.RefineMacro

import scala.reflect.macros.blackbox

/** Literals given where checked values are expected, as in `get("a")` for a `Key`, checked when your code compiles, and checked values
  * given where their plain value is expected. A version's import, like `import laserdisc.redis_8_10.*`, gives them
  */
trait Literals {
  implicit final def autoUnwrap[F[_, _], T](tp: F[T, ?])(implicit rt: RefType[F]): T = rt.unwrap(tp)

  implicit final def autoRefine[T, P](t: T)(
      implicit rt: RefType[Refined],
      v: Validate[T, P]
  ): Refined[T, P] = macro RefineMacro.impl[Refined, T, P]

  implicit final def autoRefineFirst[T, P, B](t: (T, B))(
      implicit rt: RefType[Refined],
      v: Validate[T, P]
  ): (Refined[T, P], B) = macro LiteralPairs.first[T, P, B]

  implicit final def autoRefineBoth[T1, P1, T2, P2](t: (T1, T2))(
      implicit rt: RefType[Refined],
      v1: Validate[T1, P1],
      v2: Validate[T2, P2]
  ): (Refined[T1, P1], Refined[T2, P2]) = macro LiteralPairs.both[T1, P1, T2, P2]
}

// takes apart a pair written as `a -> b` or `(a, b)`, and checks its literal elements as autoRefine does
private[laserdisc] object LiteralPairs {
  def first[T: c.WeakTypeTag, P: c.WeakTypeTag, B](c: blackbox.Context)(t: c.Tree)(rt: c.Tree, v: c.Tree): c.Tree = {
    import c.universe._
    val (a, b) = elements(c)(t)
    q"(${refined[T, P](c)(a, rt, v)}, $b)"
  }

  def both[T1: c.WeakTypeTag, P1: c.WeakTypeTag, T2: c.WeakTypeTag, P2: c.WeakTypeTag](
      c: blackbox.Context
  )(t: c.Tree)(rt: c.Tree, v1: c.Tree, v2: c.Tree): c.Tree = {
    import c.universe._
    val (a, b) = elements(c)(t)
    q"(${refined[T1, P1](c)(a, rt, v1)}, ${refined[T2, P2](c)(b, rt, v2)})"
  }

  private def refined[T: c.WeakTypeTag, P: c.WeakTypeTag](c: blackbox.Context)(a: c.Tree, rt: c.Tree, v: c.Tree): c.Tree = {
    import c.universe._
    q"_root_.eu.timepit.refined.auto.autoRefineV[${weakTypeOf[T]}, ${weakTypeOf[P]}]($a)($rt, $v)"
  }

  private def elements(c: blackbox.Context)(t: c.Tree): (c.Tree, c.Tree) = {
    import c.universe._
    t match {
      case Apply(TypeApply(Select(Apply(_, List(a)), arrow), _), List(b)) if arrow.decodedName.toString == "->" => (a, b)
      case Apply(TypeApply(Select(tuple2, apply), _), List(a, b))
          if tuple2.symbol.fullName == "scala.Tuple2" && apply.toString == "apply" =>
        (a, b)
      case _ => c.abort(c.enclosingPosition, "compile-time refinement only works with a pair written as a -> b or (a, b)")
    }
  }
}
