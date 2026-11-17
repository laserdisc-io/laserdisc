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

import scala.reflect.macros.{blackbox, whitebox}

// found only when `H` is listed again, so that the error says so instead of the generic one about the reply's RESPRead, several implicits
// up: the search succeeds, and using what it found doesn't compile (shapeless's @implicitAmbiguous is lost that deep)
private[protocol] trait NotInListedTwice {
  implicit final def listedTwice[H, T <: Tuple]: NotIn[H, H *: T] = macro CompileErrors.listedTwice[H]
}

// found only when there's no Show for `A`, so that the error says so instead of a type mismatch with Value
private[protocol] trait ValueWithoutShow {
  implicit final def withoutShow[A](a: A): Value = macro CompileErrors.withoutShow[A]
}

// found for every send: a macro, so that when a command needs RESP3 and the client doesn't speak it, the error names the command
private[laserdisc] trait SupportedInstances {
  implicit final def supported[S, In]: Supported[S, In] = macro CompileErrors.supported[S, In]
}

// what these expand to doesn't compile. An error raised here would be lost in the implicit search, one found on what's left isn't
object CompileErrors {
  private def failing(c: blackbox.Context)(message: String): c.Tree = {
    import c.universe.*
    q"""{
      @_root_.scala.annotation.compileTimeOnly($message)
      def compileError: _root_.scala.Nothing = throw new _root_.java.lang.IllegalStateException("never called: it doesn't compile")
      compileError
    }"""
  }

  // the shared proof, or, when a command needs RESP3 and the client doesn't speak it, what doesn't compile, naming the command: as the
  // server knows it, from its type, and as it's written, when it's one of send's own arguments
  def supported[S: c.WeakTypeTag, In: c.WeakTypeTag](c: whitebox.Context): c.Tree = {
    import c.universe.*
    // the type searched for, as the type parameters can be left undetermined, In being covariant
    val (s, in) = c.openImplicits.headOption
      .map(_.pt.dealias.typeArgs)
      .collect { case List(speaks, commands) => (speaks, commands) }
      .getOrElse((c.weakTypeOf[S], c.weakTypeOf[In]))
    val proof                         = q"_root_.laserdisc.Supported.proof.asInstanceOf[_root_.laserdisc.Supported[$s, $in]]"
    val only3                         = typeOf[Protocol[Any] { type Needs = RESPVersion.RESP3 }]
    val cons                          = typeOf[shapeless.::[Any, shapeless.HNil]].typeConstructor.typeSymbol
    def elements(t: Type): List[Type] = t.dealias match {
      case TypeRef(_, sym, List(h, rest)) if sym == cons => h :: elements(rest)
      case _                                             => Nil
    }
    val all = elements(in)
    if (s.dealias =:= typeOf[RESPVersion.RESP3]) proof
    else
      all.zipWithIndex.find { case (h, _) => h.widen <:< only3 }.fold(proof) { case (h, i) =>
        val name = h.widen.member(TypeName("Name")) match {
          case NoSymbol => None
          case sym      => Some(sym.typeSignatureIn(h.widen).dealias).collect { case ConstantType(Constant(n: String)) => n }
        }
        // the commands passed one by one to send, one for each in the tuple, rather than a tuple of them
        val written = c.openImplicits.headOption
          .map(_.tree)
          .collect { case Apply(_, args) =>
            args.filter(arg => arg.tpe != null && arg.tpe <:< typeOf[Protocol[Any]])
          }
          .filter(_.size == all.size)
          .flatMap(_.lift(i))
          .flatMap { arg =>
            // its own text, where the compiler kept the extent of each piece of code (always from Scala 2.13), and otherwise only a plain
            // value's name, as anything else would be printed back with everything the compiler filled in
            def path(tree: Tree): Option[List[String]] = tree match {
              case Ident(n)     => Some(List(n.decodedName.toString))
              case Select(q, n) => path(q).map(_ :+ n.decodedName.toString)
              case _            => None
            }
            if (arg.pos.isRange) Some(new String(arg.pos.source.content.slice(arg.pos.start, arg.pos.end)))
            else path(arg).map(_.filterNot(_ == "this").takeRight(2).mkString("."))
          }
        // typed as the proof rather than Nothing, which would make what follows it in the send dead code
        q"""{
          @_root_.scala.annotation.compileTimeOnly(${NeedsRESP3.message(name, written, i, all.size)})
          def needsRESP3: _root_.laserdisc.Supported[$s, $in] = _root_.laserdisc.Supported.proof.asInstanceOf[_root_.laserdisc.Supported[$s, $in]]
          needsRESP3
        }"""
      }
  }

  def listedTwice[H: c.WeakTypeTag](c: blackbox.Context): c.Tree =
    failing(c)(s"The alternatives of a OneOf must be distinct types: ${c.weakTypeOf[H]} is listed more than once")

  def withoutShow[A: c.WeakTypeTag](c: blackbox.Context)(a: c.Tree): c.Tree = {
    val _ = a
    failing(c)(s"Implicit not found Show[${c.weakTypeOf[A]}], to send it as a value")
  }
}
