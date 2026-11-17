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

import scala.annotation.unused
import scala.quoted.*

// found only when `H` is listed again, so that the error says so instead of the generic one about the reply's RESPRead, several implicits
// up: the search succeeds, and expanding what it found doesn't compile
private[protocol] trait NotInListedTwice {
  inline implicit final def listedTwice[H, T <: Tuple]: NotIn[H, H *: T] = ${ CompileErrors.listedTwice[H, NotIn[H, H *: T]] }
}

// found only when there's no Show for `A`, so that the error says so instead of a type mismatch with Value
private[protocol] trait ValueWithoutShow {
  inline implicit final def withoutShow[A](@unused a: A): Value = ${ CompileErrors.withoutShow[A] }
}

// found for every send: a macro, so that when a command needs RESP3 and the client doesn't speak it, the error names the command
private[laserdisc] trait SupportedInstances {
  inline implicit final def supported[S, In]: Supported[S, In] = ${ CompileErrors.supported[S, In] }
}

object CompileErrors {
  private def name[A: Type](using q: Quotes): String = {
    import q.reflect.*
    TypeRepr.of[A].show(using Printer.TypeReprShortCode)
  }

  // the shared proof, or, when a command needs RESP3 and the client doesn't speak it, an error naming the command: as the server knows it,
  // from its type, and as it's written, from the call's text when it has one argument for each command
  def supported[S: Type, In: Type](using q: Quotes): Expr[Supported[S, In]] = {
    import q.reflect.*
    val only3                                 = TypeRepr.of[Protocol[Any] { type Needs = RESPVersion.RESP3 }]
    val cons                                  = TypeRepr.of[Any *: EmptyTuple].typeSymbol
    def elements(t: TypeRepr): List[TypeRepr] = t.dealias match {
      case AppliedType(tc, List(h, rest)) if tc.typeSymbol == cons => h :: elements(rest)
      case _                                                       => Nil
    }
    def name(t: TypeRepr): Option[String] = t match {
      case Refinement(_, "Name", TypeBounds(ConstantType(StringConstant(n)), _)) => Some(n)
      case Refinement(parent, _, _)                                              => name(parent)
      case _                                                                     => None
    }
    // the arguments of the call the proof is put in, which ends where it is, split where they're separated
    def arguments: List[String] = {
      val pos = Position.ofMacroExpansion
      pos.sourceFile.content.toList.flatMap { text =>
        val end   = text.lastIndexOf(')', pos.end)
        var depth = 0
        var start = end
        while (start > 0 && !(depth == 1 && text(start) == '(')) {
          if (text(start) == ')') depth += 1 else if (text(start) == '(') depth -= 1
          start -= 1
        }
        val args = List.newBuilder[String]
        var d    = 0
        var from = start + 1
        for (j <- start + 1 until end.max(start + 1)) text(j) match {
          case '(' | '[' | '{' => d += 1
          case ')' | ']' | '}' => d -= 1
          case ',' if d == 0   => args += text.substring(from, j).trim; from = j + 1
          case _               => ()
        }
        if (end > start) args += text.substring(from, end).trim
        args.result()
      }
    }
    val all = elements(TypeRepr.of[In])
    if (TypeRepr.of[S].dealias =:= TypeRepr.of[RESPVersion.RESP3]) '{ Supported.proof.asInstanceOf[Supported[S, In]] }
    else
      all.zipWithIndex.find { case (h, _) => h.widen <:< only3 } match {
        case Some((h, i)) =>
          val args = arguments
          // one argument for each command, as with send's own overloads, rather than a tuple of them
          val written =
            if (args.size >= all.size && !args.take(all.size).exists(a => a.startsWith("(") || a.contains("*:"))) args.lift(i) else None
          report.errorAndAbort(NeedsRESP3.message(name(h.widen.dealias), written, i, all.size))
        case None => '{ Supported.proof.asInstanceOf[Supported[S, In]] }
      }
  }

  def listedTwice[H: Type, R: Type](using q: Quotes): Expr[R] =
    q.reflect.report.errorAndAbort(s"The alternatives of a OneOf must be distinct types: ${name[H]} is listed more than once")

  def withoutShow[A: Type](using q: Quotes): Expr[Value] =
    q.reflect.report.errorAndAbort(s"Implicit not found Show[${name[A]}], to send it as a value")
}
