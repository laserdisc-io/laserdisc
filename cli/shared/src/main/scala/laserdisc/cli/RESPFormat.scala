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
package cli

/** Renders a Redis reply the way redis-cli does */
private[cli] object RESPFormat {
  final def format(resp: RESP): String = lines(resp).mkString(LF)

  // the commands whose text redis-cli shows as it is, a line at a time, rather than quoted, as INFO's
  final def isRaw(command: String, args: List[String]): Boolean = {
    def is(name: String)    = command.equalsIgnoreCase(name)
    def sub(names: String*) = args.headOption.exists(a => names.exists(_.equalsIgnoreCase(a)))
    is("INFO") || is("LOLWUT") ||
    (is("DEBUG") && sub("HTSTATS", "HTSTATS-KEY", "CLIENT-EVICTION")) ||
    (is("MEMORY") && sub("MALLOC-STATS", "DOCTOR")) ||
    (is("CLUSTER") && args.size == 1 && sub("NODES", "INFO")) ||
    (is("CLIENT") && sub("LIST", "INFO")) ||
    (is("LATENCY") && ((args.size == 2 && sub("GRAPH")) || (args.size == 1 && sub("DOCTOR")))) ||
    (is("PROXY") && sub("INFO"))
  }

  // a string's text a line at a time, with its control characters as \xHH; any other reply as format shows it
  final def formatRaw(resp: RESP): String = resp match {
    case bulk: Bulk => bulk.value.split("\r?\n", -1).toList.reverse.dropWhile(_.isEmpty).reverse.map(printable).mkString(LF)
    case other      => format(other)
  }

  private final def lines(resp: RESP): List[String] = resp match {
    case Str(value)                    => printable(value) :: Nil
    case bulk: Bulk                    => quote(bulk.bytes) :: Nil
    case Num(value)                    => s"(integer) $value" :: Nil
    case Err(message)                  => s"(error) ${printable(message)}" :: Nil
    case NullBulk | NilArr | NullReply => "(nil)" :: Nil
    case Dbl(value)                    => s"(double) ${double(value)}" :: Nil
    case Bool(value)                   => s"($value)" :: Nil
    case BigNum(value)                 => s"(big number) $value" :: Nil
    case Verbatim(_, text)             => text.split("\r?\n").toList.map(printable)
    case Arr(Nil)                      => "(empty array)" :: Nil
    case Dict(Nil)                     => "(empty hash)" :: Nil
    case Uniq(Nil)                     => "(empty set)" :: Nil
    case Push(Nil)                     => "(empty push)" :: Nil
    case Arr(elements)                 => numbered(elements.map(lines), ')')
    case Uniq(elements)                => numbered(elements.map(lines), '~')
    case Push(elements)                => numbered(elements.map(lines), ')')
    case Dict(entries)                 => numbered(entries.map { case (key, value) => entry(key, value) }, '#')
  }

  // each element after its number, and its next lines lined up under its first
  private final def numbered(elements: List[List[String]], separator: Char): List[String] = {
    val width = elements.size.toString.length
    elements.zipWithIndex.flatMap { case (element, i) =>
      val prefix = s"${(i + 1).toString.reverse.padTo(width, ' ').reverse}$separator "
      element match {
        case first :: rest => (prefix + first) :: rest.map(" " * prefix.length + _)
        case Nil           => prefix :: Nil
      }
    }
  }

  // a map's key, then its value after =>, on the lines below when it takes more than one
  private final def entry(key: RESP, value: RESP): List[String] = {
    val keys   = lines(key)
    val values = lines(value)
    if (multiline(value)) keys.init ::: (keys.last + " => ") :: values
    else keys.init ::: (keys.last + " => " + values.head) :: values.tail
  }

  private final def multiline(resp: RESP): Boolean = resp match {
    case Arr(one :: Nil)         => multiline(one)
    case Uniq(one :: Nil)        => multiline(one)
    case Push(one :: Nil)        => multiline(one)
    case Arr(_ :: _ :: _)        => true
    case Uniq(_ :: _ :: _)       => true
    case Push(_ :: _ :: _)       => true
    case Dict((_, value) :: Nil) => multiline(value)
    case Dict(_ :: _ :: _)       => true
    case _                       => false
  }

  // text from the server with its control characters as \xHH, so that it can't move the cursor, clear the screen or change the terminal
  final def printable(text: String): String =
    text.flatMap {
      case c if c < ' ' || (c >= '\u007f' && c <= '\u009f') => f"\\x${c.toInt}%02x"
      case c                                                => c.toString
    }

  // as Redis writes a double: a whole number without a fraction
  private final def double(d: Double): String =
    if (d.isNaN) "nan"
    else if (d.isPosInfinity) "inf"
    else if (d.isNegInfinity) "-inf"
    else if (d == math.rint(d) && math.abs(d) < 1e17) BigDecimal(d).toBigInt.toString
    else d.toString

  // as redis-cli shows a value: byte by byte, with the bytes that aren't printable ASCII as \xHH
  private final def quote(bytes: scodec.bits.ByteVector): String =
    bytes.toArray.iterator
      .map(b => (b & 0xff).toChar)
      .map {
        case '"'                     => "\\\""
        case '\\'                    => "\\\\"
        case '\n'                    => "\\n"
        case '\r'                    => "\\r"
        case '\t'                    => "\\t"
        case '\u0007'                => "\\a"
        case '\b'                    => "\\b"
        case c if c < ' ' || c > '~' => f"\\x${c.toInt}%02x"
        case c                       => c.toString
      }
      .mkString("\"", "", "\"")
}
