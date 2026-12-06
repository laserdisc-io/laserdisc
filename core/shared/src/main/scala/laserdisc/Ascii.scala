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

/* Upper and lower case of the ASCII letters only, as in command names, whatever the machine's locale, which in Turkish turns i into İ.
 * Locale.ROOT would do the same, but Scala.js has no Locale */
private[laserdisc] object Ascii {
  // a string already in the case asked for is given back as it is
  final def upper(s: String): String =
    if (s.exists(c => c >= 'a' && c <= 'z')) s.map(c => if (c >= 'a' && c <= 'z') (c - 32).toChar else c) else s
  final def lower(s: String): String =
    if (s.exists(c => c >= 'A' && c <= 'Z')) s.map(c => if (c >= 'A' && c <= 'Z') (c + 32).toChar else c) else s
}
