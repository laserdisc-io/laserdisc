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

import org.scalacheck.Prop.forAll

abstract class ListPSpec extends BaseSpec with ListP {
  import listtypes.*
  import org.scalacheck.{Arbitrary, Gen}

  private implicit final val positionArb: Arbitrary[ListPosition] = Arbitrary {
    Gen.oneOf(ListPosition.after, ListPosition.before)
  }
  private implicit final val sideArb: Arbitrary[ListSide] = Arbitrary(Gen.oneOf(ListSide.left, ListSide.right))

  private def side(s: ListSide): String = if (s == ListSide.left) "LEFT" else "RIGHT"

  property("The List protocol using lindex roundtrips successfully given key and index") {
    forAll { (k: Key, i: Index, oi: Option[Int]) =>
      val protocol = lindex[Int](k, i)
      assertEquals(protocol.encode, Arr(Bulk("LINDEX"), Bulk(k), Bulk(i)))
      assertEquals(protocol.decodeRESP2(oi.fold(NullBulk: GenBulk)(Bulk(_))), oi)
    }
  }

  property("The List protocol using linsert roundtrips successfully given key, position, pivot and value") {
    forAll { (k: Key, p: ListPosition, pi: String, v: String, onni: Option[NonNegInt]) =>
      val protocol = linsert(k, p, pi, v)
      assertEquals(protocol.encode, Arr(Bulk("LINSERT"), Bulk(k), Bulk(p), Bulk(pi), Bulk(v)))
      assertEquals(protocol.decodeRESP2(Num(onni.fold(-1L)(_.value.toLong))), onni)
    }
  }

  test("The List protocol reads linsert's 0, for a list that isn't there, as a length of 0") {
    assertEquals(linsert(Key("l"), ListPosition.before, "a", "b").decodeRESP2(Num(0L)), Some(NonNegInt(0)))
  }

  property("The List protocol using llen roundtrips successfully given key") {
    forAll { (k: Key, nni: NonNegInt) =>
      val protocol = llen(k)
      assertEquals(protocol.encode, Arr(Bulk("LLEN"), Bulk(k)))
      assertEquals(protocol.decodeRESP2(Num(nni.value.toLong)), nni)
    }
  }

  property("The List protocol using lpop roundtrips successfully given key") {
    forAll { (k: Key, os: Option[String]) =>
      val protocol = lpop[String](k)
      assertEquals(protocol.encode, Arr(Bulk("LPOP"), Bulk(k)))
      assertEquals(protocol.decodeRESP2(os.fold(NullBulk: GenBulk)(Bulk(_))), os)
    }
  }

  property("The List protocol using lpush roundtrips successfully given key and values") {
    forAll { (k: Key, is: OneOrMore[Int], pi: PosInt) =>
      val protocol = lpush(k, is)
      assertEquals(protocol.encode, Arr(Bulk("LPUSH") :: Bulk(k) :: is.value.map(Bulk(_))))
      assertEquals(protocol.decodeRESP2(Num(pi.value.toLong)), pi)
    }
  }

  property("The List protocol using lpushx roundtrips successfully given key and value") {
    forAll { (k: Key, i: Int, opi: Option[PosInt]) =>
      val protocol = lpushx(k, i)
      assertEquals(protocol.encode, Arr(Bulk("LPUSHX"), Bulk(k), Bulk(i)))
      assertEquals(protocol.decodeRESP2(Num(opi.fold(0L)(_.value.toLong))), opi)
    }
  }

  property("The List protocol using lrange roundtrips successfully given key, start index and end index") {
    forAll { (k: Key, si: Index, ei: Index, is: List[Int]) =>
      val protocol = lrange[Int](k, si, ei)
      assertEquals(protocol.encode, Arr(Bulk("LRANGE"), Bulk(k), Bulk(si), Bulk(ei)))
      assertEquals(protocol.decodeRESP2(Arr(is.map(Bulk(_)))), is)
    }
  }

  property("The List protocol using lrem roundtrips successfully given key, count and value") {
    forAll { (k: Key, i: Index, s: String, nni: NonNegInt) =>
      val protocol = lrem(k, i, s)
      assertEquals(protocol.encode, Arr(Bulk("LREM"), Bulk(k), Bulk(i), Bulk(s)))
      assertEquals(protocol.decodeRESP2(Num(nni.value.toLong)), nni)
    }
  }

  property("The List protocol using lset roundtrips successfully given key, count and value") {
    forAll { (k: Key, i: Index, s: String) =>
      val protocol = lset(k, i, s)
      assertEquals(protocol.encode, Arr(Bulk("LSET"), Bulk(k), Bulk(i), Bulk(s)))
      assertEquals(protocol.decodeRESP2(Str(OK.value)), OK)
    }
  }

  property("The List protocol using ltrim roundtrips successfully given key, start index and end index") {
    forAll { (k: Key, si: Index, ei: Index) =>
      val protocol = ltrim(k, si, ei)
      assertEquals(protocol.encode, Arr(Bulk("LTRIM"), Bulk(k), Bulk(si), Bulk(ei)))
      assertEquals(protocol.decodeRESP2(Str(OK.value)), OK)
    }
  }

  property("The List protocol using rpop roundtrips successfully given key") {
    forAll { (k: Key, os: Option[String]) =>
      val protocol = rpop[String](k)
      assertEquals(protocol.encode, Arr(Bulk("RPOP"), Bulk(k)))
      assertEquals(protocol.decodeRESP2(os.fold(NullBulk: GenBulk)(Bulk(_))), os)
    }
  }

  property("The List protocol using rpoplpush roundtrips successfully given source key and destination key") {
    forAll { (sk: Key, dk: Key, os: Option[String]) =>
      val protocol = rpoplpush[String](sk, dk)
      assertEquals(protocol.encode, Arr(Bulk("RPOPLPUSH"), Bulk(sk), Bulk(dk)))
      assertEquals(protocol.decodeRESP2(os.fold(NullBulk: GenBulk)(Bulk(_))), os)
    }
  }

  property("The List protocol using rpush roundtrips successfully given key and values") {
    forAll { (k: Key, is: OneOrMore[Int], pi: PosInt) =>
      val protocol = rpush(k, is)
      assertEquals(protocol.encode, Arr(Bulk("RPUSH") :: Bulk(k) :: is.value.map(Bulk(_))))
      assertEquals(protocol.decodeRESP2(Num(pi.value.toLong)), pi)
    }
  }

  property("The List protocol using rpushx roundtrips successfully given key and value") {
    forAll { (k: Key, i: Int, opi: Option[PosInt]) =>
      val protocol = rpushx(k, i)
      assertEquals(protocol.encode, Arr(Bulk("RPUSHX"), Bulk(k), Bulk(i)))
      assertEquals(protocol.decodeRESP2(Num(opi.fold(0L)(_.value.toLong))), opi)
    }
  }

  property("The List protocol using lmove roundtrips successfully given source, destination and sides") {
    forAll { (s: Key, d: Key, from: ListSide, to: ListSide, os: Option[String]) =>
      val protocol = lmove[String](s, d, from, to)
      assertEquals(protocol.encode, Arr(Bulk("LMOVE"), Bulk(s), Bulk(d), Bulk(side(from)), Bulk(side(to))))
      assertEquals(protocol.decodeRESP2(os.fold(NullBulk: GenBulk)(Bulk(_))), os)
    }
  }

  property("The List protocol using lpop with a count reads the values, or None when the key doesn't exist") {
    forAll { (k: Key, c: PosInt, oss: Option[List[String]]) =>
      val protocol = lpop[String](k, c)
      assertEquals(protocol.encode, Arr(Bulk("LPOP"), Bulk(k), Bulk(c)))
      assertEquals(protocol.decodeRESP2(oss.fold(NilArr: GenArr)(ss => Arr(ss.map(Bulk(_))))), oss)
    }
  }

  test("The List protocol using lpop and rpop with a count takes KeyDB's null bulk string on Redis 6.2's import only") {
    val one = PosInt(1)
    assertEquals(redis_6_2.lpop[String](Key("k"), one).decodeRESP2(NullBulk), None)
    assertEquals(redis_6_2.rpop[String](Key("k"), one).decodeRESP2(NilArr), None)
    assert(redis_7_0.lpop[String](Key("k"), one).decodeRESP2(NullBulk).isLeft)
    assert(redis_7_0.rpop[String](Key("k"), one).decodeRESP2(NullBulk).isLeft)
    assertEquals(redis_7_0.lpop[String](Key("k"), one).decodeRESP2(NilArr), None)
  }

  property("The List protocol using lpos reads the position, or None") {
    forAll { (k: Key, e: String, r: NonZeroInt, l: PosInt, oi: Option[NonNegInt]) =>
      val protocol = lpos(k, e, ListSearch.rankAndMaxLen(r, l))
      assertEquals(protocol.encode, Arr(Bulk("LPOS"), Bulk(k), Bulk(e), Bulk("RANK"), Bulk(r), Bulk("MAXLEN"), Bulk(l)))
      assertEquals(protocol.decodeRESP2(numOrNull(oi)(_.value.toLong)), oi)
    }
  }

  property("The List protocol using lpos with a count reads every position") {
    forAll { (k: Key, e: String, c: NonNegInt, is: List[NonNegInt]) =>
      val protocol = lpos(k, e, c)
      assertEquals(protocol.encode, Arr(Bulk("LPOS"), Bulk(k), Bulk(e), Bulk("COUNT"), Bulk(c)))
      assertEquals(protocol.decodeRESP2(Arr(is.map(i => Num(i.value.toLong)))), is)
    }
  }

  property("The List protocol using rpushx roundtrips successfully given key and values") {
    forAll { (k: Key, is: OneOrMore[Int], opi: Option[PosInt]) =>
      val protocol = rpushx(k, is)
      assertEquals(protocol.encode, Arr(Bulk("RPUSHX") :: Bulk(k) :: is.value.map(Bulk(_))))
      assertEquals(protocol.decodeRESP2(Num(opi.fold(0L)(_.value.toLong))), opi)
    }
  }

  property("The List protocol using lmpop reads the key and its values, or None") {
    forAll { (ks: OneOrMoreKeys, c: PosInt, okv: Option[KV[List[String]]]) =>
      val protocol = lmpop[String](ks, ListSide.right, c)
      assertEquals(
        protocol.encode,
        Arr(Bulk("LMPOP") :: Bulk(ks.value.size) :: ks.value.map(Bulk(_)) ::: List(Bulk("RIGHT"), Bulk("COUNT"), Bulk(c)))
      )
      val reply = okv.fold(NilArr: GenArr) { case KV(k, vs) => Arr(Bulk(k), Arr(vs.map(Bulk(_)))) }
      assertEquals(protocol.decodeRESP2(reply), okv)
    }
  }

  property("The List protocol using lmovem without an amount and order sends neither") {
    forAll { (s: Key, d: Key, oss: Option[List[String]]) =>
      val protocol = lmovem[String](s, d, ListSide.left, ListSide.right)
      assertEquals(protocol.encode, Arr(Bulk("LMOVEM"), Bulk(s), Bulk(d), Bulk("LEFT"), Bulk("RIGHT")))
      assertEquals(protocol.decodeRESP2(oss.fold(NilArr: GenArr)(ss => Arr(ss.map(Bulk(_))))), oss)
    }
  }

  property("The List protocol using lmovem sends the amount and order, and reads the values moved, or None") {
    forAll { (s: Key, d: Key, c: PosInt, oss: Option[List[String]]) =>
      val protocol = lmovem[String](s, d, ListSide.left, ListSide.right, ListAmount.exactly(c), ListOrder.asBlock)
      assertEquals(
        protocol.encode,
        Arr(Bulk("LMOVEM"), Bulk(s), Bulk(d), Bulk("LEFT"), Bulk("RIGHT"), Bulk("EXACTLY"), Bulk(c), Bulk("BULK"))
      )
      assertEquals(protocol.decodeRESP2(oss.fold(NilArr: GenArr)(ss => Arr(ss.map(Bulk(_))))), oss)
    }
  }

  test("The List protocol reads the replies RESP3 sends, which only it sends") {
    val k  = Key("k")
    val ks = OneOrMoreKeys.unsafeFrom(List(k))
    val v  = RESPVersion.RESP3
    assertEquals(lindex[String](k, Index(0L)).decode(NullReply, v), None)
    assertEquals(lpop[String](k).decode(NullReply, v), None)
    assertEquals(rpop[String](k).decode(NullReply, v), None)
    assertEquals(lpop[String](k, PosInt(2)).decode(NullReply, v), None)
    assertEquals(lpop[String](k, PosInt(2)).decode(Arr(Bulk("a")), v), Some(Seq("a")))
    assertEquals(lpos(k, "x").decode(NullReply, v), None)
    assertEquals(lmove[String](k, k, ListSide.left, ListSide.left).decode(NullReply, v), None)
    assertEquals(lmpop[String](ks, ListSide.left).decode(NullReply, v), None)
    assertEquals(lmpop[String](ks, ListSide.left).decode(Arr(Bulk("k"), Arr(Bulk("a"))), v), Some(KV(k, Seq("a"))))
  }
}
