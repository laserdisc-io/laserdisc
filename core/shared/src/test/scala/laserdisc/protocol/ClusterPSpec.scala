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

final class ClusterPSpec extends BaseSpec with ClusterP {
  import clustertypes.*

  // what this spec's commands read, Redis 7.0's replies, under the names they had before each version had its own
  private type ClusterNodes    = ClusterP.Nodes7_0
  private type ClusterSlotNode = ClusterP.SlotNode7_0
  private object ClusterNode {
    def apply(
        id: NodeId,
        address: Option[ClusterP.Address7_0],
        flags: Seq[ClusterFlag],
        maybePrimary: Option[NodeId],
        ping: NonNegLong,
        pong: NonNegLong,
        configEpoch: NonNegLong,
        link: ClusterLinkState,
        slots: Seq[ClusterP.SlotType]
    ): ClusterP.Node7_0              = ClusterP.NodeOf7_0(id, address, flags, maybePrimary, ping, pong, configEpoch, link, slots)
    def unapply(n: ClusterP.Node7_0) = Some((n.id, n.address, n.flags, n.maybePrimary, n.ping, n.pong, n.configEpoch, n.link, n.slots))
  }
  private def ClusterNodes(nodes: Seq[ClusterP.Node7_0]): ClusterNodes = ClusterP.NodesOf7_0(nodes)
  private def ClusterAddress(host: Option[String], port: Port, clusterPort: Port, hostname: Option[String]): ClusterP.Address7_0 =
    ClusterP.AddressOf7_0(host, port, clusterPort, hostname)
  private def ClusterSlotNode(host: Option[String], port: Port, nodeId: NodeId, metadata: Map[String, String]): ClusterSlotNode =
    ClusterP.SlotNodeOf7_0(host, port, nodeId, metadata)
  private def ClusterSlotInfo(primary: ClusterSlotNode, replicas: Seq[ClusterSlotNode]): ClusterP.SlotInfo7_0 =
    ClusterP.SlotInfoOf7_0(primary, replicas)

  test("The Cluster protocol reads nofailover, and a flag it doesn't name as other, on every version") {
    val line     = "99827067944ff3beebdc07a453dd36dd1f81c1bc :6379@16379 myself,master,nofailover,later - 0 0 0 connected"
    val expected = Seq(Seq(ClusterP.Flag.myself, ClusterP.Flag.master, ClusterP.Flag.nofailover, ClusterP.Flag.other("later")))
    assertEquals(nodes.decodeRESP2(Bulk(line)).map(_.nodes.map(_.flags)), expected)
    assertEquals(redis_6_2.nodes.decodeRESP2(Bulk(line)).map(_.nodes.map(_.flags)), expected)
    assert(nodes.decodeRESP2(Bulk(line.replace("master,nofailover", "master,,nofailover"))).isLeft)
  }

  test("The Cluster protocol of Redis 6.2 reads the nodes and slots of every version, without what Redis 7.0 adds") {
    val line =
      "07c37dfeb235213a872192d90877d0cd55635b91 127.0.0.1:30004@31004,my.host.example slave e7d1eecce10fd6bb5eb35b9f99a514335d9ba9ca 0 1426238317239 4 connected"
    redis_6_2.nodes
      .decodeRESP2(Bulk(line))
      .onRight(_.nodes.flatMap(_.address) == Seq(ClusterP.AddressOf6_2(Some("127.0.0.1"), Port(30004), Port(31004))))
    nodes.decodeRESP2(Bulk(line)).onRight(_.nodes.flatMap(_.address).map(_.hostname) == Seq(Some("my.host.example")))
    val withMetadata = Arr(
      Arr(
        Num(0L),
        Num(16383L),
        Arr(Bulk("127.0.0.1"), Num(30001L), Bulk("e7d1eecce10fd6bb5eb35b9f99a514335d9ba9ca"), Arr(Bulk("ip"), Bulk("10.0.0.1")))
      )
    )
    redis_6_2.cluster.slots
      .decodeRESP2(withMetadata)
      .onRight(
        _.slots.values.map(_.primary).toSeq == Seq(
          ClusterP.SlotNodeOf6_2(Some("127.0.0.1"), Port(30001), NodeId("e7d1eecce10fd6bb5eb35b9f99a514335d9ba9ca"))
        )
      )
    assert(compileErrors("redis_6_2.nodes.decodeRESP2(Bulk(line)).map(_.nodes.flatMap(_.address).map(_.hostname))").nonEmpty)
  }
  import org.scalacheck.{Arbitrary, Gen}
  import org.scalacheck.Gen.*

  private implicit val clusterFailoverModeArb: Arbitrary[ClusterFailoverMode] = Arbitrary {
    Gen.oneOf(ClusterFailoverMode.force, ClusterFailoverMode.takeover)
  }
  private implicit val clusterResetModeArb: Arbitrary[ClusterResetMode] = Arbitrary {
    Gen.oneOf(ClusterResetMode.hard, ClusterResetMode.soft)
  }
  private implicit val clusterSetSlotModeArb: Arbitrary[ClusterSetSlotMode] = Arbitrary {
    Gen.oneOf(ClusterSetSlotMode.importing, ClusterSetSlotMode.migrating, ClusterSetSlotMode.node)
  }

  private final val kvPairPattern                         = KVPairRegex.pattern
  private val infoIsValid: Map[String, String] => Boolean = _.forall { case (k, v) => kvPairPattern.matcher(s"$k:$v").matches }
  private val infoGen: Gen[Map[String, String]]           =
    nonEmptyMap(identifier.flatMap(k => alphaStr.map(k -> _))).filter(infoIsValid) :| "info map"
  private implicit val infoShow: Show[Map[String, String]] = Show.instance {
    _.map { case (k, v) => s"$k:$v" }.mkString(CRLF)
  }

  private type RawNode =
    (String, Either[EmptyString, Host], Port, Option[Port], Seq[String], String, Long, Long, Long, String, Seq[String])
  private type RawNodes = List[RawNode]
  private val rawNodeToString: RawNode => String = {
    case (nid, h, p, None, fs, mnid, ps, pr, ce, l, ss) =>
      s"$nid ${h.fold(_.value, _.value)}:$p ${fs.mkString(COMMA)} $mnid $ps $pr $ce $l${ss.mkString(SPACE, SPACE, "")}"
    case (nid, h, p, Some(cp), fs, mnid, ps, pr, ce, l, ss) =>
      s"$nid ${h.fold(_.value, _.value)}:$p@$cp ${fs.mkString(COMMA)} $mnid $ps $pr $ce $l${ss.mkString(SPACE, SPACE, "")}"
  }
  private val nodesIsValid: RawNodes => Boolean = {
    val nid   = NodeIdRegexWit.value
    val host  = raw"[A-Za-z0-9\-\.]*"
    val flags = raw"noflags|([a-z?]+)(,([a-z?]+))*"
    val link  = raw"(connected|disconnected)"
    val slots = raw"(\d+|(\d+-\d+)|\[\d+-[><]-$nid\])?(\s(\d+|(\d+-\d+)|\[\d+-[><]-$nid\]))*"
    val R     = raw"^$nid\s($host):(\d+)(@\d+)?\s($flags)\s(-|$nid)\s\d+\s\d+\s\d+\s$link\s$slots$$".r

    _.map(rawNodeToString).forall { case R(_*) => true; case _ => false }
  }
  private val nodesGen: Gen[RawNodes] = {
    val flag     = Gen.oneOf("myself", "master", "slave", "fail?", "fail", "handshake", "noaddr", "nofailover", "later")
    val slotType = Gen.oneOf(
      slotGen.map(_.toString),
      slotGen.flatMap(f => slotGen.map(t => s"$f-$t")),
      slotGen.flatMap(s => nodeIdGen.map(in => s"[$s-<-$in]")),
      slotGen.flatMap(s => nodeIdGen.map(en => s"[$s->-$en]"))
    )
    val rawNode: Gen[RawNode] = for {
      nid   <- nodeIdGen
      h     <- hostOrEmptyGen
      p     <- portGen
      mcp   <- option(portGen)
      fs    <- Gen.oneOf(const("noflags").map(Seq(_)), choose(1, 7).flatMap(containerOfN[Set, String](_, flag).map(_.toSeq)))
      mmnid <- Gen.oneOf(const("-"), nodeIdGen)
      ps    <- nonNegLongGen
      pr    <- nonNegLongGen
      ce    <- nonNegLongGen
      l     <- Gen.oneOf("connected", "disconnected")
      ss    <- choose(1, 20).flatMap(listOfN(_, slotType))
    } yield (nid, h, p, mcp, fs, mmnid, ps, pr, ce, l, ss)

    choose(1, 10).flatMap(listOfN(_, rawNode)) :| "raw nodes info"
  }
  private implicit val nodesShow: Show[RawNodes] = Show.instance {
    _.map(rawNodeToString).mkString(LF)
  }
  private val validateNodes: RawNodes => ClusterNodes => Unit =
    rns =>
      ns =>
        ns.nodes.zip(rns).foreach {
          case (
                ClusterNode(n0, a0, fs0, m0, ps0, pr0, ce0, l0, ss0),
                (n, h, p, cp, fs, m, ps, pr, ce, l, ss)
              ) =>
            assertEquals(n0.value, n)
            assertEquals(a0.map(_.host), Some(h.toOption.map(_.value)))
            assertEquals(a0.map(_.port), Some(p))
            assertEquals(a0.map(_.clusterPort), Some(cp.getOrElse(p)))
            assertEquals(
              if (fs0.isEmpty) Seq("noflags") else fs0.map(Show[ClusterFlag].show),
              fs
            )
            assertEquals(m0.fold("-")(_.value), m)
            assertEquals(ps0.value, ps)
            assertEquals(pr0.value, pr)
            assertEquals(ce0.value, ce)
            assertEquals(Show[ClusterLinkState].show(l0), l)
            assertEquals(
              ss0.map {
                case ClusterSingleSlotType(s)        => s.toString
                case ClusterRangeSlotType(f, t)      => s"$f-$t"
                case ClusterImportingSlotType(s, in) => s"[$s-<-$in]"
                case ClusterMigratingSlotType(s, mn) => s"[$s->-$mn]"
              },
              ss
            )
        }

  private type RawSlotNode = (Either[EmptyString, Host], Port, NodeId)
  private type RawSlot     = (Slot, Slot, Seq[RawSlotNode])
  private type RawSlots    = List[RawSlot]
  private val slotsGen: Gen[RawSlots] = nonEmptyListOf(
    for {
      fst <- slotGen
      snd <- slotGen
      mrs <- nonEmptyListOf(for {
        h    <- hostOrEmptyGen
        p    <- portGen
        mrid <- nodeIdGen.map(NodeId.unsafeFrom)
      } yield (h, p, mrid))
    } yield
      if (fst.value < snd.value) (fst, snd, mrs)
      else (snd, fst, mrs)
  ) :| "raw slots info"
  private val slotsToArr: RawSlots => Arr = ss =>
    Arr(
      ss.map { case (f, t, rs) =>
        Arr(
          Num(f.value.toLong) :: Num(t.value.toLong) :: rs.toList.map { case (h, p, id) =>
            Arr(Bulk(h.fold(_.value, _.value)), Num(p.value.toLong), Bulk(id.value), Arr(Nil))
          }
        )
      }
    )

  property("The Cluster protocol using addslots roundtrips successfully given one or more slots") {
    forAll { (ss: OneOrMore[Slot]) =>
      val protocol = addslots(ss)
      assertEquals(protocol.encode, Arr(Bulk("CLUSTER") :: Bulk("ADDSLOTS") :: ss.value.map(Bulk(_))))
      assertEquals(protocol.decodeRESP2(Str(OK.value)), OK)
    }
  }

  property("The Cluster protocol using clusterinfo roundtrips successfully using val") {
    forAll(infoGen) { info =>
      val protocol = clusterinfo
      assertEquals(protocol.encode, Arr(Bulk("CLUSTER"), Bulk("INFO")))
      protocol.decodeRESP2(Bulk(info)).onRight(result => info.forall { case (k, v) => result.get[String](k).fold(_ => false, _ == v) })
    }
  }

  property("The Cluster protocol using countfailurereports roundtrips successfully given a nodeId") {
    forAll { (n: NodeId, nni: NonNegInt) =>
      val protocol = countfailurereports(n)
      assertEquals(protocol.encode, Arr(Bulk("CLUSTER"), Bulk("COUNT-FAILURE-REPORTS"), Bulk(n)))
      assertEquals(protocol.decodeRESP2(Num(nni.value.toLong)), nni)
    }
  }

  property("The Cluster protocol using countfailurereports roundtrips successfully given a nodeId") {
    forAll { (n: NodeId, nni: NonNegInt) =>
      val protocol = countfailurereports(n)
      assertEquals(protocol.encode, Arr(Bulk("CLUSTER"), Bulk("COUNT-FAILURE-REPORTS"), Bulk(n)))
      assertEquals(protocol.decodeRESP2(Num(nni.value.toLong)), nni)
    }
  }

  property("The Cluster protocol using countkeysinslot roundtrips successfully given a slot") {
    forAll { (s: Slot, nni: NonNegInt) =>
      val protocol = countkeysinslot(s)
      assertEquals(protocol.encode, Arr(Bulk("CLUSTER"), Bulk("COUNTKEYSINSLOT"), Bulk(s)))
      assertEquals(protocol.decodeRESP2(Num(nni.value.toLong)), nni)
    }
  }

  property("The Cluster protocol using delslots roundtrips successfully given one or more slots") {
    forAll { (ss: OneOrMore[Slot]) =>
      val protocol = delslots(ss)
      assertEquals(protocol.encode, Arr(Bulk("CLUSTER") :: Bulk("DELSLOTS") :: ss.value.map(Bulk(_))))
      assertEquals(protocol.decodeRESP2(Str(OK.value)), OK)
    }
  }

  test("The Cluster protocol using failover roundtrips successfully using val") {
    val protocol = failover
    assertEquals(protocol.encode, Arr(Bulk("CLUSTER"), Bulk("FAILOVER")))
    assertEquals(protocol.decodeRESP2(Str(OK.value)), OK)
  }

  property("The Cluster protocol using failover roundtrips successfully given mode") {
    forAll { (m: ClusterFailoverMode) =>
      val protocol = failover(m)
      assertEquals(protocol.encode, Arr(Bulk("CLUSTER"), Bulk("FAILOVER"), Bulk(m)))
      assertEquals(protocol.decodeRESP2(Str(OK.value)), OK)
    }
  }

  property("The Cluster protocol using forget roundtrips successfully given a nodeId") {
    forAll { (n: NodeId) =>
      val protocol = forget(n)
      assertEquals(protocol.encode, Arr(Bulk("CLUSTER"), Bulk("FORGET"), Bulk(n)))
      assertEquals(protocol.decodeRESP2(Str(OK.value)), OK)
    }
  }

  property("The Cluster protocol using getkeysinslot roundtrips successfully given a slot and a count") {
    forAll { (s: Slot, pi: PosInt, ks: List[Key]) =>
      val protocol = getkeysinslot(s, pi)
      assertEquals(protocol.encode, Arr(Bulk("CLUSTER"), Bulk("GETKEYSINSLOT"), Bulk(s), Bulk(pi)))
      assertEquals(protocol.decodeRESP2(Arr(ks.map(Bulk(_)))), ks)
    }
  }

  property("The Cluster protocol using keyslot roundtrips successfully given a key") {
    forAll { (k: Key, s: Slot) =>
      val protocol = keyslot(k)
      assertEquals(protocol.encode, Arr(Bulk("CLUSTER"), Bulk("KEYSLOT"), Bulk(k)))
      assertEquals(protocol.decodeRESP2(Num(s.value.toLong)), s)
    }
  }

  property("The Cluster protocol using meet roundtrips successfully given an address and a port") {
    forAll { (h: IpAddress, p: Port) =>
      val protocol = meet(h, p)
      assertEquals(protocol.encode, Arr(Bulk("CLUSTER"), Bulk("MEET"), Bulk(h), Bulk(p)))
      assertEquals(protocol.decodeRESP2(Str(OK.value)), OK)
    }
  }

  test("The Cluster protocol using nodes reads the reply of a cluster of several nodes, as Redis sends it") {
    val reply = Bulk(
      """3ad1b4e7d2f0a9c8e6b5d4c3a2f1e0d9c8b7a6f5 172.18.0.4:6379@16379 master - 0 1793860745759 2 connected
        |7c2e9f1a8b3d6c5e4f7a0b9d8c1e2f3a4b5c6d7e 172.18.0.3:6379@16379 slave 03de9542be20d29e116c3f364b74016aad932344 0 1793860746949 1 connected
        |03de9542be20d29e116c3f364b74016aad932344 172.18.0.2:6379@16379 myself,master - 0 0 1 connected 0-16383
        |""".stripMargin
    )
    assertEquals(
      nodes.decodeRESP2(reply).map(_.nodes.map(n => n.ping.value -> n.pong.value)),
      Seq(0L -> 1793860745759L, 0L -> 1793860746949L, 0L -> 0L)
    )
  }

  test("The Cluster protocol using nodes reads an address with or without a host and a hostname, as Redis and Valkey send them") {
    val id                 = "0ca04a0a36e401b77e45584f8c44d7543eb9cc68"
    def address(a: String) = nodes.decodeRESP2(Bulk(s"$id $a myself,master - 0 0 1 connected")).map(_.nodes.map(_.address))

    val (port, bus) = (Port(6379), Port(16379))
    val (ip, name)  = ("127.0.0.1", "my.host.example")
    assertEquals(address(":6379@16379"), Seq(Some(ClusterAddress(None, port, bus, None))))
    assertEquals(address("127.0.0.1:6379@16379"), Seq(Some(ClusterAddress(Some(ip), port, bus, None))))
    assertEquals(address(":6379@16379,my.host.example"), Seq(Some(ClusterAddress(None, port, bus, Some(name)))))
    assertEquals(address("127.0.0.1:6379@16379,my.host.example"), Seq(Some(ClusterAddress(Some(ip), port, bus, Some(name)))))
    assertEquals(address("127.0.0.1:6379@16379,my.host.example,shard-id=abc"), Seq(Some(ClusterAddress(Some(ip), port, bus, Some(name)))))
    assertEquals(address("127.0.0.1:6379@16379,,shard-id=abc"), Seq(Some(ClusterAddress(Some(ip), port, bus, None))))
    assertEquals(address("127.0.0.1:6379"), Seq(Some(ClusterAddress(Some(ip), port, port, None))))
    // the hostname as it was given to the node, which can be any name
    assertEquals(address("127.0.0.1:6379@16379,redis_node"), Seq(Some(ClusterAddress(Some(ip), port, bus, Some("redis_node")))))
  }

  test("The Cluster protocol using nodes reads an IPv6 address, which Redis sends without brackets") {
    val id                 = "0ca04a0a36e401b77e45584f8c44d7543eb9cc68"
    def address(a: String) = nodes.decodeRESP2(Bulk(s"$id $a myself,master - 0 0 1 connected")).map(_.nodes.map(_.address))

    val (port, bus) = (Port(6379), Port(16379))
    val (ip, local) = ("2001:db8::1", "::1")
    assertEquals(address("2001:db8::1:6379@16379"), Seq(Some(ClusterAddress(Some(ip), port, bus, None))))
    assertEquals(
      address("::1:6379@16379,my.host.example"),
      Seq(Some(ClusterAddress(Some(local), port, bus, Some("my.host.example"))))
    )
    assertEquals(address("2001:db8::1:6379"), Seq(Some(ClusterAddress(Some(ip), port, port, None))))
    assertEquals(address("redis_node:6379@16379"), Seq(Some(ClusterAddress(Some("redis_node"), port, bus, None))))
  }

  test("The Cluster protocol using nodes reads a node with no known address as no address, and no other port of 0") {
    val id                 = "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"
    def address(a: String) = nodes.decodeRESP2(Bulk(s"$id $a noflags - 1793860727551 0 0 disconnected")).map(_.nodes.map(_.address))

    assertEquals(address(":0@0"), Seq(None))
    assert(address(":0@16379").isLeft)
    assert(address(":6379@0").isLeft)
    assert(address("127.0.0.1:0@0").isLeft)
    assert(address(":0").isLeft)
  }

  property("The Cluster protocol using nodes roundtrips successfully using val") {
    forAll(nodesGen filter nodesIsValid) { ns =>
      val protocol = nodes
      assertEquals(protocol.encode, Arr(Bulk("CLUSTER"), Bulk("NODES")))
      protocol.decodeRESP2(Bulk(ns)).onRightAll(validateNodes(ns))
    }
  }

  property("The Cluster protocol using readonly roundtrips successfully using val") {
    val protocol = readonly
    assertEquals(protocol.encode, Arr(Bulk("READONLY")))
    assertEquals(protocol.decodeRESP2(Str(OK.value)), OK)
  }

  property("The Cluster protocol using readwrite roundtrips successfully using val") {
    val protocol = readwrite
    assertEquals(protocol.encode, Arr(Bulk("READWRITE")))
    assertEquals(protocol.decodeRESP2(Str(OK.value)), OK)
  }

  property("The Cluster protocol using replicas roundtrips successfully given a nodeId") {
    forAll(nodeIdArb.arbitrary, nodesGen filter nodesIsValid) { (n, ns) =>
      val protocol = replicas(n)
      assertEquals(protocol.encode, Arr(Bulk("CLUSTER"), Bulk("REPLICAS"), Bulk(n)))
      protocol.decodeRESP2(Arr(ns.map(rawNodeToString).map(Bulk(_)))).onRightAll(validateNodes(ns))
    }
  }

  test("The Cluster protocol using replicas reads a primary with no replicas, and a node that can't be read") {
    val id = NodeId("0ca04a0a36e401b77e45584f8c44d7543eb9cc68")
    assertEquals(replicas(id).decodeRESP2(Arr(Nil)), ClusterNodes(Seq.empty))
    assert(replicas(id).decodeRESP2(Arr(Bulk("nope"))).isLeft)
    assert(replicas(id).decodeRESP2(Bulk("0ca04a0a36e401b77e45584f8c44d7543eb9cc68 :6379@16379 myself,master - 0 0 1 connected")).isLeft)
  }

  property("The Cluster protocol using replicate roundtrips successfully given a nodeId") {
    forAll { (n: NodeId) =>
      val protocol = replicate(n)
      assertEquals(protocol.encode, Arr(Bulk("CLUSTER"), Bulk("REPLICATE"), Bulk(n)))
      assertEquals(protocol.decodeRESP2(Str(OK.value)), OK)
    }
  }

  property("The Cluster protocol using reset roundtrips successfully using val") {
    val protocol = reset
    assertEquals(protocol.encode, Arr(Bulk("CLUSTER"), Bulk("RESET"), Bulk("SOFT")))
    assertEquals(protocol.decodeRESP2(Str(OK.value)), OK)
  }

  property("The Cluster protocol using reset roundtrips successfully given reset mode") {
    forAll { (m: ClusterResetMode) =>
      val protocol = reset(m)
      assertEquals(protocol.encode, Arr(Bulk("CLUSTER"), Bulk("RESET"), Bulk(m)))
      assertEquals(protocol.decodeRESP2(Str(OK.value)), OK)
    }
  }

  property("The Cluster protocol using saveconfig roundtrips successfully using val") {
    val protocol = saveconfig
    assertEquals(protocol.encode, Arr(Bulk("CLUSTER"), Bulk("SAVECONFIG")))
    assertEquals(protocol.decodeRESP2(Str(OK.value)), OK)
  }

  test("The Cluster protocol using nodes reads a config epoch above 2^31, as the server keeps a 64-bit one") {
    val line = "0ca04a0a36e401b77e45584f8c44d7543eb9cc68 127.0.0.1:6379@16379 myself,master - 0 0 3000000000 connected"
    assertEquals(nodes.decodeRESP2(Bulk(line)).map(_.nodes.map(_.configEpoch.value)), Seq(3000000000L))
  }

  property("The Cluster protocol using setconfigepoch roundtrips successfully given a config epoch") {
    forAll { (nni: NonNegLong) =>
      val protocol = setconfigepoch(nni)
      assertEquals(protocol.encode, Arr(Bulk("CLUSTER"), Bulk("SET-CONFIG-EPOCH"), Bulk(nni)))
      assertEquals(protocol.decodeRESP2(Str(OK.value)), OK)
    }
  }

  property("The Cluster protocol using setslot roundtrips successfully given a slot") {
    forAll { (s: Slot) =>
      val protocol = setslot(s)
      assertEquals(protocol.encode, Arr(Bulk("CLUSTER"), Bulk("SETSLOT"), Bulk(s), Bulk("STABLE")))
      assertEquals(protocol.decodeRESP2(Str(OK.value)), OK)
    }
  }

  property("The Cluster protocol using setslot roundtrips successfully given a slot, mode and a node id") {
    forAll { (s: Slot, m: ClusterSetSlotMode, nid: NodeId) =>
      val protocol = setslot(s, m, nid)
      assertEquals(protocol.encode, Arr(Bulk("CLUSTER"), Bulk("SETSLOT"), Bulk(s), Bulk(m), Bulk(nid)))
      assertEquals(protocol.decodeRESP2(Str(OK.value)), OK)
    }
  }

  property("The Cluster protocol using slaves roundtrips successfully given a nodeId") {
    forAll(nodeIdArb.arbitrary, nodesGen filter nodesIsValid) { (n, ns) =>
      val protocol = slaves(n)
      assertEquals(protocol.encode, Arr(Bulk("CLUSTER"), Bulk("SLAVES"), Bulk(n)))
      protocol.decodeRESP2(Arr(ns.map(rawNodeToString).map(Bulk(_)))).onRightAll(validateNodes(ns))
    }
  }

  property("The Cluster protocol using slots roundtrips successfully using val") {
    forAll(slotsGen) { ss =>
      val node: RawSlotNode => ClusterSlotNode = { case (h, p, id) => ClusterSlotNode(h.toOption.map(_.value), p, id, Map.empty) }

      assertEquals(slots.encode, Arr(Bulk("CLUSTER"), Bulk("SLOTS")))
      slots.decodeRESP2(slotsToArr(ss)).onRight {
        _.slots == ss.map { case (f, t, nodes) =>
          ClusterRangeSlotType(f, t) -> ClusterSlotInfo(node(nodes.head), nodes.tail.map(node))
        }.toMap
      }
    }
  }

  private val nodeId = NodeId.unsafeFrom("5b4d356bab0f280c4df37f416a3d0628439ff876")
  private val port   = Port.unsafeFrom(6379)
  private val range  = ClusterRangeSlotType(Slot.unsafeFrom(0), Slot.unsafeFrom(100))

  test(
    "The Cluster protocol using slots reads a node as Redis 7.0 and Valkey send it, with its metadata, and an empty or null host as no host"
  ) {
    def reply(host: RESP, metadata: Arr) = Arr(Arr(Num(0L), Num(100L), Arr(host, Num(6379L), Bulk(nodeId.value), metadata)))

    assertEquals(
      slots.decodeRESP2(reply(Bulk("foo.example"), Arr(Bulk("ip"), Bulk("10.0.0.1")))).map(_.slots),
      Map(range -> ClusterSlotInfo(ClusterSlotNode(Some("foo.example"), port, nodeId, Map("ip" -> "10.0.0.1")), Nil))
    )
    assertEquals(
      slots.decodeRESP2(reply(NullBulk, Arr(Bulk("hostname"), Bulk("foo.example")))).map(_.slots),
      Map(range -> ClusterSlotInfo(ClusterSlotNode(None, port, nodeId, Map("hostname" -> "foo.example")), Nil))
    )
    // what Redis sends for a node without a hostname when it's told to give hostnames
    assertEquals(
      slots.decodeRESP2(reply(Bulk("?"), Arr(Nil))).map(_.slots),
      Map(range -> ClusterSlotInfo(ClusterSlotNode(None, port, nodeId, Map.empty), Nil))
    )
    assertEquals(
      slots.decodeRESP2(reply(Bulk(""), Arr(Nil))).map(_.slots),
      Map(range -> ClusterSlotInfo(ClusterSlotNode(None, port, nodeId, Map.empty), Nil))
    )
    assert(slots.decodeRESP2(Arr(Arr(Num(0L), Num(100L), Arr(Bulk(""), Num(6379L), Bulk(nodeId.value))))).isLeft)
    assert(slots.decodeRESP2(Arr(Arr(Num(0L), Num(100L)))).isLeft)
  }

  test("The Cluster protocol using slots reads a node with or without metadata, on a server of Redis 6.2") {
    val older = new ClusterBaseP {}
    val old   = Arr(Bulk(""), Num(6379L), Bulk(nodeId.value))
    val node  = ClusterP.SlotNodeOf6_2(None, port, nodeId)
    assertEquals(
      older.slots.decodeRESP2(Arr(Arr(Num(0L), Num(100L), old, old))).map(_.slots),
      Map(range -> ClusterP.SlotInfoOf6_2(node, List(node)))
    )
    assertEquals(
      older.slots.decodeRESP2(Arr(Arr(Num(0L), Num(100L), Arr(NullBulk, Num(6379L), Bulk(nodeId.value), Arr(Nil))))).map(_.slots),
      Map(range -> ClusterP.SlotInfoOf6_2(node, Nil))
    )
  }

  test("The Cluster protocol reads CLUSTER INFO, NODES and SLOTS as RESP3 sends them, as verbatim text and with the metadata as a map") {
    val v = RESPVersion.RESP3
    assertEquals(
      clusterinfo.decode(Verbatim("txt", "cluster_state:ok\r\ncluster_size:1"), v).map(_.get[String]("cluster_state")),
      Right("ok")
    )
    assert(clusterinfo.decode(Bulk("cluster_state:ok"), v).isLeft)
    val line = s"${nodeId.value} 127.0.0.1:7100@17100,my.host.example myself,master - 0 0 4 connected 0-16383\n"
    assertEquals(nodes.decode(Verbatim("txt", line), v).map(_.nodes.map(_.id)), Seq(nodeId))
    assert(nodes.decode(Bulk(line), v).isLeft)
    val reply = Arr(
      Arr(
        Num(0L),
        Num(100L),
        Arr(Bulk("127.0.0.1"), Num(6379L), Bulk(nodeId.value), Dict(List(Bulk("hostname") -> Bulk("my.host.example")))),
        Arr(Bulk("127.0.0.1"), Num(6379L), Bulk(nodeId.value), Dict(Nil))
      )
    )
    assertEquals(
      slots.decode(reply, v).map(_.slots),
      Map(
        range -> ClusterSlotInfo(
          ClusterSlotNode(Some("127.0.0.1"), port, nodeId, Map("hostname" -> "my.host.example")),
          Seq(ClusterSlotNode(Some("127.0.0.1"), port, nodeId, Map.empty))
        )
      )
    )
    assertEquals(
      slots.decode(Arr(Arr(Num(0L), Num(100L), Arr(NullReply, Num(6379L), Bulk(nodeId.value), Dict(Nil)))), v).map(_.slots),
      Map(range -> ClusterSlotInfo(ClusterSlotNode(None, port, nodeId, Map.empty), Nil))
    )
    // as KeyDB and Dragonfly send them, without metadata, on Redis 6.2's import
    val older = new ClusterBaseP {}
    assertEquals(
      older.slots.decode(Arr(Arr(Num(0L), Num(100L), Arr(Bulk("127.0.0.1"), Num(6379L), Bulk(nodeId.value)))), v).map(_.slots),
      Map(range -> ClusterP.SlotInfoOf6_2(ClusterP.SlotNodeOf6_2(Some("127.0.0.1"), port, nodeId), Nil))
    )
    assertEquals(older.slots.decode(reply, v).map(_.slots.keySet), Set(range))
  }
}
