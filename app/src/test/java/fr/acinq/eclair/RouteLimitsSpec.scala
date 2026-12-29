package fr.acinq.eclair

import fr.acinq.bitcoin.Crypto.PublicKey
import fr.acinq.bitcoin.{ByteVector32, ByteVector64}
import fr.acinq.eclair.router.Graph.GraphStructure.{DirectedGraph, GraphEdge}
import fr.acinq.eclair.router.Router._
import fr.acinq.eclair.router.{ChannelUpdateExt, RouteCalculation}
import fr.acinq.eclair.wire.{ChannelUpdate, FullPaymentTag, PaymentTagTlv}
import org.junit.Assert.{assertEquals, assertTrue}
import org.junit.Test
import scodec.bits.ByteVector

class RouteLimitsSpec {
  val fixture = new RemoteCommitClaimSpec
  val Seq(source, peer, hop, last, target) = (1 to 5).map(fill => fixture.key(fill).publicKey)
  val fullTag: FullPaymentTag = FullPaymentTag(ByteVector32.Zeroes, ByteVector32.One, PaymentTagTlv.LOCALLY_SENT)
  val amount: MilliSatoshi = MilliSatoshi(100000000L)

  def edge(shortId: Long, from: PublicKey, to: PublicKey, feeBase: MilliSatoshi, cltvDelta: Int, score: Long = 1L): GraphEdge = {
    val update = ChannelUpdate(ByteVector64.Zeroes, ByteVector32.Zeroes, shortId, timestamp = 0L, messageFlags = 1, channelFlags = 0, CltvExpiryDelta(cltvDelta), MilliSatoshi(1L), feeBase, feeProportionalMillionths = 0L, Some(MilliSatoshi(1000000000000L)))
    GraphEdge(ChannelDesc(shortId, from, to), ChannelUpdateExt(update, crc32 = 0L, score, useHeuristics = false))
  }

  def routeOf(graph: DirectedGraph, params: RouteParams): RouteResponse = {
    val local = graph.getIncomingEdgesOf(peer).find(_.desc.from == source).get
    RouteCalculation.handleRouteRequest(graph, RouteRequest(fullTag, ByteVector.empty, source, target, amount, local, params))
  }

  @Test
  def routeIsWithinExpiryLimit: Unit = {
    // Two channels lead to a target: the first one is a bit more expensive, the second one has a large expiry delta
    val (cheapExpiry, cheapFee) = (edge(4L, last, target, feeBase = MilliSatoshi(1L), cltvDelta = 10), edge(5L, last, target, feeBase = MilliSatoshi(0L), cltvDelta = 700))
    val graph = DirectedGraph(cheapFee :: cheapExpiry :: edge(3L, hop, last, MilliSatoshi(0L), cltvDelta = 400) :: edge(2L, peer, hop, MilliSatoshi(0L), cltvDelta = 144) :: edge(1L, source, peer, MilliSatoshi(0L), cltvDelta = 144) :: Nil)
    val params = RouteParams(feeReserve = MilliSatoshi(1000000L), routeMaxLength = 6, routeMaxCltv = CltvExpiryDelta(712))

    routeOf(graph, params) match {
      case RouteFound(route, _, _) =>
        // A route with the first channel is within a limit, a route with the second one is not
        assertTrue(s"expiry delta of a route is ${route.weight.cltv}", route.weight.cltv <= params.routeMaxCltv)
        assertEquals(Seq(1L, 2L, 3L, 4L), route.hops.map(_.edge.desc.shortChannelId))

      case other =>
        throw new AssertionError(s"no route: $other")
    }
  }

  @Test
  def routeIsWithinFeeLimit: Unit = {
    // The second channel to a target has a much better score, so it is preferred while its fee is larger
    val (cheapFee, goodScore) = (edge(4L, last, target, feeBase = MilliSatoshi(1000L), cltvDelta = 10), edge(5L, last, target, feeBase = MilliSatoshi(9000L), cltvDelta = 10, score = 1000L))
    val graph = DirectedGraph(goodScore :: cheapFee :: edge(3L, hop, last, MilliSatoshi(2000L), cltvDelta = 10) :: edge(2L, peer, hop, MilliSatoshi(0L), cltvDelta = 10) :: edge(1L, source, peer, MilliSatoshi(0L), cltvDelta = 10) :: Nil)
    val params = RouteParams(feeReserve = MilliSatoshi(10000L), routeMaxLength = 6, routeMaxCltv = CltvExpiryDelta(2016))

    routeOf(graph, params) match {
      case RouteFound(route, _, _) =>
        assertTrue(s"fee of a route is ${route.fee}", route.fee < params.feeReserve)
        assertEquals(Seq(1L, 2L, 3L, 4L), route.hops.map(_.edge.desc.shortChannelId))

      case other =>
        throw new AssertionError(s"no route: $other")
    }
  }
}
