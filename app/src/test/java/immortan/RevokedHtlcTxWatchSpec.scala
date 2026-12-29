package immortan

import java.util.concurrent.{LinkedBlockingQueue, TimeUnit}

import akka.actor.{Actor, ActorRef, Props}
import fr.acinq.bitcoin.Crypto.PublicKey
import fr.acinq.bitcoin.{ByteVector32, Satoshi}
import fr.acinq.eclair.CltvExpiry
import fr.acinq.eclair.blockchain.{WatchEventSpent, WatchSpent}
import fr.acinq.eclair.channel.Helpers.Closing
import fr.acinq.eclair.channel._
import fr.acinq.eclair.transactions.DirectedHtlc
import fr.acinq.eclair.wire.{HostedChannelBranding, LightningMessage, SwapInState}
import fr.acinq.eclair.RemoteCommitClaimSpec
import immortan.crypto.Tools.none
import immortan.sqlite.{ChannelTxFeesSummary, DBInterface, PreparedQuery, RichCursor}
import immortan.utils.{FeeRates, FeeRatesInfo, FiatRatesInfo}
import org.junit.Assert.assertEquals
import org.junit.Test

import scala.concurrent.duration._
import scala.concurrent.{Await, Future}
import scala.util.{Failure, Try}

// Nothing is stored here: fee rates which are made of this are the ones which a wallet has before it gets any from a network
class NoDataBag extends DataBag {
  def putSecret(secret: WalletSecret): Unit = none
  def tryGetSecret: Try[WalletSecret] = Failure(new NoSuchElementException)
  def putFiatRatesInfo(data: FiatRatesInfo): Unit = none
  def tryGetFiatRatesInfo: Try[FiatRatesInfo] = Failure(new NoSuchElementException)
  def putFeeRatesInfo(data: FeeRatesInfo): Unit = none
  def tryGetFeeRatesInfo: Try[FeeRatesInfo] = Failure(new NoSuchElementException)
  def putReport(paymentHash: ByteVector32, report: String): Unit = none
  def tryGetReport(paymentHash: ByteVector32): Try[String] = Failure(new NoSuchElementException)
  def putBranding(nodeId: PublicKey, branding: HostedChannelBranding): Unit = none
  def tryGetBranding(nodeId: PublicKey): Try[HostedChannelBranding] = Failure(new NoSuchElementException)
  def putSwapInState(nodeId: PublicKey, state: SwapInState): Unit = none
  def tryGetSwapInState(nodeId: PublicKey): Try[SwapInStateExt] = Failure(new NoSuchElementException)
}

class RevokedHtlcTxWatchSpec {
  val fixture = new RemoteCommitClaimSpec
  // A watcher of a chain puts what it is asked for here
  val asked = new LinkedBlockingQueue[Any]

  val noChannels: ChannelBag = new ChannelBag {
    val db: DBInterface = new DBInterface {
      def txWrap[T](run: => T): T = run
      def change(sql: String, params: Object*): Unit = none
      def change(prepared: PreparedQuery, params: Object*): Unit = none
      def select(sql: String, params: String*): RichCursor = null
      def select(prepared: PreparedQuery, params: String*): RichCursor = null
      def makePreparedQuery(sql: String): PreparedQuery = null
    }

    def all: Iterable[PersistentChannelData] = Nil
    def put(data: PersistentChannelData): PersistentChannelData = data
    def delete(channelId: ByteVector32): Unit = none

    def htlcInfos(commitNumer: Long): Iterable[ChannelBag.Hash160AndCltv] = Nil
    def putHtlcInfo(sid: Long, commitNumber: Long, paymentHash: ByteVector32, cltvExpiry: CltvExpiry): Unit = none
    def putHtlcInfos(htlcs: Seq[DirectedHtlc], sid: Long, commitNumber: Long): Unit = none
    def rmHtlcInfos(sid: Long): Unit = none

    def channelTxFeesSummary: Try[ChannelTxFeesSummary] = Try(ChannelTxFeesSummary(Satoshi(0L), 0L))
    def addChannelTxFee(feePaid: Satoshi, idenitifer: String, tag: String): Unit = none
  }

  // A channel has one thread for all its work, this returns once that thread is done with what it has got by now
  def inChannel(work: => Unit): Unit = for (task <- List(() => work, () => none)) Await.result(Future(task.apply)(Channel.channelContext), 10.seconds)

  @Test
  def outputsOfRevokedHtlcTxAreWatchedAfterRestart: Unit = {
    val watcher: ActorRef = LNParams.system actorOf Props(new Actor { def receive: Receive = { case message => asked put message } })
    val (chainWallets0, feeRates0) = (LNParams.chainWallets, LNParams.feeRates)

    LNParams.chainWallets = WalletExt(wallets = Nil, catcher = null, sync = null, pool = null, watcher, params = null)
    LNParams.feeRates = new FeeRates(new NoDataBag)

    try {
      val (cs, htlcTx, published) = fixture.revokedHtlcTx(ChannelTypes.AnchorOutputs)
      val penaltyTxs = Closing.claimRevokedHtlcTxOutputs(cs, published, htlcTx, fixture.feeEstimator)._2.claimHtlcDelayedPenaltyTxs
      assertEquals(2, penaltyTxs.size)

      val chan = new ChannelNormal(noChannels) {
        def SEND(messages: LightningMessage*): Unit = none
        def STORE(data1: PersistentChannelData): PersistentChannelData = data1
      }

      // An app is started once again: penalty txs are what a channel has stored, and their tx is seen once more
      inChannel(chan process DATA_CLOSING(cs, waitingSince = 0L, revokedCommitPublished = published.copy(claimHtlcDelayedPenaltyTxs = penaltyTxs) :: Nil))
      inChannel(chan process WatchEventSpent(BITCOIN_OUTPUT_SPENT, htlcTx))
      watcher ! "marker"

      // A channel is not done until it is known who has taken these outputs, so it has to watch them
      // A test fails if a marker does not come
      val watches = Stream.continually(asked.poll(10L, TimeUnit.SECONDS)).map(Option(_).get).takeWhile(_ != "marker").collect { case watch: WatchSpent if watch.txId == htlcTx.txid => watch.outputIndex }
      assertEquals(Set(0, 1), watches.toSet)
    } finally {
      LNParams.chainWallets = chainWallets0
      LNParams.feeRates = feeRates0
      LNParams.system stop watcher
    }
  }
}
