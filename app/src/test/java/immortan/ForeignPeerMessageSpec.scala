package immortan

import fr.acinq.bitcoin.{ByteVector32, Satoshi}
import fr.acinq.eclair._
import fr.acinq.eclair.blockchain.fee.FeeratePerKw
import fr.acinq.eclair.channel._
import fr.acinq.eclair.crypto.ShaChain
import fr.acinq.eclair.transactions.CommitmentSpec
import fr.acinq.eclair.wire.{ChannelReestablish, LightningMessage}
import immortan.Channel.{CLOSING, SLEEPING}
import org.junit.Assert.{assertEquals, assertTrue}
import org.junit.Test

import scala.concurrent.duration._
import scala.concurrent.{Await, Future}

class ForeignPeerMessageSpec {
  val connections = new ConnectionRecoverySpec
  val fixture = new RemoteCommitClaimSpec

  def normalData(remoteInfo: RemoteNodeInfo): DATA_NORMAL = {
    val features = ChannelFeatures.fromChannelType(ChannelTypes.StaticRemoteKeyOnly)
    val spec = CommitmentSpec(FeeratePerKw(Satoshi(2500L)), toLocal = MilliSatoshi(600000000L), toRemote = MilliSatoshi(400000000L))
    val commitTx = NormalCommits.makeRemoteTxs(features, 1L, fixture.localParams, fixture.remoteParams, fixture.commitInput, fixture.key(100).publicKey, spec)._1.tx
    val commits = fixture.commits(features, RemoteCommit(1L, spec, commitTx.txid, fixture.key(100).publicKey), commitTx, fulfills = Nil, ShaChain.init)
    DATA_NORMAL(commits.copy(remoteInfo = remoteInfo), shortChannelId = 1L)
  }

  // A channel has one thread for all its work, so this returns when a channel is done with what it got before
  def whenProcessed[T](result: => T): T = Await.result(Future(result)(Channel.channelContext), 10.seconds)

  @Test
  def channelGetsMessagesOfItsPeerOnly: Unit = connections.withWorker { (peer, _) =>
    connections.withWorker { (stranger, _) =>
      val previousSecret = LNParams.secret
      val seed = fixture.key(50).value
      LNParams.secret = WalletSecret(LightningNodeKeys.makeFromSeed(seed.toArray), mnemonic = Nil, seed)

      try {
        val master = new ChannelMaster(null, null, null, null)
        val chan = new ChannelNormal(null) {
          def SEND(messages: LightningMessage*): Unit = ()
          def STORE(data1: PersistentChannelData): PersistentChannelData = data1
        }

        val norm = normalData(peer.info)
        chan.become(norm, SLEEPING)
        master.all = Map(norm.channelId -> chan)

        // This says that we have lost our channel state: a channel waits until its peer closes it then, and can not be closed by us
        val reestablish = ChannelReestablish(norm.channelId, nextLocalCommitmentNumber = 1000L, nextRemoteRevocationNumber = 0L, fixture.key(60), fixture.key(61).publicKey)

        // Another peer of ours may know an id of this channel, a message from there changes nothing
        master.onMessage(stranger, reestablish)
        assertEquals(norm, whenProcessed(chan.data))
        assertEquals(SLEEPING, whenProcessed(chan.state))

        master.onMessage(peer, reestablish)
        assertEquals(DATA_WAIT_FOR_REMOTE_PUBLISH_FUTURE_COMMITMENT(norm.commitments, reestablish), whenProcessed(chan.data))
        assertEquals(CLOSING, whenProcessed(chan.state))
      } finally {
        LNParams.secret = previousSecret
      }
    }
  }
}
