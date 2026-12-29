package immortan

import fr.acinq.bitcoin.Crypto.PublicKey
import fr.acinq.bitcoin.{ByteVector32, Crypto}
import fr.acinq.eclair._
import fr.acinq.eclair.channel._
import fr.acinq.eclair.payment.OutgoingPaymentPacket
import fr.acinq.eclair.router.Router.NodeHop
import fr.acinq.eclair.transactions.{DirectedHtlc, IncomingHtlc, OutgoingHtlc}
import fr.acinq.eclair.wire._
import immortan.Channel.SLEEPING
import immortan.crypto.Tools.none
import org.junit.Assert.assertEquals
import org.junit.Test
import scodec.bits.ByteVector

import scala.util.Try

class KnownPreimageSpec {
  val harness = new RevealedPreimageSpec
  val fixture: RemoteCommitClaimSpec = harness.fixture

  val (preimage, invoiceSecret) = (harness.preimage1, ByteVector32(ByteVector.fill(32)(9)))
  val (payer, zeroDelta, noFee) = (fixture.key(60).publicKey, CltvExpiryDelta(0), MilliSatoshi(0L))
  val (amountIn, expiryIn) = (MilliSatoshi(50000000L), CltvExpiry(500000L))
  val paymentHash: ByteVector32 = Crypto.sha256(preimage)

  // This is what a payment database of a wallet has: secrets of invoices which wait for a payment, and preimages
  var (pendingSecrets, preimages) = (List.empty[ByteVector32], Map.empty[ByteVector32, ByteVector32])

  val payBag: PaymentBag = new MemoryPaymentBag {
    override def listPendingSecrets: Iterable[ByteVector32] = pendingSecrets
    override def getPreimage(hash: ByteVector32): Try[ByteVector32] = Try(preimages apply hash)
    override def setPreimage(hash: ByteVector32, preimage: ByteVector32): Unit = preimages += hash -> preimage
  }

  // Keys of a wallet are used to read onions and tags of HTLCs
  def withWallet[T](work: => T): T = {
    val (secret0, seed) = (LNParams.secret, fixture.key(50).value)
    LNParams.secret = WalletSecret(LightningNodeKeys.makeFromSeed(seed.toArray), mnemonic = Nil, seed)
    try work finally LNParams.secret = secret0
  }

  // An invoice has a node key of its own when a wallet has many channels or hides its node id: this key is made from a secret of an invoice
  def invoiceNodeId: PublicKey = LNParams.secret.keys.fakeInvoiceKey(invoiceSecret).publicKey

  // An HTLC of a payment to our invoice, its onion is made for a key of that invoice
  def paymentAdd: UpdateAddHtlc = {
    val payload = PaymentOnion.createSinglePartPayload(amountIn, expiryIn, invoiceSecret, paymentMetadata = None)
    val onion = OutgoingPaymentPacket.buildPaymentPacket(fixture.key(62), paymentHash, NodeHop(payer, invoiceNodeId, zeroDelta, noFee) :: Nil, payload).get._3
    UpdateAddHtlc(fixture.channelId, 0L, amountIn, paymentHash, expiryIn, onion.packet)
  }

  // Commitments which have given HTLCs in commit txs of both sides
  def commitsWith(theirAdds: Set[UpdateAddHtlc], ourAdds: Set[UpdateAddHtlc]): NormalCommits = {
    val commits = harness.commitsOf(harness.ourParams, harness.theirParams, localBalance = MilliSatoshi(400000000L), remoteBalance = MilliSatoshi(600000000L))
    val ourHtlcs: Set[DirectedHtlc] = theirAdds.map(add => IncomingHtlc(add): DirectedHtlc) ++ ourAdds.map(OutgoingHtlc)
    val theirHtlcs: Set[DirectedHtlc] = theirAdds.map(add => OutgoingHtlc(add): DirectedHtlc) ++ ourAdds.map(IncomingHtlc)
    commits.copy(localCommit = commits.localCommit.copy(spec = commits.localCommit.spec.copy(htlcs = ourHtlcs)), remoteCommit = commits.remoteCommit.copy(spec = commits.remoteCommit.spec.copy(htlcs = theirHtlcs)))
  }

  var commands = Vector.empty[Any]

  // An app which is started has what was stored and nothing else: what it knew about onions of HTLCs is gone
  def startedMaster(channels: NormalCommits*): ChannelMaster = {
    val master = new ChannelMaster(payBag, new MemoryChannelBag, null, null)
    master.sendTo = (command, _) => commands :+= command
    commands = Vector.empty

    master.all = channels.map { commits =>
      val chan = new ChannelNormal(master.chanBag) {
        def SEND(messages: LightningMessage*): Unit = none
        def STORE(data1: PersistentChannelData): PersistentChannelData = data1
      }

      chan.become(DATA_NORMAL(commits, shortChannelId = 1L), SLEEPING)
      commits.channelId -> chan
    }.toMap

    master
  }

  // A channel has one thread for all its work, payments are notified there, timers of payments which are made on the way are of no use here
  def notified(master: ChannelMaster)(work: => Unit): Vector[Any] = {
    harness.inChannel(work)
    harness.inChannel(master.inProcessors.values.foreach(_.delayedCMDWorker.unsubscribeCurrentWork))
    commands
  }

  @Test
  def partOfRevealedPaymentIsFulfilledAfterRestart: Unit = withWallet {
    val theirAdd = paymentAdd
    val commits = commitsWith(Set(theirAdd), ourAdds = Set.empty)

    // An invoice waits for a payment, so its secret is tried and an onion is read with a key of that invoice
    pendingSecrets = List(invoiceSecret)
    val resolution = startedMaster(commits) initResolve UpdateAddHtlcExt(theirAdd, commits.remoteInfo)
    assertEquals(FullPaymentTag(paymentHash, invoiceSecret, PaymentTagTlv.FINAL_INCOMING), resolution.asInstanceOf[ReasonableLocal].fullTag)

    // A payment comes in parts through two channels and its preimage is revealed: an invoice is marked as paid, a preimage is stored, then each channel is told to fulfill
    // An app is stopped once one channel has done that and another one has not: an HTLC is still there when an app is started, and an invoice does not wait for a payment
    preimages += paymentHash -> preimage
    pendingSecrets = Nil

    // A payer has a preimage by now, so an HTLC which is failed here is lost
    val master = startedMaster(commits)
    assertEquals(Vector(CMD_FULFILL_HTLC(preimage, theirAdd)), notified(master)(master.notifyResolvers))
  }

  @Test
  def htlcWhoseOnionIsNotValidIsFailedWhenItsPreimageIsKnown: Unit = withWallet {
    // An onion of this HTLC is read and tells another expiry than an HTLC has: such an HTLC was never taken, so a preimage which is known changes nothing for it
    val theirAdd = paymentAdd.copy(cltvExpiry = CltvExpiry(expiryIn.underlying + 1L))
    pendingSecrets = List(invoiceSecret)
    preimages += paymentHash -> preimage

    val master = startedMaster(commitsWith(Set(theirAdd), ourAdds = Set.empty))
    assertEquals(Vector(classOf[CMD_FAIL_HTLC]), notified(master)(master.notifyResolvers).map(_.getClass))
  }

  @Test
  def unreadableHtlcIsFailedWhenNoPreimageIsKnown: Unit = withWallet {
    // This is not a payment to an invoice of ours, or an invoice is too old: nothing was revealed, so nothing is lost
    val master = startedMaster(commitsWith(Set(paymentAdd), ourAdds = Set.empty))
    assertEquals(Vector(classOf[CMD_FAIL_MALFORMED_HTLC]), notified(master)(master.notifyResolvers).map(_.getClass))
  }
}
