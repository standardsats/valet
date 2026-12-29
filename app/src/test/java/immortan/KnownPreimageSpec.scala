package immortan

import fr.acinq.bitcoin.Crypto.PublicKey
import fr.acinq.bitcoin.{ByteVector32, Crypto}
import fr.acinq.eclair._
import fr.acinq.eclair.blockchain.WatchEventSpent
import fr.acinq.eclair.channel._
import fr.acinq.eclair.crypto.Sphinx.PacketAndSecrets
import fr.acinq.eclair.payment.OutgoingPaymentPacket
import fr.acinq.eclair.router.Router.NodeHop
import fr.acinq.eclair.transactions.{DirectedHtlc, IncomingHtlc, OutgoingHtlc, RemoteFulfill}
import fr.acinq.eclair.wire._
import immortan.Channel.{CLOSING, OPEN, SLEEPING}
import immortan.crypto.Tools.none
import org.junit.Assert.assertEquals
import org.junit.Test
import scodec.bits.ByteVector

import scala.util.Try

class KnownPreimageSpec {
  val unrevoked = new UnrevokedHtlcSpec
  val harness: RevealedPreimageSpec = unrevoked.harness
  val fixture: RemoteCommitClaimSpec = harness.fixture

  val (preimage, invoiceSecret, relaySecret) = (harness.preimage1, ByteVector32(ByteVector.fill(32)(9)), ByteVector32(ByteVector.fill(32)(8)))
  val (payer, recipient, zeroDelta, noFee) = (fixture.key(60).publicKey, fixture.key(61).publicKey, CltvExpiryDelta(0), MilliSatoshi(0L))
  val (amountIn, expiryIn, amountOut, expiryOut) = (MilliSatoshi(50000000L), CltvExpiry(500000L), MilliSatoshi(49000000L), CltvExpiry(499000L))
  val paymentHash: ByteVector32 = Crypto.sha256(preimage)

  // This is what a payment database of a wallet has: secrets of invoices which wait for a payment, preimages, payments, and hashes of payments which were marked as sent
  var (pendingSecrets, preimages, infos, sent) = (List.empty[ByteVector32], Map.empty[ByteVector32, ByteVector32], Map.empty[ByteVector32, PaymentInfo], Vector.empty[ByteVector32])
  // Hashes of payments which were marked as failed
  var aborted = Vector.empty[ByteVector32]

  val payBag: PaymentBag = new MemoryPaymentBag {
    override def listPendingSecrets: Iterable[ByteVector32] = pendingSecrets
    override def getPreimage(hash: ByteVector32): Try[ByteVector32] = Try(preimages apply hash)
    override def getPaymentInfo(hash: ByteVector32): Try[PaymentInfo] = Try(infos apply hash)
    override def setPreimage(hash: ByteVector32, preimage: ByteVector32): Unit = preimages += hash -> preimage
    override def updOkOutgoing(paymentHash: ByteVector32, preimage: ByteVector32, fee: MilliSatoshi): Unit = sent :+= paymentHash
    override def updAbortedOutgoing(paymentHash: ByteVector32): Unit = aborted :+= paymentHash
  }

  // Keys of a wallet are used to read onions and tags of HTLCs, a watcher of a chain gets what a closed channel asks it for
  def withWallet[T](work: => T): T = {
    val (secret0, chainWallets0, seed) = (LNParams.secret, LNParams.chainWallets, fixture.key(50).value)
    LNParams.chainWallets = WalletExt(wallets = Nil, catcher = null, sync = null, pool = null, watcher = LNParams.system.deadLetters, params = null)
    LNParams.secret = WalletSecret(LightningNodeKeys.makeFromSeed(seed.toArray), mnemonic = Nil, seed)

    try work finally {
      LNParams.chainWallets = chainWallets0
      LNParams.secret = secret0
    }
  }

  // An invoice has a node key of its own when a wallet has many channels or hides its node id: this key is made from a secret of an invoice
  def invoiceNodeId: PublicKey = LNParams.secret.keys.fakeInvoiceKey(invoiceSecret).publicKey

  // An HTLC of a payment to our invoice, its onion is made for a key of that invoice
  def paymentAdd: UpdateAddHtlc = {
    val payload = PaymentOnion.createSinglePartPayload(amountIn, expiryIn, invoiceSecret, paymentMetadata = None)
    val onion = OutgoingPaymentPacket.buildPaymentPacket(fixture.key(62), paymentHash, NodeHop(payer, invoiceNodeId, zeroDelta, noFee) :: Nil, payload).get._3
    UpdateAddHtlc(fixture.channelId, 0L, amountIn, paymentHash, expiryIn, onion.packet)
  }

  // An HTLC of a payment which we are asked to relay to another node, its onion is made for a key of our invoice too: one who has an invoice can do that
  def relayAdd: UpdateAddHtlc = {
    val hops = NodeHop(payer, invoiceNodeId, zeroDelta, noFee) :: NodeHop(invoiceNodeId, recipient, expiryIn - expiryOut, amountIn - amountOut) :: Nil
    val finalPayload = PaymentOnion.createSinglePartPayload(amountOut, expiryOut, ByteVector32(ByteVector.fill(32)(7)), paymentMetadata = None)
    val (amount, expiry, inner) = OutgoingPaymentPacket.buildTrampolinePacket(fixture.key(63), paymentHash, hops, finalPayload).get

    val payload = PaymentOnion.createTrampolinePayload(amount, amount, expiry, relaySecret, inner.packet)
    val outer = OutgoingPaymentPacket.buildPaymentPacket(fixture.key(64), paymentHash, hops.take(1), payload).get._3
    UpdateAddHtlc(fixture.channelId, 0L, amount, paymentHash, expiry, outer.packet)
  }

  // An HTLC which we send to a next node while a payment is relayed, it has a tag of that payment
  def relayedAdd(fullTag: FullPaymentTag): UpdateAddHtlc = {
    val payload = PaymentOnion.createSinglePartPayload(amountOut, expiryOut, fullTag.paymentSecret, paymentMetadata = None)
    val command = CMD_ADD_HTLC(fullTag, amountOut, expiryOut, PacketAndSecrets(fixture.add(0L, amountOut, preimage).onionRoutingPacket, Nil), payload)
    command.incompleteAdd.copy(channelId = fixture.channelId)
  }

  // Commitments which have given HTLCs in commit txs of both sides, or in their commit tx only
  def commitsWith(theirAdds: Set[UpdateAddHtlc], ourAdds: Set[UpdateAddHtlc], ourAddsInTheirTxOnly: Set[UpdateAddHtlc] = Set.empty): NormalCommits = {
    val commits = harness.commitsOf(harness.ourParams, harness.theirParams, localBalance = MilliSatoshi(400000000L), remoteBalance = MilliSatoshi(600000000L))
    val ourHtlcs: Set[DirectedHtlc] = theirAdds.map(add => IncomingHtlc(add): DirectedHtlc) ++ ourAdds.map(OutgoingHtlc)
    val theirHtlcs: Set[DirectedHtlc] = theirAdds.map(add => OutgoingHtlc(add): DirectedHtlc) ++ (ourAdds ++ ourAddsInTheirTxOnly).map(IncomingHtlc)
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
  def relayedPaymentIsNotFailedWhileItsHtlcIsWithNextNode: Unit = withWallet {
    val (theirAdd, relayTag) = (relayAdd, FullPaymentTag(paymentHash, relaySecret, PaymentTagTlv.TRAMPLOINE_ROUTED))
    val (ourAdd, incomingOnly) = (relayedAdd(relayTag), commitsWith(Set(theirAdd), ourAdds = Set.empty))
    assertEquals(relayTag, ourAdd.fullTag)

    // An onion which asks to relay a payment is read with a key of an invoice while that invoice waits for a payment
    pendingSecrets = List(invoiceSecret)
    val resolution = startedMaster(incomingOnly) initResolve UpdateAddHtlcExt(theirAdd, incomingOnly.remoteInfo)
    assertEquals(relayTag, resolution.asInstanceOf[ReasonableTrampoline].fullTag)

    // A payment is relayed, its HTLC is with a next node, and then an invoice is paid or gets too old: once an app is started again an onion can not be read
    pendingSecrets = Nil

    // A next node can still take its HTLC with a preimage, an incoming HTLC is all we have to get these funds back
    val master = startedMaster(commitsWith(Set(theirAdd), Set(ourAdd)))
    assertEquals(Vector.empty, notified(master)(master.notifyResolvers))

    // A next node fulfills its HTLC: an incoming one is fulfilled with the same preimage
    assertEquals(Vector(CMD_FULFILL_HTLC(preimage, theirAdd)), notified(master)(master fulfillReceived RemoteFulfill(ourAdd, preimage)))
  }

  @Test
  def unreadableHtlcIsFailedOnceNextNodeHasNoHtlc: Unit = withWallet {
    val (theirAdd, ourAdd) = (relayAdd, relayedAdd(FullPaymentTag(paymentHash, relaySecret, PaymentTagTlv.TRAMPLOINE_ROUTED)))
    val master = startedMaster(commitsWith(Set(theirAdd), Set(ourAdd)))
    assertEquals(Vector.empty, notified(master)(master.notifyResolvers))

    // A next node fails its HTLC and no preimage is known: nothing can be lost here, so an incoming HTLC is failed as its onion says
    harness.inChannel(master.all.values.foreach(_.become(DATA_NORMAL(commitsWith(Set(theirAdd), ourAdds = Set.empty), shortChannelId = 1L), SLEEPING)))
    assertEquals(Vector(classOf[CMD_FAIL_MALFORMED_HTLC]), notified(master)(master.notifyResolvers).map(_.getClass))

    // A next node has never got an HTLC
    val master1 = startedMaster(commitsWith(Set(theirAdd), ourAdds = Set.empty))
    assertEquals(Vector(classOf[CMD_FAIL_MALFORMED_HTLC]), notified(master1)(master1.notifyResolvers).map(_.getClass))
  }

  @Test
  def htlcWhichExpiresTooSoonIsNotKeptForRelayedPayment: Unit = withWallet {
    val ourAdd = relayedAdd(FullPaymentTag(paymentHash, relaySecret, PaymentTagTlv.TRAMPLOINE_ROUTED))
    val enoughBlocks = ourAdd.cltvExpiry.underlying + LNParams.ourRoutingCltvExpiryDelta.underlying

    // Anyone who knows a payment hash can send an HTLC which has it: one which is kept until its expiry makes a peer close a channel
    // An incoming HTLC of a payment which we relay expires long after an HTLC which we have sent, so an HTLC which does not is failed right away
    val tooSoon = relayAdd.copy(id = 1L, cltvExpiry = CltvExpiry(enoughBlocks - 1L))
    val master = startedMaster(commitsWith(Set(tooSoon), Set(ourAdd)))
    assertEquals(Vector(classOf[CMD_FAIL_MALFORMED_HTLC]), notified(master)(master.notifyResolvers).map(_.getClass))

    val lateEnough = relayAdd.copy(id = 1L, cltvExpiry = CltvExpiry(enoughBlocks))
    val master1 = startedMaster(commitsWith(Set(lateEnough), Set(ourAdd)))
    assertEquals(Vector.empty, notified(master1)(master1.notifyResolvers))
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

  @Test
  def preimageIsStoredBeforePaymentIsTold: Unit = withWallet {
    val (master, ourAdd) = (startedMaster(), fixture.add(0L, amountOut, preimage))
    // A payment is told about a preimage in a task which is run later, a channel may store a state which has no HTLC of that preimage before this task
    val storedAtOnce = harness.inChannel { master fulfillReceived RemoteFulfill(ourAdd, preimage); preimages.get(paymentHash) }
    assertEquals(Some(preimage), storedAtOnce)
  }

  @Test
  def preimageFromChainIsStoredBeforeHtlcIsResolved: Unit = withWallet {
    // They take our HTLC on chain with a preimage
    val (_, theirSuccessTx, _, _) = unrevoked.theyFailAndDoNotRevoke
    var stored = Vector.empty[(Set[Long], Option[ByteVector32])]
    val master = startedMaster()

    val chan = new ChannelNormal(master.chanBag) {
      def SEND(messages: LightningMessage*): Unit = none
      // This is what is on a disk once a channel is stored: ids of HTLCs which are resolved and a preimage
      def STORE(data1: PersistentChannelData): PersistentChannelData = {
        stored :+= (data1.asInstanceOf[DATA_CLOSING].commitments.postCloseOutgoingResolvedIds, preimages get paymentHash)
        data1
      }

      listeners = Set(master)
    }

    harness.inChannel {
      chan.become(DATA_CLOSING(unrevoked.ours, waitingSince = 0L), CLOSING)
      chan process WatchEventSpent(BITCOIN_OUTPUT_SPENT, theirSuccessTx)
    }

    // An HTLC which is resolved is not followed after a restart, so its preimage must be there by then
    assertEquals(Vector(Set(unrevoked.ourAdd.id) -> Some(preimage)), harness.inChannel(stored))
    // A payment whose preimage is there can not be sent once again, even if it was not marked as sent
    assertEquals(Some(PaymentInfo.NOT_SENDABLE_SUCCESS), startedMaster().checkIfSendable(paymentHash))
  }

  // A payment which we send, it is not complete yet
  def pendingPayment: PaymentInfo =
    PaymentInfo(prString = new String, preimage = ByteVector32.Zeroes, PaymentStatus.PENDING, seenAt = 1L, updatedAt = 1L, PaymentDescription(split = None, label = None, semanticOrder = None, invoiceText = "invoice"),
      PaymentInfo.NO_ACTION, paymentHash, ChannelMaster.NO_SECRET, received = MilliSatoshi(0L), sent = amountOut, fee = MilliSatoshi(0L), balanceSnapshot = MilliSatoshi(0L), fiatRatesString = "{}", chainFee = MilliSatoshi(0L), incoming = 0L)

  @Test
  def paymentIsToldAboutPreimageAfterRestart: Unit = withWallet {
    val ourAdd = fixture.add(0L, amountOut, preimage)
    infos += paymentHash -> pendingPayment

    // A peer fulfills our HTLC and signs that, a preimage is stored, and an app is stopped before a payment is told: our commit tx has no HTLC and their commit tx still has it
    // A peer does not send a fulfill which we have got once again, so a payment which was not told about it would never be marked as sent
    preimages += paymentHash -> preimage

    val master = startedMaster(commitsWith(Set.empty, ourAdds = Set.empty, ourAddsInTheirTxOnly = Set(ourAdd)))
    notified(master)(master.notifyResolvers)
    assertEquals(Vector(paymentHash), sent)
  }

  @Test
  def paidPaymentIsNotMarkedAsFailedAfterRestart: Unit = withWallet {
    infos += paymentHash -> pendingPayment
    val master = startedMaster()

    // A payment which has no HTLC in channels after a restart did not make it there, it is failed
    master.markAsFailed(infos.values, master.allInChannelOutgoing)
    assertEquals(Vector(paymentHash), aborted)
    assertEquals(Vector.empty, sent)
    aborted = Vector.empty

    // They take our HTLC on chain with a preimage, a channel stores a preimage and marks an HTLC as resolved, and an app is stopped before a payment is told: no HTLC is left for it after a restart
    preimages += paymentHash -> preimage
    val master1 = startedMaster()

    master1.markAsFailed(infos.values, master1.allInChannelOutgoing)
    assertEquals(Vector(paymentHash), sent)
    assertEquals(Vector.empty, aborted)
  }

  @Test
  def fulfillIsNotTakenWhenItsPreimageIsNotStored: Unit = withWallet {
    unrevoked.weOfferAndBothSign

    val chan = new ChannelNormal(new MemoryChannelBag) {
      def SEND(messages: LightningMessage*): Unit = none
      def STORE(data1: PersistentChannelData): PersistentChannelData = data1
      // A preimage can not be stored: no space is left on a device
      listeners = Set apply new ChannelListener { override def fulfillReceived(fulfill: RemoteFulfill): Unit = throw new RuntimeException("No space left") }
    }

    harness.inChannel {
      chan.become(DATA_NORMAL(unrevoked.ours, shortChannelId = 1L), OPEN)
      chan process UpdateFulfillHtlc(unrevoked.ourAdd.channelId, unrevoked.ourAdd.id, preimage)
    }

    val commits = harness.inChannel(chan.data.asInstanceOf[DATA_NORMAL].commitments)

    // A channel which has taken a fulfill signs a commit tx which has no HTLC once a peer asks for it, and a preimage would be nowhere by then
    assertEquals(Nil, commits.remoteChanges.proposed)
    assertEquals(Set(unrevoked.ourAdd), commits.allOutgoing)
  }
}
