package immortan

import fr.acinq.bitcoin.{ByteVector32, Transaction}
import fr.acinq.eclair._
import fr.acinq.eclair.channel.Helpers.Closing
import fr.acinq.eclair.channel._
import fr.acinq.eclair.wire._
import org.junit.Assert.assertEquals
import org.junit.Test
import scodec.bits.ByteVector

class UnrevokedHtlcSpec {
  val harness = new RevealedPreimageSpec
  val ourAdd: UpdateAddHtlc = harness.fixture.add(0L, MilliSatoshi(50000000L), harness.preimage1)
  val ourNextAdd: UpdateAddHtlc = harness.fixture.add(1L, MilliSatoshi(60000000L), harness.preimage2)
  val fail: UpdateFailHtlc = UpdateFailHtlc(ourAdd.channelId, ourAdd.id, ByteVector.fill(292)(0))

  var ours: NormalCommits = harness.commitsOf(harness.ourParams, harness.theirParams, localBalance = MilliSatoshi(400000000L), remoteBalance = MilliSatoshi(600000000L))
  var theirs: NormalCommits = harness.theirs

  // One side signs, another side checks a signature and makes a revocation of its previous commit tx: this revocation is returned and is not delivered yet
  def weSign: RevokeAndAck = {
    val (ours1, commitSig, _) = ours.sendCommit
    val (theirs1, revocation) = theirs.receiveCommit(commitSig)
    ours = ours1
    theirs = theirs1
    revocation
  }

  def theySign: RevokeAndAck = {
    val (theirs1, commitSig, _) = theirs.sendCommit
    val (ours1, revocation) = ours.receiveCommit(commitSig)
    theirs = theirs1
    ours = ours1
    revocation
  }

  def weSignAndTheyRevoke: Unit = {
    val revocation = weSign
    ours = ours.receiveRevocation(revocation)
  }

  def theySignAndWeRevoke: Unit = {
    val revocation = theySign
    theirs = theirs.receiveRevocation(revocation)
  }

  def weOffer(add: UpdateAddHtlc): Unit = {
    ours = ours.addLocalProposal(add).copy(localNextHtlcId = ours.localNextHtlcId + 1)
    theirs = theirs.receiveAdd(add)
  }

  // Our HTLC gets signed by both sides
  def weOfferAndBothSign: Unit = {
    weOffer(ourAdd)
    weSignAndTheyRevoke
    theySignAndWeRevoke
    assertEquals(Set(ourAdd), ours.allOutgoing)
  }

  // A commit tx which they hold, and a tx of theirs which takes our HTLC from it with a preimage
  def theirTxs(preimage: ByteVector32): (Transaction, Transaction) = {
    val commitTx = theirs.localCommit.publishableTxs.commitTx.tx
    val fulfill = UpdateFulfillHtlc(ourAdd.channelId, ourAdd.id, preimage)
    val successTxs = Closing.claimCurrentLocalCommitTxOutputs(theirs.addLocalProposal(fulfill), commitTx, harness.feeConf).htlcSuccessTxs
    assertEquals(1, successTxs.size)
    (commitTx, successTxs.head)
  }

  // They fail our HTLC and sign that, we sign that too, and they do not revoke their previous commit tx
  // This returns their previous commit tx which has our HTLC, their tx which takes it, their next commit tx which does not have it, and a revocation which they hold back
  def theyFailAndDoNotRevoke: (Transaction, Transaction, Transaction, RevokeAndAck) = {
    weOfferAndBothSign
    theirs = theirs.addLocalProposal(fail)
    ours = ours.receiveFail(fail)

    theySignAndWeRevoke
    val (theirCommitTx, theirSuccessTx) = theirTxs(harness.preimage1)
    val revocation = weSign

    // Their previous commit tx is still valid, and it is what we know as their current commit tx
    assertEquals(ours.remoteCommit.txid, theirCommitTx.txid)
    assertEquals(ours.remoteNextCommitInfo.left.get.nextRemoteCommit.txid, theirs.localCommit.publishableTxs.commitTx.tx.txid)
    (theirCommitTx, theirSuccessTx, theirs.localCommit.publishableTxs.commitTx.tx, revocation)
  }

  @Test
  def failedHtlcIsNotGoneUntilPeerRevokesItsCommitTx: Unit = {
    val (theirCommitTx, _, _, revocation) = theyFailAndDoNotRevoke
    // Their previous commit tx has an output of our HTLC, they can take it with a preimage once this tx is in a chain
    assertEquals(1, Closing.claimRemoteCommitTxOutputs(ours, ours.remoteCommit, theirCommitTx, harness.fixture.feeEstimator).claimHtlcTimeoutTxs.size)
    // So a payment is neither failed nor sent once again yet, this holds after a restart too: nothing but commitments is left then
    assertEquals(Set(ourAdd), ours.allOutgoing)

    // Our HTLC is gone once they can not use that tx
    assertEquals(Set.empty, ours.receiveRevocation(revocation).allOutgoing)
  }

  @Test
  def preimageOfFailedHtlcIsTakenFromChain: Unit = {
    val (_, theirSuccessTx, _, _) = theyFailAndDoNotRevoke
    // They publish their previous commit tx and take our HTLC with a preimage: a payment is fulfilled, and a payment which we relay must be fulfilled for us too
    assertEquals(Set(ourAdd -> harness.preimage1), Closing.extractPreimages(ours, theirSuccessTx))
  }

  @Test
  def failedHtlcIsGoneOnceNextCommitTxOfPeerIsConfirmed: Unit = {
    val (theirCommitTx, _, theirNextCommitTx, _) = theyFailAndDoNotRevoke
    val closing = DATA_CLOSING(ours, waitingSince = 0L)

    // Their previous commit tx can not get into a chain any more, so our HTLC will never be there
    assertEquals(Set(ourAdd), Closing.overriddenOutgoingHtlcs(closing, theirNextCommitTx))
    // It is in a chain when their previous commit tx is confirmed: it gets fulfilled or timed out there
    assertEquals(Set.empty, Closing.overriddenOutgoingHtlcs(closing, theirCommitTx))
  }

  @Test
  def failedHtlcIsGoneOnceRevokedCommitTxIsConfirmed: Unit = {
    // They publish a commit tx which they have revoked long ago, we take all its outputs
    val revokedCommitTx = theirs.localCommit.publishableTxs.commitTx.tx
    theyFailAndDoNotRevoke

    val revoked = RevokedCommitPublished(revokedCommitTx, claimMainOutputTx = None, mainPenaltyTx = None, htlcPenaltyTxs = Nil, claimHtlcDelayedPenaltyTxs = Nil)
    // No commit tx which has our HTLC can get into a chain any more, be it their previous one or their next one
    assertEquals(Set(ourAdd), Closing.overriddenOutgoingHtlcs(DATA_CLOSING(ours, waitingSince = 0L, revokedCommitPublished = List(revoked)), revokedCommitTx))
  }

  @Test
  def failedHtlcIsNotGoneWhenCommitTxWhichHasItIsConfirmed: Unit = {
    weOfferAndBothSign
    // We offer one more HTLC and sign, they fail the first HTLC and sign at the same moment: our signature is not a part of what they sign
    weOffer(ourNextAdd)
    val (ours1, _, _) = ours.sendCommit
    ours = ours1.receiveFail(fail)
    theirs = theirs.addLocalProposal(fail)
    theySignAndWeRevoke

    // They do not go on, they publish a commit tx which they hold and take the first HTLC with a preimage
    val (theirCommitTx, theirSuccessTx) = theirTxs(harness.preimage1)
    assertEquals(ours.remoteCommit.txid, theirCommitTx.txid)
    assertEquals(Set(ourAdd, ourNextAdd), ours.allOutgoing)

    // The second HTLC will never be in a chain, the first one is there: it is not failed, and a preimage is taken from their tx
    assertEquals(Set(ourNextAdd), Closing.overriddenOutgoingHtlcs(DATA_CLOSING(ours, waitingSince = 0L), theirCommitTx))
    assertEquals(Set(ourAdd -> harness.preimage1), Closing.extractPreimages(ours, theirSuccessTx))
  }

  @Test
  def preimageOfHtlcWhichOnlyWeHaveSignedIsTakenFromChain: Unit = {
    weOffer(ourAdd)
    // They get our signature, they neither revoke nor sign: their next commit tx has our HTLC and our commit tx does not have it yet
    weSign

    val (theirNextCommitTx, theirSuccessTx) = theirTxs(harness.preimage1)
    assertEquals(ours.remoteNextCommitInfo.left.get.nextRemoteCommit.txid, theirNextCommitTx.txid)
    assertEquals(Set(ourAdd -> harness.preimage1), Closing.extractPreimages(ours, theirSuccessTx))
  }
}
