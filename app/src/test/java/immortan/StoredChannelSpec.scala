package immortan

import fr.acinq.eclair._
import fr.acinq.eclair.channel._
import immortan.Channel.{OPEN, SLEEPING}
import org.junit.Assert.assertEquals
import org.junit.Test

class StoredChannelSpec {
  val peers = new RevealedPreimageSpec
  import peers._

  @Test
  def unsignedUpdatesAreDroppedWhenChannelIsLoaded: Unit = {
    val previousWallets = LNParams.chainWallets
    // A channel which is loaded asks a watcher to look after its funding tx
    LNParams.chainWallets = WalletExt(wallets = Nil, catcher = null, sync = null, pool = null, watcher = LNParams.system.deadLetters, params = null)

    try {
      val (theirAdd1, theirAdd2) = (fixture.add(0L, MilliSatoshi(50000000L), preimage1), fixture.add(1L, MilliSatoshi(60000000L), preimage2))
      start

      // Their first HTLC gets cross-signed, then they offer another HTLC and do not sign it yet
      weGet(theyGet(weGet(theyOffer(theirAdd1), theySign)):_*)
      weGet(theyOffer(theirAdd2))

      // We fulfill their first HTLC and sign that: a channel which we store here has their second HTLC, it is not signed
      val Seq(heldRevocation) = theyGet(weGet(CMD_FULFILL_HTLC(preimage1, theirAdd1), CMD_SIGN))
      restart
      assertEquals(SLEEPING, inChannel(chan.state))

      // They follow the protocol: they have forgotten their HTLC which they have not signed, so they offer it once again after a reconnect
      weGet(theyReconnect)
      assertEquals(OPEN, inChannel(chan.state))
      val reply = weGet(heldRevocation, theyOffer(theirAdd2), theySign)
      assertEquals(Vector.empty, inChannel(errors))
      theyGet(reply)

      assertEquals(Set(theirAdd2), theirs.localCommit.spec.htlcs.map(_.add))
    } finally {
      LNParams.chainWallets = previousWallets
    }
  }
}
