package fr.acinq.eclair

import akka.actor.{Actor, ActorRef, ActorSystem, Props}
import fr.acinq.bitcoin.{Block, BlockHeader, ByteVector32, OutPoint, Satoshi, Transaction, TxIn, TxOut}
import fr.acinq.eclair.blockchain.electrum.ElectrumClient._
import fr.acinq.eclair.blockchain.electrum.ElectrumClientPool.{Connection, Connections, ElectrumServerAddress, GetConnections}
import fr.acinq.eclair.blockchain.electrum.{Blockchain, ElectrumClientPool, ElectrumWatcher}
import fr.acinq.eclair.blockchain.{CurrentBlockCount, PublishAsap, TxConfirmedAt, WatchConfirmed, WatchEventConfirmed}
import fr.acinq.eclair.channel.BITCOIN_FUNDING_DEPTHOK
import org.junit.Assert.{assertEquals, assertTrue}
import org.junit.Test
import scodec.bits._

import java.net.InetSocketAddress
import java.util.concurrent.atomic.{AtomicLong, AtomicReference}
import java.util.concurrent.{LinkedBlockingQueue, TimeUnit}
import scala.concurrent.duration._

class ValidatedHeightSpec {
  val regtestHash: ByteVector32 = Block.RegtestGenesisBlock.hash
  val address: InetSocketAddress = new InetSocketAddress("127.0.0.1", 50001)
  val server: ElectrumServerAddress = ElectrumServerAddress(address, SSL.DECIDE)

  val fundingTx: Transaction = Transaction(version = 2, txIn = TxIn(OutPoint(ByteVector32.One, 0), ByteVector.empty, 0L) :: Nil, txOut = TxOut(Satoshi(100000L), hex"0020" ++ ByteVector.fill(32)(1)) :: Nil, lockTime = 0L)
  // It can get into a block after height 4
  val timeoutTx: Transaction = Transaction(version = 2, txIn = TxIn(OutPoint(ByteVector32.One, 1), ByteVector.empty, 0L) :: Nil, txOut = TxOut(Satoshi(50000L), hex"0020" ++ ByteVector.fill(32)(2)) :: Nil, lockTime = 4L)

  // Regtest proof of work is easy, about two tries for each header
  def mine(parent: BlockHeader, merkleRoot: ByteVector32 = ByteVector32.Zeroes): BlockHeader = {
    val template = BlockHeader(version = 4, hashPreviousBlock = parent.hash, hashMerkleRoot = merkleRoot, time = parent.time + 600L, bits = parent.bits, nonce = 0)
    Iterator.from(0).map(nonce => template.copy(nonce = nonce)).find(BlockHeader.checkProofOfWork).get
  }

  // A funding tx is the only tx of a block at height 2, so its hash is a merkle root of that block
  val header1: BlockHeader = mine(Block.RegtestGenesisBlock.header)
  val header2: BlockHeader = mine(header1, fundingTx.hash)
  val header3: BlockHeader = mine(header2)
  val header4: BlockHeader = mine(header3)

  def chain(headers: BlockHeader*): Blockchain = Blockchain.addHeaders(Blockchain.fromGenesisBlock(regtestHash, Block.RegtestGenesisBlock.header), 1, headers)

  class Inbox(system: ActorSystem) {
    val messages = new LinkedBlockingQueue[Any]
    val ref: ActorRef = system.actorOf(Props(new Actor {
      def receive: Receive = {
        case _: AddStatusListener => ()
        // This is the only server which a watcher knows about, it is asked for a tx which it has got once in a while
        case GetConnections(ctx) => sender ! Connections(Some(Connection(self, server)), Nil, Set(server), ctx)
        case GetTransaction(_, None) => ()
        case message => messages.put(message)
      }
    }))

    def next(): Any = messages.poll(10, TimeUnit.SECONDS)
  }

  def withSystem(test: ActorSystem => Unit): Unit = {
    val system = ActorSystem("validated-height-test")
    try test(system) finally {
      system.shutdown()
      system.awaitTermination(10.seconds)
    }
  }

  @Test
  def blockCountIsHeightOfValidatedChain: Unit = withSystem { system =>
    val (blockCount, blockTip, server, listener, counts) = (new AtomicLong(0L), new AtomicReference(0L -> 0L), new Inbox(system), new Inbox(system), new Inbox(system))
    system.eventStream.subscribe(counts.ref, classOf[CurrentBlockCount])

    val savedServers = ElectrumClientPool.loadFromChainHash
    ElectrumClientPool.loadFromChainHash = _ => Set.empty

    try {
      val pool = system.actorOf(Props(new ElectrumClientPool(blockCount, blockTip, regtestHash)(system.dispatcher) { addresses += Tuple2(server.ref, address) }))
      // A server claims a height which is far above its chain of headers, it becomes a master server
      pool.tell(ElectrumReady(900000, header2, address), server.ref)
      assertEquals(HeaderSubscription(pool), server.next())
      pool ! AddStatusListener(listener.ref)
      assertEquals(ElectrumReady(900000, header2, address), listener.next())
      pool.tell(HeaderSubscriptionResponse(900001, header3), server.ref)
      pool ! AddStatusListener(listener.ref)
      assertEquals(ElectrumReady(900001, header3, address), listener.next())
      assertEquals(0L, blockCount.get)

      // Chain sync has validated headers
      system.eventStream.publish(chain(header1, header2))
      assertEquals(CurrentBlockCount(2L), counts.next())
      assertEquals(2L, blockCount.get)
      // A tip of that chain is known too, its time tells how old a block count is
      assertEquals(2L -> header2.time, blockTip.get)
    } finally {
      ElectrumClientPool.loadFromChainHash = savedServers
    }
  }

  @Test
  def watcherCountsOnValidatedChain: Unit = withSystem { system =>
    val (client, channel) = (new Inbox(system), new Inbox(system))
    val watcher = system.actorOf(Props(new ElectrumWatcher(client.ref, client.ref, new ChainLoadSpec().dbWith(Nil))))
    val scriptHash = computeScriptHash(fundingTx.txOut.head.publicKeyScript)
    val item = TransactionHistoryItem(2, fundingTx.txid)

    def serverGivesHistory(): Unit = {
      assertEquals(GetScriptHashHistory(scriptHash), client.next())
      watcher.tell(GetScriptHashHistoryResponse(scriptHash, item :: Nil), client.ref)
      assertEquals(GetTransaction(fundingTx.txid, Some(item)), client.next())
      watcher.tell(GetTransactionResponse(fundingTx, Some(item)), client.ref)
    }

    watcher.tell(ElectrumReady(1000, header2, address), client.ref)
    assertEquals(HeaderSubscription(watcher), client.next())
    // We have validated two headers, a server says that its chain is much longer
    system.eventStream.publish(chain(header1, header2))
    watcher.tell(HeaderSubscriptionResponse(1000, header2), client.ref)

    // A tx which is locked until height 4 waits
    watcher ! PublishAsap(timeoutTx)
    // A funding tx is in a block at height 2 and needs 3 confirmations: with a height which a server claims it would have 999 of them
    watcher ! WatchConfirmed(channel.ref, fundingTx.txid, fundingTx.txOut.head.publicKeyScript, minDepth = 3L, BITCOIN_FUNDING_DEPTHOK)
    assertEquals(ScriptHashSubscription(scriptHash, watcher), client.next())
    watcher.tell(ScriptHashSubscriptionResponse(scriptHash, "status"), client.ref)
    serverGivesHistory()

    // A new header from a server changes nothing, and neither does a chain with one more validated header
    watcher.tell(HeaderSubscriptionResponse(1001, header3), client.ref)
    system.eventStream.publish(chain(header1, header2, header3))
    serverGivesHistory()

    // A chain of 4 headers gives 3 confirmations and ends a timelock
    system.eventStream.publish(chain(header1, header2, header3, header4))
    assertEquals(GetScriptHashHistory(scriptHash), client.next())
    assertEquals(BroadcastTransaction(timeoutTx), client.next())
    watcher.tell(GetScriptHashHistoryResponse(scriptHash, item :: Nil), client.ref)
    assertEquals(GetTransaction(fundingTx.txid, Some(item)), client.next())
    watcher.tell(GetTransactionResponse(fundingTx, Some(item)), client.ref)
    assertEquals(GetMerkle(fundingTx.txid, 2, Some(fundingTx)), client.next())
    assertTrue(channel.messages.isEmpty)

    watcher.tell(GetMerkleResponse(fundingTx.txid, Nil, 2, 0, Some(fundingTx)), client.ref)
    assertEquals(WatchEventConfirmed(BITCOIN_FUNDING_DEPTHOK, TxConfirmedAt(2, fundingTx), 0), channel.next())

    // Nothing else was asked from a server by now: a watcher asks for this once it gets to a new watch
    watcher ! WatchConfirmed(channel.ref, timeoutTx.txid, timeoutTx.txOut.head.publicKeyScript, minDepth = 3L, BITCOIN_FUNDING_DEPTHOK)
    assertEquals(ScriptHashSubscription(computeScriptHash(timeoutTx.txOut.head.publicKeyScript), watcher), client.next())
  }

  @Test
  def watcherPublishesTxOnceItsTimelockHasEnded: Unit = withSystem { system =>
    val client = new Inbox(system)
    val watcher = system.actorOf(Props(new ElectrumWatcher(client.ref, client.ref, new ChainLoadSpec().dbWith(Nil))))

    // Chain sync validates headers of a server before a watcher is told that a server is ready
    def serverConnects(headers: BlockHeader*): Unit = {
      watcher.tell(ElectrumReady(1000, headers.last, address), client.ref)
      assertEquals(HeaderSubscription(watcher), client.next())
      system.eventStream.publish(chain(headers: _*))
      watcher.tell(HeaderSubscriptionResponse(1000, headers.last), client.ref)
    }

    serverConnects(header1, header2, header3, header4)
    // A timelock of this tx has ended already: a watcher knows that from a chain which it has, whatever others have seen by now
    watcher ! PublishAsap(timeoutTx)
    assertEquals(BroadcastTransaction(timeoutTx), client.next())
    watcher.tell(BroadcastTransactionResponse(timeoutTx, None), client.ref)

    // A timelock of this tx ends while a server is not connected: a tx is published once a server is back, and not a block later
    val laterTx = timeoutTx.copy(lockTime = 5L)
    watcher ! PublishAsap(laterTx)
    watcher ! ElectrumDisconnected
    // A server gets nothing before it is asked for headers once again: a tx is not published while its timelock has not ended
    serverConnects(header1, header2, header3, header4, mine(header4))
    assertEquals(BroadcastTransaction(laterTx), client.next())
  }
}
