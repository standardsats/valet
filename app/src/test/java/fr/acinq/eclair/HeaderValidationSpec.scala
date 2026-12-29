package fr.acinq.eclair

import fr.acinq.bitcoin.{Block, BlockHeader, ByteVector32}
import fr.acinq.eclair.blockchain.electrum.Blockchain.{BlockIndex, RETARGETING_PERIOD}
import fr.acinq.eclair.blockchain.electrum.{Blockchain, CheckPoint, ElectrumChainSync}
import org.junit.Assert.{assertEquals, assertFalse, assertTrue}
import org.junit.Test

import scala.util.Try

class HeaderValidationSpec {
  // Mainnet headers around the first change of difficulty, which happened at height 32256
  val header30240: BlockHeader = BlockHeader.read("01000000e6bf7fd7f7790a63786faa878d0dc7fd8f2ff365732e45862c66075100000000700d342f65c7b6834dffb615358a1897016f0448913372190cbe3d27a4b53355b1512b4bffff001dbfb02519")
  val header32254: BlockHeader = BlockHeader.read("01000000672ae405fdb9e4f2a37ffa660a328e138fa08a9ac7ae99382aee270e00000000342fedae2d72975552ac0797556817d11006ec322e2bf97ce88f91caf39525794fe93a4bffff001d94282401")
  val header32255: BlockHeader = BlockHeader.read("0100000049c1daab3b6536ff1b2633c3a316a6e06ec287676cdeec4ca7baae6b00000000ac10b36b8f354b3353207de15940a5edbc05bb8364af75b4b5409e7823f2b48923ec3a4bffff001dbd5fa412")
  val header32256: BlockHeader = BlockHeader.read("010000004b0360d834a330ec7833e30e1f523ee05a0793361e29a73421964f980000000027b64a020af294e903feed93768705336a20090612a043f47af462a2f5e5b564f8ee3a4b6ad8001dd3a43707")
  val header32257: BlockHeader = BlockHeader.read("01000000674990e0c464d52344a7114dd27d2124a8c7b04c20b7ad70a186284f000000003423d663d7a4e64f42d403f8e054201a70acdb973219787803b3081f9888144d70f23a4b6ad8001d13365f10")

  val (oldBits, newBits, easyBits) = (0x1d00ffffL, 0x1d00d86aL, 0x207fffffL)
  val periodStart: Int = 15 * RETARGETING_PERIOD

  // A best chain which holds the whole period before the change of difficulty: its ends are real headers, the headers between them are not looked at
  def mainnetChain(upTo: Int): Blockchain = {
    val filler = BlockHeader(version = 1, hashPreviousBlock = ByteVector32.Zeroes, hashMerkleRoot = ByteVector32.Zeroes, time = header30240.time, bits = oldBits, nonce = 0)
    val known = Map(periodStart -> header30240, 32254 -> header32254, 32255 -> header32255)
    val indexes = (periodStart to upTo).map(height => BlockIndex(known.getOrElse(height, filler.copy(nonce = height)), height, None, BigInt(height))).toVector
    val checkpoints = Vector.fill(periodStart / RETARGETING_PERIOD)(CheckPoint(ByteVector32.Zeroes, oldBits))
    Blockchain(Block.LivenetGenesisBlock.hash, checkpoints, indexes.map(index => index.hash -> index).toMap, indexes)
  }

  // An easy target takes about two tries for each header
  def mine(parent: BlockHeader, bits: Long): BlockHeader = {
    val template = BlockHeader(version = 4, hashPreviousBlock = parent.hash, hashMerkleRoot = ByteVector32.Zeroes, time = parent.time + 600L, bits = bits, nonce = 0)
    Iterator.from(0).map(nonce => template.copy(nonce = nonce)).find(BlockHeader.checkProofOfWork).get
  }

  @Test
  def realHeadersAreValid: Unit = {
    assertEquals(ByteVector32.fromValidHex("000000004f2886a170adb7204cb0c7a824217dd24d11a74423d564c4e0904967"), header32256.blockId)
    assertEquals(header32254.hash, header32255.hashPreviousBlock)
    assertEquals(header32255.hash, header32256.hashPreviousBlock)
    assertEquals(header32256.hash, header32257.hashPreviousBlock)
    assertEquals(newBits, BlockHeader.calculateNextWorkRequired(header32255, header30240.time))
    for (header <- List(header30240, header32254, header32255, header32256, header32257)) assertTrue(BlockHeader.checkProofOfWork(header))
  }

  @Test
  def proofOfWorkNeedsValidTarget: Unit = {
    // A target above 256 bits is met by any hash
    val overflowing = header32256.copy(bits = 0x23000001L)
    assertFalse(BlockHeader.checkProofOfWork(overflowing))
    // A sign bit makes a negative target, the value without that bit is easy to meet
    val template = header32256.copy(bits = 0x20ffffffL)
    val negative = Iterator.from(0).map(nonce => template.copy(nonce = nonce)).find(header => BigInt(1, header.blockId.toArray) <= (BigInt(0x7fffffL) << 232)).get
    assertFalse(BlockHeader.checkProofOfWork(negative))
    assertFalse(BlockHeader.checkProofOfWork(header32256.copy(bits = 0L)))
  }

  @Test
  def chunkAtNewPeriodFollowsRetargeting: Unit = {
    val chain = mainnetChain(upTo = 32255)
    val chain1 = Blockchain.addHeadersChunk(chain, 32256, List(header32256, header32257))
    assertEquals(32257, chain1.height)
    assertEquals(header32257, chain1.tip.header)

    // Headers with an easy target cost nothing to make, they can not start a new period
    val forged1 = mine(header32255, easyBits)
    val forged2 = mine(forged1, easyBits)
    assertTrue(Try(Blockchain.addHeadersChunk(chain, 32256, List(forged1, forged2))).isFailure)
    assertTrue(Try(Blockchain.addHeaders(chain, 32256, List(forged1, forged2))).isFailure)
  }

  @Test
  def singleHeaderAtNewPeriodFollowsRetargeting: Unit = {
    val chain = mainnetChain(upTo = 32255)
    assertEquals(32256, Blockchain.addHeader(chain, 32256, header32256).height)
    assertTrue(Try(Blockchain.addHeader(chain, 32256, mine(header32255, easyBits))).isFailure)

    // Headers which are asked for from the middle of a period are added one by one and cross into a new period
    val chain1 = mainnetChain(upTo = 32254)
    assertEquals(32257, Blockchain.addHeaders(chain1, 32255, List(header32255, header32256, header32257)).height)
    assertTrue(Try(Blockchain.addHeaders(chain1, 32255, List(header32255, mine(header32255, easyBits)))).isFailure)
  }

  @Test
  def headerInsidePeriodKeepsDifficulty: Unit = {
    val chain = Blockchain.addHeader(mainnetChain(upTo = 32255), 32256, header32256)
    assertEquals(32257, Blockchain.addHeader(chain, 32257, header32257).height)
    assertTrue(Try(Blockchain.addHeader(chain, 32257, mine(header32256, easyBits))).isFailure)
  }

  @Test
  def savedPeriodFollowsRetargetingBeforeItIsTrusted: Unit = {
    val chainLoad = new ChainLoadSpec
    val filler = BlockHeader(version = 1, hashPreviousBlock = ByteVector32.Zeroes, hashMerkleRoot = ByteVector32.Zeroes, time = header30240.time, bits = oldBits, nonce = 0)
    // Checkpoints of an app end right before a period which has the first change of difficulty, saved headers have that period and a period after it
    val assetCheckpoints = Vector.fill(periodStart / RETARGETING_PERIOD - 1)(CheckPoint(ByteVector32.Zeroes, oldBits)) :+ CheckPoint(header30240.hashPreviousBlock, oldBits)

    def dbWith(nextPeriodStart: BlockHeader): chainLoad.MemoryHeaderDb = {
      val (db, known) = (new chainLoad.MemoryHeaderDb, Map(periodStart -> header30240, 32255 -> header32255, 32256 -> nextPeriodStart))
      db.addHeaders((periodStart to 32256 + RETARGETING_PERIOD).map(height => known.getOrElse(height, filler.copy(nonce = height))), periodStart)
      db
    }

    // A saved period makes a new checkpoint, so its headers are not looked at any more: headers between its ends were validated before they were saved
    assertEquals(assetCheckpoints :+ CheckPoint(header32255.hash, newBits), CheckPoint.extend(Block.LivenetGenesisBlock.hash, assetCheckpoints, dbWith(header32256)))

    // A version which did not check a target of a header which starts a new period could save a forged one: it is not trusted now
    // Saved headers go then: a header is not saved while another one has its height, so good headers could not replace forged ones
    val forged = dbWith(mine(header32255, easyBits))
    val chain1 = ElectrumChainSync.loadChain(Block.LivenetGenesisBlock.hash, assetCheckpoints, forged)
    assertEquals(assetCheckpoints, chain1.checkpoints)
    assertEquals(None, forged.getTip)

    // Saved headers which do not follow the last checkpoint of an app are not trusted either
    val unlinked = dbWith(header32256)
    val chain2 = ElectrumChainSync.loadChain(Block.LivenetGenesisBlock.hash, assetCheckpoints.init :+ CheckPoint(ByteVector32.Zeroes, oldBits), unlinked)
    assertEquals(assetCheckpoints.size, chain2.checkpoints.size)
    assertEquals(None, unlinked.getTip)
  }

  @Test
  def savedHeadersWhichCheckpointsCoverFollowThem: Unit = {
    val chainLoad = new ChainLoadSpec
    // Checkpoints of a new version of an app cover two more periods than headers were saved for: the one before the first change of difficulty and the one after it
    val assetCheckpoints = Vector.fill(periodStart / RETARGETING_PERIOD)(CheckPoint(ByteVector32.Zeroes, oldBits)) :+ CheckPoint(header32255.hash, newBits) :+ CheckPoint(ByteVector32.One, newBits)

    def dbWith(headers: BlockHeader*): chainLoad.MemoryHeaderDb = {
      val db = new chainLoad.MemoryHeaderDb
      db.addHeaders(headers, 32256)
      db
    }

    // Real headers which an old version has saved stay
    val real = dbWith(header32256, header32257)
    val chain = ElectrumChainSync.loadChain(Block.LivenetGenesisBlock.hash, assetCheckpoints, real)
    assertEquals(assetCheckpoints, chain.checkpoints)
    assertEquals(Some(32257 -> header32257), real.getTip)

    // Forged ones which an old version could save are not looked at when a chain is loaded, yet a proof of a transaction would be checked against them later: they go
    val forged1 = mine(header32255, easyBits)
    val forged = dbWith(forged1, mine(forged1, easyBits))
    val chain1 = ElectrumChainSync.loadChain(Block.LivenetGenesisBlock.hash, assetCheckpoints, forged)
    assertEquals(assetCheckpoints, chain1.checkpoints)
    assertEquals(None, forged.getTip)
  }
}
