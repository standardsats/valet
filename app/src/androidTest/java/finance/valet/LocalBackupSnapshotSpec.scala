package finance.valet

import java.io.File

import androidx.test.ext.junit.runners.AndroidJUnit4
import com.google.common.io.Files
import finance.valet.sqlite.DBInterfaceSQLiteAndroidEssential
import finance.valet.utils.LocalBackup
import fr.acinq.bitcoin.{Block, ByteVector32}
import immortan.sqlite.{ChannelTable, DBInterface}
import org.junit.Assert.assertEquals
import org.junit.Test
import org.junit.runner.RunWith
import scodec.bits.ByteVector


@RunWith(classOf[AndroidJUnit4])
class LocalBackupSnapshotSpec {
  val chainHash: ByteVector32 = Block.LivenetGenesisBlock.hash
  val seed: ByteVector = ByteVector.fill(32)(7)

  // A few KB like a real channel, the first byte tells states apart
  def state(number: Int): Array[Byte] = Array.tabulate[Byte](3000)(index => if (index == 0) number.toByte else 1)

  def channelState(db: DBInterface): Int = db.select(s"SELECT ${ChannelTable.data} FROM ${ChannelTable.table} WHERE ${ChannelTable.channelId} = ?", "chan").headTry(_ byteVec ChannelTable.data).get.head

  def withDatabase[T](run: (String, DBInterfaceSQLiteAndroidEssential) => T): T = {
    val dbName = DBSpec.randomDBName
    val essential = new DBInterfaceSQLiteAndroidEssential(WalletApp.app, dbName)
    try run(dbName, essential) finally { essential.close; WalletApp.app.deleteDatabase(dbName) }
  }

  @Test
  def backupHoldsLatestCommittedChannelState: Unit = withDatabase { (dbName, essential) =>
    // Android 9 keeps recent commits in the WAL by default, pin that on every API level: these few writes stay below a checkpoint
    essential.base.enableWriteAheadLogging
    essential.change(ChannelTable.newSql, "chan", state(0))
    for (number <- 1 to 20) essential.change(ChannelTable.updSql, state(number), "chan")

    LocalBackup.encryptAndWritePlainBackup(WalletApp.app, essential, dbName, chainHash, seed)
    val backupFile = LocalBackup.getBackupFileUnsafe(WalletApp.app, chainHash, seed)
    val cipherBytes = try ByteVector.view(Files toByteArray backupFile) finally backupFile.delete
    val restoredName = DBSpec.randomDBName
    LocalBackup.copyPlainDataToDbLocation(WalletApp.app, restoredName, LocalBackup.decryptBackup(cipherBytes, seed).get)

    val restored = new DBInterfaceSQLiteAndroidEssential(WalletApp.app, restoredName)
    try assertEquals(20, channelState(restored)) finally { restored.close; WalletApp.app.deleteDatabase(restoredName) }
  }

  @Test
  def restoreIsNotOverriddenByLeftoverWal: Unit = withDatabase { (dbName, previous) =>
    // A wallet which was here before left its WAL behind, as after a process kill
    previous.base.enableWriteAheadLogging
    previous.change(ChannelTable.newSql, "chan", state(1))
    previous.change(ChannelTable.updSql, state(2), "chan")
    val dbFile = WalletApp.app.getDatabasePath(dbName)
    val leftoverWal = Files.toByteArray(new File(dbFile.getPath + "-wal"))
    previous.close

    // The backup being restored is a WAL-format database too, so SQLite looks for a WAL next to it
    val backupName = DBSpec.randomDBName
    val backup = new DBInterfaceSQLiteAndroidEssential(WalletApp.app, backupName)
    backup.base.enableWriteAheadLogging
    backup.change(ChannelTable.newSql, "chan", state(9))
    backup.close
    val backupBytes = ByteVector.view(Files toByteArray WalletApp.app.getDatabasePath(backupName))
    WalletApp.app.deleteDatabase(backupName)

    WalletApp.app.deleteDatabase(dbName)
    Files.write(leftoverWal, new File(dbFile.getPath + "-wal"))
    LocalBackup.copyPlainDataToDbLocation(WalletApp.app, dbName, backupBytes)

    val restored = new DBInterfaceSQLiteAndroidEssential(WalletApp.app, dbName)
    try assertEquals(9, channelState(restored)) finally restored.close
  }
}
