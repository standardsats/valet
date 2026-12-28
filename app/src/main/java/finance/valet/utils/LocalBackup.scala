package finance.valet.utils

import android.os.Environment._
import fr.acinq.bitcoin.{Block, ByteVector32, Crypto}
import androidx.appcompat.app.AppCompatActivity
import com.google.common.io.ByteStreams
import android.app.PendingIntent
import android.content.{ActivityNotFoundException, ContentValues, Context, Intent}
import android.net.Uri
import android.os.Build
import android.provider.{DocumentsContract, MediaStore}
import androidx.documentfile.provider.DocumentFile
import finance.valet.WalletApp
import finance.valet.WalletApp.customBackupLocation
import scodec.bits.ByteVector
import immortan.crypto.ChannelBackup
import immortan.sqlite.DBInterface
import immortan.wire.ExtCodecs
import scodec.Attempt.{Failure, Successful}

import scala.collection.JavaConverters._
import scala.util.Try
import scala.util.control.NonFatal
import java.io.{File, FileInputStream}
object LocalBackup { me =>
  final val BACKUP_NAME = "encrypted.channels"
  final val GRAPH_NAME = "graph.snapshot"
  final val BACKUP_EXTENSION = ".bin"
  final val GRAPH_EXTENSION = ".zlib"

  def getNetwork(chainHash: ByteVector32): String = chainHash match {
    case Block.LivenetGenesisBlock.hash => "mainnet"
    case Block.Testnet3GenesisBlock.hash => "testnet"
    case Block.Testnet4GenesisBlock.hash => "testnet"
    case Block.SignetGenesisBlock.hash => "signet"
    case _ => "unknown"
  }

  def getBackupFileUnsafe(context: Context, chainHash: ByteVector32, seed: ByteVector): File = {
    val specifics = s"${me getNetwork chainHash}-${Crypto.hash160(seed).take(4).toHex}"
    new File(downloadsDir(context), s"$BACKUP_NAME-$specifics$BACKUP_EXTENSION")
  }

  // Backups are published exclusively through SAF (ACTION_OPEN_DOCUMENT_TREE): runtime
  // storage permissions are never granted on modern Android, so the user picks a directory
  // once and we hold a persistable write permission on it.
  def askBackupDirectory(activity: AppCompatActivity, requestCode: Int): Unit = {
    val intent = new Intent(Intent.ACTION_OPEN_DOCUMENT_TREE)
    intent.addCategory(Intent.CATEGORY_DEFAULT)
    intent.addFlags(Intent.FLAG_GRANT_WRITE_URI_PERMISSION)
    intent.addFlags(Intent.FLAG_GRANT_PERSISTABLE_URI_PERMISSION)
    openPicker(activity, intent, requestCode)
  }

  // SAF intents go to the system picker directly, a chooser around them may lose the picked uri.
  // An exception thrown from a click listener kills the app, so a picker which can not be opened is reported instead.
  def openPicker(activity: AppCompatActivity, intent: Intent, requestCode: Int): Unit =
    try activity.startActivityForResult(intent, requestCode) catch {
      case _: ActivityNotFoundException => WalletApp.app.quickToast(finance.valet.R.string.error_no_document_picker)
      case NonFatal(error) => WalletApp.app.quickToast(error)
    }

  def saveChosenDirectory(context: Context, uri: Uri): Unit = {
    val resolver = context.getContentResolver
    val oldUri = customBackupLocation.filterNot(_ == uri)
    Try(resolver.takePersistableUriPermission(uri, Intent.FLAG_GRANT_WRITE_URI_PERMISSION)).foreach { _ =>
      if (WalletApp.app.prefs.edit.putString(WalletApp.CUSTOM_BACKUP_LOCATION, uri.toString).commit) {
        oldUri.foreach(uri => Try(resolver.releasePersistableUriPermission(uri, Intent.FLAG_GRANT_WRITE_URI_PERMISSION)))
      }
    }
  }

  def isAllowed(context: Context): Boolean = customBackupLocation.exists { uri =>
    context.getContentResolver.getPersistedUriPermissions.asScala.exists(perm => perm.getUri == uri && perm.isWritePermission)
  }

  // Note that the function returns directory in the internal storage, then we copy backups to external dir
  def downloadsDir(context: Context): File = context.getExternalFilesDir(DIRECTORY_DOWNLOADS)

  // Helper to print exception to logs if any
  def printExceptions[T](body: => T): T = {
    val result = Try {body}
    result match {
      case util.Failure(exception) => {
        println(exception.getMessage)
        exception.printStackTrace()
      }
      case _ => ()
    }
    result.get
  }

  // Copies the staged backup file into the user-selected SAF directory, overwriting an
  // older backup with the same name when present.
  def copyFileToDirectory(context: Context, directory: Uri, downloadedFile: File): Uri = printExceptions {
    val resolver = context.getContentResolver
    val fileName = downloadedFile.getName
    println("LocalBackup: Got custom directory " + directory)
    val dirFile: DocumentFile = DocumentFile.fromTreeUri(context, directory)
    println("LocalBackup: Can create files in directory: " ++ dirFile.canWrite.toString)
    val downloadedUri: Uri = dirFile.listFiles.find(_.getName.equals(fileName)) match {
      case Some(existingFile) =>
        println("LocalBackup: We found file to rewrite: " ++ existingFile.getUri.toString)
        existingFile.getUri

      case None =>
        println("LocalBackup: Creating new file")
        DocumentsContract.createDocument(resolver, dirFile.getUri, "application/valet", fileName)
    }
    println("LocalBackup: Will write backup to: " ++ downloadedUri.toString)

    // Open the source first: "wt" empties an existing backup. A provider may commit on close, so its errors are not ignored.
    val inputStream = new FileInputStream(downloadedFile)

    try {
      val outputStream = resolver.openOutputStream(downloadedUri, "wt")
      try ByteStreams.copy(inputStream, outputStream) finally outputStream.close
    } finally Try(inputStream.close)

    downloadedUri
  }

  def readAllBytes(context: Context, uri: Uri): Array[Byte] = {
    val inputStream = context.getContentResolver openInputStream uri
    try ByteStreams.toByteArray(inputStream) finally Try(inputStream.close)
  }

  // Versions before 5.1.2 inserted backups into MediaStore Downloads with IS_PENDING set and never
  // cleared it, so on disk such a file is named ".pending-<expiry>-<name>" and MediaProvider opens it
  // for the owner install only. After a reinstall or a package rename there is no owner any more and
  // each read fails with IllegalStateException. The user can grant access to the item through a system
  // dialog, after that the flag can be cleared and the file becomes a usual download again.
  private[this] val pendingItemPattern = """content://media/\S+""".r

  def pendingItemUri(context: Context, uri: Uri, error: Throwable): Option[Uri] =
    if (Build.VERSION.SDK_INT < Build.VERSION_CODES.R || !error.isInstanceOf[IllegalStateException]) None
    else Try(MediaStore.getMediaUri(context, uri)).toOption.filter(_ != null) orElse {
      // MediaProvider puts the item uri into the message, use it when the translation above is refused
      Option(error.getMessage).flatMap(pendingItemPattern.findFirstIn).map(Uri.parse)
    }

  def pendingAccessRequest(context: Context, mediaUri: Uri): Option[PendingIntent] =
    if (Build.VERSION.SDK_INT < Build.VERSION_CODES.R) None
    else Try(MediaStore.createWriteRequest(context.getContentResolver, List(mediaUri).asJava)).toOption

  def clearPendingFlag(context: Context, mediaUri: Uri): Unit = {
    val contentValues = new ContentValues
    contentValues.put(MediaStore.MediaColumns.IS_PENDING, Integer.valueOf(0))
    val updatedRows = context.getContentResolver.update(mediaUri, contentValues, null, null)
    require(updatedRows > 0, s"Pending flag of $mediaUri was not cleared")
  }

  // Prefixing by one byte to discern future backup types (full wallet backup / minimal channel backup etc)
  def encryptBackup(backup: ByteVector, seed: ByteVector): ByteVector = ChannelBackup.encrypt(ChannelBackup(backup, None), seed)
  def decryptBackup(backup: ByteVector, seed: ByteVector): Try[ByteVector] = ChannelBackup.decrypt(backup, seed).map(_.database)

  // One backup at a time: overlapping writes of the same files could interleave, or let an older snapshot land last
  def encryptAndWritePlainBackup(context: Context, db: DBInterface, dbFileName: String, chainHash: ByteVector32, seed: ByteVector): Unit = synchronized {
    val signetId = if (chainHash == Block.SignetGenesisBlock.hash) Some(WalletApp.storedSignetId) else None
    val database = DatabaseSnapshot.take(context, db, dbFileName)(_ => ())
    val cipherBytes = ChannelBackup.encrypt(ChannelBackup(database, signetId), seed)
    val backupFile = getBackupFileUnsafe(context, chainHash, seed)
    atomicWrite(backupFile, cipherBytes)
    WalletApp.customBackupLocation.foreach(copyFileToDirectory(context, _, backupFile))
  }

  // It is assumed that we try to decrypt a backup before running this and only proceed on success
  def copyPlainDataToDbLocation(context: Context, dbFileName: String, plainBytes: ByteVector): Unit = {
    val dataBaseFile = new File(context.getDatabasePath(dbFileName).getPath)
    if (!dataBaseFile.exists) dataBaseFile.getParentFile.mkdirs
    // SQLite would replay a WAL, or roll back a journal, left there by an earlier database onto the restored one
    for (sidecar <- List("-wal", "-shm", "-journal")) new File(dataBaseFile.getPath + sidecar).delete
    atomicWrite(dataBaseFile, plainBytes)
  }

  // Graph implanting

  // Separate method because we save the same file both in Downloads and in local assets folders
  def getGraphResourceName(chainHash: ByteVector32): String = s"$GRAPH_NAME-${me getNetwork chainHash}$GRAPH_EXTENSION"
  def getGraphFileUnsafe(context: Context, chainHash: ByteVector32): File = new File(downloadsDir(context), me getGraphResourceName chainHash)

  // Helper function to save graph database as compressed bytes into downloads folder
  def writeCompressedGraph(context: Context, dbFileName: String, chainHash: ByteVector32): Unit = {
    val dataBaseFile = new File(context.getDatabasePath(dbFileName).getPath)
    val uncompressedPlainBytes = ByteStreams.toByteArray(new FileInputStream(dataBaseFile))
    val plainBytesA = ExtCodecs.compressedByteVecCodec.encode(ByteVector view uncompressedPlainBytes)
    val targetFile =getGraphFileUnsafe(context, chainHash)
    println(s"Write down compressed graph to ${targetFile.getPath}")
    plainBytesA match {
      case Successful(plainBytes) => atomicWrite(targetFile, plainBytes.bytes)
      case Failure(cause) => println(s"Failed to store graph: $cause")
    }
  }

  // Utils

  def atomicWrite(file: File, data: ByteVector): Unit = {
    val atomicFile = new android.util.AtomicFile(file)
    var fileOutputStream = atomicFile.startWrite

    try {
      fileOutputStream.write(data.toArray)
      atomicFile.finishWrite(fileOutputStream)
      fileOutputStream = null
    } finally {
      if (fileOutputStream != null) {
        atomicFile.failWrite(fileOutputStream)
      }
    }
  }
}
