package finance.valet.utils

import java.io.File

import android.content.Context
import android.database.sqlite.SQLiteDatabase
import com.google.common.io.Files
import immortan.sqlite.DBInterface
import scodec.bits.ByteVector

// A consistent copy of a live database as a single self-contained SQLite file, readable without its WAL.
// Reading the database file alone is not enough: in WAL mode (the default on Android 9) recent commits live
// only in the WAL, and in any mode a read may overlap a commit which is writing pages into the file.
object DatabaseSnapshot {
  // One snapshot at a time, so the work directory is ours alone: copies left there by a crashed run are wiped first
  def take(context: Context, db: DBInterface, dbFileName: String)(sanitize: SQLiteDatabase => Unit): ByteVector = synchronized {
    val workDir = new File(context.getCacheDir, "db-snapshot")
    deleteTree(workDir)
    require(workDir.mkdirs, s"Could not create $workDir")
    try copyFolded(context.getDatabasePath(dbFileName), db, new File(workDir, dbFileName), sanitize) finally deleteTree(workDir)
  }

  private def copyFolded(source: File, db: DBInterface, copy: File, sanitize: SQLiteDatabase => Unit): ByteVector = {
    // Nothing commits, and so nothing checkpoints, while the write lock is held: the database file and its WAL stay in step
    db txWrap {
      Files.copy(source, copy)
      val wal = new File(source.getPath + "-wal")
      if (wal.exists) Files.copy(wal, new File(copy.getPath + "-wal"))
    }

    val database = SQLiteDatabase.openDatabase(copy.getPath, null, SQLiteDatabase.OPEN_READWRITE)
    try {
      val cursor = database.rawQuery("PRAGMA journal_mode=DELETE", null)
      try require(cursor.moveToFirst && "delete".equalsIgnoreCase(cursor getString 0), s"WAL of ${source.getName} was not folded in")
      finally cursor.close
      sanitize(database)
      // Rebuilds the file from live rows only, so deleted content does not linger in free pages
      database.execSQL("VACUUM")
    } finally database.close

    ByteVector.view(Files toByteArray copy)
  }

  private def deleteTree(file: File): Unit = {
    Option(file.listFiles).foreach(_ foreach deleteTree)
    file.delete
  }
}
