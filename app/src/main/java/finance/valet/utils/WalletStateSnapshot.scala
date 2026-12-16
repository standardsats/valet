package finance.valet.utils

import java.text.SimpleDateFormat
import java.util.{Date, Locale, TimeZone}

import android.content.{ActivityNotFoundException, Context, Intent}
import android.database.sqlite.SQLiteDatabase
import android.net.Uri
import android.os.Build
import android.provider.DocumentsContract
import androidx.appcompat.app.AppCompatActivity
import finance.valet.{BuildConfig, R, WalletApp}
import immortan.LNParams
import immortan.crypto.WalletStateExport
import immortan.sqlite.{DataTable, SQLiteData}
import scodec.bits.ByteVector
import spray.json._

import scala.collection.JavaConverters._
import scala.util.Try
import scala.util.control.NonFatal

// Gathers the local wallet state into a WalletStateExport for debugging. The graph database is left out:
// it is public gossip, large and resyncable. The wallet secret record is removed from the misc database copy.
object WalletStateSnapshot {
  def fileName: String = {
    val stamp = new SimpleDateFormat("yyyyMMdd-HHmmss", Locale.US).format(new Date)
    s"valet-state-${LocalBackup getNetwork LNParams.chainHash}-$stamp.bin"
  }

  // The user picks the destination through SAF, the export never sits in a shared location of ours
  def askTarget(activity: AppCompatActivity, requestCode: Int): Unit = {
    val intent = new Intent(Intent.ACTION_CREATE_DOCUMENT).addCategory(Intent.CATEGORY_OPENABLE)
    intent.setType("application/octet-stream").putExtra(Intent.EXTRA_TITLE, fileName)
    // SAF intents go to the system picker directly, a chooser around them may lose the picked uri
    try activity.startActivityForResult(intent, requestCode) catch {
      case _: ActivityNotFoundException => WalletApp.app.quickToast(R.string.error_no_document_picker)
    }
  }

  // Outlives the settings screen, which may be recreated while an export runs
  @volatile var isRunning: Boolean = false

  // A Future never completes on a fatal error such as OOM, the user would wait for a result forever
  def writeExport(context: Context, target: Uri): Unit = try {
    isRunning = true
    val export = WalletStateExport.encrypt(collect(context), LNParams.secret.seed).toArray
    // The target may be an existing file the user chose to overwrite: it is only removed once we started to replace it
    val resolver = context.getContentResolver
    val stream = resolver.openOutputStream(target, "wt")
    // A provider may commit on close, so a failing close means a broken document too
    try { stream.write(export); stream.close } catch {
      case error: Throwable =>
        Try(stream.close)
        Try(DocumentsContract.deleteDocument(resolver, target))
        throw error
    }
  } catch {
    case error: Throwable => throw if (NonFatal(error)) error else new RuntimeException(error)
  } finally {
    isRunning = false
  }

  // One export at a time. DatabaseSnapshot also serializes and cleans its own work dir per copy.
  def collect(context: Context): Map[String, ByteVector] = synchronized {
    Map(
      WalletApp.dbFileNameMisc -> DatabaseSnapshot.take(context, WalletApp.extDataBag.db, WalletApp.dbFileNameMisc)(dropSecret),
      WalletApp.dbFileNameEssential -> DatabaseSnapshot.take(context, LNParams.cm.chanBag.db, WalletApp.dbFileNameEssential)(_ => ()),
      "meta.json" -> ByteVector.view(meta.prettyPrint getBytes "UTF-8")
    )
  }

  private[valet] def dropSecret(database: SQLiteDatabase): Unit =
    for (label <- List(SQLiteData.LABEL_FORMAT, SQLiteData.LABEL_SECRET_ENCRYPTION))
      database.execSQL(DataTable.killSql, Array[AnyRef](label))

  private def meta: JsObject = {
    val utc = new SimpleDateFormat("yyyy-MM-dd'T'HH:mm:ss'Z'", Locale.US)
    utc.setTimeZone(TimeZone getTimeZone "UTC")

    val prefs = WalletApp.app.prefs.getAll.asScala.toMap.map {
      case (key, values: java.util.Set[_]) => key -> JsArray(values.asScala.toVector.map(value => JsString(value.toString)))
      case (key, value) => key -> JsString(String valueOf value)
    }

    JsObject(
      "app_version" -> JsString(s"${BuildConfig.VERSION_NAME}-${BuildConfig.VERSION_CODE}"),
      "flavor" -> JsString(BuildConfig.FLAVOR),
      "network" -> JsString(LocalBackup getNetwork LNParams.chainHash),
      "chain_hash" -> JsString(LNParams.chainHash.toHex),
      "created_at" -> JsString(utc format new Date),
      "android_sdk" -> JsNumber(Build.VERSION.SDK_INT),
      "device" -> JsString(s"${Build.MANUFACTURER} ${Build.MODEL}"),
      "prefs" -> JsObject(prefs)
    )
  }
}
