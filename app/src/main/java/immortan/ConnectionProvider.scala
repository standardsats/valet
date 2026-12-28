package immortan

import okhttp3.{Dns, OkHttpClient, Request, ResponseBody}
import java.io.InterruptedIOException
import java.net.{InetAddress, InetSocketAddress, Socket, UnknownHostException}
import java.util.concurrent.TimeUnit
import immortan.crypto.Tools


trait ConnectionProvider {
  def proxyAddress: Option[InetSocketAddress]

  def okHttpClient: OkHttpClient

  def usesProxy: Boolean = proxyAddress.isDefined

  def getSocket: Socket

  def doWhenReady(action: => Unit): Unit

  def notifyAppAvailable: Unit = Tools.none

  def close: Unit = Tools.none

  def get(url: String): ResponseBody = {
    val request = (new Request.Builder).url(url).get
    okHttpClient.newCall(request.build).execute.body
  }
}

// Repeats a failed lookup and never a request, which may be an LNURL callback that must not be sent twice.
// Android remembers a failed lookup for 2 seconds, a sooner attempt would only get the same failure back.
class RetryingDns(dns: Dns = Dns.SYSTEM, attempts: Int = 3, delayMillis: Long = 2500L) extends Dns {
  override def lookup(hostname: String): java.util.List[InetAddress] = lookup(hostname, attempts)

  private def lookup(hostname: String, attemptsLeft: Int): java.util.List[InetAddress] = {
    val result = try Right(dns lookup hostname) catch { case error: UnknownHostException => Left(error) }

    result match {
      case Right(addresses) => addresses
      case Left(error) if attemptsLeft < 2 => throw error
      case Left(error) =>
        try Thread.sleep(delayMillis) catch {
          case _: InterruptedException =>
            // User has cancelled a request, this cause tells UI to not show an error
            Thread.currentThread.interrupt
            throw new UnknownHostException(error.getMessage).initCause(new InterruptedIOException)
        }

        lookup(hostname, attemptsLeft - 1)
    }
  }
}

class ClearnetConnectionProvider extends ConnectionProvider {
  override val okHttpClient: OkHttpClient = (new OkHttpClient.Builder).dns(new RetryingDns).connectTimeout(15, TimeUnit.SECONDS).build

  override val proxyAddress: Option[InetSocketAddress] = Option.empty

  def doWhenReady(action: => Unit): Unit = action

  override def getSocket: Socket = new Socket
}
