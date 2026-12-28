package immortan

import java.io.InterruptedIOException
import java.net.{InetAddress, ServerSocket, UnknownHostException}
import java.util.Collections
import java.util.concurrent.atomic.AtomicInteger

import immortan.utils.Rx
import okhttp3.{Dns, OkHttpClient, Request}
import org.junit.Assert._
import org.junit.Test

import scala.io.Source
import scala.util.Try

class RetryingDnsSpec {
  private val addresses = Collections.singletonList(InetAddress.getByAddress(Array[Byte](127, 0, 0, 1)))

  class FlakyDns(failures: Int) extends Dns {
    val calls = new AtomicInteger(0)
    override def lookup(hostname: String): java.util.List[InetAddress] =
      if (calls.incrementAndGet <= failures) throw new UnknownHostException(hostname) else addresses
  }

  @Test
  def repeatsFailedLookup(): Unit = {
    val flaky = new FlakyDns(failures = 2)
    assertEquals(addresses, new RetryingDns(flaky, attempts = 3, delayMillis = 1L).lookup("vendor.test"))
    assertEquals(3, flaky.calls.get)
  }

  @Test
  def looksUpOnceWhenItWorks(): Unit = {
    val flaky = new FlakyDns(failures = 0)
    assertEquals(addresses, new RetryingDns(flaky, attempts = 3, delayMillis = 60000L).lookup("vendor.test"))
    assertEquals(1, flaky.calls.get)
  }

  @Test
  def reportsLastFailure(): Unit = {
    val flaky = new FlakyDns(failures = Int.MaxValue)
    val result = Try(new RetryingDns(flaky, attempts = 3, delayMillis = 1L).lookup("vendor.test"))
    assertTrue(result.failed.get.isInstanceOf[UnknownHostException])
    assertEquals("vendor.test", result.failed.get.getMessage)
    assertEquals(3, flaky.calls.get)
  }

  @Test
  def otherFailuresAreNotRepeated(): Unit = {
    val calls = new AtomicInteger(0)
    val broken = new Dns { override def lookup(hostname: String): java.util.List[InetAddress] = { calls.incrementAndGet; throw new SecurityException } }
    assertTrue(Try(new RetryingDns(broken, attempts = 3, delayMillis = 1L).lookup("vendor.test")).failed.get.isInstanceOf[SecurityException])
    assertEquals(1, calls.get)
  }

  @Test
  def waitsOutAndroidNegativeCacheByDefault(): Unit = {
    // First attempt fails, second one is only made once a remembered failure has expired on Android
    val flaky = new FlakyDns(failures = 1)
    val started = System.nanoTime
    new RetryingDns(flaky).lookup("vendor.test")
    assertTrue((System.nanoTime - started) / 1000000L > 2000L)
  }

  @Test
  def clearnetProviderRepeatsLookups(): Unit =
    assertTrue(new ClearnetConnectionProvider().okHttpClient.dns.isInstanceOf[RetryingDns])

  @Test
  def requestIsSentOnceAfterRepeatedLookup(): Unit = {
    val server = new ServerSocket(0, 10, InetAddress.getByAddress(Array[Byte](127, 0, 0, 1)))
    val requests = new AtomicInteger(0)
    val serving = new Thread(new Runnable {
      override def run(): Unit = Try {
        while (true) {
          val socket = server.accept
          Source.fromInputStream(socket.getInputStream, "UTF-8").getLines.takeWhile(_.nonEmpty).foreach(_ => ())
          requests.incrementAndGet
          socket.getOutputStream.write("HTTP/1.1 200 OK\r\nContent-Length: 2\r\nConnection: close\r\n\r\nok".getBytes("UTF-8"))
          socket.close()
        }
      }
    })
    serving.setDaemon(true)
    serving.start()

    try {
      val flaky = new FlakyDns(failures = 2)
      val client = (new OkHttpClient.Builder).dns(new RetryingDns(flaky, attempts = 3, delayMillis = 1L)).build
      val request = (new Request.Builder).url(s"http://vendor.test:${server.getLocalPort}/callback").get.build
      assertEquals("ok", client.newCall(request).execute.body.string)
      assertEquals(3, flaky.calls.get)
      assertEquals(1, requests.get)
    } finally server.close()
  }

  @Test
  def cancelledWaitIsNotAnErrorToShow(): Unit = {
    @volatile var reported: Option[Throwable] = None
    val flaky = new FlakyDns(failures = Int.MaxValue)
    val client = (new OkHttpClient.Builder).dns(new RetryingDns(flaky, attempts = 3, delayMillis = 60000L)).build
    val request = (new Request.Builder).url("http://vendor.test/callback").get.build

    // Same way LNURL requests are run and cancelled
    val subscription = Rx.ioQueue.map(_ => client.newCall(request).execute).subscribe(_ => fail("No response expected"), error => reported = Some(error))
    while (flaky.calls.get < 1) Thread.sleep(10L)
    Thread.sleep(200L)
    subscription.unsubscribe()

    val deadline = System.currentTimeMillis + 5000L
    while (reported.isEmpty && System.currentTimeMillis < deadline) Thread.sleep(10L)
    // BaseActivity.onFail stays silent on this cause
    assertTrue(reported.exists(_.getCause.isInstanceOf[InterruptedIOException]))
    assertEquals(1, flaky.calls.get)
  }
}
