package spec

import org.scalatest.BeforeAndAfterAll
import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec
import spice.http.*
import spice.http.client.{HttpClient, RetryManager}
import spice.net.*

import scala.concurrent.duration.*

/** HTTPS to a local server (OpenSSL with a self-signed certificate): the client verifies a certificate by default,
  * refusing one no system trusts, and talks TLS to it when told to ignore certificates. */
class CurlTLSSpec extends AnyWordSpec with Matchers with BeforeAndAfterAll {
  private val server = new TlsTestServer

  override def afterAll(): Unit = server.close()

  "CurlHttpClient over HTTPS" should {
    "refuse a certificate no system trusts" in {
      val result = HttpClient.timeout(30.seconds).retryManager(RetryManager.none).url(URL.parse(server.url("/")))
        .sendTry().sync()
      result.isFailure should be(true)
      // CURLE_PEER_FAILED_VERIFICATION
      result.failed.get.getMessage should include("curl error 60")
    }
    "GET over TLS when told to ignore certificates" in {
      val response = HttpClient.timeout(30.seconds).ignoreSSLCertificates.url(URL.parse(server.url("/"))).send().sync()
      response.status should be(HttpStatus.OK)
      response.content.get.asString.sync() should be("hello over tls")
    }
  }
}
