package spec

import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec
import spice.http.*
import spice.http.client.HttpClient
import spice.net.*

import scala.concurrent.duration.*

/** One read-only GET to a public HTTPS server, verified against the system's certificates. */
class CurlTLSSpec extends AnyWordSpec with Matchers {
  "CurlHttpClient over HTTPS" should {
    "GET https://example.com" in {
      val response = HttpClient.timeout(30.seconds).url(url"https://example.com/").send().sync()
      response.status should be(HttpStatus.OK)
      response.content.get.asString.sync() should include("Example Domain")
    }
  }
}
