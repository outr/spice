package spec

import moduload.Moduload
import org.scalatest.BeforeAndAfterAll
import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec
import spice.http.*
import spice.http.client.HttpClient
import spice.net.*

import scala.concurrent.duration.*

/** A status spice has no name for, given with no reason phrase (as every HTTP/2 response is, through OkHttp), is the
  * response's status, named "HTTP <code>": it once threw on the client's own thread, which ended an Android app. */
class OkHttpStatusSpec extends AnyWordSpec with Matchers with BeforeAndAfterAll {
  private lazy val unknown = new StatusLineServer("HTTP/1.1 599 ")
  private lazy val cloudflare = new StatusLineServer("HTTP/1.1 522 ")

  override protected def beforeAll(): Unit = Moduload.load()

  override protected def afterAll(): Unit = {
    unknown.close()
    cloudflare.close()
  }

  private def status(port: Int): HttpStatus = HttpClient
    .timeout(10.seconds)
    .url(URL.parse(s"http://127.0.0.1:$port/status"))
    .noFailOnHttpStatus
    .send()
    .sync()
    .status

  "a response with no reason phrase" should {
    "give a code spice has no name for as \"HTTP <code>\"" in {
      val s = status(unknown.port)
      s.code shouldBe 599
      s.message shouldBe "HTTP 599"
    }
    "give a code spice names (Cloudflare's 522) its name" in {
      status(cloudflare.port) shouldBe HttpStatus.ConnectionTimedOut
      status(cloudflare.port).message shouldBe "Connection Timed Out"
    }
  }
}
