package spec

import rapid.*
import fabric.io.JsonParser
import fabric.rw.*
import moduload.Moduload
import org.scalatest.BeforeAndAfterAll
import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec
import spice.http.*
import spice.http.client.{HttpClient, JVMHttpClientImplementation}
import spice.http.client.intercept.Interceptor
import spice.http.content.*
import spice.net.*

import scala.concurrent.duration.*

class JVMHttpClientSpec extends AnyWordSpec with Matchers with BeforeAndAfterAll {
  private val server = new LocalHttpServer

  override def afterAll(): Unit = server.close()

  "JVMHttpClient" should {
    "load Moduload" in {
      Moduload.load()
    }
    "be the default implementation" in {
      HttpClient.implementation should be(JVMHttpClientImplementation)
    }
    "return a redirect as it is when told not to follow it, and follow it by default" in {
      Moduload.load()
      val server = com.sun.net.httpserver.HttpServer.create(new java.net.InetSocketAddress("127.0.0.1", 0), 0)
      server.createContext("/from", exchange => {
        exchange.getResponseHeaders.add("Location", "/to")
        exchange.sendResponseHeaders(302, -1)
        exchange.close()
      })
      server.createContext("/to", exchange => {
        val body = "arrived".getBytes("UTF-8")
        exchange.sendResponseHeaders(200, body.length.toLong)
        exchange.getResponseBody.write(body)
        exchange.close()
      })
      server.start()
      try {
        val from = URL.parse(s"http://127.0.0.1:${server.getAddress.getPort}/from")
        val held = HttpClient.url(from).noFollowRedirects.noFailOnHttpStatus.send().sync()
        held.status.code should be(302)
        held.headers.first(Headers.Response.`Location`) should be(Some("/to"))
        val followed = HttpClient.url(from).noFailOnHttpStatus.send().sync()
        followed.status should be(HttpStatus.OK)
      } finally server.stop(0)
    }
    "GET the user-agent" in {
      val response = HttpClient.url(server.url("/user-agent")).get.send().sync()
      response.status should be(HttpStatus.OK)
      response.content.get.asString.sync() should include("user-agent")
    }
    "call a URL multiple times with a rate limiter" in {
      var calls = 0
      val limiter = Interceptor.rateLimited(1.seconds)

      def callMultiple(counter: Int): Task[Unit] = {
        HttpClient.interceptor(limiter).url(server.url("/user-agent")).get.send().flatMap { response =>
          response.status should be(HttpStatus.OK)
          calls += 1
          if (counter > 0) {
            callMultiple(counter - 1)
          } else {
            Task.unit
          }
        }
      }

      val start = System.currentTimeMillis()
      callMultiple(5).sync()
      calls should be(6)
      // six requests a second apart: the last goes five seconds after the first, and never long after
      val elapsed = System.currentTimeMillis() - start
      elapsed should be >= 4900L
      elapsed should be < 15000L
    }
    "call a URL and get a case class back" in {
      val p = HttpClient.url(server.url("/todos/1")).get.callTry[Placeholder].sync().get
      p.userId should be(1)
      p.id should be(1)
      p.title should be("delectus aut autem")
      p.completed should be(false)
    }
    "restful call to a URL" in {
      val p = HttpClient
        .url(server.url("/posts"))
        .restfulTry[Placeholder, Placeholder](Placeholder(123, 456, "Test YouI", completed = false)).sync().get
      p.userId should be(123)
      p.id should be(101)
      p.title should be("Test YouI")
      p.completed should be(false)
    }
    "stream lines from a URL" in {
      val lines = HttpClient.url(server.url("/stream/5")).get.streamLines().sync().toList.sync().filter(_.nonEmpty)
      lines.size should be(5)
      lines.foreach(line => line should include("url"))
    }
    "send a header" in {
      val response = HttpClient.url(server.url("/headers")).header("X-Spice-Test", "sent").send().sync()
      JsonParser(response.content.get.asString.sync())("headers")("x-spice-test").asString should be("sent")
    }
    "get an answer unencoded, never asking for gzip" in {
      // java.net.http decodes no Content-Encoding, so the client never asks for one
      val response = HttpClient.url(server.url("/gzip")).send().sync()
      response.headers.first(HeaderKey("Content-Encoding")) should be(None)
      JsonParser(response.content.get.asString.sync())("gzipped").asBoolean should be(true)
    }
    "call a URL and get an image back" in {
      val response = HttpClient.url(server.url("/image.jpg")).send().sync()
      response.status should be(HttpStatus.OK)
      response.content.map(_.contentType) should be(Some(ContentType.`image/jpeg`))
      response.content.get.asStream.toList.sync().toArray should be(LocalHttpServer.jpeg)
    }
  }

  case class Placeholder(userId: Int, id: Int, title: String, completed: Boolean)

  object Placeholder {
    given rw: RW[Placeholder] = RW.gen
  }
}
