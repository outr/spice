package spec

import rapid.*
import fabric.io.JsonParser
import fabric.rw.*
import moduload.Moduload
import org.scalatest.BeforeAndAfterAll
import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec
import spice.http.*
import spice.http.client.intercept.Interceptor
import spice.http.client.{HttpClient, OkHttpClientImplementation}
import spice.http.content.*
import spice.net.*

import scala.concurrent.duration.*

class OkHttpClientSpec extends AnyWordSpec with Matchers with BeforeAndAfterAll {
  private val server = new LocalHttpServer

  override def afterAll(): Unit = server.close()

  "OkHttpClient" should {
    "load Moduload" in {
      Moduload.load()
    }
    "be the default implementation" in {
      HttpClient.implementation should be(OkHttpClientImplementation)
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
    "follow a redirect" in {
      HttpClient.url(server.url("/redirect")).get.callTry[Placeholder].sync().get.title should be("delectus aut autem")
    }
    "return a redirect as it is when told not to follow it" in {
      val response = HttpClient.url(server.url("/redirect")).noFollowRedirects.noFailOnHttpStatus.send().sync()
      response.status.code should be(302)
      response.headers.first(Headers.Response.`Location`) should be(Some("/todos/1"))
    }
    "send a header" in {
      val response = HttpClient.url(server.url("/headers")).header("X-Spice-Test", "sent").send().sync()
      JsonParser(response.content.get.asString.sync())("headers")("x-spice-test").asString should be("sent")
    }
    "decode a gzipped answer" in {
      // OkHttp asks for gzip on its own and decodes what comes back
      val response = HttpClient.url(server.url("/gzip")).send().sync()
      JsonParser(response.content.get.asString.sync())("gzipped").asBoolean should be(true)
    }
    "cancel an in-flight streaming request" in {
      // A local chunked-transfer server emits one line every 200ms for 50 lines (~10s total).
      // We consume on a fiber, cancel partway through, and assert the stream terminates promptly
      // and the server observes the connection drop — proving Call.cancel() aborted the request.
      val totalLines = 50
      val server = new java.net.ServerSocket(0)
      val port = server.getLocalPort
      @volatile var writeFailedAt: Int = -1
      val serverThread = new Thread(new Runnable {
        override def run(): Unit = {
          try {
            val socket = server.accept()
            val out = socket.getOutputStream
            out.write("HTTP/1.1 200 OK\r\nContent-Type: text/event-stream\r\nTransfer-Encoding: chunked\r\n\r\n".getBytes("UTF-8"))
            out.flush()
            var i = 0
            var failed = false
            while (i < totalLines && !failed) {
              val line = s"data: line $i\n"
              val chunk = s"${Integer.toHexString(line.length)}\r\n$line\r\n"
              try {
                out.write(chunk.getBytes("UTF-8"))
                out.flush()
                Thread.sleep(200L)
              } catch {
                case _: Throwable =>
                  writeFailedAt = i
                  failed = true
              }
              i += 1
            }
            scala.util.Try(socket.close())
          } catch {
            case _: Throwable => // server closed
          }
        }
      })
      serverThread.setDaemon(true)
      serverThread.start()

      val test = for {
        handle <- HttpClient.url(URL.parse(s"http://127.0.0.1:$port/stream")).get.streamLinesHandle()
        start = System.currentTimeMillis()
        consumed <- handle.stream.count.start
        _ <- Task.sleep(1.second)
        _ <- handle.cancel
        lineCount <- consumed.join
      } yield {
        val elapsed = System.currentTimeMillis() - start
        // Natural completion takes ~10s; cancellation must terminate the stream far sooner.
        elapsed should be < 6000L
        // The consumer saw only a fraction of the 50 lines before cancellation.
        lineCount should be < totalLines
      }
      try {
        test.sync()
        // The server sees the dropped connection on a write after it: wait for that, up to a limit against a hang
        val deadline = System.currentTimeMillis() + 10000L
        while (writeFailedAt < 0 && System.currentTimeMillis() < deadline) Thread.sleep(50L)
        writeFailedAt should be >= 0
        writeFailedAt should be < totalLines
      } finally {
        scala.util.Try(server.close())
      }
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
