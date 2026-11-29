package spec

import fabric.*
import fabric.io.JsonParser
import fabric.rw.*
import org.scalatest.BeforeAndAfterAll
import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec
import rapid.*
import spice.http.*
import spice.http.client.intercept.Interceptor
import spice.http.client.{HttpClient, StreamingHttpFailedException}
import spice.http.content.*
import spice.net.*

import java.net.ServerSocket
import java.nio.charset.StandardCharsets
import java.nio.file.Files
import java.util.concurrent.atomic.AtomicInteger
import scala.concurrent.duration.*
import scala.util.Try

class CurlHttpClientSpec extends AnyWordSpec with Matchers with BeforeAndAfterAll {
  private lazy val server = new TestServer

  override protected def afterAll(): Unit = server.close()

  private def client(path: String): HttpClient = HttpClient.timeout(10.seconds).url(URL.parse(server.url(path)))

  /** What the echo server saw of a request sent by `c`. */
  private def echo(c: HttpClient): Json = {
    val response = c.noFailOnHttpStatus.send().sync()
    response.status should be(HttpStatus.OK)
    JsonParser(response.content.get.asString.sync())
  }

  private def header(json: Json, name: String): Option[String] = json("headers").get(name).map(_.asString)

  private class CountingInterceptor extends Interceptor {
    val attempts = new AtomicInteger(0)

    override def before(request: HttpRequest): Task[HttpRequest] = Task {
      attempts.incrementAndGet()
      request
    }

    override def after(request: HttpRequest, result: Try[HttpResponse]): Task[Try[HttpResponse]] = Task.pure(result)
  }

  "CurlHttpClient" should {
    "be the default implementation, found without being named" in {
      // by name: a reference to it here would link it in whether or not the manager finds it
      HttpClient.implementation.getClass.getName should be("spice.http.client.CurlHttpClientImplementation$")
    }
    "GET with the default User-Agent and its own headers" in {
      val json = echo(client("/echo").header("X-Test", "one").header(Headers.Request.`Accept`("text/plain")))
      json("method").asString should be("GET")
      header(json, "x-test") should be(Some("one"))
      header(json, "accept") should be(Some("text/plain"))
      header(json, "user-agent") should be(Some("Spice-HttpClient"))
      header(json, "content-length") should be(None)
      header(json, "content-type") should be(None)
    }
    "send a header with several values" in {
      val json = echo(client("/echo").header("X-Many", "a", replace = false).header("X-Many", "b", replace = false))
      header(json, "x-many") should be(Some("a, b"))
    }
    "read the response's status, headers and text" in {
      val response = client("/echo").send().sync()
      response.status should be(HttpStatus.OK)
      response.headers.first(Headers.`Content-Type`) should be(Some("application/json"))
      response.content.get shouldBe a[StringContent]
      response.content.get.contentType should be(ContentType.`application/json`)
    }
    "POST a string with its length and type" in {
      val body = "héllo, wörld"
      val json = echo(client("/echo").content(Content.string(body, ContentType.`text/plain`)))
      json("method").asString should be("POST")
      json("body").asString should be(body)
      header(json, "content-length") should be(Some(body.getBytes(StandardCharsets.UTF_8).length.toString))
      header(json, "content-type") should be(Some("text/plain"))
      header(json, "transfer-encoding") should be(None)
      header(json, "expect") should be(None)
    }
    "POST JSON and read a case class back" in {
      val result = client("/echo").restful[Placeholder, Json](Placeholder(1, 2, "fabric", completed = true)).sync()
      result("method").asString should be("POST")
      JsonParser(result("body").asString).as[Placeholder] should be(Placeholder(1, 2, "fabric", completed = true))
      result("headers")("content-type").asString should be("application/json")
    }
    "POST bytes as they are" in {
      val bytes = (0 until 256).map(_.toByte).toArray
      val response = client("/echo").content(Content.bytes(bytes, ContentType.`application/octet-stream`)).send().sync()
      val json = JsonParser(response.content.get.asString.sync())
      header(json, "content-length") should be(Some("256"))
      header(json, "content-type") should be(Some("application/octet-stream"))
    }
    "POST a large body" in {
      val body = "x" * (3 * 1024 * 1024)
      val json = echo(client("/echo").content(Content.string(body, ContentType.`text/plain`)))
      json("body").asString.length should be(body.length)
      header(json, "expect") should be(None)
    }
    "send Content-Length: 0 on a POST with no content, and no type" in {
      val json = echo(client("/echo").post)
      json("method").asString should be("POST")
      header(json, "content-length") should be(Some("0"))
      header(json, "content-type") should be(None)
    }
    "send no Content-Length on a GET, HEAD, DELETE or OPTIONS with no content" in {
      List(HttpMethod.Get, HttpMethod.Delete, HttpMethod.Options).foreach { method =>
        val json = echo(client("/echo").method(method))
        json("method").asString should be(method.value)
        header(json, "content-length") should be(None)
        header(json, "transfer-encoding") should be(None)
      }
      val head = client("/echo").method(HttpMethod.Head).send().sync()
      head.status should be(HttpStatus.OK)
      head.content should be(None)
      server.methods.last should be("HEAD")
    }
    "send PUT and PATCH with their bodies" in {
      List(HttpMethod.Put, HttpMethod.Patch).foreach { method =>
        val json = echo(client("/echo").method(method).content(Content.string("abc", ContentType.`text/plain`)))
        json("method").asString should be(method.value)
        json("body").asString should be("abc")
        header(json, "content-length") should be(Some("3"))
      }
      val empty = echo(client("/echo").method(HttpMethod.Put))
      header(empty, "content-length") should be(Some("0"))
    }
    "send a form as multipart, with a file" in {
      val file = Files.createTempFile("spice-curl", ".txt")
      try {
        Files.write(file, "file contents".getBytes(StandardCharsets.UTF_8))
        val form = FormDataContent
          .withString("name", "spice")
          .withFile("upload", "notes.txt", file.toFile, Headers.empty.withHeader(Headers.`Content-Type`(ContentType.`text/plain`)))
        val json = echo(client("/echo").content(form))
        json("method").asString should be("POST")
        header(json, "content-type").get should startWith("multipart/form-data; boundary=")
        val body = json("body").asString
        body should include("name=\"name\"")
        body should include("spice")
        body should include("filename=\"notes.txt\"")
        body should include("Content-Type: text/plain")
        body should include("file contents")
      } finally {
        Files.deleteIfExists(file)
        ()
      }
    }
    "read a binary response as its bytes" in {
      val response = client("/bytes").send().sync()
      val content = response.content.get.asInstanceOf[BytesContent]
      content.contentType should be(ContentType.`application/octet-stream`)
      content.value.toList should be((0 until 256).map(_.toByte).toList)
    }
    "return a failing status as a response, or fail on it" in {
      val response = client("/missing").noFailOnHttpStatus.send().sync()
      response.status should be(HttpStatus.NotFound)
      response.content.get.asString.sync() should be("missing")
      a[Throwable] should be thrownBy client("/missing").call[Json].sync()
    }
    "follow a redirect by default, and return it as it is when told not to" in {
      val held = client("/redirect").noFollowRedirects.noFailOnHttpStatus.send().sync()
      held.status.code should be(302)
      held.headers.first(Headers.Response.`Location`) should be(Some("/echo"))
      val followed = client("/redirect").send().sync()
      followed.status should be(HttpStatus.OK)
      JsonParser(followed.content.get.asString.sync())("path").asString should be("/echo")
    }
    "keep the session's cookies" in {
      val session = client("/cookie").session(spice.http.client.Session())
      session.send().sync().cookies.map(_.name) should be(List("flavor"))
      val json = JsonParser(session.url(URL.parse(server.url("/echo"))).send().sync().content.get.asString.sync())
      header(json, "cookie") should be(Some("flavor=oatmeal"))
    }
    "run many requests at once" in {
      val fibers = (1 to 50).toList.map { i =>
        client("/echo").header("X-Index", i.toString).send().map(r => JsonParser(r.content.get.asString.sync())).start()
      }
      val results = fibers.map(_.join.sync())
      results.map(j => header(j, "x-index").get.toInt) should be((1 to 50).toList)
    }
    "time out a request the server does not answer in time" in {
      val start = System.currentTimeMillis()
      val result = HttpClient.timeout(1.second).retryManager(spice.http.client.RetryManager.none)
        .url(URL.parse(server.url("/slow"))).sendTry().sync()
      result.isFailure should be(true)
      result.failed.get shouldBe a[java.net.SocketTimeoutException]
      (System.currentTimeMillis() - start) should be < 2900L
    }
    "send a POST that timed out only once, and a GET again" in {
      val before = server.methods.size
      val post = HttpClient.timeout(1.second).url(URL.parse(server.url("/slow"))).post
        .content(Content.string("{}", ContentType.`application/json`)).sendTry().sync()
      post.isFailure should be(true)
      server.methods.drop(before) should be(List("POST"))
      val middle = server.methods.size
      val get = HttpClient.timeout(1.second).url(URL.parse(server.url("/slow"))).get.sendTry().sync()
      get.isFailure should be(true)
      server.methods.drop(middle) should be(List("GET", "GET", "GET"))
    }
    "try a POST that cannot connect again" in {
      val closed = new ServerSocket(0)
      val port = closed.getLocalPort
      closed.close()
      val counter = new CountingInterceptor
      val result = HttpClient.timeout(1.second).interceptor(counter).url(URL.parse(s"http://127.0.0.1:$port/post")).post
        .content(Content.string("{}", ContentType.`application/json`)).sendTry().sync()
      result.isFailure should be(true)
      result.failed.get shouldBe a[java.net.ConnectException]
      counter.attempts.get() should be(3)
    }
    "fail on an unknown host" in {
      val result = HttpClient.retryManager(spice.http.client.RetryManager.none)
        .url(URL.parse("http://spice-curl-test.invalid/")).sendTry().sync()
      result.failed.get shouldBe a[java.net.UnknownHostException]
    }
    "stream lines as they arrive" in {
      val start = System.currentTimeMillis()
      val lines = client("/stream?n=10").streamLines().sync().toList.sync()
      lines.filter(_.nonEmpty) should be((0 until 10).map(i => s"data: line $i").toList)
      (System.currentTimeMillis() - start) should be >= 900L
    }
    "give a stream's headers with its handle" in {
      val handle = client("/stream?n=3").streamLinesHandle().sync()
      handle.responseHeaders.sync().first(Headers.`Content-Type`) should be(Some("text/event-stream"))
      handle.stream.toList.sync().count(_.nonEmpty) should be(3)
    }
    "cancel an in-flight streaming request" in {
      val before = server.streamWriteFailures
      val test = for {
        handle <- client("/stream?n=100").streamLinesHandle()
        start = System.currentTimeMillis()
        consumed <- handle.stream.count.start
        _ <- Task.sleep(1.second)
        _ <- handle.cancel
        lineCount <- consumed.join
      } yield {
        (System.currentTimeMillis() - start) should be < 6000L
        lineCount should be < 100
      }
      test.sync()
      val deadline = System.currentTimeMillis() + 5000L
      while (server.streamWriteFailures == before && System.currentTimeMillis() < deadline) Thread.sleep(50L)
      server.streamWriteFailures should be > before
    }
    "raise a failing status on a stream" in {
      val failure = client("/missing").streamLinesHandle().attempt.sync().failed.get
      failure shouldBe a[StreamingHttpFailedException]
      val e = failure.asInstanceOf[StreamingHttpFailedException]
      e.status should be(404)
      e.body should be("missing")
    }
    "time out a stream that goes quiet" in {
      val result = HttpClient.timeout(9.seconds).streamingTimeout(1.second).url(URL.parse(server.url("/slow")))
        .streamLinesHandle().attempt.sync()
      result.failed.get shouldBe a[java.net.SocketTimeoutException]
    }
  }

  case class Placeholder(userId: Int, id: Int, title: String, completed: Boolean)

  object Placeholder {
    given rw: RW[Placeholder] = RW.gen
  }
}
