package spec

import com.sun.net.httpserver.{HttpExchange, HttpServer}
import fabric.*
import fabric.io.{JsonFormatter, JsonParser}

import java.io.ByteArrayOutputStream
import java.net.InetSocketAddress
import java.nio.charset.StandardCharsets
import java.util.concurrent.{CountDownLatch, Executors, TimeUnit}
import java.util.zip.GZIPOutputStream
import scala.jdk.CollectionConverters.*

/** A server on a local port standing in for the public ones the client specs once called (httpbin.org,
  * jsonplaceholder, an image host, a download), so they run the same with or without a network:
  *
  *   - `/user-agent` answers `{"user-agent": ...}` with the request's User-Agent
  *   - `/headers` answers `{"headers": {...}}` with the request's headers, names lower-cased
  *   - `/todos/1` answers jsonplaceholder's first todo
  *   - `/posts` (a POST) answers the JSON it was sent with `id` 101, as jsonplaceholder does
  *   - `/stream/<n>` sends `n` JSON lines, chunked
  *   - `/sse/<n>` sends `n` `data:` lines and `data: [DONE]`, chunked, as `text/event-stream`, holding the rest after
  *     the first until [[release]] is called (or 30 seconds pass, which [[heldTooLong]] then tells)
  *   - `/redirect` redirects (302) to `/todos/1`
  *   - `/gzip` answers `{"gzipped": true}`, gzip-encoded when the request accepts gzip
  *   - `/image.jpg` answers a small JPEG as `image/jpeg`
  *   - `/download.zip` answers 600,000 bytes as `application/zip`
  */
class LocalHttpServer {
  private val server = HttpServer.create(new InetSocketAddress("127.0.0.1", 0), 0)
  private val pool = Executors.newCachedThreadPool { (r: Runnable) =>
    val t = new Thread(r, "local-http-server")
    t.setDaemon(true)
    t
  }

  val port: Int = server.getAddress.getPort

  private val sseGate = new CountDownLatch(1)
  @volatile private var timedOut = false

  /** Lets `/sse` send the lines after its first. */
  def release(): Unit = sseGate.countDown()

  /** Whether `/sse` gave up waiting for [[release]] and sent the rest anyway. */
  def heldTooLong: Boolean = timedOut

  def url(path: String): spice.net.URL = spice.net.URL.parse(s"http://127.0.0.1:$port$path")

  server.setExecutor(pool)
  server.createContext("/", (exchange: HttpExchange) => {
    try handle(exchange) finally exchange.close()
  })
  server.start()

  def close(): Unit = {
    server.stop(0)
    pool.shutdownNow()
  }

  private def handle(exchange: HttpExchange): Unit = {
    val path = exchange.getRequestURI.getPath
    val headers = exchange.getRequestHeaders.asScala.toList.map { case (k, v) => k.toLowerCase -> v.asScala.toList }
    def header(name: String): Option[String] = headers.collectFirst { case (`name`, v :: _) => v }
    path match {
      case "/user-agent" => json(exchange, obj("user-agent" -> str(header("user-agent").getOrElse(""))))
      case "/headers" =>
        json(exchange, obj("headers" -> obj(headers.map { case (k, v) => k -> (str(v.mkString(", ")): Json) }*)))
      case "/todos/1" =>
        json(exchange, obj("userId" -> num(1), "id" -> num(1), "title" -> str("delectus aut autem"),
          "completed" -> bool(false)))
      case "/posts" if exchange.getRequestMethod == "POST" =>
        val body = new String(exchange.getRequestBody.readAllBytes(), StandardCharsets.UTF_8)
        json(exchange, JsonParser(body).merge(obj("id" -> num(101))), status = 201)
      case s if s.startsWith("/stream/") =>
        val n = s.stripPrefix("/stream/").toInt
        exchange.getResponseHeaders.set("Content-Type", "application/json")
        exchange.sendResponseHeaders(200, 0)
        val out = exchange.getResponseBody
        (0 until n).foreach { i =>
          out.write((JsonFormatter.Compact(obj("url" -> str(s"http://127.0.0.1:$port$s"), "id" -> num(i))) + "\n")
            .getBytes(StandardCharsets.UTF_8))
          out.flush()
        }
      case s if s.startsWith("/sse/") =>
        val n = s.stripPrefix("/sse/").toInt
        exchange.getResponseHeaders.set("Content-Type", "text/event-stream")
        exchange.sendResponseHeaders(200, 0)
        val out = exchange.getResponseBody
        (0 until n).foreach { i =>
          if (i == 1 && !sseGate.await(30L, TimeUnit.SECONDS)) timedOut = true
          out.write(s"data: {\"token\": $i}\n\n".getBytes(StandardCharsets.UTF_8))
          out.flush()
        }
        out.write("data: [DONE]\n\n".getBytes(StandardCharsets.UTF_8))
      case "/redirect" =>
        exchange.getResponseHeaders.set("Location", "/todos/1")
        exchange.sendResponseHeaders(302, -1)
      case "/gzip" =>
        val body = JsonFormatter.Compact(obj("gzipped" -> bool(true))).getBytes(StandardCharsets.UTF_8)
        exchange.getResponseHeaders.set("Content-Type", "application/json")
        if (header("accept-encoding").exists(_.contains("gzip"))) {
          val gzipped = new ByteArrayOutputStream
          val gzip = new GZIPOutputStream(gzipped)
          gzip.write(body)
          gzip.close()
          exchange.getResponseHeaders.set("Content-Encoding", "gzip")
          send(exchange, 200, gzipped.toByteArray)
        } else {
          send(exchange, 200, body)
        }
      case "/image.jpg" =>
        exchange.getResponseHeaders.set("Content-Type", "image/jpeg")
        send(exchange, 200, LocalHttpServer.jpeg)
      case "/download.zip" =>
        exchange.getResponseHeaders.set("Content-Type", "application/zip")
        send(exchange, 200, Array.tabulate[Byte](600000)(i => (i % 251).toByte))
      case _ => send(exchange, 404, "not found".getBytes(StandardCharsets.UTF_8))
    }
  }

  private def json(exchange: HttpExchange, value: Json, status: Int = 200): Unit = {
    exchange.getResponseHeaders.set("Content-Type", "application/json; charset=utf-8")
    send(exchange, status, JsonFormatter.Default(value).getBytes(StandardCharsets.UTF_8))
  }

  private def send(exchange: HttpExchange, status: Int, body: Array[Byte]): Unit = {
    exchange.sendResponseHeaders(status, body.length.toLong)
    exchange.getResponseBody.write(body)
  }
}

object LocalHttpServer {
  /** A 4x4 grey JPEG, encoded once. */
  lazy val jpeg: Array[Byte] = {
    val image = new java.awt.image.BufferedImage(4, 4, java.awt.image.BufferedImage.TYPE_INT_RGB)
    val out = new ByteArrayOutputStream
    javax.imageio.ImageIO.write(image, "jpg", out)
    out.toByteArray
  }
}
