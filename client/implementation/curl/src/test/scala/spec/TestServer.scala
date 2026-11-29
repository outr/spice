package spec

import fabric.io.JsonFormatter
import fabric.{Json, Str, obj}

import java.io.{ByteArrayOutputStream, InputStream, OutputStream}
import java.net.{ServerSocket, Socket, SocketException}
import java.nio.charset.StandardCharsets
import java.util.Base64
import java.util.concurrent.ConcurrentLinkedQueue
import scala.jdk.CollectionConverters.*
import scala.util.Try

/** A small HTTP/1.1 server on a local port, for the client to talk to: a thread per connection, kept alive between
  * requests. Each request's method is recorded.
  *
  *   - `/echo` answers JSON of the request: its method, path, headers (names lower-cased) and body
  *   - `/redirect` redirects (302) to `/echo`
  *   - `/slow` answers after three seconds
  *   - `/stream?n=` sends `n` lines (default 50), one every 100ms, chunked; a write that fails is counted
  *   - `/missing` answers 404 with a body
  *   - `/bytes` answers every byte value once, as `application/octet-stream`
  *   - `/cookie` sets a cookie, and `/echo` shows the cookies sent back
  *   - `/ws` is a WebSocket that echoes every message, and closes when sent "close"
  */
class TestServer {
  private val server = new ServerSocket(0)
  private val received = new ConcurrentLinkedQueue[String]
  @volatile var streamWriteFailures: Int = 0

  val port: Int = server.getLocalPort

  private val acceptor = new Thread(() => {
    while (!server.isClosed) {
      Try(server.accept()).foreach { socket =>
        socket.setTcpNoDelay(true)
        val handler = new Thread(() => {
          Try(handle(socket))
          Try(socket.close())
          ()
        })
        handler.setDaemon(true)
        handler.start()
      }
    }
  })
  acceptor.setDaemon(true)
  acceptor.start()

  def url(path: String): String = s"http://127.0.0.1:$port$path"

  /** The methods of the requests received so far, in arrival order. */
  def methods: List[String] = received.asScala.toList

  def close(): Unit = Try(server.close())

  private case class Request(method: String, path: String, query: Map[String, String], headers: Map[String, List[String]],
                             body: Array[Byte]) {
    def header(name: String): Option[String] = headers.get(name).flatMap(_.headOption)
  }

  private def handle(socket: Socket): Unit = {
    val in = socket.getInputStream
    val out = socket.getOutputStream
    var open = true
    while (open) {
      readRequest(in) match {
        case None => open = false
        case Some(request) =>
          received.add(request.method)
          open = respond(request, in, out) && !request.header("connection").contains("close")
      }
    }
  }

  private def readRequest(in: InputStream): Option[Request] = {
    val head = readHead(in)
    if (head.isEmpty) None else {
      val lines = head.split("\r\n").toList
      val parts = lines.head.split(" ")
      val (path, query) = parts(1).split("\\?", 2) match {
        case Array(p, q) => p -> q.split("&").toList.map(_.split("=", 2)).collect { case Array(k, v) => k -> v }.toMap
        case Array(p) => p -> Map.empty[String, String]
      }
      val headers = lines.tail.filter(_.contains(':')).map { line =>
        val i = line.indexOf(':')
        line.substring(0, i).trim.toLowerCase -> line.substring(i + 1).trim
      }.groupBy(_._1).map { case (k, v) => k -> v.map(_._2) }
      val length = headers.get("content-length").flatMap(_.headOption).map(_.toInt).getOrElse(0)
      Some(Request(parts(0), path, query, headers, readN(in, length)))
    }
  }

  private def respond(request: Request, in: InputStream, out: OutputStream): Boolean = request.path match {
    case "/echo" =>
      val json = obj(
        "method" -> Str(request.method),
        "path" -> Str(request.path),
        "headers" -> obj(request.headers.toList.map { case (k, v) => k -> Str(v.mkString(", ")) }*),
        "body" -> Str(new String(request.body, StandardCharsets.UTF_8))
      )
      send(out, 200, "OK", List("Content-Type" -> "application/json"), JsonFormatter.Compact(json).getBytes("UTF-8"),
        request.method == "HEAD")
    case "/redirect" => send(out, 302, "Found", List("Location" -> "/echo"), Array.emptyByteArray)
    case "/slow" =>
      Thread.sleep(3000L)
      send(out, 200, "OK", Nil, Array.emptyByteArray)
    case "/missing" => send(out, 404, "Not Found", List("Content-Type" -> "text/plain"), "missing".getBytes("UTF-8"))
    case "/bytes" =>
      send(out, 200, "OK", List("Content-Type" -> "application/octet-stream"), (0 until 256).map(_.toByte).toArray)
    case "/cookie" =>
      send(out, 200, "OK", List("Set-Cookie" -> "flavor=oatmeal; Path=/", "Content-Type" -> "text/plain"),
        "set".getBytes("UTF-8"))
    case "/stream" =>
      val n = request.query.get("n").map(_.toInt).getOrElse(50)
      out.write("HTTP/1.1 200 OK\r\nContent-Type: text/event-stream\r\nTransfer-Encoding: chunked\r\n\r\n".getBytes("UTF-8"))
      out.flush()
      var i = 0
      var failed = false
      while (i < n && !failed) {
        val line = s"data: line $i\n"
        try {
          out.write(s"${Integer.toHexString(line.length)}\r\n$line\r\n".getBytes("UTF-8"))
          out.flush()
          Thread.sleep(100L)
        } catch {
          case _: Throwable =>
            streamWriteFailures += 1
            failed = true
        }
        i += 1
      }
      if (!failed) {
        out.write("0\r\n\r\n".getBytes("UTF-8"))
        out.flush()
      }
      false
    case "/ws" =>
      webSocket(request, in, out)
      false
    case _ => send(out, 404, "Not Found", Nil, Array.emptyByteArray)
  }

  private def send(out: OutputStream, code: Int, message: String, headers: List[(String, String)], body: Array[Byte],
                   head: Boolean = false): Boolean = {
    val lines = s"HTTP/1.1 $code $message" :: (headers :+ ("Content-Length" -> body.length.toString)).map {
      case (k, v) => s"$k: $v"
    }
    out.write((lines.mkString("\r\n") + "\r\n\r\n").getBytes(StandardCharsets.ISO_8859_1))
    if (!head) out.write(body)
    out.flush()
    true
  }

  private def webSocket(request: Request, in: InputStream, out: OutputStream): Unit = {
    val key = request.header("sec-websocket-key").getOrElse("")
    val accept = Base64.getEncoder.encodeToString(Sha1(s"${key}258EAFA5-E914-47DA-95CA-C5AB0DC85B11".getBytes("UTF-8")))
    val extra = request.header("x-greeting").map(g => s"X-Greeting: $g\r\n").getOrElse("")
    out.write(("HTTP/1.1 101 Switching Protocols\r\nUpgrade: websocket\r\nConnection: Upgrade\r\n" +
      s"Sec-WebSocket-Accept: $accept\r\n$extra\r\n").getBytes("UTF-8"))
    out.flush()
    var open = true
    val message = new ByteArrayOutputStream
    var messageOpcode = 0
    while (open) {
      val b0 = in.read()
      if (b0 < 0) open = false else {
        val fin = (b0 & 0x80) != 0
        val opcode = b0 & 0x0f
        val b1 = in.read()
        var length = (b1 & 0x7f).toLong
        if (length == 126) length = ((in.read() << 8) | in.read()).toLong
        else if (length == 127) length = (0 until 8).foldLeft(0L)((l, _) => (l << 8) | in.read())
        val mask = readN(in, 4)
        val payload = readN(in, length.toInt)
        var i = 0
        while (i < payload.length) {
          payload(i) = (payload(i) ^ mask(i % 4)).toByte
          i += 1
        }
        opcode match {
          case 0x8 =>
            frame(out, 0x8, payload)
            open = false
          case 0x9 => frame(out, 0xA, payload)
          case 0xA => ()
          case _ =>
            if (opcode != 0) messageOpcode = opcode
            message.write(payload)
            if (fin) {
              val bytes = message.toByteArray
              message.reset()
              if (messageOpcode == 1 && new String(bytes, "UTF-8") == "close") {
                frame(out, 0x8, Array((1000 >> 8).toByte, 1000.toByte))
              } else {
                frame(out, messageOpcode, bytes)
              }
            }
        }
      }
    }
  }

  private def frame(out: OutputStream, opcode: Int, payload: Array[Byte]): Unit = {
    out.write(0x80 | opcode)
    if (payload.length < 126) {
      out.write(payload.length)
    } else if (payload.length < 65536) {
      out.write(126)
      out.write(payload.length >> 8)
      out.write(payload.length & 0xff)
    } else {
      out.write(127)
      (7 to 0 by -1).foreach(i => out.write(((payload.length.toLong >> (i * 8)) & 0xff).toInt))
    }
    out.write(payload)
    out.flush()
  }

  private def readN(in: InputStream, n: Int): Array[Byte] = {
    val bytes = new Array[Byte](n)
    var read = 0
    while (read < n) {
      val r = in.read(bytes, read, n - read)
      if (r < 0) throw new SocketException("Closed mid-read")
      read += r
    }
    bytes
  }

  private def readHead(in: InputStream): String = {
    val buffer = new ByteArrayOutputStream
    var last4 = 0
    var b = in.read()
    while (b != -1 && last4 != 0x0d0a0d0a) {
      buffer.write(b)
      last4 = (last4 << 8) | b
      if (last4 != 0x0d0a0d0a) b = in.read()
    }
    new String(buffer.toByteArray, StandardCharsets.ISO_8859_1).trim
  }
}
