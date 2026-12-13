package spec

import java.io.{ByteArrayOutputStream, InputStream}
import java.net.ServerSocket
import java.nio.charset.StandardCharsets
import scala.util.Try

/** A local server that answers every request with `statusLine` (as "HTTP/1.1 599 ", its reason phrase empty, as
  * OkHttp reports every HTTP/2 response) and an empty body, on a connection it then closes. */
class StatusLineServer(statusLine: String) {
  private val server = new ServerSocket(0)

  val port: Int = server.getLocalPort

  private val thread = new Thread(() => {
    while (!server.isClosed) {
      Try(server.accept()).foreach { socket =>
        Try {
          readHead(socket.getInputStream)
          val out = socket.getOutputStream
          out.write((statusLine + "\r\nContent-Length: 0\r\nConnection: close\r\n\r\n").getBytes(StandardCharsets.US_ASCII))
          out.flush()
        }
        Try(socket.close())
      }
    }
  })
  thread.setDaemon(true)
  thread.start()

  def close(): Unit = Try(server.close())

  private def readHead(in: InputStream): Unit = {
    val buffer = new ByteArrayOutputStream
    var last4 = 0
    var b = in.read()
    while (b != -1 && last4 != 0x0d0a0d0a) {
      buffer.write(b)
      last4 = (last4 << 8) | b
      if (last4 != 0x0d0a0d0a) b = in.read()
    }
  }
}
