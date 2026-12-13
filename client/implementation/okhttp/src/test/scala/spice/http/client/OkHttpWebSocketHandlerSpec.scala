package spice.http.client

import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec
import spice.http.ConnectionStatus
import spice.net.URL

import java.net.{InetAddress, InetSocketAddress, ServerSocket, Socket}
import java.nio.charset.StandardCharsets.UTF_8
import java.security.MessageDigest
import java.util.Base64
import java.util.concurrent.{CountDownLatch, TimeUnit}
import scala.concurrent.duration.*

/** An app's handler throwing an Error (an AssertionError) as a message arrives fails that socket, as an Exception does:
  * OkHttp runs the handler on its own thread and kept only Exceptions there, so the Error went on up that thread, and
  * on Android it ended the process. */
class OkHttpWebSocketHandlerSpec extends AnyWordSpec with Matchers {
  moduload.Moduload.load()

  private def headers(socket: Socket): List[String] = {
    val reader = new java.io.BufferedReader(new java.io.InputStreamReader(socket.getInputStream, UTF_8))
    Iterator.continually(reader.readLine()).takeWhile(line => line != null && line.nonEmpty).toList
  }

  // a server that opens the socket, sends the text "hi" in one unmasked frame, and holds the connection until it is closed
  private def server(test: Int => Unit): Unit = {
    val listener = new ServerSocket()
    listener.bind(new InetSocketAddress(InetAddress.getByName("127.0.0.1"), 0))
    val worker = new Thread(() => {
      try {
        val socket = listener.accept()
        socket.setSoTimeout(30000)
        try {
          val key = headers(socket).find(_.toLowerCase.startsWith("sec-websocket-key:")).get.split(":", 2)(1).trim
          val accept = Base64.getEncoder.encodeToString(MessageDigest.getInstance("SHA-1")
            .digest((key + "258EAFA5-E914-47DA-95CA-C5AB0DC85B11").getBytes(UTF_8)))
          val out = socket.getOutputStream
          out.write(s"HTTP/1.1 101 Switching Protocols\r\nConnection: Upgrade\r\nUpgrade: websocket\r\nSec-WebSocket-Accept: $accept\r\n\r\n"
            .getBytes(UTF_8))
          out.write(Array[Byte](0x81.toByte, 2, 'h'.toByte, 'i'.toByte))
          out.flush()
          while (socket.getInputStream.read() != -1) ()
        } finally socket.close()
      } catch { case _: java.io.IOException => () }
    }, "spice-ws-handler-test")
    worker.setDaemon(true)
    worker.start()
    try test(listener.getLocalPort) finally { listener.close(); worker.join(31000) }
  }

  "a WebSocket whose message handler throws an Error" should {
    "fail that socket, its error told and its status closed, rather than throw on OkHttp's thread" in {
      server { port =>
        val client = new okhttp3.OkHttpClient.Builder().build()
        val socket = new OkHttpWebSocket(URL.parse(s"ws://127.0.0.1:$port/"), client)
        val failed = new CountDownLatch(1)
        socket.error.attach(_ => failed.countDown())
        socket.receive.text.attach(_ => throw new AssertionError("assertion failed"))
        try {
          socket.connect().timeout(30.seconds).sync()
          failed.await(30, TimeUnit.SECONDS) shouldBe true
          // (the error is told before the status changes, in the same call: waited for, not raced)
          val until = System.nanoTime() + 30L * 1000000000L
          while (socket.status() != ConnectionStatus.Closed && System.nanoTime() < until) Thread.`yield`()
          socket.status() shouldBe ConnectionStatus.Closed
        } finally { socket.disconnect(); client.dispatcher.executorService.shutdown(); client.connectionPool.evictAll() }
      }
    }
  }
}
