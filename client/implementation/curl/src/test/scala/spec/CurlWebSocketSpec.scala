package spec

import org.scalatest.BeforeAndAfterAll
import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec
import spice.http.*
import spice.http.client.HttpClient
import spice.net.*

import java.nio.ByteBuffer
import java.util.concurrent.{LinkedBlockingQueue, TimeUnit}
import scala.concurrent.duration.*

class CurlWebSocketSpec extends AnyWordSpec with Matchers with BeforeAndAfterAll {
  private lazy val server = new TestServer

  override protected def afterAll(): Unit = server.close()

  private def socket(): WebSocket = HttpClient.timeout(10.seconds).url(URL.parse(s"ws://127.0.0.1:${server.port}/ws"))
    .header("X-Greeting", "hello").webSocket()

  private def next[T](queue: LinkedBlockingQueue[T]): T =
    Option(queue.poll(10L, TimeUnit.SECONDS)).getOrElse(fail("Nothing received"))

  "CurlWebSocket" should {
    "connect, echo text and binary messages, and close" in {
      val ws = socket()
      val texts = new LinkedBlockingQueue[String]
      val binaries = new LinkedBlockingQueue[Array[Byte]]
      ws.receive.text.attach(t => texts.put(t))
      ws.receive.binary.attach {
        case ByteBufferData(bb) =>
          val bytes = new Array[Byte](bb.remaining())
          bb.get(bytes)
          binaries.put(bytes)
        case _ => ()
      }
      ws.connect().sync() should be(ConnectionStatus.Open)
      ws.status() should be(ConnectionStatus.Open)

      ws.send.text @= "hello"
      next(texts) should be("hello")
      ws.send.text @= "héllo, wörld"
      next(texts) should be("héllo, wörld")

      val bytes = (0 until 256).map(_.toByte).toArray
      ws.send.binary @= ByteBufferData(ByteBuffer.wrap(bytes))
      next(binaries).toList should be(bytes.toList)

      val large = "x" * (3 * 1024 * 1024)
      ws.send.text @= large
      next(texts).length should be(large.length)

      (1 to 100).foreach(i => ws.send.text @= s"message $i")
      (1 to 100).map(_ => next(texts)).toList should be((1 to 100).map(i => s"message $i").toList)

      ws.disconnect()
      val deadline = System.currentTimeMillis() + 5000L
      while (ws.status() != ConnectionStatus.Closed && System.currentTimeMillis() < deadline) Thread.sleep(20L)
      ws.status() should be(ConnectionStatus.Closed)
    }
    "send messages given before it opened once it has" in {
      val ws = socket()
      val texts = new LinkedBlockingQueue[String]
      ws.receive.text.attach(t => texts.put(t))
      ws.send.text @= "early"
      ws.connect().sync() should be(ConnectionStatus.Open)
      next(texts) should be("early")
      ws.disconnect()
    }
    "close when the server closes" in {
      val ws = socket()
      val closed = new LinkedBlockingQueue[ConnectionStatus]
      ws.status.attach(s => if (s == ConnectionStatus.Closed) closed.put(s))
      ws.connect().sync() should be(ConnectionStatus.Open)
      ws.send.text @= "close"
      next(closed) should be(ConnectionStatus.Closed)
    }
    "fail to connect where nothing listens" in {
      val closed = new java.net.ServerSocket(0)
      val port = closed.getLocalPort
      closed.close()
      val ws = HttpClient.timeout(5.seconds).url(URL.parse(s"ws://127.0.0.1:$port/ws")).webSocket()
      ws.connect().attempt.sync().isFailure should be(true)
      ws.status() should be(ConnectionStatus.Closed)
    }
  }
}
