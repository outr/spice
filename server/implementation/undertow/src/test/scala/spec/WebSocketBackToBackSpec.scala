package spec

import rapid.*
import org.scalatest.concurrent.Eventually.*
import org.scalatest.matchers.should.Matchers
import org.scalatest.time.{Seconds, Span}
import org.scalatest.wordspec.AnyWordSpec
import spice.http.client.HttpClient
import spice.http.{ConnectionStatus, HttpExchange, WebSocket, WebSocketListener}
import spice.http.server.StaticHttpServer
import spice.http.server.config.HttpServerListener
import spice.http.server.dsl.*
import spice.http.server.dsl.given
import spice.http.server.handler.{HttpHandler, WebSocketHandler}
import spice.net.*

import java.util.concurrent.ConcurrentLinkedQueue
import scala.jdk.CollectionConverters.*

/**
 * Frames sent one straight after another, each long enough to be still in flight when the next is sent, all arrive,
 * whole and in order: the JDK's client takes one send at a time, and a frame sent while another was being written
 * was lost (Voidcraft's 2.3 MB pasted image, its chunks of a million characters).
 */
class WebSocketBackToBackSpec extends AnyWordSpec with Matchers {
  private val received = new ConcurrentLinkedQueue[String]
  private val frames: List[String] = (0 until 24).toList.map(i => s"$i:" + ("x" * 1_000_000))

  "A WebSocket client" should {
    def serverPort: Int = server.config.listeners().head.port.getOrElse(0)

    "start the server" in {
      server.config.clearListeners().addListeners(HttpServerListener(port = None))
      server.start().map(_ => succeed).sync()
    }
    "send frames of a million characters back to back, every one arriving in order" in {
      val ws: WebSocket = HttpClient.url(url"ws://localhost/frames".withPort(serverPort)).webSocket()
      ws.connect().sync() should be(ConnectionStatus.Open)
      frames.foreach(frame => ws.send.text @= frame)
      eventually(timeout(Span(60, Seconds))) {
        received.size should be(frames.size)
      }
      received.asScala.toList.map(_.takeWhile(_ != ':')) should be(frames.indices.map(_.toString).toList)
      received.asScala.toList should be(frames)
      ws.status() should be(ConnectionStatus.Open)
      ws.disconnect()
      succeed
    }
    "stop the server" in {
      server.dispose().map(_ => succeed).sync()
    }
  }

  object server extends StaticHttpServer {
    override protected val handler: HttpHandler = filters(
      "frames" / FramesHandler
    )
  }

  object FramesHandler extends WebSocketHandler {
    override def connect(exchange: HttpExchange, listener: WebSocketListener): Task[Unit] = {
      listener.receive.text.attach(text => received.add(text))
      Task.unit
    }
  }
}
