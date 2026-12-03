package spec

import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec
import rapid.*
import spice.http.client.{HttpClient, HttpClientImplementation, JVMHttpClientImplementation, OkHttpClientImplementation}
import spice.http.server.StaticHttpServer
import spice.http.server.config.HttpServerListener
import spice.http.server.dsl.*
import spice.http.server.dsl.given
import spice.http.server.handler.{HttpHandler, WebSocketHandler}
import spice.http.{ConnectionStatus, HeaderKey, Headers, HttpExchange, WebSocketListener}
import spice.net.*

import java.util.concurrent.ConcurrentLinkedQueue
import scala.jdk.CollectionConverters.*

/** The headers a client is given reach the server on a socket's opening request: a header of the app's own and its
  * User-Agent in place of the client's, through the JDK's client and OkHttp's (each dropped them before 1.10.22). */
class WebSocketHeadersSpec extends AnyWordSpec with Matchers {
  private val opened = new ConcurrentLinkedQueue[Headers]()

  object server extends StaticHttpServer {
    override protected val handler: HttpHandler = filters("headers" / HeadersHandler)
  }

  object HeadersHandler extends WebSocketHandler {
    override def connect(exchange: HttpExchange, listener: WebSocketListener): Task[Unit] = Task {
      opened.add(exchange.request.headers)
      ()
    }
  }

  private def port: Int = server.config.listeners().head.port.getOrElse(0)

  /** The headers the server read as `implementation`'s socket opened with `X-Spice-Test` and a User-Agent of its own. */
  private def openWith(implementation: HttpClientImplementation, name: String): Headers = {
    opened.clear()
    val socket = HttpClient.copy(implementation = implementation)
      .url(url"ws://127.0.0.1/headers".withPort(port))
      .header("X-Spice-Test", name)
      .header("User-Agent", s"SpiceSpec/1.0 ($name)")
      .webSocket()
    try {
      socket.connect().sync() should be(ConnectionStatus.Open)
      val until = System.nanoTime() + 10000000000L
      while (opened.isEmpty && System.nanoTime() < until) Thread.sleep(20L)
      opened.asScala.toList match {
        case h :: Nil => h
        case other => fail(s"the server saw ${other.size} openings")
      }
    } finally socket.disconnect()
  }

  "A WebSocket's opening request" should {
    "start the server" in {
      server.config.clearListeners().addListeners(HttpServerListener(host = "127.0.0.1", port = None))
      server.start().sync()
      succeed
    }
    "carry the given headers through the JDK's client" in {
      val h = openWith(JVMHttpClientImplementation, "jvm")
      h.first(HeaderKey("X-Spice-Test")) should be(Some("jvm"))
      h.get(HeaderKey("User-Agent")) should be(List("SpiceSpec/1.0 (jvm)"))
    }
    "carry the given headers through OkHttp's client" in {
      val h = openWith(OkHttpClientImplementation, "okhttp")
      h.first(HeaderKey("X-Spice-Test")) should be(Some("okhttp"))
      h.get(HeaderKey("User-Agent")) should be(List("SpiceSpec/1.0 (okhttp)"))
    }
    "stop the server" in {
      server.dispose().sync()
      succeed
    }
  }
}
