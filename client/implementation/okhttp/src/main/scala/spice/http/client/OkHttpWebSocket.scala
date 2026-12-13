package spice.http.client

import okhttp3.{OkHttpClient, Request, Response, WebSocketListener}
import okio.ByteString
import rapid.Task
import spice.http.*
import spice.net.URL

import scala.concurrent.duration.DurationInt
import scala.util.Try
import scala.util.control.NonFatal

class OkHttpWebSocket(url: URL, instance: OkHttpClient, headers: Headers = Headers.empty) extends WebSocketListener with WebSocket {
  private lazy val ws: okhttp3.WebSocket = {
    val builder = new Request.Builder().url(url.toString)
    // the given headers on the opening request (a User-Agent given in place of OkHttp's own), but for those the
    // handshake owns, which OkHttp sets itself
    headers.map.foreach {
      case (key, values) if !OkHttpWebSocket.reserved.contains(key.toLowerCase) => values.foreach(v => builder.addHeader(key, v))
      case _ => ()
    }
    val request = builder.build()
    instance.newWebSocket(request, this)
  }

  override def connect(): Task[ConnectionStatus] = Task {
    _status @= ConnectionStatus.Connecting
    ws
    send.text.attach { text =>
      ws.send(text)
    }
    send.binary.attach {
      case data: ByteBufferData => ws.send(ByteString.of(data.bb))
      case data => throw new RuntimeException(s"Unsupported data type: $data")
    }
    send.close.on {
      ws.close(1000, null)
    }
  }.flatMap(_ => waitForConnected())

  private def waitForConnected(): Task[ConnectionStatus] = status() match {
    case ConnectionStatus.Connecting => Task.sleep(100.millis).flatMap(_ => waitForConnected())
    case s => Task.pure(s)
  }

  override def disconnect(): Unit = {
    if (status() == ConnectionStatus.Connecting) {
      ws.cancel()
      _status @= ConnectionStatus.Closed
    } else ws.close(1000, "disconnect requested")
  }

  // The listener's calls run on OkHttp's own thread, the app's handlers (`receive`, `status`) with them. OkHttp fails the
  // socket for an Exception thrown in onOpen, onMessage or onClosing, but not for an Error (an AssertionError among
  // them, Scala's non-fatal), which went on up its thread and ended the process: such an Error is given to OkHttp as an
  // Exception, failing the socket alone. onFailure and onClosed are its last words: nothing thrown there is kept.
  private def failing(f: => Unit): Unit = try f catch {
    case e: Exception => throw e
    case NonFatal(t) => throw new RuntimeException(t)
  }

  private def last(f: => Unit): Unit = try f catch {
    case NonFatal(_) => ()
  }

  override def onClosed(webSocket: okhttp3.WebSocket,
                        code: Int,
                        reason: String): Unit = last(_status @= ConnectionStatus.Closed)

  // The peer began the close handshake. OkHttp only reports `onClosed` once this side has answered with its own
  // close frame, so answer here — otherwise a server-initiated close never becomes `Closed` (a durable client
  // would never learn its socket was gone). A close frame without a status arrives as 1005, which OkHttp refuses
  // to send back, so the reply is a normal close in that case.
  override def onClosing(webSocket: okhttp3.WebSocket,
                         code: Int,
                         reason: String): Unit = failing {
    _status @= ConnectionStatus.Closing
    val replyCode = if (code == 1005 || code == 1006 || code == 1015 || code < 1000 || code > 4999) 1000 else code
    Try(webSocket.close(replyCode, reason))
  }

  override def onFailure(webSocket: okhttp3.WebSocket,
                         t: Throwable,
                         response: Response): Unit = last {
    error @= t
    _status @= ConnectionStatus.Closed
  }

  override def onMessage(webSocket: okhttp3.WebSocket,
                         text: String): Unit = failing(receive.text @= text)

  override def onMessage(webSocket: okhttp3.WebSocket,
                         bytes: ByteString): Unit = failing(receive.binary @= ByteBufferData(bytes.asByteBuffer()))

  override def onOpen(webSocket: okhttp3.WebSocket,
                      response: Response): Unit = failing {
    if (status() == ConnectionStatus.Closed) webSocket.cancel()
    else _status @= ConnectionStatus.Open
  }
}

object OkHttpWebSocket {
  /** Headers the opening handshake owns: OkHttp sets them itself. */
  val reserved: Set[String] = Set("host", "connection", "upgrade", "content-length", "sec-websocket-key",
    "sec-websocket-version", "sec-websocket-extensions")
}
