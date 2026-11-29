package spice.http.client

import rapid.Task
import rapid.task.Completable
import spice.UserException
import spice.http.{ByteBufferData, ConnectionStatus, Headers, WebSocket}
import spice.net.URL

import scala.collection.mutable
import scala.scalanative.libc.stdlib
import scala.scalanative.unsafe.*
import scala.scalanative.unsigned.*

import java.io.ByteArrayOutputStream
import java.nio.ByteBuffer
import java.nio.charset.StandardCharsets

/** A client WebSocket through libcurl (7.86 on). curl makes the connection and the upgrade in [[CurlDriver]]'s multi
  * handle (`CURLOPT_CONNECT_ONLY` 2), and the handle stays there while the socket is open; the driver then waits on
  * the socket beside its transfers and reads and writes it with `curl_ws_recv` and `curl_ws_send`, so an open
  * socket holds no thread. curl answers a ping itself. A message is received once, whole, however many frames it
  * came in; what is received reaches the channels in order, off the driver's thread. `pingInterval` sends a ping
  * that often while the socket is open. */
class CurlWebSocket(url: URL, headers: Headers, client: HttpClient) extends WebSocket with CurlHandle {
  import CurlWebSocket.*

  val id: Long = CurlDriver.nextId()

  // touched only by the driver's thread from here down
  private var _easy: Ptr[Byte] = null
  private var box: Ptr[Byte] = null
  private var headerList: Ptr[Byte] = null
  private var errorBuffer: Ptr[Byte] = null
  private var buffer: Ptr[Byte] = null
  private var connecting: Option[Completable[ConnectionStatus]] = None
  private var connectDeadline: Long = 0L
  private var open: Boolean = false
  private[client] var socket: Int = -1
  private val outgoing = mutable.Queue.empty[Frame]
  private[client] var writing: Boolean = false
  private val message = new ByteArrayOutputStream
  private var messageFlags: Int = 0
  private var nextPing: Long = 0L

  private val events = new SerialExecutor(CurlDriver.executor)

  send.text.attach { text =>
    val frame = Frame(text.getBytes(StandardCharsets.UTF_8), Curl.CURLWS_TEXT)
    CurlDriver.run(enqueue(frame))
  }
  send.binary.attach {
    case data: ByteBufferData =>
      val bb = data.bb.duplicate()
      val bytes = new Array[Byte](bb.remaining())
      bb.get(bytes)
      CurlDriver.run(enqueue(Frame(bytes, Curl.CURLWS_BINARY)))
    case data => throw UserException(s"Unsupported data type: $data")
  }
  send.close.on {
    disconnect()
  }
  send.closeWith.attach { reason =>
    CurlDriver.run(close(reason.code, reason.reason))
  }

  override def easy: Ptr[Byte] = _easy

  override def connect(): Task[ConnectionStatus] = Task.defer {
    _status @= ConnectionStatus.Connecting
    val completable = Task.completable[ConnectionStatus]
    CurlDriver.run(start(completable))
    completable
  }

  override def disconnect(): Unit = CurlDriver.run(close(1000, ""))

  private def start(completable: Completable[ConnectionStatus]): Unit = if (_easy != null) {
    events.execute(() => completable.failure(new IllegalStateException(s"WebSocket to $url is already connected")))
  } else {
    connecting = Some(completable)
    try {
      _easy = LibCurl.curl_easy_init()
      if (_easy == null) throw new RuntimeException("curl_easy_init failed")
      box = CurlDriver.box(id)
      errorBuffer = stdlib.malloc(CurlError.BufferSize.toUSize)
      !errorBuffer = 0.toByte
      Zone.acquire { implicit zone =>
        CurlHttpClientInstance.configure(_easy, client, url)
        CurlHttpClientInstance.setString(_easy, Curl.CURLOPT_URL, CurlHttpClientInstance.urlString(url))
        LibCurl.curl_easy_setopt(_easy, Curl.CURLOPT_CONNECT_ONLY, 2.toSize)
        LibCurl.curl_easy_setopt(_easy, Curl.CURLOPT_PRIVATE, box)
        LibCurl.curl_easy_setopt(_easy, Curl.CURLOPT_ERRORBUFFER, errorBuffer)
        val lines = headers.map.toList.flatMap {
          case (key, values) => values.map(value => s"$key: $value")
        }
        if (lines.nonEmpty) {
          headerList = CurlHttpClientInstance.slist(lines)
          LibCurl.curl_easy_setopt(_easy, Curl.CURLOPT_HTTPHEADER, headerList)
        }
      }
      connectDeadline = System.currentTimeMillis() + math.max(1L, client.timeout.toMillis)
      CurlDriver.add(this)
    } catch {
      case t: Throwable => failed(t)
    }
  }

  override def deadline: Long = if (connecting.nonEmpty) connectDeadline else 0L

  /** When the next ping is due, or zero if none is. */
  private[client] def pingDue: Long = if (open) nextPing else 0L

  override def expired(): Unit = if (connecting.nonEmpty) failed(CurlError.timeout(_easy, s"WebSocket $url"))

  /** The ping falls due. */
  private[client] def due(): Unit = client.pingInterval.foreach { interval =>
    nextPing = System.currentTimeMillis() + interval.toMillis
    enqueue(Frame(Array.emptyByteArray, Curl.CURLWS_PING))
  }

  override def done(code: Int): Unit = if (code == Curl.CURLE_OK) {
    val fd = stdlib.malloc(sizeof[CInt]).asInstanceOf[Ptr[CInt]]
    !fd = -1
    LibCurl.curl_easy_getinfo(_easy, Curl.CURLINFO_ACTIVESOCKET, fd)
    socket = !fd
    stdlib.free(fd.asInstanceOf[Ptr[Byte]])
    buffer = stdlib.malloc(BufferSize.toUSize)
    open = true
    client.pingInterval.foreach(interval => nextPing = System.currentTimeMillis() + interval.toMillis)
    val completable = connecting
    connecting = None
    CurlDriver.attach(this)
    events.execute { () =>
      _status @= ConnectionStatus.Open
      completable.foreach(_.success(ConnectionStatus.Open))
    }
    // what came with the upgrade, if anything did, is already in curl's hands
    readable()
    if (outgoing.nonEmpty) flush()
  } else {
    failed(CurlError(_easy, code, errorBuffer, s"WebSocket $url"))
  }

  override def failed(throwable: Throwable): Unit = {
    val completable = connecting
    connecting = None
    shutdown()
    events.execute { () =>
      error @= throwable
      _status @= ConnectionStatus.Closed
      completable.foreach(_.failure(throwable))
    }
  }

  private def enqueue(frame: Frame): Unit = if (_easy != null) {
    outgoing.enqueue(frame)
    if (open && !writing) flush()
  }

  /** The socket can take more. */
  private[client] def writable(): Unit = if (open) flush()

  private def flush(): Unit = {
    val sent = stdlib.malloc(sizeof[CSize]).asInstanceOf[Ptr[CSize]]
    try {
      var again = false
      while (open && !again && outgoing.nonEmpty) {
        val frame = outgoing.head
        val remaining = frame.bytes.length - frame.offset
        !sent = 0.toUSize
        val code = if (remaining == 0) {
          LibCurl.curl_ws_send(_easy, buffer, 0.toUSize, sent, 0L, frame.flags.toUInt)
        } else {
          LibCurl.curl_ws_send(_easy, frame.bytes.at(frame.offset), remaining.toUSize, sent, 0L, frame.flags.toUInt)
        }
        if (code == Curl.CURLE_AGAIN) {
          again = true
        } else if (code != Curl.CURLE_OK) {
          failed(CurlError(_easy, code, errorBuffer, s"WebSocket $url"))
        } else {
          frame.offset += (!sent).toInt
          if (frame.offset >= frame.bytes.length) outgoing.dequeue()
        }
      }
      writing = open && outgoing.nonEmpty
    } finally {
      stdlib.free(sent.asInstanceOf[Ptr[Byte]])
    }
  }

  /** The socket has something to read. */
  private[client] def readable(): Unit = {
    val received = stdlib.malloc(sizeof[CSize]).asInstanceOf[Ptr[CSize]]
    val meta = stdlib.malloc(sizeof[Ptr[Curl.WsFrame]]).asInstanceOf[Ptr[Ptr[Curl.WsFrame]]]
    try {
      var more = true
      while (open && more) {
        !received = 0.toUSize
        val code = LibCurl.curl_ws_recv(_easy, buffer, BufferSize.toUSize, received, meta)
        if (code == Curl.CURLE_AGAIN) {
          more = false
        } else if (code != Curl.CURLE_OK) {
          more = false
          closed(Some(CurlError(_easy, code, errorBuffer, s"WebSocket $url")))
        } else {
          val frame = !meta
          val flags = frame._2
          val left = frame._4
          val length = (!received).toInt
          if (message.size() == 0) messageFlags = flags
          if (length > 0) message.write(CurlDriver.bytes(buffer, length))
          if (left == 0L && (flags & Curl.CURLWS_CONT) == 0) deliver(messageFlags)
        }
      }
    } finally {
      stdlib.free(received.asInstanceOf[Ptr[Byte]])
      stdlib.free(meta.asInstanceOf[Ptr[Byte]])
    }
  }

  /** A whole message is in. */
  private def deliver(flags: Int): Unit = {
    val bytes = message.toByteArray
    message.reset()
    if ((flags & Curl.CURLWS_CLOSE) != 0) {
      // the other side is closing: answer with its code, and close
      if (bytes.length >= 2) enqueue(Frame(bytes.take(2), Curl.CURLWS_CLOSE))
      else enqueue(Frame(Array.emptyByteArray, Curl.CURLWS_CLOSE))
      closed(None)
    } else if ((flags & Curl.CURLWS_TEXT) != 0) {
      val text = new String(bytes, StandardCharsets.UTF_8)
      events.execute(() => receive.text @= text)
    } else if ((flags & Curl.CURLWS_BINARY) != 0) {
      events.execute(() => receive.binary @= ByteBufferData(ByteBuffer.wrap(bytes)))
    }
  }

  /** Closes from this side, with `code` and `reason`. */
  private def close(code: Int, reason: String): Unit = if (open) {
    val text = reason.getBytes(StandardCharsets.UTF_8).take(123)
    enqueue(Frame(Array((code >> 8).toByte, code.toByte) ++ text, Curl.CURLWS_CLOSE))
    closed(None)
  } else if (connecting.nonEmpty) {
    failed(new java.io.IOException(s"WebSocket $url closed while connecting"))
  }

  /** The socket is closed, by either side or by `failure`. */
  private def closed(failure: Option[Throwable]): Unit = {
    shutdown()
    events.execute { () =>
      failure.foreach(t => error @= t)
      _status @= ConnectionStatus.Closed
    }
  }

  private def shutdown(): Unit = {
    open = false
    writing = false
    outgoing.clear()
    CurlDriver.detach(this)
    if (_easy != null) {
      CurlDriver.remove(this)
      LibCurl.curl_easy_cleanup(_easy)
      _easy = null
    }
    if (headerList != null) LibCurl.curl_slist_free_all(headerList)
    headerList = null
    List(box, errorBuffer, buffer).filter(_ != null).foreach(stdlib.free)
    box = null
    errorBuffer = null
    buffer = null
  }
}

object CurlWebSocket {
  /** How much of a frame is read at a time. */
  private val BufferSize = 64 * 1024

  private final case class Frame(bytes: Array[Byte], flags: Int) {
    var offset: Int = 0
  }
}
