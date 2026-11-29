package spice.http.client

import rapid.Task
import rapid.task.Completable
import spice.http.content.Content
import spice.http.{Headers, HttpResponse, HttpStatus}
import spice.net.ContentType

import scala.scalanative.libc.stdlib
import scala.scalanative.unsafe.*
import scala.scalanative.unsigned.*

import java.io.{ByteArrayOutputStream, IOException, InputStream}
import java.nio.charset.{Charset, StandardCharsets}
import java.util.concurrent.LinkedBlockingQueue
import java.util.concurrent.atomic.{AtomicBoolean, AtomicLong}
import scala.collection.mutable.ListBuffer
import scala.util.{Failure, Success, Try}

/** One request in flight: what curl has said of its response so far, and the caller waiting on it.
  *
  * A buffered transfer ([[CurlTransfer.response]]) keeps the body and answers with the whole response once curl is
  * done. A streaming one ([[CurlTransfer.stream]]) answers as soon as the head of a successful response is in, and
  * from then hands the body over in the pieces it comes in, to be read as lines; when the reader falls more than
  * [[CurlTransfer.HighWater]] bytes behind, curl is paused until it has caught up to [[CurlTransfer.LowWater]]. A
  * response of 400 or more is read whole and raised as a [[StreamingHttpFailedException]].
  *
  * `idleTimeout` is how long the transfer may go without moving a byte, either way, before it fails as timed out. */
private[client] final class CurlTransfer(val id: Long,
                                        val easy: Ptr[Byte],
                                        errorBuffer: Ptr[Byte],
                                        target: String,
                                        idleTimeout: Long,
                                        followRedirects: Boolean,
                                        streaming: Boolean,
                                        release: () => Unit) extends CurlHandle {
  import CurlTransfer.*

  /** Completed with the response, or the failure, of a buffered transfer. */
  val response: Completable[Try[HttpResponse]] = Task.completable[Try[HttpResponse]]
  /** Completed with the open stream of a streaming transfer, or its failure. */
  val stream: Completable[StreamHandle[String]] = Task.completable[StreamHandle[String]]

  private var statusCode: Int = 0
  private var statusMessage: String = ""
  private val headerLines = ListBuffer.empty[(String, String)]
  private var head: Option[Headers] = None
  private val body = new ByteArrayOutputStream
  private var lastActivity: Long = System.currentTimeMillis()
  private var moved: Long = 0L
  private var finished: Boolean = false

  // the streaming reader's side, shared with the thread reading
  private val chunks = new LinkedBlockingQueue[Chunk]
  private val queued = new AtomicLong(0L)
  @volatile private var paused: Boolean = false
  private val resuming = new AtomicBoolean(false)
  @volatile private var cancelled: Boolean = false

  private def touch(): Unit = lastActivity = System.currentTimeMillis()

  override def deadline: Long = if (finished || paused || idleTimeout <= 0L) 0L else lastActivity + idleTimeout

  override def expired(): Unit = finish(Failure(CurlError.timeout(easy, target)))

  override def progress(total: Long): Unit = if (total != moved) {
    moved = total
    touch()
  }

  override def header(line: Array[Byte]): Boolean = {
    touch()
    val text = new String(line, StandardCharsets.ISO_8859_1).stripLineEnd
    if (text.startsWith("HTTP/")) {
      // a new response: the first, an interim one, or the next after a redirect
      val parts = text.split(" ", 3)
      statusCode = parts.lift(1).flatMap(_.toIntOption).getOrElse(0)
      statusMessage = parts.lift(2).getOrElse("")
      headerLines.clear()
      head = None
    } else if (text.isEmpty) {
      val interim = statusCode >= 100 && statusCode < 200
      val redirected = followRedirects && Redirects.contains(statusCode) &&
        headerLines.exists(_._1.equalsIgnoreCase("Location"))
      if (!interim && !redirected) {
        val headers = this.headers
        head = Some(headers)
        if (streaming && statusCode < 400) opened(headers)
      }
    } else {
      val colon = text.indexOf(':')
      if (colon > 0) {
        headerLines += text.substring(0, colon).trim -> text.substring(colon + 1).trim
      } else if (headerLines.nonEmpty && (text.startsWith(" ") || text.startsWith("\t"))) {
        // an obsolete folded line continues the header before it
        val (name, value) = headerLines.remove(headerLines.length - 1)
        headerLines += name -> s"$value ${text.trim}"
      }
    }
    true
  }

  /** The headers so far, each name once (as it first came) with its values in order. */
  private def headers: Headers = {
    val names = headerLines.map(_._1).distinctBy(_.toLowerCase)
    Headers(names.map { name =>
      name -> headerLines.collect { case (n, v) if n.equalsIgnoreCase(name) => v }.toList
    }.toMap)
  }

  override def write(data: Ptr[Byte], length: CSize): CSize = {
    touch()
    if (cancelled) {
      0.toCSize
    } else if (streaming && statusCode < 400 && head.nonEmpty) {
      if (queued.get() > HighWater) {
        paused = true
        Curl.WriteFuncPause
      } else {
        val bytes = CurlDriver.bytes(data, length.toInt)
        queued.addAndGet(bytes.length.toLong)
        chunks.put(Chunk(bytes, None))
        length
      }
    } else {
      body.write(CurlDriver.bytes(data, length.toInt))
      length
    }
  }

  override def done(code: Int): Unit =
    if (code == Curl.CURLE_OK) finish(Success(()))
    else finish(Failure(CurlError(easy, code, errorBuffer, target)))

  override def failed(throwable: Throwable): Unit = finish(Failure(throwable))

  /** Asked by the reader: the transfer's body is no longer wanted. */
  def cancel(): Unit = if (!finished) {
    cancelled = true
    finish(Success(()))
  }

  /** Asked by the reader once it has caught up: curl may hand over the body again. */
  private def resume(): Unit = {
    resuming.set(false)
    if (paused && !finished) {
      paused = false
      touch()
      LibCurl.curl_easy_pause(easy, Curl.CURLPAUSE_CONT)
      ()
    }
  }

  private def finish(result: Try[Unit]): Unit = if (!finished) {
    finished = true
    CurlDriver.remove(this)
    val status = statusCode
    val message = statusMessage
    val headers = head.getOrElse(this.headers)
    release()
    result match {
      case Success(_) if !streaming =>
        val r = Try(CurlTransfer.response(status, message, headers, body.toByteArray))
        CurlDriver.executor.execute(() => response.success(r))
      case Success(_) if head.nonEmpty && status < 400 =>
        chunks.put(Chunk(Array.emptyByteArray, Some(Success(()))))
      case Success(_) if cancelled =>
        CurlDriver.executor.execute(() => stream.success(StreamHandle(rapid.Stream.emits(Seq.empty[String]), Task.unit)))
      case Success(_) if status >= 400 =>
        val error = new StreamingHttpFailedException(status, headers,
          new String(body.toByteArray, StandardCharsets.UTF_8).take(500))
        CurlDriver.executor.execute(() => stream.failure(error))
      case Success(_) =>
        // a response with no head of its own (one the redirects ended on): an empty body
        opened(headers)
        chunks.put(Chunk(Array.emptyByteArray, Some(Success(()))))
      case Failure(t) if !streaming => CurlDriver.executor.execute(() => response.success(Failure(t)))
      case Failure(t) if head.nonEmpty && status < 400 => chunks.put(Chunk(Array.emptyByteArray, Some(Failure(t))))
      case Failure(t) => CurlDriver.executor.execute(() => stream.failure(t))
    }
  }

  /** The head of a successful streaming response is in: hand the caller the stream of its lines. */
  private def opened(headers: Headers): Unit = {
    val reader = new java.io.BufferedReader(new java.io.InputStreamReader(new ChunkStream, StandardCharsets.UTF_8))
    val closed = new AtomicBoolean(false)
    val close = Task {
      if (closed.compareAndSet(false, true)) CurlDriver.run(cancel())
    }
    val pull = rapid.Pull.fromFunction[String](
      pullF = () => {
        if (closed.get()) {
          rapid.Step.Stop
        } else {
          val line = reader.readLine()
          if (line == null) {
            closed.set(true)
            rapid.Step.Stop
          } else {
            rapid.Step.Emit(line)
          }
        }
      },
      close = close
    )
    val handle = StreamHandle(
      stream = new rapid.Stream(Task.pure(pull)),
      cancel = close,
      responseHeaders = Task.pure(headers)
    )
    CurlDriver.executor.execute(() => stream.success(handle))
  }

  /** The body as it is handed over, read on the caller's thread: blocks for the next piece, ends where the transfer
    * did, and raises its failure if it failed. */
  private class ChunkStream extends InputStream {
    private var current: Array[Byte] = Array.emptyByteArray
    private var position: Int = 0
    private var end: Option[Try[Unit]] = None

    private def available0: Boolean = {
      while (position >= current.length && end.isEmpty) {
        val chunk = chunks.take()
        chunk.end match {
          case Some(e) => end = Some(e)
          case None =>
            current = chunk.bytes
            position = 0
            if (queued.addAndGet(-chunk.bytes.length.toLong) < LowWater && paused &&
              resuming.compareAndSet(false, true)) {
              CurlDriver.run(resume())
            }
        }
      }
      position < current.length
    }

    override def read(): Int = if (available0) {
      val b = current(position) & 0xff
      position += 1
      b
    } else {
      ended()
    }

    override def read(b: Array[Byte], off: Int, len: Int): Int = if (len == 0) {
      0
    } else if (available0) {
      val n = math.min(len, current.length - position)
      System.arraycopy(current, position, b, off, n)
      position += n
      n
    } else {
      ended()
    }

    private def ended(): Int = end match {
      case Some(Failure(t)) if !cancelled => throw new IOException(t.getMessage, t)
      case _ => -1
    }
  }
}

private[client] object CurlTransfer {
  /** How far a streaming reader may fall behind before curl is paused, and how far it catches up before it resumes. */
  final val HighWater: Long = 4L * 1024L * 1024L
  final val LowWater: Long = 1024L * 1024L

  private val Redirects = Set(301, 302, 303, 307, 308)

  private case class Chunk(bytes: Array[Byte], end: Option[Try[Unit]])

  /** A response as the other clients give it: text in a string decoded by its charset (UTF-8 without one), anything
    * else as its bytes, and no content for an empty body. */
  def response(status: Int, message: String, headers: Headers, bytes: Array[Byte]): HttpResponse = {
    val contentType = Headers.`Content-Type`.value(headers)
    val lastModified = Headers.Response.`Last-Modified`.value(headers).getOrElse(System.currentTimeMillis())
    val content = if (bytes.isEmpty) None else Some(contentType match {
      case Some(ct) if textual(ct) =>
        val charset = ct.charSet.flatMap(c => Try(Charset.forName(c)).toOption).getOrElse(StandardCharsets.UTF_8)
        spice.http.content.StringContent(new String(bytes, charset), ct, lastModified)
      case other =>
        spice.http.content.BytesContent(bytes, other.getOrElse(ContentType.`application/octet-stream`), lastModified)
    })
    HttpResponse(
      status = HttpStatus.getByCode(status).getOrElse(HttpStatus(status, if (message.nonEmpty) message else s"HTTP $status")),
      headers = headers,
      content = content
    )
  }

  /** Whether a response of this type is words: text, JSON, XML, JavaScript or a form. */
  private def textual(ct: ContentType): Boolean = ct.`type` == "text" || ct.subType == "json" ||
    ct.subType.endsWith("+json") || ct.subType == "xml" || ct.subType.endsWith("+xml") || ct.subType == "javascript" ||
    ct.subType == "x-www-form-urlencoded"
}
