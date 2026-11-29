package spice.http.client

import scala.collection.mutable
import scala.concurrent.ExecutionContext
import scala.scalanative.libc.stdlib
import scala.scalanative.unsafe.*
import scala.scalanative.unsigned.*

import java.util.concurrent.ConcurrentLinkedQueue
import java.util.concurrent.atomic.AtomicLong

/** One thread drives every transfer through a single curl multi handle, so no request holds a thread while it waits:
  * a request is set up where it is made and handed to the thread, which adds it to the multi handle, lets curl do
  * whatever I/O is ready, and sleeps in `curl_multi_poll` until there is more, a timeout falls due or another thread
  * wakes it with work. curl's callbacks (headers, body, progress) are called on this thread too, so the handles it
  * owns are touched by no other. What it learns is handed on to rapid's pool (`rapid.Platform.executionContext`, its
  * threads named `rapid-<n>`), never run here: a caller waiting on one response must not keep the thread from reading
  * the next.
  *
  * The connected WebSockets live here as well: their sockets are passed to `curl_multi_poll` beside curl's own, and
  * read and written with `curl_ws_recv` and `curl_ws_send` when they are ready. */
private[client] object CurlDriver {
  LibCurl.curl_global_init(Curl.GlobalDefault.toSize)

  private val multi: Ptr[Byte] = LibCurl.curl_multi_init()
  private val commands = new ConcurrentLinkedQueue[() => Unit]
  private val ids = new AtomicLong(0L)
  // touched only by the driver's thread
  private val handles = mutable.LongMap.empty[CurlHandle]
  private val sockets = mutable.LongMap.empty[CurlWebSocket]

  private val thread: Thread = {
    val t = new Thread(() => {
      rapid.NativeThreads.name("spice-curl")   // for the system too: Scala Native names no thread of its own
      loop()
    }, "spice-curl")
    t.setDaemon(true)
    t.start()
    t
  }

  /** What learning something is handed to, off the driver's thread. */
  val executor: ExecutionContext = rapid.Platform.executionContext

  def nextId(): Long = ids.incrementAndGet()

  /** Runs `f` on the driver's thread, waking it. */
  def run(f: => Unit): Unit = {
    commands.add(() => f)
    LibCurl.curl_multi_wakeup(multi)
    ()
  }

  /** Adds `handle`'s easy handle to the multi handle. Called on the driver's thread. */
  def add(handle: CurlHandle): Unit = {
    handles.update(handle.id, handle)
    val code = LibCurl.curl_multi_add_handle(multi, handle.easy)
    if (code != 0) {
      handles.remove(handle.id)
      handle.failed(new java.io.IOException(s"curl_multi_add_handle failed: $code"))
    }
  }

  /** Takes `handle` out of the multi handle, leaving its easy handle to its owner. Called on the driver's thread. */
  def remove(handle: CurlHandle): Unit = {
    if (handles.remove(handle.id).nonEmpty) LibCurl.curl_multi_remove_handle(multi, handle.easy)
    ()
  }

  /** `socket`, connected, is read and written here from now on. Called on the driver's thread. */
  def attach(socket: CurlWebSocket): Unit = sockets.update(socket.id, socket)

  /** `socket` is no longer read or written. Called on the driver's thread. */
  def detach(socket: CurlWebSocket): Unit = {
    sockets.remove(socket.id)
    ()
  }

  /** The handle a callback's user data (an id in malloc'd memory) belongs to. */
  def handle(box: Ptr[Byte]): CurlHandle = if (box == null) null else handles.getOrElse(!box.asInstanceOf[Ptr[Long]], null)

  /** A box holding `id`, for curl to hand back to a callback. Freed with `stdlib.free`. */
  def box(id: Long): Ptr[Byte] = {
    val b = stdlib.malloc(sizeof[Long]).asInstanceOf[Ptr[Long]]
    !b = id
    b.asInstanceOf[Ptr[Byte]]
  }

  val headerCallback: CFuncPtr4[Ptr[Byte], CSize, CSize, Ptr[Byte], CSize] =
    (data: Ptr[Byte], size: CSize, count: CSize, box: Ptr[Byte]) => {
      val length = size * count
      CurlDriver.handle(box) match {
        case null => 0.toCSize
        case h => if (h.header(CurlDriver.bytes(data, length.toInt))) length else 0.toCSize
      }
    }

  val writeCallback: CFuncPtr4[Ptr[Byte], CSize, CSize, Ptr[Byte], CSize] =
    (data: Ptr[Byte], size: CSize, count: CSize, box: Ptr[Byte]) => {
      val length = size * count
      CurlDriver.handle(box) match {
        case null => 0.toCSize
        case h => h.write(data, length)
      }
    }

  val progressCallback: CFuncPtr5[Ptr[Byte], Long, Long, Long, Long, CInt] =
    (box: Ptr[Byte], _: Long, downloaded: Long, _: Long, uploaded: Long) => {
      CurlDriver.handle(box) match {
        case null => 1
        case h =>
          h.progress(downloaded + uploaded)
          0
      }
    }

  /** The `length` bytes at `data`, copied. */
  def bytes(data: Ptr[Byte], length: Int): Array[Byte] = {
    val array = new Array[Byte](length)
    var i = 0
    while (i < length) {
      array(i) = data(i)
      i += 1
    }
    array
  }

  private def loop(): Unit = {
    val running = stdlib.malloc(sizeof[CInt]).asInstanceOf[Ptr[CInt]]
    val queued = stdlib.malloc(sizeof[CInt]).asInstanceOf[Ptr[CInt]]
    val privateBox = stdlib.malloc(sizeof[Ptr[Byte]]).asInstanceOf[Ptr[Ptr[Byte]]]
    var capacity = 16
    var fds = stdlib.malloc(sizeof[Curl.WaitFd] * capacity.toUSize).asInstanceOf[Ptr[Curl.WaitFd]]
    while (true) {
      try {
        var command = commands.poll()
        while (command != null) {
          try command() catch { case t: Throwable => scribe.error("spice-curl command failed", t) }
          command = commands.poll()
        }

        LibCurl.curl_multi_perform(multi, running)

        var message = LibCurl.curl_multi_info_read(multi, queued)
        while (message != null) {
          if (message._1 == Curl.CURLMSG_DONE) {
            val code = message._3
            LibCurl.curl_easy_getinfo(message._2, Curl.CURLINFO_PRIVATE, privateBox)
            handle(!privateBox) match {
              case null => ()
              case h => h.done(code)
            }
          }
          message = LibCurl.curl_multi_info_read(multi, queued)
        }

        val now = System.currentTimeMillis()
        var wait = 1000L
        handles.valuesIterator.toList.foreach { h =>
          h.deadline match {
            case d if d <= 0L => ()
            case d if d <= now => h.expired()
            case d => wait = math.min(wait, d - now)
          }
        }
        sockets.valuesIterator.toList.foreach { s =>
          s.pingDue match {
            case d if d <= 0L => ()
            case d if d <= now => s.due()
            case d => wait = math.min(wait, d - now)
          }
        }

        val open = sockets.valuesIterator.toArray
        if (open.length > capacity) {
          stdlib.free(fds.asInstanceOf[Ptr[Byte]])
          capacity = open.length * 2
          fds = stdlib.malloc(sizeof[Curl.WaitFd] * capacity.toUSize).asInstanceOf[Ptr[Curl.WaitFd]]
        }
        var i = 0
        while (i < open.length) {
          val fd = fds + i
          fd._1 = open(i).socket
          fd._2 = (if (open(i).writing) (Curl.CURL_WAIT_POLLIN | Curl.CURL_WAIT_POLLOUT).toShort else Curl.CURL_WAIT_POLLIN)
          fd._3 = 0.toShort
          i += 1
        }
        if (commands.isEmpty) {
          LibCurl.curl_multi_poll(multi, fds, open.length.toUInt, math.max(0L, wait).toInt, null)
        }
        i = 0
        while (i < open.length) {
          val revents = (fds + i)._3
          if ((revents & Curl.CURL_WAIT_POLLOUT) != 0) open(i).writable()
          if ((revents & Curl.CURL_WAIT_POLLIN) != 0) open(i).readable()
          i += 1
        }
      } catch {
        case t: Throwable => scribe.error("spice-curl driver failed", t)
      }
    }
  }
}
