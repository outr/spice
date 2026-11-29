package spice.http.client

import scala.scalanative.libc.stdlib
import scala.scalanative.unsafe.*

import java.io.IOException
import java.net.{ConnectException, SocketTimeoutException, UnknownHostException}

/** A failed transfer as the exception the JVM's clients raise for it, so [[ClientPlatform.failedBeforeConnect]] and
  * the retry manager read it the same way: an unknown host, a refused connection, or a timeout that says whether it
  * came before the request went out. */
private[client] object CurlError {
  /** The size of the buffer curl writes a failure's detail to (`CURL_ERROR_SIZE`). */
  final val BufferSize = 256

  def apply(easy: Ptr[Byte], code: Int, errorBuffer: Ptr[Byte], target: String): Throwable = {
    val detail = Option(errorBuffer).map(fromCString(_)).filter(_.nonEmpty)
      .getOrElse(fromCString(LibCurl.curl_easy_strerror(code)))
    code match {
      case Curl.CURLE_COULDNT_RESOLVE_HOST | Curl.CURLE_COULDNT_RESOLVE_PROXY =>
        new UnknownHostException(s"$target: $detail")
      case Curl.CURLE_COULDNT_CONNECT => new ConnectException(s"$target: $detail")
      case Curl.CURLE_OPERATION_TIMEDOUT => timeout(easy, target)
      case _ => new IOException(s"$target: $detail (curl error $code)")
    }
  }

  /** A timeout, "connect timed out" when nothing of the request had gone out, as a plain socket's says. */
  def timeout(easy: Ptr[Byte], target: String): SocketTimeoutException =
    if (sent(easy)) new SocketTimeoutException(s"$target: Read timed out")
    else new SocketTimeoutException(s"$target: connect timed out")

  /** Whether any of the request went out on a connection. */
  private def sent(easy: Ptr[Byte]): Boolean = {
    val size = stdlib.malloc(sizeof[CLong]).asInstanceOf[Ptr[CLong]]
    val time = stdlib.malloc(sizeof[CDouble]).asInstanceOf[Ptr[CDouble]]
    try {
      !size = 0.toSize
      !time = 0.0
      LibCurl.curl_easy_getinfo(easy, Curl.CURLINFO_REQUEST_SIZE, size)
      LibCurl.curl_easy_getinfo(easy, Curl.CURLINFO_CONNECT_TIME, time)
      (!size).toLong > 0L || !time > 0.0
    } finally {
      stdlib.free(size.asInstanceOf[Ptr[Byte]])
      stdlib.free(time.asInstanceOf[Ptr[Byte]])
    }
  }
}
