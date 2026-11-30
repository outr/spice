package spec

import java.nio.charset.StandardCharsets
import java.nio.file.Files
import scala.scalanative.posix.arpa.inet.{htons, inet_pton, ntohs}
import scala.scalanative.posix.netinet.in.sockaddr_in
import scala.scalanative.posix.netinet.inOps.*
import scala.scalanative.posix.sys.socket.*
import scala.scalanative.libc.signal
import scala.scalanative.posix.{signal as posixSignal, unistd}
import scala.scalanative.unsafe.*
import scala.scalanative.unsigned.*

/** An HTTPS server on a local port, with OpenSSL and [[TlsTestCertificate]]: every request is answered
  * "hello over tls", and the connection closed. A connection whose handshake fails is closed and counted. SIGPIPE is
  * ignored in the process from its making. */
class TlsTestServer {
  // OpenSSL's SSL_FILETYPE_PEM
  private val SslFiletypePem: CInt = 1
  // OpenSSL writes to the socket with write(), and a client that hangs up (as one refusing the certificate does) would
  // have the next write raise SIGPIPE, which ends the process: the write fails with EPIPE instead
  signal.signal(posixSignal.SIGPIPE, signal.SIG_IGN)
  private val (certFile, keyFile) = TlsTestCertificate.write()
  private val ctx = Zone {
    val c = LibSsl.SSL_CTX_new(LibSsl.TLS_server_method())
    require(c != null, "SSL_CTX_new failed")
    require(LibSsl.SSL_CTX_use_certificate_file(c, toCString(certFile.toString), SslFiletypePem) == 1,
      "the certificate did not load")
    require(LibSsl.SSL_CTX_use_PrivateKey_file(c, toCString(keyFile.toString), SslFiletypePem) == 1,
      "the key did not load")
    c
  }
  private val listener = socket(AF_INET, SOCK_STREAM, 0)
  @volatile private var closed = false
  @volatile var failedHandshakes: Int = 0

  val port: Int = {
    val address = stackalloc[sockaddr_in]()
    address.sin_family = AF_INET.toUShort
    address.sin_port = htons(0.toUShort)
    Zone(inet_pton(AF_INET, toCString("127.0.0.1"), address.at3.asInstanceOf[Ptr[Byte]]))
    require(bind(listener, address.asInstanceOf[Ptr[sockaddr]], sizeof[sockaddr_in].toUInt) == 0, "bind failed")
    require(listen(listener, 16) == 0, "listen failed")
    val length = stackalloc[socklen_t]()
    !length = sizeof[sockaddr_in].toUInt
    getsockname(listener, address.asInstanceOf[Ptr[sockaddr]], length)
    ntohs(address.sin_port).toInt
  }

  private val acceptor = new Thread(() => {
    while (!closed) {
      val fd = accept(listener, null, null)
      if (fd >= 0) {
        val handler = new Thread(() => serve(fd))
        handler.setDaemon(true)
        handler.start()
      }
    }
  })
  acceptor.setDaemon(true)
  acceptor.start()

  def url(path: String): String = s"https://127.0.0.1:$port$path"

  def close(): Unit = {
    closed = true
    shutdown(listener, SHUT_RDWR)
    unistd.close(listener)
    Files.deleteIfExists(certFile)
    Files.deleteIfExists(keyFile)
    Files.deleteIfExists(certFile.getParent)
  }

  private def serve(fd: CInt): Unit = {
    val ssl = LibSsl.SSL_new(ctx)
    try {
      LibSsl.SSL_set_fd(ssl, fd)
      if (LibSsl.SSL_accept(ssl) != 1) {
        failedHandshakes += 1
      } else {
        val buffer = stackalloc[Byte](4096)
        val head = new StringBuilder
        var n = 1
        while (n > 0 && !head.toString.contains("\r\n\r\n")) {
          n = LibSsl.SSL_read(ssl, buffer, 4096)
          if (n > 0) head.append(fromCStringN(buffer, n))
        }
        val body = "hello over tls"
        val response = s"HTTP/1.1 200 OK\r\nContent-Type: text/plain\r\nContent-Length: ${body.length}\r\n" +
          s"Connection: close\r\n\r\n$body"
        val bytes = response.getBytes(StandardCharsets.US_ASCII)
        Zone {
          val out = alloc[Byte](bytes.length)
          bytes.indices.foreach(i => out(i) = bytes(i))
          LibSsl.SSL_write(ssl, out, bytes.length)
        }
        LibSsl.SSL_shutdown(ssl)
      }
    } finally {
      LibSsl.SSL_free(ssl)
      unistd.close(fd)
    }
  }

  private def fromCStringN(buffer: Ptr[Byte], n: Int): String = {
    val bytes = new Array[Byte](n)
    (0 until n).foreach(i => bytes(i) = buffer(i))
    new String(bytes, StandardCharsets.US_ASCII)
  }
}
