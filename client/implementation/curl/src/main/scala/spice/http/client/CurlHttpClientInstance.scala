package spice.http.client

import fabric.io.JsonFormatter
import rapid.Task
import spice.http.content.FormDataEntry.{FileEntry, StringEntry}
import spice.http.content.*
import spice.http.{Headers, HttpMethod, HttpRequest, HttpResponse, WebSocket}
import spice.net.{ContentType, Protocol, URL}

import scala.collection.mutable.ListBuffer
import scala.scalanative.libc.{stdlib, string}
import scala.scalanative.unsafe.*
import scala.scalanative.unsigned.*

import java.nio.charset.StandardCharsets
import scala.util.{Failure, Try}

/** HTTP through libcurl: each request is an easy handle set up here and run by [[CurlDriver]]'s one thread, so a
  * request in flight holds no thread of its own. Bodies go as bytes (a form as curl's MIME parts); a response comes
  * back as text or bytes, as the browser and OkHttp clients give it. Redirects are followed as java.net.http's NORMAL
  * policy follows them (never from HTTPS to HTTP); TLS is verified against the system's certificates unless
  * `ignoreSSLCertificates`. `timeout` bounds the connect and any stretch in which no byte moves either way;
  * `streamingTimeout`, when set, is the latter for a streamed response. */
class CurlHttpClientInstance(client: HttpClient) extends HttpClientInstance {
  import CurlHttpClientInstance.*

  override def send(request: HttpRequest): Task[Try[HttpResponse]] = CurlHttpClientImplementation.counted {
    body(request).flatMap(b => start(request, b, streaming = false).response).handleError(t => Task.pure(Failure(t)))
  }

  override def sendStream(request: HttpRequest): Task[rapid.Stream[String]] = sendStreamHandle(request).map(_.stream)

  /** The response body as lines, as they arrive, with a `cancel` that aborts the transfer. */
  override def sendStreamHandle(request: HttpRequest): Task[StreamHandle[String]] = body(request).flatMap { b =>
    start(request, b, streaming = true).stream
  }

  override def webSocket(url: URL, headers: Headers): WebSocket = new CurlWebSocket(url, headers, client)

  override def dispose(): Task[Unit] = Task.unit

  /** What goes in the request's body: its bytes, a form, or nothing. */
  private def body(request: HttpRequest): Task[Body] = request.content match {
    case Some(content: FormDataContent) => Task.pure(Body.Form(content))
    case Some(content: StringContent) => Task.pure(Body.Bytes(content.value.getBytes(StandardCharsets.UTF_8)))
    case Some(content: BytesContent) => Task.pure(Body.Bytes(content.value))
    case Some(content: JsonContent) =>
      val json = if (content.compact) JsonFormatter.Compact(content.json) else JsonFormatter.Default(content.json)
      Task.pure(Body.Bytes(json.getBytes(StandardCharsets.UTF_8)))
    case Some(content) => content.asStream.toList.map(bytes => Body.Bytes(bytes.toArray))
    case None if HttpClientInstance.hasBody(request) => Task.pure(Body.Bytes(Array.emptyByteArray))
    case None => Task.pure(Body.Empty)
  }

  private def start(request: HttpRequest, body: Body, streaming: Boolean): CurlTransfer = {
    val id = CurlDriver.nextId()
    val easy = LibCurl.curl_easy_init()
    if (easy == null) throw new RuntimeException("curl_easy_init failed")
    val box = CurlDriver.box(id)
    val errorBuffer = stdlib.malloc(CurlError.BufferSize.toUSize)
    !errorBuffer = 0.toByte
    var headerList: Ptr[Byte] = null
    var mime: Ptr[Byte] = null
    val release = () => {
      LibCurl.curl_easy_cleanup(easy)
      if (headerList != null) LibCurl.curl_slist_free_all(headerList)
      if (mime != null) LibCurl.curl_mime_free(mime)
      stdlib.free(box)
      stdlib.free(errorBuffer)
    }
    try {
      val target = s"${request.method.value} ${request.url}"
      Zone.acquire { implicit zone =>
        CurlHttpClientInstance.configure(easy, client, request.url)
        CurlHttpClientInstance.setString(easy, Curl.CURLOPT_URL, CurlHttpClientInstance.urlString(request.url))
        LibCurl.curl_easy_setopt(easy, Curl.CURLOPT_PRIVATE, box)
        LibCurl.curl_easy_setopt(easy, Curl.CURLOPT_ERRORBUFFER, errorBuffer)
        LibCurl.curl_easy_setopt(easy, Curl.CURLOPT_HEADERFUNCTION, CurlDriver.headerCallback)
        LibCurl.curl_easy_setopt(easy, Curl.CURLOPT_HEADERDATA, box)
        LibCurl.curl_easy_setopt(easy, Curl.CURLOPT_WRITEFUNCTION, CurlDriver.writeCallback)
        LibCurl.curl_easy_setopt(easy, Curl.CURLOPT_WRITEDATA, box)
        LibCurl.curl_easy_setopt(easy, Curl.CURLOPT_XFERINFOFUNCTION, CurlDriver.progressCallback)
        LibCurl.curl_easy_setopt(easy, Curl.CURLOPT_XFERINFODATA, box)
        LibCurl.curl_easy_setopt(easy, Curl.CURLOPT_NOPROGRESS, 0.toSize)

        val method = request.method
        body match {
          case Body.Form(form) =>
            mime = CurlHttpClientInstance.mime(easy, form)
            LibCurl.curl_easy_setopt(easy, Curl.CURLOPT_MIMEPOST, mime)
          case Body.Bytes(bytes) =>
            LibCurl.curl_easy_setopt(easy, Curl.CURLOPT_POST, 1.toSize)
            LibCurl.curl_easy_setopt(easy, Curl.CURLOPT_POSTFIELDSIZE_LARGE, bytes.length.toLong)
            val data = zone.alloc(math.max(1, bytes.length).toUSize)
            if (bytes.nonEmpty) string.memcpy(data, bytes.at(0), bytes.length.toUSize)
            LibCurl.curl_easy_setopt(easy, Curl.CURLOPT_COPYPOSTFIELDS, data)
          case Body.Empty => ()
        }
        method match {
          case HttpMethod.Head => LibCurl.curl_easy_setopt(easy, Curl.CURLOPT_NOBODY, 1.toSize)
          case HttpMethod.Post => ()
          case HttpMethod.Get if body == Body.Empty => ()
          case m => CurlHttpClientInstance.setString(easy, Curl.CURLOPT_CUSTOMREQUEST, m.value)
        }

        val lines = ListBuffer.empty[String]
        request.headers.map.foreach {
          case (key, values) => values.foreach(value => lines += s"$key: $value")
        }
        val named = request.headers.map.keys.map(_.toLowerCase).toSet
        body match {
          case Body.Bytes(_) if !named.contains("content-type") =>
            // the content's own type, or none at all rather than curl's form type
            lines += request.content.map(c => s"Content-Type: ${c.contentType.outputString}").getOrElse("Content-Type:")
          case _ => ()
        }
        // nothing curl would add of its own that the JVM's clients do not send
        if (!named.contains("accept")) lines += "Accept:"
        if (!named.contains("expect")) lines += "Expect:"
        headerList = CurlHttpClientInstance.slist(lines.toList)
        LibCurl.curl_easy_setopt(easy, Curl.CURLOPT_HTTPHEADER, headerList)
      }
      val idle = if (streaming) client.streamingTimeout.getOrElse(client.timeout) else client.timeout
      val transfer = new CurlTransfer(id, easy, errorBuffer, target, idle.toMillis, client.followRedirects, streaming, release)
      CurlDriver.run(CurlDriver.add(transfer))
      transfer
    } catch {
      case t: Throwable =>
        release()
        throw t
    }
  }
}

object CurlHttpClientInstance {
  /** What a request's body is made of. */
  private[client] sealed trait Body
  private[client] object Body {
    case object Empty extends Body
    case class Bytes(bytes: Array[Byte]) extends Body
    case class Form(content: FormDataContent) extends Body
  }

  /** The URL as curl takes it, braces escaped as the JVM client escapes them. */
  private[client] def urlString(url: URL): String = url.toString.replace("{", "%7B").replace("}", "%7D")

  private[client] def setString(easy: Ptr[Byte], option: Int, value: String)(implicit zone: Zone): Unit = {
    LibCurl.curl_easy_setopt(easy, option, toCString(value))
    ()
  }

  private[client] def slist(lines: List[String])(implicit zone: Zone): Ptr[Byte] =
    lines.foldLeft(null: Ptr[Byte])((list, line) => LibCurl.curl_slist_append(list, toCString(line)))

  /** What every handle of `client` shares: timeouts, redirects, TLS and the proxy. */
  private[client] def configure(easy: Ptr[Byte], client: HttpClient, url: URL)(implicit zone: Zone): Unit = {
    LibCurl.curl_easy_setopt(easy, Curl.CURLOPT_NOSIGNAL, 1.toSize)
    LibCurl.curl_easy_setopt(easy, Curl.CURLOPT_CONNECTTIMEOUT_MS, math.max(1L, client.timeout.toMillis).toSize)
    LibCurl.curl_easy_setopt(easy, Curl.CURLOPT_SUPPRESS_CONNECT_HEADERS, 1.toSize)
    LibCurl.curl_easy_setopt(easy, Curl.CURLOPT_FOLLOWLOCATION, (if (client.followRedirects) 1 else 0).toSize)
    LibCurl.curl_easy_setopt(easy, Curl.CURLOPT_MAXREDIRS, 20.toSize)
    // as java.net.http's NORMAL: always, except from HTTPS to HTTP
    val secure = url.protocol == Protocol.Https || url.protocol == Protocol.Wss
    setString(easy, Curl.CURLOPT_REDIR_PROTOCOLS_STR, if (secure) "https" else "http,https")
    if (!client.validateSSLCertificates) {
      LibCurl.curl_easy_setopt(easy, Curl.CURLOPT_SSL_VERIFYPEER, 0.toSize)
      LibCurl.curl_easy_setopt(easy, Curl.CURLOPT_SSL_VERIFYHOST, 0.toSize)
    }
    client.proxy.foreach { proxy =>
      proxy.`type` match {
        case ProxyType.Direct => setString(easy, Curl.CURLOPT_PROXY, "")
        case ProxyType.Http =>
          setString(easy, Curl.CURLOPT_PROXY, s"http://${proxy.host}:${proxy.port}")
          LibCurl.curl_easy_setopt(easy, Curl.CURLOPT_PROXYTYPE, Curl.CURLPROXY_HTTP.toSize)
        case ProxyType.Socks =>
          setString(easy, Curl.CURLOPT_PROXY, s"socks5h://${proxy.host}:${proxy.port}")
          LibCurl.curl_easy_setopt(easy, Curl.CURLOPT_PROXYTYPE, Curl.CURLPROXY_SOCKS5_HOSTNAME.toSize)
      }
      proxy.credentials.foreach { credentials =>
        setString(easy, Curl.CURLOPT_PROXYUSERNAME, credentials.username)
        setString(easy, Curl.CURLOPT_PROXYPASSWORD, credentials.password)
      }
    }
  }

  /** `form` as curl's MIME parts: a string as a field (with its headers), a file read from where it is. */
  private def mime(easy: Ptr[Byte], form: FormDataContent)(implicit zone: Zone): Ptr[Byte] = {
    val mime = LibCurl.curl_mime_init(easy)
    form.entries.foreach {
      case (key, entry) =>
        val part = LibCurl.curl_mime_addpart(mime)
        LibCurl.curl_mime_name(part, toCString(key))
        entry match {
          case StringEntry(value, headers) =>
            val bytes = value.getBytes(StandardCharsets.UTF_8)
            val data = zone.alloc(math.max(1, bytes.length).toUSize)
            if (bytes.nonEmpty) string.memcpy(data, bytes.at(0), bytes.length.toUSize)
            LibCurl.curl_mime_data(part, data, bytes.length.toUSize)
            Headers.`Content-Type`.value(headers).foreach(ct => LibCurl.curl_mime_type(part, toCString(ct.outputString)))
          case FileEntry(fileName, file, headers) =>
            LibCurl.curl_mime_filedata(part, toCString(file.getAbsolutePath))
            LibCurl.curl_mime_filename(part, toCString(fileName))
            val ct = Headers.`Content-Type`.value(headers).getOrElse(ContentType.`application/octet-stream`)
            LibCurl.curl_mime_type(part, toCString(ct.outputString))
        }
        ()
    }
    mime
  }
}
