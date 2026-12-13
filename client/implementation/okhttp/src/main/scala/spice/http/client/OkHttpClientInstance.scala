package spice.http.client

import fabric.io.JsonFormatter
import okhttp3.{Authenticator, Request, Response, Route}
import rapid.Task
import spice.http.Headers
import spice.http.content.FormDataEntry.{FileEntry, StringEntry}
import spice.http.content.*
import spice.http.*
import spice.net.{ContentType, URL}
import spice.streamer.*
import spice.streamer.given

import java.io.{File, IOException}
import java.net.InetSocketAddress
import java.security.SecureRandom
import java.security.cert.X509Certificate
import java.util.concurrent.TimeUnit
import javax.net.ssl.*
import scala.jdk.CollectionConverters.*
import scala.util.{Failure, Success, Try}
import scala.util.control.NonFatal

/**
 * Asynchronous HttpClient for simple request response support.
 *
 * Adds support for simple restful request/response JSON support.
 */
class OkHttpClientInstance(client: HttpClient) extends HttpClientInstance {
  private lazy val instance = {
    val b = new okhttp3.OkHttpClient.Builder()
    if (client.validateSSLCertificates) {
      val tmf = TrustManagerFactory.getInstance(TrustManagerFactory.getDefaultAlgorithm)
      tmf.init(null: java.security.KeyStore)
      val defaultTrustManager = tmf.getTrustManagers()(0).asInstanceOf[X509TrustManager]
      val sc = SSLContext.getInstance("TLS")
      sc.init(null, Array[TrustManager](defaultTrustManager), new SecureRandom)
      b.sslSocketFactory(sc.getSocketFactory, defaultTrustManager)
    } else {
      val trustAllManager = new X509TrustManager {
        override def checkClientTrusted(chain: Array[X509Certificate], authType: String): Unit = {}
        override def checkServerTrusted(chain: Array[X509Certificate], authType: String): Unit = {}
        override def getAcceptedIssuers: Array[X509Certificate] = Array.empty
      }
      val sc = SSLContext.getInstance("TLS")
      sc.init(null, Array[TrustManager](trustAllManager), new SecureRandom)
      b.sslSocketFactory(sc.getSocketFactory, trustAllManager)
      b.hostnameVerifier((_, _) => true)
    }
    b.connectionPool(client.connectionPool.asInstanceOf[OkHttpConnectionPool].pool)
    b.connectTimeout(client.timeout.toMillis, TimeUnit.MILLISECONDS)
    b.readTimeout(client.timeout.toMillis, TimeUnit.MILLISECONDS)
    b.writeTimeout(client.timeout.toMillis, TimeUnit.MILLISECONDS)
    b.followRedirects(client.followRedirects)
    b.followSslRedirects(client.followRedirects)
    b.dns(OkHttpDNS(client.dns))
    client.pingInterval.foreach(d => b.pingInterval(d.toMillis, TimeUnit.MILLISECONDS))
    client.proxy.foreach {
      case Proxy(t, h, p, c) =>
        val `type` = t match {
          case ProxyType.Direct => java.net.Proxy.Type.DIRECT
          case ProxyType.Http => java.net.Proxy.Type.HTTP
          case ProxyType.Socks => java.net.Proxy.Type.SOCKS
        }
        val sa = new InetSocketAddress(h, p)
        b.proxy(new java.net.Proxy(`type`, sa))
        c.foreach { creds =>
          b.proxyAuthenticator(new Authenticator {
            override def authenticate(route: Route, response: Response): Request = {
              val credential = okhttp3.Credentials.basic(creds.username, creds.password)
              response.request().newBuilder().header("Proxy-Authorization", credential).build()
            }
          })
        }
    }
    b.build()
  }

  /*def disableSSLVerification(): Unit = {
    val trustAllCerts = Array[TrustManager](new X509TrustManager {
      override def checkClientTrusted(x509Certificates: Array[X509Certificate], s: String): Unit = {}

      override def checkServerTrusted(x509Certificates: Array[X509Certificate], s: String): Unit = {}

      override def getAcceptedIssuers: Array[X509Certificate] = null
    })
    val sc = SSLContext.getInstance("SSL")
    sc.init(null, trustAllCerts, new SecureRandom)
    HttpsURLConnection.setDefaultSSLSocketFactory(sc.getSocketFactory)
    val allHostsValid = new HostnameVerifier {
      override def verify(s: String, sslSession: SSLSession): Boolean = true
    }
    HttpsURLConnection.setDefaultHostnameVerifier(allHostsValid)
  }*/

  override def send(request: HttpRequest): Task[Try[HttpResponse]] = {
    val completable = Task.completable[HttpResponse]
    val req = requestToOk(request)
    instance.newCall(req).enqueue(new okhttp3.Callback {
      // (anything thrown here is the request's failure: on OkHttp's own thread nothing else catches it, and it ended the
      // process, as a status with no reason phrase over HTTP/2 once did)
      override def onResponse(call: okhttp3.Call, res: okhttp3.Response): Unit = try {
        completable.success(responseFromOk(res))
      } catch {
        case NonFatal(t) =>
          Try(res.close())
          Try(completable.failure(t))
      }

      override def onFailure(call: okhttp3.Call, exc: IOException): Unit = try {
        completable.failure(exc)
      } catch {
        case NonFatal(_) => // (already completed)
      }
    })
    OkHttpClientImplementation.process(completable.attempt)
  }

  override def sendStream(request: HttpRequest): Task[rapid.Stream[String]] =
    sendStreamHandle(request).map(_.stream)

  /** Stream the response body line-by-line via OkHttp. Lines are delivered incrementally as bytes
    * arrive — the full response is never buffered. The returned [[StreamHandle]] carries a `cancel`
    * task wired to OkHttp's `Call.cancel()`, so an in-flight streaming call can be aborted. */
  override def sendStreamHandle(request: HttpRequest): Task[StreamHandle[String]] = {
    val streamReady = Task.completable[StreamHandle[String]]
    val req = requestToOk(request)
    val call = instance.newCall(req)
    call.enqueue(new okhttp3.Callback {
      override def onResponse(c: okhttp3.Call, res: okhttp3.Response): Unit = try {
        streamResponse(c, res)
      } catch {
        case NonFatal(t) =>
          Try(res.close())
          Try(streamReady.failure(t))
      }

      private def streamResponse(c: okhttp3.Call, res: okhttp3.Response): Unit = {
        val body = res.body()
        val responseHeaders = Headers(
          res.headers().names().asScala.toList.map(k => k -> res.headers(k).asScala.toList).toMap
        )
        val responseStatus = res.code()
        if (responseStatus >= 400) {
          val errorBody = Try(Option(body).map(_.string()).getOrElse("")).getOrElse("")
          Try(res.close())
          streamReady.failure(new StreamingHttpFailedException(
            status  = responseStatus,
            headers = responseHeaders,
            body    = errorBody.take(500)
          ))
        } else if (body == null) {
          Try(res.close())
          streamReady.success(StreamHandle(
            stream          = rapid.Stream.emits(Seq.empty[String]),
            cancel          = Task.unit,
            responseHeaders = Task.pure(responseHeaders)
          ))
        } else {
          val reader = new java.io.BufferedReader(
            new java.io.InputStreamReader(body.byteStream(), java.nio.charset.StandardCharsets.UTF_8))
          var done = false
          val closeResources = Task {
            done = true
            Try(reader.close())
            Try(res.close())
          }.unit
          val pull = rapid.Pull.fromFunction[String](
            pullF = () => {
              if (done) {
                rapid.Step.Stop
              } else {
                val line =
                  try reader.readLine()
                  catch {
                    // A concurrent Call.cancel() surfaces as an IOException on the blocked read.
                    case _: IOException if call.isCanceled() => null
                  }
                if (line == null) {
                  done = true
                  rapid.Step.Stop
                } else {
                  rapid.Step.Emit(line)
                }
              }
            },
            close = closeResources
          )
          val cancel = Task {
            call.cancel()
          }.effect(closeResources)
          streamReady.success(StreamHandle(
            stream          = new rapid.Stream(Task.pure(pull)),
            cancel          = cancel,
            responseHeaders = Task.pure(responseHeaders)
          ))
        }
      }

      override def onFailure(c: okhttp3.Call, exc: IOException): Unit = try {
        if (call.isCanceled()) {
          streamReady.success(StreamHandle(rapid.Stream.emits(Seq.empty[String]), Task.unit))
        } else {
          streamReady.failure(exc)
        }
      } catch {
        case NonFatal(_) => // (already completed)
      }
    })
    streamReady
  }

  private def requestToOk(request: HttpRequest): okhttp3.Request = {
    val r = new okhttp3.Request.Builder().url(request.url.toString)

    // Headers
    request.headers.map.foreach {
      case (key, values) => values.foreach(r.addHeader(key, _))
    }

    def ct(contentType: ContentType): okhttp3.MediaType = okhttp3.MediaType.parse(contentType.outputString)

    // Content
    val body = request.content.map {
      case StringContent(value, contentType, _) => okhttp3.RequestBody.create(value, ct(contentType))
      case fc: FileContent => okhttp3.RequestBody.create(fc.file, ct(fc.contentType))
      case BytesContent(array, contentType, _) => okhttp3.RequestBody.create(array, ct(contentType))
      case JsonContent(json, compact, contentType, _) =>
        val jsonString = if (compact) JsonFormatter.Compact(json) else JsonFormatter.Default(json)
        okhttp3.RequestBody.create(jsonString, ct(contentType))
      case FormDataContent(entries) =>
        val form = new okhttp3.MultipartBody.Builder()
        form.setType(ct(ContentType.`multipart/form-data`))
        entries.foreach {
          case (key, entry) => entry match {
            case StringEntry(value, _) => form.addFormDataPart(key, value)
            case FileEntry(fileName, file, headers) =>
              val partType = Headers.`Content-Type`.value(headers).getOrElse(ContentType.`application/octet-stream`)
              val part = okhttp3.RequestBody.create(file, ct(partType))
              form.addFormDataPart(key, fileName, part)
          }
        }
        form.build()
      case URLContent(url, contentType, _) =>
        val conn = url.openConnection()
        val length = conn.getContentLength
        val input = conn.getInputStream
        try {
          val bytes = input.readNBytes(length)
          okhttp3.RequestBody.create(bytes, ct(contentType))
        } finally {
          Try(input.close())
        }
      case c => throw new RuntimeException(s"Unsupported request content: $c")
    }.getOrElse {
      // OkHttp frames the body itself: a Content-Length from its length, or none when there is no body
      if (HttpClientInstance.hasBody(request)) {
        okhttp3.RequestBody.create(Array.emptyByteArray, None.orNull)
      } else {
        None.orNull
      }
    }

    // Method
    r
      .method(request.method.value, if (request.method == HttpMethod.Head) null else body)
      .build()
  }

  private def responseFromOk(r: okhttp3.Response): HttpResponse = {
    // Status
    val status = HttpStatus.fromResponse(r.code(), r.message())

    // Headers
    val headersMap = r.headers().names().asScala.toList.map { key =>
      key -> r.headers(key).asScala.toList
    }.toMap
    val headers = Headers(headersMap)

    // Content
    val contentType = Headers.`Content-Type`.value(headers).getOrElse(ContentType.`application/octet-stream`)
    val contentLength = Headers.`Content-Length`.value(headers)
    val content = Option(r.body()).map { responseBody =>
      if (contentToString(contentType, contentLength)) {
        Content.string(responseBody.string(), contentType)
      } else if (contentToBytes(contentType, contentLength)) {
        Content.bytes(responseBody.bytes(), contentType)
      } else {
        val suffix = contentType.extension.getOrElse("client")
        val file = File.createTempFile("spice", s".$suffix", new File(client.saveDirectory))
        Streamer(responseBody.byteStream(), file).sync()
        Content.file(file, contentType)
      }
    }

    HttpResponse(
      status = status,
      headers = headers,
      content = content
    )
  }

  private def contentToString(contentType: ContentType, contentLength: Option[Long]): Boolean = {
    contentType.`type` == "text" || contentType.subType == "json"
  }

  private def contentToBytes(contentType: ContentType, contentLength: Option[Long]): Boolean = {
    contentLength.exists(l => l > 0L && l < 512000L)
  }

  override def webSocket(url: URL, headers: Headers): WebSocket = new OkHttpWebSocket(url, instance, headers)

  override def dispose(): Task[Unit] = for {
    _ <- Task(Try(instance.dispatcher().executorService().shutdown()))
    _ <- Task(Try(instance.connectionPool().evictAll()))
    _ <- Task(Try(instance.cache().close()))
  } yield {
    ()
  }
}
