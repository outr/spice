package spice.http.client

import org.apache.http.entity.mime.MultipartEntityBuilder
import rapid.Task
import spice.http.Headers
import spice.http.content.FormDataEntry.{FileEntry, StringEntry}
import spice.http.content.{BytesContent, FormDataContent, StreamContent, StringContent}
import spice.http.{Headers, HttpMethod, HttpRequest, HttpResponse, HttpStatus, WebSocket}
import spice.net.{ContentType, URL}

import java.io.{ByteArrayOutputStream, InputStream}
import java.net.http.HttpClient.{Redirect, Version}
import java.net.http.HttpRequest.BodyPublishers
import java.net.http.HttpResponse.BodyHandlers
import scala.util.{Failure, Random, Success, Try}
import java.net.{InetSocketAddress, ProxySelector, URI, http as jvm}
import java.nio.channels.{Channels, Pipe}
import java.nio.file.Files
import java.time.Duration
import java.util.Optional
import java.util.concurrent.{CompletableFuture, CompletionException}
import scala.jdk.CollectionConverters.*
import scala.jdk.FutureConverters.*

class JVMHttpClientInstance(client: HttpClient) extends HttpClientInstance {
  private lazy val proxy = client.proxy match {
    case Some(p) => ProxySelector.of(new InetSocketAddress(p.host, p.port))
    case None => ProxySelector.getDefault
  }
  private[client] lazy val jvmClient = jvm.HttpClient.newBuilder()
    .version(Version.HTTP_2)
    .followRedirects(if (client.followRedirects) Redirect.NORMAL else Redirect.NEVER)
    .connectTimeout(Duration.ofMillis(client.timeout.toMillis))
    .proxy(proxy)
    .build()

  override def send(request: HttpRequest): Task[Try[HttpResponse]] = for {
    jvmRequest <- request2JVM(request)
    jvmResponse <- Task(jvmClient.send(jvmRequest, BodyHandlers.ofByteArray()))
      .handleError { t =>
        throw new RuntimeException(s"Error sending to ${request.url}", t)
      }
    response <- response2Spice(jvmResponse)
  } yield Success(response)

  override def sendStream(request: HttpRequest): Task[rapid.Stream[String]] =
    sendStreamHandle(request).map(_.stream)

  /** Stream the response body line-by-line via java.net.http, paired with a [[StreamHandle]] whose
    * `cancel` task closes the response `InputStream` — aborting the in-flight streaming call. */
  override def sendStreamHandle(request: HttpRequest): Task[StreamHandle[String]] = for {
    jvmRequest <- request2JVM(request)
    jvmResponse <- Task(jvmClient.send(jvmRequest, BodyHandlers.ofInputStream()))
      .handleError { t =>
        throw new RuntimeException(s"Error streaming from ${request.url}", t)
      }
  } yield {
    val responseStatus = jvmResponse.statusCode()
    val responseHeaders = Headers(
      jvmResponse.headers().map().asScala.map { case (k, v) => k -> v.asScala.toList }.toMap
    )
    if (responseStatus >= 400) {
      val errorBody = new String(jvmResponse.body().readAllBytes(), java.nio.charset.StandardCharsets.UTF_8)
      throw new StreamingHttpFailedException(
        status  = responseStatus,
        headers = responseHeaders,
        body    = errorBody.take(500)
      )
    }
    val body = jvmResponse.body()
    val reader = new java.io.BufferedReader(
      new java.io.InputStreamReader(body, java.nio.charset.StandardCharsets.UTF_8))
    var done = false
    val closeResources = Task {
      done = true
      Try(reader.close())
      Try(body.close())
    }.unit
    val pull = rapid.Pull.fromFunction[String](
      pullF = () => {
        if (done) {
          rapid.Step.Stop
        } else {
          val line =
            try reader.readLine()
            catch {
              // A concurrent close of the response stream surfaces as an IOException on the read.
              case _: java.io.IOException if done => null
            }
          if (line == null) { done = true; rapid.Step.Stop }
          else rapid.Step.Emit(line)
        }
      },
      close = closeResources
    )
    StreamHandle(
      stream          = new rapid.Stream(Task.pure(pull)),
      cancel          = closeResources,
      responseHeaders = Task.pure(responseHeaders)
    )
  }

  override def webSocket(url: URL, headers: Headers): WebSocket = new JVMHttpClientWebSocket(url, this, headers)

  override def dispose(): Task[Unit] = Task.unit

  private def request2JVM(request: HttpRequest): Task[jvm.HttpRequest] = {
    var contentType = request.content.map(c => c.contentType.outputString)
    for {
      // Note: Request body is fully materialized in memory. For large request bodies,
      // consider the Netty client implementation which supports streaming.
      bodyPublisher <- request.content match {
        case Some(content: FormDataContent) =>
          val builder = MultipartEntityBuilder.create()
          content.entries.foreach {
            case (key, entry: FileEntry) =>
              val contentType = Headers.`Content-Type`.value(entry.headers).getOrElse(ContentType.`application/octet-stream`)
              val apacheContentType = org.apache.http.entity.ContentType.parse(contentType.outputString)
              builder.addBinaryBody(key, entry.file, apacheContentType, entry.fileName)
            case (key, entry: StringEntry) => builder.addTextBody(key, entry.value)
          }
          val httpEntity = builder.build()
          contentType = Some(httpEntity.getContentType.getValue)

          Task {
            val baos = new ByteArrayOutputStream
            httpEntity.writeTo(baos)
            val bytes = baos.toByteArray
            BodyPublishers.ofByteArray(bytes)
          }

          // TODO: Figure out why this isn't working - Appears that we're not properly allowing async operations to run
//          val pipe = Pipe.open()
//          for {
//            writingFiber <- Task {
//              val outputStream = Channels.newOutputStream(pipe.sink())
//              httpEntity.writeTo(outputStream)
//            }.start
//            bp <- Task(BodyPublishers.ofInputStream(() => Channels.newInputStream(pipe.source())))
//            _ <- writingFiber.joinWithNever
//          } yield bp
        case Some(content: StringContent) => Task(BodyPublishers.ofString(content.value))
        case Some(content) => content.asStream.toList.map(_.toArray).map { bytes =>
          BodyPublishers.ofByteArray(bytes)
        }
        case None => Task.pure(BodyPublishers.noBody())
      }
      jvmRequest <- Task {
        val builder = jvm.HttpRequest.newBuilder()
          .uri(URI.create(request.url.toString.replace("{", "%7B").replace("}", "%7D")))
          .timeout(Duration.ofMillis(client.timeout.toMillis))
          .method(request.method.value, bodyPublisher)
        contentType.foreach { ct =>
          builder.header(Headers.`Content-Type`.key, ct)
        }
        builder.headers(request.headers.map.toList.flatMap {
          case (key, values) => values.flatMap(value => List(key, value))
        }*)
        val built = builder.build()
        if (HttpClientInstance.hasBody(request)) built else withoutBody(built)
      }
    } yield jvmRequest
  }

  /** `built` with no body publisher at all, so java.net.http sends no Content-Length: `method(name, noBody())`
    * still sends `Content-Length: 0`, and only GET, DELETE and HEAD have builder methods that leave the publisher
    * out. */
  private def withoutBody(built: jvm.HttpRequest): jvm.HttpRequest = new jvm.HttpRequest {
    override def bodyPublisher(): Optional[jvm.HttpRequest.BodyPublisher] = Optional.empty()
    override def method(): String = built.method()
    override def timeout(): Optional[Duration] = built.timeout()
    override def expectContinue(): Boolean = built.expectContinue()
    override def uri(): URI = built.uri()
    override def version(): Optional[jvm.HttpClient.Version] = built.version()
    override def headers(): jvm.HttpHeaders = built.headers()
  }

  private def response2Spice(jvmResponse: jvm.HttpResponse[Array[Byte]]): Task[HttpResponse] = Task {
    val headers = Headers(jvmResponse.headers().map().asScala.map {
      case (key, list) => key -> list.asScala.toList
    }.toMap)
    val contentType = Headers.`Content-Type`.value(headers).getOrElse(ContentType.`text/plain`)
    val lastModified = Headers.Response.`Last-Modified`.value(headers).getOrElse(System.currentTimeMillis())
    // Note: Response body is fully materialized as byte array. For streaming large responses,
    // consider using the Netty client implementation.
    val content = Option(jvmResponse.body()) match {
      case Some(bytes) if bytes.nonEmpty => Some(BytesContent(bytes, contentType, lastModified))
      case _ => None
    }
    HttpResponse(
      status = HttpStatus.fromResponse(jvmResponse.statusCode(), ""),
      headers = headers,
      content = content
    )
  }
}