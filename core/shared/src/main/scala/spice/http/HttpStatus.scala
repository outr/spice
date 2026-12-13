package spice.http

import fabric.rw.*
import spice.UserException

import java.util.concurrent.atomic.AtomicReference

// A status with no reason phrase is allowed: HTTP/2 has none (OkHttp's `message()` is always empty there), and a status
// heard from a server is never a reason to throw. `HttpStatus.fromResponse` gives such a status a name of its own.
case class HttpStatus(code: Int, message: String) extends Ordered[HttpStatus] {
  HttpStatus.register(this)

  def isInformation: Boolean = code >= 100 && code < 200
  def isSuccess: Boolean = code >= 200 && code < 300
  def isRedirection: Boolean = code >= 300 && code < 400
  def isClientError: Boolean = code >= 400 && code < 500
  def isServerError: Boolean = code >= 500

  def isError: Boolean = isClientError || isServerError

  def apply(message: String): HttpStatus = copy(message = message)

  override def equals(obj: scala.Any): Boolean = obj match {
    case that: HttpStatus => code == that.code
    case _ => false
  }

  override def compare(that: HttpStatus): Int = this.code.compare(that.code)

  override def toString = s"$code: $message"
}

object HttpStatus {
  private val codeMap = new AtomicReference(Map.empty[Int, HttpStatus])

  private def register(status: HttpStatus): Unit = {
    var current = codeMap.get()
    while (!codeMap.compareAndSet(current, current + (status.code -> status))) {
      current = codeMap.get()
    }
  }

  given rw: RW[HttpStatus] = RW.gen

  val Continue: HttpStatus = HttpStatus(100, "Continue")
  val SwitchingProtocols: HttpStatus = HttpStatus(101, "Switching Protocols")
  val Processing: HttpStatus = HttpStatus(102, "Processing")

  val OK: HttpStatus = HttpStatus(200, "OK")
  val Created: HttpStatus = HttpStatus(201, "Created")
  val Accepted: HttpStatus = HttpStatus(202, "Accepted")
  val NonAuthoritativeInformation: HttpStatus = HttpStatus(203, "Non-Authoritative Information")
  val NoContent: HttpStatus = HttpStatus(204, "No Content")
  val ResetContent: HttpStatus = HttpStatus(205, "Reset Content")
  val PartialContent: HttpStatus = HttpStatus(206, "Partial Content")
  val MultiStatus: HttpStatus = HttpStatus(207, "Multi-Status")

  val MultipleChoices: HttpStatus = HttpStatus(300, "Multiple Choices")
  val MovedPermanently: HttpStatus = HttpStatus(301, "Moved Permanently")
  val Found: HttpStatus = HttpStatus(302, "Found")
  val SeeOther: HttpStatus = HttpStatus(303, "See Other")
  val NotModified: HttpStatus = HttpStatus(304, "Not Modified")
  val UseProxy: HttpStatus = HttpStatus(305, "Use Proxy")
  val TemporaryRedirect: HttpStatus = HttpStatus(307, "Temporary Redirect")
  val PermanentRedirect: HttpStatus = HttpStatus(308, "Permanent Redirect")

  val BadRequest: HttpStatus = HttpStatus(400, "Bad Request")
  val Unauthorized: HttpStatus = HttpStatus(401, "Unauthorized")
  val PaymentRequired: HttpStatus = HttpStatus(402, "Payment Required")
  val Forbidden: HttpStatus = HttpStatus(403, "Forbidden")
  val NotFound: HttpStatus = HttpStatus(404, "Not Found")
  val MethodNotAllowed: HttpStatus = HttpStatus(405, "Method Not Allowed")
  val NotAcceptable: HttpStatus = HttpStatus(406, "Not Acceptable")
  val ProxyAuthenticationRequired: HttpStatus = HttpStatus(407, "Proxy Authentication Required")
  val RequestTimeout: HttpStatus = HttpStatus(408, "Request Timeout")
  val Conflict: HttpStatus = HttpStatus(409, "Conflict")
  val Gone: HttpStatus = HttpStatus(410, "Gone")
  val LengthRequired: HttpStatus = HttpStatus(411, "Length Required")
  val PreconditionFailed: HttpStatus = HttpStatus(412, "Precondition Failed")
  val RequestEntityTooLarge: HttpStatus = HttpStatus(413, "Request Entity Too Large")
  val RequestURITooLong: HttpStatus = HttpStatus(414, "Request-URI Too Long")
  val UnsupportedMediaType: HttpStatus = HttpStatus(415, "Unsupported Media Type")
  val RequestedRangeNotSatisfiable: HttpStatus = HttpStatus(416, "Requested Range Not Satisfiable")
  val ExpectationFailed: HttpStatus = HttpStatus(417, "Expectation Failed")
  val MisdirectedRequest: HttpStatus = HttpStatus(421, "Misdirected Request")
  val UnprocessableEntity: HttpStatus = HttpStatus(422, "Unprocessable Entity")
  val Locked: HttpStatus = HttpStatus(423, "Locked")
  val FailedDependency: HttpStatus = HttpStatus(424, "Failed Dependency")
  val UnorderedCollection: HttpStatus = HttpStatus(425, "Unordered Collection")
  val UpgradeRequired: HttpStatus = HttpStatus(426, "Upgrade Required")
  val PreconditionRequired: HttpStatus = HttpStatus(428, "Precondition Required")
  val TooManyRequests: HttpStatus = HttpStatus(429, "Too Many Requests")
  val RequestHeaderFieldsTooLarge: HttpStatus = HttpStatus(431, "Request Header Fields Too Large")
  val UnavailableForLegalReasons: HttpStatus = HttpStatus(451, "Unavailable For Legal Reasons")
  // nginx's, for a client that closed its connection before the answer
  val ClientClosedRequest: HttpStatus = HttpStatus(499, "Client Closed Request")

  val InternalServerError: HttpStatus = HttpStatus(500, "Internal Server Error")
  val NotImplemented: HttpStatus = HttpStatus(501, "Not Implemented")
  val BadGateway: HttpStatus = HttpStatus(502, "Bad Gateway")
  val ServiceUnavailable: HttpStatus = HttpStatus(503, "Service Unavailable")
  val GatewayTimeout: HttpStatus = HttpStatus(504, "Gateway Timeout")
  val HTTPVersionNotSupported: HttpStatus = HttpStatus(505, "HTTP Version Not Supported")
  val VariantAlsoNegotiates: HttpStatus = HttpStatus(506, "Variant Also Negotiates")
  val InsufficientStorage: HttpStatus = HttpStatus(507, "Insufficient Storage")
  val NotExtended: HttpStatus = HttpStatus(510, "Not Extended")
  val NetworkAuthenticationRequired: HttpStatus = HttpStatus(511, "Network Authentication Required")
  // Cloudflare's, between it and the origin it serves
  val WebServerReturnedUnknownError: HttpStatus = HttpStatus(520, "Web Server Returned an Unknown Error")
  val WebServerIsDown: HttpStatus = HttpStatus(521, "Web Server Is Down")
  val ConnectionTimedOut: HttpStatus = HttpStatus(522, "Connection Timed Out")
  val OriginIsUnreachable: HttpStatus = HttpStatus(523, "Origin Is Unreachable")
  val ATimeoutOccurred: HttpStatus = HttpStatus(524, "A Timeout Occurred")
  val SSLHandshakeFailed: HttpStatus = HttpStatus(525, "SSL Handshake Failed")
  val InvalidSSLCertificate: HttpStatus = HttpStatus(526, "Invalid SSL Certificate")

  def getByCode(code: Int): Option[HttpStatus] = codeMap.get().get(code)

  /** The status a response says: the registered one for its code, else one named by `reason`, or "HTTP <code>" where
    * the reason is empty (HTTP/2 sends none). Never throws, whatever the code. */
  def fromResponse(code: Int, reason: String): HttpStatus = getByCode(code).getOrElse {
    HttpStatus(code, if (reason == null || reason.trim.isEmpty) s"HTTP $code" else reason)
  }

  def byCode(code: Int): HttpStatus = getByCode(code).getOrElse(throw UserException(s"Unable to find HttpResponseStatus by code: $code"))
}
