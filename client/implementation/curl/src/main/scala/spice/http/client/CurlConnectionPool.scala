package spice.http.client

import scala.concurrent.duration.FiniteDuration

/** curl keeps its own cache of connections in [[CurlDriver]]'s multi handle, shared by every client; this reports
  * the transfers in flight as active. */
case class CurlConnectionPool(maxIdleConnections: Int, keepAlive: FiniteDuration) extends ConnectionPool {
  override def idle: Int = 0

  override def active: Int = CurlHttpClientImplementation.active.toInt
}
