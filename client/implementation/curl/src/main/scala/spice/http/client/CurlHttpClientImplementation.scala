package spice.http.client

import rapid.Task
import spice.http.HttpResponse

import java.util.concurrent.atomic.AtomicLong
import scala.concurrent.duration.FiniteDuration
import scala.scalanative.reflect.annotation.EnableReflectiveInstantiation
import scala.util.Try

/** The Scala Native client, through libcurl. [[HttpClientImplementationManager]] finds it when it is linked in, as
  * Moduload finds the JVM's; it registers itself as it starts. */
@EnableReflectiveInstantiation
object CurlHttpClientImplementation extends HttpClientImplementation {
  HttpClientImplementationManager.register(_ => this)

  private val _active = new AtomicLong(0L)

  /** The requests in flight. */
  def active: Long = _active.get()

  override def connectionPool(maxIdleConnections: Int, keepAlive: FiniteDuration): ConnectionPool =
    CurlConnectionPool(maxIdleConnections, keepAlive)

  override protected def createInstance(client: HttpClient): HttpClientInstance = new CurlHttpClientInstance(client)

  private[client] def counted(task: Task[Try[HttpResponse]]): Task[Try[HttpResponse]] = Task {
    _active.incrementAndGet()
  }.flatMap(_ => task).guarantee(Task(_active.decrementAndGet()).unit)
}
