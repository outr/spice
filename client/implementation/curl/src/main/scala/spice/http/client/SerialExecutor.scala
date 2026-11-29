package spice.http.client

import java.util.concurrent.ConcurrentLinkedQueue
import java.util.concurrent.atomic.AtomicBoolean
import scala.concurrent.ExecutionContext

/** Runs what it is given one at a time, in the order given, on `underlying`'s threads: a WebSocket's events reach
  * its listeners in the order they came, and never on [[CurlDriver]]'s thread. */
private[client] final class SerialExecutor(underlying: ExecutionContext) {
  private val queue = new ConcurrentLinkedQueue[Runnable]
  private val running = new AtomicBoolean(false)

  def execute(runnable: Runnable): Unit = {
    queue.add(runnable)
    schedule()
  }

  private def schedule(): Unit = if (running.compareAndSet(false, true)) underlying.execute(() => drain())

  private def drain(): Unit = {
    var next = queue.poll()
    while (next != null) {
      try next.run() catch { case t: Throwable => scribe.error("WebSocket listener failed", t) }
      next = queue.poll()
    }
    running.set(false)
    if (!queue.isEmpty) schedule()
  }
}
