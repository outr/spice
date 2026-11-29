package spec

import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec
import rapid.*
import spice.http.client.HttpClient
import spice.net.*

import java.net.{InetAddress, ServerSocket}
import scala.concurrent.duration.*

/** Requests waiting on the network hold no thread each, and the threads spice-client-curl runs on are named for the
  * system: the driver's `spice-curl`, and what it hands on to, rapid's `rapid-<n>`. */
class CurlThreadsSpec extends AnyWordSpec with Matchers {
  private def threads(): List[String] = Option(new java.io.File("/proc/self/task").listFiles).map(_.toList).getOrElse(Nil)
    .map { task =>
      val in = new java.io.BufferedReader(new java.io.FileReader(new java.io.File(task, "comm")))
      try in.readLine().trim finally in.close()
    }

  "spice-client-curl" should {
    "hold no thread for each request waiting on its answer" in {
      // a server that takes the connections and never answers
      val server = new ServerSocket(0, 1024, InetAddress.getLoopbackAddress)
      try {
        val url = URL.parse(s"http://127.0.0.1:${server.getLocalPort}/never")
        HttpClient.timeout(1.second).url(url).send().attempt.sync()   // the driver and rapid's pool up
        val before = threads().size
        val waiting = (1 to 1000).map(_ => HttpClient.timeout(30.seconds).url(url).send().attempt.start())
        Task.sleep(1.second).sync()
        val during = threads()
        (during.size - before) should be < 32
        during should contain("spice-curl")
        during.exists(_.startsWith("rapid-")) shouldBe true
        waiting.size shouldBe 1000
      } finally server.close()
    }
  }
}
