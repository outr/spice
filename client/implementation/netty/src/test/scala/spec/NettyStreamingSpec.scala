package spec

import moduload.Moduload
import org.scalatest.BeforeAndAfterAll
import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec
import rapid.*
import spice.http.client.HttpClient

/** HttpClient.streamLines() delivers server-sent lines as they arrive, not buffered until the answer ends: the local
  * server sends its first `data:` line and holds the rest until the client has it. */
class NettyStreamingSpec extends AnyWordSpec with Matchers with BeforeAndAfterAll {
  private val server = new LocalHttpServer

  override def afterAll(): Unit = server.close()

  "HttpClient.streamLines()" should {
    "load Moduload" in {
      Moduload.load()
    }

    "stream SSE lines token by token, not buffered" in {
      var tokens: List[String] = Nil
      HttpClient.url(server.url("/sse/10")).get.streamLines().sync().evalMap { line =>
        Task {
          if (line.startsWith("data: ") && !line.contains("[DONE]")) {
            tokens = tokens :+ line
            server.release()
          }
        }
      }.drain.sync()

      tokens.size should be(10)
      // a client that buffered would see nothing until the server gave up holding the rest
      server.heldTooLong should be(false)
    }
  }
}
