package spec

import fabric.*
import fabric.io.{JsonFormatter, JsonParser}
import fabric.rw.*
import org.scalatest.BeforeAndAfterAll
import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec
import rapid.*
import spice.api.ApiClient
import spice.net.*

import java.io.{ByteArrayOutputStream, InputStream}
import java.net.{ServerSocket, Socket}
import java.nio.charset.StandardCharsets
import scala.util.Try

case class User(id: String, name: String)
object User {
  given rw: RW[User] = RW.gen
}

case class CreateUserRequest(name: String, email: String)
object CreateUserRequest {
  given rw: RW[CreateUserRequest] = RW.gen
}

case class SearchResults(items: List[String], totalCount: Int)
object SearchResults {
  given rw: RW[SearchResults] = RW.gen
}

trait UserApi {
  def getUser(id: String): Task[User]
  def search(query: String, page: Int): Task[SearchResults]
  def createUser(request: CreateUserRequest): Task[User]
  def health(): Task[String]
}

/** A derived API client on Scala Native, through the curl client, against a local server that answers as an
  * ApiServer of UserApi would. */
class NativeApiSpec extends AnyWordSpec with Matchers with BeforeAndAfterAll {
  private val server = new ServerSocket(0)

  private val thread = new Thread(() => {
    while (!server.isClosed) Try(server.accept()).foreach { socket =>
      Try(handle(socket))
      Try(socket.close())
    }
  })
  thread.setDaemon(true)
  thread.start()

  override protected def afterAll(): Unit = Try(server.close())

  private lazy val api: UserApi = ApiClient.derive[UserApi](URL.parse(s"http://127.0.0.1:${server.getLocalPort}/api"))

  "a derived API client" should {
    "GET a method with no arguments" in {
      api.health().sync() should be("ok")
    }
    "POST a method's arguments as JSON" in {
      api.getUser("u1").sync() should be(User("u1", "Alice"))
      api.search("fabric", 2).sync() should be(SearchResults(List("result-fabric-2"), 1))
    }
    "POST a lone case class as the body" in {
      api.createUser(CreateUserRequest("Bob", "bob@example.com")).sync() should be(User("generated-id", "Bob"))
    }
  }

  private def handle(socket: Socket): Unit = {
    val in = socket.getInputStream
    val lines = readHead(in).split("\r\n").toList
    val Array(method, path, _*) = lines.head.split(" "): @unchecked
    val length = lines.tail.collectFirst {
      case line if line.toLowerCase.startsWith("content-length:") => line.substring(line.indexOf(':') + 1).trim.toInt
    }.getOrElse(0)
    val body = if (length > 0) JsonParser(new String(in.readNBytes(length), StandardCharsets.UTF_8)) else Null
    val answer: Json = (method, path) match {
      case ("GET", "/api/health") => str("ok")
      case ("POST", "/api/getUser") => User(body("id").asString, "Alice").json
      case ("POST", "/api/search") =>
        SearchResults(List(s"result-${body("query").asString}-${body("page").asInt}"), 1).json
      case ("POST", "/api/createUser") => User("generated-id", body("name").asString).json
      case _ => obj("error" -> str(s"$method $path"))
    }
    val bytes = JsonFormatter.Compact(answer).getBytes(StandardCharsets.UTF_8)
    val out = socket.getOutputStream
    out.write(s"HTTP/1.1 200 OK\r\nContent-Type: application/json\r\nContent-Length: ${bytes.length}\r\nConnection: close\r\n\r\n"
      .getBytes(StandardCharsets.US_ASCII))
    out.write(bytes)
    out.flush()
  }

  private def readHead(in: InputStream): String = {
    val buffer = new ByteArrayOutputStream
    var last4 = 0
    var b = in.read()
    while (b != -1 && last4 != 0x0d0a0d0a) {
      buffer.write(b)
      last4 = (last4 << 8) | b
      if (last4 != 0x0d0a0d0a) b = in.read()
    }
    new String(buffer.toByteArray, StandardCharsets.US_ASCII)
  }
}
