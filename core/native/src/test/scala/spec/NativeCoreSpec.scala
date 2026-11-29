package spec

import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec
import rapid.Task
import spice.Platform
import spice.http.Headers
import spice.http.content.{Content, FileContent, IOStreamZipContent, ZipFileEntry}
import spice.http.durable.{FileChannelPlatform, FileSpool, FileSpools, FileTransferConfig}
import spice.net.ContentType

import java.io.ByteArrayOutputStream
import java.nio.charset.StandardCharsets
import java.nio.file.Files
import java.util.zip.ZipInputStream

/** What Scala Native has in place of the JVM's own: HTTP dates, file content, zips and file spools. */
class NativeCoreSpec extends AnyWordSpec with Matchers {
  "Platform" should {
    "write and read an HTTP date" in {
      Platform.toHTTPDate(784111777000L) should be("Sun, 06 Nov 1994 08:49:37 GMT")
      Platform.parseHTTPDate("Sun, 06 Nov 1994 08:49:37 GMT") should be(Some(784111777000L))
      Platform.parseHTTPDate(Platform.toHTTPDate(1700000000000L)) should be(Some(1700000000000L))
    }
    "read an RFC 850 date" in {
      Platform.parseHTTPDate("Sunday, 06-Nov-94 08:49:37 GMT") should be(Some(784111777000L))
    }
    "not read what is no date" in {
      Platform.parseHTTPDate("yesterday") should be(None)
    }
    "name a User-Agent" in {
      Headers.DefaultUserAgent should be(Some("Spice-HttpClient"))
    }
  }

  "FileContent" should {
    "read a file, and a window of it" in {
      val path = Files.createTempFile("spice-native", ".txt")
      try {
        Files.write(path, "hello, native".getBytes(StandardCharsets.UTF_8))
        val content = Content.file(path.toFile).asInstanceOf[FileContent]
        content.contentType should be(ContentType.`text/plain`)
        content.length should be(13L)
        content.asString.sync() should be("hello, native")
        new String(content.asStream.toList.sync().toArray, StandardCharsets.UTF_8) should be("hello, native")
        val window = content.range(7L, 6L)
        window.asString.sync() should be("native")
        new String(window.asStream.toList.sync().toArray, StandardCharsets.UTF_8) should be("native")
      } finally {
        Files.deleteIfExists(path)
        ()
      }
    }
  }

  "IOStreamZipContent" should {
    "zip its files" in {
      val path = Files.createTempFile("spice-native", ".txt")
      try {
        Files.write(path, "zipped".getBytes(StandardCharsets.UTF_8))
        val out = new ByteArrayOutputStream
        new IOStreamZipContent(List(ZipFileEntry(path.toFile, "a/b.txt"))).stream(out)
        val zip = new ZipInputStream(new java.io.ByteArrayInputStream(out.toByteArray))
        zip.getNextEntry.getName should be("a/b.txt")
        new String(zip.readAllBytes(), StandardCharsets.UTF_8) should be("zipped")
      } finally {
        Files.deleteIfExists(path)
        ()
      }
    }
  }

  "FileSpools" should {
    "spool to a temp file and read it back" in {
      val spool = FileSpools.create(FileTransferConfig(), 8L)
      spool.write(0L, "abcd".getBytes(StandardCharsets.UTF_8))
      spool.write(4L, "efgh".getBytes(StandardCharsets.UTF_8))
      spool.size should be(8L)
      new String(spool.read(2L, 4), StandardCharsets.UTF_8) should be("cdef")
      val received = spool.received("t", "v", Headers.empty)
      received.size should be(8L)
      new String(received.bytes.toList.sync().toArray, StandardCharsets.UTF_8) should be("abcdefgh")
      Files.deleteIfExists(received.path)
    }
    "send a file from where it is, its type probed" in {
      val path = Files.createTempFile("spice-native", ".json")
      try {
        Files.write(path, "{}".getBytes(StandardCharsets.UTF_8))
        val channel = new FileChannelPlatform[String] {
          override protected def sendSpool(name: String, contentType: String, spool: FileSpool, value: String,
                                           headers: Headers): Task[String] = Task {
            try s"$name $contentType ${new String(spool.read(0L, 2), StandardCharsets.UTF_8)} $value"
            finally spool.release()
          }
        }
        val sent = channel.send(path, "v").sync()
        sent should startWith(path.getFileName.toString)
        sent should endWith("application/json {} v")
      } finally {
        Files.deleteIfExists(path)
        ()
      }
    }
  }
}
