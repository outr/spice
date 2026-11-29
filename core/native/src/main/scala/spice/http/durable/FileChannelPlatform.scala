package spice.http.durable

import rapid.Task
import spice.http.Headers
import spice.net.ContentType

import java.nio.file.Path

/** Sending what is on the file system, read where it is rather than copied. Scala Native cannot probe a file's type
  * (`Files.probeContentType`), so it is known by its name. */
trait FileChannelPlatform[F] {
  protected def sendSpool(name: String, contentType: String, spool: FileSpool, value: F, headers: Headers): Task[String]

  def send(path: Path, value: F, headers: Headers): Task[String] = Task.defer {
    val name = Option(path.getFileName).map(_.toString).getOrElse("file")
    val ct = headers.first(Headers.`Content-Type`)
      .orElse(ContentType.getByFileName(name).map(_.outputString))
      .getOrElse("application/octet-stream")
    sendSpool(name, ct, FileSpools.open(path), value, headers)
  }

  def send(path: Path, value: F): Task[String] = send(path, value, Headers.empty)

  def send(file: java.io.File, value: F, headers: Headers): Task[String] = send(file.toPath, value, headers)
  def send(file: java.io.File, value: F): Task[String] = send(file.toPath, value, Headers.empty)
}
