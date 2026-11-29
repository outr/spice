package spice.http.content

import spice.net.ContentType

import java.io.File
import java.net.URL
import scala.language.implicitConversions

trait ContentHelpers extends SharedContentHelpers {
  // Scala Native has no java.net.URL to read from, nor a class path to find a resource on
  private def unsupported: Content = throw new UnsupportedOperationException("Not supported on Scala Native")

  given Conversion[File, Content] = file => this.file(file)

  override def file(file: File): Content = FileContent(file, ContentType.byFileName(file.getName))
  override def file(file: File, contentType: ContentType): Content = FileContent(file, contentType)
  override def url(url: URL): Content = unsupported
  override def url(url: URL, contentType: ContentType): Content = unsupported
  override def classPath(url: URL): Content = unsupported
  override def classPath(path: String, contentType: ContentType): Content = unsupported
}
