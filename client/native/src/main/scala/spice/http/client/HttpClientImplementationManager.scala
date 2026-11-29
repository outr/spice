package spice.http.client

import spice.ImplementationManager

object HttpClientImplementationManager extends ImplementationManager[HttpClientImplementation, Unit] {
  override protected def implementations: List[String] = List("spice.http.client.CurlHttpClientImplementation")
}
