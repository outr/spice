package spice.http.client

import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec

import java.nio.charset.StandardCharsets

/** The curl client's own UTF-8 encoder gives exactly what `getBytes(UTF_8)` gives: ASCII, two- and three-byte
  * characters, a surrogate pair, and an unpaired surrogate (`?`) at the start, the middle and the end. */
class Utf8Spec extends AnyWordSpec with Matchers {
  "Utf8.encode" should {
    "match getBytes(UTF_8)" in {
      val samples = List("", """{"type":"ack","seq":123456}""", "héllo wörld", "✓ 日本語", "😀 and 𝄞",
        "a\uD800b", "\uDC00x", "x\uD83D", "\u007f\u0080߿ࠀ￿")
      samples.foreach(s => Utf8.encode(s).toList shouldBe s.getBytes(StandardCharsets.UTF_8).toList)
    }
  }
}
