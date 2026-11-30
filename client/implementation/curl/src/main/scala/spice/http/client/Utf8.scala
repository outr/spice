package spice.http.client

/** A String's UTF-8 bytes, as `getBytes(UTF_8)` gives them (an unpaired surrogate as `?`), in one array of the right
  * size: on Scala Native `getBytes` makes an encoder, its buffers and its result for every call, about 4.8 KB for a
  * message of 70 characters, and a socket sends one for every frame. */
private[client] object Utf8 {
  def encode(s: String): Array[Byte] = {
    val n = s.length
    var size = 0
    var i = 0
    while (i < n) {
      val c = s.charAt(i)
      if (c < 0x80) size += 1
      else if (c < 0x800) size += 2
      else if (Character.isHighSurrogate(c) && i + 1 < n && Character.isLowSurrogate(s.charAt(i + 1))) {
        size += 4
        i += 1
      }
      else if (Character.isSurrogate(c)) size += 1
      else size += 3
      i += 1
    }
    val out = new Array[Byte](size)
    var o = 0
    i = 0
    while (i < n) {
      val c = s.charAt(i)
      if (c < 0x80) {
        out(o) = c.toByte
        o += 1
      } else if (c < 0x800) {
        out(o) = (0xc0 | (c >> 6)).toByte
        out(o + 1) = (0x80 | (c & 0x3f)).toByte
        o += 2
      } else if (Character.isHighSurrogate(c) && i + 1 < n && Character.isLowSurrogate(s.charAt(i + 1))) {
        val cp = Character.toCodePoint(c, s.charAt(i + 1))
        out(o) = (0xf0 | (cp >> 18)).toByte
        out(o + 1) = (0x80 | ((cp >> 12) & 0x3f)).toByte
        out(o + 2) = (0x80 | ((cp >> 6) & 0x3f)).toByte
        out(o + 3) = (0x80 | (cp & 0x3f)).toByte
        o += 4
        i += 1
      } else if (Character.isSurrogate(c)) {
        out(o) = '?'.toByte
        o += 1
      } else {
        out(o) = (0xe0 | (c >> 12)).toByte
        out(o + 1) = (0x80 | ((c >> 6) & 0x3f)).toByte
        out(o + 2) = (0x80 | (c & 0x3f)).toByte
        o += 3
      }
      i += 1
    }
    out
  }
}
