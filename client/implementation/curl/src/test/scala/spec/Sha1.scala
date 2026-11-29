package spec

/** SHA-1, for the test server's WebSocket handshake (`Sec-WebSocket-Accept`), whatever the runtime's MessageDigest
  * offers. */
object Sha1 {
  def apply(message: Array[Byte]): Array[Byte] = {
    val length = message.length.toLong * 8L
    val padded = {
      val size = ((message.length + 8) / 64 + 1) * 64
      val p = new Array[Byte](size)
      System.arraycopy(message, 0, p, 0, message.length)
      p(message.length) = 0x80.toByte
      (0 until 8).foreach(i => p(size - 1 - i) = (length >>> (8 * i)).toByte)
      p
    }
    var h0 = 0x67452301
    var h1 = 0xefcdab89
    var h2 = 0x98badcfe
    var h3 = 0x10325476
    var h4 = 0xc3d2e1f0
    val w = new Array[Int](80)
    padded.grouped(64).foreach { block =>
      (0 until 16).foreach { i =>
        w(i) = ((block(i * 4) & 0xff) << 24) | ((block(i * 4 + 1) & 0xff) << 16) |
          ((block(i * 4 + 2) & 0xff) << 8) | (block(i * 4 + 3) & 0xff)
      }
      (16 until 80).foreach(i => w(i) = Integer.rotateLeft(w(i - 3) ^ w(i - 8) ^ w(i - 14) ^ w(i - 16), 1))
      var a = h0
      var b = h1
      var c = h2
      var d = h3
      var e = h4
      (0 until 80).foreach { i =>
        val (f, k) =
          if (i < 20) ((b & c) | (~b & d), 0x5a827999)
          else if (i < 40) (b ^ c ^ d, 0x6ed9eba1)
          else if (i < 60) ((b & c) | (b & d) | (c & d), 0x8f1bbcdc)
          else (b ^ c ^ d, 0xca62c1d6)
        val temp = Integer.rotateLeft(a, 5) + f + e + k + w(i)
        e = d
        d = c
        c = Integer.rotateLeft(b, 30)
        b = a
        a = temp
      }
      h0 += a
      h1 += b
      h2 += c
      h3 += d
      h4 += e
    }
    Array(h0, h1, h2, h3, h4).flatMap(h => (0 until 4).map(i => (h >>> (24 - 8 * i)).toByte))
  }
}
