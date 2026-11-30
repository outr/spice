package spec

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}

/** A self-signed certificate for `localhost` and 127.0.0.1, good until 2126, and its key: no system trusts it. */
object TlsTestCertificate {
  val certificate: String =
    """-----BEGIN CERTIFICATE-----
MIIBejCCASCgAwIBAgIUWlEctEFl/GicLvM1aN6tb1BpJu8wCgYIKoZIzj0EAwIw
FDESMBAGA1UEAwwJbG9jYWxob3N0MCAXDTI2MTEzMDA0MTE1NFoYDzIxMjYxMTA2
MDQxMTU0WjAUMRIwEAYDVQQDDAlsb2NhbGhvc3QwWTATBgcqhkjOPQIBBggqhkjO
PQMBBwNCAAQj768wIs/oMBK9obu9z1M5dG8giV6bYfV3NlWtsjQ1tpB5DgROX9aB
QZEUEPYi3j96J45iwOBiZx8wNVdyrj1Xo04wTDAdBgNVHQ4EFgQUPspA8/Jbfsfx
ATDtnjsq3T5EngEwDwYDVR0TAQH/BAUwAwEB/zAaBgNVHREEEzARgglsb2NhbGhv
c3SHBH8AAAEwCgYIKoZIzj0EAwIDSAAwRQIhAOvlh2S82cimDgHzUgncOl7iJ1Ub
9434I4LlOu51Wau0AiBxLv1/4RbNoHvaD+OstE78aHVDv+mlaE2O67Mf2pxreQ==
-----END CERTIFICATE-----"""

  val key: String =
    """-----BEGIN PRIVATE KEY-----
MIGHAgEAMBMGByqGSM49AgEGCCqGSM49AwEHBG0wawIBAQQgHbQA8EmXfKOJEDa0
FBcYSDy5FTp0Geocj+3J8XC/AUKhRANCAAQj768wIs/oMBK9obu9z1M5dG8giV6b
YfV3NlWtsjQ1tpB5DgROX9aBQZEUEPYi3j96J45iwOBiZx8wNVdyrj1X
-----END PRIVATE KEY-----"""

  /** The certificate and the key written to files of their own, as OpenSSL reads them, in a directory of their own. */
  def write(): (Path, Path) = {
    val dir = Files.createTempDirectory("spice-tls")
    val cert = dir.resolve("cert.pem")
    val k = dir.resolve("key.pem")
    Files.write(cert, (certificate + "\n").getBytes(StandardCharsets.US_ASCII))
    Files.write(k, (key + "\n").getBytes(StandardCharsets.US_ASCII))
    (cert, k)
  }
}
