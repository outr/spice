package spec

import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec
import rapid.*
import spice.http.server.MutableHttpServer
import spice.http.server.config.{HttpsServerListener, KeyStore}

import java.io.File
import java.nio.file.{Files, StandardCopyOption}
import java.security.SecureRandom
import java.security.cert.X509Certificate
import javax.net.ssl.{SSLContext, SSLSocket, TrustManager, X509TrustManager}

/** A renewed certificate is served once reloadCertificates() is called, without a restart, for an HTTPS listener
  * on 0.0.0.0 with no port set: the server rewrites both once started (to 0:0:0:0:0:0:0:0 and the port it got),
  * and before 1.10.23 its reloader was registered under the listener as configured, so the lookup missed, the
  * reload only logged "no reloader registered" and the old certificate stayed in use until it expired. */
class CertificateReloadSpec extends AnyWordSpec with Matchers {
  private val dir = Files.createTempDirectory("spice-cert-reload").toFile
  private val keystore = new File(dir, "keystore.jks")
  private val password = "spice-test"
  private val server = new MutableHttpServer

  /** A keystore with one self-signed certificate for `cn`, made with the JDK's keytool. */
  private def generate(cn: String): File = {
    val file = new File(dir, s"$cn.jks")
    val keytool = new File(new File(System.getProperty("java.home"), "bin"), "keytool").getPath
    val process = new ProcessBuilder(
      keytool, "-genkeypair", "-alias", "spice", "-keyalg", "RSA", "-keysize", "2048", "-validity", "2",
      "-dname", s"CN=$cn", "-keystore", file.getPath, "-storetype", "JKS",
      "-storepass", password, "-keypass", password
    ).redirectErrorStream(true).start()
    val output = new String(process.getInputStream.readAllBytes())
    withClue(output)(process.waitFor() should be(0))
    file
  }

  private def install(file: File): Unit =
    Files.copy(file.toPath, keystore.toPath, StandardCopyOption.REPLACE_EXISTING)

  private def port: Int = server.config.listeners().collectFirst {
    case l: HttpsServerListener => l.port.getOrElse(0)
  }.getOrElse(fail("no HTTPS listener"))

  /** The subject of the certificate the server presents to a new TLS connection. */
  private def servedSubject(): String = {
    val trustAll = new X509TrustManager {
      override def checkClientTrusted(chain: Array[X509Certificate], authType: String): Unit = ()
      override def checkServerTrusted(chain: Array[X509Certificate], authType: String): Unit = ()
      override def getAcceptedIssuers: Array[X509Certificate] = Array.empty
    }
    val context = SSLContext.getInstance("TLS")
    context.init(null, Array[TrustManager](trustAll), new SecureRandom)
    val socket = context.getSocketFactory.createSocket("127.0.0.1", port).asInstanceOf[SSLSocket]
    try {
      socket.setSoTimeout(10000)
      socket.startHandshake()
      socket.getSession.getPeerCertificates.head.asInstanceOf[X509Certificate].getSubjectX500Principal.getName
    } finally socket.close()
  }

  "An HTTPS listener on 0.0.0.0" should {
    "start with the first certificate" in {
      install(generate("first.example"))
      server.config.clearListeners().addListeners(HttpsServerListener(
        host = "0.0.0.0",
        port = None,
        keyStore = KeyStore(path = keystore.getPath, password = password),
        enabled = true
      ))
      server.start().sync()
      servedSubject() should be("CN=first.example")
    }
    "serve the renewed certificate after reloadCertificates()" in {
      install(generate("renewed.example"))
      server.reloadCertificates().sync()
      servedSubject() should be("CN=renewed.example")
    }
    "stop the server" in {
      server.stop().sync()
      succeed
    }
  }
}
