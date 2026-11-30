package spec

import scala.scalanative.unsafe.*

/** The few calls of OpenSSL's libssl a TLS server needs, for [[TlsTestServer]]. */
@link("ssl")
@extern
object LibSsl {
  def TLS_server_method(): Ptr[Byte] = extern
  def SSL_CTX_new(method: Ptr[Byte]): Ptr[Byte] = extern
  def SSL_CTX_free(ctx: Ptr[Byte]): Unit = extern
  def SSL_CTX_use_certificate_file(ctx: Ptr[Byte], file: CString, tpe: CInt): CInt = extern
  def SSL_CTX_use_PrivateKey_file(ctx: Ptr[Byte], file: CString, tpe: CInt): CInt = extern
  def SSL_new(ctx: Ptr[Byte]): Ptr[Byte] = extern
  def SSL_free(ssl: Ptr[Byte]): Unit = extern
  def SSL_set_fd(ssl: Ptr[Byte], fd: CInt): CInt = extern
  def SSL_accept(ssl: Ptr[Byte]): CInt = extern
  def SSL_read(ssl: Ptr[Byte], buf: Ptr[Byte], num: CInt): CInt = extern
  def SSL_write(ssl: Ptr[Byte], buf: Ptr[Byte], num: CInt): CInt = extern
  def SSL_shutdown(ssl: Ptr[Byte]): CInt = extern
}
