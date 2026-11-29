package spice.http.client

import scala.scalanative.unsafe.*

/** An easy handle in [[CurlDriver]]'s multi handle, and what curl tells it. Everything here is called on the driver's
  * thread. */
private[client] trait CurlHandle {
  def id: Long
  def easy: Ptr[Byte]

  /** A line of the response's head, its line break included. False aborts the transfer. */
  def header(line: Array[Byte]): Boolean = true

  /** `length` bytes of the body at `data`: answers `length` once they are taken, [[Curl.WriteFuncPause]] to have curl
    * hold them until resumed, or anything else to abort. */
  def write(data: Ptr[Byte], length: CSize): CSize = length

  /** The bytes moved so far, both ways: called at least once a second. */
  def progress(total: Long): Unit = ()

  /** When this times out, in epoch milliseconds, or zero if it does not. */
  def deadline: Long = 0L

  /** The deadline has passed. */
  def expired(): Unit = ()

  /** curl is finished with the transfer, `code` saying how it went. */
  def done(code: Int): Unit

  /** It could not be started. */
  def failed(throwable: Throwable): Unit
}
