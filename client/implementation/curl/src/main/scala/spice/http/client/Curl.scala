package spice.http.client

import scala.scalanative.unsafe.*
import scala.scalanative.unsigned.*

/** libcurl's constants and structures, as curl.h, multi.h and websockets.h define them. */
private[client] object Curl {
  /** `struct curl_waitfd`: a socket, the events to wait for and the events that came. */
  type WaitFd = CStruct3[CInt, CShort, CShort]
  /** `struct CURLMsg`: what happened (1 is done), the easy handle, and its result code in the union. */
  type Msg = CStruct3[CInt, Ptr[Byte], CInt]
  /** `struct curl_ws_frame`: age, flags, offset, bytes left of the frame, and the length of this part. */
  type WsFrame = CStruct5[CInt, CInt, Long, Long, CSize]

  final val GlobalDefault = 3L

  private final val OptLong = 0
  private final val OptObject = 10000
  private final val OptFunction = 20000
  private final val OptOffT = 30000

  final val CURLOPT_WRITEDATA = OptObject + 1
  final val CURLOPT_URL = OptObject + 2
  final val CURLOPT_PROXY = OptObject + 4
  final val CURLOPT_ERRORBUFFER = OptObject + 10
  final val CURLOPT_WRITEFUNCTION = OptFunction + 11
  final val CURLOPT_POSTFIELDS = OptObject + 15
  final val CURLOPT_HTTPHEADER = OptObject + 23
  final val CURLOPT_HEADERDATA = OptObject + 29
  final val CURLOPT_CUSTOMREQUEST = OptObject + 36
  final val CURLOPT_NOPROGRESS = OptLong + 43
  final val CURLOPT_NOBODY = OptLong + 44
  final val CURLOPT_POST = OptLong + 47
  final val CURLOPT_FOLLOWLOCATION = OptLong + 52
  final val CURLOPT_XFERINFODATA = OptObject + 57
  final val CURLOPT_SSL_VERIFYPEER = OptLong + 64
  final val CURLOPT_MAXREDIRS = OptLong + 68
  final val CURLOPT_HEADERFUNCTION = OptFunction + 79
  final val CURLOPT_SSL_VERIFYHOST = OptLong + 81
  final val CURLOPT_NOSIGNAL = OptLong + 99
  final val CURLOPT_PROXYTYPE = OptLong + 101
  final val CURLOPT_POSTFIELDSIZE_LARGE = OptOffT + 120
  final val CURLOPT_CONNECT_ONLY = OptLong + 141
  final val CURLOPT_CONNECTTIMEOUT_MS = OptLong + 156
  final val CURLOPT_COPYPOSTFIELDS = OptObject + 165
  final val CURLOPT_PROXYUSERNAME = OptObject + 175
  final val CURLOPT_PROXYPASSWORD = OptObject + 176
  final val CURLOPT_RESOLVE = OptObject + 203
  final val CURLOPT_XFERINFOFUNCTION = OptFunction + 219
  final val CURLOPT_PRIVATE = OptObject + 103
  final val CURLOPT_SUPPRESS_CONNECT_HEADERS = OptLong + 265
  final val CURLOPT_MIMEPOST = OptObject + 269
  final val CURLOPT_REDIR_PROTOCOLS_STR = OptObject + 319

  final val CURLINFO_RESPONSE_CODE = 0x200000 + 2
  final val CURLINFO_REQUEST_SIZE = 0x200000 + 12
  final val CURLINFO_CONNECT_TIME = 0x300000 + 5
  final val CURLINFO_PRIVATE = 0x100000 + 21
  final val CURLINFO_ACTIVESOCKET = 0x500000 + 44

  final val CURLPROXY_HTTP = 0L
  final val CURLPROXY_SOCKS5_HOSTNAME = 7L

  final val CURLE_OK = 0
  final val CURLE_COULDNT_RESOLVE_PROXY = 5
  final val CURLE_COULDNT_RESOLVE_HOST = 6
  final val CURLE_COULDNT_CONNECT = 7
  final val CURLE_OPERATION_TIMEDOUT = 28
  final val CURLE_AGAIN = 81

  final val CURLMSG_DONE = 1
  final val WriteFuncPause: CSize = 0x10000001L.toCSize
  final val CURLPAUSE_CONT = 0

  final val CURL_WAIT_POLLIN: CShort = 0x0001.toShort
  final val CURL_WAIT_POLLOUT: CShort = 0x0004.toShort

  final val CURLWS_TEXT = 1 << 0
  final val CURLWS_BINARY = 1 << 1
  final val CURLWS_CONT = 1 << 2
  final val CURLWS_CLOSE = 1 << 3
  final val CURLWS_PING = 1 << 4
  final val CURLWS_PONG = 1 << 6
}
