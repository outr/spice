package spice.http.client

import scala.scalanative.unsafe.*

/** The parts of libcurl the client uses: the easy and multi interfaces, MIME forms and WebSockets (curl 7.86 on). */
@link("curl")
@extern
private[client] object LibCurl {
  def curl_global_init(flags: CLong): CInt = extern

  def curl_easy_init(): Ptr[Byte] = extern
  def curl_easy_cleanup(curl: Ptr[Byte]): Unit = extern
  def curl_easy_setopt(curl: Ptr[Byte], option: CInt, vargs: Any*): CInt = extern
  def curl_easy_getinfo(curl: Ptr[Byte], info: CInt, vargs: Any*): CInt = extern
  def curl_easy_pause(curl: Ptr[Byte], bitmask: CInt): CInt = extern
  def curl_easy_strerror(code: CInt): CString = extern

  def curl_slist_append(list: Ptr[Byte], string: CString): Ptr[Byte] = extern
  def curl_slist_free_all(list: Ptr[Byte]): Unit = extern

  def curl_mime_init(curl: Ptr[Byte]): Ptr[Byte] = extern
  def curl_mime_free(mime: Ptr[Byte]): Unit = extern
  def curl_mime_addpart(mime: Ptr[Byte]): Ptr[Byte] = extern
  def curl_mime_name(part: Ptr[Byte], name: CString): CInt = extern
  def curl_mime_filename(part: Ptr[Byte], filename: CString): CInt = extern
  def curl_mime_type(part: Ptr[Byte], mimetype: CString): CInt = extern
  def curl_mime_data(part: Ptr[Byte], data: Ptr[Byte], datasize: CSize): CInt = extern
  def curl_mime_filedata(part: Ptr[Byte], filename: CString): CInt = extern
  def curl_mime_headers(part: Ptr[Byte], headers: Ptr[Byte], takeOwnership: CInt): CInt = extern

  def curl_multi_init(): Ptr[Byte] = extern
  def curl_multi_add_handle(multi: Ptr[Byte], curl: Ptr[Byte]): CInt = extern
  def curl_multi_remove_handle(multi: Ptr[Byte], curl: Ptr[Byte]): CInt = extern
  def curl_multi_perform(multi: Ptr[Byte], running: Ptr[CInt]): CInt = extern
  /** Waits for activity on the transfers or `extraFds`, at most `timeoutMs`, or until woken. */
  @blocking
  def curl_multi_poll(multi: Ptr[Byte], extraFds: Ptr[Curl.WaitFd], extraNfds: CUnsignedInt, timeoutMs: CInt,
                      numfds: Ptr[CInt]): CInt = extern
  def curl_multi_wakeup(multi: Ptr[Byte]): CInt = extern
  def curl_multi_info_read(multi: Ptr[Byte], msgsInQueue: Ptr[CInt]): Ptr[Curl.Msg] = extern

  def curl_ws_recv(curl: Ptr[Byte], buffer: Ptr[Byte], buflen: CSize, recv: Ptr[CSize],
                   meta: Ptr[Ptr[Curl.WsFrame]]): CInt = extern
  def curl_ws_send(curl: Ptr[Byte], buffer: Ptr[Byte], buflen: CSize, sent: Ptr[CSize], fragsize: Long,
                   flags: CUnsignedInt): CInt = extern
}
