package spice

import java.time.format.DateTimeFormatter
import java.time.{Instant, LocalDate, ZoneOffset, ZonedDateTime}

object Platform {
  val defaultUserAgent: Option[String] = Some("Spice-HttpClient")

  private val Days = Vector("Mon", "Tue", "Wed", "Thu", "Fri", "Sat", "Sun")
  private val Months = Vector("Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec")

  /** An HTTP date (`Sun, 06 Nov 1994 08:49:37 GMT`, RFC 1123); an RFC 850 one (`Sunday, 06-Nov-94 08:49:37 GMT`) is
    * read as well. */
  def parseHTTPDate(date: String): Option[Long] = try {
    Some(ZonedDateTime.parse(rfc1123(date.trim), DateTimeFormatter.RFC_1123_DATE_TIME).toInstant.toEpochMilli)
  } catch {
    case t: Throwable =>
      scribe.warn(s"Unable to parse date header: $date (${t.getMessage})")
      None
  }

  def toHTTPDate(time: Long): String = {
    val t = Instant.ofEpochMilli(time).atOffset(ZoneOffset.UTC)
    f"${Days(t.getDayOfWeek.getValue - 1)}, ${t.getDayOfMonth}%02d ${Months(t.getMonthValue - 1)} ${t.getYear}%04d " +
      f"${t.getHour}%02d:${t.getMinute}%02d:${t.getSecond}%02d GMT"
  }

  private val RFC850 = """[A-Za-z]+, (\d{1,2})-([A-Za-z]{3})-(\d{2,4}) (\d{2}:\d{2}:\d{2}) (.+)""".r

  /** An RFC 850 date as RFC 1123, a two-digit year read as the nearest that is not more than 50 years ahead (RFC 9110);
    * any other is left as it is. */
  private def rfc1123(date: String): String = date match {
    case RFC850(day, month, year, time, zone) =>
      val y = if (year.length == 2) {
        val now = LocalDate.now(ZoneOffset.UTC).getYear
        val candidate = now / 100 * 100 + year.toInt
        if (candidate > now + 50) candidate - 100 else candidate
      } else {
        year.toInt
      }
      val m = Months.indexWhere(_.equalsIgnoreCase(month)) + 1
      val weekday = Days(LocalDate.of(y, m, day.toInt).getDayOfWeek.getValue - 1)
      s"$weekday, $day ${Months(m - 1)} $y $time $zone"
    case other => other
  }
}
