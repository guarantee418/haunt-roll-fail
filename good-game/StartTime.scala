package hrf.gg

import java.nio.file.Files
import java.time._
import java.time.format.{DateTimeFormatter, TextStyle}
import java.util.Locale

import Backup.{row, rows}

// START TIMES (asked for on 2026-12-01: "for root, when people host live games, allow them to select a time and have the time use
// the discord tool that shows everyone their time zone time"): /root-live (once /root) takes `start` and `timezone`. Discord never tells a bot anyone's
// time zone, so the host's is the `timezone` given (suggested by city as it is typed), else the one they gave last time
// (`lfg-zones.tsv` in TurnPings.dir), else UTC. `start` is read in that zone (`parse`: 8pm, 19:30, Fri 8pm, tomorrow 20:00,
// Dec 5 19:00, 2026-12-05 19:30, in 2h, or a pasted Discord timestamp <t:...> or Unix time), and suggested back as it is typed
// (`autocomplete`), so the host sees what was understood. The post shows it with Discord's timestamp tags (`line`), which each
// reader's Discord shows in their own time zone. At the time, the bot reminds the players under the post (Lfg.remind).
object StartTime {
    val zones = TurnPings.dir.resolve("lfg-zones.tsv")
    val utc = ZoneId.of("UTC")

    // the time zone a Discord user gave last, if any
    def zoneOf(uid : String) : Option[ZoneId] = rows(zones).filter(_.headOption.contains(uid)).lastOption.flatMap(_.lift(1)).flatMap(zone)

    def remember(uid : String, z : ZoneId) = synchronized {
        if (!zoneOf(uid).contains(z)) {
            Files.createDirectories(zones.getParent)
            Ranking.append(zones, row(uid, z.getId))
        }
    }

    def zone(s : String) : Option[ZoneId] = scala.util.Try(ZoneId.of(s.trim)).toOption.orElse(aliases.get(s.trim.toLowerCase).map(ZoneId.of))

    // the zones offered: the Region/City ones, and UTC
    val regions = Set("Africa", "America", "Antarctica", "Asia", "Atlantic", "Australia", "Europe", "Indian", "Pacific")
    lazy val all : List[String] = "UTC" :: scala.jdk.CollectionConverters.SetHasAsScala(ZoneId.getAvailableZoneIds).asScala.toList
        .filter(z => z.split('/').headOption.exists(regions.contains) && !z.contains("GMT")).sorted

    // abbreviations and names people type, to a zone
    val aliases = Map(
        "et" -> "America/New_York", "est" -> "America/New_York", "edt" -> "America/New_York", "eastern" -> "America/New_York",
        "ct" -> "America/Chicago", "cst" -> "America/Chicago", "cdt" -> "America/Chicago", "central" -> "America/Chicago",
        "mt" -> "America/Denver", "mst" -> "America/Denver", "mdt" -> "America/Denver", "mountain" -> "America/Denver",
        "pt" -> "America/Los_Angeles", "pst" -> "America/Los_Angeles", "pdt" -> "America/Los_Angeles", "pacific" -> "America/Los_Angeles",
        "akst" -> "America/Anchorage", "hst" -> "Pacific/Honolulu", "ast" -> "America/Halifax", "nst" -> "America/St_Johns",
        "gmt" -> "Europe/London", "bst" -> "Europe/London", "uk" -> "Europe/London", "wet" -> "Europe/Lisbon",
        "cet" -> "Europe/Paris", "cest" -> "Europe/Paris", "eet" -> "Europe/Athens", "eest" -> "Europe/Athens", "msk" -> "Europe/Moscow",
        "ist" -> "Asia/Kolkata", "india" -> "Asia/Kolkata", "jst" -> "Asia/Tokyo", "kst" -> "Asia/Seoul", "sgt" -> "Asia/Singapore",
        "hkt" -> "Asia/Hong_Kong", "china" -> "Asia/Shanghai", "aest" -> "Australia/Sydney", "aedt" -> "Australia/Sydney",
        "acst" -> "Australia/Adelaide", "awst" -> "Australia/Perth", "nzst" -> "Pacific/Auckland", "nzdt" -> "Pacific/Auckland",
        "brt" -> "America/Sao_Paulo", "brazil" -> "America/Sao_Paulo", "art" -> "America/Argentina/Buenos_Aires", "utc" -> "UTC", "z" -> "UTC")

    val popular = List("America/New_York", "America/Chicago", "America/Denver", "America/Los_Angeles", "Europe/London", "Europe/Paris",
        "Europe/Berlin", "America/Sao_Paulo", "Asia/Kolkata", "Asia/Tokyo", "Australia/Sydney", "UTC")

    def city(z : String) = if (z == "UTC") "UTC" else z.split('/').last.replace('_', ' ')

    val clock = DateTimeFormatter.ofPattern("h:mm a", Locale.US)
    val full = DateTimeFormatter.ofPattern("EEE MMM d, h:mm a", Locale.US)

    // a zone as suggested: "New York (America/New_York), now 11:34 AM"
    def zoneChoice(z : String, now : Instant) = (city(z) + (if (z == "UTC") "" else " (" + z + ")") + ", now " + clock.format(now.atZone(ZoneId.of(z))), z)

    def zoneChoices(typed : String, remembered : Option[ZoneId], now : Instant) : List[(String, String)] = {
        val q = typed.trim.toLowerCase.replace('_', ' ')
        val found =
            if (q.isEmpty) (remembered.map(_.getId).toList ++ popular).distinct
            else (aliases.get(q).toList ++ all.filter(z => city(z).toLowerCase.startsWith(q)) ++ all.filter(z => z.toLowerCase.replace('_', ' ').contains(q))).distinct
        found.filter(all.contains).take(25).map(zoneChoice(_, now))
    }

    // how long until then: "in 3 days", "in 2 hours", "in 40 minutes"
    def until(t : Instant, now : Instant) = {
        val m = (Duration.between(now, t).toMinutes + 1).max(0)
        def n(x : Long, w : String) = x + " " + w + (if (x == 1) "" else "s")
        if (m < 90) "in " + n(m, "minute") else if (m < 48 * 60) "in " + n((m + 30) / 60, "hour") else "in " + n((m + 12 * 60) / (24 * 60), "day")
    }

    val months = List("jan", "feb", "mar", "apr", "may", "jun", "jul", "aug", "sep", "oct", "nov", "dec")
    val days = List("mon", "tue", "wed", "thu", "fri", "sat", "sun")

    // the time a host typed, read in their zone: Left with what's wrong, Right with the time (in the future, at most 60 days off)
    def parse(text : String, z : ZoneId, now : Instant) : Either[String, Instant] = {
        var s = " " + text.toLowerCase.replace(",", " ").replace(".", " ").replaceAll("\\s+", " ").trim + " "
        val today = now.atZone(z).toLocalDate

        def take(r : String) : Option[scala.util.matching.Regex.Match] = r.r.findFirstMatchIn(s).map { m => s = s.substring(0, m.start) + " " + s.substring(m.end) ; m }

        val result : Option[Instant] =
            // a Discord timestamp, or Unix seconds
            take("<t:(\\d{9,11})(:[a-z])?>").orElse(take(" (\\d{9,11}) ")).map(m => Instant.ofEpochSecond(m.group(1).toLong))
            .orElse {
                // in 2h, in 1 hour 30 minutes, in 90m
                if (s.trim == "now") Some(now)
                else if (s.trim.startsWith("in ")) {
                    val parts = "(\\d+(?:\\s\\d+)?)\\s?(d|days?|h|hrs?|hours?|m|mins?|minutes?)\\b".r.findAllMatchIn(s.trim.drop(3)).toList
                    if (parts.isEmpty) None
                    else Some(parts.foldLeft(now) { case (t, m) =>
                        val x = m.group(1).replace(" ", ".").toDouble
                        t.plusSeconds((x * (m.group(2).head match { case 'd' => 86400 ; case 'h' => 3600 ; case _ => 60 })).toLong)
                    })
                }
                else {
                    // the time of day: 8pm, 8:30 pm, 20:00, 20h, noon, midnight
                    val time = take(" noon ").map(_ => LocalTime.NOON).orElse(take(" midnight ").map(_ => LocalTime.MIDNIGHT))
                        .orElse(take(" (\\d{1,2})(?::(\\d{2}))? ?(am|pm|a|p) ").flatMap { m =>
                            val h = m.group(1).toInt ; val mm = Option(m.group(2)).map(_.toInt).getOrElse(0)
                            if (h < 1 || h > 12 || mm > 59) None else Some(LocalTime.of(h % 12 + (if (m.group(3).startsWith("p")) 12 else 0), mm))
                        })
                        .orElse(take(" (\\d{1,2})(?::|h)(\\d{2})? ").flatMap { m =>
                            val h = m.group(1).toInt ; val mm = Option(m.group(2)).map(_.toInt).getOrElse(0)
                            if (h > 23 || mm > 59) None else Some(LocalTime.of(h, mm))
                        })
                    // the day: today, tomorrow, a weekday, 2026-12-05, Dec 5, 5 Dec, December 5 2026
                    val date : Option[Option[LocalDate]] =
                        take(" today | tonight ").map(_ => Some(today))
                        .orElse(take(" tomorrow | tmrw | tmr ").map(_ => Some(today.plusDays(1))))
                        .orElse(take(" (\\d{4})-(\\d{1,2})-(\\d{1,2}) ").map(m => scala.util.Try(LocalDate.of(m.group(1).toInt, m.group(2).toInt, m.group(3).toInt)).toOption))
                        .orElse(take(" (?:next )?(mon|tue|wed|thu|fri|sat|sun)[a-z]* ").map { m =>
                            val d = DayOfWeek.of(days.indexOf(m.group(1)) + 1)
                            Some(today.`with`(java.time.temporal.TemporalAdjusters.nextOrSame(d)))
                        })
                        .orElse(take(" (jan|feb|mar|apr|may|jun|jul|aug|sep|oct|nov|dec)[a-z]* (\\d{1,2})(?:st|nd|rd|th)?(?: (\\d{4}))? ").map(m => (months.indexOf(m.group(1)) + 1, m.group(2).toInt, Option(m.group(3))))
                            .orElse(take(" (\\d{1,2})(?:st|nd|rd|th)? (jan|feb|mar|apr|may|jun|jul|aug|sep|oct|nov|dec)[a-z]*(?: (\\d{4}))? ").map(m => (months.indexOf(m.group(2)) + 1, m.group(1).toInt, Option(m.group(3)))))
                            .map { case (mo, d, y) => scala.util.Try {
                                val first = LocalDate.of(y.map(_.toInt).getOrElse(today.getYear), mo, d)
                                if (y.isEmpty && first.isBefore(today)) first.plusYears(1) else first
                            }.toOption })
                    take(" (at|on|the) ")
                    if (s.trim.nonEmpty || time.isEmpty || date.exists(_.isEmpty)) None
                    else {
                        val t = time.get
                        val d = date.flatten.getOrElse(if (LocalDateTime.of(today, t).atZone(z).toInstant.isAfter(now)) today else today.plusDays(1))
                        Some(LocalDateTime.of(d, t).atZone(z).toInstant)
                    }
                }
            }

        result match {
            case None => Left("I couldn't read \"" + text.take(40) + "\": try 8pm, 19:30, Fri 8pm, tomorrow 20:00, Dec 5 7pm or in 2h")
            case Some(t) if t.isBefore(now.minusSeconds(60)) => Left(full.format(t.atZone(z)) + " (" + city(z.getId) + " time) has passed")
            case Some(t) if t.isAfter(now.plus(Duration.ofDays(60))) => Left(full.format(t.atZone(z)) + " is more than 60 days away")
            case Some(t) => Right(t)
        }
    }

    // the suggestion as the host types: what was understood, in their zone
    def suggest(text : String, z : ZoneId, zoneGiven : Boolean, now : Instant) : List[(String, String)] =
        if (text.trim.isEmpty) List("Type a time: 8pm, Fri 19:30, Dec 5 7pm, in 2h (" + city(z.getId) + " time)" -> "")
        else parse(text, z, now) match {
            case Right(t) => List((full.format(t.atZone(z)) + " " + city(z.getId) + " time, " + until(t, now) +
                (if (zoneGiven || z.getId != "UTC") "" else " (set timezone to change)"), text.take(100)))
            case Left(e) => List(("⚠️ " + e, text.take(100)))
        }

    // the line on the panel and the post, in each reader's own time zone
    def line(t : Long) = "⏰ **Starts** <t:" + t + ":F> (<t:" + t + ":R>)\n"

    // /root-live's two options, after the others
    val registration =
        ",{\"type\":3,\"name\":\"start\",\"description\":\"When a live game starts: 8pm, Fri 19:30, Dec 5 7pm, in 2h (shown in everyone's own time)\",\"required\":false,\"autocomplete\":true,\"max_length\":100}" +
        ",{\"type\":3,\"name\":\"timezone\",\"description\":\"Your time zone, for the start time: a city or ET, CET... (remembered for next time)\",\"required\":false,\"autocomplete\":true,\"max_length\":100}"

    def focused(data : Lfg.J) : Option[(String, String)] = data.get("options").collect { case l : List[_] => l.map(Lfg.obj) }.getOrElse(Nil)
        .find(_.get("focused").contains(true)).map(o => Lfg.str(o.get("name")) -> Lfg.str(o.get("value")))

    // the suggestions while /root-live's start or timezone is typed
    def autocomplete(uid : String, data : Lfg.J) : String = {
        val options = data.get("options").collect { case l : List[_] => l.map(Lfg.obj) }.getOrElse(Nil).map(o => Lfg.str(o.get("name")) -> Lfg.str(o.get("value"))).toMap
        val now = Instant.now()
        val given = options.get("timezone").flatMap(zone)
        val l = focused(data) match {
            case Some(("timezone", typed)) => zoneChoices(typed, zoneOf(uid), now)
            case Some(("start", typed)) => suggest(typed, given.orElse(zoneOf(uid)).getOrElse(utc), given.nonEmpty, now)
            case _ => Nil
        }
        "{\"type\":8,\"data\":{\"choices\":[" + l.take(25).map { case (n, v) => "{\"name\":" + Lfg.json(LfgSetup.cut(n, 100)) + ",\"value\":" + Lfg.json(v.take(100)) + "}" }.mkString(",") + "]}}"
    }

    // the start time a /root-live gave: None for none, Left with what's wrong; the zone given is remembered
    def of(uid : String, options : Map[String, Any]) : Option[Either[String, Long]] = {
        def opt(n : String) = options.get(n).flatMap(Option(_)).collect { case v : String => v.trim }.filter(_.nonEmpty)
        val given = opt("timezone")
        given.flatMap(zone) match {
            case None if given.nonEmpty => Some(Left("I don't know the time zone \"" + given.get.take(40) + "\": pick one of the suggestions (a city, or ET, CET...)."))
            case z =>
                z.foreach(remember(uid, _))
                opt("start").map(s => parse(s, z.orElse(zoneOf(uid)).getOrElse(utc), Instant.now()).map(_.getEpochSecond).left.map(_ + "."))
        }
    }
}
