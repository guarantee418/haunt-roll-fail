package hrf.gg

import java.nio.file.{Path, Paths}

// Whose turn it is in each online game (2026-11-20, so the player's active games list can highlight those waiting on them).
// The server can't work it out, as it doesn't run the games: each client, once it has read the whole log and reached a
// question, posts which seats (factions as the lobby's "user" lines write them) are asked, with the number of log entries it
// has read (POST /turn/<user>/<secret>/<game journal>). A report for fewer entries than the last one kept is dropped, unless
// the log has since been shortened by a fix.
//
// File turns.tsv in the server's working directory: game journal, entries, the factions asked (space-separated), and why each is
// asked ("<faction>=<reason>", space-separated; 2026-11-21, the Discord turn pings' reasons, TurnPings.reasonOf), and "fan" for a
// game with fan content, which counts toward no rating (MetaGame.rankingFan; the report's fifth line), for the Unranked Games folder
// of Play Online (2026-11-21).
object Turns {
    import Backup.{rows, row, write, lines}

    val file : Path = Paths.get("turns.tsv").toAbsolutePath

    private var turns : Map[String, (Int, List[String])] =
        rows(file).collect { case j :: n :: ff :: _ if n.forall(_.isDigit) && n.nonEmpty => j -> (n.toInt, ff.split(" ").toList.filter(_.nonEmpty)) }.toMap

    private var reasons : Map[String, Map[String, String]] =
        rows(file).collect { case j :: _ :: _ :: rr :: _ => j -> rr.split(" ").toList.map(_.split("=", 2).toList).collect { case s :: r :: Nil => s -> r }.toMap }.toMap

    private var fans : Set[String] =
        rows(file).collect { case j :: _ :: _ :: _ :: "fan" :: _ => j }.toSet

    // (reports are taken one at a time under this lock, not Turns' own, so TurnPings.report is called with Turns unlocked: TurnPings'
    // sweep holds TurnPings and asks Turns for reasons, and a report holding Turns while waiting for TurnPings froze the server,
    // a deadlock in the watchdog's thread dump of 2026-12-02 20:20 UTC. The lock order is now reportLock, TurnPings, Turns)
    private val reportLock = new Object

    // entries: the number of entries the game's log has now
    def report(journal : String, n : Int, factions : List[String], entries : => Int, why : Map[String, String] = Map(), fan : Boolean = false) : Unit = reportLock.synchronized {
        if (record(journal, n, factions, entries, why, fan))
            TurnPings.report(journal, n, factions)
    }

    // keeps the report; true when it is a new turn, for TurnPings
    private def record(journal : String, n : Int, factions : List[String], entries : => Int, why : Map[String, String], fan : Boolean) : Boolean = synchronized {
        val keep = turns.get(journal) match {
            case Some((m, _)) if m > n => m > entries
            case _ => true
        }

        // (the reasons kept with the report they came with; a report of the same turn with reasons, from a newer client, adds them)
        val again = turns.get(journal).contains((n, factions))
        // (every open page reports the same turn, and a page left open since before a deploy gives a reason with less in it:
        // "defend/LC" where a newer one gave "defend/LC/KD", and the last report used to win, so a ping named no attacker
        // (2026-11-23). For the same turn, a seat's reason that the kept one extends doesn't replace it)
        val merged = if (!again) why else {
            val old = reasons.getOrElse(journal, Map())
            // (nor one the kept one names more fully: "supply/US" after "supply/US:Mechanized_Company", the Commander or leader after the
            // colon, 2026-12-11: a ping named no Commander)
            old ++ why.filter { case (s, w) => !old.get(s).exists(o => o.startsWith(w + "/") || o.startsWith(w + ":")) }
        }
        if (keep && (!again || (merged.nonEmpty && !reasons.get(journal).contains(merged)) || fans.contains(journal) != fan)) {
            turns += journal -> (n, factions)
            reasons += journal -> merged
            fans = if (fan) fans + journal else fans - journal
            write(file, lines(turns.toList.sortBy(_._1).map { case (j, (n, ff)) => row(j, n, ff.mkString(" "), reasons.getOrElse(j, Map()).toList.sorted.map { case (s, r) => s + "=" + r }.mkString(" "), if (fans.contains(j)) "fan" else "") }))
            !again
        }
        else
            false
    }

    def asked(journal : String) : List[String] = synchronized { turns.get(journal).map(_._2).getOrElse(Nil) }

    // why a seat is asked in the last report kept ("defend/MC", ...), if its client said
    def reason(journal : String, seat : String) : Option[String] = synchronized { reasons.get(journal).flatMap(_.get(seat)) }

    // every seat's reason in the last report kept, as "<seat>=<reason>" (the "pings" change)
    def reasonsOf(journal : String) : String = synchronized { reasons.getOrElse(journal, Map()).toList.sorted.map { case (s, r) => s + "=" + r }.mkString(" ") }

    // Finished games (2026-12-09): a client reaching the end reports a turn asking nobody with the eighth line "over", and the game
    // is listed under Completed Games even with no result reported (a game against a bot reports none, as the rankings take people on
    // two sides: Fjord of Longship, a Northgard game against Robotos, stayed among its player's active games after it ended). Kept with
    // the entries read then; a later report without it, for more entries or after an undo shortened the log, takes it back.
    // File finished.tsv: game journal, entries
    val finishedFile : Path = Paths.get("finished.tsv").toAbsolutePath

    private var finishedAt : Map[String, Int] =
        rows(finishedFile).collect { case j :: n :: _ if n.nonEmpty && n.forall(_.isDigit) => j -> n.toInt }.toMap

    def setFinished(journal : String, n : Int, over : Boolean, entries : => Int) : Unit = synchronized {
        val before = finishedAt
        if (over)
            finishedAt += journal -> n
        else
            finishedAt.get(journal).foreach { m => if (n > m || entries < m) finishedAt -= journal }
        if (finishedAt != before)
            write(finishedFile, lines(finishedAt.toList.sortBy(_._1).map { case (j, n) => row(j, n) }))
    }

    def finished(journal : String) : Boolean = synchronized { finishedAt.contains(journal) }

    // the last report said the game has fan content
    def fan(journal : String) : Boolean = synchronized { fans.contains(journal) }

    // the last report kept: the entries read and the factions asked
    def last(journal : String) : Option[(Int, List[String])] = synchronized { turns.get(journal) }

    def all : Map[String, (Int, List[String])] = synchronized { turns }

    // Each game's overview (2026-11-22): the icons Play Online's games list shows for it, its map and factions (Meta.overview in the
    // client), as the last client reporting a turn gave them. File overviews.tsv: game journal, the icon names (space-separated)
    val overviewFile : Path = Paths.get("overviews.tsv").toAbsolutePath

    private var overviews : Map[String, List[String]] =
        rows(overviewFile).collect { case j :: ii :: _ => j -> ii.split(" ").toList.filter(_.nonEmpty) }.toMap

    def setOverview(journal : String, icons : List[String]) : Unit = synchronized {
        // (a page still running the client from before the portraits, 2026-12-11, gives the same seats as plain glyphs: it doesn't
        // take the portraits away (Company of Heroes' Commanders, Arcs' leaders), as a player keeps a Commander or leader once picked)
        def rings(ii : List[String]) = ii.count(_.startsWith("ring:"))
        val older = overviews.get(journal).exists(o => rings(o) > 0 && rings(icons) == 0 && o.size == icons.size)
        if (icons.nonEmpty && !older && !overviews.get(journal).contains(icons)) {
            overviews += journal -> icons
            write(overviewFile, lines(overviews.toList.sortBy(_._1).map { case (j, ii) => row(j, ii.mkString(" ")) }))
        }
    }

    def overview(journal : String) : List[String] = synchronized { overviews.getOrElse(journal, Nil) }

    // Each game's progress (2026-11-22), for the tournament's status posts (Tournament.status): "r<round>" and "<seat>:<faction>:<score>"
    // for each faction (Meta.status in the client), as the last client reporting a turn gave it. File statuses.tsv: game journal, the tokens
    val statusFile : Path = Paths.get("statuses.tsv").toAbsolutePath

    private var statuses : Map[String, List[String]] =
        rows(statusFile).collect { case j :: ss :: _ => j -> ss.split(" ").toList.filter(_.nonEmpty) }.toMap

    def setStatus(journal : String, tokens : List[String]) : Unit = synchronized {
        if (tokens.nonEmpty && !statuses.get(journal).contains(tokens)) {
            statuses += journal -> tokens
            write(statusFile, lines(statuses.toList.sortBy(_._1).map { case (j, ss) => row(j, ss.mkString(" ")) }))
        }
    }

    def status(journal : String) : List[String] = synchronized { statuses.getOrElse(journal, Nil) }
}
