package hrf.gg

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Paths}

// THE COMPANY OF HEROES LEADERBOARD IN DISCORD (2026-12-16, asked for by Bad Crow Games: "can you get the leaderboard in there as
// well?"): one message, the ladder as the site's Rankings show it, kept up to date in a Discord thread of its own ("Company of Heroes
// Leaderboard"): posted once, then edited in place a minute and a half after each ranked game's result comes in (after its final
// scores), and after a ranking change (a name renamed, merged, a game rated). Each board is a webhook:
//   - the main site's server: the webhook set by "tactics-leaderboard <url>" (a forum of its own), else the Company of Heroes turns
//     forum's (tactics-turns), where it is one more thread
//   - the Company of Heroes site's server (Bad Crow's): "tactics-site-leaderboard <url>", else the site's turns forum's
//     (tactics-site-turns, Sites.scala), one more thread beside the games'
// With neither set a board isn't kept. Its thread and message are kept in turns/leaderboard-<board>.tsv ("url hash, thread, message"):
// a webhook changed, or the message deleted in Discord, makes a new post. The tournament change "leaderboard" updates the boards now.
// The ratings are worked out here as the client's Elo does (Elo.compute in hrf.scala: start 1000, K 32 split over the other sides, a
// side rated by its people's average, fewer than 5 rated games provisional), from the same results (Ranking.list: no bot games, no
// unranked or fan ones), and the leagues are Company of Heroes 3's (rankingTiers in tactics/meta.scala). Nobody is pinged.
// Each game size is rated on its own (2026-12-17, Garrett: "Each type will get its own tab"): 1v1, 2v2, 3v3, 4v4, free-for-all and
// uneven teams (a 2v1), each a message of its own in the thread, in that order, as the site's Rankings have a tab for each (modeOf
// there). A team's rating is its players' average, as before. The board file's rows are "url hash, thread, message, mode"; a row
// without a mode (the one combined board of 2026-12-16) is the first mode's message, edited in place.
object Leaderboard {
    import Backup.{rows, row}

    // the user -> name typed in their lobby, for seats under no claimed name (set by GoodGame, which reads the database)
    @volatile var typed : Set[String] => Map[String, String] = _ => Map()

    case class Board(name : String, own : String, fallback : String) {
        def file = TurnPings.dir.resolve("leaderboard-" + name + ".tsv")
        def hook : Option[String] = TurnPings.slot(own).flatMap(TurnPings.hookOf).orElse(TurnPings.slot(fallback).flatMap(TurnPings.hookOf))
    }

    val boards = List(Board("main", "tactics-leaderboard", "tactics-turns"), Board("site", "tactics-site-leaderboard", "tactics-site-turns"))

    val metas = Set("tactics")
    val start = 1000.0
    val K = 32.0
    val provisional = 5
    val title = "Company of Heroes Leaderboard"

    case class Side(names : List[String], won : Boolean)

    // the game sizes, each its own ladder: the key the site's Rankings use (modeOf in hrf.scala) and the heading
    val modes = List("1v1" -> "1v1", "2v2" -> "2v2", "3v3" -> "3v3", "4v4" -> "4v4", "FFA" -> "Free-for-all", "Teams" -> "Uneven teams")

    // a game's size: one player a side, two sides (1v1) or more (free-for-all); two even teams of 2, 3 or 4; any other teams
    def modeOf(sides : List[Side]) : String = {
        val sizes = sides.map(_.names.size)
        if (sizes.forall(_ == 1)) (if (sizes.size == 2) "1v1" else "FFA")
        else if (sizes.size == 2 && sizes.distinct.size == 1 && sizes.head <= 4) sizes.head + "v" + sizes.head
        else "Teams"
    }
    case class Player(name : String, rating : Double, games : Int, wins : Int, factions : List[String])

    def unesc(s : String) = s.replace("\\t", "\t").replace("\\n", "\n").replace("\\\\", "\\")

    // Ranking.list's lines: game, time, title, "W:name/faction/seat/players/score,...;L:...", maybe ";X:fan"
    def results(text : String) : List[(String, List[Side], List[(String, String)])] = text.split('\n').toList.filter(_.nonEmpty).flatMap { line =>
        line.split('\t').toList.map(unesc) match {
            case _ :: time :: _ :: sides :: _ =>
                val parts = sides.split(';').toList
                val ss = parts.filter(s => s.startsWith("W:") || s.startsWith("L:")).map { s =>
                    val ee = s.drop(2).split(',').toList.filter(_.nonEmpty).map(_.split('/').toList)
                    (Side(ee.map(_.head).distinctBy(_.toLowerCase), s.startsWith("W:")), ee.collect { case n :: f :: _ => n -> f.replace('_', ' ') })
                }
                val names = ss.flatMap(_._1.names).map(_.toLowerCase)
                if (parts.contains("X:fan") || names.contains("*") || names.distinct.size != names.size || ss.size < 2) None
                else Some((time, ss.map(_._1), ss.flatMap(_._2)))
            case _ => None
        }
    }.sortBy(_._1).map(r => (r._1, r._2, r._3))

    def compute(text : String, mode : Option[String] = None) : List[Player] = {
        var rating = Map[String, Double]()
        var display = Map[String, String]()
        var games = Map[String, Int]()
        var wins = Map[String, Int]()
        var played = Map[String, List[String]]()

        results(text).filter(r => mode.forall(_ == modeOf(r._2))).foreach { case (_, sides, factions) =>
            def of(n : String) = rating.getOrElse(n.toLowerCase, start)
            def avg(l : List[String]) = l.map(of).sum / l.size
            val n = sides.size
            var delta = Map[String, Double]()
            for (w <- sides.filter(_.won); l <- sides.filterNot(_.won)) {
                val e = 1 / (1 + math.pow(10, (avg(l.names) - avg(w.names)) / 400))
                val d = K / (n - 1) * (1 - e)
                w.names.foreach(x => delta += x.toLowerCase -> (delta.getOrElse(x.toLowerCase, 0.0) + d))
                l.names.foreach(x => delta += x.toLowerCase -> (delta.getOrElse(x.toLowerCase, 0.0) - d))
            }
            sides.foreach(s => s.names.foreach { x =>
                val k = x.toLowerCase
                display += k -> x
                games += k -> (games.getOrElse(k, 0) + 1)
                if (s.won) wins += k -> (wins.getOrElse(k, 0) + 1)
            })
            factions.foreach { case (x, f) => played += x.toLowerCase -> (f :: played.getOrElse(x.toLowerCase, Nil)) }
            delta.foreach { case (k, d) => rating += k -> (rating.getOrElse(k, start) + d) }
        }

        display.keys.toList.map(k => Player(display(k), rating.getOrElse(k, start), games(k), wins.getOrElse(k, 0), played.getOrElse(k, Nil)))
            .sortBy(p => (p.games < provisional, -p.rating, p.name.toLowerCase))
    }

    // Company of Heroes 3's leagues, as tactics/meta.scala's rankingTiers: Challenger for the first five places at 1600 or more
    def league(rating : Double, place : Int) : String =
        if (rating >= 1600 && place < 5) "Challenger " + (place + 1)
        else List((1600, "Gold 1"), (1500, "Gold 2"), (1400, "Gold 3"), (1350, "Silver 1"), (1300, "Silver 2"), (1250, "Silver 3"),
            (1200, "Iron 1"), (1150, "Iron 2"), (1100, "Iron 3"), (1050, "Bronze 1"), (1000, "Bronze 2"), (800, "Bronze 3"),
            (600, "Brass 1"), (300, "Brass 2")).find(rating >= _._1).map(_._2).getOrElse("Brass 3")

    // the faction a player played most, by its emoji (the server's own: a webhook can't show the bot's)
    def icon(p : Player, away : Boolean) : String = if (away) "" else p.factions.groupBy(identity).toList.sortBy(x => (-x._2.size, x._1)).headOption
        .map(f => Tournament.withoutAppEmojis(TurnPings.factionIcon("tactics", f._1))).getOrElse("")

    def wl(p : Player) = p.games + (if (p.games == 1) " game" else " games") + ", " + p.wins + "–" + (p.games - p.wins)

    // one size's message, under Discord's 2000 characters (players past that are left to the site's Rankings); the first one has the
    // board's title and what it is, the last one the link to the site
    // away: a board in another server (Bad Crow's), where the main server's custom emojis don't show
    def text(players : List[Player], link : String, away : Boolean, mode : String, first : Boolean, last : Boolean) : String = {
        val placed = players.filter(_.games >= provisional)
        val placing = players.filter(_.games < provisional)
        val medals = List("🥇", "🥈", "🥉")
        val heading = modes.find(_._1 == mode).map(_._2).getOrElse(mode)
        val head = (if (first) "## 🎖️ " + title + "\nElo from every ranked online game of Company of Heroes on " + link.split('/').take(3).mkString("/").stripPrefix("https://") +
            ", each game size rated on its own (a team by its players' average), everyone starting at 1000 (Bronze 2). Updated after each ranked game, last <t:" + (System.currentTimeMillis / 1000) + ":R>.\n\n" else "") +
            "### " + heading + "\n"
        val ranked = placed.zipWithIndex.map { case (p, i) =>
            (if (i < 3) medals(i) else "`" + (i + 1) + ".`") + " " + icon(p, away) + "**" + p.name + "** · " + p.rating.round + " · " + league(p.rating, i) + " · " + wl(p)
        }
        val unplaced = placing.sortBy(p => (-p.games, -p.rating)).map(p => "▫️ " + icon(p, away) + p.name + " · " + p.rating.round + "? · " + wl(p))
        val foot = if (last) "\n[Full rankings, stats and every player's games](<" + link + ">)" else ""

        val b = new StringBuilder(head)
        if (players.isEmpty)
            b ++= (if (mode == "Teams") "No ranked games with uneven teams yet." else "No ranked " + heading.take(1).toLowerCase + heading.drop(1) + " games yet.") + "\n"
        def add(lines : List[String], heading : String) = if (lines.nonEmpty) {
            val h = heading + "\n"
            if (b.length + h.length + lines.head.length + foot.length < 1900) {
                b ++= h
                var left = lines
                while (left.nonEmpty && b.length + left.head.length + 1 + foot.length + 40 < 1900) {
                    b ++= left.head + "\n"
                    left = left.tail
                }
                if (left.nonEmpty)
                    b ++= "…and " + left.size + " more\n"
            }
        }
        add(ranked, "**Ladder**")
        add(unplaced, (if (ranked.nonEmpty) "\n" else "") + "**Placement** (fewer than " + provisional + " ranked games)")
        b ++= foot
        b.toString
    }

    def link(board : Board) : String = board.name match {
        case "site" => Sites.all.find(_.meta == "tactics").map(s => "https://" + s.host + "/play/tactics/rankings").getOrElse(Tournament.site + "/play/tactics/rankings")
        case _ => Tournament.site + "/play/tactics/rankings"
    }

    lazy val client = java.net.http.HttpClient.newHttpClient()

    def send(method : String, url : String, body : String) : java.net.http.HttpResponse[String] = {
        val request = java.net.http.HttpRequest.newBuilder(java.net.URI.create(url)).timeout(java.time.Duration.ofSeconds(15))
            .header("Content-Type", "application/json").method(method, java.net.http.HttpRequest.BodyPublishers.ofString(body, UTF_8)).build()
        var r = client.send(request, java.net.http.HttpResponse.BodyHandlers.ofString(UTF_8))
        var tries = 0
        while (r.statusCode == 429 && tries < 3) {
            val wait = "\"retry_after\"\\s*:\\s*([0-9.]+)".r.findFirstMatchIn(r.body).flatMap(_.group(1).toDoubleOption).getOrElse(2.0)
            Thread.sleep((wait.min(30.0) * 1000).toLong + 250)
            r = client.send(request, java.net.http.HttpResponse.BodyHandlers.ofString(UTF_8))
            tries += 1
        }
        r
    }

    def hash(url : String) = Ranking.sha(url).take(16)

    // the board's messages, one a size, posted or edited; a word on what happened, for the change's .result
    def keep(board : Board, contents : List[(String, String)]) : String = board.hook match {
        case None => board.name + ": no webhook set"
        case Some(url) =>
            def body(content : String) = "{\"content\":" + Tournament.json(content) + ",\"allowed_mentions\":{\"parse\":[]},\"flags\":4}"
            def ok(r : java.net.http.HttpResponse[String]) = r.statusCode / 100 == 2
            def field(r : java.net.http.HttpResponse[String], name : String) = ("\"" + name + "\"\\s*:\\s*\"(\\d+)\"").r.findFirstMatchIn(r.body).map(_.group(1)).getOrElse("")

            // mode -> (thread, message); a row with no mode is the first mode's (the combined board before the sizes)
            val kept = rows(board.file).filter(r => r.size >= 3 && r(0) == hash(url)).map(r => r.lift(3).filter(_.nonEmpty).getOrElse(modes.head._1) -> (r(1), r(2))).toMap
            var thread = kept.values.map(_._1).find(_.nonEmpty)
            var done = List[String]()

            contents.foreach { case (mode, content) =>
                val edited = kept.get(mode).exists { case (t, message) =>
                    val r = send("PATCH", url + "/messages/" + message + (if (t.nonEmpty) "?thread_id=" + t else ""), body(content))
                    if (!ok(r)) println("Leaderboard " + board.name + " " + mode + " not edited: " + r.statusCode + " " + r.body.take(200))
                    ok(r)
                }

                if (edited)
                    done :+= mode + " updated"
                else {
                    // in the board's thread, else a new thread: a forum takes a post only as one; a text channel refuses thread_name,
                    // so it gets plain posts
                    val inOld = thread.map(t => send("POST", url + "?wait=true&thread_id=" + t, body(content))).filter(ok)
                    val (r, t) = inOld.map(r => (r, thread.get)).getOrElse {
                        val forum = send("POST", url + "?wait=true", body(content).stripSuffix("}") + ",\"thread_name\":" + Tournament.json(title) + "}")
                        if (ok(forum)) (forum, field(forum, "channel_id")) else (send("POST", url + "?wait=true", body(content)), "")
                    }
                    if (ok(r)) {
                        if (t.nonEmpty) thread = Some(t)
                        Files.createDirectories(board.file.getParent)
                        Ranking.append(board.file, row(hash(url), t, field(r, "id"), mode))
                        done :+= mode + " posted"
                    }
                    else {
                        println("Leaderboard " + board.name + " " + mode + " not posted: " + r.statusCode + " " + r.body.take(200))
                        done :+= mode + " not posted (" + r.statusCode + ")"
                    }
                }
            }
            board.name + ": " + done.mkString(", ")
    }

    def update() : String = synchronized {
        try {
            val list = Ranking.list(metas, typed)
            val ladders = modes.map(m => m._1 -> compute(list, Some(m._1)))
            boards.map(b => try keep(b, ladders.zipWithIndex.map { case ((m, players), i) => m -> text(players, link(b), b.name == "site", m, i == 0, i == ladders.size - 1) }) catch { case e : Exception => println("Leaderboard " + b.name + ": " + e) ; b.name + ": " + e.getMessage }).mkString(", ")
        }
        catch { case e : Exception => println("Leaderboard not worked out: " + e) ; "not done: " + e.getMessage }
    }

    lazy val timer = java.util.concurrent.Executors.newSingleThreadScheduledExecutor()

    // after a ranked game, once its final scores are posted (TurnPings.finishedLater waits a minute)
    def later(seconds : Int = 90) : Unit = if (boards.exists(_.hook.nonEmpty))
        timer.schedule(new Runnable { def run() = update() }, seconds, java.util.concurrent.TimeUnit.SECONDS)
}
