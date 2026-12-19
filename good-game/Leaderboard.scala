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
// With neither set a board isn't kept. Its thread and message are kept in turns/leaderboard-<board>.tsv ("url hash, thread, message,
// mode, url"): the message deleted in Discord makes a new post; a webhook changed doesn't, as each message is edited through the webhook
// that posted it (2026-12-19). The tournament change "leaderboard" updates the boards now.
// The ratings are worked out here as the client's Elo does (Elo.compute in hrf.scala: start 1000, K 32 split over the other sides, a
// side rated by its people's average, fewer than 5 rated games provisional), from the same results (Ranking.list: no bot games, no
// unranked or fan ones), and the leagues are Company of Heroes 3's (rankingTiers in tactics/meta.scala). Nobody is pinged.
// Each game size is rated on its own (2026-12-17, Garrett: "Each type will get its own tab"): 1v1, 2v2, 3v3, 4v4, free-for-all and
// uneven teams (a 2v1), each its own ladder, shown together in one message since 2026-12-19 (combined), each size's top 5 or fewer, as the site's Rankings have a tab for each (modeOf
// there). A team's rating is its players' average, as before. The board file's rows are "url hash, thread, message, mode"; a row
// without a mode (the one combined board of 2026-12-16) is the first mode's message, edited in place.
object Leaderboard {
    import Backup.{rows, row}

    // the user -> name typed in their lobby, for seats under no claimed name (set by GoodGame, which reads the database)
    @volatile var typed : Set[String] => Map[String, String] = _ => Map()

    // a board: "main" (the site's own server) or "site" (the separate site's server), its file, its own webhook's slot and the slot
    // it falls back on (a turns forum; none, a board kept only with its own webhook set)
    case class Board(name : String, file : java.nio.file.Path, own : String, fallback : Option[String]) {
        def hook : Option[String] = TurnPings.slot(own).flatMap(TurnPings.hookOf).orElse(fallback.flatMap(TurnPings.slot).flatMap(TurnPings.hookOf))
        def site = name == "site"
    }

    // A GAME'S LADDER IN DISCORD: Company of Heroes' (2026-12-16), and Northgard's (2026-12-18, for the official Northgard Discord, as
    // Bad Crow Games' server has Company of Heroes'): its metas, its title, its sizes (each a message of its own; Nil, one message for
    // every game, as the site's Rankings show Northgard's), its leagues, the line on where everyone starts, and its boards. Northgard's
    // boards are kept only with their own webhooks set ("nort-leaderboard <url>", "nort-site-leaderboard <url>"), never in a turns forum.
    case class Ladder(meta : String, metas : Set[String], game : String, emoji : String, modes : List[(String, String)], league : (Double, Int) => String, startLine : String, boards : List[Board]) {
        def title = game + " Leaderboard"
        def keys = if (modes.isEmpty) List(all) else modes.map(_._1)
    }
    val all = "All"

    val start = 1000.0
    val K = 32.0
    val provisional = 5

    case class Side(names : List[String], won : Boolean)

    // Company of Heroes' game sizes, each its own ladder: the key the site's Rankings use (modeOf in hrf.scala) and the heading
    val cohModes = List("1v1" -> "1v1", "2v2" -> "2v2", "3v3" -> "3v3", "4v4" -> "4v4", "FFA" -> "Free-for-all", "Teams" -> "Uneven teams")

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
    def cohLeague(rating : Double, place : Int) : String =
        if (rating >= 1600 && place < 5) "Challenger " + (place + 1)
        else List((1600, "Gold 1"), (1500, "Gold 2"), (1400, "Gold 3"), (1350, "Silver 1"), (1300, "Silver 2"), (1250, "Silver 3"),
            (1200, "Iron 1"), (1150, "Iron 2"), (1100, "Iron 3"), (1050, "Bronze 1"), (1000, "Bronze 2"), (800, "Bronze 3"),
            (600, "Brass 1"), (300, "Brass 2")).find(rating >= _._1).map(_._2).getOrElse("Brass 3")

    // Northgard's leagues, as nort/meta.scala's rankingTiers
    def nortLeague(rating : Double, place : Int) : String =
        List((1350, "Rimesteel"), (1250, "Gemstone"), (1150, "Gold"), (1050, "Iron"), (950, "Stone")).find(rating >= _._1).map(_._2).getOrElse("Wood")

    val coh = Ladder("tactics", Set("tactics"), "Company of Heroes", "🎖️", cohModes, cohLeague, "each game size rated on its own (a team by its players' average), everyone starting at 1000 (Bronze 2)",
        List(Board("main", TurnPings.dir.resolve("leaderboard-main.tsv"), "tactics-leaderboard", Some("tactics-turns")),
            Board("site", TurnPings.dir.resolve("leaderboard-site.tsv"), "tactics-site-leaderboard", Some("tactics-site-turns"))))

    val nort = Ladder("nort", Set("nort", "nort-adset"), "Northgard", "🪓", Nil, nortLeague, "standard games and Adset together (a team by its players' average), everyone starting at 1000 (Stone)",
        List(Board("main", TurnPings.dir.resolve("leaderboard-nort-main.tsv"), "nort-leaderboard", None),
            Board("site", TurnPings.dir.resolve("leaderboard-nort-site.tsv"), "nort-site-leaderboard", None)))

    val ladders = List(coh, nort)

    def of(meta : String) : Option[Ladder] = ladders.find(_.metas.contains(meta))
    def metas : Set[String] = ladders.flatMap(_.metas).toSet

    // the faction a player played most, by its emoji (the server's own: a webhook can't show the bot's)
    def icon(l : Ladder, p : Player, away : Boolean) : String = if (away) "" else p.factions.groupBy(identity).toList.sortBy(x => (-x._2.size, x._1)).headOption
        .map(f => Tournament.withoutAppEmojis(TurnPings.factionIcon(l.meta, f._1)).trim).filter(_.nonEmpty).map(_ + " ").getOrElse("")

    def wl(p : Player) = p.games + (if (p.games == 1) " game" else " games") + ", " + p.wins + "–" + (p.games - p.wins)

    // one size's message, under Discord's 2000 characters (players past that are left to the site's Rankings); the first one has the
    // board's title and what it is, the last one the link to the site
    // away: a board in another server (Bad Crow's), where the main server's custom emojis don't show
    def text(l : Ladder, players : List[Player], link : String, away : Boolean, mode : String, first : Boolean, last : Boolean) : String = {
        val placed = players.filter(_.games >= provisional)
        val placing = players.filter(_.games < provisional)
        val heading = l.modes.find(_._1 == mode).map(_._2).getOrElse(mode)
        val head = (if (first) "## " + l.emoji + " " + l.title + "\nElo from every ranked online game of " + l.game + " on " + link.split('/').take(3).mkString("/").stripPrefix("https://") +
            ", " + l.startLine + ". Updated after each ranked game, last <t:" + (System.currentTimeMillis / 1000) + ":R>.\n\n" else "") +
            (if (l.modes.isEmpty) "" else "### " + heading + "\n")
        val foot = if (last) "\n[Full rankings, stats and every player's games](<" + link + ">)" else ""

        // a small table, like the site's Rankings (2026-12-19, asked for: "a mini version of the rankings page"): Discord has no table
        // markup, so it is a code block with its columns padded; names are cut to fit a phone's width, and emojis left out, as they
        // aren't one character wide there
        def cut(s : String, n : Int) = { val c = s.replace("`", "'"); if (c.length <= n) c else c.take(n - 1) + "…" }
        def pad(s : String, n : Int) = s + " " * (n - s.length).max(0)
        def lpad(s : String, n : Int) = " " * (n - s.length).max(0) + s
        def pct(p : Player) = if (p.games == 0) "" else (100.0 * p.wins / p.games).round + "%"
        def record(p : Player) = p.wins + "-" + (p.games - p.wins)
        val leagueW = (placed.zipWithIndex.map { case (p, i) => l.league(p.rating, i).length } :+ 6).max
        def rankedRow(p : Player, i : Int) = lpad((i + 1).toString, 3) + " " + pad(cut(p.name, 12), 12) + " " + lpad(p.rating.round.toString, 4) + " " +
            pad(l.league(p.rating, i), leagueW) + " " + lpad(record(p), 5) + " " + lpad(pct(p), 4)
        val rankedHead = "  # " + pad("Player", 12) + "  Elo " + pad("League", leagueW) + "   W-L  Win"
        def placingRow(p : Player) = pad(cut(p.name, 12), 12) + " " + lpad(p.rating.round.toString + "?", 5) + " " + lpad(record(p), 5) + " " + lpad(p.games.toString, 5)
        val placingHead = pad("Player", 12) + "   Elo   W-L Games"

        val b = new StringBuilder(head)
        if (players.isEmpty)
            b ++= (if (mode == all) "No ranked games yet." else if (mode == "Teams") "No ranked games with uneven teams yet." else "No ranked " + heading.take(1).toLowerCase + heading.drop(1) + " games yet.") + "\n"
        // a heading and its table, as many rows as fit under Discord's 2000 characters with the footer
        def add(heading : String, top : String, lines : List[String]) = if (lines.nonEmpty) {
            val open = heading + "\n```\n" + top + "\n"
            if (b.length + open.length + lines.head.length + 5 + foot.length < 1900) {
                b ++= open
                var left = lines
                while (left.nonEmpty && b.length + left.head.length + 1 + foot.length + 40 < 1900) {
                    b ++= left.head + "\n"
                    left = left.tail
                }
                b ++= "```\n"
                if (left.nonEmpty)
                    b ++= "…and " + left.size + " more\n"
            }
        }
        add("**Ladder**", rankedHead, placed.zipWithIndex.map { case (p, i) => rankedRow(p, i) })
        add((if (placed.nonEmpty) "\n" else "") + "**Placement** (fewer than " + provisional + " ranked games)", placingHead, placing.sortBy(p => (-p.games, -p.rating)).map(placingRow))
        b ++= foot
        b.toString
    }

    def link(l : Ladder, board : Board) : String = board.name match {
        case "site" => Sites.all.find(_.meta == l.meta).map(s => "https://" + s.host + "/play/" + l.meta + "/rankings").getOrElse(Tournament.site + "/play/" + l.meta + "/rankings")
        case _ => Tournament.site + "/play/" + l.meta + "/rankings"
    }

    lazy val client = java.net.http.HttpClient.newHttpClient()

    // auth: the bot's token, for its own posts (keep)
    def send(method : String, url : String, body : String, auth : Option[String] = None) : java.net.http.HttpResponse[String] = {
        val builder = java.net.http.HttpRequest.newBuilder(java.net.URI.create(url)).timeout(java.time.Duration.ofSeconds(15))
            .header("Content-Type", "application/json").method(method, java.net.http.HttpRequest.BodyPublishers.ofString(body, UTF_8))
        auth.foreach(t => builder.header("Authorization", "Bot " + t))
        val request = builder.build()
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
    // A message is always edited by whoever posted it (only that webhook, or the bot, can edit it), so a board whose webhook was changed
    // (make-webhook ... | for tactics-site-turns, 2026-12-16) keeps editing its messages instead of posting new ones (2026-12-19, asked
    // for: the leaderboard threads filled with copies). A row keeps that webhook's URL as its fifth field, "bot" for the bot's own post;
    // older rows, with only its hash, find it among the webhooks the server knows (every slot's, and the ones kept for running games,
    // -old.tsv). Each size keeps one message: any older copy is deleted by whoever posted it, and the file keeps only the rows in use.
    // THE BOT POSTS THE BOARD (2026-12-19, Garrett: the emojis in the table, "the gold, steel ... bronze, the tiers and everything"):
    // the bot's own emojis show only in its own posts, so once the board's thread is there the bot posts the board (Rich, embeds with
    // the leagues' badges and each player's faction or clan) and the webhook's copy is deleted; a forum thread's first post, which can't
    // go without deleting the thread's opening, is edited into a line pointing below (kept as the mode "intro"). Where the bot can't
    // post (no token, a thread that refuses it), the webhook keeps the plain board (a code block, no emojis), as before.
    case class Rich(content : String, embeds : String)
    val intro = "intro"
    def keep(l : Ladder, board : Board, contents : List[(String, Rich, String)]) : String = board.hook match {
        case None => l.game + " " + board.name + ": no webhook set"
        case Some(url) =>
            def body(content : String) = "{\"content\":" + Tournament.json(content) + ",\"allowed_mentions\":{\"parse\":[]},\"flags\":4}"
            def richBody(r : Rich) = "{\"content\":" + Tournament.json(r.content) + ",\"embeds\":" + r.embeds + ",\"allowed_mentions\":{\"parse\":[]}}"
            def ok(r : java.net.http.HttpResponse[String]) = r.statusCode / 100 == 2
            def field(r : java.net.http.HttpResponse[String], name : String) = ("\"" + name + "\"\\s*:\\s*\"(\\d+)\"").r.findFirstMatchIn(r.body).map(_.group(1)).getOrElse("")
            def at(hook : String, message : String, t : String) = hook + "/messages/" + message + (if (t.nonEmpty) "?thread_id=" + t else "")
            val bot = DiscordBot.token
            val api = "https://discord.com/api/v10/channels/"

            val known = (url :: TurnPings.slots.flatMap(s => TurnPings.hookOf(s).toList ++ rows(TurnPings.oldThreads(s)).flatMap(_.lift(2)))).filter(_.startsWith("http")).map(u => hash(u) -> u).toMap

            // every message the file names: (mode, thread, message, who posted it if known, its hash); a row with no mode is the first
            // mode's (the combined board before the sizes)
            case class Kept(mode : String, thread : String, message : String, hook : Option[String], key : String) {
                def byBot = hook.contains("bot")
                def call(method : String, b : String) = if (byBot) send(method, api + thread + "/messages/" + message, b, bot) else send(method, at(hook.get, message, thread), b)
            }
            val listed = rows(board.file).filter(_.size >= 3).map(r => Kept(r.lift(3).filter(_.nonEmpty).getOrElse(l.keys.head), r(1), r(2), r.lift(4).filter(_.nonEmpty).orElse(known.get(r(0))), r(0)))
            // each size's newest message that can still be edited; the forum thread's opening, pointing below
            val kept = listed.filter(k => k.hook.nonEmpty && k.mode != intro).groupBy(_.mode).map { case (m, k) => m -> k.last }
            val intros = listed.filter(k => k.mode == intro && k.hook.nonEmpty)
            var thread = (kept.get(l.keys.head).toList ++ kept.values ++ intros).map(_.thread).find(_.nonEmpty)
            var now = intros
            var done = List[String]()

            val introText = "## " + l.emoji + " " + l.title + "\nThe ladder is right below this, updated after each ranked game."

            // the bot's board in the thread, if it can
            def botPost(rich : Rich, mode : String) : Option[Kept] = if (bot.isEmpty) None else thread.flatMap { th =>
                val r = send("POST", api + th + "/messages", richBody(rich), bot)
                if (!ok(r)) println("Leaderboard " + board.name + " " + mode + " not posted by the bot: " + r.statusCode + " " + r.body.take(200))
                Some(r).filter(ok).map(r => Kept(mode, th, field(r, "id"), Some("bot"), "bot"))
            }
            // a webhook's post that the bot's now stands for: a forum thread's opening (its id is the thread's) is kept as the intro
            def moved(k : Kept) = if (k.message == k.thread && !now.exists(_.message == k.message)) {
                if (ok(k.call("PATCH", body(introText)))) now :+= k.copy(mode = intro)
            }

            contents.foreach { case (mode, rich, plain) =>
                kept.get(mode) match {
                    case Some(k) if k.byBot && ok(k.call("PATCH", richBody(rich))) =>
                        now :+= k
                        done :+= mode + " updated"
                    case Some(k) if !k.byBot && botPost(rich, mode).map { b => now :+= b ; moved(k) ; b }.nonEmpty =>
                        done :+= mode + " posted by the bot"
                    case Some(k) if !k.byBot && ok(k.call("PATCH", body(plain))) =>
                        now :+= k
                        done :+= mode + " updated"
                    case other =>
                        other.foreach(k => println("Leaderboard " + board.name + " " + mode + " not edited"))
                        botPost(rich, mode) match {
                            case Some(b) =>
                                now :+= b
                                done :+= mode + " posted by the bot"
                            case None =>
                                // in the board's thread, else a new thread: a forum takes a post only as one; a text channel refuses
                                // thread_name, so it gets plain posts
                                val inOld = thread.map(t => send("POST", url + "?wait=true&thread_id=" + t, body(plain))).filter(ok)
                                val (r, t) = inOld.map(r => (r, thread.get)).getOrElse {
                                    val forum = send("POST", url + "?wait=true", body(plain).stripSuffix("}") + ",\"thread_name\":" + Tournament.json(l.title) + "}")
                                    if (ok(forum)) (forum, field(forum, "channel_id")) else (send("POST", url + "?wait=true", body(plain)), "")
                                }
                                if (ok(r)) {
                                    if (t.nonEmpty) thread = Some(t)
                                    val k = Kept(mode, t, field(r, "id"), Some(url), hash(url))
                                    // a new thread: the bot posts the board under its opening at once, when it can
                                    botPost(rich, mode) match {
                                        case Some(b) => now :+= b ; moved(k) ; if (!now.exists(_.message == k.message)) k.call("DELETE", "")
                                        case None => now :+= k
                                    }
                                    done :+= mode + " posted"
                                }
                                else {
                                    println("Leaderboard " + board.name + " " + mode + " not posted: " + r.statusCode + " " + r.body.take(200))
                                    done :+= mode + " not posted (" + r.statusCode + ")"
                                }
                        }
                }
            }

            // the copies no longer used: deleted by whoever posted them (gone already is as good); one whose webhook isn't known stays in
            // the file, so a later update can try again once it is
            val used = now.map(_.message).toSet
            val stale = listed.filterNot(k => used.contains(k.message)).distinctBy(_.message)
            val left = stale.filter { k =>
                !(k.hook.nonEmpty && {
                    val r = k.call("DELETE", "")
                    val gone = ok(r) || r.statusCode == 404
                    if (!gone) println("Leaderboard " + board.name + " " + k.mode + " copy " + k.message + " not deleted: " + r.statusCode + " " + r.body.take(200))
                    gone
                })
            }
            if (stale.size > left.size)
                done :+= (stale.size - left.size) + " old " + (if (stale.size - left.size == 1) "copy" else "copies") + " deleted"

            Files.createDirectories(board.file.getParent)
            Backup.write(board.file, Backup.lines((left ++ now).map(k => row(if (k.byBot) "bot" else k.hook.map(hash).getOrElse(k.key), k.thread, k.message, k.mode, k.hook.getOrElse("")))))
            l.game + " " + board.name + ": " + done.mkString(", ")
    }

    // every ladder's boards with a webhook; a ladder with none isn't worked out
    def update() : String = synchronized {
        val done = ladders.filter(_.boards.exists(_.hook.nonEmpty)).map(update)
        if (done.isEmpty) "no leaderboard webhook set" else done.mkString("; ")
    }

    // EVERY SIZE IN ONE MESSAGE (2026-12-19, asked for: "It should only show the top 3 to 5 anyway"; Northgard's too, the same day, its one
    // ladder under "Ladder"): a ladder is one message,
    // each size's top 5 (4, then 3 when they don't all fit under Discord's 2000 characters) in a small table under its heading, a size
    // with no one placed yet saying how many are placing; the rest are on the site's Rankings, linked at the bottom. It is kept as the
    // first size's message, so the other sizes' messages of before are deleted by keep.
    def combined(l : Ladder, sized : List[(String, List[Player])], link : String) : String = {
        def cut(s : String, n : Int) = { val c = s.replace("`", "'"); if (c.length <= n) c else c.take(n - 1) + "…" }
        def pad(s : String, n : Int) = s + " " * (n - s.length).max(0)
        def lpad(s : String, n : Int) = " " * (n - s.length).max(0) + s
        def pct(p : Player) = if (p.games == 0) "" else (100.0 * p.wins / p.games).round + "%"
        def record(p : Player) = p.wins + "-" + (p.games - p.wins)
        val head = "## " + l.emoji + " " + l.title + "\nElo from every ranked online game of " + l.game + " on " + link.split('/').take(3).mkString("/").stripPrefix("https://") +
            ", " + l.startLine + ". " + (if (l.modes.isEmpty) "Top players" else "Top players of each size") + "; updated after each ranked game, last <t:" + (System.currentTimeMillis / 1000) + ":R>.\n"
        val foot = "\n[Full rankings, stats and every player's games](<" + link + ">)"
        def section(mode : String, players : List[Player], top : Int) : String = {
            val heading = l.modes.find(_._1 == mode).map(_._2).getOrElse(if (mode == all) "Ladder" else mode)
            val placed = players.filter(_.games >= provisional)
            val placing = players.size - placed.size
            val more = if (placing > 0) placing + (if (placing == 1) " player" else " players") + " still placing" else ""
            if (placed.isEmpty)
                "\n**" + heading + "**: " + (if (players.isEmpty) "no ranked games yet" else more + " (fewer than " + provisional + " ranked games)") + "\n"
            else {
                val shown = placed.take(top)
                val leagueW = (shown.zipWithIndex.map { case (p, i) => l.league(p.rating, i).length } :+ 6).max
                val rows = shown.zipWithIndex.map { case (p, i) => lpad((i + 1).toString, 2) + " " + pad(cut(p.name, 12), 12) + " " + lpad(p.rating.round.toString, 4) + " " +
                    pad(l.league(p.rating, i), leagueW) + " " + lpad(record(p), 5) + " " + lpad(pct(p), 4) }
                val rest = List(if (placed.size > top) (placed.size - top) + " more ranked" else "", more).filter(_.nonEmpty).mkString(", ")
                "\n**" + heading + "**\n```\n" + " # " + pad("Player", 12) + "  Elo " + pad("League", leagueW) + "   W-L  Win\n" + rows.mkString("\n") + "\n```\n" +
                    (if (rest.nonEmpty) rest + "\n" else "")
            }
        }
        def at(top : Int) = head + sized.map { case (m, ps) => section(m, ps, top) }.mkString + foot
        List(5, 4, 3, 2, 1).map(at).find(_.length < 1900).getOrElse(at(1).take(1900))
    }

    // THE BOT'S BOARD (2026-12-19, Garrett: "use the emojis in the table ... the gold, steel, limestone, or bronze, the tiers and
    // everything"): the same top players, each line its place (🥇🥈🥉, then 4️⃣ 5️⃣), its league's badge (Company of Heroes 3's, with
    // the tier's numeral, or Northgard's, the bot's own emojis lib:<meta>:league:<name>, tools/lfg-emoji.py), the faction or clan the
    // player played most, then the name, Elo and W-L in a monospaced span, so the columns line up behind the emojis, which are all one
    // width; a code block shows no emojis. Kept narrow (no win rate, names cut at 10) so a line doesn't wrap on a phone. Each size is an embed of its own (its heading the embed's title), as embeds hold
    // up to 6000 characters where a message's text holds 2000, and each custom emoji takes about 40.
    def rich(l : Ladder, sized : List[(String, List[Player])], link : String) : Rich = {
        def cut(s : String, n : Int) = { val c = s.replace("`", "'"); if (c.length <= n) c else c.take(n - 1) + "…" }
        def pad(s : String, n : Int) = s + " " * (n - s.length).max(0)
        def lpad(s : String, n : Int) = " " * (n - s.length).max(0) + s
        def record(p : Player) = p.wins + "-" + (p.games - p.wins)
        val places = List("🥇", "🥈", "🥉", "4️⃣", "5️⃣")
        val blank = "▫️"
        def league(p : Player, i : Int) = Some(Lfg.lib(l.meta, "league", l.league(p.rating, i).replace(' ', '_'))).filter(_.nonEmpty).getOrElse(blank)
        def faction(p : Player) = p.factions.groupBy(identity).toList.sortBy(x => (-x._2.size, x._1)).headOption
            .map(f => TurnPings.factionIcon(l.meta, f._1).trim).filter(_.nonEmpty).getOrElse(blank)
        val content = "## " + l.emoji + " " + l.title + "\nElo from every ranked online game of " + l.game + " on " + link.split('/').take(3).mkString("/").stripPrefix("https://") +
            ", " + l.startLine + ". " + (if (l.modes.isEmpty) "Top players" else "Top players of each size") + "; updated after each ranked game, last <t:" + (System.currentTimeMillis / 1000) + ":R>.\n" +
            "[Full rankings, stats and every player's games](<" + link + ">)"
        val color = if (l.meta == "tactics") 0x7a8b3c else 0xb08a3e
        def section(mode : String, players : List[Player], top : Int) : (String, String) = {
            val heading = l.modes.find(_._1 == mode).map(_._2).getOrElse(if (mode == all) "Ladder" else mode)
            val placed = players.filter(_.games >= provisional)
            val placing = players.size - placed.size
            val more = if (placing > 0) placing + (if (placing == 1) " player" else " players") + " still placing" else ""
            val text = if (placed.isEmpty)
                (if (players.isEmpty) "No ranked games yet." else more.capitalize + " (fewer than " + provisional + " ranked games).")
            else {
                val shown = placed.take(top)
                val head = "#️⃣ 🏅 " + l.emoji + " `" + pad("Player", 10) + "  Elo   W-L`"
                val rows = shown.zipWithIndex.map { case (p, i) => places(i) + " " + league(p, i) + " " + faction(p) + " `" + pad(cut(p.name, 10), 10) + " " +
                    lpad(p.rating.round.toString, 4) + " " + lpad(record(p), 5) + "`" }
                val rest = List(if (placed.size > top) (placed.size - top) + " more ranked" else "", more).filter(_.nonEmpty).mkString(", ")
                (head :: rows).mkString("\n") + (if (rest.nonEmpty) "\n-# " + rest else "")
            }
            (heading, text)
        }
        def at(top : Int) = sized.map { case (m, ps) => section(m, ps, top) }
        val parts = List(5, 4, 3, 2, 1).map(at).find(ps => ps.map(x => x._1.length + x._2.length).sum + content.length < 5800 && ps.forall(_._2.length < 4000)).getOrElse(at(1))
        Rich(content, parts.map { case (h, t) => "{\"title\":" + Tournament.json(h) + ",\"description\":" + Tournament.json(t.take(4000)) + ",\"color\":" + color + "}" }.mkString("[", ",", "]"))
    }

    def update(l : Ladder) : String = try {
        val list = Ranking.list(l.metas, typed)
        val sized = l.keys.map(m => m -> compute(list, Some(m).filter(_ != all)))
        l.boards.filter(_.hook.nonEmpty).map(b => try keep(l, b, List((l.keys.head, rich(l, sized, link(l, b)), combined(l, sized, link(l, b))))) catch { case e : Exception => println("Leaderboard " + l.game + " " + b.name + ": " + e) ; l.game + " " + b.name + ": " + e.getMessage }).mkString(", ")
    }
    catch { case e : Exception => println("Leaderboard " + l.game + " not worked out: " + e) ; l.game + ": not done: " + e.getMessage }

    lazy val timer = java.util.concurrent.Executors.newSingleThreadScheduledExecutor()

    // after a ranked game, once its final scores are posted (TurnPings.finishedLater waits a minute)
    def later(seconds : Int = 90) : Unit = if (ladders.exists(_.boards.exists(_.hook.nonEmpty)))
        timer.schedule(new Runnable { def run() = update() }, seconds, java.util.concurrent.TimeUnit.SECONDS)
}
