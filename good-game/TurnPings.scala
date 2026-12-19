package hrf.gg

import slick.jdbc.HsqldbProfile.api._

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path, Paths}

import scala.concurrent.Await
import scala.concurrent.duration.Duration

// Discord turn pings (asked for on 2026-11-20): a tournament table's game pings in its table's thread (Tournament.scala); the
// other Root online games each get a post (a thread) in the forum channel of the webhook
// in HRF_DISCORD_TURNS_WEBHOOK (or the file discord-turns-webhook, set by the tournament change "turns <url>"), opened when the game
// is created, with its players and spectator link, and a player is @mentioned there when it becomes their turn.
//
// The server can't read a game, so the clients tell it which factions the game asks (/turn, Turns.scala), and the lobby's
// "user <faction> <user>" lines say whose seats they are. Every 10 seconds a sweep (started with the server) pings the seats due
// (2026-11-21: the owner found the pings inconsistent; a ping was a timer a restart lost, and one within 10 minutes of the last was
// dropped, so a seat pinged for an ambush wasn't for the turn that followed). A seat waited for since <start> is due:
//   - 10 seconds after start, whatever it is asked (owner, 2026-11-24; it was a minute, 30 seconds for a battle on another's turn),
//   - again 12 hours after its last ping, at most twice ("reminder"),
// whether or not its player has the game open (2026-11-22, owner: "Always ping players even if their tab is open"; a player
// with the game open was skipped, and one who didn't see it was never pinged), and pinged then if:
//   - it wasn't pinged in that game in the last minute (2 minutes before 2026-11-24; it waits until then, as the sweep comes back),
//   - its seat plays under a ranking name with a Discord (given, or set by the owner) and turn pings not turned off (Rankings,
//     "Discord turn pings"; on unless turned off since 2026-11-20, asked for: "start pinging people whenever it is their turn").
// Several prompts in a row (a whole turn) are one ping, as the seat stays waited for between them; but a seat still waited for
// after the log passed a turn or phase boundary since the last report (`boundaries`: a turn ended or began, a Northgard year's
// phase) starts a new wait, pinged like any other (2026-11-24, owner: "it was complete separate turns": gg picked a Development
// card, his turn ended, the creature phase and harvest ran on and the Kobold exchange asked Stag again with nobody else asked in
// between, so it was counted as the wait already pinged, and no ping came for 12 hours). The new wait is two state.tsv rows, without
// the seat then with it. When a seat started being
// waited for is the time on its state.tsv row, so a restart neither loses nor repeats a ping. A seat waited for since before
// that (rows with no time, and the games Turns.scala knows of but this file doesn't, reports from before the turns webhook was
// set, added at the server's start) isn't pinged by the sweep, as an abandoned game can't be told from a live one: the
// "ping waiting" changes ping it, and its next turn is pinged as usual.
//
// Files, in turns/ in the server's working directory:
//   state.tsv     game, log index, the users waited for (comma-separated), time: each game's reports (its last row counts)
//   threads.tsv   game, the Discord thread made for it
//   pings.tsv     time, game, user: the pings sent
//   created.tsv   game: the games whose post went out, so each goes out once
//   firsts.tsv    game, watch or told: the games whose first player the thread is told of (announceFirst)
// and in tournament/: discord-pings.tsv  name, on or off (the last row counts); on unless turned off
// The tournament change "ping waiting" pings at once every seat the games wait for (the same checks but the 10 seconds' delay).
//
// NORTHGARD (2026-11-21, with its Discord LFG games, Lfg.scala): Northgard's online games (nort, nort-adset) get the same, in the
// forum channel of their own webhook, HRF_DISCORD_NORT_TURNS_WEBHOOK or the file discord-nort-turns-webhook (the change
// "nort-turns <url>"), their threads in threads-nort.tsv; with none set, they get no posts or pings (webhookFor).
//
// PINCER AND COMPANY OF HEROES (2026-11-24): the same again, each in its own forum (pincer-games, coh-games) through its own webhook,
// HRF_DISCORD_PINCER_TURNS_WEBHOOK or the file discord-pincer-turns-webhook (the change "pincer-turns <url>"), and
// HRF_DISCORD_TACTICS_TURNS_WEBHOOK or discord-tactics-turns-webhook ("tactics-turns <url>"), threads in threads-pincer.tsv and
// threads-tactics.tsv. The bot can make those webhooks itself, with a name and avatar of their own, and set them in one go: the
// change "make-webhook <name> | in <channel> | avatar <file> | for pincer-turns" (DiscordServer.scala). Their clients give no
// reasons yet, so their pings say "it's your turn", led by the game's own emoji (a drum, a field radio).
//
// CYCLADES (2026-11-27): the same in #cyclades-games, through HRF_DISCORD_CYCLADES_TURNS_WEBHOOK or discord-cyclades-turns-webhook (the change
// "cyclades-turns <url>", or make-webhook ... | for cyclades-turns), threads in threads-cyclades.tsv, its pings led by a temple.
// ARCS (2026-12-05): the same in #arcs-games, base game and campaign, through HRF_DISCORD_ARCS_TURNS_WEBHOOK or discord-arcs-turns-webhook
// (the change "arcs-turns <url>", or make-webhook ... | for arcs-turns; the Quartermaster), threads in threads-arcs.tsv, its pings led
// by a rocket and the player's color, then their leader or Fate once they have one (2026-12-08), with reasons from arcs/online.scala.
object TurnPings {
    import GoodGame._
    import Backup.{rows, row}

    val dir = Paths.get("turns")
    val state = dir.resolve("state.tsv")
    val threads = dir.resolve("threads.tsv")
    val pinged = dir.resolve("pings.tsv")
    val created = dir.resolve("created.tsv")
    val settings = Tournament.dir.resolve("discord-pings.tsv")

    // the games that get a thread and pings
    val metas = Map("root" -> "Root", "root-adset" -> "Root Advanced Setup", "nort" -> "Northgard", "nort-adset" -> "Northgard Adset",
        "pincer" -> "Pincer", "tactics" -> "Company of Heroes", "cyclades" -> "Cyclades", "cycladesle" -> "Cyclades: Legendary Edition", "arcs" -> "Arcs", "arcs-br" -> "Arcs: The Blighted Reach")

    val rootMetas = Set("root", "root-adset")
    val nortMetas = Set("nort", "nort-adset")
    val nortThreads = dir.resolve("threads-nort.tsv")

    // each turns channel: its change's name, the environment variable and file its webhook's URL is kept in, its threads' file
    case class Slot(name : String, env : String, file : String, threads : Path)

    val slots = List(
        Slot("turns", "HRF_DISCORD_TURNS_WEBHOOK", "discord-turns-webhook", threads),
        Slot("nort-turns", "HRF_DISCORD_NORT_TURNS_WEBHOOK", "discord-nort-turns-webhook", nortThreads),
        Slot("pincer-turns", "HRF_DISCORD_PINCER_TURNS_WEBHOOK", "discord-pincer-turns-webhook", dir.resolve("threads-pincer.tsv")),
        Slot("tactics-turns", "HRF_DISCORD_TACTICS_TURNS_WEBHOOK", "discord-tactics-turns-webhook", dir.resolve("threads-tactics.tsv")),
        Slot("cyclades-turns", "HRF_DISCORD_CYCLADES_TURNS_WEBHOOK", "discord-cyclades-turns-webhook", dir.resolve("threads-cyclades.tsv")),
        Slot("arcs-turns", "HRF_DISCORD_ARCS_TURNS_WEBHOOK", "discord-arcs-turns-webhook", dir.resolve("threads-arcs.tsv")),
        // the separate sites' games (Sites.scala; 2026-12-16, asked for: Company of Heroes' site's games to post in Bad Crow Games'
        // Discord, the main site's in the site's own): their own turns channel, in another server, set by "tactics-site-turns <url>"
        // (or make-webhook ... | for tactics-site-turns, the bot being in that server); with none set they still get nothing
        Slot("tactics-site-turns", "HRF_DISCORD_TACTICS_SITE_TURNS_WEBHOOK", "discord-tactics-site-turns-webhook", dir.resolve("threads-tactics-site.tsv")),
        Slot("nort-site-turns", "HRF_DISCORD_NORT_SITE_TURNS_WEBHOOK", "discord-nort-site-turns-webhook", dir.resolve("threads-nort-site.tsv")),
        // the Company of Heroes leaderboard's own channels (Leaderboard.scala), the main site's server's and the site's; unset, the
        // leaderboard is a thread of the turns forum (tactics-turns, tactics-site-turns). Their "threads" file is the board's message
        Slot("tactics-leaderboard", "HRF_DISCORD_TACTICS_LEADERBOARD_WEBHOOK", "discord-tactics-leaderboard-webhook", dir.resolve("leaderboard-main.tsv")),
        Slot("tactics-site-leaderboard", "HRF_DISCORD_TACTICS_SITE_LEADERBOARD_WEBHOOK", "discord-tactics-site-leaderboard-webhook", dir.resolve("leaderboard-site.tsv")),
        // Northgard's (2026-12-18, for the official Northgard Discord): kept only with these set, never in a turns forum
        Slot("nort-leaderboard", "HRF_DISCORD_NORT_LEADERBOARD_WEBHOOK", "discord-nort-leaderboard-webhook", dir.resolve("leaderboard-nort-main.tsv")),
        Slot("nort-site-leaderboard", "HRF_DISCORD_NORT_SITE_LEADERBOARD_WEBHOOK", "discord-nort-site-leaderboard-webhook", dir.resolve("leaderboard-nort-site.tsv")))

    def slot(name : String) : Option[Slot] = slots.find(_.name == name)

    // a game made on a separate site goes to that site's slot, never the main site's
    def slotOf(meta : String, game : String) : Slot =
        if (game.nonEmpty && Sites.local(game)) slot(if (nortMetas.contains(meta)) "nort-site-turns" else "tactics-site-turns").get else slotOf(meta)

    def slotOf(meta : String) : Slot = slot(meta match {
        case m if nortMetas.contains(m) => "nort-turns"
        case "pincer" => "pincer-turns"
        case "tactics" => "tactics-turns"
        case "cyclades" | "cycladesle" => "cyclades-turns"
        case "arcs" | "arcs-br" => "arcs-turns"
        case _ => "turns"
    }).get

    def hookOf(s : Slot) = Tournament.hook(s.env, s.file)

    // a separate site's turns webhook is one made by hand in another server (Bad Crow Games' "CoHBGWH", with Discord's default
    // picture), so its posts go out under the name and picture the main server's turns webhook has: Company of Heroes' The Major
    // (2026-12-16, Garrett: "Can we brand the turn pings?"). Tournament.post adds it to the posts that carry no persona of their own
    // (a heckler's, the Propaganda War's keep theirs); a webhook the bot made there (make-webhook) looks the same with or without it.
    // The running games that kept the hand-made webhook when a bot-made one took the slot for new games (setHook's "new games", the old
    // threads file) post under it too (2026-12-17, Garrett: Crossing past Ford's pings went out as "CoHBGWH" again once The Major was made).
    val sitePersonas = Map("tactics-site-turns" -> ("The Major", "lfg/webhooks/the-major.png"))

    def sitePersona(url : String) : String = sitePersonas.collectFirst {
        case (s, (name, avatar)) if slot(s).exists(x => hookOf(x).contains(url) || rows(oldThreads(x)).exists(_.lift(2).contains(url))) =>
            ",\"username\":" + Tournament.json(name) + (if (Tournament.site.nonEmpty) ",\"avatar_url\":" + Tournament.json(Tournament.site + "/art/" + avatar) else "")
    }.getOrElse("")

    // the channel a game's posts and pings go to, and the file its threads are kept in
    def webhookFor(meta : String, game : String) = hookOf(slotOf(meta, game))
    def threadsFor(meta : String, game : String) = slotOf(meta, game).threads

    // a game that may post in Discord: any of the main site's, and a separate site's once its site's turns webhook is set
    def discordFor(game : String) = !Sites.local(game) || lobbyOf(game).exists(l => webhookFor(l.meta, game).nonEmpty)
    // the heckler's jabs: the main site's games, with the Roast Me role, and a separate site's once its turns webhook is set, for the
    // players who turned them on under My Account there (Heckler.siteRoasted; 2026-12-16, asked for); never a game with no Discord
    def hecklable(game : String) = discordFor(game)

    // NEW GAMES ONLY (2026-12-16, asked for with the "My link" button, which only a webhook the bot made can carry): a turns webhook set
    // with "| new games" (the change "turns <url> | new games", or make-webhook ... | for turns | new games) takes only the games that
    // have no thread yet; the running games keep their threads and the webhook that made them, so their players see nothing change.
    // Their rows go to the slot's old threads file with that webhook's URL ("game, thread, url"), where post looks first. Keep the old
    // webhook until those games end: deleted, their pings have nowhere to go.
    def oldThreads(s : Slot) = s.threads.resolveSibling(s.threads.getFileName.toString.stripSuffix(".tsv") + "-old.tsv")

    // a running game's thread and the old webhook it was made through
    def oldThread(meta : String, game : String) : Option[String] =
        rows(oldThreads(slotOf(meta, game))).filter(r => r.headOption.contains(game) && r.lift(2).exists(_.nonEmpty)).lastOption.flatMap(_.lift(2))

    // a turns channel's webhook set (the threads made through the one before forgotten, or with newOnly kept with it), or removed with "off"
    def setHook(s : Slot, url0 : String) : String = {
        val newOnly = url0.split('|').drop(1).map(_.trim.toLowerCase).contains("new games")
        val url = url0.split('|').head.trim
        if (url.startsWith("https://discord.com/api/webhooks/") || url.startsWith("https://discordapp.com/api/webhooks/")) {
            val before = hookOf(s).filter(_ != url)
            val kept = if (newOnly) before.map { old =>
                val rr = rows(s.threads).filter(_.size >= 2)
                rr.foreach(r => Ranking.append(oldThreads(s), row(r(0), r(1), old)))
                rr.size
            } else None
            Files.write(Paths.get(s.file), (url + "\n").getBytes(UTF_8))
            Files.deleteIfExists(s.threads)
            Tournament.plainChannels = Set()
            kept.map(n => "set for new games; " + n + " running game" + (if (n == 1) "" else "s") + " keep the webhook before").getOrElse("set")
        }
        else if (url == "off") {
            Files.deleteIfExists(Paths.get(s.file))
            "removed"
        }
        else
            "not done: " + s.name + " <https://discord.com/api/webhooks/...> [| new games] or " + s.name + " off"
    }

    // the emoji a game with no faction emojis leads its pings with
    val gameIcons = Map("pincer" -> "🥁 ", "tactics" -> "🎖️ ", "cyclades" -> "🏛️ ", "cycladesle" -> "🏛️ ", "arcs" -> "🚀 ", "arcs-br" -> "🚀 ")
    // (now that the bot posts the pings, 2026-12-18, Garrett: "like the Quartermaster issuing you an Arcs ping": the game's own turns
    // voice, its picture as the bot's emoji, Lfg.iconEmoji("voice:..."), in place of the Unicode one)
    val gameVoice = Map("pincer" -> "drummer-boy", "tactics" -> "the-major", "cyclades" -> "herald-of-olympus", "cycladesle" -> "herald-of-olympus",
        "arcs" -> "arcs-quartermaster", "arcs-br" -> "arcs-quartermaster")
    def gameIcon(meta : String) : Option[String] = gameIcons.get(meta).map(u => (try gameVoice.get(meta).flatMap(v => Lfg.iconEmoji("voice:" + v)) catch { case _ : Exception => None })
        .map(e => Lfg.emojiText(e) + " ").getOrElse(u))
    // the games whose clients give reasons (pincer/online.scala, tactics/online.scala; 2026-11-27)
    val sideReasons = Set("pincer", "tactics", "arcs", "arcs-br")

    // 10 seconds for every wait (owner, 2026-11-24): it was a minute, and 30 seconds for a battle on another's turn (Tournament 1
    // Table A: the Duchy answered an ambush before the bot's ping, due 60 to 90 seconds in, came)
    val delay = 10 * 1000L
    val battleDelay = delay
    val watching = 90 * 1000L
    val gap = 60 * 1000L
    val remind = 12 * 60 * 60 * 1000L
    val reminders = 2
    val every = 10L

    def webhook = hookOf(slots(0))
    def nortWebhook = hookOf(slots(1))

    def run[R](a : DBIOAction[R, NoStream, Nothing]) : R = Await.result(Tournament.db.run(a), Duration.Inf)

    // the last time each user read each game's log: (user, game) -> time
    val reads = new java.util.concurrent.ConcurrentHashMap[(String, String), java.lang.Long]()

    def read(user : String, game : String) { reads.put((user, game), System.currentTimeMillis) }

    def readSince(user : String, game : String, ms : Long) = Option(reads.get((user, game))).exists(t => System.currentTimeMillis - t < ms)

    def lastRead(user : String, game : String) : Long = Option(reads.get((user, game))).map(_.longValue).getOrElse(0L)

    def time(t : String) : Option[Long] = scala.util.Try(java.time.LocalDateTime.parse(t).toInstant(java.time.ZoneOffset.UTC).toEpochMilli).toOption

    case class Report(index : Int, users : Set[String])

    var reports : Map[String, Report] = null

    def latest : Map[String, Report] = {
        if (reports == null)
            reports = rows(state).collect { case g :: i :: u :: _ if i.toIntOption.nonEmpty => g -> Report(i.toInt, u.split(',').filter(_.nonEmpty).toSet) }.toMap
        reports
    }

    // the pings sent: (game, user) -> their times
    var sent : Map[(String, String), List[Long]] = null

    def pings : Map[(String, String), List[Long]] = {
        if (sent == null)
            sent = rows(pinged).collect { case t :: g :: u :: _ => ((g, u), time(t).getOrElse(0L)) }.groupBy(_._1).map { case (k, l) => k -> l.map(_._2) }
        sent
    }

    def lastPing(game : String, user : String) : Long = pings.get((game, user)).map(_.max).getOrElse(0L)

    // since when each seat has been waited for: (game, user) -> time
    var waitedSince : Map[(String, String), Long] = null

    def since : Map[(String, String), Long] = {
        if (waitedSince == null) {
            var m = Map[(String, String), Long]()
            var now = Map[String, Set[String]]()
            rows(state).collect { case g :: i :: u :: rest if i.toIntOption.nonEmpty => (g, u.split(',').filter(_.nonEmpty).toSet, rest.headOption.flatMap(time)) }.foreach { case (g, us, t) =>
                val before = now.getOrElse(g, Set())
                (before -- us).foreach(u => m -= ((g, u)))
                (us -- before).foreach(u => m += ((g, u)) -> t.getOrElse(0L))
                now += g -> us
            }
            waitedSince = m
        }
        waitedSince
    }

    lazy val timer = java.util.concurrent.Executors.newSingleThreadScheduledExecutor()

    // at the server's start: the games Turns knows of and this file doesn't, then the sweep every 10 seconds
    def start() {
        endedFromResults()
        finalsDue()
        try {
            Turns.all.foreach { case (g, (n, factions)) => if (!latest.contains(g)) seed(g, n, factions) }
        }
        catch {
            case e : Exception => println("Turn pings: games not added: " + e)
        }
        timer.scheduleAtFixedRate(new Runnable { def run() = try sweep() catch { case e : Throwable => println("Turn pings: sweep failed: " + e) } }, every, every, java.util.concurrent.TimeUnit.SECONDS)
    }

    // a game's report that Turns kept but this file missed: its seats waited for since a time unknown
    def seed(g : String, n : Int, factions : List[String]) : Unit = synchronized {
        lobbyOf(g).filter(l => metas.contains(l.meta)).foreach { l =>
            val seats = l.lines.map(_.split(' ').toList).collect { case "user" :: f :: u :: _ => f -> u }.toMap
            val users = factions.flatMap(seats.get).toSet
            reports = latest + (g -> Report(n, users))
            waitedSince = since -- since.keys.filter(_._1 == g) ++ users.map(u => (g, u) -> 0L)
            Files.createDirectories(dir)
            Ranking.append(state, row(g, n, users.toList.sorted.mkString(",")))
        }
    }

    // games that have ended (their log holds the game over), never pinged: a game's last report is from before its end, as the
    // client asks nothing after it, so its last seat would look waited for; asked only when a ping is due, and kept once true.
    // Only Root and Arcs record their game over in the log; the other games (Company of Heroes, Pincer, Northgard, Cyclades) end
    // in a step that isn't recorded, so a game with a result reported (Ranking's results, /report-result) has ended too, and
    // since 2026-12-07 the client reports a turn asking nobody when it reaches the end (Company of Heroes' Ford at Bridge was
    // reminded twice the day after it ended, 2026-12-06)
    @volatile var ended = Set[String]()

    // at the server's start: the games with a result reported
    def endedFromResults() : Unit =
        try { val gg = Ranking.recorded().flatMap(_.headOption).toSet ; synchronized { ended ++= gg } }
        catch { case e : Exception => println("Turn pings: results not read: " + e) }

    def over(g : String) : Boolean = ended.contains(g) || Turns.finished(g) || Resign.resigned(g) || {
        val r = run(entries.filter(_.journalId === g).filter(_.text like "%GameOver%").exists.result)
        if (r)
            ended += g
        r
    }

    // the seats due a ping (see above), pinged
    def sweep() : Unit = synchronized {
        val now = System.currentTimeMillis
        latest.toList.sortBy(_._1).foreach { case (g, r) =>
            r.users.toList.sorted.foreach { u =>
                val start = since.getOrElse((g, u), 0L)
                val mine = pings.getOrElse((g, u), Nil).filter(_ >= start)
                val due =
                    if (mine.isEmpty)
                        now - start >= (if (inBattle(g, u)) battleDelay else delay)
                    else
                        mine.size <= reminders && now - (start +: mine).max >= remind
                if (start > 0 && due && now - lastPing(g, u) >= gap && !over(g) && !live(g))
                    try attempt(g, u, reminder = mine.nonEmpty) catch { case e : Exception => println("Turn ping failed: " + e) }
            }
        }
    }

    // a Live Game (Root's setup, LiveGameMode in its lobby's options) gets no turn pings or reminders: its players are at the table or in
    // voice together (Discord root-feedback, 2026-12-03); its thread, first turn line and final scores stay
    def live(game : String) : Boolean = lobbyOf(game).exists(_.lines.exists(l => l.startsWith("options ") && l.split(' ').contains("LiveGameMode")))

    // the seat is asked about a battle on another's turn: its client's reason is "defend" (Root's ambushes and hits, Northgard's fights)
    def inBattle(game : String, user : String) : Boolean = lobbyOf(game).exists { l =>
        l.lines.map(_.split(" ").toList).collectFirst { case "user" :: s :: u :: _ if u == user => s }.flatMap(s => Turns.reason(game, s)).exists(r => r.startsWith("defend") || r.startsWith("banished"))
    }

    // what the server knows of the given games' pings (the "pings <game> ..." change; 2026-11-24, to check a missed ping): each
    // report's row of state.tsv (log index, the users waited for, the time), then the pings sent, with the seats' names, last 40 lines
    def history(games : List[String]) : List[String] = synchronized {
        games.flatMap { g =>
            val l = lobbyOf(g)
            def who(us : String) = us.split(',').filter(_.nonEmpty).map(u => l.map(nameOf(_, u)).getOrElse(u)).mkString(",")
            val reports = rows(state).filter(_.headOption.contains(g)).map { case _ :: i :: us :: rest => rest.headOption.getOrElse("?") + " waits " + i + " " + who(us) ; case r => r.mkString(" ") }
            val sent = rows(pinged).filter(_.lift(1).contains(g)).map(r => r.headOption.getOrElse("?") + " pinged " + who(r.lift(2).getOrElse("")))
            (g + ": " + l.map(_.title).getOrElse("lobby not found") + ", reason now: " + Turns.reasonsOf(g)) +: (reports ++ sent).sorted.takeRight(40).map("  " + _)
        }
    }

    // a game's lobby lines, by the "server <game>" line its lobby holds
    case class Lobby(meta : String, title : String, lines : List[String], lobby : String)

    val lobbies = new java.util.concurrent.ConcurrentHashMap[String, Lobby]()

    def lobbyOf(game : String) : Option[Lobby] = Option(lobbies.get(game)).orElse {
        run(entries.filter(_.text === ("server " + game)).map(_.journalId).result.headOption).map { l =>
            val lines = run(entries.filter(_.journalId === l).sortBy(_.index).map(_.text).result).toList
            def first(k : String) = lines.find(_.startsWith(k + " ")).map(_.drop(k.length + 1)).getOrElse("")
            val r = Lobby(first("meta"), first("title"), lines, l)
            lobbies.put(game, r)
            r
        }
    }

    // the seats' names: the ranking name the seat plays under, else the name typed for it
    def nameOf(lobby : Lobby, user : String) : String =
        Ranking.seatNames().get(user).map(Tournament.display).orElse {
            (lobby.lines ++ run(entries.filter(_.journalId === lobby.lobby).map(_.text).result).toList).reverse
                .find(t => t.startsWith("name " + user + " ") || t.startsWith("prename " + user + " ")).map(_.split(' ').drop(2).mkString(" "))
        }.getOrElse("an open seat")

    // the Discord user ID to ping for a seat: its ranking name's, if pings are on for it
    // (in a tournament game, unless turned off: the players gave their ID to be pinged in their table's thread)
    // (in a Discord LFG game, Lfg.scala: the ID the player joined with, unless the name they play under turned pings off)
    def mentionOf(user : String, tournament : Boolean = false) : Option[String] =
        Lfg.discordOf(user).filter(_ => !Ranking.seatNames().get(user).exists(k => setting(k) == Some(false))).orElse(
        Ranking.seatNames().get(user).filter(k => if (tournament) setting(k) != Some(false) else pingsOn(k)).flatMap(Tournament.discordId))

    def setting(k : String) : Option[Boolean] = rows(settings).filter(_.headOption.contains(k)).lastOption.flatMap(_.lift(1)).map(_ == "on")

    def pingsOn(k : String) = !setting(k).contains(false)

    // "ok", or "no" for a name the code doesn't hold
    def setPings(key : String, name : String, on : Boolean) : String = synchronized {
        val k = Ranking.clean(name).toLowerCase
        if (!Tournament.ownedKeys(key).contains(k))
            "no"
        else {
            Ranking.append(settings, row(k, if (on) "on" else "off"))
            "ok"
        }
    }

    // the names a code holds: name, Discord, pings on or off
    def mine(key : String) : String =
        Tournament.ownedKeys(key).toList.sorted.map(k => row(Tournament.display(k), Tournament.discordOf(k).getOrElse(""), if (pingsOn(k)) "on" else "off", if (Tournament.storedId(k).nonEmpty) "ping" else "")).mkString("\n")

    // a tournament table's game: its table's own thread (Tournament.scala), which its players already follow
    def table(game : String) : Option[(Int, String)] = Tournament.cups().flatMap(c => c.tables.find(_.game == game).map(t => (c.n, t.id))).headOption

    // (now: post on the calling thread, for a post already on the poster's, like the hecklers'; persona: Tournament.post's)
    // (components: buttons, Tournament.post's, like linkButton)
    // (pinged: the seat a turn ping or first-turn line is for, so it is deleted once a later ping makes it stale: tidy)
    // (said: a Roast Me turn ping's jab, apart from the ping in text, so only the jab goes behind the button: Voices)
    // Every post goes out from the bot once the game's thread is there (Tournament.botPost), else through the webhook as before. A post
    // with a persona (a voice speaking: the hecklers, the Herald, the Propaganda War) is, from the bot, one line, "A message from ...",
    // with a button that shows the message only to whoever taps it (Voices.scala); through the webhook it goes whole, as before.
    def post(game : String, lobby : Lobby, text : String, ids : List[String], persona : String = "", now : Boolean = false, components : String = "", extra : String = "", asBot : Boolean = false, fallback : Option[(String, String)] = None, pinged : String = "", said : String = null) {
        // (a voice's post and the Major's round report are kept as "~<voice>" and "~report": only each one's newest stays in the thread)
        val kept = if (pinged.nonEmpty) pinged else if (persona.nonEmpty) "~" + Voices.field(persona, "username") else if (components.contains("cohreport:")) "~report" else ""
        // (a Roast Me turn ping carries its heckler's jab, so it also takes the place of that voice's earlier post: 2026-12-19, Garrett: in
        // Async ep rc the Court Crow's 10:44 post stayed when geffrey's 10:59 ping came with a new jab, as the ping was kept as the seat only)
        val voice = if (pinged.nonEmpty && persona.nonEmpty && said != null) "~" + Voices.field(persona, "username") else ""
        def go(f : () => Option[Posted]) = { val g = () => { val p = f() ; if (kept.nonEmpty) p.foreach(x => tidy(game, kept, x, voice)) } ; if (now) g() else Tournament.poster.execute(() => g()) }
        // the webhook, the thread's key, its name for a new thread, and the file its id is kept in
        val target : Option[(String, String, String, java.nio.file.Path)] = table(game) match {
            case Some((n, id)) =>
                Tournament.forumWebhook.orElse(Tournament.webhook).map(url => (url, Tournament.threadKey(n, id), Tournament.threadName(n, id), Tournament.threads))
            case None =>
                val name = (if (lobby.title.nonEmpty) lobby.title else "Game " + game.take(6)) + " · " + metas.getOrElse(lobby.meta, lobby.meta)
                oldThread(lobby.meta, game) match {
                    // a game running when its turns webhook was set for new games only (setHook)
                    case Some(url) => Some((url, game, name, oldThreads(slotOf(lobby.meta, game))))
                    case None => webhookFor(lobby.meta, game).map(url => (url, game, name, threadsFor(lobby.meta, game)))
                }
        }
        target.foreach { case (url, key, name, file) =>
            // a game with no thread yet gets its post first, so its thread starts with its players and spectator link, never with a
            // round report or a jest (2026-12-18: The Mill by the Hedgerow, made on the Company of Heroes site, had its thread opened by
            // the Major's Round 1 report, as a site game's lobby got no post and its players, with no Discord linked, no ping)
            if (table(game).isEmpty && Tournament.threadOf(key, file).isEmpty && !introduced(game))
                introduce(game, lobby, "Ongoing", now)
            val whole = if (said == null) text else text + "\n" + said
            go { () =>
                val byBot =
                    if (persona.nonEmpty && Tournament.threadOf(key, file).nonEmpty && DiscordBot.token.nonEmpty) {
                        val s = Voices.Said(Voices.field(persona, "username"), Voices.field(persona, "avatar_url"), Voices.gifOf(persona + extra), if (said == null) text else said)
                        val id = Voices.keep(game, s)
                        Tournament.botPost(key, file, (if (said == null) "" else text + "\n") + Voices.teaser(s), ids, Voices.button(id, s, components))
                    }
                    else
                        Tournament.botPost(key, file, text, ids, components, extra)
                byBot.orElse(Tournament.post(url, whole, key, name, ids, file, persona, components, extra, asBot, fallback))
            }
        }
    }

    // DELETING OLD TURN PINGS (2026-12-18, Garrett: "I get a ping that it's my turn, I take my turn, and then the next person gets their
    // ping. Can the bot go and delete the previous message, so that way you don't scroll through for 30 seconds and see nothing but turn
    // pings before you get to a conversation": the game threads are for table talk). Every turn ping, reminder and first-turn line is
    // kept (ping-posts.tsv: game, user, thread, message, the webhook that posted it or "" for the bot), and when a new one goes out in
    // the game the earlier ones are deleted: those of seats the game no longer waits for, and the same seat's (a reminder takes its
    // first ping's place). A seat still waited for keeps its ping (one player answering a battle while another takes their turn). When
    // the game ends (its final scores, a resignation) every one left goes. The voices' posts (the hecklers' jests, the Herald's reports,
    // the Propaganda War's remarks, as user "~<voice>") and the Major's round reports ("~report") are kept the same way, and each goes
    // when a newer one of the same voice (or report) is posted in the game, the last ones staying after the game ends (Garrett,
    // 2026-12-18, "Yes": newer jests and reports delete the old). Nothing else is deleted: the game's post, the final scores. A webhook deletes its own messages and the bot its own, with no permission needed.
    case class Posted(channel : String, message : String, hook : String)

    object Posted {
        // the message's own id and channel_id: the top-level keys of Discord's answer (its mentions and author carry ids too)
        def of(body : String, hook : String) : Option[Posted] = {
            val top = topLevel(body)
            for (m <- top.get("id"); c <- top.get("channel_id")) yield Posted(c, m, hook)
        }

        def topLevel(json : String) : Map[String, String] = {
            var out = Map[String, String]()
            var depth = 0
            var i = 0
            var key : Option[String] = None
            def str() : String = { val b = new StringBuilder ; i += 1 ; while (i < json.length && json(i) != '"') { if (json(i) == '\\') i += 1 ; if (i < json.length) b += json(i) ; i += 1 } ; i += 1 ; b.toString }
            while (i < json.length) json(i) match {
                case '"' =>
                    val v = str()
                    if (depth == 1) key match {
                        case None if json.drop(i).dropWhile(_.isWhitespace).startsWith(":") => key = Some(v)
                        case Some(k) => out += k -> v ; key = None
                        case None =>
                    }
                case '{' | '[' => depth += 1 ; i += 1
                case '}' | ']' => depth -= 1 ; i += 1 ; if (depth == 1) key = None
                case ',' => if (depth == 1) key = None ; i += 1
                case _ => i += 1
            }
            out
        }
    }

    val pingPosts = dir.resolve("ping-posts.tsv")

    // each game's turn pings still in its thread: game -> (user, post), oldest first (rows with "-" as the user are deletions)
    var keptPosts : Map[String, List[(String, Posted)]] = null

    def keptOf(game : String) : List[(String, Posted)] = pingLock.synchronized {
        if (keptPosts == null) {
            var m = Map[String, List[(String, Posted)]]()
            rows(pingPosts).foreach {
                case g :: "-" :: _ :: msg :: _ => m += g -> m.getOrElse(g, Nil).filter(_._2.message != msg)
                case g :: u :: c :: msg :: h => m += g -> (m.getOrElse(g, Nil) :+ (u, Posted(c, msg, h.headOption.getOrElse(""))))
                case _ =>
            }
            keptPosts = m
        }
        keptPosts.getOrElse(game, Nil)
    }

    val pingLock = new Object

    // a new turn ping posted (on the poster's thread): kept, and the game's stale ones deleted
    // (voice: the "~<voice>" whose jab the new ping carries, whose earlier posts go too; the ping itself is kept as its seat's)
    def tidy(game : String, user : String, posted : Posted, voice : String = "") {
        val waited = synchronized { latest.get(game).map(_.users).getOrElse(Set()) }
        // (a voice's post or a report goes only for a newer one of its own: "~" users)
        val stale = keptOf(game).filter { case (u, p) => p.message != posted.message && (u == user || (voice.nonEmpty && u == voice) || (!waited.contains(u) && !u.startsWith("~") && !user.startsWith("~"))) }
        pingLock.synchronized {
            keptPosts += game -> (keptOf(game) :+ (user, posted))
            Files.createDirectories(dir)
            Ranking.append(pingPosts, row(game, user, posted.channel, posted.message, posted.hook))
        }
        stale.foreach(s => delete(game, s._2))
    }

    // the game is over: every ping left in its thread deleted, after what the poster has queued (its final scores)
    def clearPings(game : String) : Unit = Tournament.poster.execute { () => keptOf(game).filterNot(_._1.startsWith("~")).foreach(p => delete(game, p._2)) }

    def delete(game : String, p : Posted) : Unit = try {
        def call(url : String, auth : Option[String]) = {
            val b = java.net.http.HttpRequest.newBuilder(java.net.URI.create(url)).timeout(java.time.Duration.ofSeconds(10)).DELETE()
            auth.foreach(t => b.header("Authorization", "Bot " + t))
            var r = Tournament.client.send(b.build(), java.net.http.HttpResponse.BodyHandlers.ofString(UTF_8))
            if (r.statusCode == 429) {
                val wait = "\"retry_after\"\\s*:\\s*([0-9.]+)".r.findFirstMatchIn(r.body).flatMap(_.group(1).toDoubleOption).getOrElse(2.0)
                Thread.sleep((wait.min(10.0) * 1000).toLong + 250)
                r = Tournament.client.send(b.build(), java.net.http.HttpResponse.BodyHandlers.ofString(UTF_8))
            }
            r.statusCode
        }
        // (a thread's first message is the thread itself in a forum: never deleted, as it would leave "original message was deleted")
        val code =
            if (p.message == p.channel) 204
            else if (p.hook.isEmpty) DiscordBot.token.map(t => call("https://discord.com/api/v10/channels/" + p.channel + "/messages/" + p.message, Some(t))).getOrElse(0)
            else {
                val base = p.hook.takeWhile(_ != '?') + "/messages/" + p.message
                val c = call(base + "?thread_id=" + p.channel, None)
                // (a post in the webhook's channel itself, a text channel, takes no thread_id)
                if (c / 100 == 4 && c != 404 && c != 429) call(base, None) else c
            }
        // done, or already gone (deleted by hand): forgotten
        if (code / 100 == 2 || code == 404) pingLock.synchronized {
            keptPosts += game -> keptOf(game).filter(_._2.message != p.message)
            Ranking.append(pingPosts, row(game, "-", p.channel, p.message))
        }
        else
            println("Turn pings: old ping not deleted: " + code)
    } catch { case e : Exception => println("Turn pings: old ping not deleted: " + e) }

    // the "My link" button under every turn ping (2026-12-16, asked for): a tap gets the tapper, privately, their own seat's link in the
    // game (MyLinks.forGame, through Lfg.interaction); only on posts the bot can put buttons on (Tournament.botOwned)
    def linkButton(game : String) : String =
        if (("seatlink:" + game).length > 100) ""
        else "[{\"type\":1,\"components\":[{\"type\":2,\"style\":2,\"emoji\":{\"name\":\"🔗\"},\"custom_id\":" + Tournament.json("seatlink:" + game) + "}]}]"


    // a faction's (or clan's) emoji, with a space after it, for its name in a game of that meta (2026-11-25, asked for): the report names
    // the faction as the game shows it, so a Root faction is found by its label in the LFG catalog ("Vagabond (Thief)" by "Vagabond"), a
    // clan by its first word ("Stag Clan"); none for a faction with no emoji. Also used by Royal Claim's tournament scores (Tournament.scores).
    def factionIcon(meta : String, faction : String) : String = try {
        if (nortMetas.contains(meta))
            Lfg.nortClans.find(c => faction.toLowerCase.startsWith(c.toLowerCase + " ") || faction.equalsIgnoreCase(c)).map(Lfg.clanIcon).getOrElse("")
        else if (rootMetas.contains(meta)) {
            val name = faction.takeWhile(_ != '(').trim
            LfgSetup.catalog(Lfg.root.meta).flatMap(_.options.find(o => o.name.startsWith("IncludeFaction(") && o.label.trim.equalsIgnoreCase(name)))
                .map(o => LfgSetup.emojiText(o.name)).getOrElse("")
        }
        // Pincer's colors and Company of Heroes' factions by the emoji their LFG picks show (2026-11-27)
        // (a Company of Heroes faction by its emblem, the bot's own emoji, 2026-12-17)
        // (Arcs' colors by their glyphs and Pincer's by their colonies, the bot's own emojis, 2026-12-18)
        else Lfg.sideOf(meta, faction).map(x => (if (meta == "tactics") Lfg.sideEmoji(Lfg.coh, x.value) else if (meta.startsWith("arcs")) Lfg.sideEmoji(Lfg.arcs, x.value)
            else if (meta == "pincer") Some(Lfg.lib("pincer", "piece", "colony-" + x.label.toLowerCase)).filter(_.nonEmpty) else None).getOrElse(x.emoji)).filter(_.nonEmpty).map(_ + " ").getOrElse("")
    } catch { case _ : Exception => "" }

    // FINAL SCORES (owner, 2026-11-25: "when a game ends, always have Command Warren post the final scores with a congratulation
    // message"): the first result a finished game's clients report (/report-result, Ranking.report) is posted in the game's thread by its
    // turns webhook (Command Warren for Root): the winners congratulated, mentioned when they can be pinged, then every seat's faction and
    // final score, winners first, best score first, seat order on ties. The sides are "W:" and "L:", each seat "<user>/<faction>/<seat>/
    // <players>/<score>" (RankingSeat.token), people only. A tournament table's game is left out: Tournament.reported congratulates it.
    // a game's result as it is reported (/report-result): its turn pings stop at once, and the final scores wait a minute, so the
    // bulletins of its last moves (the Propaganda War's last Damage Phase, the Herald's, the hecklers'), which come with the closing
    // turn report a moment later, are posted first and the scores are the thread's last post (2026-12-13, asked for: Mill past
    // Crossing's scores were missed under the last bulletin). The poster posts in order, so anything queued before then goes first.
    // (the minute's wait is a timer a restart loses: The River over the Mill's result came in at 22:30:48 on 2026-12-18, a deploy
    // restarted the server within the minute and its scores were never posted; so a game whose scores are due is kept in finals.tsv,
    // "<game> due" then "<game> done", and the server's start posts the ones still due from the last two days, finalsDue)
    val finals = dir.resolve("finals.tsv")

    def finishedLater(game : String, sides : String) : Unit = if (discordFor(game)) {
        synchronized { ended += game }
        try { Files.createDirectories(dir) ; Ranking.append(finals, row(game, "due", System.currentTimeMillis)) }
        catch { case e : Exception => println("Turn pings: final scores not kept: " + e) }
        timer.schedule(new Runnable { def run() = finished(game, sides) }, 60, java.util.concurrent.TimeUnit.SECONDS)
    }

    // at the server's start: the final scores due and not posted before a restart, each from the result its game reported
    def finalsDue() : Unit = try {
        val rr = rows(finals)
        val done = rr.collect { case g :: "done" :: _ => g }.toSet
        val since = System.currentTimeMillis - 2 * 24 * 3600 * 1000L
        val due = rr.collect { case g :: "due" :: t :: _ if !done.contains(g) && t.toLongOption.exists(_ > since) => g }.distinct
        val results = Ranking.recorded()
        due.zipWithIndex.foreach { case (g, i) =>
            results.filter(_.headOption.contains(g)).lastOption.flatMap(_.lift(4)).foreach { sides =>
                timer.schedule(new Runnable { def run() = finished(g, sides) }, 60 + 5 * i, java.util.concurrent.TimeUnit.SECONDS)
            }
        }
    }
    catch { case e : Exception => println("Turn pings: final scores due not read: " + e) }

    def finished(game : String, sides : String) : Unit = try {
        synchronized { ended += game }
        try { Files.createDirectories(dir) ; Ranking.append(finals, row(game, "done", System.currentTimeMillis)) }
        catch { case e : Exception => println("Turn pings: final scores not kept: " + e) }
        if (table(game).isEmpty) lobbyOf(game).filter(l => metas.contains(l.meta) && webhookFor(l.meta, game).nonEmpty).foreach { lobby =>
            case class S(won : Boolean, user : String, faction : String, seat : Int, score : String) {
                def rank = if (score == "D") Int.MaxValue else score.toIntOption.getOrElse(-1)
                // a seat with no user is a bot's: the clients report bots' seats too since 2026-12-19, with no user, so a game against
                // bots, or whose people are all on one team, has a result and final scores (The River past the Chapel, two people and
                // two Hard bots, had none, as a result needed people on two sides)
                def bot = user.isEmpty
            }
            val seats = sides.split(';').toList.flatMap(t => t.split(":", 2).toList match {
                case w :: rest :: Nil if w == "W" || w == "L" => rest.split(',').toList.flatMap(x => x.split("/", -1).toList match {
                    case u :: f :: seat :: _ :: sc :: _ if u != "*" && (u.nonEmpty || f.nonEmpty) => Some(S(w == "W", u, f.replace('_', ' '), seat.toIntOption.getOrElse(99), sc))
                    case _ => None
                })
                case _ => Nil
            }).distinctBy(s => if (s.bot) "/" + s.faction + "/" + s.seat else s.user)
            // a bot's level by its seat's faction ("bot <faction> <level>" in the lobby), "Bot" when none matches
            val bots = lobby.lines.map(_.split(' ').toList).collect { case "bot" :: f :: level :: _ => (f, level) }
            def botName(s : S) = bots.find { case (f, _) => sideLabel(lobby.meta, f).equalsIgnoreCase(s.faction) || f.equalsIgnoreCase(s.faction) }
                .orElse(bots.find { case (f, _) => s.faction.toLowerCase.contains(f.toLowerCase) }).map(_._2 + " bot").getOrElse("Bot")
            def label(s : S) = if (s.bot) botName(s) else nameOf(lobby, s.user)

            if (seats.nonEmpty) {
                val unit = if (rootMetas.contains(lobby.meta) || lobby.meta == "tactics") "VP" else if (lobby.meta.startsWith("nort")) "fame" else if (lobby.meta == "pincer") "Royal Seals" else if (lobby.meta.startsWith("arcs")) "Power" else "points"
                def points(s : S) = if (s.score == "D") "dominance" else if (s.score.isEmpty) "" else s.score + " " + unit
                def icon(s : S) = factionIcon(lobby.meta, s.faction)
                val winners = seats.filter(_.won)
                val ids = winners.filterNot(_.bot).flatMap(w => mentionOf(w.user))
                def who(s : S) = "**" + label(s) + "**" + (if (s.bot) "" else mentionOf(s.user).map(i => " (<@" + i + ">)").getOrElse(""))
                val title = "**" + (if (lobby.title.nonEmpty) lobby.title else "the game") + "**"
                val head = winners match {
                    case Nil => "🏁 " + title + " has ended."
                    case w :: Nil => "🎉 Congratulations to " + who(w) + " on winning " + title + " as the **" + w.faction + "**" + (if (points(w).nonEmpty) ", with " + points(w) else "") + "!"
                    case ww => "🎉 Congratulations to " + ww.map(who).mkString(" and ") + " on winning " + title + " together!"
                }
                val lines = seats.sortBy(s => (!s.won, -s.rank, s.seat)).map(s => (if (s.won) "🏆 " else "▫️ ") + icon(s) + label(s) + " (" + s.faction + ")" + (if (points(s).nonEmpty) " · " + points(s) else ""))
                post(game, lobby, head + "\n**Final scores**\n" + lines.mkString("\n"), ids)
            }
        }
        // the pings left in the thread, after the final scores (a tournament table's too)
        clearPings(game)
    }
    catch { case e : Exception => println("Turn pings: final scores not posted: " + e) }

    // a player resigned (Resign.scala; 2026-12-11): the game is over for everyone, and its thread says so, mentioning the other players
    def resigned(game : String, user : String, faction : String) : Unit = if (discordFor(game)) try {
        synchronized { ended += game }
        lobbyOf(game).filter(l => metas.contains(l.meta) && (webhookFor(l.meta, game).nonEmpty || table(game).nonEmpty)).foreach { lobby =>
            val others = lobby.lines.map(_.split(' ').toList).collect { case "user" :: _ :: u :: Nil if u != user => u }.distinct
            val ids = others.flatMap(u => mentionOf(u, table(game).nonEmpty))
            val title = "**" + (if (lobby.title.nonEmpty) lobby.title else "the game") + "**"
            val name = Option(nameOf(lobby, user)).filter(_ != "an open seat").getOrElse("A player")
            val f = faction.replace('_', ' ')
            post(game, lobby, "🏳️ **" + name + "**" + (if (f.nonEmpty) " (" + factionIcon(lobby.meta, f) + f + ")" else "") + " resigned " + title + ". The game is over." +
                (if (ids.nonEmpty) " " + ids.map(i => "<@" + i + ">").mkString(" ") else ""), ids)
        }
        clearPings(game)
    }
    catch { case e : Exception => println("Turn pings: resignation not posted: " + e) }

    // a new game's lobby was written (its first lines, with "server <game>"): its post, with its players and spectator link
    def lobbyWritten(lobby : String, lines : List[String]) {
        try {
            val game = lines.find(_.startsWith("server ")).map(_.drop(7).trim).getOrElse("")
            val meta = lines.find(_.startsWith("meta ")).map(_.drop(5).trim).getOrElse("")
            if (game.nonEmpty && metas.contains(meta) && webhookFor(meta, game).nonEmpty && !introduced(game)) {
                val l = Lobby(meta, lines.find(_.startsWith("title ")).map(_.drop(6)).getOrElse(""), lines, lobby)
                lobbies.put(game, l)
                introduce(game, l, "New")
            }
        }
        catch {
            case e : Exception => println("Turn pings: new game not posted: " + e)
        }
    }

    def introduced(game : String) = rows(created).exists(_.headOption.contains(game))

    // a game's spectator link (its lobby's "Spectator" seat, as every online, LFG and tournament game has), on the site that shows it
    def watchLink(game : String, l : Lobby) : Option[String] =
        run((for { p <- plays.filter(_.journalId === l.lobby) ; u <- users.filter(_.id === p.userId).filter(_.name === "Spectator") } yield p.secret).result.headOption)
            .map(s => Sites.siteOf(game) + "/play/" + l.meta + "/" + s)

    // a game's post, with its players and spectator link, which opens its thread: when its lobby is written ("New"), or before the
    // first ping of a game made before turn pings or before the turns webhook was set (2026-11-21), so its thread starts with it
    def introduce(game : String, l : Lobby, what : String, now : Boolean = false) {
        Ranking.append(created, row(game))
        val lines = l.lines
        val seats = lines.filter(_.startsWith("user ")).map(_.split(' ').toList).collect { case _ :: f :: u :: _ => (f, u) }
        val spectator = watchLink(game, l)
        val ids = seats.flatMap(s => mentionOf(s._2))
        // every seat in seating order, a person by name and a bot by its level, each with what it plays (2026-12-18, asked for: the
        // first post names everyone in the game, bots too, so a game against bots alone has its players listed)
        val who = lines.map(_.split(' ').toList).collect {
            case "user" :: f :: u :: _ => nameOf(l, u) + mentionOf(u).map(i => " (<@" + i + ">)").getOrElse("") + ", " + sideLabel(l.meta, f)
            case "bot" :: f :: level :: _ => level + " bot, " + sideLabel(l.meta, f)
        }
        val text = what + " " + metas(l.meta) + " game: **" + l.title + "**\n" +
            "Players:\n" + (if (who.isEmpty) "none\n" else who.map("• " + _ + "\n").mkString) +
            "Watch: " + spectator.map(s => "<" + s + ">").getOrElse("no spectator link") + "\n" +
            "Each player is mentioned here when it's their turn, unless they turned turn pings off under Rankings."
        post(game, l, text, ids, now = now)
    }

    // what a seat plays, by name: a Company of Heroes faction or a Pincer color as its LFG pick names it, a Northgard clan, a Root faction
    def sideLabel(meta : String, f : String) : String = try {
        if (nortMetas.contains(meta)) Heckler.clanName(f).replace("*", "").stripPrefix("the ")
        else if (rootMetas.contains(meta)) Heckler.factionName(f).replace("*", "")
        else Lfg.sideOf(meta, f).map(_.label).filter(_.nonEmpty).getOrElse(f)
    } catch { case _ : Exception => f }

    // a client's report (Turns.report): the game asks these factions after the log's first index entries
    // (a game made on a separate site has no Discord, Sites.scala, unless its site's turns webhook is set)
    def report(game : String, index : Int, factions : List[String]) : Unit = if (discordFor(game))
        try {
            // kept whether or not a webhook is set yet, so the pings can start as soon as one is
            lobbyOf(game).filter(l => metas.contains(l.meta)).foreach { l =>
                    val seats = l.lines.map(_.split(' ').toList).collect { case "user" :: f :: u :: _ => f -> u }.toMap
                    waiting(game, index, factions.flatMap(seats.get).toSet)
                }
        }
        catch {
            case e : Exception => println("Turn pings: report failed: " + e)
        }

    // the log entries that end one turn or phase and start another (Root's turns, Northgard's turns and the year's phases): a seat
    // waited for on both sides of one is asked again in a new wait
    val boundaries = List("StartPlayerTurnAction", "EndTurnAction", "NextTurnAction", "StartYearAction", "ActionsPhaseAction",
        "CreaturePhaseAction", "HarvestAction", "WinterAction")

    def crossed(game : String, from : Int, to : Int) : Boolean =
        run(entries.filter(_.journalId === game).filter(_.index >= from).filter(_.index < to).map(_.text).result)
            .exists(t => boundaries.exists(b => t.startsWith(b + "(") || t == b))

    def waiting(game : String, index : Int, waiting : Set[String]) : Unit = synchronized {
        // (Turns.report has already dropped stale reports, and kept those after a fix shortened the log)
        val before = latest.get(game)
        if (before.exists(b => b.index == index && b.users == waiting))
            return

        val now = System.currentTimeMillis
        val all = before.map(_.users).getOrElse(Set())

        // seats still waited for after the log passed a turn or phase boundary: a new wait
        val fresh = if (before.exists(_.index < index) && (all & waiting).nonEmpty && crossed(game, before.get.index, index)) all & waiting else Set[String]()
        if (fresh.nonEmpty) {
            Files.createDirectories(dir)
            Ranking.append(state, row(game, index, (all -- fresh).toList.sorted.mkString(","), Ranking.now()))
        }
        val was = all -- fresh

        // a wait of a day or more just ended: the slow turn's troll gets the crow (Heckler.slow; 2026-11-25)
        // (only when the game now waits on someone else: a stray report waiting on nobody ends no turn)
        if (waiting.nonEmpty) (was -- waiting).foreach(u => since.get((game, u)).filter(t => now - t >= 24 * 3600 * 1000L).foreach(t => Heckler.slow(game, u, (now - t) / 3600000)))

        reports = latest + (game -> Report(index, waiting))
        waitedSince = since -- (was -- waiting).map(u => (game, u)) ++ (waiting -- was).map(u => (game, u) -> now)
        Files.createDirectories(dir)
        Ranking.append(state, row(game, index, waiting.toList.sorted.mkString(","), Ranking.now()))
        // (the sweep pings the seats newly waited for a minute from now)

        // WHO GOES FIRST (2026-11-21: in an Advanced Setup game the seat order is drawn in the game, the first player opened the
        // game before the minute was up, so the thread never said it was their turn): a game whose first report comes now is
        // watched (firsts.tsv, "watch"), and the first time it waits for one seat alone the thread says who that is, mentioning
        // them ("told"); games reported before this keep their pings only
        if (before.isEmpty)
            Ranking.append(firsts, row(game, "watch"))
        if (waiting.size == 1 && firstState(game).contains("watch"))
            try announceFirst(game, waiting.head) catch { case e : Exception => println("Turn pings: first player not posted: " + e) }
    }

    val firsts = dir.resolve("firsts.tsv")

    def firstState(game : String) : Option[String] = rows(firsts).filter(_.headOption.contains(game)).lastOption.flatMap(_.lift(1))

    def announceFirst(game : String, user : String) {
        Ranking.append(firsts, row(game, "told"))
        lobbyOf(game).filter(l => metas.contains(l.meta)).foreach { l =>
            if (introduced(game) || table(game).nonEmpty) {
                val id = mentionOf(user, table(game).nonEmpty)
                post(game, l, reasonOf(game, l, user)._1 + "**" + nameOf(l, user) + "** takes the first turn in **" + l.title + "**" + id.map(i => " (<@" + i + ">)").getOrElse("") + ".", id.toList, components = linkButton(game), pinged = id.map(_ => user).getOrElse(""))
                // the seat is told now: its first ping waits for its next turn
                id.foreach { _ =>
                    sent = pings + ((game, user) -> (System.currentTimeMillis :: pings.getOrElse((game, user), Nil)))
                    Ranking.append(pinged, row(Ranking.now(), game, user))
                }
            }
        }
    }

    // every seat the games wait for, at once (the "ping waiting" change): how many were pinged
    def pingWaiting() : Int = synchronized {
        latest.toList.sortBy(_._1).flatMap { case (g, r) => r.users.toList.sorted.map(u => (g, u)) }.count { case (g, u) =>
            try ping(g, u) catch { case e : Exception => println("Turn ping failed: " + e) ; false }
        }
    }

    // the seats the given games wait for, pinged at once (the "ping waiting <game> ..." change; 2026-11-21): a line for each game,
    // saying who was pinged and why anyone wasn't
    def pingWaitingIn(games : List[String]) : List[String] = synchronized {
        games.map { g =>
            // a game whose reports came while no turns webhook was set has none here: the one Turns kept stands in for it
            if (latest.get(g).isEmpty)
                Turns.last(g).foreach { case (n, factions) => seed(g, n, factions) }
            latest.get(g) match {
                case None => g + ": no turn report yet (no one has opened it since turn reports came)"
                case Some(r) if r.users.isEmpty => g + ": waits for no seat with a user"
                case Some(r) =>
                    val name = lobbyOf(g).map(l => (if (l.title.nonEmpty) l.title + " " else "")).getOrElse("")
                    g + " " + name + "(log " + r.index + "): " + r.users.toList.sorted.map { u =>
                        val who = lobbyOf(g).map(l => nameOf(l, u)).getOrElse(u)
                        who + " " + (try attempt(g, u) catch { case e : Exception => "failed: " + e })
                    }.mkString(", ")
            }
        }
    }

    // WHY IT'S THEIR TURN (asked for on 2026-11-21): the reason the seat's client gave (Turns.reason; the client's Meta.turnReason,
    // root/turn-reasons.scala and nort/turn-reasons.scala: a tag, maybe "/<faction>") as an emoji in the server's own style (the
    // Discord server's sword or axe, its deck, map and faction emojis, else the bot's icons, LfgSetup.emojiText) and a few words;
    // ("", "it's your turn") for a client that gave none
    def reasonOf(game : String, lobby : Lobby, user : String) : (String, String) = {
        val seat = lobby.lines.map(_.split(" ").toList).collectFirst { case "user" :: s :: u :: _ if u == user => s }
        val r = seat.flatMap(s => Turns.reason(game, s)).getOrElse("")
        // "<tag>/<faction>", and for a battle or an Entreat "/<other faction>" too (who attacks whom, who entreated; 2026-11-22)
        val (tag, faction, other) = r.split("/", 3).toList match {
            case t :: f :: o :: _ => (t, Some(f), Some(o).filter(_.nonEmpty))
            case t :: f :: Nil => (t, Some(f), None)
            case t :: _ => (t, None, None)
            case _ => ("", None, None)
        }
        val nort = nortMetas.contains(lobby.meta)
        // the faction's (or clan's) emoji: the one the reason names, else the seat's own when the seat is a faction (Root's and
        // Northgard's standard games; an Advanced Setup or Adset seat drafts its faction in the game, so only a reason names it)
        def iconOf(f : String) = if (nort) Lfg.clanIcon(f) else LfgSetup.emojiText("IncludeFaction(" + f + ")")
        // COMMAND WARREN'S LIBRARY (2026-12-18, Garrett: "use those emojis as much as possible"): after a Root faction's head its warrior,
        // and after a Northgard clan's emblem its warchief in the player's color (the lobby's ColorOption, else the color of its seat)
        def l(game : String, kind : String, name : String) = Lfg.lib(game, kind, name)
        def sp(t : String) = if (t.isEmpty) "" else t + " "
        // (none in an Adset game, whose seats draft their clans: its lobby names no clan's color)
        def colorOf(clan : String) : Option[String] = {
            val opts = lobby.lines.find(_.startsWith("options ")).getOrElse("")
            ("ColorOption\\(" + java.util.regex.Pattern.quote(clan) + ",(\\w+)\\)").r.findFirstMatchIn(opts).map(_.group(1).toLowerCase).orElse {
                val seating = lobby.lines.find(_.startsWith("seating ")).map(_.split(" ").toList.drop(1)).getOrElse(Nil)
                List("blue", "red", "yellow", "purple", "green", "orange").lift(seating.indexOf(clan))
            }
        }
        // (one emoji a faction, 2026-12-18, Garrett: "You're duplicating emojis or overusing": the faction's head or the clan's emblem
        // alone, no warrior or warchief after it; and no picture of the voice posting the ping, The Major, the Quartermaster..., as the
        // post already shows it; a game with no faction emojis (Cyclades) leads with the seat's color)
        // (Garrett, the same evening: "I like the warchiefs, but only when the warchiefs are in play": a Northgard clan's emblem is
        // followed by its warchief in the player's color in games with the Warchiefs module, or its warchiefs alone, WarchiefPawns)
        val chiefs = nort && lobby.lines.find(_.startsWith("options ")).exists(_.split(' ').exists(o => o == "ModuleOption(Warchiefs)" || o == "WarchiefPawns"))
        def chiefOf(f : String) = if (!chiefs || f.startsWith("~")) "" else colorOf(f).map(c => l("nort", "unit", "chief-" + f.toLowerCase + "-" + c)).getOrElse("")
        def full(f : String) = iconOf(f) + sp(chiefOf(f))
        def colorMark(f : String) = try Lfg.sideOf(lobby.meta, f).map(_.emoji).filter(_.nonEmpty).map(_ + " ").getOrElse("") catch { case _ : Exception => "" }
        val head = if (gameIcons.contains(lobby.meta)) faction.orElse(seat).map(colorMark).getOrElse("")
            else faction.map(full).filter(_.nonEmpty).orElse(seat.map(full).filter(_.nonEmpty)).getOrElse("")
        // (the server's are :sword-root: and :axe-ng:, seen on 2026-11-21)
        def sword = LfgSetup.serverNamed(List("swordroot", "sword", "swords", "battle", "attack")).getOrElse("⚔️ ")
        def axe = LfgSetup.serverNamed(List("axeng", "axe", "battleaxe", "fight")).getOrElse("🪓 ")
        def e(key : String) = LfgSetup.emojiText(key)
        def w(icon : String) = icon.trim
        // a Northgard reason's icon never the bot's own (application) emoji: only the bot can post those, so a ping holding one went out
        // from the bot instead of the Northgard turns webhook (2026-11-27), and a heckler's post dropped it; the server's emoji, else Unicode
        def nortIcon(key : String, unicode : String) = Some(e(key)).filter(i => i.nonEmpty && !Tournament.appEmojis(i)).getOrElse(unicode + " ")
        // the other faction as its emoji and name ("by <emoji>**Marquise de Cat**"), its name from the LFG catalog when it has one
        // (a Northgard creature comes as "~<its name>": the Discord server's emoji of that name, if any, and the name)
        // (the creature's token from the bot's library, else the server's emoji of its name; 2026-12-18)
        def creature(n : String) = Some(l("nort", "creature", n.split(' ').filter(_.nonEmpty).mkString("_"))).filter(_.nonEmpty).map(_ + " ")
            .orElse(LfgSetup.serverNamed(List(LfgSetup.norm(n)))).getOrElse("") + "the **" + n + "**"
        val them = other.map { o => if (o.startsWith("~")) creature(o.drop(1)) else {
            val key = "IncludeFaction(" + o + ")"
            val name = if (nort) o else LfgSetup.catalog(Lfg.root.meta).map(_.label(key)).filter(_ != key).getOrElse(o)
            full(o) + "**" + name + "**"
        } }
        // PINCER AND COMPANY OF HEROES (2026-11-27, asked for): the game's icon, then the seat's color or faction emoji, and why
        if (sideReasons.contains(lobby.meta)) {
            // (an Arcs side comes as "<color>:<leader or Fate>" once the player has one, arcs/online.scala; 2026-12-08, asked for: the ping
            // calls them by it, as Root's and Northgard's name the faction, the color's emoji before it; before, the color alone)
            def split(f : String) = f.split(":", 2).toList match { case c :: n :: _ if n.replace('_', ' ').trim.nonEmpty => (c, Some(n.replace('_', ' ').trim)) ; case c :: _ => (c, None) ; case _ => (f, None) }
            def side(f : String) = Lfg.sideOf(lobby.meta, split(f)._1)
            def named(f : String) = split(f)._2.map("**" + _ + "** ").getOrElse("")
            // (Company of Heroes, 2026-12-17, Garrett: The Major's emoji library: the faction's emblem and the Commander's icon, the bot's own
            // emojis, so the ping goes out from the bot, The Major in Bad Crow Games' server; the webhook posts it with Unicode when the bot can't)
            val coh = lobby.meta == "tactics"
            val arcs = lobby.meta.startsWith("arcs")
            val pincer = lobby.meta == "pincer"
            // (Arcs and Pincer, 2026-12-18, Garrett: "every single ping in Arcs is now your color and your leader or Fate": the color's
            // glyph and the leader's or Fate's portrait; Pincer's color as its colony)
            def colorName(f : String) = side(f).map(_.label.toLowerCase).getOrElse("")
            def mark(f : String) : String = side(f).map { x =>
                val emblem = if (coh) Lfg.sideEmoji(Lfg.coh, x.value) else if (arcs) Lfg.sideEmoji(Lfg.arcs, x.value) else if (pincer) Some(l("pincer", "piece", "colony-" + x.label.toLowerCase)).filter(_.nonEmpty) else None
                val leader = if (coh) split(f)._2.flatMap(n => Lfg.cohEmoji("commander", x.value.stripSuffix("2") + ":" + n.split(' ').filter(_.nonEmpty).mkString("_"))).map(Lfg.emojiText)
                    else if (arcs) split(f)._2.map(n => l("arcs", "portrait", n.split(' ').filter(_.nonEmpty).mkString("_"))).filter(_.nonEmpty)
                    else None
                emblem.getOrElse(x.emoji) + leader.map(c => " " + c).getOrElse("")
            }.getOrElse("")
            val mine = sp(faction.orElse(seat).map(mark).getOrElse("")) + faction.map(named).getOrElse("")
            val vs = other.map(o => side(o).map(x => sp(mark(o)) + "**" + split(o)._2.getOrElse(x.label) + "**").getOrElse("**" + split(o)._2.getOrElse(split(o)._1) + "**"))
            // the reason's symbol from the game's own art where it has one, else Unicode
            def sym(kind : String, name : String, unicode : String) = if (coh) Lfg.cohEmoji(kind, name).map(Lfg.emojiText).getOrElse(unicode) else unicode
            // Arcs' and Pincer's symbols from their own art (2026-12-18), else the Unicode
            def art(game : String, kind : String, name : String, unicode : String) = Some(l(game, kind, name)).filter(_.nonEmpty).getOrElse(unicode)
            def arts(game : String, kind : String, names : List[String], unicode : String) = Some(names.map(n => l(game, kind, n)).filter(_.nonEmpty)).filter(_.nonEmpty).map(_.mkString(" ")).getOrElse(unicode)
            // the seat's own color, for its figures (Arcs' first letter, r-flagship; Pincer's name, frigate-red)
            lazy val myColor = faction.orElse(seat).map(f => split(f)._1).getOrElse("")
            def own(game : String, kind : String, piece : String, unicode : String) =
                if (game == "arcs") art("arcs", "figure", myColor.toLowerCase + "-" + piece, unicode) else art("pincer", "piece", piece + "-" + colorName(myColor), unicode)
            def by(word : String) = vs.map(" " + word + " " + _).getOrElse("")
            // the seat's CP cubes, three of them, in its faction's color (cube-<faction id>[2], tools/lfg-emoji.py)
            lazy val cubes : String = if (!coh) "" else faction.orElse(seat).map(f => split(f)._1).flatMap { f =>
                val ids = Map("US" -> "us", "BR" -> "british", "SU" -> "soviet", "WM" -> "wehrmacht", "OKW" -> "okw", "DAK" -> "dak")
                ids.get(f.stripSuffix("2")).flatMap(id => Lfg.cohEmoji("cube", id + (if (f.endsWith("2")) "2" else "")))
            }.map(c => List.fill(3)(Lfg.emojiText(c)).mkString).getOrElse("")
            val words = (lobby.meta, tag) match {
                case ("pincer", "setup") => "place your first colony " + own("pincer", "piece", "colony", "")
                case ("pincer", "defend") => "you're under attack " + art("pincer", "icon", "war", "⚔️") + by("by") + ": retreat " + art("pincer", "icon", "move", "") + ", fortify " + own("pincer", "piece", "fort", "") + " or take the hit"
                case ("pincer", "counter") => "counter-action " + art("pincer", "icon", "war", "⚔️") + by("against") + "?"
                case ("pincer", "peace") => vs.map(_ + " offers peace " + art("pincer", "icon", "peace", "🕊️")).getOrElse("a peace offer " + art("pincer", "icon", "peace", "🕊️"))
                case ("pincer", "surrender") => "pick a colony to keep " + own("pincer", "piece", "colony", "🏚️") + by("from")
                case ("pincer", "prisoner") => "place a returned prisoner " + own("pincer", "piece", "musketeer", "⛓️")
                case ("pincer", "revive") => "revive your frigate " + own("pincer", "piece", "frigate", "⛵") + "?"
                case ("pincer", "founders") => "Founder's Oath " + art("pincer", "seal", "founders-oath", "📜") + ": pick the harvest" + by("for")
                case ("pincer", "harvest") => "pick your harvest " + arts("pincer", "die", List("wheat", "fish", "lumber", "iron", "stone", "mustang"), "🌾")
                // THE MAJOR'S PING LIBRARY (2026-12-17, Garrett: "Build out the ping library for coh"): several lines a reason, in
                // MajorLines.scala, each with the bot's emojis from the art (the seat's CP cubes on its own turn, the resources in the
                // Supply Phase; Garrett, the same day: emojis "as much as possible")
                case ("tactics", t) if MajorLines.lines.contains(t) => MajorLines.line(t, {
                    case "setup" => sym("status", "setup", "")
                    case "ops" => sym("ops", "back", "📋")
                    case "range" => sym("symbol", "range", "🎯")
                    case "defense" => sym("symbol", "defense", "🛡️")
                    case "smoke" => "💨"
                    case "retreat" => sym("status", "retreat", "🏃")
                    case "he" => sym("damage", "he", "💥")
                    case "res" => if (coh && Lfg.cohEmoji("res", "manpower").nonEmpty) List("manpower", "munitions", "fuel").map(r => sym("res", r, "")).mkString(" ") else "🏭"
                    case "cubes" => cubes
                    case _ => ""
                })
                // ARCS (2026-12-05): the Quartermaster's plain words (arcs/online.scala gives the tags)
                // (from Arcs' own art, 2026-12-18, Garrett: "we can get the Arcs dice on there for if you're being attacked"; the seat's
                // flagship in its color on its own turn and setup)
                case ("arcs" | "arcs-br", "setup") => "time to set up: your leader, lore or Fate " + own("arcs", "figure", "flagship", "🧭")
                case ("arcs" | "arcs-br", "lead") => "your turn " + own("arcs", "figure", "ship", "") + ": lead a card " + art("arcs", "icon", "card-back", "") + " or pass the initiative"
                case ("arcs" | "arcs-br", "follow") => "follow " + art("arcs", "icon", "card-back", "🃏") + ": surpass, copy or pivot"
                case ("arcs" | "arcs-br", "defend") => "your battle " + arts("arcs", "icon", List("skirmish-die", "assault-die", "raid-die"), "⚔️") + by("against") + " needs you"
                case ("arcs" | "arcs-br", "summit") => "the Summit 🤝"
                case ("arcs" | "arcs-br", "consent") => "the Regent asks your consent 👑"
                case ("arcs" | "arcs-br", "council") => "the Imperial Council awaits your choice 🏛️"
                case ("arcs" | "arcs-br", "discard") => "discard down to your limit " + arts("arcs", "icon", List("material", "fuel", "weapon", "relic", "psionic"), "📦")
                case (_, "asked") => "you're needed"
                case _ => "it's your turn"
            }
            return (mine, words)
        }
        val (icon, words) = if (gameIcons.contains(lobby.meta)) (head, if (tag == "asked") "you're needed" else "it's your turn") else (nort, tag) match {
            // (the sword or axe right after "attack", "battle" or "fight", 2026-11-22, asked for; the Partisans card right after "Partisans", 2026-11-23; a plain Unicode 🏥 after "Field Hospitals", 2026-11-23, asked for; trading and Winter with plain Unicode ⚖️ and ❄️ after
            // the words, not the bot's badges, so the Northgard webhook can post them itself, 2026-11-23)
            case (false, "defend") => (head, "you're under attack " + w(sword) + them.map(" by " + _).getOrElse(""))
            case (false, "battle") => (head, "your battle " + w(sword) + them.map(" against " + _).getOrElse("") + " needs you")
            // a Twilight Council Banish (2026-11-24, asked for: it said "under attack" with the sword): the dashing-away puff, as the
            // Bats drive the warriors out rather than kill them
            case (false, "banished") => (head, "you're being banished 💨" + them.map(" by " + _).getOrElse(""))
            case (false, "banish") => (head, "your banish 💨" + them.map(" of " + _).getOrElse("") + " needs you")
            case (false, "keep") => (e("StandardDeck"), "pick the cards you keep " + l("root", "card", "card-back"))
            case (false, "handlimit") => (e("StandardDeck"), "discard down to your hand limit " + l("root", "card", "card-back"))
            case (false, "draft") => (e("title"), "your pick in the faction draft")
            case (false, "pickdeck") => (e("StandardDeck"), "pick the deck")
            case (false, "pickmap") => (e("RandomOfficialMap"), "pick the map")
            case (false, "picklandmark") => (e("TowerLandmark"), "pick the landmark for the Tower's clearing")
            case (false, "partisans") => (head, ("Partisans " + w(e("ExilesDeck"))).trim + " can join your battle")
            // (2026-12-18, Garrett: the faction's own ping, and "your prisoners are being released by" the Knaves, as "under attack by";
            // the Knaves themselves, taking or freeing prisoners, keep "prisoners to deal with")
            case (false, "prisoners") if !faction.exists(Set("KD", "NW")) => (head, "your prisoners are being released by " +
                e("IncludeFaction(KD)") + "**" + LfgSetup.catalog(Lfg.root.meta).map(_.label("IncludeFaction(KD)")).filter(_ != "IncludeFaction(KD)").getOrElse("Knaves of the Deepwood") + "**")
            case (false, "prisoners") => (head, "prisoners to deal with")
            // (a "negotiate" reason, from a page on the client before 2026-11-23, is just the seat's turn: negotiations are never owed,
            // and the ping reminded the enemy of them)
            case (false, "negotiate") => (head, "it's your turn")
            case (false, "entreat") => (head, them.map(_ + " entreated you").getOrElse("you were entreated"))
            case (false, "hospitals") => (head, "Field Hospitals 🏥: save your cats " + l("root", "warrior", "MC") + "?")
            // a draw from the deck or the Lilypad Diaspora's Pond (2026-11-24, asked for): the deck's card emoji and a lilypad (the
            // Discord server's emoji of that name, else the Unicode lotus)
            case (false, "pond") => (head, "draw from the deck " + w(e("StandardDeck")) + " or the Pond " + w(LfgSetup.serverNamed(List("lilypad", "lilypads", "lilypond", "pond")).getOrElse(Some(l("root", "card", "deck-frog-hl")).filter(_.nonEmpty).getOrElse("🪷"))))
            case (false, "setup") => (head, "time to set up " + l("root", "feature", "ruins"))
            case (true, "defend") => (head, "you're under attack " + w(axe) + Some(l("nort", "icon", "skull")).filter(_.nonEmpty).map(" " + _).getOrElse("") + them.map(" by " + _).getOrElse(""))
            case (true, "fight") => (head, "your fight " + w(axe) + them.map(" against " + _).getOrElse("") + " needs you")
            // (2026-12-18: the bot posts the pings, so the Northgard icons are the bot's own, from the game's art, where it has one)
            case (true, "trade") => (head, "harvest trading " + Some(l("nort", "icon", "harvest")).filter(_.nonEmpty).getOrElse("⚖️") + " " + List("food", "wood", "lore").map(r => l("nort", "icon", r)).mkString(" ").trim)
            case (true, "winter") => (head, "Winter " + Some(l("nort", "icon", "winter")).filter(_.nonEmpty).getOrElse("❄️") + " is here")
            case (true, "kobold") => (head, "the Kobolds " + l("nort", "creature", "Kobold") + " offer an exchange ⚖️")
            // the Discord server's Northgard card emoji (:ng_card:; 2026-11-27, asked for: the ping showed the bot's cards badge, which only
            // the bot can post, so the ping came from the bot, not the Northgard webhook, and the heckler's lost it), else a Unicode card
            case (true, "cards") => (head, "pick a card " + w(LfgSetup.serverNamed(List("ngcard", "card", "cards", "cardback", "cardbacks")).getOrElse(Some(l("nort", "icon", "card-hand")).filter(_.nonEmpty).getOrElse("🃏"))))
            case (true, "draft") => (nortIcon("title", "📜"), "your pick in the clan draft")
            case (true, "setup") => (head, "time to place your clan " + faction.flatMap(colorOf).map(c => l("nort", "unit", "unit-" + c)).getOrElse(""))
            case (true, "raid") => (nortIcon("ModuleOption(Sea)", "⛵"), "your raid " + l("nort", "icon", "ship"))
            case (true, "event") => (nortIcon("ModuleOption(EventsModule)", "🎲"), "an event needs you")
            case (_, "asked") => (head, "you're needed")
            case _ => (head, "it's your turn")
        }
        // every ping leads with the faction's emoji (2026-11-22: "the discord notifications don't consistently give the faction
        // emoji"), then the reason's own (the sword, the cards ...) when it has another
        (if (icon == head) head else head + icon, words)
    }

    // true when the ping went out
    def ping(game : String, user : String) : Boolean = attempt(game, user) == "pinged"

    // "pinged", or why not
    def attempt(game : String, user : String, reminder : Boolean = false) : String = synchronized {
        val now = System.currentTimeMillis
        if (!latest.get(game).exists(_.users.contains(user)))
            return "not waited for"
        if (now - lastPing(game, user) < gap)
            return "not pinged: pinged in the last minute"
        val lobby = lobbyOf(game).getOrElse(return "not pinged: lobby not found")
        if (!metas.contains(lobby.meta))
            return "not pinged: not a game with turn pings"
        if (table(game).isEmpty && webhookFor(lobby.meta, game).isEmpty)
            return "not pinged: no turns webhook (the " + slotOf(lobby.meta, game).name + " change)"
        val id = mentionOf(user, table(game).nonEmpty).getOrElse(return "not pinged: no Discord, or turn pings off")

        // a game with no thread of its own yet gets its post first (a tournament table's game uses its table's thread)
        if (table(game).isEmpty && webhookFor(lobby.meta, game).nonEmpty && !introduced(game))
            introduce(game, lobby, "Ongoing")

        sent = pings + ((game, user) -> (now :: pings.getOrElse((game, user), Nil)))
        Files.createDirectories(dir)
        Ranking.append(pinged, row(Ranking.now(), game, user))

        val (icon, words) = reasonOf(game, lobby, user)
        val text = icon + "<@" + id + ">, " + (if (reminder) (if (lobby.meta == "tactics") MajorLines.pick(MajorLines.reminders) else "a reminder: ") + (if (words == "it's your turn") "it's still your turn" else words) else words) + " in **" + lobby.title + "**" + " (" + nameOf(lobby, user) + ")."

        // a player with the troll role (Heckler.scala; 2026-11-25) gets one message from the game's heckler, the ping with its jab under
        // it, in place of the turns webhook's own ping and a second message (asked for: "don't have them get double pinged, the Court Crow
        // should replace Command Warren"); everyone else gets the plain ping
        val why = lobby.lines.map(_.split(" ").toList).collectFirst { case "user" :: s :: u :: _ if u == user => s }.flatMap(s => Turns.reason(game, s)).getOrElse("")
        Heckler.ping(lobby.meta, why.split("/").head, why.split("/").lift(1).getOrElse(""), id, text, reminder, (t, persona, jab) => post(game, lobby, t, List(id), persona, now = true, components = linkButton(game), pinged = user, said = jab), game)
        "pinged"
    }
}
