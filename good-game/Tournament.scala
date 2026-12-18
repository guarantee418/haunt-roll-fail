package hrf.gg

import slick.jdbc.HsqldbProfile.api._

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path, Paths}

import scala.concurrent.Await
import scala.concurrent.duration.Duration

// The Root tournament (asked for on 2026-11-20). Players sign up with a ranking name (Ranking.scala) on the Tournament page
// (/play/root/tournament); the last sign-up (the 16th; a round robin's 20th since 2026-12-15) starts it: the server shuffles the players into four tables of four and creates
// their games itself, Advanced Setup games (root-adset) with the tournament draft (TournamentDraft in root/tournament.scala).
// (From Tournament 2 on, a round robin, and a final series to two wins: see ROUND ROBIN and THE FINAL SERIES below.)
// Each table's winner, as the game reports it to the rankings (/report-result), goes to the final, created as soon as the four
// winners are known, and the final's winner is the champion, whose name is drawn in gold until the next tournament has one.
// Sign-ups for the next tournament open as soon as a final is created.
//
// The options of the games come from the clients: each sign-up sends the version and options line its client would give a
// tournament game (the latest kept in tournament/template.tsv), so the server never has to know the game's options.
//
// Files, in tournament/ in the server's working directory (copied to the games backup by Backup):
//   events.tsv    time, event, tournament number, then the event's fields:
//                   signup <name> <key hash>, withdraw <name>,
//                   table <id> <names> <lobby> <game> <spectator secret> <users> <secrets> (comma-separated, in seat order),
//                   winner <table id> <name>, replace <table id> <old name> <new name>, champion <name>, cancel
//                 names in lower case, as Ranking keeps them; the final is table "F"
//   template.tsv  version, options line
//   invited.tsv   the tournaments whose sign-ups were announced on Discord (time, number), so each invitation goes out once
//   threads.tsv   the Discord threads made for the posts (key, thread id): "<n>" for a tournament, "<n> <table>" for a table
//   discord.tsv   the Discord user ID or username each name's owner gave (name, value, and the user ID a username was found as by
//                 the Discord bot, DiscordBot.scala; the last row counts); pinged by the ID, a username without one is only shown
//
// Changes by hand go through the games backup (hrf-games) like the ranking's: each file tournament-changes/<name>.txt there is
// applied once (Backup.scala), its outcome in tournament-changes/<name>.result. One change a line:
//   format classic|robin [all|rounds] the format of the tournament taking sign-ups (the round robin from Tournament 2 on; RoundRobin.scala):
//                                     every game at once (all, the default) or a round at a time
//   standings                         posts the round robin's standings
//   scores <table> <name>:<vp>, ...   a round robin table's final scores by hand (D for a dominance), for a game that reported none
//   finalists <a>, <b>, <c>, <d>      the round robin's finalists by hand, in order (a tie the rules can't break)
//   seat <name> <1 to 4>              a finalist's seat by hand (one who doesn't pick on the Tournament page)
//   replace * <name> -> <new>         a player replaced at every table of theirs not yet won
//   remove <name>                     takes a name off the sign-ups
//   move-signup <name> -> <new>       a sign-up moved to another name, keeping its place (after a ranking merge)
//   congratulate [<n>] <table>        posts a won table's (or the final's, F) congratulation again, from its game's reported result
//   winner <table> <name>             the table's winner (a shared win, or a table that won't finish), A to D or F
//   replace <table> <name> -> <new>   a player at a table is replaced: the seat now plays (and is ranked) under the new name
//   cancel                            the running tournament ends with no champion; sign-ups for the next one open
//   webhook <url>                     the Discord webhook (written to the file discord-webhook; "webhook off" removes it);
//                                     delete the change file once its .result says "set"; forgets the threads made
//   forum <url>                       a forum channel's webhook for the tables' threads (the file discord-forum-webhook;
//                                     "forum off" removes it); delete the change file once its .result says "set"
//   invite                            posts the invitation to sign up again
//   signup-button <channel> [| text <text>]   the bot posts a "Sign up" button there (discordPress): a press signs the member up
//                                     under the ranking name linked to their Discord, or takes them off the list
//   turns <url>                       the webhook of the channel for turn pings and new games (TurnPings.scala; the file
//                                     discord-turns-webhook, "turns off" removes it); delete the change file once its .result says "set"
//   nort-turns <url>                  the same for Northgard's games (the file discord-nort-turns-webhook, "nort-turns off")
//   pincer-turns <url>                the same for Pincer's (discord-pincer-turns-webhook) and Company of Heroes' (tactics-turns,
//   tactics-turns <url>               discord-tactics-turns-webhook) and Cyclades' (cyclades-turns, discord-cyclades-turns-webhook);
//   cyclades-turns <url>              the bot's make-webhook change can make and set them itself
//   arcs-turns <url>                  the same for Arcs' (discord-arcs-turns-webhook; 2026-12-05)
//   tactics-leaderboard <url>         the channel (a forum) of the Company of Heroes leaderboard in this server, and
//   tactics-site-leaderboard <url>    in the Company of Heroes site's (Bad Crow's); unset, the leaderboard is a thread of the turns
//                                     forum (tactics-turns, tactics-site-turns); "... off" removes it (Leaderboard.scala)
//   nort-leaderboard <url>            Northgard's leaderboard in this server, and in the Northgard site's server (the official Northgard
//   nort-site-leaderboard <url>       Discord's); unset, Northgard has none (never a thread of a turns forum)
//   leaderboard                       posts or edits the Company of Heroes and Northgard leaderboards now
//   bot <token>                       the Discord bot's token, so a username given on the Tournament page pings (DiscordBot.scala;
//                                     the file discord-bot-token, "bot off" removes it); delete the change file once its .result is read
//   guild <id>                        the Discord server the bot looks usernames up in, if not the webhook's (the file discord-guild)
//   ping waiting                      pings every seat the games wait for at once (TurnPings.pingWaiting)
//   status                            posts the tournament's tables to the announcements' webhook: each table's round, its players'
//                                     factions and scores, whose turn it is, or its winner, and its spectator link (Tournament.status)
//   ping waiting <game> ...           pings the seats those games wait for (their server ids, the "server" line of their
//                                     lobbies), saying for each who was pinged and why anyone wasn't (TurnPings.pingWaitingIn)
//   pings <game> ...                  what the server knows of those games' turn pings: each turn report's row (log index, seats
//                                     waited for, time) and each ping sent, last 40 lines (TurnPings.history), to check a missed ping
//   old-pings [delete]                the turn pings in the running games' threads from before pings were deleted, listed per game, or
//                                     deleted (OldPings.scala); a waited seat's newest one stays
//   lfg-key <public key>              the Discord application's public key, for /root, /northgard and the LFG posts' buttons (Lfg.scala;
//                                     the file discord-public-key, "lfg-key off" removes it); registers the commands in the Discord server
//   lfg-commands                      registers /root and /northgard again
//   lfg-server <server> -> <command>  an LFG command in another Discord server the bot is in, e.g. lfg-server Bad Crow Games -> coh
//                                     | role LFG; "lfg-server <server> off" takes them away; lfg-servers lists them (LfgGuests.scala)
//   bot-profile <server> | nick <name> [| avatar <file>]  the bot's own nickname and picture in that server (LfgGuests.scala)
//   bot-account | name <name> [| avatar <picture>]  the bot's own name and picture everywhere, DMs too (LfgGuests.scala)
//   emojis                            lists the Discord server's emojis and the LFG options and sections each is shown for
//   discord <name> -> <username>      a name's Discord, for a player who didn't give it (a username the bot finds, or a user ID;
//                                     "-> off" forgets it)
//   roles, role, rename-role, give-role, take-role, channels, category, channel, rename-channel, move-channel, order
//                                     the Discord server's roles and channels, through the bot (DiscordServer.scala has the forms)
//   self-roles, self-role, self-role-off, role-picker
//                                     the roles members may pick for themselves with /roles or the role picker post (SelfRoles.scala); each
//                                     takes "| server <ID or name>" for another server's own list
// The Discord channel of the webhook in HRF_DISCORD_WEBHOOK (or the file discord-webhook) is invited to sign up, with the link to
// the Tournament page, once for each tournament as soon as its sign-ups open and a webhook is set (at the server's start, when the
// webhook is set, when a final starts or a tournament is cancelled; asked for on 2026-11-20, as nobody could find the page), told
// how the sign-ups go (8, 12 and 15 of 16), and told when a tournament starts, each table is won, the final starts and the champion
// is known. Each table (the final too) gets a Discord thread of its own (asked for on 2026-11-20), opened at its start with its
// players, pinged by the Discord user ID they gave on the Tournament page (/tournament/discord), in the forum channel of the
// webhook in HRF_DISCORD_FORUM_WEBHOOK (or the file discord-forum-webhook), else in the announcements' channel. A forum channel
// gets every post in a thread (each tournament has one for the rest); a text channel, which takes no thread, in the channel itself.
object Tournament {
    import GoodGame._
    import Backup.{rows, row}

    // the sign-ups a tournament takes: a round robin's RoundRobin.players (20 since 2026-12-15), a classic one 16
    val classicSize = 16
    def sizeOf(robin : Boolean) : Int = if (robin) RoundRobin.players else classicSize
    def sizeOf(c : Cup) : Int = sizeOf(c.robin)
    val seats = 4
    val meta = "root-adset"
    val heatIds = List("A", "B", "C", "D")
    val finalId = "F"

    // THE FINAL SERIES (owner, 2026-12-13, from Tournament 2 on): in a round robin tournament the four finalists keep playing until
    // one of them has won two games (2 to 5 games), picking their seats again before each game in the same order (first place first,
    // the fourth getting the seat left: `nextFinal`, `picking`; the picks are cleared when a final game is made); the games are "F", "F2", "F3"..., all in the final's
    // thread. A classic tournament's final is one game, "F"
    def isFinal(id : String) = id == finalId || (id.startsWith(finalId) && id.drop(1).toIntOption.exists(_ >= 2))
    def finalNumber(id : String) = if (id == finalId) 1 else id.drop(1).toIntOption.getOrElse(1)
    def finalGameId(k : Int) = if (k <= 1) finalId else finalId + k

    val dir = Paths.get("tournament")
    val events = dir.resolve("events.tsv")
    val template = dir.resolve("template.tsv")
    val invited = dir.resolve("invited.tsv")

    var db : Database = null

    // the site's address (the server's URL argument), for the sign-up link
    var site = ""

    def signUpLink = site + "/play/root/tournament"

    def execute[E <: Effect](actions : DBIOAction[_, NoStream, E]*) = Await.result(db.run(DBIO.seq(actions : _*).withPinnedSession), Duration.Inf)

    def start(database : Database, url : String) {
        db = database
        site = url.stripSuffix("/")

        try invite(false) catch { case e : Exception => println("Tournament invitation not posted: " + e) }
    }

    // DISCORD: the invitation to sign up for the tournament taking sign-ups, once for each (again with again, the "invite" change)
    def invite(again : Boolean) : String = synchronized {
        val cc = cups()

        openNumber(cc) match {
            case None => "not done: no tournament taking sign-ups"
            case Some(_) if webhook.isEmpty => "not done: no webhook"
            case Some(n) if !again && rows(invited).exists(_.lift(1).contains(n.toString)) => "already invited"
            case Some(n) =>
                val count = cc.find(_.n == n).map(_.signups.size).getOrElse(0)

                val robin = cc.find(_.n == n).getOrElse(Cup(n, Nil, Nil, None, false)).robin
                val size = sizeOf(robin)

                if (robin)
                announce("**Root Tournament " + n + ": sign-ups are open!**\n" +
                    size + " players in a round robin: everyone plays " + RoundRobin.rounds + " Advanced Setup games at once, one at a table of 5 and the rest at tables of 4, and meets each other player exactly once. " +
                    "The four with the best win rates go to the final (a win at a table of 5 worth 1.25, at a table of 4 worth 1; ties: head to head, then total VP), where first, second and third place pick their seats before the flop and the four keep playing until one of them has won two games. " +
                    "The tournament draft: the first seat picks the deck (Capitalists and Anarchists, Exiles and Partisans, Squires and Disciples, Dawn and Dusk or Might and Right), the second the map, and the factions are drafted from a flop of five (official factions, no Vagabond). " +
                    "The final's winner is crowned the new champion. Every game counts toward the rankings.\n" +
                    "**Sign up with your ranking name:** " + signUpLink + "\n" +
                    count + " of " + size + " signed up so far. It starts by itself when the " + size + "th player signs up.", n)
                else
                announce("**Root Tournament " + n + ": sign-ups are open!**\n" +
                    size + " players, four tables of " + seats + ", each an Advanced Setup game with the tournament draft: the first seat picks the deck, the second the map, and the factions are drafted from a flop of five (official factions, no Vagabond). " +
                    "Each table's winner goes to the final, and the champion's name is golden on the Rankings until the next champion. Every game counts toward the rankings.\n" +
                    "**Sign up with your ranking name:** " + signUpLink + "\n" +
                    count + " of " + size + " signed up so far. It starts by itself when the " + size + "th player signs up.", n)

                Files.createDirectories(dir)
                Ranking.append(invited, row(Ranking.now(), n))

                "invited"
        }
    }

    def newSecret(n : Int) = {
        val random = new java.security.SecureRandom()
        0.until(n).map(_ => "abcdefghijklmnopqrstuvwxyz".charAt(random.nextInt(26))).mkString("")
    }

    case class Table(id : String, names : List[String], lobby : String, game : String, spectate : String, users : List[String], secrets : List[String], winner : Option[String]) {
        def title(n : Int) = "Tournament " + n + " " + label
        // "Final", "Table A", or a round robin's "Round 3 Table B"
        def label = tableLabel(id)
    }

    def tableLabel(id : String) = if (id == finalId) "Final" else if (isFinal(id)) "Final · game " + finalNumber(id) else RoundRobin.roundOf(id).map(r => "Round " + r + " Table " + id.drop(1)).getOrElse("Table " + id)

    // ROUND ROBIN (asked for on 2026-12-13, from Tournament 2 on; RoundRobin.scala): format "robin" plays the tables of the round robin (20 tables of 4 for 16 players; 25 of 4 and 4 of 5 for 20 since 2026-12-15)
    // (pace "all": every game at once; "rounds": a round's games start once the round before is over), then the four best pick their
    // final seats, first place first (the fourth gets the seat left), before the final's game is made; "classic" is four tables and a
    // final of their winners, as Tournament 1 was. The events: format <classic|robin> <all|rounds>, schedule <id>=<names> ...,
    // scores <table> <name>:<score>,... (each finished table's final scores, from its reported result), finalists <names in order>,
    // seat <name> <seat 1 to 4>
    case class Cup(n : Int, signups : List[(String, String)], tables : List[Table], champion : Option[String], cancelled : Boolean,
            format : String = "", pace : String = "", schedule : List[(String, List[String])] = Nil, scores : Map[String, Map[String, String]] = Map(),
            finalists : List[String] = Nil, picks : Map[String, Int] = Map()) {
        def started = tables.nonEmpty
        def heats = tables.filterNot(t => isFinal(t.id))
        def fin = tables.find(_.id == finalId)
        // the final's games, in order, each finalist's wins in them, and the wins that make the champion
        def finalGames = tables.filter(t => isFinal(t.id)).sortBy(t => finalNumber(t.id))
        def finalWins = finalGames.flatMap(_.winner).groupBy(identity).map(x => x._1 -> x._2.size)
        def winsToChampion = if (robin) 2 else 1
        def done = champion.nonEmpty || cancelled
        // Tournament 1 was classic; the round robin from Tournament 2 on, unless the format change says otherwise
        def robin = (if (format == "") (if (n >= 2) "robin" else "classic") else format) == "robin"
        def allAtOnce = pace != "rounds"
        def results = heats.filter(_.winner.nonEmpty).map(t => RoundRobin.Result(t.id, t.names, t.winner, scores.getOrElse(t.id, Map())))
        def players = schedule.flatMap(_._2).distinct
        def standings = RoundRobin.standings(players, results)
        def heatsDone = if (robin) schedule.nonEmpty && schedule.forall(s => heats.exists(t => t.id == s._1 && t.winner.nonEmpty)) else heats.size == heatIds.size && heats.forall(_.winner.nonEmpty)
        // the final's game whose seats are picked now: the first before the final starts, then in a robin final each next game once
        // the last is won with no champion yet (the seats are picked again before every game, in the same order; owner, 2026-12-13)
        def nextFinal = if (finalists.size != seats || champion.nonEmpty || cancelled) None
            else if (finalGames.isEmpty) Some(finalId)
            else if (robin && finalGames.last.winner.nonEmpty) Some(finalGameId(finalGames.size + 1))
            else None
        // the finalist who picks a seat now (first place first), None once three have picked
        def picking = if (nextFinal.isEmpty) None else finalists.take(seats - 1).find(k => !picks.contains(k))
        // each finalist's seat: the one picked for the next game while picking, else the one in the game being played
        def seatOf(k : String) : Option[Int] = if (nextFinal.nonEmpty) picks.get(k) else finalGames.lastOption.map(_.names.indexOf(k) + 1).filter(_ > 0)
    }

    def cups() : List[Cup] = {
        var m = Map[Int, Cup]()

        def cup(n : Int) = m.getOrElse(n, Cup(n, Nil, Nil, None, false))
        def pairs(l : List[String]) = l.flatMap(_.split(',').toList).map(_.split(':').toList).collect { case k :: v :: Nil => k -> v }.toMap

        def table(c : Cup, id : String)(f : Table => Table) = c.copy(tables = c.tables.map(t => if (t.id == id) f(t) else t))

        rows(events).foreach {
            case _ :: kind :: num :: rest if num.forall(_.isDigit) && num.nonEmpty =>
                val n = num.toInt
                val c = cup(n)
                val next = (kind, rest) match {
                    case ("signup", name :: hash :: _) if !c.signups.exists(_._1 == name) => c.copy(signups = c.signups :+ (name -> hash))
                    case ("withdraw", name :: _) => c.copy(signups = c.signups.filter(_._1 != name))
                    case ("table", id :: names :: lobby :: game :: spectate :: users :: secrets :: _) =>
                        // a final game made uses up the seats picked for it
                        (if (isFinal(id)) c.copy(picks = Map()) else c).copy(tables = c.tables.filter(_.id != id) :+ Table(id, names.split(',').toList, lobby, game, spectate, users.split(',').toList, secrets.split(',').toList, None))
                    case ("winner", id :: name :: _) => table(c, id)(_.copy(winner = Some(name)))
                    case ("replace", id :: from :: to :: _) => table(c, id)(t => t.copy(names = t.names.map(x => if (x == from) to else x)))
                        .copy(schedule = c.schedule.map(s => if (s._1 == id) s._1 -> s._2.map(x => if (x == from) to else x) else s))
                    case ("champion", name :: _) => c.copy(champion = Some(name))
                    case ("cancel", _) => c.copy(cancelled = true)
                    case ("format", f :: p :: _) => c.copy(format = f, pace = p)
                    case ("schedule", l) => c.copy(schedule = l.map(_.split('=').toList).collect { case id :: names :: Nil => id -> names.split(',').toList })
                    case ("scores", id :: l) => c.copy(scores = c.scores + (id -> pairs(l)))
                    case ("finalists", names :: _) => c.copy(finalists = names.split(',').toList, picks = Map())
                    case ("seat", name :: seat :: _) if seat.toIntOption.exists(s => s >= 1 && s <= seats) =>
                        c.copy(picks = c.picks.filter(x => x._1 != name && x._2 != seat.toInt) + (name -> seat.toInt))
                    case _ => c
                }
                m += n -> next
            case _ =>
        }

        m.values.toList.sortBy(_.n)
    }

    def event(kind : String, n : Int, fields : Any*) = Ranking.append(events, row((List[Any](Ranking.now(), kind, n) ++ fields) : _*))

    // the tournament taking sign-ups: the first one, or the one after the last, once that one has its final (or has ended)
    def openNumber(cc : List[Cup]) : Option[Int] = cc.lastOption match {
        case None => Some(1)
        case Some(c) if !c.started && !c.cancelled => Some(c.n)
        case Some(c) if c.fin.nonEmpty || c.done => Some(c.n + 1)
        case _ => None
    }

    // the champion of the last tournament won: the golden name
    def champion(cc : List[Cup]) : Option[String] = cc.flatMap(_.champion).lastOption

    def display(k : String) = Ranking.displays().getOrElse(k, k)

    // what the Tournament page shows, a line each, fields separated by tabs
    def state() : String = synchronized {
        val cc = cups()
        val dd = Ranking.displays()
        def d(k : String) = dd.getOrElse(k, k)

        val open = openNumber(cc).map { n =>
            val c = cc.find(_.n == n).getOrElse(Cup(n, Nil, Nil, None, false))
            List(row("open", n, c.signups.size, sizeOf(c))) ++ c.signups.map(s => row("signup", n, d(s._1)))
        }.getOrElse(List(row("closed")))

        // the format of each tournament shown: "format", n, "robin" or "classic", "all" or "rounds"
        val formats = (openNumber(cc).toList ++ cc.filter(_.started).map(_.n)).distinct.map { n =>
            val c = cc.find(_.n == n).getOrElse(Cup(n, Nil, Nil, None, false))
            row("format", n, if (c.robin) "robin" else "classic", if (c.allAtOnce) "all" else "rounds")
        }

        val running = cc.filter(c => c.started).flatMap { c =>
            c.tables.map(t => row((List[Any]("table", c.n, t.id, t.spectate, t.winner.map(d).getOrElse("")) ++ t.names.map(d)) : _*)) ++
            // the round robin's standings (rank, name, wins, games played, VP, "tied", how a tie was broken) and the finalists (place,
            // name, seat or "", "picking" for the one picking now)
            (if (c.robin) c.standings.map(x => row("standing", c.n, x.rank, d(x.name), x.pointsText, x.played, x.vp, if (x.tied) "tied" else "", x.how)) else Nil) ++
            c.finalists.zipWithIndex.map { case (k, i) => row("finalist", c.n, i + 1, d(k), c.seatOf(k).map(_.toString).getOrElse(""), if (c.picking.contains(k)) "picking" else "") } ++
            c.champion.map(x => row("champion", c.n, d(x))).toList ++
            (if (c.cancelled) List(row("cancelled", c.n)) else Nil)
        }

        (List(row("size", openNumber(cc).map(n => sizeOf(cc.find(_.n == n).getOrElse(Cup(n, Nil, Nil, None, false)))).getOrElse(sizeOf(true)), seats)) ++ champion(cc).map(x => row("golden", d(x))).toList ++ formats ++ open ++ running).mkString("\n")
    }

    // the names a player code holds, in lower case
    def ownedKeys(key : String) = {
        val h = Ranking.sha(key)
        Ranking.claims().values.filter(_.hashes.contains(h)).map(_.key).toSet
    }

    // a sign-up with a name the code holds, or a free name it then claims
    def signUp(key : String, name : String, version : String, options : String) : String = synchronized {
        val k = Ranking.clean(name).toLowerCase

        if (k.isEmpty || key.length < 16)
            return "invalid"

        if (!options.split(' ').contains("TournamentDraft") || version.isEmpty)
            return "invalid"

        val cc = cups()

        val n = openNumber(cc) match {
            case Some(n) => n
            case None => return "closed"
        }

        val c = cc.find(_.n == n).getOrElse(Cup(n, Nil, Nil, None, false))

        if (c.signups.exists(_._1 == k))
            return "already"

        // one sign-up a browser (a player code): the same person can't sit at two seats
        if (c.signups.exists(_._2 == Ranking.sha(key)))
            return "one"

        // a player still at a table of the tournament running now may sign up for the next one (Garrett, 2026-12-15:
        // Tournament 1's finalists couldn't sign up for Tournament 2)

        val claimed = Ranking.claimName(name, key)

        if (!claimed.startsWith("ok"))
            return claimed

        Files.createDirectories(dir)
        Files.write(template, (row(version.take(32), options.take(20000)) + "\n").getBytes(UTF_8))

        admit(c, k, Ranking.sha(key))
    }

    // a sign-up taken: kept, and the tournament started with the last seat, or the count announced
    def admit(c : Cup, k : String, hash : String) : String = {
        val n = c.n

        event("signup", n, k, hash)

        val count = c.signups.size + 1
        val size = sizeOf(c)

        if (count >= size)
            begin(n)
        else
        if (count == size / 2 || count == size * 3 / 4 || count == size - 1)
            announce(display(k) + " signed up for Root Tournament " + n + ": " + count + " of " + size + (if (count == size - 1) ", one spot left!" else ".") + " Sign up: " + signUpLink, n)

        "ok"
    }

    // a sign-up taken back, and said in the announcements once a count was announced, so the count there stays right
    // (2026-12-16: GentleGerry's second tap on Sign up withdrew him 8 seconds after Royal Claim posted "19 of 20, one spot left!",
    // and nothing said so)
    def leave(c : Cup, k : String) {
        event("withdraw", c.n, k)

        val count = c.signups.count(_._1 != k)
        val size = sizeOf(c)
        val left = size - count

        if (count + 1 >= size / 2)
            announce(display(k) + " withdrew from Root Tournament " + c.n + ": " + count + " of " + size + ", " +
                (if (left == 1) "one spot" else left + " spots") + " left. Sign up: " + signUpLink, c.n)
    }

    def withdraw(key : String, name : String) : String = synchronized {
        val k = Ranking.clean(name).toLowerCase
        val cc = cups()

        openNumber(cc).flatMap(n => cc.find(_.n == n)) match {
            case Some(c) if c.signups.exists(_._1 == k) && ownedKeys(key).contains(k) =>
                leave(c, k)
                "ok"
            case _ => "no"
        }
    }

    // DISCORD SIGN-UP BUTTON (asked for on 2026-12-13: "Can people sign up by just reacting to the post?"; the bot sees no
    // reactions, so a button): the change "signup-button <channel> [| text <text>]" has the bot post a "Sign up" button there
    // (a webhook's post, Royal Claim's, can carry none). A press signs the member up under the ranking name linked to their Discord
    // (storedId, as /mylinks), or takes them off the list when that name is already on it; with two names it asks which, and with
    // none it points them to the Tournament page, where a sign-up claims the name and asks for the Discord. The reply is private.
    // The game's version and options are the template a page sign-up left; with none yet, the first sign-up is on the page.
    def discordPress(uid : String, custom : String) : String = synchronized {
        val cc = cups()
        val names = MyLinks.names(uid).toList.sorted
        def say(text : String) = Lfg.privately(text)

        openNumber(cc) match {
            case None => say("No Root tournament is taking sign-ups right now.")
            case Some(n) =>
                val c = cc.find(_.n == n).getOrElse(Cup(n, Nil, Nil, None, false))
                val count = c.signups.size
                val size = sizeOf(c)
                val asked = if (custom.startsWith("tourney:as:")) Some(custom.drop("tourney:as:".length)).filter(names.contains) else None
                // who has signed up so far, in sign-up order (the Tournament page lists them too)
                def who(l : List[String]) = if (l.isEmpty) "No one has signed up yet." else "Signed up (" + l.size + " of " + size + "): " + l.map(display).mkString(", ") + "."

                // a press on Sign up by a member already on the list asks first, with a Withdraw button only they see: a second tap
                // withdrew at once, and GentleGerry was taken off 8 seconds after his sign-up was announced (2026-12-16)
                val confirmed = if (custom.startsWith("tourney:withdraw:")) Some(custom.drop("tourney:withdraw:".length)).filter(names.contains) else None

                c.signups.map(_._1).find(names.contains) match {
                    case _ if custom == "tourney:list" => say(who(c.signups.map(_._1)))
                    case _ if custom.startsWith("tourney:withdraw:") =>
                        confirmed.filter(k => c.signups.exists(_._1 == k)) match {
                            case Some(k) =>
                                leave(c, k)
                                say("You're off the list for Root Tournament " + n + " (" + display(k) + "). Tap Sign up again to come back.\n" + who(c.signups.map(_._1).filter(_ != k)))
                            case None => say("You aren't on the list for Root Tournament " + n + ".\n" + who(c.signups.map(_._1)))
                        }
                    case Some(k) if asked.isEmpty || asked.contains(k) =>
                        val place = c.signups.indexWhere(_._1 == k) + 1
                        reply(4, "{\"content\":" + json("You're already signed up for Root Tournament " + n + " as " + display(k) + " (" + place + " of " + size + "). " +
                            "To take yourself off the list, tap Withdraw.\n" + who(c.signups.map(_._1))) +
                            ",\"flags\":64,\"allowed_mentions\":{\"parse\":[]},\"components\":[{\"type\":1,\"components\":[" +
                            LfgSetup.button("Withdraw", 4, "tourney:withdraw:" + k) + "]}]}")
                    case _ if names.isEmpty =>
                        say("Your Discord isn't linked to a ranking name yet. Sign up once on the Tournament page, " + signUpLink + ", with the name you play under, and give your Discord there when it asks; after that this button works for you.")
                    case _ if names.size > 1 && asked.isEmpty =>
                        reply(4, "{\"content\":" + json("Your Discord is linked to more than one ranking name. Which one plays in Root Tournament " + n + "?") +
                            ",\"flags\":64,\"allowed_mentions\":{\"parse\":[]},\"components\":[{\"type\":1,\"components\":[" +
                            names.take(5).map(k => LfgSetup.button(display(k), 1, "tourney:as:" + k)).mkString(",") + "]}]}")
                    case _ =>
                        val k = asked.getOrElse(names.head)
                        val hashes = Ranking.claims().get(k).map(_.hashes).getOrElse(Nil)
                        if (hashes.isEmpty)
                            say("Your ranking name has no player code on the server. Sign up on the Tournament page: " + signUpLink)
                        else
                        if (c.signups.exists(s => hashes.contains(s._2)))
                            say("A device of yours already signed up another name for this tournament; one seat a player.")
                        else
                        if (cc.filter(x => x.started && !x.done).exists(x => x.tables.exists(t => t.winner.isEmpty && t.names.contains(k))))
                            say("You're still playing at a table of the tournament running now.")
                        else
                        if (rows(template).headOption.forall(_.size < 2))
                            say("The first sign-up has to be on the Tournament page: " + signUpLink)
                        else {
                            admit(c, k, hashes.last)
                            say("You're signed up for Root Tournament " + n + " as " + display(k) + ": " + (count + 1) + " of " + size + ". " +
                                (if (count + 1 >= size) "That was the last seat: the tournament has started!" else "To withdraw, tap Sign up again and then Withdraw. Your games will be in My Online Games and /mylinks.") +
                                "\n" + who(c.signups.map(_._1) :+ k))
                        }
                }
        }
    }

    def reply(kind : Int, data : String) = "{\"type\":" + kind + ",\"data\":" + data + "}"

    // (in Royal Claim's own channel, #root-announcements, where the bot can't post: through Royal Claim, once the bot made it,
    // make-webhook ... | for royal-claim; 2026-12-16, asked for)
    def signupButton(rest : String) : String = (for {
        g <- DiscordBot.guild.toRight("no Discord server")
        r <- {
            val (ch, opts) = DiscordServer.split(rest)
            val text = opts.find(_._1 == "text").map(_._2).getOrElse("**Sign up for the Root tournament**\nTap the button: it signs you up under the ranking name linked to your Discord, and tapping it again takes you off the list. \"Who's signed up?\" lists everyone so far. Only you see the answers.")
            val buttons = "[{\"type\":1,\"components\":[" + LfgSetup.button("Sign up", 3, "tourney:signup") + "," + LfgSetup.button("Who's signed up?", 2, "tourney:list") + "]}]"
            DiscordServer.channels(g).flatMap(DiscordServer.findChannel(_, ch, k => k == 0 || k == 5)).flatMap { c =>
                webhook.filter(u => botOwned(u) && hookChannel(u).contains(c.id)) match {
                    case Some(u) =>
                        val r = client.send(java.net.http.HttpRequest.newBuilder(java.net.URI.create(u + "?wait=true&with_components=true")).timeout(java.time.Duration.ofSeconds(15))
                            .header("Content-Type", "application/json")
                            .POST(java.net.http.HttpRequest.BodyPublishers.ofString("{\"content\":" + json(text.take(1900)) + ",\"allowed_mentions\":{\"parse\":[]},\"components\":" + buttons + "}", UTF_8)).build(),
                            java.net.http.HttpResponse.BodyHandlers.ofString(UTF_8))
                        if (r.statusCode / 100 == 2) Right("posted in #" + c.name + " through Royal Claim") else Left("Discord answered " + r.statusCode + ": " + r.body.take(200))
                    case None =>
                        DiscordServer.call("POST", "/channels/" + c.id + "/messages", "{\"content\":" + json(text.take(1900)) +
                            ",\"allowed_mentions\":{\"parse\":[]},\"components\":" + buttons + "}")
                            .map(_ => "posted in #" + c.name)
                }
            }
        }
    } yield r).fold("not done: " + _, x => x)

    // the channel a webhook posts in (its own URL tells, no token needed)
    def hookChannel(url : String) : Option[String] = try {
        val r = client.send(java.net.http.HttpRequest.newBuilder(java.net.URI.create(url)).timeout(java.time.Duration.ofSeconds(15)).GET().build(), java.net.http.HttpResponse.BodyHandlers.ofString(UTF_8))
        if (r.statusCode / 100 == 2) "\"channel_id\"\\s*:\\s*\"(\\d+)\"".r.findFirstMatchIn(r.body).map(_.group(1)) else None
    } catch { case _ : Exception => None }

    // Royal Claim set by the bot (DiscordServer's make-webhook ... | for royal-claim): only its URL changes; unlike the "webhook" change,
    // the tables' threads, the announcement and the invitation are left alone, as nothing moved
    def setRoyalClaim(url : String) : String = {
        Files.write(Paths.get("discord-webhook"), (url + "\n").getBytes(UTF_8))
        "set as Royal Claim (the tournament's and Root's announcements)"
    }

    // the tables' forum webhook set by the bot (make-webhook ... | for forum): only its URL changes; unlike the "forum" change, the tables'
    // threads are kept, as a webhook of the same channel posts in them (a thread it can't reach gets a new one, post)
    def setForum(url : String) : String = {
        Files.write(Paths.get("discord-forum-webhook"), (url + "\n").getBytes(UTF_8))
        "set as the tournament tables' webhook (their threads kept)"
    }

    // the games of the tournaments still running at the tables of the names a code holds: tournament, table, title, player link
    def mine(key : String) : String = synchronized {
        val kk = ownedKeys(key)

        // the Discord each of the code's names gave: "discord", name, value, "ping" when it has a user ID to ping
        val dd = kk.toList.sorted.flatMap(k => discordOf(k).map(v => row("discord", display(k), v, if (storedId(k).nonEmpty) "ping" else "")))

        cups().filter(c => c.started && !c.done).flatMap { c =>
            c.tables.filter(_.winner.isEmpty).flatMap { t =>
                t.names.zipWithIndex.filter(x => kk.contains(x._1)).map { case (k, i) =>
                    // the seventh field: "1" while the game waits on this seat (Turns.scala, the lobby's "user <faction> <user>"; 2026-11-21)
                    val turn = TurnPings.lobbyOf(t.game).flatMap(_.lines.map(_.split(" ").toList).collectFirst { case "user" :: f :: u :: Nil if u == t.users(i) => f })
                        .exists(f => Turns.asked(t.game).contains(f)) && !TurnPings.over(t.game)
                    // the eighth: the game's map and factions as icons, as a client reported them (Turns.overview; 2026-11-22)
                    row(c.n, t.id, t.title(c.n), t.secrets(i), display(k), t.names.filter(_ != k).map(display).mkString(", "), if (turn) "1" else "0", Turns.overview(t.game).mkString(" "))
                }
            }
        }.++(dd).mkString("\n")
    }

    // STATUS POSTS (asked for on 2026-11-22, the "status" change): the running tournament's tables (else the last one's), each with its
    // round, every player's faction and score (Turns.status, from the clients' turn reports), whose turn it is (Turns.asked) or its winner,
    // and its spectator link, posted to the announcements' webhook
    def status() : String = {
        val cc = cups().filter(_.started)
        cc.filterNot(_.done).lastOption.orElse(cc.lastOption) match {
            case None => "not done: no tournament has started"
            case Some(c) =>
                def seatName(t : Table, seat : String) = seat.stripPrefix("P").toIntOption.flatMap(i => t.names.lift(i - 1)).map(display).getOrElse(seat)
                val shown = if (c.robin) c.tables.filter(t => t.winner.isEmpty) else c.tables
                val parts = shown.map { t =>
                    val head = "**" + t.title(c.n).replace("Tournament " + c.n + " ", "") + "**"
                    val watch = "Watch: <" + site + "/play/" + meta + "/" + t.spectate + ">"
                    val ss = Turns.status(t.game)
                    val players = ss.drop(1).map(_.split(":").toList).collect { case seat :: faction :: score :: _ =>
                        seatName(t, seat) + " (" + faction.replace('_', ' ') + ") " + (if (score == "D") "dominance" else score + " VP") }
                    val round = ss.headOption.filter(_.startsWith("r")).flatMap(_.drop(1).toIntOption)
                    val waiting = Turns.asked(t.game).map(s => seatName(t, s)).distinct
                    val state = t.winner.map(w => "won by **" + display(w) + "**").getOrElse {
                        round match {
                            case None => "no progress reported yet" + (if (waiting.nonEmpty) ", waiting on " + waiting.mkString(", ") else "")
                            case Some(0) => "drafting" + (if (waiting.nonEmpty) ", waiting on " + waiting.mkString(", ") else "")
                            case Some(r) => "round " + r + (if (waiting.nonEmpty) ", waiting on " + waiting.mkString(", ") else "")
                        }
                    }
                    head + ": " + state + "\n" + (if (players.nonEmpty) players else t.names.map(display)).mkString(" · ") + "\n" + watch
                }
                val standings = if (c.robin && c.fin.isEmpty) "\n\n**Standings**\n" + standingLines(c) else ""
                announceLong("**Root Tournament " + c.n + "** status\n\n" + parts.mkString("\n\n") + standings, c.n)
                "posted " + shown.size + " tables"
        }
    }

    // a table's own Discord thread, started with its players (mentioned when they gave their Discord user ID) and the spectator link
    def tableThread(n : Int, t : Table) {
        announce("**" + t.title(n).replace("Tournament", "Root Tournament") + "**: " + t.names.map(tagged).mkString(", ") + "\n" +
            "Your game is at the top of Play Online, or on the Tournament page: " + signUpLink + "\n" +
            "Watch it: " + site + "/play/" + meta + "/" + t.spectate + "\n" +
            "This thread is for the table: arrange times and talk about the game here.", n, t.id)
    }

    // the 16th sign-up: four tables of four, in random order
    def begin(n : Int) {
        val c = cups().find(_.n == n).get
        val names = scala.util.Random.shuffle(c.signups.map(_._1)).take(sizeOf(c))

        if (c.robin)
            return beginRobin(c, names)

        heatIds.zip(names.grouped(seats).toList).foreach { case (id, l) => create(n, id, l) }

        val dd = Ranking.displays()
        announce("**Root Tournament " + n + " has started!** Find your game at the top of Play Online, or on the Tournament page.\n" +
            heatIds.zip(names.grouped(seats).toList).map { case (id, l) => "Table " + id + ": " + l.map(k => dd.getOrElse(k, k)).mkString(", ") }.mkString("\n"), n)

        cups().find(_.n == n).toList.flatMap(_.heats).foreach(t => tableThread(n, t))
    }

    // the round robin's start: the schedule (RoundRobin.schedule), then the games of every round, or of round 1 with pace "rounds"
    def beginRobin(c : Cup, names : List[String]) {
        val n = c.n
        val sch = RoundRobin.schedule(names)

        event("format", n, "robin", if (c.allAtOnce) "all" else "rounds")
        event("schedule", n, sch.map { case (id, l) => id + "=" + l.mkString(",") } : _*)

        val now = if (c.allAtOnce) sch else sch.filter(s => RoundRobin.roundOf(s._1).contains(1))
        now.foreach { case (id, l) => create(n, id, l) }

        announceLong("**Root Tournament " + n + " has started!** " + names.size + " players, a round robin of " + RoundRobin.rounds + " rounds: everyone plays " + RoundRobin.rounds + " games, one at a table of 5 and the rest at tables of 4, and meets each other player exactly once. A win at a table of 5 is worth 1.25, at a table of 4 worth 1. " +
            (if (c.allAtOnce) "Every game starts now; find yours at the top of Play Online, or on the Tournament page." else "Round 1 starts now; each round starts when the one before is over. Find your game at the top of Play Online, or on the Tournament page.") +
            "\n\n" + roundLines(sch), n)

        val made = now.map(_._1).toSet
        cups().find(_.n == n).toList.flatMap(_.heats).filter(t => made.contains(t.id)).foreach(t => tableThread(n, t))
    }

    // the schedule a round a paragraph, a table a line, in seat order
    def roundLines(sch : List[(String, List[String])]) =
        sch.groupBy(s => RoundRobin.roundOf(s._1).getOrElse(0)).toList.sortBy(_._1).map { case (r, l) =>
            "**Round " + r + "**\n" + l.sortBy(_._1).map { case (id, names) => "Table " + id.drop(1) + ": " + names.map(display).mkString(", ") }.mkString("\n")
        }.mkString("\n\n")

    // the standings, a line a player: rank, name, wins of games played, total VP, and how a tie was broken
    def standingLines(c : Cup) = c.standings.map { s =>
        s.rank + ". **" + display(s.name) + "**: " + s.pointsText + (if (s.points == 1) " point" else " points") + " (" + s.wins + (if (s.wins == 1) " win" else " wins") + ") of " + s.played + " games" + " · " + s.vp + " VP" + (if (s.how.nonEmpty) " (" + s.how + ")" else "") + (if (s.tied) " · tied" else "")
    }.mkString("\n")

    // a long post in parts of at most 1800 characters, cut between paragraphs, else between lines
    def announceLong(text : String, n : Int = 0, table : String = "") {
        def parts(t : String, sep : String) : List[String] = t.split(java.util.regex.Pattern.quote(sep)).toList.foldLeft(List[String]()) {
            case (Nil, p) => List(p)
            case (last :: rest, p) => if ((last + sep + p).length <= 1800) (last + sep + p) :: rest else p :: last :: rest
        }.reverse
        parts(text, "\n\n").flatMap(p => if (p.length <= 1800) List(p) else parts(p, "\n")).foreach(p => announce(p, n, table))
    }

    // the round robin moves on after a table is won: the next round's games (pace "rounds"), and once every table is won, the
    // standings and the finalists' seat picks
    def robinNext(n : Int) {
        val c = cups().find(_.n == n).get

        if (!c.allAtOnce) {
            val made = c.heats.map(_.id).toSet
            val next = c.schedule.filter(s => !made.contains(s._1)).flatMap(s => RoundRobin.roundOf(s._1)).sorted.headOption
            next.filter(r => c.heats.filter(t => RoundRobin.roundOf(t.id).exists(_ < r)).forall(_.winner.nonEmpty)).foreach { r =>
                val l = c.schedule.filter(s => RoundRobin.roundOf(s._1).contains(r))
                l.foreach { case (id, names) => create(n, id, names) }
                announceLong("**Round " + r + " of Root Tournament " + n + " has started.**\n" + roundLines(l) + "\n\n**Standings**\n" + standingLines(c), n)
                val ids = l.map(_._1).toSet
                cups().find(_.n == n).toList.flatMap(_.heats).filter(t => ids.contains(t.id)).foreach(t => tableThread(n, t))
            }
        }

        if (c.heatsDone && c.finalists.isEmpty && c.fin.isEmpty) {
            RoundRobin.finalists(c.standings) match {
                case Some(l) =>
                    event("finalists", n, l.mkString(","))
                    announceLong("**The round robin of Root Tournament " + n + " is over!**\n\n**Standings**\n" + standingLines(c) + "\n\n" +
                        "The final: " + l.map(boldTagged).mkString(", ") + ". Before the flop is seen, first place picks their seat, then second, then third; fourth gets the seat left. The four then keep playing until one of them has won two games, picking their seats again in the same order before each game. Pick yours on the Tournament page: " + signUpLink + ". Each finalist is pinged in the final's thread when it is their turn to pick.", n)
                    // the final's thread opens now, so the seat picks happen there (Garrett, 2026-12-15), not in the announcements
                    announce("**The final of Root Tournament " + n + "**: " + l.map(boldTagged).mkString(", ") + ". Before the flop is seen, first place picks their seat, then second, then third; fourth gets the seat left, all on the Tournament page: " + signUpLink + ". You'll each be pinged here when it's your turn. The four then keep playing until one of them has won two games, picking their seats again in the same order before each game.", n, finalId)
                    askSeat(n)
                case None =>
                    announceLong("**The round robin of Root Tournament " + n + " is over!**\n\n**Standings**\n" + standingLines(c) + "\n\n" +
                        "A tie the rules can't break reaches into the top four, so the organizer decides the finalists.", n)
            }
        }
    }

    // the finalist whose turn it is to pick a seat is told so; once three have picked, the fourth gets the seat left and the final starts
    def askSeat(n : Int) {
        val c = cups().find(_.n == n).get

        c.nextFinal.foreach { id =>
            val game = finalNumber(id)
            val first = id == finalId
            c.picking match {
                case Some(k) =>
                    val place = c.finalists.indexOf(k) + 1
                    val free = 1.to(seats).filter(s => !c.picks.values.toList.contains(s))
                    announce(boldTagged(k) + ", " + ordinal(place) + " in the round robin, picks their seat for " + (if (first) "the final" else "game " + game + " of the final") + " now (" + free.map(s => "seat " + s).mkString(", ") + " free), on the Tournament page: " + signUpLink, n, id)
                case None =>
                    val last = c.finalists.filter(k => !c.picks.contains(k))
                    val free = 1.to(seats).filter(s => !c.picks.values.toList.contains(s))
                    last.zip(free).foreach { case (k, s) => event("seat", n, k, s) }
                    val d = cups().find(_.n == n).get
                    val l = d.finalists.sortBy(k => d.picks.getOrElse(k, 9))
                    create(n, id, l)
                    val seatsLine = l.zipWithIndex.map { case (k, i) => "seat " + (i + 1) + " " + display(k) }.mkString(", ")
                    if (first) {
                        announce("**The final of Root Tournament " + n + " has started:** " + seatsLine + "." + (if (d.robin) " The four keep playing until one of them has won two games, picking their seats again before each game." else "") + " Sign-ups for Tournament " + (n + 1) + " are open.", n)
                        cups().find(_.n == n).flatMap(_.fin).foreach(t => tableThread(n, t))
                        invite(false)
                    }
                    else {
                        announce("**Game " + game + " of the final of Root Tournament " + n + " has started:** " + seatsLine + ".", n)
                        announce("**Game " + game + " of the final has started:** " + l.zipWithIndex.map { case (x, i) => "seat " + (i + 1) + " " + tagged(x) }.mkString(", ") + ". The first to win two games is the champion.\n" +
                            "Your game is at the top of Play Online, or on the Tournament page: " + signUpLink, n, id)
                        cups().find(_.n == n).flatMap(_.tables.find(_.id == id)).foreach(t => announce("Watch game " + game + ": " + site + "/play/" + meta + "/" + t.spectate, n, id))
                    }
            }
        }
    }

    def ordinal(i : Int) = i match { case 1 => "first" case 2 => "second" case 3 => "third" case 4 => "fourth" case _ => i + "th" }

    // a finalist's seat pick from the Tournament page: their turn, a name the code holds, a seat still free
    def pickSeat(key : String, name : String, seat : Int) : String = synchronized {
        val k = Ranking.clean(name).toLowerCase
        cups().filter(c => c.started && !c.done && c.robin).lastOption match {
            case Some(c) if !ownedKeys(key).contains(k) => "no"
            case Some(c) if !c.picking.contains(k) => "turn"
            case Some(c) if seat < 1 || seat > seats || c.picks.values.toList.contains(seat) => "taken"
            case Some(c) =>
                event("seat", c.n, k, seat)
                announce(display(k) + " picked seat " + seat + " for " + c.nextFinal.filter(_ != finalId).map(x => "game " + finalNumber(x) + " of the final").getOrElse("the final") + ".", c.n, finalId)
                askSeat(c.n)
                "ok"
            case None => "no"
        }
    }

    // a table's game, made as the client makes an online game (arrangeOnlineGame in hrf.scala): a host, a lobby, the game and a
    // seat (and a link) for each player and a spectator; the players' names are written to the lobby and their seats count under
    // those names in the rankings
    def create(n : Int, id : String, names : List[String]) {
        val (version, options) = rows(template).headOption match {
            case Some(v :: o :: _) => (v, o)
            case _ => throw new Error("no tournament game template")
        }

        val title = Table(id, Nil, "", "", "", Nil, Nil, None).title(n)
        val dd = Ranking.displays()

        val host = User(title + " HOST", newSecret(16), newSecret(16))
        val lobby = newSecret(16)
        val game = newSecret(16)
        val spectator = User("Spectator", newSecret(16), newSecret(16))
        val spectate = newSecret(16)
        val players = names.indices.map(i => (User("P" + (i + 1), newSecret(16), newSecret(16)), newSecret(16))).toList

        val intro =
            List("meta " + meta, "version " + version, "title " + title) ++
            players.zipWithIndex.map { case ((u, _), i) => "user P" + (i + 1) + " " + u.id } ++
            List("seating " + players.indices.map(i => "P" + (i + 1)).mkString(" "), "options " + options, "server " + game)

        val named = players.zip(names).map { case ((u, _), k) => (u.id, "name " + u.id + " " + dd.getOrElse(k, k)) }

        def rights(j : String, u : String, rr : String*) = rr.map(r => AccessRight(j, u, r))

        execute(
            users += host,
            journals += Journal(title + " LOBBY", false, "", "", lobby),
            journals += Journal(title, false, "", "", game),
            accessRights ++= rights(lobby, host.id, "full", "read", "append") ++ rights(game, host.id, "full", "read", "append"),
            users += spectator,
            accessRights ++= rights(lobby, spectator.id, "read", "append") ++ rights(game, spectator.id, "read"),
            plays += Play(lobby, spectator.id, spectate),
            users ++= players.map(_._1),
            accessRights ++= players.flatMap { case (u, _) => rights(lobby, u.id, "read", "append") ++ rights(game, u.id, "read", "append") },
            plays ++= players.map { case (u, s) => Play(lobby, u.id, s) },
            entries ++= (intro.map(t => (host.id, t)) ++ named).zipWithIndex.map { case ((u, t), i) => Entry(lobby, i, u, t) },
            entries += Entry(game, 0, host.id, "StartAction(\"" + version + "\")")
        )

        players.zip(names).foreach { case ((u, _), k) => Ranking.append(Ranking.seats, row(u.id, k)) }

        event("table", n, id, names.mkString(","), lobby, game, spectate, players.map(_._1.id).mkString(","), players.map(_._2).mkString(","))
    }

    // a finished game's result (Ranking.report): a table's single winner goes on; the final's winner is the champion
    def reported(game : String, sides : String) : Unit = synchronized {
        val cc = cups()

        cc.filter(c => c.started && !c.done).foreach { c =>
            c.tables.find(t => t.game == game && t.winner.isEmpty).foreach { t =>
                val won = sides.split(';').toList.filter(_.startsWith("W:")).flatMap(_.drop(2).split(',').toList).map(_.takeWhile(_ != '/')).filter(_.nonEmpty)
                val ww = won.flatMap(u => t.users.indexOf(u) match { case -1 => None ; case i => Some(t.names(i)) }).distinct
                val ff = finals(t, sides)

                // the round robin's tiebreak counts each game's final scores
                if (c.robin && !isFinal(t.id) && ff.exists(_.score.nonEmpty))
                    event("scores", c.n, t.id, ff.filter(_.score.nonEmpty).map(f => f.name + ":" + f.score).mkString(","))

                ww match {
                    case w :: Nil => win(c.n, t.id, w, ff)
                    case _ =>
                        val where = t.title(c.n).split(' ').drop(2).mkString(" ")
                        val text = (if (ww.isEmpty) "Root Tournament " + c.n + ", " + where + " ended with no winner"
                            else "🎉 Congratulations to " + ww.map(boldTagged).mkString(" and ") + " on a shared win at **" + where + "** of **Root Tournament " + c.n + "**") +
                            ". The organizer picks who goes on." + scoresLine(ff)
                        announce(text, c.n)
                        announce(text, c.n, t.id)
                }
            }
        }
    }

    // CONGRATULATIONS (asked for on 2026-11-24): as each tournament game finishes, the announcements' webhook (the owner's "Royal Claim")
    // congratulates its winner, mentioning them, with every player's faction and final score, from the result the game reported
    // ("W:" and "L:" sides, each seat "<user>/<faction>/<seat>/<players>/<score>", RankingSeat.token), winners first, best first, in seat
    // order on ties. Laid out like Command Warren's final scores (TurnPings.finished; 2026-12-08, asked for: they were one run-on line):
    // the winner, table and faction in bold in the headline, then a bold "Final scores" heading and a line per player, 🏆 for a winner,
    // ▫️ for the others, the faction's emoji, "Name (Faction) · N VP"
    case class Final(name : String, faction : String, seat : Int, score : String, won : Boolean = false) {
        def rank = if (score == "D") Int.MaxValue else score.toIntOption.getOrElse(-1)
        def points = if (score == "D") "dominance" else if (score.isEmpty) "" else score + " VP"
        override def toString = (if (won) "🏆 " else "▫️ ") + TurnPings.factionIcon("root", faction) + display(name) + " (" + faction + ")" + (if (points.nonEmpty) " · " + points else "")
    }

    def finals(t : Table, sides : String) : List[Final] =
        sides.split(';').toList.filter(s => s.startsWith("W:") || s.startsWith("L:")).flatMap(s => s.drop(2).split(',').toList.map(x => (s.startsWith("W:"), x.split("/", -1).toList))).collect {
            case (w, u :: faction :: seat :: _ :: score :: _) if t.users.contains(u) => Final(t.names(t.users.indexOf(u)), faction.replace('_', ' '), seat.toIntOption.getOrElse(99), score, w)
        }.distinctBy(_.name).sortBy(x => (!x.won, -x.rank, x.seat))

    def scoresLine(ff : List[Final]) = if (ff.isEmpty) "" else "\n**Final scores**\n" + ff.mkString("\n")

    // " as the **Marquise de Cat**, with 30 VP"
    def winnerLine(k : String, ff : List[Final]) = ff.find(_.name == k).map(f => " as the **" + f.faction + "**" + (if (f.points.nonEmpty) ", with " + f.points else "")).getOrElse("")

    // a player in bold, with their mention after it
    def boldTagged(k : String) = "**" + display(k) + "**" + discordId(k).map(i => " (<@" + i + ">)").orElse(discordOf(k).map(v => " (@" + v + ")")).getOrElse("")

    // the congratulation the announcements' webhook (Royal Claim) posts for a table's winner or the champion
    def congratulation(n : Int, id : String, k : String, ff : List[Final]) =
        if (isFinal(id) && cups().find(_.n == n).exists(_.robin)) {
            val c = cups().find(_.n == n).get
            val wins = c.finalWins.getOrElse(k, 0)
            if (wins >= c.winsToChampion)
                "🏆 Congratulations to " + boldTagged(k) + ", the new champion of **Root Tournament " + n + "**! They won game " + finalNumber(id) + " of the final" + winnerLine(k, ff) + ", their second win." + seriesLine(c) + scoresLine(ff)
            else
                "🎉 Congratulations to " + boldTagged(k) + " on winning game " + finalNumber(id) + " of the final of **Root Tournament " + n + "**" + winnerLine(k, ff) + "! The first to win two games is the champion." + seriesLine(c) + scoresLine(ff)
        }
        else if (id == finalId)
            "🏆 Congratulations to " + boldTagged(k) + ", the champion of **Root Tournament " + n + "**! They won the final" + winnerLine(k, ff) + ", and their name is golden on the Rankings until the next champion." + scoresLine(ff)
        else if (RoundRobin.roundOf(id).nonEmpty)
            "🎉 Congratulations to " + boldTagged(k) + " on winning **" + tableLabel(id) + "** of **Root Tournament " + n + "**" + winnerLine(k, ff) + "!" + scoresLine(ff)
        else
            "🎉 Congratulations to " + boldTagged(k) + " on winning **Table " + id + "** of **Root Tournament " + n + "**" + winnerLine(k, ff) + "! They go on to the final." + scoresLine(ff)

    // the final series' wins so far, most first: "Wins in the final: A 1, B 1"
    def seriesLine(c : Cup) = {
        val ww = c.finalWins
        val l = c.finalists.sortBy(x => -ww.getOrElse(x, 0)).map(x => display(x) + " " + ww.getOrElse(x, 0))
        if (l.isEmpty) "" else "\nWins in the final: " + l.mkString(", ")
    }

    def win(n : Int, id : String, k : String, ff : List[Final] = Nil) {
        event("winner", n, id, k)

        val c = cups().find(_.n == n).get
        val after = scoresLine(ff)

        if (isFinal(id) && c.robin) {
            if (c.finalWins.getOrElse(k, 0) >= c.winsToChampion) {
                val before = champion(cups())
                event("champion", n, k)
                DiscordServer.crown(k, before)
                announce(congratulation(n, id, k, ff), n)
                announce("🏆 **" + display(k) + "** won game " + finalNumber(id) + winnerLine(k, ff) + ", their second win, and is the new champion!" + seriesLine(c) + after, n, id)
            }
            else if (c.champion.isEmpty) {
                announce(congratulation(n, id, k, ff), n)
                // the next game: the four pick their seats again, in the same order
                announce("🎉 **" + display(k) + "** won game " + finalNumber(id) + winnerLine(k, ff) + "!" + seriesLine(c) + after + "\n\n" +
                    "Before game " + (c.finalGames.size + 1) + ", first place picks a seat again, then second, then third; fourth gets the seat left. The first to win two games is the champion. Pick on the Tournament page: " + signUpLink, n, id)
                askSeat(n)
            }
        }
        else if (id == finalId) {
            val before = champion(cups())
            event("champion", n, k)
            DiscordServer.crown(k, before)
            announce(congratulation(n, id, k, ff), n)
            announce("🏆 **" + display(k) + "** won the final" + winnerLine(k, ff) + " and is the champion!" + after, n, id)
        }
        else if (c.robin) {
            announce(congratulation(n, id, k, ff), n)
            announce("🎉 **" + display(k) + "** won this table" + winnerLine(k, ff) + "!" + after, n, id)
            robinNext(n)
        }
        else {
            announce(congratulation(n, id, k, ff), n)
            announce("🎉 **" + display(k) + "** won this table" + winnerLine(k, ff) + " and goes on to the final!" + after, n, id)

            if (c.heats.size == heatIds.size && c.heats.forall(_.winner.nonEmpty) && c.fin.isEmpty) {
                val l = scala.util.Random.shuffle(c.heats.flatMap(_.winner))
                create(n, finalId, l)
                announce("**The final of Root Tournament " + n + " has started:** " + l.map(display).mkString(", ") + ". Sign-ups for Tournament " + (n + 1) + " are open.", n)
                cups().find(_.n == n).flatMap(_.fin).foreach(t => tableThread(n, t))
                invite(false)
            }
        }
    }

    // the changes of a tournament-changes file, one a line; the outcome of each
    def change(text : String) : List[String] = synchronized {
        text.split('\n').toList.map(_.trim).filter(l => l.nonEmpty && !l.startsWith("#")).map { line =>
            val (word, rest) = (line.takeWhile(_ != ' '), line.dropWhile(_ != ' ').trim)
            val cc = cups()
            val running = cc.filter(c => c.started && !c.done).lastOption
            def key(s : String) = Ranking.clean(s).toLowerCase

            val result = word match {
                case "move-signup" =>
                    // a sign-up moved to another name (2026-12-15: a player signed up under a second name already merged into
                    // their first; ranking-changes merge the name, this keeps their place without them signing up again)
                    rest.split(" -> ").toList.map(key) match {
                        case from :: to :: Nil if to.nonEmpty =>
                            openNumber(cc).flatMap(n => cc.find(_.n == n)) match {
                                case Some(c) if c.signups.exists(_._1 == to) => "not done: " + to + " is already signed up"
                                case Some(c) => c.signups.find(_._1 == from) match {
                                    case Some((_, hash)) =>
                                        event("withdraw", c.n, from)
                                        event("signup", c.n, to, hash)
                                        "moved"
                                    case None => "not done: " + from + " is not signed up"
                                }
                                case None => "not done: no tournament taking sign-ups"
                            }
                        case _ => "not done: move-signup <name> -> <new name>"
                    }
                case "remove" =>
                    openNumber(cc).flatMap(n => cc.find(_.n == n)).filter(_.signups.exists(_._1 == key(rest))) match {
                        case Some(c) => event("withdraw", c.n, key(rest)); "removed"
                        case None => "not done: not signed up"
                    }
                case "winner" =>
                    val (id, name) = (rest.takeWhile(_ != ' ').toUpperCase, key(rest.dropWhile(_ != ' ')))
                    running.flatMap(c => c.tables.find(_.id == id).map(t => (c, t))) match {
                        case Some((c, t)) if t.winner.isEmpty && t.names.contains(name) => win(c.n, id, name); "done"
                        case Some((_, t)) if t.winner.nonEmpty => "not done: the table has a winner"
                        case Some(_) => "not done: not at that table"
                        case None => "not done: no such table"
                    }
                // a won table's congratulation, posted again from the result its game reported (a table won before the
                // congratulations were deployed, 2026-11-24: Table A of Tournament 1); "congratulate <n> <table>" for an earlier tournament
                case "congratulate" =>
                    val ww = rest.split(' ').toList.filter(_.nonEmpty)
                    val (cup, id) = ww match {
                        case n :: t :: Nil if n.toIntOption.nonEmpty => (cc.find(_.n == n.toInt), t.toUpperCase)
                        case t :: Nil => (cc.filter(_.started).lastOption, t.toUpperCase)
                        case _ => (None, "")
                    }
                    cup.flatMap(c => c.tables.find(_.id == id).map(t => (c, t))) match {
                        case Some((c, t)) => t.winner match {
                            case Some(k) =>
                                val ff = Ranking.recorded().filter(_.headOption.contains(t.game)).lastOption.flatMap(_.lift(4)).map(finals(t, _)).getOrElse(Nil)
                                announce(congratulation(c.n, id, k, ff), c.n)
                                "posted" + (if (ff.isEmpty) ", with no scores: the game reported no result" else "")
                            case None => "not done: the table has no winner yet"
                        }
                        case None => "not done: congratulate <table>, or congratulate <tournament> <table>"
                    }
                // the format of the tournament taking sign-ups (before it starts): format classic, format robin, format robin rounds
                case "format" =>
                    val ww = rest.split(' ').toList.filter(_.nonEmpty).map(_.toLowerCase)
                    openNumber(cc).filter(n => !cc.find(_.n == n).exists(_.started)) match {
                        case Some(n) => ww match {
                            case "classic" :: Nil => event("format", n, "classic", "all"); "Tournament " + n + ": classic"
                            case "robin" :: p :: Nil if p == "all" || p == "rounds" => event("format", n, "robin", p); "Tournament " + n + ": round robin, " + p
                            case "robin" :: Nil => event("format", n, "robin", "all"); "Tournament " + n + ": round robin, all"
                            case _ => "not done: format classic, format robin [all|rounds]"
                        }
                        case None => "not done: no tournament taking sign-ups"
                    }
                // the round robin's standings, posted
                case "standings" =>
                    cc.filter(c => c.started && c.robin).lastOption match {
                        case Some(c) => announceLong("**Root Tournament " + c.n + "** standings\n" + standingLines(c), c.n); "posted"
                        case None => "not done: no round robin has started"
                    }
                // a finished round robin table's scores, given by hand (a game that reported none): scores <table> <name>:<vp>, ... (D for dominance)
                case "scores" =>
                    val id = rest.takeWhile(_ != ' ').toUpperCase
                    val pp = rest.dropWhile(_ != ' ').split(",").toList.map(_.split(":").toList.map(_.trim)).collect { case k :: v :: Nil => key(k) -> v }
                    running.flatMap(c => c.tables.find(_.id == id).map(t => (c, t))) match {
                        case Some((c, t)) if pp.nonEmpty && pp.forall(x => t.names.contains(x._1) && (x._2 == "D" || x._2.toIntOption.nonEmpty)) =>
                            event("scores", c.n, id, pp.map(x => x._1 + ":" + x._2).mkString(","))
                            "set"
                        case _ => "not done: scores <table> <name>:<vp>, ... with names at that table"
                    }
                // the four finalists by hand, in order (a tie the rules can't break): finalists <first>, <second>, <third>, <fourth>
                case "finalists" =>
                    val ll = rest.split(",").toList.map(key).filter(_.nonEmpty)
                    running.filter(_.robin) match {
                        case Some(c) if c.fin.nonEmpty => "not done: the final has started"
                        case Some(c) if ll.size == seats && ll.distinct.size == seats && ll.forall(c.players.contains) =>
                            event("finalists", c.n, ll.mkString(","))
                            announce("The finalists of Root Tournament " + c.n + ", as the organizer decided: " + ll.map(boldTagged).mkString(", ") + ". First, second and third place pick their seats in that order on the Tournament page: " + signUpLink, c.n)
                            askSeat(c.n)
                            "set"
                        case _ => "not done: finalists <four names of the round robin, in order>"
                    }
                // a finalist's seat set by hand (one who doesn't pick): seat <name> <1 to 4>
                case "seat" =>
                    val (name, seat) = (key(rest.reverse.dropWhile(_ != ' ').reverse), rest.reverse.takeWhile(_ != ' ').reverse.toIntOption.getOrElse(0))
                    running.filter(_.robin) match {
                        case Some(c) if c.nextFinal.nonEmpty && c.finalists.contains(name) && seat >= 1 && seat <= seats && !c.picks.exists(x => x._2 == seat && x._1 != name) =>
                            event("seat", c.n, name, seat)
                            announce(display(name) + " has seat " + seat + " for " + c.nextFinal.filter(_ != finalId).map(x => "game " + finalNumber(x) + " of the final").getOrElse("the final") + ".", c.n, finalId)
                            askSeat(c.n)
                            "set"
                        case _ => "not done: seat <finalist> <a free seat, 1 to 4>"
                    }
                case "replace" if rest.startsWith("* ") =>
                    // a player replaced at every table of theirs not yet won (the round robin)
                    rest.drop(2).split(" -> ").toList.map(key) match {
                        case from :: to :: Nil if to.nonEmpty =>
                            running.toList.flatMap(c => c.tables.filter(t => t.winner.isEmpty && t.names.contains(from) && !t.names.contains(to)).map(t => (c, t))) match {
                                case Nil => "not done: no table of theirs to replace them at"
                                case l =>
                                    l.foreach { case (c, t) =>
                                        event("replace", c.n, t.id, from, to)
                                        Ranking.append(Ranking.seats, row(t.users(t.names.indexOf(from)), to))
                                    }
                                    "replaced at " + l.map(_._2.id).mkString(", ")
                            }
                        case _ => "not done: replace * <name> -> <new name>"
                    }
                case "replace" =>
                    val id = rest.takeWhile(_ != ' ').toUpperCase
                    rest.dropWhile(_ != ' ').split(" -> ").toList.map(key) match {
                        case from :: to :: Nil if to.nonEmpty =>
                            running.flatMap(c => c.tables.find(_.id == id).map(t => (c, t))) match {
                                case Some((c, t)) if t.names.contains(from) && !t.names.contains(to) =>
                                    event("replace", c.n, id, from, to)
                                    Ranking.append(Ranking.seats, row(t.users(t.names.indexOf(from)), to))
                                    "replaced"
                                case _ => "not done: no such player at that table"
                            }
                        case _ => "not done: replace <table> <name> -> <new name>"
                    }
                case "cancel" =>
                    running match {
                        case Some(c) => event("cancel", c.n); announce("Root Tournament " + c.n + " was cancelled.", c.n); invite(false); "cancelled"
                        case None => "not done: no tournament running"
                    }
                // the Discord webhook, set from the games backup as no session can reach the server; written to the file
                // discord-webhook, and the URL is never written back in the .result
                case "webhook" =>
                    if (rest.startsWith("https://discord.com/api/webhooks/") || rest.startsWith("https://discordapp.com/api/webhooks/")) {
                        Files.write(Paths.get("discord-webhook"), (rest + "\n").getBytes(UTF_8))
                        Files.deleteIfExists(threads)
                        plainChannels = Set()
                        announce("The Root tournament's announcements will be posted here.")
                        invite(false)
                        "set"
                    }
                    else if (rest == "off") {
                        Files.deleteIfExists(Paths.get("discord-webhook"))
                        "removed"
                    }
                    else
                        "not done: webhook <https://discord.com/api/webhooks/...> or webhook off"
                // the forum channel's webhook for the tables' threads (the file discord-forum-webhook); "forum off" sends them
                // to the announcements' webhook again
                case "forum" =>
                    if (rest.startsWith("https://discord.com/api/webhooks/") || rest.startsWith("https://discordapp.com/api/webhooks/")) {
                        Files.write(Paths.get("discord-forum-webhook"), (rest + "\n").getBytes(UTF_8))
                        Files.deleteIfExists(threads)
                        plainChannels = Set()
                        "set"
                    }
                    else if (rest == "off") {
                        Files.deleteIfExists(Paths.get("discord-forum-webhook"))
                        "removed"
                    }
                    else
                        "not done: forum <https://discord.com/api/webhooks/...> or forum off"
                case "invite" => invite(true)
                // the channel (a forum: a post for each game) for the turn pings and new games (TurnPings.scala; 2026-11-20), Northgard's
                // (2026-11-21), Pincer's and Company of Heroes' (2026-11-24)
                case w if TurnPings.slot(w).nonEmpty =>
                    val r = TurnPings.setHook(TurnPings.slot(w).get, rest)
                    // a Company of Heroes channel or a Northgard leaderboard set: its leaderboard thread is posted (Leaderboard.scala)
                    if (w.startsWith("tactics-") || w.endsWith("-leaderboard"))
                        Leaderboard.later(5)
                    r
                // the Company of Heroes leaderboard in Discord posted or edited now (Leaderboard.scala; 2026-12-16)
                case "leaderboard" => Leaderboard.update()
                // the Discord bot's token, so usernames can be pinged (DiscordBot.scala; the file discord-bot-token, never written
                // back in the .result); "bot off" removes it
                case "bot" =>
                    if (rest == "off") {
                        Files.deleteIfExists(Paths.get("discord-bot-token"))
                        DiscordBot.found.clear()
                        "removed"
                    }
                    else if (rest.length >= 50 && !rest.contains(' ') && rest.count(_ == '.') == 2) {
                        Files.write(Paths.get("discord-bot-token"), (rest + "\n").getBytes(UTF_8))
                        DiscordBot.found.clear()
                        DiscordBot.missing.clear()
                        DiscordBot.guild match {
                            case None => "set, but no Discord server: set a webhook, or the change guild <server id>"
                            case Some(g) =>
                                try DiscordBot.get("https://discord.com/api/v10/guilds/" + g, Some(rest)) match {
                                    case Some(_) => "set"
                                    case None => "set, but Discord refused it: check the token, and that the bot was invited to the server"
                                }
                                catch { case e : Exception => "set, but Discord couldn't be reached: " + e.getClass.getSimpleName }
                        }
                    }
                    else
                        "not done: bot <the bot's token from the Developer Portal> or bot off"
                // the Discord server the bot looks usernames up in, when it isn't the webhook's (the file discord-guild)
                case "guild" =>
                    if (rest == "off") { Files.deleteIfExists(Paths.get("discord-guild")) ; "removed" }
                    else if (isDiscordId(rest)) { Files.write(Paths.get("discord-guild"), (rest + "\n").getBytes(UTF_8)) ; DiscordBot.found.clear() ; "set" }
                    else "not done: guild <the server's ID> or guild off"
                // the Discord application's public key, for the LFG posts' slash command and buttons (Lfg.scala; the file
                // discord-public-key), and /root registered in the Discord server; "lfg-key off" removes it
                case "lfg-key" =>
                    if (rest == "off") { Files.deleteIfExists(Paths.get("discord-public-key")) ; "removed" }
                    else if (rest.length == 64 && rest.forall(c => "0123456789abcdefABCDEF".contains(c))) {
                        Files.write(Paths.get("discord-public-key"), (rest.toLowerCase + "\n").getBytes(UTF_8))
                        "set; " + Lfg.commands + " " + Lfg.register()
                    }
                    else "not done: lfg-key <the application's public key from the Developer Portal> or lfg-key off"
                // the server's emojis and what the LFG posts show each for (LfgSetup.serverEmojiUse; 2026-11-21)
                case "emojis" => LfgSetup.serverEmojiUse()
                // /root registered again (after the bot's token or the server changed)
                case "lfg-commands" => Lfg.syncClanEmojis() + "; " + Lfg.commands + " " + Lfg.register()
                // a name's Discord, set by the owner for a player who didn't give it (2026-11-20, matched from the server's member
                // list): discord <name> -> <username or user ID>, looked up by the Discord bot like one given on the Tournament page;
                // discord <name> -> off forgets it
                case "discord" =>
                    rest.split(" -> ").toList.map(_.trim) match {
                        case name :: value :: Nil if name.nonEmpty =>
                            val k = key(name)
                            val v = value.stripPrefix("<@").stripPrefix("@").stripSuffix(">").trim
                            if (!Ranking.displays().contains(k))
                                "not done: no such ranking name"
                            else if (v == "off") {
                                Files.createDirectories(dir)
                                Ranking.append(discords, row(k, ""))
                                "forgotten"
                            }
                            else if (isDiscordId(v)) {
                                Files.createDirectories(dir)
                                Ranking.append(discords, row(k, v))
                                "set"
                            }
                            else if (!isUsername(v))
                                "not done: not a Discord username or user ID"
                            else if (!DiscordBot.configured)
                                "not done: no Discord bot (the bot change) to look the username up"
                            else DiscordBot.lookup(v) match {
                                case DiscordBot.Found(id) =>
                                    Files.createDirectories(dir)
                                    Ranking.append(discords, row(k, DiscordBot.cleanName(v), id))
                                    "set (found)"
                                case DiscordBot.NotFound => "not done: no member of the Discord server has that name"
                                case DiscordBot.Unavailable => "not done: Discord couldn't be asked; try again"
                            }
                        case _ => "not done: discord <name> -> <username or user ID>, or -> off"
                    }
                // every seat the games wait for, pinged at once (TurnPings.pingWaiting; 2026-11-20)
                case "ping" if rest == "waiting" => TurnPings.pingWaiting() + " pinged"
                // every table's progress and spectator link, posted (2026-11-22)
                case "status" => status()
                // the claimed ranking names with no Discord given, and those whose Discord is a username no user ID was found for, so
                // nobody can be pinged (2026-11-22; Play Online asks those players once, discordAsk in hrf.scala)
                case "no-discord" => noDiscord()
                // only those games (2026-11-21)
                // a finished game's final scores and congratulation, posted again (or for a game that ended before they were posted;
                // TurnPings.finished), from the result it reported: "final-scores <game> ..."
                case "final-scores" =>
                    rest.split("[ ,]+").toList.filter(_.nonEmpty).map { g =>
                        Ranking.recorded().filter(_.headOption.contains(g)).lastOption.flatMap(_.lift(4)) match {
                            case Some(sides) => TurnPings.finished(g, sides); g + ": posted"
                            case None => g + ": no result reported"
                        }
                    }.mkString("; ")
                // the turn pings sent before they were deleted, listed per running game's thread, or with "delete" deleted (OldPings.scala)
                case "old-pings" => OldPings.change(rest)
                case "pings" => TurnPings.history(rest.split("[ ,]+").toList.filter(_.nonEmpty)).mkString("\n")
                case "ping" if rest.startsWith("waiting ") => TurnPings.pingWaitingIn(rest.drop(8).split("[ ,]+").toList.filter(_.nonEmpty)).mkString("; ")
                // the Discord server's roles and channels, through the bot (DiscordServer.scala; 2026-11-24)
                case w if DiscordServer.words(w) => DiscordServer.change(w, rest)
                // the roles members pick for themselves, and the role picker post (SelfRoles.scala; 2026-11-24)
                case w if SelfRoles.words(w) => SelfRoles.change(w, rest)
                // the Roast Me role's hecklers (Heckler.scala; 2026-11-25)
                case w if Heckler.words(w) => Heckler.change(w, rest)
                // announcements/<name>.md posted under Royal Claim's own name, in the tournament's thread, with {faction:<name>} as the
                // faction's server emoji (2026-12-09: the final's picks went out as Informants, root-announce's persona)
                case "royal-claim" => royalClaim(rest)
                // the bot's "Sign up" button post for the tournament taking sign-ups (discordPress; 2026-12-13)
                case "signup-button" => signupButton(rest)
                // the General Announcements webhook's posts (Announce.scala; 2026-11-26)
                case w if Announce.words(w) => Announce.change(w, rest)
                case w if LfgGuests.words(w) => LfgGuests.change(w, rest)
                case _ => "not done: not a change (remove, winner, replace, cancel, format, standings, scores, finalists, seat, webhook, forum, congratulate, turns, nort-turns, pincer-turns, tactics-turns, cyclades-turns, arcs-turns, bot, guild, discord, ping waiting, pings, status, no-discord, lfg-key, lfg-commands, lfg-server, lfg-servers, bot-profile, bot-account, invite, royal-claim, signup-button, or the server changes roles, role, rename-role, merge-role, give-role, take-role, channels, category, channel, rename-channel, move-channel, order, webhooks, make-webhook, rename-webhook, test-ping, self-roles, self-role, self-role-off and role-picker, roast-role, roasts, announce, nort-announce, root-announce, pincer-announce, coh-announce, cyclades-announce, arcs-announce, announce-voices)"
            }

            (if (word == "webhook" || word == "forum" || TurnPings.slot(word).nonEmpty || word == "bot") word else line) + ": " + result
        }
    }

    // an announcements/<name>.md through Royal Claim, the tournament's webhook, with no persona; {faction:<name>} becomes that Root faction's
    // emoji (TurnPings.factionIcon); the bot's own emojis are left out, as a post with one would go out from the bot, not Royal Claim
    def royalClaim(name : String) : String = {
        val clean = name.trim.stripSuffix(".md")
        if (!clean.matches("[A-Za-z0-9._-]+")) "not done: royal-claim <name of a file in announcements/>"
        else if (webhook.isEmpty) "not done: no webhook"
        else Backup.directory.map(_.resolve("announcements").resolve(clean + ".md")) match {
            case None => "not done: no hrf-games copy (backup-dir)"
            case Some(p) if !Files.isRegularFile(p) => "not done: no announcements/" + clean + ".md"
            case Some(p) =>
                val raw = new String(Files.readAllBytes(p), UTF_8).replace("\r", "").trim
                val text = withoutAppEmojis("\\{faction:([^}]+)\\}".r.replaceAllIn(raw, m =>
                    scala.util.matching.Regex.quoteReplacement(TurnPings.factionIcon("root", m.group(1).trim).trim)))
                if (text.length > 1900) "not done: longer than 1900 characters"
                else { announce(text) ; "posted " + clean + " as Royal Claim" }
        }
    }

    // the names with no Discord to ping, each with how many seats play under it, the most played first
    def noDiscord() : String = {
        val claimed = Ranking.claims().keySet
        val seats = Ranking.seatsOf(claimed).groupBy(_._2).view.mapValues(_.size).toMap
        def line(k : String) = display(k) + " (" + seats.getOrElse(k, 0) + " seats)"
        val none = claimed.toList.filter(k => discordOf(k).isEmpty).sortBy(k => (-seats.getOrElse(k, 0), k))
        val noId = claimed.toList.filter(k => discordOf(k).nonEmpty && storedId(k).isEmpty && discordId(k).isEmpty).sortBy(k => (-seats.getOrElse(k, 0), k))
        (none.size + " of " + claimed.size + " names have no Discord" :: none.map("  " + line(_))) ++
            (if (noId.isEmpty) Nil else (noId.size + " gave a username no member of the server has, so they can't be pinged" :: noId.map(k => "  " + line(k) + ": " + discordOf(k).getOrElse(""))))
    }.mkString("\n")

    // DISCORD: a message to the channel of the webhook, if one is set up
    def hook(env : String, file : String) : Option[String] =
        sys.env.get(env).map(_.trim).filter(_.nonEmpty).orElse {
            val f = Paths.get(file)
            if (Files.exists(f)) Some(new String(Files.readAllBytes(f), UTF_8).trim).filter(_.nonEmpty) else None
        }

    // the announcements' webhook
    def webhook = hook("HRF_DISCORD_WEBHOOK", "discord-webhook")

    // a forum channel's webhook for the tables' threads, if they go to a channel of their own (2026-11-20)
    def forumWebhook = hook("HRF_DISCORD_FORUM_WEBHOOK", "discord-forum-webhook")

    lazy val client = java.net.http.HttpClient.newHttpClient()


    // DISCORD THREADS (asked for on 2026-11-20): with the webhook in a forum channel, each tournament has its thread ("Root Tournament
    // <n>": the invitation, the sign-ups, the start, the winners, the champion), and each table its own ("Root Tournament <n> · Table A",
    // "· Final"), started with its players, @mentioned when they gave their Discord user ID, and told its winner. A webhook posts in a
    // forum only with a thread_name (a new thread) or a thread_id; a thread's id is the channel_id of its first message, kept in
    // threads.tsv. In a plain text channel the thread fields are refused, so everything goes to the channel as before.
    val threads = dir.resolve("threads.tsv")
    val discords = dir.resolve("discord.tsv")

    // the final's games share the final's thread
    def threadKey(n : Int, id : String = "") = if (id == "") n.toString else n + " " + (if (isFinal(id)) finalId else id)
    def threadName(n : Int, id : String = "") = "Root Tournament " + n + (if (id == "") "" else " · " + tableLabel(if (isFinal(id)) finalId else id).replace(" Table", " · Table"))

    def threadOf(key : String, file : Path = threads) : Option[String] = rows(file).filter(_.headOption.contains(key)).lastOption.flatMap(_.lift(1))

    // the posts go out one at a time, in order, so a thread exists before the next post to it
    lazy val poster = java.util.concurrent.Executors.newSingleThreadExecutor()

    // the Discord user ID (a mention) or name (plain text) a player gave for a ranking name
    def discordOf(k : String) : Option[String] = rows(discords).filter(_.headOption.contains(k)).lastOption.flatMap(_.lift(1)).filter(_.nonEmpty)

    def isDiscordId(v : String) = v.length >= 17 && v.length <= 20 && v.forall(_.isDigit)

    def isUsername(v : String) = v.length >= 2 && v.length <= 32 && v.forall(c => c.isLetterOrDigit || c == '_' || c == '.')

    // the user ID to ping for a ranking name: the ID it gave, the one its username was found as when it was given (the row's third
    // field), or the username looked up now by the Discord bot (DiscordBot.scala), if one is set up
    def discordId(k : String) : Option[String] = rows(discords).filter(_.headOption.contains(k)).lastOption.flatMap { r =>
        r.lift(1).filter(_.nonEmpty).flatMap { v =>
            if (isDiscordId(v)) Some(v) else r.lift(2).filter(isDiscordId).orElse(if (DiscordBot.configured) DiscordBot.idOf(v) else None)
        }
    }

    // the user ID kept for a ranking name, given or found when its username was given (no lookup: for the pages)
    def storedId(k : String) : Option[String] = rows(discords).filter(_.headOption.contains(k)).lastOption.flatMap(r => r.lift(1).filter(isDiscordId).orElse(r.lift(2).filter(isDiscordId)))

    // "Name (@mention)" for a table's thread
    def tagged(k : String) = display(k) + discordId(k).map(i => " (<@" + i + ">)").orElse(discordOf(k).map(v => " (@" + v + ")")).getOrElse("")

    // a player's Discord user ID (17 to 20 digits), or username with the Discord bot set up, or "" to forget it; a username is
    // looked up at once (outside the lock: it asks Discord), and kept with the ID it was found as. Without the bot, only an ID:
    // a webhook can mention (ping) no one by username, and the usernames given first pinged no one (2026-11-20)
    def setDiscord(key : String, name : String, value : String) : String = {
        val k = Ranking.clean(name).toLowerCase
        val v = value.trim.stripPrefix("<@").stripPrefix("@").stripSuffix(">").trim

        if (!ownedKeys(key).contains(k))
            "no"
        else
        if (v.nonEmpty && !isDiscordId(v) && !isUsername(v))
            "invalid"
        else
        if (v.nonEmpty && !isDiscordId(v) && !DiscordBot.configured)
            "nobot"
        else {
            val found = if (v.nonEmpty && !isDiscordId(v)) DiscordBot.lookup(v) else DiscordBot.Unavailable

            if (found == DiscordBot.NotFound)
                "notfound"
            else synchronized {
                Files.createDirectories(dir)
                found match {
                    case DiscordBot.Found(id) => Ranking.append(discords, row(k, DiscordBot.cleanName(v), id))
                    case _ => Ranking.append(discords, row(k, if (isDiscordId(v)) v else DiscordBot.cleanName(v)))
                }
                "ok"
            }
        }
    }

    def json(s : String) = "\"" + s.flatMap {
        case '"' => "\\\""
        case '\\' => "\\\\"
        case '\n' => "\\n"
        case c if c < ' ' => ""
        case c => c.toString
    } + "\""

    // to the tournament's thread (and, with table, to that table's thread too; new tables' threads are started with start)
    def announce(text : String, n : Int = 0, table : String = "") {
        println("Tournament: " + text.replace("\n", "; "))

        Ranking.append(dir.resolve("announcements.tsv"), row(Ranking.now(), text))

        (if (table != "") forumWebhook.orElse(webhook) else webhook).foreach { url =>
            val number = if (n > 0) n else cups().lastOption.map(_.n).getOrElse(1)
            val key = threadKey(number, table)
            val name = threadName(number, table)
            val ids = "<@(\\d{17,20})>".r.findAllMatchIn(text).map(_.group(1)).toList.distinct

            poster.execute(() => post(url, text, key, name, ids))
        }
    }

    // the webhook's channel took a plain post after refusing a thread (Discord text channels do)
    @volatile var plainChannels = Set[String]()

    // THE BOT'S OWN EMOJIS (2026-11-22: turn pings showed ":hrf_rt_tw:" as plain text): the bot's application emojis (hrf_<slug>,
    // ng_<clan>, Lfg.syncClanEmojis) can be used only by the bot itself, never by a webhook, whatever the server's permissions. A post
    // holding one goes out from the bot into its thread (it needs View Channel and Send Messages in Threads there); when it can't (no
    // token, no thread yet, refused), the webhook posts it without them, rather than with their names as text
    val customEmoji = "<a?:[A-Za-z0-9_]+:(\\d+)> ?".r

    def appEmojis(text : String) = { val ids = Lfg.appEmojiIds ; customEmoji.findAllMatchIn(text).exists(m => ids.contains(m.group(1))) }

    def withoutAppEmojis(text : String) = { val ids = Lfg.appEmojiIds ; customEmoji.replaceAllIn(text, m => if (ids.contains(m.group(1))) "" else scala.util.matching.Regex.quoteReplacement(m.matched)) }

    // BUTTONS ON WEBHOOK POSTS (2026-12-16: the turn pings' "My link", TurnPings.linkButton): Discord takes buttons that send the bot an
    // interaction only from a webhook the bot made (application-owned, as make-webhook makes them); a webhook made by hand would refuse
    // the post, so its posts go without them. Asked of Discord once per webhook (the webhook's own URL needs no token).
    val ownedHooks = new java.util.concurrent.ConcurrentHashMap[String, java.lang.Boolean]()

    def botOwned(url : String) : Boolean = ownedHooks.computeIfAbsent(url, u => try {
        val r = client.send(java.net.http.HttpRequest.newBuilder(java.net.URI.create(u)).timeout(java.time.Duration.ofSeconds(15)).GET().build(),
            java.net.http.HttpResponse.BodyHandlers.ofString(UTF_8))
        val app = "\"application_id\"\\s*:\\s*\"(\\d+)\"".r.findFirstMatchIn(r.body).map(_.group(1))
        java.lang.Boolean.valueOf(r.statusCode / 100 == 2 && app.nonEmpty && DiscordServer.me.toOption.exists(app.contains))
    } catch { case e : Exception => println("webhook owner not found: " + e) ; null }) == java.lang.Boolean.TRUE

    // the channel each webhook posts in, asked of Discord once (hookChannel)
    val hookChannels = new java.util.concurrent.ConcurrentHashMap[String, String]()

    def channelOf(url : String) : Option[String] =
        Option(hookChannels.get(url)).orElse(hookChannel(url).map { c => hookChannels.put(url, c) ; c }).filter(_.nonEmpty)

    // a webhook the bot made in the same channel as a hand-made one, among those the server is set with (the turns slots, Royal Claim,
    // the tables' forum)
    def standIn(url : String) : Option[String] = channelOf(url).flatMap { c =>
        (TurnPings.slots.flatMap(TurnPings.hookOf) ++ webhook ++ forumWebhook).distinct.filter(_ != url).find(u => botOwned(u) && channelOf(u).contains(c))
    }

    // THE BOT POSTS IN THE GAME THREADS (2026-12-18, Garrett: "moving all turn pings over to the bot to help keep all threads tidy"):
    // a post in a thread already made goes out from the bot itself (TurnPings.post), the webhook posting it only when the bot can't
    // (no token, no thread yet, refused). A thread that refused the bot isn't tried again for ten minutes (botRefused).
    val botRefused = new java.util.concurrent.ConcurrentHashMap[String, java.lang.Long]()

    def botPost(key : String, file : Path, text : String, ids : List[String], components : String = "", extra : String = "") : Option[TurnPings.Posted] =
        DiscordBot.token.flatMap { t =>
            threadOf(key, file).filter(th => Option(botRefused.get(th)).forall(at => System.currentTimeMillis - at > 10 * 60 * 1000L)).flatMap { thread =>
                val r = try DiscordBot.send("POST", "https://discord.com/api/v10/channels/" + thread + "/messages",
                    "{\"content\":" + json(text.take(1990)) + ",\"allowed_mentions\":{\"parse\":[],\"users\":[" + ids.map(json).mkString(",") + "]}" +
                        (if (components.nonEmpty) ",\"components\":" + components else "") + extra + "}", Some(t))
                    catch { case e : Exception => println("bot post: " + e) ; None }
                if (r.isEmpty)
                    botRefused.put(thread, System.currentTimeMillis)
                else
                    botRefused.remove(thread)
                r.flatMap(b => TurnPings.Posted.of(b, ""))
            }
        }

    // persona: more JSON fields for a webhook post, its own username and avatar_url (the Roast Me hecklers, Heckler.scala); components:
    // its buttons (a JSON array), on the post only when the bot posts it or made the webhook (botOwned)
    // (extra: more JSON fields for the post whoever sends it, its embeds; asBot: a post with a persona that the bot may still send
    // itself when it holds the bot's emojis, under the bot's own name, the webhook sending it under the persona without them: the
    // Propaganda War's bulletins, 2026-12-17, Garrett: "use emojis as much as possible")
    // (fallback: a post whose buttons are the point, the Company of Heroes action report's, Casualties.scala: when neither the bot
    // nor a webhook it made can put them on, the post goes as this text and extra instead; such a post goes from the bot itself when
    // the webhook isn't the bot's, as the bot can always put buttons on its own posts)
    // (returns the message posted, where it is and who posted it, so a turn ping can be deleted later: TurnPings.Posted)
    def post(url0 : String, text0 : String, key : String, name : String, ids : List[String], file : Path = threads, persona : String = "", components : String = "", extra : String = "", asBot : Boolean = false, fallback : Option[(String, String)] = None) : Option[TurnPings.Posted] = {
        // a post with buttons through a webhook made by hand (a running game kept on its old turns webhook, the tournament tables' forum
        // webhook) goes through a webhook the bot made in the same channel instead, which can post in the same threads and carry them
        // (2026-12-17, Garrett: the tables' pings and the Roast Me pings came with no "My link" button)
        val url = if (components.isEmpty || botOwned(url0)) url0 else standIn(url0).getOrElse(url0)

        val needs = fallback.nonEmpty && components.nonEmpty
        val byBot = if ((persona.isEmpty || asBot) && (appEmojis(text0) || (needs && !botOwned(url)))) DiscordBot.token.flatMap(t => threadOf(key, file).flatMap { thread =>
            DiscordBot.send("POST", "https://discord.com/api/v10/channels/" + thread + "/messages",
                "{\"content\":" + json(text0.take(1900)) + ",\"allowed_mentions\":{\"parse\":[],\"users\":[" + ids.map(json).mkString(",") + "]}" +
                    (if (components.nonEmpty) ",\"components\":" + components else "") + extra + "}", Some(t))
        }) else None
        if (byBot.nonEmpty)
            return TurnPings.Posted.of(byBot.get, "")

        val buttons = components.nonEmpty && botOwned(url)

        val (text, extraSent) = fallback.filter(_ => needs && !buttons).map { case (t, e) => (withoutAppEmojis(t), e) }.getOrElse((withoutAppEmojis(text0), extra))

        // (a separate site's turns webhook, made by hand in another server, under its game's turns persona: TurnPings.sitePersona)
        val named = if (persona.nonEmpty) persona else TurnPings.sitePersona(url)

        def send(fields : String, query : String) = {
            val body = "{\"content\":" + json(text.take(1900)) + ",\"allowed_mentions\":{\"parse\":[],\"users\":[" + ids.map(json).mkString(",") + "]}" + named +
                (if (buttons) ",\"components\":" + components else "") + extraSent + fields + "}"
            val request = java.net.http.HttpRequest.newBuilder(java.net.URI.create(url + "?wait=true" + (if (buttons) "&with_components=true" else "") + query))
                .header("Content-Type", "application/json")
                .POST(java.net.http.HttpRequest.BodyPublishers.ofString(body, UTF_8))
                .build()
            // Discord's rate limit (a table's threads start together): wait as long as it says, a few times
            var r = client.send(request, java.net.http.HttpResponse.BodyHandlers.ofString(UTF_8))
            var tries = 0
            while (r.statusCode == 429 && tries < 5) {
                val wait = "\"retry_after\"\\s*:\\s*([0-9.]+)".r.findFirstMatchIn(r.body).flatMap(_.group(1).toDoubleOption).getOrElse(2.0)
                Thread.sleep((wait.min(30.0) * 1000).toLong + 250)
                r = client.send(request, java.net.http.HttpResponse.BodyHandlers.ofString(UTF_8))
                tries += 1
            }
            r
        }

        def ok(r : java.net.http.HttpResponse[String]) = r.statusCode / 100 == 2

        // a new thread named name, its id kept for the next posts
        def fresh() = {
            val r = send(",\"thread_name\":" + json(name.take(100)), "")
            if (ok(r))
                "\"channel_id\"\\s*:\\s*\"(\\d+)\"".r.findFirstMatchIn(r.body).foreach(m => Ranking.append(file, row(key, m.group(1))))
            r
        }

        try {
            // the thread kept, or a new one (a kept thread may be gone, or from another webhook's channel), or the channel itself;
            // a channel that took no thread (a text channel) is tried first after that, until it refuses a plain post
            val plain = () => { val r = send("", "") ; plainChannels = if (ok(r)) plainChannels + url else plainChannels - url ; r }
            val inThread = List[() => java.net.http.HttpResponse[String]](
                () => threadOf(key, file).map(t => send("", "&thread_id=" + t)).getOrElse(null),
                () => fresh())
            val r = (if (plainChannels.contains(url)) plain +: inThread else inThread :+ plain).foldLeft(null : java.net.http.HttpResponse[String]) { (last, f) =>
                if (last != null && (ok(last) || last.statusCode / 100 != 4)) last else Option(f()).getOrElse(last)
            }

            if (r != null && !ok(r))
                println("Tournament announcement not posted: " + r.statusCode + " " + r.body.take(200))

            Option(r).filter(ok).flatMap(r => TurnPings.Posted.of(r.body, url))
        }
        catch {
            case e : Exception => println("Tournament announcement not posted: " + e) ; None
        }
    }
}
