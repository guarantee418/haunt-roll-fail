package hrf.gg

import java.nio.file.{Path, Paths}

// OPEN TABLES (2026-12-16, a player on Discord: making an online Company of Heroes game, where the host picks every side, is
// counterintuitive; "I would choose my faction, share the link, and then the person joining chooses his"). A game's host on the site
// picks only their own side, the number of players and the options, and gets a table link to share; each player opening it picks a
// side among those still free and joins with a name. When the last seat is taken the server makes the game itself, as it makes a
// Discord LFG game (Lfg.create, with the version and options the host's setup screen gave), and every page on the table goes to its
// seat link. The host can fill seats with bots, which play a random side. Only for a game whose sides are picked on Join in Discord
// (an Lfg.Kind with picks); the client offers it where its Meta says so (Meta.openTables: Company of Heroes).
//
// Endpoints (GoodGame.scala):
//   POST /table/new                  body: meta, version, title, players, options, the host's name, the host's side, then "bot <level>"
//                                    lines; answers "<table>\n<host's key>", or "!<why>"
//   GET  /table/<table>[/<key>]      the table: "meta", "title", "players", "options", "state" (open, started, cancelled), "seat <index>
//                                    <side> <name>" and "bot <index> <side> <level>" lines, "free <sides>" (those a player may still
//                                    pick), with a key also "you <index>" and, once started, "play <seat secret>"
//   POST /table/<table>/join         body: name, side; answers the new key, or "!<why>"
//   POST /table/<table>/<key>/leave  a player leaves (the host: the table is cancelled)
//
// File tables.tsv in the server's working directory, the tables' events (the last state counts):
//   time, open, table, meta, version, title, players, options, host's key, host's name, host's side, site address ("" for the main site)
//   time, join, table, key, name, side       time, bot, table, bot id, level, side       time, leave, table, key       time, cancel, table
//   time, start, table, lobby, game, keys, seat secrets (comma-separated, in join order; bots have none)
object Tables {
    import Backup.{rows, row}

    val file : Path = Paths.get("tables.tsv").toAbsolutePath

    case class Table(id : String, meta : String, version : String, title : String, size : Int, options : List[String], host : String, site : String,
            seats : List[(String, String, String)] = Nil, cancelled : Boolean = false, started : Option[(String, String, Map[String, String])] = None) {
        // seats: key (a bot: "bot1", ...), name (a bot: its level), side
        def kind = Lfg.kind(meta)
        def people = seats.filterNot(s => Lfg.isBot(s._1))
        def full = seats.size >= size
        def state = if (cancelled) "cancelled" else if (started.nonEmpty) "started" else "open"
    }

    private var all : Map[String, Table] = load()

    private def load() : Map[String, Table] = {
        var m = Map[String, Table]()
        def l(s : String) = s.split(',').toList.filter(_.nonEmpty)
        rows(file).foreach {
            case _ :: "open" :: id :: meta :: version :: title :: size :: options :: host :: name :: side :: rest =>
                m += id -> Table(id, meta, version, title, size.toIntOption.getOrElse(2), options.split(' ').toList.filter(_.nonEmpty), host, rest.headOption.getOrElse(""), List((host, name, side)))
            case _ :: "join" :: id :: key :: name :: side :: _ => m.get(id).foreach(t => m += id -> t.copy(seats = t.seats :+ ((key, name, side))))
            case _ :: "bot" :: id :: key :: level :: side :: _ => m.get(id).foreach(t => m += id -> t.copy(seats = t.seats :+ ((key, level, side))))
            case _ :: "leave" :: id :: key :: _ => m.get(id).foreach(t => m += id -> t.copy(seats = t.seats.filter(_._1 != key)))
            case _ :: "cancel" :: id :: _ => m.get(id).foreach(t => m += id -> t.copy(cancelled = true))
            case _ :: "start" :: id :: lobby :: game :: keys :: secrets :: _ => m.get(id).foreach(t => m += id -> t.copy(started = Some((lobby, game, l(keys).zip(l(secrets)).toMap))))
            case _ =>
        }
        m
    }

    private def event(fields : Any*) = Ranking.append(file, row((Ranking.now() +: fields) : _*))

    def clean(s : String) = Lfg.clean(s)

    // a side may be picked when, with it, the table can still be filled with sides that play together (the Kind's check, as Lfg.create
    // makes the game: random picks drawn among the sides no one took, a second seat only with its first)
    def feasible(t : Table, sides : List[String]) : Boolean = t.kind.picks match {
        case None => true
        case Some(k) =>
            val concrete = sides.filter(k.values.contains)
            if (concrete.distinct.size != concrete.size)
                false
            else {
                val randoms = sides.filter(s => k.random(s).nonEmpty)
                val empty = t.size - sides.size
                if (empty < 0)
                    false
                else {
                    var tries = 0
                    def fill(taken : List[String], rs : List[String]) : Boolean = (tries < 20000) && (rs match {
                        case r :: rest => k.random(r).get._3.filterNot(taken.contains).exists(v => fill(taken :+ v, rest))
                        case Nil =>
                            k.values.filterNot(taken.contains).combinations(empty).exists { c =>
                                tries += 1
                                val l = k.normalize(taken ++ c)
                                l.distinct.size == l.size && k.check(l, t.options).isEmpty
                            }
                    })
                    fill(concrete, randoms)
                }
            }
    }

    // the sides a new player may pick: those no one took, and the random picks, that keep the table playable
    // (a second seat, "Wehrmacht II", only once its first is taken, as Lfg offers it)
    def free(t : Table) : List[String] = t.kind.picks.toList.flatMap(k => k.all.filter(v => !t.seats.exists(_._3 == v) || k.random(v).nonEmpty).filter(v => k.requires(v).forall(f => t.seats.exists(_._3 == f))).filter(v => feasible(t, t.seats.map(_._3) :+ v)))

    def show(t : Table, key : Option[String]) : String = (
        List("meta " + t.meta, "title " + t.title, "players " + t.size, "options " + t.options.mkString(" "), "state " + t.state) ++
        t.seats.zipWithIndex.map { case ((k, n, s), i) => if (Lfg.isBot(k)) "bot " + i + " " + s + " " + n else "seat " + i + " " + s + " " + n } ++
        (if (t.state == "open") List("free " + free(t).mkString(" ")) else Nil) ++
        key.toList.flatMap(k => t.seats.indexWhere(_._1 == k) match { case -1 => Nil ; case i => List("you " + i) }) ++
        key.toList.flatMap(k => t.started.flatMap(_._3.get(k)).map("play " + _))
    ).mkString("\n")

    def get(id : String) : Option[Table] = synchronized { all.get(id) }

    def open(body : String, site : Option[Sites.Site]) : String = synchronized {
        val l = body.split('\n').toList.map(_.trim)
        def at(i : Int) = l.lift(i).getOrElse("")
        val meta = at(0)
        val size = at(3).toIntOption.getOrElse(0)
        val k = Lfg.kinds.find(k => k.meta == meta && k.picks.nonEmpty)
        if (k.isEmpty)
            "!This game's sides can't be picked by the players."
        else
        if (size < k.get.minSeats || size > k.get.maxSeats)
            "!" + k.get.minSeats + " to " + k.get.maxSeats + " players."
        else
        if (site.exists(s => !s.shows(meta)))
            "!This game isn't on this site."
        else {
            val id = Tournament.newSecret(12)
            val key = Tournament.newSecret(16)
            val name = Some(clean(at(5)).replace(' ', '_')).filter(_.nonEmpty).getOrElse("Host")
            val side = at(6)
            val bots = l.drop(7).filter(_.startsWith("bot ")).map(_.drop(4).trim).filter(k.get.bots.contains)
            val t = Table(id, meta, clean(at(1)).replace(' ', '_'), clean(at(2)), size, at(4).split(' ').toList.filter(_.nonEmpty), key, site.map(_.host).getOrElse(""), List((key, name, side)))
            val withBots = t.copy(seats = t.seats ++ bots.zipWithIndex.map { case (b, i) => ("bot" + (i + 1), b, k.get.botSide) })
            if (!k.get.picks.get.all.contains(side) || !feasible(withBots, withBots.seats.map(_._3)))
                "!These sides can't play together with these options."
            else
            if (withBots.seats.size >= size)
                "!Leave a seat for another player, or play against bots in a local game."
            else {
                event("open", id, meta, t.version, t.title, size, t.options.mkString(" "), key, name, side, t.site)
                withBots.seats.drop(1).foreach { case (b, level, s) => event("bot", id, b, level, s) }
                all += id -> withBots
                id + "\n" + key
            }
        }
    }

    def join(id : String, body : String) : String = synchronized {
        val l = body.split('\n').toList.map(_.trim)
        val name = Some(clean(l.headOption.getOrElse("")).replace(' ', '_')).filter(_.nonEmpty).getOrElse("Player")
        val side = l.lift(1).getOrElse("")
        all.get(id) match {
            case None => "!This table isn't there any more."
            case Some(t) if t.state != "open" => "!This table has " + (if (t.cancelled) "been cancelled." else "already started.")
            case Some(t) if t.full => "!Every seat is taken."
            case Some(t) if !free(t).contains(side) => "!That side was just taken, or can't play with the sides picked: pick another."
            case Some(t) =>
                val key = Tournament.newSecret(16)
                val n = t.copy(seats = t.seats :+ ((key, name, side)))
                event("join", id, key, name, side)
                all += id -> n
                if (n.full)
                    start(n) match {
                        case Left(why) =>
                            // (the game couldn't be made: the player is taken off again, and told why)
                            event("leave", id, key)
                            all += id -> t
                            "!" + why
                        case Right(_) => key
                    }
                else
                    key
        }
    }

    def leave(id : String, key : String) : String = synchronized {
        all.get(id) match {
            case Some(t) if t.state == "open" && t.host == key =>
                event("cancel", id)
                all += id -> t.copy(cancelled = true)
                "cancelled"
            case Some(t) if t.state == "open" && t.seats.exists(_._1 == key) =>
                event("leave", id, key)
                all += id -> t.copy(seats = t.seats.filter(_._1 != key))
                "left"
            case _ => "!"
        }
    }

    // the game, made as an LFG post's is: each seat its side (random picks drawn now), the seating shuffled
    private def start(t : Table) : Either[String, Unit] = {
        val post = Lfg.Post("table-" + t.id, t.host, t.size, t.title, t.seats.map(s => (s._1, s._2)), false, None, t.options, t.meta,
            clans = t.seats.map(s => s._1 -> s._3).toMap)
        Lfg.create(post, Some((t.version, t.options)), Sites.all.find(_.host == t.site).filter(_ => t.site.nonEmpty)).map { s =>
            val keys = t.people.map(_._1)
            event("start", t.id, s.lobby, s.game, keys.mkString(","), s.secrets.mkString(","))
            all += t.id -> t.copy(started = Some((s.lobby, s.game, keys.zip(s.secrets).toMap)))
        }
    }
}
