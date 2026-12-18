package hrf.gg

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path, Paths}

// DISCORD SETUP PANEL (asked for on 2026-11-20): /root opens a panel only its host sees, with every option New Online Game has,
// as Discord menus, the site's defaults picked; Open the game posts the game in the channel for players to join (Lfg.scala), and
// the game is created with these options as soon as its last seat is taken.
//
// The options come from the client (MetaGame.lfgCatalog, sent by Play Online when the server's copy differs: POST /lfg/catalog/
// <meta>/<hash>, kept in turns/lfg-catalog.tsv), so the server never lists them itself: each option's page and section on the setup
// screen, its name, the player counts it's offered for, and how options turn each other on and off, which State works out as the
// setup screen does (hrf.options.OptionsState, ported). A page of the setup screen is one or more pages of the panel: a Discord
// message holds five rows, four menus and a row of buttons, and a menu lists 25 options at most. A section whose options exclude
// each other is a menu of one pick; one of toggles, a menu of several.
//
// The panels are kept in memory only (a restart loses one being set up; /root starts again). The Discord server's own emojis are
// shown beside the options they stand for (emojiNames; factions by their short name), looked up with the bot's token.
//
// Each game (Lfg.Kind: Root's Advanced Setup, Northgard's Adset since 2026-11-21) has its own catalog (Root's in lfg-catalog.tsv,
// the others in lfg-catalog-<meta>.tsv), the sections its command sets (sections) and the ones its panel lists (pages).
object LfgSetup {
    import Backup.{rows, row}

    def file(meta : String) = TurnPings.dir.resolve(if (meta == Lfg.root.meta) "lfg-catalog.tsv" else "lfg-catalog-" + meta + ".tsv")

    // unranked: not approved for ranked play (MetaGame.rankingUnapproved; the catalog's tenth field, none in older catalogs)
    case class Opt(name : String, page : Int, ns : Set[Int], toggle : Boolean, cond : Boolean, important : Boolean, group : String, label : String, unranked : Boolean = false)

    case class Catalog(meta : String, hash : String, version : String, players : List[Int], need : Option[(String, Int)],
        mandatory : Map[Int, List[String]], defaults : Map[Int, List[String]], presets : Map[Int, List[(String, List[String])]],
        options : List[Opt], required : Map[String, List[List[String]]], blocked : Map[String, List[List[String]]],
        on : Map[String, List[String]], also : Map[String, List[String]], off : Map[String, List[String]], clear : Map[String, List[String]],
        rankNeeds : List[List[String]] = Nil) {
        val byName = options.map(o => o.name -> o).toMap
        def all(n : Int) = options.filter(_.ns.contains(n)).map(_.name)
        def label(o : String) = byName.get(o).map(_.label).getOrElse(o)
        // the options picked that aren't approved for ranked play
        def unapproved(picked : List[String]) = picked.filter(o => byName.get(o).exists(_.unranked))
        // the groups a ranked game needs one of (MetaGame.rankingNeeds; Root's Advanced Setup: every official faction in the draft)
        // that none was picked of, each as "A or B ... missing"
        def missing(picked : List[String]) = rankNeeds.filter(g => !g.exists(picked.contains)).map(g => g.map(label).mkString(" or ") + " missing")
        def unrankedWhy(picked : List[String]) = unapproved(picked).map(label) ++ missing(picked)
    }

    // RANKED OR UNRANKED (asked for on 2026-11-22): the setup's Ranking section ("RankedGame", "UnrankedGame"), set with the command's
    // `ranked` and on the post. A ranked game with something not approved for ranked play is made unranked when it's created
    // (`rankedOptions`), as the setup screen refuses to start it, and the post says so
    val rankingSection = "Ranking"
    val ranked = "RankedGame"
    val unranked = "UnrankedGame"

    // the post's line: Ranked, or Unranked and why; nothing for a game with neither (a catalog from before the choice)
    def rankingLine(c : Catalog, options : List[String]) : String =
        if (options.contains(unranked)) "🎲 **Unranked**: no rating change, stats still kept\n"
        else if (options.contains(ranked)) c.unrankedWhy(options) match {
            case Nil => "🏆 **Ranked**: counts toward the rankings\n"
            case l => "🎲 **Unranked**: not approved for ranked play: " + l.mkString(", ") + "\n"
        }
        else ""

    // LIVE OR ASYNC (asked for on 2026-11-27): the post says whether the game is played live, everyone online at the same time
    // (the setup's Live Game, "LiveGameMode", picked in the panel's hits and ambushes), or async; nothing for a game whose catalog
    // has no Live Game (Northgard's)
    val live = "LiveGameMode"

    def paceLine(c : Catalog, options : List[String]) : String =
        if (!c.byName.contains(live)) ""
        else if (options.contains(live)) "🟢 **Live**: everyone plays at the same time, online together\n"
        else "🕒 **Async**: players take their turns whenever they can\n"

    // the options a game is created with: a ranked one with something not approved for ranked play is unranked
    def rankedOptions(c : Option[Catalog], options : List[String]) : List[String] =
        if (options.contains(ranked) && c.exists(_.unrankedWhy(options).nonEmpty)) options.map(o => if (o == ranked) unranked else o) else options

    val cached = new java.util.concurrent.ConcurrentHashMap[String, (Long, Option[Catalog])]()

    def catalog(meta : String) : Option[Catalog] = {
        val f = file(meta)
        if (!Files.exists(f))
            return None
        val t = Files.getLastModifiedTime(f).toMillis
        if (!Option(cached.get(meta)).exists(_._1 == t))
            cached.put(meta, (t, parse(new String(Files.readAllBytes(f), UTF_8)).filter(_.meta == meta)))
        cached.get(meta)._2
    }

    def words(s : String) = s.split(' ').toList.filter(_.nonEmpty)

    def parse(text : String) : Option[Catalog] = scala.util.Try {
        val lines = text.split('\n').toList.map(_.split("\t", -1).toList)
        val (meta, hash) = lines.head match { case m :: h :: _ => (m, h) ; case _ => throw new Exception("no header") }
        val version = lines.lift(1).flatMap(_.headOption).getOrElse("")
        val rest = lines.drop(2)
        def alts(k : String, a : String) = if (k == "0") Nil else a.split('|').toList.map(words)
        def per(kind : String) = rest.collect { case `kind` :: n :: v :: _ => n.toInt -> words(v) }.toMap
        def rel(kind : String) = rest.collect { case `kind` :: o :: v :: _ => o -> words(v) }.toMap
        def rel2(kind : String) = rest.collect { case `kind` :: o :: k :: v :: _ => o -> alts(k, v) }.toMap
        Catalog(meta, hash, version,
            rest.collectFirst { case "players" :: v :: _ => words(v).flatMap(_.toIntOption) }.getOrElse(Nil),
            rest.collectFirst { case "need" :: p :: k :: _ => (p, k.toIntOption.getOrElse(0)) },
            per("mandatory"), per("defaults"),
            rest.collect { case "preset" :: n :: t :: v :: _ => n.toInt -> (t, words(v)) }.groupBy(_._1).view.mapValues(_.map(_._2)).toMap,
            rest.collect { case "option" :: n :: p :: ns :: t :: c :: i :: g :: l :: more =>
                Opt(n, p.toInt, ns.split(',').flatMap(_.toIntOption).toSet, t == "1", c == "1", i == "1", g, l, more.headOption.contains("1")) },
            rel2("required"), rel2("blocked"), rel("on"), rel("also"), rel("off"), rel("clear"),
            rest.collect { case "rankneed" :: v :: _ => words(v) })
    }.toOption

    // the hash of the copy kept: "have" when the client's is the same, else "need"
    def check(meta : String, hash : String) = if (catalog(meta).exists(c => c.meta == meta && c.hash == hash)) "have" else "need"

    // the client's catalog: "<version>\n<lines>"
    def setCatalog(meta : String, hash : String, body : String) : String = synchronized {
        val ok = Lfg.kinds.exists(_.meta == meta) && hash.nonEmpty && hash.length <= 20 && hash.forall(_.isDigit) && body.length < 4000000
        val parsed = if (ok) parse(meta + "\t" + hash + "\n" + body) else None
        parsed.filter(c => c.players.nonEmpty && c.options.nonEmpty) match {
            case Some(_) =>
                Files.createDirectories(TurnPings.dir)
                Files.write(file(meta), (meta + "\t" + hash + "\n" + body).getBytes(UTF_8))
                // the command's choices come from it: registered again
                if (Lfg.publicKey.nonEmpty)
                    new Thread(() => println("LFG: " + Lfg.commands + " " + Lfg.register())).start()
                "ok"
            case None => "no"
        }
    }

    // THE OPTIONS' STATE: hrf.options.OptionsState, with the options by name
    case class State(c : Catalog, all : List[String], mandatory : List[String], selected : List[String], dimmed : List[String]) {
        val actual = (mandatory ++ selected).distinct

        def required(o : String) = c.required.getOrElse(o, List(Nil))
        def blocked(o : String) = c.blocked.getOrElse(o, Nil)
        def forcedOn(o : String) = c.on.getOrElse(o, Nil)
        def alsoOn(o : String) = c.also.getOrElse(o, Nil)
        def forcedOff(o : String) = c.off.getOrElse(o, Nil)
        def clear(o : String) = c.clear.getOrElse(o, Nil)
        def toggle(o : String) = c.byName.get(o).exists(_.toggle)

        def filtered(options : List[String]) : List[String] = {
            var remaining = all.intersect(options)
            def resulting = mandatory ++ remaining
            def drop(f : String => Boolean) {
                var found = true
                while (found) {
                    val x = remaining.filter(f)
                    found = x.nonEmpty
                    remaining = remaining.diff(x)
                }
            }
            drop(o => required(o).forall(_.diff(resulting).nonEmpty))
            drop(o => blocked(o).exists(_.diff(resulting).isEmpty))
            drop(o => forcedOn(o).diff(resulting).nonEmpty)
            drop(o => forcedOff(o).intersect(resulting).nonEmpty)
            if (remaining != options) filtered(remaining) else options
        }

        def enabled(o : String) : Boolean =
            if (mandatory.contains(o)) false
            else if (selected.contains(o)) toggle(o)
            else required(o).exists(_.diff(actual).isEmpty) && blocked(o).forall(_.diff(actual).nonEmpty)

        def click(o : String) : State =
            if (selected.contains(o)) {
                if (!toggle(o)) this else copy(selected = selected.filter(_ != o)).checkDimmed()
            }
            else {
                val on = all.intersect(forcedOn(o) ++ alsoOn(o))
                val off = forcedOff(o)
                val cl = clear(o)
                copy(selected = (o :: on ++ selected.diff(off).diff(cl)).distinct, dimmed = (selected.intersect(off) ++ dimmed.filter(_ != o).diff(on)).diff(cl).distinct).checkDimmed()
            }

        def checkDimmed() : State = {
            var remaining = filtered(selected)
            var candidates = selected.diff(remaining) ++ dimmed
            var found = true
            while (found) {
                found = false
                candidates.foreach { x =>
                    if (!found && filtered(remaining :+ x).size > remaining.size) {
                        remaining :+= x
                        candidates = candidates.filter(_ != x)
                        found = true
                    }
                }
            }
            val retired = selected.diff(remaining)
            State.make(c, all, mandatory, remaining, retired ++ dimmed.diff(remaining))
        }

        // listed on the setup screen: on a page, offered for these players, and, for one listed only once what it needs is picked, that
        def shown(o : Opt) = o.page >= 0 && all.contains(o.name) && (!o.cond || required(o.name).exists(_.forall(r => actual.contains(r))))
    }

    object State {
        def make(c : Catalog, all : List[String], mandatory : List[String], selected : List[String], dimmed : List[String]) =
            new State(c, all, all.intersect(mandatory), all.intersect(selected), dimmed.intersect(all))

        def of(c : Catalog, n : Int, picked : List[String]) = make(c, c.all(n), c.mandatory.getOrElse(n, Nil), picked, Nil).checkDimmed()

        def defaults(c : Catalog, n : Int) = of(c, n, c.defaults.getOrElse(n, Nil))
    }

    // THE DISCORD SERVER'S EMOJIS: name -> id, looked up with the bot's token, for 10 minutes
    @volatile var emojis : (Long, Map[String, (String, Boolean)]) = (0L, Map())

    // (while answering in another Discord server, whose members can't see this server's emojis, the bot's copies of them, Lfg.serverCopies;
    // LfgGuests.away)
    def emojiMap() : Map[String, (String, Boolean)] = if (LfgGuests.away) Lfg.serverCopies else homeEmojiMap()

    def homeEmojiMap() : Map[String, (String, Boolean)] = {
        if (System.currentTimeMillis - emojis._1 > 10 * 60 * 1000) {
            emojis = (System.currentTimeMillis, emojis._2)
            try {
                (DiscordBot.token, DiscordBot.guild) match {
                    case (Some(t), Some(g)) =>
                        DiscordBot.get("https://discord.com/api/v10/guilds/" + g + "/emojis", Some(t)).foreach { b =>
                            Json.parse(b) match {
                                case l : List[_] =>
                                    val m = l.map(Lfg.obj).map(e => Lfg.str(e.get("name")).toLowerCase -> (Lfg.str(e.get("id")), e.get("animated").contains(true))).filter(_._2._1.nonEmpty).toMap
                                    emojis = (System.currentTimeMillis, m)
                                case _ =>
                            }
                        }
                    case _ =>
                }
            }
            catch {
                case e : Exception => println("LFG: emojis not read: " + e)
            }
        }
        emojis._2
    }

    // the server's emoji names for options (asked for on 2026-11-20: rm the random map, rc random clearings, sd Squires and Disciples,
    // ep Exiles and Partisans, base the base deck); a faction in the draft by its short name (ld the Lilypad Diaspora)
    val emojiNames = Map(
        "AutumnMap" -> "autumn", "WinterMap" -> "winter", "LakeMap" -> "lake", "MarshMap" -> "marsh", "MountainMap" -> "mount", "GorgeMap" -> "gorge",
        "WastelandsMap" -> "wastelands", "RandomOfficialMap" -> "rm", "RandomMap" -> "rm", "AllRandomClearings" -> "rc",
        "SquiresDeck" -> "sd", "StandardDeck" -> "base", "CapitalistsDeck" -> "base", "ExilesDeck" -> "ep", "HarrierNoCoins" -> "harrier", "IncludeFaction(LDvE)" -> "ld",
        "players 3" -> "3p", "players 4" -> "4p", "players 5" -> "5p", "title" -> "adset",
        // Northgard's posts (2026-11-21): its emoji, if the server has one of these names
        "title-nort" -> "northgard", "LandsWilderness" -> "wilderness", "LandsWastelands" -> "wastelands")

    def emojiOf(key : String) : Option[(String, String, Boolean)] = {
        def server(x : String) = emojiMap().get(x).map { case (id, a) => (x, id, a) }
        // the server's emoji of that name (a faction by its short name), else one whose name matches the option's (`serverMatch`), else
        // the bot's own icon (Lfg.iconOf, made from the game's art by tools/lfg-emoji.py), else for a deck with none of these the base
        // deck's (asked for on 2026-11-20: only ep and sd have their own)
        emojiNames.get(key).orElse(Some(key).filter(_.startsWith("IncludeFaction(")).map(_.stripPrefix("IncludeFaction(").stripSuffix(")").toLowerCase))
            .flatMap(server).orElse(titles.get(key).flatMap(serverNamedEmoji)).orElse(if (themed(key)) None else serverMatch(key)).orElse(Lfg.iconEmoji(key))
            .orElse(Some(key).filter(k => k.endsWith("Deck") && !k.startsWith("#") && !unicode.contains(k)).flatMap(_ => server("base")))
    }

    // a map or deck: its own server emoji (emojiNames) or its themed one (`unicode`), never one found by a word of its name (the Northgard
    // Wastelands' for Root's Wastelands map)
    def themed(key : String) = !key.startsWith("#") && (key.endsWith("Map") || key.endsWith("Deck") || key == "ActionBooster")

    // THE SERVER'S EMOJIS BY NAME (2026-11-21: the server has emojis the posts didn't use): an option (or "#<section>") takes the
    // server's emoji whose name, its letters and digits in lower case, maybe with "ng" or "root" before it, is the option's label, its
    // saved name (without the Option(...) around it, or Map, Deck, Landmark, Central, Option or Module after it), or a word of its label
    // of four letters or more, in that order (the clans' names are left to Lfg.serverEmoji)
    def norm(s : String) = s.toLowerCase.filter(c => c.isLetterOrDigit && c < 128)

    def optOf(key : String) : Option[Opt] = Lfg.kinds.map(_.meta).distinct.flatMap(m => catalog(m).flatMap(_.byName.get(key))).headOption

    val ignoredWords = Set("only", "with", "from", "each", "that", "this", "your", "their", "cards", "card", "tiles", "tile", "rule", "rules",
        "mode", "game", "full", "none", "default", "seat", "chooses", "allowed", "player", "players", "first", "second", "after", "year",
        "years", "base", "module", "option", "expansion", "version", "played", "both", "parts", "more", "extra", "central", "center", "include",
        "landmark", "landmarks", "deck", "map", "available")

    def nameWords(s : String) = s.replaceAll("([a-z])([A-Z])", "$1 $2").split("[^A-Za-z0-9']+").toList.map(norm).filter(w => w.length >= 4 && !ignoredWords.contains(w))

    // the names to look for: the label, the saved name (with and without what is around it), the saved name's words, the section's
    // words, the label's words
    def candidates(key : String) : List[String] = {
        val inner = key.replaceAll("^[A-Za-z]+\\((.*)\\)$", "$1").replaceAll("^[A-Za-z]+\\(\"?(.*?)\"?\\)$", "$1")
        val bare = inner.replaceAll("(Map|Deck|Landmark|Landmarks|Central|Option|Module)$", "")
        val o = optOf(key)
        val label = if (key.startsWith("#")) key.drop(1) else o.map(_.label).getOrElse("")
        (List(norm(label), norm(key.stripPrefix("#")), norm(inner), norm(bare)) ++ nameWords(inner) ++ o.toList.flatMap(x => nameWords(x.group)) ++ nameWords(label))
            .filter(_.length >= 2).distinct
    }

    // the server's emoji with one of these names (letters and digits, maybe with "ng" or "root" before or after), as message text
    def serverNamed(names : List[String]) : Option[String] = serverNamedEmoji(names).map { case (n, id, a) => "<" + (if (a) "a" else "") + ":" + n + ":" + id + "> " }

    def serverNamedEmoji(names : List[String]) : Option[(String, String, Boolean)] = {
        val byNorm = emojiMap().toList.sortBy(_._1).map { case (n, (id, a)) => (norm(n), (n, id, a)) }
        names.iterator.map(c => byNorm.collectFirst { case (n, t) if n == c || n == "ng" + c || n == "root" + c || n == c + "ng" || n == c + "root" => t }).collectFirst { case Some(t) => t }
    }

    def serverMatch(key : String) : Option[(String, String, Boolean)] = {
        val m = emojiMap()
        if (m.isEmpty) None
        else {
            val clans = Lfg.nortClans.map(_.toLowerCase).toSet
            val byNorm = m.toList.sortBy(_._1).map { case (n, (id, a)) => (norm(n), (n, id, a)) }
            def find(c : String) = byNorm.collectFirst { case (n, e) if (n == c || n == "ng" + c || n == "root" + c || n == c + "s" || n + "s" == c) && !clans.contains(n) => e }
            candidates(key).iterator.map(find).collectFirst { case Some(e) => e }
        }
    }

    // the server's emojis and the options and sections that show each (the tournament change "emojis")
    def serverEmojiUse() : String = {
        val keys = Lfg.kinds.map(_.meta).distinct.flatMap(m => catalog(m).toList.flatMap(c => c.options.map(_.name) ++ c.options.map("#" + _.group))).distinct
        val used = keys.flatMap(k => emojiOf(k).map(e => e._1 -> k)).groupBy(_._1).map { case (n, l) => n -> l.map(_._2) }
        emojiMap().keys.toList.sorted.map(n => n + ": " + used.get(n).map(_.take(6).mkString(", ")).getOrElse(if (Lfg.nortClans.exists(c => Lfg.serverEmoji(c).exists(_._1 == n))) "a clan" else "unused")).mkString("; ")
    }

    // the posts' titles by the server's game emojis, when it has no emoji named for the post (2026-11-21: Northgard's showed the
    // Unicode axe beside the server's own :axe-ng:)
    val titles = Map("title-nort" -> List("northgard", "axeng", "axe"), "title-pincer" -> List("pincer", "drum"), "title-tactics" -> List("coh", "companyofheroes", "medal"), "title-cyclades" -> List("cyclades", "temple", "zeus"), "title-arcs" -> List("arcs", "rocket"))

    // THE UNICODE EMOJIS of the options and sections with no picture of their own (asked for on 2026-11-21: "use icons/emojis as much as
    // possible"); a section by "#<its name>", which a faction's section finds as that faction's icon (icons.tsv) first
    val unicode = Map(
        // Root
        "#Map" -> "🗺️", "#Fan Maps" -> "🗺️", "#Fan Map Rules" -> "📜", "#Deck" -> "🃏", "#Fan Decks" -> "🃏", "#Clearings" -> "🌲",
        "#Landmarks" -> "🏛️", "#Simple Landmarks" -> "🏛️", "#Hirelings" -> "💰", "#Staunch Hirelings" -> "💰", "#Demoted Hirelings" -> "💰",
        "#Staunch Turnlings" -> "🔄", "#Demoted Turnlings" -> "🔄", "#Turnlings" -> "🔄", "#Hirelings Clash" -> "⚔️",
        "#Insurgent Lock" -> "🔒", "#Available Factions" -> "🐾", "#Available Fan Factions" -> "🐾", "#Seating Order" -> "🪑",
        "#Dominance" -> "👑", "#Hits and Ambushes – Offline Players" -> "🎯", "#Legends Scenario" -> "📜", "#Legendary Monster" -> "👹",
        "#Ring Rule" -> "💍", "#Capture Rule" -> "🫳", "#Mirror Factions" -> "🪞",
        // the maps and decks by what they stand for (asked for on 2026-11-21), unless the server has an emoji of their own
        "AutumnMap" -> "🍂", "WinterMap" -> "❄️", "LakeMap" -> "🏞️", "MountainMap" -> "⛰️", "GorgeMap" -> "🏜️", "MarshMap" -> "🐸",
        "TidalMap" -> "🌊", "TundraMap" -> "🧊", "GloomMap" -> "🌑", "UrbanMap" -> "🏙️", "LegendsMap" -> "🏰", "DeepWoodsMap" -> "🌲",
        "WastelandsMap" -> "🌵", "StandardDeck" -> "⚔️", "ExilesDeck" -> "🗡️", "SquiresDeck" -> "🛡️", "CapitalistsDeck" -> "💰",
        "DuskDeck" -> "🌅", "DarkDeck" -> "💀", "FrankenDeck" -> "🧟", "SorceryDeck" -> "🔮", "UpstartsDeck" -> "🐣", "ActionBooster" -> "⚡",
        "RandomOfficialMap" -> "🎲", "RandomMap" -> "🎲", "AllRandomClearings" -> "🎲", "DefaultClearings" -> "🌲", "ConnectedClearings" -> "🔗",
        "NoClustersClearings" -> "✳️", "SuitPairsClearings" -> "👯", "ThreeFourFiveClearings" -> "🔢", "MixedDeck" -> "🔀",
        "MapDefaultLandmarks" -> "🗺️", "MountainSuitedLandmark" -> "⛰️", "MountainBirdsongTower" -> "🗼", "NoLandmarks" -> "🚫", "NoHirelings" -> "🚫",
        "ThreeRandomHirelings" -> "🎲", "SelectedHirelings" -> "✅", "HirelingsByTheCard" -> "📇", "TurnOverHirelings" -> "🔄",
        "InsurgentLockOn" -> "🔒", "InsurgentLockOff" -> "🔓", "SeatingRandom" -> "🎲", "SeatingGiven" -> "📋", "TotalWarDominance" -> "⚔️",
        "BluffMode" -> "🃏", "AutoHitsAssignmentMode" -> "🤖", "LiveGameMode" -> "🟢", "OffTurnHitsPreset" -> "📋",
        "OffTurnFieldHospitals" -> "🏥", "CastlesAndCatacombs" -> "🏰", "DarkRituals" -> "🕯️", "HuntTheLegend" -> "🏹", "TheFifthRuin" -> "💍",
        "DeepWoodsSettling" -> "🏕️", "WastelandsWater" -> "💧", "OneTrueEmpire" -> "👑", "RootingForTheUnderdog" -> "🐶",
        // Northgard
        "#Game length" -> "⏳", "#Victory conditions" -> "🏆", "#Fame" -> "⭐", "#Undo" -> "↩️", "#Card edition" -> "🃏",
        "#Base game" -> "🐺", "#Warchief expansion" -> "⚔️", "#Wilderness expansion" -> "🌲", "#Wastelands expansion" -> "🌋",
        "#Wilderness or Wastelands" -> "🗺️", "#Wilderness, if played" -> "🌲", "#Wastelands, if played" -> "🌋",
        "#Uncharted Horizons" -> "⛵", "#Development cards" -> "🃏", "#Fan content" -> "🛠️", "#Fan victories" -> "🏅",
        "#Central tile" -> "🎯", "#First player" -> "🥇", "#Ban Development cards" -> "🚫", "#Ban Environment tiles" -> "🚫",
        "#Ban creatures" -> "🚫", "#Prototype content" -> "🧪", "DarkVaettirOption" -> "👻",
        "YearsOption(5)" -> "5️⃣", "YearsOption(6)" -> "6️⃣", "YearsOption(7)" -> "7️⃣", "YearsOption(8)" -> "8️⃣", "YearsOption(9)" -> "9️⃣",
        "YearsOption(10)" -> "🔟", "PrivateFame" -> "🔒", "UnlimitedUndo" -> "♾️", "LimitedUndo" -> "⏪", "NoUndo" -> "🚫",
        "FirstEdition" -> "1️⃣", "SecondEdition" -> "2️⃣", "RandomAnyCentral" -> "🎲", "RandomCentral" -> "🎲", "LandsNeither" -> "🚫",
        "LandsSeatChooses" -> "🪑", "VictoryModeOption(false)" -> "🛡️", "VictoryModeOption(true)" -> "👑", "TeamVictoryAllCards" -> "🤝",
        "FirstSeatStarts" -> "🥇",
        // the turn pings' reasons with no picture of their own (TurnPings.reasonOf)
        "turn:trade" -> "⚖️", "turn:winter" -> "❄️",
        // the posts' titles, with no server emoji
        "title" -> "🌳", "title-nort" -> "🪓", "title-pincer" -> "🥁", "title-tactics" -> "🎖️", "title-cyclades" -> "🏛️", "title-arcs" -> "🚀",
        // Company of Heroes (2026-11-27)
        "#Rules" -> "📜", "#Commanders" -> "🎖️", "#Lost Brigades" -> "🪖", "#Map: options" -> "🧱", "#Map: Core missions" -> "🗺️",
        "#Map: Skirmishes" -> "🗺️", "#Map: Core panels, 3 panels" -> "🗺️", "#Map: Large Map Pack, 2 panels" -> "🗺️",
        "FullGameRules" -> "📕", "FirstGameRules" -> "📗", "ShortGame" -> "⏱️", "MediumGame" -> "⏳", "LongGame" -> "⌛",
        "DrawCommanders" -> "🎖️", "ExpansionCommanders" -> "➕", "LostBrigades" -> "🪖", "OptionalMapFeatures" -> "🧱")

    // the emoji: the server's or the bot's, else a Unicode one
    def emojiOrUnicode(key : String) : Option[Either[(String, String, Boolean), String]] = emojiOf(key).map(Left(_)).orElse(unicode.get(key).map(Right(_)))

    // in a message: <:name:id>, or the Unicode emoji
    def emojiText(key : String) = emojiOrUnicode(key).map {
        case Left((n, id, a)) => "<" + (if (a) "a" else "") + ":" + n + ":" + id + "> "
        case Right(u) => u + " "
    }.getOrElse("")

    // in a menu's option
    def emojiField(key : String) = emojiOrUnicode(key).map {
        case Left((n, id, a)) => ",\"emoji\":{\"id\":" + Lfg.json(id) + ",\"name\":" + Lfg.json(n) + ",\"animated\":" + a + "}"
        case Right(u) => ",\"emoji\":{\"name\":" + Lfg.json(u) + "}"
    }.getOrElse("")

    // the picks a post shows (2026-11-21: the options its host chose, in the command and on the setup panel, not the defaults they
    // left as they were): each section of the setup screen with those picks, in the setup screen's order, the server's emoji beside a
    // pick that has one (the factions in the draft by their emoji alone); left out are the options the setup screen doesn't list
    // (hidden, mandatory), those whose needs aren't picked in the game (`all`; Northgard's Thane with the standard victory), the clans'
    // colors and teams and, to fit a Discord message, the sections past `limit` characters
    // The factions in the draft are always listed, picked or left as the defaults (asked for on 2026-11-25: a post showed none).
    def summary(c : Catalog, options : List[String], all : List[String] = Nil, limit : Int = 1300) : String = {
        val mandatory = c.mandatory.values.flatten.toSet
        val picked = options.toSet ++ all
        val pool = c.need.map(_._1)
        val shown = options ++ all.filter(o => pool.exists(o.startsWith))
        val listed = c.options.filter(o => shown.contains(o.name) && o.page >= 0 && !mandatory.contains(o.name))
            .filterNot(o => o.name.startsWith("ColorOption(") || o.name.startsWith("TeamOption(") || o.name.startsWith("SideOption(") || o.group == rankingSection)
            .filter(o => c.required.getOrElse(o.name, List(Nil)).exists(_.forall(picked.contains)))
        val lines = listed.map(_.group).distinct.map { g =>
            val oo = listed.filter(_.group == g)
            val emojiOnly = pool.exists(p => oo.forall(_.name.startsWith(p)))
            emojiText("#" + g) + "**" + g + "**: " + oo.map(o => if (emojiOnly) emojiText(o.name).trim match { case "" => o.label ; case e => e } else emojiText(o.name) + o.label).mkString(if (emojiOnly) " " else ", ")
        }
        var out = List[String]()
        var left = lines
        while (left.nonEmpty && (out :+ left.head).mkString("\n").length <= limit) { out :+= left.head ; left = left.tail }
        (out ++ (if (left.isEmpty) Nil else List("…and " + left.size + " more " + (if (left.size == 1) "section" else "sections") + " (all of them are in the game's log)")))
            .map(_ + "\n").mkString
    }

    // THE PANELS, by id: the host, their name, the players, the title, the options, the page shown
    // chosen: the options the host picked (in the command, on the panel), which the post lists
    case class Draft(id : String, host : String, name : String, n : Int, title : String, state : State, page : Int, note : String = "", chosen : List[String] = Nil, start : Option[Long] = None, invited : List[String] = Nil, command : String = "", inviteRole : String = "") {
        def kind = Lfg.kindOf(state.c.meta, command)
        def picked = chosen.filter(state.actual.contains)
    }

    val drafts = new java.util.concurrent.ConcurrentHashMap[String, Draft]()

    // a menu: its section, the options it lists, whether it takes several; or the players' menu, or the presets'
    case class Menu(group : String, options : List[Opt], many : Boolean, kind : String = "options")

    // the setup screen's sections /root sets (one pick each), beside the map and the deck
    val commandSections = List("Clearings", "Hirelings", "Landmarks", "Insurgent Lock")

    // NORTHGARD (2026-11-21): /northgard sets the game length, the victory conditions, the Wilderness or Wastelands, the warchiefs,
    // the fame and the undo (not the card edition: always the site's default, the 2nd edition, as the owner asked on 2026-11-21);
    // the panel lists Uncharted Horizons (the Sea), the Development cards, Fan content and
    // Fan victories, the rest keeping the site's defaults
    // Both modes (standard and Adset) take Wilderness and Wastelands as tiles, creatures or both (asked for on 2026-11-21): in a standard
    // game the expansion's parts (WildernessTiles ...), in Adset the parts of the expansion drafted or agreed (WildPartsBoth ...); a
    // standard game also takes the Creatures module (and More creatures!), which Adset always has. These sections ("@...") have the
    // same choices in both modes (`translate` turns them into each mode's options)
    val nortCommand = List(("ranked", "Ranked or unranked (ranked if not given)", rankingSection), ("length", "The game's length", "Game length"), ("victory", "The victory conditions", "Victory conditions"),
        ("wilderness", "Wilderness: tiles, creatures or both", "@wilderness"), ("wastelands", "Wastelands: tiles, creatures or both", "@wastelands"),
        ("warchiefs", "The Warchief expansion", "Warchief expansion"),
        ("fame", "Whether fame is public", "Fame"), ("undo", "How much undo is allowed", "Undo"))
    // (the two modes share /northgard, and Discord can't hide an option by mode, so the options one mode skips say so: Adset ignores
    // `creatures`, as `sections` leaves it out; 2026-11-21)
    // and the central (starting) tile, standard only too, as Adset's seats draft it in the game (asked for on 2026-11-22); last, so the
    // modules picked before it let the Wyvern's Den and the Gate of Helheim in (`translate` adds the Creatures module they need)
    val nortStdCommand = nortCommand.take(3) ++ List(("creatures", "Standard only (Adset always has it): the Creatures module", "@creatures")) ++ nortCommand.drop(3) ++
        List(("central", "Standard only (Adset drafts it): the central, starting tile", "Central tile"),
            ("teams", "Standard only: team play, each player picking a team on Join (3 players or more)", "@teams"))
    // Adset's Wilderness or Wastelands (the seat chooses, or agreed at setup) isn't a command option, as a standard game has none: it
    // is the first menu of Adset's panel, after the command is sent (2026-12-12, asked for: a "lands" option in every /northgard)
    val nortAdsetCommand = nortCommand
    val nortPanel = List("Uncharted Horizons", "Development cards", "Fan content", "Fan victories")
    val nortAdsetPanel = "Wilderness or Wastelands" :: nortPanel

    def isNort(meta : String) = meta == Lfg.nort.meta || meta == Lfg.nortStd.meta

    // COMPANY OF HEROES (2026-11-27): /coh sets the map (the core missions, the skirmishes and the core and Large Map Pack missions on
    // two or three panels, which any number of players can play; not the free-for-alls, which take a set number), the game length and
    // the rules; the panel lists the Commanders, the Lost Brigades and the map options. Several sections in one command option are
    // joined with "|"
    def isTactics(meta : String) = meta == Lfg.coh.meta

    // ARCS (2026-12-05): /arcs sets the mode (the base game or the Blighted Reach campaign, Lfg.arcs and Lfg.arcsCampaign), ranked, and
    // for the base game the setup card (each for its player count) and the Beyond the Reach politics and feature, for the campaign its
    // mode and cards; the panel lists the rest (Leaders and Lore, Beyond the Reach, the setup toggles). Both modes share /arcs, and
    // Discord can't hide an option by mode, so the options one mode skips say so
    def isArcs(meta : String) = meta == Lfg.arcs.meta || meta == Lfg.arcsCampaign.meta
    // ARCS COURT (2026-12-08): a Reach Politics card shuffles in a set from "the other Court deck", so it goes with either deck; the post
    // says which deck is played and what the Politics brings in from the other one (arcs/meta.scala, ReachPoliticsOption)
    val arcsPolitics = List("ChaoticPolitics" -> "6 Vox", "CorruptPolitics" -> "5 Relic", "CordialPolitics" -> "5 Psionic",
        "BloodyPolitics" -> "5 Weapon", "PragmaticPolitics" -> "5 Material", "ConnivingPolitics" -> "5 Fuel")
    def arcsCourtLine(meta : String, options : List[String]) : String = if (meta != Lfg.arcs.meta) "" else {
        val second = options.contains("ReachCourtDeck")
        val deck = if (second) "Beyond the Reach's second deck" else "the base game's"
        val other = if (second) "the base game's" else "the second deck's"
        arcsPolitics.find(p => options.contains(p._1)).map { case (_, set) =>
            "🃏 Court: " + deck + ", with " + other + " " + set + " cards shuffled in\n"
        }.orElse(if (options.contains("RandomReachPolitics")) Some("🃏 Court: " + deck + ", with a random Politics' set from " + other + " shuffled in\n") else None)
        .getOrElse(if (second) "🃏 Court: " + deck + "\n" else "")
    }
    val arcsRanked = ("ranked", "Ranked or unranked (ranked if not given)", rankingSection)
    val arcsCommand = List(arcsRanked, ("setup_card", "Base game only: the setup card, or Random (drawn for the players)", "Setup Card"),
        ("politics", "Base game only: the Reach Politics (cards from the other Court deck)", "Reach Politics"), ("feature", "Base game only: the Reach Feature", "Reach Feature"))
    // (the campaign mode, Full Campaign or No Fate, is picked on the panel, first, since 2026-12-07: the owner's ask)
    val arcsCampaignCommand = List(arcsRanked,
        ("cards", "Campaign only: the updated (kit) or original campaign cards", "Campaign Cards"))
    val arcsPanel = List("Campaign Mode", "Leaders and Lore", "Beyond the Reach", "Setup")
    // (several options, as a menu lists 25 at most: the core missions, skirmishes and 3-panel maps, which a 3v3 needs; the 2-panel Large
    // Map Pack; its 4-panel and square maps; the 3rd printing's scenarios; and the free-for-alls, each for as many players as its Spawn
    // Areas (since 2026-11-28, with every map's player counts in the catalog, MetaGame.lfgPlayersFor, so a map picked takes the players
    // it needs, `open`, and a game whose seats don't fit it isn't created, Lfg.cohPicks))
    val tacticsMaps = List("Map: Core missions", "Map: Skirmishes", "Map: Core panels, 3 panels", "Map: Large Map Pack, 3 panels")
    val tacticsLargeMaps = List("Map: Large Map Pack, 2 panels")
    val tacticsBigMaps = List("Map: Large Map Pack, 4 panels", "Map: Large Map Pack, square")
    val tacticsPrintingMaps = List("Map: 3rd printing")
    val tacticsFreeForAll = List("Map: Free-for-all")
    val tacticsCommand = List(("ranked", "Ranked or unranked (ranked if not given)", rankingSection), ("map", "Core missions (best 1v1), skirmishes (1v1), 3-panel maps (best 2v2; a 3v3 needs 3+ panels)", tacticsMaps.mkString("|")),
        ("large_map", "Or a Large Map Pack 2-panel map: best for 1v1 (up to five players)", tacticsLargeMaps.mkString("|")),
        ("big_map", "Or a Large Map Pack map of 4 panels or square: best for 3v3 or 4v4 (a 4v4 needs one)", tacticsBigMaps.mkString("|")),
        ("printing_map", "Or a 3rd printing scenario: 1v1", tacticsPrintingMaps.mkString("|")),
        ("ffa_map", "Or a free-for-all, each player on their own (sets the players)", tacticsFreeForAll.mkString("|")),
        ("length", "The game's length", "Game length"), ("rules", "Full or First Game Rules", "Rules"))
    val tacticsPanel = List("Commanders", "Lost Brigades", "3rd printing", "Map: options")

    // the panel's sections, for a game whose panel lists sections by name (Root's has its own pages)
    def panelSections(meta : String) : Option[List[String]] = if (isNort(meta)) Some(if (meta == Lfg.nort.meta) nortAdsetPanel else nortPanel) else if (isTactics(meta)) Some(tacticsPanel) else if (isArcs(meta)) Some(arcsPanel) else None

    // the fixed choices of the "@..." sections, and the options each stands for in each mode
    val parts = Map(
        "@wilderness" -> List(("Environment tiles and creatures", "both"), ("Environment tiles only", "tiles"), ("Creatures only", "creatures")),
        "@wastelands" -> List(("Environment tiles and creatures", "both"), ("Environment tiles only", "tiles"), ("Creatures only", "creatures")),
        "@creatures" -> List(("Creatures module", "on"), ("Creatures module and More creatures!", "more")),
        // Northgard's team play (2026-12-17): the hidden TeamPlay, each player picking a team on Join (Lfg.Post.nortTeams)
        "@teams" -> List(("Teams: each player picks a team on Join", "on"), ("Free-for-all", "off")))

    def translate(k : Lfg.Kind, key : String, v : String) : List[String] = (k.meta, key, v) match {
        case ("nort", "wilderness" | "wastelands", _) =>
            val (t, c) = if (key == "wilderness") ("WildernessTiles", "WildernessCreatures") else ("WastelandsTiles", "WastelandsCreatures")
            v match {
                case "tiles" => List(t)
                case "creatures" => List("ModuleOption(Creatures)", c)
                case _ => List("ModuleOption(Creatures)", t, c)
            }
        case ("nort", "creatures", "more") => List("ModuleOption(Creatures)", "MoreCreatures")
        case ("nort", "creatures", _) => List("ModuleOption(Creatures)")
        case ("nort", "teams", "on") => List("TeamPlay")
        case (_, "teams", _) => Nil
        case ("nort", "central", "DenCentral" | "HelheimCentral") => List("ModuleOption(Creatures)", v)
        case ("nort-adset", "central", _) => Nil
        case ("nort-adset", "wilderness" | "wastelands", _) =>
            List((if (key == "wilderness") "WildParts" else "WasteParts") + (v match { case "tiles" => "Tiles" ; case "creatures" => "Creatures" ; case _ => "Both" }))
        case ("nort-adset", "creatures", _) => Nil
        case _ => List(v)
    }

    // the sections a post lists, beside the Important ones
    def summarySections(meta : String) = if (meta == Lfg.nortStd.meta) List("Base game", "Warchief expansion", "Fame", "Undo") else if (isNort(meta)) List("Warchief expansion", "Fame", "Undo") else commandSections

    // the command's options: its name, description and the setup screen's section (Root's map and deck: its Important sections, "#0", "#1")
    def sections(k : Lfg.Kind) : List[(String, String, String)] =
        if (k == Lfg.nort) nortAdsetCommand
        else if (k == Lfg.nortStd) nortStdCommand
        else if (k == Lfg.coh) tacticsCommand
        else if (k == Lfg.arcs) arcsCommand
        else if (k == Lfg.arcsCampaign) arcsCampaignCommand
        else List(("ranked", "Ranked or unranked (ranked if not given)", rankingSection), ("map", "The map", "#0"), ("deck", "The deck", "#1"), ("clearings", "How the clearings' suits are set", "Clearings"), ("hirelings", "The hirelings", "Hirelings"),
            ("landmarks", "A landmark", "Landmarks"), ("insurgent_lock", "Whether the last insurgent is locked", "Insurgent Lock"))
    // the panel's sections: the hits and ambushes (the section whose name starts so), and the hirelings in their draft, when the
    // hirelings picked aren't none
    val hitsSection = "Hits and Ambushes"
    val hirelingDraft = List("Demoted Hirelings", "Staunch Hirelings")
    val noHirelings = "NoHirelings"

    // the map and the deck: the Important sections, each with the one that shares its choice (Fan Maps, Fan Decks)
    def mainSections(s : State) : List[List[Opt]] = {
        val shown = s.c.options.filter(s.shown)
        var main = List[List[Opt]]()
        shown.filter(_.important).map(_.group).distinct.map(g => shown.filter(_.group == g)).foreach { g =>
            val i = main.indexWhere(m => m.size + g.size <= 25 && m.exists(o => s.forcedOff(o.name).exists(x => g.exists(_.name == x))))
            if (i >= 0) main = main.updated(i, main(i) ++ g) else main :+= g
        }
        main
    }

    // THE PANEL, one page (asked for on 2026-11-20): what /root didn't set. The map, the deck, the clearings, the hirelings, the
    // landmarks and the insurgent lock are given with /root (else the site's defaults), so the panel has the hits and ambushes, the
    // factions in the draft (the first section of them: the official ones) and, with hirelings, the hirelings in their draft. The rest
    // (faction rules, fan factions...) keep the site's defaults.
    //
    // EVERY OPTION (asked for on 2026-11-28): after those, every other section the command doesn't set, in the setup screen's order,
    // a section of more than 25 options in several menus, on as many pages as it takes (Back and Next), so the panel offers every option
    // the setup screen does. Left out: the options the command sets (`covered`), the hirelings' and Turnlings' drafts with no hirelings,
    // and Northgard's Card edition, always the site's default (the owner, 2026-11-21)
    val panelSkip = Set("Card edition")
    // the sections not offered in another server's panel (Northgard's Dark Vaettir, the designers' unpublished content)
    val unpublishedSections = Set("Prototype content")
    val hirelingSections = hirelingDraft ++ List("Hirelings Clash", "Turnlings", "Demoted Turnlings", "Staunch Turnlings")

    // the options the command sets, by name
    def covered(k : Lfg.Kind) : Set[String] = commandOptions(k).flatMap { case (n, _, l) => l.flatMap { case (_, v) => translate(k, n, v) } }.toSet

    def menus(d : Draft) : List[Menu] = {
        val s = d.state
        val k = d.kind
        def listed(g : List[Opt]) = g.filter(o => !s.mandatory.contains(o.name) && (s.selected.contains(o.name) || s.enabled(o.name)))
        val shown = s.c.options.filter(s.shown)
        val set = covered(k)
        val hirelings = s.actual.exists(o => s.c.byName.get(o).exists(_.group == "Hirelings")) && !s.actual.contains(noHirelings)
        // (in another server, not the designers' unpublished prototype content: LfgGuests.away; 2026-12-18)
        val groups = shown.map(_.group).distinct.filter(g => !panelSkip.contains(g) && (hirelings || !hirelingSections.contains(g)) && !(LfgGuests.away && unpublishedSections.contains(g)))
        // first, the sections the panel always listed: Root's hits and ambushes, factions in the draft and the hirelings in their draft
        // (a live game's, /root-live's, is always the Live Game, which leaves the hits and ambushes nothing to pick: not listed)
        val hits = groups.find(_.startsWith(hitsSection)).filter(_ => !k.live)
        val pool = s.c.need.map(_._1).flatMap(p => shown.find(_.name.startsWith(p))).map(_.group)
        val first = panelSections(s.c.meta).getOrElse(hits.toList ++ pool.toList ++ hirelingDraft)
        def title(g : String) = if (hits.contains(g)) hitsSection else if (pool.contains(g)) "Factions in the draft" else g
        (first.filter(groups.contains) ++ groups.filterNot(first.contains)).filter(g => !k.live || !g.startsWith(hitsSection)).flatMap { g =>
            val parts = listed(shown.filter(o => o.group == g && !set.contains(o.name))).grouped(25).toList
            parts.zipWithIndex.map { case (oo, i) => Menu(title(g) + (if (parts.size > 1) " (" + (i + 1) + " of " + parts.size + ")" else ""), oo, oo.exists(_.toggle)) }
        }
    }

    // four menus on a page, or three with the row of Back and Next when there is more than one page
    def pages(d : Draft) : List[List[Menu]] = {
        val all = menus(d)
        if (all.size <= 4) List(all) else all.grouped(3).toList
    }

    def cut(s : String, n : Int) = if (s.length <= n) s else s.take(n - 1) + "…"

    // under an option not approved for ranked play, in the panel's menus
    def unrankedNote(o : Opt) = if (o.unranked) " · ⚠️ makes the game unranked" else ""

    // a menu: each option's name, value, whether it's shown as picked, emoji and a line under it ("" for none)
    def select(id : String, placeholder : String, min : Int, max : Int, options : List[(String, String, Boolean, String, String)]) =
        "{\"type\":1,\"components\":[{\"type\":3,\"custom_id\":" + Lfg.json(id) + ",\"placeholder\":" + Lfg.json(cut(placeholder, 150)) +
        ",\"min_values\":" + min + ",\"max_values\":" + max + ",\"options\":[" +
        options.map { case (label, value, on, emoji, line) => "{\"label\":" + Lfg.json(cut(label, 100)) + ",\"value\":" + Lfg.json(value) + ",\"default\":" + on + emoji +
            (if (line.isEmpty) "" else ",\"description\":" + Lfg.json(cut(line, 100))) + "}" }.mkString(",") + "]}]}"

    def button(label : String, style : Int, id : String, disabled : Boolean = false) =
        "{\"type\":2,\"style\":" + style + ",\"label\":" + Lfg.json(label) + ",\"custom_id\":" + Lfg.json(id) + ",\"disabled\":" + disabled + "}"

    // the panel as Discord shows it: the page's menus, Back, Next, Open the game and Cancel
    def panel(d : Draft) : String = {
        val s = d.state
        val pp = pages(d)
        val page = d.page.max(0).min(pp.size - 1)
        val menus = pp(page)
        val k = "lfgs:" + d.id + ":"

        def picked(o : Opt) = s.selected.contains(o.name)
        // each option named with its section in a menu of one pick (the closed menu shows only the pick) and in the menu of several
        // sections; a menu of several shows no picks when closed (each would take a line), only a count or the picks' names, and
        // under each option whether it's picked, a pick changing it
        val rows = menus.zipWithIndex.map { case (m, i) =>
            val id = k + "m:" + page + ":" + i
            m.kind match {
                case "choices" =>
                    val now = m.options.filter(picked).map(o => o.group + ": " + o.label).mkString(" · ")
                    select(id, if (now.isEmpty) m.group else now, 0, m.options.size,
                        m.options.map(o => (o.group + ": " + o.label, o.name, false, emojiField(o.name), (if (picked(o)) "✅ Picked" else "Pick to switch to this") + unrankedNote(o))))
                case _ if m.many =>
                    val on = m.options.count(picked)
                    select(id, m.group + ": " + on + " of " + m.options.size + " · pick to change", 0, m.options.size,
                        m.options.map(o => (o.label, o.name, false, emojiField(o.name), (if (picked(o)) "✅ Picked · pick to take it out" else "Not picked · pick to add it") + unrankedNote(o))))
                case _ =>
                    select(id, m.group, 1, 1, m.options.map(o => (m.group + ": " + o.label, o.name, picked(o), emojiField(o.name), unrankedNote(o).stripPrefix(" · "))))
            }
        }

        val paging = if (pp.size <= 1) Nil else List("{\"type\":1,\"components\":[" + List(
            button("◀ Back", 2, k + "back", page == 0), button("Page " + (page + 1) + " of " + pp.size, 2, k + "page", true),
            button("Next ▶", 2, k + "next", page == pp.size - 1)).mkString(",") + "]}")

        val buttons = "{\"type\":1,\"components\":[" + List(
            button("−", 2, k + "fewer", !s.c.players.exists(_ < d.n)), button(d.n + " players", 2, k + "count", true), button("+", 2, k + "more", !s.c.players.exists(_ > d.n)),
            button("Open the game", 3, k + "open"), button("Cancel", 4, k + "cancel")).mkString(",") + "]}"

        val kind = d.kind
        val more = if (pp.size > 1) " (every option is here: **Next ▶** for the other pages)" else ""
        val text = emojiText(kind.emoji) + "**" + kind.label + ": " + d.title + "**, " + d.n + " players\n" +
            rankingLine(s.c, s.actual) +
            paceLine(s.c, s.actual) +
            d.start.map(StartTime.line).getOrElse("") +
            (if (d.invited.isEmpty) "" else "✉️ Invite-only: " + d.invited.map(Lfg.mention).mkString(", ") + " (pinged instead of the role)\n") +
            (if (d.inviteRole.isEmpty) "" else "📣 Invited role: <@&" + d.inviteRole + "> (pinged instead of the Root role; only its members can join)\n") +
            summary(s.c, d.picked, s.actual) +
            arcsCourtLine(kind.meta, s.actual) +
            (if (d.note.nonEmpty) "**" + d.note + "**\n" else "") +
            (if (isTactics(kind.meta))
            "Ranked or unranked, the map, the game length and the rules are as given with /" + kind.command + " (or the site's defaults). Pick the Commanders, the Lost Brigades, the 3rd printing's additions and the map options" + more +
            ", then press **Open the game** to post it here for players to join; each player picks a faction on Join. Only you see this."
            else if (kind == Lfg.arcs)
            "The base game. Ranked or unranked, the setup card, the Reach Politics and the Reach Feature are as given with /" + kind.command + " (or the site's defaults; type /" + kind.command + " mode:Campaign for the Blighted Reach). " +
            "Pick Leaders and Lore, the Beyond the Reach content and the rest" + more + ", then press **Open the game** to post it here for players to join; each player picks a color on Join. Only you see this."
            else if (kind == Lfg.arcsCampaign)
            "The Blighted Reach campaign, 3 or 4 players. Ranked or unranked and the campaign cards are as given with /" + kind.command + " (or the site's defaults: updated cards). Pick Full Campaign or No Fate under Setup. " +
            "Pick the rest" + more + ", then press **Open the game** to post it here for players to join; each player picks a color on Join. Only you see this."
            else if (isNort(kind.meta))
            "Ranked or unranked, the game length, victory conditions, " + (if (kind.clans) "Creatures, " else "") + "Wilderness and Wastelands parts, warchiefs, " + (if (kind.clans) "central tile, " else "") + "fame and undo are as given with /" + kind.command + " (or the site's defaults). " +
            "Pick " + (if (kind.clans) "" else "Wilderness or Wastelands, ") + "the Uncharted Horizons modules, the Development cards, any fan content and the rest" + more + ", then press **Open the game** to post it here for players to join. Only you see this."
            else
            "Ranked or unranked, the map, deck, clearings, hirelings, landmarks and insurgent lock are as given with /" + kind.command + " (or the site's defaults). Pick " + (if (kind.live) "" else "the hits and ambushes, ") + "the factions in the draft" +
            (if (menus.exists(m => hirelingDraft.contains(m.group))) ", the hirelings in their draft" else "") +
            " and the rest" + more + ", then press **Open the game** to post it here for players to join. Only you see this.")

        "{\"content\":" + Lfg.json(cut(text, 1990)) + ",\"flags\":64,\"components\":[" + (rows ++ paging :+ buttons).mkString(",") + "],\"allowed_mentions\":{\"parse\":[]}}"
    }

    def reply(kind : Int, data : String) = "{\"type\":" + kind + ",\"data\":" + data + "}"

    // /root: a new panel, or nothing without a catalog (the plain post then, as before the panel)
    // picks: the options given with the command (map, deck...), picked over the defaults as if tapped on the panel
    // (/root-live's always picks Live Game, with or without a start time; 2026-12-03)
    def open(k : Lfg.Kind, uid : String, name : String, n : Int, title : String, given : List[String] = Nil, start : Option[Long] = None, invited : List[String] = Nil, inviteRole : String = "") : Option[String] = catalog(k.meta).map { c =>
        val picks = given ++ (if (k.live && c.byName.contains(live) && !given.contains(live)) List(live) else Nil)
        val asked = if (c.players.contains(n)) n else c.players.find(_ >= n).getOrElse(c.players.last)
        // a pick offered only for some player counts (a free-for-all map) takes the nearest of them (2026-11-28)
        val fit = c.players.filter(m => picks.flatMap(c.byName.get).forall(o => o.ns.isEmpty || o.ns.contains(m)))
        val players = if (fit.isEmpty || fit.contains(asked)) asked else fit.minBy(m => (m - asked).abs)
        var state = State.defaults(c, players)
        picks.foreach(o => if (!state.selected.contains(o) && state.enabled(o)) state = state.click(o))
        val d = Draft(Tournament.newSecret(10), uid, name, players, title, state, 0, chosen = picks.filter(state.selected.contains).distinct, start = start, invited = invited, command = k.command, inviteRole = inviteRole)
        drafts.put(d.id, d)
        reply(4, panel(d))
    }

    // THE COMMAND'S OPTIONS (asked for on 2026-11-20): /root map, deck, clearings, hirelings and landmarks, their choices the panel's
    // (the catalog's, for four players), registered with the command (Lfg.register, again when the catalog changes)
    // (Northgard's: the choices of its sections that are always listed, so a victory card waits for the panel)
    // (Company of Heroes': for every player count, as a free-for-all map takes three or five; 2026-11-28)
    def commandOptions(k : Lfg.Kind) : List[(String, String, List[(String, String)])] = catalog(k.meta).toList.flatMap { c =>
        val s = State.defaults(c, 4)
        val main = mainSections(s)
        val states = if (isTactics(k.meta) || isArcs(k.meta)) c.players.map(State.defaults(c, _)) else List(s)
        val shown = c.options.filter(o => states.exists(x => x.shown(o) && !x.mandatory.contains(o.name)))
        def section(g : String) = if (g.startsWith("#")) main.lift(g.drop(1).toInt).getOrElse(Nil) else shown.filter(o => g.split('|').contains(o.group)).filter(o => !isNort(k.meta) || !o.cond)
        // a label two player counts share (Arcs' Mix Up 1 for two, four and five) names its counts, as a command's choices must differ
        def named(l : List[Opt]) = { val dup = l.groupBy(_.label).filter(_._2.size > 1).keySet ; l.map(o => (if (dup(o.label) && o.ns.nonEmpty) o.label + " (" + o.ns.toList.sorted.mkString(", ") + " players)" else o.label, o.name)) }
        sections(k).map { case (n, d, g) => (n, d, if (g.startsWith("@")) parts.getOrElse(g, Nil) else named(section(g).take(25))) }.filter(_._3.nonEmpty)
    }

    // the options for another player count: a one-pick section whose pick isn't offered for it (Company of Heroes' free-for-all map,
    // a 2-panel map for six) gets that count's default for the section, if any (2026-11-28)
    def recount(c : Catalog, n : Int, old : State) : State = {
        var s = State.of(c, n, old.selected)
        // one choice: the same section, or one whose picks turn each other off (Company of Heroes' Map sections, Root's Map and Fan Maps)
        def together(a : String, b : String) = c.byName.get(a).map(_.group) == c.byName.get(b).map(_.group) || c.off.getOrElse(a, Nil).contains(b) || c.off.getOrElse(b, Nil).contains(a)
        old.selected.filterNot(s.selected.contains).filter(o => c.byName.get(o).exists(!_.toggle)).foreach { x =>
            if (!s.selected.exists(together(x, _)))
                c.defaults.getOrElse(n, Nil).find(o => together(x, o) && s.all.contains(o) && s.enabled(o)).foreach(o => s = s.click(o))
        }
        s
    }

    // a menu picked or a button pressed on a panel
    def press(uid : String, custom : String, values : List[String], app : String, token : String) : String = {
        val parts = custom.split(':').toList
        val d = Option(drafts.get(parts.lift(1).getOrElse(""))).getOrElse(return Lfg.privately("This setup was lost (the server restarted): type " + Lfg.commands + " again."))
        if (d.host != uid)
            return Lfg.privately("Only the host can change this game's options.")
        val c = d.state.c
        def show(x : Draft) = { drafts.put(x.id, x) ; reply(7, panel(x)) }

        parts.drop(2) match {
            case ("fewer" | "more") :: Nil =>
                val n = (if (parts(2) == "fewer") c.players.filter(_ < d.n).lastOption else c.players.find(_ > d.n)).getOrElse(d.n)
                show(d.copy(n = n, state = recount(c, n, d.state), note = "", page = 0))
            case "players" :: Nil =>
                val n = values.headOption.flatMap(_.toIntOption).filter(c.players.contains).getOrElse(d.n)
                show(d.copy(n = n, state = recount(c, n, d.state), note = "", page = 0))
            case "preset" :: Nil =>
                val l = c.presets.getOrElse(d.n, Nil)
                values.headOption.flatMap(_.toIntOption).flatMap(l.lift) match {
                    case Some((t, oo)) => show(d.copy(state = State.of(c, d.n, oo), note = t + ": set"))
                    case None => show(d)
                }
            case "m" :: p :: i :: Nil =>
                pages(d).lift(p.toIntOption.getOrElse(-1)).flatMap(_.lift(i.toIntOption.getOrElse(-1))) match {
                    case None => show(d.copy(note = ""))
                    case Some(m) if m.kind == "options" || m.kind == "choices" =>
                        val offered = m.options.map(_.name)
                        var s = d.state
                        // as if each were tapped on the setup screen: a menu of several changes each one picked (in or out), a menu
                        // of one picks it
                        values.filter(offered.contains).foreach { o =>
                            if (s.selected.contains(o)) { if (m.many && s.toggle(o)) s = s.click(o) }
                            else if (s.enabled(o)) s = s.click(o)
                        }
                        show(d.copy(state = s, note = "", chosen = (d.chosen ++ values.filter(offered.contains)).distinct))
                    case Some(_) => show(d.copy(note = ""))
                }
            case "back" :: Nil => show(d.copy(page = (d.page - 1).max(0), note = ""))
            case "next" :: Nil => show(d.copy(page = (d.page + 1).min(pages(d).size - 1), note = ""))
            case "cancel" :: Nil =>
                drafts.remove(d.id)
                reply(7, "{\"content\":\"Cancelled: nothing was posted.\",\"components\":[],\"flags\":64}")
            case "open" :: Nil =>
                val missing = c.need.map { case (prefix, k) => (d.n + k) - d.state.actual.count(_.startsWith(prefix)) }.filter(_ > 0)
                missing match {
                    case Some(x) => show(d.copy(note = "Pick " + x + " more " + (if (x == 1) "faction" else "factions") + " for the draft: at least one for each player."))
                    case None =>
                        drafts.remove(d.id)
                        Lfg.posted(d, app, token)
                        reply(7, "{\"content\":" + Lfg.json("**" + d.title + "** is posted below. The game starts by itself when all " + d.n + " seats are taken.") + ",\"components\":[],\"flags\":64}")
                }
            case _ => show(d)
        }
    }
}
