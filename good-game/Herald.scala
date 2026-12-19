package hrf.gg

// THE HERALD'S WAR REPORTS (2026-12-09, asked for: "do you think there is something in arcs like the propaganda war in coh? i think it
// would be cool to give space reports of successful raids, powerful intercepts, and unlucky skirmishes"; the owner picked the Herald,
// the campaign Fate, as the voice): Arcs' counterpart of Company of Heroes' Propaganda War (Casualties.scala). Each notable battle, each
// city destroyed (and the outrage it provokes) and each world broken by the Planet Breaker (or the Planet-Eater) in an online Arcs game,
// base game or campaign, gets a news report in the game's thread, posted through the game's own turns webhook (arcs-turns, the
// Quartermaster; none set, nothing posted) under its own name and picture, "The Herald" (arcs-herald.png by
// haunt-roll-fail/tools/webhook-avatars.py herald), for every game, troll role or not.
//
// Where it comes from: the clients' jests (arcs/online.scala, WarReports: "herald", "razed", "vault" and "broke"), numbered with the Agitator's,
// which Heckler.jests takes once each and hands here, so only the server posts, once for each event, and a reload or replay posts
// nothing old.
//
// What is reported (the owner, 2026-12-09): a battle only when it is notable:
//   a big raid        2 or more resources, trophies or captives taken, or a court card
//   an intercept      3 or more hits to the attacker from intercepts
//   a fleet wiped out the defender's (or the attacker's) ships all destroyed, two or more (one lost ship is no news: in bot games
//                     that alone was 4 or 5 posts a game)
//   a bad day         the attacker took more damage than the defender
//   a whiff           3 or more skirmish dice and no hits
// a city destroyed (always) and a broken world (always).
//
// The GIFs (Star Wars, Star Trek and other space clips, as the owner asked; hosted by GIPHY, each looked at frame by frame and fetched
// when added): always on a broken world (the Death Star destroying Alderaan first, as the owner asked), a destroyed city, a fleet wiped
// out, and a battle where the attacker took more damage than the defender (the owner: "always do a gif" then); else one time in three.
object Herald {
    val name = "The Herald"
    val avatar = "lfg/webhooks/arcs-herald.png"
    lazy val voice = Heckler.Voice(name, avatar, Map())

    def giphy(id : String) = "https://media.giphy.com/media/" + id + "/giphy.gif"

    // a world broken: the Death Star (the owner's ask: "the death star destroying a planet")
    val brokeGifs = List(
        "3K0D1Dkqh9MOmLSjzW",   // the Death Star's superlaser, then Alderaan exploding
        "CnSegjrsgP4UU",        // the superlaser charging and firing
        "l2JJOhaiTmwJSYaVG").map(giphy) // the superlaser's beams meeting and firing

    // the rest are "newsreel" footage only, never a character's reaction (owner, 2026-12-09: "ships blowing up, troopers occupying a
    // planet, raiding ships escaping"), as the Agitator brings the commentary; each picked by looking at its frames

    // a city destroyed: troopers occupying, the city burning
    val cityGifs = List(
        "3owzW399gF7wMJzIS4",   // Rogue One: an AT-ACT blown up on Scarif
        "MmClvr7TEPJBcBoDeh",   // Obi-Wan Kenobi: stormtroopers marching into a city
        "xT9DPjxbmTf6sKlcBy",   // Hoth: AT-ATs advancing, the troops falling back
        "xT9DPvQWlW7pMZM97q",   // stormtroopers in a dropship, about to land
        "3owzVZyirFd37hXelq",   // a hangar exploding
        "WNJ07VS03AnrAnNgLY").map(giphy) // the Enterprise wrecked and burning on a planet

    // a fleet wiped out: ships blowing up
    val fleetGifs = List(
        "o2tupc9bzQTUA",        // the second Death Star exploding, the Falcon outrunning the blast
        "EPPvrXLVm6Axy",        // Luke's shot, the Death Star going up
        "xT9DPhQB7LrB7B0uKQ",   // TIE fighters shot to pieces
        "3ohc13a7TFfD8pNar6",   // the Raddus jumping to hyperspace through the First Order fleet
        "3o7abpY5MuMIXO0WOY").map(giphy) // a walker blown apart in its hangar

    // a big raid: raiding ships escaping
    val raidGifs = List(
        "HjeIqm3MxURFK",        // the Falcon jumping to lightspeed
        "93lAsxsekFNIMYegSC",   // the Falcon skimming low and away
        "3ornjHyjf1FiUneGGI",   // a ship jumping to hyperspace, stars streaking
        "xTiTnhFwjZHC8Ynrzi").map(giphy) // the Falcon racing out through a burning wreck

    // an intercept: the fleet waiting for them
    val interceptGifs = List(
        "3og0IMJB8MH9PJrPk4",   // A New Hope's opening: the Star Destroyer catching the Tantive IV
        "3owzW69izuJ8pgIqDC",   // a Star Destroyer dropping out of hyperspace
        "3owzW8tK8KwNLxNymY",   // the Rebel fleet flying into the trap at Endor
        "3ofSBwGgrJLyfmW8xO").map(giphy) // clone troopers firing down a corridor

    // the attacker had a bad day, or whiffed: their own ships blowing up
    val badGifs = List(
        "3ornk0VxaFYZfGk9Hi",   // an X-wing shot down in a fireball
        "vN66E9GroHigvwwsQd",   // a Star Trek bridge blowing up around its crew
        "xUPGGt1XHcJxUssfBK",   // a blast through a starship's viewscreen
        "WNJ07VS03AnrAnNgLY").map(giphy) // the Enterprise wrecked and burning on a planet

    val pools = Map("broke" -> brokeGifs, "city" -> cityGifs, "fleet" -> fleetGifs, "raid" -> raidGifs, "intercept" -> interceptGifs, "bad" -> badGifs)

    def pick[T](l : List[T]) : T = l(scala.util.Random.nextInt(l.size))

    // the Death Star destroying Alderaan for a broken world, most times
    def gif(kind : String, always : Boolean) : String =
        if (always || scala.util.Random.nextInt(3) == 0)
            Heckler.embed(if (kind == "broke" && scala.util.Random.nextInt(3) > 0) brokeGifs.head else pick(pools(kind)))
        else ""

    // the colors, as the jests name them (a seat is its short, "R"; Lfg.arcsPicks)
    // (2026-12-19, Garrett: "use the colored agents instead of the circles, and name the leader or the Fate instead of the color", and
    // name the players, "@Poog, whatever his leader is, raids @GG", as a report seen a few turns later needs the context: the clients
    // send each player as "<color>:<leader or Fate>", TurnReasons.side, and the server adds the seat's Discord mention, else its name;
    // older clients send the color alone)
    def side(s : String, named : String = "", who : String => String = _ => "") : String = {
        val (color, leader) = named.split(":", 2).toList match {
            case c :: n :: _ if n.replace('_', ' ').trim.nonEmpty => (c, Some(n.replace('_', ' ').trim))
            case _ => (s, None)
        }
        Lfg.arcsPicks.sides.find(x => x.value == color || x.label.equalsIgnoreCase(color)) match {
            case Some(x) =>
                val agent = Some(Lfg.lib("arcs", "figure", x.value.toLowerCase + "-agent")).filter(_.nonEmpty).getOrElse(x.emoji)
                val player = who(x.value)
                agent + " **" + leader.getOrElse(x.label) + "**" + (if (player.nonEmpty) " (" + player + ")" else "")
            case None => color match {
                case "Free" => "the **Free States**"
                case "Empire" => "the **Empire**"
                case "Blights" => "the **Blight**"
                case "" => "someone"
                case x => "**" + x + "**"
            }
        }
    }

    // a side's words alone, for a shouted headline ("BAD DAY FOR FUEL DRINKER"): no emoji, mention or bold, as an emoji's or mention's
    // code can't be upper-cased
    def plain(s : String) = s.replaceAll("<[^>]*>", "").replaceAll("\\([^)]*\\)", "").replace("**", "").replaceAll("[^\\p{L}\\p{N} '-]", "").trim

    // a seat's player: their Discord mention (shown, never pinged: a voice's words are behind its button, or go out with no mentions
    // allowed), else the name they play under
    def player(lobby : TurnPings.Lobby)(seat : String) : String = {
        val users = lobby.lines.map(_.split(' ').toList).collect { case "user" :: f :: u :: _ => f -> u }.toMap
        users.get(seat).map(u => TurnPings.mentionOf(u).map(Lfg.mention).getOrElse(TurnPings.nameOf(lobby, u))).filter(n => n.nonEmpty && n != "an open seat").getOrElse("")
    }

    // what a raid took, from the clients' list (arcs/online.scala: res:<Resource>, card:<court card>, trophy:<figure>, captive:<figure>),
    // each with its icon: "2 <fuel> Fuel, the court card **Mass Uprising** and a <ship> Red ship as a trophy"
    def lootOf(list : String) : String = {
        val items = list.split('+').toList.map(_.replace('_', ' ').trim).filter(_.nonEmpty)
        def figure(f : String) = {
            val parts = f.split('-').toList
            val color = parts.headOption.flatMap(c => Lfg.arcsPicks.sides.find(_.value.equalsIgnoreCase(c))).map(_.label + " ").getOrElse("")
            Some(Lfg.lib("arcs", "figure", f)).filter(_.nonEmpty).map(_ + " ").getOrElse("") + "a " + color + parts.lastOption.getOrElse(f)
        }
        val res = items.collect { case r if r.startsWith("res:") => r.drop(4) }.groupBy(identity).toList.sortBy(_._1).map { case (r, l) =>
            l.size + " " + Some(Lfg.lib("arcs", "icon", r.toLowerCase)).filter(_.nonEmpty).map(_ + " ").getOrElse("") + r }
        val cards = items.collect { case c if c.startsWith("card:") => "the court card **" + c.drop(5) + "**" }
        val trophies = items.collect { case t if t.startsWith("trophy:") => figure(t.drop(7)) + " as a trophy" }
        val captives = items.collect { case t if t.startsWith("captive:") => figure(t.drop(8)) + " as a captive" }
        val all = res ++ cards ++ trophies ++ captives
        if (all.size <= 1) all.mkString else all.init.mkString(", ") + " and " + all.last
    }

    def text(s : String) = s.replace('_', ' ').trim

    // "the Free States's" is "the Free States'", and "the" starting a sentence is "The"
    def tidy(s : String) = s.replace("States**'s", "States**'").replace(". the ", ". The ").replace("** the ", "** The ").replace("!** the ", "!** The ")

    def plural(n : Int, one : String, many : String) = n + " " + (if (n == 1) one else many)

    val lines = Map(
        "raid" -> List(
            "📡 **BREAKING from {where}:** {a} raided {d} and made off with {loot}. {d}'s insurers have stopped answering calls.",
            "📡 **CRIME WAVE IN THE REACH.** {a}'s raiders hit {d} at {where}: {loot} gone. Local authorities are 'looking into it'.",
            "📡 **The Herald reports:** {a} came to {where} to talk to {d}. They left with {loot}. The talks went well, for {a}.",
            "📡 **HEIST AT {WHERE}!** {a} looted {loot} from {d}. Witnesses describe the getaway as 'rude'."),
        "intercept" -> List(
            "📡 **AMBUSH AT {WHERE}!** {a} flew in and {d}'s interceptors were waiting: {hits} to the attackers. Analysts call it 'a learning experience'.",
            "📡 **The Herald reports:** {a} attacked {d} at {where} and ran into a wall of fire, {hits}. {d}'s gunners are buying the drinks.",
            "📡 **IT WAS A TRAP.** {a}'s fleet at {where} took {hits} from {d}'s intercepts. The admiralty is drafting a statement."),
        "fleet" -> List(
            "📡 **FLEET LOST AT {WHERE}!** {d}'s ships there are gone, every one, at {a}'s hands. Debris is expected to clear by next chapter.",
            "📡 **The Herald reports:** {a} wiped {d}'s fleet out of {where}. The scrap merchants are already on their way.",
            "📡 **SILENCE OVER {WHERE}.** Not one of {d}'s ships answers the hail. {a} has the system now."),
        "fleetA" -> List(
            "📡 **DISASTER AT {WHERE}!** {a} attacked {d}, and not one of {a}'s ships came home. Bold. Doomed, but bold.",
            "📡 **The Herald reports:** {a}'s whole fleet at {where} was lost against {d}. The recruiting posters are being reprinted."),
        "bad" -> List(
            "📡 **The Herald reports:** {a} attacked {d} at {where}, took {own} and dealt {dealt}. That is not how attacking works.",
            "📡 **OWN GOAL AT {WHERE}.** {a} went after {d} and came off worse: {own} taken, {dealt} dealt. {d} sends thanks.",
            "📡 **BAD DAY FOR {A}.** The assault on {d} at {where} cost {a} {own}, for {dealt} in return. The fleet's chaplain is busy."),
        "whiff" -> List(
            "📡 **The Herald reports:** {a} rolled {dice} at {d} in {where}. Zero hits. {a}'s gunners are being sent back to the academy.",
            "📡 **SKIRMISH AT {WHERE}: NO CASUALTIES.** {a} fired {dice} at {d} and hit nothing but vacuum.",
            "📡 **MISSED, MISSED, MISSED.** {a}'s {dice} at {where} found only empty space. {d} didn't even raise shields."),
        "razed" -> List(
            "📡 **OUTRAGE!** {a} has destroyed {d}'s city at {where}, and the Reach is furious{about}. Protests expected in every port.",
            "📡 **CITY FALLS AT {WHERE}!** {a} reduced {d}'s city to rubble. The outrage{about} will be remembered.",
            "📡 **The Herald reports:** {d}'s city at {where} is no more. {a} did it, and the whole Reach saw{about}."),
        "vault" -> List(
            "📡 **VAULT COLLAPSES AT {WHERE}!** {a} dug for an artifact and brought the whole Vault down. The Reach is outraged{about}.",
            "📡 **The Herald reports:** the Vault at {where} lies in ruins, and {a} is holding the shovel. Outrage{about} is spreading.",
            "📡 **TREASURE HUNT ENDS IN RUBBLE.** {a} unearthed a relic at {where} and buried the Vault doing it. The outrage{about} is only starting."),
        "broke" -> List(
            "📡 **A WORLD IS BROKEN.** {a} has shattered {where}. There is no {where} any more.",
            "📡 **THE END OF {WHERE}.** {a} fired, and the world broke apart. The Herald speaks the prophecy, and it comes to pass.",
            "📡 **The Herald reports:** {where} has been destroyed by {a}. The survivors, if any, are advised to evacuate. Somewhere else."))

    // the report for one event, if worth one: (text, gif, the Agitator's jests it covers: ("fleet", "city" or "outrage", the victim, the
    // system, or for an outrage its resource))
    def reportOf(tag : String, seat : String, rest : List[String], who : String => String = _ => "") : Option[(String, String, List[(String, String, String)])] = {
        val fields = rest.lift(1).getOrElse("").split('#').toList
        def n(i : Int) = fields.lift(i).flatMap(_.toIntOption).getOrElse(0)
        val where = text(fields.headOption.getOrElse(""))
        def fill(l : String, a : String, d : String, extra : Map[String, String] = Map()) =
            tidy((extra + ("{a}" -> a) + ("{A}" -> plain(a).toUpperCase) + ("{d}" -> d) + ("{where}" -> where) + ("{WHERE}" -> where.toUpperCase)).foldLeft(l) { case (s, (k, v)) => s.replace(k, v) })
        tag match {
            case "herald" =>
                // system, defender, skirmish dice, their hits, assault, raid dice, own damage, intercept hits, hits dealt, bombardment,
                // keys, attacker's ships, defender's ships, attacker's ships lost, defender's ships lost, loot, court cards
                // (since 2026-12-19 also the attacker and the defender with their leaders or Fates, and what was taken)
                // (the headline names them by their agent and leader, the line under it adds their players, once each)
                val a = side(seat, fields.lift(17).getOrElse(""))
                val d = side(fields.lift(1).getOrElse(""), fields.lift(18).getOrElse(""))
                val aFull = side(seat, fields.lift(17).getOrElse(""), who)
                val dFull = side(fields.lift(1).getOrElse(""), fields.lift(18).getOrElse(""), who)
                val (sk, skh, as, ra, own, ic, dealt, bomb) = (n(2), n(3), n(4), n(5), n(6), n(7), n(8), n(9))
                val (shipsA, shipsD, lostA, lostD, loot, cards) = (n(11), n(12), n(13), n(14), n(15), n(16))
                val taken = own + ic
                val given = dealt + bomb
                val lootText = Some(lootOf(fields.lift(19).getOrElse(""))).filter(_.nonEmpty).getOrElse(
                    (List(loot).filter(_ > 0).map(plural(_, "prize", "prizes")) ++ List(cards).filter(_ > 0).map(plural(_, "court card", "court cards"))).mkString(" and "))
                // the battle in a line under the headline, for a reader who comes to it turns later (2026-12-19, Garrett): who attacked whom
                // where, the dice, the hits each way, the ships lost and what was taken
                def die(kind : String, k : Int) = if (k > 0) Some(k + " " + Some(Lfg.lib("arcs", "icon", kind + "-die")).filter(_.nonEmpty).map(_ + " ").getOrElse("") + kind) else None
                val dice = List(die("skirmish", sk), die("assault", as), die("raid", ra)).flatten
                val outcome = List(
                    Some(plural(given, "hit", "hits") + " dealt"),
                    Some(plural(taken, "hit", "hits") + " taken").filter(_ => taken > 0),
                    Some(plural(lostD, "ship", "ships") + " of the defender's destroyed").filter(_ => lostD > 0),
                    Some(plural(lostA, "ship", "ships") + " of the attacker's destroyed").filter(_ => lostA > 0),
                    Some("took " + lootText).filter(_ => lootText.nonEmpty)).flatten
                val summary = "\n\n⚔️ " + aFull + " attacked " + dFull + " at **" + where + "**" + (if (dice.nonEmpty) " rolling " + dice.mkString(", ") else "") + ": " + outcome.mkString(", ") + "."
                val extra = Map("{loot}" -> lootText, "{hits}" -> plural(ic, "hit", "hits"), "{own}" -> plural(taken, "hit", "hits"), "{dealt}" -> plural(given, "hit", "hits"), "{dice}" -> plural(sk, "skirmish die", "skirmish dice"))
                // the most dramatic first
                val kind =
                    if (shipsD >= 2 && lostD >= shipsD) Some("fleet")
                    else if (shipsA >= 2 && lostA >= shipsA) Some("fleetA")
                    else if (loot >= 2 || cards >= 1) Some("raid")
                    else if (ic >= 3) Some("intercept")
                    else if (taken > given) Some("bad")
                    else if (sk >= 3 && skh == 0) Some("whiff")
                    else None
                // the owner: always a GIF when the attacker took more damage than the defender
                val sys = Herald.system(fields.headOption.getOrElse(""))
                val covers = kind.collect { case "fleet" => ("fleet", fields.lift(1).getOrElse(""), sys) ; case "fleetA" => ("fleet", seat, sys) }
                kind.map(k => (fill(pick(lines(k)), a, d, extra) + summary, gif(if (k == "fleetA" || k == "whiff") "bad" else k, k == "fleet" || k == "fleetA" || taken > given), covers.toList))
            case "razed" =>
                val res = fields.lift(2).getOrElse("").split('-').toList.filter(_.nonEmpty)
                val about = if (res.isEmpty) "" else " about " + res.mkString(" and ")
                // the attacker's outrage it provoked is in the report too, so the Agitator comments on it (2026-12-10)
                val line = "\n\n🏙️ " + side(seat, fields.lift(3).getOrElse(""), who) + " destroyed the city of " + side(fields.lift(1).getOrElse(""), fields.lift(4).getOrElse(""), who) + " at **" + where + "**" +
                    (if (res.isEmpty) "" else ", provoking outrage over " + res.map(r => Some(Lfg.lib("arcs", "icon", r.toLowerCase + "-outrage")).filter(_.nonEmpty).map(_ + " ").getOrElse("") + r).mkString(" and ")) + "."
                Some((fill(pick(lines("razed")), side(seat, fields.lift(3).getOrElse("")), side(fields.lift(1).getOrElse(""), fields.lift(4).getOrElse("")), Map("{about}" -> about)) + line, gif("city", true),
                    ("city", fields.lift(1).getOrElse(""), Herald.system(fields.headOption.getOrElse(""))) :: res.map(r => ("outrage", seat, r))))
            case "vault" =>
                // a Vault destroyed unearthing it (Lost Vaults): the system, the planet's resources; the outrage is the digger's
                val res = fields.lift(1).getOrElse("").split('-').toList.filter(_.nonEmpty)
                val about = if (res.isEmpty) "" else " about " + res.mkString(" and ")
                val line = "\n\n⛏️ " + side(seat, fields.lift(2).getOrElse(""), who) + " brought down the Vault at **" + where + "**."
                Some((fill(pick(lines("vault")), side(seat, fields.lift(2).getOrElse("")), "", Map("{about}" -> about)) + line, gif("city", true), res.map(r => ("outrage", seat, r))))
            case "broke" =>
                val a = if (seat == "~") "the **Planet-Eater**" else side(seat, fields.lift(1).getOrElse(""))
                val line = if (seat == "~") "" else "\n\n💥 " + side(seat, fields.lift(1).getOrElse(""), who) + " broke **" + where + "**."
                Some((fill(pick(lines("broke")), a, "") + line, gif("broke", true), Nil))
            case _ => None
        }
    }

    // a system as the jests write it ("Arrow_4"), to match the Herald's events with the Agitator's
    def system(s : String) : String = s.replace('_', ' ').trim

    // the new events of one turn report ("<tag>" :: "<seat>" :: rest, as Heckler.jests parses them), at most 4 posts a report; gives the
    // Agitator's jests the posts covered (("fleet" or "city", the victim, the system)), so the Agitator comments on the report instead of
    // reporting the same thing again (owner, 2026-12-09)
    def report(game : String, lobby : TurnPings.Lobby, events : List[List[String]]) : Set[(String, String, String)] = try {
        if ((lobby.meta == "arcs" || lobby.meta == "arcs-br") && TurnPings.webhookFor(lobby.meta, game).nonEmpty) {
            val posts = events.flatMap {
                case tag :: seat :: rest => reportOf(tag, seat, rest, player(lobby))
                case _ => None
            }.take(4)
            posts.foreach { case (body, gif, _) => TurnPings.post(game, lobby, body, Nil, Heckler.persona(voice) + gif) }
            posts.flatMap(_._3).toSet
        }
        else Set()
    }
    catch {
        case e : Exception => println("Herald: " + e) ; Set()
    }
}
