package hrf.gg

import slick.jdbc.HsqldbProfile.api._

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path, Paths}

// DISCORD LFG GAMES (asked for on 2026-11-20): Root games set up from a looking-for-group post on Discord, so nobody has to hand out
// seat links. In the LFG channel, /root (players 2 to 6, a title if wanted) has the Discord bot (DiscordBot.scala) post the game with
// Join, Leave, Start and Cancel buttons. When its seats fill, or when its host presses Start with two players or more, the server
// creates the game itself, as the tournament's games are made (Tournament.create): an Advanced Setup game (root-adset) with the
// options the site gives a new game by default, as the latest client to open Play Online sent them (POST /lfg/template, kept in
// turns/lfg-template.tsv: meta, version, options), its map drawn as the client draws it (startOptions). The post then has a Get my
// link button: each player gets their own seat link in a reply only they see. The game gets its post in the turns channel as any
// online game (TurnPings.lobbyWritten), and its players are pinged there on their turns by the Discord user IDs they joined with,
// unless they turned turn pings off for the ranking name they play under.
//
// NORTHGARD (2026-11-21, the same for Northgard): /northgard posts a Northgard: Adset game (nort-adset, the clan draft, as Root's
// Advanced Setup drafts the factions), pinging the ng-lfg role; its setup panel and the command's options are Northgard's (Kind,
// LfgSetup.scala), and its game gets its post and turn pings in the Northgard turns channel (TurnPings.webhookFor). Each game is
// a Kind: its meta, the command, the role; a post keeps its meta (a ninth field of its open row; none, an older post, Root's).
//
// PINCER AND COMPANY OF HEROES (2026-11-27): /pincer and /coh, pinging pincer-lfg and coh-lfg, their posts and pings in their own
// turns channels. Their players pick a side on Join, as Northgard's pick a clan (Picks: Pincer's colors, Company of Heroes' factions);
// Pincer has no options and so no panel. CYCLADES (2026-11-27, the same): /cyclades, 2 to 5, its players picking a color, pinging the
// cyclades role (or cyclades-lfg); no options, no panel. A game whose sides can't play together (Company of Heroes' teams) isn't created (Picks.check).
//
// Discord sends the slash command and the button presses to POST /discord/interactions, signed with the application's public key
// (HRF_DISCORD_PUBLIC_KEY, or the file discord-public-key, set by the tournament change "lfg-key <key>"); /root is registered in
// the Discord server (DiscordBot.guild) with the bot's token when the key is set and at the server's start.
//
// Mentions: Discord user IDs only (allowed_mentions), never @everyone, and the root-lfg role once, when a post goes up (`announced`). The
// lists in the post are its allowed mentions, so it is highlighted for them (the first version notifies them, as its host and first
// players; an edit notifies no one); the players are pinged once more when their game starts.
//
// STANDARD NORTHGARD (2026-11-21): /northgard's mode picks a standard game (nort, the default) or Adset. A standard game's clans are
// picked on Join: Join (and Clan, to change it) shows the player a menu of the clans not taken, the core and New Blood ones and the prototype Eagle (not in the random picks), or a
// random core or random clan, drawn when the game starts; the pick edits the post with the bot's token (the post is the bot's own
// message). The game starts when every seat is taken and every player has a clan, or when the host presses Start and all have one;
// each clan gets its seat's color and team as the setup screen gives them (ColorOption, TeamOption).
//
// COLORS (asked for on 2026-11-22): once seated, a player may pick a color too, in a second menu under the clan menu (shown again
// after the clan pick), among the colors no other player took, or "Any color"; the post shows it beside the clan. When the game
// starts, the players with a color keep it, and the others get the colors left, in seating order, as before.
//
// File turns/lfg.tsv, the posts' events (the last state counts):
//   time, open, id, host's Discord ID, host's name, seats, title, options, meta, the options the host chose
//   time, join, id, Discord ID, name, clan    time, clan, id, Discord ID, clan    time, leave, id, Discord ID    time, cancel, id
//   time, color, id, Discord ID, color ("" for any)
//   time, start, id, lobby, game, spectator secret, Discord IDs, seat users, seat secrets (comma-separated, in seat order)
object Lfg {
    import GoodGame._
    import Backup.{rows, row}

    val file = TurnPings.dir.resolve("lfg.tsv")

    // a game LFG posts set up: its meta and label, the game's name, the slash command and its description, the role a new post pings
    // (the first of these names the Discord server has), the server's emoji for its posts (LfgSetup.emojiNames), the seats
    // (picks: the sides its players pick on Join, for a game whose seats are its factions; panel: whether /<command> opens the setup
    // panel, a game with options to set; size: the players if not given)
    case class Kind(meta : String, label : String, game : String, command : String, description : String, roles : List[String], emoji : String, minSeats : Int = 2, maxSeats : Int = 6, picks : Option[Picks] = None, panel : Boolean = true, size : Int = 4, live : Boolean = false, mode : String = "", modeHelp : String = "", modeName : String = "mode", modeAsked : Boolean = false, bots : List[String] = Nil, botSide : String = "") {
        // the client's defaults (POST /lfg/template): Root's keeps its first name
        def template = TurnPings.dir.resolve(if (meta == "root-adset") "lfg-template.tsv" else "lfg-template-" + meta + ".tsv")
        // its players pick their side (clan, color, faction) on Join
        def clans = picks.nonEmpty
        def word = picks.map(_.word).getOrElse("clan")
        // its command takes a start time (StartTime.scala) and invites: /root-live's, the live games' own command (2026-12-03: they
        // were /root's from 2026-12-01; the owner moved them, and everything else asked for live games, to /root-live)
        def times = live
        // BOT SEATS (2026-12-14, asked for: "allow hosts to include bots in setup to help fill out a team", Company of Heroes and
        // Northgard): the bots' levels (the client's getBots), the first the default; none, a game whose host can't add bots.
        // botSide: the side a new bot plays until the host picks one (a random pick)
        def botsAllowed = bots.nonEmpty
    }

    // THE SIDES PICKED ON JOIN (2026-11-27, Pincer and Company of Heroes, as Northgard's clans): each side's value (as the lobby's
    // "user <faction>" lines name the seat), label and Unicode emoji; the random picks (value, label, the sides drawn from); whether the
    // players pick a color too (Northgard's ColorOption and TeamOption); and what makes a combination of sides unplayable (with the
    // options), checked when the game is created
    case class Side(value : String, label : String, emoji : String = "")
    // (requires: the side that must be in the game before a random pick may draw this one, Company of Heroes' "US Forces II" needing
    // "US Forces"; normalize: the sides picked as the game gets them, a second seat whose first nobody took becoming that first; 2026-12-04)
    case class Picks(word : String, button : String, sides : List[Side], randoms : List[(String, String, List[String])], colors : Boolean = false, check : (List[String], List[String]) => Option[String] = (_, _) => None,
            requires : String => Option[String] = _ => None, normalize : List[String] => List[String] = l => l,
            teamsPicked : Boolean = false) {
        def values = sides.map(_.value)
        def all = values ++ randoms.map(_._1)
        def random(v : String) = randoms.find(_._1 == v)
        def side(v : String) = sides.find(_.value == v)
    }

    // (here, before the kinds that use them: the object is set up in order)
    val coreClans = List("Bear", "Boar", "Goat", "Raven", "Snake", "Stag", "Wolf")
    val bloodClans = List("Dragon", "Horse", "Kraken", "Lynx", "Ox", "Rat", "Squirrel")
    // the prototype Eagle Clan (2026-12-12, asked for: ranked and in the Adset draft on the site), pickable but not in the random picks
    val protoClans = List("Eagle")
    def nortClans = coreClans ++ bloodClans ++ protoClans
    val randomCore = "RandomCore"
    val randomAny = "RandomAny"

    // Northgard's clans: the core, New Blood and prototype ones, or a random core clan or random clan; each with a color
    val nortPicks = Picks("clan", "Clan and color", nortClans.map(c => Side(c, c + " Clan")),
        List((randomCore, "Random core clan (7)", coreClans), (randomAny, "Random clan (14)", coreClans ++ bloodClans)), colors = true)

    // PINCER (2026-11-27): its players are its colors, 2 to 4
    val pincerPicks = Picks("color", "Pick a color", List(Side("R", "Red", "🔴"), Side("G", "Green", "🟢"), Side("B", "Blue", "🔵"), Side("Y", "Yellow", "🟡")),
        List(("Random", "Random color", List("R", "G", "B", "Y"))))

    // COMPANY OF HEROES (2026-11-27): any two factions, or three to eight in teams (six, a 3v3, on a map of three panels or more; seven or
    // eight, a 4v4, on one of four panels or more, 2026-12-04) (the DAK since the same day), Allies (US, British, Soviet) against Axis (Wehrmacht,
    // OKW, DAK), as the setup screen checks (validateFactionSeatingOptions in tactics/meta.scala); the skirmishes are for two
    // A faction may be picked twice: the second takes its second seat ("US Forces II", "US2"; tactics' SecondFaction), offered on Join
    // once its first is taken, in any game (2026-12-17, Garrett: "every lfg should allow duplicate factions"; it was a 4v4's only);
    // one whose first nobody took plays that first (normalize), and a random pick draws one only once its first is in
    val allies = List("US", "BR", "SU")
    val axis = List("WM", "OKW", "DAK")
    val seconds = (allies ++ axis).map(_ + "2")
    def firstOf(v : String) = if (seconds.contains(v)) Some(v.dropRight(1)) else None
    val skirmishes = List("TheRiverMap", "FrozenPondMap")
    // the maps of four panels or more, which seven or eight players need (a 4v4; 2026-12-04)
    def bigMap(o : String) = LfgSetup.catalog("tactics").flatMap(_.byName.get(o)).exists(x => x.group.startsWith("Map: Large Map Pack, 4") || x.group.startsWith("Map: Large Map Pack, square"))
    // the maps of three panels or more, which six players need (a 3v3; 2026-11-27): their setup sections, from the site's catalog
    def wideMap(o : String) = LfgSetup.catalog("tactics").flatMap(_.byName.get(o)).exists(x => x.group == "Map: Core panels, 3 panels" || x.group.startsWith("Map: Large Map Pack, 3") ||
        x.group.startsWith("Map: Large Map Pack, 4") || x.group.startsWith("Map: Large Map Pack, square"))
    // the map picked, from the site's catalog, and whether it's a free-for-all, each player on their own (2026-11-28)
    def mapFor(options : List[String]) = LfgSetup.catalog("tactics").toList.flatMap(c => options.flatMap(c.byName.get)).find(o => o.group.startsWith("Map: ") && !o.toggle)
    def freeForAll(o : String) = LfgSetup.catalog("tactics").flatMap(_.byName.get(o)).exists(_.group == "Map: Free-for-all")
    val cohPicks = Picks("faction", "Pick a faction",
        List(Side("US", "US Forces", "🇺🇸"), Side("BR", "British Forces", "🇬🇧"), Side("SU", "Soviet Forces", "⭐"), Side("WM", "Wehrmacht", "🦅"), Side("OKW", "Oberkommando West", "🛡️"), Side("DAK", "Deutsches Afrikakorps", "🌴"),
            Side("US2", "US Forces II", "🇺🇸"), Side("BR2", "British Forces II", "🇬🇧"), Side("SU2", "Soviet Forces II", "⭐"), Side("WM2", "Wehrmacht II", "🦅"), Side("OKW2", "Oberkommando West II", "🛡️"), Side("DAK2", "Deutsches Afrikakorps II", "🌴")),
        List(("RandomAllies", "Random Allied faction", allies ++ allies.map(_ + "2")), ("RandomAxis", "Random Axis faction", axis ++ axis.map(_ + "2")), ("Random", "Random faction", allies ++ axis ++ seconds)),
        requires = firstOf,
        normalize = l => l.map(v => firstOf(v).filterNot(l.contains).getOrElse(v)),
        check = (ss, options) =>
            // the player counts each option is offered for (a free-for-all takes one player for each of its Spawn Areas), from the site's catalog
            // (MetaGame.lfgPlayersFor; 2026-11-28), else the skirmishes' two, for a catalog from before
            mapFor(options).filter(o => o.ns.nonEmpty && !o.ns.contains(ss.size)).map(o => o.label.split(" · ").head + " is for " + o.ns.toList.sorted.mkString(" or ") + " players.")
            .orElse(if (ss.size != 2 && options.exists(skirmishes.contains)) Some("That map is a skirmish, for two players.") else None)
            // (a faction twice and Draw four, ban one: eight of its Commanders, more than the core ones; 2026-12-17, Garrett)
            .orElse(if (ss.exists(seconds.contains) && options.contains("BanOneOfFour") && !options.contains("ExpansionCommanders"))
                Some("Draw four, ban one with a faction picked twice needs Expansion Commanders: turn them on in the setup panel, or turn off Draw four, ban one.") else None)
            .orElse(
            if (ss.size > 6 && !options.exists(bigMap)) Some("A 4v4 needs a map of four panels or more: pick one of the 4-panel or square maps in /coh's big_map.")
            else if (ss.size > 5 && !options.exists(wideMap)) Some("A 3v3 needs a map of three panels or more: pick one of the 3-panel maps in /coh's map.")
            else None),
        teamsPicked = true)
    // FREE TEAMS (2026-12-17, Garrett: players "will play any faction versus any faction and any team versus any team"): in a team game
    // each player picks their team, Allies or Axis, in a second menu under the faction one, whatever their faction; until they do,
    // their faction's side (a Random faction none). The game gets a SideOption for each seat (tactics/game.scala)
    val teamNames = List("Allies", "Axis")
    def historicalTeam(v : String) = if (allies.contains(v.stripSuffix("2")) || v == "RandomAllies") "Allies" else if (axis.contains(v.stripSuffix("2")) || v == "RandomAxis") "Axis" else ""
    def sideObject(v : String) = (v.stripSuffix("2") match { case "BR" => "British" ; case "SU" => "Soviet" ; case "WM" => "Wehrmacht" ; case x => x }) + (if (v.endsWith("2")) "2" else "")

    // CYCLADES (2026-11-27): its players are its colors, 2 to 5
    val cycladesPicks = Picks("color", "Pick a color", List(Side("Red", "Red", "🔴"), Side("Yellow", "Yellow", "🟡"), Side("Blue", "Blue", "🔵"), Side("Black", "Black", "⚫"), Side("Green", "Green", "🟢")),
        List(("Random", "Random color", List("Red", "Yellow", "Blue", "Black", "Green"))))
    // the Legendary Edition's (cycladesle): the same and Purple, 3 to 5
    val cycladesLEPicks = Picks("color", "Pick a color", cycladesPicks.sides :+ Side("Purple", "Purple", "🟣"),
        List(("Random", "Random color", List("Red", "Yellow", "Blue", "Black", "Green", "Purple"))))

    // ARCS (2026-12-05): its players are its colors, 2 to 5 (2 since 2026-12-06), Pink in any of them (2026-12-07, the owner's ask; it was only the fifth); the
    // setup card must be one for the player count (each option's counts from the site's catalog, MetaGame.lfgPlayersFor)
    // Pink is the purple circle (2026-12-08: the owner disliked the pink heart; Unicode has no pink circle, and no Arcs color is purple)
    val arcsPicks = Picks("color", "Pick a color", List(Side("R", "Red", "🔴"), Side("Y", "Yellow", "🟡"), Side("B", "Blue", "🔵"), Side("W", "White", "⚪"), Side("P", "Pink", "🟣")),
        List(("Random", "Random color", List("R", "Y", "B", "W", "P"))),
        check = (ss, options) =>
            LfgSetup.catalog("arcs").toList.flatMap(c => options.flatMap(c.byName.get)).find(o => o.ns.nonEmpty && !o.ns.contains(ss.size)).map(o => o.label + " is for " + o.ns.toList.sorted.mkString(" or ") + " players."))

    // Northgard's bots (nort/meta.scala's getBots)
    val nortBots = List("Easy", "Hard", "Robotos")

    val root = Kind("root-adset", "Root: Advanced Setup", "Root", "root", "Look for players for an online Root game (Advanced Setup) on the site", List("root", "root-lfg"), "title")
    // /root-live (2026-12-03, the owner's): a Root game played live, everyone online together: always the setup's Live Game (so no turn
    // pings, TurnPings.live), a start time with its reminder, and invites; its posts are told from /root's by the command in their
    // open event (kindOf)
    val rootLive = Kind("root-adset", "Root: Live Game", "Root", "root-live", "Look for players for a live Root game (Advanced Setup, everyone online together) on the site", List("root-live", "root", "root-lfg"), "title", live = true)
    val nortStd = Kind("nort", "Northgard", "Northgard", "northgard", "Look for players for an online Northgard game (standard, or Adset with a clan draft) on the site", List("northgard", "ng-lfg", "northgard-lfg"), "title-nort", picks = Some(nortPicks), bots = nortBots, botSide = randomCore)
    val nort = Kind("nort-adset", "Northgard: Adset", "Northgard", "northgard", "Look for players for an online Northgard game (standard, or Adset with a clan draft) on the site", List("northgard", "ng-lfg", "northgard-lfg"), "title-nort", bots = nortBots)

    val pincer = Kind("pincer", "Pincer", "Pincer", "pincer", "Look for players for an online game of Pincer: A Gentleman's War on the site", List("pincer-lfg", "pincer"), "title-pincer", maxSeats = 4, picks = Some(pincerPicks), panel = false, size = 2)
    val coh = Kind("tactics", "Company of Heroes", "Company of Heroes", "coh", "Look for players for an online Company of Heroes game on the site", List("coh-lfg", "tactics-lfg", "coh"), "title-tactics", maxSeats = 8, picks = Some(cohPicks), size = 2, bots = List("Easy", "Hard", "Ironbotos"), botSide = "Random")

    // (a command with several kinds picks one with its "mode" option, the first by default)
    // (its edition, 2026-12-07, asked for: the command asks whether the table plays the classic game or the Legendary Edition, the
    // cycladesle meta, 3 to 5 players each on their own, picking a color with Purple; its team play is left to the site's setup)
    val cycladesHelp = "Classic (the 2009 game) or the Legendary Edition"
    val cyclades = Kind("cyclades", "Cyclades", "Cyclades", "cyclades", "Look for players for an online game of Cyclades on the site", List("cyclades-lfg", "cyclades"), "title-cyclades", maxSeats = 5, picks = Some(cycladesPicks), panel = false, size = 2,
        mode = "Classic", modeHelp = cycladesHelp, modeName = "edition", modeAsked = true)
    val cycladesLE = Kind("cycladesle", "Cyclades: Legendary Edition", "Cyclades", "cyclades", "Look for players for an online game of Cyclades on the site", List("cyclades-lfg", "cyclades"), "title-cyclades", minSeats = 3, maxSeats = 5, picks = Some(cycladesLEPicks), panel = false, size = 3,
        mode = "Legendary Edition", modeHelp = cycladesHelp, modeName = "edition", modeAsked = true)

    // ARCS (2026-12-05): the base game, 3 to 5, its players picking a color on Join, the setup panel for the setup card and the rest;
    // or (its mode, asked for the same day) the Blighted Reach campaign, 3 or 4 (the arcs-br meta, MetaBR)
    val arcsHelp = "Base game or the Blighted Reach campaign (base game if not given)"
    val arcs = Kind("arcs", "Arcs", "Arcs", "arcs", "Look for players for an online game of Arcs (base game or campaign) on the site", List("arcs-lfg", "arcs"), "title-arcs", minSeats = 2, maxSeats = 5, picks = Some(arcsPicks), size = 3,
        mode = "Base game", modeHelp = arcsHelp)
    val arcsCampaign = Kind("arcs-br", "Arcs: The Blighted Reach", "Arcs", "arcs", "Look for players for an online game of Arcs (base game or campaign) on the site", List("arcs-lfg", "arcs"), "title-arcs", minSeats = 3, maxSeats = 4, picks = Some(arcsPicks), size = 3,
        mode = "Campaign (The Blighted Reach)", modeHelp = arcsHelp)

    val kinds = List(root, rootLive, nortStd, nort, pincer, coh, cyclades, cycladesLE, arcs, arcsCampaign)

    def kindsOf(command : String) = kinds.filter(_.command == command)

    // THE COLORS a standard Northgard game's players may pick (its clans are above, with nortPicks)
    val colors = List("Blue", "Red", "Yellow", "Purple", "Green", "Orange")
    // each color's emoji, in the post and the color menu
    val colorEmoji = Map("Blue" -> "🔵", "Red" -> "🔴", "Yellow" -> "🟡", "Purple" -> "🟣", "Green" -> "🟢", "Orange" -> "🟠")
    val anyColor = "Any"

    // THE CLAN ICONS (asked for on 2026-11-21): the Discord server's own clan emojis, found by name (bear, bearclan, bear_clan, ng_bear,
    // ...: the name with its non-letters dropped is the clan's, maybe with "ng" before or "clan" after; LfgSetup.emojiMap), or for a clan
    // the server has none of, the clan emblem as the bot's own application emoji (ng_bear ...), uploaded by the server from the client's
    // webp2/nort/images/clan/emoji/<clan>.png at its start; shown in the clan menu and beside each player's clan in the post
    @volatile var assets = "."
    @volatile var clanEmojis : Map[String, String] = Map()

    // the ids of the bot's own (application) emojis, which only the bot can post (Tournament.post)
    def appEmojiIds : Set[String] = (clanEmojis.values ++ iconEmojis.values ++ serverCopies.values.map(_._1)).toSet

    // THE SERVER'S EMOJIS IN THE BOT'S LIBRARY (2026-12-16, the owner: "lets do the custom emojis. we can build that bots library"): a
    // post in another Discord server (LfgGuests.scala, Bad Crow Games') can't show the site's own server's emojis, so each of them is
    // copied once into the bot's application emojis as s_<name> (syncClanEmojis, at the server's start and with the change
    // lfg-commands), and LfgSetup.emojiMap gives those copies, by the server emoji's name, while answering in another server: the
    // posts there look as they do at home. Only the bot can post them, which it does (its own interactions; Tournament.post).
    @volatile var serverCopies : Map[String, (String, Boolean)] = Map()

    def copyName(n : String) = ("s_" + n.filter(c => c.isLetterOrDigit && c < 128 || c == '_')).take(32)

    def emojiName(c : String) = "ng_" + c.toLowerCase

    // THE OPTIONS' ICONS (asked for on 2026-11-21: "use icons/emojis as much as possible"): the option (or "#<section>") -> its icon's
    // slug (webp2/lfg/emoji/icons.tsv), and each slug -> the bot's emoji hrf_<slug>
    @volatile var iconOf : Map[String, String] = Map()
    @volatile var iconEmojis : Map[String, String] = Map()

    def iconEmoji(key : String) : Option[(String, String, Boolean)] = iconOf.get(key).flatMap(s => iconEmojis.get(s).map(id => ("hrf_" + s, id, false)))

    // THE MAJOR'S LIBRARY (2026-12-17, Garrett: "go crazy with his emoji library ... especially from Company of Heroes"): every piece of
    // Company of Heroes art that reads at emoji size is one of the bot's emojis (tools/lfg-emoji.py, keyed "lib:tactics:<kind>:<name>"):
    // kinds team (allies, axis), res (manpower, munitions, fuel, vp, xp), unit (its token's file, sherman-us), commander (its id, or
    // "<faction short>:<Name_With_Underscores>"), flag, cube, face, damage, ops, status and symbol. Only the bot can post them
    // (Tournament.post sends a post holding one from the bot, else from the webhook without it).
    def cohEmoji(kind : String, name : String) : Option[(String, String, Boolean)] = iconEmoji("lib:tactics:" + kind + ":" + name)
    // COMMAND WARREN'S LIBRARY (2026-12-18, Garrett: "build out its emoji library for every single game, the same way you did for Company
    // of Heroes"): Root's, Arcs', Northgard's and Pincer's art the same way, keyed "lib:<meta>:<kind>:<name>" (tools/lfg-emoji.py): Root's
    // faction (by short, "MC"), warrior (by short), piece (by file, "mc-sawmill"), item, suit, card, craft, icon, feature, vp, die, monster
    // and character; Arcs' figure ("r-flagship"), icon ("assault-die", "fuel"), ambition and portrait (a leader's or Fate's name as the
    // pings give it, "Fuel-Drinker", "Gate_Wraith", or its id); Northgard's unit ("chief-bear-red", "unit-blue"), creature (by title,
    // "Brown_Bear", or file), building, token and icon ("harvest", "winter"); Pincer's piece ("colony-red"), icon, seal, die, leader and lore
    def libEmoji(game : String, kind : String, name : String) : Option[(String, String, Boolean)] = iconEmoji("lib:" + game + ":" + kind + ":" + name)
    // in a message, "" when there is none
    def lib(game : String, kind : String, name : String) : String = try { libEmoji(game, kind, name).map(emojiText).getOrElse("") } catch { case _ : Exception => "" }
    def emojiText(e : (String, String, Boolean)) = "<" + (if (e._3) "a" else "") + ":" + e._1 + ":" + e._2 + ">"

    def syncClanEmojis() : String = (DiscordBot.token match {
        case None => "no bot token"
        case Some(t) =>
            try {
                DiscordBot.get("https://discord.com/api/v10/oauth2/applications/@me", Some(t)).map(b => str(obj(Json.parse(b)).get("id"))).filter(_.nonEmpty) match {
                    case None => "no application"
                    case Some(a) =>
                        val url = "https://discord.com/api/v10/applications/" + a + "/emojis"
                        def have() = DiscordBot.get(url, Some(t)).toList.flatMap(b => obj(Json.parse(b)).get("items").collect { case l : List[_] => l.map(obj) }.getOrElse(Nil))
                            .map(e => str(e.get("name")) -> str(e.get("id"))).filter(_._2.nonEmpty).toMap
                        var found = have()
                        nortClans.foreach { c =>
                            val f = Paths.get(assets, "webp2", "nort", "images", "clan", "emoji", c.toLowerCase + ".png")
                            if (serverEmoji(c).isEmpty && !found.contains(emojiName(c)) && Files.exists(f)) {
                                val image = "data:image/png;base64," + java.util.Base64.getEncoder.encodeToString(Files.readAllBytes(f))
                                DiscordBot.send("POST", url, "{\"name\":" + json(emojiName(c)) + ",\"image\":" + json(image) + "}", Some(t)).foreach { b =>
                                    val e = obj(Json.parse(b))
                                    found += str(e.get("name")) -> str(e.get("id"))
                                }
                            }
                        }
                        clanEmojis = nortClans.flatMap(c => found.get(emojiName(c)).map(c -> _)).toMap
                        // the options' icons (webp2/lfg/emoji, made by tools/lfg-emoji.py), each as the bot's hrf_<slug>; one made once is kept
                        // (a changed picture needs a new slug)
                        val dir = Paths.get(assets, "webp2", "lfg", "emoji")
                        val tsv = dir.resolve("icons.tsv")
                        iconOf = if (Files.exists(tsv)) scala.io.Source.fromFile(tsv.toFile, "UTF-8").getLines().toList.map(_.split('\t')).collect { case Array(o, s) => o -> s }.toMap else Map()
                        // (Discord gives an application 2,000 emojis: when the new icons don't fit, the bot's hrf_ emojis no icon names any more,
                        // left by pictures that changed their slug, are deleted to make room; 2026-12-18, Command Warren's library)
                        val wanted = iconOf.values.toSet
                        val missing = wanted.count(s => !found.contains("hrf_" + s) && Files.exists(dir.resolve(s + ".png")))
                        val stale = found.toList.filter { case (n, _) => n.startsWith("hrf_") && !wanted.contains(n.drop(4)) }.sortBy(_._1)
                        val over = found.size + missing - 1990
                        var pruned = 0
                        if (over > 0) stale.take(over).foreach { case (n, id) =>
                            DiscordBot.send("DELETE", url + "/" + id, "", Some(t))
                            found -= n
                            pruned += 1
                        }
                        if (pruned > 0) println("LFG: deleted " + pruned + " unused emojis to make room")
                        var failed = 0
                        iconOf.values.toList.distinct.sorted.foreach { s =>
                            val f = dir.resolve(s + ".png")
                            if (!found.contains("hrf_" + s) && Files.exists(f) && failed < 5) {
                                val image = "data:image/png;base64," + java.util.Base64.getEncoder.encodeToString(Files.readAllBytes(f))
                                DiscordBot.send("POST", url, "{\"name\":" + json("hrf_" + s) + ",\"image\":" + json(image) + "}", Some(t)) match {
                                    case Some(b) =>
                                        val e = obj(Json.parse(b))
                                        found += str(e.get("name")) -> str(e.get("id"))
                                    case None => failed += 1
                                }
                            }
                        }
                        iconEmojis = found.collect { case (n, id) if n.startsWith("hrf_") => n.drop(4) -> id }
                        // the site's own server's emojis, copied into the bot's (serverCopies); a changed picture keeps its old copy until the
                        // copy is deleted in the Developer Portal
                        val home = LfgSetup.homeEmojiMap()
                        var copyFailed = 0
                        home.toList.sortBy(_._1).foreach { case (n, (id, animated)) =>
                            val c = copyName(n)
                            if (c.length >= 4 && !found.contains(c) && copyFailed < 5)
                                (try {
                                    val r = DiscordBot.client.send(java.net.http.HttpRequest.newBuilder(java.net.URI.create("https://cdn.discordapp.com/emojis/" + id + (if (animated) ".gif" else ".png")))
                                        .timeout(java.time.Duration.ofSeconds(20)).build(), java.net.http.HttpResponse.BodyHandlers.ofByteArray())
                                    if (r.statusCode / 100 == 2 && r.body.length <= 256 * 1024) {
                                        val image = "data:image/" + (if (animated) "gif" else "png") + ";base64," + java.util.Base64.getEncoder.encodeToString(r.body)
                                        DiscordBot.send("POST", url, "{\"name\":" + json(c) + ",\"image\":" + json(image) + "}", Some(t))
                                    }
                                    else None
                                } catch { case e : Exception => println("LFG: emoji " + n + " not copied: " + e) ; None }) match {
                                    case Some(b) =>
                                        val e = obj(Json.parse(b))
                                        found += str(e.get("name")) -> str(e.get("id"))
                                    case None => copyFailed += 1
                                }
                        }
                        serverCopies = home.flatMap { case (n, (_, animated)) => found.get(copyName(n)).map(i => n -> (i, animated)) }
                        nortClans.count(c => serverEmoji(c).nonEmpty) + " clan icons on the server, " + clanEmojis.size + " of the bot's, " +
                            iconEmojis.size + " of " + iconOf.values.toSet.size + " option icons, " + serverCopies.size + " of the server's " + home.size + " emojis copied, " +
                            found.size + " of the 2,000 the bot may have" + (if (pruned > 0) ", " + pruned + " unused deleted" else "")
                }
            }
            catch { case e : Exception => "failed: " + e.getClass.getSimpleName }
    })

    // the server's emoji for a clan: (name, id, animated)
    def serverEmoji(c : String) : Option[(String, String, Boolean)] = {
        val k = c.toLowerCase
        LfgSetup.emojiMap().toList.sortBy(_._1).collectFirst { case (n, (id, a)) if {
            val m = n.toLowerCase.filter(_.isLetter)
            m == k || m == k + "clan" || m == "ng" + k || m == "ng" + k + "clan" || m == "clan" + k
        } => (n, id, a) }
    }

    // the clan's emoji: the server's, else the bot's own
    def clanEmoji(c : String) : Option[(String, String, Boolean)] = serverEmoji(c).orElse(clanEmojis.get(c).map(id => (emojiName(c), id, false)))

    // in a message, and in a menu option
    def clanIcon(c : String) = clanEmoji(c).map { case (n, id, a) => "<" + (if (a) "a" else "") + ":" + n + ":" + id + "> " }.getOrElse("")
    // a clan as the post and the replies show it: its emoji alone (asked for on 2026-11-21), else its name ("a random clan" ...)
    // (a random pick as ❓ with how many clans it draws from, 7 or 14, asked for on 2026-11-21)
    // (the other games' sides by their Unicode emoji; 2026-11-27)
    def clanShown(k : Kind, c : String) : String = k.picks.flatMap(_.random(c)) match {
        case Some((_, _, pool)) => "❓ (" + pool.size + ")"
        case None if k.picks.exists(_.colors) => Some(clanIcon(c).trim).filter(_.nonEmpty).getOrElse(clanLabel(k, c))
        case None => k.picks.flatMap(_.side(c)).map(s => sideEmoji(k, c).map(e => e + " ").getOrElse(if (s.emoji.isEmpty) "" else s.emoji + " ") + s.label).getOrElse(clanLabel(k, c))
    }

    // a side's own picture as the bot's emoji, where the game has one (Company of Heroes' faction emblems, "pick:tactics:US" in icons.tsv;
    // 2026-12-03), else its Unicode emoji
    // (a second seat, "US2", its first's; 2026-12-04)
    def sidePicture(k : Kind, c : String) : Option[(String, String, Boolean)] = iconEmoji("pick:" + k.meta + ":" + c).orElse(k.picks.flatMap(_.requires(c)).flatMap(f => iconEmoji("pick:" + k.meta + ":" + f)))
    def sideEmoji(k : Kind, c : String) = sidePicture(k, c).map { case (n, id, a) => "<" + (if (a) "a" else "") + ":" + n + ":" + id + ">" }

    def clanIconField(k : Kind, c : String) = if (k.picks.exists(_.random(c).nonEmpty)) ",\"emoji\":{\"name\":\"❓\"}" else if (k.picks.exists(_.colors)) clanIconField0(c)
        else sidePicture(k, c).map { case (n, id, a) => ",\"emoji\":{\"id\":" + json(id) + ",\"name\":" + json(n) + ",\"animated\":" + a + "}" }.getOrElse(
            k.picks.flatMap(_.side(c)).map(_.emoji).filter(_.nonEmpty).map(e => ",\"emoji\":{\"name\":" + json(e) + "}").getOrElse(""))
    def clanIconField0(c : String) = clanEmoji(c).map { case (n, id, a) => ",\"emoji\":{\"id\":" + json(id) + ",\"name\":" + json(n) + ",\"animated\":" + a + "}" }.getOrElse("")

    def clanLabel(k : Kind, c : String) = k.picks.flatMap(_.random(c)) match {
        case Some((_, l, _)) => "a " + l.replaceAll(" \\(\\d+\\)$", "").toLowerCase.replace("random allied", "random Allied").replace("random axis", "random Axis")
        case None if c == "" => "no " + k.word + " yet"
        case None => k.picks.flatMap(_.side(c)).map(_.label).getOrElse(c)
    }

    def kind(meta : String) = kinds.find(_.meta == meta).getOrElse(root)
    // a post's or panel's kind, by its meta and the command that made it ("": an older one, the meta's first kind)
    def kindOf(meta : String, command : String) = kinds.find(k => k.meta == meta && k.command == command).getOrElse(kind(meta))

    // a side of a game whose players pick one on Join (Pincer's colors, Company of Heroes' factions), by its value or its label
    def sideOf(meta : String, f : String) : Option[Side] = { kinds.find(k => k.meta == meta && !k.picks.exists(_.colors)).flatMap(_.picks)
        .flatMap(p => p.sides.find(s => s.value == f || s.label.equalsIgnoreCase(f) || s.label.equalsIgnoreCase(f.replace('_', ' ')))) }

    def commands = (kinds.map(_.command).distinct ++ BotCommands.all.map(_.name)).map("/" + _).mkString(", ")

    def publicKey = Tournament.hook("HRF_DISCORD_PUBLIC_KEY", "discord-public-key")

    // options: the ones its host picked on the setup panel (LfgSetup.scala); none, the site's defaults (the template)
    // chosen: the options its host picked, which the post lists (none: an older post, which lists none)
    case class Post(id : String, host : String, size : Int, title : String, players : List[(String, String)], cancelled : Boolean, game : Option[Started], options : List[String] = Nil, meta : String = root.meta, clans : Map[String, String] = Map(), chosen : List[String] = Nil, hues : Map[String, String] = Map(), start : Option[Long] = None, where : Option[(String, String)] = None, reminded : Boolean = false, invited : List[String] = Nil, command : String = "", inviteRole : String = "", gather : Boolean = false, gathered : Option[String] = None, guild : String = "", sides : Map[String, String] = Map()) {
        // the separate site its game is made on, for a post in another Discord server (LfgGuests.scala)
        def site = LfgGuests.siteOf(guild, meta)
        // an invite-only game: only the host and the players invited may join
        def invites = invited.nonEmpty
        // invited players or a role (/root-live's invite_role): only they (and the host) may join
        def restricted = invites || inviteRole.nonEmpty
        def mayJoin(u : String, roles : List[String]) = !restricted || u == host || invited.contains(u) || (inviteRole.nonEmpty && roles.contains(inviteRole))
        // a gathered table (/root-live's setup "site"): no game made by the bot; its thread, once opened ("": not, or not yet)
        def done = game.nonEmpty || gathered.nonEmpty
        def kind = Lfg.kindOf(meta, command)
        def clan(u : String) = clans.getOrElse(u, "")
        // a player's team in a game whose teams are picked (free teams): theirs, else their faction's side ("" a Random faction's)
        // (Northgard's team play, 2026-12-17, asked for: /northgard's `teams`, the hidden TeamPlay, each player picking Team A, B... on Join,
        // as many teams as half the seats, two at least; no team until picked)
        def nortTeams = kind.picks.exists(_.colors) && options.contains("TeamPlay")
        def teamList : List[String] = if (nortTeams) (0 until (size / 2).max(2)).toList.map(i => "Team " + "ABCDEF".charAt(i)) else teamNames
        def teamsPicked = (kind.picks.exists(_.teamsPicked) && size > 2 && !options.exists(freeForAll)) || (nortTeams && size > 2)
        def team(u : String) = if (nortTeams) sides.getOrElse(u, "") else sides.getOrElse(u, historicalTeam(clan(u)))
        // every player has a clan (always, in a game whose clans aren't picked on Join)
        def clansPicked = !kind.clans || players.forall(x => clan(x._1).nonEmpty)
        // the concrete clans other players took
        def taken(u : String) = players.map(_._1).filter(_ != u).map(clan).filter(c => kind.picks.exists(_.values.contains(c))).toSet
        // a player's color ("" for any), and the colors other players took
        def color(u : String) = hues.getOrElse(u, "")
        def colorsTaken(u : String) = players.map(_._1).filter(_ != u).map(color).filter(colors.contains).toSet
        // the people seated, and the bots the host added (isBot: "bot1", "bot2" ... in place of a Discord ID, their level as the name)
        def people = players.filterNot(x => isBot(x._1))
        def botSeats = players.filter(x => isBot(x._1))
        def nextBot = "bot" + (botSeats.flatMap(_._1.drop(3).toIntOption).maxOption.getOrElse(0) + 1)
        def level(u : String) = players.find(_._1 == u).map(_._2).getOrElse("")
        // the options as the game gets them: a game with a bot is played Unranked, as on the site's setup screen
        def gameOptions = if (botSeats.isEmpty) options else options.map(o => if (o == LfgSetup.ranked) LfgSetup.unranked else o)
    }

    // a bot seat (Post.botSeats): Discord IDs are digits only
    def isBot(u : String) = u.startsWith("bot")
    // a bot as the post and the replies show it
    def botShown(p : Post, u : String) = "🤖 " + p.level(u) + " bot"
    case class Started(lobby : String, game : String, spectate : String, ids : List[String], users : List[String], secrets : List[String])

    def posts() : Map[String, Post] = {
        var m = Map[String, Post]()
        rows(file).foreach {
            case _ :: "open" :: id :: host :: name :: size :: title :: rest => m += id -> Post(id, host, size.toIntOption.getOrElse(4), title, List(host -> name), false, None, rest.headOption.toList.flatMap(_.split(' ').toList.filter(_.nonEmpty)), rest.lift(1).filter(_.nonEmpty).getOrElse(root.meta), chosen = rest.lift(2).toList.flatMap(_.split(' ').toList.filter(_.nonEmpty)), start = rest.lift(3).flatMap(_.toLongOption), invited = rest.lift(4).toList.flatMap(_.split(',').toList.filter(_.nonEmpty)), command = rest.lift(5).getOrElse(""), inviteRole = rest.lift(6).getOrElse(""), gather = rest.lift(7).contains("gather"))
            // a table gathered with no game made by the bot, and its thread
            case _ :: "gathered" :: id :: _ => m.get(id).foreach(p => m += id -> p.copy(gathered = Some(p.gathered.getOrElse(""))))
            case _ :: "thread" :: id :: t :: _ => m.get(id).foreach(p => m += id -> p.copy(gathered = Some(t)))
            // where the post is (its channel and message), for the reminder at its start time; and that reminder sent
            case _ :: "where" :: id :: ch :: msg :: _ => m.get(id).foreach(p => if (p.where.isEmpty) m += id -> p.copy(where = Some(ch -> msg)))
            // the Discord server a post was made in, when it isn't the site's own (LfgGuests.scala)
            case _ :: "guild" :: id :: g :: _ => m.get(id).foreach(p => m += id -> p.copy(guild = g))
            case _ :: "remind" :: id :: _ => m.get(id).foreach(p => m += id -> p.copy(reminded = true))
            case _ :: "join" :: id :: u :: name :: rest => m.get(id).foreach(p => if (!p.players.exists(_._1 == u)) m += id -> p.copy(players = p.players :+ (u -> name), clans = p.clans ++ rest.headOption.filter(_.nonEmpty).map(u -> _)))
            case _ :: "clan" :: id :: u :: c :: _ => m.get(id).foreach(p => m += id -> p.copy(clans = p.clans + (u -> c)))
            // a bot's level changed by the host
            case _ :: "botlevel" :: id :: u :: l :: _ => m.get(id).foreach(p => m += id -> p.copy(players = p.players.map(x => if (x._1 == u) (u, l) else x)))
            case _ :: "team" :: id :: u :: t :: _ => m.get(id).foreach(p => m += id -> p.copy(sides = if (teamNames.contains(t) || t.startsWith("Team ")) p.sides + (u -> t) else p.sides - u))
            case _ :: "color" :: id :: u :: rest => m.get(id).foreach(p => m += id -> p.copy(hues = rest.headOption.filter(colors.contains).map(c => p.hues + (u -> c)).getOrElse(p.hues - u)))
            case _ :: "leave" :: id :: u :: _ => m.get(id).foreach(p => m += id -> p.copy(players = p.players.filter(_._1 != u), clans = p.clans - u, hues = p.hues - u, sides = p.sides - u))
            case _ :: "cancel" :: id :: _ => m.get(id).foreach(p => m += id -> p.copy(cancelled = true))
            case _ :: "start" :: id :: lobby :: game :: spectate :: ids :: us :: ss :: _ =>
                def l(s : String) = s.split(',').toList.filter(_.nonEmpty)
                m.get(id).foreach(p => m += id -> p.copy(game = Some(Started(lobby, game, spectate, l(ids), l(us), l(ss)))))
            case _ =>
        }
        m
    }

    // a post opened in another Discord server keeps it (LfgGuests.scala)
    def guestOpened(id : String) = LfgGuests.of(LfgGuests.current.value).foreach(g => event("guild", id, g.guild))

    def event(fields : Any*) = { Files.createDirectories(TurnPings.dir) ; Ranking.append(file, row((Ranking.now() +: fields) : _*)) }

    // the Discord user ID of an LFG game's seat (a seat user), for turn pings (TurnPings.mentionOf)
    @volatile var seatIds : Map[String, String] = null

    def discordOf(user : String) : Option[String] = {
        if (seatIds == null)
            seatIds = posts().values.flatMap(_.game).flatMap(s => s.users.zip(s.ids)).toMap
        seatIds.get(user)
    }

    // AN LFG PLAYER'S DISCORD FOR THEIR RANKING NAME (2026-11-22): a seat's player who claims a ranking name in an LFG game gives the
    // name the Discord user ID they joined with, as if given on the Tournament page, so the Rankings page, the tournament and the turn
    // pings of games made from Play Online know it too; only for a name with no Discord row yet (one given, or forgotten with "off",
    // is kept). Called after each claim (/claim-name) and, for the seats claimed before, at the start (learnAll)
    def learnDiscord(user : String) : Unit = try {
        discordOf(user).filter(Tournament.isDiscordId).foreach { id =>
            Ranking.seatNames().get(user).filter(Ranking.claims().contains).foreach { k =>
                Tournament.synchronized {
                    if (!rows(Tournament.discords).exists(_.headOption.contains(k))) {
                        Files.createDirectories(Tournament.discords.getParent)
                        Ranking.append(Tournament.discords, row(k, id))
                        println("LFG: Discord of " + k + " learned from an LFG seat")
                    }
                }
            }
        }
    } catch { case e : Exception => println("LFG: learnDiscord failed: " + e) }

    def learnAll() : Unit = try {
        posts().values.flatMap(_.game).flatMap(_.users).toList.distinct.foreach(learnDiscord)
    } catch { case e : Exception => println("LFG: learnAll failed: " + e) }

    // the options the site's latest client gives a new LFG game: (version, options), from Play Online
    def setTemplate(body : String) : String = synchronized {
        body.split('\n').toList.map(_.trim) match {
            // (Pincer has no options: an empty third line, 2026-11-27)
            case m :: v :: rest if kinds.exists(_.meta == m) && v.nonEmpty && v.length <= 32 && v.forall(c => c.isLetterOrDigit || c == '.' || c == '-') && rest.headOption.getOrElse("").length <= 20000 =>
                val o = rest.headOption.getOrElse("")
                val ok = o.forall(c => c.isLetterOrDigit || c == ' ' || c == '(' || c == ')' || c == ',' || c == '_')
                val template = kind(m).template
                if (ok && !rows(template).lastOption.contains(List(m, v, o))) {
                    Files.createDirectories(TurnPings.dir)
                    Files.write(template, (row(m, v, o) + "\n").getBytes(UTF_8))
                }
                if (ok) "ok" else "no"
            case _ => "no"
        }
    }

    // the map drawn for a game, as the client's startOptions (root/meta.scala) draws it (Northgard draws nothing at the start)
    val maps = List("AutumnMap", "WinterMap", "LakeMap", "MountainMap", "TidalMap", "TundraMap", "GloomMap", "GorgeMap", "MarshMap", "UrbanMap", "LegendsMap", "DeepWoodsMap", "WastelandsMap")
    val officialMaps = List("AutumnMap", "WinterMap", "LakeMap", "MountainMap", "GorgeMap", "MarshMap")

    def startOptions(options : List[String]) : List[String] =
        if (!options.contains("RandomMap") && !options.contains("RandomOfficialMap"))
            options
        else {
            val map = scala.util.Random.shuffle(if (options.contains("RandomOfficialMap")) officialMaps else maps).head
            val o = options.map(x => if (x == "RandomMap" || x == "RandomOfficialMap") map else x)
            (if (map != "AutumnMap" && o.contains("DefaultClearings")) o.filter(x => x != "DefaultClearings" && x != "NoClustersClearings") :+ "NoClustersClearings" else o).distinct
        }

    // Arcs' Random setup card, drawn among the cards for the players as the client's startOptions (arcs/meta.scala) draws it (2026-12-08)
    val arcsSetupCards = Map(
        2 -> List("Setup2PFrontiers", "Setup2PMixUp1", "Setup2PHomelands", "Setup2PMixUp2"),
        3 -> List("Setup3PMixUp", "Setup3PFrontiers", "Setup3PCoreConflict", "Setup3PHomelands"),
        4 -> List("Setup4PMixUp1", "Setup4PMixUp2", "Setup4PMixUp3", "Setup4PFrontiers"),
        5 -> List("Setup5PMixUp1", "Setup5PMixUp2", "Setup5PFrontiers", "Setup5PExtension", "Setup5PEmpires"))

    // Company of Heroes' "Random map for the players" (2026-12-18, RandomMapOption in tactics/game.scala): a map from the client's catalog
    // that takes that many players, no free-for-all nor a skirmish for more than two, one the booklet recommends for them if any
    def tacticsStartOptions(options : List[String], players : Int) : List[String] =
        if (!options.contains("RandomMapOption")) options
        else {
            val best = if (players <= 2) "1v1" else if (players <= 4) "2v2" else "3v3 or 4v4"
            val maps = LfgSetup.catalog("tactics").toList.flatMap(_.options).filter(o => o.group.startsWith("Map: ") && o.group != "Map: Random" && o.group != "Map: Free-for-all" &&
                o.group != "Map: options" && o.ns.contains(players) && (players <= 2 || o.group != "Map: Skirmishes"))
            val pick = scala.util.Random.shuffle(maps.filter(_.label.contains("best for " + best)) match { case Nil => maps ; case l => l }).headOption.map(_.name).getOrElse("MoroRiverMap")
            options.map(x => if (x == "RandomMapOption") pick else x)
        }

    def arcsStartOptions(options : List[String], players : Int) : List[String] =
        if (!options.contains("RandomSetupCard")) options
        else {
            val card = scala.util.Random.shuffle(arcsSetupCards.getOrElse(players, Nil)).headOption
            options.flatMap(x => if (x == "RandomSetupCard") card.toList else List(x))
        }

    // (Pincer's and Company of Heroes' as their clients' randomGameName)
    def randomTitle(k : Kind) = if (k.game == "Pincer") {
        val n = scala.util.Random.shuffle(List("Empire", "Colonies", "Muskets", "Frigates", "Forts", "Trade", "Crowns", "Seals", "Honour", "Powder"))
        val c = scala.util.Random.shuffle(List("for", "against", "versus", "through", "and", "of", "in", "as"))
        n.head + " " + c.head + " " + n.last
    } else if (k.game == "Company of Heroes") {
        val n = scala.util.Random.shuffle(List("River", "Ridge", "Crossing", "Hedgerow", "Bridge", "Farm", "Mill", "Ford", "Orchard", "Chapel"))
        val c = scala.util.Random.shuffle(List("at", "by", "over", "past", "beyond", "under"))
        n.head + " " + c.head + " " + n.last
    } else if (k.game == "Arcs") {
        val n = scala.util.Random.shuffle(List("Reach", "Empire", "Fleet", "Ambition", "Court", "Outrage", "Gate", "Relic", "Tyrant", "Keeper", "Raid", "Crisis", "Psionics", "Exile"))
        val c = scala.util.Random.shuffle(List("for", "against", "of", "and", "beyond", "across", "in"))
        n.head + " " + c.head + " " + n.last
    } else if (k.game == "Northgard") {
        val n = scala.util.Random.shuffle(List("Winter", "Saga", "Clan", "Jarl", "Raid", "Feast", "Harvest", "Fame", "Lore", "Valhalla", "Frost", "Blood", "Iron", "Kin", "Hearth", "Storm", "Glory", "Exile"))
        val c = scala.util.Random.shuffle(List("for", "against", "of", "and", "through", "in", "under"))
        n.head + " " + c.head + " " + n.last
    } else {
        val n = scala.util.Random.shuffle(List("Power", "Victory", "Glory", "Destiny", "Might", "Fight", "Right", "Betrayal", "Wood", "Land", "Air", "Ground", "War", "Dominance", "Wind", "Struggle", "Upheaval", "Control", "Command", "Conquest", "Movement", "Revolution", "Season"))
        val c = scala.util.Random.shuffle(List("for", "against", "versus", "through", "and", "of", "in", "as"))
        n.head + " " + c.head + " " + n.last
    }

    // a name as the lobby keeps it (the client's sanitize(32)): no tabs or new lines, no < > " \
    def clean(s : String) = s.filter(c => c >= 32 && c != '<' && c != '>' && c != '"' && c != '\\' && c != '\t').trim.take(32)

    // THE RANKING NAME a Discord user plays under (2026-11-21: LFG games didn't show under Play Online, as a seat is listed there only
    // once its player types a ranking name in it): the claimed name whose Discord they are (given on the Tournament page or set by the
    // change "discord"), else the one their seat in an earlier LFG game played under
    def rankingNameOf(id : String) : Option[String] = {
        val claimed = Ranking.claims()
        rows(Tournament.discords).groupBy(_.headOption.getOrElse("")).values.map(_.last).toList
            .filter(r => r.lift(1).contains(id) || r.lift(2).contains(id)).flatMap(_.headOption).filter(claimed.contains).sorted.headOption.orElse {
                val named = Ranking.seatNames()
                posts().values.toList.flatMap(_.game).flatMap(s => s.ids.zip(s.users)).filter(_._1 == id).flatMap(x => named.get(x._2)).filter(claimed.contains).sorted.headOption
            }
    }

    // the game, made as Tournament.create makes a table's: a host, a lobby, the game and a seat (and a link) for each player and a
    // spectator; a player with a ranking name (rankingNameOf) plays under it from the start, as at the tournament ("name" in the lobby,
    // the seat counted under it, so the game is in their Play Online), and the others' seats are named with their Discord name until
    // they type their own (a "prename", as New Online Game's notes)
    // given: the version and options of a table opened on the site (Tables.scala), as its host's setup screen made them; site: the
    // separate site it was opened on, whose games get nothing in Discord (Sites.scala)
    def create(p : Post, given1 : Option[(String, List[String])] = None, site0 : Option[Sites.Site] = None) : Either[String, Started] = {
        val meta = p.meta
        // a post in another Discord server makes its game on the separate site that shows it (LfgGuests.scala)
        val site = site0.orElse(p.site)
        val (version, given0) = given1.orElse(if (p.options.nonEmpty) LfgSetup.catalog(meta).map(c => (c.version, LfgSetup.rankedOptions(Some(c), p.options))) else None).getOrElse(rows(p.kind.template).lastOption match {
            case Some(m :: v :: o :: _) if m == meta => (v, o.split(' ').toList.filter(_.nonEmpty))
            case _ => return Left("The server doesn't know the game's options yet: open Play Online on the site once, then press Start again.")
        })
        // (a game with a bot is Unranked, Post.gameOptions)
        val given = p.copy(options = given0).gameOptions
        // a /root-live game is always a Live Game, even posted with the site's defaults
        val options = if (p.kind.live && !given.contains(LfgSetup.live)) given :+ LfgSetup.live else given

        import Tournament.{execute, newSecret}

        val title = p.title
        val host = User(title + " HOST", newSecret(16), newSecret(16))
        val lobby = newSecret(16)
        val game = newSecret(16)
        val spectator = User("Spectator", newSecret(16), newSecret(16))
        val spectate = newSecret(16)
        // a seat (a user and its secret) for each person; the bots the host added have none, only their "bot" line
        val seats = p.people.indices.map(i => (User("Player #" + (i + 1), newSecret(16), newSecret(16)), newSecret(16))).toList
        // the seat of each place in p.players (None: a bot)
        val seatOf : List[Option[(User, String)]] = { var left = seats ; p.players.map(x => if (isBot(x._1)) None else { val h = left.head ; left = left.tail ; Some(h) }) }

        // a standard Northgard game: each player's clan (random picks drawn now among the clans no one took), the seats named by
        // clan, and each clan the color and team of its place in the seating, as the setup screen gives them
        // (the other games' sides the same way, drawn again, up to 50 times, until the sides can play together: Company of Heroes' teams)
        val clanOf : List[String] = p.kind.picks match {
            case None => Nil
            case Some(k) =>
                def draw() = k.normalize {
                    var taken = p.players.map(x => p.clan(x._1)).filter(k.values.contains).toSet
                    p.players.map(x => p.clan(x._1)).map { c =>
                        k.random(c) match {
                            case Some((_, _, all)) =>
                                // (a side needing another, a second seat, only once the others are taken)
                                val open = all.filterNot(taken.contains).filter(v => k.requires(v).forall(taken.contains))
                                val pool = Some(open.filter(v => k.requires(v).isEmpty)).filter(_.nonEmpty).getOrElse(open)
                                val d = scala.util.Random.shuffle(pool).headOption.getOrElse(scala.util.Random.shuffle(k.values.filterNot(taken.contains)).head)
                                taken += d
                                d
                            case None => c
                        }
                    }
                }
                val tries = Iterator.continually(draw()).take(50).toList
                val ok = tries.find(l => k.check(l, options).isEmpty).getOrElse(tries.head)
                k.check(ok, options) match {
                    case Some(why) => return Left(why)
                    case None => ok
                }
        }
        // free teams (2026-12-17): each seat's team, picked or its faction's side, a Random faction's on the smaller team; each team
        // needs a player and has four at most, and the game gets a SideOption for each seat
        val teamOf : List[String] = if (!p.teamsPicked) Nil else {
            val known = p.players.map(x => Some(p.team(x._1)).filter(_.nonEmpty))
            var count = p.teamList.map(t => t -> known.count(_.contains(t))).toMap
            known.map(_.getOrElse { val t = p.teamList.minBy(count) ; count += t -> (count(t) + 1) ; t })
        }
        if (teamOf.nonEmpty && (teamOf.distinct.size < 2)) return Left(if (p.nortTeams) "At least two teams need players: pick a team under your clan." else "Both teams need a player: pick a team under your faction (Allies or Axis).")
        if (!p.nortTeams && (teamOf.count(_ == "Allies") > 4 || teamOf.count(_ == "Axis") > 4)) return Left("Four players a team at most.")
        val sideOptions = if (p.nortTeams) Nil else clanOf.zip(teamOf).map { case (c, t) => "SideOption(" + sideObject(c) + "," + (t == "Axis") + ")" }
        // Northgard's team play: each clan's TeamOption is its player's team (Team A is 0)
        val nortTeamOf : Map[String, Int] = if (!p.nortTeams) Map() else clanOf.zip(teamOf).map { case (c, t) => c -> p.teamList.indexOf(t) }.toMap
        val colorsPicked = p.kind.picks.exists(_.colors)
        val seatName = if (p.kind.clans) clanOf else p.players.indices.map(i => "P" + (i + 1)).toList
        val order = scala.util.Random.shuffle(seatName)
        // the colors the players picked, and the rest in seating order (colors left over, as the setup screen gives them)
        val picked : Map[String, String] = if (!colorsPicked) Map() else clanOf.zip(p.players).flatMap { case (c, (u, _)) => Some(p.color(u)).filter(colors.contains).map(c -> _) }.toMap
        val colorOf : Map[String, String] = {
            var left = colors.filterNot(picked.values.toSet.contains)
            order.map { c => c -> picked.getOrElse(c, { val h = left.headOption.getOrElse(colors.head); left = left.drop(1); h }) }.toMap
        }
        val clanOptions = if (!colorsPicked) Nil else
            order.zipWithIndex.flatMap { case (c, i) => List("ColorOption(" + c + "," + colorOf(c) + ")", "TeamOption(" + c + "," + nortTeamOf.getOrElse(c, i % 2) + ")") }
        // Company of Heroes (2026-12-17, Bryk of Bad Crow Games): the host's seat, as the host picked the map and their side, so the
        // other team picks first or second (HostOption in tactics/game.scala); none when the host has no seat
        val hostOptions = if (meta != "tactics" || clanOf.size != p.players.size) Nil else
            p.players.indexWhere(_._1 == p.host) match { case i if i >= 0 => List("HostOption(" + sideObject(clanOf(i)) + ")") ; case _ => Nil }
        val gameOptions = (if (colorsPicked) options.filterNot(o => o.startsWith("ColorOption(") || o.startsWith("TeamOption(")) ++ clanOptions else options).filterNot(_.startsWith("SideOption(")).filterNot(_.startsWith("HostOption(")) ++ sideOptions ++ hostOptions
        val ranked = p.people.map(x => rankingNameOf(x._1))
        val dd = Ranking.displays()

        val lines =
            List("meta " + meta, "version " + version, "title " + title) ++
            seatOf.zip(seatName).zip(p.players).map { case ((s, f), x) => s.map(u => "user " + f + " " + u._1.id).getOrElse("bot " + f + " " + p.level(x._1)) } ++
            seats.zip(p.people).zip(ranked).collect { case (((u, _), (_, name)), None) => "prename " + u.id + " " + clean(name) }.filter(_.split(' ').length > 2) ++
            List(
                "seating " + order.mkString(" "),
                "options " + (if (meta == root.meta) startOptions(gameOptions) else if (meta == arcs.meta) arcsStartOptions(gameOptions, seats.size) else if (meta == "tactics") tacticsStartOptions(gameOptions, seats.size) else gameOptions).distinct.mkString(" "),
                "server " + game
            )

        // a ranked player's seat names itself, as a player typing their name would
        val named = seats.zip(ranked).collect { case ((u, _), Some(k)) => (u.id, "name " + u.id + " " + clean(dd.getOrElse(k, k))) }

        def rights(j : String, u : String, rr : String*) = rr.map(r => AccessRight(j, u, r))

        execute(
            users += host,
            journals += Journal(title + " LOBBY", false, "", "", lobby),
            journals += Journal(title, false, "", "", game),
            accessRights ++= rights(lobby, host.id, "full", "read", "append") ++ rights(game, host.id, "full", "read", "append"),
            users += spectator,
            accessRights ++= rights(lobby, spectator.id, "read", "append") ++ rights(game, spectator.id, "read"),
            plays += Play(lobby, spectator.id, spectate),
            users ++= seats.map(_._1),
            accessRights ++= seats.flatMap { case (u, _) => rights(lobby, u.id, "read", "append") ++ rights(game, u.id, "read", "append") },
            plays ++= seats.map { case (u, s) => Play(lobby, u.id, s) },
            entries ++= (lines.map(t => (host.id, t)) ++ named).zipWithIndex.map { case ((u, t), i) => Entry(lobby, i, u, t) },
            entries += Entry(game, 0, host.id, "StartAction(\"" + version + "\")")
        )

        val s = Started(lobby, game, spectate, p.people.map(_._1), seats.map(_._1.id), seats.map(_._2))
        event("start", p.id, lobby, game, spectate, s.ids.mkString(","), s.users.mkString(","), s.secrets.mkString(","))
        seatIds = null

        seats.zip(ranked).foreach { case ((u, _), k) => k.foreach(k => Ranking.append(Ranking.seats, row(u.id, k))) }

        // its post in the turns channel, with its players and spectator link (and turn pings from there); none on a separate site
        site match {
            // (its site's own turns webhook, if set, gets its post: TurnPings.slotOf)
            case Some(s) => Sites.mark(game, s) ; TurnPings.lobbyWritten(lobby, lines)
            case None => TurnPings.lobbyWritten(lobby, lines)
        }

        Right(s)
    }

    def link(p : Post, secret : String) = p.game.flatMap(s => Sites.hostOf(s.game)).orElse(p.site.map(_.host)).map("https://" + _).getOrElse(Tournament.site) + "/play/" + p.meta + "/" + secret

    // DISCORD INTERACTIONS

    def json(s : String) = Tournament.json(s)

    def mention(id : String) = "<@" + id + ">"

    // emoji: a Unicode emoji shown before the label (Join's 👍, asked for on 2026-11-20)
    def button(label : String, style : Int, action : String, id : String, emoji : String = "") =
        "{\"type\":2,\"style\":" + style + ",\"label\":" + json(label) + ",\"custom_id\":" + json("lfg:" + action + ":" + id) +
            (if (emoji.isEmpty) "" else ",\"emoji\":{\"name\":" + json(emoji) + "}") + "}"

    def buttons(bb : String*) = if (bb.isEmpty) "[]" else "[{\"type\":1,\"components\":[" + bb.mkString(",") + "]}]"
    // several rows of buttons (five a row at most), empty rows left out
    def buttonRows(rr : List[String]*) = rr.filter(_.nonEmpty).map(r => "{\"type\":1,\"components\":[" + r.mkString(",") + "]}").mkString("[", ",", "]")

    // the host's bot buttons, on a second row (a game whose host can add bots, Kind.bots)
    def botButtons(p : Post) = if (!p.kind.botsAllowed) Nil else List(button("Add bot", 2, "addbot", p.id, "🤖")) ++ (if (p.botSeats.isEmpty) Nil else List(button("Remove bot", 2, "removebot", p.id, "➖")))
    def botHint(p : Post) = if (!p.kind.botsAllowed) "" else "\n🤖 The host can fill a seat with a bot (**Add bot**), then presses **Start** once every seat is taken; a game with a bot is played Unranked."

    // the post as it stands: its text and buttons; nobody is pinged by an edit; the players it lists are its allowed mentions (`listed`)
    // THE LFG ROLE (asked for on 2026-11-20): a new post pings the Discord server's role of this name (its members asked for LFG
    // posts), once, when it goes up; the post's edits ping no one. Looked up by the bot, for 10 minutes. Every version of the post
    // starts with the role's mention and allows it, so it stays highlighted after a Join or Leave (2026-11-21: the edits dropped it,
    // then kept the text but not the allowance, so nobody saw it highlighted); an edit notifies no one, so only the first one pings.
    // Root's posts ping root-lfg, Northgard's ng-lfg (Kind.roles; renamed root and northgard on 2026-11-27, the old names kept as fallbacks); /root-live pings root-live, else root (2026-12-04)
    // (each server's roles: a post in another server pings that server's role, its row's in LfgGuests, else one of the kind's names)
    @volatile var roleCaches : Map[String, (Long, List[(String, String)])] = Map()

    def role(k : Kind, guild : String = "") : Option[String] = {
        val guest = LfgGuests.of(guild)
        val g = guest.map(_.guild).orElse(DiscordBot.guild)
        g.flatMap { g =>
            val cached = roleCaches.getOrElse(g, (0L, Nil))
            if (System.currentTimeMillis - cached._1 > 10 * 60 * 1000) {
                roleCaches += g -> (System.currentTimeMillis, cached._2)
                try DiscordBot.token.foreach { t =>
                    DiscordBot.get("https://discord.com/api/v10/guilds/" + g + "/roles", Some(t)).foreach { b =>
                        Json.parse(b) match {
                            case l : List[_] => roleCaches += g -> (System.currentTimeMillis, l.map(obj).map(r => (str(r.get("name")).toLowerCase, str(r.get("id")))).filter(_._2.nonEmpty))
                            case _ =>
                        }
                    }
                }
                catch { case e : Exception => println("LFG: role not read: " + e) }
            }
            val names = guest.map(_.role).filter(_.nonEmpty).map(List(_)).getOrElse(k.roles)
            names.flatMap(n => roleCaches.getOrElse(g, (0L, Nil))._2.find(_._1 == n.toLowerCase.stripPrefix("@")).map(_._2)).headOption
        }
    }

    // the new post, pinging the LFG role
    def announced(p : Post) : String = message(p)

    // the players the post lists (the host and the players, or the started game's), allowed as mentions so the post is highlighted
    // for each of them, as Discord highlights a message only for those it lets it mention (2026-11-21: the owner saw his own name
    // in a post that wasn't highlighted for him); an edit notifies no one, so a Join or Leave pings nobody
    def listed(p : Post) : List[String] = (p.game.map(_.ids).getOrElse(p.host :: p.people.map(_._1) ++ p.invited)).filter(_.nonEmpty).distinct.take(100)

    // how many players /root can invite
    val invites = 5

    // the invited players' line, under the host's
    def invitedLine(p : Post) = (if (!p.invites) "" else "✉️ Invited (only they can join): " + p.invited.map(mention).mkString(", ") + "\n") +
        (if (p.inviteRole.isEmpty) "" else "📣 Invited: <@&" + p.inviteRole + ">: only its members" + (if (p.invites) " and the players above" else "") + " can join\n")
    // a table gathered for a game the host sets up on the site (/root-live's setup "site", 2026-12-03, asked for on Discord)
    def gatherLine(p : Post) = if (!p.gather) "" else "🛠️ **Set up on the site**: once the table is gathered, the bot opens a thread for it, and the host makes the game on the site (Play Online, New Online Game, Live Game) and shares the seat links there\n"

    def message(p : Post) : String = {
        val label = p.kind.label
        // the options its host chose
        val picks = if (p.done || p.cancelled) "" else if (p.gather) p.start.map(StartTime.line).getOrElse("") + gatherLine(p) else LfgSetup.catalog(p.meta).map(c => (if (p.botSeats.nonEmpty && p.options.contains(LfgSetup.ranked)) "🎲 **Unranked**: a bot plays in it, so no rating change; stats still kept\n" else LfgSetup.rankingLine(c, p.options)) + LfgSetup.paceLine(c, p.options) + p.start.map(StartTime.line).getOrElse("") + LfgSetup.summary(c, p.chosen, p.options) + LfgSetup.arcsCourtLine(p.meta, p.options)).getOrElse("")
        val head = LfgSetup.emojiText(p.kind.emoji)
        val (text, bb) = p.game match {
            case Some(s) =>
                (head + "✅ **" + label + ": " + p.title + "** has started with " + (s.ids.size + p.botSeats.size) + " players: " + (s.ids.map(mention) ++ p.botSeats.map(x => botShown(p, x._1))).mkString(", ") + "\n" +
                    LfgSetup.catalog(p.meta).map(c => LfgSetup.paceLine(c, p.options)).getOrElse("") +
                    p.start.map(StartTime.line).getOrElse("") +
                    "📩 Your seat link was sent to you by DM; **Get my link** gives it again (only you see it). 🔔 Your turns are pinged in the game's post in the games channel.\n" +
                    "👁️ Watch: <" + link(p, s.spectate) + ">",
                    buttons(button("Get my link", 1, "link", p.id, "🔗")))
            case None if p.gathered.nonEmpty =>
                val ids = p.players.map(_._1)
                (head + "✅ **" + label + ": " + p.title + "** is gathered with " + ids.size + " players: " + ids.map(mention).mkString(", ") + "\n" +
                    p.start.map(StartTime.line).getOrElse("") +
                    p.gathered.filter(_.nonEmpty).map(t => "🧵 The table's thread: <#" + t + ">\n").getOrElse("🧵 The table's thread is being opened.\n") +
                    "🛠️ " + mention(p.host) + " makes the game on the site (Play Online, New Online Game, Live Game) and shares each player's seat link in the thread.",
                    buttons())
            case None if p.cancelled =>
                ("❌ ~~" + label + ": " + p.title + "~~ was cancelled by its host.", buttons())
            case None if p.kind.clans =>
                val minSeats = p.kind.minSeats
                (head + "**" + label + ": " + p.title + "**, looking for players 🪑 " + p.players.size + "/" + p.size + "\n" + picks +
                    teamsLine(p) +
                    "👑 Host: " + mention(p.host) + "\n" + invitedLine(p) +
                    playersLines(p) +
                    "👍 Press **" + pickButton(p.kind) + "** to join, or to change your " + pickWhat(p.kind) + ". The game starts by itself when all " + p.size + " seats are taken and everyone has " + aWord(p.kind) + ", or when the host presses **Start** (" + minSeats + " players or more)." + botHint(p),
                    // (one button joins and changes the clan, asked for on 2026-11-21; the Clan button of the first posts still works)
                    buttonRows(List(button(pickButton(p.kind), 1, "join", p.id, "👍"), button("Leave", 2, "leave", p.id, "🚪"), button("Start", 3, "start", p.id, "▶️"), button("Cancel", 4, "cancel", p.id, "✖️")), botButtons(p)))
            case None =>
                val minSeats = p.kind.minSeats
                (head + "**" + label + ": " + p.title + "**, looking for players 🪑 " + p.players.size + "/" + p.size + "\n" + picks +
                    "👑 Host: " + mention(p.host) + "\n" + invitedLine(p) +
                    "👥 Players: " + p.players.map(x => if (isBot(x._1)) botShown(p, x._1) else mention(x._1)).mkString(", ") + "\n" +
                    (if (p.gather) "👍 Press **Join** to play. The table is gathered when all " + p.size + " seats are taken, or when the host presses **Start** (" + minSeats + " players or more)."
                    else "👍 Press **Join** to play. The game starts by itself when all " + p.size + " seats are taken, or when the host presses **Start** (" + minSeats + " players or more).") + botHint(p),
                    buttonRows(List(button("Join", 1, "join", p.id, "👍"), button("Leave", 2, "leave", p.id, "🚪"), button("Start", 3, "start", p.id, "▶️"), button("Cancel", 4, "cancel", p.id, "✖️")), botButtons(p)))
        }
        // (an invite-only game pings its invited players, not the role; 2026-12-01)
        // (an invited role, /root-live's invite_role, is pinged in place of the game's role; 2026-12-03)
        val pinged = if (p.inviteRole.nonEmpty) Some(p.inviteRole).filter(_ => !p.done && !p.cancelled) else if (p.invites) None else role(p.kind, p.guild)
        val inviting = if (p.invites && !p.done && !p.cancelled) p.invited.map(mention).mkString(" ") + " " else ""
        "{\"content\":" + json(pinged.map("<@&" + _ + "> ").getOrElse("") + inviting + text) + ",\"components\":" + bb +
            ",\"allowed_mentions\":{\"parse\":[],\"users\":[" + listed(p).map(json).mkString(",") + "]" + pinged.map(r => ",\"roles\":[" + json(r) + "]").getOrElse("") + "}}"
    }

    def reply(kind : Int, data : String) = "{\"type\":" + kind + ",\"data\":" + data + "}"

    // a game set up on the panel (LfgSetup.scala): its post in the channel, as a follow-up to the panel (the host already in)
    def posted(d : LfgSetup.Draft, app : String, token : String) = synchronized {
        val id = Tournament.newSecret(10)
        event("open", id, d.host, clean(d.name), d.n, d.title, d.state.actual.mkString(" "), d.state.c.meta, d.picked.mkString(" "), d.start.map(_.toString).getOrElse(""), d.invited.mkString(","), d.command, d.inviteRole, "")
        guestOpened(id)
        val body = announced(posts()(id))
        Tournament.poster.execute { () =>
            try DiscordBot.send("POST", "https://discord.com/api/v10/webhooks/" + app + "/" + token, body, None).foreach(b => if (d.start.nonEmpty) placed(id, b))
            catch { case e : Exception => println("LFG: post not made: " + e) }
        }
    }

    // where a post went (the follow-up's answer, the message), kept for its start time's reminder
    def placed(id : String, body : String) = {
        val m = obj(Json.parse(body))
        val (ch, msg) = (str(m.get("channel_id")), str(m.get("id")))
        if (ch.nonEmpty && msg.nonEmpty)
            synchronized { event("where", id, ch, msg) }
    }

    // THE REMINDER AT THE START TIME (2026-12-01): under a post with a start time, once it's time, a reply mentioning its players: the
    // game's ready, or how many seats are taken and that the host can press Start. Once (the event "remind"), not for a cancelled post,
    // nor one whose time passed more than an hour before (the server was down then). Needs the bot (it posts in the post's channel)
    def remind() : Unit = if (DiscordBot.configured) {
        val now = java.time.Instant.now().getEpochSecond
        val due = synchronized {
            val l = posts().values.filter(p => p.start.exists(t => t <= now && t > now - 3600) && !p.reminded && !p.cancelled && p.where.nonEmpty).toList
            l.foreach(p => event("remind", p.id))
            l
        }
        due.foreach { p =>
            val (ch, msg) = p.where.get
            val ids = p.game.map(_.ids).getOrElse(p.people.map(_._1)).filter(_.nonEmpty).distinct.take(100)
            val gathered = p.gathered.map(t => "The table is gathered" + (if (t.nonEmpty) ": its thread is <#" + t + ">" else "") + ", and the host shares the seat links there.")
            val text = "⏰ " + ids.map(mention).mkString(" ") + ": it's time for **" + p.title + "**! " + (p.game match {
                case None if gathered.nonEmpty => gathered.get
                case Some(_) => "Your seat links are in your DMs from the bot (or press **Get my link** above)."
                case None => p.players.size + " of " + p.size + " seats are taken. " + (if (p.players.size >= p.kind.minSeats) "The host can press **Start** to play with the players here." else "It needs " + p.kind.minSeats + " players or more to start.")
            })
            val body = "{\"content\":" + json(text) + ",\"message_reference\":{\"message_id\":" + json(msg) + ",\"fail_if_not_exists\":false},\"allowed_mentions\":{\"parse\":[],\"users\":[" + ids.map(json).mkString(",") + "]}}"
            try DiscordBot.send("POST", "https://discord.com/api/v10/channels/" + ch + "/messages", body, DiscordBot.token)
            catch { case e : Exception => println("LFG: reminder not sent: " + e) }
        }
    }

    // A TABLE GATHERED (/root-live's setup "site", 2026-12-03, asked for on Discord): the post says so at once, then the bot opens a
    // thread from the post (it needs Create Public Threads in the LFG channel) and posts there, mentioning the players, that the host
    // makes the game on the site; without the bot, or when the thread can't be made, that goes under the post instead
    def gatherTable(q : Post, app : String, token : String, channel : String, messageId : String) : String = {
        event("gathered", q.id)
        val r = q.copy(gathered = Some(""))
        val ids = r.players.map(_._1).filter(_.nonEmpty).distinct.take(100)
        val intro = "🎲 " + ids.map(mention).mkString(" ") + ": the table for **" + r.title + "** is gathered.\n" +
            "🛠️ " + mention(r.host) + ": make the game on the site (Root, Play Online, New Online Game; pick **Live Game** under Hits and Ambushes, so no turn pings) and post each player's seat link here, or send it to them.\n" +
            r.start.map(StartTime.line).getOrElse("")
        val mentions = ",\"allowed_mentions\":{\"parse\":[],\"users\":[" + ids.map(json).mkString(",") + "]}"
        Tournament.poster.execute { () =>
            val thread = if (!DiscordBot.configured || channel.isEmpty || messageId.isEmpty) None else
                try DiscordBot.send("POST", "https://discord.com/api/v10/channels/" + channel + "/messages/" + messageId + "/threads",
                    "{\"name\":" + json(LfgSetup.cut(r.title, 90)) + ",\"auto_archive_duration\":1440}", DiscordBot.token).map(b => str(obj(Json.parse(b)).get("id"))).filter(_.nonEmpty)
                catch { case e : Exception => println("LFG: thread not made: " + e) ; None }
            thread match {
                case Some(t) =>
                    try DiscordBot.send("POST", "https://discord.com/api/v10/channels/" + t + "/messages", "{\"content\":" + json(intro) + mentions + "}", DiscordBot.token)
                    catch { case e : Exception => println("LFG: thread message not sent: " + e) }
                    synchronized { event("thread", r.id, t) }
                    editPost(channel, messageId, r.copy(gathered = Some(t)))
                case None =>
                    try DiscordBot.send("POST", "https://discord.com/api/v10/webhooks/" + app + "/" + token, "{\"content\":" + json(intro) + mentions + "}", None)
                    catch { case e : Exception => println("LFG: gathering not announced: " + e) }
            }
        }
        reply(7, message(r))
    }

    // a reply only the one who pressed sees
    def privately(text : String) = reply(4, "{\"content\":" + json(text) + ",\"flags\":64,\"allowed_mentions\":{\"parse\":[]}}")

    // the players pinged once, when their game starts: a follow-up message to the post (the interaction's webhook, no bot rights needed)
    def announceStart(app : String, token : String, p : Post, s : Started) {
        val text = "🎲 " + s.ids.map(mention).mkString(" ") + ": **" + p.title + "** is ready. Your seat link is in your DMs from the bot (or press **Get my link** above)."
        val body = "{\"content\":" + json(text) + ",\"allowed_mentions\":{\"parse\":[],\"users\":[" + s.ids.take(100).map(json).mkString(",") + "]}}"
        Tournament.poster.execute { () =>
            try DiscordBot.send("POST", "https://discord.com/api/v10/webhooks/" + app + "/" + token, body, None)
            catch { case e : Exception => println("LFG: start not announced: " + e) }
        }
    }

    // SEAT LINKS BY DM: every player gets their seat link from the bot in a direct message when their game starts (2026-11-21,
    // asked for: the players didn't find Get my link; before, only players the site didn't know yet got one). A player the site
    // doesn't know yet (no ranking name was given their Discord, on the Tournament page or by the change "discord", and none was
    // typed in an LFG game they joined before) gets a word on what to do with it; Get my link still works for anyone the DM missed
    def known(id : String) : Boolean =
        rows(Tournament.discords).groupBy(_.headOption.getOrElse("")).values.map(_.last).exists(r => r.lift(1).contains(id) || r.lift(2).contains(id)) || {
            val named = Ranking.seatNames()
            posts().values.flatMap(_.game).exists(s => s.ids.zip(s.users).exists { case (i, u) => i == id && named.contains(u) })
        }

    def welcome(p : Post, s : Started) {
        if (DiscordBot.configured) {
            val players = s.ids.zip(s.secrets).map { case (id, secret) => (id, secret, known(id)) }
            Tournament.poster.execute { () =>
                players.foreach { case (id, secret, old) =>
                    val game = p.kind.game + (if (p.kind.label.contains(": ")) " (" + p.kind.label.split(": ").last + ")" else "")
                    val text =
                        if (old)
                            "**" + p.title + "**, your " + game + " game, has started.\n" +
                            "**Your seat:** " + link(p, secret) + "\n" +
                            "Keep this link to yourself, as it plays your seat. Your turns are pinged in the game's post on the Discord server."
                        else
                            "Welcome to Clean5110! You joined **" + p.title + "**, an online game of " + game + ".\n" +
                            "**Your seat:** " + link(p, secret) + "\n" +
                            "Open it and type the name you want to play under: that name is yours on the site's rankings from then on. " +
                            "Keep this link to yourself, as it plays your seat. Your turns are pinged in the game's post on the Discord server."
                    try { if (!DiscordBot.dm(id, text)) println("LFG: no DM to a player (they may not take DMs); Get my link still works") }
                    catch { case e : Exception => println("LFG: DM failed: " + e) }
                }
            }
        }
    }

    // Discord's signature (Ed25519, of the timestamp and the body) with the application's public key
    def verified(signature : String, timestamp : String, body : Array[Byte]) : Boolean = publicKey.exists { k =>
        try {
            def hex(s : String) = s.grouped(2).map(Integer.parseInt(_, 16).toByte).toArray
            val spki = hex("302a300506032b6570032100") ++ hex(k)
            val key = java.security.KeyFactory.getInstance("Ed25519").generatePublic(new java.security.spec.X509EncodedKeySpec(spki))
            val v = java.security.Signature.getInstance("Ed25519")
            v.initVerify(key)
            v.update(timestamp.getBytes(UTF_8))
            v.update(body)
            v.verify(hex(signature))
        }
        catch {
            case e : Exception => false
        }
    }

    type J = Map[String, Any]

    def obj(x : Any) : J = x match { case m : Map[_, _] => m.asInstanceOf[J] ; case Some(v) => obj(v) ; case _ => Map() }
    def str(x : Option[Any]) = x.collect { case s : String => s }.getOrElse("")

    // an interaction (None: refused, a bad signature), and Discord's answer
    def interaction(signature : Option[String], timestamp : Option[String], body : Array[Byte]) : Option[String] = {
        if (signature.isEmpty || timestamp.isEmpty || !verified(signature.get, timestamp.get, body))
            return None

        val i = obj(Json.parse(new String(body, UTF_8)))
        val member = obj(i.get("member"))
        val user = obj(member.get("user").orElse(i.get("user")))
        val uid = str(user.get("id"))
        val name = Some(str(member.get("nick"))).filter(_.nonEmpty).orElse(Some(str(user.get("global_name"))).filter(_.nonEmpty)).getOrElse(str(user.get("username")))
        // (the server it was used in, for the commands that show less outside the site's own: Lookup.away)
        // (a command shown under another name in that server, LfgGuests' "northgard as ngul", answered by its own name)
        val raw = obj(i.get("data"))
        val used = str(raw.get("name"))
        val own = LfgGuests.of(str(i.get("guild_id"))).map(_.own(used)).getOrElse(used)
        val data = raw + ("guild_id" -> str(i.get("guild_id"))) ++ (if (own != used) Map("name" -> own) else Map())

        // (answered as in the server it came from: another server's posts, LfgGuests.scala)
        Some(try LfgGuests.current.withValue(str(i.get("guild_id"))) {
            str(i.get("type")) match {
                case "1" => "{\"type\":1}"
                // another server has only the LFG commands its row lists (LfgGuests.scala)
                case "2" if uid.nonEmpty && kinds.exists(_.command == str(data.get("name"))) && LfgGuests.of(str(i.get("guild_id"))).exists(g => !g.has(str(data.get("name")))) =>
                    privately("/" + str(data.get("name")) + " isn't offered in this server.")
                case "2" if uid.nonEmpty && kinds.exists(_.command == str(data.get("name"))) => command(str(data.get("name")), uid, name, data)
                // /mylinks answers later (MyLinks.later), as finding the games can take longer than Discord waits
                case "2" if uid.nonEmpty && str(data.get("name")) == MyLinks.name && str(i.get("token")).nonEmpty => MyLinks.later(str(i.get("application_id")), str(i.get("token")))(MyLinks.text(uid))
                // the other commands (Lookup.scala: /card), and the suggestions while their options are typed
                case "2" if uid.nonEmpty && BotCommands.of(str(data.get("name"))).nonEmpty => BotCommands.of(str(data.get("name"))).get.run(uid, name, data)
                // /root-live's start time and time zone (StartTime.scala)
                case "4" if kinds.exists(k => k.command == str(data.get("name")) && k.times) => StartTime.autocomplete(uid, data)
                case "4" => BotCommands.of(str(data.get("name"))).map(_.autocomplete(data)).getOrElse("{\"type\":8,\"data\":{\"choices\":[]}}")
                // the role picker (SelfRoles.scala): the button under its post and the menu only the member sees
                case "3" if uid.nonEmpty && str(data.get("custom_id")).startsWith("roles:") =>
                    SelfRoles.press(uid, member.get("roles").collect { case l : List[_] => l.collect { case v : String => v } }.getOrElse(Nil), str(data.get("custom_id")),
                        data.get("values").collect { case l : List[_] => l.collect { case v : String => v } }.getOrElse(Nil))
                // the tournament's Sign up button (Tournament.discordPress)
                // a turn ping's "My link" button (MyLinks.forGame)
                case "3" if uid.nonEmpty && str(data.get("custom_id")).startsWith("seatlink:") && str(i.get("token")).nonEmpty =>
                    MyLinks.later(str(i.get("application_id")), str(i.get("token")))(MyLinks.forGameText(uid, str(data.get("custom_id")).stripPrefix("seatlink:")))
                case "3" if uid.nonEmpty && str(data.get("custom_id")).startsWith("seatlink:") => MyLinks.forGame(uid, str(data.get("custom_id")).stripPrefix("seatlink:"))
                // a voice's "Tap to see" button: its message, only to whoever tapped (Voices.show)
                case "3" if str(data.get("custom_id")).startsWith("said:") => Voices.show(str(data.get("custom_id")).stripPrefix("said:"))
                // a Company of Heroes round's "Full action report" button (Casualties.show)
                case "3" if str(data.get("custom_id")).startsWith("cohreport:") => Casualties.show(str(data.get("custom_id")).stripPrefix("cohreport:"), str(i.get("application_id")), str(i.get("token")))
                case "3" if uid.nonEmpty && str(data.get("custom_id")).startsWith("tourney:") => Tournament.discordPress(uid, str(data.get("custom_id")))
                case "3" if uid.nonEmpty && str(data.get("custom_id")).startsWith("lfgs:") =>
                    LfgSetup.press(uid, str(data.get("custom_id")), data.get("values").collect { case l : List[_] => l.collect { case v : String => v } }.getOrElse(Nil), str(i.get("application_id")), str(i.get("token")))
                case "3" if uid.nonEmpty => press(uid, name, str(data.get("custom_id")), str(i.get("application_id")), str(i.get("token")),
                    data.get("values").collect { case l : List[_] => l.collect { case v : String => v } }.getOrElse(Nil), str(i.get("channel_id")), str(obj(i.get("message")).get("id")),
                    member.get("roles").collect { case l : List[_] => l.collect { case v : String => v } }.getOrElse(Nil))
                case _ => privately("That isn't something I know.")
            }
        }
        catch {
            case e : Exception =>
                println("LFG: interaction failed: " + e)
                privately("Something went wrong on the server.")
        })
    }

    // /root (or /northgard) [players] [title] [options]: a new post, its host already in
    def command(cmd : String, uid : String, name : String, data : J) : String = synchronized {
        val options = data.get("options").collect { case l : List[_] => l.map(obj) }.getOrElse(Nil).map(o => str(o.get("name")) -> o.get("value").orNull).toMap
        // the mode: one of the command's kinds, the first by default
        val k = options.get(kindsOf(cmd).head.modeName).flatMap(v => Option(v)).collect { case v : String => v }.flatMap(m => kindsOf(cmd).find(_.meta == m)).getOrElse(kindsOf(cmd).head)
        import k.{minSeats, maxSeats}
        val size = options.get("players").map(v => str(Option(v)).toIntOption.getOrElse(k.size)).getOrElse(k.size).max(minSeats).min(maxSeats)
        val title = Some(clean(str(options.get("title").flatMap(Option(_))).replace("*", "").replace("~", "").replace("`", ""))).filter(_.nonEmpty).getOrElse(randomTitle(k))
        // the setup panel, with every option, once the site has sent them (LfgSetup.scala); else the post with the site's defaults
        val picks = LfgSetup.sections(k).map(_._1).flatMap(n => options.get(n).flatMap(v => Option(v)).collect { case v : String => v }.toList.flatMap(v => LfgSetup.translate(k, n, v)))
        // the start time (StartTime.scala), for a command that takes one
        val start = if (k.times) StartTime.of(uid, options) else None
        start.foreach(s => s.left.foreach(e => return privately(e + " Nothing was posted: type /" + k.command + " again.")))
        val at = start.flatMap(_.toOption)
        // INVITES (2026-12-01, asked for on Discord: "invite players and avoid pinging everyone"): the members picked in invite1...invite5
        // (no bots, not the host); the post pings them instead of the role, only they can join, and the seats are the host and them
        // unless more players are given
        val bots = obj(obj(data.get("resolved")).get("users")).collect { case (id, u) if obj(u).get("bot").contains(true) => id }.toSet
        val invited = if (!k.times) Nil else (1 to invites).toList.flatMap(i => options.get("invite" + i).flatMap(Option(_)).collect { case v : String => v }).filter(v => v.nonEmpty && v != uid && !bots.contains(v)).distinct
        // /root-live's invite_role: a role pinged in place of the game's, whose members (and those invited) alone can join; never @everyone or
        // a bot's role (2026-12-03, asked for on Discord)
        val roles = obj(obj(data.get("resolved")).get("roles"))
        val inviteRole = if (!k.times) "" else options.get("invite_role").flatMap(Option(_)).collect { case v : String => v }.getOrElse("")
        if (inviteRole.nonEmpty && roles.get(inviteRole).map(obj).exists(r => str(r.get("name")) == "@everyone" || r.get("managed").contains(true)))
            return privately("That role can't be invited (not @everyone, nor a bot's). Nothing was posted.")
        // /root-live's setup "site": the bot only gathers the table and opens its thread; the host makes the game on the site
        val gather = k.times && options.get("setup").flatMap(Option(_)).contains("site")
        val seats = if (invited.isEmpty) size else (if (options.contains("players")) size else invited.size + 1).max(invited.size + 1).max(minSeats).min(maxSeats)
        if (invited.size + 1 > maxSeats)
            return privately("That's " + (invited.size + 1) + " players with you; a game takes " + maxSeats + " at most. Nothing was posted.")
        (if (k.panel && !gather) LfgSetup.open(k, uid, clean(name), seats, title, picks, at, invited, inviteRole) else None).getOrElse {
            val id = Tournament.newSecret(10)
            event("open", id, uid, clean(name), seats, title, "", k.meta, "", at.map(_.toString).getOrElse(""), invited.mkString(","), k.command, inviteRole, if (gather) "gather" else "")
            guestOpened(id)
            reply(4, announced(posts()(id)))
        }
    }

    // a team game's teams as the post shows them (free teams, 2026-12-17): the match-up, each team's players and the seats left
    def teamsLine(p : Post) = if (!p.teamsPicked) "" else {
        val half = p.size / 2
        val split = if (p.size % 2 == 0) half + "v" + half else (half + 1) + "v" + half
        val left = p.players.count(x => p.team(x._1) == "") + p.size - p.players.size
        if (p.nortTeams)
            "🤝 **Teams**: pick yours under your clan; at least two teams need players" + (if (left > 0) " (" + left + " to pick)" else "") + ".\n"
        else
            "🤝 **Teams** (" + split + "): any faction plays on either team; pick yours under your faction" + (if (left > 0) " (" + left + " to pick)" else "") + ".\n"
    }

    // the team menu of a player (or a bot, `custom` its id) in a game whose teams are picked
    def teamMenu(p : Post, u : String, custom : String) =
        if (!p.teamsPicked || !p.players.exists(_._1 == u)) Nil
        else List(LfgSetup.select(custom, "Pick your team", 1, 1, p.teamList.zipWithIndex.map { case (t, i) => (if (t.startsWith("Team ")) t else t + " team", t, p.team(u) == t,
            teamEmojiField(p, t, i), if (!p.nortTeams && historicalTeam(p.clan(u)) == t) "Your faction's own side" else "") }))
    val teamEmojis = List("🔵", "🔴", "🟢", "🟡", "🟣", "🟠")
    def teamEmoji(i : Int) = teamEmojis.lift(i).getOrElse("⬜")
    // a Company of Heroes team by its marker (the Allies' star in a laurel wreath, the Axis' winged iron cross; 2026-12-17, Garrett: "upload
    // that to the bot's emoji library and use those in the LFG posts"), as the bot's own emoji, else its colored circle
    def teamMarker(p : Post, t : String) = if (p.nortTeams) None else cohEmoji("team", t.toLowerCase)
    def teamShown(p : Post, t : String, i : Int) = teamMarker(p, t).map(e => emojiText(e)).getOrElse(teamEmoji(i))
    def teamEmojiField(p : Post, t : String, i : Int) = teamMarker(p, t).map { case (n, id, a) => ",\"emoji\":{\"id\":" + json(id) + ",\"name\":" + json(n) + ",\"animated\":" + a + "}" }
        .getOrElse(",\"emoji\":{\"name\":" + json(teamEmoji(i)) + "}")
    // a seat in the Players line: its player (or bot), its pick and its color
    def playerShown(p : Post, u : String) = (if (isBot(u)) botShown(p, u) else mention(u)) + " " + (p.clan(u) match {
        case c if !p.kind.picks.exists(_.colors) && c.nonEmpty => clanShown(p.kind, c)
        case c if p.kind.picks.exists(_.random(c).nonEmpty) || clanIcon(c).nonEmpty => clanShown(p.kind, c)
        case c => "(" + clanLabel(p.kind, c) + ")"
    }) + colorEmoji.get(p.color(u)).map(" " + _).getOrElse("")
    // the Players line; in a game whose teams are picked, a line for each team with its players, then those with no team yet
    // (2026-12-17, Garrett: "say 🔵 Allies: players xyz, 🔴 Axis: players xyz", the team after each player read as messy)
    def playersLines(p : Post) = if (!p.teamsPicked) "👥 Players: " + p.players.map(x => playerShown(p, x._1)).mkString(", ") + "\n" else {
        val of = if (!p.nortTeams && p.size % 2 == 0) "/" + p.size / 2 else ""
        val teams = p.teamList.zipWithIndex.map { case (t, i) =>
            val in = p.players.filter(x => p.team(x._1) == t)
            teamShown(p, t, i) + " **" + t + "** " + in.size + of + ": " + (if (in.isEmpty) "nobody yet" else in.map(x => playerShown(p, x._1)).mkString(", ")) + "\n" }
        val none = p.players.filter(x => p.team(x._1) == "")
        teams.mkString + (if (none.isEmpty) "" else "⚪ No team yet: " + none.map(x => playerShown(p, x._1)).mkString(", ") + "\n")
    }

    // the clan menu (only the player sees it): the clans no other player took, and the random picks; the pick edits the post
    // (its channel and message, from the button's interaction, ride in the menu's id)
    // (a seated player also gets the color menu under it: the colors no other player took, or any; kind 4 a new reply, 7 an edit of it)
    def clanMenu(p : Post, uid : String, channel : String, message : String, text : String, kind : Int = 4) = {
        val taken = p.taken(uid)
        val k = p.kind.picks.get
        val choices = k.sides.filterNot(s => taken.contains(s.value)).filter(s => k.requires(s.value).forall(taken.contains)).map(s => (s.label, s.value)) ++ k.randoms.map { case (v, l, _) => (l, v) }
        val menu = LfgSetup.select("lfg:pick:" + p.id + ":" + channel + ":" + message, "Pick your " + k.word, 1, 1,
            choices.map { case (l, v) => (l, v, p.clan(uid) == v, clanIconField(p.kind, v), "") })
        val hues = if (!k.colors || !p.players.exists(_._1 == uid)) Nil else {
            val free = colors.filterNot(p.colorsTaken(uid).contains)
            List(LfgSetup.select("lfg:color:" + p.id + ":" + channel + ":" + message, "Pick your color (optional)", 1, 1,
                (anyColor :: free).map(c => (if (c == anyColor) "Any color" else c, c, p.color(uid) == c || (c == anyColor && p.color(uid).isEmpty),
                    ",\"emoji\":{\"name\":" + json(colorEmoji.getOrElse(c, "🎨")) + "}", if (c == anyColor) "Given one of the colors left when the game starts" else ""))))
        }
        val teams = teamMenu(p, uid, "lfg:team:" + p.id + ":" + channel + ":" + message)
        reply(kind, "{\"content\":" + json(text) + ",\"flags\":64,\"components\":[" + (menu :: hues ++ teams).mkString(",") + "],\"allowed_mentions\":{\"parse\":[]}}")
    }

    // A BOT'S MENUS (only the host sees them): its side, among those no one else took and the random picks (a game whose players
    // pick one), its level (a game with more than one bot), and a button that takes it out; each pick edits the post
    // (kind 4 a new reply, 7 an edit of it)
    def botMenu(p : Post, bot : String, channel : String, message : String, text : String, kind : Int = 4) = {
        val tail = ":" + p.id + ":" + bot + ":" + channel + ":" + message
        val side = p.kind.picks.toList.map { k =>
            val taken = p.taken(bot)
            val choices = k.sides.filterNot(s => taken.contains(s.value)).filter(s => k.requires(s.value).forall(taken.contains)).map(s => (s.label, s.value)) ++ k.randoms.map { case (v, l, _) => (l, v) }
            LfgSetup.select("lfg:botside" + tail, "The bot's " + k.word, 1, 1, choices.map { case (l, v) => (l, v, p.clan(bot) == v, clanIconField(p.kind, v), "") })
        }
        val level = if (p.kind.bots.size < 2) Nil else List(LfgSetup.select("lfg:botlevel" + tail, "The bot's level", 1, 1,
            p.kind.bots.map(b => (b + " bot", b, p.level(bot) == b, ",\"emoji\":{\"name\":\"🤖\"}", botAbout(b)))))
        val remove = "{\"type\":1,\"components\":[{\"type\":2,\"style\":4,\"label\":\"Remove this bot\",\"custom_id\":" + json("lfg:botremove" + tail) + "}]}"
        val team = teamMenu(p, bot, "lfg:botteam" + tail)
        reply(kind, "{\"content\":" + json(text) + ",\"flags\":64,\"components\":[" + (side ++ team ++ level :+ remove).mkString(",") + "],\"allowed_mentions\":{\"parse\":[]}}")
    }

    // a bot level's line in the level menu
    def botAbout(b : String) = b match {
        case "Easy" => "Plays at random"
        case "Hard" => "Tries each choice and keeps the best"
        case "Robotos" => "The Hard bot, with cheats"
        case "Ironbotos" => "The Hard bot, with cheats: more Infantry and supply"
        case _ => ""
    }

    // what a bot plays, as the bot's menus say it
    def botPlaying(p : Post, bot : String) = botShown(p, bot) + (if (p.kind.clans) ", playing " + clanShown(p.kind, p.clan(bot)) else "") + onTeam(p, bot) + ", in **" + p.title + "**."
    def onTeam(p : Post, u : String) = if (p.teamsPicked && p.team(u).nonEmpty) " on the **" + p.team(u) + "** team" else ""

    // a color as the replies show it
    def colorShown(c : String) = colorEmoji.get(c).map(_ + " " + c).getOrElse("any color")

    // the pick button, what it changes, "a clan" ...; and "You play X" with the color, for a game whose players pick one
    def pickButton(k : Kind) = k.picks.map(_.button).getOrElse("Join")
    def pickWhat(k : Kind) = if (k.picks.exists(_.colors)) k.word + " or color" else k.word
    def aWord(k : Kind) = "a " + k.word
    def playing(p : Post, uid : String, c : String, h : String) = "You play " + clanShown(p.kind, c) + (if (p.kind.picks.exists(_.colors)) " with " + colorShown(h) else "") + onTeam(p.copy(clans = p.clans + (uid -> c)), uid)

    // the post edited with the bot's token, from an interaction that isn't the post's own (the clan menu)
    def editPost(channel : String, msg : String, q : Post) {
        if (channel.nonEmpty && msg.nonEmpty)
            Tournament.poster.execute { () =>
                try DiscordBot.send("PATCH", "https://discord.com/api/v10/channels/" + channel + "/messages/" + msg, message(q), DiscordBot.token)
                catch { case e : Exception => println("LFG: post not edited: " + e) }
            }
    }

    def press(uid : String, name : String, custom : String, app : String, token : String, values : List[String] = Nil, channel : String = "", messageId : String = "", roles : List[String] = Nil) : String = synchronized {
        custom.split(':').toList match {
            // a clan picked in the clan menu
            case "lfg" :: "pick" :: id :: ch :: msg :: Nil =>
                posts().get(id) match {
                    case None => privately("This game isn't known any more.")
                    case Some(p) if p.game.nonEmpty => privately("**" + p.title + "** has already started.")
                    case Some(p) if p.cancelled => privately("**" + p.title + "** was cancelled.")
                    case Some(p) =>
                        val c = values.headOption.getOrElse("")
                        val seated = p.players.exists(_._1 == uid)
                        if (!p.kind.picks.exists(_.all.contains(c)))
                            privately("That isn't " + aWord(p.kind) + " I know.")
                        else if (p.taken(uid).contains(c))
                            clanMenu(p, uid, ch, msg, "**" + clanLabel(p.kind, c) + "** was just taken. Pick another.")
                        else if (!seated && p.players.size >= p.size)
                            privately("All seats are taken.")
                        else {
                            if (seated) event("clan", id, uid, c) else event("join", id, uid, clean(name), c)
                            val q = p.copy(players = if (seated) p.players else p.players :+ (uid -> clean(name)), clans = p.clans + (uid -> c))
                            def done(text : String) = reply(7, "{\"content\":" + json(text) + ",\"components\":[],\"allowed_mentions\":{\"parse\":[]}}")
                            if (q.players.size >= q.size && q.clansPicked)
                                create(q) match {
                                    case Left(why) =>
                                        editPost(ch, msg, q)
                                        done(why)
                                    case Right(s) =>
                                        val r = q.copy(game = Some(s))
                                        editPost(ch, msg, r)
                                        announceStart(app, token, r, s)
                                        welcome(r, s)
                                        done("You play " + clanShown(p.kind, c) + " in **" + p.title + "**, which has started: your seat link is in your DMs.")
                                }
                            else {
                                editPost(ch, msg, q)
                                // the menus again, the color one now too, so the player can pick a color (or change the clan)
                                clanMenu(q, uid, ch, msg, playing(q, uid, c, q.color(uid)) + " in **" + p.title + "**." +
                                    (if (q.players.size < q.size) " The game starts when all " + q.size + " seats are taken." else "") +
                                    (if (q.kind.picks.exists(_.colors)) " Pick a color below if you want one." else " Pick again to change it."), 7)
                            }
                        }
                }
            // a team picked in the team menu (free teams: only seated players in a team game get it)
            case "lfg" :: "team" :: id :: ch :: msg :: Nil =>
                posts().get(id) match {
                    case None => privately("This game isn't known any more.")
                    case Some(p) if p.game.nonEmpty => privately("**" + p.title + "** has already started.")
                    case Some(p) if p.cancelled => privately("**" + p.title + "** was cancelled.")
                    case Some(p) if !p.players.exists(_._1 == uid) => privately("Pick your " + p.kind.word + " first, to join.")
                    case Some(p) =>
                        val t = values.headOption.getOrElse("")
                        if (!p.teamList.contains(t))
                            privately("That isn't a team I know.")
                        else {
                            event("team", id, uid, t)
                            val q = p.copy(sides = p.sides + (uid -> t))
                            editPost(ch, msg, q)
                            clanMenu(q, uid, ch, msg, playing(q, uid, q.clan(uid), q.color(uid)) + " in **" + p.title + "**.", 7)
                        }
                }
            // a color picked in the color menu (only seated players get it)
            case "lfg" :: "color" :: id :: ch :: msg :: Nil =>
                posts().get(id) match {
                    case None => privately("This game isn't known any more.")
                    case Some(p) if p.game.nonEmpty => privately("**" + p.title + "** has already started.")
                    case Some(p) if p.cancelled => privately("**" + p.title + "** was cancelled.")
                    case Some(p) if !p.players.exists(_._1 == uid) => privately("Pick your " + p.kind.word + " first, to join.")
                    case Some(p) =>
                        val c = values.headOption.getOrElse("")
                        if (c != anyColor && !colors.contains(c))
                            privately("That isn't a color I know.")
                        else if (p.colorsTaken(uid).contains(c))
                            clanMenu(p, uid, ch, msg, "**" + c + "** was just taken. Pick another.", 7)
                        else {
                            val h = if (c == anyColor) "" else c
                            event("color", id, uid, h)
                            val q = p.copy(hues = if (h.isEmpty) p.hues - uid else p.hues + (uid -> h))
                            editPost(ch, msg, q)
                            clanMenu(q, uid, ch, msg, playing(q, uid, q.clan(uid), h) + " in **" + p.title + "**.", 7)
                        }
                }
            // a bot's side or level picked, or the bot taken out, in its menus (only the host)
            case "lfg" :: what :: id :: bot :: ch :: msg :: Nil if what == "botside" || what == "botlevel" || what == "botremove" || what == "botteam" =>
                posts().get(id) match {
                    case None => privately("This game isn't known any more.")
                    case Some(p) if p.game.nonEmpty => privately("**" + p.title + "** has already started.")
                    case Some(p) if p.cancelled => privately("**" + p.title + "** was cancelled.")
                    case Some(p) if p.host != uid => privately("Only the host (" + mention(p.host) + ") can change the bots.")
                    case Some(p) if !p.botSeats.exists(_._1 == bot) => reply(7, "{\"content\":\"That bot isn't in the game any more.\",\"components\":[],\"allowed_mentions\":{\"parse\":[]}}")
                    case Some(p) =>
                        val v = values.headOption.getOrElse("")
                        what match {
                            case "botremove" =>
                                event("leave", id, bot)
                                editPost(ch, msg, p.copy(players = p.players.filter(_._1 != bot), clans = p.clans - bot, sides = p.sides - bot))
                                reply(7, "{\"content\":" + json("The " + p.level(bot) + " bot was taken out of **" + p.title + "**.") + ",\"components\":[],\"allowed_mentions\":{\"parse\":[]}}")
                            case "botteam" if !p.teamList.contains(v) => privately("That isn't a team I know.")
                            case "botteam" =>
                                event("team", id, bot, v)
                                val q = p.copy(sides = p.sides + (bot -> v))
                                editPost(ch, msg, q)
                                botMenu(q, bot, ch, msg, botPlaying(q, bot), 7)
                            case "botlevel" if !p.kind.bots.contains(v) => privately("That isn't a bot I know.")
                            case "botlevel" =>
                                event("botlevel", id, bot, v)
                                val q = p.copy(players = p.players.map(x => if (x._1 == bot) (bot, v) else x))
                                editPost(ch, msg, q)
                                botMenu(q, bot, ch, msg, botPlaying(q, bot), 7)
                            case _ if !p.kind.picks.exists(_.all.contains(v)) => privately("That isn't " + aWord(p.kind) + " I know.")
                            case _ if p.taken(bot).contains(v) => botMenu(p, bot, ch, msg, "**" + clanLabel(p.kind, v) + "** was just taken. Pick another.", 7)
                            case _ =>
                                event("clan", id, bot, v)
                                val q = p.copy(clans = p.clans + (bot -> v))
                                editPost(ch, msg, q)
                                botMenu(q, bot, ch, msg, botPlaying(q, bot), 7)
                        }
                }
            // (a post with a start time whose place isn't known, the one posted with no panel, is placed by any button on it)
            case "lfg" :: action :: id :: Nil if channel.nonEmpty && messageId.nonEmpty && posts().get(id).exists(p => p.start.nonEmpty && p.where.isEmpty) =>
                event("where", id, channel, messageId)
                press(uid, name, custom, app, token, values, channel, messageId, roles)
            case "lfg" :: action :: id :: Nil =>
                posts().get(id) match {
                    case None => privately("This game isn't known any more.")
                    case Some(p) =>
                        val host = p.host == uid
                        val seated = p.players.exists(_._1 == uid)
                        def update(q : Post) = reply(7, message(q))
                        def start(q : Post) = if (q.gather) gatherTable(q, app, token, channel, messageId) else create(q) match {
                            case Left(why) => privately(why)
                            case Right(s) =>
                                val r = q.copy(game = Some(s))
                                announceStart(app, token, r, s)
                                welcome(r, s)
                                update(r)
                        }

                        (action, p.game) match {
                            case ("join" | "clan", None) if !seated && !p.mayJoin(uid, roles) && !p.cancelled && p.gathered.isEmpty =>
                                privately("**" + p.title + "** is invite-only: only " + (if (p.invites && p.inviteRole.nonEmpty) "the players and the role its host invited" else if (p.invites) "the players its host invited" else "the members of the role its host invited") + " can join.")
                            case (_, None) if p.gathered.nonEmpty => privately("**" + p.title + "** is gathered" + p.gathered.filter(_.nonEmpty).map(t => ": its thread is <#" + t + ">").getOrElse("") + ".")
                            case ("link", Some(s)) =>
                                s.ids.indexOf(uid) match {
                                    case -1 => privately("You aren't playing in **" + p.title + "**. Watch it: <" + link(p, s.spectate) + ">")
                                    case i => privately("Your seat in **" + p.title + "**: " + link(p, s.secrets(i)) + "\nKeep this link to yourself: it plays your seat. Your game is also under Play Online once you type a ranking name in it.")
                                }
                            case (_, Some(_)) => privately("**" + p.title + "** has already started.")
                            case (_, None) if p.cancelled => privately("**" + p.title + "** was cancelled.")
                            case ("join" | "clan", None) if p.kind.clans && seated => clanMenu(p, uid, channel, messageId, "Pick your " + pickWhat(p.kind) + " for **" + p.title + "** (now " +
                                (if (p.clan(uid).isEmpty) clanLabel(p.kind, "") else clanShown(p.kind, p.clan(uid))) + (if (p.kind.picks.exists(_.colors)) " with " + colorShown(p.color(uid)) else "") + ").")
                            case ("clan", None) if p.kind.clans => privately("Press **" + pickButton(p.kind) + "** first.")
                            case ("join", None) if p.kind.clans && p.players.size < p.size => clanMenu(p, uid, channel, messageId, "Pick your " + p.kind.word + " to join **" + p.title + "**.")
                            case ("join", None) if seated => privately("You're already in.")
                            case ("join", None) if p.players.size >= p.size => privately("All seats are taken.")
                            case ("join", None) =>
                                event("join", id, uid, clean(name))
                                val q = p.copy(players = p.players :+ (uid -> clean(name)))
                                if (q.players.size >= q.size && q.clansPicked) start(q) else update(q)
                            case ("leave", None) if host => privately("You're the host: press **Cancel** to call the game off.")
                            case ("leave", None) if !seated => privately("You haven't joined.")
                            case ("leave", None) =>
                                event("leave", id, uid)
                                update(p.copy(players = p.players.filter(_._1 != uid), clans = p.clans - uid, hues = p.hues - uid, sides = p.sides - uid))
                            case ("start", None) if !host => privately("Only the host (" + mention(p.host) + ") can start the game early.")
                            case ("start", None) if p.players.size < p.kind.minSeats => privately("At least " + p.kind.minSeats + " players are needed.")
                            case ("start", None) if !p.clansPicked => privately("Not everyone has " + aWord(p.kind) + " yet: " + p.players.filter(x => p.clan(x._1).isEmpty).map(x => mention(x._1)).mkString(", ") + " (press **" + pickButton(p.kind) + "**).")
                            case ("start", None) => start(p)
                            // BOTS (2026-12-14): the host adds one to an empty seat, playing the kind's random pick at its first level, and gets
                            // its menus (botMenu); with every seat taken the host presses Start. Remove bot takes out the last one added
                            case ("addbot" | "removebot", None) if !p.kind.botsAllowed => privately("Bots can't play in this game.")
                            case ("addbot" | "removebot", None) if !host => privately("Only the host (" + mention(p.host) + ") can add or remove bots.")
                            case ("addbot", None) if p.players.size >= p.size => privately("All seats are taken.")
                            case ("addbot", None) =>
                                val bot = p.nextBot
                                val side = if (p.kind.clans) p.kind.botSide else ""
                                event("join", id, bot, p.kind.bots.head, side)
                                val q = p.copy(players = p.players :+ (bot -> p.kind.bots.head), clans = if (side.isEmpty) p.clans else p.clans + (bot -> side))
                                // (never started by the bot taking the last seat: the host picks what it plays and its level, then presses Start)
                                if (p.kind.clans || p.kind.bots.size > 1) {
                                    editPost(channel, messageId, q)
                                    botMenu(q, bot, channel, messageId, botPlaying(q, bot) + " Pick what it plays below, or take it out." + (if (q.players.size >= q.size) " Every seat is taken: press **Start** once it's set." else ""))
                                }
                                else
                                    update(q)
                            case ("removebot", None) if p.botSeats.isEmpty => privately("There's no bot to remove.")
                            case ("removebot", None) =>
                                val bot = p.botSeats.last._1
                                event("leave", id, bot)
                                update(p.copy(players = p.players.filter(_._1 != bot), clans = p.clans - bot, sides = p.sides - bot))
                            case ("cancel", None) if !host => privately("Only the host (" + mention(p.host) + ") can cancel the game.")
                            case ("cancel", None) =>
                                event("cancel", id)
                                update(p.copy(cancelled = true))
                            case _ => privately("That isn't something I know.")
                        }
                }
            case _ => privately("That isn't something I know.")
        }
    }

    // a command's registration: its kinds' mode, players, title and options
    // shown: the name it has in the server it is registered in (LfgGuests' "northgard as ngul")
    def commandJson(cmd : String, shown : String = "") : String = {
        val kk = kindsOf(cmd)
        val k = kk.head
        // (Discord refuses the whole list when any description is over 100 characters, 2026-12-03: so each option's is cut to 100, as
        // /arcs's setup_card and politics went over on 2026-12-08 and no command was registered again until 2026-12-11)
        // the mode, for a command with several kinds; each option once, with the first kind's choices
        // (one the command asks for, modeAsked, is required and so first: Discord wants the required options first)
        val modeOption = if (kk.size < 2) "" else "{\"type\":3,\"name\":" + json(k.modeName) + ",\"description\":" + json(if (k.modeHelp.nonEmpty) k.modeHelp else "Standard (clans picked on Join) or Adset (a clan draft); standard if not given") + ",\"required\":" + k.modeAsked + ",\"choices\":[" +
            kk.map(x => "{\"name\":" + json(if (x.mode.nonEmpty) x.mode else if (x.clans) "Standard" else x.label.split(": ").last) + ",\"value\":" + json(x.meta) + "}").mkString(",") + "]}"
        val mode = if (modeOption.isEmpty || k.modeAsked) "" else "," + modeOption
        val asked = if (modeOption.nonEmpty && k.modeAsked) modeOption + "," else ""
        val opts = kk.flatMap(LfgSetup.commandOptions).foldLeft(List[(String, String, List[(String, String)])]()) { case (l, o) => if (l.exists(_._1 == o._1)) l else l :+ o }
        "{\"name\":" + json(if (shown.nonEmpty) shown else k.command) + ",\"type\":1,\"description\":" + json(k.description) + ",\"options\":[" + asked +
        "{\"type\":4,\"name\":\"players\",\"description\":\"How many players (" + kk.map(_.minSeats).min + " to " + kk.map(_.maxSeats).max + (if (kk.map(k => (k.minSeats, k.maxSeats)).distinct.size > 1) ", " + (if (kk.last.meta == "arcs-br") "the campaign" else "the " + kk.last.mode) + " " + kk.last.minSeats + " to " + kk.last.maxSeats else "") + ", " + k.size + " if not given)\",\"required\":false,\"min_value\":" + kk.map(_.minSeats).min + ",\"max_value\":" + kk.map(_.maxSeats).max + "}," +
        "{\"type\":3,\"name\":\"title\",\"description\":\"The game's name (a random one if not given)\",\"required\":false,\"max_length\":32}" + mode +
        (if (k.times) ",{\"type\":3,\"name\":\"setup\",\"description\":\"Who sets it up: the bot (a setup panel), or the host on the site (the bot gathers the table)\",\"required\":false,\"choices\":[{\"name\":\"The bot (setup panel)\",\"value\":\"bot\"},{\"name\":\"The host on the site (the bot gathers the table and opens a thread)\",\"value\":\"site\"}]}" +
            ",{\"type\":8,\"name\":\"invite_role\",\"description\":\"Invite a role: the post pings it, not the Root role, and only its members can join\",\"required\":false}" else "") +
        (if (k.times) StartTime.registration + (1 to invites).map(i => ",{\"type\":6,\"name\":\"invite" + i + "\",\"description\":\"" + (if (i == 1) "Invite a player: the post pings only those invited, and only they can join" else "Invite another player") + "\",\"required\":false}").mkString else "") +
        opts.map { case (n, d, cc) =>
            ",{\"type\":3,\"name\":" + json(n) + ",\"description\":" + json(LfgSetup.cut(d + " (the site's default if not given)", 100)) + ",\"required\":false,\"choices\":[" +
            cc.map { case (label, value) => "{\"name\":" + json(LfgSetup.cut(label, 100)) + ",\"value\":" + json(value) + "}" }.mkString(",") + "]}"
        }.mkString + "]}"
    }

    // the commands (/root, /northgard, and BotCommands.all's: /card) in the Discord server, with the bot's token; the application is the bot's own. A PUT sets every
    // command the server has, so they all go together
    def register() : String = {
        (DiscordBot.token, DiscordBot.guild) match {
            case (None, _) => "not registered: no bot token (the change bot <token>)"
            case (_, None) => "not registered: no Discord server (a webhook, or the change guild <id>)"
            case (Some(t), Some(g)) =>
                try {
                    val app = DiscordBot.get("https://discord.com/api/v10/oauth2/applications/@me", Some(t)).map(b => str(obj(Json.parse(b)).get("id"))).filter(_.nonEmpty)
                    app match {
                        case None => "not registered: Discord didn't give the bot's application"
                        case Some(a) =>
                            val command = kinds.map(_.command).distinct.map(c => commandJson(c)).++(BotCommands.all.filterNot(_.global).map(_.registration)).mkString("[", ",", "]")
                            // the global ones (/card, /rule, /mylinks, /newcode) for every server the bot is in and DMs; not in the server's own list
                            // too, or the server would show each twice (2026-12-16)
                            val global = BotCommands.all.filter(_.global).map(_.globalRegistration).mkString("[", ",", "]")
                            val here = DiscordBot.send("PUT", "https://discord.com/api/v10/applications/" + a + "/guilds/" + g + "/commands", command, Some(t)).nonEmpty
                            val everywhere = DiscordBot.send("PUT", "https://discord.com/api/v10/applications/" + a + "/commands", global, Some(t)).nonEmpty
                            // the other servers' LFG commands (LfgGuests.scala), a server turned off getting none
                            // (and /roles where the server has roles of its own for members to pick, SelfRoles.scala)
                            val guests = (rows(LfgGuests.file).flatMap(_.lift(1)) ++ SelfRoles.guestServers).distinct.filterNot(DiscordBot.guild.contains).map { gid =>
                                val guest = LfgGuests.all().get(gid)
                                val cc = guest.toList.flatMap(_.commands).filter(c => kinds.exists(_.command == c)).distinct
                                val roles = if (SelfRoles.listedIn(gid).nonEmpty) List(SelfRoles.registration) else Nil
                                val ok = DiscordBot.send("PUT", "https://discord.com/api/v10/applications/" + a + "/guilds/" + gid + "/commands", (cc.map(c => commandJson(c, guest.map(_.named(c)).getOrElse(c))) ++ roles).mkString("[", ",", "]"), Some(t)).nonEmpty
                                if (ok) None else Some(gid)
                            }.flatten
                            (if (here) "registered" else "not registered: Discord refused it") + (if (everywhere) "; global commands registered" else "; global commands not registered: Discord refused them") +
                                (if (guests.nonEmpty) "; not registered in the other servers " + guests.mkString(", ") + " (is the bot in them, with the applications.commands scope?)" else "")
                    }
                }
                catch {
                    case e : Exception => "not registered: " + e.getClass.getSimpleName
                }
        }
    }

    // directory: the client's, where the clan icons are
    def start(directory : String) {
        assets = directory
        new Thread(() => {
            learnAll()
            // (the commands first: the first start uploads every icon, a few minutes)
            if (publicKey.nonEmpty)
                println("LFG: " + commands + " " + register())
            if (DiscordBot.configured)
                println("LFG: " + syncClanEmojis())
        }).start()
        // the start times' reminders, checked every 30 seconds
        val timer = java.util.concurrent.Executors.newSingleThreadScheduledExecutor()
        timer.scheduleAtFixedRate(() => try remind() catch { case e : Throwable => println("LFG: reminders failed: " + e) }, 30, 30, java.util.concurrent.TimeUnit.SECONDS)
    }
}
