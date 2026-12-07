package tactics
//
//
//
//
import hrf.colmat._
import hrf.logger._
//
//
//
//

// Headless bot games on the JVM (see HANDOFF.md): `sbt "runMain tactics.Host"`, TACTICS_GAMES games of two Easy bots
// (default 20), each checking that every recorded action writes and parses back. TACTICS_RULES=first plays the First Game Rules,
// anything else the Full Game Rules (here, in Dump and in Replay), with Commanders unless TACTICS_COMMANDERS=0; TACTICS_MAP=<id> plays that mission's map (moro, don, rivers, ardennes, frozen, moscow, moroffa); TACTICS_FACTIONS=BR,OKW (US, WM, BR, SU, OKW) the factions; TACTICS_EXPANSION=1 adds the expansion Commanders, TACTICS_BRIGADES=1 the Lost Brigades (TACTICS_BRIGADE=<id> forcing one), TACTICS_OPTIONAL=1 the optional Modular Bunkers, TACTICS_BARRICADES=1 and TACTICS_BLITZ=1 and TACTICS_PLANES=1 the 3rd printing's Barricades, Blitz Cubes and Planes, TACTICS_PRINTING=1 its new Commanders (TACTICS_COMMANDER=<id> forcing one) and Lost Brigades.
object Rules {
    // TACTICS_FACTIONS=BR,OKW plays those two (the first goes first in the seating); US and Wehrmacht by default
    def factions : $[Faction] = sys.env.get("TACTICS_FACTIONS")./(_.split(",").toList./(x => Meta.parseFaction(x).get)).|($(US, Wehrmacht))

    def options : $[Meta.O] = (sys.env.get("TACTICS_RULES") == Some("first")).?($[Meta.O]()).|($[Meta.O](FullGameRules) ++ (sys.env.get("TACTICS_COMMANDERS") != Some("0")).$(DrawCommanders)) ++ MapChoice.all.%(_.map.id == sys.env.getOrElse("TACTICS_MAP", "")) ++ (sys.env.get("TACTICS_EXPANSION") == Some("1")).$(ExpansionCommanders) ++ (sys.env.get("TACTICS_BRIGADES") == Some("1")).$(LostBrigades) ++ (sys.env.get("TACTICS_OPTIONAL") == Some("1")).$(OptionalMapFeatures) ++ (sys.env.get("TACTICS_BARRICADES") == Some("1")).$(Barricades) ++ (sys.env.get("TACTICS_BLITZ") == Some("1")).$(BlitzCubes) ++ (sys.env.get("TACTICS_PLANES") == Some("1")).$(Planes) ++ (sys.env.get("TACTICS_TRANSPORTS") == Some("1")).$(TroopTransports) ++ (sys.env.get("TACTICS_PRINTING") == Some("1")).$(ThirdPrintingCommanders, ThirdPrintingBrigades) ++ $(TeamRetreatPoints, BookletMaps, NoEdgeHalfHexes, MultiHexMoves)
}

object Host extends hrf.host.BaseHost {
    val gaming = tactics.gaming
    val path = "tactics"

    type W = Faction

    override val limit = 60000

    // TACTICS_TUTORIAL=1 (or full, the second one) plays the Tutorial's practice game (its seating and options) and prints the kinds of choices the US
    // Forces were offered with no tip ("NO TIP"), and each tip once ("TIP")
    val tutorial = sys.env.get("TACTICS_TUTORIAL").exists(Set("1", "full"))
    var tipsSeen = Set[String]()

    // TACTICS_JESTS=1 prints each jest as it is noted ("JEST ..."): the Damage Phase bulletins' hits, losses and phases
    // (online.scala, good-game/Casualties.scala; 2026-12-07)
    val jests = sys.env.get("TACTICS_JESTS").contains("1")
    var jestsSeen = 0

    def askBot(g : G, f : F, actions : $[UserAction]) = {
        if (jests) {
            if (g.jests.num < jestsSeen) jestsSeen = 0
            g.jests.drop(jestsSeen).foreach(e => println("JEST " + e))
            jestsSeen = g.jests.num
        }
        if (tutorial && f == Tutorial.side && actions.any) {
            val kinds = actions./(_.unwrap.getClass.getSimpleName).distinct.sorted.mkString(",")
            Tutorial.tip(g, f, actions) match {
                case Some(_) => if (tipsSeen.contains(kinds).not) { tipsSeen += kinds ; println("TIP " + kinds) }
                case None => if (tipsSeen.contains("-" + kinds).not) { tipsSeen += "-" + kinds ; println("NO TIP " + kinds) }
            }
        }
        forced(g, f, actions)./(a => hrf.compute.Just(a) : hrf.compute.Compute[UserAction]).|(new BotXX(f).ask(actions, 0)(g))
    }

    // TACTICS_BRIGADE=<id> (with TACTICS_BRIGADES=1): each player of that brigade's faction has it among the three drawn (once the
    // draw is made, so a 0 XP one comes up in the purchases), picks it as soon as it may, and buys or builds its units whenever offered;
    // the picks and purchases are printed ("BRIGADE ...")
    val brigade = sys.env.get("TACTICS_BRIGADE")./(id => Brigade.all.find(_.id == id).get)

    // TACTICS_FORCE=BarricadeAction,... : a choice of those kinds is taken whenever offered (to exercise a rarely picked rule); Aircraft buys
    // and fires planes, Unit:<unit id> buys that unit, Effect:<effect> takes that upgrade
    val force = sys.env.get("TACTICS_FORCE")./(_.split(",").toList).|(Nil)

    // TACTICS_COMMANDER=<id> (with TACTICS_EXPANSION=1 or TACTICS_PRINTING=1 for those Commanders): each player of its faction has it among
    // the three drawn (alone, so no other is taken first) and takes its tiers whenever it may
    val commander = sys.env.get("TACTICS_COMMANDER")./(id => Commander.all.find(_.id == id).get)

    // the forced Commander alone among those drawn, and the forced Lost Brigade among those drawn (Replay does the same after each
    // action, so its moves validate)
    var boosted = Set[F]()

    def forceDraw(g : G) : Unit = {
        brigade.foreach { b =>
            g.setup.%(_.base == b.faction).foreach { f =>
                if (g.brigadeOf.contains(f).not && g.brigadesDrawn.get(f).exists(_.has(b).not))
                    g.brigadesDrawn += f -> (b +: g.brigadesDrawn(f).drop(1))
                // TACTICS_XP=n with no forced Commander: that player starts with n more XP once the brigades are drawn, to pick it early
                if (commander.none && g.brigadesDrawn.contains(f) && g.brigadeOf.contains(f).not && boosted.contains(f).not) {
                    boosted += f
                    g.states(f).stock += XP -> (g.states(f).stock(XP) + sys.env.get("TACTICS_XP")./(_.toInt).|(0))
                }
            }
        }
        forceCommander(g)
    }

    def forceCommander(g : G) = commander.foreach { c =>
        g.setup.%(_.base == c.faction).foreach { f =>
            if (g.commanderOf.contains(f).not && g.drawn.get(f).exists(_ != $(c))) {
                g.drawn += f -> $(c)
                // TACTICS_XP=n (and TACTICS_MUN=n): that player starts with n more XP (Munitions), to reach the later tiers
                g.states(f).stock += XP -> (g.states(f).stock(XP) + sys.env.get("TACTICS_XP")./(_.toInt).|(0))
                g.states(f).stock += Munitions -> (g.states(f).stock(Munitions) + sys.env.get("TACTICS_MUN")./(_.toInt).|(0))
            }
        }
    }

    def forcedCommander(g : G, f : F, actions : $[UserAction]) : |[UserAction] = commander.%(_.faction == f.base)./~{ c =>
        forceDraw(g)
        g.explode(actions, false, None).find {
            case CommanderTierAction(_, x, _) => x == c
            case _ => false
        }./{ a => println("COMMANDER " + f.short + " " + Serialize.write(a)) ; a }
    }

    def forced(g : G, f : F, actions : $[UserAction]) : |[UserAction] = forcedCommander(g, f, actions) || (force.any).??(g.explode(actions, false, None).find(a => force.contains(a.unwrap.getClass.getSimpleName) || (force.contains("Aircraft") && (a.unwrap match {
        case SpawnMenuAction(_, _ : Aircraft) | SpawnAction(_, _ : Aircraft, _) => true
        case TargetAction(_, u, _, d, _, _) => u.kind == Plane && d == u.utype.alt
        case _ => false
    }) || (a.unwrap match {
        case SpawnMenuAction(_, t) => force.contains("Unit:" + t.id)
        case UpgradeAction(_, _, _, e) => force.contains("Effect:" + e)
        case UpgradesMenuAction(f) => force.exists(_.startsWith("Effect:")) && g.upgrades(f).exists { case (_, _, e) => force.contains("Effect:" + e) }
        case SpawnAction(_, t, _) => force.contains("Unit:" + t.id)
        case _ => false
    })))) || brigade.%(_.faction == f.base)./~{ b =>
        forceDraw(g)
        val units = b.unit.any.?(b.unit.$).|(g.calledIn(f).%(t => t.builtBy.any))
        g.explode(actions, false, None).find {
            case BrigadePickAction(_, x) => x == b
            case BrigadeStartAction(_, x, _) => x == b
            // a forced brigade of more XP: no other brigade at the start
            case BrigadeStartSkipAction(_, _) => b.xp > 0
            case StartPickAction(_, t, _) => units.has(t)
            case SpawnMenuAction(_, t) => units.has(t)
            case SpawnAction(_, t, _) => units.has(t)
            case BuildMenuAction(_, t) => units.has(t)
            case EmplaceMenuAction(_, t) => units.has(t)
            case BuildAction(_, _, t, _) => units.has(t)
            case _ => false
        }./{ a => if (a.isSoft.not) println("BRIGADE " + f.short + " " + Serialize.write(a)) ; a }
    }

    def factions = Rules.factions
    def subjects = factions

    def batch = $(() => tutorial.?(new G(Tutorial.seating, (sys.env.get("TACTICS_TUTORIAL") == Some("full")).?(Tutorial.fullOptions).|(Tutorial.options))).|(new G(factions.shuffle, Rules.options)))

    def factionName(f : F) = f.name
    def nameWinner(f : F) = f.name

    def winners(a : Action)(implicit g : G) : $[Faction] = a match {
        case GameOverWonAction(_, f) => $(f)
        case _ => $()
    }

    // after each game: the VP the log accounted for (Game.logVP) by kind, "VP LOGGED", and each player whose VP the log didn't all
    // account for, "VP UNLOGGED <faction> <difference>" (2026-12-07: the log names every VP gained and why)
    var vpChecked : |[G] = None

    def winnersFromFaction(f : F)(implicit g : G) = {
        if (vpChecked.exists(_ eq g).not) {
            vpChecked = Some(g)
            println("VP LOGGED " + g.vpNotes.groupBy(_._3).toList.sortBy(_._1).map { case (k, l) => k + "=" + l.map(_._2).sum }.mkString(" ") + " | " + g.setup.map(e => e.name + "=" + g.states(e).stock(VP)).mkString(" "))
            g.setup.foreach { e =>
                val unlogged = g.states(e).stock(VP) - g.vpNotes.filter(_._1 == e).map(_._2).sum
                if (unlogged != 0)
                    println("VP UNLOGGED " + e.name + " " + unlogged)
            }
        }
        $(f)
    }

    def serializer = tactics.Serialize
    def start = StartAction(version)
    def times = sys.env.get("TACTICS_GAMES")./(_.toInt).|(20)
}

// a game's state in two lines (Dump prints it after the moves' game, Replay after replaying them, to compare)
object State {
    def print(game : Game) {
        println("ROUND " + game.round + " OVER " + game.isOver + " " + game.setup.map(f => f.name + " " + game.states(f).stock.toList.sortBy(_._1.name).map(x => x._1.name + "=" + x._2).mkString(",") + " tier " + game.states(f).tier + " units " + game.units(f).map(u => u.utype.name + "@" + game.where(u).name + ":" + game.health(u)).mkString("/")).mkString(" | "))
        println("CONTROL " + game.control.toList.sortBy(_._1.name).map(x => x._1.name + ":" + x._2.short).mkString(" "))
    }
}

// `sbt "runMain tactics.Dump <steps> [round]"` plays one bot game for that many steps (or, given a round, until damage is being
// assigned in that round) and prints its recorded moves, one a line, as a browser's local game journal holds them (to load a game
// in mid-play and look at it)
object Dump {
    def main(args : Array[String]) {
        val steps = args.lift(0)./(_.toInt).|(1500)
        val game = new Game(Rules.factions, Rules.options)
        var continue : Continue = StartContinue
        var a : Action = StartAction(gaming.version)
        var out = $[String]()
        val until = args.lift(1)./(_.toInt)
        def milestone(c : Continue) : Boolean = c match {
            case _ : Milestone => true
            case Log(_, _, c) => milestone(c)
            case _ => false
        }
        var i = 0
        while (i < steps && game.isOver.not && until.forall(r => (game.round >= r && game.phase == "Damage" && game.assignments.any).not)) {
            i += 1
            // the browser records the moves, and a Milestone's action too
            if ((a.isSoft.not && a.is[ExternalAction]) || milestone(continue))
                out :+= Serialize.write(a.unwrap)
            // the forced Commander and Lost Brigade at the same points as Replay
            Host.forceDraw(game)
            continue = game.performContinue(|(continue), a, false).continue
            a = Host.askFaction(game, continue)
        }
        State.print(game)
        println("DUMP-BEGIN")
        out.foreach(println)
        println("DUMP-END")
    }
}

// `sbt "runMain tactics.Replay <file>"` replays recorded moves (one a line, as `Dump` prints them) as a browser loading the game
// does: the forced steps go on by themselves, and each recorded move is validated against what the game expects at that point
object Replay {
    def main(args : Array[String]) {
        val moves = scala.io.Source.fromFile(args(0)).getLines().toList.filter(_.trim.nonEmpty)./(Serialize.parseAction)
        val game = new Game(Rules.factions, Rules.options)

        def auto(c : Continue) : |[Action] = c match {
            case Force(a) => |(a)
            case Then(a) => |(a)
            case Log(_, _, c) => auto(c)
            case DelayedContinue(_, c) => auto(c)
            case _ => None
        }

        var continue : Continue = game.performContinue(None, moves.head, false).continue
        var rest = moves.drop(1)
        var n = 1
        while (rest.any) {
            Host.forceDraw(game)
            auto(continue) match {
                case Some(a) =>
                    continue = game.performContinue(|(continue), a, false).continue
                case None =>
                    val a = rest.head
                    if (game.validate(continue, a).not) {
                        println("MOVE " + n + " NOT VALID: " + Serialize.write(a))
                        println("ON: " + continue)
                        sys.exit(1)
                    }
                    continue = game.performContinue(|(continue), a, false).continue
                    rest = rest.drop(1)
                    n += 1
            }
        }
        println("ALL " + moves.num + " MOVES VALID, round " + game.round + ", " + game.phase)
        State.print(game)
    }
}

// `sbt "runMain tactics.MapDump"` prints each Map choice's picture, size, Spawn Areas and Control Points (in the picture's pixels), one
// line each, for tools/map-thumbs.py, which draws the setup screen's map thumbnails
object MapDump {
    def main(args : Array[String]) {
        MapChoice.all.foreach { c =>
            val m = (c.map.booklet.any || c.map.bookletPoints.any).?(c.map.withBooklet).|(c.map).withoutHalves
            val teams = m.areas.any.?(m.areas.num).|(2)
            val spawns = 0.until(teams).$./(t => m.spawn(t)./(h => m.x(h).round + "," + m.y(h).round).mkString(";"))
            val points = m.points.toList./{ case (h, l) => m.x(h).round + "," + m.y(h).round + "," + l./(_.id).mkString("+") }.mkString(";")
            println("MAP\t" + c + "\t" + m.image + "\t" + m.width + "\t" + m.height + "\t" + spawns.mkString("|") + "\t" + points)
        }
    }
}

// `sbt "runMain tactics.LogDump [steps] [games]"` plays bot games (one by default; the host's TACTICS_* settings) and prints their logs
// as text, with TACTICS_LOG_GREP=<text> only the lines containing it (2026-12-07: to read the VP lines, "gained")
object LogDump {
    def main(args : Array[String]) {
        val steps = args.lift(0)./(_.toInt).|(60000)
        val grep = sys.env.get("TACTICS_LOG_GREP")
        def out(s : String) = if (grep.forall(s.contains)) println(s)
        0.until(args.lift(1)./(_.toInt).|(1)).foreach { _ =>
            val game = Host.batch.head()
            var continue : Continue = StartContinue
            var a : Action = StartAction(gaming.version)
            var i = 0
            while (i < steps && game.isOver.not) {
                i += 1
                Host.forceDraw(game)
                val r = game.performContinue(|(continue), a, false)
                r.effects.foreach {
                    case PrintLog(e) => out(e.text)
                    case _ =>
                }
                def walk(c : Continue) : Unit = c match {
                    case Log(m, _, n) => out(m.text) ; walk(n)
                    case _ =>
                }
                walk(r.continue)
                continue = r.continue
                a = Host.askFaction(game, continue)
            }
            println("STEPS " + i)
            State.print(game)
        }
    }
}
