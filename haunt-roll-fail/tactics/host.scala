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
// anything else the Full Game Rules (here, in Dump and in Replay), with Commanders unless TACTICS_COMMANDERS=0; TACTICS_MAP=<id> plays that mission's map (moro, don, rivers, ardennes, frozen, moscow, moroffa); TACTICS_FACTIONS=BR,OKW (US, WM, BR, SU, OKW) the factions; TACTICS_EXPANSION=1 adds the expansion Commanders, TACTICS_BRIGADES=1 the Lost Brigades (TACTICS_BRIGADE=<id> forcing one), TACTICS_OPTIONAL=1 the optional Modular Bunkers, TACTICS_BARRICADES=1 and TACTICS_BLITZ=1 and TACTICS_PLANES=1 the 3rd printing's Barricades, Blitz Cubes and Planes, TACTICS_PRINTING=1 its new Commanders (TACTICS_COMMANDER=<id> forcing one) and Lost Brigades. TACTICS_SIDES=US:axis,WM:allies puts seats on a team (free teams).
object Rules {
    // TACTICS_FACTIONS=BR,OKW plays those two (the first goes first in the seating); US and Wehrmacht by default
    def factions : $[Faction] = sys.env.get("TACTICS_FACTIONS")./(_.split(",").toList./(x => Meta.parseFaction(x).get)).|($(US, Wehrmacht))

    def options : $[Meta.O] = (sys.env.get("TACTICS_RULES") == Some("first")).?($[Meta.O]()).|($[Meta.O](FullGameRules) ++ (sys.env.get("TACTICS_COMMANDERS") != Some("0")).$(DrawCommanders)) ++ MapChoice.all.%(_.map.id == sys.env.getOrElse("TACTICS_MAP", "")) ++ (sys.env.get("TACTICS_EXPANSION") == Some("1")).$(ExpansionCommanders) ++ (sys.env.get("TACTICS_BRIGADES") == Some("1")).$(LostBrigades) ++ (sys.env.get("TACTICS_BAN") == Some("1")).$(BanOneOfFour) ++ (sys.env.get("TACTICS_OPTIONAL") == Some("1")).$(OptionalMapFeatures) ++ (sys.env.get("TACTICS_BARRICADES") == Some("1")).$(Barricades) ++ (sys.env.get("TACTICS_BLITZ") == Some("1")).$(BlitzCubes) ++ (sys.env.get("TACTICS_PLANES") == Some("1")).$(Planes) ++ (sys.env.get("TACTICS_TRANSPORTS") == Some("1")).$(TroopTransports) ++ (sys.env.get("TACTICS_PRINTING") == Some("1")).$(ThirdPrintingCommanders, ThirdPrintingBrigades) ++ $(TeamRetreatPoints, BookletMaps, NoEdgeHalfHexes, MultiHexMoves) ++ (sys.env.get("TACTICS_OLD_DIE") != Some("1")).$(SecondEditionDie) ++ (sys.env.get("TACTICS_OLD_TRAPS") != Some("1")).$(AssaultDefenses) ++ (sys.env.get("TACTICS_OLD_ARCS") != Some("1")).$(ArcFromFront) ++ (sys.env.get("TACTICS_OLD_ARCS") != Some("1") && sys.env.get("TACTICS_OLD_HEAVY_ARCS") != Some("1")).$(HeavyArcFromFront) ++ (sys.env.get("TACTICS_OLD_SMOKE") != Some("1")).$(SmokeByTheBook) ++ (sys.env.get("TACTICS_OLD_COMMAND") != Some("1")).$(CommandMarkerEachRound) ++ (sys.env.get("TACTICS_OLD_FLAK88") != Some("1")).$(Flak88BothUpgrades) ++ (sys.env.get("TACTICS_OLD_KING_TIGER") != Some("1")).$(KingTigerThreeAP) ++ (sys.env.get("TACTICS_OLD_FORWARD_SLOW") != Some("1")).$(ForwardSpawnSlow) ++ (sys.env.get("TACTICS_OLD_EXIT") != Some("1")).$(PickPassengerExit) ++ (sys.env.get("TACTICS_OLD_EXIT") != Some("1") && sys.env.get("TACTICS_OLD_SPAWN_EXIT") != Some("1")).$(PassengerExitInSpawn) ++ (sys.env.get("TACTICS_OLD_RETREAT") != Some("1")).$(PickBuildingRetreat) ++ (sys.env.get("TACTICS_OLD_THROUGH") != Some("1")).$(ThroughUnitsInARow) ++ (sys.env.get("TACTICS_OLD_HEAVY_THROUGH") != Some("1")).$(HeavyTurnThroughUnits) ++ (sys.env.get("TACTICS_OLD_SPAWNS") != Some("1")).$(MoroRiverSpawnAreas, MirroredSpawnAreas, MoroRiverPointErratum) ++ (sys.env.get("TACTICS_OLD_EDGES") != Some("1")).$(EdgesBlockSight) ++ (sys.env.get("TACTICS_OLD_WATCH") != Some("1")).$(OverwatchSmokeBlocks) ++ (sys.env.get("TACTICS_OLD_EDGES") != Some("1") && sys.env.get("TACTICS_EDGES_BLOCK") != Some("1")).$(BuildingEdgesSee) ++ (sys.env.get("TACTICS_OLD_EDGES") != Some("1") && sys.env.get("TACTICS_SMOKE_EDGES_BLOCK") != Some("1")).$(SmokeEdgesSee) ++ (sys.env.get("TACTICS_OLD_DEFENSES") != Some("1")).$(TwoDefensesPerCP) ++ (sys.env.get("TACTICS_OLD_FALL_BACK") != Some("1")).$(ForcedRetreatTowardPoint) ++ (sys.env.get("TACTICS_OLD_SANDBAGS") != Some("1")).$(NoSandbagsWhenAssaulted) ++ (sys.env.get("TACTICS_OLD_RETREATS") != Some("1")).$(OneRetreatPerRound) ++ (sys.env.get("TACTICS_OLD_TEAM_INCOME") != Some("1")).$(TeamPointIncome) ++ (sys.env.get("TACTICS_IRON_OLD_CP") != Some("1")).$(IronbotosFiveCP) ++ (sys.env.get("TACTICS_IRON_OLD_SPAWNS") != Some("1")).$(IronbotosOverflow) ++ (sys.env.get("TACTICS_IRON_OLD_SPEED") != Some("1")).$(IronbotosFreeSpeed) ++ (sys.env.get("TACTICS_OLD_SPAWNS") != Some("1")).$(BlackGoldSpawnAreas) ++ (sys.env.get("TACTICS_OLD_FALL_BACK_FACING") != Some("1")).$(FallBackFacing) ++ (sys.env.get("TACTICS_OLD_EDGES") != Some("1") && sys.env.get("TACTICS_OLD_CROSSED_EDGES") != Some("1")).$(CrossedEdgesBlock) ++ (sys.env.get("TACTICS_OLD_ASSAULT_THROUGH") != Some("1")).$(AssaultThroughUnits) ++ sys.env.get("TACTICS_IRON")./~(_.split(",").toList./~(x => Meta.parseFaction(x))./(IronbotosOption(_))) ++ sys.env.get("TACTICS_HOST")./~(x => Meta.parseFaction(x))./(HostOption(_)) ++ sys.env.get("TACTICS_SIDES")./~(_.split(",").toList./~(x => x.split(":").toList match { case f :: t :: Nil => Meta.parseFaction(f)./(SideOption(_, t == "axis")) ; case _ => None }))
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

    // with TACTICS_FORCE=DefenseAssaultAction, how each Assault on a Battlefield Defense ended ("DEFENSE ...")
    var defensesSeen = Map[Squad, Hex]()
    var ironStartSeen = false

    def askBot(g : G, f : F, actions : $[UserAction]) = {
        if (force.has("DefenseAssaultAction")) {
            val asked = actions./(_.unwrap).collect { case FallBackAction(_, u, _, _) => u }
            val pending = defensesSeen.filter { case (u, _) => g.falling.contains(u) || asked.contains(u) }
            defensesSeen.foreach { case (u, at) =>
                if (g.defAssaults.contains(u).not && pending.contains(u).not)
                    println("DEFENSE " + u.utype.name + Board.traps.has(at).??(" (map trap)") + " " + g.pos.get(u)./(h => (h != at).?("fell back to " + h.name).|("holds " + h.name)).|("destroyed"))
            }
            defensesSeen = g.defAssaults.keys.%(g.pos.contains)./(u => u -> g.pos(u)).toMap ++ pending
        }
        // TACTICS_FALLBACK=1 prints each forced Retreat (ForcedRetreatTowardPoint) that asks where to fall back ("FALLBACK ...")
        if (sys.env.get("TACTICS_FALLBACK").contains("1"))
            actions./(_.unwrap).collect { case FallBackAction(_, u, h, _) => (u, h) }.groupBy(_._1).foreach { case (u, l) =>
                println("FALLBACK " + u.utype.name + " from " + g.where(u).name + " to one of " + l.map(x => x._2.name).mkString(", "))
            }
        // TACTICS_FREE_SLOW=1 takes a free spawn outside the Spawn Area whenever offered and prints the unit's CP cap for its next round
        // ("FREE SLOW ..."), to check ForwardSpawnSlow
        if (sys.env.get("TACTICS_FREE_SLOW").contains("1")) {
            freeSeen.filter { case (u, r) => g.round == r && g.phase == "Maneuver" && g.pos.contains(u) }.foreach { case (u, r) =>
                println("FREE SLOW " + u.faction.short + " " + u.utype.name + " Slow " + u.utype.slow + " cap " + g.cap(u))
                freeSeen -= u
            }
            g.units(f).%(u => g.pos.contains(u) && g.slowed.get(u).has(g.round + 1) && freeSeen.contains(u).not && g.phase != "Maneuver")./(u => freeSeen += u -> (g.round + 1))
        }
        // TACTICS_IRON_TRACE=1 prints Ironbotos's placements and free Speed Dice as offered ("IRON ..."), to check IronbotosOverflow and IronbotosFreeSpeed
        if (sys.env.get("TACTICS_IRON_TRACE").contains("1"))
            actions./(_.unwrap).collect {
                case StartPlaceAction(e, _, h, n) if g.ironbotos.has(e) => "start " + e.short + " #" + (n + 1) + " " + h.name + (Board.spawn(g.team(e)).has(h).?(" in").|(" OUT"))
                case IronFreeSpawnAction(e, _, h, _) => "free " + e.short + " " + h.name + (Board.spawn(g.team(e)).has(h).?(" in").|(" OUT"))
                case IronSpeedPickAction(e, u, _) => "speed " + e.short + " round " + g.round + " " + g.units(e).num + " units, " + g.ironSpeedTargets(e).num + " targets"
            }.distinct.foreach(x => println("IRON " + x))
        if (sys.env.get("TACTICS_IRON_TRACE").contains("1") && g.round == 1 && g.phase == "Maneuver" && ironStartSeen.not) {
            ironStartSeen = true
            g.setup.foreach(e => println("IRON start " + e.short + (g.ironbotos.has(e).?(" (Ironbotos)").|("")) + ": " + g.units(e).%(g.pos.contains)./(u => Board.spawn(g.team(e)).has(g.where(u)).?("in").|("OUT")).groupBy(x => x).map { case (k, l) => l.num + " " + k }.mkString(", ")))
        }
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
        forced(g, f, actions)./(a => hrf.compute.Just(a) : hrf.compute.Compute[UserAction]).|((hard.contains(f.short) || hard.contains("all") || g.ironbotos.has(f)).?(new BotHard(f) : EvalBot).|(new BotXX(f)).ask(actions, 0)(g))
    }

    // TACTICS_HARD=US,WM (or all): those seats are played by the Hard bot (bot-hard.scala), the others by Easy; TACTICS_IRON=US,WM
    // plays those seats by Ironbotos (ironbotos.scala), the Hard bot with cheats
    val hard = sys.env.get("TACTICS_HARD")./(_.split(",").toList).|(Nil)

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

    var freeSeen = Map[Squad, Int]()

    def forced(g : G, f : F, actions : $[UserAction]) : |[UserAction] = forcedCommander(g, f, actions) || sys.env.get("TACTICS_FREE_SLOW").contains("1").??(actions./(_.unwrap).collectFirst {
        case a @ FreeSpawnAction(_, _, h) if Board.spawn(g.team(f)).has(h).not => a
    }./{ a => println("FREE FORWARD " + f.short + " " + Serialize.write(a)) ; a }) || (force.any).??(g.explode(actions, false, None).find(a => force.contains(a.unwrap.getClass.getSimpleName) || (force.contains("Aircraft") && (a.unwrap match {
        case SpawnMenuAction(_, _ : Aircraft) | SpawnAction(_, _ : Aircraft, _) => true
        case TargetAction(_, u, _, d, _, _) => u.kind == Plane && d == u.utype.alt
        case _ => false
    }) || (a.unwrap match {
        case SpawnMenuAction(_, t) => force.contains("Unit:" + t.id)
        case UpgradeAction(_, _, _, e) => force.contains("Effect:" + e)
        case UpgradesMenuAction(f) => force.exists(_.startsWith("Effect:")) && g.upgrades(f).exists { case (_, _, e) => force.contains("Effect:" + e) }
        case SpawnAction(_, t, _) => force.contains("Unit:" + t.id)
        case _ => false
    })))./{ a => if (a.isSoft.not) println("FORCED " + f.short + " " + Serialize.write(a.unwrap)) ; a }) || brigade.%(_.faction == f.base)./~{ b =>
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

    // with each game's final VP and round ("SCORE OKW=29 US=10 round 5")
    def winnersFromFaction(f : F)(implicit g : G) = {
        println("SCORE " + g.setup./(e => e.short + "=" + g.states(e).stock(VP)).mkString(" ") + " round " + g.round)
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
            val w = (c.map.booklet.any || c.map.bookletPoints.any).?(c.map.withBooklet).|(c.map).withoutHalves
            val m = (c.map match {
                case MoroRiver => |(MoroRiverSpawns.areas)
                case BetweenTwoRivers => |(MirroredSpawns.rivers)
                case FrozenLake => |(MirroredSpawns.frozen)
                case BlackGold => |(BlackGoldSpawns.areas)
                case _ => None
            })./(w.withAreas).|(w) match {
                case m if c.map == MoroRiver => m.withPoints(MoroRiverErratum.points)
                case m => m
            }
            val teams = m.areas.any.?(m.areas.num).|(2)
            val spawns = 0.until(teams).$./(t => m.spawn(t)./(h => m.x(h).round + "," + m.y(h).round).mkString(";"))
            val points = m.points.toList./{ case (h, l) => m.x(h).round + "," + m.y(h).round + "," + l./(_.id).mkString("+") }.mkString(";")
            println("MAP\t" + c + "\t" + m.image + "\t" + m.width + "\t" + m.height + "\t" + spawns.mkString("|") + "\t" + points)
        }
    }
}
