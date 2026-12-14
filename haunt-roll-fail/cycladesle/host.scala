package cycladesle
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

// Headless bot games on the JVM (see HANDOFF.md): `sbt "runMain cycladesle.Host"`, CYCLADESLE_GAMES games of 3 to 5 Easy bots
// (default 20), each checking that every recorded action writes and parses back.
object Host extends hrf.host.BaseHost {
    val gaming = cycladesle.gaming
    val path = "cycladesle"

    type W = Faction

    override val limit = 60000

    // CYCLADESLE_RANDOM=0.3 makes that share of the choices at random, to reach every rule
    val random = sys.env.get("CYCLADESLE_RANDOM")./(_.toDouble).|(0.0)

    // CYCLADESLE_NORMAL=1: Red (and its teammate) play the Normal bot, the others Easy, to compare them
    val normal = sys.env.get("CYCLADESLE_NORMAL").any

    // CYCLADESLE_TUTORIAL=1 plays the Tutorial's practice game (its seating and options) and prints each kind of choice Blue was
    // offered with a tip ("TIP") or without ("NO TIP")
    val tutorial = sys.env.get("CYCLADESLE_TUTORIAL") == Some("1")
    var tipsSeen = Set[String]()

    def askBot(g : G, f : F, actions : $[UserAction]) = {
        if (tutorial && f == Tutorial.side && actions.any) {
            val kinds = actions./(_.unwrap.getClass.getSimpleName).distinct.sorted.mkString(",")
            val key = Tutorial.tip(g, f, actions).any.?("TIP ").|("NO TIP ") + kinds
            if (tipsSeen.contains(key).not) { tipsSeen += key ; println(key) }
        }
        askBot0(g, f, actions)
    }

    def askBot0(g : G, f : F, actions : $[UserAction]) = (math.random() < random).?(new BotRandom(f) : EvalBot).|((normal && g.ally(Red, f)).?(new BotNormal(f) : EvalBot).|(new BotXX(f))).ask(actions, 0)(g)

    def factions = Faction.all
    def subjects = factions

    // CYCLADESLE_TEAMS=1: team games of 4 or 6 colours, half of them to 4 Metropolises
    val teams = sys.env.get("CYCLADESLE_TEAMS").any

    def batch = tutorial.?($(() => new G(Tutorial.seating, Tutorial.options))).|(teams.?($(() => new G(factions.take(scala.util.Random.nextBoolean().?(4).|(6)), (if (scala.util.Random.nextBoolean()) $[Meta.O](TeamsOption, FourMetropolisesOption, OfferingTrack) else $[Meta.O](TeamsOption, OfferingTrack))))).|(
        $(() => new G(factions.take(sys.env.get("CYCLADESLE_PLAYERS")./(_.toInt).|(3 + scala.util.Random.nextInt(3))), $(OfferingTrack)))))

    def factionName(f : F) = f.name
    def nameWinner(f : F) = f.name

    def winners(a : Action)(implicit g : G) : $[Faction] = a match {
        case GameOverWonAction(_, f) => $(f)
        case _ => $()
    }

    def winnersFromFaction(f : F)(implicit g : G) = $(f)

    def serializer = cycladesle.Serialize
    def start = StartAction(version)
    def times = sys.env.get("CYCLADESLE_GAMES")./(_.toInt).|(20)
}

// `sbt "runMain cycladesle.Check"`: the boards' data: neighbours both ways, every area's centre inside it
object Check {
    def main(args : Array[String]) {
        Boards.all.foreach { b =>
            println("Board " + b.name + ": " + b.lands.num + " land areas on " + b.islands.num + " islands, " + b.seas.num + " sea areas, sites " + b.lands./(b.sites).sum)
            b.data.foreach { d =>
                d.near.foreach { n => assert(b.data.exists(x => x.area.name == n && x.near.contains(d.area.name)), "one-way neighbour " + d.area.name + " " + n) }
                assert(b.areaAt(d.x, d.y).has(d.area), "centre outside " + d.area.name)
            }
        }
        println("OK")
    }
}

// `sbt "runMain cycladesle.LogDump <players> [teams]"` plays one bot game and prints its log as text (JVM only)
object LogDump {
    def main(args : Array[String]) {
        val n = args.lift(0)./(_.toInt).|(3)
        val game = new Game(Faction.all.take(n), (if (args.lift(1) == Some("teams")) $[Meta.O](TeamsOption) else $[Meta.O]()))
        var continue : Continue = StartContinue
        var a : Action = StartAction(gaming.version)
        var i = 0
        while (i < 60000 && game.isOver.not) {
            i += 1
            val r = game.performContinue(|(continue), a, false)
            r.effects.foreach {
                case PrintLog(e) => println(e.text)
                case _ =>
            }
            def walk(c : Continue) : Unit = c match {
                case Log(m, _, n) => println(m.text) ; walk(n)
                case _ =>
            }
            walk(r.continue)
            continue = r.continue
            a = Host.askFaction(game, continue)
        }
        println("STEPS " + i)
    }
}
