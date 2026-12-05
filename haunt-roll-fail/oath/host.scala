package oath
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

// Headless bot games on the JVM (see HANDOFF.md): `sbt "runMain oath.Host"`, OATH_GAMES games of 2 to 6 Easy bots (default
// 20), each checking that every recorded action writes and parses back.
object Host extends hrf.host.BaseHost {
    val gaming = oath.gaming
    val path = "oath"

    type W = Faction

    override val limit = 40000

    def askBot(g : G, f : F, actions : $[UserAction]) = new BotXX(f).ask(actions, 0)(g)

    def factions = Faction.all
    def subjects = factions

    def batch = $(() => new G(Faction.all.shuffle.take(2 + scala.util.Random.nextInt(5)), $))

    def factionName(f : F) = f.name
    def nameWinner(f : F) = f.name

    def winners(a : Action)(implicit g : G) : $[Faction] = a match {
        case GameOverWonAction(_, f) => $(f)
        case _ => $()
    }

    def winnersFromFaction(f : F)(implicit g : G) = $(f)

    def serializer = oath.Serialize
    def start = StartAction(version)
    def times = sys.env.get("OATH_GAMES")./(_.toInt).|(20)
}

// `sbt "runMain oath.LogDump <players>"` plays one bot game and prints its log as text (JVM only)
object LogDump {
    def main(args : Array[String]) {
        val n = args.lift(0)./(_.toInt).|(3)
        val game = new Game(Faction.all.take(n), $)
        var continue : Continue = StartContinue
        var a : Action = StartAction(gaming.version)
        var i = 0
        while (i < 40000 && game.isOver.not) {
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
