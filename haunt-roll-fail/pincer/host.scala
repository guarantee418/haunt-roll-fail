package pincer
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

// Headless bot games on the JVM (see HANDOFF.md): `sbt "runMain pincer.Host"`, PINCER_GAMES games of 2 to 4 Easy bots
// (default 20), each checking that every recorded action writes and parses back.
object Host extends hrf.host.BaseHost {
    val gaming = pincer.gaming
    val path = "pincer"

    type W = Faction

    override val limit = 60000

    // PINCER_TUTORIAL=1 plays the Tutorial's practice game (its seating and options) and prints each kind of choice Red was offered
    // with a tip ("TIP") or without ("NO TIP")
    val tutorial = sys.env.get("PINCER_TUTORIAL") == Some("1")
    var tipsSeen = Set[String]()

    def askBot(g : G, f : F, actions : $[UserAction]) = {
        if (tutorial && f == Tutorial.side && actions.any) {
            val kinds = actions./(_.unwrap.getClass.getSimpleName).distinct.sorted.mkString(",")
            val key = Tutorial.tip(g, f, actions).any.?("TIP ").|("NO TIP ") + kinds
            if (tipsSeen.contains(key).not) { tipsSeen += key ; println(key) }
        }
        if (lnl || court)
            actions./(_.unwrap)./{
                case ReviveAction(_, _, Nil, _) => "FreeRevive"
                case a => a.getClass.getSimpleName
            }.distinct.%(n => ($("TakeLeader", "TakeLore", "StartCard", "StartFrigate", "StartRoad", "WadeRoad", "FireFirst", "BankCard", "FreeRevive") ++ court.??(courtSeen)).exists(n.startsWith)).foreach { n =>
                lnlSeen += n -> (lnlSeen.getOrElse(n, 0) + 1)
            }
        (math.random() < random).?(new BotRandom(f) : EvalBot).|(new BotXX(f)).ask(actions, 0)(g)
    }

    // PINCER_RANDOM=0.2 makes that share of the choices at random, to reach every rule
    val random = sys.env.get("PINCER_RANDOM")./(_.toDouble).|(0.0)

    // PINCER_LNL=1 plays with Leaders and Lore (leaders.scala) and counts how often the module's choices were offered
    val lnl = sys.env.get("PINCER_LNL") == Some("1")
    var lnlSeen = Map[String, Int]()
    // PINCER_COURT=1 plays with the Embassy module's Court too (court.scala), counting its choices offered
    val court = sys.env.get("PINCER_COURT") == Some("1")
    val courtSeen = $("Envoy", "FreeEnvoy", "Secure", "Intrigue", "Hostage", "Ransom", "Marque", "Intel", "EmbargoPlace", "Requisition", "Muster",
        "PressGang", "Exchange", "Defection", "Forged", "LandGrant", "Treaty", "Remount", "Westphalia", "Steal")
    override def main(args : Array[String]) {
        super.main(args)
        if (lnl || court)
            println("LNL " + lnlSeen.toList.sortBy(_._1).mkString(" "))
    }

    def factions = Faction.all
    def subjects = factions

    def batch = $(() => tutorial.?(new G(Tutorial.seating, Tutorial.options)).|(new G(factions.take(2 + scala.util.Random.nextInt(3)).shuffle, lnl.$(LeadersAndLoreOption) ++ court.$(CourtOption) ++ (lnl || court).$(EmbassyRework))))

    def factionName(f : F) = f.name
    def nameWinner(f : F) = f.name

    def winners(a : Action)(implicit g : G) : $[Faction] = a match {
        case GameOverWonAction(_, w, _) => w
        case _ => $()
    }

    def winnersFromFaction(f : F)(implicit g : G) = $(f)

    def serializer = pincer.Serialize
    def start = StartAction(version)
    def times = sys.env.get("PINCER_GAMES")./(_.toInt).|(20)
}

// `sbt "runMain pincer.Dump <steps> <players>"` plays one bot game for that many steps and prints its recorded moves,
// one a line, as a browser's local game journal holds them (to load a game in mid-play and look at it)
object Dump {
    def main(args : Array[String]) {
        val steps = args.lift(0)./(_.toInt).|(1500)
        val n = args.lift(1)./(_.toInt).|(2)
        val game = new Game(Faction.all.take(n), $)
        var continue : Continue = StartContinue
        var a : Action = StartAction(gaming.version)
        var out = $[String]()
        def milestone(c : Continue) : Boolean = c match {
            case _ : Milestone => true
            case Log(_, _, c) => milestone(c)
            case _ => false
        }
        var i = 0
        while (i < steps && game.isOver.not) {
            i += 1
            // the browser records the moves, and a Milestone's action too
            if ((a.isSoft.not && a.is[ExternalAction]) || milestone(continue))
                out :+= Serialize.write(a.unwrap)
            continue = game.performContinue(|(continue), a, false).continue
            a = Host.askFaction(game, continue)
        }
        println("DUMP-BEGIN")
        out.foreach(println)
        println("DUMP-END")
    }
}

// random choices, for PINCER_RANDOM (soft menus and ending the turn less often, so the game goes on)
class BotRandom(f : Faction) extends EvalBot {
    def eval(actions : $[UserAction])(implicit game : Game) : hrf.compute.Compute[$[ActionEval]] =
        actions./{ a => ActionEval(a, $(Evaluation(a.unwrap match {
            case _ : PeaceTermsAction | _ : TradePayAction | _ : TradeForAction => -1000
            case _ : EndTurnAction | _ : DoneUnitAction => (math.random() * 300).round.toInt - 100
            case _ => (math.random() * 400).round.toInt
        }, "random"))) }
}
