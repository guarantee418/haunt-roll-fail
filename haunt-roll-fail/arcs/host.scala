package arcs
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

import scala.collection.parallel.CollectionConverters._

trait BaseHost extends hrf.host.BaseHost {
    val gaming = arcs.gaming
    val path = "arcs"

    def factionName(f : F) = f.name

    def serializer = arcs.Serialize
    def start = StartAction(version)
    def times = 1


    type W = Faction

    // ARCS_COLORS: the colors by their letters, e.g. "RWBP" (Pink in a game of any size since 2026-12-07)
    def factions = HostColors.|($(Red, White, Blue, Yellow, Pink).take(sys.env.get("ARCS_PLAYERS")./(_.toInt).|(4)))
    def subjects = factions

    def nameWinner(w : Faction) = w.name

    def winners(a : Action)(implicit g : G) = a @@ {
        case GameOverWonAction(_, f) => $(f)
    }

    def winnersFromFaction(f : F)(implicit g : G) = $(f)

    def askBot(g : G, f : F, actions: $[UserAction]) =
        if (f == Red)
            new BotEOC(f, e => new BotNew(e, false)).ask(actions, 0)(g)
        else
            new BotNew(f, true).ask(actions, 0.01)(g)

    def batch = {
        val allComb = factions.combinations(4).$
        val repeat = 1.to(20).map(_ => factions)

        def allSeatings(factions : $[Faction]) = factions.permutations.$
        def randomSeating(factions : $[Faction]) = allSeatings(factions).shuffle.head

        // ARCS_OPTIONS: options by their saved names, e.g. "Setup5PMixUp1,LostVaultsSetup"; ARCS_GAMES: how many games
        val extra = sys.env.get("ARCS_OPTIONS")./(_.split(',').$.but("")./~(Meta.parseOption)).|($)

        val setup = extra.of[SetupCardOption].any.?($).|(Meta.options.of[SetupCardOption].%(_.count.has(factions.num)).take(1))

        val base = allSeatings(factions).shuffle.take(sys.env.get("ARCS_GAMES")./(_.toInt).|(4))./(l => () => new G(l, $(
            RandomPlayerOrder,
        ) ++ setup ++ extra))

        base
    }
}

// sbt "runMain arcs.BaseGameHost" with ARCS_PLAYERS, ARCS_OPTIONS and ARCS_GAMES: bot games of the base game
object BaseGameHost extends BaseHost {
    if (sys.env.contains("ARCS_ECHO"))
        GameEcho.out = s => println("LOG " + s)

    // ARCS_TUTORIAL=1 plays the Tutorial's practice game (its seating and options) and prints each kind of choice Red was offered with
    // a tip ("TIP") or without ("NO TIP")
    val tutorial = sys.env.get("ARCS_TUTORIAL") == Some("1")
    var tipsSeen = Set[String]()

    override def askBot(g : G, f : F, actions: $[UserAction]) = {
        if (tutorial && f == Tutorial.side && actions.any) {
            val kinds = actions./(_.unwrap.getClass.getSimpleName).distinct.sorted.mkString(",")
            val key = Tutorial.tip(g, f, actions).any.?("TIP ").|("NO TIP ") + kinds
            if (tipsSeen.contains(key).not) { tipsSeen += key ; println(key) }
        }

        new BotNew(f, true).ask(actions, 0.01)(g)
    }

    override def batch = tutorial.?(1.to(sys.env.get("ARCS_GAMES")./(_.toInt).|(1)).$./(_ => () => new G(Tutorial.seating, Tutorial.options))).|(super.batch)
}

trait CampaignHost extends hrf.host.BaseHost {
    val gaming = arcs.gaming
    val path = "arcs"

    def factionName(f : F) = f.name

    def serializer = arcs.Serialize
    def start = StartAction(version)
    def times = 10


    type W = Fate

    def factions = HostColors.|($(Red, White, Blue, Yellow))
    def subjects = Fates.act1 ++ sys.env.contains("ARCS_FULL").??(Fates.act2 ++ Fates.act3)

    def nameWinner(w : Fate) = w.name

    def winners(a : Action)(implicit g : G) = a @@ {
        case GameOverWonAction(_, f) => f.past
    }

    def winnersFromFaction(f : F)(implicit g : G) = f.past

    def askBot(g : G, f : F, actions: $[UserAction]) = new BotNew(f, true).ask(actions, 0)(g)

    def batch = {
        val allComb = factions.combinations(4).$
        val repeat = 1.to(20).map(_ => factions)

        def allSeatings(factions : $[Faction]) = factions.permutations.$
        def randomSeating(factions : $[Faction]) = allSeatings(factions).shuffle.head

        // ARCS_FULL=1: the whole campaign, all three acts; ARCS_GAMES: how many games
        val acts = sys.env.contains("ARCS_FULL").?($(FullCampaign)).|($(HostTest, Act1Only))

        // ARCS_ORIGINAL=1: the first printing's cards instead of the New Campaign kit's
        val cards = sys.env.contains("ARCS_ORIGINAL").?($(OriginalCampaignCards)).|($(UpdatedCampaignCards))

        val base = allSeatings(factions).shuffle.take(sys.env.get("ARCS_GAMES")./(_.toInt).|(24))./(l => () => new G(l, $(
            RandomPlayerOrder,
        ) ++ acts ++ cards))

        base
    }

}

// sbt "runMain arcs.Host" with ARCS_FULL, ARCS_GAMES and ARCS_ECHO: bot games of the campaign
object Host extends CampaignHost {
    if (sys.env.contains("ARCS_ECHO"))
        GameEcho.out = s => println("LOG " + s)
}

object HostColors {
    def | (d : $[Faction]) : $[Faction] = sys.env.get("ARCS_COLORS") match {
        case Some(s) => s.toUpperCase.toList.map(c => List[Faction](Red, Yellow, Blue, White, Pink).find(_.toString.head == c).get)
        case None => d
    }
}
