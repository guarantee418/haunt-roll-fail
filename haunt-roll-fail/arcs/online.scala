package arcs
//
//
//
//
import hrf.colmat._
//
//
//
//

import hrf.meta._
import hrf.options._
import hrf.elem._

// THE SITE'S ONLINE FEATURES FOR ARCS (2026-12-05, asked for: "set up arcs on Discord like every other game"), after Pincer's and
// Company of Heroes': ranked or unranked games and the rankings (Meta.ranking, rankSides, rankSeat), why a seat is asked for its Discord
// turn ping (TurnReasons) and the Agitator's jests (Jests, good-game/Heckler.scala). Display and reporting only: no game records change.

// RANKED OR UNRANKED: offered only online (startSetup in hrf.scala); an unranked game counts in the stats, not in the ratings
trait RankingOption extends RankingChoice with OneOfGroup {
    val group = "Ranking".txt
    override def fold = |("Ranking")
}

case object RankedGame extends RankingOption {
    val ranked = true
    def valueOn = "Ranked".hlb
    override val explain = $(
        "Counts toward the Elo ratings and the color and turn order stats, when every seat is a person (a game with a bot never counts).",
    )
}

case object UnrankedGame extends RankingOption {
    val ranked = false
    def valueOn = "Unranked".hlb
    override val explain = $(
        "Doesn't count toward the Elo ratings or win rates; the color and turn order stats still count it.",
    )
}

object RankingOption {
    val all : $[RankingOption] = $(RankedGame, UnrankedGame)
}

object Online {
    // every player is a side of their own; the score is the Power
    def rankSides(game : Game, winners : $[Any]) : $[($[Faction], Boolean)] = game.setup./(f => $(f) -> winners.contains(f))

    def rankSeat(game : Game, f : Faction) : |[RankingSeat] = {
        implicit val g = game
        game.setup.has(f).?(RankingSeat(f.name, game.seating.indexOf(f) + 1, game.setup.num, |(f.power.toString)))
    }

    def rankFan(game : Game) : Boolean = game.options.has(UnrankedGame)
}

// WHY A SEAT IS ASKED, for its Discord turn ping (good-game/TurnPings.scala, reasonOf): "<tag>/<color>", and "/<other color>" for a
// battle on another's turn; from the choices offered, the same on every client. Each color is followed by ":<name>" once the player has
// a leader (base game) or a Fate (campaign), so the ping calls them by it, as Root's and Northgard's name the faction or clan (2026-12-08,
// asked for); before that, the color alone
object TurnReasons {
    // (spaces as '_', as a turn report's reasons are space-separated; TurnPings.reasonOf puts them back)
    // the player's current Fate, else their last one (between acts), else their leader
    def nameOf(f : Faction)(implicit game : Game) : |[String] = f.fates.lastOption./(_.name).orElse(f.past.lastOption./(_.name)).orElse(f.leader./(_.name))

    def side(f : Faction)(implicit game : Game) : String = f.short + nameOf(f)./(n => ":" + n.replace('/', ' ').replace(':', ' ').replace('\t', ' ').trim.split(' ').toList.%(_.nonEmpty).mkString("_")).%(_ != ":").|("")

    def of(game : Game, f : Faction, actions : $[Any]) : String = {
        implicit val g = game
        val names = actions./~{ case p : Product => |(p.productPrefix) ; case _ => None }
        def has(prefixes : String*) = names.exists(n => prefixes.exists(n.startsWith))
        val others = actions./~{
            case p : Product => p.productIterator.$./~{
                case e : Faction => $(e)
                case _ => $
            }
            case _ => $
        }.distinct.but(f)

        val current = game.current.has(f)

        val tag =
            if (has("ChooseFate", "LeaderFactionSetup", "AssignLeader", "DraftNext", "LostVaultsLeader", "FateSetup", "FatedSetup")) "setup"
            else if (has("AssignHits") && current.not) "defend"
            else if (has("Negotiat", "Negotiate")) "summit"
            else if (has("RegentConsent")) "consent"
            else if (has("ChooseEdicts", "ChooseCrises", "ChooseEvent")) "council"
            else if (has("DiscardResourcesMain", "DiscardGuildCardsMain", "ReorderResources")) "discard"
            else if (has("LeadAction")) "lead"
            else if (has("SurpassAction", "CopyAction", "PivotAction", "MirrorAction")) "follow"
            else if (current) "turn"
            else "asked"

        val versus = $("defend").has(tag).??(others.single./("/" + side(_)).|(""))
        tag + "/" + side(f) + versus
    }
}

// THE AGITATOR'S JESTS (good-game/Heckler.scala): what happens to a player, noted as it plays out and numbered in order, so every client
// numbers them alike; the clients send the last few with their turn reports (Meta.jests), the server takes each number once.
// "<tag>/<victim>/<other>/<what>":
//   fleet      the victim's last ships in a system were destroyed by the other (the what the system)
//   city       the victim's city was destroyed by the other (the what the system)
//   outrage    the victim provoked a new outrage (the what the resource)
//   tyrant     the victim declared Tyrant holding no captives
//   lowlead    the victim led with a 1
object Jests {
    def note(game : Game, tag : String, victim : Faction, other : |[Faction], what : String) {
        if (other.has(victim).not) {
            // (spaces as '_': a turn report's jests are space-separated, and a system's name has one, "Arrow 4")
            val e = tag + "/" + victim.short + "/" + other./(_.short).|("") + "/" + what.replace('/', ' ').replace(' ', '_')
            if (game.jests.lastOption.has(e).not)
                game.jests :+= e
        }
    }

    def report(game : Game, seat : Faction => String) : $[String] = {
        val all = game.jests
        all.zipWithIndex.drop(all.num - 12)./~ { case (e, i) =>
            e.split('/').toList match {
                case tag :: "~" :: rest => |((i + 1) + ":" + (tag :: "~" :: rest).mkString("/"))
                case tag :: v :: rest => game.setup.find(_.short == v)./(f => seat(f)).%(_.nonEmpty)./(s => (i + 1) + ":" + (tag :: s :: rest).mkString("/"))
                case _ => None
            }
        }
    }
}

// THE HERALD'S WAR REPORTS (2026-12-09, asked for: "space reports of successful raids, powerful intercepts, and unlucky skirmishes", like
// Company of Heroes' Propaganda War): the Herald (the campaign Fate, the owner's pick) reports the Reach's notable battles, destroyed
// cities and broken worlds in each online game's Discord thread (good-game/Herald.scala). Noted here as jests, numbered with the
// Agitator's, so only the server posts, once; display only, no game records change. The server picks what is worth a report.
//   herald/<attacker>/<defender if a player>/<system>#<defender>#<skirmish dice>#<their hits>#<assault dice>#<raid dice>#<own damage>
//          #<intercept hits>#<hits dealt>#<bombardment>#<keys>#<attacker's ships>#<defender's ships>#<attacker's ships lost>
//          #<defender's ships lost>#<resources, trophies and captives taken>#<court cards taken>
//          #<attacker as TurnReasons.side>#<defender as TurnReasons.side>#<what was taken>
//          (the last three since 2026-12-19, asked for: the report names each player by their leader or Fate and says what was taken;
//          what was taken is "+"-separated: res:<Resource>, card:<court card>, trophy:<figure>, captive:<figure>, a figure <color>-<piece>)
//   razed/<attacker>/<owner if a player>/<system>#<owner>#<the planet's resources>#<attacker side>#<owner side>, a city destroyed, provoking outrage
//   vault/<faction>//<system>#<the planet's resources>#<side>, a Vault destroyed by a hit rolled unearthing it, provoking outrage
//   broke/<Planet Breaker, or ~ for the Planet-Eater>//<system>#<side>, a world broken
case class HeraldBattle(attacker : Faction, defender : Color, system : System, skirmish : Int, skirmishHits : Int, assault : Int, raid : Int,
    own : Int, intercept : Int, dealt : Int, bombard : Int, keys : Int, attackerShips : Int, defenderShips : Int) {
    var lostA = 0
    var lostD = 0
    var loot = 0
    var cards = 0
    var taken : $[String] = $

    def took(what : String) { loot += 1 ; taken :+= what }
    def tookCard(what : String) { cards += 1 ; taken :+= what }

    def lost(l : $[Figure]) {
        lostA += l.count(u => u.faction == attacker && u.piece == Ship)
        lostD += l.count(u => u.faction == defender && u.piece == Ship)
    }
}

object HeraldBattle {
    // a figure as the bot's emoji library names Arcs' figures (r-ship, imperial-ship, ...)
    def figure(u : Figure) : String = (u.faction match {
        case f : Faction => f.short.toLowerCase
        case Empire => "imperial"
        case Blights => "blight"
        case Free => "free"
        case c => c.toString.toLowerCase
    }) + "-" + u.piece.toString.toLowerCase
}

object WarReports {
    def note(game : Game, e : String) {
        if (game.jests.lastOption.has(e).not)
            game.jests :+= e
    }

    def clean(s : String) = s.replace('+', ' ').replace('/', ' ').replace('#', ' ').replace(' ', '_')

    def side(c : Color) = c match {
        case f : Faction => f.short
        case c => c.toString
    }

    // a player with their leader or Fate (TurnReasons.side, "R:Fuel_Drinker"), so the report names them by it
    def named(c : Color)(implicit game : Game) = c match {
        case f : Faction => TurnReasons.side(f).replace('#', ' ')
        case c => c.toString
    }

    def report(game : Game) {
        implicit val g = game
        game.heraldBattle.foreach { b =>
            game.heraldBattle = None
            val fields = $(clean(b.system.name), side(b.defender), b.skirmish, b.skirmishHits, b.assault, b.raid, b.own, b.intercept, b.dealt, b.bombard, b.keys,
                b.attackerShips, b.defenderShips, b.lostA, b.lostD, b.loot, b.cards, named(b.attacker), named(b.defender), b.taken./(clean).mkString("+"))
            note(game, "herald/" + b.attacker.short + "/" + b.defender.as[Faction]./(_.short).|("") + "/" + fields.mkString("#"))
        }
    }

    def razed(game : Game, f : Faction, owner : Color, s : System) {
        note(game, "razed/" + f.short + "/" + owner.as[Faction]./(_.short).|("") + "/" + clean(s.name) + "#" + side(owner) + "#" + game.resources(s).distinct./(_.toString).mkString("-") + "#" + named(f)(game) + "#" + named(owner)(game))
    }

    // a Vault (a Free city) destroyed by a hit rolled unearthing it (Lost Vaults), provoking outrage (2026-12-10: the Herald missed it)
    def vault(game : Game, f : Faction, s : System) {
        note(game, "vault/" + f.short + "//" + clean(s.name) + "#" + game.resources(s).distinct./(_.toString).mkString("-") + "#" + named(f)(game))
    }

    def broke(game : Game, f : Color, s : System) {
        note(game, "broke/" + f.as[Faction]./(_.short).|("~") + "//" + clean(s.name) + f.as[Faction]./(x => "#" + named(x)(game)).|(""))
    }
}
