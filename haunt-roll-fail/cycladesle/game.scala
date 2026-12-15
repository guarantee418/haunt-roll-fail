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

import hrf.meta._
import hrf.options._
import hrf.elem._
import cycladesle.elem._

// CYCLADES: LEGENDARY EDITION (Bruno Cathala and Ludovic Maublanc, The Crowdfunding Agency / Matagot, 2023), for 3 to 5 players
// each on their own, or in teams of two (4 or 6 colours; 2 players each play a team), after the English rulebook (15 pages).
// RULES.md lists the rules as read and the choices made where the rulebook leaves room.

trait Faction extends BasePlayer with Named with Styling with Record {
    def name = toString
    def short = name
    def id = name.toLowerCase
}

case object Red extends Faction
case object Yellow extends Faction
case object Blue extends Faction
case object Black extends Faction
case object Green extends Faction
// the sixth colour, for 6-player team games (the Tabletopia room has five; its pieces are the Blue ones recoloured)
case object Purple extends Faction

object Faction {
    val all = $[Faction](Red, Yellow, Blue, Black, Green, Purple)
}

// TEAM PLAY: teams of two sitting apart (4 colours: 1st and 3rd against 2nd and 4th; 6 colours: 1st and 4th, 2nd and 5th,
// 3rd and 6th); a 2-player game is a 4-colour team game, each player playing one team
case object TeamsOption extends GameOption with ToggleOption {
    val group = "Teams".txt
    def valueOn = "Team play".hl
    override val explain = $[Elem](
        "Teams of two, with shared GP (10 to start). Needed with 6 colours; with 4 colours it is also the 2-player game, each player playing both colours of a team.".txt,
    )
}

// The Legendary Edition's offering track (Discord, 2026-12-13: GentleGerry in Triremes through Hoplites): offerings go
// 1, 2, 3, 5, 7, 10, 15, 25 GP, the rulebook's "exponential bidding scale", never past 25. Every new game; older games (and their
// replays) keep any amount from 1 up. Hidden, set by mandatoryFor and lfgOptions in meta.scala
case object OfferingTrack extends GameOption with ToggleOption {
    val group = "Offerings".txt
    def valueOn = "Offering track 1, 2, 3, 5, 7, 10, 15, 25".txt
    val values = $(1, 2, 3, 5, 7, 10, 15, 25)
}

case object FourMetropolisesOption extends GameOption with ToggleOption {
    val group = "Teams".txt
    def valueOn = "4 Metropolises to win".hl
    override val explain = $[Elem]("A longer team game: a team needs 4 Metropolises instead of 3.".txt)
}


// GODS: five large tiles in a row, some face down, and Apollo always last

sealed abstract class God(val name : String) extends Record with Elementary {
    def id = name.toLowerCase
    def elem = name.styled(styles.god)
}

case object Zeus extends God("Zeus")
case object Athena extends God("Athena")
case object Poseidon extends God("Poseidon")
case object Ares extends God("Ares")
case object Hera extends God("Hera")
case object Apollo extends God("Apollo")

object God {
    val tiles = $[God](Zeus, Athena, Poseidon, Ares, Hera)
}


// BUILDINGS

sealed abstract class Building(val name : String, val god : God) extends Record with Elementary {
    def id = name.toLowerCase
    def elem = name.styled(styles.building)
}

case object Port extends Building("Port", Poseidon)
case object Fortress extends Building("Fortress", Ares)
case object Temple extends Building("Temple", Zeus)
case object University extends Building("University", Athena)

object Building {
    val all = $[Building](Port, Fortress, Temple, University)
    def of(g : God) = all.%(_.god == g).single
}

// the Metropolis tokens' bonus sides, 3 of each
sealed abstract class Bonus(val name : String, val id : String) extends Record with Elementary {
    def elem = name.styled(styles.building)
}

case object TroopsBonus extends Bonus("two Troops", "troops")
case object GoldBonus extends Bonus("3 GP", "gold")
case object ProsperityBonus extends Bonus("a Prosperity token", "prosperity")
case object FleetsBonus extends Bonus("two Fleets", "fleets")
case object PriestessBonus extends Bonus("a Priestess", "priestess")

object Bonus {
    val all = $[Bonus](TroopsBonus, GoldBonus, ProsperityBonus, FleetsBonus, PriestessBonus)
}

// what stands on a construction site
sealed trait Structure extends Record
case class Basic(b : Building) extends Structure
case class Metropolis(bonus : |[Bonus]) extends Structure

// a construction site: a land area and the number of its site
case class Site(land : Land, n : Int) extends Record with Elementary {
    def elem = land.elem
}


// CREATURES: 18 cards; six have a miniature that stays on the board while its owner pays a Priestess each cycle

sealed abstract class Creature(val name : String, val text : String, val figure : Boolean = false) extends Record with Elementary {
    def id = name.toLowerCase.replace("the ", "")
    def elem = name.styled(styles.creature)
}

case object Harpy extends Creature("Harpy", "Destroy a Troop (basic or mercenary) in a land area. The Harpy can't destroy a Hero.")
case object Griffin extends Creature("Griffin", "Steal half the GP (rounded down) of another player.")
case object Giant extends Creature("Giant", "Steal all the mercenary Troops of one land area and place them on land areas you control.")
case object Dryad extends Creature("Dryad", "Steal a Priestess from another player.")
case object Cyclops extends Creature("Cyclops", "Exchange one of your basic Buildings for another basic Building.")
case object Charon extends Creature("Charon", "Swap one of your Heroes with a Hero on the Hero track.")
case object Graeae extends Creature("The Graeae", "Collect your income again.")
case object Pegasus extends Creature("Pegasus", "Move all or some of your Troops and Heroes from one land area to any other land area, for free.")
case object Satyr extends Creature("Satyr", "Steal a Philosopher from another player.")
case object Sphinx extends Creature("Sphinx", "Draw 3 Creature cards: play one for free and discard the others.")
case object Sylph extends Creature("Sylph", "Swap the Fleets of two sea areas, whoever's they are.")
case object Chimera extends Creature("Chimera", "Play a Creature from the discard pile for free; then the discard pile is shuffled into the deck.")
case object Cerberus extends Creature("Cerberus", "Place Cerberus on a land area: you collect its income instead of the player who controls it.", true)
case object Hydra extends Creature("Hydra", "Place the Hydra on a land or sea area: its income is doubled, for whoever controls it.", true)
case object Kraken extends Creature("Kraken", "Place the Kraken on a sea area: the Fleets there are destroyed, and no Fleet may enter it.", true)
case object Polyphemus extends Creature("Polyphemus", "Place Polyphemus on a land area: the Fleets next to it are pushed away or destroyed, and no Fleet may enter the sea areas around it.", true)
case object Medusa extends Creature("Medusa", "Place Medusa on a land area: no Troop or Hero may enter or leave it.", true)
case object Minotaur extends Creature("Minotaur", "Place the Minotaur on a land area you control: it fights there with a strength of 2 and never retreats.", true)

object Creature {
    val all = $[Creature](Harpy, Griffin, Giant, Dryad, Cyclops, Charon, Graeae, Pegasus, Satyr, Sphinx, Sylph, Chimera, Cerberus, Hydra, Kraken, Polyphemus, Medusa, Minotaur)
    // the Creature track's four slots
    val prices = $(2, 3, 4, 5)
    val onSea = $[Creature](Kraken, Hydra)
    val onLand = $[Creature](Cerberus, Hydra, Polyphemus, Medusa, Minotaur)
}


// HEROES: 9 cards with a miniature; Hera recruits them

sealed abstract class Hero(val name : String, val military : String, val sacrifice : String) extends Record with Elementary {
    def id = name.toLowerCase
    def elem = name.styled(styles.hero)
    def strength = 1
}

case object Ajax extends Hero("Ajax", "Battle strength 2.", "If you control 7 land areas, build a Metropolis.") { override def strength = 2 }
case object Odysseus extends Hero("Odysseus", "Ignores the enemy's Fortresses in battle.", "If you have 3 basic Buildings of one type, destroy them and build a Metropolis.")
case object Perseus extends Hero("Perseus", "A Troop with him that would be destroyed may retreat instead.", "Move all or some of your Troops and Heroes from one land area to any other.")
case object Croesus extends Hero("Croesus", "Pay 1 GP to re-roll your battle die, as often as you like.", "Pay 15 GP to build a Metropolis.")
case object Hector extends Hero("Hector", "When Troops invade his area, he destroys one of them before the battle.", "Turn 2 Priestesses into 1 Philosopher, as many times as you like.")
case object Penthesilea extends Hero("Penthesilea", "Her side wins the ties in battle.", "When you build a Metropolis, place it on her card: it can't be attacked.")
case object Jason extends Hero("Jason", "May use the enemy's Fleets as his own for his Heroic Moves.", "If all 8 of your Fleets are on the board, build a Metropolis.")
case object Helen extends Hero("Helen", "Her battle die always shows 2.", "If you have 2 basic Buildings of one type and 2 of another, destroy them and build a Metropolis.")
case object Pandora extends Hero("Pandora", "The enemy's mercenary Troops in her battle come over to her side.", "Use the sacrificial power of a Hero on the Hero track.")

object Hero {
    val all = $[Hero](Ajax, Odysseus, Perseus, Croesus, Hector, Penthesilea, Jason, Helen, Pandora)
}


// UNITS: some Troops (basic), mercenaries and Heroes, moving or fighting together
case class Group(troops : Int, mercs : Int, heroes : $[Hero]) extends Record {
    def num = troops + mercs + heroes.num
    def strength = troops + mercs + heroes./(_.strength).sum
    def none = num == 0
    def +(g : Group) = Group(troops + g.troops, mercs + g.mercs, heroes ++ g.heroes)
    def -(g : Group) = Group(troops - g.troops, mercs - g.mercs, heroes.diff(g.heroes))
    def elem : Elem = $(
        (troops > 0).?(troops.hl ~ " " ~ (troops == 1).?("Troop").|("Troops")),
        (mercs > 0).?(mercs.hl ~ " " ~ (mercs == 1).?("mercenary").|("mercenaries")),
    ).flatten.++(heroes./(_.elem)).comma.merge
}

object Group {
    val empty = Group(0, 0, $)
}

case class Stack(f : Faction, n : Int) extends Record

// how a land move is paid for
sealed trait MoveMode extends Record
case object AresMove extends MoveMode
case class HeroMove(h : Hero) extends MoveMode
case object PegasusMove extends MoveMode
case object PerseusMove extends MoveMode
// team play: a Land Move through the teammate's land areas, 1 GP for each area passed and the last
case class AresPath(steps : Int) extends MoveMode

// a battle: the attacker's units off the board until it ends (at sea, Group.troops are the Fleets)
case class Battle(attacker : Faction, defender : Faction, area : Area, a : Group, from : |[Land], then : ForcedAction) extends Record {
    def sea = area.is[Sea]
}

// the god turn of a cycle
case class Turn(g : God, f : Faction) extends Record


// VIEWS

case class ViewCreatureInfoAction(self : Faction, creature : Creature) extends BaseInfo(Break ~ "Creatures")(Image("creature:" + creature.id, styles.card)) with ViewObject[Creature] { def obj = creature }
case class ViewHeroInfoAction(self : Faction, hero : Hero) extends BaseInfo(Break ~ "Heroes")(Image("hero:" + hero.id, styles.card)) with ViewObject[Hero] { def obj = hero }

trait AreaKey { self : UserAction =>
    def area : Area
}

// a choice about one construction site: tapped on the map by its ring, and named "site 2" in the list when its land has more than one
trait SiteKey extends AreaKey { self : UserAction =>
    def site : Site
    def area = site.land
}


// ACTIONS

case class StartAction(version : String) extends StartGameAction with GameVersion
case class CreaturesShuffledAction(shuffled : $[Creature]) extends ShuffledAction[Creature]
case class HeroesShuffledAction(shuffled : $[Hero]) extends ShuffledAction[Hero]
case class GodsShuffledAction(shuffled : $[God]) extends ShuffledAction[God]
case class BonusesShuffledAction(shuffled : $[Bonus]) extends ShuffledAction[Bonus]
case class SeatsShuffledAction(shuffled : $[Faction]) extends ShuffledAction[Faction]

// placement: 1 and 2 claim a land area (round 1 and 2), 3 places a Troop
case class Step(f : Faction, kind : Int) extends Record
case class PlacementAction(steps : $[Step]) extends ForcedAction
case class ClaimAction(self : Faction, land : Land, steps : $[Step]) extends BaseAction("Placement:", "claim a land area")(land) with AreaKey { def area = land }
case class StartFleetAction(self : Faction, sea : Sea, steps : $[Step]) extends BaseAction("Placement:", "a Fleet")("in", sea) with AreaKey { def area = sea }
case class StartTroopAction(self : Faction, land : Land, steps : $[Step]) extends BaseAction("Placement:", "a Troop")("on", land) with AreaKey { def area = land }

// a cycle
case class CycleStartAction(n : Int) extends ForcedAction
case class FillTracksAction(then : ForcedAction) extends ForcedAction
case class CreaturesReshuffledAction(shuffled : $[Creature], then : ForcedAction) extends ShuffledAction[Creature]
case class IncomeAction(n : Int) extends ForcedAction

// offerings
case class OfferAction(queue : $[Faction], ousted : |[(God)], who : |[Faction]) extends ForcedAction
case class BidMenuAction(self : Faction, g : God, queue : $[Faction], ousted : Boolean) extends BaseAction("Offering to")((game : Game) => game.godOption(g)) with Soft
case class BidAction(self : Faction, g : God, n : Int, queue : $[Faction], ousted : Boolean) extends BaseAction("Offering to", g)(n.hl, "GP", (game : Game) => game.payNote(self, n))
case class ApolloBidAction(self : Faction, queue : $[Faction], ousted : Boolean) extends BaseAction("Offering to")(Apollo, "(free)")
case class PayOfferingsAction(n : Int) extends ForcedAction

// maintenance
case class MaintenanceAction(queue : $[Faction]) extends ForcedAction
case class KeepFigureAction(self : Faction, c : Creature, queue : $[Faction]) extends BaseAction("Maintenance: keep", c, "for a Priestess", (g : Game) => g.figureNote(c))("Keep")
case class ReleaseFigureAction(self : Faction, c : Creature, queue : $[Faction]) extends BaseAction("Maintenance: keep", c, "for a Priestess", (g : Game) => g.figureNote(c))("Let it go")
case class MoveFigureAction(self : Faction, c : Creature, to : Area, queue : $[Faction]) extends BaseAction("Maintenance: move", c)("to", to) with AreaKey { def area = to }
case class StayFigureAction(self : Faction, c : Creature, queue : $[Faction]) extends BaseAction("Maintenance: move", c)("Stay")

// the gods' turns
case class GodTurnAction(order : $[Turn]) extends ForcedAction
case class MandatoryAction(f : Faction, g : God) extends ForcedAction
case class FreeUnitAction(f : Faction, g : God) extends ForcedAction
case class MainAction(f : Faction) extends ForcedAction
case class EndGodTurnAction(self : Faction) extends BaseAction(None)("Done".hl)

// building
case class BuildAction(self : Faction, b : Building, site : Site, cost : Int, then : ForcedAction) extends BaseAction("Build a", b)("on", site.land, (g : Game) => g.siteName(site)) with SiteKey
case class ReplaceAction(self : Faction, b : Building, site : Site, old : Building, then : ForcedAction) extends BaseAction("Build a", b, "(no free site)")("in place of the", old, "on", site.land, (g : Game) => g.siteName(site)) with SiteKey
case class ForgoBuildAction(self : Faction, b : Building, then : ForcedAction) extends BaseAction("Build a", b, "(no free site)")("Forgo it")

// recruiting
case class RecruitFleetAction(self : Faction, sea : Sea, cost : Int, then : ForcedAction) extends BaseAction("Recruit a Fleet", (g : Game) => g.costNote(cost))("in", sea) with AreaKey { def area = sea }
case class RecruitTroopAction(self : Faction, land : Land, cost : Int, then : ForcedAction) extends BaseAction("Recruit a Troop", (g : Game) => g.costNote(cost))("on", land) with AreaKey { def area = land }
case class RecruitMercAction(self : Faction, land : Land, cost : Int, then : ForcedAction) extends BaseAction("Recruit a mercenary", (g : Game) => g.costNote(cost))("on", land) with AreaKey { def area = land }
case class RecruitPriestessAction(self : Faction, cost : Int) extends BaseAction("Recruit")("a Priestess", (g : Game) => g.costNote(cost))
case class RecruitPhilosopherAction(self : Faction, cost : Int) extends BaseAction("Recruit")("a Philosopher", (g : Game) => g.costNote(cost))
case class RecruitHeroAction(self : Faction, h : Hero, slot : Int) extends BaseAction("Recruit a Hero for", 4.hl, "GP")(h) with ViewObject[Hero] { def obj = h }
case class PlaceHeroAction(self : Faction, h : Hero, land : Land, then : ForcedAction) extends BaseAction("Place", h)("on", land) with AreaKey { def area = land }

// Zeus: the top Creature
case class PeekAction(self : Faction) extends BaseAction(Zeus)("Look at the top Creature of the deck")
case class PlayTopAction(self : Faction, c : Creature) extends BaseAction(Zeus, "the top Creature is", c)("Play it for", 1.hl, "GP") with ViewObject[Creature] { def obj = c }
case class PutBackAction(self : Faction, c : Creature) extends BaseAction(Zeus, "the top Creature is", c)("Put it back") with ViewObject[Creature] { def obj = c }

// moving Fleets (Poseidon, 1 GP)
case class FleetsFromAction(self : Faction, sea : Sea) extends BaseAction("Move Fleets for", 1.hl, "GP")("from", sea) with AreaKey with Soft { def area = sea }
case class FleetsToAction(self : Faction, sea : Sea, to : Sea) extends BaseAction("Move Fleets from", sea)("to", to, (g : Game) => g.enemyNote(self, to)) with AreaKey with Soft { def area = to }
case class FleetsMoveAction(self : Faction, sea : Sea, to : Sea, n : Int) extends BaseAction("Move Fleets from", sea, "to", to)(n.hl, (n == 1).?("Fleet").|("Fleets"))
// team play: through the teammate's sea areas, 1 GP for each area passed and the last
case class FleetsPathToAction(self : Faction, sea : Sea, to : Sea, cost : Int) extends BaseAction("Move Fleets from", sea)("to", to, "through your teammate's waters for", cost.hl, "GP", (g : Game) => g.enemyNote(self, to)) with AreaKey with Soft { def area = to }
case class FleetsPathMoveAction(self : Faction, sea : Sea, to : Sea, n : Int, cost : Int) extends BaseAction("Move Fleets from", sea, "to", to, "for", cost.hl, "GP")(n.hl, (n == 1).?("Fleet").|("Fleets"))

// moving Troops and Heroes
case class TroopsFromAction(self : Faction, from : Land, mode : MoveMode, then : ForcedAction) extends BaseAction((g : Game) => g.modeQuestion(mode))("from", from) with AreaKey with Soft { def area = from }
case class TroopsToAction(self : Faction, from : Land, to : Land, mode : MoveMode, sel : Group, then : ForcedAction) extends BaseAction((g : Game) => g.modeQuestion(mode), "from", from)("to", to, (g : Game) => g.landNote(self, to)) with AreaKey with Soft { def area = to }
case class SelectAction(self : Faction, from : Land, to : Land, mode : MoveMode, sel : Group, add : Group, then : ForcedAction) extends BaseAction((g : Game) => g.selectQuestion(from, to, sel))((g : Game) => g.selectOption(add)) with Soft
case class TroopsMoveAction(self : Faction, from : Land, to : Land, mode : MoveMode, sel : Group, then : ForcedAction) extends BaseAction((g : Game) => g.selectQuestion(from, to, sel))("Move".hl)

// heroic moves
case class HeroicMoveAction(self : Faction, h : Hero, cost : Int) extends BaseAction("Heroic Move for", cost.hl, "GP")(h, "from", (g : Game) => g.heroAt(h).elem) with Soft

// battles
case class BattleRoundAction(b : Battle) extends ForcedAction
case class BattleRolledAction(b : Battle, rolled : $[Int]) extends RolledAction[Int]
case class RerollAskAction(b : Battle, rolls : $[Int], asked : $[Faction]) extends ForcedAction
case class RerollAction(self : Faction, b : Battle, rolls : $[Int], asked : $[Faction]) extends BaseAction((g : Game) => g.battleQuestion(b), "Croesus")("Re-roll your die (", (b.attacker == self).?(rolls(0)).|(rolls(1)).hl, ") for", 1.hl, "GP")
case class RerolledAction(b : Battle, rolls : $[Int], attacker : Boolean, asked : $[Faction], rolled : $[Int]) extends RolledAction[Int]
case class KeepRollAction(self : Faction, b : Battle, rolls : $[Int], asked : $[Faction]) extends BaseAction((g : Game) => g.battleQuestion(b), "Croesus")("Keep it")
case class ResolveRoundAction(b : Battle, rolls : $[Int]) extends ForcedAction
case class LossAskAction(b : Battle, attacker : Boolean, both : Boolean) extends ForcedAction
case class LoseAction(self : Faction, b : Battle, attacker : Boolean, both : Boolean, what : String, to : |[Land]) extends BaseAction((g : Game) => g.battleQuestion(b), "lose")((g : Game) => g.lossOption(what, to))
case class RetreatAskAction(b : Battle, defender : Boolean) extends ForcedAction
case class RetreatAction(self : Faction, b : Battle, to : Area) extends BaseAction((g : Game) => g.battleQuestion(b))("Retreat to", to) with AreaKey { def area = to }
case class FightOnAction(self : Faction, b : Battle, defender : Boolean) extends BaseAction((g : Game) => g.battleQuestion(b))("Fight on")
case class BattleEndAction(b : Battle) extends ForcedAction

// creatures
case class BuyCreatureAction(self : Faction, slot : Int, c : Creature, cost : Int) extends BaseAction("Creatures")("Buy", c, "for", cost.hl, "GP") with ViewObject[Creature] { def obj = c }
case class UseCreatureAction(f : Faction, c : Creature, then : ForcedAction) extends ForcedAction
case class DiscardCreatureAction(c : Creature, then : ForcedAction) extends ForcedAction
case class HarpyAction(self : Faction, land : Land, merc : Boolean, then : ForcedAction) extends BaseAction(Harpy)("Destroy a", (g : Game) => g.owner(land).elem, merc.?("mercenary").|("Troop"), "on", land) with AreaKey { def area = land }
case class GriffinAction(self : Faction, e : Faction, then : ForcedAction) extends BaseAction(Griffin)("Steal half the GP of", e)
case class GiantAction(self : Faction, land : Land, then : ForcedAction) extends BaseAction(Giant)("Steal the mercenaries on", land) with AreaKey { def area = land }
case class GiantPlaceAction(self : Faction, land : Land, left : Int, then : ForcedAction) extends BaseAction(Giant, "place a stolen mercenary (", left.hl, "left)")("on", land) with AreaKey { def area = land }
case class DryadAction(self : Faction, e : Faction, then : ForcedAction) extends BaseAction(Dryad)("Steal a Priestess from", e)
case class SatyrAction(self : Faction, e : Faction, then : ForcedAction) extends BaseAction(Satyr)("Steal a Philosopher from", e)
case class CyclopsAction(self : Faction, site : Site, b : Building, to : Building, then : ForcedAction) extends BaseAction(Cyclops, "exchange the", b, "on", site.land, (g : Game) => g.siteName(site))("for a", to) with SiteKey
case class CharonAction(self : Faction, h : Hero, to : Hero, then : ForcedAction) extends BaseAction(Charon, "swap", h)("for", to) with ViewObject[Hero] { def obj = to }
case class SphinxDrawnAction(f : Faction, then : ForcedAction) extends ForcedAction
case class SphinxAction(self : Faction, c : Creature, drawn : $[Creature], then : ForcedAction) extends BaseAction(Sphinx, "play one for free")(c) with ViewObject[Creature] { def obj = c }
case class SylphAction(self : Faction, a : Sea, b : Sea, then : ForcedAction) extends BaseAction(Sylph, "swap the Fleets")("of", a, "and", b) with AreaKey { def area = b }
case class SylphFromAction(self : Faction, a : Sea, then : ForcedAction) extends BaseAction(Sylph, "swap the Fleets")("of", a) with AreaKey with Soft { def area = a }
case class ChimeraAction(self : Faction, c : Creature, then : ForcedAction) extends BaseAction(Chimera, "play from the discard pile")(c) with ViewObject[Creature] { def obj = c }
case class ChimeraShuffledAction(shuffled : $[Creature], then : ForcedAction) extends ShuffledAction[Creature]
case class PlaceFigureAction(self : Faction, c : Creature, area : Area, then : ForcedAction) extends BaseAction("Place", c)("on", area) with AreaKey
case class PushAskAction(f : Faction, land : Land, then : ForcedAction) extends ForcedAction
case class PushAction(self : Faction, from : Sea, to : |[Sea], land : Land, then : ForcedAction) extends BaseAction(Polyphemus, "pushes the", (g : Game) => g.fleets(from).f.elem, "Fleets in", from)(to./(s => "to " ~ s.elem).|("Destroyed".txt)) with AreaKey { def area = to.|(from) }

// metropolises
case class MetropolisAction(f : Faction, how : String, then : ForcedAction) extends ForcedAction
case class PlaceMetropolisAction(self : Faction, site : Site, then : ForcedAction) extends BaseAction("Build the Metropolis")("on", site.land, (g : Game) => g.siteName(site), (g : Game) => g.siteNote(site)) with SiteKey
case class PenthesileaMetropolisAction(self : Faction, then : ForcedAction) extends BaseAction("Build the Metropolis")("on", Penthesilea, "'s card (sacrificing her)".txt)
case class BonusAction(f : Faction, bonus : Bonus, n : Int, then : ForcedAction) extends ForcedAction
case class BonusTroopAction(self : Faction, land : Land, n : Int, then : ForcedAction) extends BaseAction("Metropolis bonus: a Troop")("on", land) with AreaKey { def area = land }
case class BonusFleetAction(self : Faction, sea : Sea, n : Int, then : ForcedAction) extends BaseAction("Metropolis bonus: a Fleet")("in", sea) with AreaKey { def area = sea }
case class ProsperityAction(self : Faction, a : Area, then : ForcedAction) extends BaseAction("Place a Prosperity token")("on", a) with AreaKey { def area = a }

// heroes' sacrifices
case class SacrificeAction(self : Faction, h : Hero, power : Hero) extends BaseAction("Sacrifice a Hero")(h, (h != power).?(" (" ~ power.elem ~ "'s power)").|(Empty), ":", power.sacrifice.txt)
case class OdysseusAction(self : Faction, b : Building, then : ForcedAction) extends BaseAction(Odysseus, "destroy 3 of a kind")(b)
case class HelenAction(self : Faction, a : Building, b : Building, then : ForcedAction) extends BaseAction(Helen, "destroy 2 and 2")(a, "and", b)
case class HectorAction(self : Faction, then : ForcedAction) extends BaseAction(Hector)("Turn 2 Priestesses into a Philosopher")
case class HectorDoneAction(self : Faction, then : ForcedAction) extends BaseAction(Hector)("Done")

// Apollo
case class ApolloTurnAction(f : Faction, then : ForcedAction) extends ForcedAction

case class CycleEndAction(n : Int) extends ForcedAction
case class GameOverAction(winners : $[Faction]) extends ForcedAction
case class GameOverWonAction(self : Faction, f : Faction) extends BaseInfo("Game Over")(f, "won")


// GP: a player's own, or in team play the team's, shared
class Purse(var gold : Int)

class Player(val faction : Faction) {
    var purse = new Purse(5)
    def gold = purse.gold
    def gold_=(n : Int) { purse.gold = n }
    var priestesses = 0
    var philosophers = 0
    var heroes = $[Hero]()
    var fresh = $[Hero]()
    var cardMetropolises = 0
}

class Game(val setup : $[Faction], val options : $[Meta.O]) extends BaseGame with ContinueGame with LoggedGame { game =>
    var isOver = false

    val factions : $[Faction] = setup

    val states = setup./(f => f -> new Player(f)).toMap

    implicit def faction2player(f : Faction) : Player = states(f)

    val board = Boards.of(setup.num)

    // TEAMS
    val teams = options.has(TeamsOption)
    val teamList : $[$[Faction]] = teams.?(0.until(setup.num / 2).$./(i => $(setup(i), setup(i + setup.num / 2)))).|(setup./(f => $(f)))
    def team(f : Faction) : $[Faction] = teamList.find(_.has(f)).|($(f))
    def mates(f : Faction) : $[Faction] = team(f).but(f)
    def ally(f : Faction, e : Faction) = team(f).has(e)
    def enemies(f : Faction) : $[Faction] = setup.%(e => ally(f, e).not)

    if (teams)
        teamList.foreach { t =>
            val p = new Purse(10)
            t.foreach(f => states(f).purse = p)
        }

    // the Metropolises that win, at the end of a cycle
    val goal = options.has(FourMetropolisesOption).?(4).|(3)

    // the god tiles face down
    val down = setup.num match {
        case 3 => 3
        case 4 => 2
        case 5 => 1
        case _ => 0
    }

    // MAP
    var fleets = Map[Sea, Stack]()
    var troops = Map[Land, Int]()
    var mercs = Map[Land, Int]()
    var heroAt = Map[Hero, Land]()
    var owner = Map[Land, Faction]()
    var structures = Map[Site, Structure]()
    var tokens = Map[Area, Int]()
    var figures = Map[Creature, Area]()
    var figureOwner = Map[Creature, Faction]()

    // CARDS
    var creatureDeck = $[Creature]()
    var creatureDiscard = $[Creature]()
    var track = $[|[Creature]](None, None, None, None)
    var heroDeck = $[Hero]()
    var heroTrack = $[|[Hero]](None, None)
    var bonuses = $[Bonus]()
    var templesUsed = Map[Faction, Int]()

    // CYCLE
    var cycle = 0
    var order = $[Faction]()
    var godOrder = $[God]()
    var bids = Map[God, (Faction, Int)]()
    var apollo = $[Faction]()
    var acted = $[Faction]()
    var eliminated = $[Faction]()

    // the god turn under way
    var current : Faction = null
    var currentGod : God = null
    var recruited = 0
    var extra = 0
    var heroRecruited = false
    var peeked = false
    var heroMoves = Map[Hero, Int]()
    var pending = $[Turn]()
    var battle : |[Battle] = None
    var lastRoll = $[Int]()

    var highlightFaction = $[Faction]()

    def gods : $[God] = godOrder.take(5 - down)
    def hidden : $[God] = godOrder.drop(5 - down)

    // PIECES

    def lands(f : Faction) : $[Land] = board.lands.%(l => owner.get(l).has(f))
    def seas(f : Faction) : $[Sea] = board.seas.%(s => fleets.get(s).exists(_.f == f))
    def controller(a : Area) : |[Faction] = a match {
        case l : Land => owner.get(l)
        case s : Sea => fleets.get(s)./(_.f)
    }

    def troopsAt(l : Land) = troops.getOrElse(l, 0)
    def mercsAt(l : Land) = mercs.getOrElse(l, 0)
    def heroesAt(l : Land) : $[Hero] = Hero.all.%(h => heroAt.get(h).has(l))
    def groupAt(l : Land) = Group(troopsAt(l), mercsAt(l), heroesAt(l))
    def minotaurOn(l : Land) = figures.get(Minotaur).has(l)
    def medusaOn(l : Land) = figures.get(Medusa).has(l)
    // units defending a land: its Troops, mercenaries, Heroes and Minotaur
    def defended(l : Land) = groupAt(l).num > 0 || minotaurOn(l)

    def battleGroup(f : Faction) : Group = battle.%(_.attacker == f)./(_.a).|(Group.empty)
    def fleetsOn(f : Faction) = fleets.values.%(_.f == f)./(_.n).sum + battle.%(b => b.attacker == f && b.sea)./(_.a.troops).sum
    def troopsOn(f : Faction) = lands(f)./(troopsAt).sum + battle.%(b => b.attacker == f && b.sea.not)./(_.a.troops).sum
    def fleetReserve(f : Faction) = 8 - fleetsOn(f)
    def troopReserve(f : Faction) = 8 - troopsOn(f)
    def mercReserve = 15 - mercs.values.sum - battle.%(_.sea.not)./(_.a.mercs).sum
    def ownFleets(f : Faction, s : Sea) = fleets.get(s).%(_.f == f)./(_.n).|(0)

    def sitesOf(l : Land) : $[Site] = 0.until(board.sites(l)).$./(Site(l, _))
    def freeSites(f : Faction) : $[Site] = lands(f)./~(sitesOf).%(s => structures.contains(s).not)
    def basicSites(f : Faction) : $[(Site, Building)] = lands(f)./~(sitesOf)./~(s => structures.get(s).$./~{ case Basic(b) => $((s, b)) ; case _ => $ })
    def basicCount(f : Faction, b : Building) = basicSites(f).count(_._2 == b)
    def metroCount(l : Land) = sitesOf(l).count(s => structures.get(s).exists(_.is[Metropolis]))
    def metropolisesOf(f : Faction) = lands(f)./(metroCount).sum + f.cardMetropolises
    // a Metropolis has every basic Building's effect
    def effectCount(l : Land, b : Building) = sitesOf(l).count(s => structures.get(s).exists { case Basic(x) => x == b ; case _ => true })
    def temples(f : Faction) = lands(f)./(effectCount(_, Temple)).sum + f.cardMetropolises

    def krakenAt : |[Sea] = figures.get(Kraken).collect { case s : Sea => s }
    def polyphemusAt : |[Land] = figures.get(Polyphemus).collect { case l : Land => l }

    // no Fleet in the Kraken's area, nor next to Polyphemus
    def fleetMayEnter(s : Sea) = krakenAt.has(s).not && polyphemusAt.forall(p => board.seasAround(p).has(s).not)

    def fleetSites(f : Faction) : $[Sea] = lands(f)./~(board.seasAround).distinct.%(s => fleets.get(s).forall(_.f == f) && fleetMayEnter(s))

    // INCOME: 1 GP for each icon and token in the areas a player controls; Cerberus takes a land's, the Hydra doubles an area's

    def areaIncome(a : Area) = (board.prosperity(a) + tokens.getOrElse(a, 0)) * figures.get(Hydra).has(a).?(2).|(1)

    def incomeTo(a : Area) : |[Faction] = figures.get(Cerberus).has(a).?(figureOwner.get(Cerberus)).|(controller(a))

    def revenue(f : Faction) = board.areas.%(a => incomeTo(a).has(f))./(areaIncome).sum

    def income(f : Faction) {
        val n = revenue(f)
        f.gold += n
        log(f, "collected", n.hl, "GP")
    }

    // OFFERINGS: each Priestess takes 1 GP off the offering paid

    def payment(f : Faction, n : Int) = max(0, n - f.priestesses)

    // team play: the GP the teammate's offerings will take are not there to offer
    // the offerings a player may make to g: more than its current offering, up to what it can pay (on the track, OfferingTrack)
    def bidsFor(f : Faction, g : God) : $[Int] = {
        val min = bids.get(g)./(_._2 + 1).|(1)
        options.has(OfferingTrack).?(OfferingTrack.values.%(n => n >= min && n <= maxBid(f))).|(min.to(maxBid(f)).$)
    }

    def maxBid(f : Faction) = f.gold + f.priestesses - mates(f)./(m => bids.values.$.filter(b => b._1 == m).map(b => payment(m, b._2)).sum).sum

    def godOption(g : God) : Elem = g.elem ~ bids.get(g)./{ case (f, n) => (" (" ~ f.elem ~ " offered " ~ n.hl ~ ")").spn(styles.small) }.|(Empty)

    def payNote(f : Faction, n : Int) : Elem = (payment(f, n) != n).?((" (you pay " + payment(f, n) + " GP, with " + f.priestesses + " Priestess" + (f.priestesses > 1).??("es") + ")").spn(styles.small)).|(Empty)

    def costNote(n : Int) : Elem = (n == 0).?(" (free)".txt).|(" for " ~ n.hl ~ " GP")

    def figureNote(c : Creature) : Elem = figures.get(c)./(a => " (on " ~ a.elem ~ ")").|(Empty)

    // a site's number on its land, in reading order (top to bottom, then left to right), as the map's rings show it
    def siteNumber(s : Site) : Int = board.siteOrder(s.land).indexOf(s.n) + 1
    def siteName(s : Site) : Elem = (board.sites(s.land) > 1).?(", site " ~ siteNumber(s).hl).|(Empty)

    def siteNote(s : Site) : Elem = structures.get(s) match {
        case Some(Basic(b)) => " (replacing the " ~ b.elem ~ ")"
        case _ => Empty
    }

    // MOVING TROOPS: to a land next to theirs on the island, or across the sea along a chain of the player's Fleets (Jason's of anyone's)

    def chainFrom(f : Faction, l : Land, anyFleets : Boolean) : $[Sea] = {
        def ok(s : Sea) = anyFleets.?(fleets.contains(s)).|(fleets.get(s).exists(st => ally(f, st.f)))
        var seen = board.seasAround(l).%(ok)
        var front = seen
        while (front.any) {
            val next = front./~(board.seasAround).distinct.%(s => seen.has(s).not && ok(s))
            seen ++= next
            front = next
        }
        seen
    }

    def accessible(f : Faction, from : Land, anyFleets : Boolean) : $[Land] = {
        val island = board.landsAround(from)
        val across = chainFrom(f, from, anyFleets)./~(board.landsAround).distinct.%(l => board.island(l) != board.island(from))
        (island ++ across).distinct.but(from)
    }

    // a player's last land area can be attacked only by a player it would bring to 3 Metropolises
    def mayEnter(f : Faction, l : Land) : Boolean = medusaOn(l).not && (owner.get(l) match {
        case Some(e) if e != f && ally(f, e) => false
        case Some(e) if e != f => lands(e).num > 1 || teamMetros(f) + metroCount(l) >= goal
        case _ => true
    })

    def targets(f : Faction, from : Land, mode : MoveMode, sel : Group) : $[Land] =
        medusaOn(from).not.??(mode match {
            case PegasusMove | PerseusMove => board.lands.but(from)
            case HeroMove(h) => accessible(f, from, h == Jason)
            case AresMove => accessible(f, from, false)
            case AresPath(_) => throughLands(f, from).map(p => p._1)
        }).%(l => mayEnter(f, l))

    // team play: the land areas reached through the teammate's on the island, with the GP the move costs
    def throughLands(f : Faction, from : Land) : $[(Land, Int)] = teams.??{
        var seen = $(from)
        var front = board.landsAround(from).%(l => owner.get(l).exists(e => e != f && ally(f, e)) && medusaOn(l).not)
        var depth = 1
        var out = $[(Land, Int)]()
        seen ++= front
        while (front.any) {
            depth += 1
            val next = front./~(board.landsAround).distinct.%(l => seen.has(l).not)
            out ++= next.%(l => owner.get(l).forall(e => ally(f, e).not || e == f))./(l => (l, depth))
            val pass = next.%(l => owner.get(l).exists(e => e != f && ally(f, e)) && medusaOn(l).not)
            seen ++= next
            front = pass
        }
        out.filter(p => board.landsAround(from).has(p._1).not && medusaOn(p._1).not)
    }

    // team play: the sea areas reached through the teammate's, with the GP the move costs
    def throughSeas(f : Faction, from : Sea) : $[(Sea, Int)] = teams.??{
        def mate(s : Sea) = fleets.get(s).exists(st => st.f != f && ally(f, st.f))
        var seen = $(from)
        var front = board.seasAround(from).%(s => mate(s) && fleetMayEnter(s))
        var depth = 1
        var out = $[(Sea, Int)]()
        seen ++= front
        while (front.any) {
            depth += 1
            val next = front./~(board.seasAround).distinct.%(s => seen.has(s).not && fleetMayEnter(s))
            out ++= next.%(mate(_).not)./(s => (s, depth))
            seen ++= next
            front = next.%(mate)
        }
        out.filter(p => board.seasAround(from).has(p._1).not)
    }

    def teamMetros(f : Faction) = team(f)./(metropolisesOf).sum
    def teamBasic(f : Faction, b : Building) = team(f)./(basicCount(_, b)).sum

    def modeQuestion(m : MoveMode) : Elem = m match {
        case AresMove => "Move Troops for " ~ 1.hl ~ " GP"
        case HeroMove(h) => "Heroic Move with " ~ h.elem
        case PegasusMove => Pegasus.elem ~ ": move Troops"
        case PerseusMove => Perseus.elem ~ ": move Troops"
        case AresPath(n) => "Move Troops through your teammate's lands for " ~ n.hl ~ " GP"
    }

    def selectQuestion(from : Land, to : Land, sel : Group) : Elem = "From " ~ from.elem ~ " to " ~ to.elem ~ (sel.none.?(Empty).|(": " ~ sel.elem))

    def selectOption(add : Group) : Elem = "Take " ~ add.elem

    def landNote(f : Faction, l : Land) : Elem = owner.get(l) match {
        case Some(e) if e != f && defended(l) => " (attack " ~ e.elem ~ ")"
        case Some(e) if e != f => " (take from " ~ e.elem ~ ")"
        case None => " (claim)".txt
        case _ => Empty
    }

    def enemyNote(f : Faction, s : Sea) : Elem = fleets.get(s).%(_.f != f)./(e => " (attack " ~ e.n.hl ~ " " ~ e.f.elem ~ ")").|(Empty)

    def lossOption(what : String, to : |[Land]) : Elem = what match {
        case "troop" => to./(l => "a Troop, retreating to " ~ l.elem).|("a Troop".txt)
        case "merc" => to./(l => "a mercenary, retreating to " ~ l.elem).|("a mercenary".txt)
        case "minotaur" => Minotaur.elem
        case "fleet" => "a Fleet".txt
        case h => Hero.all.%(_.id == h).single./(_.elem).|(h.txt)
    }

    // BATTLES

    def defenderGroup(b : Battle) : Group = b.area match {
        case l : Land => groupAt(l)
        case s : Sea => Group(fleets.get(s)./(_.n).|(0), 0, $)
    }

    def battleQuestion(b : Battle) : Elem = b.attacker.elem ~ " " ~ b.a.strength.hl ~ " against " ~ b.defender.elem ~ " " ~ defenseStrength(b).hl ~ " in " ~ b.area.elem

    def defenseStrength(b : Battle) = defenderGroup(b).strength + (b.area match { case l : Land => minotaurOn(l).??(2) ; case _ => 0 })

    // the Ports touching a sea area, or the Fortresses of a land area (Odysseus ignores them)
    def bonus(b : Battle, attacker : Boolean) : Int = b.area match {
        case s : Sea =>
            val f = attacker.?(b.attacker).|(b.defender)
            board.landsAround(s).%(l => owner.get(l).has(f))./(effectCount(_, Port)).sum
        case l : Land =>
            (attacker || b.a.heroes.has(Odysseus)).?(0).|(effectCount(l, Fortress))
    }

    def heroesIn(b : Battle, attacker : Boolean) : $[Hero] = b.sea.?($[Hero]()).|(attacker.?(b.a.heroes).|(defenderGroup(b).heroes))

    def retreats(b : Battle, defender : Boolean) : $[Area] = {
        val f = defender.?(b.defender).|(b.attacker)
        b.area match {
            case l : Land =>
                if (defender && minotaurOn(l))
                    $
                else
                if (medusaOn(l))
                    $
                else
                    accessible(f, l, false).%(x => owner.get(x).forall(_ == f) && medusaOn(x).not)
            case s : Sea =>
                board.seasAround(s).%(x => fleets.get(x).forall(_.f == f) && fleetMayEnter(x))
        }
    }

    // CREATURES: 1 GP off for each Temple, once a cycle each

    def creatureCost(f : Faction, slot : Int) = max(0, Creature.prices(slot) - max(0, temples(f) - templesUsed.getOrElse(f, 0)))

    // the next thing a player's new pieces lead to: a Metropolis, from 4 Philosophers or the 4 basic Buildings
    def checkMetropolis(f : Faction, then : ForcedAction) : ForcedAction =
        if (f.philosophers >= 4)
            MetropolisAction(f, "philosophers", then)
        else
        if (Building.all.forall(b => basicCount(f, b) > 0))
            MetropolisAction(f, "buildings", then)
        else
        if (teams && Building.all.forall(b => teamBasic(f, b) > 0))
            MetropolisAction(f, "team", then)
        else
            then

    // HEROES' SACRIFICES: whether a power can be used now
    def sacrificeOk(f : Faction, power : Hero) : Boolean = power match {
        case Ajax => lands(f).num >= 7
        case Odysseus => Building.all.exists(b => basicCount(f, b) >= 3)
        case Perseus => lands(f).exists(l => groupAt(l).num > 0 && medusaOn(l).not)
        case Croesus => f.gold >= 15
        case Hector => f.priestesses >= 2
        case Penthesilea => false
        case Jason => fleetReserve(f) == 0
        case Helen => Building.all.count(b => basicCount(f, b) >= 2) >= 2
        case Pandora => false
    }

    def heroOnBoard(h : Hero) = heroAt.contains(h)

    // MAIN MENU of a god's turn

    def recruitCost(g : God, k : Int) : |[Int] = g match {
        case Poseidon => $(1, 2, 3).lift(k)
        case Ares => $(2, 3, 4).lift(k)
        case Hera => $(1, 3, 5).lift(k)
        case Zeus | Athena => $(4).lift(k)
        case _ => None
    }

    def mainMenu(f : Faction) : Continue = {
        val g = currentGod
        val gold = f.gold
        var ask = Ask(f)

        val cost = recruitCost(g, extra).%(_ <= gold)

        g match {
            case Athena => cost.foreach { c => ask = ask.add(RecruitPhilosopherAction(f, c)) }
            case Zeus => cost.foreach { c => ask = ask.add(RecruitPriestessAction(f, c)) }
            case Poseidon => cost.%(_ => fleetReserve(f) > 0).foreach { c => ask = ask.each(fleetSites(f))(s => RecruitFleetAction(f, s, c, MainAction(f))) }
            case Ares => cost.%(_ => troopReserve(f) > 0).foreach { c => ask = ask.each(lands(f))(l => RecruitTroopAction(f, l, c, MainAction(f))) }
            case Hera => cost.%(_ => mercReserve > 0).foreach { c => ask = ask.each(lands(f))(l => RecruitMercAction(f, l, c, MainAction(f))) }
            case _ =>
        }

        if (g == Hera && heroRecruited.not && gold >= 4 && lands(f).any)
            heroTrack.zipWithIndex.foreach { case (Some(h), i) => ask = ask.add(RecruitHeroAction(f, h, i)) ; case _ => }

        if (g == Zeus && peeked.not && (creatureDeck.any || creatureDiscard.any))
            ask = ask.add(PeekAction(f))

        if (g == Poseidon && gold >= 1)
            ask = ask.each(seas(f).%(s => board.seasAround(s).exists(x => fleetMayEnter(x) && fleets.get(x).forall(st => st.f == f || ally(f, st.f).not)) || throughSeas(f, s).any))(s => FleetsFromAction(f, s))

        if (g == Ares && gold >= 1)
            ask = ask.each(lands(f).%(l => groupAt(l).num > 0 && (targets(f, l, AresMove, Group.empty).any || throughLands(f, l).exists(p => p._2 <= gold && mayEnter(f, p._1)))))(l => TroopsFromAction(f, l, AresMove, MainAction(f)))

        // Creatures and Heroes, with every god but Apollo
        track.zipWithIndex.foreach { case (Some(c), i) =>
            val cost = creatureCost(f, i)
            if (cost <= gold)
                ask = ask.add(BuyCreatureAction(f, i, c, cost))
            case _ =>
        }

        if (g != Ares)
            f.heroes.%(heroOnBoard).foreach { h =>
                val c = heroMoves.getOrElse(h, 0) + 1
                if (c <= gold && targets(f, heroAt(h), HeroMove(h), Group(0, 0, $(h))).any)
                    ask = ask.add(HeroicMoveAction(f, h, c))
            }

        f.heroes.diff(f.fresh).foreach { h =>
            if (h == Pandora)
                heroTrack.flatten.%(x => x != Penthesilea && x != Pandora && sacrificeOk(f, x)).foreach { x => ask = ask.add(SacrificeAction(f, h, x)) }
            else
            if (sacrificeOk(f, h))
                ask = ask.add(SacrificeAction(f, h, h))
        }

        ask.add(EndGodTurnAction(f))
    }

    // INFO

    def info(waiting : $[Faction], self : |[Faction], actions : $[UserAction]) : $[Info] =
        track.flatten./(c => ViewCreatureInfoAction(self.|(null), c)) ++ heroTrack.flatten./(h => ViewHeroInfoAction(self.|(null), h))

    // PIECES

    def addFleets(f : Faction, s : Sea, n : Int) {
        if (n > 0)
            fleets += s -> Stack(f, ownFleets(f, s) + n)
    }

    def removeFleets(s : Sea, n : Int) {
        fleets.get(s).foreach { st =>
            if (st.n <= n) fleets -= s
            else fleets += s -> st.copy(n = st.n - n)
        }
    }

    def setTroops(l : Land, n : Int) { if (n > 0) troops += l -> n else troops -= l }
    def setMercs(l : Land, n : Int) { if (n > 0) mercs += l -> n else mercs -= l }

    def place(l : Land, g : Group) {
        setTroops(l, troopsAt(l) + g.troops)
        setMercs(l, mercsAt(l) + g.mercs)
        g.heroes.foreach(h => heroAt += h -> l)
    }

    def lift(l : Land, g : Group) {
        setTroops(l, troopsAt(l) - g.troops)
        setMercs(l, mercsAt(l) - g.mercs)
        g.heroes.foreach(h => heroAt -= h)
    }

    def killHero(h : Hero) {
        heroAt -= h
        states.values.foreach { p => p.heroes = p.heroes.but(h) ; p.fresh = p.fresh.but(h) }
    }

    // a land changes hands: the Metropolises on it give their bonus again to the player who loses it
    def takeLand(f : Faction, l : Land, then : ForcedAction) : ForcedAction = {
        val old = owner.get(l)
        owner += l -> f
        checkEliminated()
        if (old.none && board.priestess(l) || old.exists(_ != f) && board.priestess(l)) {
            f.priestesses += 1
            log(f, "drew a Priestess for", l)
        }
        val regrant = old.%(_ != f)./~(e => sitesOf(l)./~(s => structures.get(s).$./~{ case Metropolis(Some(b)) => $(b) ; case _ => $ })./(b => (e, b)))
        regrant.foldRight(then)((p, t) => BonusAction(p._1, p._2, 0, t))
    }

    def drawCreature() : |[Creature] = creatureDeck.headOption./ { c => creatureDeck = creatureDeck.drop(1) ; c }

    def checkEliminated() {
        if (cycle > 0)
        setup.%(f => lands(f).none && eliminated.has(f).not).foreach { f =>
            eliminated :+= f
            log(f, "has no land area left")
        }
    }

    def loggedPerform(action : Action, soft : Void) : Continue = {
        val c = performInternal(action, soft)

        highlightFaction = c match {
            case Ask(f, _) => $(f)
            case MultiAsk(a, _) => a./(_.faction)
            case _ => $
        }

        c
    }

    def askOr(f : Faction, l : $[UserAction], then : ForcedAction) : Continue = l.any.?(Ask(f).add(l) : Continue).|(then)

    def performInternal(a : Action, soft : Void) : Continue = {
        implicit val action = a

        action match {
            // SETUP
            case StartAction(version) =>
                log("HRF".hl, "version", gaming.version.hlb)
                log("Cyclades".hlb, "Legendary Edition".hlb)

                if (version != gaming.version)
                    log("Saved game version", version.hlb)

                log("Players", setup./(_.elem).comma)

                Shuffle[Creature](Creature.all, CreaturesShuffledAction(_))

            case CreaturesShuffledAction(l) =>
                creatureDeck = l
                Shuffle[Hero](Hero.all, HeroesShuffledAction(_))

            case HeroesShuffledAction(l) =>
                heroDeck = l
                Shuffle[God](God.tiles, GodsShuffledAction(_))

            case GodsShuffledAction(l) =>
                godOrder = l
                Shuffle[Bonus](Bonus.all./~(b => 3.times(b)), BonusesShuffledAction(_))

            case BonusesShuffledAction(l) =>
                bonuses = l
                Shuffle[Faction](setup, SeatsShuffledAction(_))

            case SeatsShuffledAction(l) =>
                order = l
                log("Turn order", l./(_.elem).comma)
                PlacementAction(l./~(f => $(Step(f, 1), Step(f, 1))) ++ l.reverse./~(f => $(Step(f, 2), Step(f, 3), Step(f, 3), Step(f, 3))))

            // PLACEMENT: two land areas on two islands each, a Fleet by each, then a third and 3 Troops
            case PlacementAction(Nil) =>
                CycleStartAction(1)

            case PlacementAction(Step(f, kind) :: rest) =>
                if (kind == 3) {
                    if (lands(f).none)
                        PlacementAction(rest)
                    else
                        Ask(f).each(lands(f))(l => StartTroopAction(f, l, rest))
                }
                else {
                    // round 1: two islands, and none of the teammate's
                    val first = (kind == 1 && rest.headOption.has(Step(f, 1)).not).?(lands(f)./(board.island)).|($) ++ (kind == 1).??(mates(f)./~(lands)./(board.island))
                    val l = board.lands.%(x => owner.contains(x).not && first.has(board.island(x)).not)
                    askOr(f, l./(x => ClaimAction(f, x, rest)), PlacementAction(rest))
                }

            case ClaimAction(f, l, rest) =>
                log(f, "claimed", l)
                val then = takeLand(f, l, PlacementAction(rest))
                val seas = board.seasAround(l).%(s => fleets.contains(s).not)
                if (seas.any && fleetReserve(f) > 0)
                    Ask(f).each(seas)(s => StartFleetAction(f, s, rest))
                else
                    then

            case StartFleetAction(f, s, rest) =>
                addFleets(f, s, 1)
                log(f, "placed a Fleet in", s)
                PlacementAction(rest)

            case StartTroopAction(f, l, rest) =>
                setTroops(l, troopsAt(l) + 1)
                log(f, "placed a Troop on", l)
                PlacementAction(rest)

            // A CYCLE
            case CycleStartAction(n) =>
                cycle = n
                templesUsed = Map()
                bids = Map()
                apollo = $
                acted = $
                eliminated = $
                states.values.foreach(_.fresh = $)

                log(DoubleLine)
                log("Cycle", n.hlb)

                // the empty Hero slots are refilled
                heroTrack = heroTrack./(_.orElse(heroDeck.headOption./ { h => heroDeck = heroDeck.drop(1) ; log(h, "is on the Hero track") ; h }))

                if (n > 1) {
                    // the god first in line goes to the back, face down
                    godOrder = godOrder.drop(1) :+ godOrder.head
                    // the Creature no one bought on the 2 GP slot is discarded; the others move down to fill the cheapest slots
                    val gone = track(0)
                    gone.foreach { c => creatureDiscard :+= c ; log(c, "was discarded") }
                    val l = track.drop(1).flatten
                    track = l./(c => |(c)) ++ (4 - l.num).times(None : |[Creature])
                    if (gone.has(Chimera))
                        Shuffle[Creature](creatureDeck ++ creatureDiscard, ChimeraShuffledAction(_, FillTracksAction(IncomeAction(n))))
                    else
                        FillTracksAction(IncomeAction(n))
                }
                else
                    FillTracksAction(IncomeAction(n))

            case FillTracksAction(then) =>
                track.indexWhere(_.none) match {
                    case -1 => then
                    case i =>
                        if (creatureDeck.none) {
                            if (creatureDiscard.none)
                                then
                            else
                                Shuffle[Creature](creatureDiscard, CreaturesReshuffledAction(_, FillTracksAction(then)))
                        }
                        else {
                            val c = drawCreature().get
                            track = track.updated(i, |(c))
                            log(c, "is on the", Creature.prices(i).hl, "GP slot")
                            FillTracksAction(then)
                        }
                }

            case CreaturesReshuffledAction(l, then) =>
                creatureDeck = l
                creatureDiscard = $
                log("The Creature discard pile was shuffled into the deck")
                then

            case IncomeAction(n) =>
                log("The gods:", gods./(_.elem).comma, "and", Apollo)
                log("Face down:", hidden./(_.elem).comma)

                setup.foreach(income)

                OfferAction(order, None, None)

            // OFFERINGS: in turn order; a player outbid at once offers to another god
            case OfferAction(queue, ousted, who) =>
                who./(f => (f, ousted)).||(queue.headOption./(f => (f, None : |[God]))) match {
                    case None => PayOfferingsAction(cycle)
                    case Some((f, except)) =>
                        val rest = who.any.?(queue).|(queue.drop(1))
                        val l = gods.%(g => except.has(g).not && bidsFor(f, g).any && bids.get(g).forall(b => mates(f).has(b._1).not))
                        Ask(f).each(l)(g => BidMenuAction(f, g, rest, who.any)).add(ApolloBidAction(f, rest, who.any))
                }

            case BidMenuAction(f, g, rest, ousted) =>
                Ask(f).each(bidsFor(f, g))(n => BidAction(f, g, n, rest, ousted)).cancel

            case BidAction(f, g, n, rest, _) =>
                val out = bids.get(g)./(_._1)
                bids += g -> (f, n)
                log(f, "offered", n.hl, "GP to", g)
                out match {
                    case Some(o) =>
                        log(o, "was outbid")
                        OfferAction(rest, |(g), |(o))
                    case None =>
                        OfferAction(rest, None, None)
                }

            case ApolloBidAction(f, rest, _) =>
                apollo :+= f
                log(f, "turned to", Apollo)
                OfferAction(rest, None, None)

            case PayOfferingsAction(_) =>
                gods.foreach { g =>
                    bids.get(g).foreach { case (f, n) =>
                        val p = payment(f, n)
                        f.gold -= p
                        log(f, "paid", p.hl, "GP to", g)
                    }
                }
                MaintenanceAction(order)

            // MAINTENANCE: a Priestess to keep each Creature miniature, which may then move
            case MaintenanceAction(Nil) =>
                kept = $
                GodTurnAction(gods./~(g => bids.get(g)./(b => Turn(g, b._1))) ++ apollo./(f => Turn(Apollo, f)))

            case MaintenanceAction(f :: rest) =>
                val l = Creature.all.%(c => figureOwner.get(c).has(f) && figures.contains(c) && kept.has(c).not)
                l.headOption match {
                    case None => MaintenanceAction(rest)
                    case Some(c) if f.priestesses > 0 => Ask(f).add(KeepFigureAction(f, c, f :: rest)).add(ReleaseFigureAction(f, c, f :: rest))
                    case Some(c) => Force(ReleaseFigureAction(f, c, f :: rest))
                }

            case KeepFigureAction(f, c, queue) =>
                f.priestesses -= 1
                log(f, "kept", c, "for a Priestess")
                kept :+= c
                val next = (figures(c) match {
                    case s : Sea => board.seasAround(s).%(_ => Creature.onSea.has(c))
                    case l : Land => board.landsAround(l).%(_ => Creature.onLand.has(c)) ++ board.seasAround(l).%(_ => Creature.onSea.has(c) && c != Kraken)
                }).%(x => figures.values.$.has(x).not).%(x => c != Minotaur || x.as[Land].exists(l => owner.get(l).has(f)))
                Ask(f).each(next)(x => MoveFigureAction(f, c, x, queue)).add(StayFigureAction(f, c, queue))

            case ReleaseFigureAction(f, c, queue) =>
                figures -= c
                figureOwner -= c
                creatureDiscard :+= c
                log(f, "let", c, "go")
                MaintenanceAction(queue)

            case StayFigureAction(f, c, queue) =>
                MaintenanceAction(queue)

            case MoveFigureAction(f, c, to, queue) =>
                figures += c -> to
                log(c, "moved to", to)
                c match {
                    case Kraken =>
                        val s = to.asInstanceOf[Sea]
                        fleets.get(s).foreach { st => fleets -= s ; log(Kraken, "destroyed", st.n.hl, st.f, (st.n == 1).?("Fleet").|("Fleets")) }
                        MaintenanceAction(queue)
                    case Polyphemus =>
                        PushAskAction(f, to.asInstanceOf[Land], MaintenanceAction(queue))
                    case _ =>
                        MaintenanceAction(queue)
                }

            // THE GODS' ACTIONS, in the gods' order, Apollo last
            case GodTurnAction(Nil) =>
                CycleEndAction(cycle)

            case GodTurnAction(Turn(g, f) :: rest) =>
                current = f
                currentGod = g
                recruited = 0
                extra = 0
                heroRecruited = false
                peeked = false
                heroMoves = Map()
                acted :+= f
                pending = rest
                log(SingleLine)
                log(f, "acts with", g)
                if (g == Apollo)
                    ApolloTurnAction(f, GodTurnAction(rest))
                else
                    MandatoryAction(f, g)

            // the god's free building: on a free site, or in place of one of the player's own if none is free
            case MandatoryAction(f, g) =>
                val then = FreeUnitAction(f, g)
                val types = (g == Hera).?(Building.all.%(b => basicCount(f, b) == 0)).|(Building.of(g).$)
                val free = freeSites(f)
                if (types.none || lands(f).none)
                    then
                else
                if (free.any)
                    Ask(f).some(types)(b => free./(s => BuildAction(f, b, s, 0, then)))
                else {
                    val own = basicSites(f)
                    Ask(f).some(types)((b : Building) => own.filter(p => p._2 != b).map(p => ReplaceAction(f, b, p._1, p._2, then) : UserAction)).add(ForgoBuildAction(f, types.head, then))
                }

            case BuildAction(f, b, s, cost, then) =>
                f.gold -= cost
                structures += s -> Basic(b)
                log(f, "built a", b, "on", s.land)
                checkMetropolis(f, then)

            case ReplaceAction(f, b, s, o, then) =>
                structures += s -> Basic(b)
                log(f, "built a", b, "on", s.land, "in place of the", o)
                checkMetropolis(f, then)

            case ForgoBuildAction(f, b, then) =>
                log(f, "built nothing")
                then

            // the god's free unit
            case FreeUnitAction(f, g) =>
                val then = MainAction(f)
                g match {
                    case Athena =>
                        f.philosophers += 1
                        log(f, "recruited a Philosopher")
                        checkMetropolis(f, then)
                    case Zeus =>
                        f.priestesses += 1
                        log(f, "recruited a Priestess")
                        then
                    case Poseidon =>
                        askOr(f, (fleetReserve(f) > 0).??(fleetSites(f))./(s => RecruitFleetAction(f, s, 0, then)), then)
                    case Ares =>
                        askOr(f, (troopReserve(f) > 0).??(lands(f))./(l => RecruitTroopAction(f, l, 0, then)), then)
                    case Hera =>
                        askOr(f, (mercReserve > 0).??(lands(f))./(l => RecruitMercAction(f, l, 0, then)), then)
                    case _ =>
                        then
                }

            case MainAction(f) =>
                mainMenu(f)

            case EndGodTurnAction(f) =>
                GodTurnAction(pending)

            case ApolloTurnAction(f, then) =>
                f.gold += 2
                log(f, "received", 2.hl, "GP from", Apollo)
                val land = lands(f)
                val sea = seas(f)
                if (land.any)
                    Ask(f).each(land)(l => ProsperityAction(f, l, sea.any.?(ApolloSeaAction(f, then) : ForcedAction).|(then)))
                else
                if (sea.any)
                    Ask(f).each(sea)(s => ProsperityAction(f, s, then))
                else
                    then

            case ApolloSeaAction(f, then) =>
                askOr(f, seas(f)./(s => ProsperityAction(f, s, then)), then)

            case ProsperityAction(f, a, then) =>
                tokens += a -> (tokens.getOrElse(a, 0) + 1)
                log(f, "placed a Prosperity token on", a)
                then

            // RECRUITING
            case RecruitFleetAction(f, s, cost, then) =>
                f.gold -= cost
                if (cost > 0) extra += 1
                addFleets(f, s, 1)
                log(f, "recruited a Fleet in", s, (cost > 0).?("for " + cost + " GP").|(""))
                then

            case RecruitTroopAction(f, l, cost, then) =>
                f.gold -= cost
                if (cost > 0) extra += 1
                setTroops(l, troopsAt(l) + 1)
                log(f, "recruited a Troop on", l, (cost > 0).?("for " + cost + " GP").|(""))
                then

            case RecruitMercAction(f, l, cost, then) =>
                f.gold -= cost
                if (cost > 0) extra += 1
                setMercs(l, mercsAt(l) + 1)
                log(f, "recruited a mercenary on", l, (cost > 0).?("for " + cost + " GP").|(""))
                then

            case RecruitPriestessAction(f, cost) =>
                f.gold -= cost
                extra += 1
                f.priestesses += 1
                log(f, "recruited a Priestess for", cost.hl, "GP")
                MainAction(f)

            case RecruitPhilosopherAction(f, cost) =>
                f.gold -= cost
                extra += 1
                f.philosophers += 1
                log(f, "recruited a Philosopher for", cost.hl, "GP")
                checkMetropolis(f, MainAction(f))

            case RecruitHeroAction(f, h, i) =>
                f.gold -= 4
                heroRecruited = true
                heroTrack = heroTrack.updated(i, None)
                f.heroes :+= h
                f.fresh :+= h
                log(f, "recruited", h, "for", 4.hl, "GP")
                Ask(f).each(lands(f))(l => PlaceHeroAction(f, h, l, MainAction(f)))

            case PlaceHeroAction(f, h, l, then) =>
                heroAt += h -> l
                log(f, "placed", h, "on", l)
                then

            // ZEUS: the top Creature, played for 1 GP
            case PeekAction(f) =>
                peeked = true
                log(f, "looked at the top Creature of the deck")
                if (creatureDeck.none)
                    Shuffle[Creature](creatureDiscard, CreaturesReshuffledAction(_, PeekShowAction(f)))
                else
                    PeekShowAction(f)

            case PeekShowAction(f) =>
                creatureDeck.headOption match {
                    case Some(c) => Ask(f).when(f.gold >= 1)(PlayTopAction(f, c)).add(PutBackAction(f, c))
                    case None => MainAction(f)
                }

            case PlayTopAction(f, c) =>
                f.gold -= 1
                creatureDeck = creatureDeck.drop(1)
                log(f, "played", c, "from the top of the deck for", 1.hl, "GP")
                UseCreatureAction(f, c, MainAction(f))

            case PutBackAction(f, c) =>
                log(f, "put it back")
                MainAction(f)

            // MOVING FLEETS: from one sea area to the next, 1 GP each
            case FleetsFromAction(f, s) =>
                Ask(f).each(board.seasAround(s).%(x => fleetMayEnter(x) && fleets.get(x).forall(st => st.f == f || ally(f, st.f).not)))(x => FleetsToAction(f, s, x))
                    .each(throughSeas(f, s).filter(p => p._2 <= f.gold).map(p => FleetsPathToAction(f, s, p._1, p._2)))(a => a).cancel

            case FleetsPathToAction(f, s, to, c) =>
                Ask(f).each(1.to(ownFleets(f, s)).$.reverse)(n => FleetsPathMoveAction(f, s, to, n, c)).cancel

            case FleetsPathMoveAction(f, s, to, n, c) =>
                f.gold -= c - 1
                log(f, "passed through", mates(f)./(_.elem).comma.merge, "waters")
                Force(FleetsMoveAction(f, s, to, n))

            case FleetsToAction(f, s, to) =>
                Ask(f).each(1.to(ownFleets(f, s)).$.reverse)(n => FleetsMoveAction(f, s, to, n)).cancel

            case FleetsMoveAction(f, s, to, n) =>
                f.gold -= 1
                removeFleets(s, n)
                fleets.get(to).%(_.f != f) match {
                    case Some(e) =>
                        log(f, "attacked", e.f, "in", to, "with", n.hl, (n == 1).?("Fleet").|("Fleets"), "from", s)
                        BattleRoundAction(Battle(f, e.f, to, Group(n, 0, $), None, MainAction(f)))
                    case None =>
                        addFleets(f, to, n)
                        log(f, "moved", n.hl, (n == 1).?("Fleet").|("Fleets"), "from", s, "to", to)
                        MainAction(f)
                }

            // MOVING TROOPS: where to, then which units
            case TroopsFromAction(f, from, mode, then) =>
                Ask(f).each(targets(f, from, mode, Group.empty))(l => TroopsToAction(f, from, l, mode, mode match { case HeroMove(h) => Group(0, 0, $(h)) ; case _ => Group.empty }, then))
                    .each((mode == AresMove).??(throughLands(f, from).filter(p => p._2 <= f.gold && mayEnter(f, p._1))).map(p => TroopsToAction(f, from, p._1, AresPath(p._2), Group.empty, then)))(a => a).cancel

            case TroopsToAction(f, from, to, mode, sel, then) =>
                val here = groupAt(from) - sel
                val all = here
                var ask = Ask(f)
                if (all.num > 0 && (all.troops > 0).??(1) + (all.mercs > 0).??(1) + all.heroes.num > 1)
                    ask = ask.add(SelectAction(f, from, to, mode, sel, all, then))
                if (here.troops > 0) ask = ask.add(SelectAction(f, from, to, mode, sel, Group(1, 0, $), then))
                if (here.mercs > 0) ask = ask.add(SelectAction(f, from, to, mode, sel, Group(0, 1, $), then))
                here.heroes.foreach { h => ask = ask.add(SelectAction(f, from, to, mode, sel, Group(0, 0, $(h)), then)) }
                if (sel.num > 0) ask = ask.add(TroopsMoveAction(f, from, to, mode, sel, then))
                ask.cancel

            case SelectAction(f, from, to, mode, sel, add, then) =>
                Force(TroopsToAction(f, from, to, mode, sel + add, then))

            case TakeLandAction(f, l, then) =>
                takeLand(f, l, then)

            case NoSiteAction(f, then) =>
                log(f, "had no construction site for the Metropolis")
                then

            case TroopsMoveAction(f, from, to, mode, sel, then) =>
                mode match {
                    case AresMove =>
                        f.gold -= 1
                        log(f, "paid", 1.hl, "GP to move")
                    case AresPath(n) =>
                        f.gold -= n
                        log(f, "paid", n.hl, "GP to move through", mates(f)./(_.elem).comma.merge, "lands")
                    case HeroMove(h) =>
                        val c = heroMoves.getOrElse(h, 0) + 1
                        f.gold -= c
                        heroMoves += h -> c
                        log(f, "paid", c.hl, "GP for a Heroic Move of", h)
                    case _ =>
                }
                lift(from, sel)
                if (groupAt(from).none && minotaurOn(from).not)
                    log(f, "left a Control token on", from)
                owner.get(to) match {
                    case Some(e) if e != f && defended(to) =>
                        log(f, "attacked", e, "on", to, "with", sel.elem)
                        BattleStartAction(Battle(f, e, to, sel, |(from), then))
                    case Some(e) if e != f =>
                        place(to, sel)
                        log(f, "took", to, "from", e, "with", sel.elem)
                        takeLand(f, to, then)
                    case _ =>
                        place(to, sel)
                        log(f, "moved", sel.elem, "to", to)
                        takeLand(f, to, then)
                }

            case HeroicMoveAction(f, h, cost) =>
                Ask(f).each(targets(f, heroAt(h), HeroMove(h), Group(0, 0, $(h))))(l => TroopsToAction(f, heroAt(h), l, HeroMove(h), Group(0, 0, $(h)), MainAction(f))).cancel

            // BATTLES: Hector and Pandora act first
            case BattleStartAction(b) =>
                var nb = b
                b.area match {
                    case l : Land =>
                        val d = groupAt(l)
                        // Pandora: the enemy's mercenaries come over to her side
                        if (b.a.heroes.has(Pandora) && d.mercs > 0) {
                            setMercs(l, 0)
                            nb = nb.copy(a = nb.a.copy(mercs = nb.a.mercs + d.mercs))
                            log(d.mercs.hl, "mercenaries came over to", Pandora)
                        }
                        if (d.heroes.has(Pandora) && nb.a.mercs > 0) {
                            setMercs(l, mercsAt(l) + nb.a.mercs)
                            log(nb.a.mercs.hl, "mercenaries came over to", Pandora)
                            nb = nb.copy(a = nb.a.copy(mercs = 0))
                        }
                        // Hector destroys an invading Troop
                        if (d.heroes.has(Hector) && nb.a.troops + nb.a.mercs > 0) {
                            if (nb.a.troops > 0) nb = nb.copy(a = nb.a.copy(troops = nb.a.troops - 1))
                            else nb = nb.copy(a = nb.a.copy(mercs = nb.a.mercs - 1))
                            log(Hector, "destroyed an invading Troop")
                        }
                    case _ =>
                }
                if (nb.a.none) {
                    log(b.attacker, "has no unit left to fight")
                    nb.then
                }
                else
                if (b.area.as[Land].exists(l => defended(l)).not)
                    BattleEndAction(nb)
                else
                    BattleRoundAction(nb)

            case BattleRoundAction(b) =>
                battle = |(b)
                Roll[Int]($(CustomDie($(0, 1, 1, 2, 2, 3)), CustomDie($(0, 1, 1, 2, 2, 3))), BattleRolledAction(b, _))

            case BattleRolledAction(b, l) =>
                // Helen's die always shows 2
                val r = $(heroesIn(b, true).has(Helen).?(2).|(l(0)), heroesIn(b, false).has(Helen).?(2).|(l(1)))
                RerollAskAction(b, r, $)

            // Croesus: 1 GP for each re-roll
            case RerollAskAction(b, r, asked) =>
                val sides = $(true, false).%(a => heroesIn(b, a).has(Croesus) && heroesIn(b, a).has(Helen).not)./(a => a.?(b.attacker).|(b.defender)).%(f => asked.has(f).not && f.gold >= 1)
                sides.headOption match {
                    case Some(f) => Ask(f).add(RerollAction(f, b, r, asked)).add(KeepRollAction(f, b, r, asked))
                    case None => ResolveRoundAction(b, r)
                }

            case RerollAction(f, b, r, asked) =>
                f.gold -= 1
                log(f, "paid", 1.hl, "GP to re-roll with", Croesus)
                Roll[Int]($(CustomDie($(0, 1, 1, 2, 2, 3))), RerolledAction(b, r, f == b.attacker, asked, _))

            case RerolledAction(b, r, att, asked, l) =>
                RerollAskAction(b, att.?(r.updated(0, l(0))).|(r.updated(1, l(0))), asked)

            case KeepRollAction(f, b, r, asked) =>
                RerollAskAction(b, r, asked :+ f)

            case ResolveRoundAction(b, r) =>
                lastRoll = r
                val ba = bonus(b, true)
                val bd = bonus(b, false)
                val ta = r(0) + b.a.strength + ba
                val td = r(1) + defenseStrength(b) + bd
                log(b.attacker, "rolled", r(0).hl, "for", ta.hlb, "against", b.defender, "rolled", r(1).hl, "for", td.hlb)
                val pa = heroesIn(b, true).has(Penthesilea)
                val pd = heroesIn(b, false).has(Penthesilea)
                val aLoses = ta < td || ta == td && (pa.not || pd)
                val dLoses = td < ta || ta == td && (pd.not || pa)
                if (aLoses)
                    LossAskAction(b, true, dLoses)
                else
                    LossAskAction(b, false, false)

            // the side that lost the round chooses the unit it loses
            case LossAskAction(b, att, both) =>
                val f = att.?(b.attacker).|(b.defender)
                val g = att.?(b.a).|(defenderGroup(b))
                var l = $[LoseAction]()
                if (b.sea)
                    l :+= LoseAction(f, b, att, both, "fleet", None)
                else {
                    val land = b.area.asInstanceOf[Land]
                    val perseus = g.heroes.has(Perseus)
                    val back = perseus.??(retreats(b, att.not).of[Land])
                    if (g.troops > 0) l :+= LoseAction(f, b, att, both, "troop", None)
                    if (g.troops > 0) l ++= back./(x => LoseAction(f, b, att, both, "troop", |(x)))
                    if (g.mercs > 0) l :+= LoseAction(f, b, att, both, "merc", None)
                    if (g.mercs > 0) l ++= back./(x => LoseAction(f, b, att, both, "merc", |(x)))
                    g.heroes.foreach(h => l :+= LoseAction(f, b, att, both, h.id, None))
                    if (att.not && minotaurOn(land)) l :+= LoseAction(f, b, att, both, "minotaur", None)
                }
                if (l.none)
                    both.?(LossAskAction(b, false, false) : ForcedAction).|(AfterLossAction(b))
                else
                if (l.num == 1)
                    Force(l.only)
                else
                    Ask(f).add(l)

            case LoseAction(f, b, att, both, what, to) =>
                var nb = b
                val land = b.area.as[Land]
                what match {
                    case "fleet" =>
                        if (att) nb = nb.copy(a = nb.a.copy(troops = nb.a.troops - 1))
                        else removeFleets(b.area.asInstanceOf[Sea], 1)
                    case "troop" =>
                        if (att) nb = nb.copy(a = nb.a.copy(troops = nb.a.troops - 1))
                        else setTroops(land.get, troopsAt(land.get) - 1)
                        to.foreach { x => setTroops(x, troopsAt(x) + 1) ; if (owner.contains(x).not) owner += x -> f }
                    case "merc" =>
                        if (att) nb = nb.copy(a = nb.a.copy(mercs = nb.a.mercs - 1))
                        else setMercs(land.get, mercsAt(land.get) - 1)
                        to.foreach { x => setMercs(x, mercsAt(x) + 1) ; if (owner.contains(x).not) owner += x -> f }
                    case "minotaur" =>
                        figures -= Minotaur
                        figureOwner -= Minotaur
                        creatureDiscard :+= Minotaur
                    case h =>
                        val hero = Hero.all.%(_.id == h).single.get
                        if (att) nb = nb.copy(a = nb.a.copy(heroes = nb.a.heroes.but(hero)))
                        killHero(hero)
                }
                log(f, "lost", lossOption(what, to))
                battle = |(nb)
                if (both)
                    LossAskAction(nb, false, false)
                else
                    AfterLossAction(nb)

            case AfterLossAction(b) =>
                battle = |(b)
                val dAlive = b.area match {
                    case l : Land => defended(l)
                    case s : Sea => fleets.contains(s)
                }
                if (b.a.num > 0 && dAlive)
                    RetreatAskAction(b, true)
                else
                    BattleEndAction(b)

            case RetreatAskAction(b, defender) =>
                val f = defender.?(b.defender).|(b.attacker)
                val l = retreats(b, defender)
                if (l.none)
                    defender.?(RetreatAskAction(b, false) : ForcedAction).|(BattleRoundAction(b))
                else
                    Ask(f).each(l)(x => RetreatAction(f, b, x)).add(FightOnAction(f, b, defender))

            case FightOnAction(f, b, defender) =>
                defender.?(RetreatAskAction(b, false) : ForcedAction).|(BattleRoundAction(b))

            case RetreatAction(f, b, to) =>
                battle = None
                if (f == b.defender) {
                    to match {
                        case x : Land =>
                            val l = b.area.asInstanceOf[Land]
                            val g = groupAt(l)
                            lift(l, g)
                            place(x, g)
                            log(f, "retreated to", x)
                            place(l, b.a)
                            log(b.attacker, "took", l)
                            takeLand(b.attacker, l, takeLandThen(f, x, b.then))
                        case x : Sea =>
                            val s = b.area.asInstanceOf[Sea]
                            val n = fleets(s).n
                            fleets -= s
                            addFleets(f, x, n)
                            addFleets(b.attacker, s, b.a.troops)
                            log(f, "retreated to", x)
                            b.then
                    }
                }
                else {
                    to match {
                        case x : Land =>
                            place(x, b.a)
                            log(f, "retreated to", x)
                            takeLand(f, x, b.then)
                        case x : Sea =>
                            addFleets(f, x, b.a.troops)
                            log(f, "retreated to", x)
                            b.then
                    }
                }

            case BattleEndAction(b) =>
                battle = None
                b.area match {
                    case l : Land =>
                        if (b.a.num > 0) {
                            place(l, b.a)
                            log(b.attacker, "took", l)
                            takeLand(b.attacker, l, b.then)
                        }
                        else {
                            if (defended(l))
                                log(b.defender, "held", l)
                            else
                                log(b.defender, "kept", l, "with a Control token")
                            b.then
                        }
                    case s : Sea =>
                        if (b.a.num > 0) {
                            addFleets(b.attacker, s, b.a.troops)
                            log(b.attacker, "won the battle in", s)
                        }
                        else
                        if (fleets.contains(s))
                            log(b.defender, "held", s)
                        else
                            log("Both fleets were destroyed in", s)
                        b.then
                }

            // CREATURES
            case BuyCreatureAction(f, i, c, cost) =>
                templesUsed += f -> (templesUsed.getOrElse(f, 0) + (Creature.prices(i) - cost))
                f.gold -= cost
                track = track.updated(i, None)
                log(f, "bought", c, "for", cost.hl, "GP")
                UseCreatureAction(f, c, MainAction(f))

            // the card is discarded once used; a miniature's card stays out while it is on the board
            case DiscardCreatureAction(c, then) =>
                creatureDiscard :+= c
                if (c == Chimera)
                    Shuffle[Creature](creatureDeck ++ creatureDiscard, ChimeraShuffledAction(_, then))
                else
                    then

            case ChimeraShuffledAction(l, then) =>
                creatureDeck = l
                creatureDiscard = $
                log("The Creature deck and discard pile were shuffled together")
                then

            case UseCreatureAction(f, c, then) =>
                val others = enemies(f)
                val done = DiscardCreatureAction(c, then)
                c match {
                    case Harpy =>
                        askOr(f, board.lands./~(l => (troopsAt(l) > 0).$(HarpyAction(f, l, false, done)) ++ (mercsAt(l) > 0).$(HarpyAction(f, l, true, done))), done)
                    case Griffin =>
                        askOr(f, others.%(_.gold > 1)./(e => GriffinAction(f, e, done)), done)
                    case Giant =>
                        askOr(f, lands(f).any.??(board.lands.%(l => mercsAt(l) > 0 && owner.get(l).forall(e => ally(f, e).not)))./(l => GiantAction(f, l, done)), done)
                    case Dryad =>
                        askOr(f, others.%(_.priestesses > 0)./(e => DryadAction(f, e, done)), done)
                    case Satyr =>
                        askOr(f, others.%(_.philosophers > 0)./(e => SatyrAction(f, e, done)), done)
                    case Cyclops =>
                        askOr(f, basicSites(f).flatMap(p => Building.all.but(p._2)./(to => CyclopsAction(f, p._1, p._2, to, done))), done)
                    case Charon =>
                        askOr(f, f.heroes./~(h => heroTrack.flatten./(t => CharonAction(f, h, t, done))), done)
                    case Graeae =>
                        income(f)
                        done
                    case Pegasus =>
                        askOr(f, lands(f).%(l => groupAt(l).num > 0 && targets(f, l, PegasusMove, Group.empty).any)./(l => TroopsFromAction(f, l, PegasusMove, done)), done)
                    case Sphinx =>
                        SphinxDrawAction(f, $, done)
                    case Sylph =>
                        askOr(f, (board.seas.count(fleets.contains) >= 2).??(board.seas.%(fleets.contains))./(s => SylphFromAction(f, s, done)), done)
                    case Chimera =>
                        askOr(f, creatureDiscard.distinct.%(x => x != Chimera)./(x => ChimeraAction(f, x, done)), done)
                    case Kraken =>
                        askOr(f, board.seas.%(s => figures.values.$.has(s).not)./(s => PlaceFigureAction(f, c, s, then)), done)
                    case Hydra =>
                        askOr(f, board.areas.%(s => figures.values.$.has(s).not)./(s => PlaceFigureAction(f, c, s, then)), done)
                    case Cerberus | Polyphemus | Medusa =>
                        askOr(f, board.lands.%(s => figures.values.$.has(s).not)./(s => PlaceFigureAction(f, c, s, then)), done)
                    case Minotaur =>
                        askOr(f, lands(f).%(s => figures.values.$.has(s).not)./(s => PlaceFigureAction(f, c, s, then)), done)
                }

            case HarpyAction(f, l, merc, then) =>
                if (merc) setMercs(l, mercsAt(l) - 1) else setTroops(l, troopsAt(l) - 1)
                log(f, "destroyed a", owner(l), merc.?("mercenary").|("Troop"), "on", l)
                then

            case GriffinAction(f, e, then) =>
                val n = e.gold / 2
                e.gold -= n
                f.gold += n
                log(f, "stole", n.hl, "GP from", e)
                then

            case GiantAction(f, l, then) =>
                val n = mercsAt(l)
                setMercs(l, 0)
                log(f, "stole", n.hl, "mercenaries from", l)
                Ask(f).each(lands(f))(x => GiantPlaceAction(f, x, n, then))

            case GiantPlaceAction(f, l, n, then) =>
                setMercs(l, mercsAt(l) + 1)
                log(f, "placed a mercenary on", l)
                if (n > 1) Ask(f).each(lands(f))(x => GiantPlaceAction(f, x, n - 1, then)) else then

            case DryadAction(f, e, then) =>
                e.priestesses -= 1
                f.priestesses += 1
                log(f, "stole a Priestess from", e)
                then

            case SatyrAction(f, e, then) =>
                e.philosophers -= 1
                f.philosophers += 1
                log(f, "stole a Philosopher from", e)
                checkMetropolis(f, then)

            case CyclopsAction(f, s, b, to, then) =>
                structures += s -> Basic(to)
                log(f, "exchanged the", b, "on", s.land, "for a", to)
                checkMetropolis(f, then)

            case CharonAction(f, h, to, then) =>
                val i = heroTrack.indexOf(|(to))
                heroTrack = heroTrack.updated(i, |(h))
                heroAt.get(h).foreach(l => heroAt += to -> l)
                heroAt -= h
                f.heroes = f.heroes.but(h) :+ to
                f.fresh = f.fresh.but(h)
                log(f, "swapped", h, "for", to)
                then

            case SphinxDrawAction(f, drawn, then) =>
                if (drawn.num >= 3 || creatureDeck.none && creatureDiscard.none)
                    askOr(f, drawn./(c => SphinxAction(f, c, drawn, then)), then)
                else
                if (creatureDeck.none)
                    Shuffle[Creature](creatureDiscard, CreaturesReshuffledAction(_, SphinxDrawAction(f, drawn, then)))
                else {
                    val c = drawCreature().get
                    SphinxDrawAction(f, drawn :+ c, then)
                }

            case SphinxAction(f, c, drawn, then) =>
                creatureDiscard ++= drawn.but(c)
                log(f, "drew", drawn./(_.elem).comma, "and played", c)
                UseCreatureAction(f, c, then)

            case SylphFromAction(f, s, then) =>
                Ask(f).each(board.seas.%(x => x != s && fleets.contains(x)))(x => SylphAction(f, s, x, then)).cancel

            case SylphAction(f, s, x, then) =>
                val a = fleets(s)
                val b = fleets(x)
                fleets += s -> b
                fleets += x -> a
                log(f, "swapped the Fleets of", s, "and", x)
                then

            case ChimeraAction(f, c, then) =>
                creatureDiscard = creatureDiscard :- c
                log(f, "played", c, "from the discard pile")
                UseCreatureAction(f, c, then)

            case PlaceFigureAction(f, c, area, then) =>
                figures += c -> area
                figureOwner += c -> f
                log(f, "placed", c, "on", area)
                c match {
                    case Kraken =>
                        val s = area.asInstanceOf[Sea]
                        fleets.get(s).foreach { st => fleets -= s ; log(c, "destroyed", st.n.hl, st.f, (st.n == 1).?("Fleet").|("Fleets")) }
                        then
                    case Polyphemus =>
                        PushAskAction(f, area.asInstanceOf[Land], then)
                    case _ =>
                        then
                }

            // Polyphemus: the Fleets next to him go to a sea area nearby, or are destroyed
            case PushAskAction(f, l, then) =>
                val around = board.seasAround(l)
                around.%(s => fleets.contains(s)).headOption match {
                    case Some(s) =>
                        val st = fleets(s)
                        val to = board.seasAround(s).%(x => around.has(x).not && fleetMayEnter(x) && fleets.get(x).forall(_.f == st.f))
                        Ask(f).each(to)(x => PushAction(f, s, |(x), l, then)).add(to.none.$(PushAction(f, s, None, l, then)))
                    case None =>
                        then
                }

            case PushAction(f, s, to, l, then) =>
                val st = fleets(s)
                fleets -= s
                to match {
                    case Some(x) =>
                        addFleets(st.f, x, st.n)
                        log(Polyphemus, "pushed the", st.f, "Fleets from", s, "to", x)
                    case None =>
                        log(Polyphemus, "destroyed the", st.f, "Fleets in", s)
                }
                PushAskAction(f, l, then)

            // METROPOLISES
            case MetropolisAction(f, how, then) =>
                how match {
                    case "philosophers" =>
                        f.philosophers -= 4
                        log(f, "discarded 4 Philosophers")
                    case "buildings" =>
                        Building.all.foreach { b => basicSites(f).find(_._2 == b).foreach { case (s, _) => structures -= s } }
                        log(f, "removed a", Port, ",".txt, Fortress, ",".txt, Temple, "and", University)
                    case "team" =>
                        // the player's own buildings first, then the teammate's
                        Building.all.foreach { b => ($(f) ++ mates(f)).flatMap(m => basicSites(m)).find(_._2 == b).foreach { case (s, _) => structures -= s } }
                        log(f, "and", mates(f)./(_.elem).comma.merge, "removed a", Port, ",".txt, Fortress, ",".txt, Temple, "and", University)
                    case _ =>
                }
                PlaceMetropolisMenuAction(f, then)

            case PlaceMetropolisMenuAction(f, then) =>
                val free = freeSites(f)
                val pen = f.heroes.diff(f.fresh).has(Penthesilea) && currentGod != Apollo
                val l = free.any.?(free).|(basicSites(f).map(_._1))
                if (l.none && pen.not)
                    NoSiteAction(f, then)
                else
                    Ask(f).each(l)(s => PlaceMetropolisAction(f, s, then)).add(pen.$(PenthesileaMetropolisAction(f, then)))

            case PlaceMetropolisAction(f, s, then) =>
                structures.get(s).foreach { case Basic(b) => log(f, "destroyed the", b, "on", s.land) ; case _ => }
                val bonus = bonuses.headOption
                bonuses = bonuses.drop(1)
                structures += s -> Metropolis(bonus)
                log(f, "built a", "Metropolis".hl, "on", s.land)
                bonus./(b => BonusAction(f, b, 0, checkMetropolis(f, then)) : ForcedAction).|(checkMetropolis(f, then))

            case PenthesileaMetropolisAction(f, then) =>
                killHero(Penthesilea)
                f.cardMetropolises += 1
                val bonus = bonuses.headOption
                bonuses = bonuses.drop(1)
                log(f, "sacrificed", Penthesilea, "and built a", "Metropolis".hl, "on her card")
                bonus./(b => BonusAction(f, b, 0, checkMetropolis(f, then)) : ForcedAction).|(checkMetropolis(f, then))

            // a Metropolis' bonus
            case BonusAction(f, bonus, n, then) =>
                if (n == 0)
                    log(f, "gained the Metropolis bonus:", bonus)
                bonus match {
                    case GoldBonus =>
                        f.gold += 3
                        then
                    case PriestessBonus =>
                        f.priestesses += 1
                        then
                    case ProsperityBonus =>
                        askOr(f, (lands(f) ++ seas(f))./(a => ProsperityAction(f, a, then)), then)
                    case TroopsBonus =>
                        if (n >= 2 || troopReserve(f) == 0) then
                        else askOr(f, lands(f)./(l => BonusTroopAction(f, l, n, then)), then)
                    case FleetsBonus =>
                        if (n >= 2 || fleetReserve(f) == 0) then
                        else askOr(f, seas(f)./(s => BonusFleetAction(f, s, n, then)), then)
                }

            case BonusTroopAction(f, l, n, then) =>
                setTroops(l, troopsAt(l) + 1)
                log(f, "placed a Troop on", l)
                BonusAction(f, TroopsBonus, n + 1, then)

            case BonusFleetAction(f, s, n, then) =>
                addFleets(f, s, 1)
                log(f, "placed a Fleet in", s)
                BonusAction(f, FleetsBonus, n + 1, then)

            // HEROES' SACRIFICES
            case SacrificeAction(f, h, power) =>
                killHero(h)
                log(f, "sacrificed", h, (h != power).?("to use").|(""), (h != power).?(power.elem).|(Empty))
                val then = MainAction(f)
                power match {
                    case Ajax => MetropolisAction(f, "hero", then)
                    case Croesus =>
                        f.gold -= 15
                        log(f, "paid", 15.hl, "GP")
                        MetropolisAction(f, "hero", then)
                    case Jason => MetropolisAction(f, "hero", then)
                    case Odysseus => Ask(f).each(Building.all.%(b => basicCount(f, b) >= 3))(b => OdysseusAction(f, b, then))
                    case Helen =>
                        val l = Building.all.%(b => basicCount(f, b) >= 2)
                        Ask(f).each(l.combinations(2).$)(p => HelenAction(f, p(0), p(1), then))
                    case Hector => HectorMenuAction(f, then)
                    case Perseus => askOr(f, lands(f).%(l => groupAt(l).num > 0 && targets(f, l, PerseusMove, Group.empty).any)./(l => TroopsFromAction(f, l, PerseusMove, then)), then)
                    case _ => then
                }

            case OdysseusAction(f, b, then) =>
                basicSites(f).filter(_._2 == b).take(3).foreach { case (s, _) => structures -= s }
                log(f, "destroyed 3", b.elem)
                MetropolisAction(f, "hero", then)

            case HelenAction(f, a, b, then) =>
                basicSites(f).filter(_._2 == a).take(2).foreach { case (s, _) => structures -= s }
                basicSites(f).filter(_._2 == b).take(2).foreach { case (s, _) => structures -= s }
                log(f, "destroyed 2", a.elem, "and 2", b.elem)
                MetropolisAction(f, "hero", then)

            case HectorMenuAction(f, then) =>
                Ask(f).when(f.priestesses >= 2)(HectorAction(f, then)).add(HectorDoneAction(f, then))

            case HectorAction(f, then) =>
                f.priestesses -= 2
                f.philosophers += 1
                log(f, "turned 2 Priestesses into a Philosopher")
                checkMetropolis(f, HectorMenuAction(f, then))

            case HectorDoneAction(f, then) =>
                then

            // END OF A CYCLE
            case CycleEndAction(n) =>
                current = null
                currentGod = null
                // the first to act offers last next cycle
                order = acted.reverse
                val w = setup.%(f => teamMetros(f) >= goal)
                if (w.any || eliminated.any) {
                    val most = setup./(teamMetros).max
                    val top = setup.%(f => teamMetros(f) == most)
                    val best = top./(_.gold).max
                    GameOverAction(top.%(_.gold == best))
                }
                else
                    CycleStartAction(n + 1)

            case GameOverAction(w) =>
                isOver = true
                w.foreach(f => log(f, "won with", teamMetros(f).hl, "Metropolises", teams.?("for the team").|("")))
                GameOver(w, "Game Over", w./(f => GameOverWonAction(null, f)))

            case a : SelfPerform =>
                a.perform(soft)(this)
        }
    }

    // the Creature miniatures already kept this maintenance
    var kept = $[Creature]()

    // a defender that retreated to a land takes it if it was empty
    def takeLandThen(f : Faction, x : Land, then : ForcedAction) : ForcedAction = owner.get(x).has(f).?(then).|(TakeLandAction(f, x, then))
}

case class ApolloSeaAction(f : Faction, then : ForcedAction) extends ForcedAction
case class PeekShowAction(f : Faction) extends ForcedAction
case class NoSiteAction(f : Faction, then : ForcedAction) extends ForcedAction
case class BattleStartAction(b : Battle) extends ForcedAction
case class AfterLossAction(b : Battle) extends ForcedAction
case class SphinxDrawAction(f : Faction, drawn : $[Creature], then : ForcedAction) extends ForcedAction
case class PlaceMetropolisMenuAction(f : Faction, then : ForcedAction) extends ForcedAction
case class HectorMenuAction(f : Faction, then : ForcedAction) extends ForcedAction
case class TakeLandAction(f : Faction, l : Land, then : ForcedAction) extends ForcedAction
