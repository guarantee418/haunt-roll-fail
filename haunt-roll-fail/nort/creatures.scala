package nort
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

import hrf.elem._
import hrf.meta._
import hrf.options._

import nort.elem._


// Creatures module (core box, rulebook pages 18-24): nine creatures appear on the lairs printed on the map tiles,
// move and act in the Creature phase between the Actions and the Harvest, and can be fought for fame


// How a creature picks between territories it could move to, in order
trait CreaturePriority extends NamedToString with Record
// Building points: 1 per small building, 3 per large one
case object MostBuildings extends CreaturePriority
case object MostUnits extends CreaturePriority
// Resources on the tiles and buildings
case object MostResources extends CreaturePriority

trait CreatureKind extends NamedToString with Record {
    def id : String
    def title : String
    // Combat value
    def value : Int
    // Fame for defeating it
    def fame : Int
    // Whether it can be in a territory with units without fighting them
    def shares : Boolean
    def priorities : $[CreaturePriority]
    def text : String
    // Removed from the game, not discarded, when defeated (Wilderness: Spectral Warriors and the Wyvern)
    def leaves : Boolean = false
}

case object BrownBear extends CreatureKind {
    val id = "brown-bear"
    val title = "Brown Bear"
    val value = 6
    val fame = 3
    val shares = true
    val priorities = $(MostBuildings, MostResources, MostUnits)
    val text = "A player cannot build or recruit in a territory with this creature, and they cannot explore or move units from it."
}

case object Draugr extends CreatureKind {
    val id = "draugr"
    val title = "Draugr"
    val value = 5
    val fame = 2
    val shares = true
    val priorities = $(MostUnits, MostBuildings, MostResources)
    val text = "When this creature appears or moves in a controlled territory, that player removes 1 unit from it."
}

case object FallenValkyrie extends CreatureKind {
    val id = "fallen-valkyrie"
    val title = "Fallen Valkyrie"
    val value = 7
    val fame = 4
    val shares = false
    val priorities = $(MostResources, MostBuildings, MostUnits)
    val text = "This creature does not share its territory with a player and attacks them when it appears or moves into a territory."
}

// Prototype content (DarkVaettirOption): on the Kickstarter list, not in the published game, shared by the designers' side
// for feedback (2026-12-12). Like the Fallen Valkyrie it shares its territory with nobody, so it attacks a clan whose territory it
// appears or moves into; the defender can't spend food in a fight it starts (CreatureFoodStartAction)
case object DarkVaettir extends CreatureKind {
    val id = "dark-vaettir"
    val title = "Dark Vaettir"
    val value = 7
    val fame = 4
    val shares = false
    val priorities = $(MostResources, MostUnits, MostBuildings)
    val text = "This creature does not share its territory with players. When it attacks, the defender cannot use food as a combat bonus."
}

// Not to be confused with the Wolf Clan
case object CreatureWolf extends CreatureKind {
    val id = "wolf"
    val title = "Wolf"
    val value = 4
    val fame = 1
    val shares = true
    val priorities = $(MostResources, MostBuildings, MostUnits)
    val text = "A territory with this creature on it does not generate any fame or resources during the Harvest phase (except from buildings)."
}

// Wilderness expansion creatures (their rules are in wilderness.scala)
case object DraugrJotunn extends CreatureKind {
    val id = "draugr-jotunn"
    val title = "Draugr Jötunn"
    val value = 8
    val fame = 5
    val shares = true
    val priorities = $(MostResources, MostBuildings, MostUnits)
    val text = "When this creature appears or moves into a controlled territory, its owner must pay 2 resources of any type. Otherwise, it attacks."
}

case object Eldthurs extends CreatureKind {
    val id = "eldthurs"
    val title = "Eldthurs"
    val value = 8
    val fame = 5
    val shares = true
    val priorities = $(MostBuildings, MostUnits, MostResources)
    val text = "When this creature appears or moves into a controlled territory, its owner must remove 1 small building on the territory."
}

case object Hvedrung extends CreatureKind {
    val id = "hvedrung"
    val title = "Hvedrung"
    val value = 7
    val fame = 4
    val shares = true
    val priorities = $(MostBuildings, MostResources, MostUnits)
    val text = "When this creature appears or moves into a territory, draw a new creature card; place the card next in the creature line and the miniature in its territory."
}

// Only placed by the Ancestral Graveyard tile
case object SpectralWarrior extends CreatureKind {
    val id = "spectral-warrior"
    val title = "Spectral Warrior"
    val value = 4
    val fame = 1
    val shares = true
    val priorities = $(MostBuildings, MostResources, MostUnits)
    val text = "Buildings in the same territory as this creature have no effect. When it is eliminated, remove it from the game."
    override def leaves = true
}

// Only appears on the Wyvern's Den tile
case object Wyvern extends CreatureKind {
    val id = "wyvern"
    val title = "Wyvern"
    val value = 9
    val fame = 6
    val shares = false
    val priorities = $(MostUnits, MostBuildings, MostResources)
    val text = "This creature does not share a territory with a player and attacks them when it moves into a territory. All territories are considered to be adjacent to it for purposes of movement. Before combat, the player removes 1 unit. If it loses a combat while outside its Den, instead of it being defeated, place it back on its Den. If it loses a combat while inside its Den, remove it from the game."
    override def leaves = true
}

// Wastelands expansion creatures (their rules are in wastelands.scala)
case object RockGolem extends CreatureKind {
    val id = "rock-golem"
    val title = "Rock Golem"
    val value = 7
    val fame = 4
    val shares = true
    val priorities = $(MostUnits, MostBuildings, MostResources)
    val text = "When spawning or moving, this creature attacks if there are buildings in the territory. During combat, both player and this creature add 1 axe for each skull rolled. If the creature rolls a skull/axe it always chooses the skull."
}

case object Myrkalf extends CreatureKind {
    val id = "myrkalf"
    val title = "Myrkalf"
    val value = 6
    val fame = 3
    val shares = true
    val priorities = $(MostBuildings, MostResources, MostUnits)
    val text = "Only when moving, this creature moves twice, without returning to its starting point. The owner of the territory in which this creature ends its movement must pay 1 wood or lose 2 fame."
}

case object GiantBoar extends CreatureKind {
    val id = "giant-boar"
    val title = "Giant Boar"
    val value = 5
    val fame = 2
    val shares = true
    val priorities = $(MostResources, MostBuildings, MostUnits)
    val text = "When spawning or moving into a territory with wood (including buildings), this creature attacks. When attacking, add 1 skull to its die, and if the defender wins, increase their reward by 2 fame."
}

case object Kobold extends CreatureKind {
    val id = "kobold"
    val title = "Kobold"
    val value = 3
    val fame = 0
    val shares = true
    val priorities = $(MostBuildings, MostUnits, MostResources)
    val text = "The territory containing this creature doesn't generate fame during Harvest (including buildings). However, once per Harvest, the owner of that territory may exchange 1 food for 1 wood (or vice-versa)."
}

case object Valdemar extends CreatureKind {
    val id = "valdemar"
    val title = "Valdemar"
    val value = 7
    val fame = 4
    val shares = true
    val priorities = $(MostResources, MostBuildings, MostUnits)
    val text = "When spawning or after moving, this creature removes 1 unit from its territory. While Valdemar is alive, all other creatures gain 1 axe bonus in all combats."
}

// Only on the Hrimgandr's Lair central tile; never moves
case object Hrimgandr extends CreatureKind {
    val id = "hrimgandr"
    val title = "Hrimgandr"
    val value = 8
    val fame = 8
    val shares = false
    val priorities = $
    val text = "Hrimgandr doesn't move during the creature phase and doesn't share its territory: it only defends itself. While Hrimgandr is alive, Winter costs are increased by one step for every player. If it is defeated, remove it from the game."
    override def leaves = true
}

// A creature card and its miniature; n is the color: 1 beige, 2 brown, 3 dark brown
case class Creature(kind : CreatureKind, n : Int) extends Card {
    // With Aggressive creatures (fan content) the card's ability is off; CardVersions.options follows the game being played
    def info = CardInfo(kind.title, "card-creature-" + kind.id + "-" + n, kind.fame, false, MapEffect,
        CardVersions.options.has(ModuleOption(AggressiveCreatures)).?(Creature.aggressiveText(kind)).|(kind.text))
    def color = n match { case 1 => "beige" ; case 2 => "brown" ; case _ => "dark brown" }
    def token = "creature-" + kind.id + "-" + n
    override def removable = false
    override def elem : Elem = kind.title.styled(styles.creature) ~ " (" ~ color.txt ~ ")"
}

object Creature {
    // Aggressive creatures (fan content): what is left of a creature's card
    def aggressiveText(k : CreatureKind) : String = "Aggressive creatures: no ability. This creature does not share its territory with a player and attacks them when it appears or moves into a territory." + (k == Hrimgandr).?(" It never moves.").|("")

    val all : $[Creature] = $(Creature(CreatureWolf, 1), Creature(CreatureWolf, 2), Creature(CreatureWolf, 3), Creature(BrownBear, 1), Creature(BrownBear, 2), Creature(Draugr, 1), Creature(Draugr, 2), Creature(FallenValkyrie, 1), Creature(FallenValkyrie, 2))

    // Wilderness: added to the creature deck
    val wild : $[Creature] = $(Creature(DraugrJotunn, 1), Creature(DraugrJotunn, 2), Creature(Eldthurs, 1), Creature(Eldthurs, 2), Creature(Hvedrung, 1))

    // Wilderness: set aside for the Ancestral Graveyard and the Wyvern's Den
    val spectral : $[Creature] = $(Creature(SpectralWarrior, 1), Creature(SpectralWarrior, 2))
    val wyvern = Creature(Wyvern, 1)

    val expansion : $[Creature] = wild ++ spectral :+ wyvern

    // Wastelands: added to the creature deck; Hrimgandr only on its Lair
    val waste : $[Creature] = $(Creature(RockGolem, 1), Creature(RockGolem, 2), Creature(Myrkalf, 1), Creature(Myrkalf, 2), Creature(GiantBoar, 1), Creature(GiantBoar, 2), Creature(Kobold, 1), Creature(Kobold, 2), Creature(Valdemar, 1))
    val hrimgandr = Creature(Hrimgandr, 1)

    // The prototype Dark Vaettir (DarkVaettirOption), beige and brown, added to the creature deck
    val darkVaettir : $[Creature] = $(Creature(DarkVaettir, 1), Creature(DarkVaettir, 2))

    // The creature deck of a game
    def deck(implicit game : Game) : $[Creature] = (all ++ Wild.creaturesOn.??(wild) ++ Waste.creaturesOn.??(waste) ++ game.options.has(DarkVaettirOption).??(darkVaettir)).%(c => BanCreature.allowed(c.kind, game.options))
}

// A creature attacked by the current Move action, in the territory with this anchor
case class CreatureFight(area : AreaRef, creature : Creature) extends Record


// The More Creatures variant: after passing, a player may make a creature appear
case object MoreCreatures extends GameOption with ToggleOption {
    val group = "Base game".txt
    def valueOn = "More creatures!".txt
    override val explain = $(
        "Rulebook variant: after taking their Development card, a player may make a creature appear on a free lair (or in any territory without a creature), unless there are already as many creatures on the map as players.",
        "Needs the " ~ "Creatures".hl ~ " module.",
    )
    override def required(all : $[BaseOption]) = $($(ModuleOption(Creatures)))
}


// SETUP
case class ShuffledCreaturesAction(shuffled : $[Creature], tiles : $[String]) extends ShuffledAction[Creature]
case class ShuffledCreaturesRestAction(top : $[Creature], shuffled : $[Creature], tiles : $[String]) extends ShuffledAction[Creature]

// APPARITION
case class CreatureAppearAction(f : Faction, area : AreaRef, activate : Boolean, then : ForcedAction) extends ForcedAction
case class ShuffledCreatureDiscardAction(shuffled : $[Creature], f : Faction, area : AreaRef, activate : Boolean, then : ForcedAction) extends ShuffledAction[Creature]
case class CreatureEffectAction(c : Creature, then : ForcedAction) extends ForcedAction

// CREATURE PHASE
case class CreatureActivateAction(l : $[Creature]) extends ForcedAction
case class CreatureMoveChoiceAction(self : Faction, c : Creature, to : AreaRef, l : $[Creature]) extends BaseAction("Creature phase:", c, "is tied between territories; move it to")(to) with MapTarget { def target = to }
case class CreatureMoveAction(c : Creature, to : AreaRef, l : $[Creature]) extends ForcedAction

case class CreaturesActAction(l : $[Creature]) extends ForcedAction

// COMBAT
case class CreatureDeclareAction(f : Faction, e : MoveEffect, left : $[AreaRef], then : ForcedAction) extends ForcedAction
case class CreatureAttackAction(self : Faction, area : AreaRef, c : Creature, e : MoveEffect, left : $[AreaRef], then : ForcedAction) extends BaseAction("Attack a creature")(c, "in", area) with MapTarget { def target = area }
case class CreatureDeclareDoneAction(self : Faction, e : MoveEffect, then : ForcedAction) extends BaseAction("Attack a creature")("Attack no more creatures")
case class CreatureFightAction(self : Faction, area : AreaRef, c : Creature, e : MoveEffect, then : ForcedAction) extends BaseAction("Fight in")(area, "against", c) with MapTarget { def target = area }
// attacking: the player attacks the creature; otherwise the creature attacks the player
case class CreatureCombatAction(f : Faction, area : AreaRef, c : Creature, e : MoveEffect, attacking : Boolean, then : ForcedAction) extends ForcedAction
case class CreatureFoodAction(self : Faction, area : AreaRef, c : Creature, e : MoveEffect, attacking : Boolean, food : Int, then : ForcedAction) extends BaseAction(self, "spends food for the fight against", c, Break, CreatureFightInfo(self, area, c, e, attacking))((food == 0).?("No food".txt).|(Amount(food.hl, Food.elem)))
case class CreaturePlayerRolledAction(f : Faction, area : AreaRef, c : Creature, e : MoveEffect, attacking : Boolean, food : Int, random : DieFace, then : ForcedAction) extends RandomAction[DieFace]
// Liv's reroll (Warchiefs module), and going on with the player's face
case class CreatureRerollAction(f : Faction, area : AreaRef, c : Creature, e : MoveEffect, attacking : Boolean, food : Int, then : ForcedAction) extends ForcedAction
case class CreatureRerolledAction(f : Faction, area : AreaRef, c : Creature, e : MoveEffect, attacking : Boolean, food : Int, random : DieFace, then : ForcedAction) extends RandomAction[DieFace]
case class CreatureFaceAction(f : Faction, area : AreaRef, c : Creature, e : MoveEffect, attacking : Boolean, food : Int, face : DieFace, then : ForcedAction) extends ForcedAction
case class CreatureCunningAskAction(f : Faction, area : AreaRef, c : Creature, e : MoveEffect, spent : $[Resource], then : ForcedAction) extends ForcedAction
case class CreatureCunningAction(self : Faction, area : AreaRef, c : Creature, e : MoveEffect, r : Resource, spent : $[Resource], then : ForcedAction) extends BaseAction("Liv's Cunning".hl, "spend for the fight", spent.any.?("(" ~ spent./(_.elem).join(" ") ~ " so far)").|(Empty), Break, CreatureFightInfo(self, area, c, e, true))("1", r)
case class CreatureCunningDoneAction(self : Faction, area : AreaRef, c : Creature, e : MoveEffect, spent : $[Resource], then : ForcedAction) extends BaseAction("Liv's Cunning".hl, Break, CreatureFightInfo(self, area, c, e, true))(spent.none.?("Spend nothing").|("Throw dice"))
case class CreatureFoodPaidAction(f : Faction, area : AreaRef, c : Creature, e : MoveEffect, attacking : Boolean, food : Int, then : ForcedAction) extends ForcedAction
case class CreatureFoodStartAction(f : Faction, area : AreaRef, c : Creature, e : MoveEffect, attacking : Boolean, then : ForcedAction) extends ForcedAction
case class CreatureRolledAction(f : Faction, area : AreaRef, c : Creature, e : MoveEffect, attacking : Boolean, food : Int, face : DieFace, random : DieFace, then : ForcedAction) extends RandomAction[DieFace]
// The fight decided, once the clan picked its casualties if it has a choice (ChooseCasualties)
case class CreatureResolveAction(f : Faction, area : AreaRef, c : Creature, e : MoveEffect, attacking : Boolean, food : Int, face : DieFace, random : DieFace, then : ForcedAction) extends ForcedAction

// MORE CREATURES VARIANT
case class MoreCreaturesAction(self : Faction, area : AreaRef, then : ForcedAction) extends BaseAction("More creatures!", "a new creature appears in")(area) with MapTarget { def target = area }
case class MoreCreaturesSkipAction(self : Faction, then : ForcedAction) extends BaseAction("More creatures!")("No new creature")


// The Creature phase's moves as things stand ("show monster movement", Discord northgard-feedback, 2026-11-26): each creature in line
// order, the territories it would move to at each step (more than one: a tie the first player breaks, and the first is assumed for the
// creatures after it), a Myrkalf's two steps. Worked out on the game with game.creatureAt put back after, so display only; what the
// phase does on the way (Hvedrung's call, a fight) isn't foreseen
case class CreatureForecast(c : Creature, from : AreaRef, steps : $[$[AreaRef]])

object CreatureForecast {
    def moving(c : Creature)(implicit game : Game) = c.kind != Hrimgandr && (PCExpansion.on.not || PCExpansion.moves(c))

    def all(implicit game : Game) : $[CreatureForecast] = {
        val saved = game.creatureAt

        try {
            game.creatureLine.%(game.creatureAt.contains).%(moving)./{ c =>
                val start = game.creatureAt(c)
                val first = CreaturesExpansion.destinations(c)./(_.anchor)

                first.headOption.foreach(a => game.creatureAt += c -> a)

                val second : $[$[AreaRef]] =
                    if (first.any && c.kind == Myrkalf && game.noAbilities.not) {
                        val home = game.board.territory(start)
                        val l = CreaturesExpansion.destinations(c).%(_ != home)./(_.anchor)
                        l.headOption.foreach(a => game.creatureAt += c -> a)
                        l.any.$(l)
                    }
                    else $

                CreatureForecast(c, start, first.any.$(first) ++ second)
            }
        }
        finally {
            game.creatureAt = saved
        }
    }
}

object CreaturesExpansion extends Expansion {
    // Territories f controls that hold creatures it could attack with a Move action
    def attackable(f : Faction)(implicit game : Game) : $[Territory] =
        game.has(Creatures).??(game.controlled(f).%(t => game.creaturesIn(t).any))

    def buildingPoints(t : Territory)(implicit game : Game) = game.buildingsIn(t).map(x => x._2.large.?(3).|(1)).sum

    def score(p : CreaturePriority, t : Territory)(implicit game : Game) : Int = p match {
        case MostBuildings => buildingPoints(t)
        case MostUnits => game.seating.but(Automa).%(game.robotos(_).not)./(game.figures(t, _)).sum
        case MostResources =>
            val (food, wood, lore) = game.produce(t)
            food + wood + lore
    }

    // Where a creature moves: an adjacent territory (Rough borders don't matter) without a creature,
    // with units if possible, then by its priorities; the first player breaks the remaining ties.
    // Creatures ignore the Automa's figures when choosing (a ruling from Robotos, 2026-10-05).
    // They ignore the Robotos bot's clans: they avoid territories with its units, but a creature still
    // moves into one when every other way is closed (it must move if it can), and its units count for nothing.
    // Every territory is adjacent to the Wyvern
    def destinations(c : Creature)(implicit game : Game) : $[Territory] = {
        val t = game.board.territory(game.creatureAt(c))
        val near = (c.kind == Wyvern && game.noAbilities.not).?(game.board.territories.but(t)).|(game.board.adjacent(t).map(_._1))
        val open = near.%(o => game.creaturesIn(o).none).%(o => PCExpansion.hallSafe(o).not)
        val clear = open.%(o => game.present(o).exists(game.robotos).not)
        val free = clear.any.?(clear).|(open)
        val peopled = free.%(o => game.present(o).but(Automa).%(game.robotos(_).not).any)

        c.kind.priorities.foldLeft(peopled.any.?(peopled).|(free)) { (l, p) =>
            if (l.none) l else { val m = l./(score(p, _)).max ; l.%(score(p, _) == m) }
        }
    }

    def removeCreature(c : Creature)(implicit game : Game) {
        game.creatureLine = game.creatureLine.but(c)
        game.creatureAt -= c
        if (c.kind.leaves.not)
            game.creatureDiscard :+= c
    }

    def perform(action : Action, soft : Void)(implicit game : Game) = action @@ {
        // SETUP: N+1 creatures of value 6 or less on top, the rest shuffled below
        case ShuffledTilesAction(tiles) =>
            Shuffle[Creature](Creature.deck.%(_.kind.value <= 6), ShuffledCreaturesAction(_, tiles))

        case ShuffledCreaturesAction(low, tiles) =>
            val top = low.take(game.arity + 1)
            Shuffle[Creature](low.drop(top.num) ++ Creature.deck.%(_.kind.value > 6), ShuffledCreaturesRestAction(top, _, tiles))

        case ShuffledCreaturesRestAction(top, rest, tiles) =>
            game.creatureDeck = top ++ rest

            log("The creature cards were shuffled")

            MapExpansion.perform(ShuffledTilesAction(tiles), soft)

        // A tile with a lair: a creature appears there; during setup it does nothing else
        case TilePlacedAction(f, tile, spot, setup, then) =>
            Then(Tiles(tile).areas.%(_.lair).foldRight(then)((a, next) => CreatureAppearAction(f, AreaRef(spot.x, spot.y, a.id), setup.not, next)))

        // APPARITION
        case CreatureAppearAction(f, area, activate, then) =>
            if (game.creatureDeck.none && game.creatureDiscard.any)
                Shuffle[Creature](game.creatureDiscard, ShuffledCreatureDiscardAction(_, f, area, activate, then))
            else
            if (game.creatureDeck.none) {
                log("No creature card was left to appear")
                Then(then)
            }
            else {
                val c = game.creatureDeck.head
                game.creatureDeck = game.creatureDeck.drop(1)
                game.creatureLine :+= c
                game.creatureAt += c -> area

                log(c, "appeared in", game.board.territory(area).anchor)

                if (activate)
                    Then(CreatureEffectAction(c, then))
                else
                    Then(then)
            }

        case ShuffledCreatureDiscardAction(l, f, area, activate, then) =>
            game.creatureDeck = l
            game.creatureDiscard = $

            log("The creature discard pile was shuffled into a new draw pile")

            Then(CreatureAppearAction(f, area, activate, then))

        // What a creature does when it appears or moves
        case CreatureEffectAction(c, then) =>
            val t = game.board.territory(game.creatureAt(c))
            val owner = game.present(t).single

            (c.kind, owner) match {
                case (Draugr, Some(o)) =>
                    game.removeFigures(t, o, 1)
                    game.note("draugr")
                    o.log("lost a unit to", c, "in", t.anchor)
                    Then(then)

                case (FallenValkyrie, Some(o)) =>
                    log(c, "attacks", o, "in", t.anchor)
                    Then(CreatureCombatAction(o, t.anchor, c, MoveEffect(0), false, then))

                // The prototype Dark Vaettir shares its territory with nobody either
                case (DarkVaettir, Some(o)) =>
                    log(c, "attacks", o, "in", t.anchor)
                    Then(CreatureCombatAction(o, t.anchor, c, MoveEffect(0), false, then))

                case _ =>
                    Then(then)
            }

        // 2.5 CREATURE PHASE: from left to right, each creature moves, then acts
        case CreaturePhaseAction =>
            if (game.creatureLine.any) {
                log(SingleLine)
                log("Creature phase")
            }

            Then(CreatureActivateAction(game.creatureLine))

        case CreatureActivateAction(Nil) =>
            Then(ScorchedHarvestAction)

        case CreatureActivateAction(c :: rest) =>
            if (game.creatureLine.has(c).not)
                Then(CreatureActivateAction(rest))
            else {
                val l = destinations(c)

                if (l.none) {
                    log(c, "could not move")
                    Then(CreatureEffectAction(c, CreatureActivateAction(rest)))
                }
                else
                if (l.num == 1)
                    Then(CreatureMoveAction(c, l.head.anchor, rest))
                else
                    Ask(game.first).each(l)(t => CreatureMoveChoiceAction(game.first, c, t.anchor, rest))
            }

        case CreatureMoveChoiceAction(f, c, to, rest) =>
            Then(CreatureMoveAction(c, to, rest))

        case CreatureMoveAction(c, to, rest) =>
            game.creatureAt += c -> to
            game.note("creature-move")

            log(c, "moved to", to)

            Then(CreatureEffectAction(c, CreatureActivateAction(rest)))

        // COMBAT: once the moves are made, a Fallen Valkyrie with the player's units must be fought,
        // and the player may attack one other creature in each territory they share with creatures
        case MoveEndAction(f, e, then) =>
            val l = game.board.territories.%(t => game.present(t) == $(f) && game.creaturesIn(t).any)
            val forced = l.%(game.hostileIn)

            game.creatureFights = forced./(t => CreatureFight(t.anchor, game.creaturesIn(t).%(game.aggressive).head))

            game.creatureFights.foreach(x => f.log("must fight", x.creature, "in", x.area))

            Then(CreatureDeclareAction(f, e, l.diff(forced)./(_.anchor), then))

        case CreatureDeclareAction(f, e, left, then) =>
            if (left.none)
                Then(CombatsAction(f, e, then))
            else
                Ask(f)
                    .some(left)(a => game.creaturesIn(game.board.territory(a))./(c => CreatureAttackAction(f, a, c, e, left, then)))
                    .add(CreatureDeclareDoneAction(f, e, then))

        case CreatureAttackAction(f, a, c, e, left, then) =>
            game.creatureFights :+= CreatureFight(a, c)

            f.log("will attack", c, "in", a)

            Then(CreatureDeclareAction(f, e, left.but(a), then))

        case CreatureDeclareDoneAction(f, e, then) =>
            Then(CombatsAction(f, e, then))

        case CreatureFightAction(f, a, c, e, then) =>
            game.creatureFights = game.creatureFights.%(_.area != a)

            log(f, "attacks", c, "in", a)

            Then(CreatureCombatAction(f, a, c, e, true, then))

        // The player may spend food; the creature can't
        case CreatureCombatAction(f, a, c, e, attacking, then) =>
            game.fights += 1
            // Minerals: each creature fight asks again whether to spend an Iron
            game.ironAsked = game.ironAsked.but(f)
            game.ironFight = game.ironFight.but(f)
            game.note("creature-fight")
            game.battle = |(a)

            // The Wyvern (Wilderness): the player first removes 1 unit, and may have none left
            val t = game.board.territory(a)

            if (c.kind == Wyvern && game.noAbilities.not) {
                game.removeFigures(t, f, 1)
                f.log("removed a unit before fighting", c)
            }

            if (game.figures(t, f) == 0) {
                log(c, "won the fight in", a)
                Then(FightOverAction(then))
            }
            else {
                val food = CreatureFoodStartAction(f, a, c, e, attacking, FightOverAction(then))
                // New Blood: Ox Clan's Ancestral Equipment tokens, chosen in step 1
                val step = game.has(NewBlood).?(GearCreatureAskAction(f, a, e, attacking, food) : ForcedAction).|(food)

                // Step 1: Signy and Brand (Warchiefs module)
                if (game.has(Warchiefs))
                    // Mielikki attacking a creature brings a lynx too (2026-11-02), in games with MielikkiAgainstCreatures
                    Then((f == Lynx && attacking && game.options.has(MielikkiAgainstCreatures) && game.options.has(PrintedNewBlood)).?(MielikkiCreatureAction(a, ChiefStepOneAction($(f), a, step)) : ForcedAction).|(ChiefStepOneAction($(f), a, step)))
                else
                    Then(step)
            }

        // Liv's Cunning: wood or lore may be spent like food, one at a time
        case CreatureFoodStartAction(f, a, c, e, attacking, then) if attacking && e.special == LivMove =>
            Then(CreatureCunningAskAction(f, a, c, e, $, then))

        case CreatureCunningAskAction(f, a, c, e, spent, then) =>
            val max = game.figures(game.board.territory(a), f)

            Ask(f)
                .some(Resource.all.%(r => f.has(r) > 0 && spent.num < max))(r => $(CreatureCunningAction(f, a, c, e, r, spent, then)))
                .add(CreatureCunningDoneAction(f, a, c, e, spent, then))

        case CreatureCunningAction(f, a, c, e, r, spent, then) =>
            f.gain(r, -1)

            Then(CreatureCunningAskAction(f, a, c, e, spent :+ r, then))

        case CreatureCunningDoneAction(f, a, c, e, spent, then) =>
            if (spent.any)
                f.log("spent", spent./(_.elem).join(" "), "with", "Liv's Cunning".hl)

            Then(CreatureFoodPaidAction(f, a, c, e, true, spent.num, then))

        // The prototype Dark Vaettir: a clan it attacks can't spend food
        case CreatureFoodStartAction(f, a, c, e, attacking, then) if attacking.not && c.kind == DarkVaettir && game.noAbilities.not =>
            if (f.food > 0)
                f.log("can't spend", Food, "against", c)
            Then(CreatureFoodAction(f, a, c, e, attacking, 0, then))

        case CreatureFoodStartAction(f, a, c, e, attacking, then) =>
            val t = game.board.territory(a)
            val max = math.min(f.food, game.figures(t, f))

            if (max <= 0)
                Then(CreatureFoodAction(f, a, c, e, attacking, 0, then))
            else
                Ask(f).each(0.to(max).$)(k => CreatureFoodAction(f, a, c, e, attacking, k, then))

        case CreatureFoodAction(f, a, c, e, attacking, food, then) =>
            f.food -= food

            if (food > 0)
                f.log("spent", food.hl, Food)

            Then(CreatureFoodPaidAction(f, a, c, e, attacking, food, then))

        case CreatureFoodPaidAction(f, a, c, e, attacking, food, then) =>
            Random[DieFace](NorthgardDie.faces, CreaturePlayerRolledAction(f, a, c, e, attacking, food, _, then))

        // Casualties don't hurt creatures, so a player always takes the point
        case CreaturePlayerRolledAction(f, a, c, e, attacking, food, face, then) if MilitaryExpansion.creatureReroll(game.board.territory(a), f) =>
            // Military paths, Leadership 2 and Legions 3 (MilitaryRerollCreatures): their reroll first, as against a clan (then MilitaryCreatureKeptAction)
            MilitaryExpansion.creatureRerollAsk(f, a, c, e, attacking, food, face, false, then)

        case CreaturePlayerRolledAction(f, a, c, e, attacking, food, face, then) =>
            f.log("rolled", face)

            // Liv may reroll once (Warchiefs module)
            if (Warchief.reroll(game.board.territory(a), f))
                Ask(f)
                    .add(RerollInfoAction(f, true, CreatureFaceAction(f, a, c, e, attacking, food, face, then)))
                    .add(LivRerollAction(f, CreatureRerollAction(f, a, c, e, attacking, food, then)))
                    .add(LivKeepAction(f, CreatureFaceAction(f, a, c, e, attacking, food, face, then)))
            else
            // Ancestral Equipment 3 (Ox Clan): roll again
            if (f == Ox && game.gearFight.has(3))
                Ask(f)
                    .add(RerollInfoAction(f, false, CreatureFaceAction(f, a, c, e, attacking, food, face, then)))
                    .add(GearRerollAction(f, CreatureRerollAction(f, a, c, e, attacking, food, then)))
                    .add(GearKeepAction(f, CreatureFaceAction(f, a, c, e, attacking, food, face, then)))
            else
                Then(CreatureFaceAction(f, a, c, e, attacking, food, face, then))

        case CreatureRerollAction(f, a, c, e, attacking, food, then) =>
            Random[DieFace](NorthgardDie.faces, CreatureRerolledAction(f, a, c, e, attacking, food, _, then))

        // BothRerolls: after the Military path's reroll, on as if that die was kept (Liv's and Ox's rerolls offered)
        case CreatureRerolledAction(f, a, c, e, attacking, food, face, then) if game.pathRerolled.has(f) =>
            game.pathRerolled = game.pathRerolled.but(f)
            game.note("path-reroll-then")

            Then(MilitaryCreatureKeptAction(f, a, c, e, attacking, food, face, false, then))

        case CreatureRerolledAction(f, a, c, e, attacking, food, face, then) if MilitaryExpansion.creatureReroll(game.board.territory(a), f) =>
            // After Liv's or Ancestral Equipment's reroll, the Military path's
            MilitaryExpansion.creatureRerollAsk(f, a, c, e, attacking, food, face, true, then)

        case CreatureRerolledAction(f, a, c, e, attacking, food, face, then) =>
            f.log("rolled", face)

            Then(CreatureFaceAction(f, a, c, e, attacking, food, face, then))

        // Surtr (Dragon Clan's warchief) adds the point or the casualty not rolled, against creatures too
        case CreatureFaceAction(f, a, c, e, attacking, food, face, then) =>
            MilitaryExpansion.creatureDieDone(f)

            val own = NewBloodExpansion.surtr(f, game.board.territory(a), face.choice.?(NorthgardDie.point).|(face))
            Random[DieFace](NorthgardDie.faces, CreatureRolledAction(f, a, c, e, attacking, food, own, _, then))

        // A creature's die is rolled by another player; it always takes the point
        case CreatureRolledAction(f, a, c, e, attacking, food, face, random, then) =>
            log(c, "rolled", random)

            Then(CreatureResolveAction(f, a, c, e, attacking, food, face, random, then))

        case CreatureResolveAction(f, a, c, e, attacking, food, face, random, then) =>
            // Wastelands: a Rock Golem takes the skull, a Giant Boar attacking adds one
            val cface = game.has(Wastelands).?(WastelandsExpansion.creatureFace(c, attacking, random)).|(random.choice.?(NorthgardDie.point).|(random))

            val t = game.board.territory(a)
            val here = game.working(t)
            // The casualties that remove every figure (a Warchiefs PC version warchief takes 2)
            val units = game.toughness(t, f)

            // The attacker's card bonus or the defender's Fortresses; Defense Towers only add casualties, which creatures ignore,
            // except with the Tower PC version: 1 point each
            val bonus = attacking.?(e.bonus).|(0)
            val axe = (attacking && e.special == AxeMove).??(1)
            val fortress = attacking.not.??(2 * here.count(_ == Fortress))
            val snake = (f == Snake && game.scorchedIn(t)).??(1)
            // Robotos: 1 more combat point when it attacks
            val robo = (attacking && game.robotos(f)).??(1)
            // Dragon Clan's Tenacious Grudge: 1 point for each unit on the Sacrificial Pyre
            val grudge = (attacking && f == Dragon && e.special == GrudgeMove).??(game.pyre.num)
            // Surtr's Wrath (printed New Blood): 1 point for each unit sacrificed from the Pyre
            val surtr = (attacking && f == Dragon).??(game.surtrPoints)
            // Wastelands: Rock Golem, Valdemar, Thor's Wrath, Landvidi, the Gate of Helheim and Urdarbrunn
            val (pws, cws) = game.has(Wastelands).?(WastelandsExpansion.creaturePoints(f, t, c, attacking, face, cface)).|(($[(Int, Elem)](), $[(Int, Elem)]()))
            val pw = pws.map(_._1).sum
            val cw = cws.map(_._1).sum
            val urdar = game.has(Wastelands).??(WastelandsExpansion.creatureIgnored(f, t, attacking))
            // Ox Clan's Ancestral Equipment tokens: their points, and token 7's ignored casualty
            val gear = NewBloodExpansion.gearPoints(f, food)
            val tower = TowersExpansion.towerPoints(t)
            // The Lion Kingdom's Ost: its Lords next to the fight join the attack
            val ost = LionExpansion.ostPoints(f, t, attacking)
            val lords = LionExpansion.creatureLordPoints(f, t)
            val vow = LionExpansion.vowChapelPoints(f, t, e, attacking)
            val ps = game.strength(t, f, attacking) + bonus + axe + fortress + snake + robo + grudge + surtr + gear + tower + ost + lords + vow + food + face.points + pw
            // Shieldbearers cancel 1 casualty; Halvard defending ignores 1 inflicted by the attacking creature
            val shield = math.min(cface.casualties, (attacking && (e.special == ShieldMove || e.special == BorgildMove)).??(1) + Warchief.shield(t, f, attacking) + urdar + NewBloodExpansion.ignored(f) + PCExpansion.hallShield(f, t) + FameUpgradesExpansion.boneyard(f, t).??(cface.casualties))
            val pc = cface.casualties - shield
            val cs = c.kind.value + cface.points + cw

            // The clan picks its casualties when it has a choice, before anything is told
            val pick = MapExpansion.pickCasualties($(f -> math.min(pc, units)), t, CreatureResolveAction(f, a, c, e, attacking, food, face, random, then))

            if (pick.any)
                pick.get
            else {

                def extra(l : (Int, Elem)*) : Elem = l.toList.filter(_._1 > 0).map { case (n, what) => "(" ~ n.hl ~ " from " ~ what ~ ")" }.join(" ")

                // Everything but the units and the die, as in the fight with a clan
                val extras = $(bonus -> "the card".txt, axe -> "Axe Throwers".hl, fortress -> Fortress.elem, snake -> "Scorched Earth".hl, robo -> "Robotos".hl, grudge -> "Tenacious Grudge".hl, surtr -> "Surtr's Wrath".hl, gear -> "Ancestral Equipment".hl, tower -> DefenseTower.elem, ost -> "Ost".hl, lords -> "Lords".hl, vow -> "Hildegard's Vow".hl) ++ pws
                f.log("scored", CombatIcon.axes(ps), extra((FightPoints.others(f, t, attacking) ++ extras) : _*))
                log(c, "scored", CombatIcon.axes(cs), extra(cws : _*), (pc > 0 || shield > 0).?("and inflicted " ~ CombatIcon.skulls(pc)).|(Empty), (shield > 0).?("(" ~ shield.hl ~ " cancelled)").|(Empty))

                // Losing all units loses the fight; otherwise ties go to the defender
                val won = pc < units && attacking.?(ps > cs).|(ps >= cs)

                // The Wyvern goes back to its Den unless it lost there (Wilderness)
                val den = (c.kind == Wyvern && game.noAbilities.not && Wild.homeIn(t).not).??(Wild.homes)

                // The combat report, from the same sums; creatures ignore casualties, so the clan inflicts none
                val wyvernBack = won && c.kind == Wyvern && game.noAbilities.not && Wild.homeIn(t).not && Wild.homes.any
                // The fame for defeating it (below): the creature's own, a Giant Boar's 2 more as the defender, Bold Maneuver's 2
                val fame = (won && den.none).??($(c.kind.fame -> ("defeating " ~ c.elem), (c.kind == GiantBoar && attacking.not && game.noAbilities.not).??(2) -> "defeating it as the defender".txt) ++
                    (won && attacking && e.special == BoldMove).$(2 -> RaidCard("bold-maneuver").elem)).filter(_._1 > 0)
                val player = FightSide(f, attacking, FightPoints.parts(f, t, attacking, extras ++ $(food -> Food.elem, face.points -> "the die".txt)), ps, $, 0, math.min(pc, units)).copy(fame = fame)
                val creature = FightSide(None, c.elem, attacking.not, ($(c.kind.value -> "its strength".txt, cface.points -> "the die".txt) ++ cws).filter(_._1 > 0), cs,
                    $(cface.casualties -> "the die".txt, -shield -> "cancelled".txt).filter(_._1 != 0), pc, 0, won.?(wyvernBack.?("was driven back to its Den".txt).|("was defeated".txt)).|(Empty))
                game.fightReport = |(FightReport(a, attacking.?(player).|(creature), attacking.?(creature).|(player), |(won == attacking), won.not && pc >= units))

                val readers = CombatReport.readers(attacking.?(f), attacking.not.?(f))
                // Clan Fame upgrades: Eagle's Boneyard is asked after the reports (FameUpgradesExpansion.after)
                def next(then : ForcedAction) = (readers.any).?(Then(CombatReportAction(readers, ClanPowers.report(FameUpgradesExpansion.after(then))))).|(Then(ClanPowers.report(FameUpgradesExpansion.after(then))))

                val before = game.count(t, f)
                val specials = game.specialsIn(t, f)
                game.removeCasualties(t, f, math.min(pc, units))

                // Mielikki's Wisdom: 1 lore once a casualty is rolled
                if (attacking)
                    NewBloodExpansion.wisdom(f, e, face.casualties > 0 || cface.casualties > 0)

                // Clan Fame upgrades: Kraken's Spectral Warriors
                FameUpgradesExpansion.creatureFight(f, attacking, before - game.count(t, f), false)

                // Kara's Devotion (NewBloodPrintFile): against creatures too
                if (attacking)
                    NewBloodExpansion.karaCreature(f, a, e, won, face.casualties, won.not && game.figures(t, f) > 0 && game.aggressive(c))

                // Alternative victory: Valhalla counts units lost to creatures too
                game.advance(f, "valhalla", math.min(pc, units))

                // Svarn's Menders: the attacker's casualties wait on the card
                if (attacking && e.special == SvarnMove) {
                    game.mended += before - game.count(t, f)
                    if (game.options.has(MendFigures))
                        game.mendedFigures ++= specials.diff(game.specialsIn(t, f))
                }

                // Sea module: Bold Maneuver gives 2 fame per combat won
                if (won && attacking && e.special == BoldMove) {
                    f.addFame(2, FameCreatures)
                    f.log("gained", 2.hl, FameIcon(), "for winning with", RaidCard("bold-maneuver"))
                }

                // Clan Fame upgrades: Eagle's Boneyard may go there
                if (won)
                    FameUpgradesExpansion.won(f, a)

                if (won && den.any) {
                    game.creatureAt += c -> den.head
                    game.note("wyvern-back")

                    f.log(CombatReport.link("drove"), c, "back to its Den")

                    next(then)
                }
                else
                if (won) {
                    removeCreature(c)
                    f.addFame(c.kind.fame, FameCreatures)
                    game.note("creature-defeated")
                    game.advance(f, "hunting")

                    f.log(CombatReport.link("defeated"), c, "and gained", c.kind.fame.hl, FameIcon(), c.kind.leaves.?("(it leaves the game)".txt).|(Empty))

                    // Military paths: twice its fame in MXP
                    MilitaryExpansion.defeated(f, c)

                    // Clan Fame upgrades: Ox's Warcraft
                    FameUpgradesExpansion.creatureFight(f, attacking, 0, true)

                    // Wastelands: a Giant Boar that attacked gives 2 more fame
                    if (c.kind == GiantBoar && attacking.not && game.noAbilities.not) {
                        f.addFame(2, FameCreatures)
                        f.log("gained", 2.hl, "more", FameIcon(), "for defeating", c, "as the defender")
                    }

                    if (attacking && f == Wolf) {
                        f.food += 1
                        f.log("collected", 1.hl, Food, "for winning as the attacker")
                        ClanPowers.note(PowerNote(f, |(a), f.elem ~ " collects 1 food for winning a fight as the attacker.", food = 1))
                    }

                    // Beating a Fallen Valkyrie takes its territory
                    if (attacking && f == Stag && game.aggressive(c)) {
                        f.addFame(1, FameCreatures)
                        f.log("gained", 1.hl, FameIcon(), "for conquering a territory")
                        ClanPowers.note(PowerNote(f, |(a), f.elem ~ " gains 1 fame for each territory it conquers.", fame = 1))
                    }

                    next(then)
                }
                else {
                    log(c, CombatReport.link("won"), "the fight in", a)

                    // Attacking a creature that shares its territory, the units simply stay
                    if (game.figures(t, f) > 0 && (attacking.not || game.aggressive(c)))
                        next(RetreatAction(f, a, false, then))
                    else
                        next(then)
                }
            }

        // MORE CREATURES VARIANT
        case PassedAction(f) if options.has(MoreCreatures) =>
            val free = game.board.territories.%(t => game.creaturesIn(t).none)
            val lairs = free.%(t => t.areas.exists(a => game.board.spec(a).lair))

            if (game.creatureLine.num < factions.num && (game.creatureDeck.any || game.creatureDiscard.any) && free.any)
                Ask(f).each(lairs.any.?(lairs).|(free))(t => MoreCreaturesAction(f, t.anchor, NextTurnAction(f))).add(MoreCreaturesSkipAction(f, NextTurnAction(f)))
            else
                Then(NextTurnAction(f))

        // On the lair if there is one; the creature doesn't move but acts
        case MoreCreaturesAction(f, a, then) =>
            val t = game.board.territory(a)
            val area = t.areas.find(x => game.board.spec(x).lair).|(a)

            game.note("more-creatures")

            Then(CreatureAppearAction(f, area, true, then))

        case MoreCreaturesSkipAction(f, then) =>
            Then(then)

        case _ => UnknownContinue
    }
}


// Marzaus's "Fan creatures" (AggressiveCreatures, fan content; Discord, northgard-fanmade-content, 2026-10-23): creatures have
// no abilities, and every creature is aggressive. Like a Fallen Valkyrie, a creature that appears or moves into a clan's territory
// attacks it, and units moving into a creature's territory must fight it (game.aggressive, game.hostileIn). The passive abilities
// are off in game.bearIn, wolfIn, koboldIn and ghostIn, and the fight ones where they are (game.noAbilities)
object AggressiveCreaturesExpansion extends Expansion {
    def perform(action : Action, soft : Void)(implicit game : Game) = action @@ {
        // Every creature acts like a Fallen Valkyrie (and the Robotos bot's clans are still ignored, RobotosExpansion)
        case CreatureEffectAction(c, then) if game.creatureAt.contains(c) =>
            val t = game.board.territory(game.creatureAt(c))

            game.present(t).single match {
                // PC version (PCHallSafe): no attack on a Town Hall in years 1 and 2
                case Some(o) if PCExpansion.hallSafe(t) =>
                    game.note("hall-safe")
                    Then(then)
                case Some(o) =>
                    log(c, "attacks", o, "in", t.anchor)
                    Then(CreatureCombatAction(o, t.anchor, c, MoveEffect(0), false, then))
                case None =>
                    Then(then)
            }

        // A Myrkalf moves once, like every creature (Hrimgandr still never moves)
        case CreatureActivateAction(c :: rest) if c.kind == Myrkalf =>
            CreaturesExpansion.perform(action, soft)

        case _ => UnknownContinue
    }
}


// CreaturesMoveFirst: in the Creature phase every creature moves before any acts. It comes before every other expansion, so a
// creature's act (CreatureEffectAction) is held back whoever would take it over, and comes once all have moved, in the creature
// line's order, through CreaturesActAction. Hvedrung's call is let through as it moves, so the creature it calls moves next
object CreaturesMoveFirstExpansion extends Expansion {
    def perform(action : Action, soft : Void)(implicit game : Game) = action @@ {
        case CreatureEffectAction(c, then @ CreatureActivateAction(_)) if c.kind != Hvedrung =>
            if (game.creaturesToAct.has(c).not)
                game.creaturesToAct :+= c

            Then(then)

        case CreatureActivateAction(Nil) if game.creaturesToAct.any =>
            val l = game.creatureLine.%(game.creaturesToAct.has)
            game.creaturesToAct = $

            Then(CreaturesActAction(l))

        case CreaturesActAction(Nil) =>
            Then(CreatureActivateAction(Nil))

        case CreaturesActAction(c :: rest) =>
            if (game.creatureLine.has(c) && game.creatureAt.contains(c))
                Then(CreatureEffectAction(c, CreaturesActAction(rest)))
            else
                Then(CreaturesActAction(rest))

        case _ => UnknownContinue
    }
}
