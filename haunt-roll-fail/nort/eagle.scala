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

import nort.elem._


// The Eagle Clan: prototype content of the published game, on the Kickstarter list but left out of the published boxes, shared by
// the designers' side on Discord (2026-12-12) to get feedback. Its art is theirs (nort/tools/eagle-art.py). It plays like the
// Lion Kingdom: on whenever the Eagle is picked (in the clan picker's "Prototype content" section), ranked and in the Adset draft
// (Garrett, 2026-12-12), not in the Random Clan picks. RULES.md (Eagle Clan) has the rules and the readings.
//
// Clan power: when the Eagle closes one of its territories, it collects 1 food, or 1 lore instead if the territory has a creature lair.
// Warchief Grif: 1 more combat point (3 in all) in a fight in a territory with a creature lair.
// Eagle Clan (flash): Explore, and the tile may go next to a neutral territory adjacent to one the Eagle controls; closing such a
// territory gives the closing fame (and the clan power) as if it were the Eagle's.
// Nomadic Tribe (flash, upgrade): Move 1, or move any number of units from one territory the Eagle controls to any territory with a lair.
// Training Field (upgrade): Recruit 2, and 1 more unit in each territory with a lair this Recruit placed units in.
// Blood Eagle (warchief card): Move 2, 1 more combat point for each casualty inflicted in a combat it starts (as the Lynx's Wise One).

case object Eagle extends Faction

// The Eagle Clan card: Explore, also next to a neutral territory adjacent to one the Eagle controls
case object EagleClanEffect extends Effect
// Nomadic Tribe: Move 1, or move units from one territory to any territory with a lair
case object NomadicEffect extends Effect
// Training Field: Recruit 2, and 1 more unit in each territory with a lair recruited into
case object TrainingFieldEffect extends Effect
// Blood Eagle: as The Wise One, named for the combat report
case object BloodEagleMove extends MoveSpecial


// The Eagle Clan card's Explore is over
case class EagleExploreDoneAction(f : Faction, then : ForcedAction) extends ForcedAction

// The clan power in a closed territory with a lair: 1 food or 1 lore
case class EaglePowerAskAction(f : Faction, l : $[AreaRef], then : ForcedAction) extends ForcedAction
case class EaglePowerAction(self : Faction, area : AreaRef, r : Resource, l : $[AreaRef], then : ForcedAction) extends BaseAction("Eagle Clan".hl, "closed", area, "with a creature lair: collect")(Amount(1.hl, r.elem)) with MapTarget { def target = area }

// Nomadic Tribe
case class NomadicMoveAction(self : Faction, then : ForcedAction) extends BaseAction("Nomadic Tribe".hl)("Move 1")
case class NomadicFromAction(self : Faction, from : AreaRef, then : ForcedAction) extends BaseAction("Nomadic Tribe".hl, "move to a territory with a creature lair from")(from) with Soft with MapTarget { def target = from }
case class NomadicToAction(self : Faction, from : AreaRef, to : AreaRef, then : ForcedAction) extends BaseAction("Nomadic Tribe".hl, "move from", from, "to")(to) with Soft with MapTarget { def target = to }
case class NomadicUnitsAction(self : Faction, from : AreaRef, to : AreaRef, n : Int, chief : Boolean, then : ForcedAction) extends BaseAction("Nomadic Tribe".hl, "move from", from, "to", to)(Party(self, n, false, chief))

// Nomadic Tribe: who goes, figure by figure (the Eagle has no companion)
case class NomadicGoal(self : Faction, from : AreaRef, to : AreaRef, then : ForcedAction) extends FigureGoal {
    def owner = self
    def elem(implicit game : Game) = "Nomadic Tribe".hl ~ ": move from " ~ from.elem ~ " to " ~ to.elem
    override def maxCompanions(implicit game : Game) = 0
    def start(implicit game : Game) = FigurePick(maxUnits, false, false, false)
    def finish(p : FigurePick)(implicit game : Game) = p.any.?(NomadicUnitsAction(self, from, to, p.units, p.chief, then))
}

// Training Field: the extra units in the territories with a lair the Recruit went into
case class TrainingFieldBonusAction(f : Faction, then : ForcedAction) extends ForcedAction


object EagleExpansion extends Expansion {
    // A territory with a creature lair printed on it (the cards' green paw)
    def lair(t : Territory)(implicit game : Game) : Boolean = MineralsExpansion.lair(t)

    // Open neutral territories next to one f controls: where the Eagle Clan card may also explore
    def neutralNear(f : Faction)(implicit game : Game) : $[Territory] = {
        val mine = game.controlled(f)
        game.board.territories.%(game.board.open).%(t => game.present(t).none).%(t => mine.exists(m => game.board.adjacent(m).exists(_._1 == t)))
    }

    // What the Eagle Clan card adds to the territories a tile may go next to
    def explorable(f : Faction)(implicit game : Game) : $[Territory] = (game.eagleExplore && f == Eagle).??(neutralNear(f))

    // The neutral territories the tile closed during the Eagle Clan card's Explore: they score as if they were the Eagle's
    def adopted(f : Faction, closing : $[Territory])(implicit game : Game) : $[Territory] =
        (game.eagleExplore && f == Eagle).??(closing.%(t => game.present(t).none))

    // The clan power for the territories the Eagle closed: 1 food each, and for those with a lair a choice of 1 food or 1 lore
    def power(f : Faction, closed : $[Territory], then : ForcedAction)(implicit game : Game) : ForcedAction = {
        if (f != Eagle || closed.none)
            then
        else {
            closed.%(t => lair(t).not).foreach { t =>
                f.food += 1
                f.log("collected", 1.hl, Food, "for closing", t.anchor)
                ClanPowers.note(PowerNote(f, |(t.anchor), f.elem ~ " collects 1 food for each territory it closes (1 lore instead with a creature lair).", food = 1))
            }
            val l = closed.%(lair)./(_.anchor)
            l.any.?(EaglePowerAskAction(f, l, then) : ForcedAction).|(then)
        }
    }

    // Nomadic Tribe: territories f controls with figures that can go somewhere
    def nomadicSources(f : Faction)(implicit game : Game) : $[Territory] =
        game.controlled(f).%(t => game.count(t, f) > 0 || game.chiefIn(t, f)).%(t => game.bearIn(t).not).%(t => nomadicTargets(f, t).any)

    // Any other territory with a lair, not one an aggressive creature holds, nor a teammate's or the Swamp (as Hidden Ways)
    def nomadicTargets(f : Faction, t : Territory)(implicit game : Game) : $[Territory] =
        game.board.territories.%(o => o != t && lair(o) && game.hostileIn(o).not && game.passOnly(f, o).not && PCExpansion.mayEnter(f, o))

    // Grif: 1 more combat point in a territory with a lair
    def grif(f : Faction, t : Territory)(implicit game : Game) : Boolean = f == Eagle && lair(t)

    def playable(f : Faction, e : Effect)(implicit game : Game) : Boolean = e match {
        case EagleClanEffect =>
            MapExpansion.playable(f, ExploreEffect()) || (game.has(PCVersion).not && game.pile.any && neutralNear(f).exists(t => game.bearIn(t).not))
        case NomadicEffect => MapExpansion.playable(f, MoveEffect(1)) || nomadicSources(f).any
        case TrainingFieldEffect => MapExpansion.playable(f, RecruitEffect(2))
        case _ => false
    }

    def resolve(f : Faction, e : Effect, then : ForcedAction)(implicit game : Game) : Continue = e match {
        case EagleClanEffect =>
            game.eagleExplore = game.has(PCVersion).not
            Then(ResolveEffectAction(f, ExploreEffect(), EagleExploreDoneAction(f, then)))

        case NomadicEffect =>
            val sources = nomadicSources(f)
            if (sources.none)
                Then(ResolveEffectAction(f, MoveEffect(1), then))
            else
                Ask(f).when(MapExpansion.playable(f, MoveEffect(1)))(NomadicMoveAction(f, then)).each(sources)(t => NomadicFromAction(f, t.anchor, then))

        case TrainingFieldEffect =>
            Then(RecruitAction(f, 2, RecruitNormal, $, TrainingFieldBonusAction(f, then)))

        case _ => Then(then)
    }

    def perform(action : Action, soft : Void)(implicit game : Game) = action @@ {
        case EagleExploreDoneAction(f, then) =>
            game.eagleExplore = false
            Then(then)

        case EaglePowerAskAction(f, l, then) =>
            l match {
                case Nil => Then(then)
                case a :: rest => Ask(f).add(EaglePowerAction(f, a, Food, rest, then)).add(EaglePowerAction(f, a, Lore, rest, then))
            }

        case EaglePowerAction(f, a, r, rest, then) =>
            f.gain(r, 1)
            f.log("collected", 1.hl, r, "for closing", a)
            ClanPowers.note(PowerNote(f, |(a), f.elem ~ " collects 1 food for each territory it closes (1 lore instead with a creature lair).", food = (r == Food).??(1), lore = (r == Lore).??(1)))
            Then(EaglePowerAskAction(f, rest, then))

        case NomadicMoveAction(f, then) =>
            Then(ResolveEffectAction(f, MoveEffect(1), then))

        case NomadicFromAction(f, from, then) =>
            val t = game.board.territory(from)
            Ask(f).each(nomadicTargets(f, t))(o => NomadicToAction(f, from, o.anchor, then)).cancel

        case NomadicToAction(f, from, to, then) =>
            FigurePicker(NomadicGoal(f, from, to, then))

        case NomadicUnitsAction(f, from, to, n, chief, then) =>
            val src = game.board.territory(from)
            val dst = game.board.territory(to)

            game.removeUnits(src, f, n)
            game.addUnits(dst.anchor, f, n)
            if (chief)
                game.chiefs += f -> dst.anchor

            val enemy = game.present(dst).%(game.enemy(f, _))

            f.log("moved", Party(f, n, false, chief), "from", from, "to", to, "with", "Nomadic Tribe".hl, enemy.any.?("and attacked " ~ enemy./(_.elem).join(", ")).|(Empty))

            if (enemy.any)
                game.combats :+= dst.anchor

            // It ends like a Move: the creatures there may be attacked
            Then(MoveEndAction(f, MoveEffect(0), then))

        case TrainingFieldBonusAction(f, then) =>
            game.recruited./(game.board.territory).distinct.%(lair).foreach { t =>
                if (game.reserve(f) > 0) {
                    game.addUnits(t.anchor, f, 1)
                    f.log("recruited", 1.hl, "more in", t.anchor, "with", "Training Field".hl)
                }
            }
            Then(then)

        case _ => UnknownContinue
    }
}
