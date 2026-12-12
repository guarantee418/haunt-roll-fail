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


// Card effects beyond the basic actions (map.scala) and the drawing cards (game.scala)

// Hunters, Woodcutters, Loremasters: recruit 1 unit per resource of that kind in each territory
case class RecruitPerEffect(r : Resource) extends Effect
// Call to War: 1 unit in each territory next to an enemy territory
case object CallToWarEffect extends Effect
// Osmosis: 1 unit in up to 3 different territories, each open or with wood on its tiles
case object OsmosisEffect extends Effect
// Raven Mercenaries: Recruit 2 in one neutral territory, may pay any 2 resources for 1 more
case object MercenariesEffect extends Effect
// Plunder: remove 1 unit from an adjacent enemy territory and draw 1 card
case object PlunderEffect extends Effect
// Capture: remove 1 enemy unit from an adjacent territory and add 1 unit to one of yours
case object CaptureEffect extends Effect
// Raiding Party: remove 1 enemy unit and collect 1 resource shown on its territory
case object RaidEffect extends Effect
// Future Sight: take an available Development or Achievement card now instead of when passing
case object FutureSightEffect extends Effect
// Conqueror: ignore enemy Defense Towers and Fortresses this year
case object ConquerorEffect extends Effect
// Hidden Ways: move any units from one territory to any open territory
case object HiddenWaysEffect extends Effect
// Bribery: move up to 2 enemy units from one territory to an adjacent one
case object BriberyEffect extends Effect
// Teamwork: two different basic actions in any order
case object TeamworkEffect extends Effect
// Annexation: Move 1 and, before or after, may Explore
case object AnnexationEffect extends Effect
// Stag Clan: Recruit 1, then may move 1 unit from an adjacent territory into the recruit's (ignoring Rough borders)
case object StagClanEffect extends Effect
// Its second edition: Recruit 1, then one unit may make a Move 1 (ignoring Rough borders) from anywhere
case object StagMoveEffect extends Effect
// Spy: discard 1 card from an opponent's hand, draw 1
case object SpyEffect extends Effect
// Ancestral Curse: each opponent discards a card of their choice, draw 1
case object CurseEffect extends Effect
// Veiled Threats: an opponent discards a random card, or draw 1
case object VeiledEffect extends Effect
// Rapacious Exploitation: pick a card from an opponent's hand; they discard it or give 2 resources
case object RapaciousEffect extends Effect
// Its second edition: then the Snake may draw 1 card
case object RapaciousDrawEffect extends Effect
// Enemy Secrets: copy a card in the active area of an adjacent enemy
case object SecretsEffect extends Effect
// Stolen Lore: copy a card in the active area of the player with the Scorched Earth token
case object StolenLoreEffect extends Effect
// Legendary Heroes: resolve again a card played this year
case object HeroesEffect extends Effect
// Defensive Strategy: only played on an opponent's turn, to cancel their card
case object DefensiveEffect extends Effect


// Up to n units in a territory
case class Cap(area : AreaRef, n : Int) extends Record

case class RecruitCapsAction(f : Faction, caps : $[Cap], placed : $[AreaRef], then : ForcedAction) extends ForcedAction
case class RecruitCapAction(self : Faction, area : AreaRef, caps : $[Cap], placed : $[AreaRef], then : ForcedAction) extends BaseAction("Recruit in")(area) with MapTarget { def target = area }
// CardRecruitsCompanions: the warchief or a companion (Kaija, Brok, a lynx) may be recruited instead of a unit, as with every Recruit
case class RecruitCapAreaAction(self : Faction, area : AreaRef, caps : $[Cap], placed : $[AreaRef], then : ForcedAction) extends BaseAction("Recruit in")(area) with Soft with MapTarget { def target = area }
case class RecruitCapUnitAction(self : Faction, area : AreaRef, caps : $[Cap], placed : $[AreaRef], then : ForcedAction) extends BaseAction("Recruit in", area)("Unit")
case class RecruitCapKaijaAction(self : Faction, area : AreaRef, caps : $[Cap], placed : $[AreaRef], then : ForcedAction) extends BaseAction("Recruit in", area)(OneCompanion(self))
case class RecruitCapChiefAction(self : Faction, area : AreaRef, caps : $[Cap], placed : $[AreaRef], then : ForcedAction) extends BaseAction("Recruit in", area)(WarchiefElem(self))
case class RecruitCapsDoneAction(self : Faction, placed : $[AreaRef], then : ForcedAction) extends BaseAction(None)("Done")

case class StagPullAction(f : Faction, then : ForcedAction) extends ForcedAction
case class StagMoveOfferAction(f : Faction, then : ForcedAction) extends ForcedAction
object StagMoveOfferAction {
    val move = MoveEffect(1, ignoreRough = true, special = StagSingleMove)
}
case class StagMoveAction(self : Faction, then : ForcedAction) extends BaseAction("Stag Clan")("Move 1 unit", "(ignoring Rough borders)".spn(xstyles.smaller85))
case class StagPullFromAction(self : Faction, area : AreaRef, from : AreaRef, then : ForcedAction) extends BaseAction("Stag Clan", "move 1 unit into", area, "from")(from) with MapTarget { def target = from }

case class MercenariesExtraAction(f : Faction, then : ForcedAction) extends ForcedAction
case class MercenariesPayAction(self : Faction, pay : $[Resource], area : AreaRef, then : ForcedAction) extends BaseAction("Raven Mercenaries", "one more unit in", area)("Pay", pay./(_.elem).join(" "))

// A clan in parentheses, in its player's color
case class InParens(f : Faction) extends GameElementary {
    def elem(implicit game : Game) = "(" ~ f.elem ~ ")"
}

case class PlunderAction(self : Faction, area : AreaRef, enemy : Faction, then : ForcedAction) extends BaseAction("Plunder", "remove a unit in")(area, InParens(enemy)) with MapTarget { def target = area }
case class CaptureAction(self : Faction, area : AreaRef, enemy : Faction, then : ForcedAction) extends BaseAction("Capture", "remove a unit in")(area, InParens(enemy)) with MapTarget { def target = area }
case class CaptureAddAction(self : Faction, area : AreaRef, then : ForcedAction) extends BaseAction("Capture", "add a unit in")(area) with MapTarget { def target = area }
case class RaidAction(self : Faction, area : AreaRef, enemy : Faction, then : ForcedAction) extends BaseAction("Raiding Party", "remove a unit in")(area, InParens(enemy)) with MapTarget { def target = area }
case class RaidCollectAction(self : Faction, r : Resource, then : ForcedAction) extends BaseAction("Raiding Party", "collect")(r)

case class FutureSightAction(self : Faction, card : Card, then : ForcedAction) extends BaseAction("Future Sight", "take a card")(card.handImg) with ViewObject[Card] { def obj = card }

case class HiddenFromAction(self : Faction, from : AreaRef, then : ForcedAction) extends BaseAction("Hidden Ways", "move from")(from) with Soft with MapTarget { def target = from }
case class HiddenToAction(self : Faction, from : AreaRef, to : AreaRef, then : ForcedAction) extends BaseAction("Hidden Ways", "move from", from, "to")(to) with Soft with MapTarget { def target = to }
// One of the two lynxes in a territory (FigurePicker), the other staying; only adds a choice, so no option
case class HiddenOneLynxAction(self : Faction, from : AreaRef, to : AreaRef, n : Int, chief : Boolean, then : ForcedAction) extends BaseAction("Hidden Ways", "move from", from, "to", to)((g : Game) => MoveOneLynxLabel(n, chief).elem(g))
case class HiddenUnitsAction(self : Faction, from : AreaRef, to : AreaRef, n : Int, kaija : Boolean, chief : Boolean, then : ForcedAction) extends BaseAction("Hidden Ways", "move from", from, "to", to)(Party(self, n, kaija, chief)) {
    def this(self : Faction, from : AreaRef, to : AreaRef, n : Int, kaija : Boolean, then : ForcedAction) = this(self, from, to, n, kaija, false, then)
}

case class BriberyFromAction(self : Faction, from : AreaRef, enemy : Faction, then : ForcedAction) extends BaseAction("Bribery", "move units from")(from, InParens(enemy)) with Soft with MapTarget { def target = from }
case class BriberyToAction(self : Faction, from : AreaRef, enemy : Faction, to : AreaRef, then : ForcedAction) extends BaseAction("Bribery", "move", enemy, "units from", from, "to")(to) with Soft with MapTarget { def target = to }
case class BriberyUnitsAction(self : Faction, from : AreaRef, enemy : Faction, to : AreaRef, n : Int, then : ForcedAction) extends BaseAction("Bribery", "move", enemy, "units from", from, "to", to)(Figures(n, false))

case class TeamworkAction(f : Faction, done : $[Effect], then : ForcedAction) extends ForcedAction
case class TeamworkChoiceAction(self : Faction, e : Effect, done : $[Effect], then : ForcedAction) extends BaseAction("Teamwork", done.any.?("second action").|("first action"))(FeastText(e))

case class AnnexationOrderAction(self : Faction, exploreFirst : Boolean, then : ForcedAction) extends BaseAction("Annexation")(exploreFirst.?("Explore, then Move 1").|("Move 1, then maybe Explore"))
case class AnnexationExploreAction(f : Faction, then : ForcedAction) extends ForcedAction
case class AnnexationExploreYesAction(self : Faction, then : ForcedAction) extends BaseAction("Annexation")("Explore")

case class SpyAction(self : Faction, enemy : Faction, then : ForcedAction) extends BaseAction("Spy", "look at the hand of")(enemy)
case class SpyDiscardAction(self : Faction, enemy : Faction, card : Card, then : ForcedAction) extends BaseAction("Spy", "discard from", enemy, "hand")(InHand(enemy, card)) with ViewObject[Card] { def obj = card }

case class VeiledDiscardAction(self : Faction, enemy : Faction, then : ForcedAction) extends BaseAction("Veiled Threats".hl, "make an opponent discard a random card")(enemy)
case class VeiledDiscardedAction(self : Faction, enemy : Faction, random : Card, then : ForcedAction) extends RandomAction[Card]
case class VeiledDrawAction(self : Faction, then : ForcedAction) extends BaseAction("Veiled Threats".hl)("Draw 1 card")

case class CurseAction(f : Faction, l : $[Faction], then : ForcedAction) extends ForcedAction
case class CurseDiscardAction(self : Faction, f : Faction, card : Card, l : $[Faction], then : ForcedAction) extends BaseAction("Ancestral Curse", "discard a card")(InHand(f, card)) with ViewObject[Card] { def obj = card }
// SimultaneousCurse: every opponent picks its card at once (a MultiAsk), l are those still to discard
case class CurseAllAction(f : Faction, l : $[Faction], then : ForcedAction) extends ForcedAction
case class CurseAllDiscardAction(self : Faction, f : Faction, card : Card, l : $[Faction], then : ForcedAction) extends BaseAction("Ancestral Curse", "discard a card")(InHand(f, card)) with ViewObject[Card] { def obj = card }

case class RapaciousAction(self : Faction, enemy : Faction, then : ForcedAction) extends BaseAction("Rapacious Exploitation", "look at the hand of")(enemy)
case class RapaciousPickAction(self : Faction, enemy : Faction, card : Card, then : ForcedAction) extends BaseAction("Rapacious Exploitation", "choose from", enemy, "hand")(InHand(enemy, card)) with ViewObject[Card] { def obj = card }
case class RapaciousDiscardAction(self : Faction, f : Faction, card : Card, then : ForcedAction) extends BaseAction("Rapacious Exploitation", "by", f)("Discard", card)
case class RapaciousDrawOfferAction(f : Faction, then : ForcedAction) extends ForcedAction
case class RapaciousDrawAction(self : Faction, then : ForcedAction) extends BaseAction("Rapacious Exploitation")("Draw 1 card")
case class RapaciousGiveAction(self : Faction, f : Faction, card : Card, pay : $[Resource], then : ForcedAction) extends BaseAction("Rapacious Exploitation", "by", f)("Keep", card, "and give", pay./(_.elem).join(" "))

case class CopyEffectAction(self : Faction, owner : Faction, card : Card, then : ForcedAction) extends BaseAction("Copy a card of", owner)(card.handImg) with ViewObject[Card] { def obj = card }

case class DefensiveAskAction(f : Faction, card : Card, stage : Int, l : $[Faction]) extends ForcedAction
case class DefensiveCancelAction(self : Faction, f : Faction, card : Card, stage : Int) extends BaseAction("Defensive Strategy", "against", f)("Cancel", card)
case class DefensiveAllowAction(self : Faction, f : Faction, card : Card, stage : Int, l : $[Faction]) extends BaseAction("Defensive Strategy", "against", f)("Let", card, "resolve")


object CardsExpansion extends Expansion {
    val DefensiveStrategy = Development("defensive-strategy")

    val basics : $[Effect] = $(RecruitEffect(1), MoveEffect(1), ExploreEffect(), BuildEffect())

    // Enemy units: territories and factions with units (not just Kaija) other than f and its teammates
    def enemyUnits(f : Faction)(implicit game : Game) : $[(Territory, Faction)] =
        game.board.territories./~(t => game.present(t).%(game.enemy(f, _)).%(g => game.count(t, g) > 0)./(g => t -> g))

    // The same, next to a territory f controls
    def adjacentEnemyUnits(f : Faction)(implicit game : Game) : $[(Territory, Faction)] = {
        val mine = game.controlled(f)
        enemyUnits(f).%{ case (t, _) => game.present(t).exists(game.allied(f, _)).not && mine.exists(m => game.board.adjacent(m).exists(_._1 == t)) }
    }

    // Territories f can recruit in: not with a Brown Bear (Creatures module)
    def recruitable(f : Faction)(implicit game : Game) = game.controlled(f).%(t => game.bearIn(t).not && game.hostileIn(t).not)

    def perCaps(f : Faction, r : Resource)(implicit game : Game) : $[Cap] =
        recruitable(f)./{ t =>
            val (food, wood, lore) = game.produce(t)
            Cap(t.anchor, r match { case Food => food; case Wood => wood; case Lore => lore })
        }.%(_.n > 0)

    def callToWarCaps(f : Faction)(implicit game : Game) : $[Cap] =
        recruitable(f).%(t => game.board.adjacent(t).exists { case (o, _) => game.present(o).exists(game.enemy(f, _)) })./(t => Cap(t.anchor, 1))

    // Hidden Ways ends like a Move (HiddenWaysCreatures): the creatures its units meet may be attacked
    def hiddenEnd(f : Faction, then : ForcedAction)(implicit game : Game) : ForcedAction =
        if (game.options.has(HiddenWaysCreatures)) MoveEndAction(f, MoveEffect(0), then) else CombatsAction(f, MoveEffect(0), then)

    def hiddenSources(f : Faction)(implicit game : Game) = MapExpansion.moveSources(f).%(t => hiddenTargets(f, t).any)

    // Open territories, not with a Fallen Valkyrie, held by a teammate or the Swamp
    def hiddenTargets(f : Faction, t : Territory)(implicit game : Game) = game.board.territories.%(o => o != t && game.board.open(o) && game.hostileIn(o).not && game.passOnly(f, o).not && PCExpansion.mayEnter(f, o))

    def briberySources(f : Faction)(implicit game : Game) : $[(Territory, Faction)] =
        enemyUnits(f).%{ case (t, g) => briberyTargets(t, g).any }

    // Adjacent territories enemy units can be moved to, not making a three-way territory nor joining their teammates
    def briberyTargets(t : Territory, g : Faction)(implicit game : Game) : $[Territory] =
        game.board.adjacent(t).map(_._1).%(o => game.present(o).but(g).num <= 1).%(o => game.hostileIn(o).not).%(o => game.passOnly(g, o).not)

    // A card taken by Future Sight or at Mimirsbrunn goes on top of the draw pile; an Achievement is kept aside instead
    // (AchievementsAside), so a later draw doesn't bring it into the hand in place of a card
    def takeCard(f : Faction, c : Card, how : $[Any])(implicit game : Game) {
        if (c.is[Achievement] && game.options.has(AchievementsAside)) {
            f.aside :+= c
            f.log(($("took", c) ++ how :+ "and kept it aside, face down, to score at the end") : _*)
        }
        else {
            f.draw = c +: f.draw
            f.log(($("took", c) ++ how :+ "and placed it on top of their draw pile") : _*)
        }

        f.taken :+= c

        FameGainsExpansion.taken(f, c)
        FameUpgradesExpansion.taken(f, c)
    }

    def futureSightCards(f : Faction)(implicit game : Game) : $[Card] =
        f.foresaw.not.??(game.display ++ (game.year < game.lastYear && game.options.has(FutureSightLastYear).not).??(game.achievements))

    def opponentsWithCards(f : Faction)(implicit game : Game) = factions.%(game.enemy(f, _)).%(_.hand.any)

    // Effects that may be copied: not the copying cards themselves
    def copyable(f : Faction, e : Effect)(implicit game : Game) = e match {
        case SecretsEffect | StolenLoreEffect | HeroesEffect | DefensiveEffect | MapEffect => false
        case e => CommonExpansion.playableEffect(f, e)
    }

    def secretsCards(f : Faction)(implicit game : Game) : $[(Faction, Card)] = {
        val mine = game.controlled(f)
        val owners = game.board.territories.%(t => game.present(t).has(f).not && mine.exists(m => game.board.adjacent(m).exists(_._1 == t)))./~(t => game.present(t).single).distinct.%(game.enemy(f, _))
        owners./~(g => g.active.distinct.%(c => copyable(f, c.effect))./(c => g -> c))
    }

    def stolenLoreCards(f : Faction)(implicit game : Game) : $[(Faction, Card)] =
        game.scorched./(game.board.territory)./(game.present).|($).single.%(game.enemy(f, _))./~(g => g.active.distinct.%(c => copyable(f, c.effect))./(c => g -> c))

    def heroesCards(f : Faction)(implicit game : Game) : $[Card] = f.played.distinct.%(c => copyable(f, c.effect))

    def playable(f : Faction, e : Effect)(implicit game : Game) : Boolean = e match {
        case RecruitPerEffect(r) => game.reserve(f) > 0 && perCaps(f, r).any
        case CallToWarEffect => game.reserve(f) > 0 && callToWarCaps(f).any
        case OsmosisEffect => MapExpansion.canRecruit(f) && MapExpansion.recruitTargets(f, RecruitOsmosis, $).any
        case MercenariesEffect => MapExpansion.canRecruit(f) && MapExpansion.recruitTargets(f, RecruitNeutralSame, $).any
        case PlunderEffect => adjacentEnemyUnits(f).any
        case CaptureEffect => adjacentEnemyUnits(f).any
        case RaidEffect => enemyUnits(f).any
        case FutureSightEffect => futureSightCards(f).any
        case ConquerorEffect => f.conqueror.not
        case HiddenWaysEffect => hiddenSources(f).any
        case BriberyEffect => briberySources(f).any
        case TeamworkEffect => basics.exists(MapExpansion.playable(f, _))
        case AnnexationEffect => MapExpansion.playable(f, MoveEffect(1)) || MapExpansion.playable(f, ExploreEffect())
        case StagClanEffect => MapExpansion.playable(f, RecruitEffect(1))
        case StagMoveEffect => MapExpansion.playable(f, RecruitEffect(1))
        case SpyEffect => opponentsWithCards(f).any
        case VeiledEffect => opponentsWithCards(f).any || CommonExpansion.available(f) > 0
        case CurseEffect => opponentsWithCards(f).any
        case RapaciousEffect => opponentsWithCards(f).any
        case RapaciousDrawEffect => opponentsWithCards(f).any
        case SecretsEffect => secretsCards(f).any
        // Always playable: the Snake may move the token first, and with nothing to copy the card does nothing
        case StolenLoreEffect => true
        case HeroesEffect => heroesCards(f).any
        case e => NewBloodExpansion.playable(f, e)
    }

    def resolve(f : Faction, e : Effect, then : ForcedAction)(implicit game : Game) : Continue = e match {
        case RecruitPerEffect(r) => Then(RecruitCapsAction(f, perCaps(f, r), $, then))
        case CallToWarEffect => Then(RecruitCapsAction(f, callToWarCaps(f), $, then))
        case OsmosisEffect => Then(RecruitAction(f, 3, RecruitOsmosis, $, then))
        case MercenariesEffect => Then(RecruitAction(f, 2, RecruitNeutralSame, $, MercenariesExtraAction(f, then)))
        case StagClanEffect => Then(RecruitAction(f, 1, RecruitNormal, $, StagPullAction(f, then)))
        case StagMoveEffect => Then(RecruitAction(f, 1, RecruitNormal, $, StagMoveOfferAction(f, then)))

        case PlunderEffect =>
            Ask(f).each(adjacentEnemyUnits(f))((t, g) => PlunderAction(f, t.anchor, g, then))

        case CaptureEffect =>
            Ask(f).each(adjacentEnemyUnits(f))((t, g) => CaptureAction(f, t.anchor, g, then))

        case RaidEffect =>
            Ask(f).each(enemyUnits(f))((t, g) => RaidAction(f, t.anchor, g, then))

        case FutureSightEffect =>
            Ask(f).each(futureSightCards(f))(c => FutureSightAction(f, c, then))

        case ConquerorEffect =>
            f.conqueror = true
            f.log("will ignore enemy", DefenseTower, "and", Fortress, "this year")
            Then(then)

        case HiddenWaysEffect =>
            Ask(f).each(hiddenSources(f))(t => HiddenFromAction(f, t.anchor, then))

        case BriberyEffect =>
            Ask(f).each(briberySources(f))((t, g) => BriberyFromAction(f, t.anchor, g, then))

        case TeamworkEffect => Then(TeamworkAction(f, $, then))

        case AnnexationEffect =>
            Ask(f)
                .when(MapExpansion.playable(f, ExploreEffect()))(AnnexationOrderAction(f, true, then))
                .add(AnnexationOrderAction(f, false, then))

        case VeiledEffect =>
            Ask(f).each(opponentsWithCards(f))(g => VeiledDiscardAction(f, g, then)).when(CommonExpansion.available(f) > 0)(VeiledDrawAction(f, then))

        case SpyEffect =>
            Ask(f).each(opponentsWithCards(f))(g => SpyAction(f, g, then))

        case CurseEffect =>
            val l = game.from(f).drop(1).%(game.enemy(f, _))
            if (game.options.has(SimultaneousCurse))
                Then(CurseAllAction(f, l, then))
            else
                Then(CurseAction(f, l, then))

        case RapaciousEffect =>
            Ask(f).each(opponentsWithCards(f))(g => RapaciousAction(f, g, then))

        case RapaciousDrawEffect =>
            Ask(f).each(opponentsWithCards(f))(g => RapaciousAction(f, g, RapaciousDrawOfferAction(f, then)))

        case SecretsEffect =>
            if (secretsCards(f).none) {
                f.log("found no card to copy")
                Then(then)
            }
            else
                Ask(f).each(secretsCards(f))((g, c) => CopyEffectAction(f, g, c, then))

        case StolenLoreEffect =>
            if (stolenLoreCards(f).none) {
                f.log("found no card to copy")
                Then(then)
            }
            else
                Ask(f).each(stolenLoreCards(f))((g, c) => CopyEffectAction(f, g, c, then))

        case HeroesEffect =>
            if (heroesCards(f).none) {
                f.log("found no card to copy")
                Then(then)
            }
            else
                Ask(f).each(heroesCards(f))(c => CopyEffectAction(f, f, c, then))

        case e => NewBloodExpansion.resolve(f, e, then)
    }

    def perform(action : Action, soft : Void)(implicit game : Game) = action @@ {
        // RECRUIT A NUMBER PER TERRITORY
        case RecruitCapsAction(f, caps, placed, then) if game.options.has(CardRecruitsCompanions) =>
            val chiefIn = (c : Cap) => MapExpansion.recruitChief(f, game.board.territory(c.area), c.n)
            val l = caps.%(_.n > 0).%(c => game.reserve(f) > 0 || game.kaijaReady(f) || chiefIn(c))
            val total = l./(_.n).sum
            val others = game.kaijaReady(f) || l.exists(chiefIn)

            if (l.none)
                Then(TrainingCampsAction(f, placed, then))
            else
            if (others.not && total <= game.reserve(f)) {
                l.foreach { c =>
                    game.addUnits(c.area, f, c.n)
                    f.log("recruited", c.n.hl, "in", c.area)
                }
                Then(TrainingCampsAction(f, placed ++ l./(_.area), then))
            }
            else
                Ask(f).each(l) { c =>
                    val n = (game.reserve(f) > 0).??(1) + game.kaijaReady(f).??(1) + chiefIn(c).??(1)
                    if (n > 1)
                        RecruitCapAreaAction(f, c.area, l, placed, then)
                    else
                    if (game.reserve(f) > 0)
                        RecruitCapAction(f, c.area, l, placed, then)
                    else
                    if (game.kaijaReady(f))
                        RecruitCapKaijaAction(f, c.area, l, placed, then)
                    else
                        RecruitCapChiefAction(f, c.area, l, placed, then)
                }
                    .when(placed.any)(RecruitCapsDoneAction(f, placed, then))

        case RecruitCapAreaAction(f, a, caps, placed, then) =>
            val n = caps.%(_.area == a)./(_.n).sum
            Ask(f)
                .when(game.reserve(f) > 0)(RecruitCapUnitAction(f, a, caps, placed, then))
                .when(game.kaijaReady(f))(RecruitCapKaijaAction(f, a, caps, placed, then))
                .when(MapExpansion.recruitChief(f, game.board.territory(a), n))(RecruitCapChiefAction(f, a, caps, placed, then))
                .cancel

        case RecruitCapUnitAction(f, a, caps, placed, then) =>
            Then(RecruitCapAction(f, a, caps, placed, then))

        case RecruitCapKaijaAction(f, a, caps, placed, then) =>
            MapExpansion.recruitKaija(f, a)
            Then(RecruitCapsAction(f, caps./(c => (c.area == a).?(c.copy(n = c.n - 1)).|(c)), placed :+ a, then))

        case RecruitCapChiefAction(f, a, caps, placed, then) =>
            MapExpansion.recruitChief(f, a)
            if (MapExpansion.campPays(f))
                game.chiefCamp = |(a)
            val price = MapExpansion.chiefPrice(f)
            Then(RecruitCapsAction(f, caps./(c => (c.area == a).?(c.copy(n = (c.n - price) max 0)).|(c)), placed :+ a, then))

        case RecruitCapsDoneAction(f, placed, then) =>
            Then(TrainingCampsAction(f, placed, then))

        case RecruitCapsAction(f, caps, placed, then) =>
            val l = caps.%(_.n > 0)
            val total = l./(_.n).sum

            if (l.none || game.reserve(f) == 0)
                Then(TrainingCampsAction(f, placed, then))
            else
            if (total <= game.reserve(f)) {
                l.foreach { c =>
                    game.addUnits(c.area, f, c.n)
                    f.log("recruited", c.n.hl, "in", c.area)
                }
                Then(TrainingCampsAction(f, placed ++ l./(_.area), then))
            }
            else
                Ask(f).each(l./(_.area))(a => RecruitCapAction(f, a, l, placed, then))

        case RecruitCapAction(f, a, caps, placed, then) =>
            game.addUnits(a, f, 1)
            f.log("recruited in", a)
            Then(RecruitCapsAction(f, caps./(c => (c.area == a).?(c.copy(n = c.n - 1)).|(c)), placed :+ a, then))

        // STAG CLAN: one unit from an adjacent territory joins the recruit (Rough borders don't matter, impassable ones do)
        case StagPullAction(f, then) =>
            val sources = game.recruited.lastOption.toList./~{ a =>
                val t = game.board.territory(a)
                game.board.adjacent(t).map(_._1).%(o => game.count(o, f) > 0)./(o => (t, o))
            }

            if (sources.none)
                Then(then)
            else
                Ask(f).each(sources)((t, o) => StagPullFromAction(f, t.anchor, o.anchor, then)).skip(then)

        // STAG CLAN, second edition: one unit (not Kaija nor the warchief) may make a Move 1 from anywhere, ignoring Rough borders;
        // a real Move action, so it can attack
        case StagMoveOfferAction(f, then) =>
            if (MapExpansion.moveSources(f, StagMoveOfferAction.move).exists(t => game.count(t, f) > 0 && MapExpansion.destinations(f, t, 1, StagMoveOfferAction.move).any))
                Ask(f).add(StagMoveAction(f, then)).skip(then)
            else
                Then(then)

        case StagMoveAction(f, then) =>
            game.note("stag-move")
            Then(MoveStartAction(f, StagMoveOfferAction.move, then))

        case StagPullFromAction(f, a, from, then) =>
            game.removeUnits(game.board.territory(from), f, 1)
            game.addUnits(a, f, 1)
            game.note("stag-clan")
            f.log("moved a unit from", from, "to", a, "with", "Stag Clan".hl)
            Then(then)

        // RAVEN MERCENARIES
        case MercenariesExtraAction(f, then) =>
            val pp = CommonExpansion.payments(f, 2)

            game.recruited.lastOption.%(_ => game.reserve(f) > 0 && pp.any) match {
                case Some(a) => Ask(f).each(pp)(p => MercenariesPayAction(f, p, a, then)).skip(then)
                case None => Then(then)
            }

        case MercenariesPayAction(f, p, a, then) =>
            p.foreach(r => f.gain(r, -1))
            game.addUnits(a, f, 1)
            f.log("paid", p./(_.elem).join(" "), "and recruited one more unit in", a)
            Then(then)

        // REMOVING ENEMY UNITS
        case PlunderAction(f, a, g, then) =>
            game.removeUnits(game.board.territory(a), g, 1)
            f.log("removed a unit of", g, "in", a)
            Then(DrawCardsAction(f, 1, then))

        case CaptureAction(f, a, g, then) =>
            game.removeUnits(game.board.territory(a), g, 1)
            f.log("removed a unit of", g, "in", a)

            val mine = recruitable(f)
            if (mine.none || game.reserve(f) == 0)
                Then(then)
            else
                Ask(f).each(mine)(t => CaptureAddAction(f, t.anchor, then))

        case CaptureAddAction(f, a, then) =>
            game.addUnits(a, f, 1)
            f.log("added a unit in", a)
            Then(then)

        case RaidAction(f, a, g, then) =>
            val t = game.board.territory(a)
            game.removeUnits(t, g, 1)
            f.log("removed a unit of", g, "in", a)

            val (food, wood, lore) = game.produce(t)
            val l = $[(Resource, Int)](Food -> food, Wood -> wood, Lore -> lore).filter(_._2 > 0).map(_._1)

            if (l.none)
                Then(then)
            else
                Ask(f).each(l)(r => RaidCollectAction(f, r, then))

        case RaidCollectAction(f, r, then) =>
            f.gain(r, 1)
            f.log("collected", 1.hl, r)
            Then(then)

        // FUTURE SIGHT
        case FutureSightAction(f, c, then) =>
            game.display = game.display.diff($(c))
            game.achievements = game.achievements.diff($(c))
            f.foresaw = true

            CardsExpansion.takeCard(f, c, $)

            Then(then)

        // HIDDEN WAYS
        case HiddenFromAction(f, from, then) =>
            val t = game.board.territory(from)
            Ask(f).each(hiddenTargets(f, t))(o => HiddenToAction(f, from, o.anchor, then)).cancel

        // Who goes, figure by figure (FigurePicker)
        case HiddenToAction(f, from, to, then) =>
            FigurePicker(HiddenGoal(f, from, to, then))

        case HiddenOneLynxAction(f, from, to, n, chief, then) =>
            val src = game.board.territory(from)
            val dst = game.board.territory(to)

            game.removeUnits(src, f, n)
            game.addUnits(dst.anchor, f, n)
            game.lynx2 = |(dst.anchor)
            if (chief)
                game.chiefs += f -> dst.anchor

            f.log("moved", MoveOneLynxLabel(n, chief).elem, "from", from, "to", to)

            Then(hiddenEnd(f, then))

        case HiddenUnitsAction(f, from, to, n, kaija, chief, then) =>
            val src = game.board.territory(from)
            val dst = game.board.territory(to)

            game.removeUnits(src, f, n)
            game.addUnits(dst.anchor, f, n)
            if (kaija)
                game.moveCompanion(f, src, dst.anchor)
            if (chief)
                game.chiefs += f -> dst.anchor

            val enemy = game.present(dst).%(game.enemy(f, _))

            f.log("moved", Party(f, n, kaija, chief), "from", from, "to", to, enemy.any.?("and attacked " ~ enemy./(_.elem).join(", ")).|(Empty))

            if (enemy.any)
                game.combats :+= dst.anchor

            Then(hiddenEnd(f, then))

        // BRIBERY
        case BriberyFromAction(f, from, g, then) =>
            val t = game.board.territory(from)
            Ask(f).each(briberyTargets(t, g))(o => BriberyToAction(f, from, g, o.anchor, then)).cancel

        case BriberyToAction(f, from, g, to, then) =>
            val n = math.min(2, game.count(game.board.territory(from), g))
            Ask(f).each(n.to(1, -1).$)(k => BriberyUnitsAction(f, from, g, to, k, then)).cancel

        case BriberyUnitsAction(f, from, g, to, n, then) =>
            val dst = game.board.territory(to)

            game.removeUnits(game.board.territory(from), g, n)
            game.addUnits(dst.anchor, g, n)

            val other = game.present(dst).but(g)

            f.log("moved", Figures(n, false), "of", g, "from", from, "to", to, other.any.?("into a fight with " ~ other./(_.elem).join(", ")).|(Empty))

            if (other.any)
                Then(FightAction(g, dst.anchor, MoveEffect(0), then))
            else
                Then(then)

        // TEAMWORK
        case TeamworkAction(f, done, then) =>
            val l = basics.%(e => done.has(e).not).%(MapExpansion.playable(f, _))

            if (l.none || done.num >= 2)
                Then(then)
            else
                Ask(f).each(l)(e => TeamworkChoiceAction(f, e, done, then)).skipIf(done.any)(then)

        case TeamworkChoiceAction(f, e, done, then) =>
            MapExpansion.resolve(f, e, TeamworkAction(f, done :+ e, then))

        // ANNEXATION
        case AnnexationOrderAction(f, true, then) =>
            Then(ExploreAction(f, 1, 1, false, ExploreEffect(), MoveAction(f, 1, MoveEffect(1), then)))

        case AnnexationOrderAction(f, false, then) =>
            Then(MoveAction(f, 1, MoveEffect(1), AnnexationExploreAction(f, then)))

        case AnnexationExploreAction(f, then) =>
            if (MapExpansion.playable(f, ExploreEffect()))
                Ask(f).add(AnnexationExploreYesAction(f, then)).skip(then)
            else
                Then(then)

        case AnnexationExploreYesAction(f, then) =>
            Then(ExploreAction(f, 1, 1, false, ExploreEffect(), then))

        // LOOKING AT HANDS
        // VEILED THREATS
        case VeiledDiscardAction(f, g, then) =>
            Random[Card](g.hand, VeiledDiscardedAction(f, g, _, then))

        case VeiledDiscardedAction(f, g, c, then) =>
            g.hand = g.hand.diff($(c))
            g.discard :+= c

            g.log("discarded", c, "at random")

            Then(then)

        case VeiledDrawAction(f, then) =>
            f.log("drew a card")

            Then(DrawCardsAction(f, 1, then))

        case SpyAction(f, g, then) =>
            f.log("looked at the hand of", g)
            game.peeked += 1
            Ask(f).each(g.hand.distinct)(c => SpyDiscardAction(f, g, c, then))

        case SpyDiscardAction(f, g, c, then) =>
            g.hand = g.hand.diff($(c))
            g.discard :+= c
            f.log("made", g, "discard", c)
            Then(DrawCardsAction(f, 1, then))

        case CurseAction(f, l, then) =>
            l.%(_.hand.any) match {
                case g :: rest => Ask(g).each(g.hand.distinct)(c => CurseDiscardAction(g, f, c, rest, then))
                case Nil => Then(DrawCardsAction(f, 1, then))
            }

        case CurseDiscardAction(g, f, c, l, then) =>
            g.hand = g.hand.diff($(c))
            g.discard :+= c
            g.log("discarded", c)
            Then(CurseAction(f, l, then))

        case CurseAllAction(f, l, then) =>
            l.%(_.hand.any) match {
                case Nil => Then(DrawCardsAction(f, 1, then))
                case l => MultiAsk(l./(g => Ask(g).each(g.hand.distinct)(c => CurseAllDiscardAction(g, f, c, l, then))))
            }

        case CurseAllDiscardAction(g, f, c, l, then) =>
            g.hand = g.hand.diff($(c))
            g.discard :+= c
            g.log("discarded", c)
            Then(CurseAllAction(f, l.but(g), then))

        case RapaciousAction(f, g, then) =>
            f.log("looked at the hand of", g)
            game.peeked += 1
            Ask(f).each(g.hand.distinct)(c => RapaciousPickAction(f, g, c, then))

        case RapaciousPickAction(f, g, c, then) =>
            f.log("chose", c, "from the hand of", g)
            Ask(g).add(RapaciousDiscardAction(g, f, c, then)).each(CommonExpansion.payments(g, 2))(p => RapaciousGiveAction(g, f, c, p, then))

        case RapaciousDiscardAction(g, f, c, then) =>
            g.hand = g.hand.diff($(c))
            g.discard :+= c
            g.log("discarded", c)
            Then(then)

        // Second edition: then the Snake may draw 1 card
        case RapaciousDrawOfferAction(f, then) =>
            if (CommonExpansion.available(f) > 0)
                Ask(f).add(RapaciousDrawAction(f, then)).skip(then)
            else
                Then(then)

        case RapaciousDrawAction(f, then) =>
            Then(DrawCardsAction(f, 1, then))

        case RapaciousGiveAction(g, f, c, p, then) =>
            p.foreach { r =>
                g.gain(r, -1)
                f.gain(r, 1)
            }
            g.log("gave", p./(_.elem).join(" "), "to", f, "to keep the card")
            Then(then)

        // COPYING
        case CopyEffectAction(f, g, c, then) =>
            f.log("copied", c)
            Then(ResolveEffectAction(f, c.effect, then))

        // DEFENSIVE STRATEGY
        case DefensiveAskAction(f, c, stage, l) =>
            l match {
                case h :: rest if h.hand.has(DefensiveStrategy) => Ask(h).add(DefensiveCancelAction(h, f, c, stage)).add(DefensiveAllowAction(h, f, c, stage, rest))
                case _ :: rest => Then(DefensiveAskAction(f, c, stage, rest))
                case Nil => Then(PlayResolveAction(f, c, stage))
            }

        case DefensiveCancelAction(h, f, c, stage) =>
            h.hand = h.hand.diff($(DefensiveStrategy))
            h.active :+= DefensiveStrategy
            f.active = f.active.diff($(c))
            f.played = f.played.diff($(c))
            f.discard :+= c

            h.log("played", DefensiveStrategy, "and cancelled", c)
            game.note("Defensive-Strategy")

            Then(TurnAction(f, stage))

        case DefensiveAllowAction(h, f, c, stage, rest) =>
            Then(DefensiveAskAction(f, c, stage, rest))

        case _ => UnknownContinue
    }
}
