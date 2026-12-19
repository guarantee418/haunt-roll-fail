package root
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
import root.elem._

// VAGABOT (Law of Rootbotics 7): the Vagabond as a bot. Its pawn and items are the Vagabond's (a Hero), but every item is the same to it:
// it exhausts any undamaged item for an action, and its Battle Track (items held back from 6, 9 and 12 undamaged items) sets its
// maximum rolled hits (1, 2, 3) and an extra hit attacking (12).
//
// Readings:
// - a move costs one item a step, by a shortest path (the highest priority clearing first on a tie); it moves only when it can pay for
//   every step of the way, and from a forest its first step is to a clearing next to it
// - starting items are Boots, Torch, Teapot and Sword (the Tinker: no Sword), from outside the shared supply
// - its quest is drawn from the bottom of the quest deck, so the human Vagabond's face-up quests stay as they are
// - Marksman's immediate hit is dealt as an extra hit with the attacker's rolled ones
// - Vagrant: the attacker is the enemy there with the most warriors that can battle another, the defender the player it can battle
//   with the most VP; each side takes its hits as usual
// - Scoundrel's item covers a free building slot if there is one (the item leaves its satchel), and it scores the point either way
// - Full Removal (three items damaged) is played for the Automated Alliance's revolts only
// - it never becomes Hostile or Allied with anyone and never scores Infamy; it scores 1 for each enemy warrior it removes attacking

case object VagabotAdventurer extends CWTrait {
    val name = "Adventurer"
    val image = "trait-vagabond-adventurer"
    val text = "Battle only once per turn. At the end of Daylight, spend any remaining items on repeated Quest actions.".txt
}

case object VagabotBerserker extends CWTrait {
    val name = "Berserker"
    val image = "trait-vagabond-berserker"
    val text = "During the Battle action, target the clearing with the most pieces and target the player with the most pieces in that clearing. At the end of your turn, repair one additional item.".txt
}

case object VagabotHelper extends CWTrait {
    val name = "Helper"
    val image = "trait-vagabond-helper"
    val text = "When taking the Aid action, score an additional victory point. The aided player then takes two cards instead of one.".txt
}

case object VagabotMarksman extends CWTrait {
    val name = "Marksman"
    val image = "trait-vagabond-marksman"
    val text = "When attacking, deal one immediate hit to your opponent (scoring a point if a warrior is removed) before the dice are rolled.".txt
}

case object VagabotQuesting extends CWTrait {
    val name = "Questing"
    val image = "trait-vagabot-questing"
    val text = "Count damaged items toward the 6/9/12 items needed to place items on your Battle Track. Items cannot be removed from the Battle Track. Quests score an extra victory point. Whenever you Aid, move to the nearest clearing that has a player with any items in their Crafted Items box, but only aid them once. Daylight: fox Explore, Special, Battle; rabbit Special, Aid, Battle; mouse Quest, Aid, Battle; bird Explore, Quest, Battle.".txt
}

trait Vagabot extends Hero with Clockwork {
    def human = VB
    def difficultyCards = "vagabond"
    val traitList = $[CWTrait](VagabotAdventurer, VagabotBerserker, VagabotHelper, VagabotMarksman, VagabotQuesting)

    override def abilities(options : $[Meta.O]) = $[Effect](Nimble, PoorManualDexterity, HatesSurprises)

    override def note : Elem = SpacedDash ~ "Clockwork".hh ~ " bot"

    override def motto = "Wander".styled(this)
}

case object CWVB extends Vagabot {
    val name = "Vagabot"
    val short = "CWVB"
    val style = "vb"
    val priority = "E"
}

class VagabotPlayer(f : Vagabot)(implicit game : Game) extends HeroPlayer(f) with ClockworkState {
    var quest : |[Quest] = None

    var slipped = false

    var battled = false

    var aided : $[Faction] = $

    // the most items the Battle Track has held (Questing: never taken off)
    var kept = 0

    def counted = hasTrait(VagabotQuesting).?(inv.num).|(inv.notDamaged.num)

    def track = max(hasTrait(VagabotQuesting).??(kept), (counted >= 6).??(1) + (counted >= 9).??(1) + (counted >= 12).??(1))

    // items that can be exhausted: the ready ones, less those on the Battle Track (exhausted items go on the track first)
    def usable = max(0, inv.ready.num - max(0, track - inv.exhausted.notDamaged.num))

    override def swords = 1 + min(2, track)

    override def arbiterHits = track
}

sealed trait VagabotStep extends Record
case object VBTExplore extends VagabotStep
case object VBTQuest extends VagabotStep
case object VBTAid extends VagabotStep
case object VBTBattle extends VagabotStep
case object VBTRepair extends VagabotStep
case object VBTSpecial extends VagabotStep

case class VBTCharacterAction(f : Vagabot, random : Character) extends RandomAction[Character]
case class VBTForestAction(f : Vagabot, random : Region) extends RandomAction[Region]
case class VBTDrawQuestAction(f : Vagabot, then : ForcedAction) extends ForcedAction
case class VBTSlipAction(f : Vagabot, random : Region, then : ForcedAction) extends RandomAction[Region]
case class VBTStepsAction(f : Vagabot, l : $[VagabotStep], then : ForcedAction) extends ForcedAction
case class VBTWalkAction(f : Vagabot, path : $[Clearing], then : ForcedAction) extends ForcedAction
case class VBTExploreAction(f : Vagabot, then : ForcedAction) extends ForcedAction
case class VBTExploreHereAction(f : Vagabot, c : Clearing, then : ForcedAction) extends ForcedAction
case class VBTSlipCheckAction(f : Vagabot, then : ForcedAction) extends ForcedAction
case class VBTExploreTakeAction(f : Vagabot, c : Clearing, random : Item, then : ForcedAction) extends RandomAction[Item]
case class VBTQuestAction(f : Vagabot, then : ForcedAction) extends ForcedAction
case class VBTAidAction(f : Vagabot, then : ForcedAction) extends ForcedAction
case class VBTBattleAction(f : Vagabot, c : Clearing, e : Faction, cost : Int, then : ForcedAction) extends ForcedAction
case class VBTSpecialAction(f : Vagabot, then : ForcedAction) extends ForcedAction
case class VBTScoundrelDoneAction(f : Vagabot, c : Clearing, then : ForcedAction) extends ForcedAction
case class VBTQuestingAction(f : Vagabot, then : ForcedAction) extends ForcedAction
case class VBTDamageAction(f : Vagabot, n : Int, then : ForcedAction) extends ForcedAction

object ClockworkVagabotExpansion extends FactionExpansion[Vagabot] {
    import Clockwork._

    val characters = $[Character](Thief, Tinker, Ranger, Vagrant, Scoundrel, Arbiter)

    def sequence(f : Vagabot)(implicit game : Game) : $[VagabotStep] = (f.hasTrait(VagabotQuesting), f.orderSuit) match {
        case (false, Some(Fox)) => $(VBTExplore, VBTBattle, VBTSpecial)
        case (false, Some(Rabbit)) => $(VBTBattle, VBTRepair, VBTSpecial)
        case (false, Some(Mouse)) => $(VBTQuest, VBTAid, VBTBattle, VBTRepair)
        case (false, Some(Bird)) => $(VBTExplore, VBTQuest, VBTAid, VBTBattle)
        case (true, Some(Fox)) => $(VBTExplore, VBTSpecial, VBTBattle)
        case (true, Some(Rabbit)) => $(VBTSpecial, VBTAid, VBTBattle)
        case (true, Some(Mouse)) => $(VBTQuest, VBTAid, VBTBattle)
        case (true, Some(Bird)) => $(VBTExplore, VBTQuest, VBTBattle)
        case _ => $
    }

    // shortest paths to every clearing it can reach, the highest priority clearing first on a tie
    def paths(f : Vagabot)(implicit game : Game) : Map[Clearing, $[Clearing]] = {
        var res = Map[Clearing, $[Clearing]]()

        var frontier : $[(Clearing, $[Clearing])] = f.region match {
            case c : Clearing => $((c, $))
            case r : Forest => byPriority(game.fromForest(r))./(c => (c, $(c)))
            case _ => $
        }

        while (frontier.any) {
            frontier.foreach { case (c, p) => if (res.contains(c).not) res += c -> p }

            var next = $[(Clearing, $[Clearing])]()

            frontier.foreach { case (c, p) =>
                byPriority(adjacent(c)).foreach { d =>
                    if (res.contains(d).not && next.exists(_._1 == d).not)
                        next :+= (d, p :+ d)
                }
            }

            frontier = next
        }

        res
    }

    // the nearest of these clearings it can afford to walk to (by the keys on a tie, then priority), and the way there
    def nearest(f : Vagabot, l : $[Clearing], keys : (Clearing => Int)*)(implicit game : Game) : |[(Clearing, $[Clearing])] = {
        val pp = paths(f)
        val ll = l.%(pp.contains).%(c => pp(c).num <= f.usable)

        best(ll)(((c : Clearing) => pp(c).num) +: keys : _*)./(c => c -> pp(c))
    }

    def spend(f : Vagabot, n : Int)(implicit game : Game) : $[Item] = {
        val ii = f.inv.ready.take(n)./(_.item)
        ii.foreach(f.exhaust)
        ii
    }

    // repairs one item, unexhausted damaged items first
    def repairOne(f : Vagabot)(implicit game : Game) {
        (f.inv.damaged.%!(_.exhausted) ++ f.inv.damaged.%(_.exhausted)).starting.foreach { i =>
            f.inv :-= i
            f.inv :+= i.copy(damaged = false)

            f.log("repaired", i.item)
        }
    }

    def damage(f : Vagabot, n : Int)(implicit game : Game) : $[ItemRef] = (f.inv.exhausted.notDamaged ++ f.inv.ready).take(n)

    def walk(f : Vagabot, dest : |[(Clearing, $[Clearing])], then : Clearing => ForcedAction)(otherwise : ForcedAction)(implicit game : Game) : ForcedAction = dest match {
        case Some((c, p)) => VBTWalkAction(f, p, then(c))
        case None => otherwise
    }

    def adjacentForests(r : Region)(implicit game : Game) : $[Region] = r match {
        case c : Clearing => board.forests.%(game.fromForest(_).has(c))
        case o : Forest => board.forests.but(o).%(board.forestsConnected(o, _))
        case _ => $
    }

    def perform(action : Action, soft : Void)(implicit game : Game) = action match {
        // SETUP
        case CreatePlayerAction(f : Vagabot) =>
            game.states += f -> new VagabotPlayer(f)

            FactionInitAction(f)

        case FactionSetupAction(f : Vagabot) =>
            val taken = factions.of[Hero].but(f).%(game.states.contains)./~(_.character)

            if (game.chars.contains(f))
                Force(VBTCharacterAction(f, game.chars(f)))
            else
                Random[Character](characters.diff(taken).some.|(characters), VBTCharacterAction(f, _))

        case VBTCharacterAction(f, c) =>
            f.character = Some(c)

            f.inv = ((c == Tinker).?($(Boots, Torch, Teapot)).|($(Boots, Torch, Teapot, Sword)))./(_.pristine)

            f.log("was", c.name.styled(f), "with", f.inv./(_.item))

            val n = board.forests./(r => game.fromForest(r).num).maxOr(0)

            Random[Region](board.forests.%(r => game.fromForest(r).num == n), VBTForestAction(f, _))

        case VBTForestAction(f, r) =>
            f.pawn --> r

            r match { case o : Forest => f.log("started in", board.forestName(o)) ; case _ => }

            if (game.quests.none)
                Shuffle[Quest](options.has(RevisedQuests).?(Quest.revised).|(Quest.default), ShuffleQuestsAction(_, VBTDrawQuestAction(f, SetupFactionsAction)))
            else
                VBTDrawQuestAction(f, SetupFactionsAction)

        case VBTDrawQuestAction(f, then) =>
            game.quests.lastOption match {
                case Some(q) =>
                    game.quests = game.quests.dropRight(1)
                    f.quest = Some(q)

                    f.log("drew", q.elem, "as its quest")

                case None =>
                    f.quest = None

                    f.log("had no quest to draw")
            }

            then

        // BIRDSONG
        case BirdsongNAction(40, f : Vagabot) =>
            f.slipped = false
            f.battled = false
            f.aided = $
            f.kept = f.track

            CWRevealOrderAction(f, CWCraftOrderAction(f, VBTSlipCheckAction(f, Next)))

        case VBTSlipCheckAction(f, then) =>
            if (f.inv.notDamaged.num <= 2 && adjacentForests(f.region).any) {
                f.slipped = true
                Random[Region](adjacentForests(f.region), VBTSlipAction(f, _, then))
            }
            else
                then

        case VBTSlipAction(f, r, then) =>
            f.log("slipped from", f.region, "to", r)

            Force(MoveListAction(f, f, $, NoMessage, f.region, r, $(Vagabond), then))

        case BirdsongNAction(n, f : Vagabot) if n > 10 && n < 98 =>
            Next

        // DAYLIGHT
        case DaylightNAction(40, f : Vagabot) =>
            if (f.slipped)
                Next
            else
                VBTStepsAction(f, sequence(f), VBTQuestingAction(f, Next))

        case DaylightNAction(n, f : Vagabot) if n > 0 && n < 98 =>
            Next

        case VBTStepsAction(f, Nil, then) =>
            then

        case VBTStepsAction(f, s :: rest, then) =>
            f.kept = f.track

            val next = VBTStepsAction(f, rest, then)

            s match {
                case VBTExplore => VBTExploreAction(f, next)
                case VBTQuest => VBTQuestAction(f, next)
                case VBTAid => VBTAidAction(f, next)
                case VBTSpecial => VBTSpecialAction(f, next)

                case VBTRepair =>
                    if (f.inv.damaged.any && f.usable > 0) {
                        val ii = spend(f, 1)
                        f.log("exhausted", ii./(_.exhaust), "to repair")
                        repairOne(f)
                    }

                    next

                case VBTBattle if f.hasTrait(VagabotAdventurer) && f.battled =>
                    next

                case VBTBattle if f.hasTrait(VagabotBerserker) =>
                    val ll = clearings.%(c => enemies(f).exists(e => e.present(c)))

                    walk(f, nearest(f, ll, c => -enemyPieces(f, c)), c => {
                        val e = bestFaction(enemies(f).%(_.present(c)))(e => -e.at(c).num, e => -e.vp)
                        e./(e => VBTBattleAction(f, c, e, 1, next)).|(next)
                    })(next)

                case VBTBattle =>
                    val targets = enemies(f).%(e => clearings.exists(e.present))

                    bestFaction(targets)(e => -e.vp) match {
                        case Some(e) =>
                            val ll = clearings.%(e.present)

                            walk(f, nearest(f, ll, c => -e.at(c).%(p => p.is[Building] || p.is[Token]).num, c => e.at(c).of[Warrior].num), c => VBTBattleAction(f, c, e, 1, next))(next)

                        case None =>
                            next
                    }
            }

        case VBTWalkAction(f, Nil, then) =>
            then

        case VBTWalkAction(f, d :: rest, then) =>
            if (f.usable < 1)
                then
            else {
                spend(f, 1)

                val o = f.region
                val next = VBTWalkAction(f, rest, then)

                o match {
                    case c : Clearing if ferryMove(c, d) =>
                        f.log("moved on", Ferry.elem, "from", o, "to", d)
                        Force(MoveListAction(f, f, $, NoMessage, o, d, $(Vagabond), FerryAction(f, c, d, next)))

                    case _ =>
                        f.log("moved from", o, "to", d)
                        Force(MoveListAction(f, f, $, NoMessage, o, d, $(Vagabond), next))
                }
            }

        case VBTExploreAction(f, then) =>
            val ll = game.ruins.keys.$.%(c => game.ruins(c).items.any).diff(game.scorched)

            walk(f, nearest(f, ll), c => VBTExploreHereAction(f, c, then))(then)

        case VBTExploreHereAction(f, c, then) =>
            if (f.usable > 0 && f.region == c && game.ruins.get(c).exists(_.items.any))
                Random[Item](game.ruins(c).items, VBTExploreTakeAction(f, c, _, then))
            else
                then

        case VBTExploreTakeAction(f, c, i, then) =>
            val ii = spend(f, 1)

            val rest = game.ruins(c).items :- i

            if (rest.any)
                game.ruins += c -> Ruins(rest)
            else
                game.ruins -= c

            f.inv :+= i.pristine

            f.log("explored", c, "ruins", "with", ii./(_.exhaust), "and found", i)

            then

        case VBTQuestAction(f, then) =>
            f.quest match {
                case Some(q) =>
                    walk(f, nearest(f, clearings.%(matches(_, q.suit))), c => {
                        if (f.usable >= 2) {
                            val ii = spend(f, 2)

                            f.quests :+= q.suit

                            f.nscore(1 + f.hasTrait(VagabotQuesting).??(1))("completing", q.elem)(f, "completed", q.elem, "with", ii./(_.exhaust), ForVP)

                            VBTDrawQuestAction(f, then)
                        }
                        else
                            then
                    })(then)

                case None =>
                    then
            }

        case VBTAidAction(f, then) =>
            def targets(c : Clearing) = factions.but(f).notOf[Hero].%(_.present(c)).%(_.is[Knaves].not).%(_.forTrade.any).%(e => f.aided.has(e).not)

            def aid(c : Clearing) : ForcedAction = bestFaction(targets(c))(_.vp) match {
                case Some(e) if f.usable > 0 =>
                    val n = min(f.usable, e.forTrade.num)
                    val ii = spend(f, n)
                    val taken = e.forTrade.take(n)

                    e.forTrade = e.forTrade.diff(taken)
                    f.inv ++= taken./(_.item.pristine)
                    f.aided :+= e

                    f.nscore(n + f.hasTrait(VagabotHelper).??(1))("aiding", e)(f, "aided", e, "with", ii./(_.exhaust), "and took", taken./(_.item), ForVP)

                    e match {
                        case e : Clockwork =>
                            e.oscore(1)("as aided")
                            then

                        case _ =>
                            DrawCardsAction(e, n * f.hasTrait(VagabotHelper).?(2).|(1), NoMessage, AddCardsAction(e, then))
                    }

                case _ =>
                    then
            }

            if (f.hasTrait(VagabotQuesting))
                walk(f, nearest(f, clearings.%(c => targets(c).any)), aid)(then)
            else
                f.region.as[Clearing]./(aid).|(then)

        case VBTBattleAction(f, c, e, cost, then) =>
            if (f.usable < cost || f.region != c || canBattle(f, c, e).not)
                then
            else {
                val ii = spend(f, cost)

                f.battled = true
                f.extraHits = (f.track >= 3).??(1) + f.hasTrait(VagabotMarksman).??(1)

                f.log("exhausted", ii./(_.exhaust), "to battle")

                val next = f.hasTrait(VagabotAdventurer).?(then).|(VBTBattleAction(f, c, e, 2, then))

                BattleStartAction(f, f, f, NoMessage, c, e, None, next)
            }

        case VBTSpecialAction(f, then) =>
            val c = f.region.as[Clearing]

            f.character match {
                case Some(Thief) =>
                    c./~(c => enemies(f).%(_.present(c)).%(e => e.hand.any || e.is[Clockwork]).%(e => bestFaction(enemies(f).%(_.present(c)))(e => -e.vp, e => -e.at(c).num).has(e))).starting match {
                        case Some(e) if f.usable > 0 =>
                            val ii = spend(f, 1)
                            f.log("exhausted", ii./(_.exhaust), "to", "Steal".styled(f), "from", e)
                            StealCardAction(f, e, then)

                        case _ =>
                            then
                    }

                case Some(Tinker) =>
                    pile.$.reverse.collect { case d : CraftItemCard if game.uncrafted.has(d.item) => d }.starting match {
                        case Some(d) if f.usable > 0 =>
                            val ii = spend(f, 1)

                            game.uncrafted :-= d.item
                            f.inv :+= d.item.pristine

                            f.nscore(1)("crafting", d.item)(f, "exhausted", ii./(_.exhaust), "for", "Day Labor".styled(f), "and crafted", d.item, d, "from the discard pile", ForVP)

                            AnotherPlayerCraftsItemAction(f, then)

                        case _ =>
                            then
                    }

                case Some(Ranger) =>
                    if (f.inv.damaged.num >= 3 && f.usable > 0 && adjacentForests(f.region).any) {
                        val ii = spend(f, 1)
                        f.log("exhausted", ii./(_.exhaust), "for", "Hideout".styled(f))
                        Random[Region](adjacentForests(f.region), VBTSlipAction(f, _, then))
                    }
                    else
                        then

                case Some(Vagrant) =>
                    c./~(c => {
                        val attackers = factions.but(f).%(_.at(c).of[Warrior].any).%(a => a.canAttackList(c).but(f).any)
                        bestFaction(attackers)(a => -a.at(c).of[Warrior].num)./(a => (c, a, bestFaction(a.canAttackList(c).but(f))(d => -d.vp).get))
                    }) match {
                        case Some((c, a, d)) if f.usable > 0 =>
                            val ii = spend(f, 1)
                            f.log("exhausted", ii./(_.exhaust), "and tricked", a, "into attacking", d)
                            BattleStartAction(a, a, a, NoMessage, c, d, Some(f), then)

                        case _ =>
                            then
                    }

                case Some(Scoundrel) =>
                    c.%(c => enemyPieces(f, c) >= 3 && enemies(f).exists(_.at(c).exists(p => p.is[Building] || p.is[Token]))) match {
                        case Some(c) if f.usable > 0 =>
                            val ii = spend(f, 1)
                            f.log("exhausted", ii./(_.exhaust), "for", "Scorched Earth".styled(f), "in", c)
                            NukeAction(f, enemies(f).%(f.canRemove(c)), $(c), NukeType.ClearSector, VBTScoundrelDoneAction(f, c, then))

                        case _ =>
                            then
                    }

                case _ =>
                    then
            }

        case VBTScoundrelDoneAction(f, c, then) =>
            if (game.freeSlots(c) > 0) {
                (f.inv.damaged ++ f.inv.exhausted ++ f.inv).starting.foreach { i =>
                    f.inv :-= i
                    f.wasted :+= i.item
                    game.clockwork.covered :+= c

                    f.log("placed", i.item, "on a building slot in", c)
                }
            }

            f.oscore(1)("with", "Scorched Earth".styled(f))

            then

        case VBTQuestingAction(f, then) =>
            if (f.hasTrait(VagabotAdventurer) && f.usable >= 2 && f.quest.any)
                VBTQuestAction(f, VBTQuestingAction(f, then))
            else
                then

        // EVENING
        case EveningNAction(40, f : Vagabot) =>
            val adj = f.difficulty match {
                case CWEasy => -1
                case CWChallenging | CWNightmare => 1
                case _ => 0
            }

            val n = f.inv.damaged.any.?(4).|(6) + adj

            val l = f.inv.exhausted.notDamaged.take(n)

            if (l.any) {
                f.inv = f.inv.diff(l) ++ l./(_.copy(exhausted = false))

                f.log("refreshed", l./(_.item))
            }

            if (f.region.is[Forest]) {
                if (f.inv.damaged.any) {
                    f.inv = f.inv./(_.copy(damaged = false))

                    f.log("repaired all items in the forest")
                }
            }
            else
                (1 + f.hasTrait(VagabotBerserker).??(1)).times(()).foreach(_ => repairOne(f))

            CWDiscardOrderAction(f, CWNightmareAction(f, Next))

        case EveningNAction(n, f : Vagabot) if n > 0 && n < 98 =>
            Next

        case EveningEndAction(f : Vagabot) =>
            CleanUpAction(f)

        case AfterTurnAction(f : Vagabot) if game.autoHits =>
            BetweenTurnAction

        // TAKING HITS: exhausted items first
        case BattleAssignHitsAction(f : Vagabot, b, n, s, then) =>
            val l = damage(f, n)

            if (l.none)
                then
            else
                VagabondDealHitsAction(f, l, BattleDealHitsAction(f, b, $, then))

        case VBTDamageAction(f, n, then) =>
            val l = damage(f, n)

            if (l.any) {
                f.inv = f.inv.diff(l) ++ l./(_.damage)
                f.log("damaged", l./(_.damage))
            }

            then

        // no attitudes, no Infamy
        case ForcedRemoveSourceEffectAction(e : Vagabot, c, f, p, then) =>
            then

        case BattlePostHitOutAction(b, _, _, _, TryForcedRemoveAction(e : Vagabot, c, f, p : Warrior, x, m, then, fail)) if b.attacker == e =>
            TryForcedRemoveAction(e, c, f, p, x + 1, m, then, fail)

        case _ => UnknownContinue
    }
}
