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

import hrf.elem._
import oath.elem._
import oath.Powers.f2p

// CARD POWERS (rule 9): access, costs, the Action, Wake, Rest and When Played powers, and the edifices' Setup powers.
// Battle plans are in battle.scala, the action modifiers and persistent powers where their action is (game.scala),
// with their checks here. RULES.md lists the readings and the powers left out.

sealed trait Pick extends Record with Elementary
case class ChooseSuit(s : Suit) extends Pick { def elem = s.elem }
case class ChooseSite(s : Card) extends Pick { def elem = s.elem }
case class ChooseFaction(e : Faction) extends Pick { def elem = e.elem }
case class ChooseBoard(e : Faction) extends Pick { def elem = e.elem ~ "'s board" }
case class ChooseCard(c : Card) extends Pick { def elem = c.elem }
case class ChooseNumber(n : Int) extends Pick { def elem = n.hl }
case class ChooseRegion(r : Region) extends Pick { def elem = r.elem }
case object ChooseYes extends Pick { def elem = "Yes".txt }
case object ChooseNo extends Pick { def elem = "No".txt }
case class ChooseFor(e : Faction, x : Pick) extends Pick { def elem = x.elem }
case class ChooseWith(a : Card, x : Pick) extends Pick { def elem = x.elem }

case class PowersMenuAction(self : Faction) extends BaseAction("Minor actions")("Card powers") with Soft with SelfPerform {
    def perform(soft : Void)(implicit g : Game) = Ask(self).each(Powers.actions(self))(c => UsePowerAction(self, c, ActAction(self))).cancel
}

// NEGOTIATE (8.5): favor and relics given, or asked for and given if the other player agrees
case class NegotiatePickAction(self : Faction, e : Faction) extends BaseAction("Negotiate with")(e) with Soft with SelfPerform {
    def perform(soft : Void)(implicit g : Game) = Powers.negotiate(self, e, ActAction(self))
}
case class NegotiateWithAction(f : Faction, e : Faction, then : ForcedAction) extends ForcedAction with SelfPerform {
    def perform(soft : Void)(implicit g : Game) = Powers.negotiate(f, e, then)
}

object Negotiation {
    def ask(f : Faction, e : Faction, then : ForcedAction)(implicit g : Game) : Ask = {
        Ask(f)
            .when(f.favor > 0)(NegotiateGiveAction(f, e, None, then))
            .each(f.relics)(r => NegotiateGiveAction(f, e, Some(r), then))
            .when(e.favor > 0 && g.refused.has((e, None)).not)(NegotiateRequestAction(f, e, None, then))
            .each(e.relics.%(e.relicsUp.contains).%(r => g.refused.has((e, Some(r))).not))(r => NegotiateRequestAction(f, e, Some(r), then))
            .add(NegotiateDoneAction(f, e, then))
    }
}
case class NegotiateDoneAction(self : Faction, e : Faction, then : ForcedAction) extends BaseAction("Negotiate with", e)("Done".hl) with SelfPerform {
    def perform(soft : Void)(implicit g : Game) = then
}
case class NegotiateGiveAction(self : Faction, e : Faction, relic : |[Card], then : ForcedAction) extends BaseAction("Negotiate with", e)("Give", relic./(_.elem).|("a favor".txt)) with SelfPerform {
    def perform(soft : Void)(implicit g : Game) = {
        relic match {
            case Some(r) => g.takeRelic(e, self, r)
            case None => g.states(self).favor -= 1 ; g.states(e).favor += 1
        }
        g.log(self, "gave", relic./(_.elem).|("a favor".txt), "to", e)
        NegotiateWithAction(self, e, then)
    }
}
case class NegotiateRequestAction(self : Faction, e : Faction, relic : |[Card], then : ForcedAction) extends BaseAction("Negotiate with", e)("Ask for", relic./(_.elem).|("a favor".txt)) with SelfPerform {
    def perform(soft : Void)(implicit g : Game) = {
        g.log(self, "asked", e, "for", relic./(_.elem).|("a favor".txt))
        Ask(e).add(NegotiateAnswerAction(e, self, relic, true, then)).add(NegotiateAnswerAction(e, self, relic, false, then))
    }
}
case class NegotiateAnswerAction(self : Faction, by : Faction, relic : |[Card], yes : Boolean, then : ForcedAction) extends BaseAction(by, "asks for", relic./(_.elem).|("a favor".txt))(yes.?("Give it").|("Refuse")) with SelfPerform {
    def perform(soft : Void)(implicit g : Game) = {
        if (yes) {
            relic match {
                case Some(r) => g.takeRelic(by, self, r)
                case None => g.states(self).favor -= 1 ; g.states(by).favor += 1
            }
            g.log(self, "gave", relic./(_.elem).|("a favor".txt), "to", by)
        }
        else {
            g.log(self, "refused")
            g.refused :+= (self, relic)
        }
        NegotiateWithAction(by, self, then)
    }
}
case class UsePowerAction(self : Faction, c : Card, then : ForcedAction) extends BaseAction("Use a power")(c, (g : Game) => Powers.costElem(c)) with ViewCardKey with SelfPerform {
    def card = c
    def perform(soft : Void)(implicit g : Game) = Powers.use(self, c, then)
}
case class PowerStepAction(self : Faction, c : Card, step : Int, choice : Pick, then : ForcedAction) extends BaseAction(c, Break, Powers.prompt(c, step))(choice) with SelfPerform {
    def perform(soft : Void)(implicit g : Game) = { g.steps += 1 ; Powers.step(self, c, step, choice, then) }
}
case class PowerDoneAction(self : Faction, c : Card, then : ForcedAction) extends BaseAction(c)("Done".hl) with SelfPerform {
    def perform(soft : Void)(implicit g : Game) = then
}
case class PeekInfoAction(self : Faction, c : Card) extends BaseInfo("Peek")(c) with ViewCardKey with OnClickInfo { def card = c ; def param = c }

case class PowerRolledAction(self : Faction, c : Card, rolled : $[DefenseFace], then : ForcedAction) extends RolledAction[DefenseFace] with SelfPerform {
    def perform(soft : Void)(implicit g : Game) = Powers.rolled(self, c, rolled, then)
}
case class PowerAttackRolledAction(self : Faction, c : Card, rolled : $[AttackFace], then : ForcedAction) extends RolledAction[AttackFace] with SelfPerform {
    def perform(soft : Void)(implicit g : Game) = Powers.attackRolled(self, c, rolled, then)
}
case class EndDieAction(self : Faction, c : Card, random : Int, then : ForcedAction) extends RandomAction[Int] with SelfPerform {
    def perform(soft : Void)(implicit g : Game) = Powers.endDie(self, c, random, then)
}
case class PowerShuffledAction(self : Faction, c : Card, which : Int, shuffled : $[Card], then : ForcedAction) extends ShuffledAction[Card] with SelfPerform {
    def perform(soft : Void)(implicit g : Game) = Powers.shuffled(self, c, which, shuffled, then)
}
case class WhenPlayedAction(f : Faction, c : Card, then : ForcedAction) extends ForcedAction with SelfPerform {
    def perform(soft : Void)(implicit g : Game) = Powers.whenPlayed(f, c, then)
}
case class RevelationAction(f : Faction, c : Card, left : $[Faction], then : ForcedAction) extends ForcedAction with SelfPerform {
    def perform(soft : Void)(implicit g : Game) = Powers.revelation(f, c, left, then)
}
case class RevelationBurnAction(self : Faction, c : Card, n : Int, left : $[Faction], then : ForcedAction) extends BaseAction(c, Break, "Burn favor for as many secrets")((n == 0).?("None").|(n.hl ~ " favor")) with SelfPerform {
    def perform(soft : Void)(implicit g : Game) = {
        if (n > 0) {
            g.states(self).favor -= n
            g.states(self).secrets += n
            g.log(self, "burned", n.hl, "favor for", n.hl, "secret" + (n > 1).??("s"))
        }
        RevelationAction(self, c, left, then)
    }
}
case class GatheringAction(f : Faction, c : Card, left : $[Faction], then : ForcedAction) extends ForcedAction with SelfPerform {
    def perform(soft : Void)(implicit g : Game) = left match {
        case e :: rest =>
            val s = g.siteOf(c).|(f.pawn)
            if (e.pawn == s) GatheringAction(f, c, rest, then)
            else Ask(e).add(GatheringMoveAction(e, c, true, rest, then)).add(GatheringMoveAction(e, c, false, rest, then))
        case _ => then
    }
}
case class GatheringMoveAction(self : Faction, c : Card, go : Boolean, left : $[Faction], then : ForcedAction) extends BaseAction(c, Break, "Put your pawn on", (g : Game) => g.siteOf(c)./(_.elem).|(Empty))(go.?("Yes").|("No")) with SelfPerform {
    def perform(soft : Void)(implicit g : Game) = {
        if (go) {
            g.siteOf(c).foreach { s => g.movePawn(self, s) }
            g.log(self, "came to the", c)
        }
        GatheringAction(self, c, left, then)
    }
}
case class BlackmailAnswerAction(self : Faction, by : Faction, c : Card, relic : Card, pay : Boolean, then : ForcedAction) extends BaseAction(c, Break, by, "takes", relic, "unless you give them", 3.hl, "favor")(pay.?("Give " ~ 3.hl ~ " favor").|("Let them take it".txt)) with SelfPerform {
    def perform(soft : Void)(implicit g : Game) = {
        if (pay) {
            self.favor -= 3
            by.favor += 3
            g.log(self, "gave", 3.hl, "favor to", by)
        }
        else {
            g.takeRelic(by, self, relic)
            g.log(by, "took", relic, "from", self)
        }
        then
    }
}
case class RoyalTaxAction(f : Faction, c : Card, left : $[Faction], then : ForcedAction) extends ForcedAction with SelfPerform {
    def perform(soft : Void)(implicit g : Game) = {
        left.foreach { e =>
            val n = min(2, e.favor)
            e.favor -= n
            f.favor += n
            if (n > 0) g.log(f, "taxed", n.hl, "favor from", e)
        }
        then
    }
}

// a setup or When Explored power of a ruined edifice, at the end of setup (9.1.6)
case class EdificeSetupAction(left : $[Card], then : ForcedAction) extends ForcedAction with SelfPerform {
    def perform(soft : Void)(implicit g : Game) = left match {
        case c :: rest => Powers.edificeSetup(c, EdificeSetupAction(rest, then))
        case _ => then
    }
}
case class EdificeShuffledAction(c : Card, shuffled : $[Card], then : ForcedAction) extends ShuffledAction[Card] with SelfPerform {
    def perform(soft : Void)(implicit g : Game) = Powers.edificeShuffled(c, shuffled, then)
}


object Powers {
    implicit def f2p(f : Faction)(implicit g : Game) : Player = g.states(f)

    def text(c : Card) = c.info.text

    def isAction(c : Card) = text(c).contains("Action:") && c.info.battlePlan.not && c != C.ancientWrit && c != C.imperialSeal && c != C.theGrandScepter && c != C.obsidianCage || c == C.obsidianCage
    def isWake(c : Card) = text(c).startsWith("Wake:")
    def isRest(c : Card) = text(c).contains("Rest:")
    def isWhenPlayed(c : Card) = text(c).startsWith("When Played")
    def isModifier(c : Card) = c.info.action.any

    def costElem(c : Card) : Elem = {
        val l = c.info.cost.toList./{
            case 'F' => "favor"
            case 'f' => "burn favor"
            case 'S' => "secret"
            case 's' => "burn secret"
            case x => x.toString
        }
        l.any.?(("(" + l.mkString(", ") + ")").styled(styles.dim)).|(Empty)
    }

    def favorCost(c : Card) = c.info.cost.count(_ == 'F')
    def burnFavorCost(c : Card) = c.info.cost.count(_ == 'f')
    def secretCost(c : Card) = c.info.cost.count(_ == 'S')
    def burnSecretCost(c : Card) = c.info.cost.count(_ == 's')
    def secretish(c : Card) = secretCost(c) + burnSecretCost(c) > 0

    // 9.1.2: favor on the card, secrets on the card, burned favor and secrets
    def canPay(f : Faction, c : Card, extra : Int = 0, fighting : Boolean = false)(implicit g : Game) : Boolean = {
        import g.{implicitGame => _, faction2player => _, _}
        val placed = favorCost(c) + secretCost(c)
        (fighting || placed == 0 || empty(c)) &&
        f.favor >= favorCost(c) + burnFavorCost(c) &&
        f.secrets >= secretCost(c) + burnSecretCost(c) + extra &&
        (secretish(c).not || spellBroken(f).not)
    }

    def pay(f : Faction, c : Card)(implicit g : Game) {
        import g.{implicitGame => _, faction2player => _, _}
        val fv = favorCost(c)
        val sc = secretCost(c)
        val bf = burnFavorCost(c)
        val bs = burnSecretCost(c)
        if (fv > 0) {
            f.favor -= fv
            if (current == f && battle.none)
                favorOn += c -> (favorOn.getOrElse(c, 0) + fv)
            else
                c.suit.foreach(s => banks += s -> (banks(s) + fv))
        }
        if (sc > 0) {
            f.secrets -= sc
            if (current == f && battle.none)
                secretsOn += c -> (secretsOn.getOrElse(c, 0) + sc)
            else
                f.secretsDown += sc
        }
        if (bf > 0)
            burnFavor(f, bf)
        if (bs > 0)
            burnSecrets(f, bs)
    }

    // ACCESS (9.1.1)

    def access(f : Faction)(implicit g : Game) : $[Card] = {
        import g.{implicitGame => _, faction2player => _, _}
        val atSites = (f.pawn +: ruled(f)).distinct./~(denizensAt) ++ (holdsRelic(f, C.banditCrown)).??(slots.%(bandited)./~(denizensAt))
        (atSites.distinct ++ f.faceupAdvisers ++ f.relics.%(f.relicsUp.contains)).%(c => blocked(f, c).not)
    }

    def blocked(f : Faction, c : Card)(implicit g : Game) : Boolean = {
        import g.{implicitGame => _, faction2player => _, _}
        val s = siteOf(c)
        // Giant Python: other cards at its site
        s.exists(s => denizensAt(s).has(C.giantPython) && c != C.giantPython && active(C.giantPython)) ||
        // Forest Council: enemies of its ruler can't use Beast cards
        (c.suit.has(Beast) && active(C.forestCouncil) && cardRuler(C.forestCouncil) != Some(f))
    }

    // 9.6: a persistent power is active while its card is faceup in play
    def active(c : Card)(implicit g : Game) : Boolean = {
        import g.{implicitGame => _, faction2player => _, _}
        siteOf(c).any || factions.exists(f => f.faceupAdvisers.has(c) || f.relicsUp.contains(c))
    }

    def holdsRelic(f : Faction, r : Card)(implicit g : Game) = g.states(f).relics.has(r) && g.states(f).relicsUp.contains(r)
    def hasAdviser(f : Faction, c : Card)(implicit g : Game) = g.states(f).faceupAdvisers.has(c)
    def hasDarkest(f : Faction)(implicit g : Game) = g.holds(f, DarkestSecret) || holdsRelic(f, C.yewStaff)

    // whoever's enemies a persistent power limits: None for the bandits, who always enforce
    def cardRuler(c : Card)(implicit g : Game) : |[Faction] = {
        import g.{implicitGame => _, faction2player => _, _}
        factions.find(f => f.advisers.has(c) || f.relics.has(c)).orElse(siteOf(c).flatMap(ruler))
    }

    def limits(c : Card, f : Faction)(implicit g : Game) = active(c) && cardRuler(c) != Some(f)

    def spellBroken(f : Faction)(implicit g : Game) = limits(C.spellBreaker, f)

    // ADVISER LIMIT (9.10.3)
    def adviserLimit(f : Faction)(implicit g : Game) : Int = {
        val l = $(C.assassin, C.silverTongue, C.insomnia).%(hasAdviser(f, _))
        if (hasAdviser(f, C.familyWagon)) 99
        else if (l.any) 2
        else FirstGame.advisers
    }

    def adviserCount(f : Faction, without : $[Card] = $)(implicit g : Game) = {
        val l = f.advisers.%!(without.has).but(C.piedPiper)
        l.num - (holdsRelic(f, C.lostTapestry)).??(l.count(c => c.isVision && f.faceup.contains(c).not))
    }

    def suitCount(f : Faction, s : Suit)(implicit g : Game) = f.faceupAdvisers.count(_.suit.has(s)) + (s == Hearth && hasAdviser(f, C.marriage)).??(1)

    // what a card's power may do now, past its cost

    def usable(f : Faction, c : Card)(implicit g : Game) : Boolean = {
        import g.{implicitGame => _, faction2player => _, _}
        val s = f.pawn
        val here = pawnsAt(s).but(f)
        def relicsOf(e : Faction) = e.relics.%(e.relicsUp.contains)
        c match {
            case C.tamingCharm => denizensAt(s).exists(d => (d.suit.has(Beast) || d.suit.has(Nomad)) && discardable(f, d))
            case C.inquisitor => here.exists(_.facedownAdvisers.any)
            case C.quickExit => here.any
            case C.terrorSpells => hasDarkest(f) && (slots.%(regionOf(_) == region(f)).exists(warbandsAt(_) > 0) || factions.exists(_.board > 0))
            case C.bloodPact => f.board >= 2
            case C.witchsBargain => here.any
            case C.dreamThief => factions./~(_.facedownAdvisers).num >= 2
            case C.wolves => factions.exists(_.board > 0)
            case C.rovingTerror => siteOf(c).any && slots.exists(t => siteOf(c).has(t).not && denizensAt(t).exists(discardable(f, _)))
            case C.faeMerchant => relicDeck.any
            case C.secondChance => factions.exists(e => e.board > 0 && e.faceupAdvisers.exists(a => a.suit.has(Order) || a.suit.has(Discord)))
            case C.piedPiper => f.advisers.has(c) && factions.but(f).any
            case C.wildAllies => slots.exists(t => denizensAt(t).exists(_.suit.has(Beast)) && campaignTargets(f, t).any) && f.supply >= 0
            case C.sleightOfHand => here.exists(_.secrets > 1)
            case C.assassin => here.exists(_.faceupAdvisers.exists(discardable(f, _)))
            case C.relicThief => here.exists(e => relicsOf(e).any)
            case C.enchantress => f.advisers.has(c) && factions.exists(e => e.faceupAdvisers.but(c).exists(movable))
            case C.tinkersFair | C.dowsingSticks => relicDeck.any
            case C.armedMob => factions.exists(e => holds(e, DarkestSecret) && holds(e, PeoplesFavor).not && e.faceupAdvisers.exists(discardable(f, _)))
            case C.homesteaders => f.faceupAdvisers.exists(a => movable(a) && a.info.restriction != "adviser") && full(s).not && capacity(s) > 0 && stillBoiling(s).not
            case C.charmingFriend => here.exists(_.favor > 0)
            case C.relicBreaker => f.relics.any
            case C.ballotBox => denizensAt(siteOf(c).|(s)).exists(d => d.suit.exists(x => f.faceupAdvisers.exists(_.suit.has(x)))) && ruler(siteOf(c).|(s)).has(f).not
            case C.convoys => Region.all.but(region(f)).exists(r => discards.getOrElse(r, $[Card]()).any)
            case C.resettle => factions.exists(_.faceupAdvisers.exists(a => a.suit.has(Nomad) && movable(a))) && slots.exists(t => full(t).not && capacity(t) > 0)
            case C.oracle => worldDeck.exists(_.isVision)
            case C.messenger => ruled(f).any
            case C.palanquin => here.any
            case C.captains => ruled(f).exists(t => campaignTargets(f, t).any)
            case C.siegeEngines => slots.exists(t => regionOf(t) == region(f) && warbandsAt(t) > 0)
            case C.brassHorse => discards.getOrElse(region(f), $[Card]()).any
            case C.whistle => factions.but(f).exists(_.pawn != s)
            case C.skeletonKey => region(f) == Hinterland && relicsAt.getOrElse(s, $[Card]()).any
            case C.ivoryEye => factions./~(_.facedownAdvisers).any
            case C.obsidianCage => caged.exists(_._2 > 0)
            case C.bookOfRecords => here.exists(e => heldBanners(e).any)
            case C.crystalVial => f.advisers.any || denizensAt(s).any
            case C.boneDice => true
            case C.singingMask => denizensAt(s).exists(_.suit.any)
            case C.amberFlame => here.exists(e => heldBanners(e).exists(bannerValue(_) > 0))
            case C.whisperingStone => factions.but(f).any
            case C.barbedNet => relicsAt.getOrElse(s, $[Card]()).any
            case C.greatSpire => dispossessed.any
            case C.greatClock => round < FirstGame.rounds
            case C.undergroundLibrary => f.relics.any && slots.%(regionOf(_) == regionOf(siteOf(c).|(s))).exists(t => relicsAt.getOrElse(t, $[Card]()).any)
            case C.shatteredPortal | C.murkyFountain => siteOf(c).has(s)
            case C.forestHorn => true
            case C.squalidDistrict => f.facedownAdvisers.any
            case C.giantsPath => siteOf(c).any
            case C.giantsRampage => slots.exists(t => denizensAt(t).but(c).any)
            case C.templeOfAncestors => worldDeck.any
            case C.stonePortal => siteOf(c).any
            case C.relicHunter => false
            case _ => true
        }
    }

    // locked cards (9.2.3) and Ancient Bloodline, Hall of Ministers: what may be discarded or moved
    def movable(c : Card)(implicit g : Game) = c.info.restriction != "locked" && c.isEdifice.not
    def discardable(f : Faction, c : Card)(implicit g : Game) : Boolean = {
        import g.{implicitGame => _, faction2player => _, _}
        movable(c) && siteOf(c).forall { s =>
            ruler(s).forall { r => r == f || ((active(C.ancientBloodline) && cardRuler(C.ancientBloodline).has(r)) || (active(C.hallOfMinisters) && cardRuler(C.hallOfMinisters).has(r))).not }
        }
    }
    def stillBoiling(s : Card)(implicit g : Game) = g.denizensAt(s).has(C.stillBoilingLake)

    def campaignTargets(f : Faction, at : Card)(implicit g : Game) : $[Faction] = g.pawnsAt(at).but(f).%(e => g.raidable(f, e))

    // the powers a faction may use now, by kind

    def actions(f : Faction)(implicit g : Game) : $[Card] = access(f).%(isAction).%(c => f.used.contains(c).not || c.info.cost.any).%(c => canPay(f, c) && usable(f, c))
    def wakes(f : Faction)(implicit g : Game) : $[Card] = access(f).%(isWake).%(c => f.used.contains(c).not).%(c => canPay(f, c) && wakeUsable(f, c))
    def rests(f : Faction)(implicit g : Game) : $[Card] = access(f).%(isRest).%(c => f.used.contains(c).not).%(c => canPay(f, c) && restUsable(f, c))

    def wakeUsable(f : Faction, c : Card)(implicit g : Game) = c match {
        case C.hornedMask => g.denizensAt(f.pawn).exists(d => d.isEdifice.not && discardable(f, d))
        case C.marbleFountains => g.siteOf(c).has(f.pawn) && f.supply < FirstGame.supply
        case C.hiddenPassages => g.siteOf(c).has(f.pawn) && g.ruler(f.pawn).has(f)
        case C.sinkingPassages => g.siteOf(c).has(f.pawn) && f.favor > 0
        case _ => false
    }

    def restUsable(f : Faction, c : Card)(implicit g : Game) = c match {
        case C.vowOfPoverty => f.favor == 0 && g.banks.values.exists(_ > 0)
        case C.silverTongue => g.denizensAt(f.pawn).exists(_.suit.exists(s => g.banks(s) > 0))
        case C.insomnia => true
        case C.vowOfObedience => g.banks.values.exists(_ > 0)
        case _ => false
    }

    def prompt(c : Card, step : Int) : String = (c, step) match {
        case (C.alchemist, _) => "Gain a favor from"
        case (C.spiritSnare, _) => "Take a favor from"
        case (C.tamingCharm, _) => "Discard"
        case (C.inquisitor, 0) => "Guess the facedown Vision of"
        case (C.inquisitor, _) => "It is"
        case (C.quickExit, 0) => "Move the pawn of"
        case (C.quickExit, _) => "To"
        case (C.terrorSpells, _) | (C.siegeEngines, _) => "Kill a warband at"
        case (C.bloodPact, _) => "Sacrifice warbands"
        case (C.witchsBargain, 0) => "Bargain with"
        case (C.witchsBargain, 1) => "Give a secret for two favor"
        case (C.witchsBargain, _) => "Give two favor for a secret"
        case (C.dreamThief, _) => "Swap facedown advisers"
        case (C.wolves, _) | (C.secondChance, _) => "Kill a warband on"
        case (C.rovingTerror, _) => "Discard and move there"
        case (C.faeMerchant, _) => "Put on the bottom of the relic deck"
        case (C.piedPiper, _) => "Move to the advisers of"
        case (C.wildAllies, _) | (C.captains, _) => "Campaign at"
        case (C.sleightOfHand, _) | (C.charmingFriend, _) => "Take from"
        case (C.assassin, _) | (C.armedMob, _) => "Discard the adviser"
        case (C.relicThief, _) => "Try to take"
        case (C.enchantress, _) => "Swap with"
        case (C.memoryOfHome, _) => "Move all favor to the Hearth bank from"
        case (C.homesteaders, _) => "Move to your site"
        case (C.relicBreaker, _) => "Bury"
        case (C.convoys, _) => "Take the discard pile of"
        case (C.resettle, 0) => "Move"
        case (C.resettle, _) => "To"
        case (C.messenger, 0) => "Move a warband to your board from"
        case (C.messenger, _) => "Move a warband from your board to"
        case (C.palanquin, 0) => "Carry"
        case (C.palanquin, _) => "To"
        case (C.brassHorse, _) => "Place your pawn at"
        case (C.whistle, _) => "Call"
        case (C.obsidianCage, _) => "Release the warbands to"
        case (C.bookOfRecords, 0) => "Take two favor from"
        case (C.bookOfRecords, _) => "Take two secrets from"
        case (C.crystalVial, _) => "Bury"
        case (C.singingMask, 0) => "Move favor from the matching bank to the People's Favor, for"
        case (C.singingMask, _) => "Move favor from the People's Favor to the matching bank, for"
        case (C.amberFlame, _) => "Burn one from"
        case (C.whisperingStone, _) => "Negotiate with"
        case (C.barbedNet, _) | (C.skeletonKey, _) => "Take"
        case (C.magicCarpet, 0) => "Place your pawn at"
        case (C.magicCarpet, _) => "Then give Magic Carpet to"
        case (C.clayRattle, _) => "Shuffle"
        case (C.undergroundLibrary, 0) => "Take"
        case (C.undergroundLibrary, _) => "Leave in its place"
        case (C.stonePortal, _) | (C.sinkingPassages, _) | (C.hiddenPassages, _) => "Place your pawn at"
        case (C.forestHorn, _) => "Discard the non-Beast denizens of"
        case (C.squalidDistrict, _) => "Discard"
        case (C.giantsPath, _) => "Move it to"
        case (C.giantsRampage, _) => "Bury"
        case (C.gamblingHall, _) => "Take the favor from"
        case (C.hornedMask, _) => "Take as a facedown adviser"
        case (C.vowOfPoverty, _) => "Take two favor from"
        case (C.vowOfObedience, _) | (C.silverTongue, _) => "Take a favor from"
        case (C.saladDays, _) => "Gain a favor from"
        case (C.familyHeirloom, _) => "Keep it"
        case (C.greatHerd, _) | (C.twinBrother, _) => "Swap with"
        case (C.blackmail, _) => "Demand"
        case (C.fabledFeast, _) => "Take the favor from"
        case (C.ballotBox, _) => "Replace the warbands"
        case _ => "Choose"
    }

    // USE (9.1)

    def use(f : Faction, c : Card, then : ForcedAction)(implicit g : Game) : Continue = {
        import g.{implicitGame => _, faction2player => _, _}
        pay(f, c)
        f.used += c
        log(f, "used", c)
        start(f, c, then)
    }

    def gainSupply(f : Faction, n : Int)(implicit g : Game) {
        f.supply = min(FirstGame.supply, f.supply + n)
    }

    def negotiate(f : Faction, e : Faction, then : ForcedAction)(implicit g : Game) = Negotiation.ask(f, e, then)

    def suitsWithFavor(implicit g : Game) = Suit.all.%(g.banks(_) > 0)

    def ask(f : Faction, c : Card, step : Int, l : $[Pick], then : ForcedAction, done : Boolean = false)(implicit g : Game) : Continue = {
        if (l.none && done.not)
            then
        else
            Ask(f).each(l)(x => PowerStepAction(f, c, step, x, then)).when(done || l.none)(PowerDoneAction(f, c, then))
    }

    def start(f : Faction, c : Card, then : ForcedAction)(implicit g : Game) : Continue = {
        import g.{implicitGame => _, faction2player => _, _}
        val s = f.pawn
        val here = pawnsAt(s).but(f)
        val endAct = RestAction(f)
        c match {
            case C.alchemist => ask(f, c, 4, suitsWithFavor./(ChooseSuit), then)
            case C.spiritSnare => ask(f, c, 0, suitsWithFavor./(ChooseSuit), then)
            case C.tutor =>
                f.secrets += 1
                log(f, "gained a secret with", c)
                then
            case C.plagueEngines =>
                factions.foreach { e =>
                    val n = min(ruled(e).num, e.favor)
                    if (n > 0) {
                        e.favor -= n
                        banks += Arcane -> (banks.getOrElse(Arcane, 0) + n)
                        log(e, "put", n.hl, "favor in the", Arcane, "bank")
                    }
                }
                then
            case C.wizardSchool =>
                f.secrets += 1
                log(f, "gained a secret and ended their Act Phase")
                endAct
            case C.tamingCharm => ask(f, c, 0, denizensAt(s).%(d => (d.suit.has(Beast) || d.suit.has(Nomad)) && discardable(f, d))./(ChooseCard), then)
            case C.inquisitor => ask(f, c, 0, here.%(_.facedownAdvisers.any)./(ChooseFaction), then)
            case C.quickExit => ask(f, c, 0, here./(ChooseFaction), then)
            case C.terrorSpells => ask(f, c, 2, killTargets(f, region(f)), then)
            case C.bloodPact => ask(f, c, 0, 1.to(f.board / 2).$./(n => ChooseNumber(n * 2)), then)
            case C.witchsBargain => ask(f, c, 0, here./(ChooseFaction), then)
            case C.dreamThief => ask(f, c, 0, factions./~(_.facedownAdvisers)./(ChooseCard), then)
            case C.wolves => ask(f, c, 0, factions.%(_.board > 0)./(ChooseBoard), then)
            case C.rovingTerror => ask(f, c, 0, slots.%(t => siteOf(c).has(t).not)./~(t => denizensAt(t).%(discardable(f, _)))./(ChooseCard), then)
            case C.faeMerchant =>
                val r = relicDeck.head
                relicDeck = relicDeck.drop(1)
                f.relics :+= r
                f.relicsUp += r
                log(f, "drew", r)
                ask(f, c, 0, f.relics./(ChooseCard), then)
            case C.secondChance => ask(f, c, 0, factions.%(e => e.board > 0 && e.faceupAdvisers.exists(a => a.suit.has(Order) || a.suit.has(Discord)))./(ChooseBoard), then)
            case C.piedPiper => ask(f, c, 0, factions.but(f)./(ChooseFaction), then)
            case C.memoryOfNature =>
                val x = slots./~(denizensAt).count(_.suit.has(Beast))
                1.to(x).foreach { _ =>
                    val l = Suit.all.but(Beast).%(banks(_) > 0)
                    if (l.any) {
                        val from = l.maxBy(banks(_))
                        banks += from -> (banks(from) - 1)
                        banks += Beast -> (banks(Beast) + 1)
                    }
                }
                log(f, "moved favor to the", Beast, "bank")
                then
            case C.wildAllies => ask(f, c, 0, slots.%(t => denizensAt(t).exists(_.suit.has(Beast)) && campaignTargets(f, t).any)./(ChooseSite), then)
            case C.captains => ask(f, c, 0, ruled(f).%(t => campaignTargets(f, t).any)./(ChooseSite), then)
            case C.sleightOfHand => ask(f, c, 0, here.%(_.secrets > 1)./(ChooseFaction), then)
            case C.scryer => Ask(f).add(Region.all./(r => PowerStepAction(f, c, 0, ChooseRegion(r), then)))
            case C.assassin => ask(f, c, 0, here./~(_.faceupAdvisers.%(discardable(f, _)))./(ChooseCard), then)
            case C.gamblingHall => Roll[DefenseFace](1.to(4).$./(_ => Dice.defense), PowerRolledAction(f, c, _, then))
            case C.relicThief => ask(f, c, 0, here./~(e => e.relics.%(e.relicsUp.contains))./(ChooseCard), then)
            case C.enchantress => ask(f, c, 0, factions./~(e => e.faceupAdvisers.but(c).%(movable))./(ChooseCard), then)
            case C.tinkersFair | C.dowsingSticks =>
                val r = relicDeck.head
                relicDeck = relicDeck.drop(1)
                f.relics :+= r
                if (c == C.tinkersFair) f.relicsUp += r
                log(f, "drew a relic")
                then
            case C.waysideInn =>
                gainSupply(f, 2)
                log(f, "gained", 2.hl, "Supply")
                then
            case C.shiftingMap =>
                gainSupply(f, 1)
                log(f, "gained", 1.hl, "Supply")
                then
            case C.demonTail =>
                gainSupply(f, 2)
                log(f, "gained", 2.hl, "Supply")
                then
            case C.magicWaterskin =>
                bury(f, c)
                gainSupply(f, 4)
                log(f, "buried", c, "and gained", 4.hl, "Supply")
                then
            case C.memoryOfHome => ask(f, c, 0, Suit.all.but(Hearth).%(banks(_) > 0)./(ChooseSuit), then)
            case C.storyteller =>
                bannerValue += DarkestSecret -> (bannerValue(DarkestSecret) + 1)
                log(f, "placed a secret on the", DarkestSecret)
                then
            case C.armedMob => ask(f, c, 0, factions.%(e => holds(e, DarkestSecret) && holds(e, PeoplesFavor).not)./~(_.faceupAdvisers.%(discardable(f, _)))./(ChooseCard), then)
            case C.tavernSongs => peek(f, c, discards.getOrElse(region(f), $[Card]()).take(3), then)
            case C.oracularPig => peek(f, c, worldDeck.take(3), then)
            case C.ivoryEye => ask(f, c, 0, factions./~(_.facedownAdvisers)./(ChooseCard), then)
            case C.homesteaders => ask(f, c, 0, f.faceupAdvisers.%(a => movable(a) && a.info.restriction != "adviser")./(ChooseCard), then)
            case C.charmingFriend => ask(f, c, 0, here.%(_.favor > 0)./(ChooseFaction), then)
            case C.levelers =>
                1.to(2).foreach { _ =>
                    val most = Suit.all.maxBy(banks(_))
                    val least = Suit.all.minBy(banks(_))
                    if (banks(most) > 0 && most != least) {
                        banks += most -> (banks(most) - 1)
                        banks += least -> (banks(least) + 1)
                    }
                }
                log(f, "leveled the favor banks")
                then
            case C.relicBreaker => ask(f, c, 0, f.relics./(ChooseCard), then)
            case C.ballotBox =>
                val t = siteOf(c).|(s)
                val n = warbandsAt(t)
                val k = min(n, warbandBank(f))
                if (k > 0) troops += t -> Troop(Some(f), k) else troops -= t
                log(f, "replaced the warbands at", t, "with", k.hl, "of their own")
                then
            case C.ancientBinding =>
                factions.foreach { e =>
                    val n = max(0, e.secrets - 1)
                    if (n > 0) {
                        burnSecrets(e, n)
                        log(e, "burned", n.hl, "secret" + (n > 1).??("s"))
                    }
                }
                then
            case C.elders =>
                gainFavor(f, Nomad, 1)
                log(f, "gained a favor")
                then
            case C.convoys => ask(f, c, 0, Region.all.but(region(f)).%(r => discards.getOrElse(r, $[Card]()).any)./(ChooseRegion), then)
            case C.resettle => ask(f, c, 0, factions./~(_.faceupAdvisers.%(a => a.suit.has(Nomad) && movable(a)))./(ChooseCard), then)
            case C.oracle =>
                val v = worldDeck.find(_.isVision).get
                worldDeck = worldDeck.but(v)
                visionsDrawn += 1
                log(f, "drew", v)
                KeepAction(f, v)
            case C.messenger => messenger(f, c, then)
            case C.palanquin => ask(f, c, 0, here./(ChooseFaction), then)
            case C.siegeEngines => ask(f, c, 0, slots.%(t => regionOf(t) == region(f) && warbandsAt(t) > 0)./(ChooseSite), then)
            case C.brassHorse =>
                val top = discards(region(f)).head
                log(f, "revealed", top)
                val l = slots.%(t => denizensAt(t).exists(d => d.suit.any && d.suit == top.suit))
                ask(f, c, 0, l.any.?(l).|(slots)./(ChooseSite), then)
            case C.whistle => ask(f, c, 0, factions.but(f).%(_.pawn != s)./(ChooseFaction), then)
            case C.skeletonKey | C.barbedNet => ask(f, c, 0, relicsAt.getOrElse(s, $[Card]())./(ChooseCard), then)
            case C.obsidianCage => ask(f, c, 0, caged.toList.filter(_._2 > 0).map(_._1).map(ChooseBoard(_)), then)
            case C.bookOfRecords => Ask(f).some(here./~(heldBanners))(b => $(PowerStepAction(f, c, 0, ChooseCard(b.card), then), PowerStepAction(f, c, 1, ChooseCard(b.card), then)))
            case C.crystalVial => ask(f, c, 0, (f.advisers ++ denizensAt(s)).distinct./(ChooseCard), then)
            case C.boneDice => Roll[AttackFace]($(Dice.attack, Dice.attack), PowerAttackRolledAction(f, c, _, then))
            case C.singingMask => Ask(f).some(denizensAt(s).%(_.suit.any))(d => $(PowerStepAction(f, c, 0, ChooseCard(d), then), PowerStepAction(f, c, 1, ChooseCard(d), then)))
            case C.amberFlame => ask(f, c, 0, here./~(heldBanners).%(bannerValue(_) > 0)./(b => ChooseCard(b.card)), then)
            case C.whisperingStone => ask(f, c, 0, factions.but(f)./(ChooseFaction), then)
            case C.magicCarpet => ask(f, c, 0, slots.but(s)./(ChooseSite), then)
            case C.clayRattle => Ask(f).add(PowerStepAction(f, c, 0, ChooseNumber(0), then)).each(Region.all)(r => PowerStepAction(f, c, 0, ChooseRegion(r), then))
            case C.greatSpire => Shuffle[Card](dispossessed, PowerShuffledAction(f, c, 0, _, then))
            case C.greatClock =>
                advanceRound()
                then
            case C.undergroundLibrary => ask(f, c, 0, slots.%(regionOf(_) == regionOf(siteOf(c).get))./~(t => relicsAt.getOrElse(t, $[Card]()))./(ChooseCard), then)
            case C.stonePortal =>
                if (siteOf(c).has(s))
                    ask(f, c, 0, slots.but(s)./(ChooseSite), then)
                else {
                    movePawn(f, siteOf(c).get)
                    log(f, "stepped through the", c)
                    then
                }
            case C.shatteredPortal => Random[Int](1.to(6).$, EndDieAction(f, c, _, then))
            case C.murkyFountain => Roll[DefenseFace]($(Dice.defense, Dice.defense), PowerRolledAction(f, c, _, then))
            case C.forestHorn => ask(f, c, 0, Region.all./(ChooseRegion), then)
            case C.squalidDistrict => ask(f, c, 0, f.facedownAdvisers./(ChooseCard), then, true)
            case C.giantsPath => ask(f, c, 0, slots.%(t => siteOf(c).has(t).not && capacity(t) > 0)./(ChooseSite), then)
            case C.giantsRampage => ask(f, c, 0, slots./~(t => denizensAt(t).but(c))./(ChooseCard), then)
            case C.templeOfAncestors =>
                val d = worldDeck.last
                worldDeck = worldDeck.dropRight(1)
                if (d.isVision) visionsDrawn += 1
                log(f, "drew a card from the bottom of the world deck")
                Ask(f).add(keepOptions(f, d).%{
                    case PlaySiteAction(_, _, _) => false
                    case _ => true
                })
            case C.hornedMask => ask(f, c, 0, denizensAt(s).%(d => d.isEdifice.not && discardable(f, d))./(ChooseCard), then)
            case C.marbleFountains =>
                f.supply = FirstGame.supply
                log(f, "refreshed their Supply")
                then
            case C.hiddenPassages | C.sinkingPassages => ask(f, c, 0, slots.but(s)./(ChooseSite), then)
            case C.vowOfPoverty | C.vowOfObedience => ask(f, c, 0, suitsWithFavor./(ChooseSuit), then)
            case C.silverTongue => ask(f, c, 0, denizensAt(s)./~(_.suit).distinct.%(banks(_) > 0)./(ChooseSuit), then)
            case C.insomnia =>
                f.secrets += 1
                log(f, "gained a secret")
                then
            case _ =>
                log("Nothing happened")
                then
        }
    }

    def peek(f : Faction, c : Card, l : $[Card], then : ForcedAction)(implicit g : Game) : Continue = {
        g.log(f, "peeked at", l.num.hl, "card" + (l.num != 1).??("s"))
        Ask(f).add(l./(x => PeekInfoAction(f, x))).add(PowerDoneAction(f, c, then))
    }

    def killTargets(f : Faction, r : Region)(implicit g : Game) : $[Pick] = {
        import g.{implicitGame => _, faction2player => _, _}
        slots.%(t => regionOf(t) == r && warbandsAt(t) > 0)./(ChooseSite) ++ factions.%(e => e.board > 0 && e.pawn != null && regionOf(e.pawn) == r)./(ChooseBoard)
    }

    def kill(target : Pick)(implicit g : Game) {
        import g.{implicitGame => _, faction2player => _, _}
        target match {
            case ChooseSite(t) =>
                val n = warbandsAt(t) - 1
                val o = troops(t).owner
                if (n > 0) troops += t -> Troop(o, n) else troops -= t
                log("A warband at", t, "was killed")
            case ChooseBoard(e) =>
                e.board -= 1
                log("A warband on", e.elem ~ "'s", "board was killed")
            case _ =>
        }
    }

    def messenger(f : Faction, c : Card, then : ForcedAction)(implicit g : Game) : Continue = {
        import g.{implicitGame => _, faction2player => _, _}
        Ask(f)
            .each(ruled(f).%(warbandsAt(_) > 1))(t => PowerStepAction(f, c, 0, ChooseSite(t), then))
            .each((f.board > 0).??(ruled(f)))(t => PowerStepAction(f, c, 1, ChooseSite(t), then))
            .add(PowerDoneAction(f, c, then))
    }

    def step(f : Faction, c : Card, n : Int, x : Pick, then : ForcedAction)(implicit g : Game) : Continue = {
        import g.{implicitGame => _, faction2player => _, _}
        val s = f.pawn
        (c, x) match {
            case (C.alchemist, ChooseSuit(b)) =>
                gainFavor(f, b, 1)
                log(f, "gained a favor from the", b, "bank")
                if (n > 1) ask(f, c, n - 1, suitsWithFavor./(ChooseSuit), then) else then
            case (C.spiritSnare | C.vowOfPoverty | C.vowOfObedience | C.silverTongue, ChooseSuit(b)) =>
                val k = gainFavor(f, b, (c == C.vowOfPoverty).?(2).|(1))
                log(f, "took", k.hl, "favor from the", b, "bank")
                then
            case (C.tamingCharm, ChooseCard(d)) =>
                discardFromSite(f, d)
                val k = gainFavor(f, d.suit.get, 2)
                log(f, "gained", k.hl, "favor")
                then
            case (C.inquisitor, ChooseFaction(e)) =>
                Ask(f).each(Cards.visions)(v => PowerStepAction(f, c, 1, ChooseFor(e, ChooseCard(v)), then))
            case (C.inquisitor, ChooseFor(e, ChooseCard(v))) =>
                if (e.facedownAdvisers.has(v)) {
                    e.advisers = e.advisers.but(v)
                    discard(f, $(v))
                    log(f, "guessed right, and", e.elem ~ "'s", v, "was discarded")
                }
                else
                    log(f, "guessed wrong")
                then
            case (C.quickExit, ChooseFaction(e)) =>
                Ask(f).each(slots.but(s))(t => PowerStepAction(f, c, 1, ChooseFor(e, ChooseSite(t)), then))
            case (C.quickExit, ChooseFor(e, ChooseSite(t))) =>
                movePawn(e, t)
                log(f, "sent", e, "to", t)
                then
            case (C.terrorSpells, t) =>
                kill(t)
                if (n > 1) ask(f, c, n - 1, killTargets(f, region(f)), then) else then
            case (C.bloodPact, ChooseNumber(k)) =>
                f.board -= k
                f.secrets += k / 2
                log(f, "sacrificed", k.hl, "warbands for", (k / 2).hl, "secrets")
                then
            case (C.witchsBargain, ChooseFaction(e)) =>
                if (n == 1) {
                    f.secrets -= 1 ; e.secrets += 1 ; e.favor -= 2 ; f.favor += 2
                    log(f, "gave a secret to", e, "for", 2.hl, "favor")
                }
                if (n == 2) {
                    f.favor -= 2 ; e.favor += 2 ; e.secrets -= 1 ; f.secrets += 1
                    log(f, "gave", 2.hl, "favor to", e, "for a secret")
                }
                Ask(f)
                    .when(f.secrets > 0 && e.favor >= 2)(PowerStepAction(f, c, 1, ChooseFaction(e), then))
                    .when(f.favor >= 2 && e.secrets > 0)(PowerStepAction(f, c, 2, ChooseFaction(e), then))
                    .add(PowerDoneAction(f, c, then))
            case (C.dreamThief, ChooseCard(a)) =>
                Ask(f).each(factions./~(_.facedownAdvisers).but(a))(b => PowerStepAction(f, c, 1, ChooseWith(a, ChooseCard(b)), then)).add(PowerDoneAction(f, c, then))
            case (C.dreamThief, ChooseWith(a, ChooseCard(b))) =>
                val ea = factions.find(_.advisers.has(a)).get
                val eb = factions.find(_.advisers.has(b)).get
                ea.advisers = ea.advisers./(x => (x == a).?(b).|((x == b).?(a).|(x)))
                if (eb != ea)
                    eb.advisers = eb.advisers./(x => (x == b).?(a).|(x))
                log(f, "swapped facedown advisers of", ea, "and", eb)
                then
            case (C.wolves | C.secondChance, t) =>
                kill(t)
                if (c == C.secondChance) {
                    gainWarbands(f, 1)
                    log(f, "gained a warband")
                }
                then
            case (C.rovingTerror, ChooseCard(d)) =>
                val t = siteOf(d).get
                discardFromSite(f, d)
                siteOf(c).foreach(o => cardsAt += o -> denizensAt(o).but(c))
                cardsAt += t -> (denizensAt(t) :+ c)
                log(c, "moved to", t)
                then
            case (C.faeMerchant, ChooseCard(r)) =>
                f.relics = f.relics.but(r)
                f.relicsUp -= r
                relicDeck :+= r
                log(f, "put a relic on the bottom of the relic deck")
                then
            case (C.piedPiper, ChooseFaction(e)) =>
                f.advisers = f.advisers.but(c)
                f.faceup -= c
                e.advisers :+= c
                e.faceup += c
                val k = min(2, e.favor)
                e.favor -= k
                f.favor += k
                log(c, "went to", e, "and", f, "took", k.hl, "favor")
                then
            case (C.wildAllies | C.captains, ChooseSite(t)) =>
                val extra = (ruler(t).has(f)).?(max(0, warbandsAt(t) - 1)).|(0)
                if (extra > 0) {
                    troops += t -> Troop(Some(f), warbandsAt(t) - extra)
                    f.board += extra
                }
                Ask(f).each(campaignTargets(f, t))(e => RaidMenuAction(f, e, $, true)).add(PowerDoneAction(f, c, then))
            case (C.sleightOfHand, ChooseFaction(e)) =>
                e.secrets -= 1
                f.secrets += 1
                log(f, "took a secret from", e)
                then
            case (C.charmingFriend, ChooseFaction(e)) =>
                e.favor -= 1
                f.favor += 1
                log(f, "took a favor from", e)
                then
            case (C.scryer, ChooseRegion(r)) => peek(f, c, discards.getOrElse(r, $[Card]()), then)
            case (C.assassin | C.armedMob, ChooseCard(a)) =>
                factions.find(_.advisers.has(a)).foreach { e => discardAdviser(f, e, a) }
                then
            case (C.relicThief, ChooseCard(r)) =>
                val d = max(1, r.info.defense)
                Roll[DefenseFace](1.to(d).$./(_ => Dice.defense), PowerRolledAction(f, r, _, then))
            case (C.enchantress, ChooseCard(a)) =>
                val e = factions.find(_.advisers.has(a)).get
                e.advisers = e.advisers.but(a) :+ c
                e.faceup = e.faceup - a + c
                f.advisers = f.advisers.but(c) :+ a
                f.faceup = f.faceup - c + a
                log(f, "swapped", c, "for", e.elem ~ "'s", a)
                then
            case (C.memoryOfHome, ChooseSuit(b)) =>
                val k = banks(b)
                banks += b -> 0
                banks += Hearth -> (banks(Hearth) + k)
                log(f, "moved", k.hl, "favor from the", b, "bank to the", Hearth, "bank")
                then
            case (C.ivoryEye, ChooseCard(a)) => peek(f, c, $(a), then)
            case (C.homesteaders, ChooseCard(a)) =>
                f.advisers = f.advisers.but(a)
                f.faceup -= a
                cardsAt += s -> (denizensAt(s) :+ a)
                log(f, "moved", a, "to", s)
                then
            case (C.relicBreaker, ChooseCard(r)) =>
                buryRelic(f, r)
                f.secrets += 1
                log(f, "buried a relic and gained a secret")
                then
            case (C.convoys, ChooseRegion(r)) =>
                val mine = region(f)
                discards += mine -> (discards(r) ++ discards.getOrElse(mine, $[Card]()))
                discards += r -> $
                log(f, "moved the", r, "discard pile onto the", mine, "discard pile")
                then
            case (C.resettle, ChooseCard(a)) =>
                Ask(f).each(slots.%(t => full(t).not && capacity(t) > 0 && stillBoiling(t).not))(t => PowerStepAction(f, c, 1, ChooseWith(a, ChooseSite(t)), then))
            case (C.resettle, ChooseWith(a, ChooseSite(t))) =>
                val e = factions.find(_.advisers.has(a)).get
                e.advisers = e.advisers.but(a)
                e.faceup -= a
                cardsAt += t -> (denizensAt(t) :+ a)
                log(f, "resettled", a, "to", t)
                then
            case (C.messenger, ChooseSite(t)) =>
                if (n == 0) {
                    troops += t -> Troop(Some(f), warbandsAt(t) - 1)
                    f.board += 1
                }
                else {
                    troops += t -> Troop(Some(f), warbandsAt(t) + 1)
                    f.board -= 1
                }
                messenger(f, c, then)
            case (C.palanquin, ChooseFaction(e)) =>
                Ask(f).each(slots.but(s).%(t => passBlocks(e, t).not))(t => PowerStepAction(f, c, 1, ChooseFor(e, ChooseSite(t)), then))
            case (C.palanquin, ChooseFor(e, ChooseSite(t))) =>
                movePawn(f, t)
                movePawn(e, t)
                log(f, "carried", e, "to", t)
                then
            case (C.siegeEngines, ChooseSite(t)) =>
                kill(ChooseSite(t))
                if (warbandsAt(t) > 0) kill(ChooseSite(t))
                then
            case (C.brassHorse, ChooseSite(t)) =>
                movePawn(f, t)
                log(f, "rode to", t)
                then
            case (C.whistle, ChooseFaction(e)) =>
                movePawn(e, s)
                val k = secretsOn.getOrElse(c, 0)
                secretsOn -= c
                e.secrets += k
                log(f, "whistled", e, "to", s)
                then
            case (C.skeletonKey | C.barbedNet, ChooseCard(r)) =>
                relicsAt += s -> relicsAt(s).but(r)
                f.relics :+= r
                log(f, "took a relic from", s)
                then
            case (C.obsidianCage, ChooseBoard(e)) =>
                val k = caged(e)
                caged += e -> 0
                e.board += k
                log(k.hl, "warbands went back to", e)
                then
            case (C.bookOfRecords, ChooseCard(b)) =>
                val banner = Banner.all.find(_.card == b).get
                val k = min(2, bannerValue(banner))
                bannerValue += banner -> (bannerValue(banner) - k)
                if (n == 0) f.favor += k else f.secrets += k
                log(f, "took", k.hl, (n == 0).?("favor").|("secrets"), "from the", banner)
                then
            case (C.crystalVial, ChooseCard(d)) =>
                if (f.advisers.has(d)) {
                    f.advisers = f.advisers.but(d)
                    f.faceup -= d
                }
                else
                    siteOf(d).foreach(t => removeFromSite(t, d))
                buryDenizen(d)
                log(f, "buried", d)
                then
            case (C.singingMask, ChooseCard(d)) =>
                val b = d.suit.get
                if (n == 0) {
                    val k = min(2, banks(b))
                    banks += b -> (banks(b) - k)
                    bannerValue += PeoplesFavor -> (bannerValue(PeoplesFavor) + k)
                    log(f, "moved", k.hl, "favor to the", PeoplesFavor)
                }
                else {
                    val k = min(2, bannerValue(PeoplesFavor))
                    bannerValue += PeoplesFavor -> (bannerValue(PeoplesFavor) - k)
                    banks += b -> (banks(b) + k)
                    log(f, "moved", k.hl, "favor from the", PeoplesFavor)
                }
                then
            case (C.amberFlame, ChooseCard(b)) =>
                val banner = Banner.all.find(_.card == b).get
                bannerValue += banner -> (bannerValue(banner) - 1)
                log(f, "burned one from the", banner)
                then
            case (C.whisperingStone, ChooseFaction(e)) => NegotiateWithAction(f, e, then)
            case (C.magicCarpet, ChooseSite(t)) =>
                movePawn(f, t)
                log(f, "flew to", t)
                Ask(f).add(PowerStepAction(f, c, 1, ChooseNo, then)).each(factions.but(f).%(_.pawn != t))(e => PowerStepAction(f, c, 1, ChooseFaction(e), then))
            case (C.magicCarpet, ChooseNo) =>
                f.relics = f.relics.but(c)
                f.relicsUp -= c
                log(f, "discarded", c)
                then
            case (C.magicCarpet, ChooseFaction(e)) =>
                f.relics = f.relics.but(c)
                f.relicsUp -= c
                e.relics :+= c
                e.relicsUp += c
                log(f, "gave", c, "to", e)
                then
            case (C.clayRattle, ChooseNumber(_)) => Shuffle[Card](worldDeck, PowerShuffledAction(f, c, 0, _, then))
            case (C.clayRattle, ChooseRegion(r)) => Shuffle[Card](discards.getOrElse(r, $[Card]()), PowerShuffledAction(f, c, 1 + Region.all.indexOf(r), _, then))
            case (C.undergroundLibrary, ChooseCard(r)) =>
                Ask(f).each(f.relics)(mine => PowerStepAction(f, c, 1, ChooseWith(r, ChooseCard(mine)), then))
            case (C.undergroundLibrary, ChooseWith(r, ChooseCard(mine))) =>
                val t = slots.find(relicsAt.getOrElse(_, $[Card]()).has(r)).get
                relicsAt += t -> (relicsAt(t).but(r) :+ mine)
                f.relics = f.relics.but(mine) :+ r
                f.relicsUp -= mine
                log(f, "swapped a relic at", t)
                then
            case (C.stonePortal | C.hiddenPassages | C.sinkingPassages, ChooseSite(t)) =>
                movePawn(f, t)
                log(f, "went to", t)
                then
            case (C.forestHorn, ChooseRegion(r)) =>
                slots.%(regionOf(_) == r).foreach { t =>
                    denizensAt(t).%(d => d.suit.has(Beast).not && discardable(f, d)).foreach(d => discardFromSite(f, d))
                }
                then
            case (C.squalidDistrict, ChooseCard(a)) =>
                f.advisers = f.advisers.but(a)
                discard(f, $(a))
                val d = worldDeck.last
                worldDeck = worldDeck.dropRight(1)
                f.advisers :+= d
                log(f, "swapped a facedown adviser for the bottom card of the world deck")
                ask(f, c, 0, f.facedownAdvisers.but(d)./(ChooseCard), then, true)
            case (C.giantsPath, ChooseSite(t)) =>
                siteOf(c).foreach(o => cardsAt += o -> denizensAt(o).but(c))
                cardsAt += t -> (denizensAt(t) :+ c)
                movePawn(f, t)
                log(c, "moved to", t, "with", f)
                then
            case (C.giantsRampage, ChooseCard(d)) =>
                val t = siteOf(d).get
                removeFromSite(t, d)
                buryDenizen(d)
                siteOf(c).foreach(o => cardsAt += o -> denizensAt(o).but(c))
                cardsAt += t -> (denizensAt(t) :+ c)
                movePawn(f, t)
                log(f, "buried", d, "and the", c, "moved to", t)
                then
            case (C.gamblingHall, ChooseSuit(b)) =>
                val k = gainFavor(f, b, n)
                log(f, "took", k.hl, "favor from the", b, "bank")
                then
            case (C.hornedMask, ChooseCard(d)) =>
                removeFromSite(s, d)
                f.advisers :+= d
                log(f, "took", d, "as a facedown adviser")
                then
            case (C.saladDays, ChooseSuit(b)) =>
                gainFavor(f, b, 1)
                log(f, "gained a favor from the", b, "bank")
                val done = saladDone :+ b
                saladDone = done
                if (n > 1) ask(f, c, n - 1, suitsWithFavor.%!(done.has)./(ChooseSuit), then) else { saladDone = $ ; then }
            case (C.familyHeirloom, ChooseYes) =>
                val r = relicDeck.head
                relicDeck = relicDeck.drop(1)
                f.relics :+= r
                f.relicsUp += r
                log(f, "kept", r)
                then
            case (C.familyHeirloom, ChooseNo) =>
                val r = relicDeck.head
                relicDeck = relicDeck.drop(1) :+ r
                log(f, "put the relic on the bottom of the relic deck")
                then
            case (C.greatHerd | C.twinBrother, ChooseCard(d)) =>
                swapCards(f, c, d)
                then
            case (C.blackmail, ChooseCard(r)) =>
                val e = factions.find(_.relics.has(r)).get
                Ask(e).add(BlackmailAnswerAction(e, f, c, r, false, then)).when(e.favor >= 3)(BlackmailAnswerAction(e, f, c, r, true, then))
            case (C.fabledFeast, ChooseSuit(b)) =>
                val k = gainFavor(f, b, n)
                log(f, "took", k.hl, "favor from the", b, "bank")
                then
            case _ =>
                then
        }
    }

    def rolled(f : Faction, c : Card, l : $[DefenseFace], then : ForcedAction)(implicit g : Game) : Continue = {
        import g.{implicitGame => _, faction2player => _, _}
        val n = l./(_.shields).sum
        log(f, "rolled", Dice.show(l))
        c match {
            case C.gamblingHall => if (n > 0) ask(f, c, n, suitsWithFavor./(ChooseSuit), then) else then
            case C.murkyFountain =>
                gainSupply(f, n)
                log(f, "gained", n.hl, "Supply")
                if (n == 0) RestAction(f) else then
            case r =>
                // the Relic Thief, r the relic
                if (n == 0) {
                    factions.find(_.relics.has(r)).foreach { e => takeRelic(f, e, r) ; log(f, "stole", r, "from", e) }
                }
                else
                    log(f, "failed to steal", r)
                then
        }
    }

    def attackRolled(f : Faction, c : Card, l : $[AttackFace], then : ForcedAction)(implicit g : Game) : Continue = {
        import g.{implicitGame => _, faction2player => _, _}
        val n = l.count(Sword) + 2 * l.count(Skull)
        gainSupply(f, n)
        log(f, "rolled", Dice.show(l), "and gained", n.hl, "Supply")
        if (l.has(Skull)) {
            buryRelic(f, c)
            log(f, "buried", c)
        }
        then
    }

    def endDie(f : Faction, c : Card, n : Int, then : ForcedAction)(implicit g : Game) : Continue = {
        import g.{implicitGame => _, faction2player => _, _}
        val i = (slots.indexOf(f.pawn) + n) % slots.num
        movePawn(f, slots(i))
        log(f, "rolled", n.hl, "and went to", slots(i))
        then
    }

    def shuffled(f : Faction, c : Card, which : Int, l : $[Card], then : ForcedAction)(implicit g : Game) : Continue = {
        import g.{implicitGame => _, faction2player => _, _}
        c match {
            case C.greatSpire =>
                val r = regionOf(siteOf(c).get)
                val add = l.take(3)
                dispossessed = l.drop(3)
                val pile = discards.getOrElse(r, $[Card]()) ++ add
                val out = pile.%(_.isDenizen).takeRight(3)
                discards += r -> pile.%!(out.has)
                dispossessed ++= out
                log(f, "swapped", 3.hl, "cards of the", r, "discard pile with the Dispossessed")
                then
            case C.pilgrimage =>
                val k = pilgrims
                pilgrims = 0
                discards += region(f) -> (l.take(k) ++ discards.getOrElse(region(f), $[Card]()))
                dispossessed = l.drop(k)
                log(f, "drew", k.hl, "cards from the Dispossessed onto the", region(f), "discard pile")
                then
            case _ =>
                if (which == 0) worldDeck = l
                else discards += Region.all(which - 1) -> l
                log(f, "shuffled", (which == 0).?("the world deck".txt).|(Region.all(which - 1).elem ~ " discard pile"))
                then
        }
    }

    // WHEN PLAYED (9.1.4), after the favor for playing to a site

    def whenPlayed(f : Faction, c : Card, then : ForcedAction)(implicit g : Game) : Continue = {
        import g.{implicitGame => _, faction2player => _, _}
        val s = f.pawn
        if (isWhenPlayed(c).not)
            return then
        log(f, "resolved", c)
        c match {
            case C.dazzle => discardSuits(f, $(Hearth, Order)) ; then
            case C.threateningRoar => discardSuits(f, $(Nomad, Beast)) ; then
            case C.revelation => RevelationAction(f, c, order.drop(order.indexOf(f)) ++ order.take(order.indexOf(f)), then)
            case C.animalHost =>
                val k = gainWarbands(f, slots./~(denizensAt).count(_.suit.has(Beast)))
                log(f, "gained", k.hl, "warbands")
                then
            case C.aSmallFavor =>
                val k = gainWarbands(f, 4)
                log(f, "gained", k.hl, "warbands")
                then
            case C.keyToTheCity =>
                val t = siteOf(c).|(s)
                if (ruler(t).forall(r => r.pawn != t) && ruler(t).has(f).not) {
                    troops -= t
                    if (warbandBank(f) > 0 || f.board > 0) {
                        if (warbandBank(f) > 0) gainWarbands(f, 1)
                        f.board -= 1
                        troops += t -> Troop(Some(f), 1)
                        log(f, "took", t)
                    }
                }
                then
            case C.charlatan =>
                bannerValue += DarkestSecret -> min(1, bannerValue(DarkestSecret))
                log("All secrets but one burned from the", DarkestSecret)
                then
            case C.blackmail => ask(f, c, 0, pawnsAt(s).but(f)./~(e => e.relics.%(e.relicsUp.contains))./(ChooseCard), then)
            case C.dissent =>
                factions.%(e => holds(e, PeoplesFavor).not).foreach { e =>
                    val suits = (ruled(e)./~(denizensAt) ++ e.faceupAdvisers)./~(_.suit).distinct.num
                    val k = min(suits, e.favor)
                    e.favor -= k
                    c.suit.foreach(b => banks += b -> (banks(b) + k))
                    if (k > 0) log(e, "gave", k.hl, "favor to the", c)
                }
                then
            case C.riots =>
                val r = region(f)
                var k = 0
                slots.%(regionOf(_) == r).foreach { t =>
                    denizensAt(t).%(discardable(f, _)).foreach { d => discardFromSite(f, d) ; k += 1 }
                }
                val b = min(k, bannerValue(PeoplesFavor))
                bannerValue += PeoplesFavor -> (bannerValue(PeoplesFavor) - b)
                log(k.hl, "denizens were discarded and", b.hl, "favor burned from the", PeoplesFavor)
                then
            case C.banditChief =>
                slots.%(t => warbandsAt(t) > 0 && bandited(t).not).foreach(t => kill(ChooseSite(t)))
                then
            case C.aRoundOfAle =>
                restCleanup(f)
                then
            case C.fabledFeast =>
                val n = suitCount(f, Hearth) + ruled(f)./~(denizensAt).count(_.suit.has(Hearth)) + (siteOf(c).any && siteOf(c).exists(t => ruler(t).has(f).not)).??(1)
                ask(f, c, max(1, n), suitsWithFavor./(ChooseSuit), then)
            case C.familyHeirloom =>
                if (relicDeck.any) Ask(f).add(PowerStepAction(f, c, 0, ChooseYes, then)).add(PowerStepAction(f, c, 0, ChooseNo, then)) else then
            case C.saladDays =>
                saladDone = $
                ask(f, c, 3, suitsWithFavor./(ChooseSuit), then)
            case C.theGathering => GatheringAction(f, c, order.drop(order.indexOf(f)) ++ order.take(order.indexOf(f)), then)
            case C.faithfulFriend =>
                gainSupply(f, 4)
                log(f, "gained", 4.hl, "Supply")
                then
            case C.greatHerd =>
                val l = slots./~(denizensAt).but(c).%(d => d.suit.has(Nomad) && movable(d) && siteOf(c).any)
                ask(f, c, 0, l./(ChooseCard), then, true)
            case C.twinBrother =>
                val l = factions.but(f)./~(_.faceupAdvisers).%(d => d.suit.has(Nomad) && movable(d))
                ask(f, c, 0, l./(ChooseCard), then, true)
            case C.pilgrimage =>
                val l = denizensAt(s).%(d => d.isEdifice.not)
                l.foreach(d => removeFromSite(s, d))
                pilgrims = l.num
                dispossessed ++= l
                log(f, "sent", l.num.hl, "denizens to the Dispossessed")
                Shuffle[Card](dispossessed, PowerShuffledAction(f, c, 0, _, then))
            case C.garrison =>
                val k = gainWarbands(f, ruled(f).num)
                ruled(f).foreach { t =>
                    if (f.board > 0) {
                        f.board -= 1
                        troops += t -> Troop(Some(f), warbandsAt(t) + 1)
                    }
                }
                log(f, "gained", k.hl, "warbands and garrisoned their sites")
                then
            case C.royalTax =>
                val l = factions.but(f).%(e => regionOf(e.pawn) == region(f) && ruler(e.pawn).has(f))
                RoyalTaxAction(f, c, l, then)
            case _ =>
                // the Citizenship powers (Bewitch, Long-Lost Heir, Royal Ambitions, Ancient Pact) are ignored in the first game (9.10.5)
                then
        }
    }

    def discardSuits(f : Faction, l : $[Suit])(implicit g : Game) {
        import g.{implicitGame => _, faction2player => _, _}
        slots.%(regionOf(_) == region(f)).foreach { t =>
            denizensAt(t).%(d => d.suit.exists(l.has) && discardable(f, d)).foreach(d => discardFromSite(f, d))
        }
    }

    def swapCards(f : Faction, c : Card, d : Card)(implicit g : Game) {
        import g.{implicitGame => _, faction2player => _, _}
        def sw(l : $[Card]) = l./(x => (x == c).?(d).|((x == d).?(c).|(x)))
        val sites = (siteOf(c).$ ++ siteOf(d).$).distinct
        val holders = factions.%(e => e.advisers.has(c) || e.advisers.has(d))
        sites.foreach(s => cardsAt += s -> sw(denizensAt(s)))
        holders.foreach { e =>
            val up = e.faceup
            e.advisers = sw(e.advisers)
            e.faceup = up.map(x => (x == c).?(d).|((x == d).?(c).|(x)))
        }
        log(f, "swapped", c, "with", d)
    }

    def revelation(f : Faction, c : Card, left : $[Faction], then : ForcedAction)(implicit g : Game) : Continue = left match {
        case e :: rest => Ask(e).each(0.to(e.favor).$)(n => RevelationBurnAction(e, c, n, rest, then))
        case _ => then
    }

    // SETUP (END) POWERS of the ruined edifices (9.1.6), at the end of setup

    def edificeSetup(c : Card, then : ForcedAction)(implicit g : Game) : Continue = {
        import g.{implicitGame => _, faction2player => _, _}
        val t = siteOf(c)
        val r = t./(regionOf)
        def burnEachBank() = Suit.all.foreach(s => if (banks(s) > 0) banks += s -> (banks(s) - 1))
        c match {
            case C.fallenSpire =>
                Shuffle[Card](dispossessed, EdificeShuffledAction(c, _, then))
            case C.brokenClock =>
                advanceRound()
                then
            case C.greatMarket =>
                val n = r./(r => slots.%(regionOf(_) == r)./(denizensAt(_).num).sum).|(1)
                t.foreach(t => favorOn += t -> (favorOn.getOrElse(t, 0) + n))
                log(c, "placed", n.hl, "favor on its site")
                then
            case C.ruinedSchool =>
                slots.%(bandited).foreach(s => secretsOn += s -> (secretsOn.getOrElse(s, 0) + 1))
                log(c, "placed a secret on each bandit site")
                then
            case C.hallOfMockery =>
                bannerValue += PeoplesFavor -> (bannerValue(PeoplesFavor) + 4)
                burnEachBank()
                log(c, "put", 4.hl, "favor on the", PeoplesFavor, "and burned a favor from each bank")
                then
            case C.banditMarket =>
                slots.%(bandited).foreach(s => favorOn += s -> (favorOn.getOrElse(s, 0) + 1))
                burnEachBank()
                log(c, "placed a favor on each bandit site and burned a favor from each bank")
                then
            case C.lostGuardians =>
                bannerValue += DarkestSecret -> (bannerValue(DarkestSecret) + 3)
                log(c, "put", 3.hl, "secrets on the", DarkestSecret)
                then
            case C.emptyGrounds =>
                r.foreach { r => slots.%(regionOf(_) == r).foreach { s => denizensAt(s).but(c).%(_.isEdifice.not).foreach { d => removeFromSite(s, d) ; discards += Region.next(r) -> (d +: discards.getOrElse(Region.next(r), $[Card]())) } } }
                log(c, "discarded the other denizens of its region")
                then
            case C.brokenHorn =>
                r.foreach { r =>
                    val l = discards.getOrElse(r, $[Card]())
                    worldDeck ++= l.%(_.isDenizen)
                    discards += r -> l.%!(_.isDenizen)
                }
                log(c, "buried its region's discard pile")
                then
            case _ => then
        }
    }

    def edificeShuffled(c : Card, l : $[Card], then : ForcedAction)(implicit g : Game) : Continue = {
        import g.{implicitGame => _, faction2player => _, _}
        val r = regionOf(siteOf(c).get)
        val pile = discards.getOrElse(r, $[Card]())
        val k = pile.count(_.isDenizen)
        val take = l.take(k)
        dispossessed = l.drop(k) ++ pile.%(_.isDenizen)
        discards += r -> (take ++ pile.%(_.isVision))
        log(c, "swapped the", r, "discard pile with the Dispossessed")
        then
    }

    // "If you place your pawn here" at setup
    def pawnPlaced(f : Faction, s : Card)(implicit g : Game) {
        import g.{implicitGame => _, faction2player => _, _}
        if (denizensAt(s).has(C.provingGrounds)) {
            val n = gainWarbands(f, 3)
            log(f, "gained", n.hl, "warbands at", C.provingGrounds)
        }
        if (denizensAt(s).has(C.brokenForge)) {
            slots.%(regionOf(_) == regionOf(s)).foreach(t => relicsAt += t -> $)
            log(C.brokenForge, "discarded the relics of its region")
        }
    }
}

