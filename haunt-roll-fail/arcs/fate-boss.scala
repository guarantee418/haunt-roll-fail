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

import hrf.tracker4._
import hrf.tracker4.implicits._
import hrf.elem._

import arcs.elem._


// The Boss, from the Blighted Reach "New Campaign" kit (a playtest prototype): Acts II and III.
// Underworld Goons, Mercenary Outfit and Data Eater are the Reach court's cards (game-reach-court.scala).
case object Boss extends Fate("Boss", "fate-bo", 2) {
    override def expansion : FateExpansion = BossExpansion
}

case object DestabilizeTheCourt extends Objective("bo01b", "Destabilize the Court")
case object DominateTheReach extends Objective("bo09b", "Dominate the Reach through Blood and Fear")

case object MobCaptain extends GuildEffect("Mob Captain", Weapon, 999)
case object Clashes extends Law("bo03", "Clashes")
case object ViolentRhetoric extends VoxEffect("Violent Rhetoric")
case object MightyDoWhatTheyWill extends Law("bo10", "The Mighty Do What They Will")

case object BossCleanUpHook extends Effect


case class ClashMainAction(self : Faction, cost : Cost, then : ForcedAction) extends ForcedAction with Soft
case class ClashAction(self : Faction, cost : Cost, lane : Int, l : $[Faction], then : ForcedAction) extends ForcedAction
case class ClashRolledAction(self : Faction, lane : Int, l : $[Faction], rolled : Rolled, then : ForcedAction) extends RolledAction[$[BattleResult]]
case class ClashTakeAction(self : Faction, lane : Int, n : Int, then : ForcedAction) extends ForcedAction
case class ClashTakeOneAction(self : Faction, lane : Int, e : Faction, n : Int, then : ForcedAction) extends ForcedAction
case class MobCaptainAction(self : Faction, e : Faction, cost : Cost, lane : Int, then : ForcedAction) extends ForcedAction
case class MobCaptainCheckAction(self : Faction, cost : Cost, lane : Int, then : ForcedAction) extends ForcedAction
case class RhetoricWeaponAction(self : Faction, c : GuildCard, from : |[Faction], then : ForcedAction) extends ForcedAction
case class BossCleanUpAction(then : ForcedAction) extends ForcedAction


object Bosses {
    def clashes(implicit game : Game) = game.laws.has(Clashes)

    def weapons(f : Faction)(implicit game : Game) = f.scoringIcons(Weapon)

    def trophyAgents(f : Faction)(implicit game : Game) = f.trophies.$.%(_.piece == Agent).num

    def lanes(f : Faction)(implicit game : Game) = game.market.%(m => Influence(m.index).$.ofc(f).any && f.rivals.exists(e => Influence(m.index).$.ofc(e).any))

    // The Mighty Do What They Will: Tyrant also counts Weapon icons
    def tyrant(f : Faction)(implicit game : Game) = game.laws.has(MightyDoWhatTheyWill).??(weapons(f))

    // Violent Rhetoric in the court: Warlord and Tyrant may be declared with any card number
    def anyNumber(implicit game : Game) = Reach.inCourt(ViolentRhetoric).??($(Warlord, Tyrant))

    def battleAlt(f : Faction, x : Cost, guilds : Boolean, then : ForcedAction)(implicit builder : ActionCollector, group : Elem, game : Game) {
        if (clashes)
            + ClashMainAction(f, x, then).as("Clash".styled(f), x)(group).!(lanes(f).none, "no rival agents beside yours")
    }
}


object BossExpansion extends FateExpansion(Boss) {
    val deck = $(
        GuildCard("bo02", MobCaptain),
        VoxCard("bo05", ViolentRhetoric),
        GuildCard("bo06", UnderworldGoons),
        GuildCard("bo07", MercenaryOutfit),
        GuildCard("bo08", DataEater),
    )

    def perform(action : Action, soft : Void)(implicit game : Game) = action @@ {
        // BOSS II
        case FateInitAction(f, `fate`, 2, then) =>
            f.objective = |(DestabilizeTheCourt)

            f.progress = 20

            f.log("objective was set to", f.progress.hlb)

            game.laws :+= Clashes

            log("Added", Clashes)

            FateDeck(fate).%(_.as[GuildCard]./(_.effect).has(MobCaptain)) --> f.loyal

            f.log("took", f.loyal.last)

            f.recalculateSlots()

            Then(then)

        // CLASHES
        case ClashMainAction(f, x, then) =>
            Ask(f).group("Clash".hh, x, "on")
                .each(Bosses.lanes(f))(m => ClashAction(f, x, m.index, f.rivals.%(e => Influence(m.index).$.ofc(e).any), then).as(m.$))
                .cancel

        case ClashAction(f, x, lane, l, then) =>
            f.pay(x)

            f.log("clashed with", l.comma, "on", Market(lane).$, x)

            val n = 1 + Influence(lane).$.ofc(f).num + l./(e => Influence(lane).$.ofc(e).num).sum

            Roll[$[BattleResult]](n.times(Skirmish.die), r => ClashRolledAction(f, lane, l, r, then))

        case ClashRolledAction(f, lane, l, rolled, then) =>
            val own = 1 + Influence(lane).$.ofc(f).num

            def show(r : Rolled) = r./(x => Image("skirmish-die-" + (Skirmish.die.values.indexed.%(_ == x).indices.shuffle(0) + 1), styles.token))

            f.log("rolled", show(rolled.take(own)))

            var rest = rolled.drop(own)

            l.foreach { e =>
                val k = Influence(lane).$.ofc(e).num
                val r = rest.take(k)

                rest = rest.drop(k)

                e.log("rolled", show(r))

                val hits = r.flatten.count(HitShip)

                Influence(lane).$.ofc(f).take(hits).foreach { u =>
                    u --> e.trophies

                    e.log("took", u, "as a", "Trophy".hh)
                }
            }

            ClashTakeAction(f, lane, rolled.take(own).flatten.count(HitShip), then)

        case ClashTakeAction(f, lane, n, then) =>
            val l = f.rivals.%(e => Influence(lane).$.ofc(e).any)

            if (n <= 0 || l.none)
                Then(AdjustResourcesAction(then))
            else
                Ask(f).group("Take as a", "Trophy".hh)
                    .each(l)(e => ClashTakeOneAction(f, lane, e, n, then).as(Agent.of(e)))

        case ClashTakeOneAction(f, lane, e, n, then) =>
            Influence(lane).$.ofc(e).starting.foreach { u =>
                u --> f.trophies

                f.log("took", u, "as a", "Trophy".hh)
            }

            ClashTakeAction(f, lane, n - 1, then)

        // MOB CAPTAIN: a Clash before a Rival secures a card with the holder's agents
        case SecureAction(f, x, n, None, then) if factions.but(f).exists(h => Reach.can(h, MobCaptain) && Influence(n).$.ofc(h).any) =>
            val h = factions.but(f).%(h => Reach.can(h, MobCaptain) && Influence(n).$.ofc(h).any).first

            Ask(h).group(MobCaptain, f, "secures", Market(n).$)
                .add(MobCaptainAction(h, f, x, n, then).as("Clash".hh, "against", f))
                .skip(SecureAction(f, x, n, |(MobCaptain), then))

        case MobCaptainAction(h, f, x, n, then) =>
            h.log("clashed with", f, "with", MobCaptain)

            val k = 1 + Influence(n).$.ofc(h).num + Influence(n).$.ofc(f).num

            Roll[$[BattleResult]](k.times(Skirmish.die), r => ClashRolledAction(h, n, $(f), r, MobCaptainCheckAction(f, x, n, then)))

        case MobCaptainCheckAction(f, x, n, then) =>
            val own = Influence(n).$.ofc(f).num

            if (factions.but(f).forall(e => Influence(n).$.ofc(e).num < own))
                SecureAction(f, x, n, |(MobCaptain), then)
            else {
                f.pay(x)

                f.log("no longer had the most agents and did not secure", Market(n).$)

                then
            }

        // VIOLENT RHETORIC
        case CourtCrisesPerformAction(cluster, symbol, lane, skip, main, v @ VoxCard(_, ViolentRhetoric), then) =>
            val next = CourtCrisesContinueAction(cluster, symbol, lane, skip + 1, then)

            log(SingleLine)

            log("Crisis", v)

            val f = factions.first

            if (game.ambitionable.any)
                DeclareAmbitionMainAction(f, |(ViolentRhetoric), game.ambitions.%(a => a == Warlord || a == Tyrant), game.ambitionable.last, false, false, $(SkipAction(next)), next)
            else
                Then(next)

        case GainCourtCardAction(f, v @ VoxCard(_, ViolentRhetoric), lane, main, then) =>
            val next = ShuffleCourtCardAction(v, then)

            val weapon = (c : CourtCard) => c.as[GuildCard].?(_.suit == Weapon)

            Ask(f).group(v)
                .some(f.rivals)(e => e.loyal.$.of[GuildCard].%(weapon).%!(e.secured.has)./(c => RhetoricWeaponAction(f, c, |(e), next).as("Steal", c, "from", e)))
                .each(game.discourt.$.of[GuildCard].%(weapon))(c => RhetoricWeaponAction(f, c, None, next).as("Take", c, "from the discard pile"))
                .each(game.court.$.of[GuildCard].%(weapon))(c => RhetoricWeaponAction(f, c, None, ShuffleCourtDeckAction(next)).as("Take", c, "from the court deck"))
                .skip(next)

        case RhetoricWeaponAction(f, c, Some(e), then) =>
            StealGuildCardAction(f, e, c, then)

        case RhetoricWeaponAction(f, c, None, then) =>
            (c : CourtCard) --> f.loyal

            f.log("took", c)

            f.recalculateSlots()

            then

        case FateFailAction(f, `fate`, 2, then) =>
            FateDeck(fate).%(_.as[GuildCard]./(_.effect).exists(e => e == UnderworldGoons || e == MercenaryOutfit || e == DataEater)).foreach { c =>
                (c : CourtCard) --> game.court

                f.log("added", c, "to the court deck")
            }

            FateDeck(fate).%(_.as[VoxCard]./(_.effect).has(ViolentRhetoric)).foreach { c =>
                (c : CourtCard) --> CourtScrap

                f.log("scrapped", c)
            }

            ShuffleCourtDeckAction(then)

        case FateDoneAction(f, `fate`, 2, then) =>
            FateDeck(fate).%(_.as[GuildCard]./(_.effect).exists(e => e == UnderworldGoons || e == MercenaryOutfit || e == DataEater)).foreach { c =>
                (c : CourtCard) --> game.court

                f.log("added", c, "to the court deck")
            }

            FateDeck(fate).%(_.as[VoxCard]./(_.effect).has(ViolentRhetoric)).foreach { c =>
                (c : CourtCard) --> game.court

                f.log("added", c, "to the court deck")
            }

            ShuffleCourtDeckAction(then)

        // the objective, as Warlord and Tyrant are scored
        case CleanUpChapterAction(then) if game.bossCleaned != game.act * 100 + game.chapter && factions.exists(_.objective.has(DestabilizeTheCourt)) =>
            game.bossCleaned = game.act * 100 + game.chapter

            factions.%(_.objective.has(DestabilizeTheCourt)).foreach { f =>
                if (game.declared.contains(Warlord)) {
                    val n = Bosses.trophyAgents(f) * game.winners.get(Warlord).has(f).?(2).|(1)

                    if (n > 0)
                        f.advance(n, $("for agents as", "Trophies".hh))
                }

                if (game.declared.contains(Tyrant)) {
                    val n = Bosses.weapons(f) * game.winners.get(Tyrant).has(f).?(2).|(1)

                    if (n > 0)
                        f.advance(n, $("for", Weapon, "icons"))
                }
            }

            Then(CleanUpChapterAction(then))

        // BOSS III
        case FateInitAction(f, `fate`, 3, then) =>
            f.objective = |(DominateTheReach)

            f.progress = 0

            game.laws :+= MightyDoWhatTheyWill

            log("Added", MightyDoWhatTheyWill)

            Then(then)

        case CheckGrandAmbitionsAction(f, then) if f.fates.has(fate) && f.objective.has(DominateTheReach) =>
            if (f.rivals.forall(e => Bosses.trophyAgents(e) < Bosses.trophyAgents(f))) {
                f.grand += 1

                f.log("fulfilled a grand ambition with the most agents as", "Trophies".hh)
            }

            if (f.rivals.forall(e => Bosses.weapons(e) < Bosses.weapons(f))) {
                f.grand += 1

                f.log("fulfilled a grand ambition with the most", Weapon, "icons")
            }

            then

        // ...
        case _ => UnknownContinue
    }
}
