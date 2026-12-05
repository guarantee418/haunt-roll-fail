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


// The Radical, from the Blighted Reach "New Campaign" kit (a playtest prototype): Acts I to III.
// Its Cadres are Free pieces (Figure(Free, Cadre, n), n the place of its suit in Resources.all), harmed like buildings
// and Tough, as the Survivalist's Bunkers are (game-battle.scala).
case object Radical extends Fate("Radical", "fate-ra", 1) {
    override def expansion : FateExpansion = RadicalExpansion
}

case object Cadre extends Piece

case object FormTheVanguard extends Objective("ra01b", "Form the Militant Vanguard")
case object StokeDiscontent extends Objective("ra11b", "Stoke Discontent")
case object EnsureFreestateHegemony extends Objective("ra18b", "Ensure Freestate Hegemony")

case object FreeCadres extends Law("ra02", "Free Cadres")
case object CadreFighters extends GuildEffect("Freedom Fighters", Material, 999)
case object Solidarity extends Lore("ra04", "Solidarity")
case object RadicalRevolt extends VoxEffect("Free States Revolt")
case object RadicalTaxRiots extends VoxEffect("Tax Riots")
case object RadicalStarportStrikes extends VoxEffect("Starport Strikes")

case object CouncilSympathizer extends GuildEffect("Council Sympathizer", Relic, 999)
case object GrowingDiscontent extends Law("ra13", "Growing Discontent")
case object GuildRevanchism extends Law("ra14", "Guild Revanchism")
case object AcePilots extends GuildEffect("Ace Pilots", Fuel, 2)
case object RepairCrew extends GuildEffect("Repair Crew", Material, 2)

case object CallTheCongress extends Edict("ra19", "Call the Congress", "95")
case object FreestateCongress extends VoxEffect("Freestate Congress")
case object ReachCongress extends Lore("ra21", "Reach Congress")
case object FreestateAmbitions extends Law("ra22", "Freestate Ambitions")

case object RadicalBattleHook extends Effect
case object SolidarityHook extends Effect
case object ReachCongressHook extends Effect
case object AcePilotsHook extends Effect
case object RepairCrewHook extends Effect

// resources spent and discarded under Growing Discontent
case object DiscontentSlot extends ResourceSlot with Elementary {
    def elem = "Growing Discontent".styled(styles.titleW)
}

// Freestate Ambitions: resources on an ambition box
case class FreestateBox(a : Ambition) extends ResourceSlot with Elementary {
    override def canHold(t : ResourceLike)(implicit game : Game) = a @@ {
        case Tycoon => t.is(Material) || t.is(Fuel)
        case Keeper => t.is(Relic)
        case Empath => t.is(Psionic)
        case _ => true
    }
    def elem = a.elem
}


case class ArmMainAction(self : Faction, cost : Cost, then : ForcedAction) extends ForcedAction with Soft
case class ArmAction(self : Faction, cost : Cost, u : Figure, then : ForcedAction) extends ForcedAction
case class StrikeMainAction(self : Faction, cost : Cost, then : ForcedAction) extends ForcedAction with Soft
case class StrikeAction(self : Faction, cost : Cost, s : System, u : Figure, e : Color, then : ForcedAction) extends ForcedAction
case class StrikeRolledAction(self : Faction, s : System, e : Color, rolled : Rolled, then : ForcedAction) extends RolledAction[$[BattleResult]]
case class StrikeDoneAction(self : Faction, s : System, e : Color, before : Int, then : ForcedAction) extends ForcedAction
case class RallyMainAction(self : Faction, cost : Cost, then : ForcedAction) extends ForcedAction with Soft
case class RallyAction(self : Faction, cost : Cost, u : Figure, s : System, then : ForcedAction) extends ForcedAction
case class RadicalBattleCountAction(self : Faction, s : System, before : Int, then : ForcedAction) extends ForcedAction
case class AttachRevoltAction(self : Faction, v : VoxCard, then : ForcedAction) extends ForcedAction
case class RevoltReplaceAction(self : Faction, s : System, u : Figure, then : ForcedAction) extends ForcedAction
case class RevoltDamageAction(self : Faction, then : ForcedAction) extends ForcedAction
case class RevoltSecuredAction(self : Faction, then : ForcedAction) extends ForcedAction
case class RevoltFreeAction(self : Faction, s : System, u : Figure, then : ForcedAction) extends ForcedAction
case class TuckCrisisVoxAction(v : VoxCard, lane : Int, then : ForcedAction) extends ForcedAction
case class TuckVoxAction(self : Faction, v : VoxCard, then : ForcedAction) extends ForcedAction
case class RiotsCourtAction(self : Faction, c : CourtCard, then : ForcedAction) extends ForcedAction
case class StrikesSecuredAction(self : Faction, then : ForcedAction) extends ForcedAction
case class AcePilotsAction(self : Faction, s : System, t : System, n : Int, then : ForcedAction) extends ForcedAction
case class RepairCrewAction(self : Faction, s : System, then : ForcedAction) extends ForcedAction
case class RadicalCleanUpAction(then : ForcedAction) extends ForcedAction
case class DiscontentFreeMainAction(self : Faction, l : $[Resource], then : ForcedAction) extends ForcedAction
case class DiscontentFreeAction(self : Faction, l : $[Resource], s : System, u : Figure, then : ForcedAction) extends ForcedAction
case class CongressAttachAction(self : Faction, v : VoxCard, then : ForcedAction) extends ForcedAction
case class CongressPlaceAction(self : Faction, l : $[Resource], gain : Boolean, then : ForcedAction) extends ForcedAction
case class CongressBoxAction(self : Faction, l : $[Resource], gain : Boolean, a : |[Ambition], then : ForcedAction) extends ForcedAction
case class ReachCongressAction(self : Faction, a : Ambition, x : ResourceLike, then : ForcedAction) extends ForcedAction
case class BoxReturnAction(self : Faction, l : $[Ambition], then : ForcedAction) extends ForcedAction
case class BoxReturnOneAction(self : Faction, l : $[Ambition], x : ResourceLike, then : ForcedAction) extends ForcedAction


object Radicals {
    val boxes = $[Ambition](Tycoon, Tyrant, Warlord, Keeper, Empath)

    def suit(u : Figure) : Resource = Resources.all(u.index - 1)

    def cadres(implicit game : Game) = systems./~(s => Free.at(s).%(_.piece == Cadre))

    def holder(implicit game : Game) = factions.%(_.hasLore(Solidarity)).single

    def revolt(implicit game : Game) = game.expansions.has(Radical.expansion).??(FateDeck(Radical).$.of[VoxCard].%(_.effect == RadicalRevolt))

    def congress(implicit game : Game) = game.expansions.has(Radical.expansion).??(FateDeck(Radical).$.of[VoxCard].%(_.effect == FreestateCongress))

    def discontent(implicit game : Game) = game.laws.has(GrowingDiscontent)

    def taxRiots(implicit game : Game) = Reach.inCourt(TaxRiots) || Reach.inCourt(RadicalTaxRiots)

    def starportStrikes(implicit game : Game) = Reach.inCourt(StarportStrikes) || Reach.inCourt(RadicalStarportStrikes)

    // dice for a Strike: one, and one for each icon of the Cadre's suit the Radical has
    def strikeDice(f : Faction, u : Figure)(implicit game : Game) = min(6, 1 + f.countableResources(suit(u)) + f.loyal.of[GuildCard].count(_.suit == suit(u)))

    // a token put back into the supply by the Radical's own rules isn't spent or discarded
    def toSupply(x : ResourceLike)(implicit game : Game) {
        x.as[ResourceToken].foreach { t =>
            t --> Supply(t.resource)

            game.discontentSeen :+= t
        }
    }

    def regentShips(f : Faction, s : System)(implicit game : Game) =
        Empire.at(s).ships.num + f.rivals.%(_.regent)./(_.at(s).ships.num).sum

    // the value a Freestate Ambitions box competes with, if it holds any resources
    def phantom(a : Ambition)(implicit game : Game) : |[Int] =
        (game.laws.has(FreestateAmbitions) && game.resources.has(FreestateBox(a))).??(|(FreestateBox(a).$.num).%(_ > 0))

    // watched from Game.loggedPerform, after each action
    def watch(action : Action)(implicit game : Game) {
        if (game.expansions.has(Radical.expansion).not || factions.exists(f => game.states.contains(f).not))
            return

        val radical = factions.%(_.objective.has(FormTheVanguard)).single

        if (radical.any) {
            val n = systems./(Free.at(_).cities.num).sum

            if (game.radicalFree >= 0 && n > game.radicalFree) {
                val placed = n - game.radicalFree

                val own = action @@ {
                    case FreeCityAction(f, _, _, _) => radical.has(f)
                    case DiscontentFreeAction(f, _, _, _, _) => radical.has(f)
                    case _ => false
                }

                radical.get.advance(placed * (2 + own.??(2)), $("for", placed.hlb, "Free", "City".s(placed).hl, "placed"))
            }

            game.radicalFree = n
        }
        else
            game.radicalFree = -1

        if (discontent) {
            val seen = game.discontentSeen.toSet

            Resources.all.foreach { r =>
                Supply(r).$.%!(seen.contains).foreach { x =>
                    x --> DiscontentSlot
                }
            }

            game.discontentSeen = Resources.all./~(r => Supply(r).$) ++ DiscontentSlot.$
        }
    }

    def repairAlt(f : Faction, x : Cost, guilds : Boolean, then : ForcedAction)(implicit builder : ActionCollector, group : Elem, game : Game) {
        if (guilds && Reach.can(f, CadreFighters))
            + ArmMainAction(f, x, then).as("Arm".styled(f), x)(group).!(cadres.%(Free.damaged.has).none, "no damaged Cadres")
    }

    def battleAlt(f : Faction, x : Cost, guilds : Boolean, then : ForcedAction)(implicit builder : ActionCollector, group : Elem, game : Game) {
        if (guilds && Reach.can(f, CadreFighters))
            + StrikeMainAction(f, x, then).as("Strike".styled(f), x)(group).!(targets(f).none, "no targets")
    }

    def influenceAlt(f : Faction, x : Cost, guilds : Boolean, then : ForcedAction)(implicit builder : ActionCollector, group : Elem, game : Game) {
        if (f.hasLore(Solidarity))
            + RallyMainAction(f, x, then).as("Rally".styled(f), x)(group).!(rallies.none, "no Cadres")
    }

    def targets(f : Faction)(implicit game : Game) : $[(System, Figure, Color)] =
        cadres.%!(Free.damaged.has)./~(u => u.system.use(s => (Empire +: f.rivals :+ Blights).%(_.at(s).use(l => l.ships.any || l.blights.any))./(e => (s, u, e))))

    def rallies(implicit game : Game) : $[(Figure, System)] =
        (Free.reserve.$.%(_.piece == Cadre) ++ cadres)./~(u => systems.%!(_.gate).%(s => game.resources(s).has(suit(u))).%(s => u.region != s)./(s => (u, s)))

    // the Imperial action of the Govern the Imperial Reach edict: Council Sympathizer
    def imperialAction(policy : Edict)(implicit game : Game) {
        factions.%(_.hasGuild(CouncilSympathizer)).foreach { f =>
            if (policy.priority == "03-peace") {
                f.spendable.resources.lefts.%(_.is(Psionic)).starting.foreach { x =>
                    toSupply(x)

                    f.log("returned", x, "due to", CouncilSympathizer)
                }
            }
            else
                f.gain(Psionic, $("with", CouncilSympathizer))
        }
    }
}


object RadicalExpansion extends FateExpansion(Radical) {
    val deck = $(
        GuildCard("ra03", CadreFighters),
        Solidarity,
        VoxCard("ra05", RadicalRevolt),
        VoxCard("ra07", RadicalTaxRiots),
        VoxCard("ra08", RadicalStarportStrikes),
        GuildCard("ra09", MaterialSmuggler),
        GuildCard("ra10", FuelSmuggler),
        GuildCard("ra12", CouncilSympathizer),
        GuildCard("ra16", AcePilots),
        GuildCard("ra17", RepairCrew),
        VoxCard("ra20", FreestateCongress),
        ReachCongress,
    )

    def guild(e : GuildEffect)(implicit game : Game) = FateDeck(fate).$.of[GuildCard].%(_.effect == e)

    def vox(e : VoxEffect)(implicit game : Game) = FateDeck(fate).$.of[VoxCard].%(_.effect == e)

    def perform(action : Action, soft : Void)(implicit game : Game) = action @@ {
        // RADICAL I
        case FateInitAction(f, `fate`, 1, then) =>
            f.objective = |(FormTheVanguard)

            f.progress = game.factions.num @@ {
                case 2 => 22
                case 3 => 20
                case _ => 18
            }

            f.log("objective was set to", f.progress.hlb)

            game.laws :+= FreeCadres

            log("Added", FreeCadres)

            FateDeck(fate).%(_.as[GuildCard]./(_.effect).has(CadreFighters)) --> f.loyal

            f.log("took", f.loyal.last)

            FateDeck(fate) --> Solidarity --> f.lores

            f.log("got", f.lores.last, "and tucked", vox(RadicalRevolt).first, "under it")

            (game.court.$ ++ game.discourt.$).of[VoxCard].%(_.effect == FreeStatesRevolt).foreach { v =>
                (v : CourtCard) --> CourtScrap

                log(v, "was scrapped")
            }

            game.radicalFree = systems./(Free.at(_).cities.num).sum

            f.recalculateSlots()

            ShuffleCourtDeckAction(then)

        // FREEDOM FIGHTERS: Arm
        case ArmMainAction(f, x, then) =>
            Ask(f).group(CadreFighters, "repairs", x)
                .each(Radicals.cadres.%(Free.damaged.has))(u => ArmAction(f, x, u, then).as(u, "in", u.system))
                .cancel

        case ArmAction(f, x, u, then) =>
            f.pay(x)

            Free.damaged :-= u

            f.log("repaired", u, "in", u.system, x, "with", CadreFighters)

            then

        // FREEDOM FIGHTERS: Strike
        case StrikeMainAction(f, x, then) =>
            Ask(f).group(CadreFighters, "strikes", x)
                .each(Radicals.targets(f)) { case (s, u, e) =>
                    StrikeAction(f, x, s, u, e, then).as(e, "in", s, "with", Radicals.strikeDice(f, u).times(Image("skirmish-die", styles.inlineToken)))
                }
                .cancel

        case StrikeAction(f, x, s, u, e, then) =>
            f.pay(x)

            f.log("struck", e, "in", s, "with", u, x)

            val before = e.as[Faction].?(_.rivals.has(f)).??(e.at(s).ships.num)

            Roll[$[BattleResult]](Radicals.strikeDice(f, u).times(Skirmish.die), l => StrikeRolledAction(f, s, e, l, StrikeDoneAction(f, s, e, before, then)))

        case StrikeRolledAction(f, s, e, l, then) =>
            f.log("rolled", l./(x => Image("skirmish-die-" + (Skirmish.die.values.indexed.%(_ == x).indices.shuffle(0) + 1), styles.token)))

            AssignHitsAction(f, s, f, e, e.at(s), l.flatten.count(HitShip), 0, 0, |(CadreFighters), $, then)

        case StrikeDoneAction(f, s, e, before, then) =>
            val n = before - e.at(s).ships.num

            if (n > 0 && f.objective.has(FormTheVanguard))
                f.advance(2 * n, $("for Rival", "Ship".s(n).hl, "destroyed by a", "Cadre".hh))

            AdjustResourcesAction(then)

        // without a Cadre: Regent and Imperial ships destroyed
        case BattleStartAction(f, s, allies, e, used, then) if f.objective.has(FormTheVanguard) && used.has(RadicalBattleHook).not =>
            BattleStartAction(f, s, allies, e, used :+ RadicalBattleHook, RadicalBattleCountAction(f, s, Radicals.regentShips(f, s), then))

        case RadicalBattleCountAction(f, s, before, then) =>
            val n = before - Radicals.regentShips(f, s)

            if (n > 0)
                f.advance(n, $("for Regent and Imperial", "Ship".s(n).hl, "destroyed"))

            then

        // SOLIDARITY: Rally
        case RallyMainAction(f, x, then) =>
            Ask(f).group(Solidarity, "rallies", x)
                .each(Radicals.rallies) { case (u, s) => RallyAction(f, x, u, s, then).as(u, "to", s) }
                .cancel

        case RallyAction(f, x, u, s, then) =>
            f.pay(x)

            u --> s

            if (Free.damaged.has(u).not)
                Free.damaged :+= u

            f.log("rallied", u, "to", s, x)

            then

        // SOLIDARITY: declaring an ambition
        case AmbitionDeclaredAction(f, a, used, then) if used.has(SolidarityHook).not && f.hasLore(Solidarity) && Radicals.revolt.any =>
            val next = AmbitionDeclaredAction(f, a, used :+ SolidarityHook, then)

            Ask(f).group(Solidarity)
                .each(Radicals.revolt)(v => AttachRevoltAction(f, v, next).as("Attach", v, "to the", "Imperial Council".hh))
                .skip(next)

        // REACH CONGRESS: declaring an ambition the Radical is winning
        case AmbitionDeclaredAction(f, a, used, then) if used.has(ReachCongressHook).not && f.hasLore(ReachCongress) && Radicals.boxes.has(a) && game.resources.has(FreestateBox(a)) &&
            f.ambitionValue(a) > f.rivals./(_.ambitionValue(a)).max && f.spendable.resources.lefts.exists(x => FreestateBox(a).canHold(x)) =>
            val next = AmbitionDeclaredAction(f, a, used :+ ReachCongressHook, then)

            Ask(f).group(ReachCongress, "place on", a)
                .each(f.spendable.resources.lefts.%(x => FreestateBox(a).canHold(x)))(x => ReachCongressAction(f, a, x, AmbitionDeclaredAction(f, a, used, then)).as(x))
                .done(next)

        case ReachCongressAction(f, a, x, then) =>
            x --> FreestateBox(a)

            f.log("placed", x, "on", a, "with", ReachCongress)

            AdjustResourcesAction(then)

        case AttachRevoltAction(f, v, then) =>
            FateDeck(fate) --> v --> game.council

            f.log("attached", v, "to the", "Imperial Council".hh)

            if (game.council.has(ImperialCouncilDecided)) {
                game.council --> ImperialCouncilDecided --> game.sidedeck

                game.sidedeck --> ImperialCouncilInSession --> game.council

                game.council.$.dropLast --> game.council

                log("Council went in session")
            }

            then

        // FREE STATES REVOLT (the Radical's)
        case CourtCrisesPerformAction(cluster, symbol, lane, skip, main, v @ VoxCard(_, RadicalRevolt), then) =>
            val next : ForcedAction = TuckCrisisVoxAction(v, lane, CourtCrisesContinueAction(cluster, symbol, lane, skip + main.??(1), then))

            log(SingleLine)

            log("Crises", v)

            Radicals.holder./ { f =>
                Ask(f).group(v)
                    .some(systems)(s => f.rivals.%(_.regent)./~(_.at(s).cities)./(u => RevoltReplaceAction(f, s, u, next).as("Free", u, "in", s)))
                    .add(RevoltDamageAction(f, next).as("Damage each", "Imperial".styled(Empire), "ship at a", "Free".hh, "piece"))
                    .needOk
            }.|(Then(next))

        case RevoltReplaceAction(f, s, u, then) =>
            FreeCityAction(f, s, u, then)

        case RevoltDamageAction(f, then) =>
            systems.%(s => Free.at(s).any).foreach { s =>
                Empire.at(s).ships.foreach { u =>
                    if (Empire.damaged.has(u)) {
                        Empire.damaged :-= u

                        u --> Empire.reserve

                        f.log("destroyed", u, "in", s)
                    }
                    else {
                        Empire.damaged :+= u

                        f.log("damaged", u, "in", s)
                    }
                }
            }

            then

        case GainCourtCardAction(f, v @ VoxCard(_, RadicalRevolt), lane, main, then) =>
            RevoltSecuredAction(f, TuckVoxAction(f, v, then))

        case RevoltSecuredAction(f, then) =>
            Ask(f).group(RadicalRevolt, "frees a", "City".hl, "for its resources")
                .some(systems.%(f.rules))(s => factions./~(_.at(s).cities)./(u => RevoltFreeAction(f, s, u, RevoltSecuredAction(f, then)).as(u, "in", s)))
                .done(then)

        case RevoltFreeAction(f, s, u, then) =>
            game.resources(s).foreach { r =>
                f.gain(r, $("from", RadicalRevolt))
            }

            FreeCityAction(f, s, u, then)

        case TuckCrisisVoxAction(v, lane, then) =>
            (v : CourtCard) --> FateDeck(fate)

            log(v, "was tucked back")

            if (Market(lane).none) {
                game.court.starting.$ --> Market(lane)

                log(Market(lane).$, "was drawn instead")

                ReturnAgentsCourtCardAction(lane, then)
            }
            else
                then

        case TuckVoxAction(f, v, then) =>
            (v : CourtCard) --> FateDeck(fate)

            f.recalculateSlots()

            f.log("tucked back", v)

            then

        // TAX RIOTS AND STARPORT STRIKES (the Radical's)
        case CourtCrisesPerformAction(cluster, symbol, lane, skip, main, v @ VoxCard(_, RadicalTaxRiots | RadicalStarportStrikes), then) =>
            log(SingleLine)

            log("Crises", v)

            val piece = (v.effect == RadicalTaxRiots).?(City).|(Starport)

            factions.%(_.hasLore(Solidarity).not).foreach { e =>
                systems.%(s => Free.at(s).exists(_.piece == Cadre)).foreach { s =>
                    e.at(s).%(_.piece == piece).foreach { u =>
                        if (e.damaged.has(u)) {
                            e.damaged :-= u

                            u --> e.reserve

                            e.log("had", u, "destroyed in", s)
                        }
                        else {
                            e.damaged :+= u

                            e.log("had", u, "damaged in", s)
                        }
                    }
                }

                e.recalculateSlots()
            }

            AdjustResourcesAction(CourtCrisesContinueAction(cluster, symbol, lane, skip + 1, then))

        case GainCourtCardAction(f, v @ VoxCard(_, RadicalTaxRiots), lane, main, then) =>
            val l = systems./~(s => f.at(s).cities)

            Ask(f).group(v)
                .add(TaxAllAction(f, l, BuryVoxCardAction(f, v, then)).as("Tax all", l.num.hlb, "Loyal cities").!(l.none))
                .skip(BuryVoxCardAction(f, v, then))

        case GainCourtCardAction(f, v @ VoxCard(_, RadicalStarportStrikes), lane, main, then) =>
            StrikesSecuredAction(f, BuryVoxCardAction(f, v, then))

        case StrikesSecuredAction(f, then) =>
            systems.foreach { s =>
                if (f.at(s).starports.any) {
                    val l = f.at(s).ships.%(f.damaged.has)

                    if (l.any) {
                        f.damaged = f.damaged.diff(l)

                        f.log("repaired", l.comma, "in", s, "with", RadicalStarportStrikes)
                    }
                }

                f.rivals.foreach { e =>
                    if (e.at(s).starports.any) {
                        val l = e.at(s).ships.%!(e.damaged.has)

                        if (l.any) {
                            e.damaged ++= l

                            f.log("damaged", l.comma, "in", s, "with", RadicalStarportStrikes)
                        }
                    }
                }
            }

            then

        case FateFailAction(f, `fate`, 1, then) =>
            (guild(MaterialSmuggler) ++ guild(FuelSmuggler)).foreach { c =>
                (c : CourtCard) --> game.court

                f.log("added", c, "to the court deck")
            }

            (vox(RadicalTaxRiots) ++ vox(RadicalStarportStrikes)).foreach { c =>
                (c : CourtCard) --> CourtScrap

                f.log("scrapped", c)
            }

            Radicals.cadres.%(Free.damaged.has).foreach { u =>
                Free.damaged :-= u

                u --> Free.reserve

                f.log("destroyed", u)
            }

            ShuffleCourtDeckAction(then)

        case FateDoneAction(f, `fate`, 1, then) =>
            (guild(MaterialSmuggler) ++ guild(FuelSmuggler)).foreach { c =>
                (c : CourtCard) --> game.court

                f.log("added", c, "to the court deck")
            }

            val l = Radicals.cadres.%(Free.damaged.has)

            if (l.any) {
                Free.damaged = Free.damaged.diff(l)

                f.log("repaired", l.comma)
            }

            Ask(f).group("Add to the court deck")
                .each(vox(RadicalTaxRiots) ++ vox(RadicalStarportStrikes))(c => RiotsCourtAction(f, c, ShuffleCourtDeckAction(then)).as(c))
                .bailout(ShuffleCourtDeckAction(then).as("Skip"))

        case RiotsCourtAction(f, c, then) =>
            (c : CourtCard) --> game.court

            f.log("added", c, "to the court deck")

            (vox(RadicalTaxRiots) ++ vox(RadicalStarportStrikes)).foreach { c =>
                game.radicalReserved = |(c)

                f.log("kept", c, "for the next act")
            }

            then

        // RADICAL II
        case FateInitAction(f, `fate`, 2, then) =>
            f.objective = |(StokeDiscontent)

            f.progress = 25

            f.log("objective was set to", f.progress.hlb)

            game.laws :+= GrowingDiscontent

            log("Added", GrowingDiscontent)

            game.laws :+= GuildRevanchism

            log("Added", GuildRevanchism)

            game.discontentSeen = Resources.all./~(r => Supply(r).$)

            FateDeck(fate).%(_.as[GuildCard]./(_.effect).has(CouncilSympathizer)) --> f.loyal

            f.log("took", f.loyal.last)

            f.recalculateSlots()

            Then(then)

        case FateFailAction(f, `fate`, 2, then) =>
            (guild(AcePilots) ++ guild(RepairCrew)).foreach { c =>
                (c : CourtCard) --> game.court

                f.log("added", c, "to the court deck")
            }

            game.radicalReserved.foreach { c =>
                if (FateDeck(fate).$.has(c)) {
                    FateDeck(fate) --> c --> CourtScrap

                    f.log("scrapped", c)
                }
            }

            game.radicalReserved = None

            ShuffleCourtDeckAction(then)

        case FateDoneAction(f, `fate`, 2, then) =>
            (guild(AcePilots) ++ guild(RepairCrew)).foreach { c =>
                (c : CourtCard) --> game.court

                f.log("added", c, "to the court deck")
            }

            game.radicalReserved.foreach { c =>
                if (FateDeck(fate).$.has(c)) {
                    FateDeck(fate) --> c --> game.court

                    f.log("added", c, "to the court deck")
                }
            }

            game.radicalReserved = None

            ShuffleCourtDeckAction(then)

        // GUILD CARDS: Ace Pilots and Repair Crew, after attacking
        case PostBattleAction(f, s, e, used, then) if used.has(AcePilotsHook).not && Reach.can(f, AcePilots) && f.at(s).ships.fresh.any =>
            val next = PostBattleAction(f, s, e, used :+ AcePilotsHook, then)
            val n = f.at(s).ships.fresh.num

            Ask(f).group(AcePilots, "move fresh ships from", s)
                .some(game.connected(s))(t => 1.to(n).$./(k => AcePilotsAction(f, s, t, k, next).as(k.hlb, "to", t)))
                .skip(next)

        case AcePilotsAction(f, s, t, n, then) =>
            val l = f.at(s).ships.fresh.take(n)

            l.foreach(_ --> t)

            f.log("moved", l.comma, "from", s, "to", t, "with", AcePilots)

            then

        case PostBattleAction(f, s, e, used, then) if used.has(RepairCrewHook).not && Reach.can(f, RepairCrew) && f.at(s).ships.%(f.damaged.has).any =>
            val next = PostBattleAction(f, s, e, used :+ RepairCrewHook, then)

            Ask(f).group(RepairCrew)
                .add(RepairCrewAction(f, s, next).as("Discard to repair", f.at(s).ships.%(f.damaged.has).num.hlb, "ships in", s))
                .skip(next)

        case RepairCrewAction(f, s, then) =>
            Reach.guildCard(f, RepairCrew).foreach { c =>
                f.loyal --> c --> game.discourt

                f.log("discarded", c)
            }

            val l = f.at(s).ships.%(f.damaged.has)

            f.damaged = f.damaged.diff(l)

            f.log("repaired", l.comma, "in", s, "with", RepairCrew)

            f.recalculateSlots()

            then

        // GROWING DISCONTENT: taxing or raiding Free cities takes from it when the supply is out
        case TaxAction(f, x, effect, s, c, loyal, then) if Radicals.discontent && c.exists(_.faction == Free) && game.resources(s).exists(r => Supply(r).none && DiscontentSlot.$.exists(_.is(r))) =>
            game.resources(s).distinct.foreach { r =>
                if (Supply(r).none)
                    DiscontentSlot.$.%(_.is(r)).starting.foreach(Radicals.toSupply)
            }

            TryAgain

        case BattleRaidAction(f, s, Free, raid, used, then) if Radicals.discontent && game.resources(s).exists(r => Supply(r).none && DiscontentSlot.$.exists(_.is(r))) =>
            game.resources(s).distinct.foreach { r =>
                if (Supply(r).none)
                    DiscontentSlot.$.%(_.is(r)).starting.foreach(Radicals.toSupply)
            }

            TryAgain

        // RADICAL III
        case FateInitAction(f, `fate`, 3, then) =>
            f.objective = |(EnsureFreestateHegemony)

            f.progress = 0

            // what the Intermission put back into the supply went to Growing Discontent: the act starts with it back
            DiscontentSlot.$.some.foreach { l =>
                l.foreach(Radicals.toSupply)

                log(GrowingDiscontent, "returned", l.comma, "to the supply")
            }

            game.laws :+= FreestateAmbitions

            log("Added", FreestateAmbitions)

            game.edicts = (game.edicts :+ CallTheCongress).sortBy(_.priority)

            f.log("added", CallTheCongress, "edict and tucked", vox(FreestateCongress).first, "behind it")

            FateDeck(fate) --> ReachCongress --> f.lores

            f.log("got", f.lores.last)

            Then(then)

        case ResolveEdictAction(priority, then) if priority == CallTheCongress.priority =>
            val next = ResolveNextEdictAction(priority, then)

            (Radicals.holder.$.%(_.objective.has(EnsureFreestateHegemony)) ++ factions.%(_.fates.has(fate))).starting./ { f =>
                Ask(f).group(CallTheCongress)
                    .each(Radicals.congress)(v => CongressAttachAction(f, v, next).as("Attach", v, "to the", "Imperial Council".hh))
                    .skip(next)
            }.|(Then(next))

        case CongressAttachAction(f, v, then) =>
            AttachRevoltAction(f, v, then)

        case CourtCrisesPerformAction(cluster, symbol, lane, skip, main, v @ VoxCard(_, FreestateCongress), then) =>
            val next : ForcedAction = TuckCrisisVoxAction(v, lane, CourtCrisesContinueAction(cluster, symbol, lane, skip + main.??(1), then))

            log(SingleLine)

            log("Crises", v)

            val l = systems.%(s => Free.at(s).exists(_.piece == Cadre))./~(s => Free.at(s).cities./~(_ => game.resources(s).take(1)))

            factions.%(_.fates.has(fate)).starting./(f => CongressPlaceAction(f, l, false, next)).|(next)

        case GainCourtCardAction(f, v @ VoxCard(_, FreestateCongress), lane, main, then) =>
            val l = systems.%(s => Free.at(s).exists(_.piece == Cadre))./~(s => Free.at(s).cities./~(_ => game.resources(s).take(1)))

            CongressPlaceAction(f, l, true, TuckVoxAction(f, v, then))

        case CongressPlaceAction(f, Nil, gain, then) =>
            AdjustResourcesAction(then)

        case CongressPlaceAction(f, r :: rest, gain, then) =>
            if (DiscontentSlot.$.exists(_.is(r)).not)
                Then(CongressPlaceAction(f, rest, gain, then))
            else
                Ask(f).group(FreestateCongress, "places", ResourceRef(r, None))
                    .each(Radicals.boxes.%(a => game.resources.has(FreestateBox(a))).%(a => FreestateBox(a).canHold(r)))(a => CongressBoxAction(f, r :: rest, gain, |(a), then).as("On", a))
                    .useIf(gain)(_.add(CongressBoxAction(f, r :: rest, gain, None, then).as("Gain", ResourceRef(r, None))))
                    .bailout(CongressPlaceAction(f, rest, gain, then).as("Skip"))

        case CongressBoxAction(f, r :: rest, gain, a, then) =>
            DiscontentSlot.$.%(_.is(r)).starting.foreach { x =>
                a./ { a =>
                    x --> FreestateBox(a)

                    f.log("placed", x, "on", a)
                }.|{
                    f.take(x)

                    f.log("gained", x, "from", DiscontentSlot)
                }
            }

            CongressPlaceAction(f, rest, gain, then)

        case CheckGrandAmbitionsAction(f, then) if f.fates.has(fate) && f.objective.has(EnsureFreestateHegemony) =>
            // checked right after the ambitions are scored, before the chapter's cleanup
            if (game.winners.values.$.exists(f.rivals.has).not) {
                f.grand += 1

                f.log("fulfilled a grand ambition with no Rival winning an ambition")
            }

            val empty = Resources.all.count(r => Supply(r).none)

            if (empty >= game.chapter) {
                f.grand += 1

                f.log("fulfilled a grand ambition with", empty.hlb, "empty resource supplies")
            }

            then

        // CLEANUP
        case CleanUpChapterAction(then) if game.radicalCleaned != game.act * 100 + game.chapter && factions.exists(_.fates.has(fate)) =>
            game.radicalCleaned = game.act * 100 + game.chapter

            val f = factions.%(_.fates.has(fate)).first

            if (f.objective.has(StokeDiscontent)) {
                val l = systems.%!(_.gate).%(s => Free.at(s).exists(_.piece == Cadre)).%!(Empire.rules)
                val n = l.num + l./(s => Free.at(s).buildings.num).sum

                if (n > 0)
                    f.advance(n, $("for", "Cadres".hh, "stoking discontent"))

                if (f.regent.not)
                    f.advance(game.chapter, $("openly defying the Empire"))
                else
                if (f.primus)
                    f.advance(game.chapter, $("crumbling the Empire from within"))
            }

            if (f.hasLore(Solidarity) && Radicals.revolt.any && game.winners.values.$.has(f))
                Ask(f).group(Solidarity, "after winning an ambition")
                    .each(Radicals.revolt)(v => AttachRevoltAction(f, v, RadicalCleanUpAction(then)).as("Attach", v, "to the", "Imperial Council".hh))
                    .skip(RadicalCleanUpAction(then))
            else
                Then(RadicalCleanUpAction(then))

        case RadicalCleanUpAction(then) =>
            val f = factions.%(_.fates.has(fate)).first

            val boxes = Radicals.boxes.%(a => game.resources.has(FreestateBox(a))).%(a => FreestateBox(a).any)

            boxes.%(a => game.winners.contains(a)).foreach { a =>
                val l = FreestateBox(a).$

                l.foreach(Radicals.toSupply)

                log(l.comma, "returned from", a)
            }

            BoxReturnAction(f, boxes.%!(a => game.winners.contains(a)), DiscontentFreeMainAction(f, Resources.all.%(r => Supply(r).none), CleanUpChapterAction(then)))

        case BoxReturnAction(f, Nil, then) =>
            Then(then)

        case BoxReturnAction(f, a :: rest, then) =>
            Ask(f).group("Return a resource from", a)
                .each(FreestateBox(a).$)(x => BoxReturnOneAction(f, a :: rest, x, then).as(x))
                .bailout(BoxReturnAction(f, rest, then).as("Skip"))

        case BoxReturnOneAction(f, a :: rest, x, then) =>
            Radicals.toSupply(x)

            f.log("returned", x, "from", a)

            BoxReturnAction(f, rest, then)

        // GROWING DISCONTENT: in cleanup, a Free city for each empty supply, then the resources go back
        case DiscontentFreeMainAction(f, r :: rest, then) if Radicals.discontent =>
            Ask(f).group(GrowingDiscontent, "frees a", "City".hl, "on a", ResourceRef(r, None), "planet")
                .some(systems.%(s => game.resources(s).has(r)))(s => factions./~(_.at(s).cities)./(u => DiscontentFreeAction(f, rest, s, u, then).as(u, "in", s)))
                .skip(DiscontentFreeMainAction(f, rest, then))

        case DiscontentFreeAction(f, rest, s, u, then) =>
            FreeCityAction(f, s, u, DiscontentFreeMainAction(f, rest, then))

        case DiscontentFreeMainAction(f, _, then) =>
            if (Radicals.discontent && DiscontentSlot.any) {
                val l = DiscontentSlot.$

                l.foreach(Radicals.toSupply)

                log(GrowingDiscontent, "returned", l.comma, "to the supply")
            }

            Then(then)

        // ...
        case _ => UnknownContinue
    }
}
