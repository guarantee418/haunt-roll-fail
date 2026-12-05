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


// The Blighted Reach "New Campaign" kit's updated core cards (option UpdatedCampaignCards): the Regent, Outlaw,
// Regent Probate and Senior Regent titles, the Imperial Council's new text, Guild Envoys Convene, the new Govern the
// Imperial Reach edicts (in game-blight.scala, behind game.updated) and the new starting Vox cards. Readings are in
// RULES-CAMPAIGN.md.

case object GuildConspiracy extends VoxEffect("Guild Conspiracy")
case object FreeStatesRevolt extends VoxEffect("Free States Revolt")

case object GuildEnvoysConvene extends Edict("uaid00", "Guild Envoys Convene", "00")

case object OutlawTitle extends Effect with Elementary {
    def elem = "Outlaw".styled(Free)(styles.title)
}

case object RegentProbate extends Effect with Elementary {
    def elem = "Regent Probate".styled(Empire)(styles.title)
}

case object SeniorRegent extends Effect with Elementary {
    def elem = "Senior Regent".styled(Empire)(styles.title)
}

case class OutlawTitleAction(self : Faction, then : ForcedAction) extends ForcedAction
case class OutlawTitleSkipAction(self : Faction, then : ForcedAction) extends ForcedAction
case class BecomeProbateAction(self : Faction, then : ForcedAction) extends ForcedAction
case class MakeProbateAction(self : Faction, e : Faction, then : ForcedAction) extends ForcedAction
case class RegentPetitionAction(self : Faction, then : ForcedAction) extends ForcedAction with Soft
case class RegentConsentAction(self : Faction, e : Faction, then : ForcedAction) extends ForcedAction
case class RegentRefuseAction(self : Faction, e : Faction, then : ForcedAction) extends ForcedAction
case class RegentForceAction(self : Faction, e : Faction, then : ForcedAction) extends ForcedAction
case class RegentConsentAskAction(self : Faction, e : Faction, then : ForcedAction) extends ForcedAction

case class UpdatedCouncilAction(self : Faction) extends ForcedAction
case class UpdatedCouncilFirstAction(self : Faction, then : ForcedAction) extends ForcedAction
case class UpdatedCouncilSummitAction(self : Faction) extends ForcedAction

case class EnvoysDepartAction(then : ForcedAction) extends ForcedAction
case class EnvoysDepartRolledAction(random : Symbol, then : ForcedAction) extends RandomAction[Symbol]
case class EnvoysProtestAction(l : $[Faction], then : ForcedAction) extends ForcedAction

case class FiascoReturnFavorAction(l : $[Faction], then : ForcedAction) extends ForcedAction
case class FiascoFavorReturnedAction(self : Faction, e : Faction, then : ForcedAction) extends ForcedAction
case class FiascoTakeFavorsAction(self : Faction, l : $[Faction], then : ForcedAction) extends ForcedAction
case class FiascoTakeSupplyAction(self : Faction, e : Faction, then : ForcedAction) extends ForcedAction
case class FiascoTakeCourtAction(self : Faction, e : Faction, lane : Int, then : ForcedAction) extends ForcedAction

case class FreeStatesSecuredAction(self : Faction, then : ForcedAction) extends ForcedAction
case class FreeStatesFreeAction(self : Faction, s : System, u : Figure, then : ForcedAction) extends ForcedAction
case class GuildConspiracyAction(v : VoxCard, lane : Int, then : ForcedAction) extends ForcedAction
case class GuildConspiracyTopAction(then : ForcedAction) extends ForcedAction
case class BlightLoomsShipsAction(self : Faction, s : System, then : ForcedAction) extends ForcedAction


object Titles {
    def updated(implicit game : Game) = game.updated

    // a Senior Regent can't be made a Probate or an Outlaw by its Rivals
    def mayProbate(e : Faction)(implicit game : Game) = updated && e.regent && e.senior.not && e.probate.not
    def mayOutlaw(e : Faction)(implicit game : Game) = updated && e.regent && e.senior.not && e.probate

    // the updated Imperial Council in Session: Regents don't capture Regent agents from it, and can't Ransack it
    // the Prime Council lets the Councilor capture; Imperial Surveillance returns Rival Regents' agents from any card
    def returns(f : Faction, u : Figure, lane : Int)(implicit game : Game) =
        (updated && lane == 0 && f.regent && u.faction.as[Faction].?(_.regent) && (game.laws.has(PrimeCouncil) && f.fates.has(Councilor)).not) ||
        (Council.surveillance && f.regent && u.faction.as[Faction].?(e => e.regent && e != f))

    def noRansack(f : Faction, lane : Int)(implicit game : Game) =
        (updated && lane == 0 && game.council.has(ImperialCouncilInSession) && f.regent) ||
        (Council.surveillance && f.regent && Influence(lane).$.exists(u => u.faction.as[Faction].?(e => e.regent && e != f)))

    def court = $(
        VoxCard("ucc01", PopulistDemands),
        VoxCard("ucc02", DiplomaticFiasco),
        VoxCard("ucc03", FreeStatesRevolt),
        VoxCard("ucc04", GuildConspiracy),
        VoxCard("ucc05", BlightLooms),
    )

    // the choices when a Rival Regent can't pay the Imperial Demand
    def unpaid(f : Faction, e : Faction, next : ForcedAction)(implicit game : Game) : $[UserAction] = {
        val l =
            e.pool(Agent).$(CollectFavorAction(f, e, next).as("Collect", "Favor".styled(e), "from", e)(e)) ++
            mayProbate(e).$(MakeProbateAction(f, e, next).as("Make", e, "a", RegentProbate)(e)) ++
            mayOutlaw(e).$(CollectExpelAction(f, e, next).as("Make", e, "an", OutlawTitle)(e))

        l.some.|($(next.as("Forgive", e)(e)))
    }
}


object UpdatedCampaignExpansion extends Expansion {
    def perform(action : Action, soft : Void)(implicit game : Game) = action @@ {
        // TITLES
        case DeclareAmbitionAction(f, a, marker, zero, faithful, then) if game.updated && f.regent && f.outlawTitle.not && f.used.has(OutlawTitle).not =>
            f.used :+= OutlawTitle

            val again = DeclareAmbitionAction(f, a, marker, zero, faithful, then)

            Ask(f).group("Becoming an", OutlawTitle)
                .add(OutlawTitleAction(f, again).as("Place an", OutlawTitle, "title on your played card"))
                .add(OutlawTitleSkipAction(f, again).as("Stay a", "Regent".styled(Empire)))

        case OutlawTitleAction(f, then) =>
            f.outlawTitle = true

            f.log("placed an", OutlawTitle, "title on the played card")

            then

        case OutlawTitleSkipAction(f, then) =>
            then

        case EndRoundAction if game.updated && factions.exists(_.outlawTitle) =>
            val f = factions.%(_.outlawTitle).first

            f.outlawTitle = false

            if (f.senior) {
                f.senior = false

                f.log("scrapped", SeniorRegent)
            }

            f.probate = false

            f.log("took the", OutlawTitle, "title")

            if (f.regent)
                BecomeOutlawAction(f, EndRoundAction)
            else
                EndRoundAction

        case MakeProbateAction(f, e, then) =>
            e.probate = true

            f.log("flipped the title of", e, "to", RegentProbate)

            then

        case BecomeProbateAction(f, then) =>
            f.probate = true

            then

        // a Regent Probate becomes an Imperial Regent at the start of an Act
        case DealFatesAction(then) if game.updated && factions.exists(_.probate) =>
            factions.%(_.probate).foreach { f =>
                f.probate = false

                f.log("flipped", RegentProbate, "to", "Imperial Regent".styled(Empire))
            }

            DealFatesAction(then)

        // SUMMIT
        case CallToOrderAction(f, then) if game.updated =>
            Ask(f).group("Call to Order".hlb)
                .add(ReturnFavorsMainAction(f, then).as("Return Favors").!(f.favors.none))
                .add(PetitionCouncilAction(f, then).as("Petition the Council").!(game.council.has(ImperialCouncilDecided).not))
                .add(RegentPetitionAction(f, then).as("Become a", RegentProbate)
                    .!(f.regent)
                    .!(factions.exists(_.primus).not)
                    .!(f.trophies.$.exists(_.faction == Empire), "Imperial Trophies"))
                .add(ReviveEmpireAction(f, then).as("Revive Empire").!(factions.exists(_.regent)))
                .done(NegotiationsAction(f, then))
                .needOk

        case RegentPetitionAction(f, then) =>
            val e = factions.%(_.primus).only

            val back = CallToOrderAction(f, then)

            if (f.favors.$.ofc(e).any)
                Ask(f).group("Becoming a", RegentProbate)
                    .add(RegentForceAction(f, e, back).as("Return a", "Favor".styled(e), "of", e, "to force consent"))
                    .add(RegentConsentAskAction(f, e, back).as("Ask", e, "for consent"))
                    .cancel
            else
                Then(RegentConsentAskAction(f, e, back))

        case RegentConsentAskAction(f, e, then) =>
            Ask(e).group(f, "asks to become a", RegentProbate)
                .add(RegentConsentAction(e, f, then).as("Consent"))
                .add(RegentRefuseAction(e, f, then).as("Refuse"))

        case RegentForceAction(f, e, then) =>
            f.favors.$.ofc(e).first --> e.reserve

            f.log("returned a", "Favor".styled(e), "of", e, "to force consent")

            RegentConsentAction(e, f, then)

        case RegentConsentAction(e, f, then) =>
            e.log("consented")

            f.probate = true

            f.log("became a", RegentProbate)

            BecomeRegentAction(f, then)

        case RegentRefuseAction(e, f, then) =>
            e.log("refused", f)

            then

        // IMPERIAL COUNCIL DECIDED: First Regent, steal up to the Chapter, then a Summit, then Edicts or Crises
        case ResolveCouncilAction(f) if game.updated =>
            log(DoubleLine)

            log("Resolving", ImperialCouncilDecided)

            if (f.regent || factions.exists(_.regent).not)
                if (f.primus.not)
                    Ask(f).group(ImperialCouncilDecided)
                        .add(UpdatedCouncilFirstAction(f, UpdatedCouncilSummitAction(f)).as("Become the", FirstRegent).!(Council.locked(f), "Policy Agreement"))
                        .skip(UpdatedCouncilSummitAction(f))
                else
                    UpdatedCouncilSummitAction(f)
            else
            if (factions.exists(_.primus))
                Then(CouncilStealMainAction(f, factions.%(_.primus).only, $, UpdatedCouncilSummitAction(f)))
            else
            if (game.laws.has(PrimeCouncil))
                Then(CouncilStealMainAction(f, f, $, UpdatedCouncilSummitAction(f)))
            else
                UpdatedCouncilSummitAction(f)

        case UpdatedCouncilFirstAction(f, then) =>
            factions.foreach { e =>
                e.primus = false
                e.recalculateSlots()
            }

            if (f.regent.not) {
                f.regent = true

                log(Empire, "was revived")
            }

            f.primus = true
            f.recalculateSlots()

            f.log("became the", FirstRegent)

            then

        case CouncilStealMainAction(f, e, l, then) if game.updated && l.num >= game.chapter =>
            CouncilStealLoseAction(f, e, l, then)

        case UpdatedCouncilSummitAction(f) =>
            Ask(f).group(ImperialCouncilDecided)
                .add(StartSummitAction(f, ChooseEventAction(f)).as("Start Summit".hlb))
                .skip(ChooseEventAction(f))

        // GUILD ENVOYS CONVENE
        case ResolveEdictAction(priority, then) if priority == GuildEnvoysConvene.priority =>
            log("Envoys Depart".styled(styles.titleW))

            val next = EnvoysProtestAction(factions, ResolveNextEdictAction(priority, then))

            if (game.eventSymbol.any)
                Then(EnvoysDepartRolledAction(game.eventSymbol.get, next))
            else
                Random[Symbol]($(Arrow, Crescent, Hex), EnvoysDepartRolledAction(_, next))

        case EnvoysDepartRolledAction(symbol, then) =>
            if (game.eventSymbol.none)
                log("Rolled", symbol)

            val l = game.market.%(m => m.$.starting.?(_.is[GuildCard]) && Influence(m.index).none)

            val buried =
                if (symbol == Hex) l.take(1)
                else
                if (symbol == Arrow) l.takeRight(1)
                else
                    l

            buried.foreach { m =>
                val c = m.$.first

                (c : CourtCard) --> game.court

                log(c, "was buried")
            }

            if (buried.none)
                log("No", "Guild Cards".hh, "were buried")

            if (buried.any)
                ReplenishMarketAction(then)
            else
                Then(then)

        case EnvoysProtestAction(Nil, then) =>
            Then(then)

        case EnvoysProtestAction(l, then) =>
            val f = l.first
            val next = EnvoysProtestAction(l.drop(1), then)

            val guilds = f.loyal.of[GuildCard]

            if (guilds.num > f.pooled(Agent) && guilds.exists(_.keys < 999))
                Ask(f).group("Envoys Protest".styled(styles.titleW), "discard a", "Guild Card".hh)
                    .each(guilds.%(_.keys < 999))(c => DiscardGuildCardAction(f, c, next).as("Discard", c))
            else
                Then(next)

        // DIPLOMATIC FIASCO (updated)
        case CourtCrisesPerformAction(cluster, symbol, lane, skip, main, v @ VoxCard("ucc02", _), then) =>
            val next : ForcedAction = BuryCrisisVoxCardAction(v, lane, CourtCrisesContinueAction(cluster, symbol, lane, skip + main.??(1), then))

            log(SingleLine)

            log("Crises", v)

            FiascoReturnFavorAction(factions, next)

        case FiascoReturnFavorAction(Nil, then) =>
            Then(then)

        case FiascoReturnFavorAction(l, then) =>
            val f = l.first
            val next = FiascoReturnFavorAction(l.drop(1), then)

            val owners = f.favors.$./(_.faction).of[Faction].distinct

            if (owners.any)
                Ask(f).group(DiplomaticFiasco, "return a", "Favor".hh)
                    .each(owners)(e => FiascoFavorReturnedAction(f, e, next).as("Favor".styled(e), "of", e))
            else
                Then(next)

        case FiascoFavorReturnedAction(f, e, then) =>
            f.favors.$.ofc(e).first --> e.reserve

            f.log("returned a", "Favor".styled(e), "of", e)

            then

        case GainCourtCardAction(f, v @ VoxCard("ucc02", _), lane, main, then) =>
            FiascoTakeFavorsAction(f, f.rivals, BuryVoxCardAction(f, v, then))

        case FiascoTakeFavorsAction(f, Nil, then) =>
            Then(then)

        case FiascoTakeFavorsAction(f, l, then) =>
            val e = l.first
            val next = FiascoTakeFavorsAction(f, l.drop(1), then)

            val lanes = game.market.%(m => Influence(m.index).$.ofc(e).any)

            if (e.pool(Agent) || lanes.any)
                Ask(f).group(DiplomaticFiasco, "take a", "Favor".styled(e), "of", e)
                    .when(e.pool(Agent))(FiascoTakeSupplyAction(f, e, next).as("From the supply"))
                    .each(lanes)(m => FiascoTakeCourtAction(f, e, m.index, next).as("From", m.$))
                    .skip(next)
            else
                Then(next)

        case FiascoTakeSupplyAction(f, e, then) =>
            e.reserve --> Agent --> f.favors

            f.log("took a", "Favor".styled(e), "of", e, "from the supply")

            then

        case FiascoTakeCourtAction(f, e, lane, then) =>
            Influence(lane).$.ofc(e).first --> f.favors

            f.log("took a", "Favor".styled(e), "of", e, "from", Market(lane).$)

            then

        // FREE STATES REVOLT
        case CourtCrisesPerformAction(cluster, symbol, lane, skip, main, v @ VoxCard(_, FreeStatesRevolt), then) =>
            val next : ForcedAction = BuryCrisisVoxCardAction(v, lane, CourtCrisesContinueAction(cluster, symbol, lane, skip + main.??(1), then))

            log(SingleLine)

            log("Crises", v)

            factions.%(_.primus).single./ { f =>
                val prefix = f.short + "-"

                Ask(f).group(v, "frees a Loyal", "City".hl)
                    .some(systems)(s => f.at(s).cities./(u => FreeCityAction(f, s, u, next).as(City.of(f), Image(prefix + "city" + f.damaged.has(u).??("-damaged"), styles.qbuilding), "in", s)))
                    .bailw(next) {
                        f.log("had no", "Cities".styled(f))
                    } : Continue
            }.|(Then(next))

        case GainCourtCardAction(f, v @ VoxCard(_, FreeStatesRevolt), lane, main, then) =>
            FreeStatesSecuredAction(f, BuryVoxCardAction(f, v, then))

        case FreeStatesSecuredAction(f, then) =>
            val l = systems.%(f.rules)

            Ask(f).group(FreeStatesRevolt, "frees a", "City".hl, "for its resources")
                .some(l)(s => factions./~(_.at(s).cities)./(u => FreeStatesFreeAction(f, s, u, FreeStatesSecuredAction(f, then)).as(u, "in", s)))
                .done(then)

        case FreeStatesFreeAction(f, s, u, then) =>
            game.resources(s).foreach { r =>
                f.gain(r, $("from", FreeStatesRevolt))
            }

            FreeCityAction(f, s, u, then)

        // GUILD CONSPIRACY
        case CourtCrisesPerformAction(cluster, symbol, lane, skip, main, v @ VoxCard(_, GuildConspiracy), then) =>
            log(SingleLine)

            log("Crises", v)

            GuildConspiracyAction(v, lane, CourtCrisesContinueAction(cluster, symbol, lane, skip + main.??(1), then))

        case GuildConspiracyAction(v, lane, then) =>
            (v : CourtCard) --> game.court

            log(v, "was buried")

            if (Market(lane).none) {
                game.discourt.$.of[GuildCard].lastOption.$ ++ game.court.starting.$ match {
                    case c :: _ =>
                        (c : CourtCard) --> Market(lane)

                        log(c, "refilled the", "Court".hh)

                    case _ =>
                }
            }

            ShuffleCourtDeckAction(ReturnAgentsCourtCardAction(lane, then))

        case GainCourtCardAction(f, v @ VoxCard(_, GuildConspiracy), lane, main, then) =>
            game.seized = |(f)

            f.log("seized the initative")

            (v : CourtCard) --> game.court

            log(v, "was buried")

            ShuffleCourtDeckAction(GuildConspiracyTopAction(then))

        case GuildConspiracyTopAction(then) =>
            game.discourt.$.of[GuildCard].lastOption.foreach { c =>
                (c : CourtCard) --> game.court
                game.court --> game.court.$.but(c : CourtCard) --> game.court

                log(c, "was placed on top of the", "Court".hh, "deck")
            }

            then

        // BLIGHT LOOMS (updated When Secured)
        case GainCourtCardAction(f, v @ VoxCard("ucc05", _), lane, main, then) =>
            val next = BuryVoxCardAction(f, v, then)

            Ask(f).group(v, "places fresh", Ship.sof(f), "in")
                .each(systems.%(s => systems.%(_.cluster == s.cluster).exists(Blights.at(_).any)))(s => BlightLoomsShipsAction(f, s, next).as(s, "(" ~ systems.%(_.cluster == s.cluster)./(Blights.at(_).num).sum.hlb ~ ")"))
                .skip(next)

        case BlightLoomsShipsAction(f, s, then) =>
            val n = systems.%(_.cluster == s.cluster)./(Blights.at(_).num).sum

            val l = f.reserve.$.ships.take(n)

            l --> s

            f.log("placed", l.comma, "in", s, "with", BlightLooms)

            then

        // ...
        case _ => UnknownContinue
    }
}
