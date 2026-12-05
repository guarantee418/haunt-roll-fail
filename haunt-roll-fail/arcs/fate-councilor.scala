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


// The Councilor, from the Blighted Reach "New Campaign" kit (a playtest prototype): Acts I to III.
// Its summit actions are negotiation items (game-summit.scala) given by the player whose consent they need.
case object Councilor extends Fate("Councilor", "fate-co", 1) {
    override def expansion : FateExpansion = CouncilorExpansion
}


case object ShapeImperialPolicy extends Objective("co01b", "Shape Imperial Policy")
case object GuideTheImperialPolicy extends Objective("co07b", "Guide the Imperial Policy")
case object PullTheStrings extends Objective("co17b", "Pull the Strings of Imperial Power")

case object CouncilSeat extends Lore("co02a", "Council Seat")
case object HighCouncilSeat extends Lore("co08a", "High Council Seat")
case object PrimeCouncilSeat extends Lore("co19a", "Prime Council Seat")
case object CouncilAgreement extends Lore("co02b", "Policy Agreement")
case object HighCouncilAgreement extends Lore("co08b", "Policy Agreement")
case object PrimeCouncilAgreement extends Lore("co19b", "Policy Agreement")
case object CouncilPrivilege extends Lore("co09", "Council Privilege")

case object CouncilInquisitor extends GuildEffect("Council Inquisitor", Relic, 999) with FateCrisis

case object InstitutePolicyRegime extends Edict("co10", "Institute Policy Regime", "06")
case object ImperialProtection extends Law("co11", "Imperial Protection")
case object ImperialSurveillance extends Law("co12", "Imperial Surveillance")
case object ImperialCelebration extends Law("co13", "Imperial Celebration")
case object PrimeCouncil extends Law("co18a", "Prime Council")


case class CouncilorFirstRegentAction(self : Faction, e : Faction, then : ForcedAction) extends ForcedAction
case class InquisitorFavorAction(self : Faction, e : Faction, then : ForcedAction) extends ForcedAction
case class PolicyRegimeAction(self : Faction, regime : |[Law], then : ForcedAction) extends ForcedAction


case class NegotiationShapePolicy(from : Faction, to : Faction, policy : Edict) extends SingleNegotiationItem {
    def elem(implicit game : Game) = game.desc("Shape Policy".hh, "to", policy, "for", to)
}
case class NegotiationAdminister(from : Faction, to : Faction, resource : Resource) extends SingleNegotiationItem {
    def elem(implicit game : Game) = game.desc("Administer".hh, ResourceRef(resource, None), "from the", ImperialTrust, "for", to)
}
case class NegotiationProbateForgive(from : Faction, to : Faction) extends SingleNegotiationItem {
    def elem(implicit game : Game) = game.desc("Forgive".hh, from, "as", RegentProbate)
}
case class NegotiationHonor(from : Faction, to : Faction) extends SingleNegotiationItem {
    def elem(implicit game : Game) = game.desc("Honor".hh, from, "as", SeniorRegent)
}


object Council {
    val seats = $[Lore](CouncilSeat, HighCouncilSeat, PrimeCouncilSeat)
    val agreements = $[Lore](CouncilAgreement, HighCouncilAgreement, PrimeCouncilAgreement)
    val regimes = $[Law](ImperialProtection, ImperialSurveillance, ImperialCelebration)

    def seat(f : Faction)(implicit game : Game) = seats.%(f.hasLore).single
    def agreement(f : Faction)(implicit game : Game) = agreements.%(f.hasLore).single
    def holder(implicit game : Game) = factions.%(f => seat(f).any || agreement(f).any).single

    // Policy Agreement: the Imperial Policy cannot change, and its holder cannot become First Regent
    def agreed(implicit game : Game) = factions.exists(f => agreement(f).any)
    def locked(f : Faction)(implicit game : Game) = agreement(f).any

    def protection(implicit game : Game) = game.laws.has(ImperialProtection)
    def surveillance(implicit game : Game) = game.laws.has(ImperialSurveillance)

    // the Councilor I cannot advance as an Outlaw
    def advance(f : Faction, n : Int, m : $[Any])(implicit game : Game) {
        if (n > 0 && (f.objective.has(ShapeImperialPolicy).not || f.regent))
            f.advance(n, m)
    }

    def swap(f : Faction, from : Lore, to : Lore)(implicit game : Game) {
        f.lores --> from --> FateDeck(Councilor)
        FateDeck(Councilor) --> to --> f.lores
    }

    // a Summit is called: every Policy Agreement flips back
    def summitStarts(f : Faction)(implicit game : Game) {
        game.summitCaller = |(f)
        game.administered = false

        factions.foreach { e =>
            agreement(e).foreach { a =>
                swap(e, a, seats(agreements.indexOf(a)))

                e.log("flipped", e.lores.last)
            }
        }
    }

    // the summit actions the target gives (consents to)
    def negotiationItems(from : Faction, to : Faction)(implicit game : Game) : $[SingleNegotiationItem] = {
        if (game.updated.not || from == to)
            return $

        var l : $[SingleNegotiationItem] = $

        seat(to).foreach { s =>
            val consents = s @@ {
                case CouncilSeat => from.primus
                case HighCouncilSeat => from.primus || (from.regent && game.summitCaller.has(to))
                case _ => from.regent
            }

            if (consents)
                l ++= Policies.all./(p => NegotiationShapePolicy(from, to, p))
        }

        if (to.hasGuild(CouncilInquisitor) && from.regent && game.administered.not)
            l ++= ImperialTrust.$.of[ResourceToken]./(_.resource).distinct./(r => NegotiationAdminister(from, to, r))

        if (to.hasLore(CouncilPrivilege)) {
            if (from.probate)
                l :+= NegotiationProbateForgive(from, to)

            if (from.regent && from.senior.not && from.probate.not)
                l :+= NegotiationHonor(from, to)
        }

        l
    }

    def execute(i : NegotiationItem)(implicit game : Game) = i @@ {
        case NegotiationShapePolicy(from, to, p) =>
            Policies.current.foreach { q =>
                if (q != p) {
                    game.edicts = (game.edicts.%!(Policies.all.has) :+ p).sortBy(_.priority)

                    to.log("changed the Imperial Policy to", p, "with", from, "consent")

                    if (to.objective.has(ShapeImperialPolicy))
                        advance(to, 2, $("changing the Imperial Policy"))
                }
                else
                    to.log("kept the Imperial Policy", p, "with", from, "consent")
            }

            seat(to).foreach { s =>
                swap(to, s, agreements(seats.indexOf(s)))

                to.log("flipped", to.lores.last)
            }

        case NegotiationAdminister(from, to, r) =>
            ImperialTrust.$.of[ResourceToken].%(_.resource == r).starting.foreach { x =>
                to.take(x)

                to.log("stole", x, "from the", ImperialTrust, "with", CouncilInquisitor)
            }

            game.administered = true

        case NegotiationProbateForgive(from, to) =>
            from.probate = false

            from.log("became an", "Imperial Regent".hh, "with", CouncilPrivilege)

        case NegotiationHonor(from, to) =>
            from.senior = true

            from.log("became a", SeniorRegent, "with", CouncilPrivilege)
    }

    // a new player becomes First Regent (watched from Game.loggedPerform once a chapter starts)
    def watch()(implicit game : Game) {
        if (game.primusWatch) {
            val p = factions.%(_.primus).single

            if (p != game.lastPrimus) {
                game.lastPrimus = p

                if (p.any) {
                    game.primusChanged = true

                    factions.%(_.objective.has(ShapeImperialPolicy)).foreach { f =>
                        advance(f, 2, $("a new", FirstRegent))
                    }
                }
            }
        }
    }

    def chapterStarts()(implicit game : Game) {
        game.lastPrimus = factions.%(_.primus).single
        game.primusWatch = game.updated
        game.primusChanged = false
    }

    // after the ambitions are scored
    def scored()(implicit game : Game) {
        val won = game.winners.values.$.distinct

        game.tyrantWinner = game.winners.get(Tyrant)

        factions.%(_.objective.has(ShapeImperialPolicy)).foreach { f =>
            advance(f, 2 * factions.%(_.regent).%(won.has).num, $("for Regents winning ambitions"))
            advance(f, 2 * factions.%(_.regent.not).%!(won.has).num, $("for Outlaws winning no ambitions"))
        }
    }

    // the Imperial action of the Govern the Imperial Reach edict
    def imperialAction(policy : Edict)(implicit game : Game) {
        factions.%(_.objective.has(GuideTheImperialPolicy)).foreach { f =>
            val n = policy.priority @@ {
                case "03-war" => factions.%(_.regent).count(e => (e.trophies.$ ++ e.captives.$).exists(u => u.faction.as[Faction].?(_.regent).not))
                case "03-peace" => game.chapter
                case _ => ImperialTrust.$.of[ResourceToken]./(_.resource).distinct.num
            }

            if (n > 0)
                f.advance(n, $("guiding the", policy))
        }
    }

    // Imperial Celebration: Regents in second place score the city bonus if a Regent won
    def celebration(f : Faction, first : $[Faction], bonus : Int)(implicit game : Game) : Int =
        (game.laws.has(ImperialCelebration) && f.regent && first.exists(_.regent)).??(bonus)
}


object CouncilorExpansion extends FateExpansion(Councilor) {
    val deck = $(
        CouncilSeat,
        HighCouncilSeat,
        PrimeCouncilSeat,
        CouncilAgreement,
        HighCouncilAgreement,
        PrimeCouncilAgreement,
        CouncilPrivilege,
        GuildCard("co03", CouncilInquisitor),
        GuildCard("co05", PsionicAuditor),
        GuildCard("co06", RelicAuditor),
        GuildCard("co15", Whisperers),
        GuildCard("co16", Supplicants),
    )

    def perform(action : Action, soft : Void)(implicit game : Game) = action @@ {
        // COUNCILOR I
        case FateInitAction(f, `fate`, 1, then) =>
            f.objective = |(ShapeImperialPolicy)

            f.progress = game.factions.num @@ {
                case 2 => 16
                case 3 => 18
                case _ => 20
            }

            f.log("objective was set to", f.progress.hlb)

            f.senior = true

            f.log("became a", SeniorRegent)

            FateDeck(fate).%(_.as[GuildCard]./(_.effect).has(CouncilInquisitor)) --> f.loyal

            f.log("took", f.loyal.last)

            FateDeck(fate) --> CouncilSeat --> f.lores

            f.log("got", f.lores.last)

            val l = f.rivals.%(_.regent)

            if (factions.exists(e => e.fates.has(Steward) || e.fates.has(Admiral)) || l.none)
                Then(then)
            else
                Ask(f).group("Choose the", FirstRegent)
                    .each(l)(e => CouncilorFirstRegentAction(f, e, then).as(e))

        case CouncilorFirstRegentAction(f, e, then) =>
            factions.foreach { x =>
                x.primus = false
                x.recalculateSlots()
            }

            e.primus = true
            e.recalculateSlots()

            game.factions = factions.dropWhile(_ != e) ++ factions.takeWhile(_ != e)

            e.log("became the", FirstRegent, "and took the initiative")

            Then(then)

        case FateCrisisAction(f, CouncilInquisitor, cluster, symbol, then) =>
            val l = f.rivals.%(_.regent).%(_.pool(Agent))

            if (l.any)
                Ask(f).group(CouncilInquisitor, "take a", "Favor".hh, "from")
                    .each(l)(e => InquisitorFavorAction(f, e, then).as(e))
            else
                Then(then)

        case InquisitorFavorAction(f, e, then) =>
            val u = e.reserve --> Agent.of(e)

            u --> f.favors

            f.log("took a", "Favor".styled(e), "of", e, "with", CouncilInquisitor)

            then

        case FateFailAction(f, `fate`, 1, then) =>
            $(CouncilSeat, CouncilAgreement).%(f.hasLore).foreach { c =>
                f.lores --> c --> FateDeck(fate)

                f.log("scrapped", CouncilSeat)
            }

            FateDoneAction(f, fate, 1, then)

        case FateDoneAction(f, `fate`, 1, then) =>
            FateDeck(fate).%(_.as[GuildCard]./(_.effect).exists(e => e == PsionicAuditor || e == RelicAuditor)).foreach { c =>
                c --> game.court

                f.log("added", c, "to the court deck")
            }

            ShuffleCourtDeckAction(then)

        // COUNCILOR II
        case FateInitAction(f, `fate`, 2, then) =>
            f.objective = |(GuideTheImperialPolicy)

            f.progress = 20

            f.log("objective was set to", f.progress.hlb)

            FateDeck(fate) --> CouncilPrivilege --> f.lores

            f.log("got", f.lores.last)

            $(CouncilSeat, CouncilAgreement).%(f.hasLore).foreach { c =>
                f.lores --> c --> FateDeck(fate)

                FateDeck(fate) --> HighCouncilSeat --> f.lores

                f.log("replaced", CouncilSeat, "with", HighCouncilSeat)
            }

            game.edicts = (game.edicts :+ InstitutePolicyRegime).sortBy(_.priority)

            f.log("added", InstitutePolicyRegime, "edict")

            Then(then)

        case ResolveEdictAction(priority, then) if priority == InstitutePolicyRegime.priority =>
            val next = ResolveNextEdictAction(priority, then)

            game.laws.%(Council.regimes.has).foreach { r =>
                game.laws :-= r

                log(r, "was tucked back")
            }

            (Council.holder, Policies.current) match {
                case (Some(f), Some(p)) =>
                    val regime = p.priority @@ {
                        case "03-war" => ImperialProtection
                        case "03-escalation" => ImperialSurveillance
                        case _ => ImperialCelebration
                    }

                    Ask(f).group(InstitutePolicyRegime)
                        .add(PolicyRegimeAction(f, |(regime), next).as("Place", regime))
                        .skip(next)

                case _ => next
            }

        case PolicyRegimeAction(f, r, then) =>
            r.foreach { r =>
                game.laws :+= r

                f.log("placed", r)
            }

            then

        case FateFailAction(f, `fate`, 2, then) =>
            if (f.hasLore(CouncilPrivilege)) {
                f.lores --> CouncilPrivilege --> FateDeck(fate)

                f.log("scrapped", CouncilPrivilege)
            }

            FateDoneAction(f, fate, 2, then)

        case FateDoneAction(f, `fate`, 2, then) =>
            FateDeck(fate).%(_.as[GuildCard]./(_.effect).exists(e => e == Whisperers || e == Supplicants)).foreach { c =>
                c --> game.court

                f.log("added", c, "to the court deck")
            }

            ShuffleCourtDeckAction(then)

        // COUNCILOR III
        case FateInitAction(f, `fate`, 3, then) =>
            f.objective = |(PullTheStrings)

            f.progress = 0

            game.laws :+= PrimeCouncil

            f.log("replaced the", "Imperial Council".hh, "with the", PrimeCouncil)

            $(HighCouncilSeat, HighCouncilAgreement, CouncilSeat, CouncilAgreement).%(f.hasLore).foreach { c =>
                f.lores --> c --> FateDeck(fate)

                FateDeck(fate) --> PrimeCouncilSeat --> f.lores

                f.log("replaced", c, "with", PrimeCouncilSeat)
            }

            Then(then)

        // PRIME COUNCIL DECIDED: no Power lost for stealing
        case CouncilStealLoseAction(f, e, l, then) if game.laws.has(PrimeCouncil) =>
            AdjustResourcesAction(then)

        case CheckGrandAmbitionsAction(f, then) if f.fates.has(fate) && f.objective.has(PullTheStrings) =>
            // checked right after the ambitions are scored, before the chapter's cleanup
            if (game.winners.get(Tyrant).forall(_ == f)) {
                f.grand += 1

                f.log("fulfilled a grand ambition with no Rival winning", Tyrant)
            }

            if (game.primusChanged || factions.%(_.regent) == $(f)) {
                f.grand += 1

                f.log("fulfilled a grand ambition pulling the strings of", "Imperial Power".hh)
            }

            then

        // ...
        case _ => UnknownContinue
    }
}
