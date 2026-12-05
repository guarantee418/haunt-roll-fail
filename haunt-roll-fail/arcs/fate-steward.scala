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


case object Steward extends Fate("Steward", "fate01", 1) {
    override val expansion = StewardExpansion
}


case object ConsolidateImperialPower extends Objective("f01-01b", "Consolidate Imperial Power")

case object ImperialAuthority extends Lore("f01-02", "Imperial Authority")
case object Dealmakers extends GuildEffect("Dealmakers", Psionic, 999)

case object TaxCollectors extends GuildEffect("Tax Collectors", Relic, 3)
case object HunterSquads extends GuildEffect("Hunter Squads", Weapon, 3)
case object ImperialProtectors extends Law("f01-08", "Imperial Protectors")
case object EmpireFalls extends VoxEffect("Empire Falls")
case object LesserRegent extends GuildEffect("Lesser Regent", Psionic, 2)

case class BargainInfluence(n : Int) extends Effect with Elementary {
    def elem : Elem = "Bargain".hl ~ " (" ~ n.hlb ~ " times)"
}
case object BargainSecure extends Effect with Elementary {
    def elem : Elem = "Bargain".hl
}


case object ExpandTheEmpire extends Objective("f01-12b", "Expand the Empire")

case object ImperialQuorum extends Edict("f01-13", "Imperial Quorum", "02")
case object NavyReprisal extends VoxEffect("Navy Reprisal")
case object CouncilInsiders extends GuildEffect("Council Insiders", Psionic, 2)

case object EntrenchTheEmpire extends Objective("f01-22b", "Entrench the Empire in the Reach")
case object ImperialSponsor extends Edict("f01-23", "Imperial Sponsor", "05")
case object AuthorityOfWar extends Edict("f01-24", "A Policy of War", "03-war")
case object AuthorityOfEscalation extends Edict("f01-25", "A Policy of Escalation", "03-escalation")
case object AuthorityOfPeace extends Edict("f01-26", "A Policy of Peace", "03-peace")

case class QuorumTakeAction(then : ForcedAction) extends ForcedAction
case class QuorumChangeAction(then : ForcedAction) extends ForcedAction
case class QuorumTakeByAction(self : Faction, then : ForcedAction) extends ForcedAction
case class QuorumChangeByAction(self : Faction, then : ForcedAction) extends ForcedAction
case class QuorumSwitchAction(self : Faction, p : Edict, then : ForcedAction) extends ForcedAction
case class NavyReprisalAction(self : |[Faction], cluster : Int, then : ForcedAction) extends ForcedAction
case class HitImperialShipsAction(self : Faction, cluster : Int, then : ForcedAction) extends ForcedAction
case class CouncilInsidersAction(self : Faction, then : ForcedAction) extends ForcedAction
case class CouncilInsidersFlipAction(self : Faction, then : ForcedAction) extends ForcedAction
case class AuthorityWarAction(self : Faction, l : $[Faction], then : ForcedAction) extends ForcedAction
case class AuthorityGiveAction(self : Faction, e : Faction, r : Resource, then : ForcedAction) extends ForcedAction
case class AuthorityChooseAction(self : Faction, then : ForcedAction) extends ForcedAction
case class SponsorPlaceAction(self : Faction, a : |[Ambition], then : ForcedAction) extends ForcedAction
case class SponsorTrustAction(self : Faction, r : ResourceLike, k : ResourceSlot, then : ForcedAction) extends ForcedAction
case class SponsorTakeAction(self : Faction, r : Resource, then : ForcedAction) extends ForcedAction


object Policies {
    // updated Steward I objective: the First Regent resolving Govern the Imperial Reach advances by the chapter
    def consolidate(f : Faction)(implicit game : Game) {
        if (game.updated && f.primus && f.objective.has(ConsolidateImperialPower))
            f.advance(game.chapter, $("resolving", "Govern the Imperial Reach".hh))
    }

    def all(implicit game : Game) : $[Edict] = game.authority.?($(AuthorityOfPeace, AuthorityOfEscalation, AuthorityOfWar)).|($(PolicyOfPeace, PolicyOfEscalation, PolicyOfWar))

    def current(implicit game : Game) = game.edicts.%(all.has).single

    // Govern with Authority: Outlaws with a Loyal city or Flagship controlled by the Empire are subject to the Demand
    def outlaws(resources : $[Resource])(implicit game : Game) : $[Faction] = game.authority.??(factions.%!(_.regent).%(e =>
        systems.exists(s => e.at(s).cities.any && Empire.rules(s)) || e.flagship.exists(u => Empire.rules(u.system))
    ).%(e => e.pool(Agent) || resources.none.?(e.trophies.any || e.captives.any).|(e.spendable.resources.lefts.exists(r => resources.exists(r.is)))))

    def built(e : Faction, b : Piece)(implicit game : Game) = systems./(e.at(_).piece(b).num).sum + e.flagship.any.??(Flagship.scheme(e)./(_.$.piece(b).num).sum)

    // a ship hit: fresh ships are damaged first, then damaged ones destroyed
    def hit(c : Color, l : $[Figure], n : Int)(implicit game : Game) : ($[Figure], $[Figure]) = {
        val fresh = l.%(_.fresh)
        val damaged = l.%(_.damaged)
        val d = fresh.take(n)
        val x = damaged.take(n - d.num) ++ d.take(max(0, n - d.num - damaged.num))
        (d.diff(x), x)
    }

    def apply(c : Color, s : System, l : $[Figure], n : Int, effect : Elem)(implicit game : Game) {
        val (damage, destroy) = hit(c, l, n)

        destroy.foreach { u =>
            c.damaged :-= u
            u --> c.reserve
        }

        c.damaged ++= damage

        if (destroy.any)
            log(effect, "destroyed", destroy.comma, "in", s)

        if (damage.any)
            log(effect, "damaged", damage.comma, "in", s)
    }
}


case class BargainMainAction(self : Faction, cost : Cost, effect : |[Effect], skip : Boolean, cancel : Boolean, then : ForcedAction) extends ForcedAction with Soft
case class BargainAction(self : Faction, cost : Cost, effect : |[Effect], index : Int, e : Faction, then : ForcedAction) extends ForcedAction

case class LesserRegentMainAction(self : Faction, then : ForcedAction) extends ForcedAction with Soft


object StewardExpansion extends FateExpansion(Steward) {
    val deck = $(
        ImperialAuthority,
        GuildCard("f01-03", Dealmakers),
        VoxCard("f01-05", CouncilIntrigue),
        GuildCard("f01-06", TaxCollectors),
        GuildCard("f01-07", HunterSquads),
        VoxCard("f01-09", EmpireFalls),
        GuildCard("f01-10", LesserRegent),
        GuildCard("f01-11", LesserRegent),
        VoxCard("f01-15", NavyReprisal),
        GuildCard("f01-16", CouncilInsiders),
        GuildCard("f01-17", GalacticBards),
        VoxCard("f01-18", ImperialDefectors),
        VoxCard("f01-19", ImperialDefectors),
        GuildCard("f01-20", LesserRegent),
        GuildCard("f01-21", LesserRegent),
    )

    def quorumTake(most : |[Faction], then : ForcedAction)(implicit game : Game) : Continue = {
        val next = QuorumChangeAction(then)

        (most, Policies.current) match {
            case (Some(e), Some(p)) =>
                val bonus = p.priority match {
                    case "03-peace" => PeaceBonusAction(e, "zz", next)
                    case "03-escalation" => EscalationBonusAction(e, "zz", next)
                    case _ => WarBonusAction(e, "zz", next)
                }

                Ask(e).group(ImperialQuorum, "with the most", "Starports".hh)
                    .add(bonus.as("Take the Imperial Action of", p))
                    .skip(next)

            case _ => next
        }
    }

    def quorumChange(most : |[Faction], then : ForcedAction)(implicit game : Game) : Continue = {
        val next = ResolveNextEdictAction("03~", then)

        (most.%(_ => Council.agreed.not), Policies.current) match {
            case (Some(e), Some(p)) =>
                Ask(e).group(ImperialQuorum, "with the most", "Cities".hh)
                    .each(Policies.all.but(p))(q => QuorumSwitchAction(e, q, next).as("Change the Policy to", q))
                    .skip(next)

            case _ => next
        }
    }

    def perform(action : Action, soft : Void)(implicit game : Game) = action @@ {
        // STEWARD I
        case FateInitAction(f, `fate`, 1, then) =>
            f.objective = |(ConsolidateImperialPower)

            f.progress = game.factions.num @@ {
                case 2 => 20
                case 3 => 17
                case 4 => 14
            }

            f.log("objective was set to", f.progress.hlb)

            f.primus = true
            f.recalculateSlots()

            f.log("became the", "First Regent".styled(Empire))

            if (game.updated) {
                f.senior = true

                f.log("became a", SeniorRegent)
            }

            FateDeck(fate) --> ImperialAuthority --> f.lores

            f.log("got", f.lores.last)

            FateDeck(fate).%(_.as[GuildCard]./(_.effect).has(Dealmakers)) --> f.loyal

            f.log("took", f.loyal.last)

            Then(then)

        case BargainMainAction(f, x, effect, skip, cancel, then) =>
            Ask(f).group("Bargain".hl, effect./("with" -> _), x)
                .some(game.market) { m =>
                    val l = Influence(m.index).$

                    f.rivals.%(e => l.ofc(e).num > e.rivals./(l.ofc(_).num).max)./ { e =>
                        BargainAction(f, x, effect, m.index, e, then).as(m.$.intersperse(Comma))
                            .!(game.feudal.get(m.index).?(i => e.isLordIn(i).not && e.isVassalIn(i).not), "feudal court")
                    }.some.| {
                        $(Info(m.$.intersperse(Comma)))
                    }
                }
                .skipIf(skip)(then)
                .cancelIf(cancel)
                .needOk

        case BargainAction(f, x, effect, row, e, then) =>
            f.pay(x)

            val l = Market(row).$

            e.log("secured", l.first, x, effect./("with" -> _))

            l.drop(1).foreach { c =>
                e.log("also secured", c)
            }

            val next = Influence(row).$.ofc(e).indexed.foldLeft(MaySecureAction(f, |(BargainSecure), then) : ForcedAction)((q, _, i) => MayInfluenceAction(f, |(BargainInfluence(i + 1)), q))

            l.foldLeft(ReturnAgentsCourtCardAction(row, ReplenishMarketAction(next)) : ForcedAction)((q, c) => GainCourtCardAction(e, c, row, c == l.first, q))

        case FateFailAction(f, `fate`, 1, then) =>
            FateDeck(fate).%(_.as[VoxCard]./(_.effect).has(EmpireFalls)) --> game.court

            f.log("added", game.court.last, "to the court deck")

            FateDeck(fate).%(_.as[GuildCard]./(_.effect).has(LesserRegent)) --> game.court

            f.log("added", game.court.last, "to the court deck")
            f.log("added", game.court.last, "to the court deck")

            f.loyal.%(_.as[GuildCard]./(_.effect).has(Dealmakers)).foreach { c =>
                c --> game.court

                f.log("added", c, "to the court deck")
            }

            Then(then)

        case FateDoneAction(f, `fate`, 1, then) =>
            game.laws :+= ImperialProtectors

            f.log("set", game.laws.last)

            FateDeck(fate).%(_.as[VoxCard]./(_.effect).has(CouncilIntrigue)) --> game.court

            f.log("added", game.court.last, "to the court deck")

            FateDeck(fate).%(_.as[GuildCard]./(_.effect).has(TaxCollectors)) --> game.court

            f.log("added", game.court.last, "to the court deck")

            FateDeck(fate).%(_.as[GuildCard]./(_.effect).has(HunterSquads)) --> game.court

            f.log("added", game.court.last, "to the court deck")

            Then(then)

        // STEWARD I LEGACY
        case GainCourtCardAction(f, c @ GuildCard(_, TaxCollectors), _, _, then) if f.regent.not =>
            (c : CourtCard) --> game.court

            f.log("buried", c, "as", "Outlaw".hh)

            then

        case LesserRegentMainAction(f, then) =>
            DeclareAmbitionMainAction(f, |(LesserRegent), game.ambitions, game.ambitionable.last, false, false, $(CancelAction), then)

        case CourtCrisesPerformAction(cluster, symbol, lane, skip, main, v @ VoxCard(_, EmpireFalls), then) =>
            log("Crisis", v)

            if (symbol == Arrow) {
                val next : ForcedAction = DiscardCrisisVoxCardAction(v, lane, CourtCrisesContinueAction(cluster, symbol, lane, skip + main.??(1), then))

                systems.foreach { s =>
                    val damage = Empire.at(s).ships.num

                    if (damage > 0) {
                        val empire = Empire.at(s).use(l => l.fresh ++ l)

                        if (empire.any) {
                            val incoming = empire.take(damage)

                            var result = Empire.damaged ++ incoming

                            val destroyed = result.diff(result.distinct)
                            val damaged = incoming.diff(destroyed).diff(destroyed)

                            result = result.diff(destroyed).diff(destroyed)

                            destroyed --> Empire.reserve

                            if (destroyed.any)
                                log(v, "destroyed", destroyed, "in", s)

                            if (damaged.any)
                                log(v, "damaged", damaged, "in", s)

                            Empire.damaged = result
                        }
                    }
                }

                val l = factions.%(_.regent).sortBy(_.primus).reverse

                l.foldLeft(next)((q, f) => BecomeOutlawAction(f, q))
            }
            else
                CourtCrisesContinueAction(cluster, symbol, lane, skip + 1, then)

        case GainCourtCardAction(f, v @ VoxCard(_, EmpireFalls), lane, main, then) =>
            val next = BuryVoxCardAction(f, v, then)

            if (main)
                Then(SpreadAgentsAction(f, lane, next))
            else
                Then(next)

        // STEWARD II
        case FateInitAction(f, `fate`, 2, then) =>
            f.objective = |(ExpandTheEmpire)

            f.progress = 22

            f.log("objective was set to", f.progress.hlb)

            game.edicts :+= ImperialQuorum

            f.log("added", game.edicts.last, "edict")

            Then(then)

        case ResolveEdictAction(priority, then) if priority == ImperialQuorum.priority =>
            val next = ResolveNextEdictAction(priority, then)

            (factions.%(_.primus).single, Policies.current) match {
                case (Some(f), Some(p)) =>
                    log(ImperialQuorum, "resolved", p)

                    val take = QuorumTakeAction(then)

                    p.priority match {
                        case "03-peace" => CollectDemandAction(f, $(Relic, Psionic), factions.%(_.regent) ++ Policies.outlaws($(Relic, Psionic)), take)
                        case "03-escalation" => CollectDemandAction(f, $(Material, Fuel, Weapon), factions.%(_.regent) ++ Policies.outlaws($(Material, Fuel, Weapon)), take)
                        case _ => CollectTrophyDemandAction(f, factions.%(_.regent).but(f) ++ Policies.outlaws($), take)
                    }

                case _ => next
            }

        case QuorumTakeAction(then) =>
            val next = QuorumChangeAction(then)
            val regents = factions.%(_.regent)
            val most = regents.%(e => Policies.built(e, Starport) == regents./(Policies.built(_, Starport)).max)

            // updated: the First Regent breaks the tie
            val primus = factions.%(_.primus).single

            if (game.updated && most.num > 1 && primus.any && Policies.current.any)
                Ask(primus.get).group(ImperialQuorum, "tie for the most", "Starports".hh)
                    .each(most)(e => QuorumTakeByAction(e, then).as(e))
            else
                quorumTake(most.single, then)

        case QuorumTakeByAction(e, then) =>
            quorumTake(|(e), then)

        case QuorumChangeAction(then) =>
            val next = ResolveNextEdictAction("03~", then)
            val regents = factions.%(_.regent)
            val most = regents.%(e => Policies.built(e, City) == regents./(Policies.built(_, City)).max)

            val primus = factions.%(_.primus).single

            if (game.updated && most.num > 1 && primus.any && Policies.current.any)
                Ask(primus.get).group(ImperialQuorum, "tie for the most", "Cities".hh)
                    .each(most)(e => QuorumChangeByAction(e, then).as(e))
            else
                quorumChange(most.single, then)

        case QuorumChangeByAction(e, then) =>
            quorumChange(|(e), then)

        case QuorumSwitchAction(f, p, then) =>
            game.edicts = (game.edicts.%!(Policies.all.has) :+ p).sortBy(_.priority)

            f.log("changed the Policy to", p)

            then

        // NAVY REPRISAL
        case CourtCrisesPerformAction(cluster, symbol, lane, skip, main, v @ VoxCard(_, NavyReprisal), then) =>
            val next : ForcedAction = BuryCrisisVoxCardAction(v, lane, CourtCrisesContinueAction(cluster, symbol, lane, skip + main.??(1), then))

            log("Crisis", v)

            NavyReprisalAction(None, cluster, next)

        case NavyReprisalAction(f, cluster, then) =>
            systems.%(_.cluster == cluster).foreach { s =>
                val n = Empire.at(s).ships.num

                if (n > 0)
                    factions.%!(_.regent).foreach { e =>
                        val l = e.at(s).ships

                        if (l.any)
                            Policies.apply(e, s, l, n, NavyReprisal.elem)
                    }
            }

            then

        case GainCourtCardAction(f, v @ VoxCard(_, NavyReprisal), lane, main, then) =>
            val next = BuryVoxCardAction(f, v, then)

            Ask(f).group(v)
                .each(1.to(6).$)(i => NavyReprisalAction(|(f), i, next).as("Resolve the Crisis in", systems.%(_.cluster == i).intersperse(Comma)))
                .each(1.to(6).$.%(i => systems.%(_.cluster == i).exists(s => Empire.at(s).ships.any)))(i => HitImperialShipsAction(f, i, next).as("Hit Imperial ships in", systems.%(_.cluster == i).intersperse(Comma)))
                .skip(next)

        case HitImperialShipsAction(f, cluster, then) =>
            systems.%(_.cluster == cluster).foreach { s =>
                val l = Empire.at(s).ships

                l.foreach { u =>
                    if (u.damaged) {
                        Empire.damaged :-= u
                        u --> Empire.reserve
                    }
                    else
                        Empire.damaged :+= u
                }

                if (l.any)
                    f.log("hit", l.comma, "in", s)
            }

            then

        // COUNCIL INSIDERS
        case CouncilInsidersAction(f, then) =>
            if (game.council.has(ImperialCouncilDecided))
                Ask(f).group(CouncilInsiders)
                    .add(CouncilInsidersFlipAction(f, then).as("Flip the", "Imperial Council".hh, "to", "In Session".hh))
                    .skip(then)
            else
            if (game.council.has(ImperialCouncilInSession) && f.pool(Agent))
                Ask(f).group(CouncilInsiders)
                    .add(InfluenceAction(f, NoCost, 0, |(CouncilInsiders), then).as("Influence the", "Imperial Council".hh))
                    .skip(then)
            else
                then

        case CouncilInsidersFlipAction(f, then) =>
            game.council --> ImperialCouncilDecided --> game.sidedeck

            game.sidedeck --> ImperialCouncilInSession --> game.council

            game.council.$.dropLast --> game.council

            game.decided = None

            f.log("flipped the", "Imperial Council".hh, "to", "In Session".hh, "with", CouncilInsiders)

            then

        case FateFailAction(f, `fate`, 2, then) =>
            FateDeck(fate).%(_.as[VoxCard]./(_.effect).has(NavyReprisal)) --> CourtScrap
            FateDeck(fate).%(_.as[GuildCard]./(_.effect).use(e => e.has(CouncilInsiders) || e.has(GalacticBards))) --> CourtScrap

            FateDeck(fate).%(c => c.as[VoxCard]./(_.effect).has(ImperialDefectors) || c.as[GuildCard]./(_.effect).has(LesserRegent)).foreach { c =>
                FateDeck(fate) --> c --> game.court

                f.log("added", c, "to the court deck")
            }

            Then(then)

        case FateDoneAction(f, `fate`, 2, then) =>
            FateDeck(fate).%(c => c.as[VoxCard]./(_.effect).has(ImperialDefectors) || c.as[GuildCard]./(_.effect).has(LesserRegent)) --> CourtScrap

            FateDeck(fate).%(c => c.as[VoxCard]./(_.effect).has(NavyReprisal) || c.as[GuildCard]./(_.effect).use(e => e.has(CouncilInsiders) || e.has(GalacticBards))).foreach { c =>
                FateDeck(fate) --> c --> game.court

                f.log("added", c, "to the court deck")
            }

            Then(then)

        // STEWARD III
        case FateInitAction(f, `fate`, 3, then) =>
            f.objective = |(EntrenchTheEmpire)

            f.progress = 0

            game.edicts :+= ImperialSponsor

            f.log("added", game.edicts.last, "edict")

            game.sponsored = None

            val p = Policies.current

            game.authority = true

            game.edicts = game.edicts.%!(e => $[Edict](PolicyOfPeace, PolicyOfEscalation, PolicyOfWar).has(e))

            log("Govern the Imperial Reach".hh, "became", "Govern with Authority".hh)

            factions.%(_.primus).single./(e =>
                (Ask(e).group("Place on top of", "Govern with Authority".hh)
                    .each(Policies.all)(q => QuorumSwitchAction(e, q, then).as(q))
                    .needOk : Continue)
            ).|(QuorumSwitchAction(f, Policies.all.%(q => p.exists(_.priority == q.priority)).single.|(AuthorityOfPeace), then))

        case AuthorityWarAction(f, l, then) =>
            l.starting./ { e =>
                val next = AuthorityChooseAction(e, AuthorityWarAction(f, l.drop(1), then))

                if (Supply(Weapon).any || ImperialTrust.exists(_.is(Weapon)))
                    AuthorityGiveAction(f, e, Weapon, next)
                else
                    next
            }.|(AdjustResourcesAction(then))

        case AuthorityChooseAction(e, then) =>
            val l = Resources.all.%(r => Supply(r).any || ImperialTrust.exists(_.is(r)))

            if (l.none)
                then
            else
                Ask(e).group("Gain with", AuthorityOfWar)
                    .each(l)(r => AuthorityGiveAction(e, e, r, then).as(ResourceRef(r, None)))
                    .needOk

        case AuthorityGiveAction(f, e, r, then) =>
            if (Supply(r).none)
                ImperialTrust.%(_.is(r)).first --> Supply(r)

            e.gain(r, $("with", AuthorityOfWar))

            then

        // IMPERIAL SPONSOR
        case ResolveEdictAction(priority, then) if priority == ImperialSponsor.priority =>
            val next = ResolveNextEdictAction(priority, then)

            factions.%(_.primus).single./ { f =>
                val open = game.ambitions.%!(game.declared.contains)

                Ask(f).group("Place the", "Sponsored".hh, "token with", ImperialSponsor)
                    .each(open)(a => SponsorPlaceAction(f, |(a), next).as(a))
                    .add(game.sponsored.%(open.has).$./(a => SponsorPlaceAction(f, None, next).as("Keep it on", a)))
                    .needOk : Continue
            }.|(next)

        case SponsorPlaceAction(f, a, then) =>
            a.foreach { a =>
                game.sponsored = |(a)

                f.log("placed the", "Sponsored".hh, "token on", a)
            }

            Ask(f).group("Add to the", ImperialTrust)
                .each(f.spendable.resources)((r, k) => SponsorTrustAction(f, r, k, then).as(r -> k))
                .skip(then)

        case SponsorTrustAction(f, r, k, then) =>
            r --> ImperialTrust

            f.log("added", r -> k, "to the", ImperialTrust)

            AdjustResourcesAction(then)

        case DeclareAmbitionAction(f, a, marker, zero, faithful, then) if game.sponsored.has(a) =>
            game.sponsored = None

            f.power += marker.low

            f.log("declared the", "Sponsored".hh, "ambition and gained", marker.low.power)

            val declare = DeclareAmbitionAction(f, a, marker, zero, faithful, then)
            val regent = f.regent.?(declare).|(BecomeRegentAction(f, declare))
            val l = Resources.all.%(r => ImperialTrust.exists(_.is(r)))

            if (l.none)
                regent
            else
                Ask(f).group("Take from the", ImperialTrust)
                    .each(l)(r => SponsorTakeAction(f, r, regent).as(ResourceRef(r, None)))
                    .needOk

        case SponsorTakeAction(f, r, then) =>
            ImperialTrust.%(_.is(r)).first --> Supply(r)

            f.gain(r, $("from the", ImperialTrust))

            AdjustResourcesAction(then)

        case CheckGrandAmbitionsAction(f, then) if f.fates.has(fate) && f.objective.has(EntrenchTheEmpire) =>
            if (f.regent && factions.%!(_.regent).forall(e => systems.%(s => e.at(s).cities.any).forall(Empire.rules))) {
                f.grand += 1

                f.log("fulfilled a grand ambition with the Empire controlling every", "Outlaw".hh, "city")
            }

            if (f.primus && ImperialTrust.$.num > game.chapter) {
                f.grand += 1

                f.log("fulfilled a grand ambition with", ImperialTrust.$.num.hlb, "resources in the", ImperialTrust)
            }

            Then(then)

        case FateFailAction(f, `fate`, 3, then) =>
            Then(then)

        case FateDoneAction(f, `fate`, 3, then) =>
            Then(then)


        // ...
        case _ => UnknownContinue
    }
}
