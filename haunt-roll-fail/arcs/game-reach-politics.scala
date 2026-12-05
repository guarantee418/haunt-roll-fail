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


// Beyond the Reach: the Reach Politics and Reach Feature cards.
// Readings where the cards leave room are listed in arcs/RULES-REACH.md.

case object OtherCourtDeck extends ReachCourtLocation
case object VoidShips extends ReachRegion
case object ScrappedResources extends ReachResourceSlot
case object StormHook extends Effect
case object CorruptHook extends Effect
case object VoidHook extends Effect

case class ReachSetupAction(then : ForcedAction) extends ForcedAction
case class ReachPoliticsDrawnAction(random : ReachPoliticsOption, then : ForcedAction) extends RandomAction[ReachPoliticsOption]
case class ReachFeatureDrawnAction(random : ReachFeatureOption, then : ForcedAction) extends RandomAction[ReachFeatureOption]
// a Politics or Feature card picked at setup: a forced step, as the runner takes a RandomAction only from a Random draw
case class ReachPoliticsSetAction(p : ReachPoliticsOption, then : ForcedAction) extends ForcedAction
case class ReachFeatureSetAction(p : ReachFeatureOption, then : ForcedAction) extends ForcedAction
case class PoliticsCourtAction(shuffled : $[CourtCard], then : ForcedAction) extends ShuffledAction[CourtCard]
case class ScrapAgentsAction(then : ForcedAction) extends ForcedAction
case class CurrentSideAction(random : Boolean, then : ForcedAction) extends RandomAction[Boolean]
case class StormPlaceAction(random : Int, then : ForcedAction) extends RandomAction[Int]
case class VoidPlaceAction(random : System, then : ForcedAction) extends RandomAction[System]
case class VaultsPlaceAction(shuffled : $[CourtCard], then : ForcedAction) extends ShuffledAction[CourtCard]

case class ChaoticBuryAction(then : ForcedAction) extends ForcedAction
case class ChaoticCleanupAction(then : ForcedAction) extends ForcedAction
case class CorruptSecureMainAction(self : Faction, then : ForcedAction) extends ForcedAction with Soft
case class CordialAskAction(self : Faction, n : Int, l : $[Faction], then : ForcedAction) extends ForcedAction
case class CordialPayAction(self : Faction, e : Faction, n : Int, r : ResourceLike, then : ForcedAction) extends ForcedAction
case class BloodyAskAction(self : Faction, before : $[Figure], then : ForcedAction) extends ForcedAction
case class BloodyTrophyAction(self : Faction, l : $[Figure], then : ForcedAction) extends ForcedAction
case class PragmaticAction(self : Faction, x : Cost, n : Int, c : |[CourtCard], then : ForcedAction) extends ForcedAction
case class ShiftMainAction(self : Faction, cost : Cost, then : ForcedAction) extends ForcedAction with Soft
case class ShiftAction(self : Faction, cost : Cost, from : Int, to : Int, then : ForcedAction) extends ForcedAction

case class CurrentCleanupAction(then : ForcedAction) extends ForcedAction
case class StormTaxAction(self : Faction, cost : Cost, then : ForcedAction) extends ForcedAction
case class StormRolledAction(random : Int, then : ForcedAction) extends RandomAction[Int]
case class VoidTaxMainAction(self : Faction, cost : Cost, then : ForcedAction) extends ForcedAction with Soft
case class VoidTaxAction(self : Faction, cost : Cost, r : Resource, then : ForcedAction) extends ForcedAction
case class VoidRolledAction(random : Int, then : ForcedAction) extends RandomAction[Int]


object Politics {
    def image(o : Effect) : String = o match {
        case ChaoticPolitics => "reach-chaotic"
        case CorruptPolitics => "reach-corrupt"
        case CordialPolitics => "reach-cordial"
        case BloodyPolitics => "reach-bloody"
        case PragmaticPolitics => "reach-pragmatic"
        case ConnivingPolitics => "reach-conniving"
        case TheCurrent => "reach-current"
        case LostVaultsFeature => "reach-vaults"
        case PsionicStorm => "reach-storm"
        case TheVoid => "reach-void"
        case _ => "lv-back"
    }

    def voxSecured(f : Faction, then : ForcedAction)(implicit game : Game) : ForcedAction = then

    // The other base Court deck, for the Politics that shuffle part of it in
    def otherDeck(implicit game : Game) : $[CourtCard] = game.options.has(ReachCourtDeck).?(BaseCards.base).|(ReachCards.reach)

    def taken(p : ReachPoliticsOption)(implicit game : Game) : $[CourtCard] = p match {
        case ChaoticPolitics => OtherCourtDeck.$.of[VoxCard]
        case CorruptPolitics => OtherCourtDeck.$.of[GuildCard].%(_.suit == Relic)
        case CordialPolitics => OtherCourtDeck.$.of[GuildCard].%(_.suit == Psionic)
        case BloodyPolitics => OtherCourtDeck.$.of[GuildCard].%(_.suit == Weapon)
        case PragmaticPolitics => OtherCourtDeck.$.of[GuildCard].%(_.suit == Material)
        case ConnivingPolitics => OtherCourtDeck.$.of[GuildCard].%(_.suit == Fuel)
        case _ => $
    }

    def scrapped(p : ReachPoliticsOption) = (p == ChaoticPolitics).?(6).|(5)

    def all = $(ChaoticPolitics, CorruptPolitics, CordialPolitics, BloodyPolitics, PragmaticPolitics, ConnivingPolitics)

    def features = $(TheCurrent, LostVaultsFeature, PsionicStorm, TheVoid)

    def clusters(implicit game : Game) = systems./(_.cluster).distinct.sorted

    def nextGate(s : System, cw : Boolean)(implicit game : Game) : System = {
        val l = clusters
        val i = l.indexOf(s.cluster)

        System(l((i + cw.?(1).|(l.num - 1)) % l.num), Gate)
    }

    def planetsClockwise(implicit game : Game) : $[System] = clusters./~(c => $(Arrow, Crescent, Hex)./(System(c, _)).%(systems.has))

    // the Void: the first covered planet stands for the whole Void
    def voidHub(implicit game : Game) : |[System] = game.voided.starting

    def voidController(implicit game : Game) : |[Faction] = voidHub./~(s => factions.%(_.rules(s)).single)

    def taxAlt(f : Faction, x : Cost, then : ForcedAction)(implicit builder : ActionCollector, group : Elem, game : Game) {
        game.storm.foreach { s =>
            if (f.at(s).ships.any)
                + StormTaxAction(f, x, then).as("Tax the", "Psionic Storm".hh, x)(group).!(f.used.has(StormHook), "once per turn").!(game.available(Psionic).not, "none in supply")
        }

        if (voidController.has(f))
            + VoidTaxMainAction(f, x, then).as("Tax the", "Void".hl, x)(group).!(f.used.has(VoidHook), "once per turn")
    }
}


object PoliticsExpansion extends Expansion {
    def perform(action : Action, soft : Void)(implicit game : Game) = action @@ {
        // SETUP
        case CourtSetupAction if game.reachSetup.not =>
            game.reachSetup = true

            ReachSetupAction(CourtSetupAction)

        case ReachSetupAction(then) if game.politics.none && options.has(RandomReachPolitics) =>
            Random[ReachPoliticsOption](Politics.all, ReachPoliticsDrawnAction(_, ReachSetupAction(then)))

        case ReachSetupAction(then) if game.politics.none && options.of[ReachPoliticsOption].%(o => o != RandomReachPolitics && o != NoReachPolitics).any =>
            Then(ReachPoliticsSetAction(options.of[ReachPoliticsOption].%(o => o != RandomReachPolitics && o != NoReachPolitics).first, ReachSetupAction(then)))

        case ReachSetupAction(then) if game.feature.none && options.has(RandomReachFeature) =>
            Random[ReachFeatureOption](Politics.features, ReachFeatureDrawnAction(_, ReachSetupAction(then)))

        case ReachSetupAction(then) if game.feature.none && options.of[ReachFeatureOption].%(o => o != RandomReachFeature && o != NoReachFeature).any =>
            Then(ReachFeatureSetAction(options.of[ReachFeatureOption].%(o => o != RandomReachFeature && o != NoReachFeature).first, ReachSetupAction(then)))

        case ReachSetupAction(then) =>
            then

        case ReachPoliticsDrawnAction(p, then) =>
            ReachPoliticsSetAction(p, then)

        case ReachPoliticsSetAction(p, then) =>
            game.politics = |(p)

            log("Reach Politics".hh, "was", p.valueOn)

            Shuffle[CourtCard](game.court, PoliticsCourtAction(_, then))

        case PoliticsCourtAction(l, then) =>
            val p = game.politics.get

            game.court --> l.take(Politics.scrapped(p)) --> CourtScrap

            log(Politics.scrapped(p).hlb, "random court cards were scrapped facedown")

            val n = Politics.taken(p)

            n.foreach(c => OtherCourtDeck --> c --> game.court)

            log(n./(_.elem).comma, "were shuffled into the court deck")

            if (p == CorruptPolitics) {
                Resources.all.foreach { r =>
                    Supply(r).first --> ScrappedResources
                }

                log("One resource of each type was scrapped")
            }

            if (p == BloodyPolitics) {
                factions.foreach { f =>
                    4.times(()).foreach { _ =>
                        if (f.pool(Agent))
                            f.reserve --> Agent.of(f) --> game.scrap
                    }

                    f.log("scrapped", 4.hlb, Agent.sof(f))
                }
            }

            ShuffleCourtDeckAction(then)

        case ReachFeatureDrawnAction(p, then) =>
            ReachFeatureSetAction(p, then)

        case ReachFeatureSetAction(p, then) =>
            game.feature = |(p)

            log("Reach Feature".hh, "was", p.valueOn)

            p @@ {
                case TheCurrent => Random[Boolean]($(true, false), CurrentSideAction(_, then))
                case PsionicStorm => Random[Int](Politics.clusters, StormPlaceAction(_, then))
                case TheVoid => Then(then)
                case LostVaultsFeature => Then(then)
            }

        case CurrentSideAction(cw, then) =>
            game.currentFlow = |(cw)

            log("The Current".hh, "flowed", cw.?("clockwise").|("counterclockwise"))

            then

        case StormPlaceAction(n, then) =>
            game.storm = |(System(n, Gate))

            log("Psionic Storm".hh, "was placed at", game.storm.get)

            then

        // FEATURES AFTER THE PLAYERS ARE SET UP
        case StartChapterAction if game.chapter == 0 && game.feature.has(TheVoid) && game.voided.none =>
            val l = Politics.planetsClockwise.%(s => factions.forall(_.at(s).none))

            Random[System](l, VoidPlaceAction(_, StartChapterAction))

        case VoidPlaceAction(s, then) =>
            game.voided :+= s

            log("The Void".hh, "covered", s)

            then

        case StartChapterAction if game.chapter == 0 && game.feature.has(LostVaultsFeature) && game.vaultsPlaced.not =>
            game.vaultsPlaced = true

            Shuffle[CourtCard](ArtifactDeck.$, VaultsPlaceAction(_, StartChapterAction))

        case VaultsPlaceAction(l, then) =>
            val pp = systems.%!(_.gate).%(s => factions.forall(_.at(s).none)).%(s => game.freeSlots(s) > 0)

            pp.foreach { s =>
                Free.reserve --> City.of(Free) --> s

                log("A", "Vault".hl, "was placed in", s)
            }

            ArtifactDeck --> l.take(pp.num) --> ArtifactRow

            log("The artifact row held", ArtifactRow.$./(_.elem).comma)

            then

        // CHAOTIC
        case ReplenishMarketAction(then) if game.politics.has(ChaoticPolitics) =>
            game.market.foreach { m =>
                if (m.none)
                    Influence(m.index).$.some./ { l =>
                        l.foreach(u => u --> u.faction.reserve)

                        log("Returned agents", l.comma, "from the empty slot")
                    }
            }

            game.market.last.$.foreach(c => (c : CourtCard) --> game.court)

            game.market.dropRight(1).foreach { m =>
                if (m.none && game.court.any)
                    game.court.take(1) --> m
            }

            CheckCourtScrapAction(then)

        case GainCourtCardAction(f, v : VoxCard, lane, main, then) if game.politics.has(ChaoticPolitics) && then.is[ChaoticBuryAction].not =>
            GainCourtCardAction(f, v, lane, main, ChaoticBuryAction(then))

        case ChaoticBuryAction(then) =>
            val l = game.market./~(_.$)

            l.foreach(c => (c : CourtCard) --> game.court)

            log(ChaoticPolitics.valueOn, "buried the court cards")

            game.market.dropRight(1).foreach { m =>
                if (game.court.any)
                    game.court.take(1) --> m
            }

            then

        case CleanUpChapterAction(then) if game.politics.has(ChaoticPolitics) && game.chaoticChapter < game.chapter =>
            game.chaoticChapter = game.chapter

            game.market.foreach { m =>
                if (Influence(m.index).$.none)
                    m.$.foreach(c => (c : CourtCard) --> game.court)
            }

            log(ChaoticPolitics.valueOn, "returned the court cards with no agents to the court deck")

            ShuffleCourtDeckAction(ChaoticCleanupAction(CleanUpChapterAction(then)))

        case ChaoticCleanupAction(then) =>
            game.market.dropRight(1).foreach { m =>
                if (m.none && game.court.any)
                    game.court.take(1) --> m
            }

            then

        // CORRUPT
        case CorruptSecureMainAction(f, then) =>
            Ask(f).group(CorruptPolitics.valueOn, "secure")
                .some(f.spendable.resources.%<(_.as[ResourceToken].any)) { case (r, k) =>
                    game.market.%(m => m.$.starting.exists(_.as[GuildCard].?(_.suit == r.as[ResourceToken].get.resource)))./(m =>
                        SecureAction(f, PayResource(r, k), m.index, |(CorruptHook), UseEffectAction(f, CorruptHook, then)).as(m.$, "with", r -> k)
                            .!(Influence(m.index).$.%(_.faction == f).num <= f.rivals./(e => Influence(m.index).$.%(_.faction == e).num).maxOr(0), "not enough influence")
                    )
                }
                .cancel

        // CORDIAL
        case SecureAction(f, x, n, effect, then) if game.politics.has(CordialPolitics) && game.cordialSuit.none && Market(n).$.starting.exists(_.is[GuildCard]) =>
            game.cordialSuit = Market(n).$.starting./~(_.as[GuildCard])./(_.suit)

            TryAgain

        case CaptureAgentsCourtCardAction(f, n, then) if game.politics.has(CordialPolitics) && game.cordialSuit.any && game.cordialAsked.not =>
            game.cordialAsked = true

            val l = factions.%(e => e != f && Influence(n).$.exists(_.faction == e))

            CordialAskAction(f, n, l, CaptureAgentsCourtCardAction(f, n, then))

        case CordialAskAction(f, n, Nil, then) =>
            then

        case CordialAskAction(f, n, l, then) =>
            val e = l.head
            val r = game.cordialSuit.get
            val next = CordialAskAction(f, n, l.drop(1), then)

            val res = e.spendable.resources.%<(_.is(r))

            if (res.any)
                Ask(e).group(CordialPolitics.valueOn, "keep agents on the card by giving", f, ResourceRef(r, None))
                    .each(res) { case (x, k) => CordialPayAction(f, e, n, x, next).as("Give", x -> k) }
                    .skip(next)
            else
                Then(next)

        case CordialPayAction(f, e, n, r, then) =>
            f.take(r)

            game.cordialKept :+= e

            e.log("gave", r, "to", f, "to keep their agents")

            AdjustResourcesAction(then)

        case CaptureAgentsCourtCardAction(f, n, then) if game.cordialAsked =>
            val kept = game.cordialKept

            game.cordialAsked = false
            game.cordialKept = $
            game.cordialSuit = None

            Influence(n).$.foreach { u =>
                if (u.faction == f)
                    u --> f.reserve
                else
                if (u.faction.as[Faction].exists(kept.has).not) {
                    u --> f.captives

                    f.log("captured", u)
                }
            }

            Then(then)

        // BLOODY
        case TaxAction(f, x, effect, s, c, loyal, then) if game.politics.has(BloodyPolitics) && loyal.not && then.is[BloodyAskAction].not =>
            TaxAction(f, x, effect, s, c, loyal, BloodyAskAction(f, f.captives.$, then))

        case SecureAction(f, x, n, effect, then) if game.politics.has(BloodyPolitics) && then.is[BloodyAskAction].not =>
            SecureAction(f, x, n, effect, BloodyAskAction(f, f.captives.$, then))

        case BloodyAskAction(f, before, then) =>
            val l = f.captives.$.diff(before)

            if (l.any)
                Ask(f).group(BloodyPolitics.valueOn)
                    .add(BloodyTrophyAction(f, l, then).as("Take", l.comma, "as Trophies"))
                    .skip(then)
            else
                Then(then)

        case BloodyTrophyAction(f, l, then) =>
            l.foreach(u => u --> f.trophies)

            f.log("took", l.comma, "as Trophies")

            then

        // PRAGMATIC
        case SecureAction(f, x, n, effect, then) if game.politics.has(PragmaticPolitics) && effect.has(PragmaticPolitics).not =>
            val others = game.market.%(_.index != n).%(m => m.any && Influence(m.index).$.none)

            Ask(f).group(PragmaticPolitics.valueOn)
                .add(SecureAction(f, x, n, |(PragmaticPolitics), then).as("Secure", Market(n).$))
                .add(PragmaticAction(f, x, n, game.court.$.starting, then).as("Secure the top court card", game.court.$.starting).!(game.court.none))
                .each(others)(m => PragmaticAction(f, x, n, m.$.starting, then).as("Secure", m.$))

        case PragmaticAction(f, x, n, Some(c), then) =>
            f.pay(x)

            Influence(n).$.%(_.faction == f).foreach(u => u --> f.reserve)

            f.log("secured", c, "instead, returning their agents", x)

            f.secured ++= c.as[GuildCard]

            val lane = game.market.%(_.has(c)).starting./(_.index).|(game.extraMarket.index)

            if (game.court.has(c))
                game.court --> c --> game.extraMarket

            GainCourtCardAction(f, c, lane, true, ReplenishMarketAction(then))

        // CONNIVING
        case ShiftMainAction(f, x, then) =>
            val l = game.market.%(m => Influence(m.index).$.exists(_.faction == f))

            Ask(f).group("Shift".hl, x)
                .some(l)(m => game.market.%(o => (o.index - m.index).abs == 1).%(_.any)./(o => ShiftAction(f, x, m.index, o.index, then).as(m.$, "to", o.$)))
                .cancel

        case ShiftAction(f, x, from, to, then) =>
            f.pay(x)

            val l = Influence(from).$.%(_.faction == f)

            l --> Influence(to)

            f.log("shifted", l.comma, "to", Market(to).$)

            then

        // THE CURRENT
        case CleanUpChapterAction(then) if game.currentFlow.any && game.currentChapter < game.chapter =>
            game.currentChapter = game.chapter

            val cw = game.currentFlow.get

            factions.foreach { f =>
                systems.%!(_.gate).foreach { s =>
                    val l = f.at(s).ships.damaged

                    if (l.any) {
                        l --> System(s.cluster, Gate)

                        f.log("drifted", l.comma, "from", s, "to", System(s.cluster, Gate))
                    }
                }
            }

            val moves = systems.%(_.gate)./(s => s -> factions./~(_.at(s).ships))

            moves.foreach { case (s, l) =>
                if (l.any) {
                    val d = Politics.nextGate(s, cw)

                    l --> d

                    log("The Current".hh, "moved", l.comma, "from", s, "to", d)
                }
            }

            CleanUpChapterAction(then)

        // PSIONIC STORM
        case StormTaxAction(f, x, then) =>
            f.pay(x)

            f.used :+= StormHook

            f.gain(Psionic, $("from the", "Psionic Storm".hh))

            AdjustResourcesAction(then)

        case CleanUpChapterAction(then) if game.storm.any && game.stormChapter < game.chapter =>
            game.stormChapter = game.chapter

            Random[Int]($(1, 2, 3, 4, 5, 6), StormRolledAction(_, CleanUpChapterAction(then)))

        case StormRolledAction(n, then) =>
            val s = game.storm.get

            log("The", "Psionic Storm".hh, "rolled", n.hlb)

            if (n > Supply(Psionic).num) {
                systems.%(_.cluster == s.cluster).foreach { t =>
                    factions.foreach { f =>
                        f.at(t).ships.foreach { u =>
                            if (f.damaged.has(u)) {
                                f.damaged :-= u

                                u --> f.reserve

                                f.log("lost", u, "in", t)
                            }
                            else {
                                f.damaged :+= u

                                f.log("had", u, "damaged in", t)
                            }
                        }
                    }
                }
            }

            game.storm = |(Politics.nextGate(s, true))

            log("The", "Psionic Storm".hh, "moved to", game.storm.get)

            factions.foreach { f =>
                val l = f.spendable.resources.lefts.%(_.is(Psionic))

                if (l.any) {
                    l.foreach(r => r --> r.supply)

                    f.log("discarded", l.comma)
                }
            }

            then

        // THE VOID
        case VoidTaxMainAction(f, x, then) =>
            Ask(f).group("Tax the", "Void".hl, x)
                .each(Resources.all)(r => VoidTaxAction(f, x, r, then).as("Gain", ResourceRef(r, None)).!(game.available(r).not))
                .cancel

        case VoidTaxAction(f, x, r, then) =>
            f.pay(x)

            f.used :+= VoidHook

            f.gain(r, $("from the", "Void".hl))

            AdjustResourcesAction(then)

        case CleanUpChapterAction(then) if game.voided.any && game.voidChapter < game.chapter =>
            game.voidChapter = game.chapter

            Random[Int]($(1, 2, 3, 4, 5, 6), VoidRolledAction(_, CleanUpChapterAction(then)))

        case VoidRolledAction(n, then) =>
            log("The", "Void".hl, "rolled", n.hlb)

            Politics.voidHub.foreach { hub =>
                factions.foreach { f =>
                    val l = VoidShips.$.%(_.faction == f).take(n)

                    if (l.any) {
                        l --> hub

                        f.log("returned", l.comma, "from the", "Void".hl)
                    }
                }
            }

            val pp = Politics.planetsClockwise
            val cw = n % 2 == 0
            val l = pp.%!(game.voided.has)

            if (l.any && game.voided.num < 5) {
                val start = pp.indexOf(game.voided.last)
                val order = cw.?(pp.drop(start + 1) ++ pp.take(start + 1)).|((pp.take(start) ++ pp.drop(start)).reverse ++ $)
                val s = order.%!(game.voided.has).first

                game.voided :+= s

                log("The", "Void".hl, "covered", s)

                game.colors.foreach { e =>
                    e.at(s).buildings.foreach { u =>
                        u --> e.reserve

                        e.damaged :-= u

                        log(u, "was destroyed by the", "Void".hl)
                    }

                    e.as[Faction].foreach(_.recalculateSlots())
                }

                Politics.voidHub.foreach { hub =>
                    game.colors.foreach { e =>
                        val l = e.at(s).ships

                        if (l.any)
                            l --> hub
                    }
                }
            }

            AdjustResourcesAction(then)

        // ...
        case _ => UnknownContinue
    }
}
