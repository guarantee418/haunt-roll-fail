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


// Beyond the Reach: the second base game Court deck (BC 01-31 of the kit, images court/lv01-lv31).
// Played with the "Second Court Deck" option, or partly through the Reach Politics.
// Readings where the cards leave room are listed in arcs/RULES-REACH.md.

case object MaterialSmuggler  extends GuildEffect("Material Smuggler", Material, 1)
case object MaterialSpeculator extends GuildEffect("Material Speculator", Material, 3)
case object LaborBoss         extends GuildEffect("Labor Boss",        Material, 2)
case object FixerCrew         extends GuildEffect("Fixer Crew",        Material, 2)
case object AutoClerk         extends GuildEffect("AutoClerk",         Material, 2)
case object FuelSmuggler      extends GuildEffect("Fuel Smuggler",     Fuel,     1)
case object FuelSpeculator    extends GuildEffect("Fuel Speculator",   Fuel,     3)
case object DustDealer        extends GuildEffect("Dust Dealer",       Fuel,     2)
case object LogisticsChief    extends GuildEffect("Logistics Chief",   Fuel,     3)
case object ElitePilots       extends GuildEffect("Elite Pilots",      Fuel,     2)
case object UnderworldGoons   extends GuildEffect("Underworld Goons",  Weapon,   1)
case object CourtSergeant     extends GuildEffect("Court Sergeant",    Weapon,   2)
case object MercenaryOutfit   extends GuildEffect("Mercenary Outfit",  Weapon,   2)
case object DataEater         extends GuildEffect("Data Eater",        Weapon,   2)
case object PillagerGang      extends GuildEffect("Pillager Gang",     Weapon,   2)
case object Whisperers        extends GuildEffect("Whisperers",        Psionic,  3)
case object PsionicAuditor    extends GuildEffect("Psionic Auditor",   Psionic,  1)
case object Brainwasher       extends GuildEffect("Brainwasher",       Psionic,  3)
case object BlissMonger       extends GuildEffect("Bliss Monger",      Psionic,  3)
case object VoiceOfTriumph    extends GuildEffect("Voice of Triumph",  Psionic,  1)
case object Seeker            extends GuildEffect("Seeker",            Relic,    2)
case object ParadeMasters     extends GuildEffect("Parade-Masters",    Relic,    3)
case object Supplicants       extends GuildEffect("Supplicants",       Relic,    1)
case object Highborn          extends GuildEffect("Highborn",          Relic,    3)
case object RelicAuditor      extends GuildEffect("Relic Auditor",     Relic,    1)
case object WarPropaganda     extends VoxEffect  ("War Propaganda")
case object PeaceTalks        extends VoxEffect  ("Peace Talks")
case object TaxRiots          extends VoxEffect  ("Tax Riots")
case object StarportStrikes   extends VoxEffect  ("Starport Strikes")
case object SweepingProtests  extends VoxEffect  ("Sweeping Protests")
case object KeepersJubilee    extends VoxEffect  ("Keepers' Jubilee")

object ReachCards {
    def reach = $(
        GuildCard("lv01", MaterialSmuggler  ),
        GuildCard("lv02", MaterialSpeculator),
        GuildCard("lv03", LaborBoss         ),
        GuildCard("lv04", FixerCrew         ),
        GuildCard("lv05", AutoClerk         ),
        GuildCard("lv06", FuelSmuggler      ),
        GuildCard("lv07", FuelSpeculator    ),
        GuildCard("lv08", DustDealer        ),
        GuildCard("lv09", LogisticsChief    ),
        GuildCard("lv10", ElitePilots       ),
        GuildCard("lv11", UnderworldGoons   ),
        GuildCard("lv12", CourtSergeant     ),
        GuildCard("lv13", MercenaryOutfit   ),
        GuildCard("lv14", DataEater         ),
        GuildCard("lv15", PillagerGang      ),
        GuildCard("lv16", Whisperers        ),
        GuildCard("lv17", PsionicAuditor    ),
        GuildCard("lv18", Brainwasher       ),
        GuildCard("lv19", BlissMonger       ),
        GuildCard("lv20", VoiceOfTriumph    ),
        GuildCard("lv21", Seeker            ),
        GuildCard("lv22", ParadeMasters     ),
        GuildCard("lv23", Supplicants       ),
        GuildCard("lv24", Highborn          ),
        GuildCard("lv25", RelicAuditor      ),
        VoxCard("lv26", WarPropaganda       ),
        VoxCard("lv27", PeaceTalks          ),
        VoxCard("lv28", TaxRiots            ),
        VoxCard("lv29", StarportStrikes     ),
        VoxCard("lv30", SweepingProtests    ),
        VoxCard("lv31", KeepersJubilee      ),
    )

    def ids = reach./(_.id)
}

case object SupplicantsSlot extends ReachCourtLocation

// Marks a hook as asked this turn, so it isn't asked twice
case object PassHook extends Effect
case object SeizeHook extends Effect
case object OutrageHook extends Effect
case object PillagerHook extends Effect
case object ElitePilotsHook extends Effect
case object FixerCrewHook extends Effect
case object ScavengerHook extends Effect

case class SmuggleAction(self : Faction, cost : Cost, r : Resource, effect : GuildEffect, then : ForcedAction) extends ForcedAction
case class RecruitDamagedMainAction(self : Faction, cost : Cost, r : Resource, effect : GuildEffect, then : ForcedAction) extends ForcedAction with Soft
case class RecruitDamagedAction(self : Faction, cost : Cost, s : System, effect : GuildEffect, then : ForcedAction) extends ForcedAction
case class HijackMainAction(self : Faction, cost : Cost, then : ForcedAction) extends ForcedAction with Soft
case class HijackGainAction(self : Faction, cost : Cost, then : ForcedAction) extends ForcedAction
case class WhisperMainAction(self : Faction, cost : Cost, then : ForcedAction) extends ForcedAction with Soft
case class WhisperAction(self : Faction, cost : Cost, e : Faction, then : ForcedAction) extends ForcedAction
case class DustDealerMainAction(self : Faction, then : ForcedAction) extends ForcedAction with Soft
case class DustDealerGainAction(self : Faction, r : Resource, then : ForcedAction) extends ForcedAction
case class StealSuitMainAction(self : Faction, r : Resource, then : ForcedAction) extends ForcedAction with Soft

case class ReachSeizedAction(self : Faction, then : ForcedAction) extends ForcedAction with Soft
case class SpeculateAction(self : Faction, c : GuildCard, r : Resource, then : ForcedAction) extends ForcedAction
case class SergeantMainAction(self : Faction, c : GuildCard, then : ForcedAction) extends ForcedAction with Soft
case class SergeantAction(self : Faction, c : GuildCard, n : Int, then : ForcedAction) extends ForcedAction
case class BrainwashMainAction(self : Faction, c : GuildCard, then : ForcedAction) extends ForcedAction with Soft
case class BrainwashAction(self : Faction, c : GuildCard, s : System, u : Figure, then : ForcedAction) extends ForcedAction
case class TriumphMainAction(self : Faction, c : GuildCard, then : ForcedAction) extends ForcedAction with Soft
case class TriumphAction(self : Faction, c : GuildCard, a : Ambition, then : ForcedAction) extends ForcedAction
case class TriumphDoneAction(self : Faction, a : Ambition, then : ForcedAction) extends ForcedAction

case class ReachSeizeWithAction(self : Faction, c : |[GuildCard], effect : Effect, then : ForcedAction) extends ForcedAction

case class LogisticsMainAction(self : Faction, c : GuildCard, then : ForcedAction) extends ForcedAction with Soft
case class LogisticsGatherAction(self : Faction, c : GuildCard, from : System, to : System, then : ForcedAction) extends ForcedAction
case class LogisticsDoneAction(self : Faction, then : ForcedAction) extends ForcedAction
case class HighbornMainAction(self : Faction, c : GuildCard, n : Int, then : ForcedAction) extends ForcedAction with Soft
case class HighbornGainAction(self : Faction, r : Resource, n : Int, then : ForcedAction) extends ForcedAction
case class HighbornDeclareAction(self : Faction, then : ForcedAction) extends ForcedAction

case class FixerCrewAction(self : Faction, c : GuildCard, s : System, then : ForcedAction) extends ForcedAction
case class ElitePilotsMainAction(self : Faction, s : System, then : ForcedAction) extends ForcedAction with Soft
case class ElitePilotsAction(self : Faction, s : System, d : System, l : $[Figure], then : ForcedAction) extends ForcedAction

case class BlissAction(self : Faction, c : GuildCard, r : Resource, then : ForcedAction) extends ForcedAction

case class AuditorGainAction(self : Faction, r : Resource, e : GuildEffect, then : ForcedAction) extends ForcedAction
case class SeekerAction(self : Faction, then : ForcedAction) extends ForcedAction
case class SupplicantsAction(self : Faction, c : GuildCard, then : ForcedAction) extends ForcedAction

case class WarPropagandaMainAction(self : Faction, v : VoxCard, then : ForcedAction) extends ForcedAction with Soft
case class WarPropagandaAction(self : Faction, e : |[Faction], c : GuildCard, then : ForcedAction) extends ForcedAction
case class WarPropagandaDeckAction(self : Faction, c : GuildCard, then : ForcedAction) extends ForcedAction
case class ReachVoxDoneAction(self : Faction, v : VoxCard, then : ForcedAction) extends ForcedAction
case class TaxAllAction(self : Faction, l : $[Figure], then : ForcedAction) extends ForcedAction
case class BuildEachStarportAction(self : Faction, then : ForcedAction) extends ForcedAction
case class SetupAfterVoxRevealAction(then : ForcedAction) extends ForcedAction with SkipValidate
case class RevealVoxAction(l : $[VoxCard], then : ForcedAction) extends ForcedAction


object Reach {
    def inCourt(e : VoxEffect)(implicit game : Game) = game.market.exists(_.$.exists(_.as[VoxCard].?(_.effect == e)))

    def guildCard(f : Faction, e : GuildEffect)(implicit game : Game) : |[GuildCard] = f.loyal./~(_.as[GuildCard]).%(_.effect == e).%!(f.secured.has).starting

    def can(f : Faction, e : GuildEffect)(implicit game : Game) = f.canUseGuildActions && guildCard(f, e).any

    // Discards the card when its "Discard this if" happens
    def discardIf(f : Faction, l : $[GuildEffect], why : Elem)(implicit game : Game) {
        f.loyal./~(_.as[GuildCard]).%(c => l.has(c.effect)).foreach { c =>
            f.loyal --> c --> game.discourt

            f.log("discarded", c, why)
        }

        f.recalculateSlots()
    }

    def onDeclare(f : Faction, a : Ambition)(implicit game : Game) {
        a @@ {
            case Tycoon => discardIf(f, $(MaterialSpeculator, FuelSpeculator), "declaring".spn ~ " " ~ Tycoon.elem)
            case Tyrant => discardIf(f, $(Whisperers), "declaring".spn ~ " " ~ Tyrant.elem)
            case Warlord => discardIf(f, $(BlissMonger), "declaring".spn ~ " " ~ Warlord.elem)
            case Empath => discardIf(f, $(ParadeMasters, Highborn), "declaring".spn ~ " " ~ Empath.elem)
            case _ =>
        }
    }

    // Vox cards that let anyone declare an ambition with any card number
    def anyNumber(implicit game : Game) : $[Ambition] =
        inCourt(WarPropaganda).$(Warlord) ++ inCourt(PeaceTalks).$(Empath) ++ inCourt(KeepersJubilee).$(Keeper) ++ Bosses.anyNumber.diff(inCourt(WarPropaganda).$(Warlord))

    def lowestMarker(f : Faction, a : Ambition)(implicit game : Game) : Boolean =
        inCourt(SweepingProtests) ||
        (a == Keeper && f.rivals.exists(_.hasArtifact(CrystalEgg))) ||
        (a == Empath && f.rivals.exists(_.hasArtifact(SoulWaters))) ||
        (a.in(Warlord, Tyrant) && f.rivals.exists(_.hasArtifact(GlassDiadem)))

    def starportsDamaged(implicit game : Game) = Radicals.starportStrikes

    def seizeOptions(f : Faction)(implicit game : Game) : $[(Effect, |[GuildCard])] = {
        if (game.seized.any || f.used.has(SeizeHook))
            return $

        val l = f.played.single

        (can(f, MercenaryOutfit) && f.pivot).$((MercenaryOutfit : Effect, guildCard(f, MercenaryOutfit))) ++
        (can(f, DataEater) && f.copy).$((DataEater : Effect, guildCard(f, DataEater))) ++
        (can(f, LaborBoss) && f.pivot && l.exists(_.suit == Construction)).$((LaborBoss : Effect, None)) ++
        (f.hasTrait(Crafty) && (f.pivot || f.copy) && game.lead.any && f.hand.exists(d => d.as[ActionCard].exists(d => d.suit.sub.has(game.lead.get.suit) && d.strength > game.lead.get.strength))).$((Crafty : Effect, None))
    }

    def onSeize(f : Faction)(implicit game : Game) : Boolean =
        $(MaterialSpeculator, FuelSpeculator, CourtSergeant, Brainwasher, VoiceOfTriumph).exists(can(f, _)) ||
        f.hasArtifact(VoidKey) ||
        (f.hasTrait(Calculating) && f.loyal.of[GuildCard].%!(f.secured.has).any) ||
        Spymasters.canExpose(f)

    def seized(f : Faction, then : ForcedAction)(implicit game : Game) : ForcedAction =
        onSeize(f).?(ReachSeizedAction(f, then)).|(then)

    def moveAlt(f : Faction, x : Cost, then : ForcedAction)(implicit builder : ActionCollector, group : Elem, game : Game) {
        if (can(f, MaterialSmuggler))
            + SmuggleAction(f, x, Material, MaterialSmuggler, then).as("Smuggle".styled(f), x)(group).!(game.available(Material).not, "none in supply")

        if (can(f, FuelSmuggler))
            + SmuggleAction(f, x, Fuel, FuelSmuggler, then).as("Siphon".styled(f), x)(group).!(game.available(Fuel).not, "none in supply")

        if (game.politics.has(ConnivingPolitics))
            + ShiftMainAction(f, x, then).as("Shift".styled(f), x)(group).!(game.market.exists(m => Influence(m.index).$.exists(_.faction == f)).not, "no agents in court")
    }

    def influenceAlt(f : Faction, x : Cost, then : ForcedAction)(implicit builder : ActionCollector, group : Elem, game : Game) {
        if (can(f, MaterialSmuggler))
            + RecruitDamagedMainAction(f, x, Material, MaterialSmuggler, then).as("Recruit".styled(f), "at a", Material, "planet", x)(group).!(f.pool(Ship).not, "no ships")

        if (can(f, FuelSmuggler))
            + RecruitDamagedMainAction(f, x, Fuel, FuelSmuggler, then).as("Recruit".styled(f), "at a", Fuel, "planet", x)(group).!(f.pool(Ship).not, "no ships")
    }

    def battleAlt(f : Faction, x : Cost, then : ForcedAction)(implicit builder : ActionCollector, group : Elem, game : Game) {
        if (can(f, UnderworldGoons))
            + HijackMainAction(f, x, then).as("Hijack".styled(f), x)(group)
    }

    def secureAlt(f : Faction, x : Cost, then : ForcedAction)(implicit builder : ActionCollector, group : Elem, game : Game) {
        if (can(f, Whisperers)) {
            val l = f.rivals.%(e => e.captives.$.exists(_.faction == f)).%(_.pool(Agent))

            + WhisperMainAction(f, x, then).as("Whisper".styled(f), x)(group).!(l.none, "no rival holds your agents")
        }
    }

    def buildAlt(f : Faction, x : Cost, then : ForcedAction)(implicit builder : ActionCollector, group : Elem, game : Game) {
        if (game.vaults) {
            val l = systems.%(f.rules).%(s => Free.at(s).cities.fresh.any)

            if (l.any && ArtifactRow.$.any)
                + UnearthMainAction(f, x, then).as("Unearth".styled(f), x)(group)
        }
    }

    def prelude(f : Faction, then : ForcedAction)(implicit builder : ActionCollector, group : Elem, game : Game) {
        def discard(e : GuildEffect) : ForcedAction = DiscardPreludeGuildCardAction(f, guildCard(f, e).get, then)

        if (f.canPrelude(DustDealer))
            + DustDealerMainAction(f, discard(DustDealer)).as("Gain", ResourceRef(Material, None), "and", ResourceRef(Fuel, None))(DustDealer)

        if (f.canPrelude(PsionicAuditor))
            + StealSuitMainAction(f, Psionic, discard(PsionicAuditor)).as("Steal", ResourceRef(Psionic, None), "or a", Psionic, "card")(PsionicAuditor)

        if (f.canPrelude(RelicAuditor))
            + StealSuitMainAction(f, Relic, discard(RelicAuditor)).as("Steal", ResourceRef(Relic, None), "or a", Relic, "card")(RelicAuditor)

        systems.%(r => f.rules(r)).some.foreach { l =>
            $(UnderworldGoons, CourtSergeant, MercenaryOutfit, DataEater, PillagerGang).foreach { c =>
                if (f.canPrelude(c))
                    + ShipsInSystemMainAction(f, l, discard(c)).as("Place", 3.hlb, Ship.sof(f), "in a controlled system")(c).!(f.pool(Ship).not, "no ships")
            }
        }

        // SPIES: infiltrate once in Prelude
        Spymasters.prelude(f, then)

        // NECTAR DEALER
        Socialites.prelude(f, then)

        // CORRUPT POLITICS: spend a resource to secure a Guild card of matching suit
        if (game.politics.has(CorruptPolitics) && f.used.has(CorruptHook).not)
            + CorruptSecureMainAction(f, then).as("Secure a Guild card with a resource of its suit")(CorruptPolitics.valueOn)

        // ARTIFACTS
        if (f.hasArtifact(HeraldsTrumpet) && f.used.has(HeraldsTrumpet).not && game.trumpetUsed.has(f).not && game.ambitionable.any)
            + TrumpetMainAction(f, then).as("Declare and score all ambitions")(HeraldsTrumpet)
    }

    def ambitionDeclared(f : Faction, a : Ambition, used : $[Effect], then : ForcedAction, ask : Ask)(implicit game : Game) : Ask = {
        var q = ask

        def again(e : Effect) = AmbitionDeclaredAction(f, a, used :+ e, then)

        if (can(f, PsionicAuditor) && used.has(PsionicAuditor).not)
            q = q.add(AuditorGainAction(f, Psionic, PsionicAuditor, again(PsionicAuditor)).as("Gain", ResourceRef(Psionic, None))(PsionicAuditor).!(game.available(Psionic).not, "not in supply"))

        if (can(f, RelicAuditor) && used.has(RelicAuditor).not)
            q = q.add(AuditorGainAction(f, Relic, RelicAuditor, again(RelicAuditor)).as("Gain", ResourceRef(Relic, None))(RelicAuditor).!(game.available(Relic).not, "not in supply"))

        if (can(f, Seeker) && used.has(Seeker).not)
            q = q.add(SeekerAction(f, again(Seeker)).as("Draw and gain the top court card")(Seeker).!(game.court.none, "deck empty"))

        if (can(f, Supplicants) && used.has(Supplicants).not && f.lead && game.supplicants.none)
            q = q.add(SupplicantsAction(f, guildCard(f, Supplicants).get, again(Supplicants)).as("Rivals cannot Surpass this round")(Supplicants))

        q = Vaults.ambitionDeclared(f, a, used, then, q)

        q
    }

    def postBattle(f : Faction, s : System, used : $[Effect])(implicit game : Game) : $[Effect] =
        (can(f, FixerCrew) && f.at(s).ships.damaged.any).$(FixerCrewHook) ++
        (can(f, ElitePilots) && f.at(s).ships.fresh.any).$(ElitePilotsHook) ++
        (f.hasTrait(Scrappy)).$(ScavengerHook)
}


object ReachCourtExpansion extends Expansion {
    def perform(action : Action, soft : Void)(implicit game : Game) = action @@ {
        // STOLEN SMUGGLERS AND GOONS
        case StealGuildCardAction(f, e, c @ GuildCard(_, MaterialSmuggler | FuelSmuggler | UnderworldGoons), then) =>
            e.loyal --> c --> game.court

            e.recalculateSlots()

            f.log("stole", c, "and shuffled it into the court deck")

            ShuffleCourtDeckAction(then)

        // SMUGGLE, SIPHON
        case SmuggleAction(f, x, r, e, then) =>
            f.pay(x)

            f.gain(r, $("with", e))

            AdjustResourcesAction(then)

        // RECRUIT
        case RecruitDamagedMainAction(f, x, r, e, then) =>
            Ask(f).group("Recruit".hl, "with", e, x)
                .each(systems.%!(_.gate).%(game.resources(_).has(r)))(s => RecruitDamagedAction(f, x, s, e, then).as(s))
                .cancel

        case RecruitDamagedAction(f, x, s, e, then) =>
            f.pay(x)

            val u = f.reserve --> Ship.of(f)

            f.damaged :+= u

            u --> s

            f.log("placed", u, "damaged in", s, "with", e, x)

            then

        // HIJACK
        case HijackMainAction(f, x, then) =>
            Ask(f).group("Hijack".hl, x)
                .add(HijackGainAction(f, x, then).as("Gain", ResourceRef(Weapon, None)).!(game.available(Weapon).not, "not in supply"))
                .add(StealResourceMainAction(f, |(Weapon), $(CancelAction), PayCostAction(f, x, AdjustResourcesAction(then))).as("Steal", ResourceRef(Weapon, None)).!(f.rivals.exists(_.hasStealable(f, Weapon)).not, "none to steal"))
                .cancel

        case HijackGainAction(f, x, then) =>
            f.pay(x)

            f.gain(Weapon, $("with", UnderworldGoons))

            AdjustResourcesAction(then)

        // WHISPER
        case WhisperMainAction(f, x, then) =>
            Ask(f).group("Whisper".hl, x)
                .each(f.rivals.%(e => e.captives.$.exists(_.faction == f)))(e => WhisperAction(f, x, e, then).as(e).!(e.pool(Agent).not, "no agents"))
                .cancel

        case WhisperAction(f, x, e, then) =>
            f.pay(x)

            e.reserve --> Agent --> f.captives

            f.log("captured", Agent.of(e), "with", Whisperers, x)

            then

        // DUST DEALER
        case DustDealerMainAction(f, then) =>
            val room = f.spendable.%(s => s.canHoldMore).num

            Ask(f).group(DustDealer, "fill empty slots")
                .add(DustDealerGainAction(f, Material, DustDealerMainAction(f, then)).as("Gain", ResourceRef(Material, None)).!(game.available(Material).not || room == 0))
                .add(DustDealerGainAction(f, Fuel, DustDealerMainAction(f, then)).as("Gain", ResourceRef(Fuel, None)).!(game.available(Fuel).not || room == 0))
                .done(AdjustResourcesAction(then))

        case DustDealerGainAction(f, r, then) =>
            f.gain(r, $("with", DustDealer))

            then

        // AUDITORS
        case StealSuitMainAction(f, r, then) =>
            Ask(f).group("Steal", ResourceRef(r, None), "or a", r, "card")
                .add(StealResourceMainAction(f, |(r), $(CancelAction), AdjustResourcesAction(then)).as("Steal", ResourceRef(r, None)).!(f.rivals.exists(_.hasStealable(f, r)).not))
                .some(f.rivals)(e => e.loyal.of[GuildCard].%(_.suit == r)./(c => StealGuildCardAction(f, e, c, then).as("Steal", c, "from", e).!(c.keys >= 999, "protected")))
                .cancel

        case AuditorGainAction(f, r, e, then) =>
            f.gain(r, $("with", e))

            AdjustResourcesAction(then)

        // SEEKER
        case SeekerAction(f, then) =>
            val c = game.court.first

            c --> game.extraMarket

            f.log("drew", c, "with", Seeker)

            val discard = c.as[GuildCard].exists(c => f.loyal.of[GuildCard].exists(o => o.suit == c.suit && o.effect != Seeker))

            val next = discard.?(DiscardPreludeGuildCardAction(f, Reach.guildCard(f, Seeker).get, then)).|(then)

            GainCourtCardAction(f, c, game.extraMarket.index, false, next)

        // SUPPLICANTS
        case SupplicantsAction(f, c, then) =>
            f.loyal --> c --> SupplicantsSlot

            game.supplicants = |(f)

            f.recalculateSlots()

            f.log("placed", c, "by their action card")

            then

        // SEIZING
        case ReachSeizedAction(f, then) =>
            implicit val ask = builder

            $(MaterialSpeculator -> Material, FuelSpeculator -> Fuel).foreach { case (e, r) =>
                Reach.guildCard(f, e).%(_ => f.canUseGuildActions).foreach { c =>
                    + SpeculateAction(f, c, r, ReachSeizedAction(f, then)).as("Discard all", r, "held by rivals")(e)
                }
            }

            Reach.guildCard(f, CourtSergeant).%(_ => f.canUseGuildActions).foreach { c =>
                + SergeantMainAction(f, c, ReachSeizedAction(f, then)).as("Return rival agents from a court card")(CourtSergeant)
            }

            Reach.guildCard(f, Brainwasher).%(_ => f.canUseGuildActions).foreach { c =>
                + BrainwashMainAction(f, c, ReachSeizedAction(f, then)).as("Replace a rival city")(Brainwasher).!(f.pool(City).not, "no cities")
            }

            Reach.guildCard(f, VoiceOfTriumph).%(_ => f.canUseGuildActions).foreach { c =>
                + TriumphMainAction(f, c, ReachSeizedAction(f, then)).as("Score a declared ambition")(VoiceOfTriumph).!(game.declared.none, "none declared")
            }

            Vaults.seized(f, ReachSeizedAction(f, then))

            Spymasters.seized(f, ReachSeizedAction(f, then))

            ask(f).done(then)

        case SpeculateAction(f, c, r, then) =>
            f.loyal --> c --> game.discourt

            f.recalculateSlots()

            f.log("discarded", c)

            var n = 0

            f.rivals.foreach { e =>
                val l = e.spendable.resources.lefts.%(_.is(r))

                if (l.any) {
                    l.foreach(x => x --> x.supply)

                    e.log("discarded", l.comma)

                    n += l.num
                }
            }

            if (n > 0) {
                f.power += n

                f.log("gained", n.power)
            }

            AdjustResourcesAction(then)

        case SergeantMainAction(f, c, then) =>
            Ask(f).group(CourtSergeant, "returns rival agents from")
                .each(game.market.%(m => Influence(m.index).$.exists(_.faction != f)))(m => SergeantAction(f, c, m.index, then).as(m.$))
                .cancel

        case SergeantAction(f, c, n, then) =>
            val l = Influence(n).$.%(_.faction != f)

            l.foreach(u => u --> u.faction.reserve)

            f.log("returned", l.comma, "with", c)

            then

        case BrainwashMainAction(f, c, then) =>
            Ask(f).group(Brainwasher, "replaces a rival city")
                .some(systems)(s => f.rivals./~(_.at(s).cities)./(u => BrainwashAction(f, c, s, u, then).as(u, game.showFigure(u), "in", s)))
                .cancel

        case BrainwashAction(f, c, s, u, then) =>
            val damaged = u.faction.damaged.has(u)

            u.faction.damaged :-= u

            u --> u.faction.reserve

            val n = f.reserve --> City.of(f)

            n --> s

            if (damaged)
                f.damaged :+= n

            f.log("replaced", u, "with", n, "in", s, "with", c)

            u.faction.as[Faction].foreach(_.recalculateSlots())

            f.recalculateSlots()

            AdjustResourcesAction(then)

        case TriumphMainAction(f, c, then) =>
            Ask(f).group(VoiceOfTriumph, "scores")
                .each(game.declared.keys.$)(a => TriumphAction(f, c, a, then).as(a))
                .cancel

        case TriumphAction(f, c, a, then) =>
            f.loyal --> c --> game.discourt

            f.recalculateSlots()

            f.log("scored", a, "with", c)

            game.scoringOnly = |($(a))
            game.scoringThen = |(then)

            Then(ScoreAmbitionsAction)

        // SEIZE WITH CARDS
        case CheckSeizeAction(f, then : PrePreludeActionAction) if Reach.seizeOptions(f).any =>
            val next = CheckSeizeAction(f, then)

            Ask(f).group(f, "can seize initiative")
                .each(Reach.seizeOptions(f)) { case (e, c) =>
                    val t = e @@ {
                        case MercenaryOutfit => then.copy(pips = f.played.single./(_.pips).|(1))
                        case DataEater => then.copy(pips = game.lead.get.pips)
                        case LaborBoss => then.copy(pips = 0)
                        case _ => then
                    }

                    ReachSeizeWithAction(f, c, e, UseEffectAction(f, SeizeHook, t)).as(e @@ {
                        case LaborBoss => "Seize and spend no action pips"
                        case Crafty => "Reveal a card that could Surpass and seize"
                        case _ => "Discard to seize and use all action pips"
                    })(e)
                }
                .skip(UseEffectAction(f, SeizeHook, next))

        case ReachSeizeWithAction(f, c, e, then) =>
            c.foreach { c =>
                f.loyal --> c --> game.discourt

                f.recalculateSlots()

                f.log("discarded", c)
            }

            game.seized = |(f)

            f.log("seized the initiative with", e)

            Reach.seized(f, then)

        // PASSING THE INITIATIVE
        case PassAction(f) if f.used.has(PassHook).not && f.hand.any && factions.%(_.hand.any).num > game.passed + 1 && (Reach.can(f, LogisticsChief) || Reach.can(f, Highborn)) =>
            val next = UseEffectAction(f, PassHook, PassAction(f))

            Ask(f).group(f, "passes the initiative")
                .when(Reach.can(f, LogisticsChief))(LogisticsMainAction(f, Reach.guildCard(f, LogisticsChief).get, next).as("Gather ships at starports and build")(LogisticsChief))
                .when(Reach.can(f, Highborn))(HighbornMainAction(f, Reach.guildCard(f, Highborn).get, 3, next).as("Gain resources and declare an ambition")(Highborn))
                .skip(next)

        case LeadAction(f, d, suit) if f.used.has(PassHook) =>
            f.used :-= PassHook

            TryAgain

        case LogisticsMainAction(f, c, then) =>
            if (f.loyal.has(c)) {
                f.loyal --> c --> game.discourt

                f.recalculateSlots()

                f.log("discarded", c)
            }

            val ports = systems.%(s => f.at(s).starports.any)
            val from = systems.%(s => f.at(s).ships.any).diff(ports)

            Ask(f).group(LogisticsChief, "gathers ships")
                .some(from)(s => ports./(p => LogisticsGatherAction(f, c, s, p, LogisticsMainAction(f, c, then)).as("Ships from", s, "to", p)))
                .done(LogisticsDoneAction(f, then))

        case LogisticsGatherAction(f, c, s, p, then) =>
            val l = f.at(s).ships

            l --> p

            f.log("placed", l.comma, "from", s, "in", p)

            then

        case LogisticsDoneAction(f, then) =>
            val ports = systems.%(s => f.at(s).starports.any)

            ports.foreach { p =>
                val l = f.at(p).ships.damaged

                if (l.any) {
                    f.damaged = f.damaged.diff(l)

                    f.log("repaired", l.comma, "in", p)
                }
            }

            ports.foreach { p =>
                if (f.pool(Ship)) {
                    val u = f.reserve --> Ship.of(f)

                    if (Reach.starportsDamaged)
                        f.damaged :+= u

                    u --> p

                    f.log("built", u, "in", p, "with", LogisticsChief)
                }
            }

            then

        case HighbornMainAction(f, c, n, then) =>
            if (f.loyal.has(c)) {
                f.loyal --> c --> game.discourt

                f.recalculateSlots()

                f.log("discarded", c)
            }

            Ask(f).group(Highborn, "gain up to", n.hlb, "resources")
                .each(Resources.all)(r => HighbornGainAction(f, r, n, HighbornMainAction(f, c, n - 1, then)).as("Gain", ResourceRef(r, None)).!(game.available(r).not || n <= 0))
                .done(AdjustResourcesAction(HighbornDeclareAction(f, then)))

        case HighbornGainAction(f, r, n, then) =>
            f.gain(r, $("with", Highborn))

            then

        case HighbornDeclareAction(f, then) =>
            if (game.ambitionable.any)
                DeclareAmbitionMainAction(f, |(Highborn), game.ambitions, game.ambitionable.last, false, false, $(SkipAction(then)), then)
            else
                Then(then)

        // AFTER BATTLE
        case PostBattleAction(f, s, e, used, then) if Reach.postBattle(f, s, used).diff(used).any =>
            val l = Reach.postBattle(f, s, used).diff(used)
            val next = PostBattleAction(f, s, e, used ++ l, then)

            implicit val ask = builder

            if (l.has(FixerCrewHook))
                + FixerCrewAction(f, Reach.guildCard(f, FixerCrew).get, s, PostBattleAction(f, s, e, used :+ FixerCrewHook, then)).as("Discard to repair all ships in", s)(FixerCrew)

            if (l.has(ElitePilotsHook))
                + ElitePilotsMainAction(f, s, PostBattleAction(f, s, e, used :+ ElitePilotsHook, then)).as("Move fresh ships from", s)(ElitePilots)

            if (l.has(ScavengerHook)) {
                + GainResourcesAction(f, $(Material), PostBattleAction(f, s, e, used :+ ScavengerHook, then)).as("Gain", ResourceRef(Material, None))(Scrappy).!(game.available(Material).not)
                + GainResourcesAction(f, $(Fuel), PostBattleAction(f, s, e, used :+ ScavengerHook, then)).as("Gain", ResourceRef(Fuel, None))(Scrappy).!(game.available(Fuel).not)
            }

            ask(f).skip(next)

        case FixerCrewAction(f, c, s, then) =>
            f.loyal --> c --> game.discourt

            f.recalculateSlots()

            val l = f.at(s).ships.damaged

            f.damaged = f.damaged.diff(l)

            f.log("discarded", c, "and repaired", l.comma, "in", s)

            then

        case ElitePilotsMainAction(f, s, then) =>
            val l = f.at(s).ships.fresh

            Ask(f).group(ElitePilots, "moves fresh ships from", s)
                .each(game.connected(s))(d => ElitePilotsAction(f, s, d, l, then).as("All", l.num.hlb, "to", d))
                .some(game.connected(s))(d => (1 until l.num)./(n => ElitePilotsAction(f, s, d, l.take(n), then).as(n.hlb, "to", d)))
                .skip(then)

        case ElitePilotsAction(f, s, d, l, then) =>
            l --> d

            f.log("moved", l.comma, "from", s, "to", d, "with", ElitePilots)

            then

        // PILLAGER GANG
        case PostTaxAction(f, s, c, loyal, then) if Reach.can(f, PillagerGang) && f.used.has(PillagerGang).not && f.used.has(PillagerHook).not && c.exists(u => u.piece == City && u.faction.damaged.has(u).not) =>
            val u = c.get

            Ask(f).group(PillagerGang, "in", s)
                .add(UseEffectAction(f, PillagerGang, DealHitsAction(f, s, f, u.faction, $(u), 0, |(PillagerGang), $, TaxAction(f, NoCost, |(PillagerGang), s, c, loyal, then))).as("Damage", u, "to Tax again"))
                .skip(UseEffectAction(f, PillagerHook, PostTaxAction(f, s, c, loyal, ClearEffectAction(f, PillagerHook, then))))

        // TAX RIOTS
        case TaxAction(f, x, effect, s, c, loyal, then) if loyal && effect.has(TaxRiots).not && Radicals.taxRiots && c.exists(u => u.faction == f && u.piece == City) =>
            if (f.pool(Agent)) {
                f.reserve --> Agent --> f.captives

                f.log("placed", Agent.of(f), "in own captives due to", TaxRiots)

                TaxAction(f, x, |(TaxRiots), s, c, loyal, then)
            }
            else {
                f.log("could not tax", c, "due to", TaxRiots)

                Then(then)
            }

        // OUTRAGE
        case OutrageAction(f, r, effect, then) if f.used.has(OutrageHook).not && (Reach.can(f, BlissMonger) || f.hasGuild(Brainwasher)) =>
            Reach.discardIf(f, $(Brainwasher), "provoking".spn ~ " " ~ "Outrage".hl)

            val next = UseEffectAction(f, OutrageHook, OutrageAction(f, r, effect, ClearEffectAction(f, OutrageHook, then)))

            if (Reach.can(f, BlissMonger))
                Ask(f).group(BlissMonger, "can prevent", r, "outrage")
                    .add(BlissAction(f, Reach.guildCard(f, BlissMonger).get, r, then).as("Discard to not provoke", r, "outrage"))
                    .skip(next)
            else
                Then(next)

        case BlissAction(f, c, r, then) =>
            f.loyal --> c --> game.discourt

            f.recalculateSlots()

            f.log("discarded", c, "to not provoke", r, "outrage")

            then

        // FIVE MARKERS
        case DeclareAmbitionAction(f, a, m, zero, faithful, then) if game.ambitionable.any && m != game.ambitionable.first && Reach.lowestMarker(f, a) && game.ambitionable.has(m) =>
            DeclareAmbitionAction(f, a, game.ambitionable.first, zero, faithful, then)

        // VOX REVEALED
        case CheckCourtScrapAction(then) if game.market./~(_.$.of[VoxCard]).%(v => game.revealedVox.has(v).not).%(v => v.effect.in(TaxRiots, StarportStrikes, SweepingProtests)).any =>
            val l = game.market./~(_.$.of[VoxCard]).%(v => game.revealedVox.has(v).not).%(v => v.effect.in(TaxRiots, StarportStrikes, SweepingProtests))

            game.revealedVox ++= l

            RevealVoxAction(l, CheckCourtScrapAction(then))

        case CheckCourtScrapAction(then) if game.revealedVox.exists(v => game.market.exists(_.has(v)).not) =>
            game.revealedVox = game.revealedVox.%(v => game.market.exists(_.has(v)))

            TryAgain

        case RevealVoxAction(l, then) =>
            l.foreach { v =>
                v.effect @@ {
                    case TaxRiots =>
                        log(v, "was revealed")

                        factions.foreach { f =>
                            val l = systems./~(f.at(_).cities.fresh)

                            if (l.any) {
                                f.damaged ++= l

                                f.log("had", l.comma, "damaged")
                            }
                        }

                    case StarportStrikes =>
                        log(v, "was revealed")

                        factions.foreach { f =>
                            systems.foreach { s =>
                                val l = f.at(s).starports

                                l.foreach { u =>
                                    if (f.damaged.has(u)) {
                                        u --> f.reserve

                                        f.damaged :-= u

                                        f.log("had", u, "destroyed in", s)
                                    }
                                    else {
                                        f.damaged :+= u

                                        f.log("had", u, "damaged in", s)
                                    }
                                }
                            }

                            f.recalculateSlots()
                        }

                    case SweepingProtests =>
                        log(v, "was revealed")

                        if (game.declared.values.flatten.any) {
                            val m = game.declared.values.flatten.maxBy(_.high)

                            game.declared = game.declared.view.mapValues(_.but(m)).filter(_._2.any).toMap

                            game.ambitionable = (game.ambitionable :+ m).sortBy(_.high)

                            log(v, "returned", m, "to available markers")
                        }

                    case _ =>
                }
            }

            // before the players are set up there is nothing to adjust, and the adjustment would mark them as set up
            if (game.setupAfterVox && game.chapter == 0 && factions.exists(f => f.adjust && systems.forall(f.at(_).none)))
                then
            else
                AdjustResourcesAction(then)

        // a running game whose opening Vox skipped the players' setup: puts back the setup of each player with no pieces on the map
        case SetupAfterVoxRevealAction(then) =>
            game.voxSetupFixed = true

            if (game.chapter == 0)
                factions.%(f => systems.forall(f.at(_).none)).foreach { f =>
                    f.adjust = true

                    f.log("had not set up yet")
                }

            then

        // VOX SECURED
        case GainCourtCardAction(f, v @ VoxCard(_, WarPropaganda), lane, main, then) =>
            WarPropagandaMainAction(f, v, ReachVoxDoneAction(f, v, then))

        case WarPropagandaMainAction(f, v, then) =>
            val stolen = f.rivals./~(e => e.loyal.of[GuildCard].%(_.suit == Weapon).%(_.keys < 999)./(c => WarPropagandaAction(f, |(e), c, then).as("Steal", c, "from", e)))
            val discarded = game.discourt.of[GuildCard].%(_.suit == Weapon)./(c => WarPropagandaAction(f, None, c, then).as("Take", c, "from court discard"))

            if (stolen.any || discarded.any)
                Ask(f).group(v).add(stolen).add(discarded)
            else {
                val l = game.court.of[GuildCard].%(_.suit == Weapon)

                if (l.any)
                    Ask(f).group(v, "searches the court deck")
                        .each(l)(c => WarPropagandaDeckAction(f, c, ShuffleCourtDeckAction(then)).as("Take", c))
                else
                    Then(then)
            }

        case WarPropagandaAction(f, e, c, then) =>
            e @@ {
                case Some(e) =>
                    e.loyal --> c --> f.loyal

                    e.recalculateSlots()

                    f.log("stole", c, "from", e)

                case None =>
                    game.discourt --> c --> f.loyal

                    f.log("took", c)
            }

            f.recalculateSlots()

            then

        case WarPropagandaDeckAction(f, c, then) =>
            game.court --> c --> f.loyal

            f.recalculateSlots()

            f.log("took", c, "from the court deck")

            then

        case GainCourtCardAction(f, v @ VoxCard(_, PeaceTalks), lane, main, then) =>
            var n = 0

            factions.foreach { e =>
                val l = e.trophies.$

                if (l.any) {
                    l.foreach(u => u --> u.faction.reserve)

                    e.log("returned trophies", l.comma)

                    if (e == f)
                        n = l.num
                }
            }

            if (n > 0) {
                f.power += n

                f.log("gained", n.power, "with", v)
            }

            ReachVoxDoneAction(f, v, then)

        case GainCourtCardAction(f, v @ VoxCard(_, KeepersJubilee), lane, main, then) =>
            var n = 0

            factions.foreach { e =>
                val l = e.captives.$

                if (l.any) {
                    l.foreach(u => u --> u.faction.reserve)

                    e.log("returned captives", l.comma)

                    if (e == f)
                        n = l.num
                }
            }

            if (n > 0) {
                f.power += n

                f.log("gained", n.power, "with", v)
            }

            ReachVoxDoneAction(f, v, then)

        case GainCourtCardAction(f, v @ VoxCard(_, TaxRiots), lane, main, then) =>
            val l = systems./~(s => f.at(s).cities)

            Ask(f).group(v)
                .add(TaxAllAction(f, l, ReachVoxDoneAction(f, v, then)).as("Tax all", l.num.hlb, "Loyal cities").!(l.none))
                .skip(ReachVoxDoneAction(f, v, then))

        case TaxAllAction(f, l, then) =>
            l.reverse.foldLeft(then)((q, u) => TaxAction(f, NoCost, |(TaxRiots), u.system, |(u), true, q))

        case GainCourtCardAction(f, v @ VoxCard(_, StarportStrikes), lane, main, then) =>
            Ask(f).group(v)
                .add(BuildEachStarportAction(f, ReachVoxDoneAction(f, v, then)).as("Build a ship with each Loyal starport"))
                .skip(ReachVoxDoneAction(f, v, then))

        case BuildEachStarportAction(f, then) =>
            systems.foreach { s =>
                f.at(s).starports.foreach { p =>
                    if (f.pool(Ship)) {
                        val u = f.reserve --> Ship.of(f)

                        u --> s

                        f.log("built", u, "in", s)
                    }
                }
            }

            then

        case GainCourtCardAction(f, v @ VoxCard(_, SweepingProtests), lane, main, then) =>
            val next = ReachVoxDoneAction(f, v, then)

            if (game.ambitionable.any)
                DeclareAmbitionMainAction(f, |(SweepingProtests), game.ambitions, game.ambitionable.last, false, false, $(SkipAction(next)), next)
            else
                Then(next)

        case ReachVoxDoneAction(f, v, then) =>
            if (f.loyal.has(v))
                f.loyal --> v --> game.discourt
            else
            if (game.extraMarket.has(v))
                game.extraMarket --> v --> game.discourt
            else
                game.market.foreach { m =>
                    if (m.has(v))
                        m --> v --> game.discourt
                }

            f.recalculateSlots()

            f.log("discarded", v)

            Politics.voxSecured(f, then)

        // END OF ROUND
        case EndRoundAction if SupplicantsSlot.$.any =>
            SupplicantsSlot.$ --> game.court

            log(Supplicants, "was shuffled into the court deck")

            game.supplicants = None

            ShuffleCourtDeckAction(EndRoundAction)

        // ...
        case _ => UnknownContinue
    }
}
