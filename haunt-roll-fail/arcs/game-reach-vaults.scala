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


// Beyond the Reach: the Lost Vaults setup (two leaders, a family heirloom, Search the Archives),
// the artifacts, the leaders 17-26 and the Fated Leaders' support cards.
// Readings where the cards leave room are listed in arcs/RULES-REACH.md.

abstract class ArtifactEffect(val name : String) extends Effect with Elementary {
    def elem = name.styled(styles.titleW)
}

case object JadeBox        extends ArtifactEffect("Jade Box")
case object HegemonsScepter extends ArtifactEffect("Hegemon's Scepter")
case object VoidKey        extends ArtifactEffect("Void Key")
case object TheMonolith    extends ArtifactEffect("The Monolith")
case object CrystalEgg     extends ArtifactEffect("Crystal Egg")
case object SoulWaters     extends ArtifactEffect("Soul Waters")
case object EmperorsCrown  extends ArtifactEffect("Emperor's Crown")
case object EmperorsWrit   extends ArtifactEffect("Emperor's Writ")
case object HeraldsTrumpet extends ArtifactEffect("Herald's Trumpet")
case object AncientProphecy extends ArtifactEffect("Ancient Prophecy")
case object GlassDiadem    extends ArtifactEffect("Glass Diadem")
case object LastTestament  extends ArtifactEffect("Last Testament")

case class ArtifactCard(id : String, effect : ArtifactEffect) extends CourtCard {
    def name = effect.name
    def keys = (effect == LastTestament).?(1).|(3)
}

object Artifacts {
    def all = $(
        ArtifactCard("artifact01", JadeBox),
        ArtifactCard("artifact02", HegemonsScepter),
        ArtifactCard("artifact03", VoidKey),
        ArtifactCard("artifact04", TheMonolith),
        ArtifactCard("artifact05", CrystalEgg),
        ArtifactCard("artifact06", SoulWaters),
        ArtifactCard("artifact07", EmperorsCrown),
        ArtifactCard("artifact08", EmperorsWrit),
        ArtifactCard("artifact09", HeraldsTrumpet),
        ArtifactCard("artifact10", AncientProphecy),
        ArtifactCard("artifact11", GlassDiadem),
    )

    def testament = ArtifactCard("artifact12", LastTestament)
}

case object ArtifactDeck extends ReachCourtLocation
case object ArtifactRow extends ReachCourtLocation
case object MonolithSlot extends ReachCourtLocation
case object ArchiveLores extends ReachCourtLocation

case object ArchiveStack extends ReachDeckLocation
case object ScrappedActionCards extends ReachDeckLocation
case object ReachActionCards extends ReachDeckLocation
case object ReachCourtSupply extends ReachCourtLocation
case object ArtifactDiscard extends ReachCourtLocation
case class Heirloom(f : Faction) extends CourtLocation

case object JadeBoxSlots extends ReachResourceSlot with Elementary {
    def elem = JadeBox.elem
}

// The Firebrand's Seizing cards
case class SeizingCard(r : Resource) extends Effect with Elementary {
    def elem = (r.name + " Seizing").styled(styles.titleW)
}

case object WarProfiteering extends Effect with Elementary {
    def elem = "War Profiteering".styled(styles.titleW)
}

case object EvergreenVaults extends Effect with Elementary {
    def elem = "Evergreen Vaults".styled(styles.titleW)
}

case object Doctrine extends Effect with Elementary {
    def elem = "Doctrine".styled(styles.titleW)
}


case class LostVaultsShuffledAction(shuffled1 : $[Leader], shuffled2 : $[CourtCard], shuffled3 : $[Lore]) extends Shuffled3Action[Leader, CourtCard, Lore]
case object LostVaultsChooseAction extends ForcedAction
case class LostVaultsLeaderAction(self : Faction, l : Leader) extends ForcedAction
case object LostVaultsRevealAction extends ForcedAction
case class FatedSetupAction(self : Faction, then : ForcedAction) extends ForcedAction
case class FaithfulScrapAction(self : Faction, shuffled : $[DeckCard], then : ForcedAction) extends ShuffledAction[DeckCard]
case class DoctrineMarkersAction(self : Faction, random : Int, then : ForcedAction) extends RandomAction[Int]
case class DoctrineSideAction(self : Faction, s : Suit, then : ForcedAction) extends ForcedAction
case class SeizingActiveAction(self : Faction, r : Resource, then : ForcedAction) extends ForcedAction
case class CartelPlaceAction(self : Faction, random : Int, then : ForcedAction) extends RandomAction[Int]
case object SearchArchivesAction extends ForcedAction
case class ArchiveStackAction(shuffled : $[DeckCard]) extends ShuffledAction[DeckCard]
case class SearchArchivesNextAction(l : $[Faction]) extends ForcedAction
case class ArchiveTakeLoreAction(self : Faction, l : Lore, then : ForcedAction) extends ForcedAction
case class GatherSupportAction(self : Faction, then : ForcedAction) extends ForcedAction
case class GatherSupportDiscardAction(self : Faction, random : Lore, then : ForcedAction) extends RandomAction[Lore]
case class GatherSupportTakeAction(self : Faction, d : DeckCard, then : ForcedAction) extends ForcedAction
case object SearchArchivesDoneAction extends ForcedAction

case class MustDiscardResourceAction(self : Faction, effect : Effect, then : ForcedAction) extends ForcedAction
case class DiscardOneResourceAction(self : Faction, r : ResourceLike, effect : Effect, then : ForcedAction) extends ForcedAction
case class EmpireBuilderTaxAction(self : Faction, then : ForcedAction) extends ForcedAction
case class OracleMainAction(self : Faction, then : ForcedAction) extends ForcedAction with Soft
case class OracleDemandAction(self : Faction, e : Faction, suit : |[Suit], number : |[Int], then : ForcedAction) extends ForcedAction
case class OracleGiveAction(self : Faction, e : Faction, d : DeckCard, then : ForcedAction) extends ForcedAction
case class OracleReturnAction(self : Faction, e : Faction, then : ForcedAction) extends ForcedAction
case class CalculatingMainAction(self : Faction, then : ForcedAction) extends ForcedAction with Soft
case class CalculatingAction(self : Faction, c : GuildCard, then : ForcedAction) extends ForcedAction
case class EvergreenMainAction(self : Faction, then : ForcedAction) extends ForcedAction with Soft
case class EvergreenAction(self : Faction, r : ResourceLike, then : ForcedAction) extends ForcedAction
case class SeizingSwapAction(self : Faction, r : Resource, then : ForcedAction) extends ForcedAction

case class JadeBoxAction(self : Faction, r : Resource, then : ForcedAction) extends ForcedAction
case class ScepterAction(self : Faction, c : ArtifactCard, then : ForcedAction) extends ForcedAction
case class ScepterInfluenceAction(self : Faction, n : Int, then : ForcedAction) extends ForcedAction
case class VoidKeyAction(self : Faction, c : ArtifactCard, then : ForcedAction) extends ForcedAction
case class MonolithTuckAction(self : Faction, then : ForcedAction) extends ForcedAction
case class MonolithTakeAction(self : Faction, c : ArtifactCard, then : ForcedAction) extends ForcedAction
case class EggAction(self : Faction, c : ArtifactCard, r : Resource, n : Int, then : ForcedAction) extends ForcedAction
case class EggGainAction(self : Faction, r : Resource, n : Int, then : ForcedAction) extends ForcedAction with Soft
case class DiademAction(self : Faction, c : ArtifactCard, then : ForcedAction) extends ForcedAction with Soft
case class DiademReturnAction(self : Faction, e : Faction, trophies : Boolean, then : ForcedAction) extends ForcedAction
case class WritAction(self : Faction, a : Ambition, then : ForcedAction) extends ForcedAction
case class TrumpetMainAction(self : Faction, then : ForcedAction) extends ForcedAction
case class TrumpetScoreAction(self : Faction, then : ForcedAction) extends ForcedAction
case class ProphecyAction(self : Faction, a : Ambition, then : ForcedAction) extends ForcedAction
case class CrownStolenAction(self : Faction, then : ForcedAction) extends ForcedAction
case class StealArtifactAction(self : Faction, e : Faction, c : ArtifactCard, then : ForcedAction) extends ForcedAction
case class MonolithScrapAction(self : Faction, random : CourtCard, then : ForcedAction) extends RandomAction[CourtCard]
case class ArtifactsGainedAction(self : Faction, then : ForcedAction) extends ForcedAction

case class UnearthMainAction(self : Faction, cost : Cost, then : ForcedAction) extends ForcedAction with Soft
case class UnearthAction(self : Faction, cost : Cost, s : System, u : Figure, then : ForcedAction) extends ForcedAction
case class UnearthShuffledAction(self : Faction, s : System, u : Figure, shuffled : $[CourtCard], then : ForcedAction) extends ShuffledAction[CourtCard]
case class UnearthRolledAction(self : Faction, s : System, u : Figure, random : Boolean, then : ForcedAction) extends RandomAction[Boolean]


object Vaults {
    def leaderPool = Leaders.all ++ Leaders.reach

    // Lost Vaults: "In battle, Vaults can be the defender and add to a player's defending pieces."
    // The campaign already lets Free cities be battled.
    def defending(s : System)(implicit game : Game) : $[Figure] = (game.vaults && campaign.not).??(Free.at(s).cities)

    // A Vault joins the defending player's pieces when that player controls its system, as players control the Vaults they tax.
    def joining(e : Color, s : System)(implicit game : Game) : $[Figure] = (game.vaults && e.as[Faction].?(_.rules(s))).??(Free.at(s).cities)

    def seized(f : Faction, then : ForcedAction)(implicit builder : ActionCollector, game : Game) {
        f.loyal.of[ArtifactCard].%(_.effect == VoidKey).foreach { c =>
            + VoidKeyAction(f, c, then).as("Damage all ships")(VoidKey)
        }

        if (f.hasTrait(Calculating) && f.used.has(Calculating).not)
            + CalculatingMainAction(f, then).as("Discard a Guild card for", 3.hlb, "resources of its suit")(Calculating).!(f.loyal.of[GuildCard].%!(f.secured.has).none)
    }

    def ambitionDeclared(f : Faction, a : Ambition, used : $[Effect], then : ForcedAction, ask : Ask)(implicit game : Game) : Ask = {
        var q = ask

        def again(e : Effect) = AmbitionDeclaredAction(f, a, used :+ e, then)

        f.loyal.of[ArtifactCard].foreach { c =>
            if (used.has(c.effect).not)
                c.effect @@ {
                    case JadeBox =>
                        Resources.all.foreach { r =>
                            q = q.add(JadeBoxAction(f, r, again(JadeBox)).as("Add", ResourceRef(r, None), "to", JadeBox)(JadeBox).!(game.available(r).not))
                        }
                    case HegemonsScepter =>
                        q = q.add(ScepterAction(f, c, again(HegemonsScepter)).as("Clear Outrage and influence", game.chapter.hlb, "times")(HegemonsScepter))
                    case TheMonolith =>
                        q = q.add(MonolithTuckAction(f, again(TheMonolith)).as("Tuck the bottom Guild card")(TheMonolith).!(game.court.of[GuildCard].none))
                        q = q.add(MonolithTakeAction(f, c, again(TheMonolith)).as("Scrap for the tucked cards")(TheMonolith).!(MonolithSlot.$.none))
                    case CrystalEgg =>
                        q = q.add(EggAction(f, c, Relic, game.chapter, again(CrystalEgg)).as("Gain or steal", game.chapter.hlb, ResourceRef(Relic, None))(CrystalEgg))
                    case SoulWaters =>
                        q = q.add(EggAction(f, c, Psionic, game.chapter, again(SoulWaters)).as("Gain or steal", game.chapter.hlb, ResourceRef(Psionic, None))(SoulWaters))
                    case GlassDiadem =>
                        q = q.add(DiademAction(f, c, again(GlassDiadem)).as("Return", game.chapter.hlb, "Trophies or Captives")(GlassDiadem).!(f.rivals.exists(e => e.trophies.any || e.captives.any).not))
                    case _ =>
                }
        }

        if (f.hasTrait(Prescient) && used.has(Prescient).not)
            q = q.add(OracleMainAction(f, again(Prescient)).as("Demand a card from a player")(Prescient))

        if (f.hasTrait(EcologicalDominance) && used.has(EvergreenVaults).not)
            q = q.add(EvergreenMainAction(f, again(EvergreenVaults)).as("Place", ResourceRef(Material, None), "or", ResourceRef(Fuel, None), "in Captives")(EvergreenVaults).!(f.spendable.resources.lefts.exists(r => r.is(Material) || r.is(Fuel)).not))

        q
    }

    def onCrownDeclare(f : Faction, m : AmbitionMarker)(implicit game : Game) : |[AmbitionMarker] = {
        // A rival holds the Emperor's Crown: the highest marker is theirs
        if (f.rivals.exists(_.hasArtifact(EmperorsCrown)) && game.ambitionable.num > 1 && m == game.ambitionable.last)
            game.ambitionable.dropRight(1).lastOption
        else
            None
    }
}


object VaultsExpansion extends Expansion {
    def perform(action : Action, soft : Void)(implicit game : Game) = action @@ {
        // SETUP
        case FactionsSetupAction if options.has(LostVaultsSetup) =>
            Shuffle3[Leader, CourtCard, Lore](Vaults.leaderPool, ArtifactDeck.$, game.allLores.$.of[Lore].notOf[UnofficialLore], (a, b, c) => LostVaultsShuffledAction(a, b, c))

        case LostVaultsShuffledAction(l1, l2, l3) =>
            factions.zipWithIndex.foreach { case (f, i) =>
                f.leaderChoice = l1.drop(i * 2).take(2)

                val h = l2(i)

                ArtifactDeck --> h --> f.heirloom
            }

            ArtifactDeck --> l2.drop(factions.num) --> ArtifactDeck

            game.allLores --> l3 --> game.unusedLores

            log("Each player drew two", "Leaders".hh, "and a family heirloom", "Artifact".hh)

            LostVaultsChooseAction

        case LostVaultsChooseAction =>
            val l = factions.%(_.chosenLeader.none)

            implicit val convert = (l : Leader) => l.img

            if (l.any)
                MultiAsk(l./(f =>
                    YYSelectObjectsAction(f, f.leaderChoice)
                        .withGroup(f.elem ~ " chooses a leader, with " ~ f.heirloom.$.single./(_.elem).|(Empty))
                        .withThen(l => LostVaultsLeaderAction(f, l))(l => "Choose " ~ l.elem)("Choose")
                        .withExtras(NoLeadersAndLores)
                        .ask
                ))
            else
                Milestone(LostVaultsRevealAction)

        case LostVaultsLeaderAction(f, l) =>
            f.chosenLeader = |(l)

            f.log("chose a leader")

            LostVaultsChooseAction

        case LostVaultsRevealAction =>
            factions.foreach { f =>
                f.leader = f.chosenLeader
                f.chosenLeader = None
                f.leaderChoice = $

                f.heirloom.$.foreach { c =>
                    f.heirloom --> c --> f.loyal
                }

                f.log("revealed", f.leader.get, "and the heirloom", f.loyal.of[ArtifactCard].lastOption)
            }

            game.fatedDone = true

            val next = factions.reverse.foldLeft(LeadersFactionsSetupAction : ForcedAction)((q, f) => ArtifactsGainedAction(f, q))

            factions.%(_.leader.exists(Leaders.fated.has)).reverse.foldLeft(next)((q, f) => FatedSetupAction(f, q))

        // FATED LEADERS
        case LeadersFactionsSetupAction if game.fatedDone.not && factions.exists(_.leader.exists(Leaders.fated.has)) =>
            game.fatedDone = true

            factions.%(_.leader.exists(Leaders.fated.has)).reverse.foldLeft(LeadersFactionsSetupAction : ForcedAction)((q, f) => FatedSetupAction(f, q))

        case FatedSetupAction(f, then) =>
            f.leader.get match {
                case Lightbringer =>
                    Shuffle[DeckCard](game.deck, FaithfulScrapAction(f, _, then))

                case FirebrandLeader =>
                    Ask(f).group(ReachAblaze, "places a", "Seizing".hl, "card near the card play area")
                        .each(Resources.all)(r => SeizingActiveAction(f, r, then).as(SeizingCard(r)))

                case Edenlord =>
                    game.ambitions = game.ambitions./~ {
                        case Tyrant => $(Tyrant, Edenguard)
                        case a => $(a)
                    }

                    game.edenlord = true

                    if (game.resources.has(GreenVaultSlots).not)
                        game.resources.register(GreenVaultSlots)

                    f.log("added", Edenguard, "to the", Tyrant, "ambition box")

                    f.recalculateSlots()

                    then

                case Profiteer =>
                    Random[Int]($(0, 1, 2, 3), CartelPlaceAction(f, _, then))

                case _ =>
                    then
            }

        case FaithfulScrapAction(f, l, then) =>
            game.deck --> l.take(6) --> ScrappedActionCards

            log("Six random action cards were scrapped")

            ReachActionCards --> game.deck

            log("Six", Faithful, "cards were added to the action deck")

            (Artifacts.testament : CourtCard) --> f.loyal

            f.log("took", LastTestament)

            Random[Int](0.until(32).$, DoctrineMarkersAction(f, _, then))

        case DoctrineMarkersAction(f, n, then) =>
            game.doctrineMarkers = $(Tycoon, Tyrant, Warlord, Keeper, Empath).zipWithIndex.map { case (a, i) => a -> ((n >> i) % 2 == 0).?(Zeal).|(Wisdom) }.toMap

            game.doctrineMarkers.foreach { case (a, s) =>
                log(Doctrine, "marker on", a, "showed", s)
            }

            Ask(f).group(Doctrine, "card side")
                .add(DoctrineSideAction(f, Zeal, then).as(Zeal))
                .add(DoctrineSideAction(f, Wisdom, then).as(Wisdom))

        case DoctrineSideAction(f, s, then) =>
            game.doctrine = |(s)

            f.log("flipped the", Doctrine, "card to", s)

            then

        case SeizingActiveAction(f, r, then) =>
            game.seizing = |(r)

            f.seizingStack = Resources.all.but(r)

            f.log("placed", SeizingCard(r), "near the card play area")

            then

        case CartelPlaceAction(f, n, then) =>
            val c = ReachCourtSupply.$.first

            val top = game.court.$.take(n)
            val rest = game.court.$.drop(n)

            ReachCourtSupply --> c --> game.court

            game.court --> ((top :+ c) ++ rest) --> game.court

            game.warProfiteering = true

            f.log("shuffled", c, "into the top four cards of the court deck")

            f.log("placed", WarProfiteering, "in the", Warlord, "ambition box")

            then

        // SEARCH THE ARCHIVES
        case LeadersFactionsSetupDoneAction if options.has(LostVaultsSetup) && game.archived.not =>
            game.archived = true

            Shuffle[DeckCard](game.deck, ArchiveStackAction(_))

        case ArchiveStackAction(l) =>
            l --> game.deck

            game.deck --> l.take(factions.num - 1) --> ArchiveStack

            game.unusedLores --> game.unusedLores.$.take(factions.num) --> ArchiveLores

            log("The archives held", ArchiveLores.$.of[Lore]./(_.elem).comma)

            SearchArchivesNextAction(factions.reverse)

        case SearchArchivesNextAction(Nil) =>
            SearchArchivesDoneAction

        case SearchArchivesNextAction(l) =>
            val f = l.head
            val next = SearchArchivesNextAction(l.drop(1))

            game.current = |(f)

            YYSelectObjectsAction(f, ArchiveLores.$.of[Lore] : $[Lore])
                .withGroup(f.elem ~ " searches the archives")
                .withThen(l => ArchiveTakeLoreAction(f, l, next))(l => "Keep " ~ l.elem)("Keep")
                .withExtras(GatherSupportAction(f, next).as("Gather support".hh).!(ArchiveStack.$.none || ArchiveLores.$.none), NoLeadersAndLores)

        case ArchiveTakeLoreAction(f, l, then) =>
            ArchiveLores --> l --> f.lores

            f.recalculateSlots()

            f.log("kept", l)

            then

        case GatherSupportAction(f, then) =>
            Random[Lore](ArchiveLores.$.of[Lore], GatherSupportDiscardAction(f, _, then))

        case GatherSupportDiscardAction(f, l, then) =>
            ArchiveLores --> l --> game.unusedLores

            f.log("gathered support, discarding", l)

            YYSelectObjectsAction(f, ArchiveStack.$)
                .withGroup(f.elem ~ " draws an action card")
                .withThen(d => GatherSupportTakeAction(f, d, then))(d => "Draw " ~ d.elem)("Draw")
                .withExtras(NoHand)

        case GatherSupportTakeAction(f, d, then) =>
            ArchiveStack --> d --> f.hand

            f.log("drew an action card")

            then

        case SearchArchivesDoneAction =>
            ArchiveLores --> game.unusedLores
            ArchiveStack --> game.deck

            LeadersFactionsSetupDoneAction

        // LEADERS
        case PrePreludeActionAction(f, suit, pips) if f.copy && f.hasTrait(Pretentious) && f.used.has(Pretentious).not =>
            MustDiscardResourceAction(f, Pretentious, UseEffectAction(f, Pretentious, PrePreludeActionAction(f, suit, pips)))

        case PrePreludeActionAction(f, suit, pips) if f.pivot && f.hasTrait(Rigid) && f.used.has(Rigid).not =>
            MustDiscardResourceAction(f, Rigid, UseEffectAction(f, Rigid, PrePreludeActionAction(f, suit, pips)))

        case PrePreludeActionAction(f, suit, pips) if f.surpass && f.hasTrait(Pompous) && f.used.has(Pompous).not =>
            MustDiscardResourceAction(f, Pompous, UseEffectAction(f, Pompous, PrePreludeActionAction(f, suit, pips)))

        case PrePreludeActionAction(f, suit, pips) if f.pivot && f.hasTrait(Creative) && f.used.has(Creative).not && game.lead.any && f.played.single.exists(d => d.strength > game.lead.get.strength && d.pips > pips) =>
            f.log("used all action pips with", Creative)

            UseEffectAction(f, Creative, PrePreludeActionAction(f, suit, f.played.single.get.pips))

        case PrePreludeActionAction(f, suit, 1) if f.copy && f.hasTrait(Efficient) && f.used.has(Efficient).not =>
            f.log("took a second action with", Efficient)

            UseEffectAction(f, Efficient, PrePreludeActionAction(f, suit, 2))

        case MustDiscardResourceAction(f, e, then) =>
            val l = f.spendable.resources

            if (l.any)
                Ask(f).group(e, "discard a resource")
                    .each(l) { case (r, k) => DiscardOneResourceAction(f, r, e, then).as(r -> k) }
            else
                Then(then)

        case DiscardOneResourceAction(f, r, e, then) =>
            r.as[ResourceToken].foreach(t => t --> t.supply)

            f.log("discarded", r, "due to", e)

            then

        case BuildCityAction(f, x, s, effect, then) if f.hasTrait(EmpireBuilder) && then.is[EmpireBuilderTaxAction].not =>
            BuildCityAction(f, x, s, effect, EmpireBuilderTaxAction(f, then))

        case EmpireBuilderTaxAction(f, then) =>
            val l = systems./~(s => f.at(s).cities./(_ -> s))

            f.log("taxed all Loyal cities with", EmpireBuilder)

            l.reverse.foldLeft(then)((q, p) => TaxAction(f, NoCost, |(EmpireBuilder), p._2, |(p._1), true, q))

        case OracleMainAction(f, then) =>
            Ask(f).group(Prescient, "demand a card")
                .some(f.rivals)(e => $(Administration, Aggression, Construction, Mobilization)./(s => OracleDemandAction(f, e, |(s), None, then).as(e, s)) ++ 1.to(7)./(n => OracleDemandAction(f, e, None, |(n), then).as(e, n.hlb)))
                .skip(then)

        case OracleDemandAction(f, e, suit, number, then) =>
            f.log("demanded", suit./(_.elem).|(number.get.hlb), "card from", e)

            val l = e.hand.%(d => suit.exists(_ == d.suit) || number.exists(_ == d.strength)).%(_.is[MandateCard].not)

            if (l.any)
                YYSelectObjectsAction(e, l)
                    .withGroup(e.elem ~ " gives a card to " ~ f.elem)
                    .withThen(d => OracleGiveAction(e, f, d, OracleReturnAction(f, e, then)))(d => "Give " ~ d.elem)("Give")
                    .withExtras(NoHand)
            else {
                f.log("found no such card in", e, "hand, and peeked at it")

                MustDiscardResourceAction(f, Petulant, then)
            }

        case OracleGiveAction(f, e, d, then) =>
            f.hand --> d --> e.hand

            f.log("gave a card to", e)

            then

        case OracleReturnAction(f, e, then) =>
            YYSelectObjectsAction(f, f.hand.%(_.is[MandateCard].not))
                .withGroup(f.elem ~ " gives a card to " ~ e.elem)
                .withThen(d => OracleGiveAction(f, e, d, then))(d => "Give " ~ d.elem)("Give")
                .withExtras(NoHand, then.as("No cards").!(f.hand.%(_.is[MandateCard].not).any))

        case CalculatingMainAction(f, then) =>
            Ask(f).group(Calculating)
                .each(f.loyal.of[GuildCard].%!(f.secured.has))(c => CalculatingAction(f, c, then).as("Discard", c, "for", 3.hlb, ResourceRef(c.suit, None)))
                .cancel

        case CalculatingAction(f, c, then) =>
            f.loyal --> c --> game.discourt

            f.used :+= Calculating

            f.log("discarded", c, "with", Calculating)

            3.times(c.suit).foreach(r => f.gain(r, $))

            f.recalculateSlots()

            AdjustResourcesAction(then)

        case EvergreenMainAction(f, then) =>
            Ask(f).group(EvergreenVaults)
                .each(f.spendable.resources.%<(r => r.is(Material) || r.is(Fuel))) { case (r, k) => EvergreenAction(f, r, EvergreenMainAction(f, then)).as(r -> k) }
                .done(then)

        case EvergreenAction(f, r, then) =>
            r --> GreenVaultSlots

            f.log("placed", r, "in Captives with", EvergreenVaults)

            then

        // FIREBRAND: SEIZING CARDS
        case CleanUpChapterAction(then) if game.seizing.any && game.seizingSwapped < game.chapter =>
            game.seizingSwapped = game.chapter

            factions.%(_.hasTrait(FosteringOutrage)).%(_.seizingStack.any).single match {
                case Some(f) =>
                    log(SeizingCard(game.seizing.get), "was scrapped")

                    Ask(f).group(FosteringOutrage, "replaces the", "Seizing".hl, "card")
                        .each(f.seizingStack)(r => SeizingSwapAction(f, r, CleanUpChapterAction(then)).as(SeizingCard(r)))

                case None =>
                    if (factions.exists(_.hasTrait(FosteringOutrage))) {
                        log(SeizingCard(game.seizing.get), "was scrapped")

                        game.seizing = None
                    }

                    CleanUpChapterAction(then)
            }

        case SeizingSwapAction(f, r, then) =>
            game.seizing = |(r)

            f.seizingStack :-= r

            f.log("placed", SeizingCard(r), "near the card play area")

            then

        // ARTIFACTS
        case JadeBoxAction(f, r, then) =>
            Supply(r).first --> JadeBoxSlots

            f.log("added", r, "to", JadeBox)

            then

        case ScepterAction(f, c, then) =>
            f.loyal --> c --> ArtifactDiscard

            f.log("discarded", c)

            f.outraged = $

            f.log("cleared all Outrage")

            ScepterInfluenceAction(f, game.chapter, then)

        case ScepterInfluenceAction(f, n, then) =>
            if (n > 0 && f.pool(Agent))
                MayInfluenceAction(f, |(HegemonsScepter), ScepterInfluenceAction(f, n - 1, then))
            else
                Then(then)

        case VoidKeyAction(f, c, then) =>
            f.loyal --> c --> ArtifactDiscard

            f.log("discarded", c, "and damaged all ships")

            game.colors.foreach { e =>
                systems.foreach { s =>
                    e.at(s).ships.foreach { u =>
                        if (e.damaged.has(u)) {
                            e.damaged :-= u

                            if (e != f && e.is[Faction])
                                u --> f.trophies
                            else
                                u --> e.reserve
                        }
                        else
                            e.damaged :+= u
                    }
                }
            }

            then

        case MonolithTuckAction(f, then) =>
            val c = game.court.$.of[GuildCard].last

            game.court --> c --> MonolithSlot

            f.log("tucked", c, "under", TheMonolith)

            then

        case MonolithTakeAction(f, c, then) =>
            f.loyal --> c --> ArtifactDiscard

            val l = MonolithSlot.$

            f.log("scrapped", c, "and took", l.comma)

            l.foldLeft(then)((q, c) => GainCourtCardAction(f, c, 0, false, q))

        case EggAction(f, c, r, n, then) =>
            f.loyal --> c --> ArtifactDiscard

            f.log("discarded", c)

            EggGainAction(f, r, n, then)

        case EggGainAction(f, r, n, then) =>
            if (n <= 0)
                Then(AdjustResourcesAction(then))
            else
                Ask(f).group("Gain or steal", n.hlb, ResourceRef(r, None))
                    .add(GainResourceAction(f, r, EggGainAction(f, r, n - 1, then)).as("Gain", ResourceRef(r, None)).!(game.available(r).not))
                    .add(StealResourceMainAction(f, |(r), $(CancelAction), EggGainAction(f, r, n - 1, then)).as("Steal", ResourceRef(r, None)).!(f.rivals.exists(_.hasStealable(f, r)).not))
                    .done(AdjustResourcesAction(then))

        case DiademAction(f, c, then) =>
            Ask(f).group(GlassDiadem, "returns", game.chapter.hlb)
                .some(f.rivals)(e => $(
                    DiademReturnAction(f, e, true, then).as("Trophies of", e).!(e.trophies.none),
                    DiademReturnAction(f, e, false, then).as("Captives of", e).!(e.captives.none),
                ))
                .cancel

        case DiademReturnAction(f, e, t, then) =>
            f.loyal.of[ArtifactCard].%(_.effect == GlassDiadem).foreach { c =>
                f.loyal --> c --> ArtifactDiscard

                f.log("discarded", c)
            }

            val l = (t.?(e.trophies.$).|(e.captives.$)).take(game.chapter)

            l.foreach(u => u --> u.faction.reserve)

            f.log("returned", l.comma, "from", e)

            then

        case TrumpetMainAction(f, then) =>
            game.trumpetUsed :+= f

            f.log("sounded", HeraldsTrumpet)

            val next = TrumpetScoreAction(f, then)

            DeclareAmbitionMainAction(f, |(HeraldsTrumpet), game.ambitions, game.ambitionable.last, false, false, $(SkipAction(next)), next)

        case TrumpetScoreAction(f, then) =>
            game.scoringOnly = game.declared.keys.$.some
            game.scoringThen = |(then)
            game.scoringTrumpet = |(f)

            Then(ScoreAmbitionsAction)

        case ProphecyAction(f, a, then) =>
            game.prophecy = |(a)

            f.log("wrote down a secret ambition")

            then

        case ArtifactsGainedAction(f, then) =>
            if (f.hasArtifact(AncientProphecy) && game.prophecy.none)
                Ask(f).group(AncientProphecy, "write down a secret ambition")
                    .each(game.ambitions)(a => ProphecyAction(f, a, then).as(a))
            else
                Then(then)

        case StealArtifactAction(f, e, c, then) =>
            e.loyal --> c --> f.loyal

            f.log("stole", c, "from", e)

            e.recalculateSlots()
            f.recalculateSlots()

            c.effect match {
                case JadeBox =>
                    JadeBoxSlots.$.drop(1).of[ResourceToken].foreach { r =>
                        r --> r.supply
                    }

                    if (JadeBoxSlots.$.num > 1)
                        log(JadeBox, "kept one resource")

                    then

                case TheMonolith if MonolithSlot.$.any =>
                    Random[CourtCard](MonolithSlot.$, MonolithScrapAction(f, _, then))

                case EmperorsCrown =>
                    f.loyal --> c --> ArtifactDiscard

                    f.log("discarded", c)

                    if (game.ambitionable.any)
                        DeclareAmbitionMainAction(f, |(EmperorsCrown), game.ambitions, game.ambitionable.last, false, false, $(SkipAction(then)), then)
                    else
                        then

                case _ =>
                    then
            }

        case MonolithScrapAction(f, c, then) =>
            MonolithSlot --> c --> CourtScrap

            log(TheMonolith, "scrapped", c)

            then

        // EMPEROR'S CROWN
        case DeclareAmbitionAction(f, a, m, zero, faithful, then) if Vaults.onCrownDeclare(f, m).any =>
            DeclareAmbitionAction(f, a, Vaults.onCrownDeclare(f, m).get, zero, faithful, then)

        // EMPEROR'S WRIT
        case DeclareAmbitionAction(f, a, m, zero, faithful, then) if f.hasArtifact(EmperorsWrit) && game.writ.none && f.used.has(EmperorsWrit).not =>
            Ask(f).group(EmperorsWrit)
                .add(WritAction(f, a, DeclareAmbitionAction(f, a, m, zero, faithful, then)).as("Place the marker on", EmperorsWrit))
                .skip(UseEffectAction(f, EmperorsWrit, DeclareAmbitionAction(f, a, m, zero, faithful, ClearEffectAction(f, EmperorsWrit, then))))

        case WritAction(f, a, DeclareAmbitionAction(_, _, m, zero, _, then)) =>
            game.writ = |(m)

            game.ambitionable :-= m

            f.declared = true

            if (zero)
                f.zeroed = true

            f.log("placed", m, "on", EmperorsWrit)

            then

        // LOST VAULTS FEATURE
        case UnearthMainAction(f, x, then) =>
            Ask(f).group("Unearth".hl, x)
                .some(systems.%(f.rules))(s => Free.at(s).cities.fresh./(u => UnearthAction(f, x, s, u, then).as("Vault in", s)))
                .cancel

        case UnearthAction(f, x, s, u, then) =>
            f.pay(x)

            Free.damaged :+= u

            f.log("unearthed the Vault in", s, x)

            Shuffle[CourtCard](ArtifactRow.$, UnearthShuffledAction(f, s, u, _, then))

        case UnearthShuffledAction(f, s, u, l, then) =>
            val c = l.first

            ArtifactRow --> c --> f.loyal

            f.log("took", c)

            Random[Boolean]($(false, false, false, true, true, true), UnearthRolledAction(f, s, u, _, ArtifactsGainedAction(f, then)))

        case UnearthRolledAction(f, s, u, hit, then) =>
            if (hit) {
                u --> Free.reserve

                Free.damaged :-= u

                f.log("rolled a hit and destroyed the Vault in", s)

                WarReports.vault(game, f, s)

                game.resources(s).distinct.foldLeft(then)((q, r) => OutrageAction(f, r, None, q))
            }
            else {
                f.log("rolled no hit")

                then
            }

        // ...
        case _ => UnknownContinue
    }
}
