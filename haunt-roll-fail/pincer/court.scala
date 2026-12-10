package pincer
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

import hrf.meta._
import hrf.options._
import hrf.elem._

import pincer.elem._

// THE EMBASSY MODULE (fan module, the owner's design, 2026-12-04; Claude Doc "Pincer Embassy module: design proposal"): after Arcs'
// court. Two parts, played separately or together: Leaders and Lore (leaders.scala; in new games each Leader has a con too, and five a
// court perk) and The Court (this file): a face-up row of court cards (one more than players), Ambassadors (6 each, priced as a Musketeer,
// recruited straight onto a row card and locked there), Secure (part of Build: with the most ambassadors on a row card, pay its one
// resource card and take it), hostages (a rival's ambassadors on a card secured while at war, and on one row card the first time a
// player annexes a colony of a rival in their current war) and the Cabinet Noir, a fifteenth Royal Seal for the most hostages held,
// whose holder may ransom any captive for 3 cards of choice from the bank.
//
// Readings (where the design leaves room): a Charter works only while one of its owner's ambassadors staffs it; a Charter left with
// none goes back into the row; refills happen when a turn ends, the discarded Intrigues shuffled into a new deck when it runs out;
// "a rival" is any other player still in the game; Secret Treaty is a peace (Hay's Courtesy and Peace of Westphalia apply) but returns
// no captives otherwise.

case object CourtOption extends GameOption with ToggleOption {
    val group = "Embassy module (fan content)".txt
    def valueOn = "The Court".hl
    override val explain = $[Elem](
        "Fan module (not the designer's), after Arcs' court. A face-up row of court cards: Charters, lasting powers, and Intrigues, one-time effects, each secured for one resource card.".txt,
        "Ambassadors (6 each) cost what a Musketeer costs and are recruited straight onto a court card, where they stay. With the most ambassadors on a card, Build to secure it. Rivals' ambassadors there go home at peace and are taken hostage at war, as are those on one court card the first time you annex a rival's colony in a war.".txt,
        "The Cabinet Noir, a fifteenth Royal Seal, goes to the player holding the most hostages.".txt,
    )
}

sealed abstract class CourtCard(val name : String, val image : String, val cost : Resource, val history : String, val text : String) extends Record with Elementary {
    def charter : Boolean
    def elem = name.styled(charter.?(styles.charter).|(styles.intrigue))
    def kind = charter.?("Charter").|("Intrigue")
    def full : Elem = name.hlb ~ " " ~ ("(" + kind + ", " + history + ")").spn(styles.small) ~ Break ~ "Secure: ".hh ~ cost.elem ~ Break ~ text.txt
}

sealed abstract class Charter(name : String, image : String, cost : Resource, history : String, text : String) extends CourtCard(name, image, cost, history, text) { def charter = true }
sealed abstract class Intrigue(name : String, image : String, cost : Resource, history : String, text : String) extends CourtCard(name, image, cost, history, text) { def charter = false }

case object LettersOfMarque extends Charter("Letters of Marque", "letters-of-marque", Iron, "privateers' commissions, from 1625", "Once a turn, a Frigate of yours blockading a rival's Port takes 1 card at random from that rival's hand.")
case object CustomsHouse extends Charter("Customs House", "customs-house", Fish, "the London Custom House, rebuilt 1671", "Once a round, when a rival trades with the bank, take 1 card of the resource they got from the bank.")
case object HessianSubsidy extends Charter("Hessian Subsidy Treaty", "hessian-subsidy", Mustang, "Hesse-Kassel hired out its regiments from 1702", "Recruit Musketeers with any 2 matching cards.")
case object VictuallingBoard extends Charter("Victualling Board", "victualling-board", Fish, "the Royal Navy's, 1683", "Your Frigates carry 2 land units.")
case object BoardOfOrdnance extends Charter("Board of Ordnance", "board-of-ordnance", Iron, "kept England's guns from 1597", "Your Cannons are revived for 1 card less.")
case object RemountDepots extends Charter("Remount Depots", "remount-depots", Mustang, "the armies' horse farms", "Recruit Cavalry on any empty hills hex within 3 hexes of one of your Colonies.")
case object PrizeCourt extends Charter("Admiralty Prize Court", "prize-court", Lumber, "it judged captured ships", "When you capture a Frigate, take 1 card at random from its owner's hand.")
case object Intelligencers extends Charter("Intelligencers", "intelligencers", Stone, "John Thurloe's spies, 1650s", "Once a turn, look at a rival's hand.")
case object RoyalEngineers extends Charter("Royal Engineers", "royal-engineers", Stone, "the Corps, 1716", "Roads you build may start from a hex where your land unit stands.")
case object ProprietaryCharter extends Charter("Proprietary Charter", "proprietary-charter", Lumber, "Maryland, 1632; Pennsylvania, 1681", "Once a turn, found a Colony, paying its cost, on an empty hex up to 8 from one of your Colonies, with no unit of yours there.")
case object Embargo extends Charter("Embargo", "embargo", Fish, "the Embargo Act's forerunners", "Placed on one Trading Company you hold: rivals can't trade for its resource. Buyouts still work. If the company leaves you, place it on another you hold.")

case object Requisition extends Intrigue("Requisition", "requisition", Stone, "an army's right to take supplies", "Take 2 cards at random from one rival's hand.")
case object MusterInTheFields extends Intrigue("Muster in the Fields", "muster", Wheat, "the county militia", "Place 1 Musketeer free on each of up to 3 empty wheat fields next to your Colonies.")
case object PressGang extends Intrigue("Press Gang", "press-gang", Fish, "the Impress Service", "A rival Frigate within 3 hexes of any piece of yours becomes yours; its passengers become your captives.")
case object PrisonerExchange extends Intrigue("Prisoner Exchange", "prisoner-exchange", Wheat, "cartels of exchange", "Pick a rival. Return any number of their units you hold; for each, take back one of yours they hold, of the type you choose.")
case object Defection extends Intrigue("Defection", "defection", Iron, "a minister changes sides", "Take a rival's secured Charter: their ambassadors on it go home, and the ambassadors you secured Defection with staff it.")
case object ForgedLetters extends Intrigue("Forged Letters", "forged-letters", Stone, "the Popish Plot, 1678", "Send one rival ambassador on a court card in the row home.")
case object LandGrant extends Intrigue("Land Grant", "land-grant", Lumber, "the Crown's grants of land", "Found a Colony free on any legal hex up to 8 from your Colonies, with no unit there.")
case object SecretTreaty extends Intrigue("Secret Treaty", "secret-treaty", Wheat, "the Treaty of Dover, 1670", "End one of your wars at once, with no terms.")
case object Remount extends Intrigue("Remount", "remount", Mustang, "fresh horses", "Place a Cavalry free on an empty hills hex within 3 hexes of one of your Colonies.")

object Court {
    val charters = $[CourtCard](LettersOfMarque, CustomsHouse, HessianSubsidy, VictuallingBoard, BoardOfOrdnance, RemountDepots, PrizeCourt, Intelligencers, RoyalEngineers, ProprietaryCharter, Embargo)
    val intrigues = $[CourtCard](Requisition, MusterInTheFields, PressGang, PrisonerExchange, Defection, ForgedLetters, LandGrant, SecretTreaty, Remount)
    val all = charters ++ intrigues

    val ransom = 3

    def text(s : Seal) = "The most hostages held (enemy ambassadors taken when securing a court card at war, or by annexing a rival's colony in a war); ties keep the holder. Ransom: give any captive back to its owner and take " + ransom + " cards of your choice from the bank."
}


// ACTIONS

trait CourtAction

case class CourtCardInfoAction(self : Faction, card : CourtCard, note : Elem) extends BaseInfo(Break ~ "The Court")((g : Game) => g.courtCardElem(card, note)) with ViewObject[CourtCard] with OnClickInfo { def obj = card ; def param = card }

case class ShuffleCourtAction(then : ForcedAction) extends ForcedAction with CourtAction
case class ShuffledCourtAction(shuffled : $[CourtCard], then : ForcedAction) extends ShuffledAction[CourtCard] with CourtAction
case class CourtRefillAction(then : ForcedAction) extends ForcedAction with CourtAction
case class CourtReshuffledAction(shuffled : $[CourtCard], then : ForcedAction) extends ShuffledAction[CourtCard] with CourtAction

// ambassadors: recruited onto a row card
case class EnvoyAction(self : Faction, card : CourtCard, paid : $[Resource]) extends BaseAction("Recruit", Icons.piece("ambassador", self) ~ Ambassador.elem, "for", Icons.paid(paid))("onto", card) with CourtAction
case class FreeEnvoyAction(self : Faction, card : CourtCard, why : Leader, then : ForcedAction) extends BaseAction(why, "a free", Ambassador)("onto", card) with CourtAction
case class FreeEnvoyAskAction(f : Faction, why : Leader, then : ForcedAction) extends ForcedAction with CourtAction

// securing: part of Build
case class SecureMenuAction(self : Faction) extends BaseAction("Build")("Secure a court card") with Soft with CourtAction
case class SecureAction(self : Faction, card : CourtCard, paid : $[Resource]) extends BaseAction("Secure", "for", Icons.paid(paid))(card) with CourtAction
case class IntrigueAction(f : Faction, card : CourtCard, then : ForcedAction) extends ForcedAction with CourtAction
case class IntrigueDoneAction(f : Faction, card : CourtCard, then : ForcedAction) extends ForcedAction with CourtAction

// hostages from a first annexation in a war: all of the victim's ambassadors on one row card, the annexer's pick
case class HostageAskAction(f : Faction, e : Faction, then : ForcedAction) extends ForcedAction with CourtAction
case class HostagePickAction(self : Faction, e : Faction, card : CourtCard, then : ForcedAction) extends BaseAction("Annexation: take hostage", (g : Game) => e.elem, "ambassadors on")(card) with CourtAction

// the Cabinet Noir's ransom
case class RansomAction(self : Faction, figure : Figure) extends BaseAction(CabinetNoir, "Ransom: give back a captive for " + Court.ransom + " cards from the bank")(figure) with CourtAction
case class RansomCardAction(self : Faction, r : Resource, left : Int) extends BaseAction(CabinetNoir, "Ransom: take a card from the bank")("Take", r) with CourtAction
case class RansomNextAction(f : Faction, left : Int) extends ForcedAction with CourtAction

// Charters used from the main menu
case class MarqueAction(self : Faction, e : Faction) extends BaseAction("The Court")(LettersOfMarque, ": take a card from", e) with CourtAction
case class IntelAction(self : Faction, e : Faction) extends BaseAction("The Court")(Intelligencers, ": look at", e, "hand") with CourtAction
case class EmbargoPlaceAction(self : Faction, company : Company) extends BaseAction("The Court")("Place", Embargo, "on", company) with CourtAction

// cards taken at random from a hand
case class StealAction(f : Faction, e : Faction, n : Int, why : CourtCard, then : ForcedAction) extends ForcedAction with CourtAction
case class StolenAction(f : Faction, e : Faction, n : Int, why : CourtCard, shuffled : $[Card], then : ForcedAction) extends ShuffledAction[Card] with CourtAction

// Intrigues
case class RequisitionAction(self : Faction, e : Faction, then : ForcedAction) extends BaseAction(Requisition, "take 2 cards from")(e) with CourtAction
case class MusterAction(self : Faction, hex : Hex, left : Int, then : ForcedAction) extends BaseAction(MusterInTheFields, "a free", Musketeer, "(" + left + " left)")("in", hex.full) with HexKey with CourtAction
case class MusterAskAction(f : Faction, left : Int, then : ForcedAction) extends ForcedAction with CourtAction
case class MusterDoneAction(self : Faction, then : ForcedAction) extends BaseAction(MusterInTheFields)(Icons("done") ~ "Done") with CourtAction
case class PressGangAction(self : Faction, figure : Figure, then : ForcedAction) extends BaseAction(PressGang, "take a Frigate")(figure, "in", (g : Game) => g.at(figure).full) with FigureKey with CourtAction
case class ExchangeRivalAction(self : Faction, e : Faction, then : ForcedAction) extends BaseAction(PrisonerExchange, "with")(e) with CourtAction
case class ExchangeSwapAction(self : Faction, e : Faction, give : Figure, take : Figure, then : ForcedAction) extends BaseAction(PrisonerExchange, "return one, take one back")("Return", give, "for", take) with CourtAction
case class ExchangeDoneAction(self : Faction, then : ForcedAction) extends BaseAction(PrisonerExchange)(Icons("done") ~ "Done") with CourtAction
case class DefectionAction(self : Faction, card : CourtCard, then : ForcedAction) extends BaseAction(Defection, "take a rival's Charter")(card, "from", (g : Game) => g.charterOwner(card)./(_.elem).|(Empty)) with CourtAction
case class ForgedAction(self : Faction, card : CourtCard, e : Faction, then : ForcedAction) extends BaseAction(ForgedLetters, "send an ambassador home")(e, Ambassador, "on", card) with CourtAction
case class LandGrantAction(self : Faction, hex : Hex, then : ForcedAction) extends BaseAction(LandGrant, "a free Colony")("in", hex.full) with HexKey with CourtAction
case class TreatyAction(self : Faction, e : Faction, then : ForcedAction) extends BaseAction(SecretTreaty, "end a war")("With", e) with CourtAction
case class RemountAction(self : Faction, hex : Hex, then : ForcedAction) extends BaseAction(Remount, "a free", Cavalry)("in", hex.full) with HexKey with CourtAction
case class IntrigueSkipAction(self : Faction, card : CourtCard, then : ForcedAction) extends BaseAction(card)(Icons("decline") ~ "Skip") with CourtAction

// Peace of Westphalia (in games with the Embassy module's rework): an Intrigue from the row for each peace made
case class WestphaliaAskAction(l : $[Faction], then : ForcedAction) extends ForcedAction with CourtAction
case class WestphaliaAction(self : Faction, card : CourtCard, rest : $[Faction], then : ForcedAction) extends BaseAction(Westphalia, "take an Intrigue from the court")(card) with CourtAction

// Hay's Courtesy and the other peace rules for hostages
case class PeaceHostagesAction(a : Faction, b : Faction, then : ForcedAction) extends ForcedAction with CourtAction


object CourtRules {
    def perform(a : CourtAction, soft : Void)(implicit game : Game) : Continue = {
        import game._

        a match {
            case ShuffleCourtAction(then) =>
                Shuffle[CourtCard](Court.all, ShuffledCourtAction(_, then))

            case ShuffledCourtAction(l, then) =>
                courtRow = l.take(courtSize)
                courtDeck = l.drop(courtSize)
                log("The Court:", courtRow./(_.elem).comma)
                then

            case CourtRefillAction(then) =>
                if (courtRow.num >= courtSize)
                    then
                else
                if (courtDeck.any) {
                    val l = courtDeck.take(courtSize - courtRow.num)
                    courtDeck = courtDeck.drop(l.num)
                    hiddenDraws += l.num
                    courtRow ++= l
                    log("The Court drew", l./(_.elem).comma)
                    CourtRefillAction(then)
                }
                else
                if (courtDiscard.any)
                    Shuffle[CourtCard](courtDiscard, CourtReshuffledAction(_, then))
                else
                    then

            case CourtReshuffledAction(l, then) =>
                courtDiscard = $
                courtDeck = l
                log("The discarded Intrigues were shuffled into a new court deck")
                CourtRefillAction(then)

            case EnvoyAction(f, card, p) =>
                pay(f, p)
                placeEnvoy(f, card)
                log(f, "recruited an", Ambassador, "onto", card, "for", p.intersperse(","))
                MainAction(f)

            case FreeEnvoyAskAction(f, why, then) =>
                if (supply(f, Ambassador).none || courtRow.none)
                    then
                else
                    Ask(f).each(courtRow)(c => FreeEnvoyAction(f, c, why, then))

            case FreeEnvoyAction(f, card, why, then) =>
                placeEnvoy(f, card)
                log(f, "put a free", Ambassador, "onto", card, "with", why)
                then

            case SecureMenuAction(f) =>
                Ask(f).add(secureChoices(f)).back(BuildBackAction(f)).cancel

            case SecureAction(f, card, p) =>
                pay(f, p)
                courtRow = courtRow.but(card)
                log(f, "secured", card, "for", p.intersperse(","))

                // rivals' ambassadors: home at peace, hostages at war
                val rivals = envoysOn(card).%(_.faction != f)
                rivals./(_.faction).distinct.foreach { e =>
                    val l = rivals.%(_.faction == e)
                    if (isAtWar(f, e))
                        l.foreach(u => takeHostage(f, u))
                    else {
                        l.foreach(removeEnvoy)
                        log(e, "Ambassadors on", card, "went home")
                    }
                }

                if (card.charter) {
                    charterOwners += card -> f
                    if (card == Embargo)
                        embargoed = None
                    MainAction(f)
                }
                else
                    IntrigueAction(f, card, MainAction(f))

            case IntrigueAction(f, card, then) =>
                val done = IntrigueDoneAction(f, card, then)
                val rivals = factions.but(f)
                card match {
                    case Requisition =>
                        Ask(f).each(rivals.%(_.hand.any))(e => RequisitionAction(f, e, done)).add(IntrigueSkipAction(f, card, done))
                    case MusterInTheFields =>
                        MusterAskAction(f, 3, done)
                    case PressGang =>
                        Ask(f).each(pressGangTargets(f))(v => PressGangAction(f, v, done)).add(IntrigueSkipAction(f, card, done))
                    case PrisonerExchange =>
                        Ask(f).each(rivals.%(e => f.captured.exists(_._2.faction == e) && e.captured.exists(_._2.faction == f)))(e => ExchangeRivalAction(f, e, done)).add(IntrigueSkipAction(f, card, done))
                    case Defection =>
                        Ask(f).each(charterOwners.toList.filter { case (_, o) => o != f && factions.has(o) }.map(_._1).sortBy(c => Court.all.indexOf(c)))(c => DefectionAction(f, c, then)).add(IntrigueSkipAction(f, card, done))
                    case ForgedLetters =>
                        Ask(f).each(courtRow./~(c => envoysOn(c)./(_.faction).distinct.%(_ != f)./(e => (c, e))))({ case (c, e) => ForgedAction(f, c, e, done) }).add(IntrigueSkipAction(f, card, done))
                    case LandGrant =>
                        Ask(f).each(remoteColonySites(f, 8))(h => LandGrantAction(f, h, done)).add(IntrigueSkipAction(f, card, done))
                    case SecretTreaty =>
                        Ask(f).each(rivals.%(e => isAtWar(f, e)))(e => TreatyAction(f, e, done)).add(IntrigueSkipAction(f, card, done))
                    case Remount =>
                        Ask(f).each(supply(f, Cavalry).any.??(hillsNear(f)))(h => RemountAction(f, h, done)).add(IntrigueSkipAction(f, card, done))
                    case _ => done
                }

            case IntrigueSkipAction(f, card, then) =>
                log(f, "made no use of", card)
                then

            case IntrigueDoneAction(f, card, then) =>
                envoysOn(card).foreach(removeEnvoy)
                courtDiscard :+= card
                then

            // MUSTER: one free musketeer on each of up to three wheat fields
            case MusterAskAction(f, n, then) =>
                val sites = fieldsNear(f)
                if (n <= 0 || sites.none || supply(f, Musketeer).none)
                    then
                else
                    Ask(f).each(sites)(x => MusterAction(f, x, n, then)).add(MusterDoneAction(f, then))

            case MusterAction(f, h, left, then) =>
                val u = supply(f, Musketeer).head
                pos += u -> h
                fresh += u
                log(f, "placed a free", Musketeer, "in", h, "with", MusterInTheFields)
                MusterAskAction(f, left - 1, then)

            case MusterDoneAction(f, then) =>
                then

            case PressGangAction(f, v, then) =>
                val h = at(v)
                val e = v.faction
                val pp = passengers(v)
                pp.foreach { x =>
                    removeFigure(x)
                    f.captured :+= (Ambassador, x)
                    log(f, "took", x, "captive with", PressGang)
                }
                removeFigure(v)
                val w = supply(f, Frigate).head
                pos += w -> h
                fresh += w
                log(f, "took", e, Frigate, "in", h, "with", PressGang)
                then

            case ExchangeRivalAction(f, e, then) =>
                exchange(f, e, then)

            case ExchangeSwapAction(f, e, give, take, then) =>
                f.captured = f.captured.filter(_._2 != give)
                e.captured = e.captured.filter(_._2 != take)
                log(f, "returned", give, "and got back", take, "with", PrisonerExchange)
                exchange(f, e, then)

            case ExchangeDoneAction(f, then) =>
                then

            case DefectionAction(f, c, then) =>
                val e = charterOwner(c).get
                envoysOn(c).%(_.faction == e).foreach(removeEnvoy)
                val mine = envoysOn(Defection).%(_.faction == f)
                envoys += Defection -> envoysOn(Defection).diff(mine)
                envoys += c -> (envoysOn(c) ++ mine)
                charterOwners += c -> f
                if (c == Embargo)
                    embargoed = None
                log(f, "took", c, "from", e, "with", Defection)
                courtDiscard :+= Defection
                then

            case ForgedAction(f, c, e, then) =>
                envoysOn(c).%(_.faction == e).take(1).foreach(removeEnvoy)
                log(f, "sent an", e, Ambassador, "on", c, "home with", ForgedLetters)
                then

            case LandGrantAction(f, h, then) =>
                colonies += h -> f
                f.coloniesFounded += 1
                log(f, "founded a free Colony in", h, "with", LandGrant)
                // Champlain's Voyageurs
                perk(f, Champlain).?(FreeEnvoyAskAction(f, Champlain, then) : ForcedAction).|(then)

            case TreatyAction(f, e, then) =>
                log(f, "ended the war with", e, "with", SecretTreaty)
                endWar(f, e)
                PeaceHostagesAction(f, e, westphalia($(f, e), then))

            case RemountAction(f, h, then) =>
                val u = supply(f, Cavalry).head
                pos += u -> h
                fresh += u
                log(f, "placed a free", Cavalry, "in", h, "with", Remount)
                then

            case RequisitionAction(f, e, then) =>
                StealAction(f, e, 2, Requisition, then)

            case StealAction(f, e, n, why, then) =>
                if (e.hand.none) {
                    log(e, "had no cards for", why)
                    then
                }
                else
                    Shuffle[Card](e.hand, StolenAction(f, e, n, why, _, then))

            case StolenAction(f, e, n, why, l, then) =>
                val taken = l.take(n)
                taken.foreach { c => e.hand = e.hand :- c ; f.hand :+= c }
                log(f, "took", taken.num.hl, (taken.num == 1).?("card").|("cards"), "at random from", e, "with", why)
                game.notify(f, taken./(c => DrewCardInfoAction(f, c)))
                then

            case MarqueAction(f, e) =>
                marqueUsed = true
                StealAction(f, e, 1, LettersOfMarque, MainAction(f))

            case IntelAction(f, e) =>
                intelUsed = true
                log(f, "looked at", e, "hand with", Intelligencers)
                game.notify(f, e.hand./(c => ViewCardInfoAction(f, c)))
                MainAction(f)

            case EmbargoPlaceAction(f, c) =>
                embargoed = |(c)
                log(f, "placed", Embargo, "on", c)
                MainAction(f)

            case HostageAskAction(f, e, then) =>
                val l = courtRow.%(c => envoysOn(c).exists(_.faction == e))
                if (l.none)
                    then
                else
                    Ask(f).each(l)(c => HostagePickAction(f, e, c, then))

            case HostagePickAction(f, e, c, then) =>
                envoysOn(c).%(_.faction == e).foreach(u => takeHostage(f, u))
                then

            case RansomAction(f, u) =>
                f.captured = f.captured.filter(_._2 != u)
                log(f, "ransomed", u, "with", CabinetNoir)
                RansomNextAction(f, Court.ransom)

            case RansomNextAction(f, left) =>
                val l = Resource.all.%(bankHas)
                if (left <= 0 || l.none)
                    MainAction(f)
                else
                    Ask(f).each(l)(r => RansomCardAction(f, r, left))

            case RansomCardAction(f, r, left) =>
                gain(f, r)
                log(f, "took", r, "from the bank with", CabinetNoir)
                RansomNextAction(f, left - 1)

            case WestphaliaAskAction(Nil, then) =>
                then

            case WestphaliaAskAction(f :: rest, then) =>
                val l = courtRow.%(_.charter.not)
                if (l.none || factions.has(f).not)
                    WestphaliaAskAction(rest, then)
                else
                    Ask(f).each(l)(c => WestphaliaAction(f, c, rest, then))

            case WestphaliaAction(f, c, rest, then) =>
                courtRow = courtRow.but(c)
                envoysOn(c).foreach(removeEnvoy)
                log(f, "took", c, "from the court with", Westphalia)
                IntrigueAction(f, c, WestphaliaAskAction(rest, then))

            case PeaceHostagesAction(a, b, then) =>
                // a colony counts once per war: a new war, a new hostage
                hostageTaken = hostageTaken.%{ case (x, y, _) => ((x == a && y == b) || (x == b && y == a)).not }
                // Lord Charles Hay's Courtesy: both return each other's hostage ambassadors
                if (court && embassyRework && (hasLeader(a, Hay) || hasLeader(b, Hay))) {
                    val back = a.captured.filter(x => x._2.faction == b && x._2.kind == Ambassador) ++ b.captured.filter(x => x._2.faction == a && x._2.kind == Ambassador)
                    a.captured = a.captured.filter(x => (x._2.faction == b && x._2.kind == Ambassador).not)
                    b.captured = b.captured.filter(x => (x._2.faction == a && x._2.kind == Ambassador).not)
                    if (back.any)
                        log("The hostage ambassadors went home with", Hay)
                }
                then
        }
    }
}
