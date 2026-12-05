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

// OATH: NEW FOUNDATIONS (Cole Wehrle; Leder Games / Buried Giant Studios), the first game of a Chronicle (rule 3: no Empire,
// everyone an Exile), after Buried Giant's online rules. RULES.md lists the rules as read and what this version leaves out.

// SEATS: lineages, by color (rule 2); the role (Exile, Citizen, Chancellor) is game state, and in the first game everyone is an Exile

trait Faction extends BasePlayer with Named with Styling with Record {
    def name = toString
    def short = name
}

case object Red extends Faction
case object Blue extends Faction
case object White extends Faction
case object Yellow extends Faction
case object Black extends Faction
case object Brown extends Faction
case object Pink extends Faction

object Faction {
    val all = $[Faction](Red, Blue, White, Yellow, Black, Brown, Pink)
}


// CARDS

sealed trait Suit extends Record with Named with Styling {
    def name = toString
}

case object Discord extends Suit
case object Arcane extends Suit
case object Order extends Suit
case object Hearth extends Suit
case object Beast extends Suit
case object Nomad extends Suit

object Suit {
    // the favor banks' order on the map, left to right
    val all = $[Suit](Discord, Arcane, Order, Hearth, Beast, Nomad)
}

sealed trait Kind
case object DenizenKind extends Kind
case object SiteKind extends Kind
case object RelicKind extends Kind
case object EdificeKind extends Kind
case object LegacyKind extends Kind
case object VisionKind extends Kind
case object BannerKind extends Kind
case object GoalKind extends Kind

case class CardInfo(id : String, name : String, kind : Kind, suit : |[Suit], action : |[String], battlePlan : Boolean, side : |[String], flip : |[String], capacity : Int, defense : Int, relicSlots : Int, homeland : |[Suit], text : String, cost : String, restriction : String)

object Cards {
    // the legacies, banners and goals have no art on the sheets: they are shown as text
    def hasArt(id : String) = id.startsWith("OATH-L").not && id.startsWith("OATH-B").not && $("263", "264", "265", "266").exists(n => id.startsWith("OATH-" + n)).not

    lazy val byId : Map[String, CardInfo] = CardData.all./(c => c.id -> c).toMap

    def of(k : Kind) = CardData.all.%(_.kind == k)./(c => Card(c.id))

    lazy val sites = of(SiteKind)
    lazy val denizens = of(DenizenKind)
    lazy val relics = of(RelicKind).%(_.id != "OATH-GrandScepter-NF")
    lazy val ruined = of(EdificeKind).%(_.info.side.has("ruined"))
    lazy val visions = of(VisionKind)
    lazy val legacies = of(LegacyKind)

    val conspiracy = Card("OATH-V1-NF")
    val faith = Card("OATH-V2-NF")
    val rebellion = Card("OATH-V3-NF")
    val sanctuary = Card("OATH-V4-NF")
    val conquest = Card("OATH-V5-NF")

    // the Wake win check order for ties (rule 6.5: Conquest, Rebellion, Sanctuary, Faith)
    val visionOrder = $(conquest, rebellion, sanctuary, faith)
}

case class Card(id : String) extends Record with Elementary {
    def info = Cards.byId(id)
    def name = info.name
    def suit = info.suit
    def kind = info.kind
    def elem = suit./(s => name.styled(s)).|(name.styled(styles.cardname))
    def isVision = kind == VisionKind
    def isDenizen = kind == DenizenKind
    def isEdifice = kind == EdificeKind
}


// MAP

sealed abstract class Region(val name : String, val slots : $[Int]) extends Record with Elementary {
    def elem = name.styled(styles.region)
}

case object Cradle extends Region("Cradle", $(0, 1))
case object Provinces extends Region("Provinces", $(2, 3, 4))
case object Hinterland extends Region("Hinterland", $(5, 6, 7))

object Region {
    val all = $[Region](Cradle, Provinces, Hinterland)

    def of(slot : Int) = all.%(_.slots.has(slot)).only

    // discards go one region on (7.1.4)
    def next(r : Region) = r match {
        case Cradle => Provinces
        case Provinces => Hinterland
        case Hinterland => Cradle
    }
}

sealed abstract class Banner(val name : String, val id : String) extends Record with Elementary {
    def elem = name.styled(styles.banner)
    def card = Card(id)
}

case object PeoplesFavor extends Banner("People's Favor", "OATH-B01a-NF")
case object DarkestSecret extends Banner("Darkest Secret", "OATH-B02a-NF")

object Banner {
    val all = $[Banner](PeoplesFavor, DarkestSecret)
}

case class Troop(owner : |[Faction], n : Int)


// DICE (rule 7.3)

sealed abstract class AttackFace(val name : String, val value : Int) extends Record with Elementary {
    def elem = name.styled(styles.attack)
}
case object HollowSword extends AttackFace("hollow sword", 0)
case object Sword extends AttackFace("sword", 1)
case object Skull extends AttackFace("skull", 2)

sealed abstract class DefenseFace(val name : String, val shields : Int) extends Record with Elementary {
    def elem = name.styled(styles.defense)
}
case object Blank extends DefenseFace("blank", 0)
case object Shield extends DefenseFace("shield", 1)
case object TwoShields extends DefenseFace("two shields", 2)
case object Doubler extends DefenseFace("doubler", 0)

object Dice {
    val attack = CustomDie($[AttackFace](HollowSword, HollowSword, HollowSword, Sword, Sword, Skull))
    val defense = CustomDie($[DefenseFace](Blank, Blank, Shield, Shield, TwoShields, Doubler))

    // shields times two for each doubler
    def shields(l : $[DefenseFace]) = l./(_.shields).sum * (1 << l.count(Doubler))

    def show(l : $[_ <: Elementary]) = l./(_.elem).comma
}


// CAMPAIGN

sealed trait Loot extends Record with Elementary
case class LootRelic(relic : Card) extends Loot { def elem = relic.elem }
case class LootBanner(banner : Banner) extends Loot { def elem = banner.elem }

// defender None: the bandits; targets are sites (conquest) or the defender's faceup relics and banners (raid)
case class Campaign(attacker : Faction, defender : |[Faction], raid : Boolean, sites : $[Card], loot : $[Loot], free : Boolean) extends Record


// ACTIONS

case class StartAction(version : String) extends StartGameAction with GameVersion
case class SitesShuffledAction(shuffled : $[Card]) extends ShuffledAction[Card]
case class RuinedShuffledAction(shuffled : $[Card]) extends ShuffledAction[Card]
case class RelicsShuffledAction(shuffled : $[Card]) extends ShuffledAction[Card]
case class DenizensShuffledAction(shuffled : $[Card]) extends ShuffledAction[Card]
case class VisionsShuffledAction(shuffled : $[Card]) extends ShuffledAction[Card]
case class TopShuffledAction(shuffled : $[Card]) extends ShuffledAction[Card]
case class MiddleShuffledAction(shuffled : $[Card]) extends ShuffledAction[Card]
case class LegaciesShuffledAction(shuffled : $[Card]) extends ShuffledAction[Card]
case class FirstPlayerAction(random : Faction) extends RandomAction[Faction]

case class SetupPlayerAction(f : Faction) extends ForcedAction
case class SetupPawnAction(self : Faction, site : Card) extends BaseAction("Place your pawn")(site) with ViewCardKey { def card = site }
case class SetupLegacyAction(self : Faction, legacy : Card) extends BaseAction("Keep a legacy", "(dormant in the first game)")(legacy) with ViewCardKey { def card = legacy }
case class SetupAdviserAction(self : Faction, c : Card) extends BaseAction("Keep an adviser, facedown", "(the other two are discarded)")(c) with ViewCardKey { def card = c }

case object RoundStartAction extends ForcedAction
case class TurnAction(f : Faction) extends ForcedAction
case class WakeAction(f : Faction) extends ForcedAction
case class TakeWealthAction(self : Faction, favor : Boolean) extends BaseAction("Wake", Break, "Take Wealth from", (g : Game) => g.pawn(self).elem)(favor.?("1 favor").|("1 secret"))
case class RiverAction(self : Faction, site : Card) extends BaseAction("Wake", Break, "River: place your pawn at another River")(site)
case class WakeDoneAction(self : Faction) extends BaseAction("Wake")("Act".hl)
case class ActAction(f : Faction) extends ForcedAction
case class EndActAction(self : Faction) extends BaseAction(None)("End turn".hl)
case class RestAction(f : Faction) extends ForcedAction
case class RestDoneAction(self : Faction) extends BaseAction("Rest powers")("Rest".hl)
case class RestCleanupAction(f : Faction) extends ForcedAction
case class FreeCampaignAction(self : Faction, c : Card) extends BaseAction(c)("Campaign, spending no Supply") with Soft
case class SkipFreeCampaignAction(self : Faction, c : Card) extends BaseAction(c)("Skip")
case class NegotiateMenuAction(self : Faction) extends BaseAction("Minor actions")("Negotiate") with Soft
case object RoundEndAction extends ForcedAction

// Search
case class SearchMenuAction(self : Faction) extends BaseAction("Major actions")("Search") with Soft
case class SearchAction(self : Faction, src : Int, cost : Int, via : |[Card]) extends BaseAction("Search")((g : Game) => g.searchSource(src), "(" ~ cost.hl ~ " Supply" ~ via./(v => ", " ~ v.elem).|(Empty) ~ ")")
case class KeepAction(f : Faction, c : Card) extends ForcedAction
case class PlaySiteAction(self : Faction, c : Card, discard : |[Card]) extends BaseAction("Play", c)("to your site", discard./(d => ", discarding " ~ d.elem)) with ViewCardKey { def card = c }
case class PlayAdviserAction(self : Faction, c : Card, faceup : Boolean, discard : |[Card]) extends BaseAction("Play", c)("as an adviser", faceup.?("faceup").|("facedown"), discard./(d => ", discarding " ~ d.elem)) with ViewCardKey { def card = c }
case class RevealVisionAction(self : Faction, c : Card) extends BaseAction("Play", c)("Reveal it as your Vision") with ViewCardKey { def card = c }
case class ConspiracyAction(self : Faction, c : Card, victim : Faction, loot : Loot) extends BaseAction("Play", c, "and take from", victim)(loot)
case class DiscardKeptAction(self : Faction, c : Card) extends BaseAction("Play", c)("Discard it") with ViewCardKey { def card = c }

// Travel
case class TravelMenuAction(self : Faction) extends BaseAction("Major actions")("Travel") with Soft
case class TravelAction(self : Faction, to : Card, cost : Int, via : |[Card]) extends BaseAction("Travel")(to, "(" ~ cost.hl ~ " Supply" ~ via./(v => ", " ~ v.elem).|(Empty) ~ ")")

// Campaign
case class CampaignMenuAction(self : Faction) extends BaseAction("Major actions")("Campaign") with Soft
case class ConquestMenuAction(self : Faction, sites : $[Card], free : Boolean) extends BaseAction("Campaign", free.?(0).|(2).hl, "Supply")("Conquest", sites./(_.elem).comma) with Soft
case class RaidMenuAction(self : Faction, victim : Faction, loot : $[Loot], free : Boolean) extends BaseAction("Campaign", free.?(0).|(2).hl, "Supply")("Raid", victim, loot.any.?(" for ".txt), loot./(_.elem).comma) with Soft
case class ConquestTargetAction(self : Faction, sites : $[Card], site : Card, free : Boolean) extends BaseAction("Conquest: target", sites./(_.elem).comma)("also", site) with Soft
case class RaidTargetAction(self : Faction, victim : Faction, loot : $[Loot], more : Loot, free : Boolean) extends BaseAction("Raid", victim, "targeting their pawn", loot.any.?(", ".txt), loot./(_.elem).comma)("also", more) with Soft

// Muster, Trade, Forge, Recover, Challenge
case class MusterMenuAction(self : Faction) extends BaseAction("Major actions")("Muster") with Soft
case class MusterAction(self : Faction, d : Card, n : Int, cost : Int) extends BaseAction("Muster")("Place a", (g : Game) => Powers.hasAdviser(self, C.initiationRite)(g).?("secret").|("favor").txt, "on", d, "for", n.hl, "warband" ~ (n > 1).??("s"), "(" ~ cost.hl ~ " Supply)") with ViewCardKey { def card = d }
case class TradeMenuAction(self : Faction) extends BaseAction("Major actions")("Trade") with Soft
case class TradeFavorAction(self : Faction, d : Card, n : Int, cost : Int) extends BaseAction("Trade")("Place a secret on", d, "for", n.hl, "favor", "(" ~ (cost < 0).?("sacrifice a warband".txt).|(cost.hl ~ " Supply") ~ ")") with ViewCardKey { def card = d }
case class TradeSecretsAction(self : Faction, d : Card, n : Int, cost : Int) extends BaseAction("Trade")("Place a favor on", d, "and burn a favor for", n.hl, "secret" ~ (n > 1).??("s"), "(" ~ (cost < 0).?("sacrifice a warband".txt).|(cost.hl ~ " Supply") ~ ")") with ViewCardKey { def card = d }
case class ForgeAction(self : Faction) extends BaseAction("Major actions")("Forge", "(" ~ 1.hl ~ " Supply)")
case class RecoverAction(self : Faction, deck : Boolean) extends BaseAction("Major actions")("Recover", deck.?(" the top of the relic deck"), "(" ~ 1.hl ~ " Supply)")
case class RecoverRolledAction(self : Faction, deck : Boolean, dice : $[DefenseFace], rolled : $[DefenseFace]) extends RolledAction[DefenseFace]
case class RecoverMoreAction(self : Faction, deck : Boolean, dice : $[DefenseFace]) extends BaseAction("Recover", Break, "Rolled", Dice.show(dice), "for", Dice.shields(dice).hl, "shields")("Roll two more dice", "(" ~ 1.hl ~ " Supply)")
case class RecoverTakeAction(self : Faction, relic : Card) extends BaseAction("Recover", Break, "Take a relic, facedown")(relic)
case class RecoverStopAction(self : Faction) extends BaseAction("Recover")("Stop")
case class ChallengeMenuAction(self : Faction) extends BaseAction("Major actions")("Challenge", "(" ~ 1.hl ~ " Supply)") with Soft
case class ChallengeAction(self : Faction, b : Banner, n : Int) extends BaseAction("Challenge", b)("Take it and place", n.hl, (b == PeoplesFavor).?("favor").|("secrets"), "on it")

// minor actions
case class AdviserMenuAction(self : Faction) extends BaseAction("Minor actions")("Facedown advisers") with Soft
case class FlipAdviserAction(self : Faction, c : Card) extends BaseAction("Facedown advisers")("Play", c) with Soft with ViewCardKey { def card = c }
case class DiscardAdviserAction(self : Faction, c : Card) extends BaseAction("Facedown advisers")("Discard", c) with ViewCardKey { def card = c }
case class RevealRelicAction(self : Faction, r : Card) extends BaseAction("Minor actions")("Reveal", r) with ViewCardKey { def card = r }
case class WarbandToBoardAction(self : Faction) extends BaseAction("Minor actions")("Move a warband from", (g : Game) => g.pawn(self).elem, "to your board")
case class WarbandToSiteAction(self : Faction) extends BaseAction("Minor actions")("Move a warband from your board to", (g : Game) => g.pawn(self).elem)
case class MobFavorAction(self : Faction) extends BaseAction("Banner", PeoplesFavor)("Place a favor on the banner")
case class FlameMoveAction(self : Faction, site : Card) extends BaseAction("Banner", DarkestSecret, Break, "Place your pawn at a site with a secret")(site)
case class FlameSecretAction(self : Faction, banner : Boolean) extends BaseAction("Banner", DarkestSecret)("Place a secret on", banner.?("the banner").|("your site"))

// end
case class WinAction(f : Faction, how : String) extends ForcedAction
case class RandomWinnerAction(random : Faction) extends RandomAction[Faction]
case class GameOverWonAction(self : Faction, f : Faction) extends BaseInfo("Game Over")(f, "won")

trait ViewCardKey { self : UserAction =>
    def card : Card
}

case class ViewCardInfoAction(self : Faction, card : Card) extends BaseInfo(Break ~ "Your cards")(card) with ViewCardKey with OnClickInfo { def param = card }


class Player(val faction : Faction) {
    var favor = 0
    var secrets = 0
    var secretsDown = 0
    var board = 0
    var supply = FirstGame.supply
    var advisers = $[Card]()
    var faceup = Set[Card]()
    var relics = $[Card]()
    var relicsUp = Set[Card]()
    var vision : |[Card] = None
    var pawn : Card = null
    var legacies = $[Card]()
    var legacy : |[Card] = None
    var dealt = $[Card]()

    // this turn
    var tookWealth = false
    var usedRiver = false
    var acted = 0
    var used = Set[Card]()

    def faceupAdvisers = advisers.%(faceup.contains)
    def facedownAdvisers = advisers.%!(faceup.contains)
}

class Game(val setup : $[Faction], val options : $[Meta.O]) extends BaseGame with ContinueGame with LoggedGame { game =>
    var isOver = false

    val factions : $[Faction] = setup

    val states = setup./(f => f -> new Player(f)).toMap

    implicit def faction2player(f : Faction) : Player = states(f)

    // MAP
    var slots = $[Card]()
    var cardsAt = Map[Card, $[Card]]()
    var relicsAt = Map[Card, $[Card]]()
    var troops = Map[Card, Troop]()
    var favorOn = Map[Card, Int]()
    var secretsOn = Map[Card, Int]()
    var banks = Map[Suit, Int]()
    var discards = Map[Region, $[Card]]()
    var worldDeck = $[Card]()
    var relicDeck = $[Card]()

    // BANNERS AND TITLE
    var holder = Map[Banner, Faction]()
    var bannerValue = Map[Banner, Int]()
    var oathkeeper : |[Faction] = None
    var usurper = false

    // TRACKS
    var round = 1
    var limiter = true
    var visionsDrawn = 0
    var order = setup
    var current : Faction = null

    // SEARCH AND CAMPAIGN IN PROGRESS
    var drawn = $[Card]()
    var battle : |[Campaign] = None
    var lastBattle : $[Elem] = $
    var bs : |[BattleState] = None
    var playedFaceup = $[Card]()
    var freeCampaign : |[Card] = None

    // CARD POWERS IN PROGRESS
    var dispossessed = $[Card]()
    var caged = Map[Faction, Int]()
    var saladDone = $[Suit]()
    // power steps taken this turn (the bots stop repeating "any number of times" powers)
    var steps = 0
    // requests refused in a negotiation this turn, not asked again
    var refused = $[(Faction, |[Card])]()
    var pilgrims = 0

    // SETUP SHUFFLES
    var shuffledSites = $[Card]()
    var shuffledRuined = $[Card]()
    var shuffledRelics = $[Card]()
    var shuffledDenizens = $[Card]()
    var shuffledVisions = $[Card]()
    var topStack = $[Card]()
    var middleStack = $[Card]()
    var world : |[World] = None

    var highlightFaction = $[Faction]()

    // QUERIES

    def regionOf(s : Card) = Region.of(slots.indexOf(s))
    def siteData(s : Card) = Atlas(s)
    def pawn(f : Faction) = f.pawn
    def pawnsAt(s : Card) = factions.%(_.pawn == s)
    def ruler(s : Card) : |[Faction] = troops.get(s).flatMap(_.owner)
    def warbandsAt(s : Card) = troops.get(s)./(_.n).|(0)
    def bandited(s : Card) = troops.get(s).exists(t => t.owner.none && t.n > 0)
    def ruled(f : Faction) = slots.%(s => ruler(s).has(f))
    def onMap(f : Faction) = slots.%(s => ruler(s).has(f))./(warbandsAt).sum
    def warbandBank(f : Faction) = FirstGame.warbandsTotal - f.board - onMap(f)
    def tokensOn(c : Card) = favorOn.getOrElse(c, 0) + secretsOn.getOrElse(c, 0)
    def empty(c : Card) = tokensOn(c) == 0
    def denizensAt(s : Card) = cardsAt.getOrElse(s, $[Card]())
    def capacity(s : Card) = s.info.capacity
    def full(s : Card) = denizensAt(s).num >= capacity(s)
    def matching(f : Faction, s : Suit) = f.faceupAdvisers.count(_.suit.has(s))
    def relicCount(f : Faction) = f.relics.num
    def holds(f : Faction, b : Banner) = holder.get(b).has(f)
    def heldBanners(f : Faction) = Banner.all.%(holds(f, _))
    def enemyPawnAt(f : Faction, s : Card) = pawnsAt(s).but(f).any
    def site(f : Faction) = f.pawn
    def region(f : Faction) = regionOf(f.pawn)
    def discardRegion(f : Faction) = Region.next(region(f))

    def searchCost = $(2, 2, 3, 3, 4, 4).lift(visionsDrawn).|(4)

    def mostSites(f : Faction) = ruled(f).num > 0 && factions.but(f).forall(e => ruled(e).num < ruled(f).num)
    def mostRelics(f : Faction) = relicCount(f) > 0 && factions.but(f).forall(e => relicCount(e) < relicCount(f))

    def meetsVision(f : Faction, v : Card) = visionsDrawn >= 3 && (v match {
        case Cards.conquest => mostSites(f)
        case Cards.sanctuary => mostRelics(f)
        case Cards.rebellion => holds(f, PeoplesFavor)
        case Cards.faith => holds(f, DarkestSecret)
        case _ => false
    })

    // TRAVEL (7.2)

    def baseTravel(from : Region, to : Region) = (from, to) match {
        case (Cradle, Cradle) => 1
        case (Cradle, Provinces) => 2
        case (Cradle, Hinterland) => 4
        case (Provinces, _) => 2
        case (Hinterland, Hinterland) => 3
        case (Hinterland, Provinces) => 2
        case (Hinterland, Cradle) => 4
    }

    // Grand Canal and Lost Lagoon make their sites a Coast and an Island
    def coast(s : Card) = siteData(s).coast || denizensAt(s).has(C.grandCanal) || denizensAt(s).has(C.lostLagoon)
    def island(s : Card) = siteData(s).island || denizensAt(s).has(C.lostLagoon)

    def travelCost(from : Card, to : Card) : Int = {
        if (coast(from) && coast(to))
            1
        else
            baseTravel(regionOf(from), regionOf(to)) + (island(to) && coast(from).not).??(2) + siteData(to).mountain.??(1)
    }

    // the Pass (10.5.6): from outside its region, its region's other sites can't be traveled to or targeted unless you rule it
    def passBlocks(f : Faction, to : Card) = {
        val r = regionOf(to)
        region(f) != r && slots.exists(p => p != to && regionOf(p) == r && siteData(p).pass && ruler(p).has(f).not)
    }

    // OATHKEEPER (5.7): Supremacy, ruling the most sites

    def checkOathkeeper() {
        val counts = factions./(f => f -> ruled(f).num).toMap
        val best = counts.values.max
        val tied = factions.%(f => counts(f) == best && best > 0)
        val next = oathkeeper.%(tied.has).orElse(tied.headOption)

        if (next != oathkeeper) {
            next match {
                case Some(f) => log(f, "became the", "Oathkeeper".styled(styles.title))
                case None => log("The", "Oathkeeper".styled(styles.title), "title returned to the bank")
            }
            oathkeeper = next
            usurper = false
            // Chaos Cult
            next.foreach { f =>
                factions.but(f).%(Powers.hasAdviser(_, C.chaosCult)).foreach { e =>
                    if (f.favor > 0) {
                        f.favor -= 1
                        e.favor += 1
                        log(e, "took a favor from", f, "with the", C.chaosCult)
                    }
                }
            }
        }
    }

    def refillBandits() {
        slots.foreach { s =>
            if (warbandsAt(s) == 0 && capacity(s) > 0) {
                troops += s -> Troop(None, capacity(s))
                log(s, "was taken by", capacity(s).hl, "bandits")
            }
        }
    }

    // RESOURCES

    def gainFavor(f : Faction, s : Suit, n : Int) : Int = {
        val k = min(n, banks.getOrElse(s, 0))
        banks += s -> (banks.getOrElse(s, 0) - k)
        f.favor += k
        k
    }

    def gainWarbands(f : Faction, n : Int) : Int = {
        val k = min(n, warbandBank(f))
        f.board += k
        k
    }

    def returnFavorToBanks(n : Int) {
        1.to(n).foreach { _ =>
            val low = Suit.all./(banks(_)).min
            val s = Suit.all.%(banks(_) == low).head
            banks += s -> (banks(s) + 1)
        }
    }

    def discard(f : Faction, l : $[Card]) {
        val r = discardRegion(f)
        l.foreach { c =>
            discards += r -> (c +: discards.getOrElse(r, $[Card]()))
        }
    }

    def removeFromSite(s : Card, c : Card) {
        cardsAt += s -> denizensAt(s).but(c)
        favorOn -= c
        secretsOn -= c
    }

    // where a banner taken in a campaign or by the Conspiracy goes, by its right ribbon
    def bannerCampaign(b : Banner) {
        val v = bannerValue(b)
        b match {
            case PeoplesFavor =>
                returnFavorToBanks(v)
                if (v > 0) log(v.hl, "favor returned from", b, "to the favor banks")
            case DarkestSecret =>
                if (v > 0) log(v.hl, "secret" + (v > 1).??("s"), "burned from", b)
        }
        bannerValue += b -> 0
    }

    // the challenge's left ribbon
    def bannerChallenge(b : Banner, previous : |[Faction]) {
        val v = bannerValue(b)
        b match {
            case PeoplesFavor =>
                returnFavorToBanks(v)
                if (v > 0) log(v.hl, "favor returned from", b, "to the favor banks")
            case DarkestSecret =>
                val half = previous.any.?(v / 2).|(v)
                1.to(half).foreach { _ =>
                    val low = slots./(tokensOn).min
                    val s = slots.%(tokensOn(_) == low).head
                    secretsOn += s -> (secretsOn.getOrElse(s, 0) + 1)
                    log("A secret went to", s)
                }
                previous.foreach { p =>
                    p.secrets += v - half
                    if (v - half > 0) log(p, "took back", (v - half).hl, "secret" + (v - half > 1).??("s"))
                }
        }
        bannerValue += b -> 0
    }

    // CHOICES

    // Vow of Obedience, Secret Police, Sacred Ground
    def mayRevealVision(f : Faction) =
        Powers.hasAdviser(f, C.vowOfObedience).not &&
        (Powers.active(C.secretPolice) && Powers.cardRuler(C.secretPolice).exists(r => r != f && ruler(f.pawn).has(r))).not &&
        (Powers.active(C.sacredGround) && siteOf(C.sacredGround).has(f.pawn).not).not

    implicit def implicitGame : Game = this

    // advisers a card played faceup may join: site-only cards can't, Family Wagon and Vow of Union keep to one suit
    def mayAdvise(f : Faction, c : Card) =
        c.info.restriction != "site" &&
        (Powers.hasAdviser(f, C.familyWagon).not || c.suit.has(Nomad)) &&
        (Powers.hasAdviser(f, C.vowOfUnion).not || c.suit.has(Beast))

    def keepOptions(f : Faction, c : Card) : $[UserAction] = {
        val s = f.pawn
        var l = $[UserAction]()

        def adviserOptions(up : Boolean) {
            val others = f.advisers.but(c)
            if (c == C.piedPiper || Powers.adviserCount(f, $(c)) < Powers.adviserLimit(f))
                l :+= PlayAdviserAction(f, c, up, None)
            else
                others.%(o => o.info.restriction != "locked" || f.faceup.contains(o).not).foreach { d => l :+= PlayAdviserAction(f, c, up, Some(d)) }
        }

        if (c == Cards.conspiracy) {
            pawnsAt(s).but(f).foreach { e =>
                if (Powers.hasAdviser(e, C.lostTongue).not && Powers.holdsRelic(e, C.lostTongue).not) {
                    e.relics.foreach { r => l :+= ConspiracyAction(f, c, e, LootRelic(r)) }
                    heldBanners(e).foreach { b => l :+= ConspiracyAction(f, c, e, LootBanner(b)) }
                }
            }
        }
        else
        if (c.isVision) {
            if (mayRevealVision(f))
                l :+= RevealVisionAction(f, c)
        }
        else {
            val mob = holds(f, PeoplesFavor)
            val homeland = s.info.homeland.exists(c.suit.has)
            val crop = Powers.access(f).has(C.cropRotation)
            val discardable = denizensAt(s).%(_.isDenizen).%(Powers.discardable(f, _))

            if (capacity(s) > 0 && c.info.restriction != "adviser" && Powers.stillBoiling(s).not) {
                if (full(s).not)
                    l :+= PlaySiteAction(f, c, None)
                if (full(s) && homeland || mob || crop)
                    discardable.foreach { d => l :+= PlaySiteAction(f, c, Some(d)) }
            }

            if (mayAdvise(f, c))
                adviserOptions(true)
        }

        if (f.advisers.has(c).not)
            adviserOptions(false)

        l :+= DiscardKeptAction(f, c)

        l
    }

    // the Search modifiers and the persistent powers set off by playing a card (Welcoming Party, Wild Cry, Saddle Makers, Gossip)
    def played(f : Faction, c : Card, up : Boolean, wasAdviser : Boolean) {
        if (up) {
            if (c.isDenizen && wasAdviser.not && Powers.access(f).has(C.welcomingParty)) {
                val k = gainFavor(f, Hearth, 1)
                if (k > 0) log(f, "gained a favor with the", C.welcomingParty)
            }
            if (c.suit.has(Beast) && Powers.access(f).has(C.wildCry)) {
                Powers.gainSupply(f, 1)
                val k = gainWarbands(f, 2)
                log(f, "gained", 1.hl, "Supply and", k.hl, "warbands with the", C.wildCry)
            }
            if (c.suit.has(Nomad) || c.suit.has(Order))
                factions.but(f).%(Powers.hasAdviser(_, C.saddleMakers)).foreach { e =>
                    val k = gainFavor(e, c.suit.get, 2)
                    if (k > 0) log(e, "gained", k.hl, "favor with the", C.saddleMakers)
                }
        }
        else
            factions.but(f).%(Powers.hasAdviser(_, C.gossip)).foreach { e =>
                val k = gainFavor(e, Discord, 1)
                if (k > 0) log(e, "gained a favor with the", C.gossip)
            }
    }

    // Forbidden Forest and Toll Roads keep enemies out; the Travel modifiers make it free
    def travelOptions(f : Faction) : $[(Card, Int, |[Card])] = {
        val acc = Powers.access(f)
        def free(c : Card, cond : Boolean) = acc.has(c) && cond && Powers.canPay(f, c)
        slots.but(f.pawn).%(t => passBlocks(f, t).not)
            .%(t => (denizensAt(t).has(C.forbiddenForest) && Powers.cardRuler(C.forbiddenForest).has(f).not && f.faceupAdvisers.exists(_.suit.has(Beast)).not).not)
            .%(t => toll(f, C.tollRoads, t).not || f.favor >= 1)./~{ t =>
                val base = travelCost(f.pawn, t)
                var l = $[(Card, Int, |[Card])]((t, base, None))
                if (base > 0) {
                    if (free(C.forestPaths, denizensAt(t).exists(_.suit.has(Beast)))) l :+= ((t, 0, Some(C.forestPaths)))
                    else if (free(C.tents, regionOf(t) == region(f))) l :+= ((t, 0, Some(C.tents)))
                    else if (free(C.aFastSteed, f.board <= 3)) l :+= ((t, 0, Some(C.aFastSteed)))
                    else if (denizensAt(t).has(C.wayStation) && (ruler(t).has(f) || f.favor >= 1 + toll(f, C.tollRoads, t).??(1))) l :+= ((t, 0, Some(C.wayStation)))
                    else if (free(C.specialEnvoy, true)) l :+= ((t, 0, Some(C.specialEnvoy)))
                }
                l.%(_._2 <= f.supply)
            }
    }

    def searchSource(src : Int) : Elem = src match {
        case 0 => "the world deck".txt
        case 1 => "the bottom of the world deck".txt
        case 2 => "your region's discard pile".txt
        case 20 => "the bottom of your region's discard pile".txt
        case 30 => "the top of each discard pile".txt
        case n => "the " ~ Region.all(n - 10).elem ~ " discard pile"
    }

    // the Search modifiers that change where and how much (News from Afar, Mushrooms, Errand Boy, Observatory, Wine of Welcome,
    // Painted Trumpet), and Forced Labor
    def searchOptions(f : Faction) : $[SearchAction] = {
        val r = region(f)
        val acc = Powers.access(f)
        def pile(p : Region) = discards.getOrElse(p, $[Card]()).any
        def can(c : Card) = acc.has(c) && Powers.canPay(f, c)
        var l = $[SearchAction]()
        if (worldDeck.any) l :+= SearchAction(f, 0, searchCost, None)
        if (pile(r)) l :+= SearchAction(f, 2, 2, None)
        if (can(C.newsFromAfar)) {
            if (worldDeck.any) l :+= SearchAction(f, 0, 0, Some(C.newsFromAfar))
            if (pile(r)) l :+= SearchAction(f, 2, 0, Some(C.newsFromAfar))
        }
        if (can(C.mushrooms) && pile(r)) l :+= SearchAction(f, 20, 0, Some(C.mushrooms))
        if (can(C.errandBoy)) Region.all.but(r).%(pile).foreach(p => l :+= SearchAction(f, 10 + Region.all.indexOf(p), 2, Some(C.errandBoy)))
        else if (acc.has(C.observatory) && siteOf(C.observatory).has(f.pawn)) Region.all.but(r).%(pile).foreach(p => l :+= SearchAction(f, 10 + Region.all.indexOf(p), 2, Some(C.observatory)))
        if (can(C.wineOfWelcome) && worldDeck.any) l :+= SearchAction(f, 1, searchCost, Some(C.wineOfWelcome))
        if (acc.has(C.paintedTrumpet) && Region.all.exists(pile)) l :+= SearchAction(f, 30, 2, Some(C.paintedTrumpet))
        if (toll(f, C.forcedLabor, f.pawn) && f.favor < 1) $
        else l.%(_.cost <= f.supply)
    }

    // Muster (7.4) with Pressgangs, Initiation Rite, Vow of Beastkin, Downtrodden, Rowdy Pub and Animal Playmates
    def musterOptions(f : Faction) : $[MusterAction] = {
        val s = f.pawn
        val acc = Powers.access(f)
        val rite = Powers.hasAdviser(f, C.initiationRite)
        val beastkin = Powers.hasAdviser(f, C.vowOfBeastkin)
        if ((rite.?(f.secrets).|(f.favor)) < 1 || warbandBank(f) == 0)
            $
        else
            acc.has(C.pressgangs).?(denizensAt(s)).|(emptyDenizens(s))
                .%(d => beastkin.not || d.suit.exists(x => f.faceupAdvisers.exists(_.suit.has(x))))./{ d =>
                    val least = d.suit.exists(x => Suit.all.but(x).forall(o => banks(o) > banks(x)))
                    val n = 1 + d.suit./(Powers.suitCount(f, _)).|(0) + beastkin.??(1) + (acc.has(C.downtrodden) && least).??(2) + (d == C.rowdyPub).??(1)
                    val cost = (acc.has(C.animalPlaymates) && d.suit.has(Beast)).?(0).|(1)
                    MusterAction(f, d, n, cost)
                }.%(_.cost <= f.supply)
    }

    // Trade (7.5) with Map Library, Small Friends, Curfew, Secret Signal, The Old Oak, Birdsong, Cup of Plenty, Awaited Return and
    // Vow of Poverty
    def tradeOptions(f : Faction) : $[UserAction] = {
        val s = f.pawn
        val acc = Powers.access(f)
        val library = acc.has(C.mapLibrary) && siteOf(C.mapLibrary).has(s)
        val sites = ($(s) ++ library.??(slots.%(regionOf(_) == region(f))) ++ acc.has(C.smallFriends).??(slots.%(t => denizensAt(t).exists(_.suit.has(Beast))))).distinct
        val cards = sites./~(emptyDenizens).%(_.suit.any).%(d => toll(f, C.curfew, siteOf(d).get).not || f.favor >= 1 + 2)
        cards./~{ d =>
            val x = d.suit.get
            val m = Powers.suitCount(f, x)
            val freeTrade = (acc.has(C.birdsong) && (x == Beast || x == Nomad)) || (Powers.holdsRelic(f, C.cupOfPlenty) && m == 0)
            val costs = $(freeTrade.?(0).|(1)) ++ (acc.has(C.awaitedReturn) && f.board > 0 && freeTrade.not).?(-1)
            val nf = (1 + m == 1 && acc.has(C.secretSignal)).?(2).|(1 + m)
            val ns = m + (d == C.theOldOak && f.faceupAdvisers.exists(_.suit.has(Beast))).??(1)
            costs./~{ cost =>
                $(TradeFavorAction(f, d, nf, cost) ! (f.secrets < 1 || Powers.hasAdviser(f, C.vowOfPoverty)), TradeSecretsAction(f, d, ns, cost) ! (f.favor < 2 || ns < 1))
            }.%(a => (a match { case TradeFavorAction(_, _, _, c) => c ; case TradeSecretsAction(_, _, _, c) => c ; case _ => 0 }) <= f.supply)
        }
    }

    // Defame: after trading with a Discord card, burn a favor from any player board
    def defame(f : Faction, d : Card) {
        if (d.suit.has(Discord) && Powers.access(f).has(C.defame)) {
            factions.but(f).%(_.favor > 0).sortBy(-_.favor).headOption.foreach { e =>
                burnFavor(e, 1)
                log(f, "defamed", e)
            }
        }
    }

    def conquestOptions(f : Faction, at : Card) : $[Card] = {
        if (canConquest(f, at).not)
            $
        else {
            val d = ruler(at)
            slots.but(at).%(t => warbandsAt(t) > 0 && ruler(t) == d && passBlocks(f, t).not)
        }
    }

    def canConquest(f : Faction, at : Card) = capacity(at) > 0 && warbandsAt(at) > 0 && ruler(at).has(f).not

    // Oaken and Rotting Fortress: players there can't be raided
    def raidable(f : Faction, e : Faction) : Boolean = {
        val s = e.pawn
        (denizensAt(s).has(C.oakenFortress) && Powers.cardRuler(C.oakenFortress).has(e)).not &&
        (denizensAt(s).has(C.rottingFortress) && f.faceupAdvisers.exists(_.suit.has(Beast)).not).not
    }

    def raidLoot(f : Faction, e : Faction) : $[Loot] = {
        val nomad = (ruled(f)./~(denizensAt) ++ f.faceupAdvisers).exists(_.suit.has(Nomad))
        if (Powers.holdsRelic(e, C.lostTongue) || Powers.hasAdviser(e, C.lostTongue) && nomad.not)
            $
        else {
            val circlet = Powers.holdsRelic(e, C.circletOfCommand)
            val vault = Powers.active(C.forgottenVault) && Powers.cardRuler(C.forgottenVault).has(e)
            val relics = (circlet || vault).?($[Card]()).|(e.relics.%(e.relicsUp.contains))
            val banners = circlet.?($[Banner]()).|(heldBanners(e).%{
                case PeoplesFavor => (Powers.active(C.hallOfDebate) && Powers.cardRuler(C.hallOfDebate).has(e)).not
                case DarkestSecret => (Powers.active(C.tomeGuardians) && Powers.cardRuler(C.tomeGuardians).has(e)).not
            })
            relics./(LootRelic(_)) ++ banners./(LootBanner(_))
        }
    }

    def campaignMenu(f : Faction, at : Card, free : Boolean) : Continue =
        Ask(f)
            .when(canConquest(f, at))(ConquestMenuAction(f, $(at), free))
            .each(pawnsAt(at).but(f).%(raidable(f, _)))(e => RaidMenuAction(f, e, $, free))
            .cancel

    def canCampaign(f : Faction) = Powers.hasAdviser(f, C.vowOfPeace).not && (canConquest(f, f.pawn) || pawnsAt(f.pawn).but(f).exists(raidable(f, _)))

    def emptyDenizens(s : Card) = denizensAt(s).%(empty)

    def canForge(f : Faction) = siteData(f.pawn).forge.exists { case (a, b) => f.favor >= a && f.secrets >= b } && ruler(f.pawn).has(f) && emptyDenizens(f.pawn).num >= 3 && relicDeck.any

    // Relic Patrols and Bandit Patrols keep enemies from recovering
    def canRecover(f : Faction) = relicsAt.getOrElse(f.pawn, $[Card]()).any && siteData(f.pawn).recover > 0 &&
        (Powers.active(C.relicPatrols) && Powers.cardRuler(C.relicPatrols).exists(r => r != f && ruler(f.pawn).has(r))).not &&
        (Powers.active(C.banditPatrols) && Powers.cardRuler(C.banditPatrols).has(f).not && bandited(f.pawn)).not

    def canRecoverDeck(f : Faction) = relicDeck.any && Powers.access(f).has(C.drownedLibrary) && siteOf(C.drownedLibrary).has(f.pawn) && Powers.canPay(f, C.drownedLibrary)

    // Sigils and the School of Vines challenge from afar; Vow of Silence; Oaken and Rotting Fortress protect their sites' players
    def challengeOptions(f : Faction) : $[(Banner, Int)] = Banner.all.%(holds(f, _).not).%(b => holder.get(b).forall { e =>
        val far = (b == DarkestSecret && Powers.holdsRelic(f, C.sigilOfTheEye)) || (b == PeoplesFavor && Powers.holdsRelic(f, C.sigilOfTheHeart)) || Powers.access(f).has(C.schoolOfVines)
        (e.pawn == f.pawn || far) && raidable(f, e)
    }).%(b => b != DarkestSecret || Powers.hasAdviser(f, C.vowOfSilence).not)./~{ b =>
        val have = (b == PeoplesFavor).?(f.favor).|(f.secrets)
        val cur = bannerValue(b)
        (cur + 1).to(have)./(n => (b, n))
    }

    def actMenu(f : Faction) : Ask = {
        val s = f.pawn
        var a = Ask(f)

        // major
        if (searchOptions(f).any)
            a = a.add(SearchMenuAction(f))
        if (travelOptions(f).any)
            a = a.add(TravelMenuAction(f))
        if (f.supply >= 2 && canCampaign(f))
            a = a.add(CampaignMenuAction(f))
        if (musterOptions(f).any)
            a = a.add(MusterMenuAction(f))
        if (tradeOptions(f).any)
            a = a.add(TradeMenuAction(f))
        if (f.supply >= 1 && canForge(f))
            a = a.add(ForgeAction(f))
        if (f.supply >= 1 && canRecover(f))
            a = a.add(RecoverAction(f, false))
        if (f.supply >= 1 && canRecoverDeck(f))
            a = a.add(RecoverAction(f, true))
        if (f.supply >= 1 && challengeOptions(f).any && Powers.hasAdviser(f, C.vowOfDivision).not)
            a = a.add(ChallengeMenuAction(f))

        // minor
        if (f.facedownAdvisers.any)
            a = a.add(AdviserMenuAction(f))
        if (Powers.actions(f).any)
            a = a.add(PowersMenuAction(f))
        if (negotiators(f).any)
            a = a.add(NegotiateMenuAction(f))
        f.relics.%!(f.relicsUp.contains).foreach { r => a = a.add(RevealRelicAction(f, r)) }
        if (ruler(s).has(f) && warbandsAt(s) > 1)
            a = a.add(WarbandToBoardAction(f))
        if (ruler(s).has(f) && f.board > 0)
            a = a.add(WarbandToSiteAction(f))
        if (holds(f, PeoplesFavor) && f.favor > 0)
            a = a.add(MobFavorAction(f))
        if (holds(f, DarkestSecret)) {
            slots.but(s).%(t => secretsOn.getOrElse(t, 0) > 0).foreach { t => a = a.add(FlameMoveAction(f, t)) }
            if (f.secrets > 0) {
                a = a.add(FlameSecretAction(f, true))
                a = a.add(FlameSecretAction(f, false))
            }
        }

        a.add(EndActAction(f))
    }

    def spend(f : Faction, n : Int) {
        f.supply -= n
        f.acted += 1
    }

    // CARDS AND PIECES MOVED BY POWERS

    def siteOf(c : Card) : |[Card] = slots.find(s => denizensAt(s).has(c))

    // Brass Army: whenever its holder's pawn moves, they flip a secret facedown or bury it
    def movePawn(f : Faction, s : Card) {
        if (f.pawn != s && Powers.holdsRelic(f, C.brassArmy)) {
            if (f.secrets > 0) {
                f.secrets -= 1
                f.secretsDown += 1
            }
            else {
                buryRelic(f, C.brassArmy)
                log(f, "buried the", C.brassArmy)
            }
        }
        f.pawn = s
    }

    def takeRelic(to : Faction, from : Faction, r : Card) {
        val up = from.relicsUp.contains(r)
        from.relics = from.relics.but(r)
        from.relicsUp -= r
        to.relics :+= r
        if (up) to.relicsUp += r
    }

    // the glossary's discard: denizens to the discard pile past the card's region, edifices out of the game
    def discardFromSite(f : Faction, d : Card) {
        siteOf(d).foreach { s =>
            val n = secretsOn.getOrElse(d, 0)
            favorOn.get(d).foreach(k => d.suit.foreach(b => banks += b -> (banks(b) + k)))
            removeFromSite(s, d)
            f.secretsDown += n
            if (d.isEdifice.not) {
                val r = Region.next(regionOf(s))
                discards += r -> (d +: discards.getOrElse(r, $[Card]()))
            }
            log(f, "discarded", d, "from", s)
        }
    }

    def discardAdviser(f : Faction, e : Faction, a : Card) {
        e.advisers = e.advisers.but(a)
        e.faceup -= a
        discard(e, $(a))
        log(f, "discarded", e.elem ~ "'s", a)
    }

    def bury(f : Faction, r : Card) = buryRelic(f, r)

    def buryRelic(f : Faction, r : Card) {
        f.relics = f.relics.but(r)
        f.relicsUp -= r
        relicDeck :+= r
    }

    def buryDenizen(d : Card) {
        favorOn.get(d).foreach(k => d.suit.foreach(b => banks += b -> (banks(b) + k)))
        favorOn -= d
        secretsOn -= d
        if (d.isEdifice.not)
            worldDeck :+= d
    }

    // Vow of Division and Vow of Silence take what enemies burn
    def burnFavor(f : Faction, n : Int, raider : |[Faction] = None) {
        f.favor -= n
        factions.but(f).find(e => Powers.hasAdviser(e, C.vowOfDivision) && raider.has(e).not).foreach { e =>
            e.favor += n
            log(e, "took the burned favor with the", C.vowOfDivision)
        }
    }

    def burnSecrets(f : Faction, n : Int) {
        f.secrets -= n
        factions.but(f).find(e => Powers.hasAdviser(e, C.vowOfSilence)).foreach { e =>
            e.secrets += n
            log(e, "took the burned secrets with the", C.vowOfSilence)
        }
    }

    def advanceRound() {
        if (round < FirstGame.rounds) {
            round += 1
            if (round >= FirstGame.limiterRound)
                limiter = false
            log("The round marker advanced to", round.hl)
        }
    }

    // the Rest Phase's cleanup (6.4.2)
    def restCleanup(f : Faction) {
        val cards = slots./~(denizensAt) ++ factions./~(_.advisers) ++ factions./~(_.relics)
        cards.foreach { d =>
            favorOn.get(d).foreach { n =>
                d.suit match {
                    case Some(s) => banks += s -> (banks(s) + n)
                    case None => returnFavorToBanks(n)
                }
                favorOn -= d
            }
            secretsOn.get(d).foreach { n =>
                f.secrets += n
                secretsOn -= d
            }
        }
        f.secrets += f.secretsDown
        f.secretsDown = 0
    }

    // the persistent powers that make enemies give favor to their ruler (Toll Roads, Curfew, Forced Labor, Way Station)
    def giveTo(f : Faction, c : Card, n : Int) {
        f.favor -= n
        Powers.cardRuler(c) match {
            case Some(r) =>
                r.favor += n
                log(f, "gave", n.hl, "favor to", r, "for the", c)
            case None =>
                log(f, "burned", n.hl, "favor for the", c)
        }
    }

    def toll(f : Faction, c : Card, s : Card) = Powers.active(c) && Powers.cardRuler(c).has(f).not && Powers.cardRuler(c).exists(r => ruler(s).has(r))

    // INFO

    // NEGOTIATE (8.5): players at your site, or anyone with the Tribunal
    def negotiators(f : Faction) : $[Faction] = factions.but(f).%(e => e.pawn == f.pawn || (Powers.access(f).has(C.theTribunal)))

    def info(waiting : $[Faction], self : |[Faction], actions : $[UserAction]) : $[Info] = {
        self./~(f => (f.advisers ++ f.relics ++ f.vision.$)./(c => ViewCardInfoAction(f, c)))
    }

    def loggedPerform(action : Action, soft : Void) : Continue = {
        val c = performInternal(action, soft)

        if (battle.none && slots.any && isOver.not) {
            refillBandits()
            checkOathkeeper()
        }

        highlightFaction = c match {
            case Ask(f, _) => $(f)
            case MultiAsk(a, _) => a./(_.faction)
            case _ => $
        }

        c
    }

    def performInternal(a : Action, soft : Void) : Continue = {
        implicit val action = a

        action match {
            // SETUP (rule 3)
            case StartAction(version) =>
                log("HRF".hl, "version", gaming.version.hlb)
                log("Oath: New Foundations".hlb, "(the first game, no Empire)")

                if (version != gaming.version)
                    log("Saved game version", version.hlb)

                log("Lineages", setup./(_.elem).comma)

                Shuffle[Card](Cards.sites, SitesShuffledAction(_))

            case SitesShuffledAction(l) =>
                shuffledSites = l
                Shuffle[Card](Cards.ruined, RuinedShuffledAction(_))

            case RuinedShuffledAction(l) =>
                shuffledRuined = l
                Shuffle[Card](Cards.relics, RelicsShuffledAction(_))

            case RelicsShuffledAction(l) =>
                shuffledRelics = l
                Shuffle[Card](Cards.denizens, DenizensShuffledAction(_))

            case DenizensShuffledAction(l) =>
                shuffledDenizens = World.pick(l)
                Shuffle[Card](Cards.visions, VisionsShuffledAction(_))

            case VisionsShuffledAction(l) =>
                shuffledVisions = l
                val (top, _, _) = World.stacks(setup.num, shuffledDenizens)
                Shuffle[Card](top ++ l.take(FirstGame.topStack._2), TopShuffledAction(_))

            case TopShuffledAction(l) =>
                topStack = l
                val (_, middle, _) = World.stacks(setup.num, shuffledDenizens)
                Shuffle[Card](middle ++ shuffledVisions.drop(FirstGame.topStack._2), MiddleShuffledAction(_))

            case MiddleShuffledAction(l) =>
                middleStack = l
                Shuffle[Card](Cards.legacies, LegaciesShuffledAction(_))

            case LegaciesShuffledAction(l) =>
                val (_, _, rest) = World.stacks(setup.num, shuffledDenizens)
                val legacies = l
                world = Some(World.firstGame(setup, shuffledSites, shuffledRuined, shuffledRelics, shuffledDenizens, shuffledVisions, topStack, middleStack, rest, legacies, setup.head))
                Random[Faction](setup, FirstPlayerAction(_))

            case FirstPlayerAction(first) =>
                val w = world.get.copy(first = first)
                world = Some(w)

                // the World becomes the game
                slots = w.sites./(_.site)
                w.sites.foreach { s =>
                    cardsAt += s.site -> s.cards
                    relicsAt += s.site -> s.relics
                    if (s.favor > 0) favorOn += s.site -> s.favor
                    if (s.secrets > 0) secretsOn += s.site -> s.secrets
                    if (s.bandits > 0) troops += s.site -> Troop(None, s.bandits)
                }
                worldDeck = w.worldDeck
                relicDeck = w.relicDeck
                dispossessed = w.dispossessed
                discards = w.discards.toMap
                banks = w.banks.toMap
                w.dealt.foreach { case (f, l) => f.dealt = l }
                w.legacies.foreach { case (f, l) => f.legacies = l }

                bannerValue = Map(PeoplesFavor -> FirstGame.peoplesFavor, DarkestSecret -> FirstGame.darkestSecret)

                factions.foreach { f =>
                    f.favor = FirstGame.favor
                    f.secrets = FirstGame.secrets
                    f.board = FirstGame.warbands
                    f.supply = FirstGame.supply
                }

                val i = setup.indexOf(first)
                order = setup.drop(i) ++ setup.take(i)

                Region.all.foreach { r =>
                    log(r, r.slots./(slots(_))./(_.elem).comma)
                }

                log(first, "goes first")

                SetupPlayerAction(order.head)

            case SetupPlayerAction(f) =>
                if (f.pawn == null)
                    Ask(f).each(slots)(SetupPawnAction(f, _))
                else
                if (f.legacy.none)
                    Ask(f).each(f.legacies)(SetupLegacyAction(f, _))
                else
                    Ask(f).each(f.dealt)(SetupAdviserAction(f, _))

            case SetupPawnAction(f, s) =>
                f.pawn = s
                log(f, "placed their pawn at", s)
                Powers.pawnPlaced(f, s)
                SetupPlayerAction(f)

            case SetupLegacyAction(f, l) =>
                f.legacy = Some(l)
                log(f, "kept a legacy")
                SetupPlayerAction(f)

            case SetupAdviserAction(f, c) =>
                f.advisers :+= c
                discard(f, f.dealt.but(c))
                f.dealt = $
                log(f, "kept an adviser and discarded two cards to the", discardRegion(f), "discard pile")

                val i = order.indexOf(f)
                if (i + 1 < order.num)
                    SetupPlayerAction(order(i + 1))
                else
                    EdificeSetupAction(slots./~(denizensAt).%(_.isEdifice), RoundStartAction)

            // ROUNDS (6)
            case RoundStartAction =>
                log(DoubleLine)
                log("Round", round.hlb)
                Milestone(TurnAction(order.head))

            case TurnAction(f) =>
                current = f
                f.tookWealth = false
                f.usedRiver = false
                f.acted = 0
                f.used = Set()
                steps = 0
                refused = $
                log(SingleLine)
                log(f, "takes their turn at", f.pawn)
                WakeAction(f)

            case WakeAction(f) =>
                if (oathkeeper.has(f) && usurper)
                    WinAction(f, "as the Usurper")
                else {
                    if (oathkeeper.has(f) && limiter.not) {
                        usurper = true
                        log(f, "became the", "Usurper".styled(styles.title))
                    }

                    f.vision.%(meetsVision(f, _)) match {
                        case Some(v) => WinAction(f, "fulfilling the " + v.name)
                        case None => WakePowersAction(f)
                    }
                }

            case WakePowersAction(f) =>
                            val s = f.pawn
                            Ask(f)
                                .when(f.tookWealth.not && enemyPawnAt(f, s).not && favorOn.getOrElse(s, 0) > 0)(TakeWealthAction(f, true))
                                .when(f.tookWealth.not && enemyPawnAt(f, s).not && secretsOn.getOrElse(s, 0) > 0)(TakeWealthAction(f, false))
                                .some((f.usedRiver.not && siteData(s).river).?(slots.but(s).%(siteData(_).river)).|($))(t => $(RiverAction(f, t)))
                                .each(Powers.wakes(f))(c => UsePowerAction(f, c, WakePowersAction(f)))
                                .add(WakeDoneAction(f))

            case TakeWealthAction(f, favor) =>
                val s = f.pawn
                f.tookWealth = true
                if (favor) {
                    favorOn += s -> (favorOn(s) - 1)
                    f.favor += 1
                }
                else {
                    secretsOn += s -> (secretsOn(s) - 1)
                    f.secrets += 1
                }
                log(f, "took", favor.?("a favor").|("a secret"), "from", s)
                WakePowersAction(f)

            case RiverAction(f, s) =>
                f.usedRiver = true
                movePawn(f, s)
                log(f, "followed the river to", s)
                WakePowersAction(f)

            case FreeCampaignAction(f, c) =>
                campaignMenu(f, f.pawn, true)

            case SkipFreeCampaignAction(f, c) =>
                ActAction(f)

            case NegotiateMenuAction(f) =>
                Ask(f).each(negotiators(f))(e => NegotiatePickAction(f, e)).cancel

            case WakeDoneAction(f) =>
                ActAction(f)

            case ActAction(f) =>
                freeCampaign match {
                    case Some(c) =>
                        freeCampaign = None
                        if (canCampaign(f))
                            Ask(f).add(FreeCampaignAction(f, c)).add(SkipFreeCampaignAction(f, c))
                        else
                            actMenu(f)
                    case None =>
                        actMenu(f)
                }

            case EndActAction(f) =>
                RestAction(f)

            case RestAction(f) =>
                // 6.4.1: Rest powers first
                val l = Powers.rests(f)
                if (l.any)
                    Ask(f).each(l)(c => UsePowerAction(f, c, RestAction(f))).add(RestDoneAction(f))
                else
                    RestCleanupAction(f)

            case RestDoneAction(f) =>
                RestCleanupAction(f)

            case RestCleanupAction(f) =>
                // favor on denizens back to the banks, secrets on denizens and relics back to the board, facedown secrets faceup
                restCleanup(f)

                val bank = warbandBank(f)
                val base = (bank >= 9).?(6).|((bank >= 4).?(5).|(4))
                val before = f.supply
                f.supply = min(FirstGame.supply, base + before)
                log(f, "rested, Supply", f.supply.hl)

                val i = order.indexOf(f)
                if (i + 1 < order.num)
                    TurnAction(order(i + 1))
                else
                    RoundEndAction

            case RoundEndAction =>
                if (round == FirstGame.limiterRound - 1 && limiter) {
                    limiter = false
                    log("The", "Usurper Limiter".styled(styles.title), "came off the round track")
                }

                if (round >= FirstGame.rounds) {
                    log("War Exhaustion".styled(styles.title))
                    val usurpers = oathkeeper.%(_ => usurper)
                    val visionaries = Cards.visionOrder./~(v => factions.%(f => f.vision.has(v) && meetsVision(f, v)))
                    usurpers.orElse(visionaries.headOption) match {
                        case Some(f) => WinAction(f, usurpers.any.?("as the Usurper").|("fulfilling the " + f.vision.get.name))
                        case None =>
                            oathkeeper match {
                                case Some(f) => WinAction(f, "as the Oathkeeper")
                                case None => Random[Faction](factions, RandomWinnerAction(_))
                            }
                    }
                }
                else {
                    round += 1
                    RoundStartAction
                }

            case RandomWinnerAction(f) =>
                WinAction(f, "chosen at random, as no one held the Oathkeeper title")

            // SEARCH (7.1)
            case SearchMenuAction(f) =>
                Ask(f).add(searchOptions(f)).cancel

            case SearchAction(f, src, cost, via) =>
                via.foreach { v => Powers.pay(f, v) ; f.used += v }
                if (toll(f, C.forcedLabor, f.pawn))
                    giveTo(f, C.forcedLabor, 1)
                spend(f, cost)
                drawn = $
                val r = region(f)
                val more = Powers.access(f).has(C.augury).??(1) + Powers.holdsRelic(f, C.truthfulHarp).??(2)
                def fromWorld(bottom : Boolean) {
                    var stop = false
                    1.to(3 + more).foreach { _ =>
                        if (stop.not && worldDeck.any) {
                            val c = bottom.?(worldDeck.last).|(worldDeck.head)
                            worldDeck = worldDeck.but(c)
                            drawn :+= c
                            if (c.isVision) {
                                visionsDrawn += 1
                                stop = true
                                log(f, "drew a Vision,", c, "(Visions Drawn", visionsDrawn.hl ~ ")")
                            }
                        }
                    }
                }
                def fromPile(p : Region, n : Int, bottom : Boolean) {
                    1.to(n).foreach { _ =>
                        discards.getOrElse(p, $[Card]()) match {
                            case Nil =>
                            case l =>
                                val c = bottom.?(l.last).|(l.head)
                                discards += p -> l.but(c)
                                drawn :+= c
                        }
                    }
                }
                src match {
                    case 0 => fromWorld(false)
                    case 1 => fromWorld(true)
                    case 2 => fromPile(r, 3 + more, false)
                    case 20 => fromPile(r, 1, true)
                    case 30 => Region.all.foreach(p => fromPile(p, 1, false))
                    case n => fromPile(Region.all(n - 10), 3 + more, false)
                }
                if (src <= 1 && Powers.access(f).has(C.huntingParty))
                    freeCampaign = Some(C.huntingParty)
                log(f, "searched", searchSource(src), "and drew", drawn.num.hl, "card" + (drawn.num != 1).??("s"))
                Ask(f).each(drawn)(c => KeepCardAction(f, c))

            case KeepCardAction(f, c) =>
                val rest = drawn.but(c)
                discard(f, rest)
                if (rest.any)
                    log(f, "discarded", rest./(_.elem).comma)
                drawn = $
                KeepAction(f, c)

            case KeepAction(f, c) =>
                Ask(f).add(keepOptions(f, c))

            case PlaySiteAction(f, c, d) =>
                val s = f.pawn
                val was = f.advisers.has(c)
                f.advisers = f.advisers.but(c)
                d.foreach { d =>
                    removeFromSite(s, d)
                    discard(f, $(d))
                    log(f, "discarded", d, "from", s)
                }
                cardsAt += s -> (denizensAt(s) :+ c)
                val n = c.suit./(gainFavor(f, _, 1)).|(0)
                log(f, "played", c, "to", s, (n > 0).?("and took a favor"))
                played(f, c, true, was)
                WhenPlayedAction(f, c, ActAction(f))

            case PlayAdviserAction(f, c, up, d) =>
                val was = f.advisers.has(c)
                d.foreach { d =>
                    f.advisers = f.advisers.but(d)
                    f.faceup -= d
                    discard(f, $(d))
                    log(f, "discarded the adviser", f.faceup.contains(d).?(d.elem).|("a facedown card".txt))
                }
                if (f.advisers.has(c).not)
                    f.advisers :+= c
                if (up)
                    f.faceup += c
                log(f, "played", up.?(c.elem).|("a card".txt), "as an adviser", up.?("faceup").|("facedown"))
                played(f, c, up, was)
                if (up && c == C.vowOfKinship) {
                    banks += Nomad -> (banks(Nomad) + f.favor)
                    f.favor = 0
                }
                // Family Wagon and Vow of Union bury the advisers of other suits
                if (up && (c == C.familyWagon || c == C.vowOfUnion))
                    f.advisers.but(c).%(f.faceup.contains).%!(mayAdvise(f, _)).foreach { o =>
                        f.advisers = f.advisers.but(o)
                        f.faceup -= o
                        buryDenizen(o)
                        log(f, "buried", o)
                    }
                if (up) WhenPlayedAction(f, c, ActAction(f)) else ActAction(f)

            case RevealVisionAction(f, c) =>
                f.advisers = f.advisers.but(c)
                f.vision.foreach { v =>
                    discard(f, $(v))
                    log(f, "discarded", v)
                }
                f.vision = Some(c)
                log(f, "revealed the", c)
                factions.but(f).%(Powers.hasAdviser(_, C.bookBinders)).foreach { e =>
                    val k = gainFavor(e, Suit.all.maxBy(banks(_)), 2)
                    if (k > 0) log(e, "gained", k.hl, "favor with the", C.bookBinders)
                }
                ActAction(f)

            case ConspiracyAction(f, c, e, loot) =>
                f.advisers = f.advisers.but(c)
                f.faceup -= c
                log(f, "played the", c, "and took", loot, "from", e)
                loot match {
                    case LootRelic(r) =>
                        e.relics = e.relics.but(r)
                        e.relicsUp -= r
                        f.relics :+= r
                        f.relicsUp += r
                    case LootBanner(b) =>
                        holder += b -> f
                        bannerCampaign(b)
                }
                log(c, "returned to the box")
                ActAction(f)

            case DiscardKeptAction(f, c) =>
                f.advisers = f.advisers.but(c)
                f.faceup -= c
                    discard(f, $(c))
                log(f, "discarded", c)
                ActAction(f)

            // TRAVEL (7.2)
            case TravelMenuAction(f) =>
                Ask(f).each(travelOptions(f)) { case (s, c, via) => TravelAction(f, s, c, via) }.cancel

            case TravelAction(f, s, c, via) =>
                val from = f.pawn
                via.foreach { v =>
                    if (v == C.wayStation) {
                        if (ruler(s).has(f).not) giveTo(f, v, 1)
                    }
                    else {
                        Powers.pay(f, v)
                        f.used += v
                    }
                }
                spend(f, c)
                movePawn(f, s)
                log(f, "traveled to", s, "for", c.hl, "Supply", via./(v => "with the " ~ v.elem))
                if (toll(f, C.tollRoads, s))
                    giveTo(f, C.tollRoads, 1)
                if (Powers.active(C.graspingVines) && Powers.cardRuler(C.graspingVines).exists(r => r != f && ruler(from).has(r)) && f.board > 0) {
                    f.board -= 1
                    log(f, "lost a warband to the", C.graspingVines)
                }
                if (Powers.hasAdviser(f, C.tyrant) && warbandsAt(s) > 0)
                    Powers.kill(ChooseSite(s))
                if (denizensAt(s).has(C.boilingLake) && ruler(s).has(f).not) {
                    val k = min(2, f.board)
                    f.board -= k
                    if (k > 0) log(f, "lost", k.hl, "warbands to the", C.boilingLake)
                }
                if (Powers.holdsRelic(f, C.dragonskinDrum)) {
                    val k = gainWarbands(f, 1)
                    if (k > 0) log(f, "gained a warband with the", C.dragonskinDrum)
                }
                if (Powers.access(f).has(C.hospitality))
                    denizensAt(s)./~(_.suit).find(x => f.faceupAdvisers.exists(_.suit.has(x)) && banks(x) > 0).foreach { x =>
                        gainFavor(f, x, 1)
                        log(f, "gained a favor with", C.hospitality)
                    }
                if (via.has(C.specialEnvoy)) RestAction(f) else ActAction(f)

            // CAMPAIGN (7.3)
            case CampaignMenuAction(f) =>
                campaignMenu(f, f.pawn, false)

            case ConquestMenuAction(f, l, free) =>
                val options = conquestOptions(f, l.head)
                val more = options.%(s => l.has(s).not && options.indexOf(s) > l.drop(1)./(options.indexOf).maxOr(-1))
                Ask(f)
                    .add(CampaignGoAction(f, Campaign(f, ruler(l.head), false, l, $, free)))
                    .each(more)(s => ConquestTargetAction(f, l, s, free))
                    .cancel

            case ConquestTargetAction(f, l, s, free) =>
                Force(ConquestMenuAction(f, l :+ s, free))

            case RaidMenuAction(f, e, l, free) =>
                val all = raidLoot(f, e)
                val more = all.%(x => l.has(x).not && all.indexOf(x) > l./(all.indexOf).maxOr(-1))
                Ask(f)
                    .add(CampaignGoAction(f, Campaign(f, Some(e), true, $, l, free)))
                    .each(more)(x => RaidTargetAction(f, e, l, x, free))
                    .cancel

            case RaidTargetAction(f, e, l, x, free) =>
                Force(RaidMenuAction(f, e, l :+ x, free))

            // MUSTER, TRADE (7.4, 7.5)
            case MusterMenuAction(f) =>
                Ask(f).add(musterOptions(f)).cancel

            case MusterAction(f, d, n, cost) =>
                spend(f, cost)
                if (Powers.hasAdviser(f, C.initiationRite)) {
                    f.secrets -= 1
                    secretsOn += d -> (secretsOn.getOrElse(d, 0) + 1)
                }
                else {
                    f.favor -= 1
                    favorOn += d -> (favorOn.getOrElse(d, 0) + 1)
                }
                val k = gainWarbands(f, n)
                log(f, "mustered", k.hl, "warband" + (k > 1).??("s"), "from", d)
                if (Powers.access(f).has(C.knightsErrant))
                    freeCampaign = Some(C.knightsErrant)
                ActAction(f)

            case TradeMenuAction(f) =>
                Ask(f).add(tradeOptions(f)).cancel

            case TradeFavorAction(f, d, n, cost) =>
                if (cost < 0) { f.board -= 1 ; f.acted += 1 } else spend(f, cost)
                if (toll(f, C.curfew, siteOf(d).|(f.pawn)))
                    giveTo(f, C.curfew, 1)
                f.secrets -= 1
                secretsOn += d -> (secretsOn.getOrElse(d, 0) + 1)
                val k = gainFavor(f, d.suit.get, n)
                log(f, "traded a secret at", d, "for", k.hl, "favor")
                defame(f, d)
                ActAction(f)

            case TradeSecretsAction(f, d, n, cost) =>
                if (cost < 0) { f.board -= 1 ; f.acted += 1 } else spend(f, cost)
                if (toll(f, C.curfew, siteOf(d).|(f.pawn)))
                    giveTo(f, C.curfew, 1)
                if (siteOf(d).exists(t => denizensAt(t).has(C.hallowedSpring))) {
                    f.favor -= 2
                    favorOn += d -> (favorOn.getOrElse(d, 0) + 2)
                }
                else {
                    f.favor -= 1
                    favorOn += d -> (favorOn.getOrElse(d, 0) + 1)
                    burnFavor(f, 1)
                }
                f.secrets += n
                log(f, "traded favor at", d, "for", n.hl, "secret" + (n > 1).??("s"))
                defame(f, d)
                ActAction(f)

            // FORGE (7.6)
            case ForgeAction(f) =>
                spend(f, 1)
                val (fv, sc) = siteData(f.pawn).forge.get
                val l = emptyDenizens(f.pawn).take(3)
                l.take(fv).foreach { d => favorOn += d -> 1 }
                l.drop(fv).foreach { d => secretsOn += d -> 1 }
                f.favor -= fv
                f.secrets -= sc
                val r = relicDeck.head
                relicDeck = relicDeck.drop(1)
                f.relics :+= r
                log(f, "forged a relic at", f.pawn)
                ActAction(f)

            // RECOVER (7.7)
            case RecoverAction(f, deck) =>
                spend(f, 1)
                if (deck) {
                    Powers.pay(f, C.drownedLibrary)
                    f.used += C.drownedLibrary
                }
                Roll[DefenseFace]($(Dice.defense, Dice.defense), RecoverRolledAction(f, deck, $, _))

            case RecoverRolledAction(f, deck, before, l) =>
                val dice = before ++ l
                val n = Dice.shields(dice)
                val goal = deck.?(5).|(siteData(f.pawn).recover)
                log(f, "rolled", Dice.show(l), "for", n.hl, "shields", "(" ~ goal.hl ~ " needed)")
                Ask(f)
                    .some((n >= goal).?(deck.?(relicDeck.take(1)).|(relicsAt.getOrElse(f.pawn, $[Card]()))).|($))(r => $(RecoverTakeAction(f, r)))
                    .when(f.supply >= 1 && n < goal)(RecoverMoreAction(f, deck, dice))
                    .add(RecoverStopAction(f))

            case RecoverMoreAction(f, deck, dice) =>
                spend(f, 1)
                Roll[DefenseFace]($(Dice.defense, Dice.defense), RecoverRolledAction(f, deck, dice, _))

            case RecoverTakeAction(f, r) =>
                if (relicDeck.headOption.has(r) && relicsAt.getOrElse(f.pawn, $[Card]()).has(r).not)
                    relicDeck = relicDeck.drop(1)
                else
                    relicsAt += f.pawn -> relicsAt(f.pawn).but(r)
                f.relics :+= r
                log(f, "recovered a relic")
                if (Powers.access(f).has(C.relicWorship) && Powers.canPay(f, C.relicWorship)) {
                    Powers.pay(f, C.relicWorship)
                    Powers.gainSupply(f, 2)
                    log(f, "gained", 2.hl, "Supply with", C.relicWorship)
                }
                ActAction(f)

            case RecoverStopAction(f) =>
                log(f, "recovered nothing")
                ActAction(f)

            // CHALLENGE (7.8)
            case ChallengeMenuAction(f) =>
                Ask(f).each(challengeOptions(f)) { case (b, n) => ChallengeAction(f, b, n) }.cancel

            case ChallengeAction(f, b, n) =>
                spend(f, 1)
                val previous = holder.get(b)
                log(f, "challenged for the", b, previous./(p => "from " ~ p.elem))
                previous.%(p => Powers.holdsRelic(p, C.secretTestament)).foreach { p =>
                    val v = bannerValue(b)
                    if (b == PeoplesFavor) p.favor += v else p.secrets += v
                    bannerValue += b -> 0
                    log(p, "took what was on the", b, "with the", C.secretTestament)
                }
                bannerChallenge(b, previous)
                holder += b -> f
                if (b == PeoplesFavor) f.favor -= n else f.secrets -= n
                bannerValue += b -> n
                log(f, "took the", b, "and placed", n.hl, (b == PeoplesFavor).?("favor").|("secrets"), "on it")
                if (b == DarkestSecret && Powers.access(f).has(C.magiciansCode) && Powers.canPay(f, C.magiciansCode)) {
                    Powers.pay(f, C.magiciansCode)
                    bannerValue += b -> (bannerValue(b) + 2)
                    log(f, "placed", 2.hl, "more secrets with the", C.magiciansCode)
                }
                ActAction(f)

            // MINOR ACTIONS (8)
            case AdviserMenuAction(f) =>
                Ask(f).some(f.facedownAdvisers)(c => $(FlipAdviserAction(f, c), DiscardAdviserAction(f, c))).cancel

            case FlipAdviserAction(f, c) =>
                Ask(f).add(keepOptions(f, c).%{
                    case PlayAdviserAction(_, _, false, _) => false
                    case DiscardKeptAction(_, _) => false
                    case _ => true
                }./{
                    case PlayAdviserAction(f, c, true, _) => PlayAdviserAction(f, c, true, None)
                    case a => a
                }.distinct).cancel

            case DiscardAdviserAction(f, c) =>
                f.advisers = f.advisers.but(c)
                discard(f, $(c))
                log(f, "discarded a facedown adviser")
                ActAction(f)

            case RevealRelicAction(f, r) =>
                f.relicsUp += r
                log(f, "revealed", r)
                ActAction(f)

            case WarbandToBoardAction(f) =>
                val s = f.pawn
                troops += s -> Troop(Some(f), warbandsAt(s) - 1)
                f.board += 1
                log(f, "moved a warband from", s, "to their board")
                ActAction(f)

            case WarbandToSiteAction(f) =>
                val s = f.pawn
                troops += s -> Troop(Some(f), warbandsAt(s) + 1)
                f.board -= 1
                log(f, "moved a warband from their board to", s)
                ActAction(f)

            case MobFavorAction(f) =>
                f.favor -= 1
                bannerValue += PeoplesFavor -> (bannerValue(PeoplesFavor) + 1)
                log(f, "placed a favor on the", PeoplesFavor)
                ActAction(f)

            case FlameMoveAction(f, s) =>
                movePawn(f, s)
                log(f, "followed the", DarkestSecret, "to", s)
                ActAction(f)

            case FlameSecretAction(f, banner) =>
                f.secrets -= 1
                if (banner)
                    bannerValue += DarkestSecret -> (bannerValue(DarkestSecret) + 1)
                else
                    secretsOn += f.pawn -> (secretsOn.getOrElse(f.pawn, 0) + 1)
                log(f, "placed a secret on", banner.?(DarkestSecret.elem).|(f.pawn.elem))
                ActAction(f)

            // END
            case WinAction(f, how) =>
                isOver = true
                log(f, "won", how)
                GameOver($(f), "Game Over", $(GameOverWonAction(null, f)))

            case a : SelfPerform =>
                a.perform(soft)(this)
        }
    }
}

case class KeepCardAction(self : Faction, c : Card) extends BaseAction("Search", Break, "Keep one card, discard the rest")(c) with ViewCardKey { def card = c }
case class WakePowersAction(f : Faction) extends ForcedAction
