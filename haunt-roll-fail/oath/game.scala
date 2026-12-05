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

case class CardInfo(id : String, name : String, kind : Kind, suit : |[Suit], action : |[String], battlePlan : Boolean, side : |[String], flip : |[String], capacity : Int, defense : Int, relicSlots : Int, homeland : |[Suit], text : String)

object Cards {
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
case class Campaign(attacker : Faction, defender : |[Faction], raid : Boolean, sites : $[Card], loot : $[Loot]) extends Record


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
case object RoundEndAction extends ForcedAction

// Search
case class SearchMenuAction(self : Faction) extends BaseAction("Major actions")("Search") with Soft
case class SearchAction(self : Faction, world : Boolean, cost : Int) extends BaseAction("Search", cost.hl, "Supply")(world.?("the world deck").|("your region's discard pile"))
case class KeepAction(f : Faction, c : Card) extends ForcedAction
case class PlaySiteAction(self : Faction, c : Card, discard : |[Card]) extends BaseAction("Play", c)("to your site", discard./(d => ", discarding " ~ d.elem)) with ViewCardKey { def card = c }
case class PlayAdviserAction(self : Faction, c : Card, faceup : Boolean, discard : |[Card]) extends BaseAction("Play", c)("as an adviser", faceup.?("faceup").|("facedown"), discard./(d => ", discarding " ~ d.elem)) with ViewCardKey { def card = c }
case class RevealVisionAction(self : Faction, c : Card) extends BaseAction("Play", c)("Reveal it as your Vision") with ViewCardKey { def card = c }
case class ConspiracyAction(self : Faction, c : Card, victim : Faction, loot : Loot) extends BaseAction("Play", c, "and take from", victim)(loot)
case class DiscardKeptAction(self : Faction, c : Card) extends BaseAction("Play", c)("Discard it") with ViewCardKey { def card = c }

// Travel
case class TravelMenuAction(self : Faction) extends BaseAction("Major actions")("Travel") with Soft
case class TravelAction(self : Faction, to : Card, cost : Int) extends BaseAction("Travel")(to, "(" ~ cost.hl ~ " Supply)")

// Campaign
case class CampaignMenuAction(self : Faction) extends BaseAction("Major actions")("Campaign") with Soft
case class ConquestMenuAction(self : Faction, sites : $[Card]) extends BaseAction("Campaign", 2.hl, "Supply")("Conquest", sites./(_.elem).comma) with Soft
case class RaidMenuAction(self : Faction, victim : Faction, loot : $[Loot]) extends BaseAction("Campaign", 2.hl, "Supply")("Raid", victim, loot.any.?(" for ".txt), loot./(_.elem).comma) with Soft
case class ConquestTargetAction(self : Faction, sites : $[Card], site : Card) extends BaseAction("Conquest: target", sites./(_.elem).comma)("also", site) with Soft
case class RaidTargetAction(self : Faction, victim : Faction, loot : $[Loot], more : Loot) extends BaseAction("Raid", victim, "targeting their pawn", loot.any.?(", ".txt), loot./(_.elem).comma)("also", more) with Soft
case class CampaignGoAction(self : Faction, c : Campaign) extends BaseAction(None)("Attack".hl)
case class AttackRolledAction(c : Campaign, rolled : $[AttackFace]) extends RolledAction[AttackFace]
case class SacrificeAction(self : Faction, c : Campaign, attack : Int, n : Int) extends BaseAction("Attack", attack.hl, Break, "Sacrifice warbands, one more attack each")((n == 0).?("None").|(n.hl ~ " (attack " ~ (attack + n).hl ~ ")"))
case class DefendAction(c : Campaign, attack : Int) extends ForcedAction
case class DefenseRolledAction(c : Campaign, attack : Int, rolled : $[DefenseFace]) extends RolledAction[DefenseFace]
case class OccupyAction(self : Faction, c : Campaign, site : Card, n : Int) extends BaseAction("Conquest", Break, "Place your warbands on", site)((n == 0).?("None").|(n.hl ~ " warband" ~ (n > 1).??("s"))) with ViewCardKey { def card = site }
case class RaidSpoilsAction(c : Campaign) extends ForcedAction
case class ExileAction(self : Faction, victim : Faction, site : Card) extends BaseAction("Raid", Break, "Place", victim, "pawn at")(site)
case class CampaignEndAction(c : Campaign) extends ForcedAction

// Muster, Trade, Forge, Recover, Challenge
case class MusterMenuAction(self : Faction) extends BaseAction("Major actions")("Muster") with Soft
case class MusterAction(self : Faction, d : Card, n : Int) extends BaseAction("Muster", 1.hl, "Supply", Break, "Place a favor on")(d, "for", n.hl, "warband" ~ (n > 1).??("s")) with ViewCardKey { def card = d }
case class TradeMenuAction(self : Faction) extends BaseAction("Major actions")("Trade") with Soft
case class TradeFavorAction(self : Faction, d : Card, n : Int) extends BaseAction("Trade", 1.hl, "Supply")("Place a secret on", d, "for", n.hl, "favor") with ViewCardKey { def card = d }
case class TradeSecretsAction(self : Faction, d : Card, n : Int) extends BaseAction("Trade", 1.hl, "Supply")("Place a favor on", d, "and burn a favor for", n.hl, "secret" ~ (n > 1).??("s")) with ViewCardKey { def card = d }
case class ForgeAction(self : Faction) extends BaseAction("Major actions")("Forge", "(" ~ 1.hl ~ " Supply)")
case class RecoverAction(self : Faction) extends BaseAction("Major actions")("Recover", "(" ~ 1.hl ~ " Supply)")
case class RecoverRolledAction(self : Faction, dice : $[DefenseFace], rolled : $[DefenseFace]) extends RolledAction[DefenseFace]
case class RecoverMoreAction(self : Faction, dice : $[DefenseFace]) extends BaseAction("Recover", Break, "Rolled", Dice.show(dice), "for", Dice.shields(dice).hl, "shields")("Roll two more dice", "(" ~ 1.hl ~ " Supply)")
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

    def travelCost(from : Card, to : Card) : Int = {
        val a = siteData(from)
        val b = siteData(to)
        if (a.coast && b.coast)
            1
        else
            baseTravel(regionOf(from), regionOf(to)) + (b.island && a.coast.not).??(2) + b.mountain.??(1)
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

    def keepOptions(f : Faction, c : Card) : $[UserAction] = {
        val s = f.pawn
        var l = $[UserAction]()

        if (c == Cards.conspiracy) {
            pawnsAt(s).but(f).foreach { e =>
                e.relics.foreach { r => l :+= ConspiracyAction(f, c, e, LootRelic(r)) }
                heldBanners(e).foreach { b => l :+= ConspiracyAction(f, c, e, LootBanner(b)) }
            }
        }
        else
        if (c.isVision)
            l :+= RevealVisionAction(f, c)
        else {
            val mob = holds(f, PeoplesFavor)
            val homeland = s.info.homeland.exists(c.suit.has)
            val discardable = denizensAt(s).%(_.isDenizen)

            if (capacity(s) > 0) {
                if (full(s).not)
                    l :+= PlaySiteAction(f, c, None)
                if (full(s) && homeland || mob)
                    discardable.foreach { d => l :+= PlaySiteAction(f, c, Some(d)) }
            }

            val others = f.advisers.but(c)
            if (others.num < FirstGame.advisers)
                l :+= PlayAdviserAction(f, c, true, None)
            else
                others.foreach { d => l :+= PlayAdviserAction(f, c, true, Some(d)) }
        }

        if (f.advisers.has(c).not) {
            val others = f.advisers
            if (others.num < FirstGame.advisers)
                l :+= PlayAdviserAction(f, c, false, None)
            else
                others.foreach { d => l :+= PlayAdviserAction(f, c, false, Some(d)) }
        }

        l :+= DiscardKeptAction(f, c)

        l
    }

    def travelOptions(f : Faction) = slots.but(f.pawn)./(s => (s, travelCost(f.pawn, s))).%{ case (s, c) => c <= f.supply && passBlocks(f, s).not }

    def conquestOptions(f : Faction) : $[Card] = {
        val s = f.pawn
        if (capacity(s) == 0 || ruler(s).has(f) || warbandsAt(s) == 0)
            $
        else {
            val d = ruler(s)
            slots.but(s).%(t => warbandsAt(t) > 0 && ruler(t) == d && passBlocks(f, t).not)
        }
    }

    def canConquest(f : Faction) = capacity(f.pawn) > 0 && warbandsAt(f.pawn) > 0 && ruler(f.pawn).has(f).not

    def raidLoot(e : Faction) : $[Loot] = e.relics.%(e.relicsUp.contains)./(LootRelic(_)) ++ heldBanners(e)./(LootBanner(_))

    def emptyDenizens(s : Card) = denizensAt(s).%(empty)

    def canForge(f : Faction) = siteData(f.pawn).forge.exists { case (a, b) => f.favor >= a && f.secrets >= b } && ruler(f.pawn).has(f) && emptyDenizens(f.pawn).num >= 3 && relicDeck.any

    def canRecover(f : Faction) = relicsAt.getOrElse(f.pawn, $[Card]()).any && siteData(f.pawn).recover > 0

    def challengeOptions(f : Faction) : $[(Banner, Int)] = Banner.all.%(holds(f, _).not).%(b => holder.get(b).forall(e => e.pawn == f.pawn))./~{ b =>
        val have = (b == PeoplesFavor).?(f.favor).|(f.secrets)
        val cur = bannerValue(b)
        (cur + 1).to(have)./(n => (b, n))
    }

    def actMenu(f : Faction) : Ask = {
        val s = f.pawn
        var a = Ask(f)

        // major
        if (f.supply >= 2 && (worldDeck.any || discards.getOrElse(region(f), $[Card]()).any))
            a = a.add(SearchMenuAction(f))
        if (travelOptions(f).any)
            a = a.add(TravelMenuAction(f))
        if (f.supply >= 2 && (canConquest(f) || pawnsAt(s).but(f).any))
            a = a.add(CampaignMenuAction(f))
        if (f.supply >= 1 && f.favor >= 1 && emptyDenizens(s).any && warbandBank(f) > 0)
            a = a.add(MusterMenuAction(f))
        if (f.supply >= 1 && emptyDenizens(s).any && (f.secrets >= 1 || f.favor >= 2))
            a = a.add(TradeMenuAction(f))
        if (f.supply >= 1 && canForge(f))
            a = a.add(ForgeAction(f))
        if (f.supply >= 1 && canRecover(f))
            a = a.add(RecoverAction(f))
        if (f.supply >= 1 && challengeOptions(f).any)
            a = a.add(ChallengeMenuAction(f))

        // minor
        if (f.facedownAdvisers.any)
            a = a.add(AdviserMenuAction(f))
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

    // INFO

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
                    RoundStartAction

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
                f.pawn = s
                log(f, "followed the river to", s)
                WakePowersAction(f)

            case WakeDoneAction(f) =>
                ActAction(f)

            case ActAction(f) =>
                actMenu(f)

            case EndActAction(f) =>
                RestAction(f)

            case RestAction(f) =>
                // favor on denizens back to the banks, secrets on denizens and relics back to the board, facedown secrets faceup
                val denizens = slots./~(denizensAt) ++ factions./~(_.advisers)
                denizens.foreach { d =>
                    favorOn.get(d).foreach { n =>
                        d.suit.foreach { s => banks += s -> (banks(s) + n) }
                        favorOn -= d
                    }
                    secretsOn.get(d).foreach { n =>
                        f.secrets += n
                        secretsOn -= d
                    }
                }
                f.secrets += f.secretsDown
                f.secretsDown = 0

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
                val r = region(f)
                Ask(f)
                    .when(worldDeck.any && f.supply >= searchCost)(SearchAction(f, true, searchCost))
                    .when(discards.getOrElse(r, $[Card]()).any && f.supply >= 2)(SearchAction(f, false, 2))
                    .cancel

            case SearchAction(f, fromWorld, cost) =>
                spend(f, cost)
                drawn = $
                var stop = false
                1.to(3).foreach { _ =>
                    if (stop.not) {
                        if (fromWorld) {
                            worldDeck.headOption.foreach { c =>
                                worldDeck = worldDeck.drop(1)
                                drawn :+= c
                                if (c.isVision) {
                                    visionsDrawn += 1
                                    stop = true
                                    log(f, "drew a Vision,", c, "(Visions Drawn", visionsDrawn.hl ~ ")")
                                }
                            }
                        }
                        else {
                            val r = region(f)
                            discards.getOrElse(r, $[Card]()).headOption.foreach { c =>
                                discards += r -> discards(r).drop(1)
                                drawn :+= c
                            }
                        }
                    }
                }
                log(f, "searched", fromWorld.?("the world deck").|("the " + region(f).name + " discard pile"), "and drew", drawn.num.hl, "card" + (drawn.num != 1).??("s"))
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
                f.advisers = f.advisers.but(c)
                d.foreach { d =>
                    removeFromSite(s, d)
                    discard(f, $(d))
                    log(f, "discarded", d, "from", s)
                }
                cardsAt += s -> (denizensAt(s) :+ c)
                val n = c.suit./(gainFavor(f, _, 1)).|(0)
                log(f, "played", c, "to", s, (n > 0).?("and took a favor"))
                ActAction(f)

            case PlayAdviserAction(f, c, up, d) =>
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
                ActAction(f)

            case RevealVisionAction(f, c) =>
                f.advisers = f.advisers.but(c)
                f.vision.foreach { v =>
                    discard(f, $(v))
                    log(f, "discarded", v)
                }
                f.vision = Some(c)
                log(f, "revealed the", c)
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
                Ask(f).each(travelOptions(f)) { case (s, c) => TravelAction(f, s, c) }.cancel

            case TravelAction(f, s, c) =>
                spend(f, c)
                f.pawn = s
                log(f, "traveled to", s, "for", c.hl, "Supply")
                ActAction(f)

            // CAMPAIGN (7.3)
            case CampaignMenuAction(f) =>
                Ask(f)
                    .when(canConquest(f))(ConquestMenuAction(f, $(f.pawn)))
                    .each(pawnsAt(f.pawn).but(f))(e => RaidMenuAction(f, e, $))
                    .cancel

            case ConquestMenuAction(f, l) =>
                val more = conquestOptions(f).%(s => l.has(s).not && conquestOptions(f).indexOf(s) > l.drop(1)./(conquestOptions(f).indexOf).maxOr(-1))
                Ask(f)
                    .add(CampaignGoAction(f, Campaign(f, ruler(f.pawn), false, l, $)))
                    .each(more)(s => ConquestTargetAction(f, l, s))
                    .cancel

            case ConquestTargetAction(f, l, s) =>
                Force(ConquestMenuAction(f, l :+ s))

            case RaidMenuAction(f, e, l) =>
                val all = raidLoot(e)
                val more = all.%(x => l.has(x).not && all.indexOf(x) > l./(all.indexOf).maxOr(-1))
                Ask(f)
                    .add(CampaignGoAction(f, Campaign(f, Some(e), true, $, l)))
                    .each(more)(x => RaidTargetAction(f, e, l, x))
                    .cancel

            case RaidTargetAction(f, e, l, x) =>
                Force(RaidMenuAction(f, e, l :+ x))

            case CampaignGoAction(f, c) =>
                spend(f, 2)
                battle = Some(c)
                val who = c.defender./(_.elem).|("the bandits".txt)
                if (c.raid)
                    log(f, "raided", who, c.loot.any.?("for"), c.loot./(_.elem).comma)
                else
                    log(f, "campaigned against", who, "for", c.sites./(_.elem).comma)

                lastBattle = $
                if (f.board > 0)
                    Roll[AttackFace](1.to(f.board).$./(_ => Dice.attack), AttackRolledAction(c, _))
                else
                    AttackResultAction(c, $)

            case AttackRolledAction(c, l) =>
                AttackResultAction(c, l)

            case AttackResultAction(c, l) =>
                val f = c.attacker
                var attack = l.count(Sword) + l.count(HollowSword) / 2
                var killed = 0
                1.to(l.count(Skull)).foreach { _ =>
                    if (f.board > 0) {
                        f.board -= 1
                        killed += 1
                        attack += 2
                    }
                }
                if (l.any)
                    log(f, "rolled", Dice.show(l), "for", attack.hl, "attack", (killed > 0).?("(skulls killed " ~ killed.hl ~ " of their warbands)"))
                Ask(f).each(0.to(f.board).$)(n => SacrificeAction(f, c, attack, n))

            case SacrificeAction(f, c, attack, n) =>
                if (n > 0) {
                    f.board -= n
                    log(f, "sacrificed", n.hl, "warband" + (n > 1).??("s"))
                }
                DefendAction(c, attack + n)

            case DefendAction(c, attack) =>
                val title = c.defender.%(oathkeeper.has)./(_ => usurper.?(2).|(1)).|(0)
                val dice = c.raid.?(2 + c.loot./{
                    case LootRelic(r) => r.info.defense
                    case LootBanner(b) => b.card.info.defense
                }.sum).|(c.sites./(_.info.defense).sum) + title
                if (dice > 0)
                    Roll[DefenseFace](1.to(dice).$./(_ => Dice.defense), DefenseRolledAction(c, attack, _))
                else
                    DefenseResultAction(c, attack, $)

            case DefenseRolledAction(c, attack, l) =>
                DefenseResultAction(c, attack, l)

            case DefenseResultAction(c, attack, l) =>
                val f = c.attacker
                val force = c.raid.?(c.defender./(_.board).|(0)).|(c.sites./(warbandsAt).sum)
                val defense = Dice.shields(l) + force
                val who = c.defender./(_.elem).|("the bandits".txt)
                if (l.any)
                    log(who, "rolled", Dice.show(l), "for", Dice.shields(l).hl, "shields")
                log("Attack", attack.hl, "against defense", defense.hl, (force > 0).?("(" ~ force.hl ~ " warbands)"))

                if (attack > defense) {
                    log(f, "was victorious")
                    c.defender match {
                        case None =>
                            c.sites.foreach { s => troops -= s }
                            log("The bandits at", c.sites./(_.elem).comma, "were killed")
                        case Some(e) if c.raid =>
                            val k = e.board / 2
                            e.board -= k
                            if (k > 0) log(e, "lost", k.hl, "warband" + (k > 1).??("s"))
                        case Some(e) =>
                            val k = force / 2
                            var left = k
                            c.sites.sortBy(s => -warbandsAt(s)).foreach { s =>
                                val n = warbandsAt(s)
                                val d = min(left, n)
                                left -= d
                                e.board += n - d
                                troops -= s
                            }
                            log(e, "lost", k.hl, "warband" + (k != 1).??("s") + ", the rest went back to their board")
                    }

                    if (c.raid)
                        RaidSpoilsAction(c)
                    else
                        OccupyAskAction(c)
                }
                else {
                    log(who, c.defender.any.?("was").|("were"), "victorious")
                    val k = f.board / 2
                    f.board -= k
                    if (k > 0) log(f, "lost", k.hl, "warband" + (k > 1).??("s"))
                    CampaignEndAction(c)
                }

            case OccupyAskAction(c) =>
                val f = c.attacker
                c.sites.%(warbandsAt(_) == 0).%(s => troops.contains(s).not).headOption match {
                    case Some(s) if f.board > 0 =>
                        Ask(f).each(0.to(f.board).$.reverse)(n => OccupyAction(f, c, s, n))
                    case _ =>
                        CampaignEndAction(c)
                }

            case OccupyAction(f, c, s, n) =>
                if (n > 0) {
                    f.board -= n
                    troops += s -> Troop(Some(f), n)
                    log(f, "took", s, "with", n.hl, "warband" + (n > 1).??("s"))
                }
                else
                    troops += s -> Troop(None, 0)
                OccupyAskAction(c)

            case RaidSpoilsAction(c) =>
                val f = c.attacker
                val e = c.defender.get
                c.loot.foreach {
                    case LootRelic(r) =>
                        e.relics = e.relics.but(r)
                        e.relicsUp -= r
                        f.relics :+= r
                        f.relicsUp += r
                        log(f, "took", r)
                    case LootBanner(b) =>
                        holder += b -> f
                        log(f, "took", b)
                        bannerCampaign(b)
                }
                val down = e.facedownAdvisers
                if (down.any) {
                    e.advisers = e.advisers.%(e.faceup.contains)
                    discard(e, down.but(Cards.conspiracy))
                    log(e, "discarded", down.num.hl, "facedown adviser" + (down.num > 1).??("s"))
                }
                val relics = e.relics.%!(e.relicsUp.contains)
                if (relics.any) {
                    e.relics = e.relics.%(e.relicsUp.contains)
                    log(e, "lost", relics.num.hl, "facedown relic" + (relics.num > 1).??("s"), "for the rest of the game")
                }
                val burn = e.favor / 2
                e.favor -= burn
                if (burn > 0) log(e, "burned", burn.hl, "favor")
                Ask(f).each(slots.but(e.pawn))(s => ExileAction(f, e, s))

            case ExileAction(f, e, s) =>
                e.pawn = s
                log(f, "placed", e.elem ~ "'s", "pawn at", s)
                CampaignEndAction(battle.get)

            case CampaignEndAction(c) =>
                battle = None
                ActAction(c.attacker)

            // MUSTER, TRADE (7.4, 7.5)
            case MusterMenuAction(f) =>
                Ask(f).each(emptyDenizens(f.pawn))(d => MusterAction(f, d, 1 + d.suit./(matching(f, _)).|(0))).cancel

            case MusterAction(f, d, n) =>
                spend(f, 1)
                f.favor -= 1
                favorOn += d -> 1
                val k = gainWarbands(f, n)
                log(f, "mustered", k.hl, "warband" + (k > 1).??("s"), "from", d)
                ActAction(f)

            case TradeMenuAction(f) =>
                Ask(f)
                    .some(emptyDenizens(f.pawn))(d => d.suit./(s => $(TradeFavorAction(f, d, 1 + matching(f, s)) ! (f.secrets < 1), TradeSecretsAction(f, d, matching(f, s)) ! (f.favor < 2 || matching(f, s) < 1))).|($))
                    .cancel

            case TradeFavorAction(f, d, n) =>
                spend(f, 1)
                f.secrets -= 1
                secretsOn += d -> 1
                val k = gainFavor(f, d.suit.get, n)
                log(f, "traded a secret at", d, "for", k.hl, "favor")
                ActAction(f)

            case TradeSecretsAction(f, d, n) =>
                spend(f, 1)
                f.favor -= 2
                favorOn += d -> 1
                f.secrets += n
                log(f, "traded favor at", d, "for", n.hl, "secret" + (n > 1).??("s"))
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
            case RecoverAction(f) =>
                spend(f, 1)
                Roll[DefenseFace]($(Dice.defense, Dice.defense), RecoverRolledAction(f, $, _))

            case RecoverRolledAction(f, before, l) =>
                val dice = before ++ l
                val n = Dice.shields(dice)
                val goal = siteData(f.pawn).recover
                log(f, "rolled", Dice.show(l), "for", n.hl, "shields", "(" ~ goal.hl ~ " needed)")
                Ask(f)
                    .some((n >= goal).?(relicsAt.getOrElse(f.pawn, $[Card]())).|($))(r => $(RecoverTakeAction(f, r)))
                    .when(f.supply >= 1 && n < goal)(RecoverMoreAction(f, dice))
                    .add(RecoverStopAction(f))

            case RecoverMoreAction(f, dice) =>
                spend(f, 1)
                Roll[DefenseFace]($(Dice.defense, Dice.defense), RecoverRolledAction(f, dice, _))

            case RecoverTakeAction(f, r) =>
                relicsAt += f.pawn -> relicsAt(f.pawn).but(r)
                f.relics :+= r
                log(f, "recovered a relic from", f.pawn)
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
                bannerChallenge(b, previous)
                holder += b -> f
                if (b == PeoplesFavor) f.favor -= n else f.secrets -= n
                bannerValue += b -> n
                log(f, "took the", b, "and placed", n.hl, (b == PeoplesFavor).?("favor").|("secrets"), "on it")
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
                f.pawn = s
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
case class OccupyAskAction(c : Campaign) extends ForcedAction
case class WakePowersAction(f : Faction) extends ForcedAction
case class AttackResultAction(c : Campaign, rolled : $[AttackFace]) extends ForcedAction
case class DefenseResultAction(c : Campaign, attack : Int, rolled : $[DefenseFace]) extends ForcedAction
