package nort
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

import nort.elem._


// What playing a card does
trait Effect extends Record
// Draw n cards; keep, discard and return to the top of the draw pile as many as given
case class DrawEffect(n : Int, keep : Int, discard : Int, back : Int) extends Effect
case class CollectEffect(r : Resource, n : Int) extends Effect
// Take any card from the discard pile, or draw 1
case object NegotiationEffect extends Effect
// Draw 2; may pay any 3 resources to draw 1 more
case object ResourcefulEffect extends Effect
// Not implemented yet
case object MapEffect extends Effect

trait RecruitMode extends Record
// In controlled territories, or any neutral one with no units on the map
case object RecruitNormal extends RecruitMode
// All in the same territory
case object RecruitSame extends RecruitMode
// May also go in neutral territories
case object RecruitNeutral extends RecruitMode
// Neutral territories only (a territory recruited into this action stays allowed)
case object RecruitNeutralOnly extends RecruitMode
// All in the same neutral territory
case object RecruitNeutralSame extends RecruitMode
// All in the same friendly or neutral territory
case object RecruitSameAny extends RecruitMode
// Osmosis: different territories, each open or with wood on its tiles
case object RecruitOsmosis extends RecruitMode
// Proliferation: different closed territories f controls
case object RecruitClosed extends RecruitMode

case class RecruitEffect(n : Int, mode : RecruitMode = RecruitNormal) extends Effect
// What a Move card does besides moving
trait MoveSpecial extends Record
case object PlainMove extends MoveSpecial
// Bear Clan: Kaija collects food and wood from the territory it leaves
case object BearMove extends MoveSpecial
// Snake Clan: may place the Scorched Earth token after the move
case object SnakeMove extends MoveSpecial
// Shieldbearers: cancel 1 casualty inflicted by the defender
case object ShieldMove extends MoveSpecial
// Infiltration: units may keep moving out of enemy territories
case object InfiltrateMove extends MoveSpecial
// Axe Throwers: +1 casualty or +1 point, chosen after the attacker's roll
case object AxeMove extends MoveSpecial
// Intimidate: before each combat, may push 1 defending unit out
case object IntimidateMove extends MoveSpecial
// The warchief upgrade cards (Warchiefs box), one per clan:
// Egil's Fury: +1 casualty; before the combats, may remove 1 building from an attacked territory
case object EgilMove extends MoveSpecial
// Brand's Bravery: the winner chooses where the enemy retreats
case object BrandMove extends MoveSpecial
// Borgild's Shield: before moving, Kaija and Borgild may join each other; cancel 1 casualty inflicted by the defender
case object BorgildMove extends MoveSpecial
// Signy's Celerity: may move through the territory with the Scorched Earth token without stopping
case object SignyMove extends MoveSpecial
// Liv's Cunning: may spend wood or lore instead of food in combat
case object LivMove extends MoveSpecial
// Halvard's Craft: a free small building in a territory newly controlled after the move
case object HalvardMove extends MoveSpecial
// Svarn's Menders: friendly casualties come back after the combats, in any of the player's territories
case object SvarnMove extends MoveSpecial

// New Blood warchief upgrade cards (and Fire Arrows):
// Eldrich (Squirrel): each casualty the enemy rolls also hits their own units
case object EldrichMove extends MoveSpecial
// The True Hero (Ox): before a combat with Torfin, may give up his extra token to remove a building there
case object TrueHeroMove extends MoveSpecial
// Tenacious Grudge (Dragon): +1 combat point per unit on the Sacrificial Pyre
case object GrudgeMove extends MoveSpecial
// Eitria and Brok's Precision (Horse): may pay any 1 resource for +1 combat point and Move 3
case object PrecisionMove extends MoveSpecial
// Howl from the Sea (Kraken): units for casualties inflicted in won combats, 1 where a lost combat retreats
case object HowlMove extends MoveSpecial
// Dragon Clan as in the print file (NewBloodPrintFile): after the Move, a unit sacrificed from the Pyre places one of Dragon's units
case object DragonClanMove extends MoveSpecial
// Blood Ties (Rat): 1 lore per casualty suffered
case object BloodTiesMove extends MoveSpecial
// Fire Arrows (Lynx): +1 combat point and +1 casualty
case object FireArrowsMove extends MoveSpecial
// The Wise One (Lynx): +1 combat point per casualty inflicted
case object WiseOneMove extends MoveSpecial

// New Blood as printed (PrintedNewBlood): Surtr's Wrath (Dragon) sacrifices units from the Pyre for points before each fight,
// Mielikki's Wisdom (Lynx) collects 1 lore once if a casualty is rolled in a fight it starts
case object SurtrMove extends MoveSpecial
case object MielikkiMove extends MoveSpecial

// Stag Clan (second edition): a single unit moves
case object StagSingleMove extends MoveSpecial

case class MoveEffect(n : Int, bonus : Int = 0, ignoreRough : Boolean = false, special : MoveSpecial = PlainMove) extends Effect
// Draw tiles and keep one; redraw: may put the drawn tile back once; anywhere: from any open territory
// collect: Lay of the Land collects the resources shown on the tile
case class ExploreEffect(draw : Int = 1, times : Int = 1, redraw : Boolean = false, anywhere : Boolean = false, collect : Boolean = false) extends Effect

trait BuildSpecial extends Record
case object PlainBuild extends BuildSpecial
// Carpentry Mastery: one of the two buildings must be small
case object CarpentryBuild extends BuildSpecial
// Amenities: small buildings take no space
case object AmenitiesBuild extends BuildSpecial
// Glory of the Clan: collect the territory's resources
case object GloryBuild extends BuildSpecial
// Industrious Villagers: may replace a building afterwards
case object IndustriousBuild extends BuildSpecial

// Horse Clan: small buildings need no space (like Amenities)
case object HorseBuild extends BuildSpecial

// discount: wood saved; duplicate: may match a building already in the territory
case class BuildEffect(discount : Int = 0, times : Int = 1, duplicate : Boolean = false, special : BuildSpecial = PlainBuild) extends Effect
// Recruit 1, Move 1, Explore or Build
case object FeastEffect extends Effect
// The Bear Awakens: Recruit 2, and Kaija may enter enemy territories this year
case object AwakenEffect extends Effect
// Protector of the Land: draw 1 per closed territory of 3 or more tiles
case object ProtectorEffect extends Effect
// Its second edition: at most max cards
case class ProtectorMaxEffect(max : Int) extends Effect


case class CardInfo(name : String, image : String, fame : Int, flash : Boolean, effect : Effect, text : String) {
    // The text with combat points and casualties drawn as the die icons
    def textElem : Elem = CombatText(text)
}

trait Card extends Elementary with Record {
    def info : CardInfo
    // The card as first printed, whatever version this game plays (CardVersions in editions.scala)
    def printed : CardInfo = info
    def name = info.name
    def fame : Int = info.fame
    def flash = info.flash
    def effect = info.effect
    def removable : Boolean = true
    def elem : Elem = name.hl
    def img = Image(info.image, styles.card)
    def handImg = Image(info.image, styles.handCard)
    // n copies of this card in hand as one stack, the extra copies (at most four drawn) peeking out behind it, up and to the right,
    // and the front card's corner saying how many there are ("×2"), as players kept missing the copy behind
    def handStack(n : Int) : Elem = {
        def layers(k : Int) : Elem = (k == 0).?(Div(handImg ~ Div(("×" + n).txt, styles.stackCount), styles.stackFront) : Elem).|(Div(Image(info.image, styles.handCard, styles.stackBack) ~ layers(k - 1), styles.stackLayer))
        (n <= 1).?(handImg : Elem).|(layers(math.min(n - 1, 4)))
    }
}

// Starting cards: Recruit, Move, Explore, Build and two Feasts per player
case class StartCard(color : PlayerColor, id : String) extends Card {
    override def printed = Cards.start(id).copy(image = "card-start-" + color.id + "-" + id)
    def info = CardVersions(this, printed)
}

// Clan cards: n = 0 is the initial card, 1 and 2 the upgrades
case class ClanCard(clan : Faction, n : Int) extends Card {
    override def printed = Cards.clan(clan)(n)
    def info = CardVersions(this, printed)
    override def elem = name.styled(clan)
}

case class Development(id : String) extends Card {
    override def printed = Cards.developments(id)
    def info = CardVersions(this, printed)
}

case class Achievement(id : String) extends Card {
    override def printed = Cards.achievements(id)
    def info = CardVersions(this, printed)
    override def elem = name.styled(styles.fame)
}

case object UnrestCard extends Card {
    val info = CardInfo("Unrest", "card-unrest", 0, false, MapEffect, "This card may not be removed from your deck.")
    override val removable = false
    override def elem = name.styled(xstyles.error)

    // Cards in the box
    val supply = 10
}


object Cards {
    def card(prefix : String)(id : String, name : String, fame : Int, flash : Boolean, effect : Effect, text : String) =
        id -> CardInfo(name, prefix + id, fame, flash, effect, text)

    val start : Map[String, CardInfo] = $(
        card("card-start-")("recruit", "Recruit", 0, false, RecruitEffect(1), "Recruit 1."),
        card("card-start-")("move", "Move", 0, false, MoveEffect(1), "Move 1."),
        card("card-start-")("explore", "Explore", 0, false, ExploreEffect(), "Explore."),
        card("card-start-")("build", "Build", 0, false, BuildEffect(), "Build."),
        card("card-start-")("feast", "Feast", 0, false, FeastEffect, "Recruit 1, Move 1, Explore or Build."),
        // The Lion Kingdom's alternative starting deck (LionStartingDeck)
        card("card-start-")("adventure", "Adventure", 0, false, AdventureEffect, "Explore or Move 1."),
        card("card-start-")("toil", "Toil", 0, false, ToilEffect, "Build, or collect 1 food or 1 wood."),
        card("card-start-")("prey", "Prey", 0, false, PreyEffect, "Recruit 1, or gain 1 fame."),
    ).toMap

    def starting(color : PlayerColor) : $[Card] = $("recruit", "move", "explore", "build", "feast", "feast")./(StartCard(color, _))

    private def clanCards(f : Faction, cards : (String, CardInfo)*) = f -> cards./{ case (id, c) => c.copy(image = "card-clan-" + id) }.$

    val clan : Map[Faction, $[CardInfo]] = $(
        clanCards(Bear,
            "bear" -> CardInfo("Bear Clan", "", 0, true, MoveEffect(1, special = BearMove), "Move 1. If Kaija is part of this Move action, before it is resolved collect all food and wood from the territory it leaves."),
            "bear-the-bear-awakens" -> CardInfo("The Bear Awakens", "", 0, true, AwakenEffect, "Recruit 2. For the rest of this year, Kaija can also move in enemy territories."),
            "bear-protector-of-the-land" -> CardInfo("Protector of the Land", "", 0, false, ProtectorEffect, "Draw 1 card for each of your closed territories of at least 3 tiles in size."),
            "bear-borgilds-shield" -> CardInfo("Borgild's Shield", "", 0, false, MoveEffect(2, special = BorgildMove), "Move 2. Before your Move action, you may place Kaija into Borgild's territory or vice versa. During each combat, cancel 1 casualty inflicted by the defender."),
        ),
        clanCards(Boar,
            "boar" -> CardInfo("Boar Clan", "", 0, true, BuildEffect(discount = 1), "Build. You may build for 1 less wood (a small building becomes free)."),
            "boar-osmosis" -> CardInfo("Osmosis", "", 0, false, OsmosisEffect, "Recruit 1 unit in up to 3 of your different territories. Each territory chosen this way must be open or contain wood (excluding buildings)."),
            "boar-lay-of-the-land" -> CardInfo("Lay of the Land", "", 0, false, ExploreEffect(draw = 3, collect = true), "Explore. Draw 3 tiles: choose 1 and place the rest at the bottom of the pile. Before placing the chosen tile, collect all resources on it."),
            "boar-svarns-menders" -> CardInfo("Svarn's Menders", "", 0, false, MoveEffect(2, special = SvarnMove), "Move 2. During each combat, place friendly casualties on this card, and after all combats are resolved, place them in any number of your territories."),
        ),
        clanCards(Goat,
            "goat" -> CardInfo("Goat Clan", "", 0, true, BuildEffect(duplicate = true), "Build. The new building being placed can be identical to any building already in the same territory."),
            "goat-teamwork" -> CardInfo("Teamwork", "", 0, false, TeamworkEffect, "Choose 2 different actions and resolve them in any order: Recruit, Move, Explore, Build."),
            "goat-resourceful-people" -> CardInfo("Resourceful People", "", 0, false, ResourcefulEffect, "Draw 2 cards. You may pay any 3 resources to draw 1 additional card."),
            "goat-halvards-craft" -> CardInfo("Halvard's Craft", "", 0, false, MoveEffect(2, special = HalvardMove), "Move 2. If you control new territories after this Move action, you may place 1 small building in one of them at no cost."),
        ),
        clanCards(Raven,
            "raven" -> CardInfo("Raven Clan", "", 0, true, ExploreEffect(draw = 2), "Explore. Draw 2 tiles: choose 1, and place the other one on the bottom of the pile."),
            "raven-raiding-party" -> CardInfo("Raiding Party", "", 0, true, RaidEffect, "Remove 1 enemy unit and collect 1 resource displayed on its territory."),
            "raven-mercenaries" -> CardInfo("Raven Mercenaries", "", 0, false, MercenariesEffect, "Recruit 2 units in 1 neutral territory. You may spend any 2 resources to recruit 1 additional unit in that same territory."),
            "raven-livs-cunning" -> CardInfo("Liv's Cunning", "", 0, false, MoveEffect(4, special = LivMove), "Move 4. During combat, you may discard wood or lore instead of food to gain bonus points."),
        ),
        clanCards(Snake,
            "snake" -> CardInfo("Snake Clan", "", 0, true, MoveEffect(1, special = SnakeMove), "Move 1. After this Move action you may place the Scorched Earth token."),
            "snake-rapacious-exploitation" -> CardInfo("Rapacious Exploitation", "", 0, false, RapaciousEffect, "Look at an opponent's hand and choose 1 card from it. They choose either to discard it or give you any 2 resources of their choice (if they don't have enough resources, they must discard)."),
            "snake-stolen-lore" -> CardInfo("Stolen Lore", "", 0, true, StolenLoreEffect, "Copy the effect of any 1 card in the active area belonging to the opponent with the Scorched Earth token."),
            "snake-signys-celerity" -> CardInfo("Signy's Celerity", "", 0, false, MoveEffect(3, special = SignyMove), "Move 3. You may move through the territory with the Scorched Earth token without stopping."),
        ),
        clanCards(Stag,
            "stag" -> CardInfo("Stag Clan", "", 0, true, StagClanEffect, "Recruit 1. After this Recruit action, you can move 1 of your units from an adjacent territory into this one (ignoring Rough borders)."),
            "stag-glory-of-the-clan" -> CardInfo("Glory of the Clan", "", 0, false, BuildEffect(special = GloryBuild), "Build. Before or after this Build action, you may collect resources in this territory as if it were the Harvest phase."),
            "stag-annexation" -> CardInfo("Annexation", "", 0, true, AnnexationEffect, "Move 1. Before or after this Move action, you may do an Explore action."),
            "stag-brands-bravery" -> CardInfo("Brand's Bravery", "", 0, false, MoveEffect(2, bonus = 1, special = BrandMove), "Move 2, +1 combat point. For each combat won, you choose which territory the enemy retreats to (the retreat move must be legal)."),
        ),
        clanCards(Wolf,
            "wolf" -> CardInfo("Wolf Clan", "", 0, true, MoveEffect(1, ignoreRough = true), "Move 1. During this Move action, you can cross Rough borders with no penalty (including during retreat)."),
            "wolf-plunder" -> CardInfo("Plunder", "", 0, true, PlunderEffect, "Remove 1 unit from an adjacent enemy territory to draw 1 card."),
            "wolf-call-to-war" -> CardInfo("Call to War", "", 0, false, CallToWarEffect, "Recruit 1 unit in each of your territories adjacent to an enemy territory."),
            "wolf-egils-fury" -> CardInfo("Egil's Fury", "", 0, false, MoveEffect(3, special = EgilMove), "Move 3, +1 casualty. Before combats are resolved, you may remove 1 building from a territory which is being attacked. Place it back in the reserve."),
        ),
        // New Blood
        clanCards(Dragon,
            "dragon" -> CardInfo("Dragon Clan", "", 0, true, DragonClanEffect, "Sacrifice 1 unit or place 1 own deployed unit on your Sacrificial Pyre. Then draw 1 card and collect 1 food."),
            "dragon-capture-for-sacrifice" -> CardInfo("Capture for Sacrifice", "", 0, true, SacrificeCaptureEffect, "Choose a territory you control: remove 1 enemy unit from an adjacent territory and place it on your Sacrificial Pyre. This allows you to return 1 own unit from your Sacrificial Pyre to a territory you control."),
            "dragon-reluctant-workforce" -> CardInfo("Reluctant Workforce", "", 0, false, WorkforceEffect, "Draw 1 card. You may sacrifice up to 2 units and draw 1 card for each sacrificed unit."),
            "dragon-tenacious-grudge" -> CardInfo("Tenacious Grudge", "", 0, false, MoveEffect(3, special = GrudgeMove), "Move 3. At the beginning of each combat triggered by this card, gain 1 combat point for each unit on your Sacrificial Pyre."),
        ),
        clanCards(Horse,
            "horse" -> CardInfo("Horse Clan", "", 0, true, BuildEffect(special = HorseBuild), "Build. Small buildings do not require a building space to be placed on a territory (includes Carved Stones)."),
            "horse-craftsmen" -> CardInfo("Craftsmen", "", 0, false, CraftsmenEffect, "Recruit 2. After the Recruit action you may replace any building you control with another building of the same size with no other restriction."),
            "horse-quality-of-life" -> CardInfo("Quality of Life", "", 0, true, QualityEffect, "You may build 1 Defense Tower that does not require a building space for free. Then collect an existing resource from each territory you control with a Defense Tower."),
            "horse-eitria-and-broks-precision" -> CardInfo("Eitria and Brok's Precision", "", 0, false, MoveEffect(2, special = PrecisionMove), "Move 2. Before the Move action, you can spend any 1 resource to gain 1 combat point in battles triggered by this card, and add Move 1 to this card."),
        ),
        clanCards(Kraken,
            "kraken" -> CardInfo("Kraken Clan", "", 0, true, KrakenClanEffect, "Collect 1 food or 1 wood from a territory you control with a High Tide token on it. Then, you may draw 1 card."),
            "kraken-endless-tide" -> CardInfo("Endless Tide", "", 0, true, EndlessTideEffect, "You may remove 1 enemy unit from any open territory to gain 1 lore. Then you may draw 1 card."),
            "kraken-knowledge-from-beyond" -> CardInfo("Knowledge from Beyond", "", 0, false, KnowledgeEffect, "For each territory you control with a High Tide token on it, choose to either: Recruit 1 unit on it, Collect 1 resource from it, or Draw 1 card."),
            "kraken-howl-from-the-sea" -> CardInfo("Howl from the Sea", "", 0, false, MoveEffect(2, special = HowlMove), "Move 2. In each territory where you win a combat, add 1 unit per casualty you've inflicted. However, for each combat lost, add 1 unit on 1 territory you've retreated to."),
        ),
        clanCards(Lynx,
            "lynx" -> CardInfo("Lynx Clan", "", 0, true, ExploreEffect(redraw = true), "Explore. During the Explore action, instead of placing the drawn tile, you may place it at the bottom of the pile and draw 1 new tile."),
            "lynx-fire-arrows" -> CardInfo("Fire Arrows", "", 0, true, MoveEffect(1, bonus = 1, special = FireArrowsMove), "Move 1. During a combat triggered by this card, you gain 1 combat point and 1 casualty."),
            "lynx-poaching" -> CardInfo("Poaching", "", 0, false, PoachingEffect, "Draw 2 cards; if either is a Flash card, reveal it to all players and draw 1 additional card."),
            "lynx-the-wise-one" -> CardInfo("The Wise One", "", 0, false, MoveEffect(2, special = WiseOneMove), "Move 2. During a combat triggered by this card, gain 1 combat point for each casualty you inflict."),
        ),
        clanCards(Ox,
            "ox" -> CardInfo("Ox Clan", "", 0, true, MoveEffect(1), "Move 1. Instead of taking an Ancestral Equipment token before playing this card, you may take it after playing it."),
            "ox-warcraft" -> CardInfo("Warcraft", "", 0, false, WarcraftEffect, "Explore. During the Explore action, if the newly placed tile has a lore anywhere on it, immediately collect 1 lore. Otherwise, you can immediately do another Explore action."),
            "ox-city-builder" -> CardInfo("City Builder", "", 0, false, CityBuilderEffect, "Build. After doing the Build action, collect 1 lore and you may also draw 1 card."),
            "ox-the-true-hero" -> CardInfo("The True Hero", "", 0, false, MoveEffect(2, special = TrueHeroMove), "Move 2. Before starting the combat with Torfin, you can choose to not use his power. If you do, remove a building in the same territory."),
        ),
        clanCards(Rat,
            "rat" -> CardInfo("Rat Clan", "", 0, true, RatClanEffect, "Build. During the Build action, you may remove up to 2 units from territories you control; gain 1 wood for each unit removed and use them for this building action."),
            "rat-overwork" -> CardInfo("Overwork", "", 0, true, OverworkEffect, "You may remove 1 unit to collect all resources from 1 territory you control, including from buildings. Then, you may draw 1 card."),
            "rat-proliferation" -> CardInfo("Proliferation", "", 0, false, RecruitEffect(3, RecruitClosed), "Recruit 1 unit in up to 3 closed territories you control."),
            "rat-blood-ties" -> CardInfo("Blood Ties", "", 0, false, MoveEffect(2, special = BloodTiesMove), "Move 2. Collect 1 lore for each casualty you suffer during combats triggered by this card."),
        ),
        clanCards(Squirrel,
            "squirrel" -> CardInfo("Squirrel Clan", "", 0, true, SquirrelClanEffect, "Recruit 1. After doing the Recruit action, collect either 1 food OR a number of fame equal to the total number of units you own in all territories you control, divided by four (rounded down)."),
            "squirrel-cooking-mastery" -> CardInfo("Cooking Mastery", "", 0, false, CookingEffect, "Build. After doing the Build action, you may build one additional Food Silo in any territory you control for free, even if there is already a Food Silo in the territory."),
            "squirrel-economics" -> CardInfo("Economics", "", 0, false, EconomicsEffect, "Draw 1 card. You may pay up to 2 food and draw 1 card for each food paid."),
            "squirrel-eldrich" -> CardInfo("Eldrich", "", 0, false, MoveEffect(2, special = EldrichMove), "Move 2. During all combats triggered by this card, each casualty rolled by your enemy is also applied to their units."),
        ),
        // The fan-made Lion Kingdom (lion.scala)
        clanCards(Lion,
            "lion" -> CardInfo("Lion Kingdom", "", 0, true, LionClanEffect, "Recruit 1. Then you may pay up to 2 lore: recruit 1 more unit in that territory for each lore paid."),
            "lion-rise-of-the-twelve-peers" -> CardInfo("Rise of the Twelve Peers", "", 0, true, PeersEffect, "Recruit 1 unit in up to 2 territories you control with a Defense Tower or Training Camp. Then you may put a Lord from your reserve on a Defense Tower you control that has none."),
            "lion-abundance" -> CardInfo("Abundance", "", 0, false, BuildEffect(special = AbundanceBuild), "Build. Then, if that territory has 3 or more buildings, collect its resources as if it were the Harvest phase."),
            "lion-hildegards-vow" -> CardInfo("Hildegard's Vow", "", 0, false, MoveEffect(2, special = VowMove), "Move 2. In each combat triggered by this card, gain 2 combat points for each of your Lords in a territory adjacent to the fight."),
        ),
        // The prototype Eagle Clan (eagle.scala), the designers' unpublished cards
        clanCards(Eagle,
            "eagle" -> CardInfo("Eagle Clan", "", 0, true, EagleClanEffect, "Explore. When exploring, you can place the new tile in an adjacent neutral territory. If you close it, collect the rewards for it like it was yours."),
            "eagle-nomadic-tribe" -> CardInfo("Nomadic Tribe", "", 0, true, NomadicEffect, "Move 1, OR move any number of your units from one territory you control to any territory with a creature lair on it."),
            "eagle-training-field" -> CardInfo("Training Field", "", 0, false, TrainingFieldEffect, "Recruit 2. Add one more unit whenever recruiting in a territory with creature lair(s)."),
            "eagle-blood-eagle" -> CardInfo("Blood Eagle", "", 0, false, MoveEffect(2, special = BloodEagleMove), "Move 2. During a combat triggered by this card, gain 1 combat point for each casualty you inflict."),
        ),
    ).toMap

    private val dev = card("card-dev-") _

    val early : $[(String, CardInfo)] = $(
        dev("negociation", "Negociation", 2, false, NegotiationEffect, "Choose one: take any 1 card from your discard pile OR draw 1 card."),
        dev("scouts", "Scouts", 2, true, ExploreEffect(), "Explore."),
        dev("town-hall", "Town Hall", 1, true, RecruitEffect(1), "Recruit 1."),
        dev("merchant", "Merchant", 1, false, DrawEffect(3, 1, 2, 0), "Draw 3 cards; keep 1 and discard 2 of them."),
        dev("militia", "Militia", 0, true, MoveEffect(2), "Move 2."),
        dev("improved-villager-tools", "Improved Villager Tools", 2, true, BuildEffect(), "Build."),
        dev("recruitment", "Recruitment", 1, false, RecruitEffect(2, RecruitSame), "Recruit 2. Both units must be placed in the same territory."),
        dev("market-place", "Market Place", 0, false, DrawEffect(2, 2, 0, 0), "Draw 2 cards."),
        dev("mercenary", "Mercenary", 1, false, RecruitEffect(1, RecruitNeutral), "Recruit 1. The unit may be placed in a neutral territory."),
        dev("intimidate", "Intimidate", 0, false, MoveEffect(2, special = IntimidateMove), "Move 2. Before each combat, you can move 1 defending unit to any adjacent territory that is either neutral, or controlled by the defender."),
        dev("feast", "Feast", 0, false, FeastEffect, "Recruit 1, Move 1, Explore or Build."),
        dev("scout-camp", "Scout Camp", 1, false, ExploreEffect(redraw = true), "Explore. Instead of placing the drawn tile, you may put it on the bottom of the pile and draw 1 new tile."),
        dev("shieldbearers", "Shieldbearers", 0, false, MoveEffect(2, special = ShieldMove), "Move 2. During each combat, cancel 1 casualty inflicted by the defender."),
        dev("bodyguard", "Bodyguard", 0, true, MoveEffect(1, bonus = 1), "Move 1, +1 combat point."),
        dev("simple-living", "Simple Living", 1, false, BuildEffect(discount = 1), "Build. You can build for 1 less wood (a small building becomes free)."),
        dev("future-sight", "Future Sight", 0, false, FutureSightEffect, "Pick up 1 available Development or Achievement card and place it on top of your draw pile. You will not pick another card this year."),
    )

    val advanced : $[(String, CardInfo)] = $(
        dev("spy", "Spy", 2, false, SpyEffect, "Look at an opponent's hand and discard 1 card from it. Draw 1 card."),
        dev("fishing", "Fishing", 2, true, CollectEffect(Food, 3), "Collect 3 food."),
        dev("axe-throwers", "Axe Throwers", 0, false, MoveEffect(2, special = AxeMove), "Move 2, +1 casualty or +1 combat point. Choose this combat bonus after rolling your die and before the defender's roll."),
        dev("lore-mastery", "Lore Mastery", 2, true, CollectEffect(Lore, 2), "Collect 2 lore."),
        dev("industrious-villagers", "Industrious Villagers", 3, false, BuildEffect(special = IndustriousBuild), "Build. After this Build action, you may replace 1 of your buildings on the map by another from the reserve. It has to be the same size, and can be identical to any building already in the territory."),
        dev("defensive-strategy", "Defensive Strategy", 3, false, DefensiveEffect, "Play this in response to an opponent playing a card on their turn; discard it instead of resolving its effects. They may play another card or choose another action."),
        dev("enemy-secrets", "Enemy Secrets", 0, false, SecretsEffect, "Choose 1 enemy territory adjacent to yours. Copy the effect of 1 card in its owner's active area."),
        dev("hunters", "Hunters", 1, false, RecruitPerEffect(Food), "Recruit 1 unit per food in each of your territories (including buildings)."),
        dev("outpost", "Outpost", 1, false, RecruitEffect(2, RecruitSameAny), "Recruit 2. Both units must be placed in the same friendly or neutral territory."),
        dev("hidden-ways", "Hidden Ways", 0, false, HiddenWaysEffect, "Move any number of units from 1 of your territories to any open territory."),
        dev("carpentry-mastery", "Carpentry Mastery", 2, false, BuildEffect(times = 2, special = CarpentryBuild), "Build twice, but one of the buildings must be small."),
        dev("conqueror", "Conqueror", 2, true, ConquerorEffect, "For the duration of this year, ignore enemy Defense Towers and Fortresses."),
        dev("huginn-and-muninn", "Huginn & Muninn", 3, false, ExploreEffect(anywhere = true), "Explore. You can explore from any open territory on the map."),
        dev("upgraded-market-place", "Upgraded Market Place", 1, true, DrawEffect(2, 2, 0, 0), "Draw 2 cards."),
        dev("grizzled-warriors", "Grizzled Warriors", 0, false, MoveEffect(2, bonus = 2), "Move 2, +2 combat points."),
        dev("upgraded-trading-post", "Upgraded Trading Post", 0, false, DrawEffect(3, 2, 1, 0), "Draw 3 cards; keep 2 and discard 1 of them."),
        dev("ancestral-curse", "Ancestral Curse", 2, false, CurseEffect, "All your opponents discard 1 card of their choice. Draw 1 card."),
        dev("veiled-threats", "Veiled Threats", 2, false, VeiledEffect, "Choose one: an opponent randomly discards 1 card OR you draw 1 card."),
        dev("rangers", "Rangers", 1, false, ExploreEffect(times = 2), "Explore. After the first Explore action, you may do a second Explore action if possible."),
        dev("upgraded-scout-camp", "Upgraded Scout Camp", 0, false, ExploreEffect(draw = 2), "Explore. Draw 2 tiles; keep 1 to explore, and put the other on the bottom of the pile."),
        dev("greater-trade-routes", "Greater Trade Routes", 0, false, DrawEffect(3, 2, 0, 1), "Draw 3 cards; keep 2 and return 1 to the top of your draw pile."),
        dev("woodcutters", "Woodcutters", 1, false, RecruitPerEffect(Wood), "Recruit 1 unit per wood in each of your territories (including buildings)."),
        dev("infiltration", "Infiltration", 0, false, MoveEffect(3, special = InfiltrateMove), "Move 3. You can move through enemy territories without stopping."),
        dev("upgraded-town-hall", "Upgraded Town Hall", 1, true, RecruitEffect(2), "Recruit 2."),
        dev("amenities", "Amenities", 2, false, BuildEffect(special = AmenitiesBuild), "Build. If you build a small building (including Carved Stone), it doesn't take any space; place it anywhere in the territory."),
        dev("wood-monopoly", "Wood Monopoly", 2, true, CollectEffect(Wood, 3), "Collect 3 wood."),
        dev("bribery", "Bribery", 3, true, BriberyEffect, "Move up to 2 enemy units from a single territory to an adjacent territory (ignoring Rough borders). If it triggers a combat, resolve it."),
        dev("incursion", "Incursion", 0, false, MoveEffect(4), "Move 4."),
        dev("heroic-charge", "Heroic Charge", 0, false, MoveEffect(3, bonus = 1), "Move 3, +1 combat point."),
        dev("trading-post", "Trading Post", 1, false, DrawEffect(3, 1, 1, 1), "Draw 3 cards; keep 1, discard 1, and return 1 to the top of your draw pile."),
        dev("legendary-heroes", "Legendary Heroes", 2, true, HeroesEffect, "Resolve the effect of a card you played this year."),
        dev("allies-from-the-wild", "Allies from the Wild", 1, false, RecruitEffect(2, RecruitNeutralOnly), "Recruit 2. The units must be placed in neutral territories only."),
        dev("loremasters", "Loremasters", 1, false, RecruitPerEffect(Lore), "Recruit 1 unit per lore in each of your territories (including buildings)."),
        dev("warriors", "Warriors", 0, false, MoveEffect(2, bonus = 1), "Move 2, +1 combat point."),
        dev("cunning-merchant", "Cunning Merchant", 1, false, DrawEffect(3, 1, 0, 2), "Draw 3 cards; keep 1 and return 2 to the top of your draw pile."),
        dev("capture", "Capture", 3, true, CaptureEffect, "Remove 1 enemy unit from a territory adjacent to yours. Add 1 unit to any one of your territories."),
    )

    // Uncharted Horizons' 13 Development cards (TTS mod 3597126237), shuffled in with the HorizonsDevelopments option;
    // their effects are in horizon-devs.scala
    val horizonsEarly : $[(String, CardInfo)] = $(
        dev("explorer", "Explorer", 0, false, MoveEffect(2, special = ExplorerMove), "Move 2. After doing the Move action, if no combat was triggered, then you may draw 1 card."),
        dev("simple-trading", "Simple Trading", 1, false, TradeEffect(1), "You may exchange any 1 resource for another of your choice, then you may draw 1 card."),
        dev("archery-range", "Archery Range", 2, false, ArcheryEffect, "Choose one of your territories and an adjacent enemy territory. Roll a die: remove 1 enemy unit per skull rolled. Remove 1 more if your territory has a Defense Tower."),
        dev("silent-watchers", "Silent Watchers", 2, false, WatchersEffect, "For up to 3 Defense Towers you control, choose a different option for each: collect 1 resource from its territory, recruit 1 unit in that territory or draw 1 card."),
        dev("fateful-gifts", "Fateful Gifts", 2, true, GiftsEffect, "Choose a closed territory you control. Collect 1 of each resource that is not produced in that territory."),
    )

    val horizonsAdvanced : $[(String, CardInfo)] = $(
        dev("tamer", "Tamer", 2, true, TamerEffect, "Move 1 unit you own to any neutral territory OR you move any 1 creature once or twice to an adjacent territory. The creature is activated once it finishes all its moves."),
        dev("local-trading", "Local Trading", 3, false, TradeEffect(2), "You may exchange (multiple times) any 2 resources for another of your choice, then you may draw 1 card."),
        dev("brewer", "Brewer", 2, true, BrewerEffect, "Collect all resources from a territory you control as if it were currently the Harvest phase."),
        dev("healer", "Healer", 1, false, HealerEffect, "Recruit 1. After the Recruit action you may draw 1 card."),
        dev("fleeting-prosperity", "Fleeting Prosperity", 3, true, ProsperityEffect, "Activate 1 small building you control 3 times, then remove it and return it to the reserve."),
        dev("forged-for-war", "Forged for War", 0, false, MoveEffect(2, special = ForgedMove), "Move 2. In Step 1 of each combat triggered by this card, gain +1 axe per own territory adjacent to the combat. You may count the territory won in the first combat for the second one."),
        dev("house", "House", 2, false, HouseEffect, "Build. After the Build action you may draw 1 card."),
        dev("emissary", "Emissary", 1, false, EmissaryEffect, "Explore. After the Explore action you may draw 1 card."),
    )

    val developments : Map[String, CardInfo] = (early ++ advanced ++ horizonsEarly ++ horizonsAdvanced).toMap

    val earlyCards : $[Card] = early.lefts./(Development(_))
    val advancedCards : $[Card] = advanced.lefts./(Development(_))
    val horizonsEarlyCards : $[Card] = horizonsEarly.lefts./(Development(_))
    val horizonsAdvancedCards : $[Card] = horizonsAdvanced.lefts./(Development(_))

    // Achievement fame is worked out at the end of the game
    val achievements : Map[String, CardInfo] = $(
        card("card-achievement-")("builder", "Builder", 0, false, MapEffect, "Gain 1 fame per small building and 3 fame per large building you control."),
        card("card-achievement-")("explorer", "Explorer", 0, false, MapEffect, "Gain 1 fame per empty small space and 3 fame per empty large space in your territories."),
        card("card-achievement-")("food-trader", "Food Trader", 0, false, MapEffect, "Gain 2 fame for each food on your territories (including buildings)."),
        card("card-achievement-")("scholar", "Scholar", 0, false, MapEffect, "Gain 2 fame for each lore on your territories (including buildings)."),
        card("card-achievement-")("trapper", "Trapper", 0, false, MapEffect, "Gain 3 fame per creature's lair in your territories."),
        card("card-achievement-")("warlord", "Warlord", 0, false, MapEffect, "Gain 1 fame per unit in your territories."),
        card("card-achievement-")("wood-trader", "Wood Trader", 0, false, MapEffect, "Gain 2 fame for each wood on your territories (including buildings)."),
        // Uncharted Horizons (HorizonsDevelopments option)
        card("card-achievement-")("mountaineer", "Mountaineer", 0, false, MapEffect, "Gain 2 fame for each territory you control with at least one Rough border."),
        card("card-achievement-")("sailor", "Sailor", 0, false, MapEffect, "Gain 2 fame for each open territory you control."),
    ).toMap

    val horizonsAchievements : $[String] = $("mountaineer", "sailor")

    val achievementCards : $[Card] = achievements.keys.$.diff(horizonsAchievements).sorted./(Achievement(_))
    val horizonsAchievementCards : $[Card] = horizonsAchievements./(Achievement(_))

    // Image names for the asset list
    def images : $[String] =
        start.values.$./(_.image) ++ clan.values.$.flatten./(_.image) ++ developments.values.$./(_.image) ++ achievements.values.$./(_.image) :+ UnrestCard.info.image
}
