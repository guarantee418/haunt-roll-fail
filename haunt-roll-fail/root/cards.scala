package root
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
import root.elem._


trait CardEffect extends DisplayEffect

trait Card extends Elementary {
    def name : String
    def suit : Suit
    def elem = (hrf.elem.FigureSpace + name + hrf.elem.FigureSpace).styled(xlo.pre, xstyles.outlined, styles.get(suit))
    def img : Image
    def matches(cost : SuitCost) = suit.matches(cost)
}

case object Card extends Message {
    def elem(implicit game : Game) = "card"
}

case class Cards(n : Int) extends Message with Elementary {
    def elem(implicit game : Game) = (n == 1).?("card").|("cards")
    def elem = (n == 1).?("card").|("cards")
}

case object Cards extends Message {
    def elem(implicit game : Game) = "cards"
}

object NCards {
    def apply(n : Int) = (n == 1).?("card").|("cards")
}


trait DeckCard extends Card {
    def id : String
    def img = Image(Deck.art(id), styles.card).alt(altS)
    def altS = suit.toString + " " + name
    def altL : String
    override def toString = "DeckCard(" + id + ")"
}

trait CraftCard extends DeckCard {
    def cost : $[SuitCost]
}

case class Ambush(suit : Suit) extends DeckCard {
    def name = suit.name + " Ambush!"
    def id = suit.name + "-ambush"
    override def altS = name
    def altL = name + " - deal two hits to the attacker defending in " + (suit == Bird).?("any").|(suit.toString) + " clearing"
}

case class CraftItemCard(suit : Suit, id : String, cost : $[SuitCost], item : Item, vp : Int, name : String) extends CraftCard {
    def altL = altS + " - craft item " + item + " - for " + $("zero", "one", "two", "three")(vp) + " victory point" + (vp > 1).??("s") + " - crafting cost " + cost./(_.toString).join(" ")
}

case class CraftEffectCard(suit : Suit, id : String, cost : $[SuitCost], effect : CardEffect) extends CraftCard {
    def name = effect.name
    def altL = altS + " - craft effect " + effect + " - crafting cost " + cost./(_.toString).join(" ")
}

case class Favor(suit : BaseSuit, id : String, name : String) extends CraftCard {
    val cost = $(suit, suit, suit)
    def altL = altS + " - craft " + suit + " favor - removing all enemy pieces in matching clearings - crafting cost " + cost./(_.toString).join(" ")
}

trait Dominance extends DeckCard {
    val suit : Suit
}

case class BaseSuitDominance(suit : BaseSuit) extends Dominance {
    def name = suit.name + " Dominance"
    def id = suit.name + "-dominance"
    override def altS = name
    def altL = name + " - change own win condition - now win only if ruling 3 matching clearings at the start of the turn"
}

case class CornersDominance(suit : Suit) extends Dominance {
    def name = suit.name + " Dominance"
    def id = suit.name + "-dominance"
    override def altS = name
    def altL = name + " - change own win condition - now win only if ruling 2 opposite corner clearings at the start of the turn"
}

case object FrogDominance extends Dominance {
    val suit = Frog
    def name = suit.name + " Dominance"
    def id = suit.name + "-dominance-half"
    override def altS = name
    def altL = name + " - change own win condition - now win only if ruling more Frog clearings than each other player"
}

// The Dark Deck's fifth Dominance: three adjacent ruled clearings and the Cursed Idol
case object DarkDominance extends Dominance {
    val suit = Abomination
    def name = "Dark Dominance"
    def id = "dark-dark-dominance"
    override def altS = name
    def altL = name + " - change own win condition - now win only if ruling three adjacent clearings and having the Cursed Idol at the start of Birdsong"
}

case object EnclaveDominance extends Dominance {
    val suit = Frog
    def name = "Frog Dominance"
    def id = "hl-frog-dominance"
    override def altS = name
    def altL = name + " - change own win condition - now win only if ruling at least two enclaves on the river at the start of Birdsong"
}


object Deck {
    def fromOptions(l : $[Meta.O], arity : Int, known : $[Faction]) = (l.of[DeckOption].last @@ {
        case StandardDeck => ambushes ++ items ++ effectsBase ++ (arity > 2).??(dominances)
        case ExilesDeck => ambushes ++ items ++ effectsExiles ++ (arity > 2).??(dominances)
        case MixedDeck => ambushes ++ items ++ mixed(known) ++ (arity > 2).??(dominances)
        case DuskDeck => ambushes ++ items ++ effectsDusk ++ l.has(DuskDeckFixes).$(fowlPlay) ++ (arity > 2).??(dominances)
        case SquiresDeck => ambushes ++ items ++ effectsSquires ++ (arity > 2).??(dominances)
        case FrankenDeck => ambushes ++ frankenItems ++ $(frankenSabotage) ++ (arity > 2).??(dominances) ++ frankenPool(l.has(DuskDeckFixes))
        case DarkDeck => darkDeck.%(d => arity > 2 || d.is[Dominance].not)
        case UpstartsDeck => ambushes ++ items ++ upstarts ++ (arity > 2).??(dominances)
        case SorceryDeck => ambushes ++ items ++ sorcery ++ (arity > 2).??(dominances :+ SorceryDominance)
        case CapitalistsDeck => ambushes ++ items ++ capitalists ++ (arity > 2).??(dominances)
    }) ++ l.has(ActionBooster).??(boosters(arity).times(actionBooster).flatten)

    // Action! Deck Booster (The Doomed Expansion, `ActionBooster`): one booster for each player above five, one with five players
    // (or fewer, if the option was kept from another setup), two at most, as the expansion has two
    def boosters(arity : Int) = max(1, min(2, arity - 5))

    val actionBooster = $[DeckCard](
        ActionCard(Fox, "action-hammer", ActionHammer),
        ActionCard(Fox, "action-sword", ActionSword),
        ActionCard(Mouse, "action-bag", ActionBag),
        ActionCard(Mouse, "action-tea", ActionTea),
        ActionCard(Rabbit, "action-coins", ActionCoins),
        ActionCard(Rabbit, "action-boots", ActionBoots),
        ActionCard(Bird, "action-crossbow", ActionCrossbow),
        ActionCard(Bird, "action-key", ActionKey),
        ActionCard(Bird, "action-secret-cancel", SecretCancel),
        ActionCard(Bird, "action-secret-score", SecretScore),
    )

    // Frankendeck (The Doomed Expansion, fan-made by slugfacekillah and Endgamer1331; 2026-11-13): a core of 30 cards in its
    // own art (the 20 items, 5 ambushes, 4 dominances and a Sabotage!) plus 30 persistent effects drawn from the other decks by suit and
    // crafting cost (`frankenRecipe`). The pool is in the playing deck; at setup `FrankenDeckAction` shuffles it and takes the cards
    // that leave the game out. The ambushes and dominances are the usual cards (same rules), drawn with the Frankendeck art (`art`),
    // which follows the game being played (set by `Game`; one game per page, and the JVM checks run one game at a time)
    var frankenArt = false

    val frankenArtIds = $("bird-ambush", "fox-ambush", "rabbit-ambush", "mouse-ambush", "bird-dominance", "fox-dominance", "rabbit-dominance", "mouse-dominance")

    def art(id : String) : String =
        if (capitalistsArt && capitalistsArtIds.has(id.toLowerCase)) "ca-" + id.toLowerCase else
        if (frankenArt && frankenArtIds.has(id.toLowerCase)) "franken-" + id.toLowerCase else
        if (darkArt && darkArtIds.has(id.toLowerCase)) "dark-" + id.toLowerCase else id

    // Capitalists and Anarchists (2026-11-22): its Sappers is the base card (games started before then recorded it) in its own art
    var capitalistsArt = false

    val capitalistsArtIds = $("sappers")

    // The Dark Deck (The Doomed Expansion; 2026-11-13): its ambushes and dominances are the usual cards in its own art, like the Frankendeck's
    var darkArt = false

    val darkArtIds = frankenArtIds ++ $("abomination-ambush")

    val darkDeck = $[DeckCard](
        CraftItemCard(Cursed, "dark-cursed", $(AnySuit, AnySuit, AnySuit, AnySuit), CursedIdol, 3, "Cursed!"),
        BaseSuitDominance(Rabbit),
        BaseSuitDominance(Fox),
        BaseSuitDominance(Mouse),
        CornersDominance(Bird),
        DarkDominance,
        Ambush(Rabbit),
        Ambush(Fox),
        Ambush(Mouse),
        Ambush(Bird),
        Ambush(Bird),
        Ambush(Abomination),
        CraftItemCard(Rabbit, "dark-headhunters-trail", $(Mouse), Bag, 1, "Headhunter's Trail"),
        CraftItemCard(Fox, "dark-gently-used-knapsack", $(Mouse), Bag, 1, "Gently Used Knapsack"),
        CraftItemCard(Mouse, "dark-mouse-in-a-sack", $(Mouse), Bag, 1, "Mouse-in-a-Sack"),
        CraftItemCard(Bird, "dark-birdy-bindle", $(Mouse), Bag, 1, "Birdy Bindle"),
        CraftItemCard(Rabbit, "dark-rabbit-root-tea", $(Mouse), Teapot, 2, "Root Tea"),
        CraftItemCard(Fox, "dark-fox-root-tea", $(Mouse), Teapot, 2, "Root Tea"),
        CraftItemCard(Mouse, "dark-mouse-root-tea", $(Mouse), Teapot, 2, "Root Tea"),
        CraftItemCard(Rabbit, "dark-a-visit-to-friends", $(Rabbit), Boots, 1, "A Visit to Friends"),
        CraftItemCard(Fox, "dark-fox-travel-gear", $(Rabbit), Boots, 1, "Travel Gear"),
        CraftItemCard(Mouse, "dark-mouse-travel-gear", $(Rabbit), Boots, 1, "Travel Gear"),
        CraftItemCard(Bird, "dark-midnight-runners", $(Rabbit), Boots, 1, "Midnight Runners"),
        CraftItemCard(Fox, "dark-anvil", $(Fox), Hammer, 2, "Anvil"),
        CraftItemCard(Mouse, "dark-mouse-crossbow", $(Fox), Crossbow, 1, "Crossbow"),
        CraftItemCard(Bird, "dark-bird-crossbow", $(Fox), Crossbow, 1, "Crossbow"),
        CraftItemCard(Mouse, "dark-investments", $(Rabbit, Rabbit), Coins, 3, "Investments"),
        CraftItemCard(Fox, "dark-protection-racket", $(Rabbit, Rabbit), Coins, 3, "Protection Racket"),
        CraftItemCard(Rabbit, "dark-wake-sale", $(Rabbit, Rabbit), Coins, 3, "Wake Sale"),
        CraftItemCard(Mouse, "dark-sword", $(Fox, Fox), Sword, 2, "Sword"),
        CraftItemCard(Fox, "dark-foxfolk-steel", $(Fox, Fox), Sword, 2, "Foxfolk Steel"),
        CraftItemCard(Bird, "dark-arms-trader", $(Fox, Fox), Sword, 2, "Arms Trader"),
        CraftItemCard(Fox, "dark-torch", $(Mouse, Mouse), Torch, 1, "Torch"),
        CraftItemCard(Rabbit, "dark-rabbits-paw", $(Fox, Fox), RabbitsPaw, 1, "Rabbit's Paw"),
        CraftItemCard(Mouse, "dark-book-of-names", $(Rabbit, Rabbit), BookOfNames, 1, "Book of Names"),
        CraftEffectCard(Bird, "dark-sabotage", $(AnySuit), Saboteurs),
        CraftEffectCard(Bird, "dark-sabotage", $(AnySuit), Saboteurs),
        CraftEffectCard(Bird, "dark-sabotage", $(AnySuit), Saboteurs),
        CraftEffectCard(Abomination, "dark-words-of-undoing", $(AnySuit, AnySuit), WordsOfUndoing),
        CraftEffectCard(Mouse, "dark-mouse-transmutations", $(Mouse), Transmutations(Mouse)),
        CraftEffectCard(Fox, "dark-fox-transmutations", $(Fox), Transmutations(Fox)),
        CraftEffectCard(Rabbit, "dark-rabbit-transmutations", $(Rabbit), Transmutations(Rabbit)),
        CraftEffectCard(Mouse, "dark-murderous-mice", $(Mouse), Bloodlust(Mouse)),
        CraftEffectCard(Fox, "dark-foxes-of-fortune", $(Fox), Bloodlust(Fox)),
        CraftEffectCard(Rabbit, "dark-bunny-bandits", $(Rabbit), Bloodlust(Rabbit)),
        CraftEffectCard(Rabbit, "dark-rabbit-roulette", $(Rabbit), RabbitRoulette),
        CraftEffectCard(Rabbit, "dark-rabbit-roulette", $(Rabbit), RabbitRoulette),
        CraftEffectCard(Rabbit, "dark-rabbit-roulette", $(Rabbit), RabbitRoulette),
        CraftEffectCard(Rabbit, "dark-rapacious-rabbit", $(Rabbit, Rabbit), RapaciousRabbit),
        CraftEffectCard(Mouse, "dark-mouster-criminal", $(Mouse, Mouse), Swindle(Mouse)),
        CraftEffectCard(Fox, "dark-felonious-fox", $(Fox, Fox), Swindle(Fox)),
        CraftEffectCard(Mouse, "dark-infernal-designs", $(Mouse), InfernalDesigns),
        CraftEffectCard(Mouse, "dark-infernal-designs", $(Mouse), InfernalDesigns),
        CraftEffectCard(Mouse, "dark-cleansing-fire", $(Mouse, Mouse), CleansingFire),
        CraftEffectCard(Rabbit, "dark-foaming-fury", $(Rabbit, Rabbit), FoamingFury),
        CraftEffectCard(Rabbit, "dark-foaming-fury", $(Rabbit, Rabbit), FoamingFury),
        CraftEffectCard(Fox, "dark-blood-gate", $(Rabbit, Rabbit), BloodGate),
        CraftEffectCard(Fox, "dark-meat-for-the-masses", $(Fox, Fox), MeatForTheMasses),
        CraftEffectCard(Bird, "dark-rodent-zero", $(Mouse, Mouse), RodentZero),
        CraftEffectCard(Bird, "dark-forbidden-science", $(Rabbit, Rabbit), ForbiddenScience),
        CraftEffectCard(Bird, "dark-bear-traps", $(Fox, Fox), BearTraps),
        CraftEffectCard(Abomination, "dark-bottom-feeder", $(AnySuit, AnySuit), BottomFeeder),
        CraftEffectCard(Fox, "dark-golden-knight", $(AnySuit, AnySuit, AnySuit), GoldenKnight),
        CraftEffectCard(Abomination, "dark-devotion-to-the-deep", $(AnySuit, AnySuit, AnySuit), DevotionToTheDeep),
        CraftEffectCard(Bird, "dark-deadly-deadly-poison", $(Rabbit, Fox, Mouse), DeadlyPoison),
        CraftEffectCard(Abomination, "dark-doppleganger", $(Rabbit, Fox, Mouse), Doppleganger),
    )

    // Upstarts & Renegades (The Outsiders Expansion, fan-made by slugfacekillah; 2026-11-18): the base deck's ambushes, items and
    // dominances, and these 25 persistent effects (`root/deck-upstarts.scala`)
    val upstarts = $[DeckCard](
        CraftEffectCard(Bird, "upstarts-sabotage", $(AnySuit), Saboteurs),
        CraftEffectCard(Bird, "upstarts-sabotage", $(AnySuit), Saboteurs),
        CraftEffectCard(Bird, "upstarts-sabotage", $(AnySuit), Saboteurs),
        CraftEffectCard(Bird, "upstarts-prophetic-sight", $(AnySuit, AnySuit), ProphecySight),
        CraftEffectCard(Bird, "upstarts-cooperative-housing", $(AnySuit, AnySuit), CooperativeHousing),
        CraftEffectCard(Bird, "upstarts-birdy-boom-boom", $(Fox, Fox), BirdyBoomBoom),
        CraftEffectCard(Bird, "upstarts-murder-hawk", $(Rabbit, Fox, Mouse), MurderHawkCard),
        CraftEffectCard(Fox, "upstarts-fox-escort", $(Fox), Escort(Fox)),
        CraftEffectCard(Mouse, "upstarts-mouse-escort", $(Mouse), Escort(Mouse)),
        CraftEffectCard(Rabbit, "upstarts-rabbit-escort", $(Rabbit), Escort(Rabbit)),
        CraftEffectCard(Fox, "upstarts-field-medic", $(Fox), FieldMedic),
        CraftEffectCard(Fox, "upstarts-field-medic", $(Fox), FieldMedic),
        CraftEffectCard(Fox, "upstarts-coordinated-movement", $(Fox, Fox), CoordinatedMovement),
        CraftEffectCard(Fox, "upstarts-burglar-extraordinaire", $(Fox, Fox), ItemThief(Fox)),
        CraftEffectCard(Rabbit, "upstarts-rabbit-hood", $(Rabbit, Rabbit), ItemThief(Rabbit)),
        CraftEffectCard(Rabbit, "upstarts-cobbler-commander", $(Rabbit, Rabbit), CobblerCommander),
        CraftEffectCard(Rabbit, "upstarts-salt-factory", $(Rabbit, Rabbit), SaltFactory),
        CraftEffectCard(Rabbit, "upstarts-peace-offering", $(Rabbit), PeaceOffering),
        CraftEffectCard(Rabbit, "upstarts-peace-offering", $(Rabbit), PeaceOffering),
        CraftEffectCard(Rabbit, "upstarts-trailblazers", $(Rabbit), Trailblazers),
        CraftEffectCard(Mouse, "upstarts-salvagers", $(Mouse), Salvagers),
        CraftEffectCard(Mouse, "upstarts-salvagers", $(Mouse), Salvagers),
        CraftEffectCard(Mouse, "upstarts-tagalongs", $(Mouse, Mouse), Tagalongs),
        CraftEffectCard(Mouse, "upstarts-baron-von-costume", $(Mouse, Mouse), BaronVonCostume),
        CraftEffectCard(Fox, "upstarts-goon-for-hire", $(AnySuit, AnySuit, AnySuit), GoonForHire),
    )

    // Sorcery of the Enchanted Woods (fan-made, TTS workshop 2413287097; 2026-11-19): the base deck's ambushes, items and dominances,
    // a fifth dominance and these 25 persistent effects (`root/deck-sorcery.scala`)
    val sorcery = $[DeckCard](
        CraftEffectCard(Rabbit, "sorcery-garden-of-glory", $(Rabbit, Rabbit), GardenOfGlory),
        CraftEffectCard(Mouse, "sorcery-enchanted-objects", $(Mouse, Mouse), EnchantedObjects),
        CraftEffectCard(Rabbit, "sorcery-living-buildings", $(Rabbit, Rabbit), LivingBuildings),
        CraftEffectCard(Fox, "sorcery-mantra-of-frenzy", $(Fox, Fox, Fox), MantraOfFrenzy),
        CraftEffectCard(Fox, "sorcery-favor-of-the-phoenix", $(Fox, Fox), FavorOfThePhoenix),
        CraftEffectCard(Mouse, "sorcery-foresight", $(Mouse, Mouse), Foresight),
        CraftEffectCard(Bird, "sorcery-knowledge-of-the-fallen", $(AnySuit, AnySuit), KnowledgeOfTheFallen),
        CraftEffectCard(Bird, "sorcery-knowledge-of-the-fallen", $(AnySuit, AnySuit), KnowledgeOfTheFallen),
        CraftEffectCard(Mouse, "sorcery-enchanted-gifts", $(Mouse), EnchantedGifts),
        CraftEffectCard(Mouse, "sorcery-enchanted-gifts", $(Mouse), EnchantedGifts),
        CraftEffectCard(Bird, "sorcery-spell-of-flight", $(Rabbit), SpellOfFlight),
        CraftEffectCard(Bird, "sorcery-spell-of-flight", $(Rabbit), SpellOfFlight),
        CraftEffectCard(Fox, "sorcery-onyx-cauldron", $(Fox, Fox), OnyxCauldron),
        CraftEffectCard(Mouse, "sorcery-misdirection", $(Mouse, Mouse, Mouse), Misdirection),
        CraftEffectCard(Fox, "sorcery-hailstorm", $(AnySuit, AnySuit, AnySuit, AnySuit), Hailstorm),
        CraftEffectCard(Bird, "sorcery-scepter-of-majesty", $(Fox, Rabbit, Mouse), ScepterOfMajesty),
        CraftEffectCard(Bird, "sorcery-visions-from-beyond", $(Rabbit, Rabbit), VisionsFromBeyond),
        CraftEffectCard(Rabbit, "sorcery-treewalking", $(Rabbit, Rabbit, Rabbit), Treewalking),
        CraftEffectCard(Mouse, "sorcery-wizards-tower", $(Mouse), WizardsTowerCard),
        CraftEffectCard(Fox, "sorcery-fire-and-lightning", $(Fox), FireAndLightning),
        CraftEffectCard(Fox, "sorcery-fire-and-lightning", $(Fox), FireAndLightning),
        CraftEffectCard(Rabbit, "sorcery-dispel", $(AnySuit), Dispel),
        CraftEffectCard(Rabbit, "sorcery-dispel", $(AnySuit), Dispel),
        CraftEffectCard(Rabbit, "sorcery-dispel", $(AnySuit), Dispel),
        CraftEffectCard(Fox, "sorcery-summon-river-beast", $(Fox), SummonRiverBeast),
    )

    val frankenItems = $[DeckCard](
        CraftItemCard(Bird, "franken-birdy-bindle", $(Mouse), Bag, 1, "Birdy Bindle"),
        CraftItemCard(Bird, "franken-midnight-runners", $(Rabbit), Boots, 1, "Midnight Runners"),
        CraftItemCard(Bird, "franken-arms-trader", $(Fox, Fox), Sword, 2, "Arms Trader"),
        CraftItemCard(Bird, "franken-bird-crossbow", $(Fox), Crossbow, 1, "Crossbow"),
        CraftItemCard(Fox, "franken-gently-used-knapsack", $(Mouse), Bag, 1, "Gently-Used Knapsack"),
        CraftItemCard(Fox, "franken-fox-root-tea", $(Mouse), Teapot, 2, "Root Tea"),
        CraftItemCard(Fox, "franken-fox-travel-gear", $(Rabbit), Boots, 1, "Travel Gear"),
        CraftItemCard(Fox, "franken-protection-racket", $(Rabbit, Rabbit), Coins, 3, "Protection Racket"),
        CraftItemCard(Fox, "franken-foxfolk-steel", $(Fox, Fox), Sword, 2, "Foxfolk Steel"),
        CraftItemCard(Fox, "franken-anvil", $(Fox), Hammer, 2, "Anvil"),
        CraftItemCard(Rabbit, "franken-headhunters-trail", $(Mouse), Bag, 1, "Headhunter's Trail"),
        CraftItemCard(Rabbit, "franken-rabbit-root-tea", $(Mouse), Teapot, 2, "Root Tea"),
        CraftItemCard(Rabbit, "franken-a-visit-to-friends", $(Rabbit), Boots, 1, "A Visit to Friends"),
        CraftItemCard(Rabbit, "franken-wake-sale", $(Rabbit, Rabbit), Coins, 3, "Wake Sale"),
        CraftItemCard(Mouse, "franken-mouse-in-a-sack", $(Mouse), Bag, 1, "Mouse-in-a-Sack"),
        CraftItemCard(Mouse, "franken-mouse-root-tea", $(Mouse), Teapot, 2, "Root Tea"),
        CraftItemCard(Mouse, "franken-mouse-travel-gear", $(Rabbit), Boots, 1, "Travel Gear"),
        CraftItemCard(Mouse, "franken-investments", $(Rabbit, Rabbit), Coins, 3, "Investments"),
        CraftItemCard(Mouse, "franken-sword", $(Fox, Fox), Sword, 2, "Sword"),
        CraftItemCard(Mouse, "franken-mouse-crossbow", $(Fox), Crossbow, 1, "Crossbow"),
    )

    val frankenSabotage = CraftEffectCard(Bird, "franken-sabotage", $(AnySuit), Saboteurs)

    // Every persistent effect of the site's other decks, all copies; the Favors are left out, as the Frankendeck's rules advise
    // (with the Dawn and Dusk deck's fixes, Fowl Play too)
    def frankenPool(fowl : Boolean) = (effectsBase.filterNot(_.isInstanceOf[Favor]) ++ effectsExiles ++ effectsDusk ++ fowl.$(fowlPlay) ++ effectsSquires)

    // Pile of a card: its suit, and whether it costs two or more crafting activations
    def frankenPile(d : DeckCard) : (Suit, Boolean) = d @@ {
        case c : CraftCard => (c.suit, c.cost.num >= 2)
        case c => (c.suit, false)
    }

    val frankenRecipe = $[((Suit, Boolean), Int)](
        (Bird, false) -> 3, (Fox, false) -> 3, (Mouse, false) -> 3, (Rabbit, false) -> 4,
        (Bird, true) -> 4, (Fox, true) -> 4, (Mouse, true) -> 4, (Rabbit, true) -> 5,
    )

    // The cards the recipe takes from the shuffled pool: the first ones of each pile
    def frankenPick(shuffled : $[DeckCard]) : $[DeckCard] = frankenRecipe./~{ case (k, n) => shuffled.%(frankenPile(_) == k).take(n) }

    val ambushes = $[DeckCard](
        Ambush(Bird),
        Ambush(Bird),
        Ambush(Fox),
        Ambush(Rabbit),
        Ambush(Mouse),
    )

    val dominances = $[DeckCard](
        CornersDominance(Bird),
        BaseSuitDominance(Fox),
        BaseSuitDominance(Rabbit),
        BaseSuitDominance(Mouse),
    )

    val items = $[DeckCard](
        CraftItemCard(Bird, "birdy-bindle", $(Mouse), Bag, 1, "Birdy Bindle"),
        CraftItemCard(Bird, "woodland-runners", $(Rabbit), Boots, 1, "Woodland Runners"),
        CraftItemCard(Bird, "arms-trader", $(Fox, Fox), Sword, 2, "Arms Trader"),
        CraftItemCard(Bird, "bird-crossbow", $(Fox), Crossbow, 1, "Crossbow"),
        CraftItemCard(Fox, "gently-used-knapsack", $(Mouse), Bag, 1, "Gently Used Knapsack"),
        CraftItemCard(Fox, "fox-root-tea", $(Mouse), Teapot, 2, "Root Tea"),
        CraftItemCard(Fox, "fox-travel-gear", $(Rabbit), Boots, 1, "Travel Gear"),
        CraftItemCard(Fox, "protection-racket", $(Rabbit, Rabbit), Coins, 3, "Protection Racket"),
        CraftItemCard(Fox, "foxfolk-steel", $(Fox, Fox), Sword, 2, "Foxfolk Steel"),
        CraftItemCard(Fox, "anvil", $(Fox), Hammer, 2, "Anvil"),
        CraftItemCard(Rabbit, "smugglers-trail", $(Mouse), Bag, 1, "Smuggler's Trail"),
        CraftItemCard(Rabbit, "rabbit-root-tea", $(Mouse), Teapot, 2, "Root Tea"),
        CraftItemCard(Rabbit, "a-visit-to-friends", $(Rabbit), Boots, 1, "A Visit to Friends"),
        CraftItemCard(Rabbit, "bake-sale", $(Rabbit, Rabbit), Coins, 3, "Bake Sale"),
        CraftItemCard(Mouse, "mouse-in-a-sack", $(Mouse), Bag, 1, "Mouse-in-a-Sack"),
        CraftItemCard(Mouse, "mouse-root-tea", $(Mouse), Teapot, 2, "Root Tea"),
        CraftItemCard(Mouse, "mouse-travel-gear", $(Rabbit), Boots, 1, "Travel Gear"),
        CraftItemCard(Mouse, "investments", $(Rabbit, Rabbit), Coins, 3, "Investments"),
        CraftItemCard(Mouse, "sword", $(Fox, Fox), Sword, 2, "Sword"),
        CraftItemCard(Mouse, "mouse-crossbow", $(Fox), Crossbow, 1, "Crossbow"),
    )

    val effectsBase = $[DeckCard](
        CraftEffectCard(Bird, "armorers", $(Fox), Armorers),
        CraftEffectCard(Bird, "armorers", $(Fox), Armorers),
        CraftEffectCard(Bird, "sappers", $(Mouse), Sappers),
        CraftEffectCard(Bird, "sappers", $(Mouse), Sappers),
        CraftEffectCard(Bird, "brutal-tactics", $(Fox, Fox), BrutalTactics),
        CraftEffectCard(Bird, "brutal-tactics", $(Fox, Fox), BrutalTactics),
        CraftEffectCard(Bird, "royal-claim", $(AnySuit, AnySuit, AnySuit, AnySuit), RoyalClaim),
        CraftEffectCard(Fox, "stand-and-deliver", $(Mouse, Mouse, Mouse), StandAndDeliver),
        CraftEffectCard(Fox, "stand-and-deliver", $(Mouse, Mouse, Mouse), StandAndDeliver),
        CraftEffectCard(Fox, "tax-collector", $(Fox, Rabbit, Mouse), TaxCollector),
        CraftEffectCard(Fox, "tax-collector", $(Fox, Rabbit, Mouse), TaxCollector),
        CraftEffectCard(Fox, "tax-collector", $(Fox, Rabbit, Mouse), TaxCollector),
        Favor(Fox, "favor-of-the-foxes", "Favor of the Foxes"),
        CraftEffectCard(Rabbit, "command-warren", $(Rabbit, Rabbit), CommandWarren),
        CraftEffectCard(Rabbit, "command-warren", $(Rabbit, Rabbit), CommandWarren),
        CraftEffectCard(Rabbit, "better-burrow-bank", $(Rabbit, Rabbit), BetterBurrowBank),
        CraftEffectCard(Rabbit, "better-burrow-bank", $(Rabbit, Rabbit), BetterBurrowBank),
        CraftEffectCard(Rabbit, "cobbler", $(Rabbit, Rabbit), Cobbler),
        CraftEffectCard(Rabbit, "cobbler", $(Rabbit, Rabbit), Cobbler),
        Favor(Rabbit, "favor-of-the-rabbits", "Favor of the Rabbits"),
        CraftEffectCard(Mouse, "scouting-party", $(Mouse, Mouse), ScoutingParty),
        CraftEffectCard(Mouse, "scouting-party", $(Mouse, Mouse), ScoutingParty),
        CraftEffectCard(Mouse, "codebreakers", $(Mouse), Codebreakers),
        CraftEffectCard(Mouse, "codebreakers", $(Mouse), Codebreakers),
        Favor(Mouse, "favor-of-the-mice", "Favor of the Mice"),
    )

    val favors = effectsBase.of[Favor]

    // Capitalists and Anarchists (`CapitalistsDeck`, 2026-11-19): the site owner's variation of the base deck's effects
    // (`root/deck-capitalists.scala`); Armorers as printed, Sappers the base card drawn with its own art (`capitalistsArt`; saved games
    // name it by its place in `catalog`, so it must stay the base card), Dawn and Dusk's Services in place of the Favors
    val capitalists = $[DeckCard](
        CraftEffectCard(Bird, "armorers", $(Fox), Armorers),
        CraftEffectCard(Bird, "armorers", $(Fox), Armorers),
        CraftEffectCard(Bird, "sappers", $(Mouse), Sappers),
        CraftEffectCard(Bird, "sappers", $(Mouse), Sappers),
        CraftEffectCard(Bird, "ca-brutal-tactics", $(Fox), BrutalTactics),
        CraftEffectCard(Bird, "ca-brutal-tactics", $(Fox), BrutalTactics),
        CraftEffectCard(Bird, "ca-royal-claim", $(AnySuit, AnySuit, AnySuit, AnySuit), RoyalClaim),
        CraftEffectCard(Fox, "ca-stand-and-deliver", $(Mouse), StandAndDeliver),
        CraftEffectCard(Fox, "ca-stand-and-deliver", $(Mouse), StandAndDeliver),
        CraftEffectCard(Fox, "ca-tax-collector", $(AnySuit), TaxCollector),
        CraftEffectCard(Fox, "ca-tax-collector", $(AnySuit), TaxCollector),
        CraftEffectCard(Fox, "ca-tax-collector", $(AnySuit), TaxCollector),
        CraftEffectCard(Fox, "service-of-the-foxes", $(Fox, Fox), ServiceOfTheFoxes),
        CraftEffectCard(Rabbit, "ca-command-warren", $(Rabbit), CommandWarren),
        CraftEffectCard(Rabbit, "ca-command-warren", $(Rabbit), CommandWarren),
        CraftEffectCard(Rabbit, "ca-better-burrow-bank", $(Rabbit), BetterBurrowBank),
        CraftEffectCard(Rabbit, "ca-better-burrow-bank", $(Rabbit), BetterBurrowBank),
        CraftEffectCard(Rabbit, "ca-cobbler", $(Rabbit), Cobbler),
        CraftEffectCard(Rabbit, "ca-cobbler", $(Rabbit), Cobbler),
        CraftEffectCard(Rabbit, "service-of-the-rabbits", $(Rabbit, Rabbit), ServiceOfTheRabbits),
        CraftEffectCard(Mouse, "ca-scouting-party", $(Mouse), ScoutingParty),
        CraftEffectCard(Mouse, "ca-scouting-party", $(Mouse), ScoutingParty),
        CraftEffectCard(Mouse, "ca-codebreakers", $(Mouse), Codebreakers),
        CraftEffectCard(Mouse, "ca-codebreakers", $(Mouse), Codebreakers),
        CraftEffectCard(Mouse, "service-of-the-mice", $(Mouse, Mouse), ServiceOfTheMice),
    )

    def mixed(known : $[Faction]) = $[DeckCard](
        CraftEffectCard(Bird, "armorers", $(Fox), Armorers),
        CraftEffectCard(Bird, "sappers", $(Mouse), Sappers),
        CraftEffectCard(Bird, "brutal-tactics", $(Fox, Fox), BrutalTactics),
        CraftEffectCard(Bird, "royal-claim", $(AnySuit, AnySuit, AnySuit, AnySuit), RoyalClaim),
        CraftEffectCard(Bird, "borscht-kitchens", $(Fox, Rabbit, Mouse), BorschtKitchens),

        CraftEffectCard(Bird, "eyrie-emigre", $(Fox, Fox), EyrieEmigre),

        CraftEffectCard(Fox, "stand-and-deliver", $(Mouse, Mouse, Mouse), StandAndDeliver),
        CraftEffectCard(Fox, "tax-collector", $(Fox, Rabbit, Mouse), TaxCollector),
        Favor(Fox, "favor-of-the-foxes", "Favor of the Foxes"),

        CraftEffectCard(Fox, "fox-partisans", $(Fox), Partisans(Fox)),
        CraftEffectCard(Fox, "propaganda-bureau", $(AnySuit, AnySuit, AnySuit), PropagandaBureau),
        CraftEffectCard(Fox, "false-orders", $(Fox), FalseOrders),
        CraftEffectCard(Fox, "informants", $(Fox, Fox), Informants),

        CraftEffectCard(Rabbit, "command-warren", $(Rabbit, Rabbit), CommandWarren),
        CraftEffectCard(Rabbit, "better-burrow-bank", $(Rabbit, Rabbit), BetterBurrowBank),
        CraftEffectCard(Rabbit, "cobbler", $(Rabbit, Rabbit), Cobbler),
        Favor(Rabbit, "favor-of-the-rabbits", "Favor of the Rabbits"),

        CraftEffectCard(Rabbit, "rabbit-partisans", $(Rabbit), Partisans(Rabbit)),
        CraftEffectCard(Rabbit, "tunnels", $(Rabbit), Tunnels),
        CraftEffectCard(Rabbit, "charm-offensive", $(Rabbit), CharmOffensive),
        CraftEffectCard(Rabbit, "swap-meet", $(Rabbit), SwapMeet),

        CraftEffectCard(Mouse, "codebreakers", $(Mouse), Codebreakers),
        Favor(Mouse, "favor-of-the-mice", "Favor of the Mice"),

        CraftEffectCard(Mouse, "mouse-partisans", $(Mouse), Partisans(Mouse)),
        CraftEffectCard(Mouse, "league-of-adventurous-mice", $(Mouse), LeagueOfAdventurousMice),
        CraftEffectCard(Mouse, "murine-broker", $(Mouse, Mouse), MurineBroker),
        CraftEffectCard(Mouse, "master-engravers", $(Mouse, Mouse), MasterEngravers),

        CraftEffectCard(Bird, "saboteurs", $(AnySuit), Saboteurs),
    ) ++ (
        known.of[Mischief].none.$(CraftEffectCard(Bird, "corvid-planners", $(AnySuit, AnySuit), CorvidPlanners)) ++
        (known.has(RF).not && known.of[CommonInvasive].none).$(CraftEffectCard(Bird, "boat-builders", $(AnySuit, AnySuit), BoatBuilders))
    )

    val effectsExiles = $[DeckCard](
        CraftEffectCard(Bird, "saboteurs", $(AnySuit), Saboteurs),
        CraftEffectCard(Bird, "saboteurs", $(AnySuit), Saboteurs),
        CraftEffectCard(Bird, "saboteurs", $(AnySuit), Saboteurs),
        CraftEffectCard(Bird, "soup-kitchens", $(Fox, Rabbit, Mouse), SoupKitchens),
        CraftEffectCard(Bird, "boat-builders", $(AnySuit, AnySuit), BoatBuilders),
        CraftEffectCard(Bird, "corvid-planners", $(AnySuit, AnySuit), CorvidPlanners),
        CraftEffectCard(Bird, "eyrie-emigre", $(Fox, Fox), EyrieEmigre),
        CraftEffectCard(Fox, "fox-partisans", $(Fox), Partisans(Fox)),
        CraftEffectCard(Fox, "propaganda-bureau", $(AnySuit, AnySuit, AnySuit), PropagandaBureau),
        CraftEffectCard(Fox, "false-orders", $(Fox), FalseOrders),
        CraftEffectCard(Fox, "false-orders", $(Fox), FalseOrders),
        CraftEffectCard(Fox, "informants", $(Fox, Fox), Informants),
        CraftEffectCard(Fox, "informants", $(Fox, Fox), Informants),
        CraftEffectCard(Rabbit, "rabbit-partisans", $(Rabbit), Partisans(Rabbit)),
        CraftEffectCard(Rabbit, "tunnels", $(Rabbit), Tunnels),
        CraftEffectCard(Rabbit, "tunnels", $(Rabbit), Tunnels),
        CraftEffectCard(Rabbit, "charm-offensive", $(Rabbit), CharmOffensive),
        CraftEffectCard(Rabbit, "swap-meet", $(Rabbit), SwapMeet),
        CraftEffectCard(Rabbit, "swap-meet", $(Rabbit), SwapMeet),
        CraftEffectCard(Rabbit, "coffin-makers", $(Rabbit, Rabbit), CoffinMakers),
        CraftEffectCard(Mouse, "mouse-partisans", $(Mouse), Partisans(Mouse)),
        CraftEffectCard(Mouse, "league-of-adventurous-mice", $(Mouse), LeagueOfAdventurousMice),
        CraftEffectCard(Mouse, "league-of-adventurous-mice", $(Mouse), LeagueOfAdventurousMice),
        CraftEffectCard(Mouse, "murine-broker", $(Mouse, Mouse), MurineBroker),
        CraftEffectCard(Mouse, "master-engravers", $(Mouse, Mouse), MasterEngravers),
    )

    val effectsExtra = $[DeckCard](
        CraftEffectCard(Bird, "borscht-kitchens", $(Fox, Rabbit, Mouse), BorschtKitchens),
    )

    val effectsDusk = $[DeckCard](
        CraftEffectCard(Fox, "sly-dog", $(Fox), SlyDog),
        CraftEffectCard(Fox, "high-noon", $(Rabbit, AnySuit), HighNoon),
        CraftEffectCard(Fox, "tricky-claws", $(Fox), TrickyClaws),
        CraftEffectCard(Fox, "off-trail", $(Fox, AnySuit), OffTrail),
        CraftEffectCard(Fox, "off-trail", $(Fox, AnySuit), OffTrail),
        CraftEffectCard(Fox, "fox-guard", $(Fox), Guard(Fox)),
        CraftEffectCard(Fox, "service-of-the-foxes", $(Fox, Fox), ServiceOfTheFoxes),
        CraftEffectCard(Rabbit, "tricky-ears", $(Rabbit), TrickyEars),
        CraftEffectCard(Rabbit, "merchants", $(Rabbit), Merchants),
        CraftEffectCard(Rabbit, "merchants", $(Rabbit), Merchants),
        CraftEffectCard(Rabbit, "military-supplies", $(Rabbit, AnySuit), MilitarySupplies),
        CraftEffectCard(Rabbit, "military-supplies", $(Rabbit, AnySuit), MilitarySupplies),
        CraftEffectCard(Rabbit, "adventurers", $(Rabbit, Rabbit), Adventurers),
        CraftEffectCard(Rabbit, "rabbit-guard", $(Rabbit), Guard(Rabbit)),
        CraftEffectCard(Rabbit, "dusk-awakening", $(Mouse, AnySuit), DuskAwakening),
        CraftEffectCard(Rabbit, "service-of-the-rabbits", $(Rabbit, Rabbit), ServiceOfTheRabbits),
        CraftEffectCard(Mouse, "public-relations", $(Mouse, AnySuit), PublicRelations),
        CraftEffectCard(Mouse, "public-relations", $(Mouse, AnySuit), PublicRelations),
        CraftEffectCard(Mouse, "mouse-guard", $(Mouse), Guard(Mouse)),
        CraftEffectCard(Mouse, "tricky-tails", $(Mouse), TrickyTails),
        CraftEffectCard(Mouse, "old-friend", $(Mouse), OldFriend),
        CraftEffectCard(Mouse, "breaking-dawn", $(Fox, AnySuit), BreakingDawn),
        CraftEffectCard(Mouse, "service-of-the-mice", $(Mouse, Mouse), ServiceOfTheMice),
        CraftEffectCard(Bird, "spoil", $(AnySuit), Spoil),
        CraftEffectCard(Bird, "spoil", $(AnySuit), Spoil),
        CraftEffectCard(Bird, "spoil", $(AnySuit), Spoil),
        CraftEffectCard(Bird, "night-terrors", $(AnySuit, AnySuit), NightTerrors),
        CraftEffectCard(Bird, "night-terrors", $(AnySuit, AnySuit), NightTerrors),
        CraftEffectCard(Bird, "forest-vigil", $(Fox, Rabbit, Mouse), ForestVigil),
        CraftEffectCard(Bird, "hoarders", $(AnySuit), Hoarders),
    )

    // Fowl Play was left out of the Dawn and Dusk deck, as there was no reroll (it is in games with DuskDeckFixes, 2026-11-13)
    val fowlPlay = CraftEffectCard(Bird, "fowl-play", $(AnySuit), FowlPlay)

    val effectsSquires = $[DeckCard](
        CraftEffectCard(Bird, "sky-couriers", $(AnySuit), SkyCouriers),
        CraftEffectCard(Bird, "sky-couriers", $(AnySuit), SkyCouriers),
        CraftEffectCard(Bird, "spy-network", $(AnySuit), SpyNetwork),
        CraftEffectCard(Bird, "silver-tongue", $(AnySuit, AnySuit), SilverTongue),
        CraftEffectCard(Bird, "shadow-council", $(AnySuit, AnySuit), ShadowCouncil),
        CraftEffectCard(Bird, "feather-rufflers", $(AnySuit, AnySuit), FeatherRufflers),
        CraftEffectCard(Bird, "feather-rufflers", $(AnySuit, AnySuit), FeatherRufflers),
        CraftEffectCard(Fox, "fox-squires", $(Fox), Squires(Fox)),
        CraftEffectCard(Fox, "bold-leadership", $(Fox), BoldLeadership),
        CraftEffectCard(Fox, "supply-train", $(Fox), SupplyTrain),
        CraftEffectCard(Fox, "tactician", $(Fox, AnySuit), Tactitian),
        CraftEffectCard(Fox, "apprentice", $(Fox), Apprentice),
        CraftEffectCard(Fox, "friend-of-the-foxes", $(Fox, AnySuit), FriendOfTheFoxes),
        CraftEffectCard(Rabbit, "rabbit-squires", $(Rabbit), Squires(Rabbit)),
        CraftEffectCard(Rabbit, "lookouts", $(Rabbit, AnySuit), Lookouts),
        CraftEffectCard(Rabbit, "hidden-warrens", $(Rabbit, AnySuit), HiddenWarrens),
        CraftEffectCard(Rabbit, "the-faithful", $(Rabbit), TheFaithful),
        CraftEffectCard(Rabbit, "riversteads", $(Rabbit, AnySuit), Riversteads),
        CraftEffectCard(Rabbit, "standard-bearer", $(Rabbit), StandardBearer),
        CraftEffectCard(Rabbit, "friend-of-the-rabbits", $(Rabbit, AnySuit), FriendOfTheRabbits),
        CraftEffectCard(Mouse, "mouse-squires", $(Mouse), Squires(Mouse)),
        CraftEffectCard(Mouse, "raiding-party", $(Mouse), RaidingParty),
        CraftEffectCard(Mouse, "mice-in-a-bush", $(Mouse), MiceInABush),
        CraftEffectCard(Mouse, "brazen-demagogue", $(Mouse), BrazenDemagogue),
        CraftEffectCard(Mouse, "friend-of-the-mice", $(Mouse, AnySuit), FriendOfTheMice),
    )

    val effectsRemixRedawn = $[DeckCard](
        CraftEffectCard(Fox, "sly-dog", $(Fox), SlyDog),
        CraftEffectCard(Rabbit, "adventurers", $(Rabbit, Rabbit), Adventurers),
    )

    val frogAAA = $[DeckCard](
        Ambush(Frog),
        BaseSuitDominance(Frog),
        Favor(Frog, "favor-of-the-frogs", "Favor of the Frogs"),
        CraftEffectCard(Frog, "frog-engineers", $(Frog), FrogEngineers),
        CraftEffectCard(Frog, "frog-engineers", $(Frog), FrogEngineers),
        CraftEffectCard(Frog, "frog-engineers", $(Frog), FrogEngineers),
        CraftEffectCard(Frog, "frog-engineers", $(Frog), FrogEngineers),
        CraftEffectCard(Frog, "frog-engineers", $(Frog), FrogEngineers),
        CraftEffectCard(Frog, "frog-engineers", $(Frog), FrogEngineers),
        CraftEffectCard(Frog, "frog-engineers", $(Frog), FrogEngineers),
        CraftEffectCard(Frog, "frog-engineers", $(Frog), FrogEngineers),
        CraftEffectCard(Frog, "frog-engineers", $(Frog), FrogEngineers),
    )

    val frogBBB = $[DeckCard](
        Ambush(Frog),
        Ambush(Frog),
        FrogDominance,
        CraftEffectCard(Frog, "favor-of-the-frogs-half", $(Frog, Frog), MilitantFavor(LDvB)),
        CraftEffectCard(Frog, "favor-of-the-frogs-half", $(Frog, Frog), MilitantFavor(LDvB)),
        CraftEffectCard(Frog, "imitation", $(Frog, Frog), Imitation),
        CraftEffectCard(Frog, "imitation", $(Frog, Frog), Imitation),
        CraftEffectCard(Frog, "imitation", $(Frog, Frog), Imitation),
        CraftEffectCard(Frog, "fox-integration", $(Fox), Integration(LDvB, Fox)),
        CraftEffectCard(Frog, "fox-integration", $(Fox), Integration(LDvB, Fox)),
        CraftEffectCard(Frog, "rabbit-integration", $(Rabbit), Integration(LDvB, Rabbit)),
        CraftEffectCard(Frog, "rabbit-integration", $(Rabbit), Integration(LDvB, Rabbit)),
        CraftEffectCard(Frog, "mouse-integration", $(Mouse), Integration(LDvB, Mouse)),
        CraftEffectCard(Frog, "mouse-integration", $(Mouse), Integration(LDvB, Mouse)),
    )

    val frogCCC = $[DeckCard](
        Ambush(Frog),
        Ambush(Frog),
        FrogDominance,
        CraftEffectCard(Frog, "favor-of-the-frogs-half", $(Frog, Frog), MilitantFavor(LDvC)),
        CraftEffectCard(Frog, "favor-of-the-frogs-half", $(Frog, Frog), MilitantFavor(LDvC)),
        CraftEffectCard(Frog, "imitation", $(Frog, Frog), Imitation),
        CraftEffectCard(Frog, "imitation", $(Frog, Frog), Imitation),
        CraftEffectCard(Frog, "imitation", $(Frog, Frog), Imitation),
        CraftEffectCard(Frog, "laborers", $(AnySuit), Laborers(LDvC)),
        CraftEffectCard(Frog, "laborers", $(AnySuit), Laborers(LDvC)),
        CraftEffectCard(Frog, "laborers", $(AnySuit), Laborers(LDvC)),
        CraftEffectCard(Frog, "peace-talks", $(Frog), PeaceTalks(LDvC)),
        CraftEffectCard(Frog, "peace-talks", $(Frog), PeaceTalks(LDvC)),
        CraftEffectCard(Frog, "peace-talks", $(Frog), PeaceTalks(LDvC)),
    )

    val frogDDD = $[DeckCard](
        Ambush(Frog),
        Ambush(Frog),
        FrogDominance,
        CraftEffectCard(Frog, "fox-laborers", $(AnySuit), SuitLaborers(LDvD, Fox)),
        CraftEffectCard(Frog, "rabbit-laborers", $(AnySuit), SuitLaborers(LDvD, Rabbit)),
        CraftEffectCard(Frog, "mouse-laborers", $(AnySuit), SuitLaborers(LDvD, Mouse)),
        CraftEffectCard(Frog, "peace-talks-flip", $(Frog), PeaceSootheTalks(LDvD)),
        CraftEffectCard(Frog, "peace-talks-flip", $(Frog), PeaceSootheTalks(LDvD)),
        CraftEffectCard(Frog, "incite-conflict", $(Frog, AnySuit), InciteConflict(LDvD)),
        CraftEffectCard(Frog, "incite-conflict", $(Frog, AnySuit), InciteConflict(LDvD)),
    )

    val frogEEE = $[DeckCard](
        CraftEffectCard(Frog, "hl-rabbit-laborers", $(Rabbit), EnclaveLaborers(LDvE, Rabbit)),
        CraftEffectCard(Frog, "hl-mouse-laborers", $(Mouse), EnclaveLaborers(LDvE, Mouse)),
        CraftEffectCard(Frog, "hl-fox-laborers", $(Fox), EnclaveLaborers(LDvE, Fox)),
        CraftEffectCard(Frog, "hl-settlers", $(Frog), FrogSettlers(LDvE)),
        CraftEffectCard(Frog, "hl-stewards", $(AnySuit), FrogStewards(LDvE)),
        CraftEffectCard(Frog, "hl-companions", $(AnySuit, Frog), FrogCompanions(LDvE)),
        CraftEffectCard(Frog, "hl-agitators", $(Frog), FrogAgitators(LDvE)),
        CraftEffectCard(Frog, "hl-advocates", $(AnySuit, Frog), FrogAdvocates(LDvE)),
        CraftEffectCard(Frog, "hl-militias", $(Frog), FrogMilitias(LDvE)),
        CraftEffectCard(Frog, "hl-militias", $(Frog), FrogMilitias(LDvE)),
        CraftEffectCard(Frog, "hl-assimilationists", $(AnySuit, AnySuit), FrogAssimilationists(LDvE)),
        CraftEffectCard(Frog, "hl-frog-partisans", $(Frog), Partisans(Frog)),
        EnclaveDominance,
        Ambush(Frog),
    )

    val disguisedEEE = frogEEE.distinct./~(d => InvasiveEEEExpansion.disguiseSuits./(DisguisedCard(d, _)))

    val catalog = ambushes ++ dominances ++ items ++ effectsBase ++ effectsExiles ++ effectsExtra ++ effectsDusk ++ effectsSquires ++ frogDDD ++ frogCCC ++ frogBBB ++ frogAAA ++ frogEEE ++ disguisedEEE ++ frankenItems ++ $(frankenSabotage) ++ actionBooster ++ $(fowlPlay) ++ darkDeck.%!(_.is[Ambush]).%!(_.is[BaseSuitDominance]).%!(_.is[CornersDominance]) ++ $(Ambush(Abomination)) ++ upstarts ++ sorcery ++ $(SorceryDominance) ++ capitalists // new cards go last: saved games name cards by their place here
}


case class PeekCardsMainAction(self : Faction, s : Elem, m : Message, l : $[DeckCard], then : ForcedAction) extends ForcedAction

case class ViewCardInfoAction(self : Player, s : Elem, d : Card) extends BaseInfo(s)(d.img) with ViewCard with OnClickInfo { def param = d }

// The OK after looking at another faction's cards (PeekCardsAskAction), so the game waits until they were seen
case class PeekCardsSeenAction(self : Faction, then : ForcedAction) extends BaseAction(None)("Ok")

// The words "looked at" in the log line of a look at a hand (Outrage or Pacifism with no card to give): tapping them shows the
// cards seen again, only to the faction that saw them, or to everyone once the game is over (2026-11-09), as the Ok to
// see them is no longer waited for and the notification is easy to miss. Log text only, so no game records change
case class PeekedHandView(f : Faction, o : Faction, l : $[DeckCard])

object PeekedHandView {
    def link(f : Faction, o : Faction, l : $[DeckCard]) : Elem = OnClick(PeekedHandView(f, o, l), "looked at".spn(styles.tappable)(xlo.pointer))
}

object PeekCardsAsk {
    // Shows the cards to f in its action pane and waits for its OK
    def apply(f : Faction, m : Message, l : $[DeckCard], then : ForcedAction)(implicit game : Game) : Continue =
        Ask(f).each(l)(d => ViewCardInfoAction(f, m.elem(game), d)).add(PeekCardsSeenAction(f, then)).needOk
}

case class ShufflePileAction(shuffled : $[DeckCard], then : ForcedAction) extends ShuffledAction[DeckCard]

case class DrawCardsAction(f : Faction, n : Int, m : Message, then : ForcedAction) extends ForcedAction
case class DrawCardsFromDeckAction(f : Faction, n : Int, m : Message, then : ForcedAction) extends ForcedAction
case class AddCardsAction(f : Faction, then : ForcedAction) extends ForcedAction

case class HandLimitAction(f : Faction, n : Int, then : ForcedAction) extends ForcedAction
case class HandLimitDiscardAction(f : Faction, l : $[DeckCard], then : ForcedAction) extends ForcedAction

case class OpportunityDiscardCardsAction(f : Faction, m : Message, n : Int, l : $[DeckCard], t : SuitCost, then : ForcedAction, alt : ForcedAction) extends ForcedAction
case class OpportunityDiscardSelectCardAction(self : Faction, m : Message, t : SuitCost, d : DeckCard, then : ForcedAction) extends BaseAction(self, "can discard", (t != AnySuit).?("" ~ t.elem ~ " card"), m)(d.img) with ViewCard with WrappedAction

case class OptionalDiscardCardAction(f : Faction, m : Message, t : SuitCost, then : ForcedAction) extends ForcedAction with Soft
case class OpportunityDiscardCardAction(f : Faction, m : Message, t : SuitCost, then : ForcedAction, alt : ForcedAction) extends ForcedAction

case class DiscardDrawnAction(self : Faction, then : ForcedAction) extends ForcedAction with ExpandThen

case class PrepareDiscardCardsAction(f : Faction, l : $[DeckCard], then : ForcedAction) extends ForcedAction with ExpandThen
case class DiscardRandomCardAction(f : Faction, then : ForcedAction) extends ForcedAction
case class PerformDiscardRandomCardAction(f : Faction, random : DeckCard, then : ForcedAction) extends RandomAction[DeckCard]

case class StealCardAction(self : Faction, e : Faction, then : ForcedAction) extends ForcedAction
case class TakeCardAction(self : Faction, e : Faction, random : DeckCard, then : ForcedAction) extends RandomAction[DeckCard]
case class MassStealCardAction(self : Faction, l : $[Faction], then : ForcedAction) extends ForcedAction


object CardsExpansion extends MandatoryExpansion {
    def perform(action : Action, soft : Void)(implicit game : Game) = action @@ {
        // CARDS AND HAND
        case ShufflePileAction(l, then) =>
            pile --> l --> deck

            if (game.turn > 0)
                log("The discard pile was shuffled")
            else
                log("The shared deck was shuffled")

            Milestone(then)

        case PeekCardsMainAction(f, s, m, l, then) =>
            f.notify(l./(d => ViewCardInfoAction(f, m.elem(game), d)))

            then

        case PeekCardsSeenAction(f, then) =>
            then

        case DrawCardsAction(f, n, m, then) =>
            DrawCardsFromDeckAction(f, n, m, then)

        case DrawCardsFromDeckAction(f, n, m, then) =>
            if (deck.num < n && pile.any)
                Shuffle[DeckCard](pile, ShufflePileAction(_, DrawCardsFromDeckAction(f, n, m, then)))
            else {
                if (deck.num < n) {
                    if (deck.num >= 2)
                        log("Only", deck.num.hl, "cards were left in the deck")
                    else
                    if (deck.num >= 1)
                        log("Only", deck.num.hl, "card was left in the deck")
                    else
                        log("No cards were left in the deck")
                }

                val x = min(n, deck.num)

                if (x > 0) {
                    val l = deck.get.take(x)

                    if (f.drawn.any)
                        throw new Error("drawn overdrawn")

                    deck --> l --> f.drawn

                    f.log("drew", n.of("card"), f.is[Trader].??(l), m)



                    f.notify(l./(d => ViewCardInfoAction(f, DrewFromTheDeck(f, m).elem(game), d)))
                }

                then
            }

        case AddCardsAction(f, then) =>
            f.drawn --> f.hand
            then

        // DISCARDS
        case HandLimitAction(f, nn, then) =>
            val min = nn + f.used.has(ActionBag).??(2)
            val max = min + (f.has(PublicRelations) && (options.has(DuskDeckByPrint).not || game.phase == Evening)).??(1) + (f.has(RapaciousRabbit) && game.phase == Evening).??(1)

            if (f.hand.num <= min)
                then
            else {
                soft()

                if (f.hand.num <= 2 * min && max > 3)
                    XXSelectObjectsAction(f, f.hand)
                        .withGroup(f.elem ~ " discards " ~ $(f.hand.num - max, f.hand.num - min).distinct./(_.cards).join(" or ") ~ " down to hand limit")
                        .withRuleNone(_.atLeast(f.hand.num - max).upTo(f.hand.num - min))
                        .withThen(HandLimitDiscardAction(f, _, then))(l => "Discard".hl ~ l.none.??(" None") ~ l./(" " ~ _.elem))
                        .withExtra($(NoHand))
                else
                    XXSelectObjectsAction(f, f.hand)
                        .withGroup(f.elem ~ " keeps " ~ $(min, max).distinct./(_.cards).join(" or ") ~ (min == 5 || max == 6).??(" to hand limit"))
                        .withRule(_.atLeast(min).upTo(max))
                        .withThen(l => HandLimitDiscardAction(f, f.hand.diff(l), then))(l => "Keep".hl ~ l./(" " ~ _.elem))
                        .withExtra($(NoHand))
            }

        case HandLimitDiscardAction(f, l, then) =>
            if (l.any)
                f.hand --> l --> discard(f, "due to hand limit")

            then

        case OpportunityDiscardCardsAction(f, m, n, l, t, then, alt) =>
            if (l.num == n)
                PrepareDiscardCardsAction(f, l, then)
            else {
                val h = f.hand.diff(l)

                if (l.num + h.%(_.matches(t)).num < n)
                    alt
                else {
                    soft()

                    Ask(f)
                        .each(h)(d =>
                            OpportunityDiscardSelectCardAction(f, IofN(m, l.num + 1, n), t, d,
                                OpportunityDiscardCardsAction(f, m, n, d +: l, t, then, alt)
                            ).!(d.matches(t).not))
                        .add(NoHand)
                        .skip(alt)
                }
            }

        case OpportunityDiscardCardAction(f, m, t, then, alt) =>
            val h = f.hand.get

            if (h.%(_.matches(t)).none)
                Ask(f).add(alt.as("Skip"))
            else {
                soft()

                Ask(f)
                    .each(h)(d =>
                        OpportunityDiscardSelectCardAction(f, IofN(m, 1, 1), t, d,
                            PrepareDiscardCardsAction(f, $(d), then)
                        ).!(d.matches(t).not))
                    .add(NoHand)
                    .skip(alt)
            }

        case OptionalDiscardCardAction(f, m, t, then) if f.hand.%(_.matches(t)).none =>
            Ask(f).cancel

        case OptionalDiscardCardAction(f, m, t, then) =>
            Ask(f)
                .each(f.hand.get)(d =>
                    OpportunityDiscardSelectCardAction(f, IofN(m, 1, 1), t, d,
                        PrepareDiscardCardsAction(f, $(d), then)
                    ).!(d.matches(t).not))
                .add(NoHand)
                .cancel

        case PrepareDiscardCardsAction(f, l, then) =>
            f.hand --> l --> f.drawn
            then

        case DiscardDrawnAction(f, then) =>
            f.drawn --> discard(f)
            then

        case DiscardRandomCardAction(f, then) if f.hand.none =>
            then

        case DiscardRandomCardAction(f, then) =>
            Random[DeckCard](f.hand, r => PerformDiscardRandomCardAction(f, r, then))

        case PerformDiscardRandomCardAction(f, d, then) =>
            f.hand --> d --> discard(f, "randomly")
            then

        // STEAL
        case StealCardAction(f, e, then) =>
            Random[DeckCard](e.hand, r => TakeCardAction(f, e, r, then))

        case TakeCardAction(f, e, d, then) =>
            e.hand --> d --> f.hand

            f.notify($(ViewCardInfoAction(f, StoleFrom(f, e).elem(game), d)))
            e.notify($(ViewCardInfoAction(e, StoleFrom(f, e).elem(game), d)))

            then

        case MassStealCardAction(f, Nil, then) =>
            then

        case MassStealCardAction(f, e :: r, then) if e.hand.none =>
            MassStealCardAction(f, r, then)

        case MassStealCardAction(f, e :: r, then) =>
            f.log("stole a card from", e)

            StealCardAction(f, e, MassStealCardAction(f, r, then))

        case _ => UnknownContinue
    }

}
