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


// Marzaus's "Clan Fame upgrades (PC)" (Discord, northgard-fanmade-content, 2026-10-22; asked for on 2026-11-11), option
// ModuleOption(FameUpgradesModule) under Fan content, and part of the PC version mode. Each of the seven core clans unlocks abilities
// when its fame first reaches 20, 50 or 100 (sweep, after every action, Game.loggedPerform). RULES.md (Clan Fame upgrades) lists the
// readings of the short post:
// - a clan has an ability while its fame is at its threshold or more: it loses it when its fame drops below, and gets it back
//   with the fame (2026-11-12); fame is public in this mode (ui.scala, fameHidden)
// - the cards' fame (Development cards, Achievements, Unrest) is counted when each card is taken, and none at the end (the owner,
//   2026-11-12): Game.finalFame, taken, unrest; the resources left still give their fame at the end
// - Bear, Shield Mastery: 1 more combat point in every fight, against a clan or a creature, attacking or defending
// - Bear, Hibernation: after Winter, the food and wood the Harvest gave (as it would now: Harvest.resources) once more
// - Boar, Legacy: an Altar of Kings costs 1 wood less, and each one Boar controls gives 1 more food, wood and lore at the Harvest
// - Goat, Feasting, and Snake, Under Pressure: a turn choice once a year, beside Wait: a card from hand goes among the played cards, as
//   with Wait, and Goat harvests (no fame), or Snake moves its Scorched Earth token to an enemy territory next to one of its own and
//   collects what it gives
// - Raven, Rangers: once a year, after an Explore, one more Explore whose tile may go anywhere; and every territory Raven closes by
//   exploring gives it its resources, its own (the clan power) or not (fame only for its own, as before)
// - Raven, Wartime Economy (1 resource of any kind in games with WartimeAnyResource, Marzaus's update of 2026-12-07): on its turn, as often as it likes and not as an action, 1 food for 1 unit in a territory it controls with
//   a Training Camp; harvest trades are 2 for 1
// - Snake, Guerilla Tactics (with the Warchiefs module): before a fight against a clan in Signy's territory, attacking or defending,
//   one enemy unit is killed
// - Stag, Supplies: 5 food, 3 wood and 2 lore, once, when unlocked
// - Stag, Glory of the Clan: each Food Silo gives 1 more food at the Harvest; 1 combat point for every 2 units in a fight, at most 1
//   for every 20 fame the clan has
// - Stag, Valorous Leader (with the Warchiefs module): 1 more casualty in a fight against a clan where Brand is, and Brand takes one
//   more casualty to kill (Game.chiefCost)
// - Wolf, Spoils of War: winning a fight as the attacker gives what the territory gives at the Harvest, its fame too
// - Wolf, Field Rations: Winter costs Wolf at most 1 food (the wood is still owed)
// - Boar, Taming: creatures treat Boar as they treat the Robotos bot where it has figures (Game.robotosIn: no Brown Bear lock, no
//   harvest loss, aggressive ones neither attack it nor must be fought; FameCreaturesExpansion: what a creature does when it appears
//   or moves there doesn't touch it). Once a year on its turn, not an action, Boar's warchief tames a creature in its territory (not
//   Hrimgandr; no fame), Boar having none tamed: the creature goes with the warchief and adds its combat points to Boar's fights in
//   that territory, except when Boar attacks a clan (it can't attack enemy territory); its card ability is left out. It goes to the
//   creature discard pile when the warchief leaves the map or Boar loses Taming
// - Goat, Shepherd: a sheep when unlocked and one at the start of each year after, one a year at most (game.sheepYear) and no cap
//   (2026-11-12); each is placed at Goat's next turn in a territory Goat controls. A sheep isn't a unit: it doesn't fight,
//   control or cost Winter; it gives 1 food at the Harvest; with each Move card (a Feast's Move too), before the Move, each sheep
//   may move up to the card's value, through and into territories with no other clan; on its turn, not an action, Goat may kill one
//   for 2 food; a sheep is lost when another clan has figures in its territory and Goat none. Below 20 fame the sheep stay but do
//   nothing

case class FameUpgrade(clan : Faction, fame : Int, name : String, text : String, ready : Boolean = true, warchief : Boolean = false, newBlood : Boolean = false, eagleDragon : Boolean = false)

object FameUpgrade {
    val all : $[FameUpgrade] = $(
        FameUpgrade(Bear, 20, "Shield Mastery", "1 more combat point in every fight."),
        FameUpgrade(Bear, 50, "Hibernation", "After Winter, collect the food and wood of the Harvest again."),
        FameUpgrade(Boar, 20, "Taming", "Creature abilities don't affect you; once a year your warchief can tame a creature in its territory, which then goes with it and adds its strength to your fights (not when you attack a clan)."),
        FameUpgrade(Boar, 50, "Legacy", "An Altar of Kings costs 1 wood less and gives 1 more food, wood and lore at each Harvest."),
        FameUpgrade(Goat, 20, "Shepherd", "Sheep that move with your Move cards, give 1 food at the Harvest and can be killed for 2 food; a new one each year."),
        FameUpgrade(Goat, 50, "Feasting", "Once a year, instead of playing a card: put a card from your hand among your played cards and harvest (no fame)."),
        FameUpgrade(Raven, 20, "Rangers", "Once a year, after an Explore, explore once more and place the tile anywhere. Every territory you close gives you its resources (fame only for your own)."),
        FameUpgrade(Raven, 50, "Wartime Economy", "On your turn, pay 1 food for 1 unit in a territory with your Training Camp, as often as you like. Harvest trades are 2 for 1."),
        FameUpgrade(Snake, 20, "Under Pressure", "Once a year, instead of playing a card: put a card from your hand among your played cards, move the Scorched Earth token to an enemy territory next to yours and collect what it gives."),
        FameUpgrade(Snake, 50, "Guerilla Tactics", "Before a fight against a clan in Signy's territory, Signy kills 1 enemy unit.", warchief = true),
        FameUpgrade(Stag, 20, "Supplies", "Collect 5 food, 3 wood and 2 lore, the first time only."),
        FameUpgrade(Stag, 50, "Glory of the Clan", "Each Food Silo gives 1 more food. 1 combat point for every 2 units in a fight, at most 1 for every 20 fame you have."),
        FameUpgrade(Stag, 100, "Valorous Leader", "Brand inflicts 1 more casualty and takes 1 more casualty to kill.", warchief = true),
        FameUpgrade(Wolf, 20, "Spoils of War", "Winning a fight as the attacker gives you what the territory gives at the Harvest, its fame too."),
        FameUpgrade(Wolf, 50, "Field Rations", "Winter costs you at most 1 food."),
        // The New Blood clans (Discord, 2026-12-06; FameUpgradesNewBlood); Rat, Squirrel, Kraken and Lynx are "untested ideas"
        FameUpgrade(Horse, 20, "Ancestral Influence", "On your turn, your warchief or Brok can remove a small building (not a Defense Tower) in your territory where they are, for its cost back.", warchief = true, newBlood = true),
        FameUpgrade(Horse, 50, "Quality of Life", "When you build, the building gives its effect at once: a Food Silo 1 food, a Woodcutter's Lodge 1 wood, a Carved Stone 1 lore, a Training Camp 1 unit there, a Forge 1 card, an Altar of Kings 3 fame.", newBlood = true),
        FameUpgrade(Ox, 20, "Military Pressure", "Winter costs 1 less food or wood for each Training Camp you control.", newBlood = true),
        FameUpgrade(Ox, 50, "Warcraft", "1 fame for each enemy figure or creature you kill in a fight, and 1 lore for 2 kills or more in one fight. Torfin gets 1 more combat point.", newBlood = true),
        FameUpgrade(Rat, 20, "Pain Suppressant", "In a fight against a clan, you inflict 1 more casualty for each casualty you suffer.", newBlood = true),
        FameUpgrade(Rat, 50, "Overcrowding", "Every building in a territory you control counts as two.", newBlood = true),
        FameUpgrade(Squirrel, 20, "Stockpiling", "At the end of the year, 1 more food for every 2 food you have, and 1 more wood for every 2 wood.", newBlood = true),
        FameUpgrade(Squirrel, 50, "Kitchen Nightmare", "After each Recruit, recruit more units for 1 food each, as many as you like.", newBlood = true),
        FameUpgrade(Kraken, 20, "Spectral Warriors", "Once a Move card, the first unit you lose in a fight you started comes back, once its fights are over, in a territory you control.", newBlood = true),
        FameUpgrade(Kraken, 50, "Howl of the Sea Master", "Before each fight you are in, you can move a High Tide token into its territory, attacking too.", newBlood = true),
        FameUpgrade(Lynx, 20, "Spoils of Plenty", "At the Harvest, 1 food for each small territory (1 or 2 tiles) you control that gives no food.", newBlood = true),
        FameUpgrade(Lynx, 50, "Archery Mastery", "In a fight, 1 combat point for each of your units in the territories next to it that aren't fighting.", newBlood = true),
        // Marzaus, Discord, 2026-12-13 (FameUpgradesEagleDragon); he named the Eagle's 20 "Shepherd" too, Goat's name, so it goes by its token
        FameUpgrade(Eagle, 20, "Boneyard", "After you win a fight in a territory, you may put your Boneyard token there (one at a time): you ignore every casualty inflicted on you in that territory.", eagleDragon = true),
        FameUpgrade(Eagle, 50, "Foraging", "At the Harvest, each territory with a creature lair you control gives 1 more fame, food and wood.", eagleDragon = true),
        FameUpgrade(Dragon, 20, "Capture", "After a fight against a clan, instead of putting the enemy units lost on the Sacrificial Pyre, you may add as many of your units from your reserve to the territory, if you still have figures there.", eagleDragon = true),
        FameUpgrade(Dragon, 50, "Draconic Frenzy", "In a fight against a clan where you have only 1 unit, you inflict 1 more casualty.", eagleDragon = true),
    )

    def of(f : Faction) : $[FameUpgrade] = all.%(_.clan == f)

    // Those a game plays: the New Blood clans' only with FameUpgradesNewBlood
    def in(f : Faction)(implicit game : Game) : $[FameUpgrade] = of(f).%(u => u.newBlood.not || game.options.has(FameUpgradesNewBlood)).%(u => u.eagleDragon.not || game.options.has(FameUpgradesEagleDragon))./(u =>
        (u.name == "Wartime Economy" && game.options.has(WartimeAnyResource)).?(u.copy(text = "On your turn, pay 1 resource (food, wood or lore) for 1 unit in a territory with your Training Camp, as often as you like. Harvest trades are 2 for 1.")).|(u))
}

// The panel's line (tapped: FameUpgradesView)
case class FameUpgradesLabel(f : Faction) extends GameElementary {
    def elem(implicit game : Game) = {
        val l = game.fameUnlocked.%(_.clan == f)
        val sheep = (f == Goat && game.sheep.any).?(" (" ~ game.sheep.num.hl ~ (game.sheep.num == 1).?(" sheep)").|(" sheep)")).|(Empty)
        val tamed = (f == Boar).??(game.tamed)./(c => " (tamed " ~ c.kind.title.styled(styles.creature) ~ ")").|(Empty)
        val boneyard = (f == Eagle).??(game.boneyard)./(a => " (Boneyard in " ~ a.elem ~ ")").|(Empty)
        FameIcon() ~ " " ~ l.any.?(l./(_.name.hl).join(", ")).|("no fame upgrade yet".spn(xstyles.smaller85)) ~ sheep ~ tamed ~ boneyard
    }
}

case class FameUpgradesView(f : Faction)

// Goat's Feasting and Snake's Under Pressure: a turn choice, then the card from hand (and Snake's territory)
case class FeastingAction(self : Faction) extends BaseAction("Your turn")("Feasting".hl ~ " (harvest, once a year)") with Soft
case class FeastingCardAction(self : Faction, card : Card) extends BaseAction("Feasting".hl, "put a card among your played cards")(InHand(self, card)) with ViewObject[Card] with HandChoice { def obj = card }

case class PressureAction(self : Faction) extends BaseAction("Your turn")("Under Pressure".hl ~ " (Scorched Earth, once a year)") with Soft
case class PressureTargetAction(self : Faction, area : AreaRef) extends BaseAction("Under Pressure".hl, "move the", "Scorched Earth".hl, "token to")(area) with Soft with MapTarget { def target = area }
case class PressureCardAction(self : Faction, area : AreaRef, card : Card) extends BaseAction("Under Pressure".hl, "in", area, Comma, "put a card among your played cards")(InHand(self, card)) with ViewObject[Card] with HandChoice { def obj = card }

// Raven's Wartime Economy: 1 food for 1 unit, not an action
case class WartimeAction(self : Faction, area : AreaRef, stage : Int) extends BaseAction("Wartime Economy".hl, "pay", Amount(1.hl, Food.elem), "for 1 unit in")(area) with MapTarget { def target = area }
// With WartimeAnyResource (new games): the territory, then which resource pays
case class WartimeAskAction(self : Faction, area : AreaRef, stage : Int) extends BaseAction("Wartime Economy".hl, "pay 1 resource for 1 unit in")(area) with Soft with MapTarget { def target = area }
case class WartimePayAction(self : Faction, area : AreaRef, r : Resource, stage : Int) extends BaseAction("Wartime Economy".hl, "1 unit in", area, "for")(Amount(1.hl, r.elem))

// Goat's Shepherd: placing a new sheep, killing one, and moving them with a Move card
case class SheepPlaceAction(self : Faction, area : AreaRef) extends BaseAction("Shepherd".hl, "place a sheep in")(area) with MapTarget { def target = area }
case class SheepKillAction(self : Faction, area : AreaRef, stage : Int) extends BaseAction("Shepherd".hl, "kill a sheep for", Amount(2.hl, Food.elem), "in")(area) with MapTarget { def target = area }
case class SheepMovesAction(self : Faction, e : MoveEffect, then : ForcedAction) extends ForcedAction
case class SheepFromAction(self : Faction, from : AreaRef, e : MoveEffect, then : ForcedAction) extends BaseAction("Shepherd".hl, "move a sheep (up to", e.n.hl, ") from")(from) with Soft with MapTarget { def target = from }
case class SheepToAction(self : Faction, from : AreaRef, to : AreaRef, e : MoveEffect, then : ForcedAction) extends BaseAction("Shepherd".hl, "move the sheep from", from, "to")(to) with MapTarget { def target = to }
case class SheepMovesDoneAction(self : Faction, e : MoveEffect, then : ForcedAction) extends BaseAction("Shepherd".hl)("Done moving sheep")

// Eagle's Boneyard and Dragon's Capture, asked after a fight's reports
case class FameAfterFightAction(then : ForcedAction) extends ForcedAction
case class BoneyardAction(self : Faction, area : AreaRef, then : ForcedAction) extends BaseAction("Boneyard".hl)("Put the", "Boneyard".hl, "token in", area) with MapTarget { def target = area }
case class BoneyardSkipAction(self : Faction, area : AreaRef, then : ForcedAction) extends BaseAction("Boneyard".hl)((g : Game) => g.boneyard.any.?("Leave the " ~ "Boneyard".hl ~ " token where it is").|("Don't put the " ~ "Boneyard".hl ~ " token there"))
case class DragonCaptureAction(self : Faction, area : AreaRef, enemy : Faction, n : Int, then : ForcedAction) extends BaseAction("Capture".hl, "instead of the", "Sacrificial Pyre".hl)("Add", n.hl, (n == 1).?("unit").|("units"), "in", area)
case class DragonCapturePyreAction(self : Faction, area : AreaRef, enemy : Faction, k : Int, then : ForcedAction) extends BaseAction("Capture".hl, "instead of the", "Sacrificial Pyre".hl)((g : Game) => (k > 0).?("Put " ~ k.hl ~ (k == 1).?(" unit").|(" units") ~ " of " ~ enemy.elem(g) ~ " on the " ~ "Sacrificial Pyre".hl).|("Add no units (the " ~ "Sacrificial Pyre".hl ~ " is full)"))

// Boar's Taming: the warchief tames a creature in its territory
case class TameAction(self : Faction, c : Creature, stage : Int) extends BaseAction("Taming".hl, "(once a year)")("Tame", c) with ViewObject[Creature] { def obj = c }

// Horse's Ancestral Influence: a warchief removes a small building for its cost back
case class SalvageAction(self : Faction, space : SpaceRef, building : Building, stage : Int) extends BaseAction("Ancestral Influence".hl, "remove a building for", Amount(building.cost.hl, Wood.elem), "in", space.area)(building) with MapTarget { def target = space }

// Squirrel's Kitchen Nightmare: more units for 1 food each after a Recruit
case class KitchenAction(self : Faction, area : AreaRef, placed : $[AreaRef], then : ForcedAction) extends BaseAction("Kitchen Nightmare".hl, "pay", Amount(1.hl, Food.elem), "for 1 more unit in")(area) with MapTarget { def target = area }
case class KitchenDoneAction(self : Faction, placed : $[AreaRef], then : ForcedAction) extends BaseAction("Kitchen Nightmare".hl)("Done")

// Kraken's Spectral Warriors: the unit kept on the Move card comes back
case class SpectralAction(self : Faction, area : AreaRef, e : MoveEffect, then : ForcedAction) extends BaseAction("Spectral Warriors".hl, "the unit kept on the card comes back in")(area) with MapTarget { def target = area }

// Kraken's Howl of the Sea Master: a High Tide token moves into the fight's territory
case class HowlAction(self : Faction, from : AreaRef, to : AreaRef, then : ForcedAction) extends BaseAction("Howl of the Sea Master".hl, "move a", "High Tide".hl, "token to", to, "from")(from) with MapTarget { def target = from }
case class HowlSkipAction(self : Faction, then : ForcedAction) extends BaseAction("Howl of the Sea Master".hl)("Move no", "High Tide".hl, "token")

// Raven's Rangers: one more Explore, anywhere
case class RangersAction(self : Faction, then : ForcedAction) extends BaseAction("Rangers".hl, "(once a year)")((g : Game) => PCExpansion.rangersOn(g).?("Scout once more, anywhere on the map").|("Explore once more, anywhere on the map").txt)
case class RangersSkipAction(self : Faction, then : ForcedAction) extends BaseAction("Rangers".hl, "(once a year)")((g : Game) => PCExpansion.rangersOn(g).?("Don't scout again").|("Don't explore again").txt)


object FameUpgradesExpansion extends Expansion {
    def on(implicit game : Game) = game.has(FameUpgradesModule)

    def has(f : Faction, name : String)(implicit game : Game) : Boolean = on && game.fameUnlocked.exists(u => u.clan == f && u.name == name)

    // Once a year: used this year already
    def used(f : Faction, name : String)(implicit game : Game) : Boolean = game.fameUsed.get(f -> name).has(game.year)

    def use(f : Faction, name : String)(implicit game : Game) { game.fameUsed += (f -> name) -> game.year }

    // The abilities held: those whose fame the clan has now; one drops when the fame falls below it, and comes back with the fame
    // (2026-11-12). Supplies is given only the first time
    def sweep(implicit game : Game) {
        if (on && game.isOver.not) {
            val held = FameUpgrade.all.%(_.ready).%(u => game.states.contains(u.clan)).%(u => u.clan.fame >= u.fame / Debug.fameUpgradeDiv).%(u => u.warchief.not || game.has(Warchiefs)).%(u => u.newBlood.not || game.options.has(FameUpgradesNewBlood)).%(u => u.eagleDragon.not || game.options.has(FameUpgradesEagleDragon))

            game.fameUnlocked.diff(held).foreach { u =>
                game.fameUnlocked = game.fameUnlocked.but(u)
                game.note("fame-upgrade-lost")
                u.clan.log("fell below", Amount(u.fame.hl, FameIcon()), "and lost", u.name.hl)
            }

            held.diff(game.fameUnlocked).foreach { u =>
                val f = u.clan
                game.fameUnlocked :+= u
                game.note("fame-upgrade")

                f.log("reached", Amount(u.fame.hl, FameIcon()), "and unlocked", u.name.hl)

                if (u.name == "Supplies" && game.fameUsed.contains(f -> "Supplies").not) {
                    use(f, "Supplies")
                    f.food += 5
                    f.wood += 3
                    f.lore += 2
                    f.log("collected", Amount(5.hl, Food.elem), Comma, Amount(3.hl, Wood.elem), "and", Amount(2.hl, Lore.elem), "with", "Supplies".hl)
                }
            }

            // Shepherd: a sheep when unlocked and at the start of each year after, one a year (placed at Goat's next turn)
            if (sheepOn(Goat) && game.sheepYear < game.year) {
                game.sheepYear = game.year
                game.sheepDue += 1
                game.note("fame-sheep")
                Goat.log("gained a sheep with", "Shepherd".hl)
            }

            // A sheep is lost where another clan has figures and Goat none
            game.sheep.distinct.foreach { a =>
                val t = game.board.territory(a)
                if (game.figures(t, Goat) == 0 && game.present(t).exists(_ != Goat)) {
                    val n = game.sheep.count(a)
                    game.sheep = game.sheep.but(a)
                    game.note("fame-sheep-lost")
                    Goat.log("lost", n.hl, (n == 1).?("sheep").|("sheep"), "in", a)
                }
            }

            // Taming: the tamed creature runs off when the warchief leaves the map or Boar loses Taming
            game.tamed.foreach { c =>
                if (game.chiefs.contains(Boar).not || has(Boar, "Taming").not) {
                    game.tamed = None
                    game.creatureDiscard :+= c
                    game.note("fame-tamed-lost")
                    Boar.log("lost the tamed", c)
                }
            }
        }
    }

    // GOAT: the sheep that may move with this Move card, and where one can go from a territory with n moves: through and into
    // territories with no other clan
    def sheepOn(f : Faction)(implicit game : Game) : Boolean = f == Goat && has(f, "Shepherd")

    def sheepMovable(implicit game : Game) : $[AreaRef] = game.sheep.diff(game.sheepMoved).distinct

    def sheepTargets(f : Faction, from : AreaRef, n : Int)(implicit game : Game) : $[Territory] = {
        val start = game.board.territory(from)
        def free(t : Territory) = game.present(t).forall(_ == f)
        var seen : $[Territory] = $(start)
        var edge : $[Territory] = $(start)
        1.to(n).foreach { _ =>
            edge = edge./~(t => game.board.adjacent(t).map(_._1)).distinct.%(o => seen.has(o).not).%(o => free(o))
            seen ++= edge
        }
        seen.but(start)
    }

    // BOAR: creatures leave Boar alone where it has figures (Game.robotosIn)
    def tamerIn(t : Territory)(implicit game : Game) : Boolean = on && game.fameUnlocked.exists(_.name == "Taming") && game.present(t).exists(f => has(f, "Taming"))

    def tameable(f : Faction)(implicit game : Game) : $[Creature] =
        (has(f, "Taming") && used(f, "Taming").not && game.tamed.none).??(game.chiefs.get(f)./~(a => game.creaturesIn(game.board.territory(a))).%(_.kind != Hrimgandr))

    // The tamed creature's combat points: with the warchief, except attacking a clan
    def tamedPoints(t : Territory, f : Faction, attacking : Boolean)(implicit game : Game) : $[(Int, Elem)] =
        (f == Boar && game.chiefIn(t, f) && (attacking.not || game.present(t).forall(_ == f))).??(game.tamed./(c => c.kind.value -> ("the tamed " ~ c.kind.title.styled(styles.creature))).$)

    // CARDS: their fame when taken, as nothing is counted at the end (2026-11-12); with Alternative fame gains, which gives a
    // Development card's fame when taken already, only the other cards
    def taken(f : Faction, c : Card)(implicit game : Game) {
        if (on && f != Automa && (c.is[Development] && FameGainsExpansion.on).not) {
            val n = CommonExpansion.cardFame(f, c)
            if (n != 0) {
                f.addFame(n, FameCards)
                f.log((n > 0).?("gained").|("lost"), Amount(n.abs.hl, FameIcon()), "for", c)
            }
        }
    }

    // An Unrest card's 5 fame, lost when it is taken
    def unrest(f : Faction)(implicit game : Game) {
        if (on) {
            f.addFame(-5, FameUnrest)
            f.log("lost", Amount(5.hl, FameIcon()), "for", UnrestCard)
        }
    }

    // COMBAT: Bear's Shield Mastery and Stag's Glory of the Clan (they add up to game.strength)
    def parts(t : Territory, f : Faction, attacking : Boolean)(implicit game : Game) : $[(Int, Elem)] = on.??($(
        has(f, "Shield Mastery").??(1) -> "Shield Mastery".hl,
        has(f, "Glory of the Clan").??(math.min(game.count(t, f) / 2, math.max(0, f.fame) / 20)) -> "Glory of the Clan".hl,
        (has(f, "Warcraft") && game.chiefIn(t, f)).??(1) -> "Warcraft".hl,
        has(f, "Archery Mastery").??(archers(t, f)) -> "Archery Mastery".hl
    ) ++ tamedPoints(t, f, attacking)).filter(_._1 > 0)

    // Lynx's Archery Mastery: its units in the territories next to the fight, those not fighting themselves
    def archers(t : Territory, f : Faction)(implicit game : Game) : Int = {
        val fighting = (game.combats ++ game.creatureFights./(_.area))./(game.board.territory)
        game.board.adjacent(t).map(_._1).distinct.%(o => o != t && fighting.has(o).not)./(o => game.count(o, f)).sum
    }

    // Rat's Overcrowding: every building in a territory Rat controls counts twice (Game.counted)
    def overcrowded(t : Territory)(implicit game : Game) : Boolean = on && game.fameUnlocked.exists(_.name == "Overcrowding") && game.present(t) == $(Rat) && has(Rat, "Overcrowding")

    // Rat's Pain Suppressant: 1 more casualty inflicted for each one suffered
    def pain(f : Faction)(implicit game : Game) : Boolean = has(f, "Pain Suppressant")

    // Ox's Military Pressure: Winter costs 1 less for each Training Camp, food or wood; what Ox is short of is lowered first, then
    // the food, then the wood
    def winter(f : Faction, food : Int, wood : Int)(implicit game : Game) : (Int, Int) = {
        var n = has(f, "Military Pressure").??(game.controlled(f)./~(game.working).count(_ == TrainingCamp))
        var fd = food
        var wd = wood
        def take(short : Boolean) {
            while (n > 0 && wd > 0 && (short.not || wd > f.wood)) { wd -= 1 ; n -= 1 }
            while (n > 0 && fd > 0 && (short.not || fd > f.food)) { fd -= 1 ; n -= 1 }
        }
        take(true)
        if (fd > 0 && n > 0) {
            val k = math.min(n, fd)
            fd -= k
            n -= k
        }
        take(false)
        (fd, wd)
    }

    // Ox's Warcraft: 1 fame for each enemy figure killed in a fight, 1 lore for 2 or more; Kraken's Spectral Warriors: the first unit
    // lost in a fight started with a Move card waits on the card (game.spectral)
    def afterCombat(attacker : Faction, defender : Faction, t : Territory, soldiers : Map[Faction, (Int, Boolean)], attackerLost : Int)(implicit game : Game) {
        if (on) {
            $(attacker -> defender, defender -> attacker).foreach { case (w, l) =>
                if (has(w, "Warcraft") && soldiers.contains(l)) {
                    val (n, chief) = soldiers(l)
                    val kills = math.max(0, n - MilitaryExpansion.soldiers(t, l)) + (chief && game.chiefIn(t, l).not).??(1)
                    warcraft(w, kills)
                }
            }

            spectral(attacker, attackerLost)
        }
    }

    def warcraft(f : Faction, kills : Int)(implicit game : Game) {
        if (kills > 0 && has(f, "Warcraft")) {
            f.addFame(kills, FameFights)
            f.log("gained", Amount(kills.hl, FameIcon()), "for", kills.hl, (kills == 1).?("kill").|("kills"), "with", "Warcraft".hl)
            if (kills >= 2) {
                f.lore += 1
                f.log("collected", Amount(1.hl, Lore.elem), "for the double kill")
            }
            game.note("fame-warcraft")
        }
    }

    def spectral(f : Faction, lost : Int)(implicit game : Game) {
        if (lost > 0 && has(f, "Spectral Warriors") && game.spectral == 0) {
            game.spectral = 1
            game.note("fame-spectral")
            f.log("kept a lost unit on the card with", "Spectral Warriors".hl)
        }
    }

    // A creature fight: Warcraft's kill, Spectral Warriors' unit
    def creatureFight(f : Faction, attacking : Boolean, lost : Int, killed : Boolean)(implicit game : Game) {
        if (on) {
            if (killed)
                warcraft(f, 1)
            if (attacking)
                spectral(f, lost)
        }
    }

    // Horse's Quality of Life: a building's effect when built
    def built(f : Faction, a : AreaRef, b : Building)(implicit game : Game) {
        if (has(f, "Quality of Life")) {
            b match {
                case FoodSilo =>
                    f.food += 1
                    f.log("collected", Amount(1.hl, Food.elem), "with", "Quality of Life".hl)
                case WoodcutterLodge =>
                    f.wood += 1
                    f.log("collected", Amount(1.hl, Wood.elem), "with", "Quality of Life".hl)
                case CarvedStone =>
                    f.lore += 1
                    f.log("collected", Amount(1.hl, Lore.elem), "with", "Quality of Life".hl)
                case TrainingCamp if game.reserve(f) > 0 =>
                    game.addUnits(a, f, 1)
                    f.log("recruited in", a, "with", "Quality of Life".hl)
                case Forge =>
                    game.qolDraws += 1
                case AltarOfKings =>
                    f.addFame(3, FameEffects)
                    f.log("gained", Amount(3.hl, FameIcon()), "with", "Quality of Life".hl)
                case _ =>
            }
            game.note("fame-quality")
        }
    }

    // Horse's Ancestral Influence: the small buildings (not Defense Towers) where its warchief or Brok is, in a territory it controls
    def salvage(f : Faction)(implicit game : Game) : $[(SpaceRef, Building)] =
        has(f, "Ancestral Influence").??((game.chiefs.get(f).$ ++ (f == Horse).??(game.brok.$))./(game.board.territory).distinct.%(t => game.present(t) == $(f))./~(game.buildingsIn).%((_, b) => b.large.not && b != DefenseTower))

    // Squirrel's Kitchen Nightmare: where the extra units may go
    def kitchen(f : Faction)(implicit game : Game) : $[Territory] =
        (has(f, "Kitchen Nightmare") && f.food >= 1 && game.reserve(f) > 0).??(MapExpansion.recruitTargets(f, RecruitNormal, $))

    // Kraken's Howl of the Sea Master: the High Tide tokens it may move into the fight's territory
    def howl(f : Faction, d : |[Faction], a : AreaRef)(implicit game : Game) : $[AreaRef] = {
        val t = game.board.territory(a)
        (f == Kraken || d.has(Kraken)).??(has(Kraken, "Howl of the Sea Master").??(game.tides.%(x => t.areas.contains(x).not)))
    }

    def strength(t : Territory, f : Faction, attacking : Boolean)(implicit game : Game) : Int = parts(t, f, attacking).map(_._1).sum

    // Stag's Valorous Leader: Brand's casualty, and the one more it takes to kill him
    def valorous(f : Faction)(implicit game : Game) : Boolean = f == Stag && has(f, "Valorous Leader")

    def casualties(f : Faction, t : Territory)(implicit game : Game) : Int = (valorous(f) && game.chiefIn(t, f)).??(1)

    // EAGLE: Boneyard, every casualty inflicted on it in the token's territory is ignored
    def boneyard(f : Faction, t : Territory)(implicit game : Game) : Boolean = has(f, "Boneyard") && game.boneyard.exists(a => t.areas.contains(a))

    // A fight Eagle won (against a clan or a creature): the Boneyard token may go there, unless it is there already
    def won(f : Faction, a : AreaRef)(implicit game : Game) {
        val t = game.board.territory(a)
        if (has(f, "Boneyard") && game.boneyard.exists(x => t.areas.contains(x)).not && game.figures(t, f) > 0)
            game.boneyardOffer = |(a)
    }

    // DRAGON: Capture, units from the reserve where it still has figures, instead of the Pyre
    def captures(f : Faction, t : Territory)(implicit game : Game) : Boolean = has(f, "Capture") && game.figures(t, f) > 0 && game.reserve(f) > 0

    // Draconic Frenzy: 1 more casualty inflicted with a single unit in the fight
    def frenzy(f : Faction, t : Territory)(implicit game : Game) : Int = (has(f, "Draconic Frenzy") && game.count(t, f) == 1).??(1)

    // After a fight's reports: Capture and Boneyard, asked only when one is due (so older games' recorded steps are unchanged)
    def after(then : ForcedAction)(implicit game : Game) : ForcedAction = (game.captureDue.any || game.boneyardOffer.any).?(FameAfterFightAction(then)).|(then)

    // HARVEST: Boar's Legacy (1 food, wood and lore for each Altar of Kings) and Stag's Glory of the Clan (1 food for each Food Silo)
    def harvest(f : Faction)(implicit game : Game) : (Int, Int, Int) = {
        if (on.not)
            return (0, 0, 0)

        val here = game.controlled(f)./~(game.working)
        val altars = has(f, "Legacy").??(here.count(_ == AltarOfKings))
        val silos = has(f, "Glory of the Clan").??(here.count(_ == FoodSilo))

        val sheep = sheepOn(f).??(game.sheep.num)

        // Lynx's Spoils of Plenty: 1 food for each small territory (1 or 2 tiles) it controls that gives no food
        val plenty = has(f, "Spoils of Plenty").??(game.controlled(f).%(t => game.board.tiles(t) <= 2).%(t => game.produce(t)._1 == 0).num)

        // Eagle's Foraging: 1 food and 1 wood for each territory with a creature lair (and 1 fame, HarvestAction)
        val dens = foraging(f)

        (altars + silos + sheep + plenty + dens, altars + dens, altars)
    }

    // Eagle's Foraging: the territories with a creature lair it controls
    def foraging(f : Faction)(implicit game : Game) : Int = has(f, "Foraging").??(game.controlled(f).%(EagleExpansion.lair).num)

    // Boar's Legacy: an Altar of Kings for 1 wood less
    def discount(f : Faction, b : Building)(implicit game : Game) : Int = (b == AltarOfKings && has(f, "Legacy")).??(1)

    // Raven's Wartime Economy: harvest trades are 2 for 1
    def tradeRate(f : Faction)(implicit game : Game) : Int = has(f, "Wartime Economy").?(2).|(3)

    // Wolf's Field Rations: at most 1 food for Winter
    def winterFood(f : Faction, food : Int)(implicit game : Game) : Int = has(f, "Field Rations").?(math.min(food, 1)).|(food)

    // Wolf's Spoils of War: the territory won gives what it gives at the Harvest, fame too
    def attackWon(f : Faction, a : AreaRef)(implicit game : Game) {
        if (has(f, "Spoils of War")) {
            val t = game.board.territory(a)
            MapExpansion.collect(f, t, "with " ~ "Spoils of War".hl)
            val fame = game.board.closed(t).??((game.board.tiles(t) >= 3).?(2).|(1)) + 3 * game.working(t).count(_ == AltarOfKings)
            if (fame > 0) {
                f.addFame(fame, FameFights)
                f.log("gained", Amount(fame.hl, FameIcon()), "with", "Spoils of War".hl)
            }
            game.note("fame-spoils")
        }
    }

    // Raven's Rangers: the territories it closed that aren't its own give their resources too
    def closed(f : Faction, l : $[Territory])(implicit game : Game) {
        if (has(f, "Rangers"))
            l.foreach { t =>
                MapExpansion.collect(f, t, "from the closed territory with " ~ "Rangers".hl)
                game.note("fame-rangers-close")
            }
    }

    // The turn's extra choices: Feasting and Under Pressure at the start (they are the turn), Wartime Economy at any point
    def actions(f : Faction, stage : Int)(implicit game : Game) : $[UserAction] = on.??(
        (stage == 0 && f.hand.any && has(f, "Feasting") && used(f, "Feasting").not).$(FeastingAction(f)) ++
        (stage == 0 && f.hand.any && has(f, "Under Pressure") && used(f, "Under Pressure").not && pressureTargets(f).any).$(PressureAction(f)) ++
        (has(f, "Wartime Economy") && wartimeCan(f) && game.reserve(f) > 0).??(game.controlled(f).%(t => game.working(t).has(TrainingCamp))./(t => wartimeAny.?[UserAction](WartimeAskAction(f, t.anchor, stage)).|(WartimeAction(f, t.anchor, stage)))) ++
        sheepOn(f).??(game.sheep.distinct./(a => SheepKillAction(f, a, stage))) ++
        tameable(f)./(c => TameAction(f, c, stage)) ++
        salvage(f)./((s, b) => SalvageAction(f, s, b, stage))
    )

    // Wartime Economy: 1 food, or in games with WartimeAnyResource 1 of any resource the clan trades
    def wartimeAny(implicit game : Game) = game.options.has(WartimeAnyResource)
    def wartimeCan(f : Faction)(implicit game : Game) = wartimeAny.?(Resource.of(f).exists(r => f.has(r) >= 1)).|(f.food >= 1)

    // Under Pressure: enemy territories next to one of Snake's, other than the one the token is on; in PC games with
    // PCScorchedSeen, neutral ones (no clan there) too, and only those Snake sees
    def pressureTargets(f : Faction)(implicit game : Game) : $[Territory] = {
        val own = game.controlled(f)
        val neutral = PCExpansion.scorchedSeen
        game.board.territories.%(t => game.present(t).single.exists(g => game.enemy(f, g)) || (neutral && game.present(t).none)).%(t => PCExpansion.mayScorch(f, t)).%(t => own.exists(o => game.board.adjacent(o).exists(_._1 == t))).%(t => game.scorchedIn(t).not)
    }

    // Raven's Rangers, once a year after an Explore
    def rangers(f : Faction)(implicit game : Game) : Boolean = has(f, "Rangers") && used(f, "Rangers").not && game.pile.any && MapExpansion.explorable(f, true).any

    // Snake's Guerilla Tactics: Signy kills before this fight
    def guerilla(f : Faction, a : AreaRef)(implicit game : Game) : |[Faction] = {
        val t = game.board.territory(a)
        val defender = game.present(t).but(f).headOption
        defender.flatMap { d =>
            val snake = $(f, d).%(g => g == Snake && has(g, "Guerilla Tactics") && game.chiefIn(t, g)).headOption
            snake.map(s => (s == f).?(d).|(f)).filter(e => game.count(t, e) > 0)
        }
    }

    def perform(action : Action, soft : Void)(implicit game : Game) = action @@ {
        // GOAT: Shepherd. New sheep are placed at the start of Goat's turn
        case TurnAction(f, 0) if sheepOn(f) && game.sheepDue > 0 && game.controlled(f).any =>
            Ask(f).each(game.controlled(f))(t => SheepPlaceAction(f, t.anchor))

        case SheepPlaceAction(f, a) =>
            game.sheepDue -= 1
            game.sheep :+= a
            f.log("placed a sheep in", a)
            Then(TurnAction(f, 0))

        case SheepKillAction(f, a, stage) =>
            game.sheep = game.sheep.diff($(a))
            f.food += 2
            game.note("fame-sheep-kill")
            f.log("killed a sheep in", a, "for", Amount(2.hl, Food.elem))
            Then(TurnAction(f, stage))

        // Before a Move card's Move, each sheep may move up to its value (once: the Move then goes on, game.sheepAsked)
        case MoveStartAction(f, e, then) if sheepOn(f) && game.sheepAsked =>
            game.sheepAsked = false
            UnknownContinue

        case MoveStartAction(f, e, then) if sheepOn(f) && e.n > 0 && game.sheep.exists(a => sheepTargets(f, a, e.n).any) =>
            game.sheepMoved = $
            Then(SheepMovesAction(f, e, then))

        case SheepMovesAction(f, e, then) =>
            val l = sheepMovable.%(a => sheepTargets(f, a, e.n).any)
            if (l.none)
                Then(SheepMovesDoneAction(f, e, then))
            else
                Ask(f).each(l)(a => SheepFromAction(f, a, e, then)).add(SheepMovesDoneAction(f, e, then))

        case SheepFromAction(f, from, e, then) =>
            Ask(f).each(sheepTargets(f, from, e.n))(t => SheepToAction(f, from, t.anchor, e, then)).cancel

        case SheepToAction(f, from, to, e, then) =>
            game.sheep = game.sheep.diff($(from)) :+ to
            game.sheepMoved :+= to
            game.note("fame-sheep-move")
            f.log("moved a sheep from", from, "to", to)
            Then(SheepMovesAction(f, e, then))

        case SheepMovesDoneAction(f, e, then) =>
            game.sheepMoved = $
            game.sheepAsked = true
            Then(MoveStartAction(f, e, then))

        // DRAGON: Capture, then EAGLE: Boneyard, after a fight's reports
        case FameAfterFightAction(then) if game.captureDue.any =>
            val (a, g, n, k) = game.captureDue.get
            val m = math.min(n, game.reserve(Dragon))
            if (m > 0)
                Ask(Dragon).add(DragonCaptureAction(Dragon, a, g, m, then)).add(DragonCapturePyreAction(Dragon, a, g, k, then))
            else
                Then(DragonCapturePyreAction(Dragon, a, g, k, then))

        case DragonCaptureAction(f, a, g, n, then) =>
            game.captureDue = None
            game.addUnits(a, f, n)
            game.note("fame-capture")
            f.log("added", n.hl, (n == 1).?("unit").|("units"), "in", a, "for the units of", g, "lost, with", "Capture".hl)
            Then(FameAfterFightAction(then))

        case DragonCapturePyreAction(f, a, g, k, then) =>
            game.captureDue = None
            val n = math.min(k, NewBloodExpansion.room)
            if (n > 0) {
                game.pyre ++= 1.to(n).$./(_ => g)
                f.log("put", n.hl, (n == 1).?("unit").|("units"), "of", g, "on the", "Sacrificial Pyre".hl)
                game.note("pyre-capture")
            }
            Then(FameAfterFightAction(then))

        case FameAfterFightAction(then) if game.boneyardOffer.any =>
            val a = game.boneyardOffer.get
            Ask(Eagle).add(BoneyardAction(Eagle, a, then)).add(BoneyardSkipAction(Eagle, a, then))

        case BoneyardAction(f, a, then) =>
            game.boneyardOffer = None
            game.boneyard = |(a)
            game.note("fame-boneyard-place")
            f.log("put the", "Boneyard".hl, "token in", a)
            Then(FameAfterFightAction(then))

        case BoneyardSkipAction(f, a, then) =>
            game.boneyardOffer = None
            Then(FameAfterFightAction(then))

        case FameAfterFightAction(then) =>
            Then(then)

        // BOAR: Taming
        case TameAction(f, c, stage) =>
            game.creatureLine = game.creatureLine.but(c)
            game.creatureAt -= c
            game.tamed = |(c)
            use(f, "Taming")
            game.note("fame-tame")
            f.log("tamed", c, "with", WarchiefElem(f), "(" ~ "Taming".hl ~ ")")
            Then(TurnAction(f, stage))

        // GOAT: Feasting
        case FeastingAction(f) =>
            Ask(f).each(f.hand.distinct)(c => FeastingCardAction(f, c)).cancel

        case FeastingCardAction(f, c) =>
            f.hand = f.hand.diff($(c))
            f.active :+= c
            use(f, "Feasting")
            game.note("fame-feasting")

            val (food, wood, lore) = Harvest.resources(f)
            f.food += food
            f.wood += wood
            f.lore += lore
            f.log("used", "Feasting".hl, "and collected", Amount(food.hl, Food.elem), Comma, Amount(wood.hl, Wood.elem), "and", Amount(lore.hl, Lore.elem))

            Then(NextTurnAction(f))

        // SNAKE: Under Pressure
        case PressureAction(f) =>
            Ask(f).each(pressureTargets(f))(t => PressureTargetAction(f, t.anchor)).cancel

        case PressureTargetAction(f, a) =>
            Ask(f).each(f.hand.distinct)(c => PressureCardAction(f, a, c)).cancel

        case PressureCardAction(f, a, c) =>
            f.hand = f.hand.diff($(c))
            f.active :+= c
            use(f, "Under Pressure")
            game.note("fame-pressure")

            game.scorched = |(a)
            f.log("used", "Under Pressure".hl, "and moved the", "Scorched Earth".hl, "token to", a)

            MapExpansion.collect(f, game.board.territory(a), "from it")

            Then(NextTurnAction(f))

        // RAVEN: Wartime Economy
        case WartimeAction(f, a, stage) =>
            f.food -= 1
            game.addUnits(a, f, 1)
            game.note("fame-wartime")

            f.log("paid", Amount(1.hl, Food.elem), "for a unit in", a, "with", "Wartime Economy".hl)

            Then(TurnAction(f, stage))

        case WartimeAskAction(f, a, stage) =>
            Ask(f).each(Resource.of(f).%(r => f.has(r) >= 1))(r => WartimePayAction(f, a, r, stage)).cancel

        case WartimePayAction(f, a, r, stage) =>
            f.gain(r, -1)
            game.addUnits(a, f, 1)
            game.note("fame-wartime-" + r.name.toLowerCase)

            f.log("paid", Amount(1.hl, r.elem), "for a unit in", a, "with", "Wartime Economy".hl)

            Then(TurnAction(f, stage))

        // RAVEN: Rangers, once the Explore's tiles are placed
        case ExploreAction(f, _, times, _, _, then) if times <= 0 && rangers(f) =>
            Ask(f).add(RangersAction(f, then)).add(RangersSkipAction(f, then))

        case RangersAction(f, then) =>
            use(f, "Rangers")
            game.note("fame-rangers")

            f.log(PCExpansion.rangersOn.?("scouted once more with").|("explored once more with"), "Rangers".hl)

            Then(ExploreAction(f, 1, 1, false, ExploreEffect(anywhere = true), then))

        case RangersSkipAction(f, then) =>
            use(f, "Rangers")

            Then(then)

        // SNAKE: Guerilla Tactics, once before the fight (and before the Defense Towers of the Tower PC version)
        case FightStartAction(f, a, e, then) if game.guerillaAt.has((a, game.fights)).not && guerilla(f, a).any =>
            val t = game.board.territory(a)
            val victim = guerilla(f, a).get

            game.guerillaAt = |((a, game.fights))
            game.removeUnits(t, victim, 1)
            game.note("fame-guerilla")

            Snake.log("killed a unit of", victim, "in", a, "with", WarchiefElem(Snake), "before the fight", "(" ~ "Guerilla Tactics".hl ~ ")")

            // The attacker lost its last figure: the fight is over before it starts
            if (victim == f && game.figures(t, f) == 0) {
                game.fights += 1
                Snake.log("won the fight in", a, "with", "Guerilla Tactics".hl)
                Then(then)
            }
            else
                Then(FightStartAction(f, a, e, then))

        // HORSE: Ancestral Influence
        case SalvageAction(f, s, b, stage) =>
            game.buildings -= s
            f.wood += b.cost
            game.note("fame-salvage")
            f.log("removed", b, "in", s.area, "and took back", Amount(b.cost.hl, Wood.elem), "with", "Ancestral Influence".hl)
            Then(TurnAction(f, stage))

        // HORSE: Quality of Life, the Forges' cards once the Build is done
        case BuildFinishAction(f, e, then) if game.qolDraws > 0 =>
            val n = game.qolDraws
            game.qolDraws = 0
            f.log("draws", n.hl, (n == 1).?("card").|("cards"), "with", "Quality of Life".hl)
            Then(DrawCardsAction(f, n, BuildFinishAction(f, e, then)))

        // SQUIRREL: Kitchen Nightmare, after the Recruit's units and before its Training Camps
        case TrainingCampsAction(f, placed, then) if game.kitchenAsked =>
            game.kitchenAsked = false
            UnknownContinue

        case TrainingCampsAction(f, placed, then) if kitchen(f).any =>
            Ask(f).each(kitchen(f))(t => KitchenAction(f, t.anchor, placed, then)).add(KitchenDoneAction(f, placed, then))

        case KitchenAction(f, a, placed, then) =>
            f.food -= 1
            game.addUnits(a, f, 1)
            game.note("fame-kitchen")
            f.log("paid", Amount(1.hl, Food.elem), "for a unit in", a, "with", "Kitchen Nightmare".hl)
            Then(TrainingCampsAction(f, placed, then))

        case KitchenDoneAction(f, placed, then) =>
            game.kitchenAsked = true
            Then(TrainingCampsAction(f, placed, then))

        // KRAKEN: Spectral Warriors, once the Move card's fights are over
        case CombatsAction(f, e, then) if game.spectral > 0 && has(f, "Spectral Warriors") && game.combats.%(a => game.present(game.board.territory(a)).num > 1).none && game.creatureFights.%(x => game.creatureLine.has(x.creature) && game.figures(game.board.territory(x.area), f) > 0).none =>
            val l = (game.reserve(f) > 0).??(game.controlled(f))
            if (l.none) {
                game.spectral = 0
                f.log("had nowhere to bring back the unit kept with", "Spectral Warriors".hl)
                Then(CombatsAction(f, e, then))
            }
            else
                Ask(f).each(l)(t => SpectralAction(f, t.anchor, e, then))

        case SpectralAction(f, a, e, then) =>
            game.spectral = 0
            game.addUnits(a, f, 1)
            game.note("fame-spectral-back")
            f.log("brought back a unit in", a, "with", "Spectral Warriors".hl)
            Then(CombatsAction(f, e, then))

        // KRAKEN: Howl of the Sea Master, before each fight (asked once a fight, game.howlAt)
        case FightStartAction(f, a, e, then) if game.howlAt.has((a, game.fights)).not && game.present(game.board.territory(a)).but(f).any && howl(f, game.present(game.board.territory(a)).but(f).headOption, a).any =>
            game.howlAt = |((a, game.fights))
            val next = FightStartAction(f, a, e, then)
            Ask(Kraken).each(howl(f, game.present(game.board.territory(a)).but(f).headOption, a))(x => HowlAction(Kraken, x, a, next)).add(HowlSkipAction(Kraken, next))

        case CreatureCombatAction(f, a, c, e, attacking, then) if game.howlAt.has((a, game.fights)).not && howl(f, None, a).any =>
            game.howlAt = |((a, game.fights))
            val next = CreatureCombatAction(f, a, c, e, attacking, then)
            Ask(Kraken).each(howl(f, None, a))(x => HowlAction(Kraken, x, a, next)).add(HowlSkipAction(Kraken, next))

        case HowlAction(f, from, to, then) =>
            game.tides = game.tides.diff($(from)) :+ to
            game.note("fame-howl")
            f.log("moved a", "High Tide".hl, "token from", from, "to", to, "with", "Howl of the Sea Master".hl)
            Then(then)

        case HowlSkipAction(f, then) =>
            Then(then)

        // SQUIRREL: Stockpiling, after Winter
        case EndOfYearAction if game.harvested && has(Squirrel, "Stockpiling") && used(Squirrel, "Stockpiling").not =>
            use(Squirrel, "Stockpiling")
            val food = math.max(0, Squirrel.food) / 2
            val wood = math.max(0, Squirrel.wood) / 2
            Squirrel.food += food
            Squirrel.wood += wood
            game.note("fame-stockpiling")
            Squirrel.log("collected", Amount(food.hl, Food.elem), "and", Amount(wood.hl, Wood.elem), "with", "Stockpiling".hl)

            Then(EndOfYearAction)

        // BEAR: Hibernation, after Winter
        case EndOfYearAction if game.harvested && has(Bear, "Hibernation") && used(Bear, "Hibernation").not =>
            use(Bear, "Hibernation")
            game.note("fame-hibernation")

            val (food, wood, _) = Harvest.resources(Bear)
            Bear.food += food
            Bear.wood += wood
            Bear.log("collected", Amount(food.hl, Food.elem), "and", Amount(wood.hl, Wood.elem), "again with", "Hibernation".hl)

            Then(EndOfYearAction)

        case _ => UnknownContinue
    }
}

// Boar's Taming, ahead of the modules (Game.computeExpansions): what a creature does when it appears or moves into a territory where
// Boar has figures doesn't touch it, as for the Robotos bot (RobotosExpansion)
object FameCreaturesExpansion extends Expansion {
    def perform(action : Action, soft : Void)(implicit game : Game) = action @@ {
        case CreatureEffectAction(c, then) if game.creatureAt.contains(c) && FameUpgradesExpansion.tamerIn(game.board.territory(game.creatureAt(c))) =>
            log(c, "ignores", Boar, "(" ~ "Taming".hl ~ ")")
            game.note("fame-taming-ignored")
            Then(then)

        case _ => UnknownContinue
    }
}
