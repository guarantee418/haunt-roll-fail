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
import hrf.meta._
import hrf.options._

// THE CLOCKWORK EXPANSIONS (Leder Games; the Law of Rootbotics, July 2023, and its cards in the Leder Card Library): the official bots,
// factions only a bot plays (Meta.botOnly), with their turns played out by the rules, every choice a rule, a priority or a random draw.
//
// The shared rules are here: the priority markers (charts for Autumn, Winter, Lake and Mountain; Gorge uses its layout card's numbers;
// every other map gets a random order at setup, as the Law has no chart for it), the order card, the difficulties and traits (setup options),
// Poor Manual Dexterity (a card a bot would draw or be given is discarded and scores 1; a card taken from a bot is drawn from the deck
// instead), Hates Surprises (no ambush against a bot), crafting (1 VP, no persistent effects), taking hits (tokens before buildings, the
// building picked at random), the Lake Ferry and the Mountain's closed paths (12.1, 12.2), Fully Cooperative play and the Corvid bot
// interactions (bombs and snares). Each bot is in its own file, clockwork-<faction>.scala.
//
// Readings (the Law leaves these open):
// - with one or two humans the four dominance cards are left out of the deck at setup (3.4); bots never take a dominance card
// - a bot's moves follow the usual rule of ruling the origin or the destination; a bot never moves through a snare (12.x interaction card)
// - Expand (Mechanical Marquise) repeats at most five times a turn, so a turn always ends
// - a clearing's suit for an order card: a bird card matches every clearing

trait Clockwork extends Faction {
    def human : Faction
    def difficultyCards : String
    def traitList : $[CWTrait]
    def readings : $[Elem] = $
}

trait CWTrait extends Record with Elementary {
    def name : String
    def text : Elem
    def image : String
    def elem = name.hh
}

trait CWDifficulty extends Record with Elementary {
    def name : String
    def id : String
    def elem = name.hh
}

case object CWEasy extends CWDifficulty { val name = "Easy" ; val id = "easy" }
case object CWDefault extends CWDifficulty { val name = "Default" ; val id = "default" }
case object CWChallenging extends CWDifficulty { val name = "Challenging" ; val id = "challenging" }
case object CWNightmare extends CWDifficulty { val name = "Nightmare" ; val id = "nightmare" }

object CWDifficulty {
    val all = $[CWDifficulty](CWEasy, CWDefault, CWChallenging, CWNightmare)
}

case class CWDifficultyOption(f : Clockwork, d : CWDifficulty) extends GameOption with OneOfGroup with FoldedOption {
    val group = f.title ~ " Difficulty"
    override def oneOf = (f, "difficulty")
    val valueOn = d.name.hh
    override def required(all : $[BaseOption]) = $($(IncludeFaction(f)), $(AdsetBotOption(f)))
    override val explain = Clockwork.difficultyText(f, d)
}

case class CWTraitOption(f : Clockwork, t : CWTrait) extends GameOption with ToggleOption with FoldedOption {
    val group = f.title ~ " Traits"
    val valueOn = t.name.hh
    override def required(all : $[BaseOption]) = $($(IncludeFaction(f)), $(AdsetBotOption(f)))
    override val explain = $(t.name.styled(f).styled(xstyles.bold) ~ SpacedDash ~ t.text)
}

// Advanced Setup's bots (Law of Root A.3, "As a group, you may choose to play with bots"): each picked bot joins the seats, is seated
// at random with them (A.4) and sets up in its turn of the faction setup, but takes no part in the card and faction drafts; a faction
// whose bot plays isn't drawn for the draft (Law of Rootbotics 3.2: the bot replaces it)
case class AdsetBotOption(f : Clockwork) extends GameOption with ToggleOption {
    val group = "Clockwork Bots"
    override def fold = |("root.Clockwork Bots")
    val valueOn = f.elem
    override val explain = $(
        f.elem ~ " plays as a bot, beside the players: seated at random with them, it sets up in its turn and takes no part in the drafts.",
        "Its difficulty and traits are picked below. A game with a bot is unranked."
    )
}

case object FullyCooperative extends GameOption with ToggleOption with FoldedOption {
    val group = "Clockwork"
    val valueOn = "Fully Cooperative".hh
    override val explain = $(
        "Fully Cooperative".hh ~ SpacedDash ~ "the humans win as a team when each of them has " ~ 30.vp ~ " before any bot has " ~ 30.vp ~ " (Law of Rootbotics 3.5).",
        "Bots don't treat bot pieces as enemy pieces when targeting clearings, and don't battle each other. The dominance cards are left out of the deck."
    )
}

// a bot's order card, shown in its panel and the log
case object OrderCard extends Message {
    def elem(implicit game : Game) = "order card".hh
}

case object PoorManualDexterity extends FactionEffect {
    val name = "Poor Manual Dexterity"
}

case object HatesSurprises extends FactionEffect {
    val name = "Hates Surprises"
}

class ClockworkGame {
    // the priority markers: 1 is the highest
    var priority : Map[Clearing, Int] = Map()

    // building slots covered by the Vagabot's Scoundrel
    var covered : $[Clearing] = $
}

trait ClockworkState { self : FactionState =>
    val order = cards("order")

    var expands = 0

    // extra hits in the bot's next battle
    var extraHits = 0

    def bot = faction.asInstanceOf[Clockwork]

    def difficulty = game.options.of[CWDifficultyOption].%(_.f == faction)./(_.d).starting.|(CWDefault)

    def traits = game.options.of[CWTraitOption].%(_.f == faction)./(_.t)

    def hasTrait(t : CWTrait) = traits.has(t)

    def orderCard = order.$.starting

    def orderSuit : |[Suit] = orderCard./(_.suit)

    def escalated = orderSuit.has(Bird)

    // the Riverfolk services bought this turn (Basic Services), by seller
    var bought : $[Trader] = $
}

case class CWPriorityShuffledAction(shuffled : $[Clearing], then : ForcedAction) extends ShuffledAction[Clearing]
case class CWSetupAction(f : Clockwork) extends ForcedAction
case class CWRandomCornerAction(f : Clockwork, random : Clearing) extends RandomAction[Clearing]
case class CWRevealOrderAction(f : Clockwork, then : ForcedAction) extends ForcedAction
case class CWCraftOrderAction(f : Clockwork, then : ForcedAction) extends ForcedAction
case class CWDiscardOrderAction(f : Clockwork, then : ForcedAction) extends ForcedAction
case class CWBattlesAction(f : Clockwork, l : $[Clearing], extra : Int, then : ForcedAction) extends ForcedAction
case class CWHitsShuffledAction(f : Faction, b : Battle, chosen : $[Figure], n : Int, shuffled : $[Figure], then : ForcedAction) extends ShuffledAction[Figure]
case class CWNightmareAction(f : Clockwork, then : ForcedAction) extends ForcedAction
case class CWHandSweepAction(then : ForcedAction) extends ForcedAction

object Clockwork {
    def all = $[Clockwork](CWMC, CWED, CWWA, CWVB, CWLC, CWRF, CWUD, CWCC)

    def difficultyText(f : Clockwork, d : CWDifficulty) : $[Elem] = $(f.title ~ " " ~ d.name.hh ~ SpacedDash ~ (d match {
        case CWDefault => "the rules as written.".txt
        case _ => Clockwork.difficultyRule(f, d)
    }))

    // the difficulty cards' texts, by the bot's difficultyCards key
    val difficultyTexts : Map[(String, CWDifficulty), String] = Map(
        ("marquise", CWEasy) -> "Recruit two warriors during the recruit action.",
        ("marquise", CWChallenging) -> "After recruiting, place two warriors in the highest priority clearing you rule matching the order card.",
        ("marquise", CWNightmare) -> "After recruiting, place two warriors in the highest priority clearing you rule matching the order card. At the end of Evening, score 1 VP.",
        ("eyrie", CWEasy) -> "During setup, place only one Loyal Vizier in the bird column.",
        ("eyrie", CWChallenging) -> "During setup, take out one bird ambush from the deck and place it in the bird column.",
        ("eyrie", CWNightmare) -> "During setup, take out one bird ambush from the deck and place it in the bird column. At the end of Evening, score 1 VP.",
        ("woodland", CWEasy) -> "Organize if there are 4 or more warriors in the clearing.",
        ("woodland", CWChallenging) -> "Organize if there are 2 or more warriors in the clearing.",
        ("woodland", CWNightmare) -> "Organize if there are 2 or more warriors in the clearing. At the end of Evening, score 1 VP.",
        ("vagabond", CWEasy) -> "Refresh one less item during Evening.",
        ("vagabond", CWChallenging) -> "Refresh one more item during Evening.",
        ("vagabond", CWNightmare) -> "Refresh one more item during Evening. At the end of Evening, score 1 VP.",
        ("lizards", CWEasy) -> "When you perform Rituals, reveal only three cards from your Lost Souls.",
        ("lizards", CWChallenging) -> "When you perform Rituals, instead reveal five cards from your Lost Souls.",
        ("lizards", CWNightmare) -> "When you perform Rituals, instead reveal five cards from your Lost Souls. At the end of Evening, score 1 VP.",
        ("riverfolk", CWEasy) -> "Whenever you Build and Garrison, place no warrior at the trade post.",
        ("riverfolk", CWChallenging) -> "Whenever you Build and Garrison, instead place two warriors at the trade post.",
        ("riverfolk", CWNightmare) -> "Whenever you Build and Garrison, instead place two warriors at the trade post. At the end of Evening, score 1 VP.",
        ("duchy", CWEasy) -> "Whenever you Recruit, instead recruit only one warrior, plus one per Mole showing, into the Burrow.",
        ("duchy", CWChallenging) -> "Whenever you Recruit, instead recruit three warriors, plus one per Mole showing, into the Burrow.",
        ("duchy", CWNightmare) -> "Whenever you Recruit, instead recruit three warriors, plus one per Mole showing, into the Burrow. At the end of Evening, score 1 VP.",
        ("corvids", CWEasy) -> "Whenever you Recruit, instead place only one warrior in each of two ordered clearings.",
        ("corvids", CWChallenging) -> "Whenever you Recruit, instead place three warriors in each of two ordered clearings.",
        ("corvids", CWNightmare) -> "Whenever you Recruit, instead place three warriors in each of two ordered clearings. At the end of Evening, score 1 VP.",
    )

    def difficultyRule(f : Clockwork, d : CWDifficulty) : Elem = difficultyTexts.get((f.difficultyCards, d))./(_.txt).|(Empty)

    // the Law of Rootbotics' priority charts (clearing names as on this site's maps)
    def chart(b : Board) : $[Clearing] = b match {
        case AutumnBoard => { import AutumnBoard._ ; $(Hill, Quarry, Weald, Haven, Creek, Mountain, Pond, Meadow, Dune, Beach, Waterfall, Glade) }
        case WinterBoard => { import WinterBoard._ ; $(Mound, Moor, Hedge, Spire, Trench, Pit, Ford, Dale, Rock, Drift, Wade, Bend) }
        case LakeBoard => { import LakeBoard._ ; $(Gulf, Den, Grove, Shade, Yard, Vert, Prairie, Lawn, Alley, Shoal, Bay, Marsh) }
        case MountainBoard => { import MountainBoard._ ; $(Slope, Peak, Crest, Drain, Mine, Ridge, Cliff, Brim, Ledge, Pass, Valley, Ramp) }
        // the layout card's numbers
        case GorgeBoard => { import GorgeBoard._ ; $(Ranch, Mesa, Camp, Chapel, Bluff, Saloon, Lookout, Rapids, Homestead, Forge, Fork, Pueblo) }
        case _ => $
    }

    def suits(c : Clearing)(implicit game : Game) : $[BaseSuit] = game.mapping.get(c).|($)

    def matches(c : Clearing, s : Suit)(implicit game : Game) = s == Bird || suits(c).exists(_ == s)

    def ordered(f : Clockwork)(implicit game : Game) : $[Clearing] = f.orderSuit./(s => clearings.%(matches(_, s))).|($)

    // the Mountain's Pass meets every highest or lowest priority test and wins ties (12.2.2)
    def pass(c : Clearing)(implicit game : Game) = game.board == MountainBoard && c == MountainBoard.Pass

    def prio(c : Clearing)(implicit game : Game) : Int = pass(c).?(0).|(game.clockwork.priority.get(c).|(99))

    def byPriority(l : $[Clearing])(implicit game : Game) = l.sortBy(prio)

    def highest(l : $[Clearing])(implicit game : Game) : |[Clearing] = byPriority(l).starting

    def lowest(l : $[Clearing])(implicit game : Game) : |[Clearing] = l.%(pass).starting || l.sortBy(c => -prio(c)).starting

    // a clearing: the best by the keys, then the highest priority
    def best(l : $[Clearing])(keys : (Clearing => Int)*)(implicit game : Game) : |[Clearing] = byPriority(l).sortBy(c => keys.$./(_(c)))(Ordering.Implicits.seqOrdering[$, Int]).starting

    // a player: the best by the keys, then the setup priority
    def bestFaction(l : $[Faction])(keys : (Faction => Int)*)(implicit game : Game) : |[Faction] = l.sortBy(_.priority).sortBy(e => keys.$./(_(e)))(Ordering.Implicits.seqOrdering[$, Int]).starting

    def coop(implicit game : Game) = game.options.has(FullyCooperative)

    // the players a bot treats as enemies when targeting
    def enemies(f : Faction)(implicit game : Game) : $[Faction] = factions.but(f).%!(f.friends).%!(e => coop && e.is[Clockwork])

    def enemyPieces(f : Faction, c : Clearing)(implicit game : Game) : Int = enemies(f)./(_.at(c).num).sum + hirelings.%!(f.friends)./(_.at(c).num).sum

    def enemyWarriors(f : Faction, c : Clearing)(implicit game : Game) : Int = enemies(f)./(_.at(c).of[Warrior].num).sum

    def enemyBuildings(f : Faction, c : Clearing)(implicit game : Game) : Int = enemies(f)./(_.at(c).of[Building].num).sum

    // the Lake's Ferry links its clearing with the coastal clearings, the Mountain's closed paths are paths (12.1, 12.2)
    def adjacent(c : Clearing)(implicit game : Game) : $[Clearing] = {
        val rubble = game.rubble.toList./~{
            case (a, b) if a == c => $(b)
            case (a, b) if b == c => $(a)
            case _ => $
        }

        val ferry = (game.board == LakeBoard).??(game.ferry.has(c).?(game.riverside).|(game.riverside.has(c).??(game.ferry)))

        (game.connected(c) ++ rubble ++ ferry).distinct.but(c).diff(game.scorched).diff(game.flooded)
    }

    def ferryMove(c : Clearing, d : Clearing)(implicit game : Game) = game.board == LakeBoard && game.ferry.has(c) && game.connected(c).has(d).not

    // a bot's move, logged
    def move(f : Faction, o : Clearing, d : Clearing, l : $[Piece], then : ForcedAction)(implicit game : Game) : Continue =
        Force(MoveListAction(f, f, $[Transport](ferryMove(o, d).?(Ferry).|(Roads)), NoMessage, o, d, l, then))

    def snared(f : Faction, c : Clearing)(implicit game : Game) : |[Mischief] = factions.but(f).of[Mischief].%!(f.friends).%(e => e.at(c).has(Snare) && e.hidden.has(c).not).starting

    // a bot ignores snares when targeting (Corvid bot interactions)
    def placeable(f : Faction, c : Clearing)(implicit game : Game) = snared(f, c).any || f.canPlace(c)

    def removeSnare(f : Faction, c : Clearing)(implicit game : Game) {
        snared(f, c).foreach { e =>
            e.from(c) --> Snare --> e.reserve
            f.log("set off", Snare.of(e), "in", c, "and removed it")
        }
    }

    // places what it can, returns how many were placed
    def place(f : Faction, p : Piece, n : Int, c : Clearing)(implicit game : Game) : Int = {
        if (n <= 0)
            return 0

        if (snared(f, c).any) {
            removeSnare(f, c)
            return 0
        }

        if (f.canPlace(c).not)
            return 0

        val k = min(n, f.pooled(p))

        if (k > 0) {
            k.times(p).foreach(p => f.reserve --> p --> c)

            f.log("placed", k.times(p.of(f)).comma, "in", c)
        }

        k
    }

    def rules(f : Faction, c : Clearing)(implicit game : Game) = f.rules(c)

    def canMove(f : Faction, o : Clearing, d : Clearing)(implicit game : Game) = adjacent(o).has(d) && (f.rules(o) || f.rules(d)) && f.canMoveFrom(o)

    // a battle a bot may start there against that player
    def canBattle(f : Faction, c : Clearing, e : Faction)(implicit game : Game) =
        f.at(c).of[Attacking].any && e.present(c) && f.validAttackTarget(c)(e) && f.canAttackList(c).has(e) && (coop.not || f.is[Clockwork].not || e.is[Clockwork].not)

    // the defender: most pieces there, then most VP, then setup priority
    def defender(f : Faction, c : Clearing, keys : (Faction => Int)*)(implicit game : Game) : |[Faction] = {
        val l = (factions ++ hirelings).but(f).%(e => canBattle(f, c, e))
        bestFaction(l)((keys.$ ++ $[Faction => Int](e => -e.at(c).num, e => -e.vp)) : _*)
    }

    // removed by hits: tokens first, then buildings at random (1.2.1)
    def hitOrder(f : Faction, c : Clearing)(implicit game : Game) = f.from(c).$.%(x => x.piece.is[Token] || x.piece.is[Building])

    // hits needed to remove one of the bot's buildings (the Mechanical Marquise's Fortified)
    def buildingHits(f : Faction, b : Battle)(implicit game : Game) : Int = f match {
        case f : MechanicalMarquise if f.hasTrait(Fortified) && b.attacker != f => 2
        case _ => 1
    }

    def craftable(f : Clockwork, d : DeckCard)(implicit game : Game) = d match {
        case d : CraftItemCard => game.uncrafted.has(d.item)
        case _ => false
    }
}

object ClockworkExpansion extends Expansion {
    def active(factions : $[Faction], options : $[Meta.O]) = factions.of[Clockwork].any

    def perform(action : Action, soft : Void)(implicit game : Game) = action match {
        // SETUP
        case CreatePlayerAction(f : Clockwork) if game.clockwork.priority.none =>
            val chart = Clockwork.chart(board).%(game.board.clearings.has)

            if (chart.num == board.clearings.num) {
                game.clockwork.priority = chart.indexed./((c, i) => c -> (i + 1)).toMap
                CreatePlayerAction(f)
            }
            else
                Shuffle[Clearing](board.clearings, CWPriorityShuffledAction(_, CreatePlayerAction(f)))

        case CWPriorityShuffledAction(l, then) =>
            game.clockwork.priority = l.indexed./((c, i) => c -> (i + 1)).toMap

            log("Priority markers were placed at random, as the map has no chart")

            then

        case FactionInitAction(f : Clockwork) =>
            game.factions :+= f

            if (game.clockwork.priority.any && game.factions.of[Clockwork].num == 1)
                log("Priority", Clockwork.byPriority(board.clearings)./(c => c.elem ~ " " ~ Clockwork.prio(c).hl).comma)

            f.log("is a bot,", f.difficulty.elem, f.traits.any.?(", traits " ~ f.traits./(_.elem).comma))

            FactionSetupAction(f)

        // the dominance cards are left out with one or two humans, or in Fully Cooperative play
        case SetupDoneAction if factions.%!(_.is[Clockwork]).num <= 2 || Clockwork.coop =>
            val d = deck.$.of[Dominance]

            if (d.any) {
                deck --> d --> game.outOfGameCards

                log("The dominance cards were set aside, as bots play")
            }

            UnknownContinue

        // POOR MANUAL DEXTERITY
        case DrawCardsAction(f : Clockwork, n, m, then) =>
            if (n > 0)
                f.oscore(n)("instead of drawing")

            then

        case StealCardAction(f, e : Clockwork, then) =>
            DrawCardsAction(f, 1, NoMessage, AddCardsAction(f, then))

        case MassStealCardAction(f, (e : Clockwork) :: l, then) =>
            DrawCardsAction(f, 1, NoMessage, AddCardsAction(f, MassStealCardAction(f, l, then)))

        case HandLimitAction(f : Clockwork, n, then) =>
            then

        case a : TopLevelAction if factions.of[Clockwork].%!(_.is[RiverfolkRobots]).exists(_.hand.any) =>
            CWHandSweepAction(a)

        case CWHandSweepAction(then) =>
            factions.of[Clockwork].%!(_.is[RiverfolkRobots]).%(_.hand.any).foreach { f =>
                val n = f.hand.num
                f.hand --> discard.quiet
                f.oscore(n)("for", (n > 1).?("cards").|("a card"), "given")
            }

            then

        // HATES SURPRISES
        case BattleAskAmbushAction(b, then) if b.attacker.is[Clockwork] =>
            then

        // bots never ambush (the Riverfolk Robots' Market is not a hand to play from)
        case BattleAskAmbushAction(b, then) if b.defender.is[Clockwork] =>
            then

        // a bot defender enlists an Arbiter when it can't roll 3 hits, has fewer than the attacker's pieces and more VP than the Arbiter
        case BattleDefenderPreRollAction(b) if b.defender.is[Clockwork] =>
            val f = b.defender
            val max = f.as[Hero]./(_.swords).|(f.at(b.clearing).of[Warrior].num)

            val arbiter = factions.but(b.attacker).but(b.defender).but(b.ally).but(b.arbiter).of[Hero].%(_.has(Protector)).%(_.at(b.clearing).any).%(_.arbiterHits > 0)
                .%(a => max < 3 && max < b.attacker.at(b.clearing).num && f.vp > a.vp)

            arbiter.starting./(a => Force(BattleEnlistArbiterAction(f, b, a)) : Continue).|(Then(BattleAttackerPreRollAction(b)))

        // TAKING HITS: warriors, then tokens, then buildings at random (1.2.1)
        case BattleAssignHitsAction(f : Clockwork, b, n, s, then) if (n > 0 || s > 0) && f.is[Hero].not =>
            val c = b.clearing
            val warriors = f.from(c).$.%(_.piece.is[Warrior]).%(x => BonePatrolExpansion.hittable(x.piece))
            val w = warriors.take(n)
            val rest = n - w.num + s
            val tokens = f.from(c).$.%(_.piece.is[Token])
            val t = tokens.take(rest)
            val buildings = f.from(c).$.%(_.piece.is[Building])
            val k = (rest - t.num) / Clockwork.buildingHits(f, b)

            if (k > 0 && buildings.any)
                Shuffle[Figure](buildings, l => CWHitsShuffledAction(f, b, w ++ t, k, l, then))
            else
                BattleDealHitsAction(f, b, w ++ t, then)

        case CWHitsShuffledAction(f, b, chosen, k, l, then) =>
            BattleDealHitsAction(f, b, chosen ++ l.take(k), then)

        // EXTRA HITS (the Electric Eyrie's longest column)
        case BattleBonusAction(b, f : Clockwork, o, fs, os, fr, or, fh, oh, fe, oe) if f.extraHits > 0 =>
            val n = f.extraHits

            f.extraHits = 0

            f.log("dealt", (n > 1).?(n.hlb ~ " extra hits").|("an extra " ~ 1.hit))

            BattleBonusAction(b, f, o, fs, os, fr, or, fh, oh, fe + n, oe)

        // THE LAKE'S FERRY: a point instead of a card
        case FerryAction(f : Clockwork, from, to, then) =>
            f.used :+= Ferry

            game.ferry :-= from
            game.ferry :+= to

            f.oscore(1)("taking the", Ferry)

            then

        // ORDER CARD
        case CWRevealOrderAction(f, then) =>
            if (deck.none && pile.any)
                Shuffle[DeckCard](pile, ShufflePileAction(_, CWRevealOrderAction(f, then)))
            else
            if (deck.none) {
                f.log("had no", OrderCard, "to draw")
                then
            }
            else {
                val d = deck.get.take(1)

                // a Frog card (Homeland's Lilypad Diaspora) is no order: it goes to the Pond and another is drawn
                if (d.exists(_.suit == Frog)) {
                    deck --> d --> discard.quiet

                    f.log("drew", d.single.get, "and set it aside")

                    CWRevealOrderAction(f, then)
                }
                else {
                    deck --> d --> f.order

                    f.log("revealed", d.single.get, "as its", OrderCard)

                    then
                }
            }

        case CWCraftOrderAction(f, then) =>
            f.orderCard.collect { case d : CraftItemCard if game.uncrafted.has(d.item) => d } match {
                case Some(d) =>
                    game.uncrafted :-= d.item

                    f match {
                        case h : Hero => h.inv :+= d.item.pristine
                        case _ => f.forTrade +:= d.item.pristine
                    }

                    f.nscore(1)("crafting", d.item)(f, "crafted", d.item, d, ForVP)

                    AnotherPlayerCraftsItemAction(f, then)

                case None =>
                    then
            }

        case CWDiscardOrderAction(f, then) =>
            f.order --> discard.quiet

            then

        case CWNightmareAction(f, then) =>
            if (f.difficulty == CWNightmare)
                f.oscore(1)("on", CWNightmare.elem)

            then

        // battles in order, each against the defender found then; extra hits for the bot
        case CWBattlesAction(f, Nil, _, then) =>
            then

        case CWBattlesAction(f, c :: l, extra, then) =>
            Clockwork.defender(f, c) match {
                case Some(e) =>
                    BattleStartAction(f, f, f, NoMessage, c, e, None, CWBattlesAction(f, l, extra, then))
                case None =>
                    CWBattlesAction(f, l, extra, then)
            }

        // EVENING: bots draw no cards
        case NightStartAction(f : Clockwork) =>
            EveningAfterHandLimitAction(f)

        case EveningDrawAction(f : Clockwork, n) =>
            EveningAfterHandLimitAction(f)

        // the Riverfolk's services aren't bought by bots yet
        case BirdsongNAction(n, f : Clockwork) if n >= 20 && n <= 26 =>
            Next

        case _ => UnknownContinue
    }
}
