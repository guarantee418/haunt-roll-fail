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

import hrf.meta._
import hrf.options._
import hrf.elem._

case class UnknownOption(o : String) extends GameOption {
    val group = "Unknown"
    val valueOn = "Unknown Option " ~ o
}

trait ObsoleteOption extends GameOption {
    val group = "Obsolete".hh
    val valueOn = this.toString.hh
}

trait OldIncorrectBehaviour extends GameOption with ToggleOption {
    val group = "Old Incorrect Behaviour"
}

case object LeadersAndLorePreset1 extends ObsoleteOption
case object LeadersAndLorePreset2 extends ObsoleteOption
case object LeadersAndLorePreset3 extends ObsoleteOption
case object LeadersAndLorePreset4 extends ObsoleteOption
case object LeadersAndLorePreset5 extends ObsoleteOption
case object LeadersAndLorePreset6 extends ObsoleteOption

// Rules fixes, hidden, in every new game (Meta.mandatoryFor), so older games replay as they were played.
trait RulesFix extends GameOption with ToggleOption {
    val group = "Rules Fixes".hh
    val valueOn = this.toString.hh
}

// A Tax Riots, Starport Strikes or Sweeping Protests revealed in the opening market (Second Court Deck) ended with a resource
// adjustment, which marked every player as set up (FactionState.adjust), so nobody placed their starting pieces and the game went
// on to the first chapter (2026-12-08, Gate against Keeper: Lost Vaults then put a Vault in every system). With it, a Vox revealed
// before the players are set up asks for no adjustment (RevealVoxAction in game-reach-court.scala).
case object SetupAfterVoxReveal extends RulesFix

case object HostTest extends GameOption with ToggleOption {
    val group = "Host Test".hh
    val valueOn = "Host Test".hh
}

case object DebugInterface extends GameOption with ToggleOption {
    val group = "Development".hh
    val valueOn = "Debug Interface".hh
}

trait SetupOption extends GameOption with ToggleOption {
    val group = "Setup".hh
}

trait SetupCardOption extends GameOption with OneOfGroup {
    val group = "Setup Card".hh
    val count = $(2, 3, 4, 5)
}

// Random (2026-12-08, the owner's ask): offered for every player count, and replaced when the game is created by a card drawn among
// those for its players (Meta.startOptions; the Discord LFG server draws it the same way, good-game/Lfg.scala), so a game only ever
// has the drawn card, and an LFG post can change its player count without changing the card
case object RandomSetupCard extends SetupCardOption {
    val valueOn = "Random".hh
    override val explain = $[Elem]("A setup card for the number of players is drawn at random when the game starts.".txt)
}

// the two-player setup cards (2026-12-06): Homelands and Mix Up 2 as hrf.im names them, Frontiers and Mix Up 1 read off the cards
// (Board2Frontiers ... in game-base.scala)
case object Setup2PFrontiers extends SetupCardOption {
    val valueOn = "Frontiers".hh
    override val count = $(2)
}

case object Setup2PMixUp1 extends SetupCardOption {
    val valueOn = "Mix Up 1".hh
    override val count = $(2)
}

case object Setup2PHomelands extends SetupCardOption {
    val valueOn = "Homelands".hh
    override val count = $(2)
}

case object Setup2PMixUp2 extends SetupCardOption {
    val valueOn = "Mix Up 2".hh
    override val count = $(2)
}

case object Setup3PMixUp extends SetupCardOption {
    val valueOn = "Mix Up".hh
    override val count = $(3)
}

case object Setup3PFrontiers extends SetupCardOption {
    val valueOn = "Frontiers".hh
    override val count = $(3)
}

case object Setup3PCoreConflict extends SetupCardOption {
    val valueOn = "Core Conflict".hh
    override val count = $(3)
}

case object Setup3PHomelands extends SetupCardOption {
    val valueOn = "Homelands".hh
    override val count = $(3)
}

case object Setup4PMixUp1 extends SetupCardOption {
    val valueOn = "Mix Up 1".hh
    override val count = $(4)
}

case object Setup4PMixUp2 extends SetupCardOption {
    val valueOn = "Mix Up 2".hh
    override val count = $(4)
}

case object Setup4PFrontiers extends SetupCardOption {
    val valueOn = "Frontiers".hh
    override val count = $(4)
}

case object Setup4PMixUp3 extends SetupCardOption {
    val valueOn = "Mix Up 3".hh
    override val count = $(4)
}

case object Setup5PMixUp1 extends SetupCardOption {
    val valueOn = "Mix Up 1".hh
    override val count = $(5)
}

case object Setup5PMixUp2 extends SetupCardOption {
    val valueOn = "Mix Up 2".hh
    override val count = $(5)
}

case object Setup5PFrontiers extends SetupCardOption {
    val valueOn = "Frontiers".hh
    override val count = $(5)
}

case object Setup5PExtension extends SetupCardOption {
    val valueOn = "Extension".hh
    override val count = $(5)
}

case object Setup5PEmpires extends SetupCardOption {
    val valueOn = "Empires".hh
    override val count = $(5)
}

case object RandomPlayerOrder extends SetupOption {
    val valueOn = "Random Seating Order".hh
}

case object RandomizePlanetResources extends SetupOption {
    val valueOn = "Randomize Planet Resources".hh
}

case object RandomizeStartingSystems extends SetupOption {
    val valueOn = "Randomize Starting Systems".hh
    override def blocked(all : $[BaseOption]) = all.of[CampaignOption]./($(_))
}


trait LeadersAndLoreOption extends GameOption with ToggleOption with ImportantOption {
    val group = "Leaders and Lore".hh
    override def blocked(all : $[BaseOption]) : $[$[BaseOption]]  = all.of[CampaignOption]./($(_))
}

case object LeadersAndLore extends LeadersAndLoreOption {
    val valueOn = "Leaders and Lore".hh
}


case object DoubleLore extends LeadersAndLoreOption {
    val valueOn = "Double Lore".hh

    override def blocked(all : $[BaseOption]) = super.blocked(all) ++ $($(TripleLore), $(QuadLore), $(PentaLore))
    override def required(all : $[BaseOption]) = $($(LeadersAndLore))
}

case object TripleLore extends LeadersAndLoreOption {
    val valueOn = "Triple Lore".hh

    override def blocked(all : $[BaseOption]) = super.blocked(all) ++ $($(DoubleLore), $(QuadLore), $(PentaLore))
    override def required(all : $[BaseOption]) = $($(LeadersAndLore))
}

case object QuadLore extends LeadersAndLoreOption {
    val valueOn = "Quad Lore".hh

    override def blocked(all : $[BaseOption]) = super.blocked(all) ++ $($(DoubleLore), $(TripleLore), $(PentaLore))
    override def required(all : $[BaseOption]) = $($(LeadersAndLore))
}

case object PentaLore extends LeadersAndLoreOption {
    val valueOn = "Penta Lore".hh

    override def blocked(all : $[BaseOption]) = super.blocked(all) ++ $($(DoubleLore), $(TripleLore), $(QuadLore))
    override def required(all : $[BaseOption]) = $($(LeadersAndLore))
}


trait ReachOption extends GameOption with ToggleOption with ImportantOption {
    val group = "Beyond the Reach".hh
    override def blocked(all : $[BaseOption]) : $[$[BaseOption]] = all.of[CampaignOption]./($(_))
}

case object ReachCourtDeck extends ReachOption {
    val valueOn = "Second Court Deck".hh
    override val explain = $[Elem]("The Court is Beyond the Reach's deck in place of the base game's. A Reach Politics card shuffles in a set from the other deck: from the base game's with this on, from this one with it off.".txt)
}

case object ReachLeaders extends ReachOption {
    val valueOn = "Reach Leaders".hh
    override def required(all : $[BaseOption]) = $($(LeadersAndLore))
}

case object LostVaultsSetup extends ReachOption {
    val valueOn = "Lost Vaults Setup".hh
    override def blocked(all : $[BaseOption]) = super.blocked(all) ++ $($(LeadersAndLore))
}

// Each Politics card scraps cards from the Court deck played and shuffles in a set from "the other Court deck" (the printed cards), so
// it goes with either deck: the second deck's set with the base Court, the base game's with Second Court Deck (Politics.otherDeck).
// The setup says so (explain, groupInfo), and so does an LFG post (LfgSetup.arcsCourtLine); 2026-12-08, Garrett asked whether the two
// choices clash
trait ReachPoliticsOption extends GameOption with OneOfGroup with ImportantOption with Effect {
    val group = "Reach Politics".hh
    override def blocked(all : $[BaseOption]) : $[$[BaseOption]] = all.of[CampaignOption]./($(_))
    // the set it brings in from the other Court deck, and how many Court cards it scraps first
    def brings : String = ""
    def scraps : Int = 5
    override val explain : $[Elem] = (brings != "").$("Scraps " ~ scraps.hlb ~ " random Court cards, then shuffles in the " ~ brings.hh ~ " cards of the other Court deck: the second deck's, or the base game's with " ~ "Second Court Deck".hh ~ ".")
}

case object NoReachPolitics extends ReachPoliticsOption { val valueOn = "None".hh }
case object RandomReachPolitics extends ReachPoliticsOption { val valueOn = "Random".hh }
case object ChaoticPolitics extends ReachPoliticsOption { val valueOn = "Chaotic".hh ; override def brings = "6 Vox" ; override def scraps = 6 }
case object CorruptPolitics extends ReachPoliticsOption { val valueOn = "Corrupt".hh ; override def brings = "5 Relic" }
case object CordialPolitics extends ReachPoliticsOption { val valueOn = "Cordial".hh ; override def brings = "5 Psionic" }
case object BloodyPolitics extends ReachPoliticsOption { val valueOn = "Bloody".hh ; override def brings = "5 Weapon" }
case object PragmaticPolitics extends ReachPoliticsOption { val valueOn = "Pragmatic".hh ; override def brings = "5 Material" }
case object ConnivingPolitics extends ReachPoliticsOption { val valueOn = "Conniving".hh ; override def brings = "5 Fuel" }

trait ReachFeatureOption extends GameOption with OneOfGroup with ImportantOption with Effect {
    val group = "Reach Feature".hh
    override def blocked(all : $[BaseOption]) : $[$[BaseOption]] = all.of[CampaignOption]./($(_))
}

case object NoReachFeature extends ReachFeatureOption { val valueOn = "None".hh }
case object RandomReachFeature extends ReachFeatureOption { val valueOn = "Random".hh }
case object TheCurrent extends ReachFeatureOption { val valueOn = "The Current".hh }
case object LostVaultsFeature extends ReachFeatureOption { val valueOn = "Lost Vaults".hh }
case object PsionicStorm extends ReachFeatureOption { val valueOn = "Psionic Storm".hh }
case object TheVoid extends ReachFeatureOption { val valueOn = "The Void".hh }


trait CampaignOption extends GameOption

trait CampaignModeOption extends CampaignOption with ImportantOption with OneOfGroup {
    val group = "Campaign Mode".hh
    override def blocked(all : $[BaseOption]) = all.of[LeadersAndLoreOption]./($(_))
}

// The whole campaign: three acts, an Intermission after the first two, as the rulebook plays it
case object FullCampaign extends CampaignModeOption {
    val valueOn = "Full Campaign".hlb

    override val explain = $(
        ("Three acts, with an " ~ "Intermission".styled(styles.title)(styles.intermission) ~ " after the first two.").& ~ " " ~
        ("A player who completed their fate may keep it or take a new one; a player who failed draws two new fates.").&
    )
}

case object NoFate extends CampaignModeOption {
    val valueOn = "No Fate".hlb

    override val explain = $(
        ("During " ~ "Intermission".styled(styles.title)(styles.intermission) ~ " players always draw and select among two new fates,").& ~ " " ~ ("regardless of whether they succeeded or failed their current fate.").&
    )
}

// No longer offered (2026-12-07, the owner's ask): MetaBR.hiddenOptions, so the games made with it still load and end after Act I
case object Act1Only extends CampaignModeOption {
    val valueOn = "Act I Only".hlb

    override val explain = $(
        ("The first act alone, scored at its end.").&
    )
}


// The "New Campaign" kit's updated core cards (2026): new titles, Imperial Council, Govern the Imperial Reach and
// Guild Envoys Convene edicts, and starting Vox cards. Games with neither option play the original cards.
trait CampaignCardsOption extends CampaignOption with ImportantOption with OneOfGroup {
    val group = "Campaign Cards".hh
    override def blocked(all : $[BaseOption]) = all.of[LeadersAndLoreOption]./($(_))
}

case object UpdatedCampaignCards extends CampaignCardsOption {
    val valueOn = "Updated".hlb

    override val explain = $(
        ("The updated core cards of the " ~ "New Campaign".hh ~ " kit: " ~ "Regent Probate".hh ~ " and " ~ "Senior Regent".hh ~ " titles, the new " ~ "Imperial Council".hh ~ ", " ~ "Govern the Imperial Reach".hh ~ " and " ~ "Guild Envoys Convene".hh ~ " edicts, and new starting " ~ "Vox".hh ~ " cards.").&
    )
}

case object OriginalCampaignCards extends CampaignCardsOption {
    val valueOn = "Original".hlb

    override val explain = $(
        ("The cards of the first printing.").&
    )
}


trait CampaignSetupOption extends CampaignOption with ImportantOption {
    val group = "Manual Setup".hh
    override def blocked(all : $[BaseOption]) = all.of[LeadersAndLoreOption]./($(_))
}

case object SetupActTwo extends CampaignSetupOption with ToggleOption {
    val valueOn = "Continue from Act II".hlb
}


trait StarportsOption extends hrf.Setting with OneOfGroup {
    val group = "Starports Shape"
}

case object StarStarports extends StarportsOption {
    val valueOn = "Star".hlb
}

case object TriangleStarports extends StarportsOption {
    val valueOn = "Triangle".hlb
}


trait ShipsSizeOption extends hrf.Setting with OneOfGroup {
    val group = "Ships Size"
}

case object StandardShipsSize extends ShipsSizeOption {
    val valueOn = "Standard".hlb
}

case object SmallShipsSize extends ShipsSizeOption {
    val valueOn = "Small".hlb
}

case object SmallerShipsSize extends ShipsSizeOption {
    val valueOn = "Smaller".hlb
}

case object SmallestShipsSize extends ShipsSizeOption {
    val valueOn = "Smallest".hlb
}


// Ships stacked like Root's warriors, and systems tinted by their ruler like Northgard's territories (2026-12-06, asked for)
trait ShipStackOption extends hrf.Setting with OneOfGroup {
    val group = "Ships"
}

case object StackedShips extends ShipStackOption {
    val valueOn = "Stacked".hlb ~ " (One Ship With a Count)".hl
}

case object SeparateShips extends ShipStackOption {
    val valueOn = "Separate".hlb ~ " (Every Ship)".hl
}

// How a Move picks who goes (asked for on Discord, 2026-12-06): a counter for each kind of figure, as Northgard does, or the old list
// of every combination. Only what the player's screen shows; the recorded move is the same.
trait MovementOption extends hrf.Setting with OneOfGroup {
    val group = "Movement"
}

case object MoveCounterSetting extends MovementOption {
    val valueOn = "Counter".hlb ~ " (− and + for Each Kind, Then Confirm)".hl
}

case object MoveClassic extends MovementOption {
    val valueOn = "Classic".hlb ~ " (a Button for Every Combination)".hl
}

trait SystemControlOption extends hrf.Setting with OneOfGroup {
    val group = "System Control"
}

case object ShowSystemControl extends SystemControlOption {
    val valueOn = "Tinted".hlb ~ " (Each System in Its Ruler's Color)".hl
}

case object HideSystemControl extends SystemControlOption {
    val valueOn = "Off".hlb
}

// Local games with more than one human player: a "Pass to <color>" screen hides the action pane (hand and choices) whenever another
// player on the device is asked, until that player taps it (ask in arcs/ui.scala), as Root's and Northgard's (2026-12-08)
trait PassScreenOption extends hrf.Setting with OneOfGroup {
    val group = "Pass and Play"
}

case object ShowPassScreen extends PassScreenOption {
    val valueOn = "Pass Screen".hlb ~ " (Local Games: Hand Hidden Until the Next Player Taps)".hl
}

case object NoPassScreen extends PassScreenOption {
    val valueOn = "Off".hlb
}

// Hovering a card that can be chosen shows it large (CardPreview in arcs/ui.scala; a mouse, or a finger held on it), or not; as Northgard's
trait CardPreviewOption extends hrf.Setting with OneOfGroup {
    val group = "Card Preview"
}

case object ShowCardPreview extends CardPreviewOption {
    val valueOn = "On Hover".hlb ~ " (Cards You Can Choose)".hl
}

case object NoCardPreview extends CardPreviewOption {
    val valueOn = "Off".hlb
}


trait FactionPanesOption extends hrf.Setting with OneOfGroup {
    val group = "Player Panes"
}

case object AutoFactionPanes extends FactionPanesOption {
    val valueOn = "Auto".hlb
}

case object VerticalFactionPanes extends FactionPanesOption {
    val valueOn = "Vertical".hlb
}

case object HorizontalFactionPanes extends FactionPanesOption {
    val valueOn = "Horizontal".hlb
}


trait LogPaneOption extends hrf.Setting with OneOfGroup {
    val group = "Log Pane"
}

case object AutoLogPane extends LogPaneOption {
    val valueOn = "Auto".hlb
}

case object ExpandedLogPane extends LogPaneOption {
    val valueOn = "Expanded".hlb
}


trait EndOfTurnOption extends hrf.Setting with OneOfGroup {
    val group = "End of Turn"
}

case object AutoEndOfTurn extends EndOfTurnOption {
    val valueOn = "Auto".hlb
}

case object ConfirmEndOfTurn extends EndOfTurnOption {
    val valueOn = "Confirm".hlb
}


trait EndOfRoundOption extends hrf.Setting with OneOfGroup {
    val group = "End of Round"
}

case object AutoEndOfRound extends EndOfRoundOption {
    val valueOn = "Auto".hlb
}

case object ConfirmEndOfRound extends EndOfRoundOption {
    val valueOn = "Confirm".hlb
}


trait DiceRollsOption extends hrf.Setting with OneOfGroup {
    val group = "Dice Rolls"
}

case object AutoDiceRolls extends DiceRollsOption {
    val valueOn = "Auto".hlb
}

case object ConfirmDiceRolls extends DiceRollsOption {
    val valueOn = "Confirm".hlb
}


trait SortCardsOption extends hrf.Setting with OneOfGroup {
    val group = "Sort Cards"
}

case object UnsortedCards extends SortCardsOption {
    val valueOn = "Unsorted".hlb
}

case object SortBySuitCards extends SortCardsOption {
    val valueOn = "Sort by Suit".hlb
}

case object SortByValueCards extends SortCardsOption {
    val valueOn = "Sort by Value".hlb
}


object Meta extends CommonMeta {
    lazy val options =
        $(LeadersAndLore, DoubleLore, TripleLore, QuadLore, PentaLore) ++
        $(ReachCourtDeck, ReachLeaders, LostVaultsSetup) ++
        $(NoReachPolitics, RandomReachPolitics, ChaoticPolitics, CorruptPolitics, CordialPolitics, BloodyPolitics, PragmaticPolitics, ConnivingPolitics) ++
        $(NoReachFeature, RandomReachFeature, TheCurrent, LostVaultsFeature, PsionicStorm, TheVoid) ++
        $(RandomSetupCard) ++
        $(Setup2PHomelands, Setup2PMixUp1, Setup2PMixUp2, Setup2PFrontiers) ++
        $(Setup3PMixUp, Setup3PFrontiers, Setup3PHomelands, Setup3PCoreConflict) ++
        $(Setup4PMixUp1, Setup4PMixUp2, Setup4PMixUp3, Setup4PFrontiers) ++
        $(Setup5PMixUp1, Setup5PMixUp2, Setup5PFrontiers, Setup5PExtension, Setup5PEmpires) ++
        $(RandomPlayerOrder, RandomizePlanetResources, RandomizeStartingSystems) ++
        RankingOption.all ++
        hiddenOptions

    // a random setup card (a Mix Up card for the player count until 2026-12-08) and a random player order, and ranked (offered only
    // online, online.scala); the Discord LFG games (good-game/Lfg.scala, /arcs; 2026-12-05) start from these
    override def defaultsFor(n : Int, l : $[F]) : $[O] = $(RandomSetupCard, RandomPlayerOrder, RankedGame)

    // every new game gets the rules fixes; older games keep playing as they were; and the Tutorial's practice game (tutorial.scala)
    override def hiddenOptions : $[O] = $(SetupAfterVoxReveal, TutorialOption)
    override def mandatoryFor(n : Int, l : $[F]) : $[O] = $(SetupAfterVoxReveal)

    // the cards Random draws from, those printed for the player count
    def setupCards(n : Int) : $[SetupCardOption] = options.of[SetupCardOption].but(RandomSetupCard).%(_.count.has(n))

    override def startOptions(options : $[O], players : Int) : $[O] =
        options.has(RandomSetupCard).?(options./{
            case RandomSetupCard => setupCards(players).shuffle.head
            case o => o
        }).|(options)

    override def lfgPlayers = $(2, 3, 4, 5)

    // The Base Game menu's "Tutorial" (tutorial.scala; 2026-12-14): lessons on the rules and on the site, then a practice game as Red
    // against the White and Blue Easy bots
    override def tutorialAbout = Tutorial.about
    override def tutorialLessons = Tutorial.lessons
    override def tutorialGame = |((Tutorial.seating, Tutorial.bots, Tutorial.options))
    override def menuImages = super.menuImages ++ Tutorial.menuImages
    override def lfgOptions : $[O] = $(RandomPlayerOrder, RankedGame)

    // the Reach Politics heading's ?: the cards go with either Court deck
    override def groupInfo(o : O) = o match {
        case _ : ReachPoliticsOption => $[Elem](
            "Each Reach Politics card scraps random cards from the Court deck played and shuffles in a set of cards from the other Court deck.".txt,
            "With the base game's Court, the set comes from Beyond the Reach's second deck; with ".txt ~ "Second Court Deck".hh ~ " on, from the base game's.".txt,
            "So every Politics card goes with either deck, as printed.".txt)
        case _ => $
    }

    override def validateFactionSeatingOptions(factions : $[Faction], options : $[O]) = None ||
        (options.of[SetupCardOption].none).?(ErrorResult("Select a Setup Card")) |
        validateFactionCombination(factions)

    override def optionsFor(n : Int, l : $[F]) = options.%!(_.as[SetupCardOption].?(_.count.has(l.num).not))

    override val quickOptions = Map(
        LeadersAndLore -> 0.50,
        DoubleLore -> 0.10,
        TripleLore -> 0.03,
        Setup2PHomelands -> 0.20,
        Setup2PMixUp1 -> 0.20,
        Setup2PMixUp2 -> 0.20,
        Setup2PFrontiers -> 0.20,
        Setup3PMixUp -> 0.20,
        Setup3PFrontiers -> 0.20,
        Setup3PHomelands -> 0.20,
        Setup3PCoreConflict -> 0.20,
        Setup4PMixUp1 -> 0.20,
        Setup4PMixUp2 -> 0.20,
        Setup4PMixUp3 -> 0.20,
        Setup4PFrontiers -> 0.20,
        Setup5PMixUp1 -> 0.20,
        Setup5PMixUp2 -> 0.20,
        Setup5PFrontiers -> 0.20,
        Setup5PExtension -> 0.20,
        Setup5PEmpires -> 0.20,
        RandomPlayerOrder -> 1,
    )
}

object MetaBR extends CommonMeta {
    def development = hrf.HRF.version.startsWith("test")

    override val name = "arcs-br"
    override val label = "Arcs: The Blighted Reach"
    override val path = Meta.path

    // FullCampaign or NoFate; Act1Only (once the only mode outside test builds) is hidden since 2026-12-07, kept for the games made with it
    override def hiddenOptions : $[O] = $(Act1Only)

    // a setup saved in a browser with Act I Only gets the full campaign
    override def completeSaved(n : Int, l : $[F], options : $[O]) : $[O] =
        options.has(Act1Only).?(options.but(Act1Only).%!(_.is[CampaignModeOption]) :+ FullCampaign).|(options)

    override lazy val options =
        $(FullCampaign, Act1Only, NoFate) ++
        $(UpdatedCampaignCards, OriginalCampaignCards) ++
        development.$(SetupActTwo) ++
        $(RandomPlayerOrder, RandomizePlanetResources) ++
        RankingOption.all ++
        development.$(DebugInterface)

    override def defaultsFor(n : Int, l : $[F]) = $(FullCampaign, UpdatedCampaignCards, RandomPlayerOrder, RankedGame)

    // the Discord LFG campaign games (/arcs mode:Campaign, good-game/Lfg.scala; 2026-12-05): 3 or 4 players
    override def lfgPlayers = $(3, 4)
    override def lfgOptions : $[O] = $(RandomPlayerOrder, RankedGame)

    override val quickOptions = Map(
        FullCampaign -> 1,
        UpdatedCampaignCards -> 1,
        RandomPlayerOrder -> 1,
    )

    override def validateFactionSeatingOptions(factions : $[Faction], options : $[O]) = None ||
        options.of[CampaignModeOption].none.?(ErrorResult("Select a campaign mode")) ||
        (factions.num < 3).?(ErrorResult("Minimum three factions in the campaign")) ||
        (factions.num > 4).?(ErrorResult("Max four factions in the campaign")) |
        validateFactionCombination(factions)

    override def extLinks : $[(Elem, String)] = $(
        ("Rulebook".hl -> "https://cdn.shopify.com/s/files/1/0106/0162/7706/files/Arcs_Campaign_Rulebook_for_web.pdf"),
        ("Arcs Fates".hl -> "https://cmckenz87.github.io/ArcsFates/"),
    ) ++ super.extLinks
}

trait CommonMeta extends MetaGame {
    val gaming = arcs.gaming

    type F = Faction

    def tagF = implicitly

    val name = "arcs"
    val label = "Arcs"

    // override val recommendedVersion = |("0.8.139")

    val factions = $(Red, Yellow, Blue, White, Pink)

    // two players since 2026-12-06 (the base game; the campaign is still 3 or 4, MetaBR)
    val minPlayers = 2

    override val gradualFactions : Boolean = true

    val quickMin = 3
    val quickMax = 5

    def randomGameName() = {
        val n = $(
            "Space",
            "Politics",
            "Betrayal",
            "Explosion",
            "Conquest",
            "Warp",
            "Renegade",
            "Sway",
            "Diplomacy",
            "Conflict",
            "Expanse",
            "Treachery",
            "Intrigue",
            "Liberation",
            "Revolution",
            "Secret",
            "Insurgency",
            "Catastrophe",
            "Collision",
            "Struggle",
            "Zero Gravity",
            "Wormhole",
            "Negotiation",
            "Control",
            "Force",
            "Galaxy",
            "Singularity",
            "Raid",
            "Power",
            "Glory",
            "Pivot",
            "Prosperity",
            "Incident",
            "Crisis",
            "Violence",
            "Provocation",
            "Unity",
            "Exploration",
            "Extermination",
            "Expansion",
            "Excuse",
            "Example",
            "Fight",
            "Coercion",
            "Fiasco",
            "Corruption",
            "Bribery",
            "Arbitrage",
        ).shuffle
        val c = $("for", "against", "versus", "through", "and", "of", "in", "as", "by", "to", "from", "via", "out of").shuffle
        n.head + " " + c.head + " " + n.last
    }

    def validateFactionCombination(factions : $[Faction]) = None ||
        (factions.num < 2).?(ErrorResult("Minimum two factions")) ||
        (factions.num > 5).?(ErrorResult("Max five factions")) |
        InfoResult("Arcs")

    def validateFactionSeatingOptions(factions : $[Faction], options : $[O]) = validateFactionCombination(factions)

    def factionName(f : Faction) = f.name
    def factionElem(f : Faction) = f.name.styled(f)

    // Rankings, turn ping reasons and the Agitator's jests (online.scala; 2026-12-05): one ladder for the base game and the campaign,
    // each player a side, the Power the score; the games list shows each player's color
    override def ranking = |("arcs")
    override def rankingSides(g : G, winners : $[Any]) = Online.rankSides(g, winners)
    override def rankingSeat(g : G, f : F) = Online.rankSeat(g, f)
    override def rankingFan(g : G) = Online.rankFan(g)
    // in My Online Games each player is their leader (base game) or fate (campaign), a round portrait in a ring of their color, and
    // their pawn until they have one (2026-12-11, asked for): "ring:arcs-<color>:overview-<card>", drawn by overviewIcons in hrf.scala
    // (.hrf-ring-* in index.html); the portraits are cut from the cards by arcs/tools/overview-portraits.py
    val overviewPortraits : $[String] = (1 to 26).toList.map(i => "leader%02d".format(i)) ++ (1 to 24).toList.map(i => "fate%02d".format(i)) ++ $("fate-co")
    def portrait(g : G, f : F) : |[String] = {
        implicit val game = g
        g.states.contains(f).??(f.fates.lastOption./(_.id).$ ++ f.leader./(_.id).$).%(overviewPortraits.has).starting
    }
    override def overview(g : G) = g.seating./~(f => portrait(g, f)./(i => "ring:arcs-" + f.style + ":overview-" + i).orElse(glyph(f)))
    override def turnReason(g : G, f : Any, actions : $[Any]) : String = f match {
        case f : Faction => TurnReasons.of(g, f, actions)
        case _ => ""
    }
    override def jests(g : G) = Jests.report(g, f => turnSeat(g, f))

    override def glyph(g : G) : |[String] = g.current./(_.style + "-glyph")
    override def glyph(f : F) : |[String] = |(f.style + "-glyph")
    override def glyph(g : G, f : F) : |[String] = glyph(f).%!(_ => g.highlightFaction.has(f) && hrf.HRF.uptime() / 1000 % 2 == 1)

    def createGame(factions : $[Faction], options : $[O]) = new Game(factions, options)

    def getBots(f : Faction) = $("Easy"/*, "Normal"*/)

    def getBot(f : Faction, b : String) = (f, b) match {
        case (f, "Easy") => new BotNew(f, true)
        case (f, "Normal") => new BotEOC(f, e => new BotNew(e, false))
        case (f, _) => new BotOld(f)
    }

    def defaultBot(f : Faction) = "Easy"

    def writeFaction(f : Faction) = f.short
    def parseFaction(s : String) : |[Faction] = factions.%(_.short == s).single

    def writeOption(o : O) = Serialize.write(o)
    def parseOption(s : String) = $(options.find(o => writeOption(o) == s) || options.find(o => o.toString == s) | (UnknownOption(s)))

    def parseAction(s : String) : Action = Serialize.parseAction(s)
    def writeAction(a : Action) : String = Serialize.write(a)

    val start = StartAction(gaming.version)

    override def bodyFont = Some("neue-kabel")
    override def titleFont = Some("fm-bolyar-pro-900")

    override def settingsList = super.settingsList ++
        $(StarStarports, TriangleStarports) ++
        $(AutoEndOfTurn, ConfirmEndOfTurn) ++
        $(AutoEndOfRound, ConfirmEndOfRound) ++
        $(AutoDiceRolls, ConfirmDiceRolls) ++
        $(StandardShipsSize, SmallShipsSize, SmallerShipsSize, SmallestShipsSize) ++
        $(StackedShips, SeparateShips) ++
        $(MoveCounterSetting, MoveClassic) ++
        $(ShowSystemControl, HideSystemControl) ++
        $(ShowCardPreview, NoCardPreview) ++
        $(ShowPassScreen, NoPassScreen) ++
        $(UnsortedCards, SortBySuitCards, SortByValueCards) ++
        $(AutoFactionPanes, HorizontalFactionPanes, VerticalFactionPanes) ++
        $(AutoLogPane, ExpandedLogPane)

    override def settingsDefaults = super.settingsDefaults ++ $(StarStarports, AutoEndOfTurn, ConfirmEndOfRound, AutoDiceRolls, StandardShipsSize, StackedShips, MoveCounterSetting, ShowSystemControl, ShowCardPreview, ShowPassScreen, UnsortedCards, AutoFactionPanes, AutoLogPane)

    override def tips = super.tips ++ $(
        "You can change Starport token shape in the settings.",
        "A ship is in the system where the center of its base is positioned.",
        "You can enable End-of-Turn confirmation in the settings.",
    )

    val easterEgg =
        if (random() < 0.121)
            "map-out-3-betrayal"
        else
        if (random() < 0.012)
            "map-out-3-catan"
        else
            "map-out-3"

    val assets =
    ConditionalAssetsList((factions : $[F], options : $[O]) => true)(
        ImageAsset("map-no-slots") ::
        ImageAsset("map-regions").makeLossless ::
        ImageAsset("map-regions-select").makeLossless ::

        ImageAsset("map-broken-gate-1-arrow").makeLossless ::
        ImageAsset("map-broken-gate-2-arrow").makeLossless ::
        ImageAsset("map-broken-gate-3-arrow").makeLossless ::
        ImageAsset("map-broken-gate-4-arrow").makeLossless ::
        ImageAsset("map-broken-gate-5-arrow").makeLossless ::
        ImageAsset("map-broken-gate-6-arrow").makeLossless ::

        ImageAsset("map-broken-gate-1-crescent").makeLossless ::
        ImageAsset("map-broken-gate-2-crescent").makeLossless ::
        ImageAsset("map-broken-gate-3-crescent").makeLossless ::
        ImageAsset("map-broken-gate-4-crescent").makeLossless ::
        ImageAsset("map-broken-gate-5-crescent").makeLossless ::
        ImageAsset("map-broken-gate-6-crescent").makeLossless ::

        ImageAsset("map-broken-gate-1-hex").makeLossless ::
        ImageAsset("map-broken-gate-2-hex").makeLossless ::
        ImageAsset("map-broken-gate-3-hex").makeLossless ::
        ImageAsset("map-broken-gate-4-hex").makeLossless ::
        ImageAsset("map-broken-gate-5-hex").makeLossless ::
        ImageAsset("map-broken-gate-6-hex").makeLossless ::


        ImageAsset("map-twisted-passage").makeLossless ::

        ImageAsset("map-out-1") ::
        ImageAsset("map-out-2") ::
        ImageAsset("map-out-3", easterEgg) ::
        ImageAsset("map-out-4") ::
        ImageAsset("map-out-5") ::
        ImageAsset("map-out-6") ::

        ImageAsset("map-ambitions-3") ::
        ImageAsset("map-ambitions-4") ::

        ImageAsset("flagship-panel").scaled(46) ::
        ImageAsset("flagship-overlay").scaled(46) ::

        ImageAsset("chapter-1").scaled(50) ::
        ImageAsset("chapter-2").scaled(50) ::
        ImageAsset("chapter-3").scaled(50) ::
        ImageAsset("chapter-4").scaled(50) ::
        ImageAsset("chapter-5").scaled(50) ::

        ImageAsset("act-1").scaled(50) ::
        ImageAsset("act-2").scaled(50) ::
        ImageAsset("act-3").scaled(50) ::

        ImageAsset("grand-ambitions-4").scaled(50) ::
        ImageAsset("grand-ambitions-3").scaled(50) ::
        ImageAsset("grand-ambitions-1").scaled(50) ::
        ImageAsset("grand-ambitions-2").scaled(50) ::

        ImageAsset("goal-27").scaled(50) ::
        ImageAsset("goal-30").scaled(50) ::
        ImageAsset("goal-33").scaled(50) ::

        ImageAsset("ambitions").scaled(50) ::
        ImageAsset("ambition-blightkin").scaled(50) ::
        ImageAsset("ambition-edenguard").scaled(50) ::
        ImageAsset("ambition-edenguard-reach").scaled(50) ::
        ImageAsset("ambition-edenguard-box") ::
        ImageAsset("resources").scaled(50) ::
        ImageAsset("edicts").scaled(50) ::
        ImageAsset("laws").scaled(50) ::
    $) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "icon")(
        ImageAsset("material").scaled(40) ::
        ImageAsset("fuel").scaled(40) ::
        ImageAsset("weapon").scaled(40) ::
        ImageAsset("relic").scaled(40) ::
        ImageAsset("psionic").scaled(40) ::

        ImageAsset("nothingness").scaled(40) ::
        ImageAsset("discard-resource").scaled(40) ::

        ImageAsset("material-outrage").scaled(40) ::
        ImageAsset("fuel-outrage").scaled(40) ::
        ImageAsset("weapon-outrage").scaled(40) ::
        ImageAsset("relic-outrage").scaled(40) ::
        ImageAsset("psionic-outrage").scaled(40) ::

        ImageAsset("golem-sleep").scaled(47) ::
        ImageAsset("golem-warrior").scaled(47) ::
        ImageAsset("golem-protector").scaled(47) ::
        ImageAsset("golem-seeker").scaled(47) ::
        ImageAsset("golem-harvester").scaled(47) ::

        ImageAsset("objective") ::

        ImageAsset("keys-1").scaled(12.5) ::
        ImageAsset("keys-2").scaled(12.5) ::
        ImageAsset("keys-2-golem").scaled(12.5) ::
        ImageAsset("keys-2-hoard").scaled(12.5) ::
        ImageAsset("keys-2-empathy").scaled(12.5) ::
        ImageAsset("keys-2-arsenal").scaled(12.5) ::
        ImageAsset("keys-3").scaled(12.5) ::
        ImageAsset("keys-4").scaled(12.5) ::
        ImageAsset("keys-x").scaled(12.5) ::
        ImageAsset("half-keys-1").scaled(12.5) ::
        ImageAsset("half-keys-2").scaled(12.5) ::
        ImageAsset("half-keys-3").scaled(12.5) ::
        ImageAsset("half-keys-4").scaled(12.5) ::
        ImageAsset("card-back-small") ::
        ImageAsset("card-back-small-faithful") ::
        ImageAsset("card-back-5") ::
        ImageAsset("b-glyph") ::
        ImageAsset("r-glyph") ::
        ImageAsset("w-glyph") ::
        ImageAsset("y-glyph") ::
        ImageAsset("p-glyph") ::

        ImageAsset("raid-key") ::

        ImageAsset("agent-background") ::

        ImageAsset("assault-die-1") ::
        ImageAsset("assault-die-2") ::
        ImageAsset("assault-die-3") ::
        ImageAsset("assault-die-4") ::
        ImageAsset("assault-die-5") ::
        ImageAsset("assault-die-6") ::
        ImageAsset("assault-die") ::
        ImageAsset("raid-die-1") ::
        ImageAsset("raid-die-2") ::
        ImageAsset("raid-die-3") ::
        ImageAsset("raid-die-4") ::
        ImageAsset("raid-die-5") ::
        ImageAsset("raid-die-6") ::
        ImageAsset("raid-die") ::
        ImageAsset("skirmish-die-1") ::
        ImageAsset("skirmish-die-2") ::
        ImageAsset("skirmish-die-3") ::
        ImageAsset("skirmish-die-4") ::
        ImageAsset("skirmish-die-5") ::
        ImageAsset("skirmish-die-6") ::
        ImageAsset("skirmish-die") ::

        ImageAsset("feudal-court-1") ::
        ImageAsset("feudal-court-2") ::
        ImageAsset("feudal-court-3") ::
        ImageAsset("feudal-court-4") ::
        ImageAsset("feudal-court-5") ::
        ImageAsset("feudal-court-6") ::
    $) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "action")(
        ImageAsset("card-back") ::

        ImageAsset("mandate-r") ::
        ImageAsset("mandate-y") ::
        ImageAsset("mandate-b") ::
        ImageAsset("mandate-w") ::
        ImageAsset("mandate-p") ::

        ImageAsset("event") ::
        ImageAsset("event-number") ::

        ImageAsset("administration-1") ::
        ImageAsset("administration-2") ::
        ImageAsset("administration-3") ::
        ImageAsset("administration-4") ::
        ImageAsset("administration-5") ::
        ImageAsset("administration-6") ::
        ImageAsset("administration-7") ::
        ImageAsset("administration-8") ::
        ImageAsset("aggression-1") ::
        ImageAsset("aggression-2") ::
        ImageAsset("aggression-3") ::
        ImageAsset("aggression-4") ::
        ImageAsset("aggression-5") ::
        ImageAsset("aggression-6") ::
        ImageAsset("aggression-7") ::
        ImageAsset("aggression-8") ::
        ImageAsset("construction-1") ::
        ImageAsset("construction-2") ::
        ImageAsset("construction-3") ::
        ImageAsset("construction-4") ::
        ImageAsset("construction-5") ::
        ImageAsset("construction-6") ::
        ImageAsset("construction-7") ::
        ImageAsset("construction-8") ::
        ImageAsset("mobilization-1") ::
        ImageAsset("mobilization-2") ::
        ImageAsset("mobilization-3") ::
        ImageAsset("mobilization-4") ::
        ImageAsset("mobilization-5") ::
        ImageAsset("mobilization-6") ::
        ImageAsset("mobilization-7") ::
        ImageAsset("mobilization-8") ::

        ImageAsset("administration-number-1") ::
        ImageAsset("administration-number-2") ::
        ImageAsset("administration-number-3") ::
        ImageAsset("administration-number-4") ::
        ImageAsset("administration-number-5") ::
        ImageAsset("administration-number-6") ::
        ImageAsset("administration-number-7") ::
        ImageAsset("administration-pips-1") ::
        ImageAsset("administration-pips-2") ::
        ImageAsset("administration-pips-3") ::
        ImageAsset("administration-pips-4") ::
        ImageAsset("administration-pips-copy") ::
        ImageAsset("administration-pips-pivot") ::
        ImageAsset("administration-plaque-new") ::

        ImageAsset("aggression-number-1") ::
        ImageAsset("aggression-number-2") ::
        ImageAsset("aggression-number-3") ::
        ImageAsset("aggression-number-4") ::
        ImageAsset("aggression-number-5") ::
        ImageAsset("aggression-number-6") ::
        ImageAsset("aggression-number-7") ::
        ImageAsset("aggression-pips-1") ::
        ImageAsset("aggression-pips-2") ::
        ImageAsset("aggression-pips-3") ::
        ImageAsset("aggression-pips-copy") ::
        ImageAsset("aggression-pips-pivot") ::
        ImageAsset("aggression-plaque-new") ::

        ImageAsset("construction-number-1") ::
        ImageAsset("construction-number-2") ::
        ImageAsset("construction-number-3") ::
        ImageAsset("construction-number-4") ::
        ImageAsset("construction-number-5") ::
        ImageAsset("construction-number-6") ::
        ImageAsset("construction-number-7") ::
        ImageAsset("construction-pips-1") ::
        ImageAsset("construction-pips-2") ::
        ImageAsset("construction-pips-3") ::
        ImageAsset("construction-pips-4") ::
        ImageAsset("construction-pips-copy") ::
        ImageAsset("construction-pips-pivot") ::
        ImageAsset("construction-plaque-new") ::

        ImageAsset("mobilization-number-1") ::
        ImageAsset("mobilization-number-2") ::
        ImageAsset("mobilization-number-3") ::
        ImageAsset("mobilization-number-4") ::
        ImageAsset("mobilization-number-5") ::
        ImageAsset("mobilization-number-6") ::
        ImageAsset("mobilization-number-7") ::
        ImageAsset("mobilization-pips-1") ::
        ImageAsset("mobilization-pips-2") ::
        ImageAsset("mobilization-pips-3") ::
        ImageAsset("mobilization-pips-4") ::
        ImageAsset("mobilization-pips-copy") ::
        ImageAsset("mobilization-pips-pivot") ::
        ImageAsset("mobilization-plaque-new") ::

        ImageAsset("zeal-number-1") ::
        ImageAsset("zeal-number-2") ::
        ImageAsset("zeal-number-3") ::
        ImageAsset("zeal-number-4") ::
        ImageAsset("zeal-number-5") ::
        ImageAsset("zeal-number-6") ::
        ImageAsset("zeal-number-7") ::
        ImageAsset("zeal-number-8") ::
        ImageAsset("zeal-number-9") ::
        ImageAsset("zeal-pips-1") ::
        ImageAsset("zeal-pips-2") ::
        ImageAsset("zeal-pips-3") ::
        ImageAsset("zeal-pips-4") ::
        ImageAsset("zeal-pips-copy") ::
        ImageAsset("zeal-pips-pivot") ::
        ImageAsset("zeal-plaque-new") ::

        ImageAsset("wisdom-number-1") ::
        ImageAsset("wisdom-number-2") ::
        ImageAsset("wisdom-number-3") ::
        ImageAsset("wisdom-number-4") ::
        ImageAsset("wisdom-number-5") ::
        ImageAsset("wisdom-number-6") ::
        ImageAsset("wisdom-number-7") ::
        ImageAsset("wisdom-number-8") ::
        ImageAsset("wisdom-number-9") ::
        ImageAsset("wisdom-pips-1") ::
        ImageAsset("wisdom-pips-2") ::
        ImageAsset("wisdom-pips-3") ::
        ImageAsset("wisdom-pips-4") ::
        ImageAsset("wisdom-pips-copy") ::
        ImageAsset("wisdom-pips-pivot") ::
        ImageAsset("wisdom-plaque-new") ::

        ImageAsset("zeroed") ::
        ImageAsset("hidden") ::
        ImageAsset("hidden-faithful") ::
    $) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "court")(
        ImageAsset("bc01") ::
        ImageAsset("bc02") ::
        ImageAsset("bc03") ::
        ImageAsset("bc04") ::
        ImageAsset("bc05") ::
        ImageAsset("bc06") ::
        ImageAsset("bc07") ::
        ImageAsset("bc08") ::
        ImageAsset("bc09") ::
        ImageAsset("bc10") ::
        ImageAsset("bc11") ::
        ImageAsset("bc12") ::
        ImageAsset("bc13") ::
        ImageAsset("bc14") ::
        ImageAsset("bc15") ::
        ImageAsset("bc16") ::
        ImageAsset("bc17") ::
        ImageAsset("bc18") ::
        ImageAsset("bc19") ::
        ImageAsset("lv01") ::
        ImageAsset("lv02") ::
        ImageAsset("lv03") ::
        ImageAsset("lv04") ::
        ImageAsset("lv05") ::
        ImageAsset("lv06") ::
        ImageAsset("lv07") ::
        ImageAsset("lv08") ::
        ImageAsset("lv09") ::
        ImageAsset("lv10") ::
        ImageAsset("lv11") ::
        ImageAsset("lv12") ::
        ImageAsset("lv13") ::
        ImageAsset("lv14") ::
        ImageAsset("lv15") ::
        ImageAsset("lv16") ::
        ImageAsset("lv17") ::
        ImageAsset("lv18") ::
        ImageAsset("lv19") ::
        ImageAsset("lv20") ::
        ImageAsset("lv21") ::
        ImageAsset("lv22") ::
        ImageAsset("lv23") ::
        ImageAsset("lv24") ::
        ImageAsset("lv25") ::
        ImageAsset("lv26") ::
        ImageAsset("lv27") ::
        ImageAsset("lv28") ::
        ImageAsset("lv29") ::
        ImageAsset("lv30") ::
        ImageAsset("lv31") ::
        ImageAsset("lv-back") ::
        ImageAsset("bc20") ::
        ImageAsset("bc21") ::
        ImageAsset("bc22") ::
        ImageAsset("bc23") ::
        ImageAsset("bc24") ::
        ImageAsset("bc25") ::
        ImageAsset("bc26") ::
        ImageAsset("bc27") ::
        ImageAsset("bc28") ::
        ImageAsset("bc29") ::
        ImageAsset("bc30") ::
        ImageAsset("bc31") ::
        ImageAsset("cc01") ::
        ImageAsset("cc02") ::
        ImageAsset("cc03") ::
        ImageAsset("cc04") ::
        ImageAsset("cc05") ::
        ImageAsset("cc06") ::
        ImageAsset("cc07") ::
        ImageAsset("cc08") ::
        ImageAsset("cc09") ::
        ImageAsset("cc10") ::
        ImageAsset("cc11") ::
        ImageAsset("cc12") ::
        ImageAsset("cc13") ::
        ImageAsset("cc14") ::
        ImageAsset("cc15") ::
        ImageAsset("ucc01") ::
        ImageAsset("ucc02") ::
        ImageAsset("ucc03") ::
        ImageAsset("ucc04") ::
        ImageAsset("ucc05") ::
    $) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "setup")(
        ImageAsset("setup-2p-01") ::
        ImageAsset("setup-2p-02") ::
        ImageAsset("setup-2p-03") ::
        ImageAsset("setup-2p-04") ::
        ImageAsset("setup-3p-01") ::
        ImageAsset("setup-3p-02") ::
        ImageAsset("setup-3p-03") ::
        ImageAsset("setup-3p-04") ::
        ImageAsset("setup-4p-01") ::
        ImageAsset("setup-4p-02") ::
        ImageAsset("setup-4p-03") ::
        ImageAsset("setup-4p-04") ::
        ImageAsset("setup-5p-01") ::
        ImageAsset("setup-5p-02") ::
        ImageAsset("setup-5p-03") ::
        ImageAsset("setup-5p-04") ::
        ImageAsset("setup-5p-05") ::
    $) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "leader")(
        ImageAsset("leader01") ::
        ImageAsset("leader02") ::
        ImageAsset("leader03") ::
        ImageAsset("leader04") ::
        ImageAsset("leader05") ::
        ImageAsset("leader06") ::
        ImageAsset("leader07") ::
        ImageAsset("leader08") ::
        ImageAsset("leader09") ::
        ImageAsset("leader10") ::
        ImageAsset("leader11") ::
        ImageAsset("leader12") ::
        ImageAsset("leader13") ::
        ImageAsset("leader14") ::
        ImageAsset("leader15") ::
        ImageAsset("leader16") ::
        ImageAsset("leader17") ::
        ImageAsset("leader18") ::
        ImageAsset("leader19") ::
        ImageAsset("leader20") ::
        ImageAsset("leader21") ::
        ImageAsset("leader22") ::
        ImageAsset("leader23") ::
        ImageAsset("leader24") ::
        ImageAsset("leader25") ::
        ImageAsset("leader26") ::
    $) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "lore")(
        ImageAsset("lore01") ::
        ImageAsset("lore02") ::
        ImageAsset("lore03") ::
        ImageAsset("lore04") ::
        ImageAsset("lore05") ::
        ImageAsset("lore06") ::
        ImageAsset("lore07") ::
        ImageAsset("lore08") ::
        ImageAsset("lore09") ::
        ImageAsset("lore10") ::
        ImageAsset("lore11") ::
        ImageAsset("lore12") ::
        ImageAsset("lore13") ::
        ImageAsset("lore14") ::
        ImageAsset("lore15") ::
        ImageAsset("lore16") ::
        ImageAsset("lore17") ::
        ImageAsset("lore18") ::
        ImageAsset("lore19") ::
        ImageAsset("lore20") ::
        ImageAsset("lore21") ::
        ImageAsset("lore22") ::
        ImageAsset("lore23") ::
        ImageAsset("lore24") ::
        ImageAsset("lore25") ::
        ImageAsset("lore26") ::
        ImageAsset("lore27") ::
        ImageAsset("lore28") ::
        ImageAsset("lore29") ::
        ImageAsset("lore30") ::
    $) ::
    // the updated campaign cards keep the original ids, so their pictures replace the original ones
    ConditionalAssetsList((factions : $[F], options : $[O]) => options.has(UpdatedCampaignCards).not, "empire")(
        ImageAsset("aid01a") ::
        ImageAsset("aid01b") ::
        ImageAsset("aid03") ::
        ImageAsset("aid04") ::
        ImageAsset("aid05") ::
    $) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => options.has(UpdatedCampaignCards), "empire")(
        ImageAsset("aid01a", "uaid01a") ::
        ImageAsset("aid01b", "uaid01b") ::
        ImageAsset("aid03", "uaid03") ::
        ImageAsset("aid04", "uaid04") ::
        ImageAsset("aid05", "uaid05") ::
        ImageAsset("uaid00") ::
        ImageAsset("title-regent") ::
        ImageAsset("title-outlaw") ::
        ImageAsset("title-probate") ::
        ImageAsset("title-senior") ::
    $) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "empire")(
        ImageAsset("aid02") ::
        ImageAsset("aid06a") ::
        ImageAsset("aid06b") ::
        ImageAsset("aid07a") ::
        ImageAsset("aid07b") ::
        ImageAsset("aid08a") ::
        ImageAsset("aid08b") ::
        ImageAsset("aid09a") ::
        ImageAsset("aid09b") ::
        ImageAsset("aid10a") ::
        ImageAsset("aid10b") ::
        ImageAsset("aid11a") ::
        ImageAsset("aid11b") ::
        ImageAsset("aid12a") ::
        ImageAsset("aid12b") ::
        ImageAsset("aid13a") ::
        ImageAsset("aid13b") ::
        ImageAsset("aid14") ::
        ImageAsset("aid15") ::
        ImageAsset("aid16") ::
    $) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "fate")(
        ImageAsset("no-fate") ::
        ImageAsset("fate-co") ::
        ImageAsset("fate-ra") ::
        ImageAsset("fate-so") ::
        ImageAsset("fate-sp") ::
        ImageAsset("fate-bo") ::
        ImageAsset("fate-he") ::
        ImageAsset("fate-ma") ::
        ImageAsset("fate01") ::
        ImageAsset("fate02") ::
        ImageAsset("fate03") ::
        ImageAsset("fate04") ::
        ImageAsset("fate05") ::
        ImageAsset("fate06") ::
        ImageAsset("fate07") ::
        ImageAsset("fate08") ::
        ImageAsset("fate09") ::
        ImageAsset("fate10") ::
        ImageAsset("fate11") ::
        ImageAsset("fate12") ::
        ImageAsset("fate13") ::
        ImageAsset("fate14") ::
        ImageAsset("fate15") ::
        ImageAsset("fate16") ::
        ImageAsset("fate17") ::
        ImageAsset("fate18") ::
        ImageAsset("fate19") ::
        ImageAsset("fate20") ::
        ImageAsset("fate21") ::
        ImageAsset("fate22") ::
        ImageAsset("fate23") ::
        ImageAsset("fate24") ::
    $) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "overview", "", "webp", lzy = Laziness.OnDemand)(
        overviewPortraits./(i => ImageAsset("overview-" + i))
    ) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "f01")(
        ImageAsset("f01-01a") ::
        ImageAsset("f01-01b") ::
        ImageAsset("f01-02") ::
        ImageAsset("f01-03") ::
        ImageAsset("f01-04") ::
        ImageAsset("f01-05") ::
        ImageAsset("f01-06") ::
        ImageAsset("f01-07") ::
        ImageAsset("f01-08") ::
        ImageAsset("f01-09") ::
        ImageAsset("f01-10") ::
        ImageAsset("f01-11") ::
        ImageAsset("f01-12a") ::
        ImageAsset("f01-12b") ::
        ImageAsset("f01-13") ::
        ImageAsset("f01-14") ::
        ImageAsset("f01-15") ::
        ImageAsset("f01-16") ::
        ImageAsset("f01-17") ::
        ImageAsset("f01-18") ::
        ImageAsset("f01-19") ::
        ImageAsset("f01-20") ::
        ImageAsset("f01-21") ::
        ImageAsset("f01-22a") ::
        ImageAsset("f01-22b") ::
        ImageAsset("f01-23") ::
        ImageAsset("f01-24") ::
        ImageAsset("f01-25") ::
        ImageAsset("f01-26") ::
    $) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "f02")(
        ImageAsset("f02-01a") ::
        ImageAsset("f02-01b") ::
        ImageAsset("f02-02") ::
        ImageAsset("f02-03") ::
        ImageAsset("f02-04") ::
        ImageAsset("f02-05") ::
        ImageAsset("f02-06") ::
        ImageAsset("f02-07") ::
        ImageAsset("f02-08") ::
        ImageAsset("f02-09") ::
        ImageAsset("f02-10") ::
        ImageAsset("f02-11") ::
        ImageAsset("f02-12a") ::
        ImageAsset("f02-12b") ::
        ImageAsset("f02-13") ::
        ImageAsset("f02-14") ::
        ImageAsset("f02-15") ::
        ImageAsset("f02-16") ::
        ImageAsset("f02-17") ::
        ImageAsset("f02-18") ::
        ImageAsset("f02-19") ::
        ImageAsset("f02-20") ::
        ImageAsset("f02-21") ::
        ImageAsset("f02-22") ::
        ImageAsset("f02-23") ::
        ImageAsset("f02-24") ::
        ImageAsset("f02-25a") ::
        ImageAsset("f02-25b") ::
        ImageAsset("f02-26") ::
        ImageAsset("f02-27") ::
    $) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "f03")(
        ImageAsset("f03-01a") ::
        ImageAsset("f03-01b") ::
        ImageAsset("f03-02") ::
        ImageAsset("f03-03") ::
        ImageAsset("f03-04") ::
        ImageAsset("f03-05") ::
        ImageAsset("f03-06") ::
        ImageAsset("f03-07") ::
        ImageAsset("f03-08") ::
        ImageAsset("f03-09") ::
        ImageAsset("f03-10") ::
        ImageAsset("f03-11") ::
        ImageAsset("f03-12a") ::
        ImageAsset("f03-12b") ::
        ImageAsset("f03-13") ::
        ImageAsset("f03-14") ::
        ImageAsset("f03-15") ::
        ImageAsset("f03-16") ::
        ImageAsset("f03-17") ::
        ImageAsset("f03-18") ::
        ImageAsset("f03-19") ::
        ImageAsset("f03-20") ::
        ImageAsset("f03-21") ::
        ImageAsset("f03-22") ::
        ImageAsset("f03-23") ::
        ImageAsset("f03-24") ::
        ImageAsset("f03-25") ::
        ImageAsset("f03-25a") ::
        ImageAsset("f03-25b") ::
        ImageAsset("f03-26a") ::
        ImageAsset("f03-26b") ::
        ImageAsset("f03-27") ::
    $) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "f04")(
        ImageAsset("f04-01a") ::
        ImageAsset("f04-01b") ::
        ImageAsset("f04-02") ::
        ImageAsset("f04-03") ::
        ImageAsset("f04-04") ::
        ImageAsset("f04-05") ::
        ImageAsset("f04-06") ::
        ImageAsset("f04-07") ::
        ImageAsset("f04-08") ::
        ImageAsset("f04-09") ::
        ImageAsset("f04-10") ::
        ImageAsset("f04-11") ::
        ImageAsset("f04-12a") ::
        ImageAsset("f04-12b") ::
        ImageAsset("f04-13") ::
        ImageAsset("f04-14") ::
        ImageAsset("f04-15") ::
        ImageAsset("f04-16") ::
        ImageAsset("f04-17") ::
        ImageAsset("f04-18") ::
        ImageAsset("f04-19") ::
        ImageAsset("f04-20") ::
        ImageAsset("f04-21") ::
        ImageAsset("f04-22") ::
        ImageAsset("f04-23a") ::
        ImageAsset("f04-23b") ::
        ImageAsset("f04-24") ::
        ImageAsset("f04-25") ::
        ImageAsset("f04-26") ::
    $) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "f05")(
        ImageAsset("f05-01a") ::
        ImageAsset("f05-01b") ::
        ImageAsset("f05-02") ::
        ImageAsset("f05-03") ::
        ImageAsset("f05-04") ::
        ImageAsset("f05-05") ::
        ImageAsset("f05-06") ::
        ImageAsset("f05-07") ::
        ImageAsset("f05-08") ::
        ImageAsset("f05-09") ::
        ImageAsset("f05-10") ::
        ImageAsset("f05-11") ::
        ImageAsset("f05-12a") ::
        ImageAsset("f05-12b") ::
        ImageAsset("f05-13") ::
        ImageAsset("f05-14") ::
        ImageAsset("f05-15") ::
        ImageAsset("f05-16") ::
        ImageAsset("f05-17") ::
        ImageAsset("f05-18") ::
        ImageAsset("f05-19") ::
        ImageAsset("f05-20a") ::
        ImageAsset("f05-20b") ::
        ImageAsset("f05-21") ::
    $) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "f06")(
        ImageAsset("f06-01a") ::
        ImageAsset("f06-01b") ::
        ImageAsset("f06-02") ::
        ImageAsset("f06-03") ::
        ImageAsset("f06-04") ::
        ImageAsset("f06-05") ::
        ImageAsset("f06-06") ::
        ImageAsset("f06-07") ::
        ImageAsset("f06-08") ::
        ImageAsset("f06-09") ::
        ImageAsset("f06-10") ::
        ImageAsset("f06-11") ::
        ImageAsset("f06-12") ::
        ImageAsset("f06-13") ::
        ImageAsset("f06-14") ::
        ImageAsset("f06-15a") ::
        ImageAsset("f06-15b") ::
        ImageAsset("f06-16") ::
        ImageAsset("f06-17") ::
        ImageAsset("f06-18") ::
        ImageAsset("f06-19") ::
        ImageAsset("f06-20") ::
        ImageAsset("f06-21") ::
        ImageAsset("f06-22") ::
        ImageAsset("f06-23") ::
        ImageAsset("f06-24a") ::
        ImageAsset("f06-24b") ::
        ImageAsset("f06-25") ::
    $) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "f07")(
        ImageAsset("f07-01a") ::
        ImageAsset("f07-01b") ::
        ImageAsset("f07-02") ::
        ImageAsset("f07-03") ::
        ImageAsset("f07-04") ::
        ImageAsset("f07-05") ::
        ImageAsset("f07-06") ::
        ImageAsset("f07-07") ::
        ImageAsset("f07-08") ::
        ImageAsset("f07-09") ::
        ImageAsset("f07-10") ::
        ImageAsset("f07-11") ::
        ImageAsset("f07-12a") ::
        ImageAsset("f07-12b") ::
        ImageAsset("f07-13") ::
        ImageAsset("f07-14") ::
        ImageAsset("f07-15") ::
        ImageAsset("f07-16") ::
        ImageAsset("f07-17") ::
        ImageAsset("f07-18") ::
        ImageAsset("f07-19a") ::
        ImageAsset("f07-19b") ::
        ImageAsset("f07-20") ::
        ImageAsset("f07-21") ::
    $) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "f08")(
        ImageAsset("f08-01a") ::
        ImageAsset("f08-01b") ::
        ImageAsset("f08-02") ::
        ImageAsset("f08-03") ::

        ImageAsset("f08-13") ::
        ImageAsset("f08-14") ::
        ImageAsset("f08-15") ::
        ImageAsset("f08-16") ::
        ImageAsset("f08-17") ::
        ImageAsset("f08-18") ::
        ImageAsset("f08-19") ::
        ImageAsset("f08-20a") ::
        ImageAsset("f08-20b") ::
        ImageAsset("f08-21") ::
        ImageAsset("f08-22a") ::
        ImageAsset("f08-22b") ::
        ImageAsset("f08-23") ::
        ImageAsset("f08-24") ::
        ImageAsset("f08-25") ::
        ImageAsset("f08-26") ::
        ImageAsset("f08-27") ::
        ImageAsset("f08-28") ::
        ImageAsset("f08-29a") ::
        ImageAsset("f08-29b") ::
        ImageAsset("f08-30") ::
        ImageAsset("f08-31") ::
    $) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => options.of[CampaignOption].any, "f08")(
        ImageAsset("faithful-9", "f08-04") ::
        ImageAsset("faithful-8", "f08-05") ::
        ImageAsset("faithful-7", "f08-06") ::
        ImageAsset("faithful-6", "f08-07") ::
        ImageAsset("faithful-5", "f08-08") ::
        ImageAsset("faithful-4", "f08-09") ::
        ImageAsset("faithful-3", "f08-10") ::
        ImageAsset("faithful-2", "f08-11") ::
        ImageAsset("faithful-1", "f08-12") ::
    $) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => options.of[CampaignOption].none, "fated")(
        ImageAsset("faithful-1", "fl01") ::
        ImageAsset("faithful-2", "fl02") ::
        ImageAsset("faithful-3", "fl03") ::
        ImageAsset("faithful-4", "fl04") ::
        ImageAsset("faithful-5", "fl05") ::
        ImageAsset("faithful-6", "fl06") ::
        ImageAsset("artifact12", "fl07") ::
        ImageAsset("doctrine", "fl08") ::
        ImageAsset("seizing-material", "fl09") ::
        ImageAsset("seizing-fuel", "fl10") ::
        ImageAsset("seizing-weapon", "fl11") ::
        ImageAsset("seizing-relic", "fl12") ::
        ImageAsset("seizing-psionic", "fl13") ::
        ImageAsset("evergreen-vaults", "fl14") ::
        ImageAsset("fl15") ::
        ImageAsset("war-profiteering", "fl16") ::
    $) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => options.of[CampaignOption].none, "artifact")(
        ImageAsset("artifact01") ::
        ImageAsset("artifact02") ::
        ImageAsset("artifact03") ::
        ImageAsset("artifact04") ::
        ImageAsset("artifact05") ::
        ImageAsset("artifact06") ::
        ImageAsset("artifact07") ::
        ImageAsset("artifact08") ::
        ImageAsset("artifact09") ::
        ImageAsset("artifact10") ::
        ImageAsset("artifact11") ::
        ImageAsset("artifact-back") ::
    $) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => options.of[CampaignOption].none, "reach")(
        ImageAsset("reach-chaotic", "politics01") ::
        ImageAsset("reach-corrupt", "politics02") ::
        ImageAsset("reach-cordial", "politics03") ::
        ImageAsset("reach-bloody", "politics04") ::
        ImageAsset("reach-pragmatic", "politics05") ::
        ImageAsset("reach-conniving", "politics06") ::
        ImageAsset("reach-current", "feature01") ::
        ImageAsset("reach-vaults", "feature02") ::
        ImageAsset("reach-storm", "feature03") ::
        ImageAsset("reach-void", "feature04") ::
    $) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => options.of[CampaignOption].none, "token")(
        ImageAsset("token-current", "current") ::
        ImageAsset("token-storm", "psionic-storm") ::
        ImageAsset("token-vault", "vault") ::
        ImageAsset("token-void", "void") ::
    $) ::
    // the Doctrine markers on the ambitions: Lost Vaults, and the Believer's Ideals in the campaign (`doctrine-markers.py`)
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "token")(
        ImageAsset("doctrine-zeal") ::
        ImageAsset("doctrine-wisdom") ::
    $) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "f09")(
        ImageAsset("f09-01a") ::
        ImageAsset("f09-01b") ::
        ImageAsset("f09-02") ::
        ImageAsset("f09-03") ::
        ImageAsset("f09-04") ::
        ImageAsset("f09-05") ::
        ImageAsset("f09-06") ::
        ImageAsset("f09-07a") ::
        ImageAsset("f09-07b") ::
        ImageAsset("f09-08") ::
        ImageAsset("f09-09") ::
        ImageAsset("f09-10") ::
        ImageAsset("f09-11") ::
    $) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "f10")(
        ImageAsset("f10-01a") ::
        ImageAsset("f10-01b") ::
        ImageAsset("f10-02") ::
        ImageAsset("f10-03") ::
        ImageAsset("f10-04") ::
        ImageAsset("f10-05") ::
        ImageAsset("f10-06") ::
        ImageAsset("f10-07") ::
        ImageAsset("f10-08") ::
        ImageAsset("f10-09") ::
        ImageAsset("f10-10") ::
        ImageAsset("f10-11a") ::
        ImageAsset("f10-11b") ::
        ImageAsset("f10-12") ::
    $) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "f11")(
        ImageAsset("f11-01a") ::
        ImageAsset("f11-01b") ::
        ImageAsset("f11-02") ::
        ImageAsset("f11-03a") ::
        ImageAsset("f11-03b") ::
        ImageAsset("f11-04") ::
        ImageAsset("f11-05") ::
        ImageAsset("f11-06") ::
        ImageAsset("f11-07") ::
        ImageAsset("f11-08") ::
        ImageAsset("f11-09") ::
        ImageAsset("f11-10") ::
        ImageAsset("f11-11") ::
        ImageAsset("f11-12a") ::
        ImageAsset("f11-12b") ::
    $) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "f12")(
        ImageAsset("f12-01a") ::
        ImageAsset("f12-01b") ::
        ImageAsset("f12-02") ::
        ImageAsset("f12-03") ::
        ImageAsset("f12-04") ::
        ImageAsset("f12-05") ::
        ImageAsset("f12-06") ::
        ImageAsset("f12-07") ::
        ImageAsset("f12-08a") ::
        ImageAsset("f12-08b") ::
        ImageAsset("f12-09") ::
        ImageAsset("f12-10") ::
        ImageAsset("f12-11") ::
        ImageAsset("f12-12") ::
    $) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "f13")(
        ImageAsset("f13-01a") ::
        ImageAsset("f13-01b") ::
        ImageAsset("f13-02") ::
        ImageAsset("f13-03") ::
        ImageAsset("f13-04") ::
        ImageAsset("f13-05") ::
        ImageAsset("f13-06") ::
        ImageAsset("f13-07") ::
        ImageAsset("f13-08") ::
        ImageAsset("f13-09") ::
        ImageAsset("f13-10") ::
        ImageAsset("f13-11") ::
        ImageAsset("f13-12a") ::
        ImageAsset("f13-12b") ::
        ImageAsset("f13-13") ::
    $) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "f14")(
        ImageAsset("f14-01a") ::
        ImageAsset("f14-01b") ::
        ImageAsset("f14-02") ::
        ImageAsset("f14-03") ::
        ImageAsset("f14-04") ::
        ImageAsset("f14-05") ::
        ImageAsset("f14-06") ::
        ImageAsset("f14-07") ::
        ImageAsset("f14-08a") ::
        ImageAsset("f14-08b") ::
        ImageAsset("f14-09") ::
        ImageAsset("f14-10") ::
        ImageAsset("f14-11") ::
        ImageAsset("f14-12") ::
    $) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "f15")(
        ImageAsset("f15-01a") ::
        ImageAsset("f15-01b") ::
        ImageAsset("f15-02") ::
        ImageAsset("f15-03") ::
        ImageAsset("f15-04") ::
        ImageAsset("f15-05") ::
        ImageAsset("f15-06") ::
        ImageAsset("f15-07a") ::
        ImageAsset("f15-07b") ::
        ImageAsset("f15-08") ::
        ImageAsset("f15-09") ::
        ImageAsset("f15-10") ::
        ImageAsset("f15-11") ::
    $) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "f16")(
        ImageAsset("f16-01a") ::
        ImageAsset("f16-01b") ::
        ImageAsset("f16-02") ::
        ImageAsset("f16-03") ::
        ImageAsset("f16-04") ::
        ImageAsset("f16-05") ::
        ImageAsset("f16-06") ::
        ImageAsset("f16-07") ::
        ImageAsset("f16-08") ::
        ImageAsset("f16-09") ::
        ImageAsset("f16-10") ::
        ImageAsset("f16-11") ::
        ImageAsset("f16-12") ::
        ImageAsset("f16-13") ::
        ImageAsset("f16-14") ::
        ImageAsset("f16-15") ::
        ImageAsset("f16-16") ::
        ImageAsset("f16-17a") ::
        ImageAsset("f16-17b") ::
        ImageAsset("f16-18") ::
        ImageAsset("f16-19") ::
    $) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "f17")(
        ImageAsset("f17-01a") ::
        ImageAsset("f17-01b") ::
        ImageAsset("f17-02") ::
        ImageAsset("f17-03") ::
    $) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "f18")(
        ImageAsset("f18-01a") ::
        ImageAsset("f18-01b") ::
        ImageAsset("f18-02") ::
        ImageAsset("f18-03") ::
        ImageAsset("f18-04") ::
        ImageAsset("f18-05") ::
    $) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "f19")(
        ImageAsset("f19-01a") ::
        ImageAsset("f19-01b") ::
        ImageAsset("f19-02") ::
        ImageAsset("f19-03") ::
        ImageAsset("f19-04") ::
    $) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "f20")(
        ImageAsset("f20-01a") ::
        ImageAsset("f20-01b") ::
        ImageAsset("f20-02") ::
        ImageAsset("f20-03") ::
        ImageAsset("f20-04") ::
    $) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "f21")(
        ImageAsset("f21-01a") ::
        ImageAsset("f21-01b") ::
        ImageAsset("f21-02") ::
        ImageAsset("f21-03") ::
        ImageAsset("f21-04") ::
    $) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "f22")(
        ImageAsset("f22-01a") ::
        ImageAsset("f22-01b") ::
        ImageAsset("f22-02") ::
        ImageAsset("f22-03") ::
        ImageAsset("f22-04") ::
        ImageAsset("f22-05") ::
        ImageAsset("f22-06") ::
    $) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "f23")(
        ImageAsset("f23-01a") ::
        ImageAsset("f23-01b") ::
        ImageAsset("f23-02") ::
        ImageAsset("f23-03") ::
        ImageAsset("f23-04") ::
        ImageAsset("f23-05") ::
    $) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "f24")(
        ImageAsset("f24-01a") ::
        ImageAsset("f24-01b") ::
        ImageAsset("f24-02") ::
        ImageAsset("f24-03") ::
        ImageAsset("f24-04") ::
        ImageAsset("f24-05") ::
    $) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "ambition", scale = 41.4)(
        ImageAsset("ambition-values-6-3") ::
        ImageAsset("ambition-values-9-4") ::
        ImageAsset("ambition-values-3-2") ::
        ImageAsset("ambition-values-4-2") ::
        ImageAsset("ambition-values-5-3") ::
        ImageAsset("ambition-values-2-0") ::
        ImageAsset("ambition-values-6-4-2", "5p-1st-front") ::
        ImageAsset("ambition-values-10-5-3", "5p-1st-back") ::
        ImageAsset("ambition-values-4-2-1", "5p-2nd-front") ::
        ImageAsset("ambition-values-7-4-2", "5p-2nd-back") ::
        ImageAsset("ambition-values-3-1-0", "5p-3rd-front") ::
        ImageAsset("ambition-values-5-2-1", "5p-3rd-back") ::
        ImageAsset("conspiracy-p") ::
        ImageAsset("conspiracy") ::
        ImageAsset("conspiracy-b") ::
        ImageAsset("conspiracy-r") ::
        ImageAsset("conspiracy-w") ::
        ImageAsset("conspiracy-y") ::
    $) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "figure", scale = 11)(
        ImageAsset("ship-empty") ::
        ImageAsset("b-ship") ::
        ImageAsset("b-ship-damaged") ::
        ImageAsset("r-ship") ::
        ImageAsset("r-ship-damaged") ::
        ImageAsset("w-ship") ::
        ImageAsset("w-ship-damaged") ::
        ImageAsset("y-ship") ::
        ImageAsset("y-ship-damaged") ::
        ImageAsset("p-ship") ::
        ImageAsset("p-ship-damaged") ::
        ImageAsset("imperial-ship") ::
        ImageAsset("imperial-ship-damaged") ::
        ImageAsset("imperial-ship-empty") ::
        ImageAsset("blight") ::
        ImageAsset("blight-damaged") ::
        ImageAsset("blight-empty") ::
    $) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "figure", scale = 14)(
        ImageAsset("b-flagship") ::
        ImageAsset("r-flagship") ::
        ImageAsset("w-flagship") ::
        ImageAsset("y-flagship") ::
        ImageAsset("p-flagship") ::
    $) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "figure", scale = 54.3)(
        ImageAsset("banner") ::
        ImageAsset("banner-damaged") ::
        ImageAsset("banner-empty") ::
        ImageAsset("witness") ::
        ImageAsset("clue-right") ::
        ImageAsset("clue-wrong") ::
    $) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "figure", scale = 47)(
        ImageAsset("hammer") ::
        ImageAsset("broken-world") ::
        ImageAsset("portal") ::
        ImageAsset("bunker") ::
        ImageAsset("bunker-damaged") ::
        ImageAsset("bunker-empty", "banner-empty") :: // TODO ALIGN RESOLUTION
        ImageAsset("cadre-material") ::
        ImageAsset("cadre-material-damaged") ::
        ImageAsset("cadre-fuel") ::
        ImageAsset("cadre-fuel-damaged") ::
        ImageAsset("cadre-weapon") ::
        ImageAsset("cadre-weapon-damaged") ::
        ImageAsset("cadre-relic") ::
        ImageAsset("cadre-relic-damaged") ::
        ImageAsset("cadre-psionic") ::
        ImageAsset("cadre-psionic-damaged") ::

        ImageAsset("pilgrim") ::
        ImageAsset("rumor") ::
        ImageAsset("rumor-correct-cluster") ::
        ImageAsset("rumor-correct-symbol") ::
        ImageAsset("rumor-false-clue") ::
        ImageAsset("ceasefire-peace") ::
        ImageAsset("ceasefire-war") ::
    $) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "figure", scale = 11)(
        ImageAsset("agent-empty") ::
        ImageAsset("b-agent") ::
        ImageAsset("b-agent-damaged") ::
        ImageAsset("b-agent-a") ::
        ImageAsset("b-agent-b") ::
        ImageAsset("b-agent-c") ::
        ImageAsset("b-agent-star") ::
        ImageAsset("r-agent") ::
        ImageAsset("r-agent-damaged") ::
        ImageAsset("r-agent-a") ::
        ImageAsset("r-agent-b") ::
        ImageAsset("r-agent-c") ::
        ImageAsset("r-agent-star") ::
        ImageAsset("w-agent") ::
        ImageAsset("w-agent-damaged") ::
        ImageAsset("w-agent-a") ::
        ImageAsset("w-agent-b") ::
        ImageAsset("w-agent-c") ::
        ImageAsset("w-agent-star") ::
        ImageAsset("y-agent") ::
        ImageAsset("y-agent-damaged") ::
        ImageAsset("y-agent-a") ::
        ImageAsset("y-agent-b") ::
        ImageAsset("y-agent-c") ::
        ImageAsset("y-agent-star") ::
        ImageAsset("p-agent") ::
        ImageAsset("p-agent-damaged") ::
        ImageAsset("p-agent-a") ::
        ImageAsset("p-agent-b") ::
        ImageAsset("p-agent-c") ::
        ImageAsset("p-agent-star") ::
    $) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "figure", scale = 38)(
        ImageAsset("building-empty-keys-1") ::
        ImageAsset("building-empty-keys-2") ::
        ImageAsset("building-empty-keys-1-3") ::
        ImageAsset("building-empty-plus-2") ::
        ImageAsset("building-empty-plus-3") ::

        ImageAsset("city-empty",      "building-empty") ::
        ImageAsset("city-seat-empty", "building-empty") ::
        ImageAsset("starport-empty",  "building-empty") ::
        ImageAsset("starport-alt-empty") ::
        ImageAsset("b-city") ::
        ImageAsset("b-city-damaged") ::
        ImageAsset("b-city-seat") ::
        ImageAsset("b-city-seat-damaged") ::
        ImageAsset("b-starport") ::
        ImageAsset("b-starport-damaged") ::
        ImageAsset("b-starport-alt") ::
        ImageAsset("b-starport-alt-damaged") ::
        ImageAsset("r-city") ::
        ImageAsset("r-city-damaged") ::
        ImageAsset("r-city-seat") ::
        ImageAsset("r-city-seat-damaged") ::
        ImageAsset("r-starport") ::
        ImageAsset("r-starport-damaged") ::
        ImageAsset("r-starport-alt") ::
        ImageAsset("r-starport-alt-damaged") ::
        ImageAsset("w-city") ::
        ImageAsset("w-city-damaged") ::
        ImageAsset("w-city-seat") ::
        ImageAsset("w-city-seat-damaged") ::
        ImageAsset("w-starport") ::
        ImageAsset("w-starport-damaged") ::
        ImageAsset("w-starport-alt") ::
        ImageAsset("w-starport-alt-damaged") ::
        ImageAsset("y-city") ::
        ImageAsset("y-city-damaged") ::
        ImageAsset("y-city-seat") ::
        ImageAsset("y-city-seat-damaged") ::
        ImageAsset("y-starport") ::
        ImageAsset("y-starport-damaged") ::
        ImageAsset("y-starport-alt") ::
        ImageAsset("y-starport-alt-damaged") ::
        ImageAsset("p-city") ::
        ImageAsset("p-city-damaged") ::
        ImageAsset("p-city-seat") ::
        ImageAsset("p-city-seat-damaged") ::
        ImageAsset("p-starport") ::
        ImageAsset("p-starport-damaged") ::
        ImageAsset("p-starport-alt") ::
        ImageAsset("p-starport-alt-damaged") ::
        ImageAsset("free-city") ::
        ImageAsset("free-city-damaged") ::
        ImageAsset("vault-city") ::
        ImageAsset("vault-city-damaged") ::
        ImageAsset("free-starport") ::
        ImageAsset("free-starport-damaged") ::
        ImageAsset("free-starport-alt") ::
        ImageAsset("free-starport-alt-damaged") ::
    $) ::
    // the new kit's Councilor
    ConditionalAssetsList((factions : $[F], options : $[O]) => options.has(UpdatedCampaignCards), "co")(
        ImageAsset("co01a") ::
        ImageAsset("co01b") ::
        ImageAsset("co02a") ::
        ImageAsset("co02b") ::
        ImageAsset("co03") ::
        ImageAsset("co04") ::
        ImageAsset("co05") ::
        ImageAsset("co06") ::
        ImageAsset("co07a") ::
        ImageAsset("co07b") ::
        ImageAsset("co08a") ::
        ImageAsset("co08b") ::
        ImageAsset("co09") ::
        ImageAsset("co10") ::
        ImageAsset("co11") ::
        ImageAsset("co12") ::
        ImageAsset("co13") ::
        ImageAsset("co14") ::
        ImageAsset("co15") ::
        ImageAsset("co16") ::
        ImageAsset("co17a") ::
        ImageAsset("co17b") ::
        ImageAsset("co18a") ::
        ImageAsset("co18b") ::
        ImageAsset("co19a") ::
        ImageAsset("co19b") ::
    $) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => options.has(UpdatedCampaignCards), "ra")(
        ImageAsset("ra01a") ::
        ImageAsset("ra01b") ::
        ImageAsset("ra02") ::
        ImageAsset("ra03") ::
        ImageAsset("ra04") ::
        ImageAsset("ra05") ::
        ImageAsset("ra06") ::
        ImageAsset("ra07") ::
        ImageAsset("ra08") ::
        ImageAsset("ra09") ::
        ImageAsset("ra10") ::
        ImageAsset("ra11a") ::
        ImageAsset("ra11b") ::
        ImageAsset("ra12") ::
        ImageAsset("ra13") ::
        ImageAsset("ra14") ::
        ImageAsset("ra15") ::
        ImageAsset("ra16") ::
        ImageAsset("ra17") ::
        ImageAsset("ra18a") ::
        ImageAsset("ra18b") ::
        ImageAsset("ra19") ::
        ImageAsset("ra20") ::
        ImageAsset("ra21") ::
        ImageAsset("ra22") ::
    $) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => options.has(UpdatedCampaignCards), "bo")(
        ImageAsset("bo01a") ::
        ImageAsset("bo01b") ::
        ImageAsset("bo02") ::
        ImageAsset("bo03") ::
        ImageAsset("bo04") ::
        ImageAsset("bo05") ::
        ImageAsset("bo06") ::
        ImageAsset("bo07") ::
        ImageAsset("bo08") ::
        ImageAsset("bo09a") ::
        ImageAsset("bo09b") ::
        ImageAsset("bo10") ::
    $) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => options.has(UpdatedCampaignCards), "sp")(
        ImageAsset("sp01a") ::
        ImageAsset("sp01b") ::
        ImageAsset("sp02") ::
        ImageAsset("sp03") ::
        ImageAsset("sp04") ::
        ImageAsset("sp05") ::
        ImageAsset("sp06") ::
        ImageAsset("sp07") ::
        ImageAsset("sp08") ::
        ImageAsset("sp09a") ::
        ImageAsset("sp09b") ::
        ImageAsset("sp10") ::
        ImageAsset("sp11") ::
    $) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => options.has(UpdatedCampaignCards), "so")(
        ImageAsset("so01a") ::
        ImageAsset("so01b") ::
        ImageAsset("so02") ::
        ImageAsset("so03") ::
        ImageAsset("so04") ::
        ImageAsset("so05") ::
        ImageAsset("so06") ::
        ImageAsset("so07") ::
        ImageAsset("so08") ::
        ImageAsset("so09") ::
        ImageAsset("so10") ::
        ImageAsset("so11a") ::
        ImageAsset("so11b") ::
        ImageAsset("so12") ::
        ImageAsset("so13") ::
    $) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => options.has(UpdatedCampaignCards), "he")(
        ImageAsset("he01a") ::
        ImageAsset("he01b") ::
        ImageAsset("he02") ::
        ImageAsset("he03") ::
        ImageAsset("he04") ::
        ImageAsset("he05") ::
        ImageAsset("he06") ::
        ImageAsset("he07") ::
        ImageAsset("he08") ::
        ImageAsset("he09") ::
        ImageAsset("he10") ::
        ImageAsset("he11") ::
        ImageAsset("he12") ::
        ImageAsset("he13") ::
    $) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => options.has(UpdatedCampaignCards), "ma")(
        ImageAsset("ma01a") ::
        ImageAsset("ma01b") ::
        ImageAsset("ma02") ::
        ImageAsset("ma03") ::
    $) ::
    // the new kit's Fate tweaks keep their cards' ids; last, so they replace the original pictures (hrf.scala's sources)
    ConditionalAssetsList((factions : $[F], options : $[O]) => options.has(UpdatedCampaignCards), "fate-updated")(
        ImageAsset("f01-01a") ::
        ImageAsset("f01-01b") ::
        ImageAsset("f01-13") ::
        ImageAsset("f03-12a") ::
        ImageAsset("f03-12b") ::
        ImageAsset("f03-19") ::
        ImageAsset("f05-04") ::
        ImageAsset("f07-01a") ::
        ImageAsset("f07-01b") ::
        ImageAsset("f07-03") ::
        ImageAsset("f07-06") ::
        ImageAsset("f07-07") ::
        ImageAsset("f08-03") ::
        ImageAsset("f09-02") ::
        ImageAsset("f10-01a") ::
        ImageAsset("f10-01b") ::
        ImageAsset("f10-12") ::
        ImageAsset("f12-08a") ::
        ImageAsset("f12-08b") ::
        ImageAsset("f12-11") ::
        ImageAsset("f14-03") ::
        ImageAsset("f15-10") ::
        ImageAsset("f24-04") ::
    $) ::
    $

}
