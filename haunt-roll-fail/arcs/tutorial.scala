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

import arcs.elem._


// The Base Game menu's Tutorial (asked for on 2026-12-14, after Northgard's, Pincer's, Company of Heroes' and Cyclades'): lessons on the
// rules as this site plays them and on the site, then a practice game as Red against the White and Blue Easy bots on a three-player
// setup card, without Leaders and Lore (the rulebook's first game), with a tip at the top of the action pane for every choice
// (Tutorial.tip, shown by preinfo in ui.scala)
case object TutorialOption extends GameOption with ToggleOption {
    val group = "Tutorial".hh
    val valueOn = "Tutorial tips".hh
}

// A lesson opened from the in-game "Tutorial Lessons" button (UI.onClick)
case class TutorialLessonView(n : Int)

object Tutorial {
    // The player the tutorial teaches with, and the practice game's opponents: three players, so the game ends at 30 Power, and the
    // fixed Frontiers card, so every practice game starts the same way (Red goes first: no random player order)
    val side : Faction = Red
    val opponents : $[Faction] = $(White, Blue)

    def seating : $[Faction] = side +: opponents
    def bots : Map[Faction, String] = opponents./(_ -> "Easy").toMap
    def options : $[GameOption] = $(TutorialOption, Setup3PFrontiers)

    // The images the lessons show, by their game asset names and folders: the lessons are read on the menu too, before the game's
    // assets load (Meta.menuImages)
    val images : $[(String, String)] =
        $("administration", "aggression", "construction", "mobilization")./(s => (s + "-plaque-new") -> "action") ++
        $("administration-pips-copy", "administration-pips-pivot", "construction-7")./(_ -> "action") ++
        $("material", "fuel", "weapon", "relic", "psionic", "skirmish-die", "assault-die", "raid-die", "raid-key", "keys-1", "keys-2", "material-outrage")./(_ -> "icon") ++
        $("r-ship", "r-ship-damaged", "r-city", "r-starport", "r-agent", "r-flagship")./(_ -> "figure") ++
        $("ambition-values-2-0", "ambition-values-3-2", "ambition-values-5-3")./(_ -> "ambition")

    def menuImages : Map[String, String] = images./{ case (id, folder) => id -> ("/hrf/webp2/arcs/images/" + folder + "/" + id + ".webp") }.toMap

    val red = "Red".styled(Red)(xstyles.bold)

    def p(e : Elem) : Elem = e.div(styles.tutorialText)
    def site(e : Elem) : Elem = ("On this site: ".hl ~ e).div(styles.tutorialText)(styles.tutorialSite)

    def img(id : String) : Elem = Image(id, styles.tutorialIcon)
    def plaque(s : String) : Elem = Image(s + "-plaque-new", styles.tutorialPlaque).div(styles.tutorialCenter)
    def die(id : String) : Elem = Image(id, styles.tutorialDie)
    def piece(id : String) : Elem = Image(id, styles.tutorialPiece)
    def ship : Elem = Image("r-ship", styles.tutorialShip)
    def marker(id : String) : Elem = Image(id, styles.tutorialMarker)
    def res(r : Resource) : Elem = r.elem ~ " " ~ img(r.id)

    // Each lesson: its title and its paragraphs, in the order a new player needs them: the goal, the map, a chapter's rounds, the
    // actions, resources, ambitions, battle, the court, and the site
    def lessons : $[(Elem, $[Elem])] = $(
        ("How you win".txt, $(
            p("Arcs".hl ~ " is a game of rival spacefaring powers in the Reach, for 2 to 5 players. You play cards for actions, spread your ships and cities, and race for " ~ "Power".hl ~ "."),
            p("Power is scored mostly from " ~ "ambitions".hl ~ ": goals that players declare during the game, like holding the most resources or taking the most trophies in battle. Who is ahead in each declared ambition scores at the end of the " ~ "chapter".hl ~ "."),
            p("At the end of a chapter, if a player has reached the goal (" ~ "33".hl ~ " Power with two players, " ~ "30".hl ~ " with three, " ~ "27".hl ~ " with four or five), the game ends and the player with the most Power wins. Otherwise the game ends after the " ~ "fifth".hl ~ " chapter."),
            p("In this tutorial you play " ~ red ~ " against the " ~ "White".styled(White)(xstyles.bold) ~ " and " ~ "Blue".styled(Blue)(xstyles.bold) ~ " Easy bots, so you need 30 Power."),
            site("Arcs runs in your browser, on a computer, tablet or phone, with nothing to install and no account needed."),
        )),
        ("The Reach".txt, $(
            p("The map is six " ~ "clusters".hl ~ ". Each has a " ~ "gate".hl ~ " in its middle and planets around it; a gate or a planet is a " ~ "system".hl ~ ". Gates link the clusters, so ships travel from planet to gate, gate to gate, and out to the planets again."),
            p("Your pieces: " ~ ship ~ " " ~ "ships".hl ~ ", which fly and fight, and " ~ "buildings".hl ~ " on planets: " ~ piece("r-city") ~ " " ~ "cities".hl ~ " and " ~ piece("r-starport") ~ " " ~ "starports".hl ~ ", where new ships are built."),
            p("You " ~ "control".hl ~ " a system where you have more fresh ships than anyone else. What you build where a rival controls the system comes in damaged, and you can tax a rival's city only in a system you control."),
            p("A ship or building can be " ~ "damaged".hl ~ " " ~ piece("r-ship-damaged") ~ ": damaged ships still fight, but don't count for control until repaired, and a damaged piece that is hit again is destroyed."),
            p("Each planet shows a " ~ "resource".hl ~ ": " ~ res(Material) ~ ", " ~ res(Fuel) ~ ", " ~ res(Weapon) ~ ", " ~ res(Relic) ~ " or " ~ res(Psionic) ~ "."),
            p("You start with a city, a starport and some ships, set out by the " ~ "setup card".hl ~ ", and one resource from each of your two planets."),
            site("tap a system on the map to see who controls it and every piece in it. The map zooms with the mouse wheel or by pinching."),
        )),
        ("A chapter".txt, $(
            p("At the start of each chapter everyone gets " ~ "six action cards".hl ~ ". The chapter is played in rounds, until the cards run out."),
            p("Each card has a " ~ "suit".hl ~ ", which says which actions it gives, a " ~ "number".hl ~ " from 1 to 7, and " ~ "pips".hl ~ ", how many actions it gives:"),
            plaque("administration"), plaque("aggression"), plaque("construction"), plaque("mobilization"),
            p("A round: the player with " ~ "initiative".hl ~ " " ~ "leads".hl ~ " a card and takes all its actions. Then each other player, in turn, plays one card to " ~ "follow".hl ~ ":"),
            p("Surpass".hl ~ ": a card of the same suit with a higher number. You take all its actions."),
            p(img("administration-pips-copy") ~ " " ~ "Copy".hl ~ ": any card, face down. You take one action of the led suit."),
            p(img("administration-pips-pivot") ~ " " ~ "Pivot".hl ~ ": a card of another suit. You take one action of that suit."),
            p("The highest card of the led suit takes initiative for the next round. Instead, when following, you may " ~ "seize".hl ~ " it by playing an extra card face down. Surpassing with a 7 seizes it too."),
            p("The leader may also " ~ "pass".hl ~ " instead of leading, giving initiative to the next player. When everyone is out of cards (or passes), the chapter ends: ambitions are scored and the next chapter starts."),
            site("the player panels show the cards each player played this round. Tap a card in your hand to see it full screen, or hold it (hover with a mouse)."),
        )),
        ("The actions".txt, $(
            p("Each pip of your card is one action of its suit, taken one after the other in any order:"),
            p("Tax".hl ~ " (Administration): take the resource of a planet with one of your cities. Taxing a rival's city, in a system you control, also captures one of their " ~ "agents".hl ~ " " ~ piece("r-agent") ~ "."),
            p("Build".hl ~ " (Construction): a city or a starport on a free planet slot in a system where you have pieces, or a ship at one of your starports. Built where a rival controls the system, it comes in damaged."),
            p("Repair".hl ~ " (Administration, Construction): make a damaged piece of yours fresh again."),
            p("Move".hl ~ " (Mobilization, Aggression): fly ships from a system to a neighbouring one. Ships leaving a system with your starport may go on from gate to gate, as long as no rival controls the gate they reach."),
            p("Influence".hl ~ " (Administration, Mobilization): put one of your agents on a court card (lesson 8)."),
            p("Secure".hl ~ " (Aggression): take a court card where you have more agents than anyone."),
            p("Battle".hl ~ " (Aggression): attack a rival in a system where you have ships (lesson 7)."),
            p("Building cities matters: each city you build from your board opens more room for resources, and more cities mean more to tax."),
        )),
        ("Resources".txt, $(
            p("Resources sit on your player board, as many as its open slots hold. They do two things: they count for the " ~ "ambitions".hl ~ " (next lesson), and they can be " ~ "spent".hl ~ " before your card's actions:"),
            p(res(Material) ~ ": Build or Repair. " ~ res(Fuel) ~ ": Move. " ~ res(Weapon) ~ ": adds Battle as an option for every pip of your card this turn (unless it is already Aggression). " ~ res(Relic) ~ ": Secure. " ~ res(Psionic) ~ ": any action of the led card's suit." ~ " All but the Weapon give one extra action."),
            p("So a resource is both points and tempo: spending it now gives an action, keeping it may win an ambition."),
            p("Destroying a rival's city is an atrocity: you provoke " ~ "outrage".hl ~ " " ~ img("material-outrage") ~ " for that planet's resource, discarding all you hold of it, and you can no longer spend it for actions."),
            p("Resources and court cards show " ~ "keys".hl ~ " " ~ img("keys-1") ~ " " ~ img("keys-2") ~ ": the fewer keys, the harder they are to take in a raid."),
        )),
        ("Ambitions".txt, $(
            p("There are five ambitions, each won by having the most of something:"),
            p("Tycoon".hl ~ ": the most " ~ res(Material) ~ " and " ~ res(Fuel) ~ " together. " ~ "Tyrant".hl ~ ": the most captives (rivals' agents). " ~ "Warlord".hl ~ ": the most trophies (rivals' pieces you destroyed). " ~ "Keeper".hl ~ ": the most " ~ res(Relic) ~ ". " ~ "Empath".hl ~ ": the most " ~ res(Psionic) ~ "."),
            p("When you " ~ "lead".hl ~ " a card numbered 2 to 6, you may " ~ "declare".hl ~ " the ambition of that number (2 Tycoon, 3 Tyrant, 4 Warlord, 5 Keeper, 6 Empath; a 7 declares any). You put an " ~ "ambition marker".hl ~ " " ~ marker("ambition-values-5-3") ~ " " ~ marker("ambition-values-3-2") ~ " " ~ marker("ambition-values-2-0") ~ " on it, at most three a chapter, the highest first."),
            p("The price: your led card counts as a " ~ "zero".hl ~ ", so any card of its suit surpasses it, and you will likely lose initiative."),
            p("At the end of the chapter, each ambition with markers scores: the player with the most wins the markers' " ~ "top".hl ~ " numbers in Power, the second the " ~ "bottom".hl ~ " ones. Players tied for first all score second place; a tie for second scores nothing."),
            p("Declare an ambition you are winning, or can win before the chapter ends. Watch the others: they will try to catch up."),
            site("the ambition track on the map (or beside it) shows the declared markers, and everyone's count for each ambition."),
        )),
        ("Battle".txt, $(
            p("To battle, you need ships in a system with a rival's pieces. You roll up to " ~ "one die per ship".hl ~ ", fresh or damaged, you have there, picking from three kinds:"),
            p(die("skirmish-die") ~ " " ~ "Skirmish".hl ~ ": hits on ships, and never hurts you. Safe, but weak."),
            p(die("assault-die") ~ " " ~ "Assault".hl ~ ": more hits, but some faces damage your own ships, and an " ~ "intercept".hl ~ " costs you one hit for each fresh ship the defender has there."),
            p(die("raid-die") ~ " " ~ "Raid".hl ~ ": " ~ "building hits".hl ~ " against cities and starports, and " ~ "keys".hl ~ " " ~ img("raid-key") ~ " to steal the defender's resources or court cards; it can hurt you too."),
            p("A hit damages a ship, a second hit destroys it. Ships and buildings you destroy become your " ~ "trophies".hl ~ " (for Warlord), and destroying a city lets you ransack the court: take a court card with its owner's agents on it, and those agents become your trophies. It also provokes outrage."),
            site("you pick the number of each die, then roll. The battle's result is written in the log; tap a die to see what its faces do."),
        )),
        ("The court".txt, $(
            p("The " ~ "court".hl ~ " is a row of cards everyone competes for. " ~ "Influence".hl ~ " puts one of your agents " ~ piece("r-agent") ~ " on a card; " ~ "Secure".hl ~ " takes a card where you have more agents than each rival."),
            p("When you secure a card, your agents on it come back to you and the rivals' agents there become your " ~ "captives".hl ~ " (for Tyrant)."),
            p("Guild cards".hl ~ " stay with you: each gives a lasting ability, and counts as a resource of its kind for the ambitions. " ~ "Vox cards".hl ~ " do something once, when secured, and go."),
            p("A secured card is replaced from the court deck, so the row keeps changing."),
            site("the court is the row of cards over the map's side; tap one to read it. Your guild cards are listed on your player panel."),
        )),
        ("Playing on this site".txt, $(
            p("Your choices are listed in the " ~ "action pane".hl ~ ", and the systems they concern are highlighted on the map. Tap a choice in the list, or the system on the map."),
            p("The " ~ "player panels".hl ~ " show each player's Power, resources, cities, agents, captives, trophies and guild cards, and the cards played this round."),
            p("Tap a line in the " ~ "log".hl ~ " to see the game as it was then, and undo back to it."),
            p("In the practice game a " ~ "Tutorial tip".hl ~ " above the choices explains each one. " ~ "Hide tips".hl ~ " turns them off; " ~ "Tutorial Lessons".hl ~ " under the action pane opens these lessons again. The practice game is saved in your browser, so you can stop and continue it later from the Tutorial menu."),
            p("A first game takes a while: play a chapter or two to learn, and don't worry about winning."),
        )),
    )

    def about : Elem =
        ("Learn to play " ~ "Arcs".hl ~ " and how to play it here: the goal, the map, a chapter's rounds, the actions, resources, ambitions, battle and the court; then try a practice game against two bots, with a tip for every choice.").div

    // Where f stands: Power against the goal, the chapter and round, the hand
    def standing(game : Game, f : Faction) : Elem = {
        implicit val g = game
        val goal = 39 - game.factions.num.min(4) * 3
        val best = game.factions.but(f)./(e => e -> e.power).sortBy(-_._2).headOption
        ("Chapter " ~ game.chapter.hl ~ ". You have " ~ f.power.hl ~ " Power of the " ~ goal.hl ~ " to win" ~ best./{ case (e, n) => (", " ~ e.elem ~ " " ~ n.hl) : Elem }.|(Empty) ~
            ". " ~ f.hand.num.hl ~ " card" ~ (f.hand.num != 1).??("s") ~ " in hand.")
    }

    def suitTip(s : Suit) : Elem = s match {
        case Administration => "Administration".hl ~ ": " ~ "Tax".hl ~ " your cities for resources, " ~ "Repair".hl ~ ", or " ~ "Influence".hl ~ " the court with an agent."
        case Aggression => "Aggression".hl ~ ": " ~ "Battle".hl ~ ", " ~ "Move".hl ~ " ships, or " ~ "Secure".hl ~ " a court card where you have the most agents."
        case Construction => "Construction".hl ~ ": " ~ "Build".hl ~ " cities, starports and ships, or " ~ "Repair".hl ~ "."
        case Mobilization => "Mobilization".hl ~ ": " ~ "Move".hl ~ " ships, or " ~ "Influence".hl ~ " the court."
        case _ => s.toString.hl ~ "."
    }

    // The tip for the choices f is offered; None when there is nothing to say
    def tip(game : Game, f : Faction, actions : $[UserAction]) : |[Elem] = {
        implicit val g = game

        val l = actions./(_.unwrap)

        def has[T : scala.reflect.ClassTag] = l.exists(_.is[T])

        // the card picks are a select menu (YYSelectObjectsAction): leading offers Pass beside it, seizing a skip (the prelude that follows)
        val picking = has[YYSelectObjectAction[_]]
        val leading = has[LeadAction] || (has[PassAction] && game.lead.none)
        val seizing = has[PrePreludeActionAction] && (picking || has[YYSelectObjectsExplodeAction[_]] || has[LatticeSeizeAction])
        val following = has[SurpassAction] || has[CopyAction] || has[PivotAction] || (picking && leading.not && seizing.not && game.lead.any)

        if (seizing || has[SeizeAction])
            |(("You may " ~ "seize".hl ~ " initiative by playing one more card face down: you will lead next round, but the card gives no actions. Do it when leading matters, or skip.").div ~ standing(game, f).div)
        else
        if (leading)
            |(("You have initiative: " ~ "lead".hl ~ " a card, and take all its actions. Others follow with the same suit to take all theirs, so lead a suit you need more than they do. A high card keeps initiative; a 2 to 6 lets you declare an ambition. " ~
                "Pass".hl ~ " gives up the lead.").div ~ standing(game, f).div)
        else
        if (following)
            |(("Follow the led card: " ~ "Surpass".hl ~ " (same suit, higher number) for all its actions, " ~ "Pivot".hl ~ " (another suit) for one action of that suit, or " ~ "Copy".hl ~ " (any card, face down) for one action of the led suit. Save your best cards for when you lead.").div ~ standing(game, f).div)
        else
        if (has[DeclareAmbitionAction])
            |(("Declare an ambition".hl ~ "? It scores at the end of this chapter for whoever leads in it, not only you, and your card then counts as a zero, so others can surpass it easily. Declare one you are winning or can win.").div)
        else
        if (has[MainTurnAction] || has[EndPreludeAction] || has[TaxMainAction] || has[BuildMainAction] || has[MoveMainAction] || has[BattleMainAction] || has[InfluenceMainAction] || has[SecureMainAction] || has[RepairMainAction])
            |((game.lead./(c => suitTip(c.suit) ~ " ").|(Empty) ~ "Each pip is one action. Before them you may " ~ "spend a resource".hl ~ " for an extra action of its kind (a Weapon instead lets your pips Battle). Unused actions are lost when you end your turn.").div ~ standing(game, f).div)
        else
        if (has[TaxAction])
            |(("Tax: pick the city. Your own city gives its planet's resource; a rival's city, in a system you control, also captures one of their agents.").txt.div)
        else
        if (has[BuildCityAction] || has[BuildStarportAction] || has[BuildShipAction])
            |(("Build: a " ~ "city".hl ~ " opens room for resources and is taxed for them, a " ~ "starport".hl ~ " builds ships, a " ~ "ship".hl ~ " holds systems and fights. Pick where.").div)
        else
        if (has[RepairAction])
            |(("Repair: pick a damaged piece to make it fresh. Damaged ships still roll dice in battle, but don't count for control.").txt.div)
        else
        if (has[MoveFromAction] || has[MoveToAction] || has[MoveListAction] || has[MoveCountAction])
            |(("Move: pick where the ships start, where they go and how many. More fresh ships than anyone else in a system means you control it; moving into rivals doesn't start a battle, that takes a Battle action.").txt.div)
        else
        if (has[InfluenceAction])
            |(("Influence: put an agent on a court card. The player with the most agents on a card can secure it.").txt.div)
        else
        if (has[SecureAction])
            |(("Secure: take a court card where you have the most agents. Rivals' agents on it become your captives (for Tyrant).").txt.div)
        else
        if (has[BattleSystemAction] || has[BattleFactionAction])
            |(("Battle: pick the system and the rival to attack. You need ships there; each one, fresh or damaged, lets you roll one die.").txt.div)
        else
        if (has[BattleDiceAction])
            |(("Pick your dice, up to one per ship: " ~ "Skirmish".hl ~ " is safe, " ~ "Assault".hl ~ " hits harder but hurts you too, " ~ "Raid".hl ~ " hits buildings and steals with keys.").div)
        else
        if (has[BattleRaidResourceAction] || has[BattleRaidCourtCardAction] || has[BattleRaidFreeResourceAction])
            |(("Raid: your keys let you take the defender's resources or court cards. Take what helps your ambitions, or what hurts theirs.").txt.div)
        else
        if (has[AssignHitsAction] || (has[XXSelectObjectAction[_]] && has[ReorderResourcesAction].not))
            |(("Pick the pieces, as the heading above the choices says: in a battle, a fresh piece hit becomes damaged and a damaged one hit again is destroyed.").txt.div)
        else
        if (has[PostBattleAction])
            |(("The battle is over: its dice and losses are in the log.").txt.div)
        else
        if (has[ScoreChapterAction.type])
            |(("The chapter is over: the declared ambitions score Power. The log lists who scored what.").txt.div)
        else
        if (has[ShuffleDeckAction.type])
            |((("Chapter " + game.chapter + " starts: everyone gets six action cards. The player with initiative leads first.") + (if (game.chapter > 1) " The first to reach the Power goal at a chapter's end wins." else "")).txt.div)
        else
        if (has[RansackAction] || has[StealResourceAction] || has[ShuffleCourtDiscardAction] || has[BuryVoxCardAction] || has[DiscardVoxCardAction] || has[StealGuildCardAction] || has[OutrageSpreadsAction] || has[ShipsInSystemsAction] || has[GainResourcesAction] || has[FreeCityAction] || has[FreeCitySeizeAction])
            |(("A card's effect: pick how to use it, as the heading above the choices says. Tap a court card to read it.").txt.div)
        else
        if (has[BattleReRollAction])
            |(("Roll the dice.").txt.div)
        else
        if (has[BattlePromptRollAction] || has[BattleProcessAction])
            |(("A card of yours lets you change the roll: use it, or keep the dice as they are.").txt.div)
        else
        if (has[HarmAction])
            |(("Go on: the effect above is resolved.").txt.div)
        else
        if (has[AdjustingResourcesAction] || has[ReorderResourcesAction])
            |(("Your board can't hold every resource: arrange them, and the ones left over are discarded. Building cities opens more slots.").txt.div)
        else
        if (has[PrePreludeActionAction] || has[UseEffectAction])
            |(("One of your guild cards can act now: use it, or skip it. Your guild cards are listed on your player panel; tap one to read it.").txt.div)
        else
        if (has[CheckNoFleetAction])
            |(("Your actions are done: end your turn.").txt.div)
        else
        if (has[StartRoundAction.type])
            |(("A new round starts.").txt.div)
        else
            None
    }

    // While the bots play
    def waiting(game : Game) : Elem =
        ("The Easy bots are playing. The log says what they do; tap a line in it to look back.").txt
}
