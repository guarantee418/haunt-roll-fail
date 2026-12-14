package cycladesle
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

import cycladesle.elem._


// The Legendary Edition's Tutorial (asked for on 2026-12-05, like the base game's): lessons on the rules as this site plays them
// (RULES.md) and on the site, then a practice game as Blue against the Red and Green Easy bots, with a tip at the top of the action
// pane for every choice (Tutorial.tip, shown by preinfo in ui.scala)
case object TutorialOption extends GameOption with ToggleOption {
    val group = "Tutorial".txt
    def valueOn = "Tutorial tips".txt
}

// A lesson opened from the in-game "Tutorial Lessons" button (UI.onClick)
case class TutorialLessonView(n : Int)

object Tutorial {
    // The player the tutorial teaches with, and the practice game's opponents: three players, the smallest game, on the 6-tile board
    val side : Faction = Blue
    val opponents : $[Faction] = $(Red, Green)

    def seating : $[Faction] = side +: opponents
    def bots : Map[Faction, String] = opponents./(_ -> "Easy").toMap
    def options : $[GameOption] = $(TutorialOption, OfferingTrack)

    val blue = "Blue".styled(Blue)(xstyles.bold)

    def p(e : Elem) : Elem = e.div(styles.tutorialText)
    def site(e : Elem) : Elem = ("On this site: ".hl ~ e).div(styles.tutorialText)(styles.tutorialSite)

    def head(g : God) : Elem = Image("god:head-" + g.id, styles.godHead)
    def building(b : Building) : Elem = Image("building:" + b.id, styles.buildingIcon)
    def metropolis : Elem = Image("building:metropolis", styles.buildingIcon)

    // Each lesson: its title and its paragraphs, in the order a cycle runs: the goal, the board, the cycle, offerings, the gods,
    // Heroes, war, the Creatures, the Metropolises, and the site
    def lessons : $[(Elem, $[Elem])] = $(
        ("How you win".txt, $(
            p("Cyclades: Legendary Edition".hl ~ " is a game for 3 to 5 players (or teams of two): Greek cities on the islands of the Aegean, making offerings to the gods for their favor. Each god grants its own actions, and gold (GP) pays for almost everything."),
            p("The first player with " ~ "3 Metropolises".hl ~ " " ~ metropolis ~ " at the end of a cycle wins. With several, the most Metropolises wins, then the most GP."),
            p("A Metropolis is built from " ~ "4 Philosophers".hl ~ ", or from " ~ "one building of each kind".hl ~ ": a Port " ~ building(Port) ~ ", a Fortress " ~ building(Fortress) ~ ", a Temple " ~ building(Temple) ~ " and a University " ~ building(University) ~ ". Some " ~ "Heroes".hl ~ " can build one too. Or you can take one by force, with the land it stands on."),
            p("In this tutorial you play " ~ blue ~ " against the " ~ "Red".styled(Red)(xstyles.bold) ~ " and " ~ "Green".styled(Green)(xstyles.bold) ~ " Easy bots."),
            site("Cyclades runs in your browser, on a computer, tablet or phone, with nothing to install and no account needed."),
        )),
        ("The islands and the sea".txt, $(
            p("The board is " ~ "land areas".hl ~ " and " ~ "sea areas".hl ~ ". Land areas that touch make an " ~ "island".hl ~ ". Your " ~ "Troops".hl ~ " hold land areas; your " ~ "Fleets".hl ~ " hold sea areas, and carry Troops from island to island."),
            p("A land area stays yours, with a Control token, when your Troops leave it, until someone else moves in."),
            p("Gold".hl ~ " comes from " ~ "prosperity".hl ~ ": the icons printed on the land and sea areas you hold, and the Prosperity tokens Apollo adds."),
            p("Each land area has a few " ~ "sites".hl ~ " for buildings. Some show a " ~ "Priestess".hl ~ ": you draw one when you first claim the area."),
            p("You start with 5 GP. Before the first cycle, everyone claims three land areas with a Fleet next to each, and places 3 Troops on them."),
        )),
        ("A cycle".txt, $(
            p("The game is played in " ~ "cycles".hl ~ ". Each cycle:"),
            p("1. ".hl ~ "Set-up".hl ~ ": the gods move along (the first goes to the back, face down), new " ~ "Creatures".hl ~ " and " ~ "Heroes".hl ~ " fill their tracks. With three players two gods are face up; " ~ "Apollo".hl ~ " " ~ head(Apollo) ~ " is always there, and always last."),
            p("2. ".hl ~ "Income".hl ~ ": 1 GP for each prosperity you control."),
            p("3. ".hl ~ "Offerings".hl ~ ": each player wins one god (next lesson)."),
            p("4. ".hl ~ "Maintenance".hl ~ ": each Creature figure you have on the board costs a Priestess, or it leaves."),
            p("5. ".hl ~ "Actions".hl ~ ": the gods act in their order, each played by the player who won it."),
            p("6. ".hl ~ "End".hl ~ ": a player with 3 Metropolises wins; otherwise the next cycle starts."),
        )),
        ("Offerings".txt, $(
            p("In turn, each player offers gold to a god: " ~ "more than its current offering".hl ~ ", on the offering track: " ~ "1, 2, 3, 5, 7, 10, 15 or 25 GP".hl ~ "."),
            p("If you are " ~ "outbid".hl ~ ", you must at once offer to another god, so a god can change hands several times. You can't go back to the god you were just pushed off."),
            p("Apollo".hl ~ " " ~ head(Apollo) ~ " costs nothing and any number of players can pick him: a cheap way to sit out a cycle and save gold."),
            p("Each " ~ "Priestess".hl ~ " takes 1 GP off what you pay. The offerings are paid once everyone has a god."),
            p("A god is worth what it lets you do this cycle: look at what you need for your next Metropolis, and at what your opponents need."),
            site("tap a god, then the GP to offer; the list says what each god is offered already."),
        )),
        ("The gods".txt, $(
            p("Each god gives a " ~ "free building".hl ~ " and a " ~ "free unit".hl ~ ", then lets you recruit more units for gold:"),
            p(head(Zeus) ~ " " ~ "Zeus".hl ~ ": a " ~ "Temple".hl ~ " " ~ building(Temple) ~ " (cheaper Creatures) and a " ~ "Priestess".hl ~ " (cheaper offerings); he also lets you look at the top Creature of the deck and play it for 1 GP."),
            p(head(Athena) ~ " " ~ "Athena".hl ~ ": a " ~ "University".hl ~ " " ~ building(University) ~ " and a " ~ "Philosopher".hl ~ ". A second Philosopher costs 4 GP; four make a Metropolis at once."),
            p(head(Poseidon) ~ " " ~ "Poseidon".hl ~ ": a " ~ "Port".hl ~ " " ~ building(Port) ~ " and a " ~ "Fleet".hl ~ "; for 1 GP a time, moves Fleets to the next sea area."),
            p(head(Ares) ~ " " ~ "Ares".hl ~ ": a " ~ "Fortress".hl ~ " " ~ building(Fortress) ~ " and a " ~ "Troop".hl ~ "; for 1 GP a time, moves Troops to a neighbouring land area, or to another island along a chain of your Fleets."),
            p(head(Hera) ~ " " ~ "Hera".hl ~ ": " ~ "any building you lack".hl ~ ", a " ~ "mercenary".hl ~ " (it fights like a Troop), and one " ~ "Hero".hl ~ " for 4 GP."),
            p(head(Apollo) ~ " " ~ "Apollo".hl ~ ": 2 GP, and a Prosperity token on one of your land areas and one of your sea areas: more income every cycle after."),
        )),
        ("Heroes".txt, $(
            p("Hera".hl ~ " recruits the " ~ "Heroes".hl ~ " on the Hero track. A Hero stands on your land and fights as a unit (" ~ "Ajax".hl ~ " counts as 2), with a power in battle."),
            p("With any god but Ares and Apollo, a Hero can make a " ~ "Heroic Move".hl ~ ": 1 GP, then 2, 3 ... each time that turn."),
            p("From the cycle after you recruit it, you may " ~ "sacrifice".hl ~ " a Hero for its great power. Several build a Metropolis: " ~ "Ajax".hl ~ " with 7 land areas, " ~ "Croesus".hl ~ " for 15 GP, " ~ "Odysseus".hl ~ " from 3 buildings of one kind, " ~ "Helen".hl ~ " from 2 and 2, " ~ "Jason".hl ~ " with all 8 Fleets out."),
            site("tap a Hero anywhere to see its card. " ~ "Heroes".hh ~ " under the action pane lists all nine."),
        )),
        ("War".txt, $(
            p("Ares".hl ~ " moves Troops into an enemy land area: a " ~ "battle".hl ~ ". " ~ "Poseidon".hl ~ " moves Fleets into an enemy's Fleets: a sea battle."),
            p("Each round, both sides roll a die (0, 1, 1, 2, 2 or 3) and add their units. On land the defender adds 1 for each " ~ "Fortress".hl ~ " in the area; at sea each side adds its " ~ "Ports".hl ~ " touching the sea area. A Metropolis counts as every building. The lower total loses a unit; a tie, both do."),
            p("Between rounds the defender may " ~ "retreat".hl ~ ", then the attacker. Win, and the land area is yours with everything on it: its buildings and its Metropolis."),
            p("A player's last land area can only be attacked by a player it would bring to 3 Metropolises."),
        )),
        ("Creatures".txt, $(
            p("The " ~ "Creatures".hl ~ " on the track can be bought with any god but Apollo, for 2, 3, 4 or 5 GP by their slot. Each " ~ "Temple".hl ~ " takes 1 GP off, once a cycle."),
            p("Most act once: the " ~ "Griffin".hl ~ " steals half a player's gold, the " ~ "Harpy".hl ~ " destroys a Troop, the " ~ "Pegasus".hl ~ " flies Troops anywhere, the " ~ "Satyr".hl ~ " steals a Philosopher..."),
            p("Six are " ~ "figures".hl ~ " that stay on the board while you keep paying a Priestess a cycle for them: the " ~ "Kraken".hl ~ " sinks Fleets, the " ~ "Minotaur".hl ~ " guards your land, " ~ "Medusa".hl ~ " freezes Troops, " ~ "Polyphemus".hl ~ " pushes Fleets away, " ~ "Cerberus".hl ~ " takes an area's income, the " ~ "Hydra".hl ~ " doubles it."),
            site("tap a Creature anywhere to read its card. " ~ "Creatures".hh ~ " under the action pane lists all eighteen."),
        )),
        ("Metropolises".txt, $(
            p("As soon as you have " ~ "4 Philosophers".hl ~ ", or a Port, a Fortress, a Temple and a University, they become a " ~ "Metropolis".hl ~ " " ~ metropolis ~ ": you place it on one of your land areas, and the Philosophers or the four buildings are removed. Each Metropolis brings a bonus: Troops, Fleets, GP, a Priestess or a Prosperity token."),
            p("A Metropolis counts as every building, in battle and for discounts. And it is taken with its land: guard it."),
            p("Philosophers are the steady road; buildings are faster but spread over four gods (Hera builds the one you lack). Watch the others: when someone is one step away, offer more for the god they need, or attack."),
        )),
        ("Playing on this site".txt, $(
            p("Your choices are listed in the " ~ "action pane".hl ~ ", and the land and sea areas they concern are " ~ "outlined".hl ~ " on the map. Tap a choice in the list, or an outlined area."),
            p("The player panels show each player's GP, Priestesses, Philosophers, units, buildings and Metropolises; the panel under them shows the cycle, the gods and their offerings, and the Creature and Hero tracks."),
            p("Zoom the map with the mouse wheel or by pinching, and drag it to look around. Tap a line in the " ~ "log".hl ~ " to see the game as it was then, and undo back to it."),
            p("In the practice game a " ~ "Tutorial tip".hl ~ " above the choices explains each one. " ~ "Hide tips".hl ~ " turns them off; " ~ "Tutorial Lessons".hl ~ " under the action pane opens these lessons again. The practice game is saved in your browser, so you can stop and continue it later from the Tutorial menu."),
        )),
    )

    def about : Elem =
        ("Learn to play " ~ "Cyclades: Legendary Edition".hl ~ " and how to play it here: the goal, the islands, the cycle, offerings, the gods, Heroes, war, the Creatures and the Metropolises; then try a practice game against two bots, with a tip for every choice.").div

    // Where f stands: Metropolises, gold, income, what it has toward the next Metropolis
    def standing(game : Game, f : Faction) : Elem = {
        val best = game.factions.but(f)./(e => e -> game.metropolisesOf(e)).sortBy(-_._2).headOption
        val lacking = Building.all.%(b => game.basicCount(f, b) == 0)
        val st = game.states(f)
        ("You have " ~ game.metropolisesOf(f).hl ~ " of the " ~ game.goal.hl ~ " Metropolises you need" ~ best./{ case (e, n) => (", " ~ e.elem ~ " " ~ n.hl) : Elem }.|(Empty) ~ ". " ~
            st.gold.hl ~ " GP, income " ~ game.revenue(f).hl ~ ", " ~ st.priestesses.hl ~ " Priestess" ~ (st.priestesses != 1).??("es") ~ ", " ~ st.philosophers.hl ~ " Philosopher" ~ (st.philosophers != 1).??("s") ~ ". " ~
            lacking.none.?("You have every building.".txt).|(("Buildings you lack: " + lacking./(_.name).mkString(", ") + ".").txt))
    }

    def godTip(game : Game) : Elem = game.currentGod match {
        case Zeus => "Zeus".hl ~ ": recruit a " ~ "Priestess".hl ~ " for 4 GP (each takes 1 GP off your offerings), or look at the top Creature of the deck and play it for 1 GP."
        case Athena => "Athena".hl ~ ": recruit a " ~ "Philosopher".hl ~ " for 4 GP. Four make a Metropolis."
        case Poseidon => "Poseidon".hl ~ ": recruit Fleets (1, 2, 3 GP), or move Fleets for 1 GP. Fleets bring the income of their sea areas, and a chain of them lets Ares' Troops cross the sea."
        case Ares => "Ares".hl ~ ": recruit Troops (2, 3, 4 GP), or move Troops for 1 GP: an empty land area is taken at once, an enemy one is a battle."
        case Hera => "Hera".hl ~ ": recruit mercenaries (1, 3, 5 GP), or a " ~ "Hero".hl ~ " for 4 GP."
        case _ => "Your god's turn."
    }

    // The tip for the choices f is offered; None when there is nothing to say
    def tip(game : Game, f : Faction, actions : $[UserAction]) : |[Elem] = {
        val l = actions./(_.unwrap)

        def has[T : scala.reflect.ClassTag] = l.exists(_.is[T])

        if (has[ClaimAction])
            |(("Placement: claim a land area. A Priestess icon draws you a Priestess; prosperity icons mean income every cycle. Your first two areas must be on two different islands.").txt.div)
        else
        if (has[StartFleetAction])
            |(("Placement: a Fleet in an empty sea area next to the land you just claimed. Fleets bring the income of their sea areas, and carry your Troops across the sea.").txt.div)
        else
        if (has[StartTroopAction])
            |(("Placement: your 3 Troops, one at a time, on your land areas. Areas without Troops keep a Control token; Troops defend, and attack from there later.").txt.div)
        else
        if (has[BidMenuAction] || has[ApolloBidAction])
            |(("Offerings: pick a god for this cycle, then what you offer. To take a god already offered you must offer more, and the player you outbid moves to another god. " ~
                "Apollo".hl ~ " is free: a cheap cycle that saves gold. Each Priestess takes 1 GP off what you pay.").div ~ standing(game, f).div)
        else
        if (has[BidAction])
            |(("Pick your offering. You pay it once everyone has a god, so keep some gold for your god's actions: recruits and moves cost GP.").txt.div)
        else
        if (has[KeepFigureAction])
            |(("Maintenance: each Creature figure you have on the board costs a Priestess a cycle. Keep it, or let it go back to the discard pile.").txt.div)
        else
        if (has[MoveFigureAction] || has[StayFigureAction])
            |(("Maintenance: a figure you keep may move to a neighbouring area, or stay where it is.").txt.div)
        else
        if (has[BuildAction] || has[ReplaceAction] || has[ForgoBuildAction])
            |(("Your god's free building: pick a site on your land. With no free site you may build it in place of one of your own buildings, or forgo it. One of each kind makes a Metropolis.").txt.div)
        else
        if (has[RecruitFleetAction] && has[EndGodTurnAction].not)
            |(("Poseidon's free Fleet: pick a sea area next to your land.").txt.div)
        else
        if (has[RecruitTroopAction] && has[EndGodTurnAction].not)
            |(("Ares' free Troop: pick one of your land areas. Put it where you will attack from, or where you must defend.").txt.div)
        else
        if (has[RecruitMercAction] && has[EndGodTurnAction].not)
            |(("Hera's free mercenary: pick one of your land areas. It fights like a Troop.").txt.div)
        else
        if (has[PlaceHeroAction])
            |(("Place your Hero on one of your land areas. It fights as a unit, and from next cycle you may sacrifice it for its power.").txt.div)
        else
        if (has[PlayTopAction] || has[PutBackAction])
            |(("Zeus: that is the top Creature of the deck. Play it now for 1 GP, or put it back.").txt.div)
        else
        if (has[EndGodTurnAction])
            |((godTip(game) ~ " " ~ has[BuyCreatureAction].?("You may also " ~ "buy a Creature".hl ~ " from the track. ").|(Empty) ~
                has[HeroicMoveAction].?("A " ~ "Heroic Move".hl ~ " moves a Hero. ").|(Empty) ~ has[SacrificeAction].?("A " ~ "sacrifice".hl ~ " uses a Hero's great power. ").|(Empty) ~
                "Done".hl ~ " ends your god's turn.").div ~ standing(game, f).div)
        else
        if (has[TroopsFromAction])
            |(("Pick where the units start from: an outlined land area.").txt.div)
        else
        if (has[TroopsToAction])
            |(("Pick where they go: a neighbouring land area, or one on another island joined by a chain of your Fleets. An empty area is taken at once; an enemy one is a battle.").txt.div)
        else
        if (has[SelectAction] || has[TroopsMoveAction])
            |(("Pick the units to take, then " ~ "Move".hl ~ ". An area you leave empty stays yours, with a Control token, until someone moves in.").div)
        else
        if (has[FleetsFromAction] || has[FleetsToAction] || has[FleetsPathToAction])
            |(("Moving Fleets, 1 GP: pick the sea area they start from, then the next sea area they go to. Moving into another player's Fleets is a sea battle.").txt.div)
        else
        if (has[FleetsMoveAction] || has[FleetsPathMoveAction])
            |(("Pick how many of the Fleets move.").txt.div)
        else
        if (has[RetreatAction] || has[FightOnAction])
            |(("Battle: each round the lower total (die plus units, plus Fortresses on land or Ports at sea) loses a unit. " ~ "Fight on".hl ~ ", or " ~ "retreat".hl ~ " to save your units.").div)
        else
        if (has[LoseAction])
            |(("You lost the round: pick the unit you lose. Mercenaries first keeps your own Troops.").txt.div)
        else
        if (has[RerollAction] || has[KeepRollAction])
            |(("Croesus: pay 1 GP to re-roll your die, or keep it.").txt.div)
        else
        if (has[PlaceMetropolisAction] || has[PenthesileaMetropolisAction])
            |(("A Metropolis! Pick where it goes. It counts as every building, but it is taken with its land: put it where your Troops can hold it.").txt.div)
        else
        if (has[BonusTroopAction] || has[BonusFleetAction])
            |(("Your Metropolis bonus: place the new unit.").txt.div)
        else
        if (has[ProsperityAction])
            |(("Apollo: place a Prosperity token on one of your areas: 1 GP more every cycle while you hold it. Busy areas are safest.").txt.div)
        else
        if (has[PlaceFigureAction])
            |(("Place the Creature's figure. It stays on the board while you pay a Priestess for it each cycle.").txt.div)
        else
        if (has[PushAction])
            |(("Polyphemus: pick where each Fleet next to his island is pushed; where it can't go, it is destroyed.").txt.div)
        else
        if (has[HectorAction] || has[HectorDoneAction] || has[OdysseusAction] || has[HelenAction])
            |(("Your Hero's sacrifice: pick how to use its power.").txt.div)
        else
        if (has[HarpyAction] || has[GriffinAction] || has[GiantAction] || has[GiantPlaceAction] || has[DryadAction] || has[SatyrAction] ||
            has[CyclopsAction] || has[CharonAction] || has[SphinxAction] || has[SylphAction] || has[SylphFromAction] || has[ChimeraAction])
            |(("Your Creature acts now: pick its target. Tap the Creature's name to read its card again.").txt.div)
        else
            None
    }

    // While the bots play
    def waiting(game : Game) : Elem =
        ("The Easy bots are playing. The log says what they do; tap a line in it to look back.").txt
}
